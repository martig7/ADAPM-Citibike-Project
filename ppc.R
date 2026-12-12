# Shared setup for the three checks. Run the individual *-ppc.R scripts.
model_file <- "ridership_fit_nonhierarchical_log1p_gpu_300.rds"
n_draws <- 400L

suppressPackageStartupMessages({
  library(brms)
  library(data.table)
  library(matrixStats)
  library(ggplot2)
})
source("data_processing.R")
fit <- readRDS(model_file)
training <- prepare_ridership_data(n_stations = 300L, seed = 2025L, log_rolling = TRUE)

# The pooled fit omits station IDs. Reconstruct the exact training rows first.
for (key in names(fit$data)) {
  x <- training$model_data[[key]]
  y <- fit$data[[key]]
  if (is.factor(x)) {
    stopifnot(identical(as.character(x), as.character(y)))
  } else stopifnot(isTRUE(all.equal(x, y, check.attributes = FALSE)))
}

run_ppc <- function(cases, output, daily_totals = FALSE) {
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  path <- function(name) file.path(output, name)
  if (daily_totals) {
    dates <- sort(unique(cases$date))
    day_index <- match(cases$date, dates)
    day_sim <- matrix(0, nrow = n_draws, ncol = length(dates))
  }

  set.seed(20261212)
  # Use the same posterior draws across batches so each row represents one replicate.
  ids <- sample.int(posterior::ndraws(fit), n_draws)
  shape <- as.numeric(posterior::as_draws_matrix(fit, variable = "shape")[ids, "shape"])
  observed <- cases$ride_count
  N <- nrow(cases)
  forecast <- lower <- upper <- numeric(N)
  totals <- squares <- numeric(n_draws)
  # Frequencies give exact empirical quantiles without storing all simulated counts.
  # Bin 1001 holds the overflow. Check that the 95th percentile lies below it.
  bins <- 1002L
  freq <- matrix(0, n_draws, bins)
  batch_size <- 5000L
  for (start in seq.int(1L, N, by = batch_size)) {
    ix <- start:min(start + batch_size - 1L, N)
    mu <- posterior_epred(fit, newdata = cases[ix], draw_ids = ids)
    # Simulate actual negative binomial counts, including observation noise.
    # R fills each column with all posterior draws for one station-day.
    sim <- matrix(rnbinom(length(mu), size = shape, mu = as.vector(mu)), nrow = n_draws)
    stopifnot(all(is.finite(sim)))
    if (daily_totals) {
      # Keep stations from the same posterior draw together, even across batches.
      j <- unique(day_index[ix])
      day_sim[,j] <- day_sim[,j,drop=FALSE] + t(rowsum(t(sim),day_index[ix],reorder=FALSE))
    }
    forecast[ix] <- colMeans(mu)
    interval <- colQuantiles(sim, probs = c(0.025, 0.975), type = 1, drop = FALSE)
    lower[ix] <- interval[,1]
    upper[ix] <- interval[,2]
    totals <- totals + rowSums(sim)
    squares <- squares + rowSums(sim^2)
    code <- pmin(sim, bins - 1L) * n_draws + seq_len(n_draws)
    freq <- freq + matrix(tabulate(code, n_draws * bins), nrow = n_draws)
  }
  stopifnot(all(rowSums(freq) == N))
  q95 <- apply(freq, 1, function(f) which(cumsum(f) >= 0.95*N)[1] - 1L)
  stopifnot(all(q95 < bins - 1L))
  replicated <- data.table(mean = totals/N, sd = sqrt((squares - totals^2/N)/(N-1)),
                           zero_pct = 100*freq[,1]/N, p95 = q95)
  actual <- c(mean(observed), sd(observed), 100*mean(observed == 0),
              quantile(observed, .95, type=1, names=FALSE))
  ppc <- data.table(statistic = names(replicated), observed = actual,
                    simulated_median = sapply(replicated, median),
                    low = sapply(replicated, quantile, .025, names=FALSE),
                    high = sapply(replicated, quantile, .975, names=FALSE))
  daily <- cases[, .(station = as.character(station), date, observed = ride_count,
                      baseline = rolling_4wk)]
  daily[, `:=`(predicted = forecast, lo95 = lower, hi95 = upper)]
  by_station <- daily[, .(days=.N, actual=mean(observed), predicted=mean(predicted),
                          mae=mean(abs(predicted-observed)), baseline_mae=mean(abs(baseline-observed)),
                          coverage=mean(observed >= lo95 & observed <= hi95)), by=station]
  metrics <- daily[, .(stations=uniqueN(station), days=.N, draws=n_draws,
                       mae=mean(abs(predicted-observed)), rmse=sqrt(mean((predicted-observed)^2)),
                       bias=mean(predicted-observed), baseline_mae=mean(abs(baseline-observed)),
                       baseline_rmse=sqrt(mean((baseline-observed)^2)),
                       coverage=mean(observed >= lo95 & observed <= hi95),
                       below=mean(observed < lo95), above=mean(observed > hi95))]

  if (daily_totals) {
    stopifnot(all(rowSums(day_sim)==totals))
    by_day <- daily[,.(stations=.N,actual=sum(observed),predicted=sum(predicted),
                        baseline=sum(baseline)),by=date]
    stopifnot(identical(by_day$date,dates))
    by_day[, `:=`(lo95=colQuantiles(day_sim,probs=.025,type=1),
                   hi95=colQuantiles(day_sim,probs=.975,type=1))]
    by_day[, covered:=actual>=lo95 & actual<=hi95]
    fwrite(by_day,path("days.csv"))
    metrics[, `:=`(station_days = nrow(daily), days = nrow(by_day),
                  daily_total_coverage = mean(by_day$covered))]
    by_day[, block := cumsum(c(TRUE, diff(as.integer(date)) != 1L))]
    totals_plot <- ggplot(by_day, aes(as.Date(date), group = block)) +
      geom_ribbon(aes(ymin = lo95, ymax = hi95), fill = "#8AB7CB", alpha = .65) +
      geom_line(aes(y = predicted), colour = "#174963") +
      geom_point(aes(y = actual), colour = "#B74919", size = .9) +
      scale_x_date(date_breaks = "1 month", date_labels = "%b") +
      labs(x = NULL, y = "Daily departures") + theme_minimal()
    ggsave(path("daily_totals.png"), totals_plot, width = 8, height = 3, dpi = 300)
  }

  writeLines(basename(model_file), path("model.txt"))
  fwrite(metrics, path("metrics.csv"))
  fwrite(ppc, path("predictive_checks.csv"))
  fwrite(by_station, path("stations.csv"))
  station_plot <- ggplot(by_station, aes(actual, predicted)) +
    geom_abline(slope = 1, intercept = 0, colour = "#B74919") +
    geom_point(alpha = .45, colour = "#174963") +
    coord_equal() + theme_minimal() +
    labs(x = "Observed daily mean", y = "Predicted daily mean")
  ggsave(path("station_means.png"), station_plot, width = 4, height = 4, dpi = 300)
  invisible(daily)
}
