library(ggplot2)

save_day_plot <- function(by_day, image_dir) {
  by_day[, block := cumsum(c(TRUE, diff(as.integer(date)) != 1L))]
  totals_plot <- ggplot(by_day, aes(as.Date(date), group = block)) +
    geom_ribbon(aes(ymin = lo95, ymax = hi95), fill = "#8AB7CB", alpha = .65) +
    geom_line(aes(y = predicted), colour = "#174963") +
    geom_point(aes(y = actual), colour = "#B74919", size = .9) +
    scale_x_date(date_breaks = "1 month", date_labels = "%b") +
    labs(x = NULL, y = "Daily departures") + theme_minimal()
  ggsave(file.path(image_dir, "daily_totals.png"), totals_plot, width = 8, height = 3, dpi = 300)
}

save_station_plot <- function(by_station, image_dir) {
  station_plot <- ggplot(by_station, aes(actual, predicted)) +
    geom_abline(slope = 1, intercept = 0, colour = "#B74919") +
    geom_point(alpha = .45, colour = "#174963") +
    coord_equal() + theme_minimal() +
    labs(x = "Observed daily mean", y = "Predicted daily mean")
  ggsave(file.path(image_dir, "station_means.png"), station_plot, width = 4, height = 4, dpi = 300)
}

plot_convergence <- function(draws, pars) {
  print(bayesplot::mcmc_trace(draws, pars = pars))
  print(bayesplot::mcmc_rank_overlay(draws, pars = pars))
}
