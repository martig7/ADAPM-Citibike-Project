# From the project folder, run source("analysis/second-experiment.R") to fit the model.
.libPaths(c(".stan/Rlib", .libPaths()))
cmdstanr::set_cmdstan_path(".stan/cmdstan-2.40.0")
# Make the project-local TBB runtime available to CmdStan's worker processes.
tbb_dir <- file.path(cmdstanr::cmdstan_path(), "stan/lib/stan_math/lib/tbb")
if (!tbb_dir %in% strsplit(Sys.getenv("PATH"), .Platform$path.sep, fixed = TRUE)[[1]]) {
  Sys.setenv(PATH = paste(tbb_dir, Sys.getenv("PATH"), sep = .Platform$path.sep))
}
source("data/data_processing.R")
library(brms)

prepared <- prepare_ridership_data(n_stations = 300L, seed = 2025L, log_rolling = TRUE)
model_data <- prepared$model_data
scaling <- prepared$scaling
selected_stations <- prepared$selected_stations
message(sprintf("Fitting %d station-days from %d stations.", nrow(model_data), nlevels(model_data$station)))

# One shared intercept across all stations. Use log(1 + prior mean) before standardizing.
ridership_formula <- bf(
  ride_count ~ log_rolling_4wk_z + day_of_week + temperature_midrange_c_z +
    precipitation_mm_z + origin_count_z + destination_count_z
)
ridership_family <- negbinomial(link = "log")
ridership_priors <- c(
  prior(normal(0, 1), class = "b"),
  prior(normal(3, 2), class = "Intercept")
)
# Use N(0,1) per unit of log1p history and retain the other slope priors.
previous_units <- c(log_rolling_4wk = 1, temperature_midrange_c = 10,
                    precipitation_mm = 10, origin_count = 10000, destination_count = 10000)
predictors <- scaling$predictor
for (i in seq_along(predictors)) {
  prior_sd <- scaling$spread[i] / previous_units[predictors[i]]
  ridership_priors <- c(ridership_priors, set_prior(
    sprintf("normal(0, %.15g)", prior_sd), class = "b", coef = paste0(predictors[i], "_z")
  ))
}

# Initialize the shared intercept near the log of the pooled mean count.
set.seed(2025)
initial_values <- function() {
  list(Intercept = rnorm(1, log(mean(model_data$ride_count)), 0.05),
       b = rep(0, 11), shape = 2)
}

ridership_fit_2 <- brm(
  backend = "cmdstanr", opencl = brms::opencl(c(0, 0)),  # NVIDIA RTX 3070 Ti
  formula = ridership_formula, data = model_data,
  family = ridership_family, prior = ridership_priors,
  chains = 4, cores = 4, iter = 2000, warmup = 1000, seed = 2025,
  init = replicate(4, initial_values(), simplify = FALSE),
  control = list(step_size = 0.0002, max_treedepth = 8, adapt_delta = 0.8), refresh = 10,
  file = "analysis/models/ridership_fit_nonhierarchical_log1p_gpu_300", file_refit = "on_change"
)
print(summary(ridership_fit_2))
