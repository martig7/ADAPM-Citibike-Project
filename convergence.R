model_file <- "ridership_fit_nonhierarchical_log1p_gpu_300.rds"

suppressPackageStartupMessages({
  library(brms)
  library(data.table)
})

fit <- readRDS(model_file)
draws <- suppressMessages(posterior::as_draws_array(fit))

# All parameters, ordered by decreasing R-hat.
diagnostics <- as.data.table(posterior::summarise_draws(
  draws, "rhat", "ess_bulk", "ess_tail", "mcse_mean"
))
setorder(diagnostics, -rhat)
print(diagnostics[!startsWith(variable, "r_")])
print(head(diagnostics[startsWith(variable, "r_")], 10))

# Post-warmup sampler statistics by chain.
depth_limit <- fit$fit@stan_args[[1]]$control$max_treedepth
if (is.null(depth_limit)) depth_limit <- 10
sampler <- dcast(as.data.table(brms::nuts_params(fit)), Chain + Iteration ~ Parameter,
                 value.var = "Value")
chain_stats <- sampler[, .(
  draws = .N,
  divergences = sum(divergent__),
  depth_hits = sum(treedepth__ >= depth_limit),
  depth_pct = 100 * mean(treedepth__ >= depth_limit),
  ebfmi = mean(diff(energy__)^2) / var(energy__)
), by = Chain]
print(chain_stats)

# Trace and rank plots for the six highest R-hat values.
pars <- head(diagnostics$variable, 6)
print(bayesplot::mcmc_trace(draws, pars = pars))
print(bayesplot::mcmc_rank_overlay(draws, pars = pars))
