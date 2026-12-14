# A standard R installation with brms and a C++ toolchain can refit on CPU.
# Keep the original project-local GPU setup when it is present.
local_cmdstan <- ".stan/cmdstan-2.40.0"
stan_backend <- "rstan"
stan_opencl <- NULL
refit_mode <- if ("--refit" %in% commandArgs(trailingOnly = TRUE)) "always" else "on_change"
if (dir.exists(local_cmdstan)) {
  .libPaths(c(".stan/Rlib", .libPaths()))
  cmdstanr::set_cmdstan_path(local_cmdstan)
  # Make the project-local TBB runtime available to CmdStan's worker processes.
  tbb_dir <- file.path(cmdstanr::cmdstan_path(), "stan/lib/stan_math/lib/tbb")
  if (!tbb_dir %in% strsplit(Sys.getenv("PATH"), .Platform$path.sep, fixed = TRUE)[[1]]) {
    Sys.setenv(PATH = paste(tbb_dir, Sys.getenv("PATH"), sep = .Platform$path.sep))
  }
  stan_backend <- "cmdstanr"
  stan_opencl <- brms::opencl(c(0, 0))
}
