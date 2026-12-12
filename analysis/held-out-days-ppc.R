source("analysis/ppc.R")

cases <- prepare_test_2026(training)
run_ppc(cases, "analysis/checks/held-out-days", daily_totals = TRUE)
