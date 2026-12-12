source("analysis/ppc.R")

# The paper uses the station-day history for the rolling-average example.
daily <- run_ppc(training$model_data, "analysis/checks/in-sample")
fwrite(daily, "analysis/checks/in-sample/station_days.csv.gz")
