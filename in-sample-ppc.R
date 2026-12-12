source("ppc.R")

# The paper uses the station-day history for the rolling-average example.
daily <- run_ppc(training$model_data, "checks/in-sample")
fwrite(daily, "checks/in-sample/station_days.csv.gz")
