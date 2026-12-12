source("analysis/ppc.R")

# Use every eligible station outside the training sample. Compute the lag before
# filtering weather so the rolling window always covers 28 calendar days.
cases <- trips_table[!startsWith(station, "LA Metro Demo ") &
                     !station %in% training$selected_stations, .(station,date,ride_count)]
setorder(cases, station, date)
cases[, rolling_4wk := frollmean(shift(ride_count), 28L, align="right"), by=station]
cases <- cases[!is.na(rolling_4wk)]
cases <- merge(cases,weather_table[,.(date,temperature_midrange_c,precipitation_mm)],by="date")
cases <- cases[complete.cases(temperature_midrange_c,precipitation_mm)]
cases <- merge(cases,lodes_table,by="station",all.x=TRUE)
cases[, day_of_week := factor(as.integer(format(date,"%u")),levels=1:7,
                             labels=levels(training$model_data$day_of_week))]
cases[, log_rolling_4wk := log1p(rolling_4wk)]
sc <- training$scaling
for (i in seq_len(nrow(sc))) {
  key <- sc$predictor[i]
  cases[, (paste0(key,"_z")) := (get(key)-sc$center[i])/sc$spread[i]]
}
setorder(cases,station,date)
stopifnot(!anyNA(cases), !any(cases$station %in% training$selected_stations))

run_ppc(cases, "analysis/checks/held-out")
