# Run from the project folder: Rscript rollingavgplot.R
# To plot one station instead: Rscript rollingavgplot.R --station=2782.02

packages <- c("data.table", "ggplot2", "ragg")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Install required R packages: ", paste(missing_packages, collapse = ", "))
}

.rolling_script <- tryCatch(sys.frame(1L)$ofile, error = function(e) NULL)
if (is.null(.rolling_script)) {
  .rolling_script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
}
.rolling_root <- if (length(.rolling_script)) {
  dirname(normalizePath(.rolling_script[[1L]], mustWork = TRUE))
} else getwd()

daily_ridership <- function(path, station_id = NULL) {
  if (!file.exists(path)) stop('Run source("data_processing.R") to build the daily trip table.')
  trips <- data.table::fread(path, select = c("date", "station", "ride_count"),
    colClasses = list(character = "station"))
  # Keep the same NYC-area station set as the map and retain zero-ride days.
  trips <- trips[!startsWith(station, "LA Metro Demo ")]
  if (!is.null(station_id)) trips <- trips[station == station_id]
  if (!nrow(trips)) stop("No trip rows match the requested station selection.")

  daily <- trips[, .(ride_starts = sum(ride_count), stations = .N), by = date]
  daily[, date := as.Date(date)]
  # Complete the calendar so 28 rows always represent 28 calendar days.
  days <- data.table::data.table(date = seq(min(daily$date), max(daily$date), by = "day"))
  daily <- merge(days, daily, by = "date", all.x = TRUE)
  daily[, rides_per_station := ride_starts / stations]
  daily[, rolling_4wk := data.table::frollmean(
    data.table::shift(rides_per_station), n = 28L, align = "right"
  )]
  # As in the model, the baseline for a date uses the previous 28 days only.
  daily
}

make_rolling_plot <- function(daily, station_id = NULL) {
  ggplot2::ggplot(daily, ggplot2::aes(x = date)) +
    ggplot2::geom_line(ggplot2::aes(y = rides_per_station, color = "Daily"),
      linewidth = 0.5, na.rm = TRUE) +
    ggplot2::geom_line(data = daily[!is.na(rolling_4wk)],
      ggplot2::aes(y = rolling_4wk, color = "4-week rolling average"), linewidth = 0.95) +
    ggplot2::scale_color_manual(name = NULL, breaks = c("Daily", "4-week rolling average"),
      values = c("Daily" = "#a3aab3", "4-week rolling average" = "#2166ac")) +
    ggplot2::scale_x_date(date_breaks = "2 months", date_labels = "%b") +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(x = NULL, y = if (is.null(station_id)) "Daily ride starts per station"
      else paste("Daily ride starts at station", station_id)) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "top", legend.justification = "left",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank())
}

.station_arg <- grep("^--station=", commandArgs(trailingOnly = TRUE), value = TRUE)
.station_id <- if (length(.station_arg)) sub("^--station=", "", .station_arg[[1L]]) else NULL
rolling_ridership_daily <- daily_ridership(file.path(.rolling_root, "processed_data", "trips.csv"), .station_id)
rolling_ridership_plot <- make_rolling_plot(rolling_ridership_daily, .station_id)
.file_stem <- if (is.null(.station_id)) "rollingavgplot" else
  paste0("rollingavgplot_", gsub("[^A-Za-z0-9._-]", "_", .station_id))
.rolling_out <- file.path(.rolling_root, "plots", paste0(.file_stem, ".png"))
dir.create(dirname(.rolling_out), recursive = TRUE, showWarnings = FALSE)
ggplot2::ggsave(.rolling_out, rolling_ridership_plot, device = ragg::agg_png,
  width = 9, height = 4.8, units = "in", dpi = 240, bg = "white")
message("Saved plot: ", .rolling_out)
