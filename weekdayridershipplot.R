# Run from the project folder: Rscript weekdayridershipplot.R
# Writes plots/weekdayridershipplot.png using the processed station-day data.

packages <- c("data.table", "ggplot2", "ragg")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Install required R packages: ", paste(missing_packages, collapse = ", "))
}

.weekday_script <- tryCatch(sys.frame(1L)$ofile, error = function(e) NULL)
if (is.null(.weekday_script)) {
  .weekday_script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
}
.weekday_root <- if (length(.weekday_script)) {
  dirname(normalizePath(.weekday_script[[1L]], mustWork = TRUE))
} else getwd()

summarize_weekday_ridership <- function(path) {
  if (!file.exists(path)) stop('Run source("data_processing.R") to build the daily trip table.')
  trips <- data.table::fread(path, select = c("date", "station", "ride_count"),
    colClasses = list(character = "station"))
  # Use the same Citi Bike network as the other plots and keep zero-ride days.
  trips <- trips[!startsWith(station, "LA Metro Demo ")]
  if (!nrow(trips)) stop("No Citi Bike station-days are available to plot.")
  weekdays_mon_first <- c("Monday", "Tuesday", "Wednesday", "Thursday",
    "Friday", "Saturday", "Sunday")
  # POSIXlt uses Sunday = 0. Reindex so Monday is first, regardless of locale.
  day <- (as.POSIXlt(as.Date(trips$date), tz = "UTC")$wday + 6L) %% 7L + 1L
  trips[, weekday := factor(weekdays_mon_first[day], levels = weekdays_mon_first)]
  # Average observed station-day records directly, giving each equal weight.
  result <- trips[, .(mean_ride_starts = mean(ride_count), station_days = .N), by = weekday]
  result[order(weekday)]
}

weekday_ridership <- summarize_weekday_ridership(file.path(.weekday_root, "processed_data", "trips.csv"))
weekday_ridership_plot <- ggplot2::ggplot(weekday_ridership,
    ggplot2::aes(x = weekday, y = mean_ride_starts)) +
  ggplot2::geom_col(width = 0.65, fill = "#2166ac") +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f", mean_ride_starts)),
    vjust = -0.55, size = 3.6) +
  ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.10))) +
  ggplot2::labs(x = NULL, y = "Average daily ride starts per station") +
  ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank())

.weekday_out <- file.path(.weekday_root, "plots", "weekdayridershipplot.png")
dir.create(dirname(.weekday_out), recursive = TRUE, showWarnings = FALSE)
ggplot2::ggsave(.weekday_out, weekday_ridership_plot, device = ragg::agg_png,
  width = 8, height = 4.5, units = "in", dpi = 240, bg = "white")
message("Saved plot: ", .weekday_out)
