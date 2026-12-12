# Run from the project folder: Rscript weatherridershipplots.R
# Writes two PNGs to plots/ using the processed Citi Bike and weather tables.

packages <- c("data.table", "ggplot2", "ragg")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Install required R packages: ", paste(missing_packages, collapse = ", "))
}

.weather_plot_script <- tryCatch(sys.frame(1L)$ofile, error = function(e) NULL)
if (is.null(.weather_plot_script)) {
  .weather_plot_script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
}
.weather_plot_root <- if (length(.weather_plot_script)) {
  dirname(normalizePath(.weather_plot_script[[1L]], mustWork = TRUE))
} else getwd()

load_daily_weather_ridership <- function(root) {
  processed <- file.path(root, "processed_data")
  trip_path <- file.path(processed, "trips.csv")
  weather_path <- file.path(processed, "weather.csv")
  if (!all(file.exists(c(trip_path, weather_path)))) {
    stop('Run source("data_processing.R") to build the daily trip and weather tables.')
  }

  trips <- data.table::fread(trip_path, select = c("date", "station", "ride_count"),
    colClasses = list(character = "station"))
  # Match the other charts and keep zero-ride station-days in the denominator.
  trips <- trips[!startsWith(station, "LA Metro Demo ")]
  daily <- trips[, .(mean_ride_starts = mean(ride_count), stations = .N), by = date]
  daily[, date := as.Date(date)]

  # The weather loader defines the temperature midpoint as (daily low + high)/2.
  weather <- data.table::fread(weather_path,
    select = c("date", "temperature_midrange_c", "precipitation_mm"))
  weather[, date := as.Date(date)]
  if (anyDuplicated(weather$date)) stop("The weather table has duplicate dates.")
  joined <- merge(daily, weather, by = "date", all.x = TRUE)
  if (!nrow(joined) || anyNA(joined)) stop("No data or missing values after joining by date.")
  joined
}

make_weather_time_plot <- function(daily) {
  labels <- c("Temperature midpoint (\u00b0C)", "Mean ride starts per station")
  series <- data.table::melt(daily, id.vars = "date",
    measure.vars = c("temperature_midrange_c", "mean_ride_starts"),
    variable.name = "series")
  series[, series := factor(series,
    levels = c("temperature_midrange_c", "mean_ride_starts"), labels = labels)]
  months <- seq(as.Date(format(min(daily$date), "%Y-%m-01")), max(daily$date), by = "2 months")
  ggplot2::ggplot(series, ggplot2::aes(date, value, color = series)) +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::facet_wrap(ggplot2::vars(series), ncol = 1, scales = "free_y", strip.position = "left") +
    ggplot2::scale_x_date(breaks = months, date_labels = "%b") +
    ggplot2::scale_color_manual(values = setNames(c("#b5522e", "#2166ac"), labels), guide = "none") +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(strip.placement = "outside", strip.text.y.left = ggplot2::element_text(angle = 90),
      panel.spacing = grid::unit(0.75, "lines"), panel.grid.minor = ggplot2::element_blank())
}

make_precipitation_scatter <- function(daily) {
  # Each point is one date. Trace precipitation stays at the recorded 0 mm.
  ggplot2::ggplot(daily, ggplot2::aes(precipitation_mm, mean_ride_starts)) +
    ggplot2::geom_point(color = "#2166ac", alpha = 0.42, size = 2) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(x = "Daily precipitation (mm)", y = "Mean ride starts per station") +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}

weather_ridership_daily <- load_daily_weather_ridership(.weather_plot_root)
temperature_ridership_plot <- make_weather_time_plot(weather_ridership_daily)
precipitation_ridership_plot <- make_precipitation_scatter(weather_ridership_daily)
.weather_plot_out <- file.path(.weather_plot_root, "plots")
dir.create(.weather_plot_out, recursive = TRUE, showWarnings = FALSE)
ggplot2::ggsave(file.path(.weather_plot_out, "temperature_ridership_over_time.png"),
  temperature_ridership_plot, device = ragg::agg_png, width = 8.5, height = 5.5,
  units = "in", dpi = 240, bg = "white")
ggplot2::ggsave(file.path(.weather_plot_out, "precipitation_ridership_scatter.png"),
  precipitation_ridership_plot, device = ragg::agg_png, width = 8, height = 4.5,
  units = "in", dpi = 240, bg = "white")
message("Saved the temperature time series and precipitation scatter to ", .weather_plot_out)
