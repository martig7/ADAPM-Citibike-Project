# Run from the project folder: Rscript lodesridershipplots.R
# Writes one PNG each for nearby LODES origins and destinations vs. ridership.

packages <- c("data.table", "ggplot2", "ragg", "scales")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Install required R packages: ", paste(missing_packages, collapse = ", "))
}

.lodes_plot_script <- tryCatch(sys.frame(1L)$ofile, error = function(e) NULL)
if (is.null(.lodes_plot_script)) {
  .lodes_plot_script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
}
.lodes_plot_root <- if (length(.lodes_plot_script)) {
  dirname(normalizePath(.lodes_plot_script[[1L]], mustWork = TRUE))
} else getwd()

load_station_lodes_ridership <- function(root) {
  paths <- file.path(root, "processed_data", c("trips.csv", "lodes.csv"))
  if (!all(file.exists(paths))) stop('Run source("data_processing.R") to build the input tables.')

  trips <- data.table::fread(paths[1L], select = c("station", "ride_count"),
    colClasses = list(character = "station"))
  lodes <- data.table::fread(paths[2L], colClasses = list(character = "station"))
  if (anyDuplicated(lodes$station)) stop("The LODES table has duplicate station IDs.")

  # Match the other figures and include zero-count days in each station's mean.
  station_means <- trips[!startsWith(station, "LA Metro Demo "),
    .(mean_ride_starts = mean(ride_count), station_days = .N), by = station]
  joined <- merge(station_means, lodes, by = "station", all.x = TRUE)
  present <- stats::complete.cases(joined)
  if (any(!present)) warning(sum(!present), " stations with missing values excluded from both plots.")
  joined <- joined[present]
  if (!nrow(joined)) stop("No stations matched to valid LODES counts.")
  joined
}

make_lodes_scatter <- function(stations, count, x_label, transform = "identity", breaks = ggplot2::waiver()) {
  ggplot2::ggplot(stations, ggplot2::aes(x = .data[[count]], y = mean_ride_starts)) +
    ggplot2::geom_point(color = "#2166ac", alpha = 0.34, size = 1.55) +
    ggplot2::scale_x_continuous(transform = transform, breaks = breaks,
      labels = scales::label_number(scale_cut = scales::cut_short_scale())) +
    ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0.01, 0.05))) +
    ggplot2::labs(x = x_label, y = "Average daily ride starts per station") +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}

station_lodes_ridership <- load_station_lodes_ridership(.lodes_plot_root)
origins_ridership_plot <- make_lodes_scatter(station_lodes_ridership, "origin_count",
  "LODES job origins within 500 m")
# Job destinations have a long upper tail. Square-root scaling expands the
# lower range, retains zero, and leaves tick labels in the original job units.
destinations_ridership_plot <- make_lodes_scatter(station_lodes_ridership, "destination_count",
  "LODES job destinations within 500 m (square-root scale)", transform = "sqrt",
  breaks = c(0, 2500, 10000, 25000, 50000, 100000, 200000, 300000))

.lodes_plot_out <- file.path(.lodes_plot_root, "plots")
dir.create(.lodes_plot_out, recursive = TRUE, showWarnings = FALSE)
for (file_name in c("origins_ridership_scatter", "destinations_ridership_scatter")) {
  plot <- if (file_name == "origins_ridership_scatter") origins_ridership_plot else destinations_ridership_plot
  ggplot2::ggsave(file.path(.lodes_plot_out, paste0(file_name, ".png")), plot,
    device = ragg::agg_png, width = 8, height = 4.5, units = "in", dpi = 240, bg = "white")
}
message("Saved both LODES ridership scatterplots to ", .lodes_plot_out)
