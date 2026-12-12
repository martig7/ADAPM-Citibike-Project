# Run from the project directory with Rscript plots.R or source("plots.R").
# Writes plots/citibike_mean_ridership.png. The local Census basemap needs no API key.
# To initialize from downloaded Census files, use --boundaries-zip=PATH and
# --water-dir=DIR. Otherwise, the public archives are downloaded once.

plots_root <- function() {
  script <- tryCatch(sys.frame(1L)$ofile, error = function(e) NULL)
  if (is.null(script)) {
    script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
  }
  if (length(script)) dirname(normalizePath(script[[1L]], mustWork = TRUE)) else getwd()
}

load_station_means <- function(root) {
  processed <- file.path(root, "processed_data")
  trips_path <- file.path(processed, "trips.csv")
  stations_path <- file.path(processed, "stations.csv")
  if (!file.exists(trips_path)) {
    stop('Run source("data_processing.R") to build the daily trip counts first.')
  }

  trips <- data.table::fread(
    trips_path, select = c("station", "date", "ride_count"),
    colClasses = list(character = "station")
  )
  # Include zero-ride days in the processed panel, but not days outside each
  # station's observed span. Each record counts starts, not arrivals.
  means <- trips[, .(mean_ridership = mean(ride_count), days_observed = .N), by = station]
  raw_path <- file.path(root, "citibike_2025", "citibike_trips_2025.csv")
  stations <- if (file.exists(stations_path)) {
    data.table::fread(stations_path, colClasses = list(character = "station"))
  }
  cache_is_current <- !is.null(stations) &&
    all(c("station", "latitude", "longitude") %in% names(stations)) &&
    !anyDuplicated(stations$station) && setequal(stations$station, means$station) &&
    (!file.exists(raw_path) || file.mtime(stations_path) >= file.mtime(raw_path))
  if (!cache_is_current) {
    if (!file.exists(raw_path)) stop("Missing trip CSV for recovering station coordinates: ", raw_path)
    message("Recovering station coordinates from the trip CSV. This is cached for later runs.")
    processing <- new.env()
    source(file.path(root, "data_processing.R"), local = processing)
    stations <- processing$summarize_station_departures(raw_path)$stations
    stopifnot(setequal(stations$station, means$station))
    data.table::fwrite(stations, stations_path)
  }

  means <- merge(means, stations, by = "station", all.x = TRUE)
  means[, has_location := is.finite(latitude) & is.finite(longitude) &
    abs(latitude) <= 90 & abs(longitude) <= 180 & !(latitude == 0 & longitude == 0)]
  attr(means, "date_range") <- range(as.Date(trips$date))
  means
}

county_basemap_url <- paste0(
  "https://www2.census.gov/geo/tiger/GENZ2025/shp/",
  "cb_2025_us_county_500k.zip"
)
water_basemap_url <- "https://www2.census.gov/geo/tiger/TIGER2025/AREAWATER/"
basemap_cache <- function(root) file.path(root, "map_data", "nyc_area_counties_2025.gpkg")

load_county_basemap <- function(root, zip_path = "") {
  cache <- basemap_cache(root)
  layer <- "nyc_area_counties_2025"
  if (file.exists(cache)) return(sf::st_read(cache, layer = layer, quiet = TRUE))
  dir.create(dirname(cache), recursive = TRUE, showWarnings = FALSE)

  scratch <- tempfile("citibike_counties_")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  if (!nzchar(zip_path)) {
    zip_path <- file.path(scratch, "cb_2025_us_county_500k.zip")
    downloaded <- tryCatch(
      utils::download.file(county_basemap_url, zip_path, mode = "wb") == 0L,
      error = function(e) FALSE
    )
    if (!downloaded) stop(
      "Download the public Census ZIP from ", county_basemap_url,
      ' and rerun with --boundaries-zip="path/to/the.zip". No key is required.'
    )
  }
  if (!file.exists(zip_path)) stop("County boundary archive not found: ", zip_path)
  utils::unzip(zip_path, exdir = scratch)
  counties <- sf::st_read(file.path(scratch, "cb_2025_us_county_500k.shp"), quiet = TRUE)
  metro_fips <- c(
    "34003", "34013", "34017", "34023", "34031", "34039",
    "36005", "36047", "36059", "36061", "36081", "36085", "36119"
  )
  metro <- counties[counties$GEOID %in% metro_fips, c("GEOID", "NAME")]
  stopifnot(nrow(metro) == length(metro_fips))
  metro <- sf::st_make_valid(sf::st_transform(metro, 32618))
  sf::st_write(metro, cache, layer = layer, quiet = TRUE)
  metro
}

load_water_basemap <- function(root, water_dir = "") {
  cache <- basemap_cache(root)
  layer <- "regional_water"
  if (file.exists(cache) && layer %in% sf::st_layers(cache)$name) {
    return(sf::st_read(cache, layer = layer, quiet = TRUE))
  }
  fips <- c("34003", "34017", "34039", "36005", "36047", "36061", "36081", "36085", "36119")
  scratch <- tempfile("citibike_water_")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  water_by_county <- lapply(fips, function(code) {
    stem <- sprintf("tl_2025_%s_areawater", code)
    zip_name <- paste0(stem, ".zip")
    archive <- file.path(if (nzchar(water_dir)) water_dir else scratch, zip_name)
    if (!nzchar(water_dir)) {
      ok <- tryCatch(utils::download.file(paste0(water_basemap_url, zip_name),
        archive, mode = "wb") == 0L, error = function(e) FALSE)
      if (!ok) stop("Download the Area Hydrography ZIPs from ", water_basemap_url,
        ' and rerun with --water-dir="path/to/the/downloads".')
    }
    if (!file.exists(archive)) stop("Water boundary archive not found: ", archive)
    utils::unzip(archive, exdir = scratch)
    shapes <- sf::st_read(file.path(scratch, paste0(stem, ".shp")), quiet = TRUE)
    geom <- sf::st_make_valid(sf::st_geometry(sf::st_transform(shapes, 32618)))
    geom[as.numeric(sf::st_area(geom)) >= 15000]
  })
  water <- sf::st_sf(geometry = sf::st_simplify(sf::st_union(do.call(c, water_by_county)),
    dTolerance = 12, preserveTopology = TRUE))
  sf::st_write(water, cache, layer = layer, quiet = TRUE)
  water
}

make_ridership_map <- function(means, counties, waterways, aspect) {
  # The source contains three LA Metro demo IDs, not NYC Citi Bike stations.
  network <- means[!startsWith(station, "LA Metro Demo ")]
  stations <- network[has_location == TRUE][order(mean_ridership)]
  if (!nrow(stations)) stop("No stations have usable coordinates.")
  missing <- nrow(network) - nrow(stations)
  if (missing) warning(missing, " station(s) cannot be mapped because coordinates are missing.")

  bins <- c(0, 10, 25, 50, 100, 200, 300, Inf)
  labels <- c("Under 10", "10 to <25", "25 to <50", "50 to <100",
              "100 to <200", "200 to <300", "300 or more")
  colors <- setNames(viridisLite::viridis(length(labels), begin = 0.09, end = 0.96), labels)
  stations[, ridership_band := cut(mean_ridership, bins, right = FALSE, labels = labels)]
  points <- sf::st_transform(
    sf::st_as_sf(stations, coords = c("longitude", "latitude"), crs = 4326), 32618
  )
  bbox <- sf::st_bbox(points)
  x_center <- mean(bbox[c("xmin", "xmax")])
  y_center <- mean(bbox[c("ymin", "ymax")])
  y_span <- max(bbox[["ymax"]] - bbox[["ymin"]] + 2600,
                (bbox[["xmax"]] - bbox[["xmin"]] + 2600) / aspect)
  xlim <- x_center + c(-0.5, 0.5) * y_span * aspect
  ylim <- y_center + c(-0.5, 0.5) * y_span

  names_df <- data.frame(
    label = c("NEW JERSEY", "MANHATTAN", "BRONX", "QUEENS", "BROOKLYN", "STATEN ISLAND", "UPPER BAY"),
    lon = c(-74.134, -74.080, -73.856, -73.797, -73.901, -74.130, -74.049),
    lat = c(40.807, 40.766, 40.873, 40.737, 40.642, 40.626, 40.663)
  )
  place_labels <- sf::st_transform(
    sf::st_as_sf(names_df, coords = c("lon", "lat"), crs = 4326), 32618
  )
  manhattan_leader <- sf::st_transform(sf::st_sfc(sf::st_linestring(
    rbind(c(-74.057, 40.7656), c(-74.036, 40.7656), c(-73.997, 40.7590))), crs = 4326), 32618)

  water <- "#e2ebf2"
  scale_x <- xlim[2] - 6650
  scale_y <- ylim[1] + 1300
  plot <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = counties, fill = "#f9f8f3", color = "#abbac3", linewidth = 0.29) +
    ggplot2::geom_sf(data = waterways, fill = water, color = "#b9c9d2", linewidth = 0.16) +
    ggplot2::geom_sf(data = manhattan_leader, color = "#647e8b", linewidth = 0.25) +
    ggplot2::geom_sf_text(data = place_labels, ggplot2::aes(label = label),
      color = "#526875", size = 3.1, fontface = "bold") +
    ggplot2::geom_sf(data = points, ggplot2::aes(fill = ridership_band),
      shape = 21, size = 1.65, stroke = 0.21, color = "#25374a") +
    ggplot2::scale_fill_manual(name = "Mean daily ride starts", values = colors, drop = FALSE,
      guide = ggplot2::guide_legend(override.aes = list(size = 3))) +
    ggplot2::annotate("segment", x = scale_x, xend = scale_x + 5000,
      y = scale_y, yend = scale_y, linewidth = 0.55, color = "#435461") +
    ggplot2::annotate("segment", x = c(scale_x, scale_x + 5000), xend = c(scale_x, scale_x + 5000),
      y = scale_y - 140, yend = scale_y + 140, linewidth = 0.55, color = "#435461") +
    ggplot2::annotate("text", x = scale_x + 2500, y = scale_y + 470,
      label = "5 km", size = 3.2, color = "#435461") +
    ggplot2::coord_sf(crs = sf::st_crs(32618), xlim = xlim, ylim = ylim,
      expand = FALSE, datum = NA) +
    ggplot2::theme_void() +
    ggplot2::theme(
      panel.background = ggplot2::element_rect(fill = water, color = NA),
      plot.margin = ggplot2::margin(0, 0, 0, 0),
      legend.position = "inside",
      legend.position.inside = c(0.025, 0.975),
      legend.justification = c(0, 1),
      legend.background = ggplot2::element_rect(fill = "white", color = "grey75", linewidth = 0.3),
      legend.margin = ggplot2::margin(6, 8, 6, 7),
      legend.key.height = grid::unit(4.5, "mm"),
      legend.title = ggplot2::element_text(size = 10),
      legend.text = ggplot2::element_text(size = 9)
    )
  list(plot = plot, n = nrow(stations), points = points)
}

save_ridership_map <- function(map, path, map_width, map_height) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(path, map$plot, device = ragg::agg_png,
    width = map_width, height = map_height, units = "in", dpi = 240, bg = "white")
}

packages <- c("data.table", "sf", "ggplot2", "viridisLite", "ragg")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Install required R packages: ", paste(missing_packages, collapse = ", "))
}

.plots_root <- plots_root()
.zip_arg <- grep("^--boundaries-zip=", commandArgs(trailingOnly = TRUE), value = TRUE)
.counties_zip <- if (length(.zip_arg)) sub("^--boundaries-zip=", "", .zip_arg[[1L]]) else ""
.water_arg <- grep("^--water-dir=", commandArgs(trailingOnly = TRUE), value = TRUE)
.water_dir <- if (length(.water_arg)) sub("^--water-dir=", "", .water_arg[[1L]]) else ""
.map_width <- 10.336
.map_height <- 8.388
station_mean_ridership <- load_station_means(.plots_root)
.census_counties <- load_county_basemap(.plots_root, .counties_zip)
.census_waterways <- load_water_basemap(.plots_root, .water_dir)
citibike_ridership_map <- make_ridership_map(
  station_mean_ridership, .census_counties, .census_waterways,
  aspect = .map_width / .map_height
)
.map_path <- file.path(.plots_root, "plots", "citibike_mean_ridership.png")
save_ridership_map(citibike_ridership_map, .map_path, .map_width, .map_height)
message("Saved map: ", .map_path)
