# From the project root in RStudio or Positron:
# source("data/citibike_2025/load_citibike_2025.R")
#
# From a terminal:
# Rscript --vanilla data/citibike_2025/load_citibike_2025.R

.citibike_script <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
if (is.null(.citibike_script)) {
  .citibike_script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
}
.citibike_dir <- if (length(.citibike_script)) {
  dirname(normalizePath(.citibike_script[[1L]], mustWork = TRUE))
} else {
  "data/citibike_2025"
}

load_citibike_2025 <- function(
    path = file.path(.citibike_dir, "citibike_trips_2025.csv"),
    nrows = Inf
) {
  if (!requireNamespace("data.table", quietly = TRUE)) {
    stop('Install data.table with install.packages("data.table").')
  }
  if (!file.exists(path)) {
    stop("Combined CSV not found at ", path, ". Run build_citibike_2025.py first.")
  }

  # Keep station IDs as strings and timestamps as published local wall-clock text.
  # This preserves fractional seconds and leaves DST handling to the analysis.
  text_columns <- c(
    "ride_id", "rideable_type", "started_at", "ended_at", "start_station_name",
    "start_station_id", "end_station_name", "end_station_id", "member_casual",
    "source_system", "source_month"
  )
  coord_columns <- c("start_lat", "start_lng", "end_lat", "end_lng")
  data.table::fread(
    path,
    nrows = nrows,
    colClasses = list(character = text_columns, numeric = coord_columns),
    encoding = "UTF-8",
    na.strings = "",
    strip.white = FALSE
  )
}

trips_2025 <- load_citibike_2025()
trip_counts_2025 <- trips_2025[, list(rows = .N), by = c("source_system", "source_month")]
archive_manifest_2025 <- data.table::fread(file.path(.citibike_dir, "archive_manifest.csv"))

stopifnot(
  nrow(archive_manifest_2025) == 24L,
  nrow(trip_counts_2025) == 24L,
  identical(
    trip_counts_2025[order(source_system, source_month), list(source_system, source_month, rows)],
    archive_manifest_2025[order(source_system, source_month), list(source_system, source_month, rows)]
  )
)
cat(sprintf("Loaded %s trips with %d columns. Row counts match all 24 source archives.\n",
            format(nrow(trips_2025), big.mark = ",", scientific = FALSE), ncol(trips_2025)))
print(trips_2025[, list(rows = .N), by = "source_system"])
