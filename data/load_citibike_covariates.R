# From the project root: source("data/load_citibike_covariates.R")
# Rebuild both CSVs from the saved originals:
# Rscript --vanilla data/load_citibike_covariates.R --build

if (!requireNamespace("data.table", quietly = TRUE)) {
  stop('Install data.table with install.packages("data.table").')
}
library(data.table)

.covariate_script <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
if (is.null(.covariate_script)) {
  .covariate_script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
}
.covariate_root <- if (length(.covariate_script)) {
  dirname(normalizePath(.covariate_script[[1L]], mustWork = TRUE))
} else {
  getwd()
}

read_covariate_gzip <- function(path, ...) {
  # Use base R decompression so loading doesn't depend on R.utils.
  scratch <- tempfile(fileext = ".csv")
  on.exit(unlink(scratch), add = TRUE)
  input <- gzfile(path, "rb")
  tryCatch({
    output <- file(scratch, "wb")
    tryCatch(
      repeat {
        bytes <- readBin(input, "raw", n = 1024L * 1024L)
        if (!length(bytes)) break
        writeBin(bytes, output)
      },
      finally = close(output)
    )
  }, finally = close(input))
  fread(scratch, ...)
}

build_lodes_blocks <- function(raw) {
  build_state <- function(state) {
    state_id <- c(ny = "36", nj = "34")[[state]]
    geo_fields <- c(
      "tabblk2020", "stusps", "cty", "ctyname", "trct", "bgrp",
      "stplc", "stplcname", "blklatdd", "blklondd"
    )
    geography <- read_covariate_gzip(
      file.path(raw, paste0(state, "_xwalk.csv.gz")),
      select = geo_fields,
      colClasses = list(character = geo_fields[1:8]),
      encoding = "UTF-8"
    )
    setnames(
      geography, geo_fields,
      c("geoid", "state", "county_fips", "county", "tract_geoid", "block_group_geoid",
        "place_fips", "place", "latitude", "longitude")
    )
    stopifnot(
      nrow(geography) > 0L, !anyDuplicated(geography$geoid),
      all(grepl("^[0-9]{15}$", geography$geoid)),
      all(startsWith(geography$geoid, state_id)),
      all(startsWith(geography$county_fips, state_id))
    )

    for (kind in c("wac", "rac")) {
      source_key <- if (kind == "wac") "w_geocode" else "h_geocode"
      total_name <- if (kind == "wac") "jobs_at_workplace" else "jobs_by_worker_residence"
      filename <- sprintf("%s_%s_S000_JT00_2024.csv.gz", state, kind)
      jobs <- read_covariate_gzip(
        file.path(raw, filename),
        colClasses = list(character = c(source_key, "createdate"))
      )
      setnames(jobs, c(source_key, "C000"), c("geoid", total_name))
      detail <- setdiff(names(jobs), c("geoid", total_name))
      setnames(jobs, detail, paste0(kind, "_", tolower(detail)))
      stopifnot(
        nrow(jobs) > 0L, !anyDuplicated(jobs$geoid),
        all(jobs$geoid %chin% geography$geoid), all(jobs[[total_name]] > 0)
      )
      before <- nrow(geography)
      geography <- merge(geography, jobs, by = "geoid", all.x = TRUE, sort = FALSE)
      stopifnot(
        nrow(geography) == before,
        sum(!is.na(geography[[total_name]])) == nrow(jobs),
        sum(geography[[total_name]], na.rm = TRUE) == sum(jobs[[total_name]])
      )
    }
    geography
  }

  x <- rbindlist(lapply(c("ny", "nj"), build_state), use.names = TRUE)
  x[, `:=`(
    data_year = 2024L,
    service_area = fcase(
      county_fips %chin% c("36005", "36047", "36061", "36081", "36085"), "NYC",
      county_fips == "34017", "Hudson County, NJ",
      default = "Other"
    ),
    wac_present = !is.na(jobs_at_workplace),
    rac_present = !is.na(jobs_by_worker_residence)
  )]
  setcolorder(x, c(
    "geoid", "data_year", "state", "county_fips", "county", "service_area",
    "tract_geoid", "block_group_geoid", "place_fips", "place", "latitude",
    "longitude", "jobs_at_workplace", "jobs_by_worker_residence",
    "wac_present", "rac_present"
  ))
  setorder(x, geoid)
  x
}

weather_date_check <- function(x) {
  expected <- as.IDate(seq(as.Date("2025-01-01"), as.Date("2025-12-31"), by = "day"))
  stopifnot(
    nrow(x) == length(expected), identical(x$date, expected),
    all(x$station_id == "USW00094728"),
    !anyNA(x[, .(temperature_min_c, temperature_max_c, precipitation_mm, snowfall_mm,
                 wind_avg_m_s)]),
    all(x$temperature_max_c >= x$temperature_min_c),
    all(x$precipitation_mm >= 0), all(x$snowfall_mm >= 0)
  )
}

build_central_park_weather <- function(path) {
  x <- fread(path, na.strings = "", colClasses = list(character = c("STATION", "DATE", "PGTM")))
  codes <- c(
    STATION = "station_id", DATE = "date",
    TMIN = "temperature_min_c", TMAX = "temperature_max_c",
    PRCP = "precipitation_mm", SNOW = "snowfall_mm", SNWD = "snow_depth_mm",
    AWND = "wind_avg_m_s", WDF2 = "wind_fastest_2min_direction_deg",
    WDF5 = "wind_fastest_5sec_direction_deg", WSF2 = "wind_fastest_2min_m_s",
    WSF5 = "wind_fastest_5sec_m_s"
  )
  # Preserve every reported measurement and matching attribute. Trim only empty columns.
  empty <- names(x)[vapply(x, function(col) all(is.na(col) | col == ""), logical(1))]
  if (length(empty)) x[, (empty) := NULL]
  setnames(x, names(codes), unname(codes))
  setnames(x, names(x), tolower(names(x)))
  x[, `:=`(
    date = as.IDate(date),
    temperature_midrange_c = (temperature_min_c + temperature_max_c) / 2,
    precip_trace = startsWith(fcoalesce(prcp_attributes, ""), "T,"),
    snow_trace = startsWith(fcoalesce(snow_attributes, ""), "T,")
  )]
  setcolorder(x, c(
    "date", "station_id", "temperature_min_c", "temperature_max_c",
    "temperature_midrange_c", "precipitation_mm", "precip_trace",
    "snowfall_mm", "snow_trace", "snow_depth_mm", "wind_avg_m_s"
  ))
  setorder(x, date)
  weather_date_check(x)
  x
}

lodes_path <- file.path(.covariate_root, "lodes_2024", "lodes_ny_nj_blocks_2024.csv")
weather_path <- file.path(.covariate_root, "central_park_weather_2025", "central_park_daily_weather_2025.csv")

if ("--build" %in% commandArgs(trailingOnly = TRUE)) {
  lodes_built <- build_lodes_blocks(file.path(dirname(lodes_path), "raw"))
  weather_built <- build_central_park_weather(file.path(
    dirname(weather_path), "raw", "noaa_USW00094728_daily_summaries_2025.csv"
  ))
  fwrite(lodes_built, lodes_path, na = "")
  fwrite(weather_built, weather_path, na = "")
}

read_citibike_covariates <- function(lodes_file = lodes_path, weather_file = weather_path) {
  lodes_text <- c(
    "geoid", "county_fips", "tract_geoid", "block_group_geoid", "place_fips",
    "wac_createdate", "rac_createdate"
  )
  result <- list(
    lodes = fread(lodes_file, colClasses = list(character = lodes_text), encoding = "UTF-8"),
    weather = fread(weather_file, colClasses = list(character = c("station_id", "pgtm")))
  )
  result$weather[, date := as.IDate(date)]
  result
}

.covariates <- read_citibike_covariates()
lodes_2024 <- .covariates$lodes
central_park_weather_2025 <- .covariates$weather
rm(.covariates)

stopifnot(
  nrow(lodes_2024) > 0L,
  setequal(lodes_2024$state, c("NY", "NJ")),
  !anyDuplicated(lodes_2024$geoid),
  all(nchar(lodes_2024$geoid) == 15L),
  all(lodes_2024$data_year == 2024L),
  all(lodes_2024$wac_present == !is.na(lodes_2024$jobs_at_workplace)),
  all(lodes_2024$rac_present == !is.na(lodes_2024$jobs_by_worker_residence))
)
weather_date_check(central_park_weather_2025)
if (exists("lodes_built", inherits = FALSE) && "--build" %in% commandArgs(trailingOnly = TRUE)) {
  stopifnot(
    identical(lodes_built$geoid, lodes_2024$geoid),
    identical(lodes_built$jobs_at_workplace, lodes_2024$jobs_at_workplace),
    identical(lodes_built$jobs_by_worker_residence, lodes_2024$jobs_by_worker_residence)
  )
  rm(lodes_built, weather_built)
}
cat(sprintf(
  "Loaded %s LODES blocks (%s NYC; %s Hudson County, NJ) and %d Central Park weather days.\n",
  format(nrow(lodes_2024), big.mark = ","),
  format(lodes_2024[service_area == "NYC", .N], big.mark = ","),
  format(lodes_2024[service_area == "Hudson County, NJ", .N], big.mark = ","),
  nrow(central_park_weather_2025)
))
