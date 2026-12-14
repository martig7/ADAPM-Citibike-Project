# From the project root: source("data/data_processing.R")
# Force a rebuild: Rscript --vanilla data/data_processing.R --rebuild
# The first run writes three analysis CSVs to data/processed_data/.

# Analysis scripts and plot scripts are launched from the repository root.
.processing_root <- if (file.exists("data/data_processing.R")) "data" else "."
.processing_root <- normalizePath(.processing_root, mustWork = TRUE)

library(data.table)

.processing_dir <- file.path(.processing_root, "processed_data")
.processing_files <- setNames(
  file.path(.processing_dir, c("weather.csv", "trips.csv", "lodes.csv")),
  c("weather", "trips", "lodes")
)

make_weather_table <- function(path) {
  columns <- c("date", "temperature_min_c", "temperature_max_c",
               "temperature_midrange_c", "precipitation_mm")
  x <- fread(path, select = columns)
  x[, date := as.IDate(date)]
  setorder(x, date)
  stopifnot(
    identical(x$date, as.IDate(seq(as.Date("2025-01-01"), as.Date("2025-12-31"), by = "day"))),
    !anyNA(x)
  )
  x
}

summarize_station_departures <- function(path, chunk_size = 500000L, progress = TRUE) {
  if (!requireNamespace("readr", quietly = TRUE)) {
    stop('Install readr with install.packages("readr") to build the trip table.')
  }
  days <- list()
  locations <- list()
  audit <- c(rows_read = 0, outside_2025 = 0, missing_station = 0, counted = 0)
  next_report <- 5000000

  callback <- readr::SideEffectChunkCallback$new(function(chunk, pos) {
    problems <- readr::problems(chunk)
    if (nrow(problems)) stop("Trip CSV parse problem near input row ", pos, ".")

    i <- length(days) + 1L
    x <- as.data.table(chunk)
    setnames(x, "start_station_id", "station")
    x[, date := substr(started_at, 1L, 10L)]
    in_year <- !is.na(x$date) & x$date >= "2025-01-01" & x$date <= "2025-12-31"
    has_station <- !is.na(x$station) & nzchar(x$station)
    audit["rows_read"] <<- audit[["rows_read"]] + nrow(x)
    audit["outside_2025"] <<- audit[["outside_2025"]] + sum(!in_year)
    audit["missing_station"] <<- audit[["missing_station"]] + sum(in_year & !has_station)
    x <- x[in_year & has_station]
    audit["counted"] <<- audit[["counted"]] + nrow(x)
    days[[i]] <<- x[, .(ride_count = .N), by = .(date, station)]

    # Modal coordinate bin limits the effect of GPS jitter and isolated bad fixes.
    # Use the mean of the observed points inside the winning bin at full precision.
    positions <- x[
      is.finite(start_lat) & is.finite(start_lng) &
        between(start_lat, -90, 90) & between(start_lng, -180, 180) &
        !(start_lat == 0 & start_lng == 0)
    ]
    locations[[i]] <<- positions[, .(
      n = .N, latitude_sum = sum(start_lat), longitude_sum = sum(start_lng)
    ), by = .(station, lat_bin = round(start_lat, 4L), lng_bin = round(start_lng, 4L))]

    if (progress && audit[["rows_read"]] >= next_report) {
      cat(sprintf("Read %s trip rows.\n", format(audit[["rows_read"]], big.mark = ",")))
      flush.console()
      next_report <<- next_report + 5000000
    }
  })

  invisible(readr::read_csv_chunked(
    path, callback = callback, chunk_size = chunk_size, progress = FALSE,
    na = "", col_types = readr::cols_only(
      started_at = readr::col_character(), start_station_id = readr::col_character(),
      start_lat = readr::col_double(), start_lng = readr::col_double()
    )
  ))
  if (!audit[["counted"]]) stop("No 2025 departures with a start station ID.")
  stopifnot(audit[["rows_read"]] == sum(audit[c("outside_2025", "missing_station", "counted")]))

  counts <- rbindlist(days)[, .(ride_count = sum(ride_count)), by = .(date, station)]
  counts[, date := as.IDate(date)]
  stopifnot(!anyNA(counts$date), sum(counts$ride_count) == audit[["counted"]])

  # Add dates with no recorded departures only inside each station's observed
  # span. This avoids assigning zeros before its first or after its last ride.
  station_dates <- counts[, .(date = as.IDate(seq(min(date), max(date), by = "day"))), by = station]
  trips <- merge(station_dates, counts, by = c("date", "station"), all.x = TRUE, sort = FALSE)
  trips[is.na(ride_count), ride_count := 0L]
  trips[, is_weekend := as.POSIXlt(date, tz = "UTC")$wday %in% c(0L, 6L)]
  setcolorder(trips, c("date", "station", "ride_count", "is_weekend"))
  setorder(trips, date, station)
  stopifnot(sum(trips$ride_count) == audit[["counted"]])

  all_stations <- unique(trips[, .(station)])
  bins <- rbindlist(locations)[, .(
    n = sum(n), latitude_sum = sum(latitude_sum), longitude_sum = sum(longitude_sum)
  ), by = .(station, lat_bin, lng_bin)]
  setorderv(bins, c("station", "n", "lat_bin", "lng_bin"), c(1L, -1L, 1L, 1L))
  winning <- bins[!duplicated(station), .(
    station, latitude = latitude_sum / n, longitude = longitude_sum / n
  )]
  stations <- merge(all_stations, winning, by = "station", all.x = TRUE)
  list(trips = trips, stations = stations, audit = audit)
}

match_lodes_to_stations <- function(stations, blocks, radius_m = 500) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop('Install sf with install.packages("sf") to build station LODES counts.')
  }
  stopifnot(!anyDuplicated(stations$station))
  matched <- stations[, .(station, origin_count = NA_real_, destination_count = NA_real_)]
  located <- which(is.finite(stations$latitude) & is.finite(stations$longitude))
  if (!length(located)) return(matched)
  active_blocks <- blocks[
    is.finite(latitude) & is.finite(longitude) &
      (!is.na(jobs_by_worker_residence) | !is.na(jobs_at_workplace))
  ]
  if (!nrow(active_blocks)) {
    matched[located, `:=`(origin_count = 0, destination_count = 0)]
    return(matched)
  }

  # Census block internal points represent the entire block. Origins are RAC
  # job totals by worker residence. Destinations are WAC totals by workplace.
  # Sum the two margins independently, not as observed trips or OD pairs.
  station_points <- sf::st_as_sf(stations[located], coords = c("longitude", "latitude"), crs = 4326)
  block_points <- sf::st_as_sf(active_blocks, coords = c("longitude", "latitude"), crs = 4326)
  old_s2 <- sf::sf_use_s2()
  if (!old_s2) {
    suppressMessages(sf::sf_use_s2(TRUE))
    on.exit(suppressMessages(sf::sf_use_s2(old_s2)), add = TRUE)
  }
  nearby <- sf::st_is_within_distance(station_points, block_points, dist = radius_m)
  matched[located, `:=`(
    origin_count = vapply(nearby, function(indices) {
      sum(active_blocks$jobs_by_worker_residence[indices], na.rm = TRUE)
    }, numeric(1)),
    destination_count = vapply(nearby, function(indices) {
      sum(active_blocks$jobs_at_workplace[indices], na.rm = TRUE)
    }, numeric(1))
  )]
  matched
}

build_citibike_tables <- function(root = .processing_root, outputs = .processing_files) {
  weather <- make_weather_table(file.path(
    root, "central_park_weather_2025", "central_park_daily_weather_2025.csv"
  ))
  block_path <- file.path(root, "lodes_2024", "lodes_ny_nj_blocks_2024.csv")
  station_data <- summarize_station_departures(file.path(
    root, "citibike_2025", "citibike_trips_2025.csv"
  ))
  if (file.exists(block_path)) {
    cat("Matching census blocks within 500 m of departure stations.\n")
    blocks <- fread(block_path, select = c("latitude", "longitude",
                                           "jobs_by_worker_residence", "jobs_at_workplace"))
    lodes <- match_lodes_to_stations(station_data$stations, blocks)
  } else {
    # A clone includes the station coordinates and their 500 m counts.
    saved <- fread(file.path(root, "processed_data", "stations.csv"), colClasses=c(station="character"))
    lodes <- fread(outputs[["lodes"]], colClasses=c(station="character"))
    if (!isTRUE(all.equal(saved, station_data$stations, tolerance=1e-9, check.attributes=FALSE))) {
      stop("Station locations changed. Restore ", block_path, " to recompute LODES counts.")
    }
    message("Reusing LODES counts for matching station locations.")
  }
  stopifnot(identical(lodes$station, station_data$stations$station))

  dir.create(dirname(outputs[["weather"]]), recursive = TRUE, showWarnings = FALSE)
  fwrite(weather, outputs[["weather"]], na = "")
  fwrite(station_data$trips, outputs[["trips"]], na = "")
  if (file.exists(block_path)) {
    fwrite(lodes, outputs[["lodes"]], na = "")
    fwrite(station_data$stations, file.path(dirname(outputs[["lodes"]]), "stations.csv"), na = "")
  }
  print(station_data$audit)
  cat(sprintf("Stations without valid departure coordinates: %d\n", sum(is.na(lodes$origin_count))))
  invisible(NULL)
}

load_citibike_tables <- function(paths = .processing_files) {
  x <- list(
    weather = fread(paths[["weather"]]),
    trips = fread(paths[["trips"]], colClasses = list(character = "station")),
    lodes = fread(paths[["lodes"]], colClasses = list(character = "station"))
  )
  x$weather[, date := as.IDate(date)]
  x$trips[, date := as.IDate(date)]
  stopifnot(
    !anyDuplicated(x$weather$date),
    !anyDuplicated(x$trips, by = c("date", "station")),
    !anyDuplicated(x$lodes$station),
    all(x$trips$date %in% x$weather$date),
    setequal(x$trips$station, x$lodes$station)
  )
  x
}

# Prepare a reproducible sample for experiments that share the same predictors.
prepare_ridership_data <- function(n_stations = 300L, seed = 2025L, log_rolling = FALSE) {
  # Each row predicts departures on date t using rides from t-28 through t-1.
  # data_processing.R includes zero-ride days within each station's observed span.
  model_data <- trips_table[!startsWith(station, "LA Metro Demo "),
                            .(station, date, ride_count)]
  setorder(model_data, station, date)
  model_data[, rolling_4wk := frollmean(shift(ride_count), 28L, align = "right"),
             by = station]
  model_data <- model_data[!is.na(rolling_4wk)]

  model_data[weather_table, on = "date",
             `:=`(temperature_midrange_c = i.temperature_midrange_c,
                  precipitation_mm = i.precipitation_mm)]
  model_data <- model_data[!is.na(temperature_midrange_c) & !is.na(precipitation_mm)]
  model_data[lodes_table, on = "station",
             `:=`(origin_count = i.origin_count, destination_count = i.destination_count)]

  # Sample whole stations so each retains its complete eligible daily history.
  set.seed(seed)
  selected_stations <- sample(unique(model_data$station), n_stations, replace = FALSE)
  model_data <- model_data[station %in% selected_stations]
  model_data[, station := factor(station)]
  model_data[, day_of_week := factor(
    as.integer(format(date, "%u")), levels = 1:7,
    labels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
  )]

  # Estimate scaling from the selected station-days and keep the original columns.
  rolling_term <- "rolling_4wk"
  if (log_rolling) {
    model_data[, log_rolling_4wk := log1p(rolling_4wk)]
    rolling_term <- "log_rolling_4wk"
  }
  predictors <- c(rolling_term, "temperature_midrange_c", "precipitation_mm",
                  "origin_count", "destination_count")
  scaling <- data.table(
    predictor = predictors,
    center = vapply(model_data[, ..predictors], mean, numeric(1)),
    spread = vapply(model_data[, ..predictors], sd, numeric(1))
  )
  for (i in seq_along(predictors)) {
    x <- model_data[[predictors[i]]]
    model_data[, (paste0(predictors[i], "_z")) := (x - scaling$center[i]) / scaling$spread[i]]
  }

  station_log_means <- model_data[, .(mu = log(mean(ride_count) + 0.5)), by = station]
  setorder(station_log_means, station)
  list(model_data = model_data, scaling = scaling, selected_stations = selected_stations,
       station_log_means = station_log_means)
}

source(file.path(.processing_root, "restore_trip_table.R"))
restore_trip_table(.processing_files[["trips"]])

if (!all(file.exists(.processing_files)) || "--rebuild" %in% commandArgs(trailingOnly = TRUE)) {
  build_citibike_tables()
}
.citibike_tables <- load_citibike_tables()
weather_table <- .citibike_tables$weather
trips_table <- .citibike_tables$trips
lodes_table <- .citibike_tables$lodes
rm(.citibike_tables)
cat(sprintf(
  "Loaded %s weather days, %s station-days, and %s stations with LODES rows.\n",
  format(nrow(weather_table), big.mark = ","),
  format(nrow(trips_table), big.mark = ","),
  format(nrow(lodes_table), big.mark = ",")
))

# Run Rscript data/data_processing.R --test-2026 to rebuild the separate test inputs.
.test_dir <- file.path(.processing_root, "processed_data", "test_2026")

read_test_archive <- function(zip_path) {
  message("Reading ", basename(zip_path))
  parts <- unzip(zip_path, list=TRUE)$Name
  parts <- parts[grepl("\\.csv$", parts, ignore.case=TRUE) &
                   !grepl("(^|/)(__MACOSX|\\.)", parts)]
  stopifnot(length(parts)>0, !anyDuplicated(parts))
  staging <- tempfile("trips-")
  dir.create(staging)
  on.exit(unlink(staging,recursive=TRUE))
  counts <- lapply(parts, function(part) {
    file <- unzip(zip_path, files=part, exdir=staging, junkpaths=TRUE)
    stopifnot(length(file)==1, file.exists(file))
    x <- fread(file, select=c("started_at","start_station_id"),
               colClasses=list(character=c("started_at","start_station_id")),
               na.strings="", nThread=4L, showProgress=FALSE)
    unlink(file)
    stopifnot(ncol(x)==2L, nrow(x)>0L)
    x[, date := substr(started_at,1,10)]
    x[!is.na(start_station_id) & nzchar(start_station_id),
      .(ride_count=.N), by=.(station=start_station_id,date)]
  })
  rbindlist(counts)[, .(ride_count=sum(ride_count)), by=.(station,date)]
}

build_test_counts <- function(root=.processing_root) {
  weather <- fread(file.path(root,"central_park_weather_2026","raw",
                              "noaa_USW00094728_daily_summaries_2026.csv"),
                   select=c("STATION","DATE","TMIN","TMAX","PRCP"))
  stopifnot(all(weather$STATION=="USW00094728"), !anyDuplicated(weather$DATE))
  weather <- weather[complete.cases(TMIN,TMAX,PRCP) & substr(DATE,1,4)=="2026",
                     .(date=as.IDate(DATE),temperature_min_c=TMIN,temperature_max_c=TMAX,
                       temperature_midrange_c=(TMIN+TMAX)/2,precipitation_mm=PRCP)]
  stopifnot(nrow(weather)>0, all(weather$temperature_min_c<=weather$temperature_max_c),
            all(weather$precipitation_mm>=0))
  dir.create(.test_dir,recursive=TRUE,showWarnings=FALSE)
  fwrite(weather[order(date)],file.path(.test_dir,"weather_test.csv"))

  files <- list.files(file.path(root,"citibike_2026","raw"),
                      "^(JC-)?2026[0-9]{2}-citibike-tripdata(\\.csv)?\\.zip$",full.names=TRUE)
  stopifnot(length(files)>0)
  sources <- data.table(file=basename(files),system=ifelse(startsWith(basename(files),"JC-"),"JC","NYC"),
                        month=substr(sub("^JC-","",basename(files)),1,6))
  stopifnot(!anyDuplicated(sources,by=c("system","month")))
  chunks <- lapply(files,read_test_archive)
  sources[, departures_with_id := vapply(chunks,function(x) sum(x$ride_count),numeric(1))]
  fwrite(sources,file.path(.test_dir,"archives.csv"))
  # Use the start date, since some rides cross month boundaries. Require the
  # corresponding monthly archive even when a few trips spill into a gap.
  counts <- rbindlist(chunks)[,.(ride_count=sum(ride_count)),by=.(station,date)]
  counts[, date:=as.IDate(date)]
  counts[, system:=ifelse(grepl("^(JC|HB)",station),"JC","NYC")]
  counts[, month:=format(date,"%Y%m")]
  counts <- counts[sources,on=.(system,month),nomatch=0L,
                   .(station,date,ride_count,system)]
  # Build a calendar only for covered months. Missing system-wide days are
  # gaps, never inferred as zero ridership. Fill zeros inside station spans.
  calendar <- unique(counts[,.(system,date)])[order(system,date)]
  calendar[, block:=cumsum(c(TRUE,diff(as.integer(date))!=1L)),by=system]
  counts[calendar,on=.(system,date),block:=i.block]
  spans <- counts[,.(first=min(date),last=max(date)),by=.(station,system,block)]
  spans[station %in% trips_table[date==as.IDate("2025-12-31"),station] &
        block==1L & system %in% calendar[date==as.IDate("2026-01-01"),system],
        first:=as.IDate("2026-01-01")]
  trips <- spans[,.(date=as.IDate(seq(first,last,by="day"))),by=.(station,block)]
  trips[counts,on=.(station,date),ride_count:=i.ride_count]
  trips[is.na(ride_count),ride_count:=0L]
  trips[,block:=NULL]
  trips[,is_weekend:=as.integer(format(date,"%u"))>=6]
  stopifnot(sum(trips$ride_count)==sum(counts$ride_count),!anyDuplicated(trips,by=c("station","date")))
  fwrite(trips[order(date,station),.(date,station,ride_count,is_weekend)],file.path(.test_dir,"trips_test.csv"))
}



prepare_test_2026 <- function(training=prepare_ridership_data(300L,2025L,log_rolling=TRUE)) {
  restore_trip_table(file.path(.test_dir,"trips_test.csv"))
  test <- fread(file.path(.test_dir,"trips_test.csv"),colClasses=c(station="character"))
  weather <- fread(file.path(.test_dir,"weather_test.csv"))
  test[,date:=as.IDate(date)]
  weather[,date:=as.IDate(date)]
  # One day ahead, using actual past counts. A gap invalidates the next 28
  # days, even if 28 earlier observations exist elsewhere in the file.
  cols <- c("station","date","ride_count")
  history <- rbind(trips_table[date>=as.IDate("2025-12-04"),..cols],test[,..cols])
  history <- history[station %in% training$selected_stations]
  setorder(history,station,date)
  stopifnot(!anyDuplicated(history,by=c("station","date")))
  history[, rolling_4wk:=frollmean(shift(ride_count),28L,align="right"),by=station]
  history[, complete_window:=as.integer(date)-shift(as.integer(date),28L)==28L,by=station]
  cases <- history[complete_window==TRUE & date>=as.IDate("2026-01-01")]
  cases[, complete_window:=NULL]
  cases <- merge(cases,weather,by="date")
  cases <- merge(cases,lodes_table,by="station",all.x=TRUE)
  cases[,day_of_week:=factor(as.integer(format(date,"%u")),levels=1:7,
                             labels=levels(training$model_data$day_of_week))]
  cases[,log_rolling_4wk:=log1p(rolling_4wk)]
  sc <- training$scaling
  for (i in seq_len(nrow(sc))) {
    name <- sc$predictor[i]
    cases[,(paste0(name,"_z")):=(get(name)-sc$center[i])/sc$spread[i]]
  }
  setorder(cases,date,station)
  stopifnot(nrow(cases)>0,!anyNA(cases),all(cases$date>max(training$model_data$date)),
            !anyDuplicated(cases,by=c("date","station")))
  fwrite(cases,file.path(.test_dir,"model_test.csv"))
  cases
}

if ("--test-2026" %in% commandArgs(trailingOnly=TRUE)) {
  build_test_counts()
  invisible(prepare_test_2026())
}


