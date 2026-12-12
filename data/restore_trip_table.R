# GitHub distributes the station-day tables as compressed CSVs.
# Leave existing local data untouched, including any later rebuilds.
restore_trip_table <- function(path) {
  archive <- paste0(path, ".zip")
  if (!file.exists(path) && file.exists(archive)) {
    unzip(archive, files=basename(path), exdir=dirname(path), overwrite=FALSE)
  }
}
