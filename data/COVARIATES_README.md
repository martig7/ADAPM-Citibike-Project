# Citi Bike ridership covariates

From a fresh clone, run `python data/download_lodes.py` followed by
`Rscript data/load_citibike_covariates.R --build` from the project root.
For subsequent sessions, run `source("data/load_citibike_covariates.R")`. It loads two
tables into R without rereading the trip-level file. The loader uses
`data.table`. To rebuild the CSVs from the original downloaded files, run
`Rscript --vanilla data/load_citibike_covariates.R --build`.

## LODES employment

`data/lodes_2024/lodes_ny_nj_blocks_2024.csv` has one row per 2020 Census block
in the NY and NJ LODES geography crosswalks. Its `geoid` is a 15-character
key. The `service_area` field identifies the five NYC boroughs or Hudson
County, NJ, which includes Jersey City and Hoboken. The latitude and longitude
are Census block internal points, not station locations or block boundaries.
County and tract are from the published crosswalk rather than inferred from
the block ID. Seven NY blocks have a county code in the crosswalk that
differs from the first five digits of the block ID.

The employment fields come from 2024 Census LODES 8.5, all jobs (JT00),
all workforce segments (S000). `jobs_at_workplace` is the WAC total for
the workplace block. `jobs_by_worker_residence` is the RAC total for jobs
held by residents of that block. Neither is a count of the total residential
population, and the RAC value is not a deduplicated count of workers.
The annual vintage remains 2024 when used as a static predictor for 2025
ridership. WAC and RAC strata are preserved with their respective prefixes.
Missing WAC or RAC rows are left missing and can be spotted using
`wac_present` or `rac_present`. The two job totals describe different
geographic allocations and should not be added. This table is not an
origin–destination flow table.

- [New York files](https://lehd.ces.census.gov/data/lodes/LODES8/ny/)
- [New Jersey files](https://lehd.ces.census.gov/data/lodes/LODES8/nj/)
- [Census technical documentation and column definitions](https://lehd.ces.census.gov/data/lodes/LODES8/LODESTechDoc8.5.pdf)

## Central Park weather

`data/central_park_weather_2025/central_park_daily_weather_2025.csv` has one row
per NOAA daily observation date in 2025. The station is NY CITY CENTRAL
PARK (`USW00094728`). Temperature is in Celsius, precipitation and snow
measurements are in millimeters, and wind speeds are in meters per second.
The temperature midrange is (daily minimum + daily maximum) / 2, not a
directly observed daily average. Original measurement attributes are retained.
A trace is flagged separately from the reported numeric zero. Unreported
optional measurements are not imputed.

Join this table to station-day ridership on `date`, using the local date
of the ride start. For the Citi Bike timestamp strings, that is
`data.table::as.IDate(substr(started_at, 1L, 10L))`. The station is a
single regional reference, not a measurement at every Citi Bike station.

- [2025 NOAA Daily Summaries download](https://www.ncei.noaa.gov/access/services/data/v1?dataset=daily-summaries&stations=USW00094728&startDate=2025-01-01&endDate=2025-12-31&format=csv&units=metric&includeAttributes=true)
- [NOAA station metadata](https://www.ncei.noaa.gov/cdo-web/datasets/GHCND/stations/GHCND%3AUSW00094728/detail)
