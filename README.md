# Predicting Citi Bike Ridership

We model daily departures at Citi Bike stations using the preceding 28 days of ridership, weekday, Central Park weather, and nearby employment. The [report](report/Citi_Bike_Report.pdf) compares a hierarchical negative binomial model with a pooled model that uses log-transformed ridership history.

The pooled model reduced mean absolute error by 11.5% against a rolling-average baseline on 216 dates in 2026. Its 95% predictive intervals covered 94.6% of station-days and 28.7% of daily totals across eligible stations.

## Project layout

- [analysis](analysis/) contains the experiments, convergence diagnostics, predictive checks, saved [models](analysis/models/) and check results.
- [data](data/) contains the data processing scripts, processed tables and locally stored raw inputs.
- [plots](plots/) contains the plotting scripts and [images](plots/images/). Run standalone scripts from the project root, for example `Rscript plots/map.R`.
- [report](report/) contains the paper source, shared PDF and presentation. The assignment template and submission PDF stay local.

## Optional RINs

Knit [Citi_Bike_Report_Draft.Rmd](report/Citi_Bike_Report_Draft.Rmd) once to create a local `rin.txt` from the [blank template](examples/rin.txt). You can also copy the template to the project root before knitting. Enter each nine-digit RIN after the corresponding `=` in the local file and knit again. Blank entries are omitted. With both entries blank, the cover has no RIN line.

Keep the template blank. Git ignores the local `rin.txt` and the knitted `Citi_Bike_Report_Draft.pdf`. The linked `Citi_Bike_Report.pdf` is the shared copy without IDs.

## Reproduce the analysis

Run commands from the repository root. For a fresh checkout, start with

```sh
git clone https://github.com/martig7/ADAPM-Citibike-Project.git
cd ADAPM-Citibike-Project
```

Use Python 3.9 or later (standard library only) and R with `Rscript`. Substitute `python3` for `python` if needed. Install Pandoc and a LaTeX distribution with `pdflatex` for the PDF. In R, install the packages once.

```r
install.packages(c("brms", "rstan", "posterior", "bayesplot", "data.table",
                   "matrixStats", "ggplot2", "scales", "knitr", "rmarkdown",
                   "readr", "sf", "ragg", "viridisLite"))
```

**Quick start** — To reproduce the paper using the included models and check summaries, go straight to step 4. To rerun the predictive checks with the published data, start at step 3. The R scripts extract the compressed station-day tables automatically.

### 1. Download the raw inputs

Allow about 30 GB of free space for a full rebuild, including roughly 15 GB of downloads, the 9.7 GB combined trip CSV and scratch space. Run these commands in a terminal.

```sh
python data/download_citibike.py
python data/download_lodes.py
```

- [Citi Bike](https://s3.amazonaws.com/tripdata/index.html) supplies [24 NYC and Jersey City archives for 2025](data/citibike_2025/archive_manifest.csv) and [nine NYC archives for 2026](data/processed_data/test_2026/archives.csv). The test period covers January through August and November. The script combines the 2025 trips in `data/citibike_2025/citibike_trips_2025.csv`. R reads the 2026 ZIPs directly. Keep extra monthly ZIPs out of `data/citibike_2026/raw/` to reproduce the same test sample.
- [LODES](https://lehd.ces.census.gov/data/lodes/LODES8/) supplies the NY and NJ geography crosswalks and 2024 residence and workplace counts for all jobs. The six files go in `data/lodes_2024/raw/`.
- The repository includes both years of Central Park weather observations and the map boundaries. See the [covariate notes](data/COVARIATES_README.md) for definitions and sources.

Rerun either command after an interruption. Completed archives are checked and reused. Combining the 46,773,806 trip records for 2025 can take several minutes.

### 2. Build the training and test tables

```sh
Rscript data/load_citibike_covariates.R --build
Rscript data/data_processing.R --rebuild --test-2026
```

The first command joins 426,791 Census blocks to employment counts and processes the 2025 weather observations. The second aggregates daily departures, matches jobs within 500 m of each station and builds the 2026 test data. The published 2025 panel has 832,278 station-days and 2,453 stations. Outputs go to `data/processed_data/` and its `test_2026/` subdirectory.

To regenerate the exploratory figures in `plots/images/`, run

```sh
Rscript plots/map.R
Rscript plots/rollingavgplot.R
Rscript plots/weekdayridershipplot.R
Rscript plots/weatherridershipplots.R
Rscript plots/lodesridershipplots.R
```

### 3. Check the models and predictions

The repository includes the two fitted models. To fit them again from scratch, follow the optional refit instructions below before running these checks.

```sh
Rscript analysis/convergence.R
Rscript analysis/in-sample-ppc.R
Rscript analysis/held-out-ppc.R
Rscript analysis/held-out-days-ppc.R
```

The convergence script inspects the pooled model. The predictive checks write CSV summaries under `analysis/checks/` and figures under `plots/images/`. They cover the [training sample](analysis/checks/in-sample/), [2,130 other stations](analysis/checks/held-out/) and [268 training stations on 216 dates in 2026](analysis/checks/held-out-days/). The later-date check conditions on observed weather and recent ridership. Preliminary results from other stations informed model selection.

### 4. Knit the report

```sh
Rscript -e "rmarkdown::render('report/Citi_Bike_Report_Draft.Rmd')"
```

The output is `report/Citi_Bike_Report_Draft.pdf`. A fresh clone leaves the RIN line blank. See [Optional RINs](#optional-rins) above.

### Optional refit from scratch

Use a separate checkout if you want to keep the published model files and summaries unchanged. The following commands **replace the saved fits**. Run step 3 and step 4 afterward to update the results.

```sh
Rscript analysis/first-experiment.R --refit
Rscript analysis/second-experiment.R --refit
```

A fresh clone uses RStan on CPU and needs an R-compatible C++ toolchain (Rtools on Windows). Each fit runs four chains and may take hours. The original workstation uses CmdStanR and OpenCL device (0, 0) when `.stan/cmdstan-2.40.0` exists. The filenames retain the original GPU labels on both backends. Without `--refit`, the experiment scripts reuse matching fits. The first experiment is the hierarchical model with convergence problems discussed in the paper. The second is the pooled model used for prediction. Sampling results can vary by platform, so review the diagnostics and reported numbers after refitting.

Raw archives, expanded trip records, Census block files, local toolchains and submission copies with student IDs stay outside Git.
