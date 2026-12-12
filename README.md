# Predicting Citi Bike Ridership

We model daily departures at Citi Bike stations using the preceding 28 days of ridership, weekday, Central Park weather, and nearby employment. The [report](Citi_Bike_Report.pdf) compares a hierarchical negative binomial model with a pooled model that uses log-transformed ridership history.

The pooled model reduced mean absolute error by 11.5% against a rolling-average baseline on 216 dates in 2026. Its 95% predictive intervals covered 94.6% of station-days and 28.7% of daily totals across eligible stations.

## Optional RINs

Knit [Citi_Bike_Report_Draft.Rmd](Citi_Bike_Report_Draft.Rmd) once to create a local `rin.txt` from the [blank template](examples/rin.txt). You can also copy the template to the project root before knitting. Enter each nine-digit RIN after the corresponding `=` in the local file and knit again. Blank entries are omitted. With both entries blank, the cover has no RIN line.

Keep the template blank. Git ignores the local `rin.txt` and the knitted `Citi_Bike_Report_Draft.pdf`. The linked `Citi_Bike_Report.pdf` is the shared copy without IDs.

## Reproduce the analysis

Run the following in R from the repository root with Pandoc and LaTeX installed. The saved fits and check summaries let you knit without running Stan.

```r
install.packages(c("brms", "rstan", "posterior", "bayesplot", "data.table",
                   "matrixStats", "ggplot2", "scales", "knitr", "rmarkdown"))
rmarkdown::render("Citi_Bike_Report_Draft.Rmd")
```

To regenerate the checks, run each script from the project root. The first run extracts the compressed station-day CSVs in place. Each script uses [ppc.R](ppc.R) to write CSV data and individual PNG plots under checks/. The R Markdown report draws its figures from the CSVs.

```sh
Rscript in-sample-ppc.R
Rscript held-out-ppc.R
Rscript held-out-days-ppc.R
```

- [Training stations](checks/in-sample/) covers the 2025 fitting sample.
- [Other stations](checks/held-out/) covers 2,130 stations excluded from fitting. Preliminary results informed model selection.
- [Later dates](checks/held-out-days/) covers 268 training stations in 2026, conditional on observed weather and recent ridership. See [archive coverage](processed_data/test_2026/archives.csv).

The fitting scripts use a local CmdStan 2.40.0 installation and OpenCL. Adjust the CmdStan path and device for your hardware before refitting. Run convergence.R to inspect the selected fit.

## Data

The repository includes processed tables, plots, model draws, and check summaries. Raw trip archives, expanded trip records, Census block files, local toolchains, and submission copies with student IDs stay outside Git. Rebuilding the aggregates from raw sources requires these additional data files. See [covariate notes](COVARIATES_README.md) and the [2025 trip manifest](citibike_2025/archive_manifest.csv).

Sources include [Citi Bike System Data](https://citibikenyc.com/system-data), [NOAA daily summaries](https://www.ncei.noaa.gov/access/search/data-search/daily-summaries), and [Census LODES](https://lehd.ces.census.gov/data/).
