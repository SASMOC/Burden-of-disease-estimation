# Kenya burden-of-disease dashboard and Shiny app

County-level estimates with eight methods, patient flow between counties, county health profiles and a five-year forecast.

## Run
From the project folder, in R:

```r
source("run_bod.R")                                     # builds dashboard/index.html and Outputs/
shiny::runApp("shiny_app", launch.browser = TRUE)       # dashboard, data tables, data update
```

Add new KHIS Tracker extracts to `incoming/` or through the app's "Update data" screen (local sessions only).
`BOD_BAYES_MODE <- "cache"` rebuilds in minutes without refitting the Bayesian models.

## Not in this repository
Input data, caches and generated outputs, including `dashboard/index.html`, are deliberately excluded.
`run_bod.R` lists the source files it expects. Never commit record-level data. Check small counts before
sharing county-level results.

## Before using the results
- `config/gbd2023_causes.csv` is an unofficial draft mapping of ICD-11 codes to causes.
- Disability weights cover only some conditions, so YLD and DALYs are partial.
- The national life expectancy in `config/life_expectancy_national.csv` was supplied by the project team; its published source is to be confirmed.
- M5 (MOH 718) gives much higher totals than the other methods where national reporting rates replace missing county rates.
