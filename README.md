# STAT107-Project
`00_requirements.R` — Loads (and installs if missing) all R packages used in the project.
* `03_funct_ProjectFunctions.R` (and any other `01_funct_*.R` / `02_funct_*.R` scripts) — Contains custom, commented helper functions for computing multi-year averages, non-missing year counts, year column extraction, and annualized growth rates.
* `11_DataCleaning.Rmd` — Imports the raw World Bank CSV files, standardizes country codes and names, filters out non-country regional aggregates to keep 203 countries, and saves `12_DataSaving.RData`.
* `21_DataProcessing.Rmd` — Loads `12_DataSaving.RData` and the project function files, builds the `countries` data frame with multi-year averages, year counts, growth rates, and categorical tiers, and saves `22_DataSaving.RData`.
* `31_DataVisualization.Rmd` — Loads `22_DataSaving.RData`, creates exploratory plots and summary statistics, and fits linear (`lm()`) and logistic (`glm()`) models with diagnostic checks.
* `FinalReport.Rmd` — Produces the formal 6–8 page final report with `echo = FALSE` so no code appears in the knitted output.
* `FinalReport.pdf` — Knitted PDF version of `FinalReport.Rmd` (6–8 pages, no code displayed).
* `12_DataSaving.RData` and `22_DataSaving.RData` — Saved R workspaces passing cleaned and processed objects between pipeline stages.
