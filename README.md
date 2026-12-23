# Replication Package
# Individual Differences in Love Expression and Their Associations with Relationship Satisfaction

## Run

Extract the ZIP, open a terminal in this folder, and run:

```sh
Rscript --vanilla setup.R
Rscript --vanilla run_all.R --check
Rscript --vanilla run_all.R
```

R 4.1 or newer is required. Setup installs missing packages from CRAN into `.library/` and needs internet access. Existing packages are reused; versions are not locked to the historical environment. The analysis was tested with R 4.5.3, missForest 1.6.1, ranger 0.18.0, tidyLPA 2.0.2 and mclust 6.1.3. Each stage records its full `sessionInfo.txt`.

The six uploadable files are:

| File | Purpose |
|---|---|
| `love_may.xls` | Supplied eligible sample, 253 participants |
| `analysis.R` | All statistical analyses and reporting, in named stage functions |
| `run_all.R` | Execution order, settings, isolated R processes and logging |
| `setup.R` | Dependency installation |
| `README.md` | Instructions, methods and verification limits |
| `.gitignore` | Excludes generated results and local libraries |

Upload these six files to the repository root. No manuscript copy, original-script archive or generated output is needed. Running the package creates a new `results/run_.../` folder; existing runs are retained. All seven stages must show `COMPLETE` in `run_status.csv`. A failed stage stops execution and records its error in `console.log`.

## Analyses and outputs

Execution order follows the named sections in `analysis.R`:

1. `00_prepare`: conversion, two-stage imputation, raw/completed datasets and preservation checks.
2. `04_descriptives`: item descriptives, current subscale correlations, and TLS–T-TELS correlations excluding shared items.
3. `05_lpa_original`: TLS, current T-TELS and discrepancy LPAs; equal variances and zero within-profile covariances, two to five classes, with the manuscript's four/four/three-class solutions retained; profile plots and fitted models.
4. `07_reporting`: demographics, reliability, missingness, fit tables, assignments, profile means/counts, satisfaction F/R², estimated marginal means with 95% intervals, and Tukey comparisons.
5. `01_profile_revised`: 3 × 2 profile tests, decomposition, and raw/standardized comparisons of 10 orientation partitions, 15 domain pairings and 60 joint layouts.
6. `02_weight_sensitivity`: the manuscript's moderate/substantial random-weight sensitivity analyses, 1,000 repetitions.
7. `03_orientation`: incremental orientation associations beyond the three expressive-domain scores.

Profile, weight and orientation tables are in `Profile_Framework_Results/`, `Weight_Sensitivity_Results/` and `Orientation_Results/` within the run folder. Other outputs are in the named stage folders. Report-ready CSV files accompany the retained plots and Word tables.


