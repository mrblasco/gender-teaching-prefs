# Replication package: aggregate data

Gender in Teaching: Insights from Five Million Syllabi on Collaboration,
Interdisciplinarity, and Reading Selections (Blasco & Orlandi).

This folder contains the **aggregate data** behind every figure and table of
the paper and its Supplementary Material, plus the R code that exports them.

## What is and is not included

| Included | Not included |
|---|---|
| Counts, shares and percentages by year, field, country, team type | Syllabus-level records (microdata) |
| Regression estimates, standard errors, 95% CIs | Instructor names or genders at the individual level |
| Simulation summaries (observed vs gender-neutral) | Institution identifiers, syllabus text or URLs |
| External benchmark ratios (OECD/Eurostat, NCES) as plotted | |

The microdata are licensed by Open Syllabus (https://opensyllabus.org) to the
Joint Research Centre and cannot be redistributed. Access must be requested
from Open Syllabus.

## Layout

```
replication/
  README.md
  R/export_aggregate_data.R   exports every file below from output/
  data/
    MANIFEST.csv              file -> figure/table, source, rows, columns
    fig*.csv, figS*.csv, tableS*.csv, supp_*.csv
```

`data/MANIFEST.csv` is the index: one row per file, giving the figure or table
it reproduces (numbering as in the published paper), the analysis output it was
read from, its number of rows and its column names.

## Reproducing

**Aggregate data only (no microdata needed):** the CSVs in `data/` are
the final results. Plot them directly to reproduce each figure.

**Re-running the analysis (requires the licensed microdata):**

```sh
make all                                  # runs scripts/ in order, writes output/
Rscript replication/R/export_aggregate_data.R
```

Pipeline, from the repository root (`Makefile`):

| Step | Script | Feeds |
|---|---|---|
| process data | `scripts/00_process_data.R` | all |
| Monte Carlo teams | `scripts/01_plot_montecarlo_analysis.R` | Figs 1-4, `supp_teams_count*` |
| COVID analysis | `scripts/02_plot_covid_analysis.R` | Figs 5-6, S4 |
| fit models | `scripts/03_fit_models.R` | Figs 7-8 |
| plots / tables | `scripts/04_make_plots_v2.R` | Figs 7-8, `supp_model_information` |
| robustness | `scripts/05_plot_robustness_checks.R` | Figs S9-S13 |
| representativeness | `scripts/06_plots_representative.R` | Figs S2-S3 |
| heterogeneity | `scripts/09_fit_heterogeneity.R`, `scripts/10_plot_heterogeneity.R` | Figs 9, S5-S8 |
| descriptive tables | `scripts/90_supplementary.R` | Tables S1-S5, Fig S1 |

The export script stops with an error if a source file is missing or if any
exported column looks like an identifier (`institution`, `syllabus_id`, `id`,
`instructor`, `name`, `url`, `doi`, ...).

## Conventions

* `team`: `f`, `ff` = female-only; `m`, `mm` = male-only; `fm`, `mf` = mixed
  (one letter = solo, two = two instructors).
* Regression terms `teamf`, `teamff`, `teamfm`, `teammm` are differences relative
  to the reference category (a male solo instructor, "M").
* Outcomes are percentile ranks within year, except the female-author ratio
  (proportion of readings authored by women).
* Gender is inferred from first names by Open Syllabus and is binary; see the
  Methods of the paper.
* `p` / `percent` columns are proportions (0-1); columns ending in `_pc` or
  named `pc` are percentages (0-100).

## Citation

Please cite the paper and the deposited dataset (DOI to be added on deposit).
