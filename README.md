# The Purpose of a System Is What It Does

Data and code for the preprint

> Gunnesch-Luca, G. (2026). *The purpose of a system is what it does: Grade inflation through high-stakes oral examinations in two national cohorts of Romanian psychology graduates.* PsyArXiv. <https://doi.org/10.31234/osf.io/u9y3a_v1>

The paper compares the written-examination and oral-defence grades of the same candidates in the Romanian psychology Bachelor's final examination, for two national cohorts (2025 and 2026), with Bayesian multilevel zero–one-inflated beta models.

## Contents

| Path | What it is |
|---|---|
| `manuscript.qmd` | The manuscript (Quarto, [apaquarto](https://github.com/wjschne/apaquarto) format) with all analysis code |
| `bibliography.bib` | References |
| `data/grades_2025_2026.csv` | The data: one row per student |
| `R/load_data.R` | Reads the data and builds the objects used by the manuscript and the scripts |
| `R/fit_zoib_v2.R` | Fits the two zero–one-inflated beta models (one per cohort) |
| `R/fig_stability_bayes.R` | Fits the cross-cohort stability correlations (Figure 3) |
| `R/theme_nature.R` | Figure theme |
| `_extensions/` | The apaquarto Quarto extension |

## Data

`data/grades_2025_2026.csv` has 3,243 rows (1,537 students in 2025, 1,706 in 2026) and four columns:

| Column | Meaning |
|---|---|
| `cohort` | 2025 or 2026 |
| `univ` | Anonymised university code (U1–U14); a university keeps its code in both cohorts |
| `written` | Grade at the written examination (1–10) |
| `oral` | Grade at the oral defence of the Bachelor's thesis (1–10) |

Inclusion rules: full-time students only; students without an oral grade excluded; students who failed the oral kept; retakers kept; grades carried over from an earlier session excluded. The file contains no student codes or names, university names are not disclosed, and rows are shuffled within each cohort.

## Reproducing the results

The fitted models are not included (they are about 200 MB each). To reproduce the results, from the project folder:

1. `Rscript R/fit_zoib_v2.R` — fits the two main models into `models/`. The published fits used 8 threads per chain on a computing cluster (about 15 minutes per cohort); on other hardware this takes longer, and a refit may differ in the last digit of some estimates.
2. `Rscript R/fig_stability_bayes.R` — fits the stability correlations into `models/` (a few minutes).
3. `quarto render manuscript.qmd` — renders the manuscript.

Software used for the published results: R 4.6, brms 2.23.0 with cmdstanr 0.9.0 and CmdStan 2.40.0, Quarto 1.11. Other R packages: tidyverse, here, broom.mixed, correlation, effectsize, ggdist, lme4, marginaleffects, modelsummary, papaja, patchwork, scales, tidybayes.

## Licence

Data and manuscript text: [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). Code: MIT. See `LICENSE.md`. The apaquarto extension in `_extensions/` keeps its own licence.

## Contact

George Gunnesch-Luca, University of Bucharest — george.gunnesch-luca@unibuc.ro
