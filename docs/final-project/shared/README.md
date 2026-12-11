# Predicting Severe Traffic Crashes in Philadelphia

**MUSA 5080 Final Challenge, Fall 2026** · Lang Tao · Alhaylam Alajmi · Rutong Chen

A tract-level forecast of next year's severe traffic crashes (crashes with a death or suspected serious injury) for all 384 census tracts in Philadelphia, built for the Office of Transportation, Infrastructure, and Sustainability (OTIS) and the Vision Zero program.

## Read the report

**Full Project Website:** [View the Complete Project](https://alalajmi15.github.io/MUSA5080-Final-Project/)

| Part | Contents | Link |
|---|---|---|
| A | Data collection and cleaning, spatial joins, feature engineering, exploratory maps | [Part A: Data Preparation & Exploratory Analysis](https://alalajmi15.github.io/MUSA5080-Final-Project/part_a.html) |
| B | Temporal validation, baseline and four Poisson models, model selection, 2024 held-out test | [Part B: Predictive Modeling & Validation](https://alalajmi15.github.io/MUSA5080-Final-Project/part_b_modeling.html) |
| C | Decision framing, fairness and error analysis, Local Moran's I, policy recommendations, limitations | [Part C: Fairness, Policy & Communication](https://alalajmi15.github.io/MUSA5080-Final-Project/part_c_fairness_policy.html) |

## Executive summary

**What changes if the city adopts this product.** Each January, OTIS receives a ranked list of all 384 tracts with the expected number of severe crashes in the coming year. We recommend using it for one decision: choosing which 50 tracts (about 13% of the city) enter that year's queue for road safety audits and quick-build fixes. We recommend the city **not** use it to site speed cameras or other automated enforcement.

**How well it works.** The selected Combined Poisson model uses last year's severe crashes plus population density, road density, income, poverty, and a no-residents flag. On 2024 data it never saw, it missed the true count by 0.94 severe crashes per tract on average (MAE), against 1.04 for simply repeating last year's count. Its large misses shrink even more (RMSE 1.23 vs 1.56, a 21% improvement; 6% on the 2023 validation year). It gives the city a better estimate of *how many* severe crashes to expect.

**What it cannot do yet.** Picking *which* tracts to fix is a ranking problem, and there the model does not beat last year's list: with 50 tracts flagged, it captures 24 of the 53 tracts that went on to have three or more severe crashes in 2024, against 27 for the baseline. One year of counts is noisy, and the model has no traffic-volume data.

**Who wins and who loses.** The census inputs shift attention toward higher-poverty tracts, which brings investment to neighborhoods with fewer resources. High-crash tracts in lower-poverty areas, including parts of Center City, are almost never flagged. If the same list were used for enforcement, majority-Hispanic and majority-Black tracts would carry most of the false alarms.

**Our recommendation.** Buy the model as a screening tool, not an allocation formula. Pair it with the Vision Zero High Injury Network and multi-year history, reserve part of each year's capacity for tracts the model ranks low, keep it out of enforcement decisions, and re-test it every year with the error tables in Part C.

## Data

| Source | Use |
|---|---|
| [OpenDataPhilly: Crashes](https://opendataphilly.org/datasets/crashes/) (2020–2024, non-interstate) | Outcome (severe crashes per tract-year) and prior-year crash features |
| American Community Survey 2015–2019 5-year estimates (tidycensus) | Population, income, poverty, renters, education, age; race and ethnicity for fairness audits only |
| 2019 TIGER/Line tracts and roads | Tract geometry, land area, road density |

Processed data is in `outputs/`. `outputs/heldout/test_outcomes_2024.csv` holds the 2024 labels, which were opened once for the final evaluation.

**Split:** 2020 history; 2021–2022 training; 2023 validation for model choice; 2024 final test. The final model is refit on 2021–2023.

## Reproduce

Requires R with `tidyverse`, `sf`, `units`, `jsonlite`, `spdep`, and `knitr`, plus [Quarto](https://quarto.org). Run everything from the repository root. The raw public data is included in `data/raw/`, so no download or Census API key is needed.

```bash
# Part A: rebuild outputs/ from the raw data, then check it (optional; outputs/ is already committed)
Rscript analysis.R
Rscript validate.R

# Render the four pages
quarto render part_a.qmd
quarto render part_b_modeling.qmd
quarto render part_c_fairness_policy.qmd
quarto render index.qmd
```

`download_data.R` re-downloads the raw files from OpenDataPhilly, the Census API and TIGER/Line. It is only needed if `data/raw/` is missing, and the ACS step needs your own `CENSUS_API_KEY` set in R's environment (never commit a key).

Rerunning `analysis.R` reproduces the committed modeling files value for value; byte-level differences can appear from floating-point formatting on different machines.

## Repository structure

```
index.qmd / .html                    project homepage and executive summary
data/raw/                            raw public inputs (crashes, ACS 2019, TIGER/Line tracts and roads)
download_data.R                      re-downloads data/raw/ from public sources
analysis.R                           Part A: cleaning, spatial joins, features, splits, figures
validate.R                           Part A: independent checks on the saved outputs
outputs/                             processed panel, train/validation/test splits, tract geometry, audits, figures
outputs/heldout/                     2024 labels for the one-time final test
part_a.qmd / .html                   Part A report
part_b_modeling.qmd / .html          Part B report
part_c_fairness_policy.qmd / .html   Part C report
```

## Team contributions

| Member | Part | Contribution |
|---|---|---|
| Lang Tao | A | Data collection and cleaning, spatial joins and feature engineering, exploratory analysis and maps |
| Alhaylam Alajmi | B | Temporal split, baseline and four Poisson models, MAE/RMSE comparison, residual maps and Moran's I, final model selection and 2024 test |
| Rutong Chen | C | Decision framing, threshold analysis, fairness and error analysis by group, Local Moran's I, policy recommendations and limitations, executive summary, presentation coordination |

AI tools were used to help draft code and text; each member reviewed and can explain their part.
