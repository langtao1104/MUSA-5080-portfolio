# Severe Traffic Crashes in Philadelphia — Part A

Lang Tao's data preparation and exploratory analysis for the MUSA 5080 final project.

Research question: which Philadelphia census tracts are likely to experience more severe crashes in a future year? The outcome counts distinct fatal-or-suspected-serious-injury crashes. The fixed geography contains 384 historical tracts.

Time split: 2020 history; 2021–2022 training; 2023 validation; 2024 final test. This page covers Part A. Model development and validation belong to Part B; fairness and policy interpretation belong to Part C.

## Reproduce

Extract `part_a_reproducibility.zip` and open `final-project-part-a.Rproj`. From that folder run:

```bash
Rscript analysis.R
Rscript validate.R
quarto render index.qmd
```

The bundle contains the original public inputs, so those commands run offline with the established course R packages. If inputs are missing, `Rscript download_data.R` retrieves them and uses an existing locally configured Census key. Credentials are not included. Read CSVs with `col_types = cols(GEOID = col_character())` before joining geography.

## Files

- `index.qmd`: report source; figures and cached descriptive tables under `outputs/`.
- `analysis.R`: cleaning, spatial joins, features and exploratory figures.
- `download_data.R`: source acquisition with immutable raw-file caching.
- `validate.R`: checks on the saved data, geography, timing and road geometry.
- `outputs/data_dictionary.csv`: variable definitions, roles, units and timing.
- `part_a_reproducibility.zip`: complete reproducibility inputs and prepared outputs.

The archived original crash data came from the OpenDataPhilly 2020–2024 ArcGIS layer. ACS uses the 2015–2019 release. Roads and boundaries are 2019 TIGER/Line files. Source links appear in the report and in the bundle's `reference/data_sources.csv`.

Carry forward the documented limitations: unknown injury severity, unmatched boundary points, fixed historical demographics/infrastructure, absence of trip exposure, and unverified annual crash publication dates. The current design is an event-time retrospective backtest, not a verified January 1 real-time forecast. No predictive model is fitted in Part A.
