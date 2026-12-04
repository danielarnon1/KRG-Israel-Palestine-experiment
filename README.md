# KRG Israel–Palestine survey experiment

Analysis code and an interactive dashboard for a four-arm survey experiment on Kurdish attitudes toward Israelis and Palestinians (1,781 face-to-face interviews in Erbil, Duhok and Sulaymaniyah, fieldwork 26 Oct – 16 Nov 2026).

## Dashboard

**[Open the dashboard](https://danielarnon1.github.io/KRG-Israel-Palestine-experiment/)**

https://danielarnon1.github.io/KRG-Israel-Palestine-experiment/

It covers where respondents stand, what goes with their attitudes, the experimental effects of each passage, who responds differently, and a scorecard of the pre-declared expectations. This is the aggregate-only version: it contains no respondent-level data, and the Explorer tab is not included.

## What is in this repo

- `Analysis/` — the R pipeline, run in order: `00_prepare.R`, `01_randomization_and_quality.R`, `02_treatment_effects.R`, `03_heterogeneity.R`, `04_correlates.R`, `05_descriptives.R`, `06_scorecard.R`, `07_dashboard_data.R`; shared estimators in `lib.R`.
- `Analysis/00_expectations.md` — expectations and outcome definitions, written before any effect was estimated.
- `Analysis/FINDINGS.md` — summary of the results.
- `Analysis/dashboard_template.html` — the dashboard without data; `07_dashboard_data.R` injects the results into it.
- `Analysis/dashboard_aggregate.html` and `index.html` — the published, aggregate-only dashboard (identical files; `index.html` is the page served at the link above).

## What is not in this repo

The survey microdata and anything at respondent level (the `.dta` file, derived `.rds` files and the full dashboard with the Explorer) are confidential and are excluded. To rebuild the full dashboard you need the survey file in `Survey/KRG_survey.dta`; the scripts read it from `../Survey/` relative to `Analysis/`.
