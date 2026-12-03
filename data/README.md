# Data folder

This folder is empty in the repository on purpose. The MLB Stats API data belongs to MLB Advanced Media and is licensed for individual, non commercial, non bulk use, so I do not publish it here.

Knitting the notebooks in order fills this folder:

| File | Made by |
| --- | --- |
| `games_2026.rds`, `all_events_2026.rds`, `called_pitches_2026.rds`, `abs_challenges_2026.rds`, `batter_discipline_2026.rds` | `01_data_pull_clean.Rmd` |
| `re288_swing_table_2026.rds`, `called_pitches_rv_2026.rds`, `option_value_2026.rds` | `02_run_values.Rmd` |
| `final_model_2026.rds`, `model_results_2026.rds`, `called_pitches_scored_2026.rds` | `03_models.Rmd` |
| `team_decision_report_2026.csv` | `05_visuals.Rmd` |

Then `shiny_app/prep_app_data.R` turns these into the three small files the app reads in `shiny_app/app_data/`.
