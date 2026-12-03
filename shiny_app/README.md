# ABS Challenge Advisor (Shiny)

An interactive tool that tells a batter, catcher, or pitcher when a ball or strike call is worth challenging under MLB's 2026 ABS system. I built it in R with Shiny for SAL 608 (Jacob Milham).

## What's in this folder

| File | What it does |
| --- | --- |
| `app.R` | The app: page layout (UI) and the R code behind it (server) |
| `prep_app_data.R` | Builds the small data files the app reads, from the project's `data` folder |
| `app_data/app_data.rds` | Run values, challenge costs, batter zones, leaderboards, player challenges |
| `app_data/abs_model.rds` | Boosting model that predicts the ABS call (Part 3) |
| `app_data/ump_model.rds` | Boosting model of how umpires call each spot |

## Run it locally

The `app_data` folder is not in the repository. Build it first by running `prep_app_data.R` from the repository root, after the notebooks have filled `data/`.

1. Install the packages once:
   `install.packages(c("shiny", "bslib", "dplyr", "ggplot2", "gbm", "DT", "scales", "ggrepel", "ragg"))`
2. Open `app.R` in RStudio and click **Run App**.

If Parts 1 to 3 change, run `prep_app_data.R` again first to refresh `app_data`.

## Publish it on Posit Connect Cloud

There are two routes. Both need a free account at connect.posit.cloud.

### Route A: straight from RStudio (the route I use)

The script `scripts/deploy_app.R` in this repository does all of this, step by step. (The live app is on shinyapps.io; the same rsconnect steps work there.)

1. `install.packages("rsconnect")`
2. `rsconnect::connectCloudUser()` opens a browser to link my account (first time only).
3. From the `shiny_app` folder:
   `rsconnect::deployApp(appDir = ".", appTitle = "ABS Challenge Advisor")`

This uploads the app and its data directly, without putting the data files in a public repository.

### Route B: from GitHub

1. From the `shiny_app` folder, run `rsconnect::writeManifest()`. This writes `manifest.json`, which tells Connect Cloud which R version and packages to install.
2. Push `app.R`, `manifest.json`, and the `app_data` folder to a GitHub repository. Free accounts publish from public repositories only. This repository leaves `app_data` out because of the MLB data terms, so I use Route A.
3. In Connect Cloud, click **Publish**, choose **Shiny**, pick the repository, and set the primary file to `app.R`.
4. Rerun `writeManifest()` and push again whenever packages change.

## Data

MLB Stats API, via baseballr, 2026 regular season. The data belongs to MLB Advanced Media and is used here for non-commercial, educational purposes.
