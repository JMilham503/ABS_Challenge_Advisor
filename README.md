# ABS Challenge Advisor

When should a batter, catcher, or pitcher challenge a ball or strike call under MLB's 2026 ABS challenge system? I built this project to answer that question with a full season of data, a set of machine learning models, and an interactive tool. It was my final project for SAL 608 (Applications of Machine Learning for Sports Analytics) at Syracuse University.

Live app: https://jmmilham.shinyapps.io/ABS_Challenge_Calc/

## The short answer

A challenge is worth making when the chance it wins beats the runs at stake against the cost of losing it. That bar moves with the count, the runners, the inning, and the challenges left.

```
Challenge if  P(win)  >=  cost / (runs at stake + cost)
```

## What I found

* The 2026 season had 2,429 games, 371,383 called pitches, and 10,557 challenges. 53.9% of challenges were overturned.
* The ABS zone runs past the rulebook lines: about 1.6 inches past the side of the plate, 1.7 inches above the top of the zone, and 0.2 inches below the bottom, because any part of the ball counts.
* Umpires matched ABS on 93.4% of called pitches. ABS draws a sharp line and umpires draw a blurry one.
* A full count call with the bases loaded and two outs is worth 1.76 runs, about 18 times a 0-0 call with the bases empty.
* Boosting predicted the ABS call best on held out months (log loss 0.070, AUC 0.997, accuracy 97.0%). The biggest jump came from measuring the distance to each edge of the zone separately.
* Only 56% of the challenges players made had positive expected value. Teams captured 874 runs with their challenges and left up to 2,159 on calls nobody challenged. That second number is graded in hindsight with tracking data, so it is a ceiling.
* My run values match Tom Tango's published break even chart (correlation 0.97), but my cost of a lost challenge changes by inning and challenges left, so my bar runs 28 to 36 points lower than his flat cost chart.

## How the project is organized

Run the files in order. Each one reads what the previous one saved to `data/`.

| File | What it does |
| --- | --- |
| `01_data_pull_clean.Rmd` | Pulls every 2026 regular season game from the MLB Stats API through baseballr and builds the called pitch and challenge tables |
| `02_run_values.Rmd` | Builds RE288 run values for every base, out, and count state, with shrinkage for thin cells |
| `03_models.Rmd` | Trains and compares four models of the ABS call: baseline logistic, edge logistic, random forest, and boosting |
| `04_build_tool.R` | Builds the single file HTML calculator, `abs_challenge_tool.html`, from `tool_template.html` |
| `05_visuals.Rmd` | Makes the figures and the team and player decision reports |
| `shiny_app/` | The ABS Challenge Advisor Shiny app (see `shiny_app/README.md`) |
| `scripts/deploy_app.R` | Republishes the app to shinyapps.io from RStudio |
| `scripts/abs_data_check.R` | My first check that baseballr returns ABS challenge fields |
| `figures/` | Saved charts, including the dark versions used in my presentation (`figures/deck/`) |

## Running it yourself

1. Open `ABS-Challenge-Advisor.Rproj` in RStudio, so the repository root is the working directory.
2. Install the packages:

```r
install.packages(c(
  "baseballr", "dplyr", "tidyr", "purrr", "readr", "tibble", "jsonlite",
  "ggplot2", "ggrepel", "scales", "showtext", "sysfonts", "randomForest", "gbm",
  "shiny", "bslib", "DT", "ragg", "knitr", "rmarkdown", "rsconnect"
))
```

3. Knit `01` through `03`, then run `04_build_tool.R`, then knit `05`. The data pull in `01` takes a while because it requests every game.
4. Run `shiny_app/prep_app_data.R` to build the small files the app reads, then open `shiny_app/app.R` and click Run App.

The single file calculator, `abs_challenge_tool.html`, already works on its own. Download it and open it in any browser.

## Data

The data comes from the MLB Stats API, through the baseballr package, for the 2026 regular season. It belongs to MLB Advanced Media and is licensed for individual, non commercial, non bulk use. For that reason this repository does not include the raw or processed data files or the app's data files. The notebooks rebuild them from the source. See `data/README.md`.

## Built with

R, baseballr, dplyr, ggplot2, randomForest, gbm, Shiny, and bslib. The modeling follows *An Introduction to Statistical Learning* (James, Witten, Hastie, Tibshirani, and Taylor), especially the chapters on logistic regression, tree based methods, and shrinkage.

## Author

Jacob Milham, M.S. in Data Analytics (Sports) candidate, Syracuse University.
