# ============================================================
# SAL 608 Final Project: ABS data availability check
# Goal: see whether baseballr returns ABS challenge info
# ============================================================

# baseballr 2.0.0 (Aug 2026) passes new Savant columns through
# under their own names, so I update first if I am on 1.x
# install.packages("baseballr")
library(baseballr)
library(dplyr)

packageVersion("baseballr")   # want 2.0.0 or later

# ------------------------------------------------------------
# 1) Statcast pitch-level data for one regular-season day
# ------------------------------------------------------------
sc <- statcast_search(start_date = "2026-07-15",
                      end_date   = "2026-07-15",
                      player_type = "pitcher")

dim(sc)
names(sc)   # scan the full list for anything new in 2026

# Quick search for challenge-related columns
grep("abs|chall|review|overturn|original", names(sc),
     ignore.case = TRUE, value = TRUE)

# What call outcomes appear (look for anything ABS-specific)
sc |> count(description, sort = TRUE)

# ------------------------------------------------------------
# 2) MLB Stats API play-by-play for one game from that day
#    Challenges may show up as review fields on pitch events
# ------------------------------------------------------------
pk  <- unique(sc$game_pk)[1]
pbp <- mlb_pbp(game_pk = pk)

grep("review|chall|overturn", names(pbp),
     ignore.case = TRUE, value = TRUE)

# If review columns exist, peek at the rows that have values
review_cols <- grep("review", names(pbp), ignore.case = TRUE, value = TRUE)
if (length(review_cols) > 0) {
  pbp |>
    filter(if_any(all_of(review_cols), ~ !is.na(.x))) |>
    select(about.inning, matchup.batter.fullName, details.description,
           all_of(review_cols)) |>
    print(n = 20)
}
