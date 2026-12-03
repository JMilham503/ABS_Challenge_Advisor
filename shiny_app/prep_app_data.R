# ============================================================
# ABS Challenge Advisor (Shiny): prepare the app's data
#
# Run this once, from RStudio, after Parts 1 through 3 are finished.
# Run it again any time those parts change.
#
# Why a separate prep step?
#   A Shiny app runs on a server every time someone visits. If the app
#   loaded the full 42 MB scored pitch table and refit models at startup,
#   it would be slow to open and might not fit a free hosting tier.
#   So I do the heavy lifting here, once, and save only what the app
#   needs into small files in shiny_app/app_data/:
#
#     app_data.rds   lookup tables, leaderboards, and player challenges
#     abs_model.rds  the boosting model that predicts the ABS call
#     ump_model.rds  the boosting model of how umpires call each spot
#
#   Everything in app_data/ gets uploaded with the app. Nothing else does.
#
# Needs: dplyr, gbm
# ============================================================

library(dplyr)
library(gbm)

proj_dir <- "."   # the repository root; open the .Rproj so this is the working directory
data_dir <- file.path(proj_dir, "data")
app_dir  <- file.path(proj_dir, "shiny_app")
out_dir  <- file.path(app_dir, "app_data")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

scored  <- readRDS(file.path(data_dir, "called_pitches_scored_2026.rds"))
swing   <- readRDS(file.path(data_dir, "re288_swing_table_2026.rds"))
option  <- readRDS(file.path(data_dir, "option_value_2026.rds"))
results <- readRDS(file.path(data_dir, "model_results_2026.rds"))
games   <- readRDS(file.path(data_dir, "games_2026.rds"))

# ------------------------------------------------------------
# 1. Run swing for all 288 situations, and the cost of a lost challenge
#    Same floor at zero as Part 3: a ball is never worse for the hitter.
# ------------------------------------------------------------
swing_out <- swing |>
  transmute(bases, outs, balls, strikes, run_swing = pmax(run_swing, 0))

option_out <- option |>
  select(inning, value_second, value_last)

# ------------------------------------------------------------
# 2. The ABS model: copied as is from Part 3
# ------------------------------------------------------------
abs_model <- readRDS(file.path(data_dir, "final_model_2026.rds"))
saveRDS(abs_model, file.path(out_dir, "abs_model.rds"))

# ------------------------------------------------------------
# 3. The umpire model: how often umpires call a strike at each spot
#    Same model as the HTML tool (04_build_tool.R). Height is a share of
#    each hitter's own zone, because umpires adjust to the hitter.
#    Takes about a minute.
# ------------------------------------------------------------
ump_data <- scored |>
  transmute(ump_strike = as.integer(original_call == "strike"),
            px, pz_norm = (pz - sz_bot) / (sz_top - sz_bot),
            pitch_group, bat_side, pitch_hand)

set.seed(608)
ump_model <- gbm(ump_strike ~ px + pz_norm + pitch_group + bat_side + pitch_hand,
                 data = ump_data, distribution = "bernoulli",
                 n.trees = 600, interaction.depth = 4, shrinkage = 0.05,
                 bag.fraction = 0.5, verbose = FALSE,
                 keep.data = FALSE)   # don't store a copy of all 371,000 rows inside the model file
saveRDS(ump_model, file.path(out_dir, "ump_model.rds"))

# ------------------------------------------------------------
# 4. Every hitter's own strike zone
#    The tracking data gives each batter a zone top and bottom based on his
#    height. I take each hitter's median across the season, plus the side
#    he batted from most often. Hitters need 150 or more called pitches to
#    be listed, which keeps September call ups with a handful of pitches out.
# ------------------------------------------------------------
batter_zones <- scored |>
  group_by(batter_id, batter_name) |>
  summarise(called = n(),
            sz_top = median(sz_top),
            sz_bot = median(sz_bot),
            bat_side = names(which.max(table(as.character(bat_side)))),
            .groups = "drop") |>
  filter(called >= 150) |>
  arrange(batter_name)

league_zone <- c(sz_top = median(scored$sz_top), sz_bot = median(scored$sz_bot))

# ------------------------------------------------------------
# 5. Typical pitch traits by pitch type and pitcher hand
#    The ABS model also uses velocity and movement. When the app draws the
#    zone for "a breaking ball from a lefty," it uses the median lefty
#    breaking ball. Horizontal movement flips sign with the pitcher's hand,
#    which is why I split by hand.
# ------------------------------------------------------------
traits <- scored |>
  group_by(pitch_group = as.character(pitch_group), pitch_hand = as.character(pitch_hand)) |>
  summarise(velo  = median(velo,  na.rm = TRUE),
            pfx_x = median(pfx_x, na.rm = TRUE),
            pfx_z = median(pfx_z, na.rm = TRUE), .groups = "drop")

# ------------------------------------------------------------
# 6. Leaderboards (same definitions as Part 3 and the HTML tool)
# ------------------------------------------------------------
team_names <- bind_rows(
  games |> select(team_id = home_id, team = home_name),
  games |> select(team_id = away_id, team = away_name)
) |> distinct(team_id, .keep_all = TRUE)

teams <- scored |>
  filter(!is.na(ev)) |>
  group_by(team_id = chal_team_id) |>
  summarise(challenges  = sum(challenged),
            won         = sum(challenged & overturned, na.rm = TRUE),
            ev_captured = sum(ev[challenged]),
            ev_missed   = sum(ev[!challenged & should_challenge]),
            net_runs    = sum(if_else(challenged, if_else(overturned, run_swing, -cost), 0)),
            .groups = "drop") |>
  left_join(team_names, by = "team_id") |>
  transmute(Team = team, Challenges = challenges, `Win %` = won / challenges,
            `Value captured` = ev_captured, `Value missed` = ev_missed, `Net runs` = net_runs)

catcher_board <- scored |>
  filter(challenged, challenger_role == "catcher", !is.na(ev)) |>
  group_by(Catcher = chal_player_name) |>
  summarise(Challenges = n(), `Win %` = mean(overturned),
            `Value per challenge` = mean(ev), `Total value` = sum(ev), .groups = "drop") |>
  filter(Challenges >= 30)

batter_board <- scored |>
  filter(original_call == "strike", !is.na(ev)) |>
  group_by(batter_id, Batter = batter_name) |>
  summarise(Challenges = sum(challenged & challenger_role == "batter", na.rm = TRUE),
            `Win %` = mean(overturned[challenged & challenger_role == "batter"]),
            `Value captured` = sum(ev[challenged & challenger_role == "batter"], na.rm = TRUE),
            `Value missed`   = sum(ev[!challenged & should_challenge]),
            `Discipline pctile` = first(discipline_pctile),
            .groups = "drop") |>
  filter(Challenges >= 10) |>
  mutate(`Net decision value` = `Value captured` - `Value missed`) |>
  select(-batter_id)

# ------------------------------------------------------------
# 7. Every challenge, for the player pages
#    Height is stored as a share of the hitter's own zone (0 = bottom,
#    1 = top), so challenges against tall and short hitters can be drawn on
#    one common zone.
# ------------------------------------------------------------
runners_text <- function(a, b, c) {
  out <- paste(c("1st", "2nd", "3rd")[c(a, b, c)], collapse = " & ")
  if (out == "") "Empty" else out
}

# The extra columns at the end (hands, pitch traits, base runners as
# TRUE/FALSE, balls and strikes, challenges left) let the app load any real
# challenge straight into the calculator and rebuild that exact pitch.
challenges <- scored |>
  filter(challenged) |>
  mutate(pz_norm = (pz - sz_bot) / (sz_top - sz_bot),
         runners = mapply(runners_text, on_1b, on_2b, on_3b)) |>
  transmute(game_date, inning, half, count_str, outs, runners,
            batter_id, batter_name, pitcher_name, pitch_type,
            px, pz_norm, original_call, final_call, overturned,
            p_win, run_swing, cost, ev,
            challenger_role, chal_player_id, chal_player_name,
            game_pk, play_id, balls, strikes, on_1b, on_2b, on_3b, chal_left_now,
            bat_side = as.character(bat_side), pitch_hand = as.character(pitch_hand),
            pitch_group = as.character(pitch_group), velo, pfx_x, pfx_z)

# Good challenges each batter passed on (called strikes only: those are his calls to make)
batter_missed <- scored |>
  filter(!challenged, should_challenge, original_call == "strike") |>
  mutate(pz_norm = (pz - sz_bot) / (sz_top - sz_bot)) |>
  transmute(game_date, inning, count_str, batter_id, batter_name, pitch_type,
            px, pz_norm, p_win, run_swing, ev)

# ------------------------------------------------------------
# 8. Headline facts for the About tab
# ------------------------------------------------------------
best_row <- results[grepl("^4 Boosting \\(test\\)", rownames(results)), ]
meta <- list(
  season         = 2026,
  called_pitches = nrow(scored),
  challenges     = sum(scored$challenged),
  overturn_rate  = mean(scored$overturned[scored$challenged]),
  ump_agree      = mean((scored$original_call == "strike") == (scored$p_abs_strike >= 0.5)),
  test_accuracy  = unname(best_row["accuracy"]),
  test_auc       = unname(best_row["auc"])
)

saveRDS(list(
  swing = swing_out, option = option_out,
  batter_zones = batter_zones, league_zone = league_zone, traits = traits,
  teams = teams, catcher_board = catcher_board, batter_board = batter_board,
  challenges = challenges, batter_missed = batter_missed, meta = meta
), file.path(out_dir, "app_data.rds"))

cat("App data saved to", out_dir, "\n")
print(file.info(list.files(out_dir, full.names = TRUE))[, "size", drop = FALSE])
