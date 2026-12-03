# ============================================================
# ABS Challenge Project, Part 4: Build the interactive tool
#
# What this script does
#   1. Loads the outputs of Parts 2 and 3.
#   2. Packs everything the tool needs into one small data object:
#        - the RE288 run swing for all 288 situations
#        - the cost of losing a challenge by inning
#        - the boosting model's ABS strike probability across the zone
#        - a second model of how often umpires call a strike at each spot
#        - team, catcher, and batter decision leaderboards
#   3. Writes that data into the HTML template as JSON, producing one
#      self-contained file: abs_challenge_tool.html
#
# Why precompute? The browser cannot run R or the gbm model. So I ask the
# model for its answer at every spot on a fine grid across the zone ahead of
# time, and the tool looks up the nearest grid point. That keeps the tool a
# single file that opens anywhere with no installs.
#
# Run Parts 1 through 3 first. Needs: dplyr, gbm, jsonlite.
# ============================================================

library(dplyr)
library(gbm)
library(jsonlite)

proj_dir <- "."   # the repository root; open the .Rproj so this is the working directory
out_dir  <- file.path(proj_dir, "data")

scored       <- readRDS(file.path(out_dir, "called_pitches_scored_2026.rds"))
swing_table  <- readRDS(file.path(out_dir, "re288_swing_table_2026.rds"))
option_value <- readRDS(file.path(out_dir, "option_value_2026.rds"))
final_model  <- readRDS(file.path(out_dir, "final_model_2026.rds"))
results      <- readRDS(file.path(out_dir, "model_results_2026.rds"))
games        <- readRDS(file.path(out_dir, "games_2026.rds"))

# ------------------------------------------------------------
# 1. Run swing for every situation
#    Same floor at zero as Part 3: a ball is never worse for the hitter.
# ------------------------------------------------------------
swing_out <- swing_table |>
  transmute(b = bases, o = outs, ba = balls, s = strikes,
            rs = round(pmax(run_swing, 0), 4))

# ------------------------------------------------------------
# 2. Cost of losing a challenge, by inning (innings past 9 use the 9th)
# ------------------------------------------------------------
option_out <- option_value |>
  transmute(inning, second = round(value_second, 4), last = round(value_last, 4))

# ------------------------------------------------------------
# 3. Model predictions on a grid across the zone
#
#    I draw one typical hitter's zone (the season median top and bottom)
#    and score a grid every 0.05 feet (0.6 inches), from 1.05 feet left of
#    center to 1.05 feet right, and from 1.0 to 3.85 feet high. That frames
#    the zone with about 4 inches to spare on every side, which is where every
#    real decision happens. Farther out, every call is obvious.
#
#    Pitch traits are set to the median for a right handed pitcher's pitch
#    in each group, facing a right handed hitter. The map is drawn from
#    the catcher's view.
# ------------------------------------------------------------
sz_top <- median(scored$sz_top)
sz_bot <- median(scored$sz_bot)

px_seq <- round(seq(-1.05, 1.05, by = 0.05), 2)
pz_seq <- round(seq(1.0, 3.85, by = 0.05), 2)

traits <- scored |>
  filter(challenged, pitch_hand == "R") |>
  group_by(pitch_group) |>
  summarise(velo  = median(velo,  na.rm = TRUE),
            pfx_x = median(pfx_x, na.rm = TRUE),
            pfx_z = median(pfx_z, na.rm = TRUE), .groups = "drop")

best_trees <- final_model$n.trees

grid_probs <- list()
for (g in c("fastball", "breaking", "offspeed")) {
  tr <- traits |> filter(pitch_group == g)
  grid <- expand.grid(px = px_seq, pz = pz_seq) |>
    mutate(
      sz_top = sz_top, sz_bot = sz_bot,
      side_d = (abs(px) - 17 / 24) * 12,
      top_d  = (pz - sz_top) * 12,
      bot_d  = (sz_bot - pz) * 12,
      pz_rel = (pz - (sz_top + sz_bot) / 2) * 12,
      sz_height = (sz_top - sz_bot) * 12,
      velo = tr$velo, pfx_x = tr$pfx_x, pfx_z = tr$pfx_z,
      pitch_group = factor(g, levels = c("fastball", "breaking", "offspeed")),
      bat_side    = factor("R", levels = c("L", "R")),
      pitch_hand  = factor("R", levels = c("L", "R"))
    )
  # expand.grid varies px fastest, so the vector reads row by row (one pz row at a time)
  grid_probs[[g]] <- round(predict(final_model, grid, n.trees = best_trees, type = "response"), 3)
}

# ------------------------------------------------------------
# 3b. How often the UMPIRE calls a strike at each spot
#
#     This answers a different question from the ABS model. The ABS model
#     says what the system will rule. This one says what a human umpire
#     usually calls there. Side by side, they show where calls go wrong.
#
#     Part 3 tested whether the umpire's call improves the ABS prediction.
#     It did not (test log loss 0.0699 without it, 0.0698 with it), so this
#     model is informational only. It never feeds the challenge decision.
#
#     Training data: every called pitch of 2026 (about 371,000), using the
#     umpire's original call. Height is measured as a share of each hitter's
#     own zone (0 = bottom, 1 = top), because umpires adjust to the hitter.
#     I use boosting again, with a fixed 600 trees (roughly where its own
#     out of bag estimate stopped improving in testing). Fitting takes about
#     a minute.
# ------------------------------------------------------------
ump_data <- scored |>
  transmute(ump_strike = as.integer(original_call == "strike"),
            px, pz_norm = (pz - sz_bot) / (sz_top - sz_bot),
            pitch_group, bat_side, pitch_hand)

set.seed(608)
ump_model <- gbm(ump_strike ~ px + pz_norm + pitch_group + bat_side + pitch_hand,
                 data = ump_data, distribution = "bernoulli",
                 n.trees = 600, interaction.depth = 4, shrinkage = 0.05,
                 bag.fraction = 0.5, verbose = FALSE)

grid_ump <- list()
for (g in c("fastball", "breaking", "offspeed")) {
  grid_u <- expand.grid(px = px_seq, pz = pz_seq) |>
    mutate(pz_norm     = (pz - sz_bot) / (sz_top - sz_bot),
           pitch_group = factor(g, levels = c("fastball", "breaking", "offspeed")),
           bat_side    = factor("R", levels = c("L", "R")),
           pitch_hand  = factor("R", levels = c("L", "R")))
  grid_ump[[g]] <- round(predict(ump_model, grid_u, n.trees = 600, type = "response"), 3)
}

# How often umpires and ABS disagree across the season (for the header)
ump_agree <- mean((scored$original_call == "strike") == (scored$p_abs_strike >= 0.5))

# ------------------------------------------------------------
# 4. Leaderboards (same definitions as Part 3)
# ------------------------------------------------------------
team_names <- bind_rows(
  games |> select(team_id = home_id, team = home_name),
  games |> select(team_id = away_id, team = away_name)
) |> distinct(team_id, .keep_all = TRUE)

teams <- scored |>
  filter(!is.na(ev)) |>
  group_by(team_id = chal_team_id) |>
  summarise(
    challenges = sum(challenged),
    won        = sum(challenged & overturned, na.rm = TRUE),
    ev_captured = sum(ev[challenged]),
    ev_missed   = sum(ev[!challenged & should_challenge]),
    net_runs    = sum(if_else(challenged, if_else(overturned, run_swing, -cost), 0)),
    .groups = "drop"
  ) |>
  left_join(team_names, by = "team_id") |>
  transmute(name = team, challenges, win_rate = round(won / challenges, 3),
            ev_captured = round(ev_captured, 1), ev_missed = round(ev_missed, 1),
            net_runs = round(net_runs, 1))

catchers <- scored |>
  filter(challenged, challenger_role == "catcher", !is.na(ev)) |>
  group_by(name = chal_player_name) |>
  summarise(challenges = n(),
            win_rate   = round(mean(overturned), 3),
            avg_ev     = round(mean(ev), 3),
            total_ev   = round(sum(ev), 1), .groups = "drop") |>
  filter(challenges >= 30)

batters <- scored |>
  filter(original_call == "strike", !is.na(ev)) |>
  group_by(batter_id, name = batter_name) |>
  summarise(
    challenges  = sum(challenged & challenger_role == "batter", na.rm = TRUE),
    win_rate    = mean(overturned[challenged & challenger_role == "batter"]),
    ev_captured = sum(ev[challenged & challenger_role == "batter"], na.rm = TRUE),
    ev_missed   = sum(ev[!challenged & should_challenge]),
    discipline  = first(discipline_pctile),
    .groups = "drop"
  ) |>
  filter(challenges >= 10) |>
  transmute(name, challenges, win_rate = round(win_rate, 3),
            ev_captured = round(ev_captured, 2), ev_missed = round(ev_missed, 2),
            net_value = round(ev_captured - ev_missed, 2), discipline)

# ------------------------------------------------------------
# 5. Headline facts for the tool's header and footnotes
# ------------------------------------------------------------
best_row <- results[grepl("^4 Boosting \\(test\\)", rownames(results)), ]

meta <- list(
  season = 2026,
  called_pitches = nrow(scored),
  challenges = sum(scored$challenged),
  overturn_rate = round(mean(scored$overturned[scored$challenged]), 3),
  model = "Gradient boosting (gbm)",
  test_accuracy = round(unname(best_row["accuracy"]), 3),
  test_auc = round(unname(best_row["auc"]), 3),
  sz_top = round(sz_top, 3),
  sz_bot = round(sz_bot, 3),
  ev_captured = round(sum(teams$ev_captured)),
  ev_missed = round(sum(teams$ev_missed)),
  ump_agree = round(ump_agree, 3)
)

tool_data <- list(
  meta = meta,
  swing = swing_out,
  option = option_out,
  grid = list(px = px_seq, pz = pz_seq, p = grid_probs, pu = grid_ump),
  teams = teams,
  catchers = catchers,
  batters = batters
)

json <- toJSON(tool_data, dataframe = "rows", auto_unbox = TRUE, na = "null", digits = NA)

# ------------------------------------------------------------
# 6. Write the data into the template and save the finished tool
#    The template holds the page design and code; __TOOL_DATA__ marks
#    where the data goes. I wrap it in a full HTML document so it opens
#    directly in any browser.
# ------------------------------------------------------------
template <- paste(readLines(file.path(proj_dir, "tool_template.html"), warn = FALSE, encoding = "UTF-8"),
                  collapse = "\n")
body <- sub("__TOOL_DATA__", json, template, fixed = TRUE)

page <- paste0(
  "<!doctype html>\n<html lang=\"en\">\n<head>\n",
  "<meta charset=\"utf-8\">\n",
  "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1, viewport-fit=cover\">\n",
  "</head>\n<body>\n", body, "\n</body>\n</html>\n"
)

writeLines(page, file.path(proj_dir, "abs_challenge_tool.html"), useBytes = TRUE)
cat("Wrote", file.path(proj_dir, "abs_challenge_tool.html"),
    "(", round(nchar(page, type = "bytes") / 1024), "KB )\n")
