# ============================================================
# ABS Challenge Advisor: Shiny app
# Jacob Milham, SAL 608 final project (2026 season data)
#
# HOW A SHINY APP WORKS (the 60 second version)
#   A Shiny app has two halves:
#     1. The UI (user interface): what the page looks like. Inputs (buttons,
#        dropdowns) and empty slots called outputs where results will appear.
#     2. The server: R code that runs behind the page. It reads the inputs,
#        does the math, and fills the output slots.
#   The magic is "reactivity." When a visitor changes an input, Shiny works
#   out which outputs depend on it and reruns only that code. You never
#   write "when the button is clicked, redraw the chart." You just write
#   the chart code using input$something, and Shiny keeps it current.
#
# FILES THE APP NEEDS (made by prep_app_data.R)
#   app_data/app_data.rds   lookup tables, leaderboards, player challenges
#   app_data/abs_model.rds  boosting model of the ABS call (Part 3)
#   app_data/ump_model.rds  boosting model of umpire calls
#
# Run it locally: open this file in RStudio and click "Run App".
# Packages: shiny, bslib, dplyr, ggplot2, gbm, DT (showtext optional)
# ============================================================

library(shiny)
library(bslib)    # modern layout and theming (cards, sidebars, value boxes)
library(dplyr)
library(ggplot2)
library(gbm)      # needed to run the two models live
library(DT)       # sortable, searchable tables

# ------------------------------------------------------------
# 1. Load the data once, when the app starts
#    Code outside ui and server runs a single time when the app launches,
#    and everything it creates is shared by every visitor. That is the right
#    place for anything that never changes, like data and models.
# ------------------------------------------------------------
d         <- readRDS("app_data/app_data.rds")
abs_model <- readRDS("app_data/abs_model.rds")
ump_model <- readRDS("app_data/ump_model.rds")

GROUPS <- c("fastball", "breaking", "offspeed")
SIDES  <- c("L", "R")
LEAGUE_TOP <- d$league_zone[["sz_top"]]
LEAGUE_BOT <- d$league_zone[["sz_bot"]]
PLATE_HALF <- 17 / 24   # half of the 17 inch plate, in feet

# My palette. Green, red, and bronze are the series colors that passed
# the colorblind check in Part 5. Dark green is the ink and the brand color.
# Softer versions of green and rust for the zone map fills
MAP_GO   <- "#6CC2AC"
MAP_HOLD <- "#E2B7A2"

# Dark mode. The page itself switches with CSS, but charts are drawn in R as
# images, so R needs its own set of colors for each mode. plot_cols() returns
# the right set, and every chart asks for it before drawing.
plot_cols <- function(dark = FALSE) {
  if (dark) {
    list(ink = "#E3ECE8", muted = "#9DB3AC", mid = "#22332F", go = "#2F9C82", hold = "#A8644B",
         line = "#54D8B1", zone = "#C9B27E", empty = "#1A2926", nograde = "#5C7069",
         go_text = "#DFFBF2", hold_text = "#FFE6DA")
  } else {
    list(ink = "#10302B", muted = "#5A6F69", mid = "#F1F4F2", go = MAP_GO, hold = MAP_HOLD,
         line = "#175149", zone = "#8A7548", empty = "#F6F7F6", nograde = "#9DB3AC",
         go_text = "#0B4A3F", hold_text = "#7A2E12")
  }
}

pal <- c(ink = "#10302B", pine = "#175149", muted = "#5A6F69", grid = "#E4EBE8",
         green = "#00917A", red = "#C52E19", bronze = "#B67C3B", rust = "#AF4E24",
         tan = "#AC9765", mid = "#F1F4F2")

# Chart fonts. The page itself always uses my fonts (bslib loads them in
# the visitor's browser). Charts are drawn on the server, which needs the
# showtext package to use Google fonts. If it is missing or offline, charts
# fall back to a standard sans serif, and nothing breaks.
plot_font <- "sans"
if (requireNamespace("showtext", quietly = TRUE)) {
  ok <- tryCatch({
    sysfonts::font_add_google("Public Sans", "Public Sans")
    TRUE
  }, error = function(e) FALSE)
  if (ok) {
    showtext::showtext_auto()
    plot_font <- "Public Sans"
  }
}

# ------------------------------------------------------------
# 2. Helper functions
#    Small, plain R functions that the server calls. Keeping the math here,
#    outside the reactive code, makes it easy to test on its own.
# ------------------------------------------------------------

# "1_3" style code for the runners, matching the RE288 table from Part 2
base_code <- function(runners) {
  paste0(if ("1" %in% runners) "1" else "_",
         if ("2" %in% runners) "2" else "_",
         if ("3" %in% runners) "3" else "_")
}

# Runs at stake on one call, from the RE288 table
run_swing_for <- function(bases, outs, balls, strikes) {
  v <- d$swing$run_swing[d$swing$bases == bases & d$swing$outs == outs &
                         d$swing$balls == balls & d$swing$strikes == strikes]
  if (length(v)) v else 0
}

# What a lost challenge costs: losing your second, or losing your last
cost_for <- function(inning, left) {
  if (left <= 0) return(NA_real_)
  row <- d$option[d$option$inning == min(inning, 9), ]
  if (left >= 2) row$value_second else row$value_last
}

# "a %||% b" means "a, unless it is missing, then b" (built into R 4.4+)
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

# Confidence needed to challenge: cost / (gain + cost)
break_even <- function(swing, cost) {
  ifelse(is.na(cost) | swing < 0.01, NA_real_, cost / (swing + cost))
}

# Plain language version of a probability: 0.26 -> "about 1 in 4"
one_in <- function(p) {
  if (is.na(p)) return("")
  if (p < 0.02) return("less than 1 in 50")
  if (p <= 0.5) return(paste("about 1 in", round(1 / p)))
  if (p >= 0.95) return("nearly certain")
  paste("about", round(p * 10), "in 10")
}

pct <- function(x, digits = 0) {
  ifelse(is.na(x), "n/a", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}

ordinal <- function(n) paste0(n, c("st", "nd", "rd", rep("th", 7))[n])

# Ordinals for any number: 1st, 2nd, 3rd, 4th ... 11th, 12th, 13th ... 21st
ordinal_any <- function(n) {
  suffix <- if (n %% 100 %in% 11:13) "th" else switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
  paste0(n, suffix)
}

# The heart of the live version: score a grid of spots across one hitter's
# zone with both models. Each row of the grid is one spot, 0.6 inches apart.
# I build exactly the features the models were trained on (Part 3), so the
# predictions mean the same thing they did there.
# score_spots() scores any list of spots, so the same code serves both the
# map's grid and the one exact spot the user has selected (which can sit
# between grid points once the arrow keys nudge it by a tenth of an inch).
zone_grid <- function(sz_top, sz_bot, group, bat_side, pitch_hand, traits = NULL) {
  g <- expand.grid(px = seq(-1.05, 1.05, by = 0.05),
                   pz = seq(round(sz_bot - 0.6, 2), round(sz_top + 0.6, 2), by = 0.05))
  score_spots(g, sz_top, sz_bot, group, bat_side, pitch_hand, traits)
}

# `traits` is optional: pass a real pitch's velocity and movement to score
# that exact pitch, or leave it out to use the typical pitch of this type.
score_spots <- function(g, sz_top, sz_bot, group, bat_side, pitch_hand, traits = NULL) {
  tr <- if (is.null(traits)) d$traits[d$traits$pitch_group == group & d$traits$pitch_hand == pitch_hand, ] else traits
  g <- g |>
    mutate(sz_top = sz_top, sz_bot = sz_bot,
           side_d = (abs(px) - PLATE_HALF) * 12,
           top_d  = (pz - sz_top) * 12,
           bot_d  = (sz_bot - pz) * 12,
           pz_rel = (pz - (sz_top + sz_bot) / 2) * 12,
           sz_height = (sz_top - sz_bot) * 12,
           pz_norm = (pz - sz_bot) / (sz_top - sz_bot),
           velo = tr$velo, pfx_x = tr$pfx_x, pfx_z = tr$pfx_z,
           pitch_group = factor(group, levels = GROUPS),
           bat_side    = factor(bat_side, levels = SIDES),
           pitch_hand  = factor(pitch_hand, levels = SIDES))
  g$p_abs <- predict(abs_model, g, n.trees = abs_model$n.trees, type = "response")
  g$p_ump <- predict(ump_model, g, n.trees = ump_model$n.trees, type = "response")
  g
}

# Index of the grid cell closest to a mouse position
nearest <- function(g, x, y) which.min((g$px - x)^2 + (g$pz - y)^2)

# How a situation feels, in words, from the confidence needed. The same
# language as the Break-even tab: a low bar means challenge on a hunch,
# a high bar means only challenge a sure thing.
bar_phrase <- function(be) {
  if (be < 0.15) "Challenge on a hunch"
  else if (be < 0.35) "Challenge when fairly sure"
  else if (be < 0.55) "Challenge only when confident"
  else "Only challenge a sure thing"
}

# Describe a spot in words: "9.6 in right of center, 29.0 in high".
# Both directions are in inches, so every tenth of an inch nudge shows up.
spot_words <- function(px, pz) {
  x_in <- px * 12
  if (abs(x_in) < 0.05) sprintf("over the center, %.1f in high", pz * 12)
  else sprintf("%.1f in %s, %.1f in high", abs(x_in), if (x_in < 0) "left of center" else "right of center", pz * 12)
}

# The game situation in one line, so viewers can confirm what they set:
# "5th inning, 1 out, runner on 1st, 1-1 count, 2 challenges left"
situation_line <- function(inning, outs, runners, count, left, call, group) {
  inn  <- if (inning >= 10) "Extra innings" else paste(ordinal(inning), "inning")
  out  <- c("no outs", "1 out", "2 outs")[outs + 1]
  base <- c("1" = "1st", "2" = "2nd", "3" = "3rd")
  run  <- if (length(runners) == 0) "bases empty"
          else if (length(runners) == 3) "bases loaded"
          else paste(if (length(runners) == 1) "runner on" else "runners on",
                     paste(base[sort(runners)], collapse = " and "))
  ch   <- c("no challenges left", "1 challenge left", "2 challenges left")[left + 1]
  paste(inn, out, run, paste(count, "count"), paste("called", call, "on a", group), ch, sep = "  \u00b7  ")
}

# Where to write "Challenge" and "Hold" on the map. For each region I pick
# the spot farthest from the other region, so the word sits well inside its
# own color and never on top of the challenge line. `avoid` is a box (in feet)
# to keep clear, used for the "Rulebook zone" label.
label_spot <- function(g, in_region, avoid) {
  cand <- which(in_region & abs(g$px) <= 0.82 &
                g$pz >= min(g$pz) + 0.25 & g$pz <= max(g$pz) - 0.25 &
                !(g$px >= avoid[1] & g$px <= avoid[2] & g$pz >= avoid[3] & g$pz <= avoid[4]))
  other <- which(!in_region)
  if (length(cand) < 8) return(NULL)
  if (length(other) == 0) return(cand[which.min(g$px[cand]^2 + (g$pz[cand] - mean(g$pz))^2)])
  # thin the opposite region to every other spot to keep this fast
  other <- other[seq(1, length(other), by = 2)]
  far <- sqrt(vapply(cand, function(i) min((g$px[other] - g$px[i])^2 + (g$pz[other] - g$pz[i])^2), numeric(1)))
  # Many spots tie for "farthest" in a tall zone, so among the spots within
  # 90% of the best, take the one nearest the middle of the map
  top <- cand[far >= 0.9 * max(far)]
  mid_z <- (min(g$pz) + max(g$pz)) / 2
  top[which.min(g$px[top]^2 + (g$pz[top] - mid_z)^2)]
}

# Pitch video. Baseball Savant has a page for every pitch at
#   https://baseballsavant.mlb.com/sporty-videos?playId=<play id>
# and the page's HTML holds a <source src="https://sporty-clips.mlb.com/....mp4">
# tag with the clip. savant_clip() downloads that page on the server, pulls the
# MP4 address out with a regular expression, and remembers the answer so each
# pitch is only looked up once. It returns NA if anything goes wrong (Savant
# down, page changed, no clip yet), and the app then falls back to showing the
# Savant page itself. Video belongs to MLB; the app only points to it.
savant_page <- function(play_id) sprintf("https://baseballsavant.mlb.com/sporty-videos?playId=%s", play_id)
clip_cache <- new.env()
savant_clip <- function(play_id) {
  if (is.null(play_id) || is.na(play_id) || play_id == "") return(NA_character_)
  if (!is.null(clip_cache[[play_id]])) return(clip_cache[[play_id]])
  old <- options(timeout = 8); on.exit(options(old))
  read_page <- function(u) {
    con <- url(u, method = "libcurl",
               headers = c("User-Agent" = "Mozilla/5.0 (ABS Challenge Advisor, SAL 608 class project)"))
    on.exit(close(con))   # always close the connection, even if reading fails
    paste(readLines(con, warn = FALSE), collapse = "\n")
  }
  html <- tryCatch(suppressWarnings(read_page(savant_page(play_id))), error = function(e) NA_character_)
  if (is.na(html)) return(NA_character_)   # don't cache failures, so a retry can work later
  hit <- regmatches(html, regexpr("https://sporty-clips\\.mlb\\.com/[^\"'<> ]+?\\.mp4", html, perl = TRUE))
  clip <- if (length(hit)) hit[1] else NA_character_
  clip_cache[[play_id]] <- clip
  clip
}

# The video block: the clip itself when I found it, otherwise the Savant
# page shown in a frame. Either way there is a link to open it on Savant.
pitch_video_ui <- function(play_id, clip) {
  link <- tags$a(href = savant_page(play_id), target = "_blank", rel = "noopener", "Open on Baseball Savant")
  player <- if (!is.na(clip)) {
    tags$video(src = clip, controls = NA, autoplay = NA, muted = NA, playsinline = NA, preload = "auto",
               class = "pitch-video", `aria-label` = "Video of this pitch")
  } else {
    tags$iframe(src = savant_page(play_id), class = "pitch-frame", title = "This pitch on Baseball Savant", loading = "lazy")
  }
  div(class = "video-box", player,
      div(class = "video-credit", "Video: MLB, via Baseball Savant. ", link))
}

# The selected spot, drawn as a baseball at true size. A baseball is about
# 2.9 inches across, so its radius is 1.45 / 12 feet, in the same units as the
# zone map. Because the map uses coord_fixed(), the ball stays round and its size
# next to the 17 inch plate is real. Returns a list of layers that can be added
# to a ggplot with +.
BALL_R <- 1.45 / 12
baseball_layers <- function(cx, cy, r = BALL_R) {
  t <- seq(0, 2 * pi, length.out = 72)
  ball <- data.frame(x = cx + r * cos(t), y = cy + r * sin(t))
  # Each seam is part of a circle that bulges in from one side of the ball
  seam <- function(side) {
    a  <- seq(-1.05, 1.05, length.out = 30)
    sx <- cx + side * (1.55 * r - 0.95 * r * cos(a))
    sy <- cy + 0.95 * r * sin(a)
    keep <- (sx - cx)^2 + (sy - cy)^2 <= (0.93 * r)^2
    data.frame(x = sx[keep], y = sy[keep])
  }
  # Little stitches: short ticks across each seam
  stitches <- function(sm) {
    idx <- seq(2, nrow(sm) - 1, by = 3)
    do.call(rbind, lapply(idx, function(j) {
      dx <- sm$x[j + 1] - sm$x[j - 1]; dy <- sm$y[j + 1] - sm$y[j - 1]
      len <- sqrt(dx^2 + dy^2); nx <- -dy / len; ny <- dx / len
      data.frame(x = sm$x[j] - nx * 0.12 * r, y = sm$y[j] - ny * 0.12 * r,
                 xend = sm$x[j] + nx * 0.12 * r, yend = sm$y[j] + ny * 0.12 * r)
    }))
  }
  left <- seam(-1); right <- seam(1)
  red <- "#C52E19"
  list(
    # a soft shadow so the ball lifts off the colors underneath
    annotate("polygon", x = ball$x + 0.012, y = ball$y - 0.012, fill = "black", alpha = 0.25),
    annotate("polygon", x = ball$x, y = ball$y, fill = "#FBFAF5", colour = "#8E8A80", linewidth = 0.5),
    annotate("path", x = left$x,  y = left$y,  colour = red, linewidth = 0.6),
    annotate("path", x = right$x, y = right$y, colour = red, linewidth = 0.6),
    annotate("segment", x = stitches(left)$x, y = stitches(left)$y,
             xend = stitches(left)$xend, yend = stitches(left)$yend, colour = red, linewidth = 0.45),
    annotate("segment", x = stitches(right)$x, y = stitches(right)$y,
             xend = stitches(right)$xend, yend = stitches(right)$yend, colour = red, linewidth = 0.45)
  )
}

# A two column "label: value" block, used by the readouts
info_rows <- function(labels, values) {
  tags$table(class = "info-rows",
             lapply(seq_along(labels), function(i)
               tags$tr(tags$td(labels[i]), tags$td(values[i]))))
}

# Choices for the dropdowns
batter_choices <- c("Typical hitter (league median zone)" = "typical",
                    setNames(as.character(d$batter_zones$batter_id), d$batter_zones$batter_name))

catcher_list <- d$challenges |>
  filter(challenger_role == "catcher") |>
  count(chal_player_id, chal_player_name) |>
  filter(n >= 10) |>
  arrange(desc(n))

batter_list <- d$challenges |>
  filter(challenger_role == "batter") |>
  count(chal_player_id, chal_player_name) |>
  filter(n >= 5) |>
  arrange(desc(n))

inning_choices <- c(setNames(1:9, ordinal(1:9)), "10th or later" = 10)

# The 12 counts, in reading order for the 4 by 3 grid
count_choices <- as.vector(t(outer(0:3, 0:2, paste, sep = "-")))

# ------------------------------------------------------------
# 3. Theme
#    bs_theme() styles the whole app at once. bslib turns these settings
#    into the page's CSS. font_google(local = FALSE) means the visitor's
#    browser loads the fonts straight from Google.
# ------------------------------------------------------------
app_theme <- bs_theme(
  version = 5,
  bg = "#FFFFFF", fg = pal[["ink"]],
  primary = pal[["pine"]], secondary = pal[["tan"]],
  success = pal[["green"]], danger = pal[["red"]], warning = pal[["bronze"]],
  base_font    = font_google("Public Sans", local = FALSE),
  heading_font = font_google("Fraunces", local = FALSE),
  code_font    = font_google("IBM Plex Mono", local = FALSE),
  # The colors Bootstrap uses when dark mode is on: a deep green-black page
  # instead of plain gray, so it still feels like the same app
  "body-bg-dark" = "#0F1D1A", "body-color-dark" = "#E3ECE8"
)

# A little extra CSS for things bs_theme does not cover
app_css <- HTML(sprintf("
  .bslib-value-box .value-box-value { font-family: Fraunces, Georgia, serif; font-variant-numeric: tabular-nums; }
  .verdict { background: %s; border-radius: 6px; padding: 12px 16px; margin: 0; font-size: 1.02rem; }
  .verdict .why { display: block; margin-top: 4px; font-size: 0.88rem; color: %s; }
  .info-rows { width: 100%%; font-size: 0.92rem; font-variant-numeric: tabular-nums; }
  .info-rows td { padding: 3px 0; }
  .info-rows td:first-child { color: %s; padding-right: 12px; }
  .info-rows td:last-child { text-align: right; font-family: 'IBM Plex Mono', monospace; white-space: nowrap; }
  .group-label { font-size: 0.72rem; font-weight: 600; letter-spacing: 0.08em; text-transform: uppercase; color: %s; margin: 14px 0 4px; }
  .pill { display: inline-block; padding: 3px 12px; border-radius: 99px; font-weight: 700; font-size: 0.78rem; letter-spacing: 0.06em; text-transform: uppercase; }
  .pill-go { background: %s; color: #fff; } .pill-hold { background: %s; color: #fff; } .pill-na { background: %s; color: %s; }
  .key-bar { height: 10px; border-radius: 3px; margin: 6px 0 2px; }
  .key-ends { display: flex; justify-content: space-between; gap: 12px; font-size: 0.8rem; color: %s; }
  .key-line { display: flex; align-items: center; gap: 8px; font-size: 0.8rem; color: %s; margin-top: 6px; }
  .key-line span.l { width: 22px; border-top: 2px solid %s; }
  .key-line span.d { width: 22px; border-top: 2px dashed %s; }
  .card-header .shiny-input-container { margin-bottom: 0; }
  .card-header .form-check-inline { margin-bottom: 0; }
",
pal[["mid"]], pal[["muted"]], pal[["muted"]], pal[["muted"]],
pal[["green"]], pal[["rust"]], pal[["grid"]], pal[["muted"]],
pal[["muted"]], pal[["muted"]], pal[["ink"]], pal[["tan"]]))

# Styles for the redesigned controls, banner, value boxes, and loading spinner.
# These only restyle Shiny's standard inputs with CSS: underneath they are still
# plain radioButtons() and checkboxGroupInput(), so the server code reads them
# exactly the same way.
#
# How the button look works: Shiny draws each choice as
#   <label> <input type="radio"> <span>Text</span> </label>
# I hide the little round input and style the <span> as a button. The rule
# "input:checked + span" means "the span right after a checked input," which
# is how the selected button gets filled in.
ui_css <- HTML(sprintf("
  /* ---- Segmented buttons ---- */
  .seg .shiny-options-group { display: flex; flex-wrap: wrap; gap: 4px; }
  .seg .shiny-options-group > label { display: inline-flex !important; width: auto !important; flex: 0 0 auto;
                                      margin: 0 !important; padding: 0 !important; }
  .seg input[type=radio], .seg input[type=checkbox] { position: absolute; opacity: 0; width: 1px; height: 1px; }
  .seg label span { display: inline-block; min-width: 40px; text-align: center; padding: 5px 11px;
                    border: 1px solid #C9D7D2; border-radius: 6px; background: #fff; font-weight: 600;
                    font-size: 0.86rem; cursor: pointer; transition: background-color 120ms, border-color 120ms; }
  .seg label span:hover { border-color: %1$s; }
  .seg input:checked + span { background: %1$s; border-color: %1$s; color: #fff; }
  .seg input:focus-visible + span { outline: 2px solid %2$s; outline-offset: 2px; }

  /* ---- Count grid: 4 rows of balls by 3 columns of strikes ---- */
  .count-grid .shiny-options-group { display: grid; grid-template-columns: repeat(3, 1fr); gap: 4px; }
  .count-grid .shiny-options-group > label { width: 100%% !important; }
  .count-grid label span { width: 100%%; font-family: 'IBM Plex Mono', monospace; }

  /* ---- Base diamond: three checkboxes placed on a diamond ---- */
  .diamond .shiny-options-group { position: relative; width: 130px; height: 104px; margin: 2px 0 0 4px; }
  .diamond .shiny-options-group::before { content: ''; position: absolute; left: 41px; top: 27px; width: 48px; height: 48px;
                                          border: 2px solid #C9D7D2; transform: rotate(45deg); }
  .diamond .shiny-options-group::after { content: ''; position: absolute; left: 57px; top: 77px; width: 16px; height: 16px;
                                         background: #C9D7D2; transform: rotate(45deg); }
  .diamond .shiny-options-group > label { position: absolute !important; margin: 0 !important; padding: 0 !important; width: auto !important; }
  .diamond .shiny-options-group > label:nth-child(1) { left: 85px; top: 37px; }  /* 1st base, on the right */
  .diamond .shiny-options-group > label:nth-child(2) { left: 51px; top: 3px; }   /* 2nd base, at the top */
  .diamond .shiny-options-group > label:nth-child(3) { left: 17px; top: 37px; }  /* 3rd base, on the left */
  .diamond .form-group { margin-bottom: 0; }
  .diamond input { position: absolute; opacity: 0; width: 1px; height: 1px; }
  .diamond label span { display: block; width: 28px; height: 28px; transform: rotate(45deg); border: 2px solid %3$s;
                        background: #fff; border-radius: 3px; cursor: pointer; font-size: 0; z-index: 1; position: relative; }
  .diamond input:checked + span { background: %4$s; border-color: %4$s; }
  .diamond input:focus-visible + span { outline: 2px solid %1$s; outline-offset: 2px; }
  .diamond-row { display: flex; align-items: center; gap: 12px; }
  .diamond-row .runner-text { font-size: 0.85rem; color: %3$s; line-height: 1.35; }
  .diamond-row .runner-text b { display: block; color: %5$s; font-size: 0.95rem; }

  /* ---- Decision banner ---- */
  .banner { display: flex; flex-wrap: wrap; align-items: center; gap: 14px 22px; border-radius: 8px;
            padding: 14px 20px; color: #fff; margin-bottom: 16px; }
  .banner-rule { background: %1$s; }
  .banner .sit-line { flex: 1 1 100%%; font-size: 0.78rem; letter-spacing: 0.04em; opacity: 0.85;
                      padding-bottom: 10px; border-bottom: 1px solid rgba(255,255,255,0.2); }
  .banner-na .sit-line { border-bottom-color: #C9D7D2; }

  .banner-go { background: %1$s; } .banner-hold { background: %6$s; } .banner-na { background: #E4EBE8; color: %5$s; }
  .banner .call { flex: 0 0 auto; min-width: 200px; padding-right: 22px; border-right: 1px solid rgba(255,255,255,0.35); }
  .banner-na .call { border-right-color: #C9D7D2; }
  .banner .call .big { font-family: Fraunces, Georgia, serif; font-weight: 700; font-size: 1.7rem; line-height: 1.05; letter-spacing: 0.01em; }
  .banner .call .small { font-size: 0.8rem; opacity: 0.9; margin-top: 4px; }
  .banner .rule { flex: 1 1 320px; font-size: 0.98rem; }
  .banner .rule .why { display: block; font-size: 0.84rem; opacity: 0.85; margin-top: 4px; }

  /* ---- Compact value boxes; the confidence box is tinted green ---- */
  .bslib-value-box { min-height: 0 !important; }
  .bslib-value-box .value-box-area { padding: 12px 16px !important; }
  .bslib-value-box .value-box-area { align-items: flex-start !important; text-align: left; }
  .bslib-value-box .value-box-title { font-size: 0.82rem !important; margin-bottom: 2px; display: flex !important;
                                      flex-direction: row !important; align-items: center; gap: 6px; color: %3$s; }
  .bslib-value-box .value-box-value { font-family: 'IBM Plex Mono', monospace; font-size: 1.85rem !important;
                                      font-weight: 600; line-height: 1.15; margin-bottom: 0; color: %5$s; }
  .bslib-value-box p, .bslib-value-box .shiny-text-output { font-size: 0.8rem; margin: 0; }
  .vb-accent { background: #E6F4EF !important; border: 1px solid %7$s !important; }
  .vb-accent .value-box-value { color: %1$s; }

  /* ---- Loading spinner: Shiny adds the class 'recalculating' to an output
         while it redraws, so I show a spinner on the maps during that time ---- */
  .recalculating { opacity: 0.55; transition: opacity 150ms; }
  #zone_map.recalculating, #p_map.recalculating, #be_plot.recalculating { position: relative; }
  #zone_map.recalculating::after, #p_map.recalculating::after, #be_plot.recalculating::after {
    content: ''; position: absolute; top: 50%%; left: 50%%; width: 38px; height: 38px; margin: -19px 0 0 -19px;
    border: 3px solid %1$s; border-top-color: transparent; border-radius: 50%%; animation: abs-spin 0.8s linear infinite; }
  @keyframes abs-spin { to { transform: rotate(360deg); } }

  /* ---- Dark mode. Bootstrap marks the page with data-bs-theme='dark', so every
         rule below only applies while dark mode is on ---- */
  [data-bs-theme=dark] .seg label span { background-color: #172724; border-color: #344843; color: #E3ECE8; }
  [data-bs-theme=dark] .seg input:checked + span { background: %7$s; border-color: %7$s; color: #fff; }
  [data-bs-theme=dark] .diamond .shiny-options-group::before { border-color: #344843; }
  [data-bs-theme=dark] .diamond .shiny-options-group::after { background: #344843; }
  [data-bs-theme=dark] .diamond label span { background: #172724; border-color: #9DB3AC; }
  [data-bs-theme=dark] .diamond input:checked + span { background: %4$s; border-color: %4$s; }
  [data-bs-theme=dark] .diamond-row .runner-text, [data-bs-theme=dark] .group-label,
  [data-bs-theme=dark] .info-rows td:first-child, [data-bs-theme=dark] .key-ends,
  [data-bs-theme=dark] .key-line, [data-bs-theme=dark] .bslib-value-box .value-box-title { color: #9DB3AC; }
  [data-bs-theme=dark] .diamond-row .runner-text b, [data-bs-theme=dark] .bslib-value-box .value-box-value { color: #E3ECE8; }
  [data-bs-theme=dark] .banner-go, [data-bs-theme=dark] .banner-rule { background: #0B4A40; }
  [data-bs-theme=dark] .grid-note { color: #9DB3AC; }
  [data-bs-theme=dark] .banner-hold { background: #8E3F1E; }
  [data-bs-theme=dark] .banner-na { background: #22332F; color: #E3ECE8; }
  [data-bs-theme=dark] .banner-na .call { border-right-color: #344843; }
  [data-bs-theme=dark] .pill-na { background: #22332F; color: #9DB3AC; }
  [data-bs-theme=dark] .vb-accent { background: #123630 !important; }
  [data-bs-theme=dark] .vb-accent .value-box-value { color: #54D8B1; }
  [data-bs-theme=dark] .recalculating::after { border-color: #54D8B1; border-top-color: transparent; }
  @media (prefers-reduced-motion: reduce) { #zone_map.recalculating::after, #p_map.recalculating::after, #be_plot.recalculating::after { animation: none; } }
", pal[["pine"]], pal[["bronze"]], pal[["muted"]], pal[["bronze"]], pal[["ink"]], pal[["rust"]], pal[["green"]]))

# R's sprintf() only accepts format text up to 8,192 characters, so the
# styles for the gauge, count shading, and presenter view live in a second block.
ui_css2 <- HTML(sprintf("
  /* The gauge gets its own full width row. Newer Shiny versions can make an
     output's own box invisible to the layout, so the width goes on a wrapper. */
  .gauge-wrap { flex: 1 1 100%%; width: 100%%; min-width: 0; display: block; }

  /* ---- Win chance gauge: a bar filled to the chance a challenge wins at the
         selected spot, with a white tick at the confidence needed ---- */
  .gauge-head { display: flex; justify-content: space-between; align-items: baseline; gap: 12px;
                font-size: 0.82rem; margin: 2px 0 6px; }
  .gauge-head .where { opacity: 0.85; }
  .gauge-pill { font-weight: 700; font-size: 0.74rem; letter-spacing: 0.08em; text-transform: uppercase;
                padding: 2px 10px; border-radius: 99px; color: %1$s; white-space: nowrap; }
  .gauge-pill.go { background: #54D8B1; } .gauge-pill.hold { background: #F2B39A; }
  .gauge { position: relative; height: 16px; border-radius: 8px; background: rgba(255,255,255,0.16); }
  .gauge-fill { position: absolute; left: 0; top: 0; bottom: 0; border-radius: 8px; transition: width 120ms; }
  .gauge-fill.go { background: #54D8B1; } .gauge-fill.hold { background: #F2B39A; }
  .gauge-tick { position: absolute; top: -5px; bottom: -5px; width: 3px; margin-left: -1.5px;
                background: #fff; border-radius: 2px; box-shadow: 0 0 0 1px rgba(0,0,0,0.25); }
  .gauge-scale { position: relative; height: 18px; font-size: 0.74rem; margin-top: 4px; }
  .gauge-scale span { position: absolute; transform: translateX(-50%%); white-space: nowrap; }
  .gauge-scale span.end0 { transform: none; left: 0; } .gauge-scale span.end1 { transform: translateX(-100%%); left: 100%%; }
  .gauge-scale span.need { font-weight: 700; }

  /* ---- Real pitch: the pick card on player pages and the strip in the calculator ---- */
  .pick-card { display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 12px;
               border: 1px solid #C9D7D2; border-left: 5px solid #B67C3B; border-radius: 8px; padding: 12px 16px; margin-bottom: 16px; }
  .pick-card .what { font-size: 0.95rem; } .pick-card .what .meta { display: block; font-size: 0.82rem; color: %2$s; margin-top: 2px; }
  .real-strip { border-left: 5px solid #B67C3B; background: #F6F1E8; border-radius: 8px; padding: 10px 16px; margin-bottom: 12px;
                font-size: 0.9rem; display: flex; flex-wrap: wrap; gap: 6px 16px; align-items: baseline; justify-content: space-between; }
  .real-strip .tag { font-size: 0.72rem; font-weight: 700; letter-spacing: 0.08em; text-transform: uppercase; color: #8A5A22; margin-right: 8px; }
  .real-strip .changed { display: block; font-size: 0.82rem; color: #8A5A22; margin-top: 2px; }
  [data-bs-theme=dark] .real-strip { background: #2A2418; }
  [data-bs-theme=dark] .real-strip .tag, [data-bs-theme=dark] .real-strip .changed { color: #E2B98A; }
  [data-bs-theme=dark] .pick-card { border-color: #344843; border-left-color: #B67C3B; }
  [data-bs-theme=dark] .pick-card .what .meta { color: #9DB3AC; }

  /* ---- Cost by inning sparkline ---- */
  .spark { display: block; margin-top: 6px; color: %2$s; overflow: visible; }
  .spark-dot { fill: #AF4E24; stroke: #fff; stroke-width: 1.5; }
  .spark-axis { display: flex; justify-content: space-between; font-size: 0.7rem !important; color: %2$s; margin-top: -2px; }
  .spark-axis .spark-now { font-style: italic; }
  [data-bs-theme=dark] .spark, [data-bs-theme=dark] .spark-axis { color: #9DB3AC; }
  [data-bs-theme=dark] .spark-dot { stroke: #0F1D1A; }

  /* ---- Share link ---- */
  .share-row { margin-top: 18px; padding-top: 14px; border-top: 1px solid #E4EBE8; }
  .copy-msg { display: block; min-height: 1.2em; font-size: 0.8rem; color: #00917A; margin-top: 4px; text-align: center; }
  [data-bs-theme=dark] .share-row { border-top-color: #344843; }
  [data-bs-theme=dark] .btn-outline-primary { color: #54D8B1; border-color: #54D8B1; }
  [data-bs-theme=dark] .btn-outline-primary:hover { background: #54D8B1; color: #0F1D1A; }
  [data-bs-theme=dark] .copy-msg { color: #54D8B1; }

  /* ---- Pitch video ---- */
  .pick-card .what { flex: 1 1 320px; }
  .pick-card .video-box { flex: 1 1 100%%; }
  .pick-actions { display: flex; flex-wrap: wrap; gap: 8px; align-items: center; }
  .pitch-video { width: 100%%; max-width: 720px; aspect-ratio: 16 / 9; background: #000; border-radius: 6px; display: block; }
  .pitch-frame { width: 100%%; max-width: 720px; height: 520px; border: 1px solid #C9D7D2; border-radius: 6px; display: block; }
  .video-credit { font-size: 0.76rem; color: %2$s; margin-top: 4px; }
  .modal .pitch-video, .modal .pitch-frame { max-width: 100%%; }

  /* ---- The ball layer sits exactly on top of the map ---- */
  .map-stack { position: relative; }
  .map-stack #zone_ball { position: absolute; top: 0; left: 0; right: 0; cursor: crosshair; }
  #zone_ball.recalculating { opacity: 1; }
  #zone_ball.recalculating::after { display: none; }
  .map-hint { font-size: 0.78rem; color: %2$s; text-align: center; margin: 4px 0 0; }
  [data-bs-theme=dark] .map-hint { color: #9DB3AC; }

  /* ---- Count grid shaded by runs at stake. The server sends one number per
         count (--heat, from 0 to about 0.6) and the tint is layered on top of the
         button color, so it works in light and dark mode ---- */
  .count-grid label span { background-image: linear-gradient(rgba(182,124,59,var(--heat,0)), rgba(182,124,59,var(--heat,0))); }
  .count-grid input:checked + span { background-image: none; }
  .grid-note { font-size: 0.76rem; color: %2$s; margin: -6px 0 14px; }

  /* ---- Player pages: the one sentence summary ---- */
  .lead-sentence { font-family: Fraunces, Georgia, serif; font-size: 1.18rem; line-height: 1.45; margin: 0 0 16px; }

  /* ---- Presenter view: bigger type for recording or projecting ---- */
  body.presenter .banner .call .big { font-size: 2.3rem; }
  body.presenter .banner .rule { font-size: 1.15rem; }
  body.presenter .banner .sit-line, body.presenter .gauge-head { font-size: 0.95rem; }
  body.presenter .gauge { height: 22px; border-radius: 11px; }
  body.presenter .bslib-value-box .value-box-value { font-size: 2.3rem !important; }
  body.presenter .bslib-value-box .value-box-title { font-size: 0.95rem !important; }
  body.presenter .info-rows { font-size: 1.02rem; }
  /* The presenter switch in the top bar: centered with the tabs, with a white
     knob and a mint track when on, so it reads on the dark green bar */
  .navbar .bslib-nav-item.form-inline { display: flex; align-items: center; }
  .navbar .bslib-nav-item .shiny-input-container { margin-bottom: 0 !important; width: auto; }
  .navbar .form-switch { display: flex; align-items: center; gap: 8px; margin: 0 12px 0 0; min-height: 0; }
  .navbar .form-switch .form-check-input { margin-top: 0; cursor: pointer; background-color: rgba(255,255,255,0.15);
      border-color: rgba(255,255,255,0.55);
      --bs-form-switch-bg: url(\"data:image/svg+xml,%%3csvg xmlns='http://www.w3.org/2000/svg' viewBox='-4 -4 8 8'%%3e%%3ccircle r='3' fill='%%23fff'/%%3e%%3c/svg%%3e\"); }
  .navbar .form-switch .form-check-input:checked { background-color: #54D8B1; border-color: #54D8B1; }
  .navbar .form-switch .form-check-label { color: rgba(255,255,255,0.85); font-size: 0.9rem; cursor: pointer; }
", pal[["ink"]], pal[["muted"]]))

# Tom Tango's published break-even chart ("Cost/Benefit Analysis of Making an
# ABS Challenge, Part 3 of 3", tangotiger.com, Feb 19, 2026), copied cell by
# cell. Each row is a base state and outs; the 12 numbers are the counts in
# the order 0-0, 1-0, 2-0, 3-0, 0-1, 1-1, 2-1, 3-1, 0-2, 1-2, 2-2, 3-2
# (balls change fastest, as in his chart). Values are percents.
tango_txt <- "
___ 0 73 60 50 46 71 64 51 37 55 50 40 24
___ 1 80 70 60 56 78 72 61 47 63 59 49 32
___ 2 88 82 76 73 85 82 75 65 73 69 62 47
1__ 0 63 50 39 35 61 54 40 28 44 39 30 17
1__ 1 70 59 49 45 65 60 49 37 48 44 35 22
1__ 2 78 72 64 60 71 69 62 51 56 51 43 31
_2_ 0 65 60 52 47 56 54 48 39 39 34 28 19
_2_ 1 72 68 61 57 61 60 56 48 44 40 33 25
_2_ 2 76 79 76 73 63 64 67 66 46 42 37 31
12_ 0 54 41 32 28 50 44 32 22 33 29 22 12
12_ 1 59 47 37 33 54 48 37 26 37 32 25 15
12_ 2 67 62 55 50 56 54 50 42 39 34 29 20
__3 0 66 58 49 45 57 54 47 36 40 36 29 19
__3 1 64 67 63 59 49 50 52 50 32 28 24 19
__3 2 74 77 74 70 61 62 64 63 44 39 34 28
1_3 0 58 50 41 37 49 46 39 29 32 28 23 15
1_3 1 58 56 50 45 45 45 43 37 29 25 21 15
1_3 2 66 65 60 55 53 53 52 46 36 32 27 20
_23 0 61 58 51 46 50 48 45 38 33 29 24 17
_23 1 59 66 66 61 42 43 50 53 26 23 19 17
_23 2 65 70 69 65 49 50 55 56 32 28 24 20
123 0 48 37 29 25 43 38 28 19 27 24 18 10
123 1 47 37 29 25 41 36 28 19 26 22 17 10
123 2 48 37 29 25 42 37 28 19 27 23 18 10"
tango_be <- local({
  raw <- read.table(text = tango_txt, colClasses = c("character", "integer", rep("numeric", 12)))
  do.call(rbind, lapply(seq_len(nrow(raw)), function(i)
    data.frame(bases = raw$V1[i], outs = raw$V2[i], strikes = rep(0:2, each = 4), balls = rep(0:3, 3),
               be = unlist(raw[i, 3:14]) / 100, row.names = NULL)))
})

# Team abbreviations, for labels on the team scatter
team_abbr <- c("Arizona Diamondbacks" = "ARI", "Athletics" = "ATH", "Atlanta Braves" = "ATL", "Baltimore Orioles" = "BAL",
               "Boston Red Sox" = "BOS", "Chicago Cubs" = "CHC", "Chicago White Sox" = "CWS", "Cincinnati Reds" = "CIN",
               "Cleveland Guardians" = "CLE", "Colorado Rockies" = "COL", "Detroit Tigers" = "DET", "Houston Astros" = "HOU",
               "Kansas City Royals" = "KC", "Los Angeles Angels" = "LAA", "Los Angeles Dodgers" = "LAD", "Miami Marlins" = "MIA",
               "Milwaukee Brewers" = "MIL", "Minnesota Twins" = "MIN", "New York Mets" = "NYM", "New York Yankees" = "NYY",
               "Philadelphia Phillies" = "PHI", "Pittsburgh Pirates" = "PIT", "San Diego Padres" = "SD", "San Francisco Giants" = "SF",
               "Seattle Mariners" = "SEA", "St. Louis Cardinals" = "STL", "Tampa Bay Rays" = "TB", "Texas Rangers" = "TEX",
               "Toronto Blue Jays" = "TOR", "Washington Nationals" = "WSH")

# Phone layout helpers. On phones the sidebars fold away, so each tab gets a
# big button at the top that opens its panel ("Change the situation"), and
# each panel gets a "Done" button at the bottom that closes it again. Both are
# hidden on wider screens by CSS (class "phone-only"). The JavaScript in the
# page header does the opening and closing by clicking bslib's own toggle.
open_panel_btn <- function(target, label) {
  tags$button(type = "button", class = "btn btn-primary w-100 open-panel phone-only", `data-target` = target,
              HTML('<svg width="16" height="16" viewBox="0 0 16 16" aria-hidden="true" style="margin-right:6px;vertical-align:-2px"><path d="M2 4h12M2 8h12M2 12h12" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/><circle cx="5" cy="4" r="1.6" fill="currentColor"/><circle cx="11" cy="8" r="1.6" fill="currentColor"/><circle cx="7" cy="12" r="1.6" fill="currentColor"/></svg>'),
              label)
}
close_panel_btn <- function(target, label = "Done") {
  tags$button(type = "button", class = "btn btn-primary w-100 open-panel close-panel phone-only", `data-target` = target, label)
}

# Phone and touch styles. These are plain CSS with no R values in them, so
# they don't go through sprintf(). Everything is inside media queries:
#   max-width: 575.98px  means a phone held upright (Bootstrap's small size)
#   pointer: coarse      means a touch screen (phones and tablets)
# so the desktop layout I record with is untouched.
ui_css3 <- HTML("
  .phone-only, .touch-only, .hint-touch { display: none; }
  .open-panel { margin-bottom: 14px; padding: 12px 16px; font-weight: 600; }
  .close-panel { margin-top: 18px; }

  /* Mini stats line (phones) */
  .mini-stats { display: flex; justify-content: space-between; gap: 8px; margin-bottom: 14px;
                border: 1px solid #C9D7D2; border-radius: 8px; padding: 10px 12px; }
  .mini-stats div { flex: 1 1 0; text-align: center; font-size: 0.72rem; color: #5A6F69; line-height: 1.2; }
  .mini-stats b { display: block; font-family: 'IBM Plex Mono', monospace; font-size: 1.15rem; color: #10302B; }
  .mini-stats .need b { color: #175149; }
  [data-bs-theme=dark] .mini-stats { border-color: #344843; }
  [data-bs-theme=dark] .mini-stats div { color: #9DB3AC; }
  [data-bs-theme=dark] .mini-stats b { color: #E3ECE8; } [data-bs-theme=dark] .mini-stats .need b { color: #54D8B1; }

  /* Nudge pad (touch screens) */
  .nudge-pad { align-items: center; justify-content: center; gap: 20px; margin-top: 10px; flex-wrap: wrap; }
  .pad-grid { display: grid; grid-template-columns: repeat(3, 48px); grid-template-rows: repeat(3, 48px); gap: 4px; }
  .pad-grid .up { grid-column: 2; grid-row: 1; } .pad-grid .left { grid-column: 1; grid-row: 2; }
  .pad-grid .pad-ball { grid-column: 2; grid-row: 2; margin: 12px; border-radius: 50%; background: #FBFAF5;
                        border: 1.5px solid #8E8A80; box-shadow: inset 4px 0 0 -2px #C52E19, inset -4px 0 0 -2px #C52E19; }
  .pad-grid .right { grid-column: 3; grid-row: 2; } .pad-grid .down { grid-column: 2; grid-row: 3; }
  .nudge { border: 1px solid #C9D7D2; border-radius: 10px; background: #fff; color: #175149; font-size: 1rem;
           touch-action: manipulation; -webkit-user-select: none; user-select: none; }
  .nudge:active { background: #175149; color: #fff; }
  .step-choice { display: flex; flex-direction: column; gap: 6px; align-items: stretch; }
  .step-label { font-size: 0.75rem; color: #5A6F69; text-align: center; }
  .step-btn { min-height: 44px; min-width: 76px; border: 1px solid #C9D7D2; border-radius: 8px; background: #fff;
              font-weight: 600; color: #10302B; touch-action: manipulation; }
  .step-btn.active { background: #175149; border-color: #175149; color: #fff; }
  [data-bs-theme=dark] .nudge, [data-bs-theme=dark] .step-btn { background: #172724; border-color: #344843; color: #E3ECE8; }
  [data-bs-theme=dark] .step-btn.active, [data-bs-theme=dark] .nudge:active { background: #00917A; border-color: #00917A; }

  /* Below 1200px wide (tablets, narrow windows) the three value boxes would
     stack into a tall column and push the map down, so the compact line
     replaces them there too */
  @media (max-width: 1199.98px) {
    .vb-row { display: none !important; }
    #mini_stats { display: block; }
  }

  @media (pointer: coarse) {
    .touch-only { display: flex; }
    .hint-keys { display: none; } .hint-touch { display: inline; }
  }

  @media (max-width: 575.98px) {
    .phone-only { display: block; }
    .desktop-only, .vb-row { display: none !important; }
    .mini-stats { display: flex; }

    /* Banner: headline wraps and the rule sits under it */
    .banner { padding: 12px 14px; gap: 10px; }
    .banner .call { min-width: 0; flex: 1 1 100%; border-right: none; padding-right: 0; }
    .banner .call .big { font-size: 1.45rem; }
    .banner .rule { flex: 1 1 100%; font-size: 0.92rem; }
    .gauge-head { flex-wrap: wrap; }

    /* Tap targets: Apple's guideline is at least 44 points tall */
    .seg label span { min-height: 44px; padding: 11px 14px; font-size: 0.95rem; }
    .count-grid .shiny-options-group { gap: 6px; }
    .diamond .shiny-options-group { transform: scale(1.35); transform-origin: left top; margin: 4px 46px 40px 4px; }
    .open-panel, .close-panel { min-height: 48px; }

    /* The bslib arrow is replaced by the big buttons on phones */
    .bslib-sidebar-layout > .collapse-toggle { opacity: 0 !important; pointer-events: none !important; }
    /* Readout values can wrap instead of running off the screen */
    .info-rows td:last-child { white-space: normal; font-size: 0.82rem; }

    /* Leaderboards: drop the less important columns so tables fit */
    table.dataTable .hide-phone { display: none; }
    .card-header .nav { flex-wrap: wrap; }
  }
")

# Small inline icons for the value box titles (drawn as SVG, no extra package)
icon_svg <- function(kind) {
  shape <- switch(kind,
    runs   = '<rect x="4" y="4" width="8" height="8" transform="rotate(45 8 8)" fill="none" stroke="currentColor" stroke-width="1.8"/>',
    cost   = '<circle cx="8" cy="8" r="6" fill="none" stroke="currentColor" stroke-width="1.8"/><path d="M8 4.5V8l2.5 1.5" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"/>',
    target = '<circle cx="8" cy="8" r="6" fill="none" stroke="currentColor" stroke-width="1.6"/><circle cx="8" cy="8" r="2.6" fill="none" stroke="currentColor" stroke-width="1.6"/><circle cx="8" cy="8" r="0.9" fill="currentColor"/>')
  HTML(sprintf('<svg width="15" height="15" viewBox="0 0 16 16" aria-hidden="true">%s</svg>', shape))
}

# ------------------------------------------------------------
# 4. UI: what the page looks like
#    page_navbar() gives the app a top bar with one tab per nav_panel().
#    Inputs are created with functions like radioButtons(), and every input
#    has an id ("count", "outs") that the server reads as input$count.
#    Outputs are empty slots like plotOutput("zone_map") that the server
#    fills with output$zone_map.
# ------------------------------------------------------------
ui <- page_navbar(
  id = "main_nav",   # an id lets the server switch tabs (used by "Open in calculator")
  title = "ABS Challenge Advisor",
  theme = app_theme,
  bg = pal[["pine"]],   # dark green top bar
  inverse = TRUE,       # light text on the dark bar
  header = tags$head(
    tags$style(app_css), tags$style(ui_css), tags$style(ui_css2), tags$style(ui_css3),
    # Newer versions of Shiny add their own busy spinners. I use my own (above),
    # so I switch theirs off when the function exists. Older versions skip this.
    if (exists("useBusyIndicators", asNamespace("shiny"))) shiny::useBusyIndicators(spinners = FALSE, pulse = TRUE),
    # A little JavaScript. Shiny lets the server send a message to the page
    # (session$sendCustomMessage) and the page run code when it arrives.
    # 1) "count_heat": shade each count button by the runs at stake in it.
    # 2) The presenter switch adds a class to the page, which the CSS above
    #    uses to make the type bigger.
    tags$script(HTML("
      $(function() {
        Shiny.addCustomMessageHandler('count_heat', function(m) {
          Object.keys(m).forEach(function(k) {
            var span = $('#count input[value=\"' + k + '\"] + span');
            span.css('--heat', m[k].heat);
            span.attr('title', m[k].tip);
          });
        });
        // 3) Arrow keys nudge the ball. Each press adds a tenth of an inch (or
        //    a full inch with Shift). The page keeps a running total of every
        //    nudge and sends that total at most every 90 ms. Sending the total,
        //    not each step, means no press is lost if two messages get merged
        //    while the server is busy: the server just moves by the difference.
        var tot = {dx: 0, dy: 0}, timer = null;
        function flush() {
          timer = null;
          Shiny.setInputValue('nudge', {dx: tot.dx, dy: tot.dy}, {priority: 'event'});
        }
        $(document).on('keydown', function(e) {
          var keys = {ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, 1], ArrowDown: [0, -1]};
          if (!keys[e.key]) return;
          if (!$('#zone_map').is(':visible')) return;           // only on the calculator tab
          var t = e.target;                                       // leave typing alone
          if (t.isContentEditable || /^(TEXTAREA|SELECT)$/.test(t.tagName) ||
              (t.tagName === 'INPUT' && !/^(radio|checkbox)$/.test(t.type))) return;
          e.preventDefault();                                     // no page scroll, no radio change
          var step = e.shiftKey ? 1 : 0.1;                        // inches
          tot.dx += keys[e.key][0] * step;
          tot.dy += keys[e.key][1] * step;
          if (!timer) timer = setTimeout(flush, 90);
        });
        // 5) Phone panels: the big buttons click bslib's own sidebar toggle,
        //    then scroll so the panel (or the answer) is in view.
        $(document).on('click', '.open-panel', function() {
          var layout = $('#' + $(this).data('target')).closest('.bslib-sidebar-layout');
          layout.children('.collapse-toggle').trigger('click');
          window.scrollTo({ top: 0, behavior: 'smooth' });
        });
        // Phones: close the top menu after a tab is picked, so it doesn't
        // sit on top of the page
        $(document).on('click', '.navbar-collapse .nav-link', function() {
          if ($('.navbar-toggle').is(':visible') && $('.navbar-collapse').hasClass('show'))
            $('.navbar-toggle').trigger('click');
        });
        // 6) Touch pad: each tap adds one step (0.1 or 1 inch) to the same
        //    running total the arrow keys use, so both share one path.
        var padStep = 0.1;
        $(document).on('click', '.step-btn', function() {
          padStep = parseFloat($(this).data('step'));
          $('.step-btn').removeClass('active').attr('aria-pressed', 'false');
          $(this).addClass('active').attr('aria-pressed', 'true');
        });
        $(document).on('click', '.nudge', function() {
          tot.dx += parseFloat($(this).data('dx')) * padStep;
          tot.dy += parseFloat($(this).data('dy')) * padStep;
          if (!timer) timer = setTimeout(flush, 90);
        });
        // 4) Copy link: the address bar already holds the situation, so copy it.
        //    The clipboard needs a secure page (https or this computer); if it
        //    is not allowed, select the address text in a prompt-free fallback.
        $(document).on('click', '#copy_link', function() {
          // On shinyapps.io the address includes a worker id (/_w_1a2b.../) that
          // belongs to this visit only. Strip it so the shared link is clean.
          var url = window.location.href.replace(/\\/_w_[0-9a-f]+/g, ''), msg = $('#copy_msg');
          function done(t) { msg.text(t); setTimeout(function() { msg.text(''); }, 2500); }
          if (navigator.clipboard && window.isSecureContext) {
            navigator.clipboard.writeText(url).then(function() { done('Link copied'); },
                                                    function() { done('Copy failed: copy the address bar instead'); });
          } else {
            var t = $('<textarea>').val(url).appendTo('body').select();
            try { document.execCommand('copy'); done('Link copied'); } catch (e) { done('Copy the address bar instead'); }
            t.remove();
          }
        });
        $(document).on('change', '#presenter', function() {
          document.body.classList.toggle('presenter', this.checked);
        });
      });
    "))
  ),

  # ---------- Tab 1: the calculator ----------
  nav_panel(
    "Challenge calculator",
    layout_sidebar(
      fillable = FALSE,   # let the page grow and scroll instead of squeezing to the window
      sidebar = sidebar(
        id = "calc_sidebar",  # an id lets the server open and close it (presenter view)
        width = 330, title = "The situation",
        selectizeInput("batter", "Hitter", choices = batter_choices, selected = "typical"),
        # Wrapping an input in div(class = "seg") turns its choices into buttons (see ui_css)
        layout_columns(
          col_widths = c(6, 6),
          div(class = "seg", radioButtons("bat_side", "Batter bats", c("L" = "L", "R" = "R"), selected = "R", inline = TRUE)),
          div(class = "seg", radioButtons("pitch_hand", "Pitcher throws", c("L" = "L", "R" = "R"), selected = "R", inline = TRUE))
        ),
        div(class = "seg", radioButtons("pitch_group", "Pitch type",
                                        c("Fastball" = "fastball", "Breaking" = "breaking", "Offspeed" = "offspeed"), inline = TRUE)),
        div(class = "seg", radioButtons("call", "Umpire's call", c("Strike" = "strike", "Ball" = "ball"), inline = TRUE)),
        # One input for the count, laid out as a 4 by 3 grid: balls down, strikes across
        div(class = "seg count-grid",
            radioButtons("count", "Count (balls-strikes)", count_choices, selected = "1-1", inline = TRUE)),
        p(class = "grid-note", "Darker counts have more runs riding on the call."),
        div(class = "seg", radioButtons("outs", "Outs", 0:2, selected = 1, inline = TRUE)),
        # The runners checkboxes, drawn as bases on a diamond (click a base to toggle it)
        div(class = "diamond-row",
            div(class = "diamond",
                checkboxGroupInput("runners", "Runners on", c("1st" = "1", "2nd" = "2", "3rd" = "3"),
                                   selected = "1", inline = TRUE)),
            uiOutput("runner_text")),
        layout_columns(
          col_widths = c(6, 6),
          selectInput("inning", "Inning", inning_choices, selected = 5),
          div(class = "seg", radioButtons("left", "Challenges left", c("2" = 2, "1" = 1, "0" = 0), selected = 2, inline = TRUE))
        ),
        # Share: the web address always holds the current situation (see the
        # server's "Shareable links" section), so this button just copies it
        div(class = "share-row",
            tags$button(id = "copy_link", type = "button", class = "btn btn-outline-primary w-100", "Copy link to this situation"),
            span(id = "copy_msg", class = "copy-msg", role = "status", "")),
        close_panel_btn("calc_sidebar", "See the answer")
      ),
      open_panel_btn("calc_sidebar", "Change the situation"),
      # When a real challenge has been loaded from a player page, this strip
      # says which pitch it is and what happened
      uiOutput("real_strip"),
      # The decision comes first, the numbers behind it second
      uiOutput("verdict"),
      # On phones the three value boxes are replaced by this one compact line
      uiOutput("mini_stats", class = "phone-only"),
      layout_columns(
        class = "vb-row",
        # Three across on wide screens; stacked on narrow ones (tablets,
        # or a browser window shared side by side) so the boxes never squeeze
        col_widths = breakpoints(sm = c(12, 12, 12), xl = c(4, 4, 4)),
        value_box(title = tagList(icon_svg("runs"), "Runs at stake on this call"),
                  value = textOutput("vb_swing"), p("runs")),
        value_box(title = tagList(icon_svg("cost"), "Cost of losing the challenge"),
                  value = textOutput("vb_cost"), p("runs later in the game"), uiOutput("cost_spark")),
        value_box(title = tagList(icon_svg("target"), "Confidence needed to challenge"),
                  value = textOutput("vb_be"), textOutput("vb_be_sub"), class = "vb-accent")
      ),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
          textOutput("map_title", inline = TRUE),
          div(class = "d-flex flex-wrap align-items-center gap-3",
              radioButtons("map_mode", NULL, c("Challenge value" = "value", "Umpire vs ABS" = "disagree"), inline = TRUE),
              downloadButton("save_png", "Save as image", class = "btn-sm btn-outline-primary desktop-only"))
        ),
        layout_columns(
          # Map and readout side by side on wide screens; readout under the
          # map on tablets and phones, so neither gets squeezed
          col_widths = breakpoints(sm = c(12, 12), lg = c(7, 5)),
          # fill = FALSE keeps the plot at its set height. By default, bslib cards
          # shrink their contents to fit, which squeezes plots.
          # Two plots stacked on top of each other. The bottom one is the map,
          # which is slow to draw. The top one is see-through and holds only the
          # baseball, so moving the ball redraws just that small, fast layer.
          # Clicks land on the top plot, which uses the same axes as the map.
          div(class = "map-stack",
              # height "auto": the server sets the height to fit the width
              # (shorter on phones, taller in presenter view)
              plotOutput("zone_map", height = "auto", fill = FALSE),
              plotOutput("zone_ball", height = "auto", fill = FALSE, click = "zone_click"),
              # The hint matches the device: keys for a mouse, the pad for touch
              p(class = "map-hint",
                span(class = "hint-keys", "Click to place the ball. Arrow keys move it 0.1 inch, or 1 inch with Shift held."),
                span(class = "hint-touch", "Tap to place the ball, then fine tune it with the pad.")),
              # Touch screens have no arrow keys, so they get a four way pad.
              # Each tap moves the ball by the step chosen on the right.
              div(class = "nudge-pad touch-only", role = "group", `aria-label` = "Move the ball",
                  div(class = "pad-grid",
                      tags$button(type = "button", class = "nudge up", `data-dx` = 0, `data-dy` = 1, `aria-label` = "Move up", HTML("&#9650;")),
                      tags$button(type = "button", class = "nudge left", `data-dx` = -1, `data-dy` = 0, `aria-label` = "Move left", HTML("&#9664;")),
                      span(class = "pad-ball", `aria-hidden` = "true"),
                      tags$button(type = "button", class = "nudge right", `data-dx` = 1, `data-dy` = 0, `aria-label` = "Move right", HTML("&#9654;")),
                      tags$button(type = "button", class = "nudge down", `data-dx` = 0, `data-dy` = -1, `aria-label` = "Move down", HTML("&#9660;"))),
                  div(class = "step-choice",
                      span(class = "step-label", "Each tap"),
                      tags$button(type = "button", class = "step-btn active", `data-step` = "0.1", `aria-pressed` = "true", "0.1 in"),
                      tags$button(type = "button", class = "step-btn", `data-step` = "1", `aria-pressed` = "false", "1 in")))),
          div(uiOutput("readout"), uiOutput("map_key"))
        )
      )
    )
  ),

  # ---------- Tab 2: leaderboards ----------
  nav_panel(
    "Leaderboards",
    navset_card_tab(
      title = "Who makes the best challenge decisions?",
      nav_panel("Teams", DTOutput("tbl_teams")),
      nav_panel("Catchers", DTOutput("tbl_catchers")),
      nav_panel("Batters", DTOutput("tbl_batters")),
      nav_panel("Captured vs missed",
                plotOutput("team_scatter", height = "560px", fill = FALSE),
                p(class = "small text-muted",
                  "Each dot is a team. Up means more value from the challenges it made; left means fewer good ",
                  "challenges passed up. The dashed lines are the league medians, so the top left box is the best place to be."))
    ),
    p(class = "small text-muted",
      "All values are in runs. Value captured is the expected value of the challenges made. ",
      "Value missed is the expected value of good challenges passed on while one was still available. ",
      "Catchers are graded only on challenges they made, since the data does not record which catcher ",
      "was behind the plate on unchallenged pitches. Catchers need 30 or more challenges, batters 10.")
  ),

  # ---------- Tab 3: player pages ----------
  nav_panel(
    "Player pages",
    layout_sidebar(
      fillable = FALSE,   # let the page grow and scroll instead of squeezing to the window
      sidebar = sidebar(
        id = "p_sidebar",
        width = 300, title = "Pick a player",
        div(class = "seg", radioButtons("p_role", "Role", c("Catchers" = "catcher", "Batters" = "batter"), inline = TRUE)),
        selectizeInput("p_player", "Player", choices = NULL),
        p(class = "small text-muted",
          "Every challenge is drawn on a typical hitter's zone, scaled to each batter's real zone height. ",
          "Green means the challenge was worth making. Rust means the odds said hold. ",
          "For batters, hollow bronze circles are good challenges he let go."),
        close_panel_btn("p_sidebar", "Show this player")
      ),
      open_panel_btn("p_sidebar", "Pick a player"),
      uiOutput("p_sentence"),
      uiOutput("p_boxes", class = "desktop-only"),   # on phones the sentence above says the same thing
      card(
        full_screen = TRUE,
        card_header(textOutput("p_title")),
        layout_columns(
          col_widths = c(7, 5),
          plotOutput("p_map", height = "520px", fill = FALSE,
                     hover = hoverOpts("p_hover", delay = 60, delayType = "throttle"),
                     click = "p_click"),
          uiOutput("p_detail")
        )
      ),
      # The pitch picked by clicking the map or a table row, with a button
      # that opens it in the calculator
      uiOutput("p_pick"),
      card(card_header("Every challenge (click a row to pick a pitch)"), DTOutput("p_table"))
    )
  ),

  # ---------- Tab 4: break-even grid ----------
  nav_panel(
    "Break-even by count",
    layout_sidebar(
      fillable = FALSE,   # let the page grow and scroll instead of squeezing to the window
      sidebar = sidebar(
        id = "be_sidebar",
        width = 260, title = "The spot",
        div(class = "seg", radioButtons("be_outs", "Outs", 0:2, selected = 1, inline = TRUE)),
        selectInput("be_inning", "Inning", setNames(1:9, ordinal(1:9)), selected = 5),
        div(class = "seg", radioButtons("be_left", "Challenges left", c("2" = 2, "1" = 1), selected = 2, inline = TRUE)),
        # Tom Tango published a break-even chart that uses one flat cost for a
        # lost challenge (0.20 runs). This switch shows his version next to mine.
        div(class = "seg", radioButtons("be_view", "Cost of a lost challenge",
                                        c("My model" = "mine", "Tango's chart" = "tango", "Side by side" = "both"),
                                        selected = "mine", inline = TRUE)),
        p(class = "small text-muted",
          "My model changes with the inning and challenges left. Tom Tango's published chart uses a flat 0.20 runs, ",
          "the average value of an overturned call, so it is the same in every inning. ",
          tags$a(href = "https://tangotiger.com/index.php/site/comments/cost-benefit-analysis-of-making-an-abs-challenge",
                 target = "_blank", rel = "noopener", "Read his post.")),
        close_panel_btn("be_sidebar", "Show the chart")
      ),
      open_panel_btn("be_sidebar", "Change the spot"),
      card(
        full_screen = TRUE,
        card_header(class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
                    "How sure do you need to be before you challenge?",
                    downloadButton("save_be", "Save as image", class = "btn-sm btn-outline-primary desktop-only")),
        uiOutput("be_compare_note"),
        plotOutput("be_plot", height = "auto", fill = FALSE),   # height is set by the server (taller on phones)
        p(class = "small text-muted",
          "Each cell is the minimum chance that the call is wrong that makes a challenge worth it. ",
          "Green means challenge on a hunch. Rust means only challenge a sure thing. ",
          "n/a means a ball and a strike are worth about the same in that spot.")
      )
    )
  ),

  # ---------- Tab 5: about ----------
  nav_panel(
    "About",
    card(
      card_header("About this tool"),
      uiOutput("about")
    )
  ),

  # The dark mode switch sits at the far right of the top bar. nav_spacer()
  # pushes everything after it to the right. input_dark_mode() flips the page
  # between light and dark and tells the server which one is on through
  # input$dark_mode ("light" or "dark").
  nav_spacer(),
  # Presenter view: hides the calculator's sidebar and enlarges the answer,
  # for screen recordings and projecting in a meeting
  nav_item(div(class = "desktop-only", input_switch("presenter", "Presenter view", value = FALSE))),
  nav_item(input_dark_mode(id = "dark_mode", mode = "light"))
)

# ------------------------------------------------------------
# 5. Server: the R code behind the page
#    Three building blocks do almost everything:
#      reactive({ ... })     a value that recalculates when its inputs change
#      render*({ ... })      fills an output slot (renderPlot, renderText...)
#      observeEvent(x, ...)  runs side effects when x changes (like updating
#                            another input)
# ------------------------------------------------------------
server <- function(input, output, session) {

  # ===== Calculator =====

  # The hitter's zone: the league median, or the chosen batter's own zone
  zone <- reactive({
    if (input$batter == "typical") {
      list(top = LEAGUE_TOP, bot = LEAGUE_BOT, name = "a typical hitter")
    } else {
      b <- d$batter_zones[d$batter_zones$batter_id == as.integer(input$batter), ]
      list(top = b$sz_top, bot = b$sz_bot, name = b$batter_name)
    }
  })

  # Picking a batter sets the "Batter bats" button to his usual side.
  # The visitor can still flip it afterward (useful for switch hitters).
  observeEvent(input$batter, {
    # When a real pitch was just loaded, keep the side he actually batted from
    # on that pitch (it matters for switch hitters), so skip this once
    if (identical(input$batter, loading_batter())) { loading_batter(NULL); return() }
    if (input$batter != "typical") {
      side <- d$batter_zones$bat_side[d$batter_zones$batter_id == as.integer(input$batter)]
      updateRadioButtons(session, "bat_side", selected = side)
    }
  }, ignoreInit = TRUE)

  # ===== Real pitches =====
  # real_pitch() holds the challenge loaded from a player page, or NULL.
  # loading_batter() remembers the hitter I just set, so the batter observer
  # above does not overwrite the side he hit from.
  real_pitch     <- reactiveVal(NULL)
  loading_batter <- reactiveVal(NULL)
  # Right after loading, the inputs take a moment to come back from the page.
  # settled() turns TRUE once they match, so the strip does not flash "Edited".
  settled        <- reactiveVal(FALSE)

  # The loaded pitch's own velocity and movement are used while the pitch
  # itself is unchanged: same hitter, sides, and pitch type. The game
  # situation (count, outs, runners...) can be changed freely as a what if.
  real_traits <- reactive({
    r <- real_pitch()
    if (is.null(r)) return(NULL)
    same <- identical(input$batter, r$batter_choice) && identical(input$bat_side, r$bat_side) &&
            identical(input$pitch_hand, r$pitch_hand) && identical(input$pitch_group, r$pitch_group)
    if (!same) return(NULL)
    list(velo = r$velo, pfx_x = r$pfx_x, pfx_z = r$pfx_z)
  })
  observe(if (!is.null(real_traits())) settled(TRUE))

  # Live model predictions across the zone. This is the slowest step (two
  # models on about 2,500 spots), so bindCache() remembers the answer for
  # each combination of hitter, pitch type, and hands. Change the count or
  # the runners and nothing here reruns, because none of these inputs moved.
  grid <- reactive({
    z <- zone()
    zone_grid(z$top, z$bot, input$pitch_group, input$bat_side, input$pitch_hand, real_traits())
  }) |> bindCache(input$batter, input$pitch_group, input$bat_side, input$pitch_hand, real_traits())

  # TRUE when the viewer has switched on dark mode. Charts read this, so they
  # redraw in the new colors the moment the switch is flipped.
  is_dark <- reactive(identical(input$dark_mode, "dark"))

  # The count arrives as text like "3-2"; split it into balls and strikes
  count_balls   <- reactive(as.integer(substr(input$count, 1, 1)))
  count_strikes <- reactive(as.integer(substr(input$count, 3, 3)))

  # The words next to the base diamond
  output$runner_text <- renderUI({
    names <- c("1" = "1st", "2" = "2nd", "3" = "3rd")
    r <- input$runners
    label <- if (length(r) == 0) "Bases empty" else if (length(r) == 3) "Bases loaded" else paste(names[sort(r)], collapse = " & ")
    div(class = "runner-text", tags$b(label), "Click a base to add or remove a runner")
  })

  # The game situation: runs at stake, cost of losing, confidence needed
  sit <- reactive({
    swing <- run_swing_for(base_code(input$runners), as.integer(input$outs),
                           count_balls(), count_strikes())
    cost  <- cost_for(as.integer(input$inning), as.integer(input$left))
    list(swing = swing, cost = cost, be = break_even(swing, cost))
  })

  # Combine the two: the expected value of challenging at every spot.
  # Called strike: a challenge wins when ABS says ball. Called ball: when ABS says strike.
  scored_grid <- reactive({
    g <- grid(); s <- sit()
    g$p_win <- if (input$call == "ball") g$p_abs else 1 - g$p_abs
    g$ev <- if (is.na(s$cost)) NA_real_ else g$p_win * s$swing - (1 - g$p_win) * s$cost
    # Scale for color: +1 = the most a challenge can gain here, -1 = the most it can waste
    g$score <- ifelse(g$ev >= 0, g$ev / max(s$swing, 1e-6), g$ev / max(s$cost, 1e-6))
    g$net   <- g$p_ump - g$p_abs                                  # umpire minus ABS
    g$wrong <- g$p_ump * (1 - g$p_abs) + (1 - g$p_ump) * g$p_abs  # chance the call is wrong
    g
  })

  # The value boxes
  output$vb_swing <- renderText(sprintf("%.3f", sit()$swing))
  output$vb_cost  <- renderText(if (is.na(sit()$cost)) "n/a" else sprintf("%.3f", sit()$cost))

  # Phones: the three value boxes as one compact line
  output$mini_stats <- renderUI({
    s <- sit()
    div(class = "mini-stats",
        div(tags$b(sprintf("%.3f", s$swing)), "runs at stake"),
        div(tags$b(if (is.na(s$cost)) "n/a" else sprintf("%.3f", s$cost)), "cost of losing"),
        div(class = "need", tags$b(if (is.na(s$be)) "n/a" else pct(s$be)), "confidence needed"))
  })

  # A tiny line chart of the cost of losing a challenge, 1st inning to 9th,
  # with a dot on the current inning. It is drawn as inline SVG (plain shapes
  # in the page), so it is instant and takes the text color in either mode.
  output$cost_spark <- renderUI({
    left <- as.integer(input$left); req(left > 0)
    inn  <- as.integer(input$inning)
    cost <- vapply(1:9, function(i) cost_for(i, left), numeric(1))
    w <- 180; h <- 40; padx <- 8; top <- 6; bot <- 14
    x <- padx + (0:8) * (w - 2 * padx) / 8
    y <- top + (1 - cost / max(cost)) * (h - top - bot)
    cur <- min(inn, 9)
    pts <- paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
    tagList(
      tags$svg(class = "spark", width = "100%", height = h, viewBox = sprintf("0 0 %d %d", w, h),
               preserveAspectRatio = "none", role = "img",
               `aria-label` = sprintf("Cost of losing a challenge falls from %.3f runs in the 1st to %.3f in the 9th", cost[1], cost[9]),
               tags$polyline(points = pts, fill = "none", stroke = "currentColor", `stroke-width` = 1.6,
                             `stroke-linejoin` = "round", opacity = 0.55, `vector-effect` = "non-scaling-stroke"),
               tags$circle(cx = x[cur], cy = y[cur], r = 4, class = "spark-dot")),
      div(class = "spark-axis", span("1st"),
          span(class = "spark-now", if (inn >= 10) "extras: same as the 9th" else "cheaper as the game goes on"),
          span("9th"))
    )
  })
  output$vb_be    <- renderText(pct(sit()$be))
  output$vb_be_sub <- renderText({
    if (is.na(sit()$be)) "no decision to make" else paste0("sure the call is wrong, ", one_in(sit()$be))
  })

  # The decision banner, in three layers:
  #   1. a one line summary of the situation, so viewers can confirm the inputs
  #   2. the rule for this situation: how sure you need to be, in words and numbers
  #   3. the gauge (its own output below), which applies the rule to the spot
  #      selected on the map
  # Splitting the gauge into its own output means hovering over the map only
  # redraws the gauge, not the whole banner.
  output$verdict <- renderUI({
    s <- sit()
    line <- div(class = "sit-line",
                situation_line(as.integer(input$inning), as.integer(input$outs), input$runners,
                               input$count, as.integer(input$left), input$call, input$pitch_group))
    if (is.na(s$cost)) {
      return(div(class = "banner banner-na", line,
                 div(class = "call", div(class = "big", "No decision"), div(class = "small", "no challenges left")),
                 div(class = "rule", "This team has no challenges left, so there is nothing to decide. ",
                     sprintf("The call is worth %.3f runs.", s$swing))))
    }
    if (s$swing < 0.01) {
      return(div(class = "banner banner-na", line,
                 div(class = "call", div(class = "big", "Hold"), div(class = "small", "nothing to gain here")),
                 div(class = "rule", "In this spot a ball and a strike are worth about the same, ",
                     "so a challenge has nothing to gain. Save it.")))
    }
    # MLB lets the batter, catcher, or pitcher challenge. A called strike hurts
    # the batter; a called ball hurts the defense (pitcher or catcher).
    who   <- if (input$call == "strike") "Batter" else "Pitcher or catcher"
    wrong <- if (input$call == "strike") "this strike was really a ball" else "this ball was really a strike"
    div(class = "banner banner-rule", line,
        div(class = "call",
            div(class = "big", bar_phrase(s$be)),
            div(class = "small", sprintf("%s confidence needed (%s)", pct(s$be), one_in(s$be)))),
        div(class = "rule",
            tags$b(sprintf("%s: challenge if you're at least %s sure %s.", who, pct(s$be), wrong)),
            " Less sure than that? Keep the challenge.",
            span(class = "why", sprintf("Winning gains %.3f runs. Losing gives up a challenge worth about %.3f runs later.",
                                        s$swing, s$cost))),
        div(class = "gauge-wrap", uiOutput("gauge")))
  })

  # The gauge: the chance a challenge wins at the selected spot, against the
  # confidence needed. If the fill reaches past the white tick, challenge.
  output$gauge <- renderUI({
    s <- sit(); req(!is.na(s$cost), s$swing >= 0.01)
    sp <- spot()
    p_win <- sp$p_win; be <- s$be
    go <- p_win > be
    cls <- if (go) "go" else "hold"
    # Keep the "needed" label from crowding the 0% and 100% labels at the ends
    need_pos <- min(max(be, 0.06), 0.94)
    tagList(
      div(class = "gauge-head",
          span(class = "where", sprintf("Selected spot (%s): %s chance the challenge wins",
                                        spot_words(sp$px, sp$pz), pct(p_win))),
          span(class = paste("gauge-pill", cls), if (go) "Challenge" else "Hold")),
      div(class = "gauge", role = "img",
          `aria-label` = sprintf("%s chance to win, %s needed", pct(p_win), pct(be)),
          div(class = paste("gauge-fill", cls), style = sprintf("width: %.1f%%;", 100 * p_win)),
          div(class = "gauge-tick", style = sprintf("left: %.1f%%;", 100 * be))),
      div(class = "gauge-scale",
          span(class = "end0", "0%"),
          span(class = "need", style = sprintf("left: %.1f%%;", 100 * need_pos), sprintf("%s needed", pct(be))),
          span(class = "end1", "100%"))
    )
  })

  # Shade the count buttons by the runs at stake in each count, for the
  # current runners and outs. observe() reruns whenever those inputs change.
  observe({
    bases <- base_code(input$runners); outs <- as.integer(input$outs)
    sw <- vapply(count_choices, function(cnt)
      run_swing_for(bases, outs, as.integer(substr(cnt, 1, 1)), as.integer(substr(cnt, 3, 3))), numeric(1))
    # Darkest = the biggest swing in this base and out state. The floor of 0.3
    # keeps low stakes states (bases empty, 2 outs) from looking dramatic.
    sw   <- unname(sw)   # plain numbers, so each one reaches the page as a number
    heat <- 0.04 + 0.5 * sw / max(sw, 0.3)
    msg <- lapply(seq_along(sw), function(j)
      list(heat = round(heat[j], 3), tip = sprintf("%.3f runs at stake", sw[j])))
    names(msg) <- count_choices
    session$sendCustomMessage("count_heat", msg)
  })

  # Presenter view closes the sidebar and opens it again when switched off.
  # (toggle_sidebar is the newer name; older bslib calls it sidebar_toggle.)
  observeEvent(input$presenter, {
    toggle <- if (exists("toggle_sidebar", asNamespace("bslib"))) bslib::toggle_sidebar else bslib::sidebar_toggle
    toggle("calc_sidebar", open = !isTRUE(input$presenter))
  }, ignoreInit = TRUE)

  output$map_title <- renderText({
    who <- zone()$name
    if (input$map_mode == "disagree") paste("Where umpires and ABS disagree,", who)
    else if (input$call == "strike") paste("Where a batter should challenge a called strike,", who)
    else paste("Where the defense should challenge a called ball,", who)
  })

  # The selected spot. It only moves when the user clicks the map or presses
  # an arrow key, never on hover, so the banner and readout hold still while
  # the mouse moves around. reactiveVal() is a small piece of memory that
  # outputs can depend on. It stores the ball's center in feet.
  pinned <- reactiveVal(NULL)

  # Keep the whole ball on the map (the map runs half a tile past the grid)
  clamp_spot <- function(x, y) {
    g <- grid(); m <- BALL_R - 0.025
    c(min(max(x, min(g$px) + m), max(g$px) - m), min(max(y, min(g$pz) + m), max(g$pz) - m))
  }

  # Before any click: 1 inch off the outside edge, halfway up the zone
  ball_pos <- reactive({
    pin <- pinned()
    if (is.null(pin)) c(PLATE_HALF + 1 / 12, (zone()$top + zone()$bot) / 2) else clamp_spot(pin[1], pin[2])
  })

  observeEvent(input$zone_click, pinned(clamp_spot(input$zone_click$x, input$zone_click$y)))

  # Arrow keys: the page sends the running total of all nudges, in inches.
  # I move by the change since the last total I saw, converted to feet.
  last_nudge <- reactiveVal(c(0, 0))
  observeEvent(input$nudge, {
    now  <- c(input$nudge$dx, input$nudge$dy)
    step <- now - last_nudge()
    last_nudge(now)
    p0 <- ball_pos()
    pinned(clamp_spot(p0[1] + step[1] / 12, p0[2] + step[2] / 12))
  })

  # Score the exact spot with both models (not the nearest grid point), so a
  # tenth of an inch really changes the numbers
  spot <- reactive({
    pos <- ball_pos(); z <- zone(); s <- sit()
    one <- score_spots(data.frame(px = pos[1], pz = pos[2]), z$top, z$bot,
                       input$pitch_group, input$bat_side, input$pitch_hand, real_traits())
    one$p_win <- if (input$call == "ball") one$p_abs else 1 - one$p_abs
    one$ev    <- if (is.na(s$cost)) NA_real_ else one$p_win * s$swing - (1 - one$p_win) * s$cost
    one$wrong <- one$p_ump * (1 - one$p_abs) + (1 - one$p_ump) * one$p_abs
    one
  })

  # The zone map. renderPlot reruns whenever anything it reads changes:
  # the grid, the situation, the map mode, or the pinned spot.
  # How wide the map is in the browser right now. On a phone it is about 300
  # pixels, so the map gets a shorter height (no empty band under it) and
  # fewer distance labels. Both layers use the same numbers so they line up.
  map_w      <- reactive(session$clientData$output_zone_map_width %||% 600)
  map_narrow <- reactive(map_w() < 450)
  map_height <- function() {
    if (isTRUE(input$presenter)) return(680)
    g <- grid()
    ratio <- (diff(range(g$pz)) + 0.05) / (diff(range(g$px)) + 0.05)   # map height per unit of width
    min(560, round(map_w() * ratio + 34))
  }

  output$zone_map <- renderPlot(zone_plot(plot_cols(is_dark()), narrow = map_narrow()),
                                res = 96, bg = "transparent", height = map_height)
  # (transparent: the card color shows through in either mode)

  # The zone map as a ggplot, built in one place so the app and the
  # "Save as image" download draw exactly the same picture. k is a color set
  # from plot_cols(): the app passes the current mode, the download always light.
  zone_plot <- function(k, narrow = FALSE) {
    g <- scored_grid(); z <- zone(); s <- sit()

    p <- ggplot(g, aes(px, pz))
    if (input$map_mode == "disagree") {
      p <- p + geom_raster(aes(fill = net)) +
        scale_fill_gradient2(low = pal[["pine"]], mid = k$mid, high = pal[["red"]],
                             midpoint = 0, limits = c(-0.6, 0.6), oob = scales::squish, guide = "none")
    } else if (is.na(s$cost)) {
      p <- p + geom_raster(aes(fill = p_win)) +
        scale_fill_gradient(low = k$mid, high = k$nograde, guide = "none")
    } else {
      p <- p + geom_raster(aes(fill = score)) +
        # Softer fills on both sides, so the bold challenge line (below) is
        # what the eye lands on rather than a solid wall of color
        scale_fill_gradient2(low = k$hold, mid = k$mid, high = k$go,
                             midpoint = 0, limits = c(-1, 1), guide = "none")
    }
    # The challenge line: where expected value crosses zero, the exact border
    # between "Challenge" and "Don't challenge." It moves as the situation changes.
    show_line <- input$map_mode == "value" && !is.na(s$cost) && s$swing >= 0.01 &&
                 any(g$ev > 0) && any(g$ev < 0)
    if (show_line) {
      p <- p + geom_contour(aes(z = ev), breaks = 0, colour = k$line, linewidth = 1.8)
    }
    # Words on the map itself, so nobody has to look over at the key.
    # "Rulebook zone" sits just above the dashed box, at its right corner.
    avoid <- c(PLATE_HALF - 0.75, PLATE_HALF + 0.1, z$top - 0.05, z$top + 0.35)
    if (show_line) {
      go_i   <- label_spot(g, g$ev > 0, avoid)
      hold_i <- label_spot(g, g$ev <= 0, avoid)
      if (!is.null(go_i))
        p <- p + annotate("text", x = g$px[go_i], y = g$pz[go_i], label = "Challenge",
                          colour = k$go_text, fontface = "bold", size = 4.6, family = plot_font)
      if (!is.null(hold_i))
        p <- p + annotate("text", x = g$px[hold_i], y = g$pz[hold_i], label = "Hold",
                          colour = k$hold_text, fontface = "bold", size = 4.6, family = plot_font)
    }
    p <- p + annotate("text", x = PLATE_HALF, y = z$top + 0.03, label = "Rulebook zone",
                      hjust = 1, vjust = 0, colour = k$zone, size = 3.3, family = plot_font)
    p +
      # where ABS flips from ball to strike (the model's 50% line), drawn thin
      geom_contour(aes(z = p_abs), breaks = 0.5, colour = k$muted, linewidth = 0.6) +
      # the rulebook zone for this hitter
      annotate("rect", xmin = -PLATE_HALF, xmax = PLATE_HALF, ymin = z$bot, ymax = z$top,
               fill = NA, colour = k$zone, linetype = "dashed", linewidth = 0.9) +
      map_frame(g, k$muted, narrow)
  }

  # The axes and layout both map layers share. The ball layer has to line up
  # with the map to the pixel, so both use exactly this, and the ball layer
  # draws the axis labels too, just in an invisible color.
  # The edges are set by hand (the grid plus half a tile, since each tile is
  # centered on its spot), so a ball near the edge cannot stretch one layer's
  # axes and knock the two out of line.
  map_frame <- function(g, label_colour, narrow = FALSE) {
    half <- 0.025
    list(
      # Distance labels along the bottom, so viewers can read how far off the plate a spot is
      if (narrow) scale_x_continuous(breaks = c(-PLATE_HALF, 0, PLATE_HALF), labels = c("edge", "center", "edge"))
      else scale_x_continuous(breaks = c(-1, -PLATE_HALF, 0, PLATE_HALF, 1),
                              labels = c("12 in", "plate edge", "center", "plate edge", "12 in")),
      coord_fixed(xlim = range(g$px) + c(-half, half), ylim = range(g$pz) + c(-half, half), expand = FALSE),
      theme_void(base_size = 12),
      theme(axis.text.x = element_text(colour = label_colour, size = 9.5, margin = margin(t = 4)),
            axis.ticks.x = element_line(colour = label_colour),
            axis.ticks.length.x = unit(3, "pt"))
    )
  }

  # The ball layer: an empty, see-through plot over the same area as the map,
  # with only the baseball on it. geom_blank() sets the area without drawing.
  output$zone_ball <- renderPlot({
    g <- grid(); pos <- ball_pos(); r <- real_pitch()
    # When a real pitch is loaded and the ball has been moved, a small ring
    # marks where the pitch really crossed
    ring <- if (!is.null(r) && !is.null(real_traits()) &&
                sqrt((pos[1] - r$px)^2 + (pos[2] - r$pz)^2) * 12 >= 0.05)
      annotate("point", x = r$px, y = r$pz, shape = 21, size = 3, stroke = 1.2, fill = NA, colour = "#B67C3B")
    ggplot(g, aes(px, pz)) +
      geom_blank() +
      ring +
      baseball_layers(pos[1], pos[2]) +
      map_frame(g, NA, map_narrow())
  }, res = 96, bg = "transparent", height = map_height)

  # The readout next to the map
  output$readout <- renderUI({
    sp <- spot()
    ev <- sp$ev
    pill <- if (is.na(ev)) span(class = "pill pill-na", "No challenge left")
            else if (ev > 0) span(class = "pill pill-go", "Challenge")
            else span(class = "pill pill-hold", "Don't challenge")
    tagList(
      div(class = "group-label", "Selected spot"),
      pill,
      info_rows("Location", spot_words(sp$px, sp$pz)),
      div(class = "group-label", "How often this spot is called a strike"),
      info_rows(c("By ABS", "By umpires"), c(pct(sp$p_abs, 1), pct(sp$p_ump, 1))),
      div(class = "group-label", "The challenge"),
      info_rows(c("Chance the call is wrong here", "Chance a challenge wins", "Expected value"),
                c(pct(sp$wrong, 1), pct(sp$p_win, 1),
                  if (is.na(ev)) "n/a" else sprintf("%+.3f runs", ev)))
    )
  })

  output$map_key <- renderUI({
    k <- plot_cols(is_dark())
    no_cost <- is.na(sit()$cost)
    if (input$map_mode == "disagree") {
      bar  <- sprintf("background: linear-gradient(90deg, %s, %s, %s);", pal[["pine"]], k$mid, pal[["red"]])
      ends <- c("More balls than ABS", "More strikes than ABS")
    } else if (no_cost) {
      # With no challenges left the map only shades how likely a challenge
      # would have been to win, so the key says that instead
      bar  <- sprintf("background: linear-gradient(90deg, %s, %s);", k$mid, k$nograde)
      ends <- c("Unlikely to win", "Likely to win")
    } else {
      bar  <- sprintf("background: linear-gradient(90deg, %s, %s, %s);", k$hold, k$mid, k$go)
      ends <- c("Don't challenge", "Challenge")
    }
    tagList(
      div(class = "group-label", "Map key"),
      div(class = "key-bar", style = bar),
      div(class = "key-ends", span(ends[1]), span(ends[2])),
      if (input$map_mode == "value" && !no_cost)
        div(class = "key-line", span(class = "l", style = sprintf("border-top: 4px solid %s;", k$line)),
            "Challenge line: challenge on the teal side"),
      div(class = "key-line", span(class = "d"), "Rulebook zone for this hitter"),
      div(class = "key-line", span(class = "l", style = sprintf("border-top: 1px solid %s;", pal[["muted"]])),
          "Where ABS actually flips to strike")
    )
  })

  # ===== Leaderboards =====
  # datatable() turns a data frame into a sortable, searchable table.
  # The format*() functions control how numbers display.
  # A small bar drawn behind each number in one column, so the best and worst
  # stand out at a glance. The bar is a CSS gradient set by a little JavaScript
  # as each cell is created. If the column has negative values the bars grow
  # left (rust) or right (green) from the middle; if all values are positive
  # they grow from the left edge.
  cell_bars <- function(values) {
    m  <- max(abs(values), na.rm = TRUE)
    lo <- min(values, na.rm = TRUE)
    DT::JS(sprintf("function(td, v) {
      if (v === null || isNaN(v)) return;
      var m = %f, diverge = %s;
      var g = 'rgba(0,145,122,0.30)', r = 'rgba(197,46,25,0.26)';
      var c = v >= 0 ? g : r, a, b;
      if (diverge) { var w = Math.min(Math.abs(v) / m, 1) * 50; a = v >= 0 ? 50 : 50 - w; b = a + w; }
      else { a = 0; b = Math.min(v / m, 1) * 100; }
      td.style.backgroundImage = 'linear-gradient(90deg, transparent ' + a + '%%, ' + c + ' ' + a + '%%, ' + c + ' ' + b + '%%, transparent ' + b + '%%)';
    }", m, if (lo < 0) "true" else "false"))
  }

  # hide_phone: columns to drop on phones (CSS class "hide-phone")
  styled_table <- function(df, order_col, round_cols, digits = 1, signed_col = NULL,
                           hide_phone = c("Challenges", "Win %", "Discipline pctile", "Value per challenge")) {
    bars <- if (!is.null(signed_col))
      list(list(targets = which(names(df) == signed_col) - 1, createdCell = cell_bars(df[[signed_col]])))
    hide <- which(names(df) %in% hide_phone) - 1
    if (length(hide)) bars <- c(bars, list(list(targets = hide, className = "hide-phone")))
    out <- datatable(df, rownames = FALSE, class = "compact stripe hover",
                     options = list(pageLength = 15, dom = "ftip", columnDefs = bars,
                                    order = list(list(which(names(df) == order_col) - 1, "desc")))) |>
      formatPercentage("Win %", 1) |>
      formatRound(round_cols, digits)
    if (!is.null(signed_col)) {
      out <- out |> formatStyle(signed_col, color = styleInterval(0, c(pal[["rust"]], pal[["green"]])),
                                fontWeight = "600")
    }
    out
  }

  output$tbl_teams <- renderDT(styled_table(d$teams, "Value captured",
                                            c("Value captured", "Value missed", "Net runs"), 1, "Net runs"))
  output$tbl_catchers <- renderDT(styled_table(d$catcher_board, "Total value",
                                               c("Value per challenge", "Total value"), 2, "Total value"))
  output$tbl_batters <- renderDT(styled_table(d$batter_board, "Net decision value",
                                              c("Value captured", "Value missed", "Net decision value"), 2,
                                              "Net decision value"))

  # Teams: value captured (up is good) against value missed (left is good)
  output$team_scatter <- renderPlot({
    k <- plot_cols(is_dark())
    tm <- d$teams |> mutate(abbr = team_abbr[Team])
    mx <- median(tm$`Value missed`); my <- median(tm$`Value captured`)
    rng_x <- range(tm$`Value missed`); rng_y <- range(tm$`Value captured`)
    lab <- if (requireNamespace("ggrepel", quietly = TRUE))
      ggrepel::geom_text_repel(aes(label = abbr), colour = k$ink, size = 3.6, family = plot_font,
                               min.segment.length = 0.3, seed = 608, box.padding = 0.25)
    else geom_text(aes(label = abbr), colour = k$ink, size = 3.4, family = plot_font, vjust = -0.9)
    ggplot(tm, aes(`Value missed`, `Value captured`)) +
      geom_vline(xintercept = mx, linetype = "dashed", colour = k$muted, linewidth = 0.5) +
      geom_hline(yintercept = my, linetype = "dashed", colour = k$muted, linewidth = 0.5) +
      annotate("text", x = rng_x[1], y = rng_y[2], label = "Takes value, misses little",
               hjust = 0, vjust = 1, colour = pal[["green"]], fontface = "bold", size = 4, family = plot_font) +
      annotate("text", x = rng_x[2], y = rng_y[1], label = "Leaves runs on the table",
               hjust = 1, vjust = 0, colour = pal[["rust"]], fontface = "bold", size = 4, family = plot_font) +
      geom_point(aes(fill = `Value captured` - `Value missed`), shape = 21, size = 3.6, colour = k$ink, stroke = 0.4) +
      scale_fill_gradient2(low = pal[["rust"]], mid = k$mid, high = pal[["green"]],
                           midpoint = median(tm$`Value captured` - tm$`Value missed`), guide = "none") +
      lab +
      labs(x = "Value missed (runs from good challenges not made)", y = "Value captured (runs from challenges made)") +
      theme_minimal(base_size = 13, base_family = plot_font) +
      theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = k$mid),
            plot.background = element_rect(fill = NA, colour = NA),
            axis.text = element_text(colour = k$muted), axis.title = element_text(colour = k$ink))
  }, res = 96, bg = "transparent")

  # ===== Player pages =====

  # Switching the role refills the player dropdown with that role's players
  observeEvent(input$p_role, {
    lst <- if (input$p_role == "catcher") catcher_list else batter_list
    updateSelectizeInput(session, "p_player",
                         choices = setNames(as.character(lst$chal_player_id),
                                            sprintf("%s (%d)", lst$chal_player_name, lst$n)),
                         selected = as.character(lst$chal_player_id[1]))
  })

  # Map a height that is a share of the hitter's zone onto the typical zone
  to_typical <- function(pz_norm) LEAGUE_BOT + pz_norm * (LEAGUE_TOP - LEAGUE_BOT)

  p_challenges <- reactive({
    req(input$p_player)
    d$challenges |>
      filter(challenger_role == input$p_role, chal_player_id == as.integer(input$p_player)) |>
      mutate(y = to_typical(pz_norm),
             # Extra inning challenges made after a team's count hit zero have no cost
             # estimate, so they get no grade
             decision = case_when(is.na(ev) ~ "Not graded (extra innings)",
                                  ev > 0 ~ "Worth challenging",
                                  TRUE ~ "Should have held"),
             result = if_else(overturned, "Won", "Lost"))
  })

  p_missed <- reactive({
    req(input$p_player)
    if (input$p_role != "batter") return(d$batter_missed[0, ] |> mutate(y = numeric(0)))
    d$batter_missed |>
      filter(batter_id == as.integer(input$p_player)) |>
      mutate(y = to_typical(pz_norm))
  })

  output$p_title <- renderText({
    ch <- p_challenges(); req(nrow(ch) > 0)
    sprintf("Every challenge by %s, 2026", ch$chal_player_name[1])
  })

  # One sentence that says what the numbers below mean, with the player's
  # rank on the leaderboard, which is the first thing a front office asks.
  output$p_sentence <- renderUI({
    ch <- p_challenges(); req(nrow(ch) > 0)
    name  <- ch$chal_player_name[1]
    last  <- sub("^\\S+\\s+", "", name)          # "William Contreras" -> "Contreras"
    value <- sum(ch$ev, na.rm = TRUE)
    good  <- mean(ch$ev > 0, na.rm = TRUE)
    if (input$p_role == "catcher") {
      board <- d$catcher_board |> arrange(desc(`Total value`))
      row   <- match(name, board$Catcher)
      rank_txt <- if (is.na(row)) "He has too few challenges to be ranked (catchers need 30)."
                  else sprintf("That ranks %s of %d catchers.", ordinal_any(row), nrow(board))
      txt <- sprintf("%s made %d challenges and won %s of them. They added %+.1f expected runs, and %s were worth making. %s",
                     name, nrow(ch), pct(mean(ch$overturned)), value, pct(good), rank_txt)
    } else {
      m     <- p_missed()
      board <- d$batter_board |> arrange(desc(`Net decision value`))
      row   <- match(name, board$Batter)
      rank_txt <- if (is.na(row)) "He has too few challenges to be ranked (batters need 10)."
                  else sprintf("His net decision value ranks %s of %d batters.", ordinal_any(row), nrow(board))
      txt <- sprintf("%s made %d challenges and won %s of them, adding %+.1f expected runs. %s also let %d good challenges go, worth %.1f runs. %s",
                     name, nrow(ch), pct(mean(ch$overturned)), value, last, nrow(m), sum(m$ev), rank_txt)
    }
    p(class = "lead-sentence", txt)
  })

  output$p_boxes <- renderUI({
    ch <- p_challenges(); req(nrow(ch) > 0)
    boxes <- list(
      value_box(title = "Challenges", value = nrow(ch), p(sprintf("%s won", pct(mean(ch$overturned))))),
      value_box(title = "Value added", value = sprintf("%+.2f", sum(ch$ev, na.rm = TRUE)), p("expected runs")),
      value_box(title = "Good decisions", value = pct(mean(ch$ev > 0, na.rm = TRUE)),
                p("of challenges were worth making"))
    )
    if (input$p_role == "batter") {
      m <- p_missed()
      boxes[[4]] <- value_box(title = "Good challenges passed on", value = nrow(m),
                              p(sprintf("worth %.2f expected runs", sum(m$ev))))
    }
    # do.call() passes a list of boxes to layout_columns() as if typed one by one
    do.call(layout_columns, c(list(col_widths = rep(12 / length(boxes), length(boxes))), boxes))
  })

  output$p_map <- renderPlot({
    ch <- p_challenges(); m <- p_missed(); req(nrow(ch) > 0); k <- plot_cols(is_dark())
    ggplot() +
      annotate("rect", xmin = -PLATE_HALF, xmax = PLATE_HALF, ymin = LEAGUE_BOT, ymax = LEAGUE_TOP,
               fill = k$mid, colour = k$zone, linetype = "dashed", linewidth = 0.9) +
      geom_point(data = m, aes(px, y), shape = 1, size = 2.4, colour = pal[["bronze"]], alpha = 0.6) +
      geom_point(data = ch, aes(px, y, colour = decision, shape = result), size = 3, stroke = 1.3) +
      scale_colour_manual(values = c("Worth challenging" = pal[["green"]], "Should have held" = pal[["rust"]],
                                     "Not graded (extra innings)" = k$nograde),
                          name = NULL) +
      scale_shape_manual(values = c("Won" = 16, "Lost" = 4), name = NULL) +
      coord_fixed(xlim = c(-1.6, 1.6), ylim = c(LEAGUE_BOT - 1, LEAGUE_TOP + 1), expand = FALSE) +
      theme_void(base_family = plot_font, base_size = 13) +
      # Two legend rows (color on top, won/lost below) so neither gets cut off.
      # override.aes colors the won/lost symbols so they show in dark mode too.
      guides(colour = guide_legend(order = 1, override.aes = list(shape = 16, size = 3.4)),
             shape  = guide_legend(order = 2, override.aes = list(colour = k$muted))) +
      theme(legend.position = "top", legend.box = "vertical", legend.text = element_text(colour = k$ink))
  }, res = 96, bg = "transparent")

  output$p_detail <- renderUI({
    ch <- p_challenges(); m <- p_missed()
    h <- input$p_hover
    intro <- p(class = "small text-muted", "Hover over a point to see that pitch.")
    if (is.null(h)) return(intro)
    near_ch <- nearPoints(ch, h, xvar = "px", yvar = "y", threshold = 12, maxpoints = 1)
    if (nrow(near_ch)) {
      r <- near_ch
      return(tagList(
        div(class = "group-label", "Challenge"),
        span(class = if (is.na(r$ev)) "pill pill-na" else if (r$ev > 0) "pill pill-go" else "pill pill-hold", r$decision),
        info_rows(c("Date", "Inning", "Count", "Runners", "Batter", "Pitcher", "Pitch",
                    "Umpire called", "Result", "Chance it would win", "Runs at stake", "Expected value"),
                  c(format(as.Date(r$game_date), "%b %d"), sprintf("%s %d", tools::toTitleCase(r$half), r$inning),
                    r$count_str, r$runners, r$batter_name, r$pitcher_name, r$pitch_type,
                    tools::toTitleCase(r$original_call), if (r$overturned) "Overturned" else "Upheld",
                    pct(r$p_win, 1), sprintf("%.3f", r$run_swing),
                    if (is.na(r$ev)) "n/a" else sprintf("%+.3f", r$ev)))
      ))
    }
    near_m <- nearPoints(m, h, xvar = "px", yvar = "y", threshold = 12, maxpoints = 1)
    if (nrow(near_m)) {
      r <- near_m
      return(tagList(
        div(class = "group-label", "Good challenge he passed on"),
        info_rows(c("Date", "Inning", "Count", "Pitch", "Chance it would have won", "Expected value"),
                  c(format(as.Date(r$game_date), "%b %d"), r$inning, r$count_str, r$pitch_type,
                    pct(r$p_win, 1), sprintf("%+.3f", r$ev)))
      ))
    }
    intro
  })

  output$p_table <- renderDT({
    ch <- p_challenges()
    other <- if (input$p_role == "catcher") ch$batter_name else ch$pitcher_name
    df <- tibble(Date = as.Date(ch$game_date), Inning = ch$inning, Count = ch$count_str, Runners = ch$runners,
                 Opponent = other, Call = tools::toTitleCase(ch$original_call),
                 Result = if_else(ch$overturned, "Overturned", "Upheld"),
                 `Chance to win` = ch$p_win, `Runs at stake` = ch$run_swing, Value = ch$ev)
    names(df)[names(df) == "Opponent"] <- if (input$p_role == "catcher") "Batter" else "Pitcher"
    datatable(df, rownames = FALSE, class = "compact stripe hover", selection = "single",
              options = list(pageLength = 10, dom = "ftip", order = list(list(0, "desc")))) |>
      formatPercentage("Chance to win", 1) |>
      formatRound(c("Runs at stake", "Value"), 3) |>
      formatStyle("Value", color = styleInterval(0, c(pal[["rust"]], pal[["green"]])), fontWeight = "600")
  })

  # ===== Picking a real pitch and opening it in the calculator =====
  # A pitch can be picked two ways: a row in the table, or a click on the map.
  picked <- reactiveVal(NULL)
  observeEvent(input$p_player, picked(NULL))   # new player, clear the pick

  observeEvent(input$p_table_rows_selected, {
    picked(p_challenges()[input$p_table_rows_selected, ])
  })

  observeEvent(input$p_click, {
    hit <- nearPoints(p_challenges(), input$p_click, xvar = "px", yvar = "y", threshold = 12, maxpoints = 1)
    if (nrow(hit)) {
      picked(hit)
      # highlight the same pitch in the table (dataTableProxy talks to a table already on the page)
      row <- which(p_challenges()$play_id == hit$play_id & p_challenges()$game_pk == hit$game_pk)
      DT::selectRows(DT::dataTableProxy("p_table"), row)
    }
  })

  # Plain words for a challenge: who, when, what happened
  pitch_story <- function(r) {
    who  <- sprintf("%s (%s)", r$chal_player_name, r$challenger_role)
    what <- if (r$overturned) sprintf("won, overturned to a %s", r$final_call) else sprintf("lost, the %s stood", r$original_call)
    list(
      head = sprintf("%s, %s %s: %s vs %s, %s count, %s",
                     format(as.Date(r$game_date), "%b %d"), tools::toTitleCase(r$half), ordinal_any(r$inning),
                     r$batter_name, r$pitcher_name, r$count_str,
                     if (r$runners == "Empty") "bases empty"
                     else paste(if (grepl("&", r$runners)) "runners on" else "runner on", r$runners)),
      call = sprintf("Called %s. %s challenged and %s.", r$original_call, who, what),
      model = if (is.na(r$ev)) sprintf("The model gave it %s to win (not graded: extra innings).", pct(r$p_win))
              else sprintf("The model gave it %s to win, worth %+.3f runs.", pct(r$p_win), r$ev)
    )
  }

  output$p_pick <- renderUI({
    r <- picked()
    if (is.null(r) || nrow(r) == 0)
      return(div(class = "pick-card", div(class = "what", "Click a point on the map or a row in the table to pick a pitch, then open it in the calculator.")))
    st <- pitch_story(r)
    div(class = "pick-card",
        div(class = "what", tags$b(st$head), span(class = "meta", st$call, " ", st$model)),
        div(class = "pick-actions", actionButton("load_pitch", "Open in calculator", class = "btn-primary")),
        uiOutput("p_video", class = "video-box"))
  })

  # The clip for the picked pitch. Looking it up takes a second, so it has its
  # own output: the rest of the card shows right away and the video follows.
  output$p_video <- renderUI({
    r <- picked(); req(r, nrow(r) == 1)
    pitch_video_ui(r$play_id, savant_clip(r$play_id))
  })

  # In the calculator, the real pitch strip has a "Watch the pitch" link that
  # opens the same video in a pop up window
  observeEvent(input$watch_real, {
    r <- real_pitch(); req(r)
    showModal(modalDialog(
      title = pitch_story(r$row)$head, size = "l", easyClose = TRUE, footer = modalButton("Close"),
      pitch_video_ui(r$row$play_id, savant_clip(r$row$play_id))))
  })

  # Load the picked pitch: set every calculator input to match it, place the
  # ball where the pitch crossed, and switch to the calculator tab.
  observeEvent(input$load_pitch, {
    r <- picked(); req(r, nrow(r) == 1)
    load_real(r)
  })

  # Set every calculator input to match a real challenge (one row of
  # d$challenges). Used by the "Open in calculator" button and by shared links.
  load_real <- function(r) {
    # Use the hitter's own zone if he is in the hitter list, otherwise the typical zone
    in_list <- as.character(r$batter_id) %in% as.character(d$batter_zones$batter_id)
    choice  <- if (in_list) as.character(r$batter_id) else "typical"
    bz  <- if (in_list) d$batter_zones[d$batter_zones$batter_id == r$batter_id, ] else NULL
    top <- if (in_list) bz$sz_top else LEAGUE_TOP
    bot <- if (in_list) bz$sz_bot else LEAGUE_BOT
    runners <- c("1", "2", "3")[c(isTRUE(r$on_1b), isTRUE(r$on_2b), isTRUE(r$on_3b))]

    real_pitch(list(batter_choice = choice, bat_side = r$bat_side, pitch_hand = r$pitch_hand,
                    pitch_group = r$pitch_group, velo = r$velo, pfx_x = r$pfx_x, pfx_z = r$pfx_z,
                    count = sprintf("%d-%d", r$balls, r$strikes), outs = as.character(r$outs),
                    runners = runners, inning = as.character(min(r$inning, 10)),
                    left = as.character(r$chal_left_now), call = r$original_call,
                    # where the pitch crossed, placed on the zone the calculator will show
                    px = r$px, pz = bot + r$pz_norm * (top - bot), row = r))

    settled(FALSE)
    if (choice != input$batter) loading_batter(choice)
    updateSelectizeInput(session, "batter", selected = choice)
    updateRadioButtons(session, "bat_side", selected = r$bat_side)
    updateRadioButtons(session, "pitch_hand", selected = r$pitch_hand)
    updateRadioButtons(session, "pitch_group", selected = r$pitch_group)
    updateRadioButtons(session, "call", selected = r$original_call)
    updateRadioButtons(session, "count", selected = sprintf("%d-%d", r$balls, r$strikes))
    updateRadioButtons(session, "outs", selected = as.character(r$outs))
    updateCheckboxGroupInput(session, "runners", selected = if (length(runners)) runners else character(0))
    updateSelectInput(session, "inning", selected = as.character(min(r$inning, 10)))
    updateRadioButtons(session, "left", selected = as.character(r$chal_left_now))
    updateRadioButtons(session, "map_mode", selected = "value")
    pinned(c(r$px, bot + r$pz_norm * (top - bot)))
    nav_select("main_nav", "Challenge calculator")
  }

  # ===== Save as image =====
  # A 1920 by 1080 PNG (a 16:9 slide) with the banner across the top, the zone
  # map on the left, and the selected spot's numbers on the right. It is drawn
  # in R with the grid package, which places text and shapes in boxes called
  # viewports, and it always uses the light colors so it matches the slides.
  output$save_png <- downloadHandler(
    filename = function() sprintf("abs_%s_%s_%s.png", input$call, sub("-", "", input$count), format(Sys.time(), "%H%M%S")),
    content = function(file) {
      library(grid)
      s <- sit(); sp <- spot(); k <- plot_cols(FALSE)
      # The map is narrower in the image, so keep only the center and plate
      # edge labels along the bottom (the 12 inch labels would collide)
      map <- suppressMessages(zone_plot(k) + baseball_layers(sp$px, sp$pz) +
        scale_x_continuous(breaks = c(-PLATE_HALF, 0, PLATE_HALF), labels = c("plate edge", "center", "plate edge")))
      fam <- plot_font
      dev <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else function(...) grDevices::png(..., type = "cairo")
      dev(file, width = 1920, height = 1080, res = 160, units = "px")
      on.exit(grDevices::dev.off(), add = TRUE)
      grid.newpage()
      grid.rect(gp = gpar(fill = "white", col = NA))
      lay <- grid.layout(2, 2, heights = unit(c(0.32, 0.68), "npc"), widths = unit(c(0.5, 0.5), "npc"))
      pushViewport(viewport(layout = lay))

      # ---- banner ----
      pushViewport(viewport(layout.pos.row = 1, layout.pos.col = 1:2))
      no_call <- is.na(s$cost) || s$swing < 0.01
      grid.rect(gp = gpar(fill = if (no_call) "#E4EBE8" else pal[["pine"]], col = NA))
      ink <- if (no_call) pal[["ink"]] else "white"
      sit_txt <- situation_line(as.integer(input$inning), as.integer(input$outs), input$runners,
                                input$count, as.integer(input$left), input$call, input$pitch_group)
      grid.text(sit_txt, x = 0.025, y = 0.88, just = "left", gp = gpar(col = ink, fontsize = 10, fontfamily = fam, alpha = 0.85))
      if (no_call) {
        grid.text(if (is.na(s$cost)) "No decision: no challenges left" else "Hold: nothing to gain here",
                  x = 0.025, y = 0.55, just = "left", gp = gpar(col = ink, fontsize = 26, fontface = "bold", fontfamily = "serif"))
      } else {
        who   <- if (input$call == "strike") "Batter" else "Pitcher or catcher"
        wrong <- if (input$call == "strike") "this strike was really a ball" else "this ball was really a strike"
        grid.text(bar_phrase(s$be), x = 0.025, y = 0.64, just = "left",
                  gp = gpar(col = ink, fontsize = 23, fontface = "bold", fontfamily = "serif"))
        grid.text(sprintf("%s confidence needed (%s)", pct(s$be), one_in(s$be)), x = 0.025, y = 0.47, just = "left",
                  gp = gpar(col = ink, fontsize = 10.5, fontfamily = fam))
        rule <- paste(strwrap(sprintf("%s: challenge if you're at least %s sure %s. Winning gains %.3f runs; losing gives up a challenge worth about %.3f runs later.",
                                      who, pct(s$be), wrong, s$swing, s$cost), 64), collapse = "\n")
        grid.text(rule, x = 0.53, y = 0.60, just = c("left", "center"), gp = gpar(col = ink, fontsize = 11, fontfamily = fam, lineheight = 1.15))
        # the gauge: chance to win at the selected spot against the confidence needed
        go <- sp$p_win > s$be
        x0 <- 0.025; wbar <- 0.95; yb <- 0.17; hb <- 0.07
        grid.rect(x0, yb, wbar, hb, just = c("left", "center"), gp = gpar(fill = "#3E6B63", col = NA))
        grid.rect(x0, yb, wbar * sp$p_win, hb, just = c("left", "center"), gp = gpar(fill = if (go) "#54D8B1" else "#F2B39A", col = NA))
        grid.rect(x0 + wbar * s$be, yb, 0.003, hb * 1.9, gp = gpar(fill = "white", col = NA))
        grid.text(sprintf("Selected spot (%s): %s chance the challenge wins, %s needed.  %s",
                          spot_words(sp$px, sp$pz), pct(sp$p_win), pct(s$be), if (go) "CHALLENGE" else "HOLD"),
                  x = x0, y = 0.31, just = "left", gp = gpar(col = ink, fontsize = 10.5, fontfamily = fam, fontface = "bold"))
      }
      popViewport()

      # ---- map ----
      pushViewport(viewport(layout.pos.row = 2, layout.pos.col = 1))
      print(map, vp = viewport(width = 0.96, height = 0.94))
      popViewport()

      # ---- numbers ----
      pushViewport(viewport(layout.pos.row = 2, layout.pos.col = 2))
      rows <- c("Location" = spot_words(sp$px, sp$pz),
                "Called a strike by ABS" = pct(sp$p_abs, 1),
                "Called a strike by umpires" = pct(sp$p_ump, 1),
                "Chance the call is wrong" = pct(sp$wrong, 1),
                "Chance a challenge wins" = pct(sp$p_win, 1),
                "Expected value" = if (is.na(sp$ev)) "n/a" else sprintf("%+.3f runs", sp$ev),
                "Runs at stake on the call" = sprintf("%.3f", s$swing),
                "Cost of losing the challenge" = if (is.na(s$cost)) "n/a" else sprintf("%.3f runs", s$cost))
      grid.text(if (input$map_mode == "value") "THE SELECTED SPOT" else "THE SELECTED SPOT (map: umpire vs ABS)",
                x = 0.02, y = 0.92, just = "left", gp = gpar(col = pal[["muted"]], fontsize = 9.5, fontface = "bold", fontfamily = fam))
      yy <- seq(0.84, by = -0.075, length.out = length(rows))
      grid.text(names(rows), x = 0.02, y = yy, just = "left", gp = gpar(col = pal[["muted"]], fontsize = 11, fontfamily = fam))
      grid.text(unname(rows), x = 0.92, y = yy, just = "right", gp = gpar(col = pal[["ink"]], fontsize = 11, fontfamily = fam, fontface = "bold"))
      key <- c(if (is.na(s$cost)) "No challenges left: darker shading means a challenge would have been more likely to win."
               else "Teal side of the bold line: challenge. Rust side: hold.",
               "Dashed box: this hitter's rulebook zone. Thin gray line: where ABS flips to strike.",
               "Baseball drawn at true size (2.9 inches).")
      grid.text(paste(key, collapse = "\n"), x = 0.02, y = 0.1, just = c("left", "center"),
                gp = gpar(col = pal[["muted"]], fontsize = 8.5, fontfamily = fam, lineheight = 1.2))
      grid.text("ABS Challenge Advisor", x = 0.92, y = 0.03, just = "right",
                gp = gpar(col = pal[["muted"]], fontsize = 8, fontfamily = fam))
      popViewport(2)
    }
  )

  # ===== Shareable links =====
  # The web address always describes the calculator, for example
  #   ?h=typical&bs=R&ph=R&pt=fastball&call=strike&n=1-1&o=1&r=1&i=5&l=2&x=9.6&z=29.0
  # (hitter, sides, pitch type, call, count, outs, runners, inning, challenges
  # left, and the ball in inches). A loaded real pitch adds &play=<play id>.
  # updateQueryString() rewrites the address without reloading the page, so
  # anyone can copy it, and opening it rebuilds the same situation.
  share_query <- reactive({
    pos <- ball_pos(); r <- real_pitch()
    q <- c(h = input$batter, bs = input$bat_side, ph = input$pitch_hand, pt = input$pitch_group,
           call = input$call, n = input$count, o = input$outs,
           r = if (length(input$runners)) paste(sort(input$runners), collapse = "") else "0",
           i = input$inning, l = input$left,
           x = sprintf("%.1f", pos[1] * 12), z = sprintf("%.1f", pos[2] * 12),
           play = if (!is.null(r) && !is.null(real_traits())) r$row$play_id else NULL)
    paste0("?", paste(names(q), vapply(q, utils::URLencode, character(1), reserved = TRUE), sep = "=", collapse = "&"))
  })

  url_ready <- reactiveVal(FALSE)   # don't rewrite the address until a shared link has been read

  observe({
    req(url_ready(), identical(input$main_nav, "Challenge calculator"))
    updateQueryString(share_query(), mode = "replace")
  })

  # Read a shared link once, when the page opens. Every value is checked
  # against the allowed choices, so a mangled link can't break the app.
  observeEvent(session$clientData$url_search, {
    q <- parseQueryString(session$clientData$url_search)
    ok <- function(key, allowed) !is.null(q[[key]]) && q[[key]] %in% allowed
    if (length(q)) {
      # A real pitch first, so the situation values below can override it (a "what if")
      if (!is.null(q$play)) {
        row <- d$challenges[d$challenges$play_id == q$play, ]
        if (nrow(row) == 1) load_real(row)
      }
      if (ok("h", batter_choices)) {
        if (!identical(q$h, input$batter)) loading_batter(q$h)
        updateSelectizeInput(session, "batter", selected = q$h)
      }
      if (ok("bs", c("L", "R")))      updateRadioButtons(session, "bat_side", selected = q$bs)
      if (ok("ph", c("L", "R")))      updateRadioButtons(session, "pitch_hand", selected = q$ph)
      if (ok("pt", c("fastball", "breaking", "offspeed"))) updateRadioButtons(session, "pitch_group", selected = q$pt)
      if (ok("call", c("strike", "ball"))) updateRadioButtons(session, "call", selected = q$call)
      if (ok("n", count_choices))     updateRadioButtons(session, "count", selected = q$n)
      if (ok("o", c("0", "1", "2")))  updateRadioButtons(session, "outs", selected = q$o)
      if (!is.null(q$r) && grepl("^(0|1?2?3?)$", q$r)) {
        rr <- if (q$r == "0") character(0) else strsplit(q$r, "")[[1]]
        updateCheckboxGroupInput(session, "runners", selected = rr)
      }
      if (ok("i", as.character(inning_choices))) updateSelectInput(session, "inning", selected = q$i)
      if (ok("l", c("0", "1", "2")))  updateRadioButtons(session, "left", selected = q$l)
      x <- suppressWarnings(as.numeric(q$x)); z <- suppressWarnings(as.numeric(q$z))
      if (length(x) == 1 && length(z) == 1 && is.finite(x) && is.finite(z) && abs(x) <= 13 && z > 0 && z < 72)
        pinned(c(x / 12, z / 12))
    }
    url_ready(TRUE)
  }, once = TRUE)

  # Back to a generic pitch of this type
  observeEvent(input$clear_real, real_pitch(NULL))

  # The strip above the banner. It names the real pitch and lists anything
  # changed since loading, so a "what if" is never mistaken for what happened.
  output$real_strip <- renderUI({
    r <- real_pitch(); req(r)
    st <- pitch_story(r$row)
    if (is.null(real_traits()) && !settled()) return(NULL)
    if (is.null(real_traits()))
      return(div(class = "real-strip",
                 div(span(class = "tag", "Edited"), "This started as a real pitch, but the hitter, a hand, or the pitch type changed, so the map now shows a typical pitch."),
                 actionLink("clear_real", "Dismiss")))
    runners_now <- sort(input$runners)
    changes <- c(
      if (!identical(input$count, r$count)) sprintf("count %s to %s", r$count, input$count),
      if (!identical(input$outs, r$outs)) sprintf("outs %s to %s", r$outs, input$outs),
      if (!identical(as.character(runners_now), as.character(sort(r$runners)))) "runners",
      if (!identical(as.character(input$inning), r$inning)) "inning",
      if (!identical(as.character(input$left), r$left)) "challenges left",
      if (!identical(input$call, r$call)) "the umpire's call"
    )
    pos <- ball_pos()
    moved <- sqrt((pos[1] - r$px)^2 + (pos[2] - r$pz)^2) * 12
    if (moved >= 0.05) changes <- c(changes, sprintf("ball moved %.1f in from where it crossed", moved))
    div(class = "real-strip",
        div(span(class = "tag", if (length(changes)) "Real pitch, what if" else "Real pitch"),
            tags$b(paste0(st$head, ".")), " ", st$call, " ", st$model,
            if (length(changes)) span(class = "changed", paste("Changed from the real pitch:", paste(changes, collapse = "; ")))),
        div(class = "pick-actions",
            actionLink("watch_real", "Watch the pitch"),
            actionLink("clear_real", "Back to a typical pitch")))
  })

  # ===== Break-even grid =====
  # Tango's flat cost of a lost challenge, in runs (Tangotiger blog, Feb 2026)
  TANGO_COST <- 0.20

  # The break-even grid as a ggplot. view is "mine", "tango", or "both" (two
  # panels side by side with the same colors, so the difference is visible).
  be_grid_plot <- function(k, view, outs, inning, left, base_size = 14, stacked = FALSE) {
    base_labels <- c("___" = "Empty", "1__" = "1st", "_2_" = "2nd", "__3" = "3rd",
                     "12_" = "1st & 2nd", "1_3" = "1st & 3rd", "_23" = "2nd & 3rd", "123" = "Loaded")
    counts <- c("0-0", "0-1", "0-2", "1-0", "1-1", "1-2", "2-0", "2-1", "2-2", "3-0", "3-1", "3-2")
    my_cost <- cost_for(inning, left)
    panel_mine  <- if (stacked) sprintf("Mine: %s inning, %d left (cost %.3f)", ordinal(inning), left, my_cost)
                   else sprintf("My model: %s inning, %d challenge%s left (cost %.3f runs)", ordinal(inning), left, if (left == 1) "" else "s", my_cost)
    panel_tango <- if (stacked) sprintf("Tango's chart (flat cost %.2f)", TANGO_COST)
                   else sprintf("Tango's published chart (flat cost %.2f runs, any inning)", TANGO_COST)
    one <- function(cost, panel) d$swing |>
      filter(outs == !!outs) |>
      transmute(bases, balls, strikes, be = break_even(run_swing, cost), panel = panel)
    tg <- tango_be |> filter(outs == !!outs) |> transmute(bases, balls, strikes, be, panel = panel_tango)
    be <- switch(view,
                 mine  = one(my_cost, panel_mine),
                 tango = tg,
                 both  = bind_rows(one(my_cost, panel_mine), tg)) |>
      mutate(count = factor(paste0(balls, "-", strikes), levels = rev(counts)),
             base = factor(base_labels[bases], levels = base_labels),
             panel = factor(panel, levels = c(panel_mine, panel_tango)),
             lab = pct(be),
             light_text = !is.na(be) & (be > 0.48 | be < 0.06))
    two <- view == "both"
    ggplot(be, aes(base, count, fill = be)) +
      # Tiles slightly smaller than their cells leave gaps the page color shows through
      geom_tile(width = 0.95, height = 0.92) +
      geom_text(aes(label = lab, colour = light_text), size = if (stacked) 2.6 else if (two) 3.3 else 4.4,
                family = plot_font, show.legend = FALSE) +
      scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = k$ink)) +
      scale_fill_gradient2(low = pal[["green"]], mid = k$mid, high = pal[["rust"]], midpoint = 0.3,
                           limits = c(0, 0.6), oob = scales::squish, na.value = k$empty, guide = "none") +
      scale_x_discrete(position = "top", labels = if (stacked) function(x) c("Empty" = "0", "1st" = "1", "2nd" = "2", "3rd" = "3",
                                                                                     "1st & 2nd" = "12", "1st & 3rd" = "13", "2nd & 3rd" = "23", "Loaded" = "123")[x]
                                                   else if (two) function(x) sub(" & ", "&", x) else waiver()) +
      { if (two) facet_wrap(~ panel, nrow = if (stacked) 2 else 1) } +
      labs(x = if (stacked) "Bases occupied (0 = empty, 123 = loaded)" else "Runners on base", y = "Count") +
      theme_minimal(base_family = plot_font, base_size = base_size) +
      theme(panel.grid = element_blank(),
            plot.background = element_rect(fill = NA, colour = NA),
            strip.text = element_text(colour = k$ink, face = "bold", hjust = 0, size = base_size * 0.85),
            panel.spacing.x = unit(18, "pt"),
            axis.title = element_text(colour = k$muted),
            axis.title.x.top = element_text(margin = margin(b = 10)),
            axis.text = element_text(colour = k$ink),
            axis.text.x.top = element_text(size = if (two) base_size * 0.7 else base_size * 0.8))
  }

  # The plot's width in the browser, which Shiny reports for every plot. On a
  # phone the side by side view stacks the two grids, and the type shrinks.
  be_width <- reactive(session$clientData$output_be_plot_width %||% 900)
  output$be_plot <- renderPlot({
    narrow <- be_width() < 600
    be_grid_plot(plot_cols(is_dark()), input$be_view, as.integer(input$be_outs),
                 as.integer(input$be_inning), as.integer(input$be_left),
                 base_size = if (narrow) 10 else 14, stacked = narrow)
  }, res = 96, bg = "transparent",
  height = function() if (be_width() < 600) (if (input$be_view == "both") 1000 else 520) else 600)

  # One line comparing the two in this spot, so the gap is stated, not just shown
  output$be_compare_note <- renderUI({
    req(input$be_view != "mine")
    cost <- cost_for(as.integer(input$be_inning), as.integer(input$be_left))
    m <- d$swing |> filter(outs == as.integer(input$be_outs)) |>
      inner_join(tango_be, by = c("bases", "outs", "balls", "strikes"))
    mine <- break_even(m$run_swing, cost); tg <- m$be
    p(class = "small", style = "margin: 0 0 8px;",
      sprintf("With %s out%s in the %s inning and %s challenge%s left, my threshold is lower than Tango's in %d of %d spots, by a median of %d points (%s vs %s). My run values match his closely (with his 0.20 cost, my grid lands within about 3 points of his chart); the gap is the cost of losing a challenge: %.3f runs here vs his flat %.2f.",
              input$be_outs, if (input$be_outs == "1") "" else "s", ordinal(as.integer(input$be_inning)),
              input$be_left, if (input$be_left == "1") "" else "s",
              sum(mine < tg, na.rm = TRUE), sum(!is.na(mine)),
              round(100 * median(tg - mine, na.rm = TRUE)), pct(median(mine, na.rm = TRUE)), pct(median(tg, na.rm = TRUE)),
              cost, TANGO_COST))
  })

  # Save the grid as a 16:9 image for slides, always in light colors
  output$save_be <- downloadHandler(
    filename = function() sprintf("breakeven_%s_%sout_inn%s_%sleft.png", input$be_view, input$be_outs, input$be_inning, input$be_left),
    content = function(file) {
      g <- be_grid_plot(plot_cols(FALSE), input$be_view, as.integer(input$be_outs),
                        as.integer(input$be_inning), as.integer(input$be_left), base_size = 13) +
        labs(title = if (input$be_view == "both") "Same run values, cheaper challenges: my thresholds vs Tango's"
                     else "How sure do you need to be before you challenge?",
             subtitle = sprintf("Minimum chance the call is wrong for a challenge to pay off, %s out%s. Green: challenge on a hunch. Rust: only a sure thing.",
                                input$be_outs, if (input$be_outs == "1") "" else "s"),
             caption = "My model: 2026 MLB RE288 run values, challenge cost by inning and challenges left. Tango: published chart, tangotiger.com, Feb 19, 2026 (flat 0.20 run cost).") +
        theme(plot.title = element_text(face = "bold", colour = pal[["ink"]], size = 18),
              plot.subtitle = element_text(colour = pal[["muted"]], size = 11, margin = margin(b = 10)),
              plot.caption = element_text(colour = pal[["muted"]], size = 8.5),
              plot.background = element_rect(fill = "white", colour = NA),
              plot.margin = margin(18, 24, 12, 18))
      dev <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else function(...) grDevices::png(..., type = "cairo")
      dev(file, width = 1920, height = 1080, res = 144, units = "px")
      on.exit(grDevices::dev.off(), add = TRUE)
      print(g)
    }
  )

  # ===== About =====
  output$about <- renderUI({
    m <- d$meta
    tagList(
      p("I built the ABS Challenge Advisor to tell a batter, catcher, or pitcher when a ball or strike call is worth challenging. ",
        "It weighs three things: the chance the challenge wins, how many runs the call is worth in this exact count ",
        "and base state, and what a lost challenge costs later in the game."),
      h5("How to use it"),
      tags$ol(
        tags$li("Set the situation on the left: the hitter, the count, outs, runners, inning, and challenges left. Darker count buttons have more runs riding on the call."),
        tags$li("Read the banner. Its headline and rule tell you how sure you need to be in this situation. If you're at least that sure the call is wrong, challenge."),
        tags$li("Click the zone map to place the ball, then fine tune it with the arrow keys (0.1 inch per press, 1 inch with Shift). The gauge in the banner shows that spot's chance of winning against the confidence needed. Past the white tick means challenge."),
        tags$li("On the map, the bold line is the challenge line: challenge on the Challenge side, hold on the Hold side."),
        tags$li("Switch the map to Umpire vs ABS to see where umpires miss most."),
        tags$li("Turn on Presenter view in the top bar for bigger type when recording or projecting."),
        tags$li("On a phone, tap Change the situation at the top to open the controls, and use the pad under the map to fine tune the ball."),
        tags$li("To share a situation, click Copy link at the bottom of the sidebar (or copy the address bar). The link opens the same hitter, count, runners, ball location, and real pitch, if one is loaded.")
      ),
      h5("Why the lines sit outside the dashed box"),
      p("The dashed box is the hitter's strike zone. The map plots where the center of the ball crossed the plate. ",
        "Those are not the same thing, so the line where ABS flips to strike, and the challenge line with it, ",
        "sits outside the box. Three things explain the gap:"),
      tags$ol(
        tags$li("Any part of the ball counts. Under the ABS rules a pitch is a strike if any part of the ball touches the zone. ",
                "A baseball's radius is about 1.45 inches, so the center of the ball can be about 1.45 inches outside the box ",
                "and the pitch is still a strike. That is why the line runs a little over an inch wide of the plate on both sides. ",
                "The baseball on the map is drawn at true size to show it."),
        tags$li("The ball is measured at the front of the plate but judged at the middle. The tracking location in this data ",
                "is taken where the pitch crosses the front of home plate. ABS judges the pitch 8.5 inches later, at the middle ",
                "of the plate, after it has dropped a bit more. A pitch that looks a little high at the front can drop into the ",
                "zone by the middle, so the top of the line moves up (about 2.5 inches above the box for a typical hitter). ",
                "The same drop works against low pitches, so the bottom of the line sits only about half an inch below the box."),
        tags$li("The challenge line is about the odds, not just the zone. It marks where the chance of winning equals the ",
                "confidence needed. When a challenge is cheap, the line reaches past the ABS line to take in long shots: ",
                "into the zone for a called strike, out past it for a called ball. When a challenge is costly, it pulls back ",
                "toward pitches that are clearly wrong. In most situations the two lines ",
                "sit within about an inch of each other, because ABS calls change from ball to strike over a very short distance.")
      ),
      p(class = "small text-muted",
        "The distances come from my ABS model in Part 3, which I checked across the zone for a typical hitter. ",
        "The front versus middle of the plate explanation fits the pattern (higher at the top and the bottom) but is my inference from the data, not a published MLB figure."),
      h5("Data and methods"),
      tags$ul(
        tags$li(sprintf("I pulled %s called pitches and %s ABS challenges from the %d regular season (MLB Stats API, via baseballr). %s of challenges were overturned.",
                        format(m$called_pitches, big.mark = ","), format(m$challenges, big.mark = ","), m$season, pct(m$overturn_rate, 1))),
        tags$li(sprintf("The ABS call comes from a gradient boosting model I trained on March to July challenges and tested on August and September: %s accurate, AUC %.3f.",
                        pct(m$test_accuracy, 1), m$test_auc)),
        tags$li("Runs at stake come from an RE288 run expectancy matrix (24 base and out states by 12 counts) that I built from 2026 innings 1 to 8."),
        tags$li("I estimate the cost of a lost challenge from how many future runs teams gained with two challenges left versus one, and one versus none, at the same inning."),
        tags$li(sprintf("Umpire rates come from a second boosting model I built of umpires' original calls. Umpires matched ABS on %s of calls. Umpire rates are shown for context only and never change the advice.",
                        pct(m$ump_agree, 1)))
      ),
      h5("Limits"),
      tags$ul(
        tags$li("My models only know where the pitch crossed the plate. Players decide in about two seconds without tracking data, so the 'value missed' figures are an upper bound."),
        tags$li("A few rare situations, mostly with a runner on third, have little data, and their run values are smoothed toward league patterns."),
        tags$li("Missed challenges on defense are graded at the team level only, because unchallenged pitches do not record the catcher.")
      ),
      p(class = "small text-muted", "Built by Jacob Milham for SAL 608, Applications of Machine Learning for Sports Analytics. ",
        "Data: MLB Advanced Media, used for non-commercial educational purposes.")
    )
  })
}

shinyApp(ui, server)
