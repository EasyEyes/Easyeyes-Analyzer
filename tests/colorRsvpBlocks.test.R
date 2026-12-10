# Run from the repo root: Rscript tests/colorRsvpBlocks.test.R
suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tibble)
})
source("R/plot/color_transparency_plots.R")

stopifnot(
  parse_color_rsvp_text_color("RSVP threshold fontTransparency  - Yellow") == "Yellow",
  parse_color_rsvp_text_color("RSVP 0.22 fontTransparency - Red") == "Red"
)

got <- parse_color_rsvp_actual_transparency(
  c(
    "RSVP 1.0 fontTransparency - Black",
    "RSVP 0.32 fontTransparency - Yellow",
    "RSVP 0.1 fontTransparency - Blue",
    "RSVP 0.22 fontTransparency - Red",
    "RSVP 0.05 fontTransparency - Green",
    "RSVP threshold fontTransparency  - Black"
  ),
  font_transparency = c(NA, NA, NA, NA, NA, 1),
  block = c(19, 20, 21, 99, 3, 18)
)
stopifnot(all.equal(got, c(1, 0.32, 0.1, 0.22, 0.05, 1)))

# The recorded fontTransparency wins over a different number in the name,
# and the block number is not consulted.
from_column <- parse_color_rsvp_actual_transparency(
  "whatever the condition is called",
  font_transparency = 0.15,
  block = 18
)
stopifnot(abs(from_column - 0.15) < 1e-9)

stopifnot(
  color_rsvp_name_from_rgba("UniqueYellowEq") == "Yellow",
  color_rsvp_name_from_rgba("0, 0, 0, 1") == "Black",
  color_rsvp_name_from_rgba("1, 1, 1, 1") == "White",
  color_rsvp_name_from_rgba("0.5819, 0, 0, 1") == "Red",
  color_rsvp_name_from_rgba("0, 0.3362, 0, 1") == "Green",
  color_rsvp_name_from_rgba("0, 0, 0.9735, 1") == "Blue"
)

quest_row <- function(block, condition, parameter, quest) {
  tibble(
    participant = "BoldBlackDragon351",
    ProlificParticipantID = "66cb2e0bd2169db778550269",
    block = block,
    block_condition = paste0(block, "_1"),
    conditionName = condition,
    thresholdParameter = parameter,
    targetKind = "rsvpReading",
    fontTransparency = NA_real_,
    questMeanAtEndOfTrialsLoop = quest
  )
}

# ColorRsvp26 layout: threshold is block 18, speed is 1.0 / 0.32 / 0.1.
session <- bind_rows(
  quest_row(18, "RSVP threshold fontTransparency  - Yellow", "fontTransparency", log10(0.2)),
  quest_row(18, "RSVP threshold fontTransparency  - Black", "fontTransparency", log10(0.4)),
  quest_row(19, "RSVP 1.0 fontTransparency - Yellow", "targetDurationSec", log10(60 / 200)),
  quest_row(20, "RSVP 0.32 fontTransparency - Yellow", "targetDurationSec", log10(60 / 100)),
  quest_row(21, "RSVP 0.1 fontTransparency - Yellow", "targetDurationSec", log10(60 / 50)),
  quest_row(17, "RSVP practice threshold fontTransparency  - Black", "fontTransparency", log10(0.9))
)
thr <- extract_color_rsvp_thresholds(list(session))
spd <- extract_color_rsvp_speeds(list(session))
stopifnot(
  nrow(thr) == 2L,
  setequal(thr$text_color, c("Yellow", "Black")),
  abs(thr$threshold_transparency[thr$text_color == "Yellow"] - 0.2) < 1e-6,
  nrow(spd) == 3L,
  all(spd$text_color == "Yellow"),
  all.equal(sort(spd$actual_transparency), c(0.1, 0.32, 1))
)

norm <- prepare_color_rsvp_normalized_speed(list(session))
stopifnot(nrow(norm) == 3L, all(norm$text_color == "Yellow"))

# A future experiment: renamed conditions, new block numbers, color and
# transparency only in the CSV parameters.
future_row <- function(block, parameter, quest, transparency, rgba) {
  tibble(
    participant = "P",
    ProlificParticipantID = "abc123",
    block = block,
    block_condition = paste0("x", block),
    conditionName = paste0("condition-", block),
    thresholdParameter = parameter,
    targetKind = "rsvpReading",
    fontTransparency = transparency,
    fontColorRGBA = rgba,
    questMeanAtEndOfTrialsLoop = quest
  )
}
future <- bind_rows(
  future_row(3, "fontTransparency", log10(0.25), 1, "UniqueOrangeEq"),
  future_row(9, "targetDurationSec", log10(60 / 80), 0.4, "UniqueOrangeEq"),
  future_row(1, "fontTransparency", log10(0.9), 1, "0, 0, 0, 1") %>%
    mutate(conditionName = "practice run")
)
fut_thr <- extract_color_rsvp_thresholds(list(future))
fut_spd <- extract_color_rsvp_speeds(list(future))
stopifnot(
  nrow(fut_thr) == 1L,
  fut_thr$text_color == "Orange",
  abs(fut_thr$threshold_transparency - 0.25) < 1e-6,
  nrow(fut_spd) == 1L,
  abs(fut_spd$actual_transparency - 0.4) < 1e-6,
  fut_spd$text_color == "Orange"
)

# Unfinished speed runs are missing an opacity level that most people have.
speed_rows <- tibble(
  person_id = rep(c("a", "b", "c", "partial"), c(3, 3, 3, 2)),
  actual_transparency = c(0.1, 0.32, 1, 0.1, 0.32, 1, 0.1, 0.32, 1, 0.32, 1),
  text_color = "Black",
  normalized_transparency = 1,
  wpm = 100
)
kept <- color_rsvp_drop_unfinished_speed(speed_rows)
stopifnot(setequal(unique(kept$person_id), c("a", "b", "c")))

cat("colorRsvpBlocks: ok\n")
