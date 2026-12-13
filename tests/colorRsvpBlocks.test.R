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

# Binned plot keeps unfinished people (same N as everyone with a speed).
source("R/plot/font_comparision_plots.R")
session_for <- function(experiment, prolific, levels, colors = c("Black", "Yellow")) {
  rows <- list()
  for (color in colors) {
    thr <- quest_row(
      18,
      paste0("RSVP threshold fontTransparency  - ", color),
      "fontTransparency",
      log10(0.2)
    )
    thr$experiment <- experiment
    thr$ProlificParticipantID <- prolific
    thr$participant <- prolific
    thr$fontColorName <- color
    rows[[length(rows) + 1L]] <- thr
    for (lv in levels) {
      row <- quest_row(
        19,
        paste0("RSVP ", lv, " fontTransparency - ", color),
        "targetDurationSec",
        log10(60 / 100)
      )
      row$experiment <- experiment
      row$ProlificParticipantID <- prolific
      row$participant <- prolific
      row$fontTransparency <- lv
      row$fontColorName <- color
      rows[[length(rows) + 1L]] <- row
    }
  }
  bind_rows(rows)
}
n_on_plot <- function(p) {
  labs <- unlist(lapply(p$layers, function(layer) {
    if (is.null(layer$data) || !"label" %in% names(layer$data)) return(character())
    as.character(layer$data$label)
  }))
  labs <- labs[grepl("italic\\(N\\)", labs)]
  as.integer(sub(".*~", "", labs[[1]]))
}

# Four finished people, one missing 0.1 → still N = 5 on the binned plot.
core <- c(
  lapply(c("a", "b", "c", "d"), function(id) {
    session_for("ColorRsvpX", id, c(1, 0.32, 0.1))
  }),
  list(session_for("ColorRsvpX", "partial", c(1, 0.32)))
)
binned_core <- plot_color_speed_normalized_geomean_binned(core)
stopifnot(!is.null(binned_core), n_on_plot(binned_core) == 5L)

# Residual = individual / 0.5-log-bin geomean (smooth curve). Identical
# speeds → residual 1; still one row per person × color × opacity.
identical_speed <- lapply(c("p1", "p2", "p3"), function(id) {
  session_for("ColorRsvpZ", id, c(1, 0.32, 0.1), colors = c("Black", "Yellow"))
})
res <- prepare_color_rsvp_residual_speed(identical_speed)
stopifnot(
  nrow(res) == 18L,
  all(abs(res$residual_wpm - 1) < 1e-9),
  all(abs(res$wpm / res$geomean_wpm - res$residual_wpm) < 1e-12)
)
# Equivalent log form inside each color × 0.5-log bin.
by_bin <- split(res, list(res$text_color, res$ratio_bin), drop = TRUE)
stopifnot(all(vapply(by_bin, function(g) {
  all(abs(10^(log10(g$wpm) - mean(log10(g$wpm))) - g$residual_wpm) < 1e-9)
}, logical(1))))
res_plot <- plot_color_speed_normalized_residual(identical_speed)
stopifnot(!is.null(res_plot), n_on_plot(res_plot) == 3L)

cat("colorRsvpBlocks: ok\n")
