# Run from the repo root: Rscript tests/colorRsvpHueLuminance.test.R
suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tibble)
  library(ggplot2)
})
source("R/plot/font_comparision_plots.R")
source("R/plot/color_transparency_plots.R")

blue <- srgb_to_xyY(0, 0, 1)
stopifnot(
  abs(blue$x - 0.150) < 0.001,
  abs(blue$y - 0.060) < 0.001,
  abs(blue$Y - 0.0722) < 0.001
)
black <- srgb_to_xyY(0, 0, 0)
stopifnot(is.na(black$x), is.na(black$y), black$Y == 0)

quest_wpm <- function(wpm) log10(60 / wpm)

session_rows <- function(experiment, prolific, include_extra_white = FALSE) {
  speed <- function(level, color, wpm) {
    tibble(
      participant = paste0("N", substr(prolific, 1, 4)),
      ProlificParticipantID = prolific,
      experiment = experiment,
      block = 19L,
      block_condition = paste(experiment, level, color),
      conditionName = paste0("RSVP ", level, " fontTransparency - ", color),
      thresholdParameter = "targetDurationSec",
      targetKind = "rsvpReading",
      fontTransparency = level,
      fontColorRGBA = NA_character_,
      questMeanAtEndOfTrialsLoop = quest_wpm(wpm),
      adjustToUniqueHueMeanColorRGBA = NA_character_,
      adjustToUniqueHueColorRGBA = NA_character_,
      adjustToUniqueHueColorName = NA_character_,
      adjustToEquiluminanceTestColorRGBA = NA_character_,
      adjustToEquiluminanceColorName = NA_character_
    )
  }
  thr <- function(color, opacity) {
    speed(1, color, 100) %>%
      mutate(
        thresholdParameter = "fontTransparency",
        conditionName = paste0("RSVP threshold fontTransparency - ", color),
        fontTransparency = 1,
        questMeanAtEndOfTrialsLoop = log10(opacity),
        block_condition = paste(experiment, "thr", color)
      )
  }
  hue <- function(color, rgba) {
    speed(1, color, 100) %>%
      mutate(
        conditionName = paste("Set unique", tolower(color)),
        thresholdParameter = NA_character_,
        questMeanAtEndOfTrialsLoop = NA_real_,
        adjustToUniqueHueColorName = paste0("Unique", color),
        adjustToUniqueHueMeanColorRGBA = rgba,
        block_condition = paste(experiment, "hue", color)
      )
  }
  eq <- function(color, rgba) {
    speed(1, color, 100) %>%
      mutate(
        conditionName = paste("Adjust unique", tolower(color), "to equiluminance"),
        thresholdParameter = NA_character_,
        questMeanAtEndOfTrialsLoop = NA_real_,
        adjustToEquiluminanceColorName = paste0("Unique", color, "Eq"),
        adjustToEquiluminanceTestColorRGBA = rgba,
        block_condition = paste(experiment, "eq", color)
      )
  }
  rows <- bind_rows(
    speed(1, "Red", 100),
    speed(0.32, "Red", 50),
    speed(0.1, "Red", 25),
    speed(1, "White", 80),
    speed(0.32, "White", 80),
    speed(0.1, "White", 80),
    speed(1, "Black", 120),
    thr("Red", 0.2),
    thr("Black", 0.4),
    hue("Red", "1, 0, 0, 1"),
    eq("Blue", "0, 0, 1, 1")
  )
  if (include_extra_white) {
    rows <- bind_rows(rows, speed(0.01, "White", 5))
  }
  rows
}

day26 <- session_rows("ColorRsvp26", "66cb2e0bd2169db778550269")
day27 <- session_rows("ColorRsvp27", "66cb2e0bd2169db778550269", TRUE)
only26 <- session_rows("ColorRsvp26", "aaaaaaaaaaaaaaaaaaaaaaaa")
data_list <- list(day26, day27, only26)

hues <- color_rsvp_saved_color_settings(data_list, "hue")
stopifnot(
  all(hues$text_color == "Red"),
  nrow(hues) == 3L,
  abs(hues$x[1] - srgb_to_xyY(1, 0, 0)$x) < 1e-6
)

eqs <- color_rsvp_saved_color_settings(data_list, "equiluminance")
stopifnot(
  all(eqs$text_color == "Blue"),
  abs(eqs$Y[1] - blue$Y) < 1e-6
)

plots <- list(
  hue_xy = plot_color_rsvp_unique_hue_xy(data_list),
  hue_table = plot_color_rsvp_unique_hue_table(data_list),
  luminance = plot_color_rsvp_equiluminance_y(data_list)
)
stopifnot(all(vapply(plots, inherits, logical(1), "ggplot")))
# Archives share one panel; the person in both archives counts once.
hue_d <- plots$hue_xy$data
lum_d <- plots$luminance$data
stopifnot(
  is.null(plots$hue_xy$facet$params$facets),
  nrow(hue_d) == 2L,
  color_rsvp_n_participants(hue_d) == 2L,
  hue_d$n_sessions[hue_d$person_id == "66cb2e0bd2169db778550269"] == 2L,
  color_rsvp_n_participants(lum_d) == 2L
)
hue_built <- ggplot2::ggplot_build(plots$hue_xy)$layout$panel_params[[1]]
stopifnot(abs(
  attr(plots$hue_xy, "color_rsvp_panel_w_in") / diff(hue_built$x.range) -
    attr(plots$hue_xy, "color_rsvp_panel_h_in") / diff(hue_built$y.range)
) < 1e-9)

# The table is download-only on the Plots tab.
tab <- attr(plots$hue_table, "hue_table")
stopifnot(
  nrow(tab) == 3L,
  all(c("prolific_id", "x", "y") %in% names(tab)),
  isTRUE(attr(plots$hue_table, "plots_download_only"))
)

# The archive-vs-archive speed and threshold scatters were removed.
all_plots <- plot_color_transparency_plots(data_list)
stopifnot(
  !any(c("speed_today_vs_yesterday", "threshold_today_vs_yesterday") %in% names(all_plots)),
  !exists("plot_color_rsvp_speed_today_vs_yesterday"),
  !exists("plot_color_rsvp_threshold_today_vs_yesterday")
)

# A non-color archive has no hue blocks.
plain <- list(tibble(
  participant = "P",
  experiment = "Acuity24Fonts",
  conditionName = "foveal acuity",
  thresholdParameter = "targetSizeDeg",
  questMeanAtEndOfTrialsLoop = -0.3
))
stopifnot(
  is.null(plot_color_rsvp_unique_hue_xy(plain)),
  is.null(plot_color_rsvp_unique_hue_table(plain)),
  is.null(plot_color_rsvp_equiluminance_y(plain))
)
other_plots <- plot_color_transparency_plots(plain)
stopifnot(
  is.null(other_plots$unique_hue_xy),
  is.null(other_plots$equiluminance_y)
)
empty_plots <- plot_color_transparency_plots(list())
stopifnot(is.null(empty_plots$unique_hue_xy))

cat("colorRsvpHueLuminance: ok\n")
