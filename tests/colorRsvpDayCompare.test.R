# Run from the repo root: Rscript tests/colorRsvpDayCompare.test.R
suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tibble)
  library(ggplot2)
})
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

spd <- color_rsvp_day_speed_pairs(data_list)
stopifnot(
  nrow(spd) == 3L,
  setequal(spd$text_color, c("Red", "White", "Black")),
  all(spd$person_id == "66cb2e0bd2169db778550269"),
  abs(spd$earlier_wpm[spd$text_color == "Red"] - 50) < 1e-6,
  abs(spd$later_wpm[spd$text_color == "White"] - 80) < 1e-6
)

thr <- color_rsvp_day_threshold_pairs(data_list)
stopifnot(
  nrow(thr) == 2L,
  abs(thr$earlier_threshold[thr$text_color == "Red"] - 0.2) < 1e-6,
  abs(thr$later_threshold[thr$text_color == "Black"] - 0.4) < 1e-6
)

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
  plot_color_rsvp_speed_today_vs_yesterday(data_list),
  plot_color_rsvp_threshold_today_vs_yesterday(data_list),
  plot_color_rsvp_unique_hue_xy(data_list),
  plot_color_rsvp_unique_hue_table(data_list),
  plot_color_rsvp_equiluminance_y(data_list)
)
stopifnot(all(vapply(plots, inherits, logical(1), "ggplot")))
# Archives share one panel; the person in both archives counts once.
hue_d <- plots[[3]]$data
lum_d <- plots[[5]]$data
stopifnot(
  is.null(plots[[3]]$facet$params$facets),
  nrow(hue_d) == 2L,
  color_rsvp_n_participants(hue_d) == 2L,
  hue_d$n_sessions[hue_d$person_id == "66cb2e0bd2169db778550269"] == 2L,
  color_rsvp_n_participants(lum_d) == 2L
)
hue_built <- ggplot2::ggplot_build(plots[[3]])$layout$panel_params[[1]]
stopifnot(abs(
  attr(plots[[3]], "color_rsvp_panel_w_in") / diff(hue_built$x.range) -
    attr(plots[[3]], "color_rsvp_panel_h_in") / diff(hue_built$y.range)
) < 1e-9)

tab <- attr(plots[[4]], "hue_table")
stopifnot(
  nrow(tab) == 3L,
  all(c("prolific_id", "x", "y") %in% names(tab))
)

# Any two archives are compared, with the lower number on x.
other_days <- list(
  session_rows("ColorRsvp17", "66cb2e0bd2169db778550269"),
  session_rows("ColorRsvp21", "66cb2e0bd2169db778550269", TRUE)
)
other_spd <- color_rsvp_day_speed_pairs(other_days)
other_speed_plot <- plot_color_rsvp_speed_today_vs_yesterday(other_days)
stopifnot(
  nrow(other_spd) == 3L,
  all(other_spd$earlier_experiment == "ColorRsvp17"),
  all(other_spd$later_experiment == "ColorRsvp21"),
  inherits(other_speed_plot, "ggplot"),
  grepl("ColorRsvp17 vs ColorRsvp21", other_speed_plot$labels$subtitle, fixed = TRUE),
  grepl("Mean reading speed", other_speed_plot$labels$subtitle, fixed = TRUE)
)
stopifnot(
  grepl(
    "ColorRsvp26 vs ColorRsvp27",
    plot_color_rsvp_threshold_today_vs_yesterday(data_list)$labels$subtitle,
    fixed = TRUE
  )
)

# One archive, or three archives, is not a comparison.
stopifnot(
  is.null(plot_color_rsvp_speed_today_vs_yesterday(list(day26))),
  is.null(plot_color_rsvp_threshold_today_vs_yesterday(list(day26)))
)
mixed <- list(
  day26,
  day27,
  session_rows("PersianFontsRsvp221", "66cb2e0bd2169db778550269")
)
stopifnot(
  nrow(color_rsvp_day_speed_pairs(mixed)) == 0L,
  is.null(plot_color_rsvp_speed_today_vs_yesterday(mixed)),
  is.null(plot_color_rsvp_threshold_today_vs_yesterday(mixed))
)

# A non-color archive has neither the pair nor the hue blocks.
plain <- list(tibble(
  participant = "P",
  experiment = "Acuity24Fonts",
  conditionName = "foveal acuity",
  thresholdParameter = "targetSizeDeg",
  questMeanAtEndOfTrialsLoop = -0.3
))
stopifnot(
  is.null(plot_color_rsvp_speed_today_vs_yesterday(plain)),
  is.null(plot_color_rsvp_threshold_today_vs_yesterday(plain)),
  is.null(plot_color_rsvp_unique_hue_xy(plain)),
  is.null(plot_color_rsvp_unique_hue_table(plain)),
  is.null(plot_color_rsvp_equiluminance_y(plain))
)
other_plots <- plot_color_transparency_plots(plain)
stopifnot(
  is.null(other_plots$speed_today_vs_yesterday),
  is.null(other_plots$threshold_today_vs_yesterday),
  is.null(other_plots$unique_hue_xy),
  is.null(other_plots$equiluminance_y)
)
empty_plots <- plot_color_transparency_plots(list())
stopifnot(is.null(empty_plots$speed_today_vs_yesterday))

cat("colorRsvpDayCompare: ok\n")
