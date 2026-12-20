# Run from the repo root: Rscript tests/colorRsvpBinned.test.R
suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tibble)
  library(ggplot2)
})
source("R/plot/font_comparision_plots.R")
source("R/plot/color_transparency_plots.R")

quest_wpm <- function(wpm) log10(60 / wpm)

session <- function(experiment, prolific, start, wpm_scale = 1, partial = FALSE) {
  row <- function(cond, color, param, level, q) {
    tibble(
      participant = paste0("N", substr(prolific, 1, 4)),
      ProlificParticipantID = prolific,
      experiment = experiment,
      block = 19L,
      block_condition = paste(cond, color),
      conditionName = if (param == "fontTransparency") {
        paste0("RSVP threshold fontTransparency - ", color)
      } else {
        paste0("RSVP ", level, " fontTransparency - ", color)
      },
      thresholdParameter = param,
      fontTransparency = level,
      questMeanAtEndOfTrialsLoop = q,
      adjustToEquiluminanceAGeomean = NA_real_
    )
  }
  staircases <- function(color, threshold) {
    bind_rows(
      row("thr", color, "fontTransparency", 1, log10(threshold)),
      row("s1", color, "targetDurationSec", 1, quest_wpm(800 * wpm_scale)),
      row("s32", color, "targetDurationSec", 0.32, quest_wpm(200 * wpm_scale))
    )
  }
  rows <- bind_rows(
    staircases("Red", 0.2),
    staircases("Black", 0.4),
    staircases("Yellow", 0.1),
    tibble(
      participant = paste0("N", substr(prolific, 1, 4)),
      experiment = experiment,
      conditionName = "Adjust unique yellow to equiluminance",
      questMeanAtEndOfTrialsLoop = NA_real_,
      adjustToEquiluminanceAGeomean = c(0.4, 0)
    )
  )
  if (partial) rows <- rows[c(1:3, 10:11), ]
  attr(rows, "session_file") <- sprintf(
    "N_%s_%s_0001_2026-12-09_%s.000_UTC0.csv", prolific, experiment, start
  )
  rows
}

pid_a <- "aaaaaaaaaaaaaaaaaaaaaaaa"
pid_b <- "bbbbbbbbbbbbbbbbbbbbbbbb"
pid_c <- "cccccccccccccccccccccccc"
a_late <- session("ColorRsvp27", pid_a, "15h00.00", wpm_scale = 2)
a_first <- session("ColorRsvp27", pid_a, "14h00.00")
a_retest <- session("ColorRsvp28", pid_a, "09h00.00", wpm_scale = 4)
b_partial <- session("ColorRsvp27", pid_b, "14h00.00", partial = TRUE)
c_full <- session("ColorRsvp28", pid_c, "10h00.00")
# The same staircase appearing twice gives one reading.
c_full <- structure(
  bind_rows(c_full, c_full[2, ]),
  session_file = attr(c_full, "session_file")
)

stopifnot(
  color_rsvp_session_staircase_count(a_first) == 9L,
  color_rsvp_session_staircase_count(b_partial) == 3L,
  identical(color_rsvp_zero_equiluminance_colors(a_first), "Yellow"),
  format(color_rsvp_session_start(a_first), "%H:%M") == "14:00"
)

d <- prepare_color_rsvp_binned_readings(list(a_late, a_retest, b_partial, a_first, c_full))
# B is partial, A keeps only the first ColorRsvp27 session, Yellow is dropped.
stopifnot(
  setequal(unique(d$person_id), c(pid_a, pid_c)),
  !"Yellow" %in% d$text_color,
  nrow(d) == 8L,
  all(d$experiment[d$person_id == pid_a] == "ColorRsvp27"),
  all(abs(d$wpm[d$person_id == pid_a & d$actual_transparency == 1] - 800) < 1e-9)
)
red <- d %>% filter(person_id == pid_a, text_color == "Red") %>% arrange(actual_transparency)
stopifnot(abs(red$normalized_transparency - c(0.32, 1) / 0.2) < 1e-12)

# Bins have their upper edge inclusive: x = 1 is in bin 0, x = 10^0.5 in bin 0.5.
bins <- color_rsvp_binned_speed_summary(tibble(
  text_color = "Red",
  normalized_transparency = c(1, 1, 1, 10^0.5, 10^0.5, 10^0.5, 5),
  wpm = c(100, 100, 100, 400, 400, 400, 1)
))
stopifnot(
  nrow(bins) == 2L,
  all(bins$ratio_bin == c(0, 0.5)),
  all(bins$n == 3L),
  abs(bins$y - c(100, 400)) < 1e-9
)

# Noiseless sigmoid readings recover the parameters.
truth <- c(log10(2.5), log10(1300), 0.1, 6)
lx <- seq(-1.2, 2.2, length.out = 60)
fit <- color_rsvp_fit_sigmoid(lx, color_rsvp_sigmoid(lx, truth))
stopifnot(max(abs(fit - truth)) < 1e-4)

# A color with fewer than 5 readings below threshold uses the all-colors lower limit.
readings <- bind_rows(
  tibble(text_color = "Red", normalized_transparency = 10^lx,
         wpm = 10^color_rsvp_sigmoid(lx, truth)),
  tibble(text_color = "White", normalized_transparency = 10^seq(0.1, 2.2, length.out = 20),
         wpm = 10^color_rsvp_sigmoid(seq(0.1, 2.2, length.out = 20), truth))
)
fits <- color_rsvp_sigmoid_fits(readings)
lo_all <- color_rsvp_fit_sigmoid(log10(readings$normalized_transparency), log10(readings$wpm))[1]
stopifnot(
  abs(fits$lo[fits$text_color == "White"] - lo_all) < 1e-12,
  abs(fits$lo[fits$text_color == "Red"] - truth[1]) < 1e-4
)

stopifnot(is.null(plot_color_speed_normalized_geomean_binned(list(a_first, c_full))))
d_full <- session("ColorRsvp28", "dddddddddddddddddddddddd", "11h00.00", wpm_scale = 1.5)
p <- plot_color_speed_normalized_geomean_binned(list(a_first, c_full, d_full))
stopifnot(
  inherits(p, "ggplot"),
  grepl("^RSVP reading speed vs\\.", p$labels$subtitle),
  grepl("Inclusion:.*19 of 28", p$labels$caption),
  grepl("first session only", p$labels$caption),
  grepl("equiluminance", p$labels$caption),
  grepl("Lines connect the binned points", p$labels$caption),
  !grepl("sigmoid", p$labels$caption, ignore.case = TRUE)
)
# The connecting line uses the plotted binned points, not a separate curve.
line_layers <- Filter(function(layer) inherits(layer$geom, "GeomLine"), p$layers)
stopifnot(
  length(line_layers) == 1L,
  inherits(line_layers[[1]]$data, "waiver")
)
built <- ggplot2::ggplot_build(p)
line_data <- built$data[[which(vapply(p$layers, function(l) inherits(l$geom, "GeomLine"), logical(1)))]]
stopifnot(nrow(line_data) == nrow(p$data))
stopifnot(is.null(plot_color_speed_normalized_geomean_binned(list())))

cat("colorRsvpBinned: ok\n")
