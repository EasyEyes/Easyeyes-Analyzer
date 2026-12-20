# Run from the repo root: Rscript tests/sessionCsvAverage.test.R
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(lubridate)
})
source("R/preprocess.R")
source("R/threshold_and_warning.R")
source("R/plot/persian_training_plots.R")

rsvp_file <- function(when, quest, n = 25, experiment = "PersianFontsRsvp221") {
  tibble(
    participant = "FA-1",
    ParticipantCode = "FA-1",
    experiment = experiment,
    date = when,
    targetKind = "rsvpReading",
    conditionName = "rsvp",
    font = "Nazanin",
    questMeanAtEndOfTrialsLoop = quest
  )[rep(1, n), ]
}

status <- tibble(
  `Participant Code` = "FA-1",
  code_key = "FA-1",
  exclude = FALSE,
  training_start = as.Date("2026-08-31"),
  training_end = as.Date("2026-09-05")
)

# Two completed RSVP files, 00:00 and 22:37 on the same calendar day.
same_day <- list(
  rsvp_file("2026-09-01_00h00.19.922 UTC+2", quest = -0.2),
  rsvp_file("2026-09-01_22h37.34.209 UTC+2", quest = 0.3)
)
font_pts <- prepare_persian_rsvp_session_font_data(same_day, status = status)
stopifnot(
  nrow(font_pts) == 2L,
  length(unique(font_pts$wpm)) == 2L,
  all(font_pts$phase == "training"),
  all(font_pts$session_date == as.Date("2026-09-01"))
)

# A one-row restart seven minutes before the completed file is not a session.
# A different experiment in that window is kept.
stub <- rsvp_file("2026-08-25_23h39.01.548 UTC+2", quest = 0, n = 1)
full <- rsvp_file("2026-08-25_23h46.40.616 UTC+2", quest = -0.2, n = 25)
other <- rsvp_file(
  "2026-08-25_23h40.00.000 UTC+2",
  quest = 0,
  n = 1,
  experiment = "PersianFontsCrwdngRdngCmfrt574"
)
drop <- restart_stub_session_indices(list(stub, full, other))
stopifnot(identical(drop, 1L))

kept <- prepare_persian_rsvp_session_font_data(
  list(stub, full),
  status = status %>% mutate(
    training_start = as.Date("2026-08-20"),
    training_end = as.Date("2026-08-30")
  )
)
stopifnot(nrow(kept) == 1L)

# Two full files half an hour apart both stay.
both_full <- restart_stub_session_indices(list(
  rsvp_file("2026-10-27_16h42.57.167 UTC+1", quest = -0.2, n = 40),
  rsvp_file("2026-10-27_17h20.21.276 UTC+1", quest = 0.1, n = 40)
))
stopifnot(length(both_full) == 0L)

# Threshold rows: staircases average inside a CSV; two CSVs stay two rows.
# The across-person value is the mean of those CSV values, so N stays 1.
quest <- tibble(
  person_id = "FA-1",
  phase = "training",
  experiment = "PersianFontsRsvp221",
  participant = "pav-1",
  conditionName = "rsvp",
  thresholdParameter = "duration",
  order = c(1L, 1L, 2L),
  session_time = c(
    "2026-09-01 00:00:19",
    "2026-09-01 00:00:19",
    "2026-09-01 22:37:34"
  ),
  questMeanAtEndOfTrialsLoop = c(1, 3, 2)
)
rolled <- quest_means_by_csv(quest, by_phase = TRUE)
stopifnot(
  nrow(rolled$each) == 2L,
  abs(rolled$each$pm[rolled$each$order == 1L] - 2) < 1e-9,
  abs(rolled$each$pm[rolled$each$order == 2L] - 2) < 1e-9,
  nrow(rolled$person) == 1L,
  abs(rolled$person$pm - 2) < 1e-9
)

# Reading pages average inside a CSV. Two CSV speeds then make one person value.
pages <- tibble(
  person_id = "FA-1",
  phase = "training",
  experiment = "PersianFontsCrwdngRdngCmfrt574",
  participant = "pav-1",
  conditionName = "reading Persian Nazanin",
  session_index = c(1L, 1L, 2L, 2L),
  session_time = c(
    "2026-09-01 00:00:19",
    "2026-09-01 00:00:19",
    "2026-09-01 22:37:34",
    "2026-09-01 22:37:34"
  ),
  wordPerMin = c(100, 100, 400, 400)
)
wpm <- reading_wpm_by_csv(pages)
stopifnot(
  nrow(wpm$each) == 2L,
  abs(sort(wpm$each$pm)[1] - 100) < 1e-6,
  abs(sort(wpm$each$pm)[2] - 400) < 1e-6,
  nrow(wpm$person) == 1L,
  abs(wpm$person$pm - 200) < 1e-6
)

cat("sessionCsvAverage: ok\n")
