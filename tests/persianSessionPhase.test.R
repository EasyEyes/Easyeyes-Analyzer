# Run from the repo root: Rscript tests/persianSessionPhase.test.R
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(lubridate)
})
source("R/preprocess.R")
source("R/threshold_and_warning.R")
source("R/plot/persian_training_plots.R")

session <- function(file, kinds) {
  df <- tibble(
    participant = "FA-1",
    ParticipantCode = "FA-1",
    experiment = "x",
    date = "",
    targetKind = kinds,
    conditionName = ifelse(kinds == "reading", "reading Persian Nazanin", "rsvp Persian Mj_Hoor")
  )
  attr(df, "session_file") <- file
  df
}
assessment <- c("letter", "reading", "rsvpReading")
files <- list(
  session("FA-1_Cmfrt574_0001_2026-08-27_02h05.50.908_UTC2.csv", assessment),
  session("FA-1_Rsvp221_0002_2026-08-28_19h30.24.020_UTC2.csv", "rsvpReading"),
  session("FA-1_Rsvp221_0008_2026-09-05_02h58.09.836_UTC2.csv", "rsvpReading"),
  session("FA-1_Cmfrt574_0009_2026-09-05_19h42.39.110_UTC2.csv", assessment)
)

# File-name clock beats the later CSV `date` column.
stopifnot(format(session_start_from_df(files[[3]]), "%H:%M:%S") == "02:58:09")

date_only <- tibble(
  `Participant Code` = "FA-1", code_key = "FA-1", exclude = FALSE,
  training_start = as.Date("2026-08-28"), training_end = as.Date("2026-09-05")
)
meta <- build_persian_session_meta(files, status = date_only)
stopifnot(identical(meta$phase[order(meta$session_index)], c("pre", "training", "training", "post")))

# A time in the sheet is compared with the session start clock.
with_time <- date_only %>% mutate(
  training_start_time = as.POSIXct(NA, tz = "UTC"),
  training_end_time = as.POSIXct("2026-08-28 20:00:00", tz = "UTC")
)
meta <- build_persian_session_meta(files, status = with_time)
stopifnot(identical(meta$phase[order(meta$session_index)], c("pre", "training", "post", "post")))

# RSVP staircase rows are one per tested word; trial counts use one per trial.
stairs <- tibble(
  session_index = 1L,
  questTrialIndex = c(1L, 1L, 1L, 2L, 2L, 2L),
  trialGivenToQuest = TRUE
)
stopifnot(nrow(stairs_one_row_per_trial(stairs)) == 2L)

cat("persianSessionPhase: ok\n")
