# Run from the repo root: Rscript tests/rsvpSoundSpeed.test.R
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(ggplot2)
})
source("R/plot/font_comparision_plots.R")
source("R/plot/rsvp_sound_plots.R")

stopifnot(
  identical(parse_rsvp_sound_name("RSVP Silence"), "Silence"),
  identical(parse_rsvp_sound_name("RSVP White Noise"), "White Noise"),
  is.na(parse_rsvp_sound_name("Practice RSVP Courier")),
  is.na(parse_rsvp_sound_name("Age?"))
)

quest_row <- function(condition, quest, thr = "targetDurationSec") {
  tibble(
    participant = "CoolBlueViper614",
    ProlificParticipantID = "abc123",
    block = 3L,
    block_condition = paste0("3_", condition),
    conditionName = condition,
    thresholdParameter = thr,
    targetKind = "rsvpReading",
    questMeanAtEndOfTrialsLoop = quest,
    experiment = "Rsvp20"
  )
}

# ThresholdParameter is often blank on the quest-end row; earlier trials carry it.
session <- bind_rows(
  quest_row("RSVP Silence", NA_real_, "targetDurationSec") %>%
    mutate(questMeanAtEndOfTrialsLoop = NA_real_),
  quest_row("RSVP Silence", log10(60 / 200), NA_character_),
  quest_row("RSVP White Noise", NA_real_, "targetDurationSec") %>%
    mutate(questMeanAtEndOfTrialsLoop = NA_real_),
  quest_row("RSVP White Noise", log10(60 / 100), NA_character_),
  quest_row("Practice RSVP Courier", log10(60 / 50), "targetDurationSec"),
  quest_row("RSVP Emergency Siren", log10(60 / 150), NA_character_)
)
# Donor rows need matching block_condition with thresholdParameter filled.
session$thresholdParameter[session$conditionName == "RSVP Silence" &
                              is.na(session$questMeanAtEndOfTrialsLoop)] <- "targetDurationSec"
session$thresholdParameter[session$conditionName == "RSVP White Noise" &
                              is.na(session$questMeanAtEndOfTrialsLoop)] <- "targetDurationSec"
session$block_condition <- as.character(session$conditionName)

spd <- extract_rsvp_sound_speeds(list(session))
stopifnot(
  setequal(spd$sound_name, c("Silence", "White Noise", "Emergency Siren")),
  abs(spd$wpm[spd$sound_name == "Silence"] - 200) < 1e-6,
  abs(spd$wpm[spd$sound_name == "White Noise"] - 100) < 1e-6
)

p <- plot_rsvp_speed_vs_sound(list(session))
stopifnot(inherits(p, "ggplot"))

# Local Emmalina archives when present: read all three together.
zips <- c(
  "local-test-data/Rsvp20.results.zip",
  "local-test-data/Rsvp21.results.zip",
  "local-test-data/Rsvp22.results.zip"
)
if (all(file.exists(zips))) {
  dest <- file.path(tempdir(), "rsvp-sound-test")
  unlink(dest, recursive = TRUE)
  dir.create(dest)
  data_list <- list()
  for (z in zips) {
    zdest <- file.path(dest, basename(z))
    dir.create(zdest)
    unzip(z, exdir = zdest)
    files <- list.files(zdest, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
    for (f in files) {
      if (grepl("prolific", basename(f), ignore.case = TRUE)) next
      if (file.info(f)$size < 20000) next
      df <- tryCatch(
        as.data.frame(data.table::fread(f, showProgress = FALSE)),
        error = function(e) NULL
      )
      if (is.null(df) || nrow(df) == 0) next
      if (!"experiment" %in% names(df)) {
        df$experiment <- sub("\\.results\\.zip$", "", basename(z))
      }
      data_list[[length(data_list) + 1L]] <- df
    }
  }
  real <- extract_rsvp_sound_speeds(data_list)
  stopifnot(nrow(real) >= 1L, all(nzchar(real$sound_name)))
  real_plot <- plot_rsvp_speed_vs_sound(data_list)
  stopifnot(inherits(real_plot, "ggplot"))
  cat(
    "local archives: people=",
    dplyr::n_distinct(real$person_id),
    " sounds=",
    paste(sort(unique(real$sound_name)), collapse = ", "),
    "\n",
    sep = ""
  )
}

cat("rsvpSoundSpeed: ok\n")
