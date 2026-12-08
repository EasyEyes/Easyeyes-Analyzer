# Run: Rscript tests/prolificSubmissionAttempts.test.R
# Regression for ColorRsvp21: one approved Prolific submission with four
# overlapping EasyEyes attempts. The only complete attempt ended BEFORE the
# three empty tabs were closed. Completion, not latest first/last event, must
# choose the primary attempt; Prolific fields must remain verbatim.
suppressPackageStartupMessages({
  library(dplyr); library(tibble); library(lubridate); library(DT)
  library(readr); library(stringr); library(tidyr); library(emojifont)
})
source("R/load_app.R")
getFormSpree <- function(...) tibble()

root <- tempfile("colorrsvp21-attempts-")
dir.create(root)
participant_id <- "6acf76046790b6a511aa728a"
submission_id <- "6b0d713ed992494979089aef"

write_attempt <- function(id, file_stamp, dates, complete, errors,
                          code_english = "", code_random = "",
                          device = TRUE, with_trials = FALSE) {
  n <- length(dates)
  df <- data.frame(
    experiment = "ColorRsvp21",
    participant = id,
    date = dates,
    ProlificParticipantID = participant_id,
    ProlificSessionID = submission_id,
    experimentCompleteBool = complete,
    error = errors,
    currentFunction = rep("", n),
    completionCodeEnglish = rep(code_english, n),
    completionCodeRandom = rep(code_random, n),
    deviceType = if (device) rep("desktop", n) else rep("", n),
    deviceSystem = if (device) rep("Windows 10", n) else rep("", n),
    deviceSystemFamily = if (device) rep("Windows", n) else rep("", n),
    deviceBrowser = if (device) rep("Chrome", n) else rep("", n),
    deviceBrowserVersion = if (device) rep("157.0.0.0", n) else rep("", n),
    block_condition = if (with_trials) rep("1_1", n) else rep("", n),
    stringsAsFactors = FALSE
  )
  # Codes belong only to the terminal row, as in real EasyEyes CSVs.
  if (n > 1) {
    df$completionCodeEnglish[-n] <- ""
    df$completionCodeRandom[-n] <- ""
  }
  path <- file.path(
    root,
    paste0(
      id, "_", participant_id,
      "_ColorRsvp21_0001_", file_stamp, "_UTC0.csv"
    )
  )
  write.csv(df, path, row.names = FALSE, na = "")
  path
}

paths <- c(
  write_attempt(
    "SpicyYellowPasta895", "2026-11-30_12h51.29.527",
    c("2026-11-30_12h59.05.370 UTC+0", "2026-11-30_14h34.49.622 UTC+0"),
    c(FALSE, TRUE), c("", ""), "completed", "772", with_trials = TRUE
  ),
  write_attempt(
    "KindSilverSnake253", "2026-11-30_13h03.35.084",
    c("2026-11-30_13h04.00.394 UTC+0", "2026-11-30_14h35.43.126 UTC+0"),
    c(FALSE, FALSE), c("", "participant:tabClosed:compatChooseCamera")
  ),
  write_attempt(
    "CoolSkyFig738", "2026-11-30_13h04.29.225",
    c("2026-11-30_13h07.45.725 UTC+0", "2026-11-30_14h35.40.957 UTC+0"),
    c(FALSE, FALSE), c("", "participant:tabClosed:compatChooseCamera")
  ),
  write_attempt(
    "TallRedCake588", "2026-11-30_13h12.59.508",
    c("2026-11-30_14h35.27.601 UTC+0", "2026-11-30_14h35.40.407 UTC+0"),
    c(FALSE, FALSE), c("", "participant:tabClosed:titlePage"), device = FALSE
  )
)
prolific <- file.path(root, "ColorRsvp21.prolific.csv")
writeLines(c(
  "Submission id,Participant id,Status,Time taken,Completion code,Age,Sex,Nationality",
  paste(submission_id, participant_id, "APPROVED", 6234, 772, 30, "Female", "Canada", sep = ",")
), prolific)

paths <- c(paths, prolific)
files <- list(name = basename(paths), data = paths, datapath = paths)
parsed <- read_files(files, progress = NULL)
summary <- generate_summary_table(
  parsed$data_list, parsed$stairs, parsed$pretest, parsed$prolific
)

attempt <- function(id) {
  stopifnot(id %in% summary$`Pavlovia session ID`)
  summary %>% filter(`Pavlovia session ID` == id) %>% slice(1L)
}
spicy <- attempt("SpicyYellowPasta895")
tall <- attempt("TallRedCake588")

# Prolific owns these values. The Analyzer must not invent a status/code.
stopifnot(
  nrow(summary) == 4L,
  all(summary$`Prolific status` == "APPROVED"),
  all(summary$`Completion code` == "772"),
  !any(summary$`Prolific status` == "Tried again"),
  !any(summary$`Completion code` == "Tried again")
)

# Existing attempt-level ok/error fields remain unchanged in meaning.
stopifnot(
  as.character(spicy$ok) == "✅",
  as.character(tall$ok) == "❌",
  tall$error == "participant:tabClosed:titlePage",
  tall$system == "",
  tall$browser == "",
  tall$`Attempt end` == "Nov 30, 2026, 14:35:40",
  # Keep the public surface minimal: no parallel outcome/code/history model.
  !any(c(
    "Attempt outcome", "EasyEyes completion", "Attempt count",
    "Attempt history", "Attempt start"
  ) %in% names(summary))
)

# The later title-page close cannot hide or revoke the earlier completion.
primary <- primary_sessions_per_submission(summary)
stopifnot(
  nrow(primary) == 1L,
  primary$`Pavlovia session ID` == "SpicyYellowPasta895",
  as.character(primary$ok) == "✅",
  primary$`Prolific status` == "APPROVED",
  primary$`Completion code` == "772"
)

# The production DT renderer accepts the primary rows plus hidden children.
widget <- render_summary_datatable(
  primary, unique(primary$`Prolific participant ID`), all_attempts = summary
)
stopifnot(
  inherits(widget, "datatables"),
  "Attempt children" %in% names(widget$x$data)
)

# Native child TRs must have one cell per visible parent column. Otherwise
# values shift sideways when inserted into the real DataTables table. The
# visible count comes from the widget's own columnDefs, so a newly hidden
# column fails here instead of silently misaligning the rows.
child_rows_html <- function(widget) {
  html <- widget$x$data$`Attempt children`
  html <- html[!is.na(html) & nzchar(html)]
  unlist(regmatches(
    html, gregexpr('<tr class="attempt-child-row">.*?</tr>', html)
  ))
}
visible_child_cols <- function(widget) {
  hidden <- unique(unlist(lapply(
    widget$x$options$columnDefs,
    function(def) if (isFALSE(def$visible)) def$targets else NULL
  )))
  ncol(widget$x$data) - length(hidden)
}
child_cell_counts <- function(widget) {
  vapply(
    child_rows_html(widget),
    function(row) length(gregexpr("<td>", row, fixed = TRUE)[[1]]),
    integer(1)
  )
}

child_html <- widget$x$data$`Attempt children`[[1]]
stopifnot(
  length(child_rows_html(widget)) == 3L,
  all(child_cell_counts(widget) == visible_child_cols(widget)),
  !grepl("<thead|<th|<table", child_html)
)

# The device columns kept for the Plots histograms are hidden in the table, so
# they must not occupy a child cell either.
with_devices <- summary %>% mutate(screenWidthPx = 9377L, devicePixelRatio = 3)
widget_devices <- render_summary_datatable(
  primary_sessions_per_submission(with_devices),
  unique(with_devices$`Prolific participant ID`),
  all_attempts = with_devices
)
stopifnot(
  all(c("screenWidthPx", "devicePixelRatio") %in% names(widget_devices$x$data)),
  !grepl("9377", widget_devices$x$data$`Attempt children`[[1]], fixed = TRUE),
  all(child_cell_counts(widget_devices) == visible_child_cols(widget_devices))
)

# Ungrouped display restores the historical marker on non-primary attempts
# only. The successful primary attempt retains its real Prolific fields.
ungrouped <- label_non_primary_attempts(summary)
stopifnot(
  ungrouped$`Prolific status`[ungrouped$`Pavlovia session ID` == "SpicyYellowPasta895"] == "APPROVED",
  ungrouped$`Completion code`[ungrouped$`Pavlovia session ID` == "SpicyYellowPasta895"] == "772",
  all(ungrouped$`Prolific status`[ungrouped$`Pavlovia session ID` != "SpicyYellowPasta895"] == "Tried again"),
  all(ungrouped$`Completion code`[ungrouped$`Pavlovia session ID` != "SpicyYellowPasta895"] == "Tried again"),
  # The display projection must not modify the full summary used by exports.
  all(summary$`Prolific status` == "APPROVED"),
  all(summary$`Completion code` == "772")
)

cat("prolificSubmissionAttempts tests passed\n")
