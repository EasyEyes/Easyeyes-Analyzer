# Run: Rscript tests/filenameSuffixes.test.R
# Uploaded names are renamer-modified copies of what EasyEyes/Pavlovia hands
# the browser: `${repoName}.results.zip`, one token, so any duplicate counter
# lands inside the stem ("ColorRsvp21.results(1).zip"). Accept every variant.
suppressMessages(source("R/utils/logger.R"))
suppressMessages(source("R/preprocess.R"))
init_logger(enabled = FALSE)

verdict <- function(name) {
  is.null(check_file_names(data.frame(
    name = name, datapath = tempfile(), stringsAsFactors = FALSE
  )))
}

# --- Every counter placement is accepted, with and without the space that
# distinguishes Firefox ("(1)") from Chrome/macOS (" (1)").
accepted <- c(
  "ColorRsvp21.results.zip",
  "ColorRsvp21.results(1).zip",
  "ColorRsvp21.results (1).zip",
  "ColorRsvp21.results(12).zip",
  "ColorRsvp21.results_(1).zip",
  "ColorRsvp21.results - Copy.zip",
  "ColorRsvp21.results - Copy (2).zip",
  "ColorRsvp21.results.1.zip",
  "ColorRsvp21.RESULTS.ZIP",
  "ColorRsvp21.RESULTS(1).ZIP",
  "survey.csv",
  "survey (1).csv",
  "study.prolific.csv",
  "study.prolific(1).csv",
  "Reading.pretest.xlsx",
  "Reading.pretest(1).xlsx",
  "Persian_Study_Participant_Status.xlsx",
  "Persian_Study_Participant_Status(1).xlsx"
)
for (name in accepted) {
  if (!verdict(name)) stop("should be accepted: ", name)
}

# --- Normalization strips only the suffix, never the stem or the extension.
stopifnot(
  normalize_filename("ColorRsvp21.results(1).zip") == "ColorRsvp21.results.zip",
  normalize_filename("ColorRsvp21.results (1).zip") == "ColorRsvp21.results.zip",
  normalize_filename("Persian_Study_Participant_Status(1).xlsx") ==
    "Persian_Study_Participant_Status.xlsx",
  # A counter that is not adjacent to the final extension is left alone.
  normalize_filename("(1)ColorRsvp21.results.zip") == "(1)ColorRsvp21.results.zip",
  # .results is part of the stem; a second .zip is a different file.
  normalize_filename("ColorRsvp21.results.zip.zip") ==
    "ColorRsvp21.results.zip.zip"
)

# --- Unsupported names still block, and the dots in the endings stay literal.
rejected <- c(
  "notes.txt",
  "archive(1).zip",
  "results.zip",
  "ColorRsvp21.source.zip",
  # Unescaped dots used to let any character stand in for ".".
  "ColorRsvp21xresultsxzip",
  "myzcsv",
  "surveyxcsv"
)
for (name in rejected) {
  if (verdict(name)) stop("should be rejected: ", name)
}

# --- The message names the files it rejected, escaped, because server.R shows
# it with shinyalert(html = TRUE).
msg <- check_file_names(data.frame(
  name = c("ColorRsvp21.source.zip", "<img src=x onerror=alert(1)>.zip"),
  datapath = c(tempfile(), tempfile()), stringsAsFactors = FALSE
))
stopifnot(
  grepl("ColorRsvp21.source.zip", msg, fixed = TRUE),
  grepl("&lt;img src=x onerror=alert(1)&gt;.zip", msg, fixed = TRUE),
  !grepl("<img", msg, fixed = TRUE),
  # The banner must mention the no-space form users actually hit.
  grepl("'(1)'", msg, fixed = TRUE)
)

# --- Empty archives are still a warning, not a filename rejection, and their
# warning is escaped too.
empty_msg <- empty_archive_warning_html("<b>empty</b>.results.zip")
stopifnot(
  grepl("&lt;b&gt;empty&lt;/b&gt;.results.zip is empty", empty_msg, fixed = TRUE),
  !grepl("<b>", empty_msg, fixed = TRUE)
)

cat("PASS filename suffix handling and alert escaping\n")

# --- Reading a suffixed upload must still find the Prolific export inside the
# archive and the pretest rows in the spreadsheet. Both readers used the path
# string, so "ColorRsvp21.results(1).zip" reached the shell unquoted and
# "Reading.pretest(1).xlsx" was mistaken for a CSV.
suppressMessages({library(dplyr); library(tibble)})
suppressMessages(source("R/report/prolific.R"))

work <- tempfile("suffix-reading-")
dir.create(work)
plain <- file.path(work, "ColorRsvp21.results.zip")
prolific_csv <- file.path(work, "ColorRsvp21.prolific.csv")
writeLines(c(
  "Participant.id,Submission.id,Status,Completion.code,Time.taken,Age,Sex,Nationality",
  "P1,S1,APPROVED,123,600,30,F,US"
), prolific_csv)
zip::zipr(plain, files = basename(prolific_csv), root = work)
suffixed <- file.path(work, "ColorRsvp21.results(1).zip")
stopifnot(file.copy(plain, suffixed))

stopifnot(
  nrow(read_prolific_from_zip(plain, "ColorRsvp21.prolific.csv")) == 1L,
  # Parentheses in the path used to break the shell command and read 0 rows.
  nrow(read_prolific_from_zip(suffixed, "ColorRsvp21.prolific.csv")) == 1L
)

pretest_plain <- file.path(work, "Reading.pretest.xlsx")
openxlsx::write.xlsx(
  data.frame(PavloviaSessionID = c("s1", "s2"), OMT = c(10, 20), Grade = c(-1, -1)),
  pretest_plain
)
pretest_suffixed <- file.path(work, "Reading.pretest(1).xlsx")
stopifnot(file.copy(pretest_plain, pretest_suffixed))
stopifnot(
  nrow(read_pretest_raw(pretest_plain)) == 2L,
  # The upload name decides the reader; the temporary path may not end in .xlsx.
  nrow(read_pretest_raw(pretest_suffixed, xlsx = TRUE)) == 2L,
  is.null(read_pretest_raw(pretest_suffixed))
)
