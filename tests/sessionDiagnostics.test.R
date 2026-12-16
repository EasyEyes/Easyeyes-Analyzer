# Run: Rscript tests/sessionDiagnostics.test.R
# Ports Gedion's session_diagnostics.py into one compact Sessions column:
#   "<Hz> · <busy%> · graphics lost|no loss"
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(jsonlite)
})
source("R/report/summary_table.R")

# Pair parser: durations only from [start, duration] JSON.
pairs <- parse_long_task_stall_pairs("[[10.0, 0.5], [20.0, 1.5]]")
stopifnot(
  length(pairs) == 2L,
  abs(pairs[[1]] - 0.5) < 1e-9,
  abs(pairs[[2]] - 1.5) < 1e-9
)
stopifnot(length(parse_long_task_stall_pairs("")) == 0L)
stopifnot(length(parse_long_task_stall_pairs(NA_character_)) == 0L)

# Compact formatter.
stopifnot(identical(
  format_session_diagnostics(26, 74, FALSE),
  "26 Hz · 74% busy · no loss"
))
stopifnot(identical(
  format_session_diagnostics(36.4, 30.5, TRUE),
  "36.4 Hz · 30.5% busy · graphics lost"
))
stopifnot(identical(
  format_session_diagnostics(NA_real_, NA_real_, FALSE),
  "no loss"
))

# Full session: flicker median, busy % excluding last row, true graphics loss.
df <- tibble(
  participant = "abc",
  date = "2026-12-09_17h38.00.000",
  PosixSec = c(1000, 1100, 1200, 1300),
  adjustToEquiluminanceFrameRateHz = c(24, 28, NA, 26),
  longTaskSec = c(
    "[[1000, 10]]",
    "[[1100, 20]]",
    "[[1200, 5]]",
    # Last row excluded from busy % (session can end stuck here).
    "[[1300, 100]]"
  ),
  canvasContextLostSec = c(NA, NA, 1250, NA),
  canvasContextRebuiltSec = c(NA, NA, 1251, NA),
  canvasContextTypeAfterRebuild = c("", "", "webgl", "")
)
out <- session_diagnostics_from_df(df)
# stallSec from first three timed rows: 10+20+5 = 35; session = 300 s → 11.7%
stopifnot(
  nrow(out) == 1L,
  out$participant == "abc",
  identical(out$diagnostics, "26 Hz · 11.7% busy · graphics lost")
)

# Shutdown-only WebGL warning pattern: lost without rebuild → not a true loss.
shutdown <- df %>%
  mutate(
    canvasContextLostSec = c(NA, NA, NA, 1299),
    canvasContextRebuiltSec = c(NA, NA, NA, NA)
  )
shutdown_out <- session_diagnostics_from_df(shutdown)
stopifnot(grepl("no loss", shutdown_out$diagnostics, fixed = TRUE))
stopifnot(!grepl("graphics lost", shutdown_out$diagnostics, fixed = TRUE))

# No flicker task / no PosixSec → still reports graphics status.
sparse <- tibble(
  participant = "xyz",
  date = "2026-01-01",
  warning = "WebGL context lost"
)
sparse_out <- session_diagnostics_from_df(sparse)
stopifnot(identical(sparse_out$diagnostics, "no loss"))

# End-to-end: column appears on generate_summary_table.
suppressPackageStartupMessages({
  library(lubridate)
  library(DT)
  library(readr)
  library(stringr)
  library(tidyr)
  library(emojifont)
})
source("R/load_app.R")

csv <- file.path(tempdir(), "diag123_exp_0001_2026-01-01_10h00.00.000_UTC.csv")
writeLines(paste(
  "participant,date,PosixSec,adjustToEquiluminanceFrameRateHz,longTaskSec,canvasContextLostSec,canvasContextRebuiltSec,hardwareConcurrency,experimentCompleteBool",
  'diag123,2026-01-01_10h00.00.000,1000,30,"[[1000, 1]]",,,4,TRUE',
  'diag123,2026-01-01_10h00.00.000,1100,40,"[[1100, 2]]",,,4,TRUE',
  'diag123,2026-01-01_10h00.00.000,1200,35,"[[1200, 50]]",,,4,TRUE',
  sep = "\n"
), csv)
file <- list(name = basename(csv), data = csv, datapath = csv)
parsed <- read_files(file, progress = NULL)
summary <- generate_summary_table(
  parsed$data_list, parsed$stairs, parsed$pretest, parsed$prolific
)
stopifnot(
  "diagnostics" %in% names(summary),
  grepl("Hz", summary$diagnostics[[1]], fixed = TRUE),
  grepl("busy", summary$diagnostics[[1]], fixed = TRUE),
  grepl("no loss", summary$diagnostics[[1]], fixed = TRUE)
)

cat("sessionDiagnostics tests passed\n")
