# Run: Rscript tests/sessionDeviceMetadata.test.R
# Regression for Denis's Sessions-table point 5: a session can have valid
# device metadata and window dimensions on a later row while its first rows
# are blank. Device fields already use first_non_empty(); resolution must not
# be discarded merely because row 1 lacks psychojsWindowDimensions.
suppressPackageStartupMessages({
  library(dplyr); library(tibble); library(lubridate); library(DT)
  library(readr); library(stringr); library(tidyr); library(emojifont)
})
source("R/load_app.R")

metadata_rows <- function(
    dimensions = c("", "NA,NA", "[1080, 707]", "[1080, 707]"),
    screen_width = NULL,
    screen_height = NULL) {
  n <- length(dimensions)
  populated <- c(FALSE, FALSE, rep(TRUE, n - 2))
  out <- tibble(
    participant = rep("MetadataFixture", n),
    date = rep("2026-11-30_10h52.08.974 UTC+0", n),
    deviceType = ifelse(populated, "desktop", ""),
    deviceSystem = ifelse(populated, "OS X 15.1", ""),
    deviceSystemFamily = ifelse(populated, "OS X", ""),
    deviceBrowser = ifelse(populated, "Safari", ""),
    deviceBrowserVersion = ifelse(populated, "18.1", ""),
    psychojsWindowDimensions = dimensions
  )
  if (!is.null(screen_width)) out$screenWidthPx <- screen_width
  if (!is.null(screen_height)) out$screenHeightPx <- screen_height
  out
}

filename <- paste0(
  "MetadataFixture_prolific_ColorRsvp21_0001_",
  "2026-11-30_10h52.08.974_UTC.csv"
)

# --- Real read_files -> Sessions-table pipeline. The first two rows contain
# no metadata; the later rows do. This is the DownForestCarrot954 shape.
csv <- file.path(tempdir(), filename)
readr::write_csv(metadata_rows(), csv, na = "")
file <- list(name = basename(csv), data = csv, datapath = csv)
parsed <- read_files(file, progress = NULL)
summary <- generate_summary_table(
  parsed$data_list, parsed$stairs, parsed$pretest, parsed$prolific
)

stopifnot(
  nrow(summary) == 1L,
  identical(summary[["device type"]][[1]], "desktop"),
  identical(summary$system[[1]], "macOS"),
  identical(summary$browser[[1]], "Safari 18"),
  # RED before the fix: the raw data contain [1080, 707], but row 1 is blank,
  # so ensure_columns() replaces the whole dimension column with NA,NA.
  identical(summary$resolution[[1]], "1080 x 707")
)

# --- Actual screen dimensions retain precedence over the window fallback.
screen_first <- ensure_columns(
  metadata_rows(
    dimensions = c("", "", "[800, 600]", "[800, 600]"),
    screen_width = c(NA, NA, 1280, 1280),
    screen_height = c(NA, NA, 720, 720)
  ),
  filename
)
stopifnot(identical(screen_first$resolution[[1]], "1280 x 720"))

# --- Multiple valid window sizes: preserve the old first-value policy by
# choosing the first VALID value, not a later resize.
first_valid <- ensure_columns(
  metadata_rows(c("", "[800, 600]", "[1080, 707]", "[1080, 707]")),
  filename
)
stopifnot(identical(first_valid$resolution[[1]], "800 x 600"))

# --- Never invent metadata for an attempt that contains none. In particular,
# do not borrow dimensions from another row or another attempt.
missing <- metadata_rows(rep("", 4))
missing[] <- lapply(missing, function(x) rep("", length(x)))
missing$participant <- rep("MetadataFixture", 4)
missing$date <- rep("2026-11-30_10h52.08.974 UTC+0", 4)
missing_out <- ensure_columns(missing, filename)
stopifnot(
  identical(missing_out$deviceType[[1]], ""),
  identical(missing_out$deviceSystemFamily[[1]], ""),
  identical(missing_out$browser[[1]], ""),
  identical(missing_out$resolution[[1]], "")
)

unlink(csv)
cat("sessionDeviceMetadata tests passed\n")
