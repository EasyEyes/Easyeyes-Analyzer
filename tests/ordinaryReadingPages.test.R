# Run from the repo root: Rscript tests/ordinaryReadingPages.test.R
suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(tibble)
  library(readxl)
})
source("R/threshold_and_warning.R")

page_row <- function(condition, font, words, dur, reading_pages = -1) {
  tibble(
    experiment = "exp",
    date = "2026-08-21_18h00",
    block_condition = "2_1",
    participant = "FA-1",
    conditionName = condition,
    font = font,
    readingPages = reading_pages,
    readingPageWords = words,
    readingPageDurationOnsetToOffsetSec = dur,
    targetKind = "reading",
    thresholdParameter = "",
    readingNumberOfQuestions = 4
  )
}

# 2026 ordinary reading: readingPages is -1, four real pages.
real <- bind_rows(lapply(c(12, 11, 10, 13), function(dur) {
  page_row("reading Persian Nazanin", "B-NAZANIN.TTF", 30, dur, -1)
}))
# Beauty is also targetKind reading, one page. It must not be reading speed.
beauty <- page_row("beauty-Nazanin", "B-NAZANIN.TTF", 45, 8, 1)
# Space-bar redo: four flips and one hesitant first page.
flipped <- bind_rows(
  page_row("reading Persian Nazanin", "B-NAZANIN.TTF", 30, 1.2, -1),
  page_row("reading Persian Nazanin", "B-NAZANIN.TTF", 30, 0.2, -1),
  page_row("reading Persian Nazanin", "B-NAZANIN.TTF", 30, 0.15, -1),
  page_row("reading Persian Nazanin", "B-NAZANIN.TTF", 30, 0.12, -1),
  page_row("reading Persian Nazanin", "B-NAZANIN.TTF", 30, 0.1, -1)
)
flipped$date <- "2026-08-25_07h00"
flipped$participant <- "FA-1"

out_real <- ordinary_reading_pages_from_trials(bind_rows(real, beauty))
stopifnot(
  nrow(out_real) == 4L,
  all(out_real$conditionName == "reading Persian Nazanin"),
  all(is.finite(out_real$wordPerMin)),
  all(out_real$wordPerMin < 200)
)

out_flip <- ordinary_reading_pages_from_trials(flipped)
stopifnot(nrow(out_flip) == 0L)

# A real fast reader (about 1900 wpm) is kept. A stall page is dropped,
# and the rest of that font remains.
fast <- bind_rows(
  page_row("reading Persian Nazanin", "B-NAZANIN.TTF", 40, 1.3, 4),
  page_row("reading Persian Nazanin", "B-NAZANIN.TTF", 40, 2.0, 4),
  page_row("reading Persian Nazanin", "B-NAZANIN.TTF", 9, 90, 4)
)
out_fast <- ordinary_reading_pages_from_trials(fast)
stopifnot(nrow(out_fast) == 2L)

cat("ordinaryReadingPages: ok\n")
