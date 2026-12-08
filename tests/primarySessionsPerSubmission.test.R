# Run: Rscript tests/primarySessionsPerSubmission.test.R
suppressPackageStartupMessages(library(dplyr))
source("R/report/summary_table.R")

# Completion wins even when another tab has later first AND last events.
df <- tibble(
  `Prolific participant ID` = "P1",
  `Prolific session ID` = "S1",
  `Pavlovia session ID` = c("complete", "later-empty"),
  date = c("Nov 30, 2026, 12:59:05", "Nov 30, 2026, 14:35:27"),
  `Attempt end` = c("Nov 30, 2026, 14:34:49", "Nov 30, 2026, 14:35:40"),
  ok = factor(c("✅", "❌"), levels = c("❌", "🚧", "✅"))
)
out <- primary_sessions_per_submission(df)
stopifnot(nrow(out) == 1L, out$`Pavlovia session ID` == "complete")

# A participant's genuinely separate Prolific submissions remain separate.
df_submissions <- bind_rows(
  df,
  df %>% mutate(`Prolific session ID` = "S2")
)
out_submissions <- primary_sessions_per_submission(df_submissions)
stopifnot(
  nrow(out_submissions) == 2L,
  setequal(out_submissions$`Prolific session ID`, c("S1", "S2")),
  all(out_submissions$`Pavlovia session ID` == "complete")
)

# Without a completion, latest END (not first event) selects the attempt.
df_latest <- df %>%
  mutate(
    ok = factor("❌", levels = c("❌", "🚧", "✅")),
    `Pavlovia session ID` = c("older", "newer"),
    date = c("Nov 30, 2026, 12:00:00", "Nov 30, 2026, 12:01:00"),
    `Attempt end` = c("Nov 30, 2026, 12:30:00", "Nov 30, 2026, 12:31:00")
  )
stopifnot(
  primary_sessions_per_submission(df_latest)$`Pavlovia session ID` == "newer"
)

# Keep every condition row belonging to the primary attempt.
df_conditions <- bind_rows(
  df %>% slice(1L),
  df %>% slice(1L) %>% mutate(condition = "second"),
  df %>% slice(2L)
)
out_conditions <- primary_sessions_per_submission(df_conditions)
stopifnot(nrow(out_conditions) == 2L, all(out_conditions$`Pavlovia session ID` == "complete"))

# Missing Prolific session IDs must not collapse independent Pavlovia files.
df_unlinked <- df %>%
  mutate(`Prolific session ID` = c("", NA_character_))
stopifnot(nrow(primary_sessions_per_submission(df_unlinked)) == 2L)

# Unknown participant IDs likewise retain every attempt.
df_unknown <- df %>% mutate(`Prolific participant ID` = c("", NA_character_))
stopifnot(nrow(primary_sessions_per_submission(df_unknown)) == 2L)

# A missing session-ID column is also per-attempt, never per-participant.
df_no_session_column <- df %>% select(-`Prolific session ID`)
stopifnot(nrow(primary_sessions_per_submission(df_no_session_column)) == 2L)

# Pavlovia IDs can be reused across submissions. Selection in one submission
# must never pull a non-primary row out of another submission with the same ID.
df_reused_ids <- tibble(
  `Prolific participant ID` = "P1",
  `Prolific session ID` = c("S1", "S1", "S2", "S2"),
  `Pavlovia session ID` = rep(c("shared-a", "shared-b"), times = 2),
  date = rep(c(
    "Nov 30, 2026, 12:00:00", "Nov 30, 2026, 12:01:00"
  ), times = 2),
  `Attempt end` = rep(c(
    "Nov 30, 2026, 12:30:00", "Nov 30, 2026, 12:31:00"
  ), times = 2),
  ok = c("✅", "❌", "❌", "❌")
)
out_reused <- primary_sessions_per_submission(df_reused_ids)
stopifnot(
  nrow(out_reused) == 2L,
  out_reused$`Pavlovia session ID`[out_reused$`Prolific session ID` == "S1"] == "shared-a",
  out_reused$`Pavlovia session ID`[out_reused$`Prolific session ID` == "S2"] == "shared-b"
)

# Missing Pavlovia IDs are uncertain, not disposable. Never drop their rows.
df_missing_pavlovia <- df %>%
  mutate(`Pavlovia session ID` = NA_character_)
stopifnot(nrow(primary_sessions_per_submission(df_missing_pavlovia)) == 2L)

# Ungrouped display preserves the historical Analyzer marker on non-primary
# attempts, but never on the completed/primary attempt.
df_labeled <- df %>%
  mutate(`Prolific status` = "APPROVED", `Completion code` = "772")
out_labeled <- label_non_primary_attempts(df_labeled)
stopifnot(
  out_labeled$`Prolific status`[out_labeled$`Pavlovia session ID` == "complete"] == "APPROVED",
  out_labeled$`Completion code`[out_labeled$`Pavlovia session ID` == "complete"] == "772",
  out_labeled$`Prolific status`[out_labeled$`Pavlovia session ID` == "later-empty"] == "Tried again",
  out_labeled$`Completion code`[out_labeled$`Pavlovia session ID` == "later-empty"] == "Tried again",
  # The underlying summary remains untouched: this is a display projection.
  all(df_labeled$`Prolific status` == "APPROVED"),
  all(df_labeled$`Completion code` == "772")
)

# No Prolific report/status means no invented retry label.
df_no_prolific <- df %>%
  mutate(`Prolific status` = " ", `Completion code` = NA_character_)
out_no_prolific <- label_non_primary_attempts(df_no_prolific)
stopifnot(
  all(out_no_prolific$`Prolific status` == " "),
  all(is.na(out_no_prolific$`Completion code`))
)

# Finder-like child content contains only hidden non-primary attempts. Each
# child is a headerless row in the parent table, in the parent column order.
primary_labeled <- primary_sessions_per_submission(df_labeled)
child_html <- attempt_children_html(primary_labeled, df_labeled)
stopifnot(
  length(child_html) == 1L,
  grepl("later-empty", child_html, fixed = TRUE),
  grepl("Tried again", child_html, fixed = TRUE),
  !grepl(">complete<", child_html, fixed = TRUE),
  !grepl("<table", child_html, fixed = TRUE),
  !grepl("<th", child_html, fixed = TRUE),
  grepl(
    '<tr class="attempt-child-row"><td>P1</td><td>S1</td><td>later-empty</td>',
    child_html,
    fixed = TRUE
  ),
  attempt_children_html(primary_labeled[1, ], primary_labeled[1, ]) == ""
)

# Child cells use the parent's compact DISPLAY values, not raw detail payloads.
# Full summaries remain untouched for downloads, plots, and the Pavlovia view.
json <- '{"phase":"completed","outcome":{"type":"selected"},"selectedCamera":{"name":"Front Camera"}}'
df_display <- df_labeled %>% mutate(
  cameraAttempt = c("", json),
  comment = c("", strrep("x", 1000)),
  error = c("", "first<br>second"),
  longTaskSec = c("", "1, 2, 3, 4"),
  snapshotsLink = c(
    "",
    '<a href="https://example.com/snapshots?a=1&b=2" target="_blank">snapshots</a>'
  )
)
child_display <- attempt_children_html(
  primary_sessions_per_submission(df_display), df_display
)
stopifnot(
  # Match cameraAttemptOutcomeText() without emitting thousands of JSON chars.
  grepl("selected: Front Camera", child_display, fixed = TRUE),
  !grepl('{"phase"', child_display, fixed = TRUE),
  # Generic detail columns show the same 30-character preview as the parent.
  grepl(paste0(strrep("x", 30), "..."), child_display, fixed = TRUE),
  !grepl(strrep("x", 31), child_display, fixed = TRUE),
  # Detail previews are plain text, not literal <br> markup.
  grepl("first second", child_display, fixed = TRUE),
  !grepl("&lt;br&gt;", child_display, fixed = TRUE),
  # Match the parent's first-three long-task preview.
  grepl("1, 2, 3, … (4)", child_display, fixed = TRUE),
  # Keep genuine snapshot links, but never display their source markup.
  grepl('<a href="https://example.com/snapshots?a=1&amp;b=2"', child_display, fixed = TRUE),
  grepl(">snapshots</a>", child_display, fixed = TRUE),
  !grepl("&lt;a", child_display, fixed = TRUE),
  identical(df_display$comment[[2]], strrep("x", 1000)),
  identical(df_display$cameraAttempt[[2]], json)
)

# A snapshot-shaped value must never smuggle an active URL into child HTML.
df_unsafe_snapshot <- df_display
df_unsafe_snapshot$snapshotsLink[[2]] <-
  '<a href="javascript:alert(1)" target="_blank">snapshots</a>'
unsafe_child <- attempt_children_html(
  primary_sessions_per_submission(df_unsafe_snapshot), df_unsafe_snapshot
)
stopifnot(
  !grepl("javascript:", unsafe_child, fixed = TRUE),
  grepl("<td>snapshots</td>", unsafe_child, fixed = TRUE)
)

cat("primarySessionsPerSubmission tests passed\n")
