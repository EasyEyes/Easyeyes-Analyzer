library(dplyr)
library(DT)
source("R/utils/utility.R")
source("R/report/error_explanations.R")
source("R/report/unmet_needs_explanations.R")
# Each time update the summary table, the rmd report need to be updated accordingly.

# JS lives in www/summaryTable.js (loaded from ui.R). DT wraps this as
# function(table) { ... }, so only the body goes here.
data_table_call_back <- paste(
  "if (window.initSummaryTableCallbacks) {",
  "  window.initSummaryTableCallbacks(table);",
  "}"
)

# Sessions columns kept for the Plots device histograms but hidden in the table.
# Child rows must skip exactly the same columns, or every value shifts left.
summary_hidden_columns <- c("screenWidthPx", "devicePixelRatio")

get_lateness_and_duration <- function(all_files) {
  required <- c(
    "participant", "date",
    "targetMeasuredLatenessSec", "targetMeasuredDurationSec", "targetDurationSec"
  )
  if (is.null(all_files) || nrow(all_files) == 0 || !all(required %in% names(all_files))) {
    return(empty_lateness_duration())
  }

  t <- all_files %>%
    select(
      participant,
      date,
      targetMeasuredLatenessSec,
      targetMeasuredDurationSec,
      targetDurationSec
    ) %>%
    mutate(
      targetDurationSec = as.numeric(targetDurationSec),
      targetMeasuredLatenessSec = as.numeric(targetMeasuredLatenessSec)
    ) %>% 
    filter(!is.na(date))
  
  if (nrow(t) == 0) {
    return(empty_lateness_duration())
  }

  if (is.character(t$targetMeasuredDurationSec)) {
    t <- t %>% separate_rows(targetMeasuredDurationSec, sep = ',')
  }
  
  t$targetMeasuredDurationSec <-
    as.numeric(t$targetMeasuredDurationSec)
  
  t <- t %>%
    group_by(participant, date) %>%
    summarize(
      targetMeasuredLatenessMeanSec = mean(targetMeasuredLatenessSec, na.rm = TRUE) * 1000,
      targetMeasuredLatenessSDSec = sd(targetMeasuredLatenessSec, na.rm = TRUE) * 1000,
      targetMeasuredDurationMeanSec = mean(targetMeasuredDurationSec - targetDurationSec, na.rm = TRUE) * 1000,
      targetMeasuredDurationSDSec = sd(targetMeasuredDurationSec - targetDurationSec, na.rm = TRUE) * 1000,
      .groups = "drop"
    ) %>%
    mutate(
      tardyMs = round(targetMeasuredLatenessMeanSec),
      excessMs = round(targetMeasuredDurationMeanSec)
    ) %>%
    select(
      -targetMeasuredLatenessMeanSec,-targetMeasuredLatenessSDSec,-targetMeasuredDurationMeanSec,-targetMeasuredDurationSDSec
    )
  
  return(t)
}

first_nonempty_string <- function(values) {
  values <- values[!is.na(values) & values != ""]
  if (length(values) > 0) {
    return(values[[1]])
  }
  ""
}

last_nonempty_string <- function(values) {
  values <- values[!is.na(values) & values != ""]
  if (length(values) > 0) {
    return(values[[length(values)]])
  }
  ""
}

collect_camera_attempt <- function(df) {
  if (!"cameraAttemptJSON" %in% names(df)) {
    return(NULL)
  }
  attempt <- df %>%
    select(participant, date, cameraAttemptJSON) %>%
    filter(!is.na(cameraAttemptJSON) & cameraAttemptJSON != "") %>%
    tail(1)
  if (nrow(attempt) == 0) {
    return(NULL)
  }
  attempt
}

summarize_camera_attempts <- function(chunks) {
  if (is.null(chunks)) {
    chunks <- list()
  }
  attempts <- bind_rows_or_empty(chunks)
  if (nrow(attempts) == 0) {
    attempts <- tibble(
      participant = character(),
      date = character(),
      cameraAttemptJSON = character()
    )
  } else {
    attempts <- attempts %>%
      group_by(participant, date) %>%
      summarize(
        cameraAttemptJSON = last_nonempty_string(cameraAttemptJSON),
        .groups = "drop"
      )
  }
  attempts %>% rename(cameraAttempt = cameraAttemptJSON)
}

normalize_block_condition_col <- function(df) {
  if (!"block_condition" %in% names(df)) {
    df$block_condition <- ""
  }
  df$block_condition <- as.character(df$block_condition)
  df
}

empty_font_params <- function() {
  tibble(
    participant = character(),
    date = character(),
    block_condition = character(),
    fontSizePx = double(),
    viewingDistanceCm = double(),
    fontRenderMaxPx = double(),
    fontMaxPx = double()
  )
}

ensure_font_params_joinable <- function(df) {
  required <- c("participant", "date", "block_condition")
  if (all(required %in% names(df))) {
    return(df)
  }
  empty_font_params()
}

empty_comments_data <- function() {
  tibble(
    participant = character(),
    date = character(),
    comment = character()
  )
}

ensure_comments_joinable <- function(df) {
  if (all(c("participant", "date") %in% names(df))) {
    if (!"comment" %in% names(df)) {
      df$comment <- NA_character_
    }
    return(df)
  }
  empty_comments_data()
}

empty_all_files <- function() {
  tibble(
    participant = character(),
    date = character(),
    block = numeric(),
    block_condition = character(),
    conditionName = character(),
    trial = integer(),
    targetMeasuredLatenessSec = numeric(),
    targetMeasuredDurationSec = character(),
    targetDurationSec = numeric(),
    error = character(),
    warning = character()
  )
}

ensure_all_files_schema <- function(df) {
  required <- c(
    "participant", "date", "block_condition", "trial",
    "targetMeasuredLatenessSec", "targetMeasuredDurationSec", "targetDurationSec",
    "error", "warning"
  )
  if (all(required %in% names(df))) {
    return(df)
  }
  empty_all_files()
}

empty_params <- function() {
  tibble(
    participant = character(),
    date = character(),
    `heapTotalAfterDrawing (MB)` = numeric(),
    `heapLimitAfterDrawing (MB)` = numeric(),
    deviceMemoryGB = numeric(),
    mustTrackSec = numeric()
  )
}

ensure_params_schema <- function(df) {
  required <- c(
    "participant", "date", "deviceMemoryGB", "mustTrackSec",
    "heapTotalAfterDrawing (MB)", "heapLimitAfterDrawing (MB)"
  )
  if (all(required %in% names(df))) {
    return(df)
  }
  empty_params()
}

empty_long_task_sec <- function() {
  tibble(
    participant = character(),
    date = character(),
    longTaskSec = character()
  )
}

# New CSV field longTaskSecs: all long-task durations (sec) during a trial.
# Accept JSON array, comma/space list, or a single number.
parse_long_task_secs_cell <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(numeric(0))
  }
  if (is.list(x) && !is.data.frame(x)) {
    return(parse_long_task_secs_cell(unlist(x, use.names = FALSE)))
  }
  if (is.numeric(x)) {
    return(as.numeric(x[is.finite(as.numeric(x))]))
  }
  if (length(x) > 1) {
    return(unlist(lapply(x, parse_long_task_secs_cell), use.names = FALSE))
  }
  if (is.na(x)) {
    return(numeric(0))
  }
  s <- trimws(as.character(x)[[1]])
  if (!nzchar(s) || tolower(s) %in% c("na", "nan", "null", "none", "[]")) {
    return(numeric(0))
  }
  if (startsWith(s, "[") || startsWith(s, "{")) {
    parsed <- tryCatch(jsonlite::fromJSON(s), error = function(e) NULL)
    if (is.null(parsed)) {
      return(numeric(0))
    }
    nums <- suppressWarnings(as.numeric(unlist(parsed, use.names = FALSE)))
    return(nums[is.finite(nums)])
  }
  parts <- unlist(strsplit(s, "[,;\\s]+"), use.names = FALSE)
  nums <- suppressWarnings(as.numeric(parts))
  nums[is.finite(nums)]
}

# Old CSV field longTask: one PerformanceEntry JSON (duration in ms) or one number.
parse_long_task_json_sec <- function(x) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) {
    return(numeric(0))
  }
  if (is.numeric(x)) {
    v <- as.numeric(x)[[1]]
    if (!is.finite(v)) {
      return(numeric(0))
    }
    # PerformanceEntry durations are ms; small values are already seconds.
    return(if (v > 10) v / 1000 else v)
  }
  s <- trimws(as.character(x)[[1]])
  if (!nzchar(s) || tolower(s) %in% c("na", "nan", "null", "none")) {
    return(numeric(0))
  }
  if (grepl("^[0-9.eE+-]+$", s)) {
    return(parse_long_task_json_sec(suppressWarnings(as.numeric(s))))
  }
  parsed <- tryCatch(jsonlite::fromJSON(s), error = function(e) NULL)
  if (is.null(parsed)) {
    return(numeric(0))
  }
  dur <- parsed$duration
  if (is.null(dur)) {
    return(numeric(0))
  }
  dur <- suppressWarnings(as.numeric(dur)[[1]])
  if (!is.finite(dur)) {
    return(numeric(0))
  }
  dur / 1000
}

format_long_task_sec <- function(vals) {
  vals <- suppressWarnings(as.numeric(vals))
  vals <- vals[is.finite(vals)]
  if (length(vals) == 0) {
    return("")
  }
  paste(sprintf("%.3f", vals), collapse = ", ")
}

# Prefer longTaskSecs (new); else longTaskDurationSec / longTask (old, one value).
collect_long_task_sec_values <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(numeric(0))
  }
  has_secs <- "longTaskSecs" %in% names(df)
  has_dur <- "longTaskDurationSec" %in% names(df)
  has_task <- "longTask" %in% names(df)
  out <- numeric(0)
  for (i in seq_len(nrow(df))) {
    if (has_secs) {
      parsed <- parse_long_task_secs_cell(df$longTaskSecs[[i]])
      if (length(parsed) > 0) {
        out <- c(out, parsed)
        next
      }
    }
    if (has_dur) {
      d <- suppressWarnings(as.numeric(df$longTaskDurationSec[[i]]))
      if (length(d) >= 1 && is.finite(d[[1]])) {
        out <- c(out, d[[1]])
        next
      }
    }
    if (has_task) {
      d <- parse_long_task_json_sec(df$longTask[[i]])
      if (length(d) > 0) {
        out <- c(out, d)
      }
    }
  }
  out
}

session_long_task_sec <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"participant" %in% names(df)) {
    return(empty_long_task_sec())
  }
  participant <- as.character(df$participant[[1]])
  date <- if ("date" %in% names(df)) {
    dates <- as.character(df$date)
    dates <- dates[!is.na(dates) & dates != ""]
    if (length(dates) > 0) dates[[1]] else NA_character_
  } else {
    NA_character_
  }
  tibble(
    participant = participant,
    date = date,
    longTaskSec = format_long_task_sec(collect_long_task_sec_values(df))
  )
}

empty_session_diagnostics <- function() {
  tibble(
    participant = character(),
    date = character(),
    diagnostics = character()
  )
}

# longTaskSec cell: JSON list of [startSec, durationSec] pairs (Gedion / EasyEyes).
parse_long_task_stall_pairs <- function(cell) {
  if (is.null(cell) || length(cell) == 0 || (length(cell) == 1 && is.na(cell))) {
    return(numeric(0))
  }
  if (is.list(cell) && !is.data.frame(cell) && !is.character(cell)) {
    return(unlist(lapply(cell, parse_long_task_stall_pairs), use.names = FALSE))
  }
  text <- trimws(as.character(cell)[[1]])
  if (!nzchar(text) || !startsWith(text, "[")) {
    return(numeric(0))
  }
  parsed <- tryCatch(jsonlite::fromJSON(text), error = function(e) NULL)
  if (is.null(parsed)) {
    return(numeric(0))
  }
  if (is.matrix(parsed) && ncol(parsed) >= 2) {
    durs <- suppressWarnings(as.numeric(parsed[, 2]))
    return(durs[is.finite(durs)])
  }
  if (is.data.frame(parsed) && ncol(parsed) >= 2) {
    durs <- suppressWarnings(as.numeric(parsed[[2]]))
    return(durs[is.finite(durs)])
  }
  if (!is.list(parsed)) {
    return(numeric(0))
  }
  durs <- vapply(parsed, function(entry) {
    if (is.null(entry)) {
      return(NA_real_)
    }
    if (is.numeric(entry) && length(entry) >= 2) {
      return(suppressWarnings(as.numeric(entry[[2]])))
    }
    if (is.list(entry) && length(entry) >= 2) {
      return(suppressWarnings(as.numeric(entry[[2]])))
    }
    NA_real_
  }, numeric(1))
  durs[is.finite(durs)]
}

row_stall_durations <- function(df, i) {
  if ("longTaskSec" %in% names(df)) {
    durs <- parse_long_task_stall_pairs(df$longTaskSec[[i]])
    if (length(durs) > 0) {
      return(durs)
    }
  }
  if ("longTaskSecs" %in% names(df)) {
    durs <- parse_long_task_secs_cell(df$longTaskSecs[[i]])
    if (length(durs) > 0) {
      return(durs)
    }
  }
  if ("longTaskDurationSec" %in% names(df)) {
    d <- suppressWarnings(as.numeric(df$longTaskDurationSec[[i]]))
    if (length(d) >= 1 && is.finite(d[[1]])) {
      return(d[[1]])
    }
  }
  if ("longTask" %in% names(df)) {
    return(parse_long_task_json_sec(df$longTask[[i]]))
  }
  numeric(0)
}

finite_posix_sec <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"PosixSec" %in% names(df)) {
    return(integer(0))
  }
  which(vapply(seq_len(nrow(df)), function(i) {
    is.finite(suppressWarnings(as.numeric(df$PosixSec[[i]])))
  }, logical(1)))
}

format_session_diagnostics <- function(flicker_hz, busy_pct, graphics_lost) {
  parts <- character()
  if (length(flicker_hz) == 1L && is.finite(flicker_hz)) {
    rounded <- round(flicker_hz, 1)
    hz_txt <- if (abs(rounded - round(rounded)) < 1e-9) {
      sprintf("%.0f Hz", rounded)
    } else {
      sprintf("%.1f Hz", rounded)
    }
    parts <- c(parts, hz_txt)
  }
  if (length(busy_pct) == 1L && is.finite(busy_pct)) {
    rounded <- round(busy_pct, 1)
    busy_txt <- if (abs(rounded - round(rounded)) < 1e-9) {
      sprintf("%.0f%% busy", rounded)
    } else {
      sprintf("%.1f%% busy", rounded)
    }
    parts <- c(parts, busy_txt)
  }
  parts <- c(parts, if (isTRUE(graphics_lost)) "graphics lost" else "no loss")
  paste(parts, collapse = " · ")
}

# One compact Sessions cell: flicker Hz · browser busy % · graphics lost?
# Mirrors Gedion's session_diagnostics.py (session-level summaries from CSV).
session_diagnostics_from_df <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"participant" %in% names(df)) {
    return(empty_session_diagnostics())
  }
  participant <- as.character(df$participant[[1]])
  date <- if ("date" %in% names(df)) {
    dates <- as.character(df$date)
    dates <- dates[!is.na(dates) & dates != ""]
    if (length(dates) > 0) dates[[1]] else NA_character_
  } else {
    NA_character_
  }

  flicker_hz <- NA_real_
  if ("adjustToEquiluminanceFrameRateHz" %in% names(df)) {
    rates <- suppressWarnings(as.numeric(df$adjustToEquiluminanceFrameRateHz))
    rates <- rates[is.finite(rates)]
    if (length(rates) > 0) {
      flicker_hz <- stats::median(rates)
    }
  }

  busy_pct <- NA_real_
  timed_idx <- finite_posix_sec(df)
  if (length(timed_idx) >= 2L) {
    first_t <- suppressWarnings(as.numeric(df$PosixSec[[timed_idx[[1]]]]))
    last_t <- suppressWarnings(as.numeric(df$PosixSec[[timed_idx[[length(timed_idx)]]]]))
    session_sec <- last_t - first_t
    # Exclude the last timed row: a session can end stuck on it.
    stall_sec <- sum(vapply(
      timed_idx[-length(timed_idx)],
      function(i) sum(row_stall_durations(df, i)),
      numeric(1)
    ))
    if (is.finite(session_sec) && session_sec > 0) {
      busy_pct <- 100 * stall_sec / session_sec
    }
  }

  graphics_lost <- FALSE
  if (all(c("canvasContextLostSec", "canvasContextRebuiltSec") %in% names(df))) {
    lost <- suppressWarnings(as.numeric(df$canvasContextLostSec))
    rebuilt <- suppressWarnings(as.numeric(df$canvasContextRebuiltSec))
    graphics_lost <- any(is.finite(lost) & is.finite(rebuilt))
  }

  tibble(
    participant = participant,
    date = date,
    diagnostics = format_session_diagnostics(flicker_hz, busy_pct, graphics_lost)
  )
}

empty_log_font <- function() {
  tibble(
    `Pavlovia session ID` = character(),
    `_logFontBool` = logical()
  )
}

ensure_log_font_joinable <- function(df) {
  if ("Pavlovia session ID" %in% names(df)) {
    return(df)
  }
  empty_log_font()
}

empty_error_warnings <- function() {
  tibble(
    participant = character(),
    date = character(),
    error = character(),
    warning = character()
  )
}

empty_lateness_duration <- function() {
  tibble(
    participant = character(),
    date = character(),
    tardyMs = numeric(),
    excessMs = numeric()
  )
}

sanitize_embedded_json_text <- function(json_txt) {
  json_txt <- trimws(as.character(json_txt))
  if (nchar(json_txt) >= 2 && substr(json_txt, 1, 1) == '"' && substr(json_txt, nchar(json_txt), nchar(json_txt)) == '"') {
    json_txt <- substr(json_txt, 2, nchar(json_txt) - 1)
  }
  json_txt <- gsub('""', '"', json_txt, fixed = TRUE)
  json_txt <- gsub("\\\\n", " ", json_txt)
  json_txt <- gsub("\\\\t", " ", json_txt)
  json_txt <- gsub("\n", " ", json_txt)
  json_txt <- gsub("\t", " ", json_txt)
  json_txt
}

extract_webgl_row_from_df <- function(df) {
  if (!"WebGL_Report" %in% names(df)) {
    return(NULL)
  }
  json_candidates <- unique(df$WebGL_Report[!is.na(df$WebGL_Report)])
  if (length(json_candidates) == 0) {
    return(NULL)
  }
  json_txt <- as.character(json_candidates[1])
  json_txt <- trimws(json_txt)
  if (nchar(json_txt) >= 2 && substr(json_txt, 1, 1) == '"' && substr(json_txt, nchar(json_txt), nchar(json_txt)) == '"') {
    json_txt <- substr(json_txt, 2, nchar(json_txt) - 1)
  }
  if (grepl('""', json_txt, fixed = TRUE)) {
    json_txt <- gsub('""', '"', json_txt, fixed = TRUE)
  }
  t <- tryCatch(jsonlite::fromJSON(json_txt), error = function(e) NULL)
  if (is.null(t)) {
    return(NULL)
  }
  if ("maxTextureSize" %in% names(t)) {
    data.frame(
      participant = df$participant[1],
      date = df$date[1],
      WebGLVersion = t$WebGL_Version,
      maxTextureSize = t$maxTextureSize,
      maxViewportSize = max(unlist(t$maxViewportSize)),
      WebGLUnmaskedRenderer = t$Unmasked_Renderer,
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      participant = df$participant[1],
      date = df$date[1],
      WebGLVersion = ifelse("WebGL_Version" %in% names(t), t$WebGL_Version, ""),
      maxTextureSize = ifelse("Max_Texture_Size" %in% names(t), t$Max_Texture_Size, ""),
      maxViewportSize = ifelse("Max_Viewport_Dims" %in% names(t), max(unlist(t$Max_Viewport_Dims)), ""),
      WebGLUnmaskedRenderer = ifelse("Unmasked_Renderer" %in% names(t), max(unlist(t$Unmasked_Renderer)), ""),
      stringsAsFactors = FALSE
    )
  }
}

finalize_webgl_chunks <- function(webgl_chunks) {
  webGL <- bind_rows_or_empty(webgl_chunks)
  if (is.null(webGL) || nrow(webGL) == 0) {
    return(tibble(
      participant = "",
      WebGLVersion = NA,
      maxTextureSize = NA,
      maxViewportSize = NA,
      WebGLUnmaskedRenderer = NA,
      date = NA
    ))
  }
  tibble(
    participant = webGL$participant,
    date = webGL$date,
    WebGLVersion = webGL$WebGLVersion,
    maxTextureSize = as.numeric(webGL$maxTextureSize),
    maxViewportSize = as.numeric(webGL$maxViewportSize),
    WebGLUnmaskedRenderer = webGL$WebGLUnmaskedRenderer
  )
}

# One walk over data_list collecting every Sessions/Distance input chunk.
collect_summary_table_inputs <- function(data_list) {
  font_chunks <- list()
  params_chunks <- list()
  long_task_chunks <- list()
  diagnostics_chunks <- list()
  camera_attempt_chunks <- list()
  comment_chunks <- list()
  all_files_chunks <- list()
  logfont_chunks <- list()
  session_chunks <- list()
  webgl_chunks <- list()
  distance_geometry_chunks <- list()
  distance_qa_chunks <- list()
  object_name_json_chunks <- list()
  object_suggestion_json_chunks <- list()

  if (length(data_list) == 0) {
    return(list(
      font = font_chunks,
      params = params_chunks,
      longTaskSec = long_task_chunks,
      diagnostics = diagnostics_chunks,
      cameraAttempt = camera_attempt_chunks,
      comments = comment_chunks,
      all_files = all_files_chunks,
      logFont = logfont_chunks,
      sessions = session_chunks,
      webGL = webgl_chunks,
      distance_geometry = distance_geometry_chunks,
      distance_qa = distance_qa_chunks,
      object_name_json = object_name_json_chunks,
      object_suggestion_json = object_suggestion_json_chunks
    ))
  }

  for (i in seq_along(data_list)) {
    df <- data_list[[i]]
    if (is.null(df) || nrow(df) < 1) {
      next
    }

    # --- fontParams ---
    df_bc <- normalize_block_condition_col(df)
    font_t <- df_bc %>%
      mutate(
        block_condition = as.character(ifelse(
          is.na(block_condition) | block_condition == "",
          as.character(staircaseName),
          block_condition
        ))
      ) %>%
      filter(!is.na(fontSizePx) | !is.na(viewingDistanceCm)) %>%
      select(participant, date, block_condition, fontSizePx, viewingDistanceCm, fontRenderMaxPx, fontMaxPx)
    if (nrow(font_t) > 0) {
      font_chunks[[length(font_chunks) + 1]] <- font_t %>%
        group_by(participant, date, block_condition) %>%
        summarize(
          fontSizePx = round(mean(as.numeric(fontSizePx), na.rm = TRUE), 1),
          viewingDistanceCm = round(mean(as.numeric(viewingDistanceCm), na.rm = TRUE), 1),
          fontRenderMaxPx = mean(as.numeric(fontRenderMaxPx), na.rm = TRUE),
          fontMaxPx = mean(as.numeric(fontMaxPx), na.rm = TRUE),
          .groups = "drop"
        )
    }

    # --- params ---
    params_chunks[[length(params_chunks) + 1]] <- df %>%
      filter(!is.na(staircaseName) & staircaseName != "") %>%
      select(
        participant,
        date,
        `heapTotalAfterDrawing (MB)`,
        `heapLimitAfterDrawing (MB)`,
        deviceMemoryGB,
        mustTrackSec
      )

    # --- longTaskSec (Sessions): longTaskSecs (new) or longTask (old) ---
    long_task_chunks[[length(long_task_chunks) + 1]] <- session_long_task_sec(df)

    # --- diagnostics (Sessions): flicker Hz · busy % · graphics lost ---
    diagnostics_chunks[[length(diagnostics_chunks) + 1]] <- session_diagnostics_from_df(df)

    # --- cameraAttempt (latest snapshot only; older CSVs have no column) ---
    camera_attempt <- collect_camera_attempt(df)
    if (!is.null(camera_attempt)) {
      camera_attempt_chunks[[length(camera_attempt_chunks) + 1]] <- camera_attempt
    }

    # --- COMMENT (Sessions) + OBJCT (Distance) ---
    if ("questionAndAnswerNickname" %in% names(df)) {
      qa <- df %>%
        filter(!is.na(questionAndAnswerNickname)) %>%
        distinct(
          participant, date, questionAndAnswerNickname,
          questionAndAnswerResponse, questionAndAnswerQuestion
        )
      comment_rows <- qa %>%
        filter(questionAndAnswerNickname == "COMMENT")
      if (nrow(comment_rows) > 0) {
        comment_chunks[[length(comment_chunks) + 1]] <- comment_rows %>%
          mutate(date = as.character(date)) %>%
          rename(comment = questionAndAnswerResponse)
      }
      objct_rows <- qa %>%
        filter(questionAndAnswerNickname == "OBJCT") %>%
        distinct(participant, questionAndAnswerNickname, questionAndAnswerResponse, questionAndAnswerQuestion)
      if (nrow(objct_rows) > 0) {
        distance_qa_chunks[[length(distance_qa_chunks) + 1]] <- objct_rows
      }
    }

    # --- all_files ---
    all_files_chunks[[length(all_files_chunks) + 1]] <- df %>%
      distinct(
        participant,
        date,
        block,
        block_condition,
        conditionName,
        targetMeasuredLatenessSec,
        targetMeasuredDurationSec,
        targetDurationSec,
        error,
        warning
      ) %>%
      group_by(participant, block_condition) %>%
      mutate(trial = n()) %>%
      ungroup() %>%
      distinct(
        participant,
        date,
        block,
        block_condition,
        conditionName,
        trial,
        targetMeasuredLatenessSec,
        targetMeasuredDurationSec,
        targetDurationSec,
        error,
        warning
      )

    # --- logFont ---
    if ("_logFontBool" %in% names(df)) {
      logfont_chunks[[length(logfont_chunks) + 1]] <- df %>%
        distinct(participant, `_logFontBool`) %>%
        filter(`_logFontBool` == TRUE) %>%
        rename(`Pavlovia session ID` = participant)
    }

    # --- sessions row (ok assigned later once errors are known) ---
    experimentCompleteBool <- isTRUE(df$experimentCompleteBool[[1]])
    # One session row per file (avoid distinct+cbind recycle warning).
    t <- df %>%
      arrange(`Loudspeaker survey`) %>%
      mutate(
        `Loudspeaker survey` = first_nonempty_string(`Loudspeaker survey`),
        `_needsUnmet` = first_nonempty_string(`_needsUnmet`),
        `Microphone survey` = first_nonempty_string(`Microphone survey`),
        QRConnect = first_nonempty_string(QRConnect),
        ComputerInfoFrom51Degrees = first_nonempty_string(ComputerInfoFrom51Degrees)
      ) %>%
      select(
        ProlificParticipantID,
        participant,
        ProlificSessionID,
        date,
        attemptEnd,
        deviceType,
        deviceMemoryGB,
        cores,
        deviceSystemFamily,
        browser,
        resolution,
        screenWidthPx,
        screenWidthCm,
        devicePixelRatio,
        cameraIsTopCenter,
        rows,
        cols,
        kb,
        ComputerInfoFrom51Degrees,
        `_needsUnmet`,
        `Loudspeaker survey`,
        `Microphone survey`,
        QRConnect,
        snapshotsLink
      ) %>%
      slice(1L)
    info <- df %>%
      distinct(
        block,
        block_condition,
        conditionName,
        targetTask,
        targetKind,
        thresholdParameter
      ) %>%
      dplyr::filter(block_condition != "")
    if (nrow(info) > 0) {
      info <- info %>% tail(1)
    } else {
      info <- tibble(
        block = 0,
        block_condition = NA_character_,
        conditionName = NA_character_,
        targetTask = NA_character_,
        targetKind = NA_character_,
        thresholdParameter = NA_character_
      )
    }
    t <- dplyr::bind_cols(t, info)
    t$experimentCompleteBool <- experimentCompleteBool
    session_chunks[[length(session_chunks) + 1]] <- t

    # --- WebGL ---
    webgl_row <- extract_webgl_row_from_df(df)
    if (!is.null(webgl_row)) {
      webgl_chunks[[length(webgl_chunks) + 1]] <- webgl_row
    }

    # --- Distance geometry ---
    has_objectName <- "objectName" %in% names(df)
    geom <- df %>%
      select(participant, pxPerCm,
             rulerLength, rulerUnit,
             calibrateTrackDistance, distanceObjectCm,
             any_of("objectName")) %>%
      distinct() %>%
      filter(!is.na(participant)) %>%
      mutate(
        rulerLength = as.numeric(rulerLength),
        rulerUnit = as.character(rulerUnit),
        calibrateTrackDistance = as.character(calibrateTrackDistance),
        distanceObjectCm = as.numeric(distanceObjectCm)
      )
    if (!has_objectName) {
      geom <- geom %>% mutate(objectName = NA_character_)
    } else {
      geom <- geom %>% mutate(objectName = as.character(objectName))
    }
    distance_geometry_chunks[[length(distance_geometry_chunks) + 1]] <- geom %>%
      select(participant, pxPerCm, rulerLength, rulerUnit, calibrateTrackDistance, distanceObjectCm, objectName)

    participant_id <- first(na.omit(df$participant))
    if (!is.na(participant_id) && participant_id != "") {
      # objectName from distanceCalibrationTJSON.COMMON
      if ("distanceCalibrationTJSON" %in% names(df)) {
        tryCatch({
          raw_json <- df$distanceCalibrationTJSON
          raw_json <- raw_json[!is.na(raw_json) & raw_json != ""]
          if (length(raw_json) > 0) {
            parsed_json <- jsonlite::fromJSON(
              sanitize_embedded_json_text(raw_json[1]),
              simplifyVector = TRUE, simplifyDataFrame = TRUE, flatten = TRUE
            )
            if (!is.null(parsed_json$COMMON) && !is.null(parsed_json$COMMON$objectName)) {
              obj_name <- parsed_json$COMMON$objectName
              if (length(obj_name) > 0 && !is.na(obj_name[1]) && obj_name[1] != "") {
                object_name_json_chunks[[length(object_name_json_chunks) + 1]] <-
                  tibble(participant = participant_id, ObjectFromJSON = obj_name[1])
              }
            }
          }
        }, error = function(e) NULL)
      }

      json_col <- if ("distanceCalibrationJSON" %in% names(df)) {
        "distanceCalibrationJSON"
      } else if ("distanceCalibrationTJSON" %in% names(df)) {
        "distanceCalibrationTJSON"
      } else {
        NULL
      }
      if (!is.null(json_col)) {
        tryCatch({
          raw_json <- df[[json_col]]
          raw_json <- raw_json[!is.na(raw_json) & raw_json != ""]
          if (length(raw_json) > 0) {
            parsed_json <- jsonlite::fromJSON(
              sanitize_embedded_json_text(raw_json[1]),
              simplifyVector = TRUE, simplifyDataFrame = TRUE, flatten = TRUE
            )
            if (!is.null(parsed_json$objectSuggestion)) {
              obj_suggestion <- parsed_json$objectSuggestion
              non_empty_suggestions <- obj_suggestion[!is.na(obj_suggestion) & obj_suggestion != ""]
              object_suggestion_json_chunks[[length(object_suggestion_json_chunks) + 1]] <-
                tibble(
                  participant = participant_id,
                  objectSuggestion = if (length(non_empty_suggestions) > 0) non_empty_suggestions[1] else ""
                )
            }
          }
        }, error = function(e) NULL)
      }
    }
  }

  list(
    font = font_chunks,
    params = params_chunks,
    longTaskSec = long_task_chunks,
    diagnostics = diagnostics_chunks,
    cameraAttempt = camera_attempt_chunks,
    comments = comment_chunks,
    all_files = all_files_chunks,
    logFont = logfont_chunks,
    sessions = session_chunks,
    webGL = webgl_chunks,
    distance_geometry = distance_geometry_chunks,
    distance_qa = distance_qa_chunks,
    object_name_json = object_name_json_chunks,
    object_suggestion_json = object_suggestion_json_chunks
  )
}

empty_distance_cols <- function() {
  tibble(
    participant = character(),
    rulerCm = numeric(),
    pxPerCm = numeric(),
    objectLengthCm = numeric(),
    Object = character(),
    objectSuggestion = character()
  )
}

empty_objects_data <- function() {
  tibble(participant = character(), Object = character())
}

empty_object_suggestion <- function() {
  tibble(participant = character(), objectSuggestion = character())
}

# bind_rows_or_empty() returns a columnless tibble() when chunks are empty —
# that is not NULL, so joins on participant still fail unless we restore schema.
ensure_join_cols <- function(df, required_cols, empty_factory) {
  if (is.null(df) || !is.data.frame(df) || !all(required_cols %in% names(df))) {
    return(empty_factory())
  }
  df
}

assemble_distance_cols_from_chunks <- function(chunks) {
  geometry <- bind_rows_or_empty(chunks$distance_geometry)
  geometry <- ensure_join_cols(geometry, "participant", empty_distance_cols)
  if (nrow(geometry) == 0) {
    return(empty_distance_cols())
  }

  geometry <- geometry %>%
    distinct() %>%
    mutate(
      rulerCm = case_when(
        !is.na(rulerLength) & rulerUnit == "cm" ~ rulerLength,
        !is.na(rulerLength) & rulerUnit == "inches" ~ rulerLength * 2.54,
        .default = NA_real_
      )
    ) %>%
    group_by(participant) %>%
    summarize(
      rulerCm = first(rulerCm[!is.na(rulerCm)]),
      calibrateTrackDistance = first(calibrateTrackDistance[!is.na(calibrateTrackDistance)]),
      distanceObjectCm = first(distanceObjectCm[!is.na(distanceObjectCm)]),
      pxPerCm = first(pxPerCm[!is.na(pxPerCm)]),
      objectName = first(objectName[!is.na(objectName) & objectName != ""]),
      .groups = "drop"
    )

  participant_qa <- bind_rows_or_empty(chunks$distance_qa)
  if (is.null(participant_qa) || nrow(participant_qa) == 0 ||
      !all(c("participant", "questionAndAnswerNickname", "questionAndAnswerResponse") %in% names(participant_qa))) {
    objects_data <- empty_objects_data()
  } else {
    objects_data <- participant_qa %>%
      filter(questionAndAnswerNickname == "OBJCT") %>%
      distinct(participant, questionAndAnswerResponse) %>%
      rename(Object = questionAndAnswerResponse)
    objects_data <- ensure_join_cols(objects_data, c("participant", "Object"), empty_objects_data)
  }

  object_name_from_json <- bind_rows_or_empty(chunks$object_name_json)
  if (!is.null(object_name_from_json) &&
      nrow(object_name_from_json) > 0 &&
      all(c("participant", "ObjectFromJSON") %in% names(object_name_from_json))) {
    objects_data <- objects_data %>%
      full_join(object_name_from_json, by = "participant") %>%
      mutate(Object = ifelse(is.na(Object) | Object == "", ObjectFromJSON, Object)) %>%
      select(participant, Object)
  }

  object_suggestion_from_json <- ensure_join_cols(
    bind_rows_or_empty(chunks$object_suggestion_json),
    c("participant", "objectSuggestion"),
    empty_object_suggestion
  )

  geometry %>%
    left_join(objects_data, by = "participant") %>%
    left_join(object_suggestion_from_json, by = "participant") %>%
    mutate(
      objectLengthCm = ifelse(
        !is.na(distanceObjectCm) & is.finite(distanceObjectCm),
        round(distanceObjectCm, 1),
        NA_real_
      ),
      rulerCm = case_when(
        !is.na(rulerCm) ~ round(as.numeric(rulerCm), 0),
        .default = NA_real_
      ),
      pxPerCm = ifelse(!is.na(pxPerCm), round(as.numeric(pxPerCm), 1), NA_real_),
      Object = ifelse(
        is.na(Object) | Object == "",
        ifelse(!is.na(objectName) & objectName != "", objectName, NA_character_),
        Object
      )
    ) %>%
    select(participant, rulerCm, pxPerCm, objectLengthCm, Object, objectSuggestion)
}

generate_summary_table <- function(data_list, stairs, pretest, prolific) {
  chunks <- collect_summary_table_inputs(data_list)

  fontParams <- bind_rows_or_empty(chunks$font) %>%
    ensure_font_params_joinable()

  params <- bind_rows_or_empty(chunks$params) %>%
    ensure_params_schema()

  if (exists("stairs_one_row_per_trial", mode = "function")) {
    stairs <- stairs_one_row_per_trial(stairs)
  }
  NQuestTrials <- stairs %>%
    arrange(participant, date, staircaseName) %>%
    group_by(participant, date, staircaseName) %>%
    summarize(
      goodTrials = sum(trialGivenToQuest, na.rm = T),
      badTrials = sum(!trialGivenToQuest, na.rm = T),
      .groups = "drop"
    ) %>%
    group_by(participant, date) %>%
    summarize(
      goodTrials = format(round(mean(goodTrials), 2), nsmall = 2),
      badTrials = format(round(mean(badTrials), 2), nsmall = 2),
      .groups = "drop"
    ) %>%
    mutate(date = as.character(date))

  params <- params %>%
    mutate(
      mustTrackSec = suppressWarnings(as.numeric(mustTrackSec)),
      `heapLimitAfterDrawing (MB)` = suppressWarnings(as.numeric(`heapLimitAfterDrawing (MB)`)),
      `heapTotalAfterDrawing (MB)` = suppressWarnings(as.numeric(`heapTotalAfterDrawing (MB)`))
    ) %>%
    group_by(participant,
             deviceMemoryGB,
             date) %>%
    summarize(
      mustTrackSec = format(round(mean(mustTrackSec, na.rm = TRUE), 2), nsmall = 2),
      `heapLimitAfterDrawing (MB)` = format(round(
        mean(`heapLimitAfterDrawing (MB)`, na.rm = TRUE), 2
      ), nsmall = 2),
      heapTotalAvgMB = format(round(
        mean(`heapTotalAfterDrawing (MB)`, na.rm = TRUE), 2
      ), nsmall = 2),
      .groups = "drop"
    ) %>%
    mutate(date = as.character(date)) %>%
    left_join(NQuestTrials, by = c("participant", "date"), relationship = "many-to-many") %>%
    rename("Pavlovia session ID" = "participant")

  longTaskSec <- bind_rows_or_empty(chunks$longTaskSec)
  if (is.null(longTaskSec) || nrow(longTaskSec) == 0 ||
        !all(c("participant", "date", "longTaskSec") %in% names(longTaskSec))) {
    longTaskSec <- empty_long_task_sec()
  }
  longTaskSec <- longTaskSec %>%
    mutate(
      participant = as.character(participant),
      date = as.character(date),
      longTaskSec = as.character(longTaskSec)
    ) %>%
    group_by(participant, date) %>%
    summarize(
      longTaskSec = {
        parts <- longTaskSec[!is.na(longTaskSec) & longTaskSec != ""]
        if (length(parts) == 0) "" else paste(parts, collapse = ", ")
      },
      .groups = "drop"
    ) %>%
    rename("Pavlovia session ID" = "participant")

  diagnostics <- bind_rows_or_empty(chunks$diagnostics)
  if (is.null(diagnostics) || nrow(diagnostics) == 0 ||
        !all(c("participant", "date", "diagnostics") %in% names(diagnostics))) {
    diagnostics <- empty_session_diagnostics()
  }
  diagnostics <- diagnostics %>%
    mutate(
      participant = as.character(participant),
      date = as.character(date),
      diagnostics = as.character(diagnostics)
    ) %>%
    group_by(participant, date) %>%
    summarize(
      diagnostics = {
        parts <- diagnostics[!is.na(diagnostics) & diagnostics != ""]
        if (length(parts) == 0) "" else parts[[1]]
      },
      .groups = "drop"
    ) %>%
    rename("Pavlovia session ID" = "participant")

  cameraAttempt <- summarize_camera_attempts(chunks$cameraAttempt) %>%
    rename("Pavlovia session ID" = "participant")

  webGL <- finalize_webgl_chunks(chunks$webGL) %>%
    rename("Pavlovia session ID" = "participant")

  comments_data <- bind_rows_or_empty(chunks$comments) %>%
    ensure_comments_joinable()

  all_files <- bind_rows_or_empty(chunks$all_files) %>%
    ensure_all_files_schema()

  logFont <- bind_rows_or_empty(chunks$logFont) %>%
    ensure_log_font_joinable()

  trial <- all_files %>%
    select(participant, date, block_condition, trial) %>%
    filter(block_condition != "") %>%
    mutate(block_condition = as.character(block_condition))

  if (!all(c("participant", "date", "block_condition") %in% names(trial))) {
    trial <- tibble(
      participant = character(),
      date = character(),
      block_condition = character(),
      trial = integer()
    )
  }

  lateness_duration <- get_lateness_and_duration(all_files)

  error <- all_files %>%
    dplyr::filter(error != "" & error != "Incomplete") %>%
    group_by(participant, date) %>%
    summarize(error = paste(error, collapse = "<br>"),
              .groups = "drop")
  if (!all(c("participant", "date") %in% names(error))) {
    error <- empty_error_warnings() %>% select(participant, date, error)
  }

  warnings <- all_files %>%
    dplyr::filter(warning != "") %>%
    group_by(participant, date) %>%
    summarize(warning = paste(warning, collapse = "<br>"),
              .groups = "drop")
  if (!all(c("participant", "date") %in% names(warnings))) {
    warnings <- empty_error_warnings() %>% select(participant, date, warning)
  }

  sessions <- bind_rows_or_empty(chunks$sessions)
  if (!is.null(sessions) && nrow(sessions) > 0) {
    error_participants <- if (nrow(error) > 0) unique(error$participant) else character()
    sessions <- sessions %>%
      mutate(
        ok = dplyr::case_when(
          experimentCompleteBool ~ emoji("white_check_mark"),
          participant %in% error_participants ~ emoji("x"),
          !experimentCompleteBool ~ emoji("construction"),
          TRUE ~ emoji("white_check_mark")
        )
      ) %>%
      select(-experimentCompleteBool)
  }

  summary_df <- sessions %>%
    distinct() %>%
    left_join(error, by = c("participant", "date")) %>%
    left_join(warnings, by = c("participant", "date")) %>%
    mutate(ok = factor(ok, levels = c(
      emoji("x"),
      emoji("construction"),
      emoji("white_check_mark")
    ))) %>%
    left_join(lateness_duration, by = c("participant", "date")) %>%
    left_join(trial, by = c("participant", "date", "block_condition")) %>%
    left_join(fontParams, by = c("participant", "date", "block_condition")) %>%
    left_join(comments_data, by = c("participant", "date")) %>%
    rename(
      "Prolific participant ID" = "ProlificParticipantID",
      "Pavlovia session ID" = "participant",
      "target kind" = "targetKind",
      "target task" = "targetTask",
      "threshold parameter" = "thresholdParameter",
      "condition name" = "conditionName",
      "device type" = "deviceType",
      "block condition" = "block_condition",
      "system" = "deviceSystemFamily",
      "KB" = "kb",
      "unmetNeeds" = "_needsUnmet",
      "computer51Deg" = "ComputerInfoFrom51Degrees",
      "Loudspeaker" = "Loudspeaker survey",
      "Microphone" = "Microphone survey"
    ) %>%
    distinct(
      `Prolific participant ID`,
      `Pavlovia session ID`,
      ProlificSessionID,
      `device type`,
      deviceMemoryGB,
      system,
      browser,
      resolution,
      screenWidthPx,
      screenWidthCm,
      devicePixelRatio,
      cameraIsTopCenter,
      QRConnect,
      date,
      attemptEnd,
      ok,
      unmetNeeds,
      error,
      warning,
      computer51Deg,
      cores,
      tardyMs,
      excessMs,
      KB,
      rows,
      cols,
      block,
      `block condition`,
      trial,
      `condition name`,
      `target task`,
      `threshold parameter`,
      `target kind`,
      fontRenderMaxPx,
      fontSizePx,
      viewingDistanceCm,
      fontMaxPx,
      Loudspeaker,
      Microphone,
      comment,
      snapshotsLink
    )
  # (No cameraAttempt here: this distinct() runs before the left_join below
  # creates that column, so listing it crashed every upload with
  # "Must use existing variables". combineProlific's distinct dedupes it.)

  #### order block_condition by splitting and order block and condition order ####
  block_condition_parts <- stringr::str_split_fixed(summary_df$`block condition`, "_", 2)
  summary_df <- summary_df %>%
    mutate(
      block_new = suppressWarnings(as.numeric(block_condition_parts[, 1])),
      condition = suppressWarnings(as.numeric(block_condition_parts[, 2]))
    ) %>%
    group_by(`Pavlovia session ID`, `block condition`, block) %>%
    mutate(block = max(block, block_new, na.rm = T)) %>%
    ungroup()
  block_condition_order <- summary_df %>%
    distinct(block, condition) %>%
    arrange(block, condition) %>%
    mutate(order = row_number())
  summary_df <- summary_df %>%
    left_join(block_condition_order, by = c("block", "condition")) %>%
    select(-`block condition`) %>%
    mutate(`threshold parameter` = as.character(`threshold parameter`)) %>%
    left_join(logFont, by = c("Pavlovia session ID")) %>%
    left_join(webGL, by = c("Pavlovia session ID", "date"), relationship = "many-to-many") %>%
    mutate(deviceMemoryGB_preserved = deviceMemoryGB) %>%
    left_join(params, by = c("Pavlovia session ID", "date")) %>%
    left_join(longTaskSec, by = c("Pavlovia session ID", "date")) %>%
    left_join(diagnostics, by = c("Pavlovia session ID", "date")) %>%
    left_join(cameraAttempt, by = c("Pavlovia session ID", "date")) %>%
    mutate(
      deviceMemoryGB = deviceMemoryGB_preserved,
      longTaskSec = ifelse(is.na(longTaskSec), "", longTaskSec),
      diagnostics = ifelse(is.na(diagnostics), "", diagnostics),
      cameraAttempt = ifelse(is.na(cameraAttempt), "", cameraAttempt)
    ) %>%
    select(-deviceMemoryGB_preserved) %>%
    rename("GB" = "deviceMemoryGB") %>%
    mutate(across(
      c(date, attemptEnd),
      ~ suppressWarnings(parse_pavlovia_date(.x))
    )) %>%
    mutate(across(
      c(date, attemptEnd),
      ~ format(.x, "%b %d, %Y, %H:%M:%S")
    )) %>%
    rename("Attempt end" = "attemptEnd")

  summary_df <- summary_df %>%
    mutate(snapshotsLink = ifelse(
      !is.na(snapshotsLink) & snapshotsLink != "",
      paste0('<a href="', snapshotsLink, '" target="_blank">snapshots</a>'),
      ""
    ))

  if (!"longTaskSec" %in% names(summary_df)) {
    summary_df$longTaskSec <- ""
  }
  if (!"diagnostics" %in% names(summary_df)) {
    summary_df$diagnostics <- ""
  }
  if (!"cameraAttempt" %in% names(summary_df)) {
    summary_df$cameraAttempt <- ""
  }

  final_summary_table <- combineProlific(prolific, summary_df, pretest)
  distance_cols <- assemble_distance_cols_from_chunks(chunks)
  final_summary_table <- enrich_summary_with_distance_fields(
    final_summary_table,
    distance_cols = distance_cols
  )

  if ("Prolific participant ID" %in% names(final_summary_table)) {
    final_summary_table <- final_summary_table %>%
      dplyr::arrange(`Prolific participant ID`, date, `Pavlovia session ID`)
  }

  return(final_summary_table)
}


empty_summary_datatable <- function() {
  datatable(
    data.frame(),
    options = list(dom = "t", searching = FALSE, paging = FALSE, info = FALSE)
  )
}

# One key per Prolific submission, with a safe per-attempt fallback. The
# participant+submission pair, never participant alone, joins retries/tabs.
submission_attempt_key <- function(df) {
  n <- nrow(df)
  participant <- if ("Prolific participant ID" %in% names(df)) {
    trimws(as.character(df$`Prolific participant ID`))
  } else {
    rep("", n)
  }
  submission <- if ("Prolific session ID" %in% names(df)) {
    trimws(as.character(df$`Prolific session ID`))
  } else {
    rep("", n)
  }
  attempt <- if ("Pavlovia session ID" %in% names(df)) {
    as.character(df$`Pavlovia session ID`)
  } else {
    rep("", n)
  }
  missing_attempt <- is.na(attempt) | attempt == ""
  attempt[missing_attempt] <- paste0("row-", which(missing_attempt))
  linked <- !is.na(participant) & participant != "" &
    !is.na(submission) & submission != ""
  ifelse(
    linked,
    paste("prolific", participant, submission, sep = ":"),
    paste("pavlovia", attempt, sep = ":")
  )
}

# Select one primary Pavlovia attempt per Prolific submission. Completion
# always wins; otherwise the attempt with the latest END is primary. Keep all
# condition rows of that attempt. Unknown IDs stay untouched rather than
# collapsing unrelated people/files into one group.
primary_sessions_per_submission <- function(df) {
  required <- c("Prolific participant ID", "date", "Pavlovia session ID")
  if (!all(required %in% names(df))) {
    return(df)
  }
  work <- df
  if (!"Prolific session ID" %in% names(work)) {
    work$`Prolific session ID` <- NA_character_
  }
  work <- work %>%
    mutate(
      .participant_id = trimws(as.character(`Prolific participant ID`)),
      .unknown_id = is.na(.participant_id) | .participant_id == "",
      .submission_key = submission_attempt_key(work),
      .date_order = suppressWarnings(lubridate::parse_date_time(
        date, orders = c("b d Y HMS", "ymdHMS", "ymd"), quiet = TRUE
      )),
      .end_order = if ("Attempt end" %in% names(work)) {
        suppressWarnings(lubridate::parse_date_time(
          `Attempt end`, orders = c("b d Y HMS", "ymdHMS", "ymd"), quiet = TRUE
        ))
      } else {
        .date_order
      },
      .event_order = dplyr::coalesce(.end_order, .date_order),
      .complete = if ("ok" %in% names(work)) as.character(ok) %in% "✅" else FALSE
    )

  unknown <- work %>% filter(.unknown_id)
  primary <- work %>%
    filter(!.unknown_id) %>%
    arrange(
      .submission_key, .complete, !is.na(.event_order), .event_order,
      `Pavlovia session ID`
    ) %>%
    group_by(.submission_key) %>%
    # %in% is deliberate: unlike ==, it retains NA attempt IDs. The filter
    # is grouped, so IDs reused by another submission cannot leak across.
    filter(`Pavlovia session ID` %in% dplyr::last(`Pavlovia session ID`)) %>%
    ungroup()

  bind_rows(unknown, primary) %>%
    dplyr::select(any_of(names(df))) %>%
    arrange(`Prolific participant ID`, date, `Pavlovia session ID`)
}

attempt_display_key <- function(df) {
  paste(
    submission_attempt_key(df),
    as.character(df$`Pavlovia session ID`),
    sep = ":"
  )
}

# Ungrouped-only display projection. Preserve the historical Analyzer label
# on non-primary attempts without changing the full summary used by plots or
# downloads. The primary attempt always retains its real Prolific fields.
label_non_primary_attempts <- function(df) {
  required <- c("Prolific status", "Completion code", "Prolific session ID")
  if (!all(required %in% names(df))) return(df)
  primary <- primary_sessions_per_submission(df)
  primary_keys <- unique(attempt_display_key(primary))
  is_primary <- attempt_display_key(df) %in% primary_keys
  status <- as.character(df$`Prolific status`)
  has_prolific_status <- !is.na(status) & trimws(status) != ""
  has_session <- !is.na(df$`Prolific session ID`) &
    as.character(df$`Prolific session ID`) != ""
  has_attempt <- !is.na(df$`Pavlovia session ID`) &
    as.character(df$`Pavlovia session ID`) != ""
  tried_again <- !is_primary & has_prolific_status & has_session & has_attempt
  df %>%
    mutate(
      `Prolific status` = ifelse(
        tried_again, "Tried again", `Prolific status`
      ),
      `Completion code` = ifelse(
        tried_again, "Tried again", `Completion code`
      )
    )
}

# Headerless TR elements for Finder-like child rows. DataTables inserts TR
# nodes directly into the parent table, so every value uses the original
# Sessions column and width. Only non-primary attempts are hidden.
attempt_children_html <- function(primary, all_attempts) {
  if (is.null(primary) || nrow(primary) == 0) return(character(0))
  required <- c(
    "Prolific participant ID", "Prolific session ID", "Pavlovia session ID",
    "Prolific status", "Completion code"
  )
  if (is.null(all_attempts) || !all(required %in% names(all_attempts))) {
    return(rep("", nrow(primary)))
  }
  # Match the visible parent columns, omitting helpers hidden by
  # render_summary_datatable(). The hidden resolution_width and Attempt
  # children columns are added later and therefore are not in primary here.
  child_cols <- setdiff(names(primary), summary_hidden_columns)
  labeled <- label_non_primary_attempts(all_attempts)
  child_cols <- child_cols[child_cols %in% names(labeled)]
  group_keys <- submission_attempt_key(labeled)
  attempt_keys <- attempt_display_key(labeled)
  primary_group_keys <- submission_attempt_key(primary)
  primary_attempt_keys <- attempt_display_key(primary)

  # Match the plain-text part of the parent JS renderers. Child rows are not
  # DataTables rows, so columnDefs cannot do this projection for us.
  plain_text <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    x <- gsub("<br\\s*/?>", "\n", x, ignore.case = TRUE, perl = TRUE)
    x <- gsub("<[^>]+>", " ", x, perl = TRUE)
    trimws(gsub("\\s+", " ", x, perl = TRUE))
  }
  preview_text <- function(x) {
    x <- plain_text(x)
    long <- nchar(x, type = "chars") > 30L
    x[long] <- paste0(substr(x[long], 1L, 30L), "...")
    x
  }
  scalar_text <- function(x, default = "") {
    if (is.null(x) || length(x) == 0L) return(default)
    value <- as.character(x[[1]])
    if (is.na(value) || !nzchar(value)) default else value
  }
  # Keep in sync with cameraAttemptOutcomeText() in www/summaryTable.js.
  camera_text <- function(x) {
    raw <- scalar_text(x)
    parsed <- tryCatch(
      jsonlite::fromJSON(raw, simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (!is.list(parsed) || is.null(names(parsed))) return(preview_text(raw))
    outcome <- if (is.list(parsed$outcome)) parsed$outcome else list()
    reason <- scalar_text(outcome$reason)
    if (nzchar(reason)) return(reason)
    type <- scalar_text(outcome$type)
    if (identical(type, "selected")) {
      camera <- if (is.list(parsed$selectedCamera)) {
        scalar_text(parsed$selectedCamera$name, "camera")
      } else {
        "camera"
      }
      return(paste("selected:", camera))
    }
    if (nzchar(type)) return(type)
    paste("pending:", scalar_text(parsed$phase, "unknown"))
  }
  # Keep in sync with formatLongTaskSecCellDisplay().
  long_task_text <- function(x) {
    values <- trimws(strsplit(plain_text(x), ",", fixed = TRUE)[[1]])
    values <- values[nzchar(values)]
    if (length(values) == 0L) return("")
    preview <- paste(head(values, 3L), collapse = ", ")
    if (length(values) > 3L) {
      preview <- paste0(preview, ", … (", length(values), ")")
    }
    preview
  }
  snapshot_html <- function(x) {
    raw <- scalar_text(x)
    if (!nzchar(raw)) return("")
    pattern <- '^<a href="([^"]*)" target="_blank">snapshots</a>$'
    if (!grepl(pattern, raw)) return("snapshots")
    url <- sub(pattern, "\\1", raw)
    # Do not turn arbitrary uploaded HTML or javascript: URLs into markup.
    if (!grepl("^https?://", url, ignore.case = TRUE)) return("snapshots")
    as.character(htmltools::tags$a(
      href = url, target = "_blank", rel = "noopener noreferrer", "snapshots"
    ))
  }

  display <- labeled
  detail_cols <- intersect(c(
    "unmetNeeds", "error", "warning", "Computer 51 deg",
    "Loudspeaker", "Microphone", "comment"
  ), child_cols)
  for (col in detail_cols) display[[col]] <- preview_text(display[[col]])
  if ("cameraAttempt" %in% child_cols) {
    display$cameraAttempt <- vapply(
      display$cameraAttempt, camera_text, character(1)
    )
  }
  if ("longTaskSec" %in% child_cols) {
    display$longTaskSec <- vapply(
      display$longTaskSec, long_task_text, character(1)
    )
  }

  escape_html <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    htmltools::htmlEscape(x)
  }
  vapply(seq_len(nrow(primary)), function(i) {
    rows <- which(
      group_keys == primary_group_keys[[i]] &
        attempt_keys != primary_attempt_keys[[i]]
    )
    if (length(rows) == 0) return("")
    body <- vapply(rows, function(j) {
      cells <- vapply(child_cols, function(col) {
        value <- display[[col]][[j]]
        content <- if (identical(col, "snapshotsLink")) {
          snapshot_html(value) # sanitized HTML, not escaped a second time
        } else {
          escape_html(value)
        }
        paste0("<td>", content, "</td>")
      }, character(1))
      paste0(
        '<tr class="attempt-child-row">',
        paste0(cells, collapse = ""),
        "</tr>"
      )
    }, character(1))
    paste0(body, collapse = "")
  }, character(1))
}

# Backward-compatible latest-per-participant helper for old direct callers.
# Current Sessions data uses primary_sessions_per_submission() directly.
latest_sessions_per_participant <- function(df) {
  if ("Prolific session ID" %in% names(df)) {
    return(primary_sessions_per_submission(df))
  }
  legacy <- df %>%
    mutate(`Prolific session ID` = "__legacy_per_participant__")
  primary_sessions_per_submission(legacy) %>%
    select(-`Prolific session ID`)
}

render_summary_datatable <- function(dt, prolific_id, all_attempts = NULL) {
  if ("Prolific participant ID" %in% names(dt)) {
    dt <- dt %>%
      dplyr::arrange(`Prolific participant ID`, date, `Pavlovia session ID`)
  }
  if (!is.null(all_attempts)) {
    dt$`Attempt children` <- attempt_children_html(dt, all_attempts)
  }

  dt$resolution_width <- as.integer(sub("^\\s*([0-9]+).*", "\\1", dt$resolution))
  
  # compute one‐based indices for DataTables
  res_col   <- which(names(dt) == "resolution")
  width_col <- which(names(dt) == "resolution_width")
  # Kept for Plots device histograms; not shown in Sessions table.
  hide_hist_cols <- which(names(dt) %in% summary_hidden_columns)
  # DT with default rownames: JS col 0 = rownames, data col j -> JS index j
  prolific_col <- which(names(dt) == "Prolific participant ID")
  unmet_col <- which(names(dt) == "unmetNeeds")
  long_task_col <- which(names(dt) == "longTaskSec")
  camera_attempt_col <- which(names(dt) == "cameraAttempt")
  pavlovia_col <- which(names(dt) == "Pavlovia session ID")
  attempt_children_col <- which(names(dt) == "Attempt children")
  pavlovia_render <- if (length(attempt_children_col) == 1) {
    JS(
      "function(data, type, row, meta) {",
      paste0(
        "  if (window.renderAttemptPrimaryCell) ",
        "return window.renderAttemptPrimaryCell(data, type, row, ",
        attempt_children_col, ");"
      ),
      "  return type === 'display' && data && data.length > 6 ?",
      "    '<span title=\"' + data + '\">' + data.substr(0, 6) + '...</span>' : data;",
      "}"
    )
  } else {
    JS(
      "function(data, type, row, meta) {",
      "  return type === 'display' && data && data.length > 6 ?",
      "    '<span title=\"' + data + '\">' + data.substr(0, 6) + '...</span>' : data;",
      "}"
    )
  }
  
  column_defs <- list(
        list(visible = FALSE, targets = c(0, width_col, hide_hist_cols, attempt_children_col)),
        list(
          targets   = res_col,
          orderData = width_col
        ),
        list(
          targets = c(18),
          width = '100px',
          className = 'errorC-control',
          render = JS(
            "function(data, type, row, meta) {",
            "  if (type !== 'display') return data;",
            "  if (window.formatErrorCellDisplay) return window.formatErrorCellDisplay(data);",
            "  return data && data.length > 30 ? data.substr(0, 30) + '...' : data;",
            "}"
          )
        ),
        list(
          targets = c(19),
          width = '100px',
          className = 'warnC-control',
          render = JS(
            "function(data, type, row, meta) {",
            "  if (type !== 'display') return data;",
            "  if (window.formatWarningCellDisplay) return window.formatWarningCellDisplay(data);",
            "  return data && data.length > 30 ? data.substr(0, 30) + '...' : data;",
            "}"
          )
        )
  )

  if (length(unmet_col) == 1) {
    column_defs <- c(
      column_defs,
      list(list(
        targets = unmet_col,
        width = '100px',
        className = 'unmetNeeds-control',
        render = JS(
          "function(data, type, row, meta) {",
          "  if (type !== 'display') return data;",
          "  if (window.formatUnmetNeedsCellDisplay) return window.formatUnmetNeedsCellDisplay(data);",
          "  return data && data.length > 30 ? data.substr(0, 30) + '...' : data;",
          "}"
        )
      ))
    )
  }

  if (length(long_task_col) == 1) {
    column_defs <- c(
      column_defs,
      list(list(
        targets = long_task_col,
        width = '100px',
        className = 'longTaskSec-control',
        render = JS(
          "function(data, type, row, meta) {",
          "  if (type !== 'display') return data;",
          "  if (window.formatLongTaskSecCellDisplay) return window.formatLongTaskSecCellDisplay(data);",
          "  return data && data.length > 30 ? data.substr(0, 30) + '...' : data;",
          "}"
        )
      ))
    )
  }

  if (length(camera_attempt_col) == 1) {
    column_defs <- c(
      column_defs,
      list(list(
        targets = camera_attempt_col,
        width = '100px',
        className = 'cameraAttempt-control',
        render = JS(
          "function(data, type, row, meta) {",
          "  if (type !== 'display') return data;",
          "  if (window.formatCameraAttemptCellDisplay) return window.formatCameraAttemptCellDisplay(data);",
          "  return data && data.length > 30 ? data.substr(0, 30) + '...' : data;",
          "}"
        )
      ))
    )
  }

  column_defs <- c(
    column_defs,
    list(
        list(
          targets = c(34),
          width = '50px',
          className = 'computer51Deg',
          render = JS(
            "function(data, type, row, meta) {",
            "  return type === 'display' && data && data.length > 30 ?",
            "    data.substr(0, 30) + '...' : data;",
            "}"
          )
        ),
        list(
          targets = c(35),
          width = '50px',
          className = 'loudspeakerSurvey',
          render = JS(
            "function(data, type, row, meta) {",
            "  return type === 'display' && data && data.length > 30 ?",
            "    data.substr(0, 30) + '...' : data;",
            "}"
          )
        ),
        list(
          targets = c(36),
          width = '50px',
          className = 'microphoneSurvey',
          render = JS(
            "function(data, type, row, meta) {",
            "  return type === 'display' && data && data.length > 30 ?",
            "    data.substr(0, 30) + '...' : data;",
            "}"
          )
        ),
        list(
          targets = c(40),
          width = '50px',
          className = 'comment',
          render = JS(
            "function(data, type, row, meta) {",
            "  return type === 'display' && data && data.length > 30 ?",
            "    data.substr(0, 30) + '...' : data;",
            "}"
          )
        ),
        list(
          targets = c(2),
          render = JS(
            "function(data, type, row, meta) {",
            "  return type === 'display' && data && data.length > 6 ?",
            "    '<span title=\"' + data + '\">' + data.substr(0, 6) + '...</span>' : data;",
            "}"
          ),
          className = 'information-control1'
        ),
        list(
          targets = c(3),
          render = JS(
            "function(data, type, row, meta) {",
            "  return type === 'display' && data && data.length > 6 ?",
            "    '<span title=\"' + data + '\">' + data.substr(0, 6) + '...</span>' : data;",
            "}"
          ),
          className = 'information-control2'
        ),
        list(
          targets = pavlovia_col,
          render = pavlovia_render,
          className = 'information-control3'
        ),
        list(
          width = '50px',
          targets = c(8),
          className = 'dt-center'
        ),
        list(
          width = '20px',
          padding = '0px',
          # Update the range so it only covers valid column indices (9:15, 18:29, and 34:43)
          targets = c(9:15, 18:29, 34:43),
          className = 'dt-center'
        )
    )
  )

  datatable(
    dt,
    class = list(stripe = FALSE, 'compact'),
    selection = 'none',
    extensions = 'FixedHeader',
    filter = "top",
    escape = FALSE,
    options = list(
      autoWidth = TRUE,
      paging = FALSE,
      scrollX = TRUE,
      fixedHeader = TRUE,
      order = if (length(prolific_col) == 1) list(list(prolific_col, "asc")) else list(),
      dom = 'lrtip',
      language = list(info = 'Showing _TOTAL_ entries',
                      infoFiltered =  "(filtered from _MAX_ entries)"),
      columnDefs = column_defs
    ),
    callback = JS(data_table_call_back)
  ) %>%
    formatStyle(names(dt), color = 'black', lineHeight = "15px") %>%
    # Same Prolific participant ID → same row color across all columns
    # (including multiple Pavlovia retries of one Prolific submission).
    formatStyle(
      names(dt),
      "Prolific participant ID",
      backgroundColor = styleEqual(prolific_id, random_rgb(length(prolific_id)))
    )
}
