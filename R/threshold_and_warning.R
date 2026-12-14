library(foreach)
library(dplyr)
library(stringr)

englishChild <- readxl::read_xlsx(file.path("resources", "Basic_Exclude.xlsx")) %>%
  mutate(participant = tolower(ID))

bind_threshold_chunks <- function(chunks, empty = tibble()) {
  chunks <- Filter(function(x) !is.null(x) && is.data.frame(x), chunks)
  if (length(chunks) == 0) {
    return(empty)
  }
  # Keep 0-row frames so bind_rows preserves column schema (foreach rbind did).
  # Harmonize types: dplyr::bind_rows is strict (e.g. character vs double QA).
  dplyr::bind_rows(harmonize_chunks_for_bind_rows(chunks))
}

empty_reading_thresholds <- function() {
  tibble(
    experiment = character(),
    date = character(),
    block_condition = character(),
    participant = character(),
    conditionName = character(),
    font = character(),
    readingPages = numeric(),
    readingPageWords = numeric(),
    readingPageDurationOnsetToOffsetSec = numeric(),
    targetKind = character(),
    thresholdParameter = character(),
    readingNumberOfQuestions = numeric(),
    trial = integer(),
    wordPerMin = numeric(),
    log_WPM = numeric(),
    session_index = integer()
  )
}

empty_age <- function() {
  tibble(participant = character(), age = numeric())
}

empty_eccentricity <- function() {
  tibble(
    participant = character(),
    conditionName = character(),
    targetEccentricityXDeg = numeric(),
    targetEccentricityYDeg = numeric(),
    session_index = integer()
  )
}

empty_target_duration <- function() {
  tibble(
    participant = character(),
    conditionName = character(),
    targetDurationSec = numeric(),
    session_index = integer()
  )
}

empty_viewing_distance <- function() {
  tibble(
    conditionName = character(),
    participant = character(),
    viewingDistanceDesiredCm = numeric(),
    session_index = integer()
  )
}

empty_fluency <- function() {
  tibble(
    block = numeric(),
    participant = character(),
    conditionName = character(),
    questionAndAnswerResponse = character(),
    `trials.thisN` = numeric(),
    questionAndAnswerNickname = character(),
    questionAndAnswerQuestion = character(),
    targetKind = character(),
    questionAndAnswerCorrectAnswer = character()
  )
}

empty_qa <- function() {
  tibble(
    experiment = character(),
    participant = character(),
    block = numeric(),
    block_condition = character(),
    conditionName = character(),
    blockShuffleGroups2 = character(),
    questionAndAnswerQuestion = character(),
    questionAndAnswerNickname = character(),
    questionAndAnswerResponse = character(),
    questionAndAnswerCorrectAnswer = character(),
    correct = logical()
  )
}

# RSVP staircase rows are one per tested word; trial counts need one per trial.
stairs_one_row_per_trial <- function(stairs) {
  keys <- intersect(c("session_index", "questTrialIndex"), names(stairs))
  if (!is.data.frame(stairs) || length(keys) < 2) return(stairs)
  stairs %>% distinct(across(all_of(keys)), .keep_all = TRUE)
}

# dplyr::filter(participant %in% ...) errors on 0-column tibbles (no `participant`).
filter_out_short_ruler <- function(df, short_ruler_ids) {
  if (!is.data.frame(df) || !"participant" %in% names(df)) {
    return(df)
  }
  df %>% filter(!participant %in% short_ruler_ids)
}

empty_crowding_lr_pairs <- function() {
  tibble(
    experiment = character(),
    participant = character(),
    font = character(),
    questType = character(),
    age = numeric(),
    Grade = numeric(),
    `Skilled reader?` = character(),
    ParticipantCode = character(),
    eccAbs = numeric(),
    pair_i = integer(),
    block_condition_left = character(),
    block_condition_right = character(),
    conditionName_left = character(),
    conditionName_right = character(),
    targetEccentricityXDeg = numeric(),
    targetEccentricityYDeg = numeric(),
    log_crowding_distance_deg = numeric()
  )
}

# Pair Left (eccX<0) with Right (eccX>0) within participant × font × |ecc|,
# ordered by block_condition, then geometric-mean the pair (mean of logs).
# Used by crowding-by-participant violins so 7 L/R repeats → 7 points, not 2.
# Accepts unsummarized quest/crowding rows; log column may be
# log_crowding_distance_deg or questMeanAtEndOfTrialsLoop.
crowding_lr_geomean_pairs <- function(crowding_raw) {
  if (!is.data.frame(crowding_raw) || nrow(crowding_raw) == 0) {
    return(empty_crowding_lr_pairs())
  }

  needed <- c("participant", "block_condition", "targetEccentricityXDeg")
  if (!all(needed %in% names(crowding_raw))) {
    return(empty_crowding_lr_pairs())
  }
  log_col <- if ("log_crowding_distance_deg" %in% names(crowding_raw)) {
    "log_crowding_distance_deg"
  } else if ("questMeanAtEndOfTrialsLoop" %in% names(crowding_raw)) {
    "questMeanAtEndOfTrialsLoop"
  } else {
    return(empty_crowding_lr_pairs())
  }

  log_vals <- crowding_raw[[log_col]]
  df <- crowding_raw %>%
    mutate(
      eccX = suppressWarnings(as.numeric(targetEccentricityXDeg)),
      eccY = suppressWarnings(as.numeric(targetEccentricityYDeg)),
      log_c = suppressWarnings(as.numeric(log_vals)),
      block_condition = as.character(block_condition),
      experiment = if ("experiment" %in% names(.)) as.character(experiment) else "",
      font = if ("font" %in% names(.)) as.character(font) else "",
      questType = if ("questType" %in% names(.)) as.character(questType) else "",
      age = if ("age" %in% names(.)) age else NA_real_,
      Grade = if ("Grade" %in% names(.)) Grade else NA_real_,
      `Skilled reader?` = if ("Skilled reader?" %in% names(.)) `Skilled reader?` else NA_character_,
      ParticipantCode = if ("ParticipantCode" %in% names(.)) ParticipantCode else participant,
      conditionName = if ("conditionName" %in% names(.)) as.character(conditionName) else ""
    ) %>%
    filter(is.finite(eccX), is.finite(log_c), eccX != 0) %>%
    mutate(eccAbs = abs(eccX))

  if (nrow(df) == 0) {
    return(empty_crowding_lr_pairs())
  }

  # Natural-ish order for block_condition like "4_1", "4_2", "10_1".
  block_condition_order_key <- function(bc) {
    parts <- strsplit(as.character(bc), "_", fixed = TRUE)
    vapply(parts, function(p) {
      a <- suppressWarnings(as.numeric(p[1]))
      b <- suppressWarnings(as.numeric(if (length(p) >= 2) p[2] else NA))
      if (!is.finite(a)) a <- 0
      if (!is.finite(b)) b <- 0
      a * 1e6 + b
    }, numeric(1))
  }

  # Pairs stay inside one CSV when the session is known.
  session_keys <- intersect("order", names(df))
  pass_cols <- intersect(c("phase", "session_time", "person_id"), names(df))
  pair_keys <- c("experiment", "participant", "font", "questType", "eccAbs", session_keys)

  left <- df %>%
    filter(eccX < 0) %>%
    mutate(.ord = block_condition_order_key(block_condition)) %>%
    group_by(across(all_of(pair_keys))) %>%
    arrange(.ord, .by_group = TRUE) %>%
    mutate(pair_i = dplyr::row_number()) %>%
    ungroup() %>%
    transmute(
      experiment, participant, font, questType, age, Grade, `Skilled reader?`,
      ParticipantCode, eccAbs, pair_i,
      across(all_of(c(session_keys, pass_cols))),
      block_condition_left = block_condition,
      conditionName_left = conditionName,
      log_left = log_c,
      eccY_left = eccY
    )

  right <- df %>%
    filter(eccX > 0) %>%
    mutate(.ord = block_condition_order_key(block_condition)) %>%
    group_by(across(all_of(pair_keys))) %>%
    arrange(.ord, .by_group = TRUE) %>%
    mutate(pair_i = dplyr::row_number()) %>%
    ungroup() %>%
    transmute(
      experiment, participant, font, questType, eccAbs, pair_i,
      across(all_of(session_keys)),
      block_condition_right = block_condition,
      conditionName_right = conditionName,
      log_right = log_c,
      eccY_right = eccY
    )

  left %>%
    inner_join(
      right,
      by = c(pair_keys, "pair_i")
    ) %>%
    mutate(
      # Geometric mean of linear thresholds = arithmetic mean of logs.
      log_crowding_distance_deg = (log_left + log_right) / 2,
      targetEccentricityXDeg = eccAbs,
      targetEccentricityYDeg = dplyr::coalesce(eccY_left, eccY_right, 0)
    ) %>%
    select(
      experiment, participant, font, questType, age, Grade, `Skilled reader?`,
      ParticipantCode, eccAbs, pair_i,
      block_condition_left, block_condition_right,
      conditionName_left, conditionName_right,
      targetEccentricityXDeg, targetEccentricityYDeg,
      log_crowding_distance_deg,
      any_of(c(session_keys, pass_cols))
    )
}

# Expand both the original Q&A fields and numbered question groups (01, 02, ...).
# The Compare3Languages studies save beauty/familiarity in these numbered groups.
session_question_answers <- function(df) {
  keys <- c("experiment", "participant", "block", "block_condition", "conditionName", "blockShuffleGroups2")
  fields <- c("questionAndAnswerQuestion", "questionAndAnswerNickname",
              "questionAndAnswerResponse", "questionAndAnswerCorrectAnswer")
  nicknames <- grep("^questionAndAnswerNickname[0-9]*$", names(df), value = TRUE)
  chunks <- lapply(nicknames, function(nickname) {
    suffix <- sub("^questionAndAnswerNickname", "", nickname)
    values <- df[, intersect(keys, names(df)), drop = FALSE]
    for (field in fields) {
      column <- paste0(field, suffix)
      values[[field]] <- if (column %in% names(df)) as.character(df[[column]]) else ""
    }
    values
  })
  dplyr::bind_rows(chunks) %>% dplyr::distinct()
}

# Map rating identifiers to the same font filenames used by reading and QUEST.
comparison_rating_font <- function(font) {
  key <- tolower(sub("^(CMFRT-|beauty-)", "", as.character(font)))
  map <- c(naskh = "NotoNaskhArabic-Regular.ttf", naskhl = "NotoNaskhArabic-Regular.ttf",
           nastaliq = "NotoNastaliqUrdu-Regular.woff2", notonastaliqurdu = "NotoNastaliqUrdu-Regular.woff2",
           badeen = "BadeenDisplay-Regular.ttf", kufi = "Kufi LT Regular.woff2",
           barik = "Mj_Barik.ttf", mj_barik = "Mj_Barik.ttf",
           hoor = "Mj_Hoor_0.ttf", mj_hoor = "Mj_Hoor_0.ttf",
           nazanin = "B-NAZANIN.TTF", "b-nazanin" = "B-NAZANIN.TTF",
           irannastaliq = "IranNastaliq.ttf")
  value <- unname(map[key])
  value[is.na(value)] <- as.character(font)[is.na(value)]
  value
}

# Ordinary reading conditions are named "reading ...".
# Beauty evaluation is also targetKind "reading", but its conditionName is
# "beauty-*" and it is one sample page, not the four-page reading test.
is_ordinary_reading_condition <- function(conditionName) {
  cn <- tolower(trimws(as.character(conditionName)))
  nzchar(cn) &
    !is.na(cn) &
    grepl("^reading\\b", cn) &
    !grepl("beauty|practice|q&a", cn)
}

# Fastest real page in the 2025 and 2026 Persian archives is under 2000 wpm.
# Space-bar flips are thousands of words/min. Stalls fall under ~30 wpm.
ordinary_reading_wpm_ceiling <- 2000

# Page rows for one session file. Drops beauty / Q&A / practice.
# Keeps ordinary reading even when readingPages is -1 (2026 files), which the
# old readingPages > 1 gate discarded.
# A font whose pages were mostly flipped through is dropped entirely, so one
# slow first page cannot be averaged with a real administration of that font.
ordinary_reading_pages_from_trials <- function(df) {
  empty <- empty_reading_thresholds() %>% select(-session_index)
  needed <- c(
    "experiment", "date", "block_condition", "participant", "conditionName", "font",
    "readingPages", "readingPageWords", "readingPageDurationOnsetToOffsetSec",
    "targetKind", "thresholdParameter", "readingNumberOfQuestions"
  )
  if (!is.data.frame(df) || nrow(df) < 1 || !all(needed %in% names(df))) {
    return(empty)
  }

  pages <- df %>%
    select(all_of(needed)) %>%
    mutate(
      readingPages = suppressWarnings(as.numeric(readingPages)),
      readingPageWords = suppressWarnings(as.numeric(readingPageWords)),
      readingPageDurationOnsetToOffsetSec = suppressWarnings(
        as.numeric(readingPageDurationOnsetToOffsetSec)
      ),
      conditionName = as.character(conditionName),
      font = trimws(as.character(font)),
      .ordinary = is_ordinary_reading_condition(conditionName),
      .multi = is.finite(readingPages) & readingPages > 1,
      .blocked = grepl("beauty|practice|^q&a|q&a", conditionName, ignore.case = TRUE)
    ) %>%
    filter(
      targetKind == "reading",
      !is.na(font), font != "",
      !.blocked,
      .ordinary | .multi
    )
  if (nrow(pages) == 0) return(empty)

  # One file is one administration. Fill a blank date so it does not split
  # the space-bar check into a "good" page and a flipped page.
  pages$date <- as.character(pages$date)
  date_known <- pages$date[!is.na(pages$date) & nzchar(pages$date)]
  if (length(date_known) > 0) {
    blank_date <- is.na(pages$date) | !nzchar(pages$date)
    pages$date[blank_date] <- date_known[[1]]
  }

  pages <- pages %>%
    group_by(experiment, date, participant, block_condition, conditionName, font) %>%
    mutate(trial = row_number()) %>%
    ungroup() %>%
    mutate(
      .raw_wpm = as.numeric(ifelse(
        trial < 3 & tolower(participant) %in% englishChild$participant,
        9.5 / readingPageDurationOnsetToOffsetSec * 60,
        readingPageWords / readingPageDurationOnsetToOffsetSec * 60
      )),
      .attempted = is.finite(readingPageWords) & readingPageWords > 0 &
        is.finite(readingPageDurationOnsetToOffsetSec) &
        readingPageDurationOnsetToOffsetSec > 0,
      wordPerMin = ifelse(
        is.finite(.raw_wpm) &
          .raw_wpm >= 30 &
          .raw_wpm <= ordinary_reading_wpm_ceiling &
          is.finite(readingPageDurationOnsetToOffsetSec) &
          readingPageDurationOnsetToOffsetSec > 0.2,
        .raw_wpm,
        NA_real_
      ),
      .valid = is.finite(wordPerMin)
    )

  admin_ok <- pages %>%
    group_by(participant, date, conditionName, font) %>%
    summarize(
      n_attempt = sum(.attempted, na.rm = TRUE),
      n_valid = sum(.valid, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(n_valid > 0, n_valid * 2 >= n_attempt)

  pages %>%
    inner_join(
      admin_ok %>% select(participant, date, conditionName, font),
      by = c("participant", "date", "conditionName", "font")
    ) %>%
    filter(.valid) %>%
    mutate(log_WPM = log10(wordPerMin)) %>%
    select(all_of(names(empty)))
}

# session_index → pre / training / post, using the Persian status spreadsheet.
# Empty when that spreadsheet (or its reader) is not available.
longitudinal_phase_by_session <- function(data_list, pretest = NULL, status_path = NULL) {
  empty <- tibble::tibble(
    session_index = integer(),
    phase = character(),
    person_id = character()
  )
  if (!exists("build_persian_session_meta", mode = "function")) return(empty)
  if (is.null(data_list) || length(data_list) == 0) return(empty)
  meta <- tryCatch(
    build_persian_session_meta(
      data_list,
      pretest = pretest,
      status_path = if (is.null(status_path)) {
        default_persian_status_path()
      } else {
        status_path
      }
    ),
    error = function(e) NULL
  )
  if (is.null(meta) || !is.data.frame(meta) || nrow(meta) == 0) return(empty)
  meta %>%
    transmute(
      session_index = as.integer(session_index),
      phase = ifelse(phase %in% c("pre", "training", "post"), as.character(phase), ""),
      person_id = as.character(ParticipantCode)
    ) %>%
    filter(!is.na(session_index))
}

attach_session_phase <- function(df, data_list, pretest = NULL, status_path = NULL) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(df)
  key <- if ("session_index" %in% names(df)) {
    "session_index"
  } else if ("order" %in% names(df)) {
    "order"
  } else {
    NA_character_
  }
  if (is.na(key)) return(df)
  phases <- longitudinal_phase_by_session(data_list, pretest, status_path)
  if (nrow(phases) == 0) return(df)
  by <- setNames("session_index", key)
  df %>%
    select(-any_of(c("phase", "person_id"))) %>%
    left_join(phases, by = by) %>%
    mutate(
      phase = ifelse(
        is.na(phase) | !phase %in% c("pre", "training", "post"),
        "",
        as.character(phase)
      ),
      person_id = ifelse(
        is.na(person_id) | !nzchar(person_id),
        as.character(participant),
        as.character(person_id)
      )
    )
}

has_longitudinal_phase <- function(df) {
  is.data.frame(df) && "phase" %in% names(df) && any(nzchar(na.omit(df$phase)))
}

# Clock time of one uploaded CSV. Phase labels still use the calendar date.
session_clock_from_df <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) < 1 || !"date" %in% names(df)) {
    return(as.POSIXct(NA))
  }
  raw <- as.character(df$date)
  raw <- raw[!is.na(raw) & nzchar(trimws(raw))]
  if (length(raw) == 0) return(as.POSIXct(NA))
  parsed <- if (exists("parse_pavlovia_date", mode = "function")) {
    parse_pavlovia_date(raw[[1]])
  } else {
    lubridate::parse_date_time(
      raw[[1]],
      orders = c("ymdHMS", "ymd", "mdyHMS"),
      quiet = TRUE
    )
  }
  if (length(parsed) == 0 || is.na(parsed[[1]])) return(as.POSIXct(NA))
  as.POSIXct(parsed[[1]])
}

# Start clock from the file name (…_2026-09-05_02h58.09.836_UTC2.csv). The CSV
# `date` column is written a minute or two later, so it is only the fallback.
session_start_from_df <- function(df) {
  file <- attr(df, "session_file")
  if (!is.null(file) && length(file) == 1 && !is.na(file)) {
    hit <- regmatches(
      file,
      regexec("_(\\d{4}-\\d{2}-\\d{2})_(\\d{2})h(\\d{2})\\.(\\d{2})", file)
    )[[1]]
    if (length(hit) == 5) {
      parsed <- as.POSIXct(
        sprintf("%s %s:%s:%s", hit[2], hit[3], hit[4], hit[5]),
        format = "%Y-%m-%d %H:%M:%S",
        tz = "UTC"
      )
      if (!is.na(parsed)) return(parsed)
    }
  }
  session_clock_from_df(df)
}

format_session_clock <- function(x) {
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  if (any(ok)) {
    # Keep the clock from the file. format() would otherwise shift it to local time.
    out[ok] <- format(
      as.POSIXct(x[ok], origin = "1970-01-01", tz = "UTC"),
      "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    )
  }
  out
}

session_person_key_from_df <- function(df) {
  pick <- function(col) {
    if (!col %in% names(df)) return("")
    vals <- trimws(as.character(df[[col]]))
    vals <- vals[!is.na(vals) & nzchar(vals)]
    if (length(vals) == 0) "" else vals[[1]]
  }
  code <- pick("ParticipantCode")
  key <- if (nzchar(code)) code else pick("participant")
  if (!nzchar(key)) return(NA_character_)
  if (exists("normalize_persian_participant_code", mode = "function")) {
    norm <- normalize_persian_participant_code(key)
    if (!is.na(norm) && nzchar(norm)) return(norm)
  }
  toupper(key)
}

session_experiment_from_df <- function(df) {
  if (is.null(df) || !"experiment" %in% names(df)) return("")
  vals <- trimws(as.character(df$experiment))
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (length(vals) == 0) "" else vals[[1]]
}

# File indices to ignore: a one-row restart, followed within an hour by a
# completed CSV of the same participant and the same experiment.
restart_stub_session_indices <- function(data_list, within_minutes = 60) {
  n <- length(data_list)
  if (n < 2) return(integer())
  meta <- lapply(seq_len(n), function(i) {
    df <- data_list[[i]]
    if (is.null(df) || !is.data.frame(df)) return(NULL)
    list(
      session_index = as.integer(i),
      person = session_person_key_from_df(df),
      experiment = session_experiment_from_df(df),
      time = session_clock_from_df(df),
      n_rows = nrow(df)
    )
  })
  meta <- Filter(Negate(is.null), meta)
  if (length(meta) < 2) return(integer())
  drop <- integer()
  for (a in seq_along(meta)) {
    for (b in seq_along(meta)) {
      if (a == b) next
      if (is.na(meta[[a]]$person) || meta[[a]]$person != meta[[b]]$person) next
      if (!nzchar(meta[[a]]$experiment) ||
          meta[[a]]$experiment != meta[[b]]$experiment) next
      if (is.na(meta[[a]]$time) || is.na(meta[[b]]$time)) next
      minutes <- abs(as.numeric(difftime(
        meta[[a]]$time, meta[[b]]$time, units = "mins"
      )))
      if (!is.finite(minutes) || minutes > within_minutes) next
      if (meta[[a]]$n_rows <= 2 && meta[[b]]$n_rows >= 20) {
        drop <- c(drop, meta[[a]]$session_index)
      }
    }
  }
  unique(drop)
}

session_clock_lookup <- function(data_list) {
  if (length(data_list) == 0) {
    return(tibble(
      session_index = integer(),
      session_time = character()
    ))
  }
  tibble(
    session_index = seq_along(data_list),
    session_time = vapply(data_list, function(df) {
      format_session_clock(session_clock_from_df(df))
    }, character(1))
  )
}

# Staircases are averaged inside one CSV. `each` keeps that CSV.
# `person` then averages those CSV values, so two sessions count as one person.
quest_means_by_csv <- function(all_summary, by_phase = FALSE) {
  empty <- tibble(
    experiment = character(),
    participant = character(),
    conditionName = character(),
    parameter = character(),
    pm = numeric(),
    sd = numeric(),
    session_time = character()
  )
  if (!is.data.frame(all_summary) || nrow(all_summary) == 0 ||
      !"questMeanAtEndOfTrialsLoop" %in% names(all_summary)) {
    return(list(each = empty, person = empty))
  }
  work <- all_summary
  if (!"session_time" %in% names(work)) work$session_time <- NA_character_
  keys <- c("experiment", "conditionName", "thresholdParameter")
  if (isTRUE(by_phase) && all(c("person_id", "phase") %in% names(work))) {
    keys <- c("person_id", "phase", keys)
  } else if ("participant" %in% names(work)) {
    keys <- c("participant", keys)
  }
  session_keys <- keys
  if ("order" %in% names(work)) session_keys <- c(session_keys, "order")
  each <- work %>%
    group_by(across(all_of(session_keys))) %>%
    summarize(
      pm = mean(questMeanAtEndOfTrialsLoop, na.rm = TRUE),
      sd = stats::sd(questMeanAtEndOfTrialsLoop, na.rm = TRUE),
      participant = dplyr::first(as.character(participant)),
      session_time = dplyr::first(as.character(session_time)),
      .groups = "drop"
    ) %>%
    rename(parameter = thresholdParameter)
  person_keys <- intersect(
    c("person_id", "phase", "participant", "experiment", "conditionName", "parameter"),
    names(each)
  )
  if (isTRUE(by_phase)) person_keys <- setdiff(person_keys, "participant")
  person <- each %>%
    group_by(across(all_of(person_keys))) %>%
    summarize(
      n_sessions = dplyr::n(),
      pm_mean = mean(pm, na.rm = TRUE),
      between_sd = stats::sd(pm, na.rm = TRUE),
      within_sd = sqrt(mean(sd^2, na.rm = TRUE)),
      participant = dplyr::first(as.character(participant)),
      .groups = "drop"
    ) %>%
    mutate(
      pm = pm_mean,
      sd = ifelse(n_sessions >= 2 & is.finite(between_sd), between_sd, within_sd)
    ) %>%
    select(-n_sessions, -pm_mean, -between_sd, -within_sd)
  list(each = each, person = person)
}

# Ordinary-reading pages are geometric-averaged inside one CSV.
# `person` geometric-averages those CSV speeds so a person counts once.
reading_wpm_by_csv <- function(reading) {
  empty <- tibble(
    experiment = character(),
    participant = character(),
    conditionName = character(),
    parameter = character(),
    pm = numeric(),
    sd = numeric(),
    log_var = numeric(),
    session_time = character()
  )
  if (!is.data.frame(reading) || nrow(reading) == 0 ||
      !"wordPerMin" %in% names(reading)) {
    return(list(each = empty, person = empty))
  }
  work <- reading %>% filter(conditionName != "")
  if (!"session_time" %in% names(work)) work$session_time <- NA_character_
  keys <- c("conditionName", "experiment")
  if (has_longitudinal_phase(work) && "person_id" %in% names(work)) {
    keys <- c("conditionName", "person_id", "phase", "experiment")
  } else if ("participant" %in% names(work)) {
    keys <- c("conditionName", "participant", "experiment")
  }
  session_keys <- keys
  if ("session_index" %in% names(work)) {
    session_keys <- c(session_keys, "session_index")
  }
  each <- work %>%
    group_by(across(all_of(session_keys))) %>%
    summarize(
      pm = exp(mean(log(wordPerMin), na.rm = TRUE)),
      log_var = stats::var(log(wordPerMin), na.rm = TRUE),
      participant = dplyr::first(as.character(participant)),
      session_time = dplyr::first(as.character(session_time)),
      .groups = "drop"
    ) %>%
    filter(is.finite(pm), pm > 0) %>%
    mutate(
      sd = pm * sqrt(log_var),
      parameter = "word per minute"
    )
  person_keys <- intersect(
    c("conditionName", "person_id", "phase", "participant", "experiment"),
    names(each)
  )
  if (has_longitudinal_phase(each) && "person_id" %in% names(each)) {
    person_keys <- setdiff(person_keys, "participant")
  }
  person <- each %>%
    group_by(across(all_of(person_keys))) %>%
    summarize(
      n_sessions = dplyr::n(),
      log_mean = mean(log(pm), na.rm = TRUE),
      between_var = stats::var(log(pm), na.rm = TRUE),
      within_var = mean(log_var, na.rm = TRUE),
      participant = dplyr::first(as.character(participant)),
      .groups = "drop"
    ) %>%
    mutate(
      pm = exp(log_mean),
      log_var = ifelse(
        n_sessions >= 2 & is.finite(between_var),
        between_var,
        within_var
      ),
      sd = pm * sqrt(log_var),
      parameter = "word per minute"
    ) %>%
    filter(is.finite(pm), pm > 0) %>%
    select(-n_sessions, -log_mean, -between_var, -within_var)
  list(each = each, person = person)
}

# One walk over data_list for all threshold extracts.
# Viewing-distance rows are only taken for i <= length(summary_list) to match
# the historical foreach(i = 1:length(summary_list)) indexing into data_list.
collect_threshold_data_list_inputs <- function(data_list, summary_list_len = length(data_list)) {
  age_chunks <- list()
  reading_chunks <- list()
  eccentricity_chunks <- list()
  duration_chunks <- list()
  viewing_chunks <- list()
  reading_q_chunks <- list()
  fluency_chunks <- list()
  qa_chunks <- list()
  phrases_chunks <- list()
  px_chunks <- list()
  font_metric_chunks <- list()
  qa_sessions_with_cols <- 0L
  qa_sessions_missing_cols <- 0L
  qa_nickname_rows <- 0L

  n <- length(data_list)
  if (n == 0) {
    return(list(
      age = empty_age(),
      reading = empty_reading_thresholds(),
      eccentricityDeg = empty_eccentricity(),
      targetDurationSecs = empty_target_duration(),
      viewingdistance = empty_viewing_distance(),
      reading_questions = list(),
      fluency = empty_fluency(),
      QA = empty_qa(),
      phrasesColumnName = tibble(
        participant = character(),
        conditionName = character(),
        phrasesColumnName = character()
      ),
      pxPerCm = tibble(
        participant = character(),
        pxPerCm = numeric()
      ),
      fontBoundingBoxReNominalRect = tibble(
        participant = character(),
        font = character(),
        fontBoundingBoxReNominalRect = character(),
        fontXHeightReNominal = numeric(),
        fontSpacingReNominal = numeric(),
        fontBoundingBoxHeightReNominal = numeric(),
        fontBoundingBoxWidthReNominal = numeric()
      )
    ))
  }

  for (i in seq_len(n)) {
    df <- data_list[[i]]
    if (is.null(df) || nrow(df) < 1) {
      next
    }

    # age
    if (all(c("participant", "age") %in% names(df))) {
      age_chunks[[length(age_chunks) + 1]] <- df %>%
        select(participant, age) %>%
        filter(!is.na(age)) %>%
        distinct()
    }

    # Phrase-group labels (A', B', …) from _phrasesColumnName / _phraseColumnName
    phrase_src <- intersect(
      c("_phrasesColumnName", "_phraseColumnName", "phrasesColumnName"),
      names(df)
    )
    if (length(phrase_src) > 0 && "participant" %in% names(df)) {
      src <- phrase_src[[1]]
      phrase_rows <- df %>%
        mutate(
          phrasesColumnName = str_trim(as.character(.data[[src]])),
          conditionName = if ("conditionName" %in% names(df)) {
            as.character(conditionName)
          } else {
            NA_character_
          }
        ) %>%
        filter(!is.na(phrasesColumnName), phrasesColumnName != "") %>%
        distinct(participant, conditionName, phrasesColumnName)
      if (nrow(phrase_rows) > 0) {
        phrases_chunks[[length(phrases_chunks) + 1]] <- phrase_rows
      }
    }

    # Session pxPerCm (usually filled on one calibration row).
    if ("participant" %in% names(df) && "pxPerCm" %in% names(df)) {
      px_rows <- df %>%
        mutate(pxPerCm = suppressWarnings(as.numeric(pxPerCm))) %>%
        filter(is.finite(pxPerCm), pxPerCm > 0) %>%
        group_by(participant) %>%
        summarize(pxPerCm = dplyr::first(pxPerCm), .groups = "drop")
      if (nrow(px_rows) > 0) {
        px_chunks[[length(px_chunks) + 1]] <- px_rows
      }
    }

    # Font bounding-box rect + related ReNominal metrics (width / height / x-height).
    # See font_bbox_width_re_nominal() in utility.R for the old px↔pt scale bug.
    if (all(c("participant", "font", "fontBoundingBoxReNominalRect") %in% names(df))) {
      height_col <- if ("fontBoundingBoxHeightReNominal" %in% names(df)) {
        "fontBoundingBoxHeightReNominal"
      } else if ("fontCharacterSetHeightReNominal" %in% names(df)) {
        "fontCharacterSetHeightReNominal"
      } else {
        NULL
      }
      metric_rows <- df %>%
        mutate(
          font = str_trim(as.character(font)),
          fontBoundingBoxReNominalRect = as.character(fontBoundingBoxReNominalRect),
          fontXHeightReNominal = if ("fontXHeightReNominal" %in% names(df)) {
            suppressWarnings(as.numeric(fontXHeightReNominal))
          } else {
            NA_real_
          },
          fontSpacingReNominal = if ("fontSpacingReNominal" %in% names(df)) {
            suppressWarnings(as.numeric(fontSpacingReNominal))
          } else {
            NA_real_
          },
          fontBoundingBoxHeightReNominal = if (!is.null(height_col)) {
            suppressWarnings(as.numeric(.data[[height_col]]))
          } else {
            NA_real_
          },
          # New EasyEyes CSVs may already report corrected width; prefer when finite.
          fontBoundingBoxWidthReNominal = if ("fontBoundingBoxWidthReNominal" %in% names(df)) {
            suppressWarnings(as.numeric(fontBoundingBoxWidthReNominal))
          } else {
            NA_real_
          }
        ) %>%
        filter(
          !is.na(font), font != "", font != "Roboto",
          !is.na(fontBoundingBoxReNominalRect),
          fontBoundingBoxReNominalRect != "",
          fontBoundingBoxReNominalRect != "NA"
        ) %>%
        group_by(participant, font) %>%
        summarize(
          fontBoundingBoxReNominalRect = dplyr::first(fontBoundingBoxReNominalRect),
          fontXHeightReNominal = {
            vals <- fontXHeightReNominal[is.finite(fontXHeightReNominal) & fontXHeightReNominal > 0]
            if (length(vals)) dplyr::first(vals) else NA_real_
          },
          fontSpacingReNominal = {
            vals <- fontSpacingReNominal[is.finite(fontSpacingReNominal) & fontSpacingReNominal > 0]
            if (length(vals)) dplyr::first(vals) else NA_real_
          },
          fontBoundingBoxHeightReNominal = {
            vals <- fontBoundingBoxHeightReNominal[
              is.finite(fontBoundingBoxHeightReNominal) & fontBoundingBoxHeightReNominal > 0
            ]
            if (length(vals)) dplyr::first(vals) else NA_real_
          },
          fontBoundingBoxWidthReNominal = {
            vals <- fontBoundingBoxWidthReNominal[
              is.finite(fontBoundingBoxWidthReNominal) & fontBoundingBoxWidthReNominal > 0
            ]
            if (length(vals)) dplyr::first(vals) else NA_real_
          },
          .groups = "drop"
        )
      if (nrow(metric_rows) > 0) {
        font_metric_chunks[[length(font_metric_chunks) + 1]] <- metric_rows
      }
    }

    # reading
    needed_reading <- c(
      "experiment", "date", "block_condition", "participant", "conditionName", "font",
      "readingPages", "readingPageWords", "readingPageDurationOnsetToOffsetSec",
      "targetKind", "thresholdParameter", "readingNumberOfQuestions"
    )
    if (all(needed_reading %in% names(df))) {
      reading_pages <- ordinary_reading_pages_from_trials(df)
      if (nrow(reading_pages) > 0) {
        reading_pages$session_index <- as.integer(i)
        reading_chunks[[length(reading_chunks) + 1]] <- reading_pages
      }
    }

    # eccentricity
    if (all(c("participant", "conditionName", "targetEccentricityXDeg", "targetEccentricityYDeg") %in% names(df))) {
      eccentricity_chunks[[length(eccentricity_chunks) + 1]] <- df %>%
        distinct(participant, conditionName, targetEccentricityXDeg, targetEccentricityYDeg) %>%
        mutate(session_index = as.integer(i))
    }

    # target duration
    if (all(c("participant", "conditionName", "targetDurationSec") %in% names(df))) {
      duration_chunks[[length(duration_chunks) + 1]] <- df %>%
        select(participant, conditionName, targetDurationSec) %>%
        mutate(targetDurationSec = suppressWarnings(as.numeric(targetDurationSec))) %>%
        filter(!is.na(targetDurationSec), is.finite(targetDurationSec), targetDurationSec > 0) %>%
        distinct() %>%
        mutate(session_index = as.integer(i))
    }

    # viewing distance (legacy: only first length(summary_list) files)
    if (i <= summary_list_len &&
        all(c("conditionName", "participant", "viewingDistanceDesiredCm") %in% names(df))) {
      viewing_chunks[[length(viewing_chunks) + 1]] <- df %>%
        select(conditionName, participant, viewingDistanceDesiredCm) %>%
        filter(!is.na(viewingDistanceDesiredCm)) %>%
        distinct() %>%
        mutate(session_index = as.integer(i))
    }

    # reading comprehension questions (block assignment deferred until reading is known)
    if ("readWordIdentifiedBool" %in% names(df)) {
      rq <- df %>%
        filter(!is.na(readWordIdentifiedBool)) %>%
        select(participant, readWordIdentifiedBool)
      if (nrow(rq) > 0) {
        reading_q_chunks[[length(reading_q_chunks) + 1]] <- rq
      }
    }

    # fluency
    if ("questionAndAnswerCorrectAnswer" %in% names(df) && "conditionName" %in% names(df)) {
      fl <- df %>%
        filter(grepl("fluency", conditionName, fixed = TRUE)) %>%
        select(
          block, participant, conditionName, questionAndAnswerResponse, `trials.thisN`,
          questionAndAnswerNickname, questionAndAnswerQuestion, targetKind, questionAndAnswerCorrectAnswer
        )
      if (nrow(fl) > 0) {
        fluency_chunks[[length(fluency_chunks) + 1]] <- fl
      }
    }

    # QA. Do not require blockShuffleGroups2 — that column is often blank/missing
    # and used to be a hard gate that silently produced 0 QA rows.
    qa_needed <- c(
      "questionAndAnswerQuestion", "questionAndAnswerNickname",
      "questionAndAnswerResponse", "questionAndAnswerCorrectAnswer"
    )
    if (all(qa_needed %in% names(df))) {
      qa_sessions_with_cols <- qa_sessions_with_cols + 1L
      qa_nickname_rows <- qa_nickname_rows + sum(
        !is.na(df$questionAndAnswerNickname) &
          str_trim(as.character(df$questionAndAnswerNickname)) != ""
      )
      qa <- session_question_answers(df)
      for (col in c("experiment", "participant", "block", "block_condition",
                    "conditionName", "blockShuffleGroups2")) {
        if (!col %in% names(qa)) {
          qa[[col]] <- if (identical(col, "block")) NA_real_ else ""
        }
      }
      qa <- qa %>%
        distinct(
          experiment, participant, block, block_condition, conditionName, blockShuffleGroups2,
          questionAndAnswerQuestion, questionAndAnswerNickname, questionAndAnswerResponse,
          questionAndAnswerCorrectAnswer
        ) %>%
        filter(
          !is.na(questionAndAnswerNickname),
          !is.na(questionAndAnswerQuestion),
          str_trim(as.character(questionAndAnswerNickname)) != "",
          str_trim(as.character(questionAndAnswerQuestion)) != ""
        ) %>%
        mutate(
          correct = (
            str_trim(as.character(questionAndAnswerResponse)) ==
              str_trim(as.character(questionAndAnswerCorrectAnswer))
          ),
          questionAndAnswerNickname = case_when(
            questionAndAnswerNickname == "CMFRTAmareddine" ~ "CMFRTSaudiTextv1",
            questionAndAnswerNickname == "CMFRTMakdessi" ~ "CMFRTSaudiTextv2",
            questionAndAnswerNickname == "CMFRTKafa" ~ "CMFRTSaudiTextv3",
            .default = questionAndAnswerNickname
          )
        )
      if (nrow(qa) > 0) {
        qa$session_index <- as.integer(i)
        qa_chunks[[length(qa_chunks) + 1]] <- qa
      }
    } else {
      qa_sessions_missing_cols <- qa_sessions_missing_cols + 1L
      if (qa_sessions_missing_cols == 1L) {
        cq_console(
          "session missing QA columns: ",
          paste(setdiff(qa_needed, names(df)), collapse = ", ")
        )
      }
    }
  }

  cq_console(
    "QA extract: sessions with Q&A columns=", qa_sessions_with_cols,
    " missing columns=", qa_sessions_missing_cols,
    " raw nickname rows=", qa_nickname_rows,
    " kept session chunks=", length(qa_chunks)
  )

  list(
    age = bind_threshold_chunks(age_chunks, empty_age()),
    reading = bind_threshold_chunks(reading_chunks, empty_reading_thresholds()),
    eccentricityDeg = bind_threshold_chunks(eccentricity_chunks, empty_eccentricity()),
    targetDurationSecs = bind_threshold_chunks(duration_chunks, empty_target_duration()),
    viewingdistance = bind_threshold_chunks(viewing_chunks, empty_viewing_distance()),
    reading_questions = reading_q_chunks,
    fluency = bind_threshold_chunks(fluency_chunks, empty_fluency()),
    QA = bind_threshold_chunks(qa_chunks, empty_qa()),
    phrasesColumnName = bind_threshold_chunks(
      phrases_chunks,
      tibble(
        participant = character(),
        conditionName = character(),
        phrasesColumnName = character()
      )
    ),
    pxPerCm = bind_threshold_chunks(
      px_chunks,
      tibble(
        participant = character(),
        pxPerCm = numeric()
      )
    ),
    fontBoundingBoxReNominalRect = bind_threshold_chunks(
      font_metric_chunks,
      tibble(
        participant = character(),
        font = character(),
        fontBoundingBoxReNominalRect = character(),
        fontXHeightReNominal = numeric(),
        fontSpacingReNominal = numeric(),
        fontBoundingBoxHeightReNominal = numeric(),
        fontBoundingBoxWidthReNominal = numeric()
      )
    )
  )
}

collect_threshold_summary_list_inputs <- function(summary_list) {
  if (length(summary_list) == 0) {
    return(tibble())
  }
  chunks <- vector("list", length(summary_list))
  for (i in seq_along(summary_list)) {
    s <- summary_list[[i]]
    if (is.null(s) || !is.data.frame(s) || nrow(s) < 1) {
      next
    }
    chunks[[i]] <- s %>% mutate(order = i)
  }
  bind_threshold_chunks(chunks)
}

apply_reading_accuracy_from_chunks <- function(reading, reading_q_chunks, nQs) {
  reading_accuracy <- tibble()
  if (is.na(nQs) || nQs <= 0 || length(reading_q_chunks) == 0) {
    return(reading)
  }
  for (readingQuestions in reading_q_chunks) {
    if (nrow(readingQuestions) == 0) {
      next
    }
    n_blocks <- nrow(readingQuestions) / nQs
    r <- reading %>% filter(participant == readingQuestions$participant[1])
    blocks <- unique(r$block_condition)[1:n_blocks]
    readingQuestions <- cbind(readingQuestions, tibble(block_condition = rep(blocks, each = nQs)))
    reading_accuracy <- rbind(reading_accuracy, readingQuestions)
  }
  if (nrow(reading_accuracy) > 0) {
    reading_accuracy <- reading_accuracy %>%
      group_by(participant, block_condition) %>%
      summarize(accuracy = mean(readWordIdentifiedBool),
                .groups = "drop")
    reading <- reading %>% left_join(reading_accuracy, by = c("participant", "block_condition"))
    reading <- reading %>% mutate(accuracy = factor(accuracy, levels = c(0, 0.2, 0.4, 0.6, 0.8, 1)))
  }
  reading
}

# Score comprehension questions in QA block N and attach them to reading block N-1.
# Only items with a non-empty correct answer count (comfort/beauty/comments do not).
score_reading_comprehension <- function(QA) {
  if (nrow(QA) == 0 || !"questionAndAnswerCorrectAnswer" %in% names(QA)) {
    return(tibble(
      experiment = character(),
      participant = character(),
      block = numeric(),
      CQAccuracy = numeric(),
      Nquestions = numeric()
    ))
  }
  keys <- c("experiment", "participant", "block")
  if ("session_index" %in% names(QA)) {
    keys <- c("session_index", keys)
  }
  QA %>%
    filter(
      !is.na(questionAndAnswerCorrectAnswer),
      str_trim(as.character(questionAndAnswerCorrectAnswer)) != ""
    ) %>%
    mutate(
      correct = str_trim(as.character(questionAndAnswerResponse)) ==
        str_trim(as.character(questionAndAnswerCorrectAnswer))
    ) %>%
    group_by(across(all_of(keys))) %>%
    summarize(
      CQAccuracy = mean(correct * 100, na.rm = TRUE),
      Nquestions = sum(!is.na(correct)),
      .groups = "drop"
    ) %>%
    mutate(block = as.numeric(block) - 1)
}

cq_console <- function(...) {
  msg <- paste0("[CQ filter] ", paste(..., collapse = ""))
  message(msg)
  log_info(msg)
}

apply_reading_comprehension_filter <- function(reading, QA, minCQAccuracy) {
  n_reading <- if (is.data.frame(reading)) nrow(reading) else 0L
  n_qa <- if (is.data.frame(QA)) nrow(QA) else 0L
  cq_console(
    "cutoff=", minCQAccuracy,
    "% | ordinary-reading rows=", n_reading,
    " | QA rows=", n_qa
  )

  if (nrow(QA) == 0 || !"questionAndAnswerCorrectAnswer" %in% names(QA)) {
    cq_console("no Q&A with correct answers — filter skipped, keeping all reading rows")
    reading_pre <- reading %>%
      mutate(CQAccuracy = NA_real_, Nquestions = NA_real_)
    return(list(reading = reading_pre, reading_pre = reading_pre))
  }

  comprehension_ac <- score_reading_comprehension(QA)
  cq_console(
    "scored comprehension blocks=", nrow(comprehension_ac),
    " (comfort/empty-answer items excluded)"
  )
  if (nrow(comprehension_ac) > 0) {
    cq_console(
      "score min/median/max=",
      round(min(comprehension_ac$CQAccuracy, na.rm = TRUE), 1), "/",
      round(stats::median(comprehension_ac$CQAccuracy, na.rm = TRUE), 1), "/",
      round(max(comprehension_ac$CQAccuracy, na.rm = TRUE), 1),
      " | Nquestions=",
      paste(sort(unique(comprehension_ac$Nquestions)), collapse = ",")
    )
  }

  reading_pre <- reading %>%
    mutate(block = as.numeric(str_extract(as.character(block_condition), "^[0-9]+")))
  join_by <- c("experiment", "participant", "block")
  if (
    "session_index" %in% names(reading_pre) &&
      "session_index" %in% names(comprehension_ac)
  ) {
    join_by <- c("session_index", join_by)
  }
  reading_pre <- reading_pre %>%
    left_join(comprehension_ac, by = join_by)

  n_scored <- sum(is.finite(reading_pre$CQAccuracy))
  n_unmatched <- sum(is.na(reading_pre$CQAccuracy))
  cq_console(
    "joined to reading: scored=", n_scored,
    " unmatched(NA, kept)=", n_unmatched
  )

  # Missing CQ scores are not failures: keep unmatched ordinary-reading rows.
  reading_filtered <- reading_pre %>%
    filter(is.na(CQAccuracy) | CQAccuracy >= minCQAccuracy)

  dropped <- reading_pre %>%
    filter(!is.na(CQAccuracy), CQAccuracy < minCQAccuracy)
  surviving_blocks <- reading_filtered %>%
    distinct(participant, block_condition, CQAccuracy, Nquestions) %>%
    arrange(participant, block_condition)
  cq_console(
    "kept rows=", nrow(reading_filtered),
    " dropped rows=", nrow(dropped),
    " | unique surviving participant-blocks=", nrow(surviving_blocks)
  )
  if (nrow(surviving_blocks) > 0) {
    cq_console("surviving participant-blocks:")
    for (i in seq_len(nrow(surviving_blocks))) {
      row <- surviving_blocks[i, ]
      score_txt <- if (is.na(row$CQAccuracy)) {
        "NA (no CQ, kept)"
      } else {
        paste0(round(row$CQAccuracy, 1), "% Nq=", row$Nquestions)
      }
      cq_console("  ", row$participant, "  ", row$block_condition, "  CQ=", score_txt)
    }
  }
  if (nrow(dropped) > 0) {
    dropped_preview <- dropped %>%
      distinct(participant, block_condition, block, CQAccuracy, Nquestions)
    preview_n <- min(15L, nrow(dropped_preview))
    cq_console("dropped preview (participant block_condition score):")
    for (i in seq_len(preview_n)) {
      row <- dropped_preview[i, ]
      cq_console(
        "  ", row$participant, " ", row$block_condition,
        " CQ=", round(row$CQAccuracy, 1), "% Nq=", row$Nquestions
      )
    }
    if (nrow(dropped_preview) > preview_n) {
      cq_console("  ... ", nrow(dropped_preview) - preview_n, " more")
    }
  } else {
    cq_console("nothing dropped — every scored row is >= cutoff, or all scores are NA")
  }

  list(reading = reading_filtered, reading_pre = reading_pre)
}

generate_threshold <- 
  function(data_list, summary_list, df, pretest, stairs, prolific, filterInput, skillFilter, minNQuestTrials, 
           minWrongTrials, maxQuestSD, conditionNameInput, maxReadingSpeed, minCQAccuracy,
           sessions_summary = NULL, shortRulerParticipantIDs = NULL,
           persian_status_path = NULL) {
    
    log_info("generate_threshold: data_list=", length(data_list), " summary_list=", length(summary_list))
    if (is.null(data_list)) {
      return(list())
    }
    if (length(data_list) == 0) {
      return(list())
    }

    extracted <- collect_threshold_data_list_inputs(data_list, length(summary_list))

    #### age ####
    age <- extracted$age

    # Staircase names repeat in every CSV of a participant, so trial counts are
    # kept per CSV (`order` = position in data_list / summary_list).
    stair_session_keys <- if ("session_index" %in% names(stairs)) {
      stairs <- stairs %>% mutate(order = as.integer(session_index))
      "order"
    } else {
      character()
    }
    stair_join_keys <- c("participant", "block_condition", stair_session_keys)

    #### NQuestTrials ####
    NQuestTrials <- stairs_one_row_per_trial(stairs) %>%
      group_by(across(all_of(c("participant", "staircaseName", "thresholdParameter", stair_session_keys)))) %>%
      summarize(questTrials = sum(trialGivenToQuest,na.rm = T),
                badTrials = sum(!trialGivenToQuest,na.rm = T),
                .groups="drop") %>% 
      filter((thresholdParameter != 'spacingDeg'  & thresholdParameter != 'spacing') | questTrials >= minNQuestTrials) %>% 
      mutate(block_condition = as.character(staircaseName)) %>% 
      distinct(across(all_of(c(stair_join_keys, "questTrials", "badTrials"))))
    
    #### wrongTrials ####
    wrongTrials <- stairs %>%
      group_by(across(all_of(c("participant", "staircaseName", stair_session_keys)))) %>%
      summarize(NWrongTrial = sum((!`key_resp.corr`) & trialGivenToQuest, na.rm = T),
                NCorrectTrial = sum((`key_resp.corr`) & trialGivenToQuest, na.rm = T),
                frac = sum((!`key_resp.corr`) & trialGivenToQuest, na.rm = T) / sum(trialGivenToQuest, na.rm = T),
                .groups="drop") %>% 
      filter(NWrongTrial >= minWrongTrials) %>% 
      mutate(block_condition = as.character(staircaseName)) %>% 
      distinct(across(all_of(c(stair_join_keys, "NWrongTrial", "NCorrectTrial", "frac"))))
    
    
    if (nrow(pretest) > 0) {
      if (!'Grade' %in% names(pretest)) {
        pretest$Grade = -1
      }
      if (!'Skilled reader?' %in% names(pretest)) {
        pretest$`Skilled reader?` = 'unkown'
      }
      
      pretest <- pretest %>%
        mutate(lowerCaseParticipant = tolower(participant))
      if ('Exclude?' %in% names(pretest)) {
        basicExclude <- pretest %>% 
          filter(tolower(`Exclude?`) == 'true')
      } else {
        basicExclude <- tibble(lowerCaseParticipant = '')
      }
      
      if ('Exclude?' %in% names(pretest)) {
        basicExclude <- pretest %>% 
          filter(tolower(`Exclude?`) == 'true')
      } else {
        basicExclude <- tibble(lowerCaseParticipant = '')
      }
      
      if ('Exclude-acuity' %in% names(pretest)) {
        excludeAcuity <- pretest %>% 
          filter(tolower(`Exclude-acuity`) == 'true')
      } else {
        excludeAcuity <- tibble(lowerCaseParticipant = '')
      }
      
      if ('Exclude-crowding' %in% names(pretest)) {
        excludeCrowding <- pretest %>% 
          filter(tolower(`Exclude-crowding`) == 'true')
      } else {
        excludeCrowding <- tibble(lowerCaseParticipant = '')
      }
      
      if ('Exclude-peripheral' %in% names(pretest)) {
        excludePeripheral <- pretest %>% 
          filter(tolower(`Exclude-peripheral`) == 'true')
      } else {
        excludePeripheral <- tibble(lowerCaseParticipant = '')
      }
      
      if ('Exclude-repeated' %in% names(pretest)) {
        excludeRepeated <- pretest %>% 
          filter(tolower(`Exclude-repeated`) == 'true')
      } else {
        excludeRepeated <- tibble(lowerCaseParticipant = '')
      }
      
      if ('Exclude-ordinary' %in% names(pretest)) {
        excludeOrdinary <- pretest %>% 
          filter(tolower(`Exclude-ordinary`) == 'true')
      } else {
        excludeOrdinary <- tibble(lowerCaseParticipant = '')
      }
    } else {
      basicExclude <- tibble(lowerCaseParticipant = '')
    }

    # Persian study status spreadsheet Exclude=TRUE → same basicExclude path used
    # by all Plots (not only the three RSVP pre/during/post session plots).
    # Prefer uploaded/zip status path from read_files; else data/ fallback.
    persian_exclude_keys <- character()
    if (exists("persian_status_exclude_keys", mode = "function")) {
      status_path_resolved <- if (exists("resolve_persian_status_path", mode = "function")) {
        resolve_persian_status_path(persian_status_path)
      } else {
        persian_status_path
      }
      persian_exclude_keys <- persian_status_exclude_keys(status_path_resolved)
    }
    if (length(persian_exclude_keys) > 0) {
      basicExclude <- dplyr::bind_rows(
        basicExclude,
        tibble::tibble(lowerCaseParticipant = persian_exclude_keys)
      ) %>%
        dplyr::filter(!is.na(lowerCaseParticipant), lowerCaseParticipant != "") %>%
        dplyr::distinct()
      log_info(
        "Persian status Exclude: ",
        length(persian_exclude_keys),
        " key(s) merged into basicExclude"
      )
    }
    exclude_keys_all <- unique(c(
      basicExclude$lowerCaseParticipant,
      persian_exclude_keys
    ))
    exclude_keys_all <- exclude_keys_all[
      !is.na(exclude_keys_all) & nzchar(exclude_keys_all)
    ]
    
    
    ################################ READING #######################################
    
    reading <- extracted$reading
    if (!"wordPerMin" %in% names(reading)) {
      reading <- empty_reading_thresholds()
    }
    # For italian data, reading OMT_words read as reading speed
    
    if (nrow(reading) == 0 & 'OMT_words read' %in% names(pretest)) {
      omt_raw <- pretest[["OMT_words read"]]
      message(
        "OMT_words read before as.numeric: class=",
        paste(class(omt_raw), collapse = "/"),
        ", n=", length(omt_raw),
        ", non-empty=", sum(!is.na(omt_raw) & nzchar(trimws(as.character(omt_raw))))
      )
      print(omt_raw)
      reading <- pretest %>% 
        select(participant, `OMT_words read`) %>% 
        mutate(`OMT_words read` = as.numeric(`OMT_words read`)) %>% 
        filter(!is.na(`OMT_words read`)) %>% 
        mutate(experiment = '',
               date = '',
               block_condition = '',
               conditionName = 'Reading from pretest.xlsx',
               font = '',
               targetKind = 'reading',
               thresholdParameter = '',
               readingNumberOfQuestions = NA,
               trial = 1,
               log_WPM = log10(`OMT_words read`)) %>% 
        rename(wordPerMin = `OMT_words read`)
    }
    log_debug("reading from pretest.xlsx: ", nrow(reading))
    if ("wordPerMin" %in% names(reading)) {
      if (!"log_WPM" %in% names(reading)) {
        reading$log_WPM <- NA_real_
      }
      reading <- reading %>%
        mutate(
          wordPerMin = suppressWarnings(as.numeric(wordPerMin)),
          log_WPM = suppressWarnings(as.numeric(log_WPM)),
          log_WPM = ifelse(is.na(log_WPM) & !is.na(wordPerMin), log10(wordPerMin), log_WPM)
        ) %>%
        filter(!is.na(wordPerMin), is.finite(wordPerMin), wordPerMin <= maxReadingSpeed)
    }
    
    
    if (nrow(pretest) > 0) {
      reading <- reading %>% 
        mutate(lowerCaseParticipant = tolower(participant)) %>% 
        left_join(select(pretest, Grade, `Skilled reader?`, lowerCaseParticipant), by = 'lowerCaseParticipant') %>% 
        mutate(Grade = ifelse(is.na(Grade), -1, Grade)) %>% 
        filter(!lowerCaseParticipant %in% excludeOrdinary$lowerCaseParticipant) %>% 
        select(-lowerCaseParticipant) %>% 
        mutate(`Skilled reader?` = ifelse(is.na(`Skilled reader?`), 'unkown', `Skilled reader?`))
      if (!'ParticipantCode' %in% names(reading)) {
        reading <- reading %>% mutate(ParticipantCode = participant)
      }
    } else {
      # Use mutate instead of direct assignment to handle empty tibbles
      reading <- reading %>% 
        mutate(ParticipantCode = participant,
               Grade = -1,
               `Skilled reader?` = 'unkown')
    }
    
    
    #### combine all thresholds #####
    
    all_summary <- collect_threshold_summary_list_inputs(summary_list)
    
    # Check if participant column exists before filtering
    if (!"participant" %in% names(all_summary)) {
      # Create empty all_summary with expected structure
      all_summary <- tibble(
        staircaseName = character(), experiment = character(), participant = character(),
        block = integer(), block_condition = character(), conditionName = character(),
        targetKind = character(), font = character(), thresholdParameter = character(),
        questMeanAtEndOfTrialsLoop = numeric(), questSDAtEndOfTrialsLoop = numeric(),
        order = integer()
      )
    } else {
      all_summary <- all_summary %>% 
        filter(!tolower(participant) %in% basicExclude$lowerCaseParticipant) %>% 
        mutate(participant = as.character(participant),
               block_condition = as.character(block_condition))
      if (exists("filter_out_excluded_participants", mode = "function")) {
        all_summary <- filter_out_excluded_participants(
          all_summary, exclude_keys_all
        )
      }
    }
    
    all_summary <- all_summary %>%
      # apply questSD filter
      left_join(NQuestTrials, by = stair_join_keys, relationship = 'many-to-many') %>% 
      filter(questSDAtEndOfTrialsLoop <= maxQuestSD) %>% 
      inner_join(wrongTrials, by = stair_join_keys)

    # Phase, start clock and restart stubs per CSV, before the QUEST tables
    # are split by task, so crowding / RSVP / acuity keep their session.
    stub_idx <- restart_stub_session_indices(data_list)
    clocks <- session_clock_lookup(data_list)
    tag_threshold_sessions <- function(df) {
      df <- attach_session_phase(df, data_list, pretest, persian_status_path)
      if (length(stub_idx) > 0 && "order" %in% names(df)) {
        df <- df %>% filter(!order %in% stub_idx)
      }
      if ("order" %in% names(df) && nrow(clocks) > 0 && !"session_time" %in% names(df)) {
        df <- df %>% left_join(clocks %>% rename(order = session_index), by = "order")
      }
      df
    }
    all_summary <- tag_threshold_sessions(all_summary)
    by_session <- has_longitudinal_phase(all_summary) && "order" %in% names(all_summary)
    session_cols <- if (by_session) c("order", "phase", "session_time", "person_id") else character()
    
    
    if (nrow(pretest) > 0) {
      if ('Include' %in% names(pretest)) {
        all_summary <- all_summary %>% 
          left_join(pretest %>% select(participant, Include), by = 'participant') %>% 
          filter(Include == 'yes')
      }
      
      all_summary <- all_summary %>% 
        mutate(lowerCaseParticipant = tolower(participant)) %>% 
        left_join(select(pretest, Grade, `Skilled reader?`, lowerCaseParticipant), by = 'lowerCaseParticipant') %>% 
        select(-lowerCaseParticipant) %>% 
        mutate(Grade = ifelse(is.na(Grade), -1, Grade), block_condition = as.character(block_condition)) %>% 
        mutate(`Skilled reader?` = ifelse(is.na(`Skilled reader?`), 'unkown', `Skilled reader?`))
      
      
      if (skillFilter == "skilled") {
        all_summary <- all_summary %>% 
          filter(`Skilled reader?` == "TRUE")
      } else if (skillFilter == "unskilled") {
        all_summary <- all_summary %>% 
          filter(`Skilled reader?` == "FALSE")
      }
      
      if (!'ParticipantCode' %in% names(all_summary)) {
        all_summary <- all_summary %>% mutate(ParticipantCode = participant)
      }
    } else {
      all_summary <- all_summary %>% 
        mutate(ParticipantCode = participant,
               Grade = -1,
               `Skilled reader?` = 'unkown')
    }
    
    
    
    #### calculate cut-off start here ####
    
    reading_avg <- reading %>%
      group_by(participant) %>%
      summarize(avg = mean(wordPerMin),
                .groups="drop")
    
    threshold <- ifelse(nrow(reading_avg) != 0, quantile(reading_avg$avg, 0.25, na.rm = T), 0)
    slowest = tibble()
    if (!is.na(threshold) & threshold != 0) {
      slowest = reading_avg %>% filter(avg <= threshold) %>% mutate(participant = tolower(participant)) %>% distinct(participant)
    }
    
    
    
    if (nrow(pretest) > 0 & 'OMT_words read' %in% names(pretest)) {
      pretest <- pretest %>% mutate(wordPerMin = as.numeric(`OMT_words read`))
      threshold <- quantile(pretest$wordPerMin, 0.25, na.rm = T)
      slowest = pretest %>% filter(wordPerMin <= threshold)
    }
    
    if (filterInput == 'slowest' & nrow(slowest) > 0) {
      reading <- reading %>% filter(tolower(participant) %in% tolower(slowest$participant))
      all_summary <- all_summary %>%
        filter(tolower(participant) %in% tolower(slowest$participant))
    } 
    if (filterInput == 'fastest' & nrow(slowest) > 0) {
      reading <- reading%>% filter(!tolower(participant) %in% tolower(slowest$participant))
      all_summary <- all_summary %>%
        filter(!tolower(participant) %in% tolower(slowest$participant))
    }
    
    
    if (ncol(reading) > 1) {
      reading <- reading %>% 
        left_join(age, 
                  by = 'participant',
                  relationship = "many-to-many") %>% 
        filter(!tolower(participant) %in% basicExclude$lowerCaseParticipant)
      if (exists("filter_out_excluded_participants", mode = "function")) {
        reading <- filter_out_excluded_participants(reading, exclude_keys_all)
      }
      if ('Include' %in% names(pretest)) {
        reading <- reading %>% filter(!participant %in% (pretest %>% filter(Include == 'no') %>% select(participant)))
      }
    }
    # After filter, compute reading each block
    reading_each <- reading %>% 
      group_by(font, participant, block_condition, thresholdParameter) %>%
      dplyr::summarize(avg_wordPerMin = 10^(mean(log_WPM, na.rm = T)),
                       .groups = "drop")
    
    eccentricityDeg <- extracted$eccentricityDeg
    if (nrow(eccentricityDeg) > 0) {
      eccentricityDeg <- eccentricityDeg %>% 
        filter(!is.na(targetEccentricityXDeg),
               !is.na(targetEccentricityYDeg)) %>% 
        mutate(targetEccentricityXDeg = as.numeric(targetEccentricityXDeg),
               targetEccentricityYDeg = as.numeric(targetEccentricityYDeg))
    }
    
    all_summary <- all_summary %>%
      mutate(questType = case_when(
        thresholdParameter != "targetSizeDeg" &
          thresholdParameter != 'size' &
          targetKind == "letter" &
          !grepl("practice",conditionName, ignore.case = T) ~ 'crowding',
        targetKind == "rsvpReading" &
          !grepl("practice",conditionName, ignore.case = T) ~ 'RSVP reading',
        thresholdParameter != "targetSizeDeg" &
          thresholdParameter != 'size' &
          targetKind == "repeatedLetters" &
          !grepl("practice",conditionName, ignore.case = T) ~ 'Repeated letters',
        (thresholdParameter == "targetSizeDeg" | thresholdParameter == 'size') &
          targetKind == "letter" &
          !grepl("practice",conditionName, ignore.case = T) ~ 'acuity',
        grepl("practice",conditionName, ignore.case = T) ~ 'practice',
        thresholdParameter == "targetSoundDBSPL" ~ 'Sound',
        .default = 'unknown'
      )) %>% 
      mutate(lowerCaseParticipant = tolower(participant))
    
    if (nrow(pretest) > 0) {
      all_summary <- all_summary %>%
        filter((questType == 'crowding' & !lowerCaseParticipant %in% excludeCrowding$lowerCaseParticipant) |
                 (questType == 'acuity' & !lowerCaseParticipant %in% excludeAcuity$lowerCaseParticipant) | 
                 (questType == 'Repeated letters' & !lowerCaseParticipant %in% excludeRepeated$lowerCaseParticipant) | 
                 questType == 'practice' | 
                 questType == 'RSVP reading') %>% 
        select(-lowerCaseParticipant)
    }
    # Lookups are per CSV; joining them on participant + condition alone
    # copied each staircase once per session of that participant.
    lookup_keys <- c("participant", "conditionName")
    if ("order" %in% names(all_summary) && "session_index" %in% names(eccentricityDeg)) {
      lookup_keys <- c(lookup_keys, "order")
    }
    session_lookup <- function(df) {
      if ("order" %in% lookup_keys && "session_index" %in% names(df)) {
        df %>%
          rename(order = session_index) %>%
          mutate(order = suppressWarnings(as.integer(order))) %>%
          distinct()
      } else {
        df %>% select(-any_of("session_index")) %>% distinct()
      }
    }
    quest <- all_summary %>% 
      select(experiment, participant, block_condition, thresholdParameter, conditionName, font, 
             questMeanAtEndOfTrialsLoop, questSDAtEndOfTrialsLoop, questType, Grade,
             `Skilled reader?`, ParticipantCode, questTrials, NWrongTrial,NCorrectTrial,frac,
             any_of(c("order", "phase", "session_time", "person_id"))
      ) %>% 
      left_join(session_lookup(eccentricityDeg), 
                by = lookup_keys,
                relationship = "many-to-many")
    
    if (nrow(pretest) > 0) {
      quest <- quest %>% 
        filter((targetEccentricityXDeg == 0) | 
                 ( targetEccentricityXDeg != 0 & !tolower(participant) %in% excludePeripheral$lowerCaseParticipant))
    }
    conditionNames = unique(quest$conditionName)
    if (!is.null(conditionNameInput) & length(conditionNameInput) > 0 ) {
      quest <- quest %>% filter(conditionName %in% conditionNameInput)
    } 
    
    quest <- quest %>% 
      mutate(questType = case_when(
        (questType == 'crowding' | questType == 'acuity') & targetEccentricityXDeg == 0 ~ paste('Foveal', questType),
        (questType == 'crowding' | questType == 'acuity') & targetEccentricityXDeg != 0 ~ paste('Peripheral', questType),
        .default = questType
      )) %>% 
      select(-thresholdParameter)
    
    
    targetDurationSecs <- extracted$targetDurationSecs
    
    if (nrow(age) == 0) {
      age <- tibble(participant = character(), age = numeric())
    }
    if ('Age' %in% names(pretest) & nrow(pretest) > 0) {
      if (all(is.na(age$age))) {
        age <- age %>%
          select(participant) %>%
          mutate(lowerCaseParticipant = tolower(participant)) %>% 
          left_join(pretest, by = 'lowerCaseParticipant') %>% 
          rename('age' = 'Age') %>% 
          select(participant, age)
      } else {
        tmp <- pretest %>% mutate(Age_p = Age) %>% select(lowerCaseParticipant, Age_p)
        age <- age %>%
          select(participant, age) %>%
          mutate(lowerCaseParticipant = tolower(participant)) %>% 
          left_join(tmp, by = 'lowerCaseParticipant') %>% 
          mutate(age = ifelse(is.na(Age_p), age, Age_p)) %>% 
          select(participant, age)
      }
    }
    
    age <- distinct(age)
    
    quest <- quest %>%
      left_join(age, 
                by = 'participant',
                relationship = "many-to-many") %>% 
      left_join(session_lookup(targetDurationSecs), by = lookup_keys, relationship = 'many-to-many') %>%
      mutate(targetDurationSec = suppressWarnings(as.numeric(targetDurationSec)))
    
    # Unsummarized QUEST (one row per staircase / block_condition).
    # `quest` below is averaged by conditionName; keep this for plots that
    # need repeats (crowding/acuity-by-participant, Bouma ratio, etc.).
    quest_unsummarized <- quest
    valid_ids <- unique(quest_unsummarized$participant)
    age <- age %>% filter(participant %in% valid_ids)
    
    # Longitudinal studies keep one row per CSV so pre / training / post stay apart.
    quest <- quest %>% 
      group_by(experiment, participant, conditionName, font, questType, age, Grade,
               `Skilled reader?`, targetDurationSec, targetEccentricityXDeg, targetEccentricityYDeg, ParticipantCode,
               across(any_of(session_cols))) %>% 
      summarize(questMeanAtEndOfTrialsLoop = mean(questMeanAtEndOfTrialsLoop, na.rm=T),
                questSDAtEndOfTrialsLoop = mean(questSDAtEndOfTrialsLoop, na.rm=T),
                .groups="drop")
    
    ########################### CROWDING ############################
    crowding <- quest %>% 
      filter(questType == 'Foveal crowding' | 
               questType == 'Peripheral crowding') %>% 
      mutate(log_crowding_distance_deg = questMeanAtEndOfTrialsLoop,
             bouma_factor = 10^(questMeanAtEndOfTrialsLoop)/sqrt(targetEccentricityXDeg^2+targetEccentricityYDeg^2)) %>% 
      select(-questMeanAtEndOfTrialsLoop)
    
    ########################### RSVP READING ############################
    
    rsvp_speed <- quest %>% 
      filter(questType == "RSVP reading") %>% 
      select(experiment, participant, conditionName, questMeanAtEndOfTrialsLoop, questSDAtEndOfTrialsLoop,
             font, Grade, age, `Skilled reader?`, ParticipantCode, targetDurationSec,
             any_of(session_cols)) %>%
      dplyr::rename(log_duration_s_RSVP = questMeanAtEndOfTrialsLoop) %>% 
      mutate(block_avg_log_WPM = log10(60) - log_duration_s_RSVP,
             targetKind = 'rsvpReading') 
    
    
    ################################ REPEAT LETTER #######################################
    repeatedLetters <- quest %>% 
      filter(questType == "Repeated letters") %>% 
      mutate(log_crowding_distance_deg = questMeanAtEndOfTrialsLoop,
             bouma_factor = 10^(questMeanAtEndOfTrialsLoop)/sqrt(targetEccentricityXDeg^2+targetEccentricityYDeg^2)) %>% 
      select(-questMeanAtEndOfTrialsLoop)
    
    #### acuity ####
    acuity <- quest %>% 
      filter(questType == 'Foveal acuity' | questType == 'Peripheral acuity')

    # Attach phrase-group labels (A', B', … H') when present in the raw CSVs.
    phrases <- extracted$phrasesColumnName
    if (!is.null(phrases) && nrow(phrases) > 0 && nrow(acuity) > 0) {
      by_condition <- phrases %>%
        filter(!is.na(conditionName), conditionName != "") %>%
        distinct(participant, conditionName, phrasesColumnName)
      by_participant <- phrases %>%
        group_by(participant) %>%
        summarize(
          phrasesColumnName = {
            vals <- unique(phrasesColumnName[!is.na(phrasesColumnName) & phrasesColumnName != ""])
            if (length(vals) == 1) vals[[1]] else NA_character_
          },
          .groups = "drop"
        ) %>%
        filter(!is.na(phrasesColumnName))

      if (nrow(by_condition) > 0) {
        acuity <- acuity %>%
          left_join(by_condition, by = c("participant", "conditionName"))
      } else {
        acuity <- acuity %>% mutate(phrasesColumnName = NA_character_)
      }
      if (nrow(by_participant) > 0) {
        acuity <- acuity %>%
          left_join(by_participant, by = "participant", suffix = c("", "_p")) %>%
          mutate(
            phrasesColumnName = dplyr::coalesce(phrasesColumnName, phrasesColumnName_p)
          ) %>%
          select(-dplyr::any_of("phrasesColumnName_p"))
      }
    } else if (nrow(acuity) > 0 && !"phrasesColumnName" %in% names(acuity)) {
      acuity <- acuity %>% mutate(phrasesColumnName = NA_character_)
    }

    # Attach pxPerCm + fontBoundingBoxReNominalRect; compute nominal bbox width.
    # Old EasyEyes CSVs need × (pxPerCm*2.54/72) iff Gus's height test says so;
    # see font_bbox_width_re_nominal() in utility.R. Prefer CSV
    # fontBoundingBoxWidthReNominal when already present and finite.
    if (nrow(acuity) > 0) {
      px_tbl <- extracted$pxPerCm
      if (is.null(px_tbl) || nrow(px_tbl) == 0) {
        acuity <- acuity %>% mutate(pxPerCm = NA_real_)
      } else {
        px_tbl <- px_tbl %>%
          group_by(participant) %>%
          summarize(pxPerCm = dplyr::first(pxPerCm[is.finite(pxPerCm) & pxPerCm > 0]), .groups = "drop")
        acuity <- acuity %>%
          left_join(px_tbl, by = "participant")
      }

      bbox_tbl <- extracted$fontBoundingBoxReNominalRect
      if (is.null(bbox_tbl) || nrow(bbox_tbl) == 0) {
        acuity <- acuity %>%
          mutate(
            fontBoundingBoxReNominalRect = NA_character_,
            fontBoundingBoxWidthReNominal = NA_real_,
            fontBoundingBoxHeightReNominal = NA_real_,
            fontXHeightReNominal = NA_real_,
            fontSpacingReNominal = NA_real_
          )
      } else {
        if (!"fontXHeightReNominal" %in% names(bbox_tbl)) {
          bbox_tbl$fontXHeightReNominal <- NA_real_
        }
        if (!"fontSpacingReNominal" %in% names(bbox_tbl)) {
          bbox_tbl$fontSpacingReNominal <- NA_real_
        }
        if (!"fontBoundingBoxHeightReNominal" %in% names(bbox_tbl)) {
          bbox_tbl$fontBoundingBoxHeightReNominal <- NA_real_
        }
        if (!"fontBoundingBoxWidthReNominal" %in% names(bbox_tbl)) {
          bbox_tbl$fontBoundingBoxWidthReNominal <- NA_real_
        }
        bbox_tbl <- bbox_tbl %>%
          group_by(participant, font) %>%
          summarize(
            fontBoundingBoxReNominalRect = dplyr::first(fontBoundingBoxReNominalRect),
            fontXHeightReNominal = {
              vals <- fontXHeightReNominal[is.finite(fontXHeightReNominal) & fontXHeightReNominal > 0]
              if (length(vals)) dplyr::first(vals) else NA_real_
            },
            fontSpacingReNominal = {
              vals <- fontSpacingReNominal[is.finite(fontSpacingReNominal) & fontSpacingReNominal > 0]
              if (length(vals)) dplyr::first(vals) else NA_real_
            },
            fontBoundingBoxHeightReNominal = {
              vals <- fontBoundingBoxHeightReNominal[
                is.finite(fontBoundingBoxHeightReNominal) & fontBoundingBoxHeightReNominal > 0
              ]
              if (length(vals)) dplyr::first(vals) else NA_real_
            },
            fontBoundingBoxWidthReNominal_csv = {
              vals <- fontBoundingBoxWidthReNominal[
                is.finite(fontBoundingBoxWidthReNominal) & fontBoundingBoxWidthReNominal > 0
              ]
              if (length(vals)) dplyr::first(vals) else NA_real_
            },
            .groups = "drop"
          )
        acuity <- acuity %>%
          left_join(bbox_tbl, by = c("participant", "font")) %>%
          mutate(
            fontBoundingBoxWidthReNominal = dplyr::if_else(
              is.finite(fontBoundingBoxWidthReNominal_csv) &
                fontBoundingBoxWidthReNominal_csv > 0,
              fontBoundingBoxWidthReNominal_csv,
              font_bbox_width_re_nominal(
                fontBoundingBoxReNominalRect,
                pxPerCm,
                height_good = fontBoundingBoxHeightReNominal
              )
            )
          ) %>%
          select(-fontBoundingBoxWidthReNominal_csv)
      }
    }

    #### get viewing distance and font size####
    
    viewingdistance <- extracted$viewingdistance
    
    viewing_keys <- c("conditionName", "participant")
    if ("order" %in% names(rsvp_speed) && "session_index" %in% names(viewingdistance)) {
      viewingdistance <- viewingdistance %>%
        rename(order = session_index) %>%
        mutate(order = suppressWarnings(as.integer(order))) %>%
        distinct()
      viewing_keys <- c(viewing_keys, "order")
    } else {
      viewingdistance <- viewingdistance %>% select(-any_of("session_index")) %>% distinct()
    }
    rsvp_speed <- rsvp_speed %>% 
      left_join(viewingdistance, by = viewing_keys, relationship = 'many-to-many')
    
    nQs <- if ("readingNumberOfQuestions" %in% names(reading) && nrow(reading) > 0) {
      as.numeric(reading$readingNumberOfQuestions[1])
    } else {
      NA_real_
    }
    
    ################################ READING RETENTION #######################################
    
    reading <- apply_reading_accuracy_from_chunks(reading, extracted$reading_questions, nQs)
    
    fluency <- extracted$fluency
    if (nrow(fluency) > 0) {
      fluency <- fluency %>% 
        group_by(participant) %>% 
        summarize(accuracy = mean(questionAndAnswerResponse == questionAndAnswerCorrectAnswer),
                  .groups="drop")
    } else {
      fluency <- tibble(participant = character(), accuracy = numeric())
    }
    
    if ('Grade' %in% names(pretest)) {
      age <- age %>%
        mutate(lowerCaseParticipant = tolower(participant)) %>% 
        left_join(select(pretest, Grade, lowerCaseParticipant), by = 'lowerCaseParticipant')
    } else {
      # Use mutate instead of direct assignment to handle empty tibbles
      age <- age %>% mutate(Grade = NA_real_)
    }
    
    log_info("Threshold data: quest=", nrow(quest), " reading=", nrow(reading),
             " crowding=", nrow(crowding), " rsvp=", nrow(rsvp_speed),
             " acuity=", nrow(acuity), " repeatedLetters=", nrow(repeatedLetters),
             " age=", nrow(age))
    
    
    
    #### beauty and comfort ####

    QA <- extracted$QA
    if (!"participant" %in% names(QA)) {
      QA <- empty_qa()
    }
    cq_console("extracted QA rows=", nrow(QA))
    if (nrow(QA) > 0) {
      shuffle_vals <- unique(as.character(QA$blockShuffleGroups2))
      shuffle_vals <- shuffle_vals[!is.na(shuffle_vals) & nzchar(shuffle_vals)]
      nick_n <- QA %>%
        mutate(nick = str_trim(as.character(questionAndAnswerNickname))) %>%
        summarize(
          cq = sum(grepl("^CQ", nick, ignore.case = TRUE)),
          cmfrt = sum(grepl("^CMFRT", nick, ignore.case = TRUE)),
          other = n() - cq - cmfrt
        )
      cq_console(
        "QA nicknames: CQ=", nick_n$cq,
        " CMFRT=", nick_n$cmfrt,
        " other=", nick_n$other
      )
      if (length(shuffle_vals) > 0) {
        cq_console("blockShuffleGroups2 values: ", paste(head(shuffle_vals, 12), collapse = ", "))
      } else {
        cq_console("blockShuffleGroups2 is blank/NA on all QA rows")
      }
      QA <- QA %>%
        arrange(experiment, participant, block, block_condition)
    }
    
    # write.csv(QA %>% filter(questionAndAnswerCorrectAnswer != "",
    #                                   !is.na(questionAndAnswerCorrectAnswer)),
    #           'QA.csv')
    #### short ruler filter (IDs computed once upstream from summary_table) ####
    if (is.null(sessions_summary)) {
      sessions_summary <- generate_summary_table(data_list, stairs, pretest, prolific)
    }
    if (is.null(shortRulerParticipantIDs)) {
      shortRulerParticipantIDs <- character()
    }
    shortRuler <- tibble(PavloviaParticipantID = shortRulerParticipantIDs)
    
    if (nrow(pretest) > 0) {
      if (!'Grade' %in% names(pretest)) {
        pretest$Grade = -1
      }
      if (!'Skilled reader?' %in% names(pretest)) {
        pretest$`Skilled reader?` = 'unkown'
      }
      pretest <- pretest %>%
        mutate(lowerCaseParticipant = tolower(participant))
      if ('Exclude?' %in% names(pretest)) {
        basicExclude <-pretest %>% 
          filter(`Exclude?` == TRUE)
      } else {
        basicExclude <- tibble(participant = '')
      }
    } else {
      basicExclude <- tibble(participant = '')
    }
    
    short_ruler_ids <- shortRuler$PavloviaParticipantID
    reading <- filter_out_short_ruler(reading, short_ruler_ids)
    crowding <- filter_out_short_ruler(crowding, short_ruler_ids)
    rsvp <- filter_out_short_ruler(rsvp_speed, short_ruler_ids)
    # fluency <- filter_out_short_ruler(fluency, short_ruler_ids)
    acuity <- filter_out_short_ruler(acuity, short_ruler_ids)
    repeatedLetters <- filter_out_short_ruler(repeatedLetters, short_ruler_ids)
    quest <- filter_out_short_ruler(quest, short_ruler_ids)
    quest_unsummarized <- filter_out_short_ruler(quest_unsummarized, short_ruler_ids)
    age <- filter_out_short_ruler(age, short_ruler_ids)
    # threshold <- filter_out_short_ruler(threshold, short_ruler_ids)
    # threshold_each <- filter_out_short_ruler(threshold_each, short_ruler_ids)
    all_summary <- filter_out_short_ruler(all_summary, short_ruler_ids)
    QA <- filter_out_short_ruler(QA, short_ruler_ids)

    # Apply Persian status + pretest Exclude to QA/ratings and any tables that
    # were derived before ParticipantCode joins (covers all Plots outputs).
    if (exists("filter_out_excluded_participants", mode = "function") &&
        length(exclude_keys_all) > 0) {
      reading <- filter_out_excluded_participants(reading, exclude_keys_all)
      crowding <- filter_out_excluded_participants(crowding, exclude_keys_all)
      rsvp_speed <- filter_out_excluded_participants(rsvp, exclude_keys_all)
      rsvp <- rsvp_speed
      acuity <- filter_out_excluded_participants(acuity, exclude_keys_all)
      repeatedLetters <- filter_out_excluded_participants(
        repeatedLetters, exclude_keys_all
      )
      quest <- filter_out_excluded_participants(quest, exclude_keys_all)
      quest_unsummarized <- filter_out_excluded_participants(
        quest_unsummarized, exclude_keys_all
      )
      age <- filter_out_excluded_participants(age, exclude_keys_all)
      all_summary <- filter_out_excluded_participants(all_summary, exclude_keys_all)
      QA <- filter_out_excluded_participants(QA, exclude_keys_all)
    }
    
    #### Generate ratings summary stat table ####
    # Exclude the "readin5" shuffle-group typo from ratings only — not from
    # comprehension scoring. dplyr::filter(!x=="readin5") also dropped NA rows,
    # which wiped QA when shuffle group was blank.

    ratings_raw <- QA %>%
      filter(
        is.na(blockShuffleGroups2) |
          as.character(blockShuffleGroups2) != "readin5"
      ) %>%
      select(-c(questionAndAnswerQuestion,questionAndAnswerCorrectAnswer)) %>% 
      mutate(questionAndAnswerResponse = as.numeric(arabic_to_western(questionAndAnswerResponse))) %>% 
      filter(!is.na(questionAndAnswerResponse)) %>% 
      mutate(type =  case_when(substr(questionAndAnswerNickname, 1, 5) == "CMFRT" ~ "CMFRT",
                               grepl('bty', tolower(questionAndAnswerNickname)) &
                                 toupper(questionAndAnswerNickname) != "BTYSFL" ~ "BTY",
                               grepl('familiarity|^fmlrty$', tolower(questionAndAnswerNickname)) ~ "FAMILIARITY",
                               .default = "")) 

    comfort <- ratings_raw %>% 
      filter(type == "CMFRT") %>% 
      mutate(font = case_when(questionAndAnswerNickname=="CMFRTAlAwwal" ~"Al-Awwal-Regular.ttf",
                               questionAndAnswerNickname=="CMFRTmajalla" ~"majalla.ttf",
                               questionAndAnswerNickname=="CMFRTAmareddine" ~"SaudiTextv1-Regular.otf",
                               questionAndAnswerNickname=="CMFRTMakdessi" ~"SaudiTextv2-Regular.otf",
                               questionAndAnswerNickname=="CMFRTKafa" ~"SaudiTextv3-Regular.otf",
                               questionAndAnswerNickname=="CMFRTSaudi" ~"Saudi-Regular.ttf",
                               questionAndAnswerNickname=="CMFRTB-Nazanin" ~ "B-NAZANIN.TTF",
                               questionAndAnswerNickname=="CMFRT-Nazanin" ~ "B-NAZANIN.TTF",
                               questionAndAnswerNickname=="CMFRT-Titr" ~ "Titr.bold.woff2",
                               questionAndAnswerNickname=="CMFRT-Kalameh" ~ "Kalameh-Regular.ttf",
                               questionAndAnswerNickname=="CMFRT-IranNastaliq" ~ "IranNastaliq.ttf",
                               questionAndAnswerNickname=="CMFRT-Moalla" ~ "Moalla.ttf",
                               questionAndAnswerNickname=="CMFRT-MJ_Hoor" ~ "Mj_Hoor_0.ttf",
                               questionAndAnswerNickname=="CMFRT-Mj_Hoor" ~ "Mj_Hoor_0.ttf",
                               questionAndAnswerNickname=="CMFRTSaudiTextv1" ~"SaudiTextv1-Regular.otf",
                               questionAndAnswerNickname=="CMFRTSaudiTextv2" ~"SaudiTextv2-Regular.otf",
                               questionAndAnswerNickname=="CMFRTSaudiTextv3" ~"SaudiTextv3-Regular.otf",
                               TRUE ~ questionAndAnswerNickname  # fallback for any unmatched cases
                               ))
    
    beauty <- ratings_raw %>% 
      filter(type == "BTY") %>% 
      mutate(font = case_when(conditionName=="beauty-Al-Awwal" ~"Al-Awwal-Regular.ttf",
                       conditionName=="beauty-majalla" ~"majalla.ttf",
                       conditionName=="beauty-Saudi" ~"Saudi-Regular.ttf",
                       conditionName=="beauty-Nazanin" ~"B-NAZANIN.TTF",
                       conditionName=="beauty-Titr" ~ "Titr.bold.woff2",
                       conditionName=="beauty-Kalameh" ~ "Kalameh-Regular.ttf",
                       conditionName=="beauty-IranNastaliq" ~ "IranNastaliq.ttf",
                       conditionName=="beauty-Moalla" ~ "Moalla.ttf",
                       conditionName=="beauty-MJ_Hoor" ~ "Mj_Hoor_0.ttf",
                       conditionName=="beauty-SaudiTextv1" ~"SaudiTextv1-Regular.otf",
                       conditionName=="beauty-SaudiTextv2" ~"SaudiTextv2-Regular.otf",
                       conditionName=="beauty-SaudiTextv3" ~"SaudiTextv3-Regular.otf",
                       TRUE ~ conditionName  # fallback for any unmatched cases
      ))
    
    familiarity <- ratings_raw %>% 
      filter(type == "FAMILIARITY") %>% 
      mutate(font = case_when(
        conditionName=="beauty-Al-Awwal" ~ "Al-Awwal-Regular.ttf",
        conditionName=="beauty-majalla" ~ "majalla.ttf",
        conditionName=="beauty-Saudi" ~ "Saudi-Regular.ttf",
        conditionName=="beauty-Nazanin" ~ "B-NAZANIN.TTF",
        conditionName=="beauty-Titr" ~ "Titr.bold.woff2",
        conditionName=="beauty-Kalameh" ~ "Kalameh-Regular.ttf",
        conditionName=="beauty-IranNastaliq" ~ "IranNastaliq.ttf",
        conditionName=="beauty-Moalla" ~ "Moalla.ttf",
        conditionName=="beauty-MJ_Hoor" ~ "Mj_Hoor_0.ttf",
        conditionName=="beauty-SaudiTextv1" ~ "SaudiTextv1-Regular.otf",
        conditionName=="beauty-SaudiTextv2" ~ "SaudiTextv2-Regular.otf",
        conditionName=="beauty-SaudiTextv3" ~ "SaudiTextv3-Regular.otf",
        TRUE ~ conditionName
      ))

    comfort <- comfort %>% mutate(font = comparison_rating_font(font))
    beauty <- beauty %>% mutate(font = comparison_rating_font(font))
    familiarity <- familiarity %>% mutate(font = comparison_rating_font(font))
    if (by_session) {
      tag_rating_sessions <- function(df) {
        if (!"session_index" %in% names(df)) return(df)
        df <- attach_session_phase(df, data_list, pretest, persian_status_path)
        if (length(stub_idx) > 0) df <- df %>% filter(!session_index %in% stub_idx)
        df
      }
      comfort <- tag_rating_sessions(comfort)
      beauty <- tag_rating_sessions(beauty)
      familiarity <- tag_rating_sessions(familiarity)
    }

    ratings <- rbind(comfort,beauty,familiarity) %>% 
      group_by(type,font) %>% 
      summarize(N = n(),
                Mean = mean(questionAndAnswerResponse,na.rm = T),
                SD = sd(questionAndAnswerResponse, na.rm = T))
    
    # Append ratings rows to all_summary so they flow into threshold_all/threshold_summary
    # Mapping rule:
    # - questionAndAnswerResponse -> questMeanAtEndOfTrialsLoop
    # - targetKind = "Ratings"
    # - thresholdParameter = "Comfort" / "Beauty" / "Familiarity"
    # - if conditionName == "", use questionAndAnswerNickname
    ratings_for_all_summary <- bind_rows(
      comfort %>% mutate(thresholdParameter = "Comfort"),
      beauty %>% mutate(thresholdParameter = "Beauty"),
      familiarity %>% mutate(thresholdParameter = "Familiarity")
    ) %>%
      mutate(
        conditionName = ifelse(is.na(conditionName) | conditionName == "", questionAndAnswerNickname, conditionName),
        questMeanAtEndOfTrialsLoop = as.numeric(questionAndAnswerResponse),
        targetKind = "Ratings",
        questSDAtEndOfTrialsLoop = NA_real_
      ) %>%
      # Keep ratings aligned with currently valid participants in all_summary
      filter(participant %in% all_summary$participant)

    if ("session_index" %in% names(ratings_for_all_summary)) {
      ratings_for_all_summary <- ratings_for_all_summary %>%
        mutate(order = as.integer(session_index)) %>%
        select(-session_index)
      ratings_for_all_summary <- tag_threshold_sessions(ratings_for_all_summary)
    }

    # Ensure ratings_for_all_summary has the same schema as all_summary
    missing_cols <- setdiff(names(all_summary), names(ratings_for_all_summary))
    if (length(missing_cols) > 0) {
      for (col_name in missing_cols) {
        ratings_for_all_summary <- ratings_for_all_summary %>% mutate(!!col_name := NA)
      }
    }
    extra_cols <- setdiff(names(ratings_for_all_summary), names(all_summary))
    if (length(extra_cols) > 0) {
      ratings_for_all_summary <- ratings_for_all_summary %>% select(-all_of(extra_cols))
    }
    ratings_for_all_summary <- ratings_for_all_summary %>% select(all_of(names(all_summary)))
    
    if (nrow(ratings_for_all_summary) > 0) {
      all_summary <- bind_rows(all_summary, ratings_for_all_summary)
    }

    phase_in_summary <- has_longitudinal_phase(all_summary)

    # questMeanAtEndOfTrialsLoop is log10, so the mean is a geometric mean.
    # Average inside one CSV. The across-person table then averages those
    # CSV values, so two sessions on one day count as one person.
    quest_rolled <- quest_means_by_csv(all_summary, phase_in_summary)
    threshold_sessions <- quest_rolled$each
    threshold_all <- quest_rolled$person

    summary_group <- c("conditionName", "experiment", "parameter")
    if ("phase" %in% names(threshold_all) && any(nzchar(threshold_all$phase))) {
      summary_group <- c("phase", summary_group)
    }
    threshold_summary <- threshold_all %>%
      mutate(variance = sd^2) %>%
      group_by(across(all_of(summary_group))) %>%
      dplyr::summarize(
        m = mean(pm, na.rm = T),
        `se across participants` = sd(pm, na.rm = T) / sqrt(n()),
        `sd across participants` = sd(pm, na.rm = T),
        `sd across repetitions` = sqrt(mean(variance, na.rm = T)),
        N = n(),
        .groups = "drop")
    

    # Calculate and apply reading comprehension accuracy.
    # QA in block N is attached to ordinary reading in block N-1.
    # Comfort/beauty/comments (no correct answer) are excluded from the score.
    comprehension_filtered <- apply_reading_comprehension_filter(reading, QA, minCQAccuracy)
    reading <- comprehension_filtered$reading
    reading_pre <- comprehension_filtered$reading_pre

    
    # Ordinary-reading speed is linear words/min. Geometric-mean the pages
    # inside one CSV. The across-person table then geometric-means those
    # CSV speeds, so two sessions count as one person.
    reading <- attach_session_phase(
      reading, data_list, pretest, persian_status_path
    )
    if (length(stub_idx) > 0 && "session_index" %in% names(reading)) {
      reading <- reading %>% filter(!session_index %in% stub_idx)
    }
    if ("session_index" %in% names(reading) && nrow(clocks) > 0) {
      reading <- reading %>% left_join(clocks, by = "session_index")
    }
    wpm_rolled <- reading_wpm_by_csv(reading)
    wpm_sessions <- wpm_rolled$each
    wpm_all <- wpm_rolled$person

    wpm_summary_group <- c("conditionName", "experiment")
    if ("phase" %in% names(wpm_all) && any(nzchar(wpm_all$phase))) {
      wpm_summary_group <- c("phase", wpm_summary_group)
    }
    wpm_summary <- wpm_all %>%
      group_by(across(all_of(wpm_summary_group))) %>%
      dplyr::summarize(
        log_mean = mean(log(pm), na.rm = TRUE),
        log_sd = stats::sd(log(pm), na.rm = TRUE),
        n = dplyr::n(),
        rep_log_sd = sqrt(mean(log_var, na.rm = TRUE)),
        .groups = "drop") %>%
      mutate(
        m = exp(log_mean),
        `se across participants` = m * log_sd / sqrt(n),
        `sd across participants` = m * log_sd,
        `sd across repetitions` = m * rep_log_sd,
        N = n,
        parameter = "word per minute",
        conditionName = as.character(conditionName)
      ) %>%
      select(-log_mean, -log_sd, -n, -rep_log_sd)
    
    
    df <- df %>%
      rename(participantID = ParticipantCode) %>% 
      distinct(participant,participantID )
    
    if ("phase" %in% names(threshold_all) && !"phase" %in% names(wpm_all)) {
      wpm_all$phase <- ""
    }
    if ("phase" %in% names(wpm_all) && !"phase" %in% names(threshold_all)) {
      threshold_all$phase <- ""
    }
    if ("phase" %in% names(threshold_summary) && !"phase" %in% names(wpm_summary)) {
      wpm_summary$phase <- ""
    }
    if ("phase" %in% names(wpm_summary) && !"phase" %in% names(threshold_summary)) {
      threshold_summary$phase <- ""
    }
    if ("phase" %in% names(threshold_sessions) && !"phase" %in% names(wpm_sessions)) {
      wpm_sessions$phase <- ""
    }
    if ("phase" %in% names(wpm_sessions) && !"phase" %in% names(threshold_sessions)) {
      threshold_sessions$phase <- ""
    }

    each_bind_cols <- c(
      "experiment", "participant", "conditionName", "parameter", "pm", "sd"
    )
    if ("phase" %in% names(threshold_sessions) || "phase" %in% names(wpm_sessions)) {
      each_bind_cols <- c("phase", each_bind_cols)
    }
    if ("session_time" %in% names(threshold_sessions) ||
        "session_time" %in% names(wpm_sessions)) {
      each_bind_cols <- c(each_bind_cols, "session_time")
    }
    threshold_each <- dplyr::bind_rows(
      threshold_sessions %>% select(any_of(each_bind_cols)),
      wpm_sessions %>% select(any_of(each_bind_cols))
    ) %>%
      mutate(m = round(pm, 3),
             sd = round(sd, 3)) %>%
      left_join(age,
                by = 'participant',
                relationship = "many-to-many") %>%
      left_join(df,
                by = 'participant',
                relationship = "many-to-many") %>%
      mutate(Grade = ifelse(is.na(Grade), -1, Grade)) %>%
      rename(pavloviaSessionID = participant)
    each_cols <- c(
      "experiment", "pavloviaSessionID", "participantID", "age", "Grade",
      "conditionName", "m", "sd", "parameter"
    )
    if ("phase" %in% names(threshold_each) && any(nzchar(na.omit(threshold_each$phase)))) {
      each_cols <- c("experiment", "phase", each_cols[-1])
    }
    if ("session_time" %in% names(threshold_each) &&
        any(nzchar(na.omit(threshold_each$session_time)))) {
      after <- if ("phase" %in% each_cols) match("phase", each_cols) else 1L
      each_cols <- append(each_cols, "session_time", after = after)
    }
    threshold_each <- threshold_each %>% select(all_of(each_cols))

    summary_bind_cols <- c(
      "experiment", "conditionName", "m", "se across participants",
      "sd across participants", "sd across repetitions", "N", "parameter"
    )
    if ("phase" %in% names(threshold_summary) || "phase" %in% names(wpm_summary)) {
      summary_bind_cols <- c("phase", summary_bind_cols)
    }
    threshold <- dplyr::bind_rows(
      threshold_summary %>% select(any_of(summary_bind_cols)),
      wpm_summary %>% select(any_of(summary_bind_cols))
    ) %>%
      mutate(m = round(m, 3),
             `se across participants` = round(`se across participants`, 3),
             `sd across participants` = round(`sd across participants`, 3),
             `sd across repetitions` = round(`sd across repetitions`, 3))
    summary_cols <- c(
      "experiment", "conditionName", "m", "se across participants",
      "sd across participants", "sd across repetitions", "N", "parameter"
    )
    if ("phase" %in% names(threshold) && any(nzchar(na.omit(threshold$phase)))) {
      summary_cols <- c("experiment", "phase", summary_cols[-1])
    }
    threshold <- threshold %>% select(all_of(summary_cols))
    
    all_summary_ratings <- all_summary %>% filter(targetKind == "Ratings")
    all_summary <- all_summary %>% filter(targetKind != "Ratings" | is.na(targetKind))

    if (nrow(all_summary_ratings) > 0) {
      # Longitudinal: each row gets the ratings of its own CSV (NA in training).
      rating_keys <- c("participant", "font")
      if (by_session && "order" %in% names(all_summary_ratings)) {
        rating_keys <- c(rating_keys, "order")
      }
      ratings_wide <- all_summary_ratings %>%
        select(all_of(c(rating_keys, "thresholdParameter", "questMeanAtEndOfTrialsLoop"))) %>%
        tidyr::pivot_wider(
          names_from = thresholdParameter,
          values_from = questMeanAtEndOfTrialsLoop,
          values_fn = mean
        )
      all_summary <- all_summary %>%
        left_join(ratings_wide, by = rating_keys)
    }
    for (col in c("Comfort", "Beauty", "Familiarity")) {
      if (!col %in% names(all_summary)) {
        all_summary <- all_summary %>% mutate(!!col := NA_real_)
      }
    }

    all_summary <- all_summary %>% 
      select(-Grade) %>% 
      left_join(df,
                by = 'participant',
                relationship = "many-to-many") %>% 
      left_join(age, 
                by = 'participant',
                relationship = "many-to-many") %>% 
      rename(pavloviaSessionID = participant,
             TrialsSentToQuest = questTrials) %>% 
      mutate(condition = ifelse(length(str_split(block_condition,'_')) == 0,
                                NA,
                                str_split(block_condition,'_')[[1]][2])) %>% 
      select(any_of(c(
        "experiment", "phase", "session_time", "pavloviaSessionID", "participantID",
        "age", "Grade", "conditionName", "block", "condition",
        "targetKind", "font", "questMeanAtEndOfTrialsLoop",
        "questSDAtEndOfTrialsLoop", "TrialsSentToQuest", "badTrials",
        "Comfort", "Beauty", "Familiarity"
      )))

    log_info("generate_threshold complete")
    return(list(reading = reading, 
                crowding = crowding,
                rsvp = rsvp_speed,
                fluency = fluency,
                acuity = acuity,
                repeatedLetters = repeatedLetters,
                quest = quest, # threshold averaged by participant, conditionName
                quest_unsummarized = quest_unsummarized, # one row per staircase
                age = age,
                conditionNames = conditionNames,
                threshold = threshold, 
                threshold_each = threshold_each, 
                all_summary = all_summary,
                ratings = ratings,
                comfort = comfort,
                beauty = beauty,
                familiarity = familiarity,
                QA = if ("block" %in% names(QA)) QA %>% select(-block) else QA,
                reading_pre = reading_pre
    ))
  }
