# ColorRsvp / Legge relative-transparency plots.
# A staircase is classified from the CSV parameters, not from block number
# or from the wording of a particular experiment:
#   thresholdParameter fontTransparency + targetKind rsvpReading
#     → transparency threshold = 10^questMean
#   thresholdParameter targetDurationSec + targetKind rsvpReading
#     → reading speed at the fontTransparency value recorded on that condition
# Color comes from fontColorRGBA / fontColorName (UniqueYellowEq, or an RGB
# triple). conditionName is only a fallback, including to skip "practice".
# Normalized transparency = actual / threshold (linear).
# Multi-archive (same people): geometric mean per Prolific ID × color
# (× actual transparency for speed).

# Display / factor order: White, Black, Blue, Red, Green, Yellow.
# White is drawn as an empty black circle (not a filled gray disk).
color_rsvp_text_colors <- c(
  White = "#000000",
  Black = "#000000",
  Blue = "#377EB8",
  Red = "#E41A1C",
  Green = "#4DAF4A",
  Yellow = "#E69F00"
)

# Shape used for White in the color legend / White points (empty circle).
color_rsvp_white_shape <- 1L

color_rsvp_color_levels <- names(color_rsvp_text_colors)

color_rsvp_participant_shapes <- c(
  16, 17, 15, 18, 3, 4, 8, 10, 0, 1, 2, 5, 6, 7, 9, 11, 12, 13, 14,
  19, 20, 21, 22, 23, 24, 25
)

# Known words, longest-first so "yellow" is not a problem and "gray"/"grey" agree.
color_rsvp_color_words <- c(
  "White", "Black", "Yellow", "Green", "Blue", "Red",
  "Orange", "Purple", "Cyan", "Magenta", "Brown", "Pink", "Gray", "Grey"
)

color_rsvp_name_from_text <- function(x) {
  x <- as.character(x)
  out <- rep(NA_character_, length(x))
  known <- !is.na(x) & nzchar(trimws(x))
  for (w in color_rsvp_color_words) {
    hit <- known & is.na(out) & grepl(w, x, ignore.case = TRUE)
    out[hit] <- if (tolower(w) == "grey") "Gray" else tools::toTitleCase(tolower(w))
  }
  out
}

# UniqueYellowEq, "0, 0, 0, 1", or "0.5819, 0, 0, 1".
color_rsvp_name_from_rgba <- function(x) {
  x <- trimws(as.character(x))
  out <- color_rsvp_name_from_text(x)
  need <- is.na(out) & !is.na(x) & nzchar(x) & grepl("[0-9]", x)
  if (!any(need)) return(out)
  parts <- strsplit(gsub("[[:space:]]+", "", x[need]), ",", fixed = FALSE)
  parsed <- vapply(parts, function(p) {
    v <- suppressWarnings(as.numeric(p))
    if (length(v) < 3 || any(!is.finite(v[1:3]))) return(NA_character_)
    r <- v[[1]]
    g <- v[[2]]
    b <- v[[3]]
    if (r >= 0.85 && g >= 0.85 && b >= 0.85) return("White")
    if (r <= 0.08 && g <= 0.08 && b <= 0.08) return("Black")
    if (r > 0.2 && g > 0.2 && b < 0.5 * min(r, g)) return("Yellow")
    if (g > 0.2 && b > 0.2 && r < 0.5 * min(g, b)) return("Cyan")
    if (r > 0.2 && b > 0.2 && g < 0.5 * min(r, b)) return("Magenta")
    c("Red", "Green", "Blue")[[which.max(c(r, g, b))]]
  }, character(1))
  out[need] <- parsed
  out
}

# CSV color fields first. conditionName only when those fields are empty.
color_rsvp_color_from_fields <- function(font_color_name = NULL,
                                          font_color_rgba = NULL,
                                          condition_name = NULL) {
  n <- max(
    length(font_color_name),
    length(font_color_rgba),
    length(condition_name),
    1L
  )
  blank <- rep(NA_character_, n)
  from_name <- if (is.null(font_color_name)) blank else color_rsvp_name_from_text(font_color_name)
  from_rgba <- if (is.null(font_color_rgba)) blank else color_rsvp_name_from_rgba(font_color_rgba)
  from_cond <- if (is.null(condition_name)) blank else color_rsvp_name_from_text(condition_name)
  dplyr::coalesce(from_name, from_rgba, from_cond)
}

parse_color_rsvp_text_color <- function(condition_name) {
  color_rsvp_name_from_text(condition_name)
}

# Levels actually present, known colors first, then any new name.
color_rsvp_present_levels <- function(x) {
  present <- unique(as.character(x))
  present <- present[!is.na(present) & nzchar(present)]
  known <- intersect(names(color_rsvp_text_colors), present)
  extra <- sort(setdiff(present, names(color_rsvp_text_colors)))
  c(known, extra)
}

color_rsvp_palette <- function(levels) {
  extra <- setdiff(levels, names(color_rsvp_text_colors))
  extra_cols <- if (length(extra) == 0) {
    character()
  } else {
    stats::setNames(
      grDevices::hcl(
        h = seq(15, 345, length.out = length(extra)),
        c = 70,
        l = 50
      ),
      extra
    )
  }
  c(color_rsvp_text_colors, extra_cols)[levels]
}

color_rsvp_apply_color_factor <- function(d) {
  levs <- color_rsvp_present_levels(d$text_color)
  d$text_color <- factor(as.character(d$text_color), levels = levs)
  attr(d, "color_levels") <- levs
  d
}

# Stable ID across retests (nicknames change between ColorRsvp17 and 21).
color_rsvp_prolific_id_from_df <- function(df, ends = NULL) {
  cols <- c(
    "ProlificParticipantID", "prolificParticipantID",
    "Prolific ID", "prolific_id"
  )
  for (col in cols) {
    for (src in list(ends, df)) {
      if (is.null(src) || !is.data.frame(src) || !col %in% names(src)) next
      vals <- trimws(as.character(src[[col]]))
      vals <- vals[
        !is.na(vals) & nzchar(vals) &
          !tolower(vals) %in% c("undefined", "na", "null", "none")
      ]
      if (length(vals) >= 1) return(vals[[1]])
    }
  }
  NA_character_
}

# Stable person key across retests: Prolific ID when present, else Pavlovia nickname.
color_rsvp_person_key <- function(prolific_id, participant) {
  pid <- trimws(as.character(prolific_id))
  nick <- as.character(participant)
  dplyr::if_else(
    !is.na(pid) & nzchar(pid),
    pid,
    nick
  )
}

# Legend / point label: first 6 chars of Prolific ID + ellipsis (else full nickname).
color_rsvp_person_label <- function(prolific_id, participant, n_chars = 6L) {
  pid <- trimws(as.character(prolific_id))
  nick <- as.character(participant)
  n_chars <- as.integer(n_chars)[1]
  dplyr::if_else(
    !is.na(pid) & nzchar(pid),
    paste0(substr(pid, 1L, n_chars), "\u2026"),
    nick
  )
}

# Attach person_id (join/count key) + participant display label (legend).
color_rsvp_tag_persons <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(d)
  if (!"prolific_id" %in% names(d)) d$prolific_id <- NA_character_
  if (!"participant" %in% names(d)) d$participant <- NA_character_
  d %>%
    dplyr::mutate(
      person_id = color_rsvp_person_key(prolific_id, participant),
      participant = color_rsvp_person_label(prolific_id, participant)
    )
}

# Geo-mean repeated sessions for the same person × condition.
# Matching key: Prolific ID when present, else Pavlovia nickname.
color_rsvp_geomean_across_sessions <- function(d,
                                                 value_col,
                                                 group_cols,
                                                 extra_keep = character()) {
  if (is.null(d) || nrow(d) == 0) return(d)
  if (!value_col %in% names(d)) return(d)
  need <- c("participant", group_cols, value_col)
  if (!all(need %in% names(d))) return(d)

  d <- d %>%
    dplyr::mutate(
      prolific_id = if ("prolific_id" %in% names(.)) {
        as.character(prolific_id)
      } else {
        NA_character_
      },
      session_key = color_rsvp_person_key(prolific_id, participant)
    )

  keep_extra <- intersect(extra_keep, names(d))
  value_sym <- rlang::sym(value_col)
  d %>%
    dplyr::group_by(session_key, dplyr::across(dplyr::all_of(group_cols))) %>%
    dplyr::summarize(
      # Keep a Pavlovia nickname for fallback labeling only.
      participant = sort(unique(as.character(participant)))[[1]],
      prolific_id = {
        ids <- unique(prolific_id[!is.na(prolific_id) & nzchar(trimws(prolific_id))])
        if (length(ids) >= 1) ids[[1]] else NA_character_
      },
      !!value_sym := exp(mean(log(!!value_sym), na.rm = TRUE)),
      dplyr::across(
        dplyr::all_of(keep_extra),
        ~ dplyr::first(.x)
      ),
      n_sessions = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::select(-session_key) %>%
    color_rsvp_tag_persons()
}

parse_color_rsvp_actual_transparency <- function(condition_name,
                                                  font_transparency = NULL,
                                                  block = NULL) {
  nm <- as.character(condition_name)
  out <- suppressWarnings(as.numeric(font_transparency))
  if (is.null(out) || length(out) != length(nm)) {
    out <- rep(NA_real_, length(nm))
  }

  # The fontTransparency column is the level on a speed condition.
  # Fall back to a number written in the condition name when that column is empty.
  is_level <- !grepl("threshold", nm, ignore.case = TRUE)
  nums <- sub(
    "(?i).*?([0-9]*\\.?[0-9]+)\\s*fontTransparency.*",
    "\\1",
    nm,
    perl = TRUE
  )
  parsed <- suppressWarnings(as.numeric(ifelse(nums == nm, NA_character_, nums)))
  from_name <- ifelse(is_level & is.finite(parsed), parsed, NA_real_)
  dplyr::coalesce(out, from_name)
}

# One quest-end row per block_condition from a session file.
color_rsvp_session_quest_ends <- function(df, sm = NULL) {
  src <- if (!is.null(sm) && is.data.frame(sm) && nrow(sm) > 0) sm else df
  if (is.null(src) || !is.data.frame(src) || nrow(src) < 1) return(NULL)
  if (!all(c("conditionName", "questMeanAtEndOfTrialsLoop") %in% names(src))) {
    return(NULL)
  }

  ends <- src %>%
    dplyr::mutate(
      questMeanAtEndOfTrialsLoop = suppressWarnings(
        as.numeric(questMeanAtEndOfTrialsLoop)
      )
    ) %>%
    dplyr::filter(is.finite(questMeanAtEndOfTrialsLoop))
  if (nrow(ends) == 0) return(NULL)

  # Fill sparse end-of-loop fields from earlier trials in the same condition.
  if (!is.null(df) && is.data.frame(df) && nrow(df) > 0) {
    fill_cols <- intersect(
      c(
        "thresholdParameter", "fontTransparency", "fontColorRGBA",
        "fontColorName", "actualFontTransparency", "block", "block_condition",
        "participant"
      ),
      names(df)
    )
    key <- if ("block_condition" %in% names(ends) &&
                "block_condition" %in% names(df)) {
      "block_condition"
    } else if ("conditionName" %in% names(df)) {
      "conditionName"
    } else {
      NULL
    }
    if (!is.null(key) && length(fill_cols) > 0) {
      donors <- df %>%
        dplyr::group_by(.data[[key]]) %>%
        dplyr::summarize(
          dplyr::across(
            dplyr::all_of(setdiff(fill_cols, key)),
            ~ {
              vals <- as.character(.x)
              vals <- vals[!is.na(vals) & nzchar(trimws(vals))]
              if (length(vals) == 0) NA_character_ else vals[[1]]
            }
          ),
          .groups = "drop"
        )
      ends <- ends %>%
        dplyr::left_join(donors, by = key, suffix = c("", "_donor"))
      for (col in setdiff(fill_cols, key)) {
        donor_col <- paste0(col, "_donor")
        if (!donor_col %in% names(ends)) next
        if (!col %in% names(ends)) {
          ends[[col]] <- ends[[donor_col]]
        } else {
          blank <- is.na(ends[[col]]) |
            (is.character(ends[[col]]) & !nzchar(trimws(as.character(ends[[col]]))))
          ends[[col]][blank] <- ends[[donor_col]][blank]
        }
        ends[[donor_col]] <- NULL
      }
    }
  }

  ends %>%
    dplyr::mutate(
      participant = if ("participant" %in% names(.)) {
        as.character(participant)
      } else {
        NA_character_
      },
      block = if ("block" %in% names(.)) {
        suppressWarnings(as.integer(block))
      } else {
        NA_integer_
      },
      conditionName = as.character(conditionName),
      thresholdParameter = if ("thresholdParameter" %in% names(.)) {
        as.character(thresholdParameter)
      } else {
        NA_character_
      },
      fontTransparency = if ("fontTransparency" %in% names(.)) {
        suppressWarnings(as.numeric(fontTransparency))
      } else {
        NA_real_
      },
      fontColorRGBA = if ("fontColorRGBA" %in% names(.)) {
        as.character(fontColorRGBA)
      } else {
        NA_character_
      },
      fontColorName = if ("fontColorName" %in% names(.)) {
        as.character(fontColorName)
      } else {
        NA_character_
      },
      text_color = color_rsvp_color_from_fields(
        fontColorName, fontColorRGBA, conditionName
      ),
      is_practice = grepl("practice", conditionName, ignore.case = TRUE)
    ) %>%
    dplyr::filter(!is.na(text_color), !is_practice)
}

color_rsvp_experiment_from_df <- function(df) {
  if (!is.data.frame(df) || !"experiment" %in% names(df)) return(NA_character_)
  vals <- trimws(as.character(df$experiment))
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (length(vals) == 0) NA_character_ else vals[[1]]
}

extract_color_rsvp_thresholds <- function(data_list, summary_list = NULL, by_experiment = FALSE) {
  empty <- tibble::tibble(
    participant = character(),
    prolific_id = character(),
    text_color = character(),
    threshold_transparency = numeric(),
    block = integer(),
    conditionName = character(),
    n_sessions = integer()
  )
  if (length(data_list) == 0) return(empty)

  mapped <- purrr::map_dfr(seq_along(data_list), function(i) {
    df <- data_list[[i]]
    sm <- if (!is.null(summary_list) && length(summary_list) >= i) {
      summary_list[[i]]
    } else {
      NULL
    }
    ends <- color_rsvp_session_quest_ends(df, sm)
    if (is.null(ends) || nrow(ends) == 0) return(NULL)

    pid <- if ("participant" %in% names(ends)) {
      ends$participant[which(nzchar(ends$participant))[1]]
    } else {
      NA_character_
    }
    if (is.null(df) || !is.data.frame(df)) {
      # keep pid
    } else if (is.na(pid) || !nzchar(pid)) {
      if ("participant" %in% names(df)) {
        pid <- trimws(as.character(df$participant[which(!is.na(df$participant) & nzchar(as.character(df$participant)))[1]]))
      }
    }
    prolific_id <- color_rsvp_prolific_id_from_df(df, ends)

    ends %>%
      dplyr::filter(tolower(trimws(thresholdParameter)) == "fonttransparency") %>%
      dplyr::mutate(
        participant = dplyr::coalesce(
          dplyr::na_if(trimws(as.character(participant)), ""),
          pid
        ),
        prolific_id = prolific_id,
        threshold_transparency = 10^questMeanAtEndOfTrialsLoop
      ) %>%
      dplyr::filter(
        is.finite(threshold_transparency),
        threshold_transparency > 0,
        !is.na(participant),
        nzchar(participant)
      ) %>%
      dplyr::group_by(participant, prolific_id, text_color) %>%
      dplyr::summarize(
        threshold_transparency = exp(mean(log(threshold_transparency), na.rm = TRUE)),
        block = dplyr::first(block),
        conditionName = dplyr::first(conditionName),
        .groups = "drop"
      ) %>%
      dplyr::mutate(experiment = color_rsvp_experiment_from_df(df))
  })
  if (nrow(mapped) == 0) return(empty)
  group_cols <- "text_color"
  if (isTRUE(by_experiment)) {
    group_cols <- c(group_cols, "experiment")
  } else {
    mapped$experiment <- NULL
  }
  color_rsvp_geomean_across_sessions(
    mapped,
    value_col = "threshold_transparency",
    group_cols = group_cols,
    extra_keep = c("block", "conditionName")
  )
}

extract_color_rsvp_speeds <- function(data_list, summary_list = NULL, by_experiment = FALSE) {
  empty <- tibble::tibble(
    participant = character(),
    prolific_id = character(),
    text_color = character(),
    actual_transparency = numeric(),
    wpm = numeric(),
    block = integer(),
    conditionName = character(),
    n_sessions = integer()
  )
  if (length(data_list) == 0) return(empty)

  mapped <- purrr::map_dfr(seq_along(data_list), function(i) {
    df <- data_list[[i]]
    sm <- if (!is.null(summary_list) && length(summary_list) >= i) {
      summary_list[[i]]
    } else {
      NULL
    }
    ends <- color_rsvp_session_quest_ends(df, sm)
    if (is.null(ends) || nrow(ends) == 0) return(NULL)

    pid <- ends$participant[which(nzchar(ends$participant))[1]]
    if ((is.na(pid) || !nzchar(pid)) && is.data.frame(df) && "participant" %in% names(df)) {
      pid <- trimws(as.character(df$participant[which(!is.na(df$participant) & nzchar(as.character(df$participant)))[1]]))
    }
    prolific_id <- color_rsvp_prolific_id_from_df(df, ends)

    ends %>%
      dplyr::mutate(
        participant = dplyr::coalesce(
          dplyr::na_if(trimws(as.character(participant)), ""),
          pid
        ),
        prolific_id = prolific_id,
        actual_transparency = parse_color_rsvp_actual_transparency(
          conditionName, fontTransparency, block
        ),
        is_speed = tolower(trimws(thresholdParameter)) == "targetdurationsec"
      ) %>%
      dplyr::filter(is_speed, is.finite(actual_transparency), actual_transparency > 0) %>%
      dplyr::mutate(
        # Same RSVP conversion used elsewhere: questMean is log10(duration sec).
        wpm = 10^(log10(60) - questMeanAtEndOfTrialsLoop)
      ) %>%
      dplyr::filter(
        is.finite(wpm), wpm > 0,
        !is.na(participant), nzchar(participant)
      ) %>%
      dplyr::group_by(participant, prolific_id, text_color, actual_transparency) %>%
      dplyr::summarize(
        wpm = exp(mean(log(wpm), na.rm = TRUE)),
        block = dplyr::first(block),
        conditionName = dplyr::first(conditionName),
        .groups = "drop"
      ) %>%
      dplyr::mutate(experiment = color_rsvp_experiment_from_df(df))
  })
  if (nrow(mapped) == 0) return(empty)
  group_cols <- c("text_color", "actual_transparency")
  if (isTRUE(by_experiment)) {
    group_cols <- c(group_cols, "experiment")
  } else {
    mapped$experiment <- NULL
  }
  color_rsvp_geomean_across_sessions(
    mapped,
    value_col = "wpm",
    group_cols = group_cols,
    extra_keep = c("block", "conditionName")
  )
}

prepare_color_rsvp_normalized_speed <- function(data_list,
                                                 summary_list = NULL,
                                                 by_experiment = FALSE) {
  empty <- tibble::tibble(
    participant = character(),
    person_id = character(),
    prolific_id = character(),
    text_color = character(),
    actual_transparency = numeric(),
    threshold_transparency = numeric(),
    normalized_transparency = numeric(),
    wpm = numeric(),
    experiment = character()
  )
  thr <- extract_color_rsvp_thresholds(
    data_list, summary_list, by_experiment = by_experiment
  )
  spd <- extract_color_rsvp_speeds(
    data_list, summary_list, by_experiment = by_experiment
  )
  if (nrow(thr) == 0 || nrow(spd) == 0) return(empty)

  join_cols <- c("person_id", "text_color")
  if (isTRUE(by_experiment) &&
      "experiment" %in% names(thr) &&
      "experiment" %in% names(spd)) {
    join_cols <- c(join_cols, "experiment")
  }

  # Join on person_id (Prolific), not Pavlovia nickname — nicknames differ
  # across ColorRsvp17 vs 21 for the same person.
  out <- spd %>%
    dplyr::inner_join(
      thr %>% dplyr::select(dplyr::any_of(c(
        "person_id", "text_color", "experiment", "threshold_transparency"
      ))),
      by = join_cols
    ) %>%
    dplyr::mutate(
      normalized_transparency = actual_transparency / threshold_transparency
    ) %>%
    dplyr::filter(
      is.finite(normalized_transparency),
      normalized_transparency > 0,
      is.finite(wpm),
      wpm > 0
    )
  keep <- c(
    "participant", "person_id", "prolific_id", "text_color",
    "actual_transparency", "threshold_transparency",
    "normalized_transparency", "wpm"
  )
  if ("experiment" %in% names(out)) keep <- c(keep, "experiment")
  out %>% dplyr::select(dplyr::any_of(keep))
}

# Compact 3-column legend of short Prolific IDs (first 6 chars).
color_rsvp_participant_legend_ncol <- function(n) {
  n <- max(0L, as.integer(n)[1])
  if (n <= 0L) return(1L)
  3L
}

# Inches per legend column for "xxxxxx…" Prolific labels at ~10pt.
color_rsvp_legend_col_width_in <- 1.7
# Row height ≈ 1.1 × legend text pt (10pt → ~0.15 in) plus key.
color_rsvp_legend_row_height_in <- 0.16
# Extra right padding so the last legend column is not clipped.
color_rsvp_legend_right_pad_in <- 0.45
# Legend point size = 66% of prior key size (1.8 → ~1.19).
color_rsvp_legend_point_size <- 1.8 * 0.66
# Legend text size (pt); line spacing / key height = 1.1 × this.
color_rsvp_legend_text_pt <- 10

color_rsvp_n_participants <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(0L)
  if ("person_id" %in% names(d)) {
    ids <- d$person_id
  } else if ("prolific_id" %in% names(d)) {
    ids <- color_rsvp_person_key(d$prolific_id, d$participant)
  } else {
    ids <- d$participant
  }
  as.integer(dplyr::n_distinct(ids[!is.na(ids) & nzchar(as.character(ids))]))
}

color_rsvp_scale_color <- function(levels = NULL) {
  if (is.null(levels) || length(levels) == 0) {
    levels <- color_rsvp_color_levels
  }
  # White → empty black circle (⭘) in the color legend, with no line through
  # it; others → solid disks.
  guide_shapes <- ifelse(levels == "White", color_rsvp_white_shape, 16L)
  guide_linetypes <- ifelse(levels == "White", 0L, 1L)
  ggplot2::scale_color_manual(
    values = color_rsvp_palette(levels),
    breaks = levels,
    drop = FALSE,
    name = "Text color",
    guide = ggplot2::guide_legend(
      override.aes = list(
        shape = guide_shapes,
        linetype = guide_linetypes,
        size = 3,
        stroke = 0.9,
        fill = "white",
        alpha = 1
      )
    )
  )
}

# Draw non-White points with mapped color/shape; White as empty black circles.
color_rsvp_geom_points <- function(d, size = 2.8) {
  d_other <- d %>% dplyr::filter(as.character(text_color) != "White")
  d_white <- d %>% dplyr::filter(as.character(text_color) == "White")
  layers <- list()
  if (nrow(d_other) > 0) {
    layers[[length(layers) + 1L]] <- ggplot2::geom_point(data = d_other, size = size)
  }
  # White keeps the mapped color (black in the palette) so this layer draws
  # the White legend key; the other layer has no White rows.
  if (nrow(d_white) > 0) {
    layers[[length(layers) + 1L]] <- ggplot2::geom_point(
      data = d_white,
      size = size,
      shape = color_rsvp_white_shape,
      stroke = 0.9
    )
  }
  layers
}

color_rsvp_shape_scale <- function(participants, point_size = color_rsvp_legend_point_size) {
  participants <- sort(unique(as.character(participants)))
  participants <- participants[!is.na(participants) & nzchar(participants)]
  n <- length(participants)
  if (n == 0) return(ggplot2::scale_shape_discrete(guide = "none"))
  shapes <- rep_len(color_rsvp_participant_shapes, n)
  names(shapes) <- participants
  ggplot2::scale_shape_manual(
    values = shapes,
    name = NULL,
    guide = ggplot2::guide_legend(
      ncol = color_rsvp_participant_legend_ncol(n),
      override.aes = list(
        size = point_size,
        colour = "black",
        alpha = 1
      )
    )
  )
}

# Tight participant-legend rows: lineheight / key height = 1.1 × text pt.
color_rsvp_participant_legend_theme <- function() {
  pt <- color_rsvp_legend_text_pt
  ggplot2::theme(
    legend.text = ggplot2::element_text(
      size = pt,
      hjust = 0,
      lineheight = 1.1
    ),
    legend.key.size = grid::unit(0.66 * 4.5, "mm"),
    legend.key.height = grid::unit(1.1 * pt, "pt"),
    legend.key.width = grid::unit(1.1 * pt, "pt"),
    legend.key.spacing.y = grid::unit(0, "pt"),
    legend.spacing.y = grid::unit(2, "pt")
  )
}

# 3 cm per log decade (factor of 10), converted to inches for Plots PNG sizing.
color_rsvp_in_per_log_decade <- 3 / 2.54

color_rsvp_log_limits <- function(..., pad_frac = 0.08, min_span = 0.5) {
  vals <- unlist(list(...), use.names = FALSE)
  vals <- suppressWarnings(as.numeric(vals))
  vals <- vals[is.finite(vals) & vals > 0]
  if (length(vals) == 0) return(c(NA_real_, NA_real_))
  r <- range(log10(vals))
  span <- max(diff(r), min_span)
  pad <- pad_frac * span
  if (diff(r) < min_span) {
    mid <- mean(r)
    r <- c(mid - min_span / 2, mid + min_span / 2)
  }
  10^c(r[1] - pad, r[2] + pad)
}

# Residuals cluster near 1; force at least [0.1, 1] (one decade = 3 cm).
color_rsvp_residual_log_limits <- function(..., floor = 0.1, ceiling = 1) {
  vals <- unlist(list(...), use.names = FALSE)
  vals <- suppressWarnings(as.numeric(vals))
  vals <- vals[is.finite(vals) & vals > 0]
  lo <- floor
  hi <- ceiling
  if (length(vals) > 0) {
    lo <- min(lo, min(vals))
    hi <- max(hi, max(vals))
  }
  color_rsvp_log_limits(lo, hi, 1, pad_frac = 0.04, min_span = 1)
}

# Tick marks at …, 1, 3, 10, 30, … on every log axis.
color_rsvp_log_breaks_1_3 <- function(lims) {
  lims <- lims[is.finite(lims) & lims > 0]
  if (length(lims) == 0) return(numeric())
  lo <- floor(log10(min(lims))) - 1L
  hi <- ceiling(log10(max(lims))) + 1L
  br <- as.vector(outer(c(1, 3), 10^(lo:hi)))
  sort(unique(br[br >= min(lims) * 0.999 & br <= max(lims) * 1.001]))
}

color_rsvp_log_break_labels <- function(br) {
  br <- suppressWarnings(as.numeric(br))
  vapply(br, function(v) {
    if (!is.finite(v) || v <= 0) return("")
    if (v >= 1 && abs(v - round(v)) < 1e-8) {
      return(format(as.integer(round(v)), scientific = FALSE, trim = TRUE))
    }
    format(v, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
  }, character(1))
}

# Absolute log-axis scale: force the panel to exactly 3 cm per decade, then
# let legends/titles add chrome around it (via plots_fit_to_content).
# Top legends live in the panel column; a narrow 3 cm panel would clip the
# 2-column participant legend. Insert a spacer to the right of the panel and
# extend the top guide (and title) to span panel + spacer.
color_rsvp_fit_panel_to_3cm <- function(plot, dpi = 200) {
  panel_w <- attr(plot, "color_rsvp_panel_w_in", exact = TRUE)
  panel_h <- attr(plot, "color_rsvp_panel_h_in", exact = TRUE)
  if (!is.numeric(panel_w) || length(panel_w) < 1 || !is.finite(panel_w[1]) ||
        panel_w[1] <= 0 ||
        !is.numeric(panel_h) || length(panel_h) < 1 || !is.finite(panel_h[1]) ||
        panel_h[1] <= 0) {
    return(NULL)
  }
  panel_w <- as.numeric(panel_w[1])
  panel_h <- as.numeric(panel_h[1])
  min_w <- attr(plot, "color_rsvp_min_width_in", exact = TRUE)
  min_w <- if (is.numeric(min_w) && length(min_w) >= 1 && is.finite(min_w[1])) {
    as.numeric(min_w[1])
  } else {
    0
  }

  # Wide device so guide text gets its natural (unclipped) size.
  tf <- tempfile(fileext = ".png")
  grDevices::png(tf, width = 20, height = 20, units = "in", res = 72)
  g <- tryCatch(
    ggplot2::ggplotGrob(plot),
    error = function(e) NULL,
    finally = {
      try(grDevices::dev.off(), silent = TRUE)
      unlink(tf)
    }
  )
  if (is.null(g)) {
    return(NULL)
  }

  panel_rows <- which(g$layout$name == "panel")
  if (length(panel_rows) < 1) {
    return(NULL)
  }
  # Size every panel. Faceted comparisons have one panel per archive.
  prs <- g$layout[panel_rows, , drop = FALSE]
  panel_cols <- unique(as.integer(prs$l))
  panel_tops <- unique(as.integer(prs$t))
  for (col in panel_cols) {
    g$widths[[col]] <- grid::unit(panel_w, "in")
  }
  for (top in panel_tops) {
    g$heights[[top]] <- grid::unit(panel_h, "in")
  }
  panel_col <- max(panel_cols)

  guide_top <- which(g$layout$name == "guide-box-top")
  guide_w <- 0
  if (length(guide_top) >= 1) {
    g$layout$clip[guide_top] <- "off"
    gb <- g$grobs[[guide_top[[1]]]]
    gw <- if (inherits(gb, "gtable")) {
      tryCatch(
        grid::convertWidth(sum(gb$widths), "in", valueOnly = TRUE),
        error = function(e) NA_real_
      )
    } else {
      tryCatch(
        grid::convertWidth(grid::grobWidth(gb), "in", valueOnly = TRUE),
        error = function(e) NA_real_
      )
    }
    if (is.numeric(gw) && length(gw) >= 1 && is.finite(gw[1]) && gw[1] > 0) {
      guide_w <- as.numeric(gw[1])
    }
  }

  width_in <- grid::convertWidth(sum(g$widths), "in", valueOnly = TRUE)
  height_in <- grid::convertHeight(sum(g$heights), "in", valueOnly = TRUE)
  if (!is.finite(width_in) || width_in <= 0 ||
        !is.finite(height_in) || height_in <= 0) {
    return(NULL)
  }

  # Width currently available to the top guide (usually just the panel col).
  span_w <- panel_w
  if (length(guide_top) >= 1) {
    span_cols <- seq.int(g$layout$l[guide_top[[1]]], g$layout$r[guide_top[[1]]])
    span_cols <- span_cols[span_cols >= 1L & span_cols <= length(g$widths)]
    if (length(span_cols) >= 1) {
      sw <- tryCatch(
        grid::convertWidth(sum(g$widths[span_cols]), "in", valueOnly = TRUE),
        error = function(e) NA_real_
      )
      if (is.numeric(sw) && length(sw) >= 1 && is.finite(sw[1]) && sw[1] > 0) {
        span_w <- as.numeric(sw[1])
      }
    }
  }

  need_for_guide <- max(guide_w, 0) + color_rsvp_legend_right_pad_in
  pad <- max(0, need_for_guide - span_w)
  # Also honor the precomputed min canvas width.
  pad <- max(pad, min_w - width_in)

  if (is.finite(pad) && pad > 0.02) {
    if (length(guide_top) >= 1) {
      # Keep panel at exactly panel_w; add spacer to its right for the legend.
      g <- gtable::gtable_add_cols(g, grid::unit(pad, "in"), pos = panel_col)
      for (nm in c("guide-box-top", "title", "subtitle", "caption")) {
        idx <- which(g$layout$name == nm)
        if (length(idx) >= 1) {
          g$layout$clip[idx] <- "off"
          g$layout$r[idx] <- pmax(g$layout$r[idx], panel_col + 1L)
        }
      }
    } else {
      g <- gtable::gtable_add_cols(g, grid::unit(pad, "in"), pos = -1)
    }
    width_in <- width_in + pad
  }

  list(
    plot = g,
    width_in = width_in,
    height_in = height_in
  )
}

# Tag panel target size (3 cm/decade on every log axis) + fit hook.
# Discrete-x plots only constrain the log y axis; panel width is categorical.
color_rsvp_tag_panel_size <- function(p,
                                      ylim,
                                      xlim = NULL,
                                      n_cat_x = NULL,
                                      n_legend = 0,
                                      margin_h_in = 1.7,
                                      margin_w_in = 1.0) {
  ylim <- ylim[is.finite(ylim) & ylim > 0]
  if (length(ylim) < 2) return(p)
  y_span <- diff(range(log10(ylim)))
  panel_h <- max(y_span, 0.5) * color_rsvp_in_per_log_decade
  if (!is.null(xlim)) {
    xlim <- xlim[is.finite(xlim) & xlim > 0]
    x_span <- if (length(xlim) >= 2) diff(range(log10(xlim))) else y_span
    panel_w <- max(x_span, 0.5) * color_rsvp_in_per_log_decade
  } else {
    n_cat_x <- if (is.null(n_cat_x)) 4L else as.integer(n_cat_x)
    # Categorical x: readable width; y alone carries the 3 cm/decade rule.
    panel_w <- max(n_cat_x * (1.6 / 2.54), panel_h * 0.85)
  }
  n_legend <- max(0L, as.integer(n_legend)[1])
  legend_ncol <- color_rsvp_participant_legend_ncol(n_legend)
  # Rough chrome estimate for initial display attrs; fit hook measures exactly.
  legend_h <- if (n_legend > 0) {
    n_rows <- ceiling(n_legend / legend_ncol)
    1.1 + n_rows * color_rsvp_legend_row_height_in
  } else {
    0.35
  }
  legend_w <- if (n_legend > 0) {
    legend_ncol * color_rsvp_legend_col_width_in + 0.8
  } else {
    0
  }

  attr(p, "color_rsvp_panel_w_in") <- panel_w
  attr(p, "color_rsvp_panel_h_in") <- panel_h
  # Floor for fit-hook padding so 2-col prolific-ID legends are not clipped.
  attr(p, "color_rsvp_min_width_in") <- max(panel_w + margin_w_in, legend_w, 7)
  attr(p, "plots_fit_to_content") <- color_rsvp_fit_panel_to_3cm
  attr(p, "plots_display_width_in") <- max(panel_w + margin_w_in, 7, legend_w)
  attr(p, "plots_display_height_in") <- panel_h + margin_h_in + legend_h
  color_rsvp_tag_plot(p)
}

# Linear Color RSVP panels (unique hue, equiluminance): same PNG text sizes as
# the other Color RSVP plots. The unique-hue table is separate (theme_void).
color_rsvp_tag_linear_panel <- function(p, panel_w, panel_h, n_legend = 0) {
  panel_w <- max(as.numeric(panel_w)[1], 3)
  panel_h <- max(as.numeric(panel_h)[1], 2.5)
  n_legend <- max(0L, as.integer(n_legend)[1])
  legend_ncol <- color_rsvp_participant_legend_ncol(n_legend)
  legend_h <- if (n_legend > 0) {
    n_rows <- ceiling(n_legend / legend_ncol)
    1.1 + n_rows * color_rsvp_legend_row_height_in
  } else {
    0.55
  }
  legend_w <- if (n_legend > 0) {
    legend_ncol * color_rsvp_legend_col_width_in + 0.8
  } else {
    0
  }
  attr(p, "color_rsvp_panel_w_in") <- panel_w
  attr(p, "color_rsvp_panel_h_in") <- panel_h
  attr(p, "color_rsvp_min_width_in") <- max(panel_w + 1.2, legend_w, 7)
  attr(p, "plots_fit_to_content") <- color_rsvp_fit_panel_to_3cm
  attr(p, "plots_display_width_in") <- max(panel_w + 1.2, 7, legend_w)
  attr(p, "plots_display_height_in") <- panel_h + 1.8 + legend_h
  color_rsvp_tag_plot(p)
}

# Re-attach sizing attrs after ggplot "+" drops them.
color_rsvp_restore_size_attrs <- function(from, to) {
  if (is.null(to) || is.null(from)) return(to)
  for (nm in c(
    "color_rsvp_plot",
    "color_rsvp_panel_w_in",
    "color_rsvp_panel_h_in",
    "color_rsvp_min_width_in",
    "plots_fit_to_content",
    "plots_display_width_in",
    "plots_display_height_in",
    "color_rsvp_large_text"
  )) {
    v <- attr(from, nm, exact = TRUE)
    if (!is.null(v)) attr(to, nm) <- v
  }
  to
}

# Mark color-transparency plots so render can re-apply title offsets
# after plt_theme_scatter (which replaces title/subtitle theme elements).
color_rsvp_tag_plot <- function(p) {
  attr(p, "color_rsvp_plot") <- TRUE
  p
}

# Title/subtitle/axis margins to prevent overlap without widening the canvas.
# Sizes match plt_theme_scatter; re-applied after that theme at PNG render.
color_rsvp_title_offset_theme <- function() {
  ggplot2::theme(
    plot.title.position = "plot",
    plot.subtitle.position = "plot",
    plot.title = ggplot2::element_text(
      size = 9,
      hjust = 0,
      margin = ggplot2::margin(t = 0, b = 2)
    ),
    plot.subtitle = ggplot2::element_text(
      size = 18,
      hjust = 0,
      lineheight = 1.05,
      margin = ggplot2::margin(t = 2, b = 14)
    ),
    axis.title.y = ggplot2::element_text(
      margin = ggplot2::margin(r = 10)
    ),
    axis.title.x = ggplot2::element_text(
      margin = ggplot2::margin(t = 6)
    ),
    legend.margin = ggplot2::margin(t = 0, r = 8, b = 4, l = 0),
    legend.box.margin = ggplot2::margin(t = 0, r = 6, b = 2, l = 0),
    plot.margin = ggplot2::margin(
      t = 0.15, r = 0.65, b = 0.15, l = 0.2, unit = "inch"
    )
  )
}

# Plotmath: italic N with spaces around equals, e.g. italic(N) = 19
color_rsvp_n_label <- function(n) {
  tibble::tibble(label = paste0("italic(N)~\"=\"~", as.integer(n)))
}

color_rsvp_n_annotation <- function(n) {
  ggpp::geom_text_npc(
    data = color_rsvp_n_label(n),
    mapping = ggplot2::aes(npcx = "left", npcy = "top", label = label),
    inherit.aes = FALSE,
    parse = TRUE,
    size = 5
  )
}

color_rsvp_theme <- function() {
  # Title/subtitle sizes come from plt_theme_scatter at render
  # (experiment name → title size 9; plot name → subtitle size 18).
  # Offsets are finalized by color_rsvp_title_offset_theme() after that.
  ggplot2::theme_bw(base_size = 14) +
    color_rsvp_title_offset_theme() +
    color_rsvp_participant_legend_theme() +
    ggplot2::theme(
      legend.position = "top",
      legend.box = "vertical",
      legend.justification = "left",
      panel.grid.minor = ggplot2::element_blank()
    )
}

# 1) Individual transparency threshold vs text color
plot_color_threshold_individual <- function(data_list, summary_list = NULL) {
  d <- extract_color_rsvp_thresholds(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- color_rsvp_apply_color_factor(d)
  color_levels <- attr(d, "color_levels")
  d <- d %>% dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  n_part <- color_rsvp_n_participants(d)
  ylim <- color_rsvp_log_limits(d$threshold_transparency)

  p <- ggplot2::ggplot(
    d,
    ggplot2::aes(
      x = text_color,
      y = threshold_transparency,
      group = participant,
      shape = participant,
      color = text_color
    )
  ) +
    ggplot2::geom_line(color = "gray55", linewidth = 0.4, alpha = 0.8) +
    color_rsvp_geom_points(d, size = 2.8) +
    color_rsvp_n_annotation(n_part) +
    color_rsvp_scale_color(color_levels) +
    color_rsvp_shape_scale(d$participant) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::annotation_logticks(sides = "l") +
    ggplot2::labs(
      subtitle = "Individual transparency vs text color",
      x = "Text color",
      y = "Threshold transparency"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(
    p, ylim = ylim, n_cat_x = length(color_levels), n_legend = n_part
  )
}

# 2) Geometric mean transparency threshold ±SE vs text color
plot_color_threshold_geomean <- function(data_list, summary_list = NULL) {
  d <- extract_color_rsvp_thresholds(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- color_rsvp_apply_color_factor(d)
  color_levels <- attr(d, "color_levels")
  d <- d %>% dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  n_part <- color_rsvp_n_participants(d)
  summary_df <- d %>%
    dplyr::group_by(text_color) %>%
    dplyr::summarize(
      stats = list(geometric_mean_se(threshold_transparency)),
      n = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      mean_val = vapply(stats, function(s) unname(s["mean"]), numeric(1)),
      se_lower = vapply(stats, function(s) unname(s["se_lower"]), numeric(1)),
      se_upper = vapply(stats, function(s) unname(s["se_upper"]), numeric(1))
    ) %>%
    dplyr::filter(is.finite(mean_val), mean_val > 0)

  if (nrow(summary_df) == 0) return(NULL)

  summary_df <- summary_df %>%
    dplyr::mutate(
      y_lo = pmax(mean_val - se_lower, 1e-6),
      y_hi = mean_val + se_upper
    )
  ylim <- color_rsvp_log_limits(
    summary_df$y_lo, summary_df$y_hi, summary_df$mean_val
  )

  p <- ggplot2::ggplot(
    summary_df,
    ggplot2::aes(
      x = text_color,
      y = mean_val,
      color = text_color,
      group = 1
    )
  ) +
    ggplot2::geom_line(color = "gray40", linewidth = 0.6) +
    # Points first so ±SE linerange is drawn in front and not hidden by the dot.
    color_rsvp_geom_points(summary_df, size = 3.2) +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = y_lo, ymax = y_hi),
      linewidth = 0.6,
      color = "black"
    ) +
    color_rsvp_n_annotation(n_part) +
    color_rsvp_scale_color(color_levels) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::annotation_logticks(sides = "l") +
    ggplot2::labs(
      subtitle = "Geometric mean transparency vs text color",
      x = "Text color",
      y = "Threshold transparency"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(p, ylim = ylim, n_cat_x = length(color_levels))
}

# 3) Individual speed vs normalized transparency
plot_color_speed_normalized_individual <- function(data_list, summary_list = NULL) {
  d <- prepare_color_rsvp_normalized_speed(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- color_rsvp_apply_color_factor(d)
  color_levels <- attr(d, "color_levels")
  d <- d %>% dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  n_part <- color_rsvp_n_participants(d)
  xlim <- color_rsvp_log_limits(d$normalized_transparency)
  ylim <- color_rsvp_log_limits(d$wpm)

  p <- ggplot2::ggplot(
    d,
    ggplot2::aes(
      x = normalized_transparency,
      y = wpm,
      color = text_color,
      shape = participant,
      group = interaction(participant, text_color)
    )
  ) +
    ggplot2::geom_line(linewidth = 0.35, alpha = 0.75) +
    color_rsvp_geom_points(d, size = 2.6) +
    color_rsvp_n_annotation(n_part) +
    color_rsvp_scale_color(color_levels) +
    color_rsvp_shape_scale(d$participant) +
    ggplot2::scale_x_log10(
      limits = xlim,
      breaks = color_rsvp_log_breaks_1_3(xlim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::coord_fixed(ratio = 1, xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::annotation_logticks(sides = "lb") +
    ggplot2::labs(
      subtitle = "Individual RSVP speed vs\nthreshold-normalized contrast",
      x = "Threshold-normalized contrast",
      y = "RSVP speed (word/min)"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(
    p, ylim = ylim, xlim = xlim, n_legend = n_part
  )
}

# 4) Geometric mean speed vs normalized transparency ±SE
plot_color_speed_normalized_geomean <- function(data_list, summary_list = NULL) {
  d <- prepare_color_rsvp_normalized_speed(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- color_rsvp_apply_color_factor(d)
  color_levels <- attr(d, "color_levels")
  d <- d %>%
    dplyr::mutate(
      # Bin by the levels present (1 / 0.22 / 0.05, or 1 / 0.32 / 0.1, or whatever was run).
      actual_transparency = factor(
        actual_transparency,
        levels = sort(unique(actual_transparency[is.finite(actual_transparency)]), decreasing = TRUE)
      )
    ) %>%
    dplyr::filter(!is.na(text_color), !is.na(actual_transparency))
  if (nrow(d) == 0) return(NULL)

  n_part <- color_rsvp_n_participants(d)
  summary_df <- d %>%
    dplyr::group_by(text_color, actual_transparency) %>%
    dplyr::summarize(
      x_stats = list(geometric_mean_se(normalized_transparency)),
      y_stats = list(geometric_mean_se(wpm)),
      n = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      x = vapply(x_stats, function(s) unname(s["mean"]), numeric(1)),
      y = vapply(y_stats, function(s) unname(s["mean"]), numeric(1)),
      y_se_lower = vapply(y_stats, function(s) unname(s["se_lower"]), numeric(1)),
      y_se_upper = vapply(y_stats, function(s) unname(s["se_upper"]), numeric(1))
    ) %>%
    dplyr::filter(is.finite(x), x > 0, is.finite(y), y > 0)

  if (nrow(summary_df) == 0) return(NULL)

  summary_df <- summary_df %>%
    dplyr::mutate(
      y_lo = pmax(y - y_se_lower, 1e-3),
      y_hi = y + y_se_upper
    )
  xlim <- color_rsvp_log_limits(summary_df$x)
  ylim <- color_rsvp_log_limits(
    summary_df$y_lo, summary_df$y_hi, summary_df$y
  )

  p <- ggplot2::ggplot(
    summary_df,
    ggplot2::aes(
      x = x,
      y = y,
      color = text_color,
      group = text_color
    )
  ) +
    ggplot2::geom_line(linewidth = 0.6) +
    # Points first so ±SE linerange is drawn in front and not hidden by the dot.
    color_rsvp_geom_points(summary_df, size = 3.2) +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = y_lo, ymax = y_hi),
      linewidth = 0.55,
      color = "black"
    ) +
    color_rsvp_n_annotation(n_part) +
    color_rsvp_scale_color(color_levels) +
    ggplot2::scale_x_log10(
      limits = xlim,
      breaks = color_rsvp_log_breaks_1_3(xlim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::coord_fixed(ratio = 1, xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::annotation_logticks(sides = "lb") +
    ggplot2::labs(
      subtitle = "Geometric mean RSVP speed vs\nthreshold-normalized contrast",
      x = "Threshold-normalized contrast",
      y = "RSVP speed (word/min)"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(p, ylim = ylim, xlim = xlim)
}

# Binned figure rules, kept identical to the lab's plot_rsvp_sigmoid.py:
# - keep sessions with at least 19 of the 28 staircases (the same fraction of
#   the experiment's largest staircase count when it has a different design),
# - a person in several sessions or archives contributes only the first
#   complete session,
# - drop a person's color when its equiluminance setting
#   (adjustToEquiluminanceAGeomean) is 0 or less, because that text was black,
# - one reading per speed staircase: x = opacity / that session's threshold.
color_rsvp_min_staircase_fraction <- 19 / 28

color_rsvp_session_staircase_count <- function(df) {
  if (!is.data.frame(df) || !"questMeanAtEndOfTrialsLoop" %in% names(df)) return(0L)
  sum(!is.na(suppressWarnings(as.numeric(df$questMeanAtEndOfTrialsLoop))))
}

color_rsvp_zero_equiluminance_colors <- function(df) {
  if (!is.data.frame(df) ||
        !all(c("conditionName", "adjustToEquiluminanceAGeomean") %in% names(df))) {
    return(character())
  }
  a <- suppressWarnings(as.numeric(df$adjustToEquiluminanceAGeomean))
  hit <- grepl("equiluminance", df$conditionName, ignore.case = TRUE) & !is.na(a)
  if (!any(hit)) return(character())
  last <- tibble::tibble(
    text_color = color_rsvp_name_from_text(df$conditionName[hit]),
    a = a[hit]
  ) %>%
    dplyr::filter(!is.na(text_color)) %>%
    dplyr::group_by(text_color) %>%
    dplyr::summarize(a = dplyr::last(a), .groups = "drop")
  last$text_color[last$a <= 0]
}

# Session start from the file name (…_2026-12-09_14h49.28.785_UTC0.csv).
color_rsvp_session_file <- function(df) {
  f <- attr(df, "session_file", exact = TRUE)
  if (is.null(f) || length(f) < 1) NA_character_ else as.character(f[[1]])
}

color_rsvp_session_start <- function(df) {
  f <- color_rsvp_session_file(df)
  if (is.na(f)) return(as.POSIXct(NA))
  m <- regmatches(
    f,
    regexec("_(\\d{4}-\\d{2}-\\d{2})_(\\d{2})h(\\d{2})\\.(\\d{2})", f)
  )[[1]]
  if (length(m) == 5) {
    return(as.POSIXct(
      sprintf("%s %s:%s:%s", m[2], m[3], m[4], m[5]),
      tz = "UTC"
    ))
  }
  as.POSIXct(NA)
}

# Quest results come from the session CSV itself (one row per staircase);
# the parsed summary can repeat a staircase with a blank conditionName.
color_rsvp_session_readings <- function(df) {
  ends <- color_rsvp_session_quest_ends(df, NULL)
  if (is.null(ends) || nrow(ends) == 0) return(NULL)
  if ("block_condition" %in% names(ends)) {
    ends <- ends %>%
      dplyr::arrange(!nzchar(trimws(conditionName))) %>%
      dplyr::distinct(block_condition, .keep_all = TRUE)
  }
  thr <- ends %>%
    dplyr::filter(tolower(trimws(thresholdParameter)) == "fonttransparency") %>%
    dplyr::mutate(threshold = 10^questMeanAtEndOfTrialsLoop) %>%
    dplyr::filter(is.finite(threshold), threshold > 0) %>%
    dplyr::group_by(text_color) %>%
    dplyr::summarize(threshold = exp(mean(log(threshold))), .groups = "drop")
  spd <- ends %>%
    dplyr::filter(tolower(trimws(thresholdParameter)) == "targetdurationsec") %>%
    dplyr::mutate(
      actual_transparency = parse_color_rsvp_actual_transparency(
        conditionName, fontTransparency, block
      ),
      wpm = 60 / 10^questMeanAtEndOfTrialsLoop
    ) %>%
    dplyr::filter(
      is.finite(actual_transparency), actual_transparency > 0,
      is.finite(wpm), wpm > 0
    )
  if (nrow(thr) == 0 || nrow(spd) == 0) return(NULL)
  spd %>%
    dplyr::inner_join(thr, by = "text_color") %>%
    dplyr::filter(!text_color %in% color_rsvp_zero_equiluminance_colors(df)) %>%
    dplyr::transmute(
      text_color,
      actual_transparency,
      threshold_transparency = threshold,
      normalized_transparency = actual_transparency / threshold,
      wpm
    )
}

prepare_color_rsvp_binned_readings <- function(data_list, summary_list = NULL) {
  empty <- tibble::tibble(
    participant = character(),
    person_id = character(),
    prolific_id = character(),
    experiment = character(),
    text_color = character(),
    actual_transparency = numeric(),
    threshold_transparency = numeric(),
    normalized_transparency = numeric(),
    wpm = numeric()
  )
  if (length(data_list) == 0) return(empty)
  sessions <- purrr::map_dfr(seq_along(data_list), function(i) {
    df <- data_list[[i]]
    if (!is.data.frame(df)) return(NULL)
    nick <- if ("participant" %in% names(df)) {
      vals <- trimws(as.character(df$participant))
      vals <- vals[!is.na(vals) & nzchar(vals)]
      if (length(vals) == 0) NA_character_ else vals[[1]]
    } else {
      NA_character_
    }
    tibble::tibble(
      i = i,
      participant = nick,
      prolific_id = color_rsvp_prolific_id_from_df(df, NULL),
      experiment = color_rsvp_experiment_from_df(df),
      start = color_rsvp_session_start(df),
      file = color_rsvp_session_file(df),
      n_staircases = color_rsvp_session_staircase_count(df)
    )
  })
  if (nrow(sessions) == 0) return(empty)
  # Archives in study order (ColorRsvp27 before 28), then by session start.
  archive_num <- suppressWarnings(
    as.numeric(sub("^.*?([0-9]+)$", "\\1", sessions$experiment))
  )
  kept <- sessions %>%
    dplyr::mutate(
      person_id = color_rsvp_person_key(prolific_id, participant),
      archive_num = archive_num
    ) %>%
    dplyr::group_by(experiment) %>%
    dplyr::mutate(
      min_staircases = ceiling(max(n_staircases) * color_rsvp_min_staircase_fraction - 1e-9)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(
      n_staircases > 0,
      n_staircases >= min_staircases,
      !is.na(person_id), nzchar(person_id)
    ) %>%
    dplyr::arrange(archive_num, experiment, start, file) %>%
    dplyr::distinct(person_id, .keep_all = TRUE)
  if (nrow(kept) == 0) return(empty)

  readings <- purrr::map_dfr(seq_len(nrow(kept)), function(k) {
    i <- kept$i[[k]]
    r <- color_rsvp_session_readings(data_list[[i]])
    if (is.null(r) || nrow(r) == 0) return(NULL)
    r %>%
      dplyr::mutate(
        participant = kept$participant[[k]],
        prolific_id = kept$prolific_id[[k]],
        experiment = kept$experiment[[k]]
      )
  })
  if (nrow(readings) == 0) return(empty)
  readings %>%
    color_rsvp_tag_persons() %>%
    dplyr::select(dplyr::all_of(names(empty)))
}

# Least-squares sigmoid in log-log coordinates, as in Yifei's script:
# log10(wpm) = lo + (hi - lo) / (1 + exp(-slope * (log10(x) - mid))).
color_rsvp_sigmoid <- function(lx, p) {
  p[1] + (p[2] - p[1]) / (1 + exp(-p[4] * (lx - p[3])))
}

color_rsvp_fit_sigmoid <- function(lx, ly, lo = NULL) {
  p0 <- c(log10(3), log10(1000), 0.2, 5)
  lower <- c(log10(0.3), log10(30), -1.5, 0.5)
  upper <- c(log10(100), log10(10000), 1.5, 50)
  free <- if (is.null(lo)) 1:4 else 2:4
  full <- function(q) if (is.null(lo)) q else c(lo, q)
  sse <- function(q) sum((ly - color_rsvp_sigmoid(lx, full(q)))^2)
  grad <- function(q) {
    p <- full(q)
    s <- 1 / (1 + exp(-p[4] * (lx - p[3])))
    r <- ly - (p[1] + (p[2] - p[1]) * s)
    ds <- (p[2] - p[1]) * s * (1 - s)
    g <- -2 * c(
      sum(r * (1 - s)),
      sum(r * s),
      sum(r * ds * -p[4]),
      sum(r * ds * (lx - p[3]))
    )
    g[free]
  }
  opt <- stats::optim(
    p0[free], sse, grad,
    method = "L-BFGS-B",
    lower = lower[free], upper = upper[free],
    control = list(maxit = 20000, factr = 1)
  )
  full(opt$par)
}

# Black and White have almost no readings below threshold, so their lower
# limit is fixed to the one fitted to all colors together.
color_rsvp_sigmoid_fits <- function(d, min_below = 5L) {
  lx_all <- log10(d$normalized_transparency)
  ly_all <- log10(d$wpm)
  lo_all <- color_rsvp_fit_sigmoid(lx_all, ly_all)[1]
  purrr::map_dfr(split(d, as.character(d$text_color)), function(g) {
    lx <- log10(g$normalized_transparency)
    ly <- log10(g$wpm)
    lo <- if (sum(g$normalized_transparency < 1) < min_below) lo_all else NULL
    p <- color_rsvp_fit_sigmoid(lx, ly, lo)
    tibble::tibble(
      text_color = as.character(g$text_color[[1]]),
      lo = p[1], hi = p[2], mid = p[3], slope = p[4],
      lx_min = min(lx), lx_max = max(lx)
    )
  })
}

color_rsvp_sigmoid_curves <- function(fits, n = 300L) {
  purrr::map_dfr(seq_len(nrow(fits)), function(k) {
    f <- fits[k, ]
    lx <- seq(f$lx_min, f$lx_max, length.out = n)
    tibble::tibble(
      text_color = f$text_color,
      x = 10^lx,
      y = 10^color_rsvp_sigmoid(lx, c(f$lo, f$hi, f$mid, f$slope))
    )
  })
}

# Geometric mean of speed inside 0.5-log-unit bins of transparency / threshold.
# Bin edges at multiples of 0.5, upper edge inclusive. Bins with fewer than
# min_n readings are omitted.
color_rsvp_binned_speed_summary <- function(d, bin_width = 0.5, min_n = 3L) {
  d %>%
    dplyr::mutate(
      ratio_bin = ceiling(log10(normalized_transparency) / bin_width) * bin_width
    ) %>%
    dplyr::group_by(text_color, ratio_bin) %>%
    dplyr::summarize(
      x = exp(mean(log(normalized_transparency), na.rm = TRUE)),
      y_stats = list(geometric_mean_se(wpm)),
      n = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::filter(n >= min_n) %>%
    dplyr::mutate(
      y = vapply(y_stats, function(s) unname(s["mean"]), numeric(1)),
      y_se_lower = vapply(y_stats, function(s) unname(s["se_lower"]), numeric(1)),
      y_se_upper = vapply(y_stats, function(s) unname(s["se_upper"]), numeric(1))
    ) %>%
    dplyr::filter(is.finite(x), x > 0, is.finite(y), y > 0)
}

# Points: geometric mean speed in 0.5-log bins of each reading's
# threshold-normalized contrast, ±1 SE. Lines: sigmoid fits to the individual
# readings. Sessions and archives are pooled (see the inclusion rules above).
plot_color_speed_normalized_geomean_binned <- function(data_list, summary_list = NULL) {
  d <- prepare_color_rsvp_binned_readings(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- color_rsvp_apply_color_factor(d)
  color_levels <- attr(d, "color_levels")
  d <- d %>% dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  n_part <- color_rsvp_n_participants(d)
  summary_df <- color_rsvp_binned_speed_summary(d)
  if (nrow(summary_df) == 0) return(NULL)
  fits <- color_rsvp_sigmoid_fits(d)
  curves <- color_rsvp_sigmoid_curves(fits) %>%
    dplyr::mutate(text_color = factor(text_color, levels = color_levels))

  summary_df <- summary_df %>%
    dplyr::mutate(
      y_lo = pmax(y - y_se_lower, 1e-3),
      y_hi = y + y_se_upper
    )
  xlim <- color_rsvp_log_limits(summary_df$x)
  ylim <- color_rsvp_log_limits(
    summary_df$y_lo, summary_df$y_hi, summary_df$y
  )

  p <- ggplot2::ggplot(
    summary_df,
    ggplot2::aes(
      x = x,
      y = y,
      color = text_color,
      group = text_color
    )
  ) +
    ggplot2::geom_line(data = curves, linewidth = 0.7) +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = y_lo, ymax = y_hi),
      linewidth = 0.55,
      color = "black"
    ) +
    color_rsvp_geom_points(summary_df, size = 3.2) +
    color_rsvp_n_annotation(n_part) +
    color_rsvp_scale_color(color_levels) +
    # Curves span each color's readings; limits only zoom, so keep them all.
    ggplot2::scale_x_log10(
      breaks = color_rsvp_log_breaks_1_3(xlim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::scale_y_log10(
      breaks = color_rsvp_log_breaks_1_3(ylim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::coord_fixed(ratio = 1, xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::annotation_logticks(sides = "lb") +
    ggplot2::labs(
      subtitle = "RSVP reading speed vs.\nthreshold-normalized contrast",
      caption = paste0(
        "Inclusion: sessions with \u226519 of 28 staircases; first session only ",
        "per person; drop colors with equiluminance \u22640.\n",
        "Points: binned geometric means (\u2265 3 readings, \u00b11 SE). ",
        "Lines: sigmoid fits to individual readings."
      ),
      x = "Threshold-normalized contrast",
      y = "RSVP speed (word/min)"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(p, ylim = ylim, xlim = xlim)
}

# Residual threshold = individual / geometric mean (within text color).
prepare_color_rsvp_residual_threshold <- function(data_list, summary_list = NULL) {
  empty <- tibble::tibble(
    participant = character(),
    person_id = character(),
    prolific_id = character(),
    text_color = character(),
    threshold_transparency = numeric(),
    geomean_threshold = numeric(),
    residual_threshold = numeric()
  )
  d <- extract_color_rsvp_thresholds(data_list, summary_list)
  if (nrow(d) == 0) return(empty)

  d %>%
    dplyr::group_by(text_color) %>%
    dplyr::mutate(
      geomean_threshold = exp(mean(log(threshold_transparency), na.rm = TRUE)),
      residual_threshold = threshold_transparency / geomean_threshold
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(is.finite(residual_threshold), residual_threshold > 0) %>%
    dplyr::select(
      participant, person_id, prolific_id, text_color, threshold_transparency,
      geomean_threshold, residual_threshold
    )
}

# Residual reading speed = individual / smooth-curve geometric mean.
# The smooth curve is the same 0.5-log-bin geomean used by the binned speed
# plot (per text color). Residual is still one row per person: linear WPM /
# bin geomean (== 10^(log10(wpm) - mean(log10(wpm))) inside that bin).
# Every participant is kept; bins with fewer than min_n points have no curve.
prepare_color_rsvp_residual_speed <- function(data_list,
                                               summary_list = NULL,
                                               bin_width = 0.5,
                                               min_n = 3L) {
  empty <- tibble::tibble(
    participant = character(),
    person_id = character(),
    prolific_id = character(),
    text_color = character(),
    actual_transparency = numeric(),
    normalized_transparency = numeric(),
    ratio_bin = numeric(),
    wpm = numeric(),
    geomean_wpm = numeric(),
    residual_wpm = numeric()
  )
  d <- prepare_color_rsvp_normalized_speed(data_list, summary_list)
  if (nrow(d) == 0) return(empty)

  d <- d %>%
    dplyr::mutate(
      ratio_bin = ceiling(log10(normalized_transparency) / bin_width) * bin_width
    )

  # Same bin geomean as color_rsvp_binned_speed_summary (per color × bin).
  curve <- d %>%
    dplyr::group_by(text_color, ratio_bin) %>%
    dplyr::summarize(
      geomean_wpm = exp(mean(log(wpm), na.rm = TRUE)),
      n = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::filter(n >= min_n, is.finite(geomean_wpm), geomean_wpm > 0)

  if (nrow(curve) == 0) return(empty)

  d %>%
    dplyr::inner_join(curve, by = c("text_color", "ratio_bin")) %>%
    dplyr::mutate(residual_wpm = wpm / geomean_wpm) %>%
    dplyr::filter(
      is.finite(residual_wpm), residual_wpm > 0,
      is.finite(normalized_transparency), normalized_transparency > 0
    ) %>%
    dplyr::select(
      participant, person_id, prolific_id, text_color, actual_transparency,
      normalized_transparency, ratio_bin, wpm, geomean_wpm, residual_wpm
    )
}

# 5) Residual threshold transparency vs text color
plot_color_threshold_residual <- function(data_list, summary_list = NULL) {
  d <- prepare_color_rsvp_residual_threshold(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- color_rsvp_apply_color_factor(d)
  color_levels <- attr(d, "color_levels")
  d <- d %>% dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  n_part <- color_rsvp_n_participants(d)
  # At least 0.1–1 so 3 cm/decade matches the other color-transparency plots.
  ylim <- color_rsvp_residual_log_limits(d$residual_threshold)

  p <- ggplot2::ggplot(
    d,
    ggplot2::aes(
      x = text_color,
      y = residual_threshold,
      group = participant,
      shape = participant,
      color = text_color
    )
  ) +
    ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = "gray50") +
    ggplot2::geom_line(color = "gray55", linewidth = 0.4, alpha = 0.8) +
    color_rsvp_geom_points(d, size = 2.8) +
    color_rsvp_n_annotation(n_part) +
    color_rsvp_scale_color(color_levels) +
    color_rsvp_shape_scale(d$participant) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::annotation_logticks(sides = "l") +
    ggplot2::labs(
      subtitle = "Residual transparency vs text color",
      x = "Text color",
      y = "Residual transparency"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(
    p, ylim = ylim, n_cat_x = length(color_levels), n_legend = n_part
  )
}

# 6) Residual reading speed vs transparency / threshold transparency.
# One point per person: individual / that color's 0.5-log-bin geomean curve.
plot_color_speed_normalized_residual <- function(data_list, summary_list = NULL) {
  d <- prepare_color_rsvp_residual_speed(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- color_rsvp_apply_color_factor(d)
  color_levels <- attr(d, "color_levels")
  d <- d %>% dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  n_part <- color_rsvp_n_participants(d)
  xlim <- color_rsvp_log_limits(d$normalized_transparency)
  # At least 0.1–1 so 3 cm/decade matches the other color-transparency plots.
  ylim <- color_rsvp_residual_log_limits(d$residual_wpm)

  p <- ggplot2::ggplot(
    d,
    ggplot2::aes(
      x = normalized_transparency,
      y = residual_wpm,
      color = text_color,
      shape = participant,
      group = interaction(participant, text_color)
    )
  ) +
    ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = "gray50") +
    ggplot2::geom_line(linewidth = 0.35, alpha = 0.75) +
    color_rsvp_geom_points(d, size = 2.6) +
    color_rsvp_n_annotation(n_part) +
    color_rsvp_scale_color(color_levels) +
    color_rsvp_shape_scale(d$participant) +
    ggplot2::scale_x_log10(
      limits = xlim,
      breaks = color_rsvp_log_breaks_1_3(xlim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::coord_fixed(ratio = 1, xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::annotation_logticks(sides = "lb") +
    ggplot2::labs(
      subtitle = "Residual reading speed vs\nthreshold-normalized contrast",
      x = "Threshold-normalized contrast",
      y = "Residual reading speed"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(
    p, ylim = ylim, xlim = xlim, n_legend = n_part
  )
}

# sRGB (0–1) to CIE xyY. The scalar form below is the professor's function.
# It linearizes sRGB, applies the sRGB/D65 XYZ matrix, then
# x = X/(X+Y+Z), y = Y/(X+Y+Z), and Y is relative luminance (black 0, white 1).
# Full sRGB blue, srgb_to_xyY(0, 0, 1), is about (x = 0.150, y = 0.060, Y = 0.0722).
srgb_to_xyY <- function(r, g, b) {
  linear <- function(v) {
    ifelse(v <= 0.04045, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  }
  R <- linear(r)
  G <- linear(g)
  B <- linear(b)
  X <- 0.412391 * R + 0.357584 * G + 0.180481 * B
  Y <- 0.212639 * R + 0.715169 * G + 0.072192 * B
  Z <- 0.019331 * R + 0.119195 * G + 0.950532 * B
  total <- X + Y + Z
  x <- ifelse(total == 0, NA_real_, X / total)
  y <- ifelse(total == 0, NA_real_, Y / total)
  Y <- ifelse(total == 0, 0, Y)
  list(x = x, y = y, Y = Y)
}

color_rsvp_last_nonempty <- function(x) {
  x <- trimws(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) == 0) NA_character_ else x[[length(x)]]
}

color_rsvp_rgba_channels <- function(rgba) {
  rgba <- as.character(rgba)
  n <- length(rgba)
  r <- g <- b <- rep(NA_real_, n)
  ok <- !is.na(rgba) & nzchar(trimws(rgba)) & grepl("[0-9]", rgba)
  if (!any(ok)) return(list(r = r, g = g, b = b))
  parts <- strsplit(gsub("[[:space:]]+", "", rgba[ok]), ",", fixed = TRUE)
  parsed <- lapply(parts, function(p) {
    v <- suppressWarnings(as.numeric(p))
    if (length(v) < 3 || any(!is.finite(v[1:3]))) {
      return(c(NA_real_, NA_real_, NA_real_))
    }
    v[1:3]
  })
  mat <- do.call(rbind, parsed)
  r[ok] <- mat[, 1]
  g[ok] <- mat[, 2]
  b[ok] <- mat[, 3]
  list(r = r, g = g, b = b)
}

color_rsvp_first_participant <- function(df) {
  if (!is.data.frame(df) || !"participant" %in% names(df)) return(NA_character_)
  vals <- trimws(as.character(df$participant))
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (length(vals) == 0) NA_character_ else vals[[1]]
}

# Saved sRGB from the opening blocks.
# Unique hue: last adjustToUniqueHueMeanColorRGBA on "Set unique …"
#   (trial color is the fallback).
# Equiluminance: last adjustToEquiluminanceTestColorRGBA on
#   "Adjust unique … to equiluminance".
color_rsvp_saved_color_settings <- function(data_list, which = c("hue", "equiluminance")) {
  which <- match.arg(which)
  empty <- tibble::tibble(
    participant = character(),
    person_id = character(),
    prolific_id = character(),
    experiment = character(),
    text_color = character(),
    r = numeric(),
    g = numeric(),
    b = numeric(),
    x = numeric(),
    y = numeric(),
    Y = numeric()
  )
  if (length(data_list) == 0) return(empty)

  rows <- purrr::map_dfr(data_list, function(df) {
    if (!is.data.frame(df) || !"conditionName" %in% names(df)) return(NULL)
    cond <- as.character(df$conditionName)
    if (which == "hue") {
      hit <- grepl("set unique", cond, ignore.case = TRUE)
      mean_col <- "adjustToUniqueHueMeanColorRGBA"
      trial_col <- "adjustToUniqueHueColorRGBA"
      name_col <- "adjustToUniqueHueColorName"
    } else {
      hit <- grepl("equilumin", cond, ignore.case = TRUE)
      mean_col <- "adjustToEquiluminanceTestColorRGBA"
      trial_col <- NULL
      name_col <- "adjustToEquiluminanceColorName"
    }
    if (!any(hit) || !mean_col %in% names(df)) return(NULL)
    sub <- df[hit, , drop = FALSE]
    mean_sym <- rlang::sym(mean_col)
    if (name_col %in% names(sub)) {
      name_sym <- rlang::sym(name_col)
      picked <- sub %>%
        dplyr::group_by(conditionName) %>%
        dplyr::summarize(
          rgba = color_rsvp_last_nonempty(!!mean_sym),
          raw_name = color_rsvp_last_nonempty(!!name_sym),
          .groups = "drop"
        )
    } else {
      picked <- sub %>%
        dplyr::group_by(conditionName) %>%
        dplyr::summarize(
          rgba = color_rsvp_last_nonempty(!!mean_sym),
          raw_name = NA_character_,
          .groups = "drop"
        )
    }
    if (!is.null(trial_col) && trial_col %in% names(sub)) {
      trial_sym <- rlang::sym(trial_col)
      trial <- sub %>%
        dplyr::group_by(conditionName) %>%
        dplyr::summarize(
          trial_rgba = color_rsvp_last_nonempty(!!trial_sym),
          .groups = "drop"
        )
      picked <- picked %>%
        dplyr::left_join(trial, by = "conditionName") %>%
        dplyr::mutate(rgba = dplyr::coalesce(dplyr::na_if(rgba, ""), trial_rgba))
    }
    picked %>%
      dplyr::mutate(
        text_color = color_rsvp_color_from_fields(raw_name, rgba, conditionName),
        experiment = color_rsvp_experiment_from_df(df),
        prolific_id = color_rsvp_prolific_id_from_df(df, NULL),
        participant = color_rsvp_first_participant(df)
      )
  })
  if (nrow(rows) == 0) return(empty)

  ch <- color_rsvp_rgba_channels(rows$rgba)
  xy <- srgb_to_xyY(ch$r, ch$g, ch$b)
  rows %>%
    dplyr::mutate(
      r = ch$r,
      g = ch$g,
      b = ch$b,
      x = xy$x,
      y = xy$y,
      Y = xy$Y
    ) %>%
    dplyr::filter(text_color %in% c("Red", "Green", "Blue", "Yellow")) %>%
    dplyr::filter(is.finite(x), is.finite(y), is.finite(Y)) %>%
    color_rsvp_tag_persons()
}

# Red, Green, Blue, Yellow, the order requested for these figures.
color_rsvp_hue_factor <- function(d) {
  levs <- intersect(c("Red", "Green", "Blue", "Yellow"), unique(as.character(d$text_color)))
  d$text_color <- factor(as.character(d$text_color), levels = levs)
  attr(d, "color_levels") <- levs
  d
}

# All uploaded archives in one panel: one point per person and color.
# A person who set a color in several sessions (or archives) gets the mean
# chromaticity x, y and the geometric mean luminance Y of those settings.
color_rsvp_settings_per_person <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(d)
  d %>%
    dplyr::group_by(person_id, text_color) %>%
    dplyr::summarize(
      participant = dplyr::first(participant),
      prolific_id = dplyr::first(prolific_id),
      experiment = paste(sort(unique(as.character(experiment))), collapse = ", "),
      n_sessions = dplyr::n(),
      x = mean(x, na.rm = TRUE),
      y = mean(y, na.rm = TRUE),
      Y = if (all(is.finite(Y) & Y > 0)) exp(mean(log(Y))) else mean(Y, na.rm = TRUE),
      .groups = "drop"
    )
}

# Padded limits for a linear x-y plot drawn at the same physical scale on
# both axes (0.1 is the same number of cm horizontally and vertically).
color_rsvp_equal_xy_limits <- function(x, y, pad_frac = 0.06, min_span = 0.1) {
  pad_range <- function(v) {
    v <- v[is.finite(v)]
    r <- range(v)
    span <- max(diff(r), min_span)
    mid <- mean(r)
    half <- span / 2 * (1 + 2 * pad_frac)
    c(mid - half, mid + half)
  }
  list(x = pad_range(x), y = pad_range(y))
}

# Professor:
# "Visualize the unique hues. EasyEyes saves the unique hue setting as an
# sRGB triplet. Using the R code above, let’s convert that to x,y hue and
# plot the unique hue settings in an x vs. y plot, four per participant."
# Context: each person sets red, green, blue, and yellow at the start
# ("Set unique …"). The saved color is adjustToUniqueHueMeanColorRGBA,
# converted with srgb_to_xyY. Point color is that hue. Point shape is the
# person. All archives share one panel with four points per person (repeat
# settings averaged), and N counts people. x and y use the same cm per unit.
# A hue far from the cluster is a candidate for the odd reading-speed means.
plot_color_rsvp_unique_hue_xy <- function(data_list, summary_list = NULL) {
  d <- color_rsvp_saved_color_settings(data_list, "hue")
  if (nrow(d) == 0) return(NULL)
  d <- color_rsvp_settings_per_person(d)
  d <- color_rsvp_hue_factor(d)
  color_levels <- attr(d, "color_levels")
  d <- d %>% dplyr::filter(!is.na(text_color), is.finite(x), is.finite(y))
  if (nrow(d) == 0) return(NULL)
  n_part <- color_rsvp_n_participants(d)
  lims <- color_rsvp_equal_xy_limits(d$x, d$y)
  # Longer side 5.6 in; grow both sides together if the shorter is under 3 in.
  in_per_unit <- max(
    5.6 / max(diff(lims$x), diff(lims$y)),
    3 / min(diff(lims$x), diff(lims$y))
  )
  p <- ggplot2::ggplot(
    d,
    ggplot2::aes(x = x, y = y, color = text_color, shape = participant)
  ) +
    color_rsvp_geom_points(d, size = 3.2) +
    color_rsvp_n_annotation(n_part) +
    color_rsvp_scale_color(color_levels) +
    color_rsvp_shape_scale(d$participant, point_size = 3.5) +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, by = 0.1)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, by = 0.1)) +
    ggplot2::coord_fixed(ratio = 1, xlim = lims$x, ylim = lims$y, expand = FALSE) +
    ggplot2::labs(
      subtitle = "Unique hue chromaticity",
      x = "CIE x",
      y = "CIE y"
    ) +
    color_rsvp_theme()
  color_rsvp_tag_linear_panel(
    p,
    panel_w = diff(lims$x) * in_per_unit,
    panel_h = diff(lims$y) * in_per_unit,
    n_legend = n_part
  )
}

# Professor:
# "Also produce a table with each x,y and participant’s prolific id, so I
# can check whether anomalous unique hues later lead to anomalous reading
# speed."
# Context: one row per person, hue, and experiment. x and y come from the
# same srgb_to_xyY conversion as the chromaticity plot. Prolific ID is the
# full id, so a point far from the cluster can be matched to reading speed.
plot_color_rsvp_unique_hue_table <- function(data_list, summary_list = NULL) {
  d <- color_rsvp_saved_color_settings(data_list, "hue")
  if (nrow(d) == 0) return(NULL)
  d <- d %>%
    dplyr::transmute(
      prolific_id = dplyr::if_else(
        !is.na(prolific_id) & nzchar(prolific_id),
        prolific_id,
        person_id
      ),
      experiment = dplyr::if_else(is.na(experiment) | !nzchar(experiment), "session", experiment),
      color = as.character(text_color),
      x = sprintf("%.3f", x),
      y = sprintf("%.3f", y)
    ) %>%
    dplyr::mutate(color = factor(color, levels = c("Red", "Green", "Blue", "Yellow"))) %>%
    dplyr::arrange(color, prolific_id, experiment)
  header <- tibble::tibble(
    prolific_id = "Prolific ID",
    experiment = "Experiment",
    color = "Color",
    x = "x",
    y = "y",
    row = 0,
    face = "bold"
  )
  body <- d %>% dplyr::mutate(row = dplyr::row_number(), face = "plain", color = as.character(color))
  shown <- dplyr::bind_rows(header, body)
  # A text table, not a scatter. The scatter theme adds axes and shrinks
  # these rows, so this figure is rendered with theme_void only.
  p <- ggplot2::ggplot(shown, ggplot2::aes(y = row)) +
    ggplot2::geom_text(
      ggplot2::aes(x = 0, label = prolific_id, fontface = face),
      hjust = 0, size = 9.2, lineheight = 0.85
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = 4.9, label = experiment, fontface = face),
      hjust = 0, size = 9.2, lineheight = 0.85
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = 7.2, label = color, fontface = face),
      hjust = 0, size = 9.2, lineheight = 0.85
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = 8.5, label = x, fontface = face),
      hjust = 0, size = 9.2, lineheight = 0.85
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = 9.6, label = y, fontface = face),
      hjust = 0, size = 9.2, lineheight = 0.85
    ) +
    ggplot2::scale_y_reverse(expand = ggplot2::expansion(add = 0.22)) +
    ggplot2::scale_x_continuous(limits = c(0, 10.6), expand = c(0, 0)) +
    ggplot2::labs(subtitle = "Unique hue chromaticity (CIE x, y)") +
    ggplot2::theme_void(base_size = 14) +
    ggplot2::theme(
      plot.subtitle = ggplot2::element_text(size = 36, hjust = 0, margin = ggplot2::margin(0, 0, 4, 0)),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(6, 8, 4, 8)
    )
  attr(p, "hue_table") <- d
  attr(p, "plots_skip_scatter_theme") <- TRUE
  # Too tall for the Plots tab; only the Download button is shown.
  attr(p, "plots_download_only") <- TRUE
  attr(p, "plots_display_width_in") <- 11
  attr(p, "plots_display_height_in") <- max(2.4, 0.40 * nrow(shown) + 0.55)
  p
}

# Equiluminance settings as log-luminance violins: one violin per color.
# Y is relative luminance from srgb_to_xyY (0 black, 1 white) on the last
# adjustToEquiluminanceTestColorRGBA. Vertical axis is log10(Y). Individual
# points stay overlaid (participant shape) so outliers remain visible.
# All archives share one panel, one point per person and color.
plot_color_rsvp_equiluminance_y <- function(data_list, summary_list = NULL) {
  d <- color_rsvp_saved_color_settings(data_list, "equiluminance")
  if (nrow(d) == 0) return(NULL)
  d <- color_rsvp_settings_per_person(d)
  d <- color_rsvp_hue_factor(d)
  color_levels <- attr(d, "color_levels")
  d <- d %>%
    dplyr::filter(!is.na(text_color), is.finite(Y), Y > 0)
  if (nrow(d) == 0) return(NULL)

  n_part <- color_rsvp_n_participants(d)
  ylim <- color_rsvp_log_limits(d$Y)
  fill_vals <- color_rsvp_palette(color_levels)

  p <- ggplot2::ggplot(
    d,
    ggplot2::aes(x = text_color, y = Y, fill = text_color)
  ) +
    ggplot2::geom_violin(
      trim = TRUE,
      scale = "width",
      alpha = 0.55,
      color = "gray35",
      linewidth = 0.45,
      show.legend = FALSE
    ) +
    ggplot2::geom_jitter(
      ggplot2::aes(color = text_color, shape = participant),
      width = 0.12,
      height = 0,
      size = 2.8,
      alpha = 0.9
    ) +
    color_rsvp_n_annotation(n_part) +
    ggplot2::scale_fill_manual(
      values = fill_vals,
      breaks = color_levels,
      drop = FALSE,
      guide = "none"
    ) +
    color_rsvp_scale_color(color_levels) +
    color_rsvp_shape_scale(d$participant, point_size = 3.5) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::annotation_logticks(sides = "l") +
    ggplot2::labs(
      subtitle = "Equiluminance setting, log luminance Y",
      x = "Color",
      y = "Luminance Y"
    ) +
    color_rsvp_theme()
  color_rsvp_tag_linear_panel(p, panel_w = 6.6, panel_h = 4.4, n_legend = n_part)
}

plot_color_transparency_plots <- function(data_list, summary_list = NULL) {
  sep_analysis <- if (exists("analyze_color_rsvp_separability", mode = "function")) {
    analyze_color_rsvp_separability(data_list, summary_list)
  } else {
    NULL
  }
  sep_plots <- if (!is.null(sep_analysis) &&
                    exists("plot_color_rsvp_separability_all", mode = "function")) {
    plot_color_rsvp_separability_all(sep_analysis)
  } else {
    list(M1 = NULL, M2 = NULL, M3 = NULL, M4 = NULL)
  }

  list(
    threshold_individual = plot_color_threshold_individual(data_list, summary_list),
    threshold_geomean = plot_color_threshold_geomean(data_list, summary_list),
    threshold_residual = plot_color_threshold_residual(data_list, summary_list),
    speed_normalized_individual = plot_color_speed_normalized_individual(
      data_list, summary_list
    ),
    speed_normalized_geomean_binned = plot_color_speed_normalized_geomean_binned(
      data_list, summary_list
    ),
    speed_normalized_residual = plot_color_speed_normalized_residual(
      data_list, summary_list
    ),
    separability_m1 = sep_plots$M1,
    separability_m2 = sep_plots$M2,
    separability_m3 = sep_plots$M3,
    separability_m4 = sep_plots$M4,
    separability_analysis = sep_analysis,
    unique_hue_xy = plot_color_rsvp_unique_hue_xy(data_list, summary_list),
    unique_hue_table = plot_color_rsvp_unique_hue_table(data_list, summary_list),
    equiluminance_y = plot_color_rsvp_equiluminance_y(data_list, summary_list)
  )
}
