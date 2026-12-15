# RSVP reading speed vs distracting sound name (Emmalina).
# A condition counts only when soundBackground is set (wav / file name). That
# keeps Color RSVP and other RSVP studies without background sound out of these
# plots. The axis label prefers the friendly name in conditionName
# ("RSVP White Noise" → "White Noise"); if that is missing, the soundBackground
# file stem is used. Practice is skipped.
# Speed is Quest log10(duration sec) → WPM = 10^(log10(60) - questMean).

rsvp_sound_background_label <- function(sound_background) {
  sb <- trimws(as.character(sound_background))
  out <- rep(NA_character_, length(sb))
  ok <- !is.na(sb) & nzchar(sb)
  out[ok] <- tools::file_path_sans_ext(basename(sb[ok]))
  out[ok & !nzchar(out)] <- NA_character_
  out
}

# Friendly name from conditionName, only when soundBackground is present.
parse_rsvp_sound_name <- function(condition_name, sound_background = NULL) {
  cn <- trimws(as.character(condition_name))
  n <- length(cn)
  if (is.null(sound_background)) {
    has_sound <- rep(TRUE, n)
  } else {
    sb <- trimws(as.character(sound_background))
    if (length(sb) == 1L && n > 1L) sb <- rep(sb, n)
    has_sound <- !is.na(sb) & nzchar(sb)
  }
  ok <- has_sound &
    !is.na(cn) &
    grepl("^RSVP[[:space:]]+", cn, ignore.case = TRUE) &
    !grepl("practice", cn, ignore.case = TRUE) &
    # Color RSVP and similar: not a background-sound condition name.
    !grepl("fontTransparency|threshold", cn, ignore.case = TRUE)
  out <- rep(NA_character_, n)
  out[ok] <- sub("(?i)^RSVP[[:space:]]+", "", cn[ok], perl = TRUE)
  out[ok] <- trimws(out[ok])
  out[ok & !nzchar(out)] <- NA_character_
  # If the RSVP condition name is not a friendly sound label, use the file stem.
  need_fallback <- has_sound & is.na(out) &
    grepl("^RSVP[[:space:]]+", cn, ignore.case = TRUE) &
    !grepl("practice", cn, ignore.case = TRUE)
  if (any(need_fallback) && !is.null(sound_background)) {
    out[need_fallback] <- rsvp_sound_background_label(sound_background)[need_fallback]
  }
  out
}

# Quest-end rows often blank thresholdParameter / targetKind; fill from the
# same block_condition (or conditionName) earlier in the session file.
rsvp_sound_session_quest_ends <- function(df, sm = NULL) {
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

  if (!is.null(df) && is.data.frame(df) && nrow(df) > 0) {
    fill_cols <- intersect(
      c(
        "thresholdParameter", "targetKind", "block", "block_condition",
        "participant", "ProlificParticipantID", "soundBackground"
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
            (is.character(ends[[col]]) &
               !nzchar(trimws(as.character(ends[[col]]))))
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
      prolific_id = if ("ProlificParticipantID" %in% names(.)) {
        trimws(as.character(ProlificParticipantID))
      } else {
        NA_character_
      },
      conditionName = as.character(conditionName),
      thresholdParameter = if ("thresholdParameter" %in% names(.)) {
        as.character(thresholdParameter)
      } else {
        NA_character_
      },
      targetKind = if ("targetKind" %in% names(.)) {
        as.character(targetKind)
      } else {
        NA_character_
      },
      soundBackground = if ("soundBackground" %in% names(.)) {
        trimws(as.character(soundBackground))
      } else {
        NA_character_
      },
      sound_name = parse_rsvp_sound_name(conditionName, soundBackground)
    )
}

extract_rsvp_sound_speeds <- function(data_list, summary_list = NULL) {
  empty <- tibble::tibble(
    participant = character(),
    person_id = character(),
    prolific_id = character(),
    sound_name = character(),
    conditionName = character(),
    wpm = numeric(),
    experiment = character()
  )
  if (length(data_list) == 0) return(empty)

  mapped <- purrr::map_dfr(seq_along(data_list), function(i) {
    df <- data_list[[i]]
    sm <- if (!is.null(summary_list) && length(summary_list) >= i) {
      summary_list[[i]]
    } else {
      NULL
    }
    ends <- rsvp_sound_session_quest_ends(df, sm)
    if (is.null(ends) || nrow(ends) == 0) return(NULL)

    pid <- ends$participant[which(nzchar(trimws(as.character(ends$participant))))[1]]
    if ((is.na(pid) || !nzchar(pid)) &&
          is.data.frame(df) && "participant" %in% names(df)) {
      pvals <- trimws(as.character(df$participant))
      pvals <- pvals[!is.na(pvals) & nzchar(pvals)]
      pid <- if (length(pvals) > 0) pvals[[1]] else NA_character_
    }
    prolific_fallback <- NA_character_
    if (is.data.frame(df) && "ProlificParticipantID" %in% names(df)) {
      pvals <- trimws(as.character(df$ProlificParticipantID))
      pvals <- pvals[!is.na(pvals) & nzchar(pvals)]
      if (length(pvals) > 0) prolific_fallback <- pvals[[1]]
    }

    experiment <- if (is.data.frame(df) && "experiment" %in% names(df)) {
      vals <- trimws(as.character(df$experiment))
      vals <- vals[!is.na(vals) & nzchar(vals)]
      if (length(vals) > 0) vals[[1]] else NA_character_
    } else {
      NA_character_
    }

    ends %>%
      dplyr::mutate(
        participant = dplyr::coalesce(
          dplyr::na_if(trimws(as.character(participant)), ""),
          pid
        ),
        prolific_id = dplyr::coalesce(
          dplyr::na_if(trimws(as.character(prolific_id)), ""),
          prolific_fallback
        ),
        is_rsvp = grepl(
          "rsvpreading",
          gsub("[[:space:]]", "", tolower(as.character(targetKind)))
        ),
        thr = tolower(trimws(as.character(thresholdParameter))),
        is_duration = is.na(thr) | !nzchar(thr) | thr == "targetdurationsec",
        wpm = 10^(log10(60) - questMeanAtEndOfTrialsLoop),
        experiment = experiment
      ) %>%
      dplyr::filter(
        is_rsvp,
        is_duration,
        !is.na(sound_name),
        nzchar(sound_name),
        is.finite(wpm),
        wpm > 0,
        !is.na(participant),
        nzchar(participant)
      ) %>%
      dplyr::mutate(
        person_id = dplyr::if_else(
          !is.na(prolific_id) & nzchar(prolific_id),
          prolific_id,
          participant
        )
      ) %>%
      dplyr::group_by(person_id, participant, prolific_id, sound_name, experiment) %>%
      dplyr::summarize(
        wpm = exp(mean(log(wpm), na.rm = TRUE)),
        conditionName = dplyr::first(conditionName),
        .groups = "drop"
      )
  })

  if (nrow(mapped) == 0) return(empty)
  mapped
}

# Preferred sound order: Silence first (baseline), then alphabetical.
rsvp_sound_name_levels <- function(sounds) {
  sounds <- unique(as.character(sounds))
  sounds <- sounds[!is.na(sounds) & nzchar(sounds)]
  if (length(sounds) == 0) return(character())
  silence <- grepl("^silence$", sounds, ignore.case = TRUE)
  c(sort(sounds[silence]), sort(sounds[!silence]))
}

# Geometric mean ± SE of RSVP WPM vs sound name, log y axis.
# Upload every Rsvp*.results archive together; unfinished files are fine.
plot_rsvp_speed_vs_sound <- function(data_list, summary_list = NULL) {
  d <- extract_rsvp_sound_speeds(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  # One value per person × sound across archives (geomean if repeats).
  d <- d %>%
    dplyr::group_by(person_id, sound_name) %>%
    dplyr::summarize(
      wpm = exp(mean(log(wpm), na.rm = TRUE)),
      participant = dplyr::first(participant),
      .groups = "drop"
    )

  summary_df <- d %>%
    dplyr::group_by(sound_name) %>%
    dplyr::summarize(
      y_stats = list(geometric_mean_se(wpm)),
      n = dplyr::n_distinct(person_id),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      y = vapply(y_stats, function(s) unname(s["mean"]), numeric(1)),
      y_se_lower = vapply(y_stats, function(s) unname(s["se_lower"]), numeric(1)),
      y_se_upper = vapply(y_stats, function(s) unname(s["se_upper"]), numeric(1)),
      y_lo = pmax(y - y_se_lower, 1e-3),
      y_hi = y + y_se_upper
    ) %>%
    dplyr::filter(is.finite(y), y > 0)

  if (nrow(summary_df) == 0) return(NULL)

  levels <- rsvp_sound_name_levels(summary_df$sound_name)
  summary_df <- summary_df %>%
    dplyr::mutate(sound_name = factor(sound_name, levels = levels))

  n_part <- dplyr::n_distinct(d$person_id)
  ylim <- range(c(summary_df$y_lo, summary_df$y_hi, summary_df$y), na.rm = TRUE)
  ylim <- c(max(ylim[1] / 1.25, 1e-3), ylim[2] * 1.25)

  n_lab <- tibble::tibble(label = paste0("italic(N)~\"=\"~", as.integer(n_part)))

  p <- ggplot2::ggplot(
    summary_df,
    ggplot2::aes(x = sound_name, y = y, group = 1)
  ) +
    ggplot2::geom_line(color = "gray40", linewidth = 0.6) +
    ggplot2::geom_point(size = 3.2, color = "black") +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = y_lo, ymax = y_hi),
      linewidth = 0.55,
      color = "black"
    ) +
    ggpp::geom_text_npc(
      data = n_lab,
      mapping = ggplot2::aes(npcx = "left", npcy = "top", label = label),
      inherit.aes = FALSE,
      parse = TRUE,
      size = 5
    ) +
    ggplot2::scale_y_log10(
      limits = ylim,
      expand = c(0, 0)
    ) +
    ggplot2::annotation_logticks(sides = "l") +
    ggplot2::labs(
      subtitle = "RSVP reading speed vs sound name",
      x = "Sound name",
      y = "Reading speed (word/min)"
    ) +
    ggplot2::theme_bw(base_size = 14) +
    ggplot2::theme(
      legend.position = "none",
      panel.grid.minor = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 25, hjust = 1)
    )

  attr(p, "plots_display_width_in") <- max(7, 1.4 * length(levels) + 2)
  attr(p, "plots_display_height_in") <- 6.5
  p
}

# Violin of RSVP WPM per sound name: one point per person × sound.
plot_rsvp_speed_violin_by_sound <- function(data_list, summary_list = NULL) {
  d <- extract_rsvp_sound_speeds(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- d %>%
    dplyr::group_by(person_id, sound_name) %>%
    dplyr::summarize(y = exp(mean(log(wpm), na.rm = TRUE)), .groups = "drop") %>%
    dplyr::mutate(participant = person_id)

  create_violin_plot(
    d,
    "RSVP Reading Speed (word/min)",
    "RSVP Reading Speed by Sound",
    use_log_scale = TRUE,
    group_by = "sound"
  )
}
