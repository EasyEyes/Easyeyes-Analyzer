# ColorRsvp / Legge relative-transparency plots.
# Confirmed mapping (Denis, 2026-11):
#   Block 16: QUEST thresholdParameter=fontTransparency → threshold = 10^questMean
#   Blocks 17 / 18 / 19: speed at fontTransparency 1.0 / 0.22 / 0.05
#   Color from conditionName (Black / Red / Green / Blue)
#   Normalized transparency = actual / threshold (linear)

color_rsvp_text_colors <- c(
  Black = "#000000",
  Red = "#E41A1C",
  Green = "#4DAF4A",
  Blue = "#377EB8"
)

color_rsvp_color_levels <- names(color_rsvp_text_colors)

color_rsvp_participant_shapes <- c(
  16, 17, 15, 18, 3, 4, 8, 10, 0, 1, 2, 5, 6, 7, 9, 11, 12, 13, 14,
  19, 20, 21, 22, 23, 24, 25
)

parse_color_rsvp_text_color <- function(condition_name) {
  nm <- as.character(condition_name)
  out <- rep(NA_character_, length(nm))
  out[grepl("black", nm, ignore.case = TRUE)] <- "Black"
  out[grepl("red", nm, ignore.case = TRUE)] <- "Red"
  out[grepl("green", nm, ignore.case = TRUE)] <- "Green"
  out[grepl("blue", nm, ignore.case = TRUE)] <- "Blue"
  out
}

parse_color_rsvp_actual_transparency <- function(condition_name,
                                                  font_transparency = NULL,
                                                  block = NULL) {
  nm <- as.character(condition_name)
  out <- suppressWarnings(as.numeric(font_transparency))
  if (is.null(out) || length(out) != length(nm)) {
    out <- rep(NA_real_, length(nm))
  }

  # Prefer values encoded in conditionName (reliable on quest-end rows).
  from_name <- dplyr::case_when(
    grepl("\\b1\\.0\\b|\\b1\\b.*fontTransparency", nm, ignore.case = TRUE) &
      grepl("fontTransparency", nm, ignore.case = TRUE) &
      !grepl("threshold", nm, ignore.case = TRUE) ~ 1.0,
    grepl("0\\.22", nm) ~ 0.22,
    grepl("0\\.05", nm) ~ 0.05,
    TRUE ~ NA_real_
  )
  out <- dplyr::coalesce(from_name, out)

  if (!is.null(block)) {
    b <- suppressWarnings(as.integer(block))
    out <- dplyr::coalesce(
      out,
      dplyr::case_when(
        b == 17L ~ 1.0,
        b == 18L ~ 0.22,
        b == 19L ~ 0.05,
        TRUE ~ NA_real_
      )
    )
  }
  out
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
        "actualFontTransparency", "block", "block_condition", "participant"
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
      block = suppressWarnings(as.integer(block)),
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
      text_color = parse_color_rsvp_text_color(conditionName),
      is_practice = grepl("practice", conditionName, ignore.case = TRUE)
    ) %>%
    dplyr::filter(!is.na(text_color), !is_practice)
}

extract_color_rsvp_thresholds <- function(data_list, summary_list = NULL) {
  empty <- tibble::tibble(
    participant = character(),
    text_color = character(),
    threshold_transparency = numeric(),
    block = integer(),
    conditionName = character()
  )
  if (length(data_list) == 0) return(empty)

  purrr::map_dfr(seq_along(data_list), function(i) {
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

    ends %>%
      dplyr::filter(
        (block == 16L) |
          (
            grepl("threshold", conditionName, ignore.case = TRUE) &
              grepl("fontTransparency", conditionName, ignore.case = TRUE) &
              !grepl("practice", conditionName, ignore.case = TRUE)
          )
      ) %>%
      dplyr::filter(is.na(block) | block == 16L) %>%
      dplyr::mutate(
        participant = dplyr::coalesce(
          dplyr::na_if(trimws(as.character(participant)), ""),
          pid
        ),
        threshold_transparency = 10^questMeanAtEndOfTrialsLoop
      ) %>%
      dplyr::filter(
        is.finite(threshold_transparency),
        threshold_transparency > 0,
        !is.na(participant),
        nzchar(participant)
      ) %>%
      dplyr::group_by(participant, text_color) %>%
      dplyr::summarize(
        threshold_transparency = exp(mean(log(threshold_transparency), na.rm = TRUE)),
        block = dplyr::first(block),
        conditionName = dplyr::first(conditionName),
        .groups = "drop"
      )
  }) %>%
    {
      if (nrow(.) == 0) empty else .
    }
}

extract_color_rsvp_speeds <- function(data_list, summary_list = NULL) {
  empty <- tibble::tibble(
    participant = character(),
    text_color = character(),
    actual_transparency = numeric(),
    wpm = numeric(),
    block = integer(),
    conditionName = character()
  )
  if (length(data_list) == 0) return(empty)

  purrr::map_dfr(seq_along(data_list), function(i) {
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

    ends %>%
      dplyr::mutate(
        participant = dplyr::coalesce(
          dplyr::na_if(trimws(as.character(participant)), ""),
          pid
        ),
        actual_transparency = parse_color_rsvp_actual_transparency(
          conditionName, fontTransparency, block
        ),
        is_speed = block %in% c(17L, 18L, 19L) |
          (
            !grepl("threshold", conditionName, ignore.case = TRUE) &
              grepl("fontTransparency", conditionName, ignore.case = TRUE) &
              grepl("RSVP", conditionName, ignore.case = TRUE)
          ) |
          tolower(thresholdParameter) == "targetdurationsec"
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
      dplyr::group_by(participant, text_color, actual_transparency) %>%
      dplyr::summarize(
        wpm = exp(mean(log(wpm), na.rm = TRUE)),
        block = dplyr::first(block),
        conditionName = dplyr::first(conditionName),
        .groups = "drop"
      )
  }) %>%
    {
      if (nrow(.) == 0) empty else .
    }
}

prepare_color_rsvp_normalized_speed <- function(data_list, summary_list = NULL) {
  empty <- tibble::tibble(
    participant = character(),
    text_color = character(),
    actual_transparency = numeric(),
    threshold_transparency = numeric(),
    normalized_transparency = numeric(),
    wpm = numeric()
  )
  thr <- extract_color_rsvp_thresholds(data_list, summary_list)
  spd <- extract_color_rsvp_speeds(data_list, summary_list)
  if (nrow(thr) == 0 || nrow(spd) == 0) return(empty)

  spd %>%
    dplyr::inner_join(
      thr %>% dplyr::select(participant, text_color, threshold_transparency),
      by = c("participant", "text_color")
    ) %>%
    dplyr::mutate(
      normalized_transparency = actual_transparency / threshold_transparency
    ) %>%
    dplyr::filter(
      is.finite(normalized_transparency),
      normalized_transparency > 0,
      is.finite(wpm),
      wpm > 0
    ) %>%
    dplyr::select(
      participant, text_color, actual_transparency,
      threshold_transparency, normalized_transparency, wpm
    )
}

color_rsvp_shape_scale <- function(participants) {
  participants <- sort(unique(as.character(participants)))
  participants <- participants[!is.na(participants) & nzchar(participants)]
  n <- length(participants)
  if (n == 0) return(ggplot2::scale_shape_discrete(guide = "none"))
  shapes <- rep_len(color_rsvp_participant_shapes, n)
  names(shapes) <- participants
  ggplot2::scale_shape_manual(
    values = shapes,
    name = NULL,
    guide = ggplot2::guide_legend(ncol = 4)
  )
}

color_rsvp_theme <- function() {
  # Title/subtitle sizes come from plt_theme_scatter at render
  # (experiment name → title size 9; plot name → subtitle size 18),
  # matching violin plots.
  ggplot2::theme_bw(base_size = 14) +
    ggplot2::theme(
      plot.title.position = "panel",
      plot.subtitle = ggplot2::element_text(margin = ggplot2::margin(b = 8)),
      legend.position = "right",
      panel.grid.minor = ggplot2::element_blank()
    )
}

# 1) Individual transparency threshold vs text color
plot_color_threshold_individual <- function(data_list, summary_list = NULL) {
  d <- extract_color_rsvp_thresholds(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- d %>%
    dplyr::mutate(
      text_color = factor(text_color, levels = color_rsvp_color_levels)
    ) %>%
    dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  ggplot2::ggplot(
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
    ggplot2::geom_point(size = 2.8) +
    ggplot2::scale_color_manual(values = color_rsvp_text_colors, name = "Text color") +
    color_rsvp_shape_scale(d$participant) +
    ggplot2::scale_y_log10() +
    ggplot2::annotation_logticks(sides = "l") +
    ggplot2::labs(
      subtitle = "Individual transparency threshold vs text color",
      x = "Text color",
      y = "Threshold transparency"
    ) +
    color_rsvp_theme()
}

# 2) Geometric mean transparency threshold ±SE vs text color
plot_color_threshold_geomean <- function(data_list, summary_list = NULL) {
  d <- extract_color_rsvp_thresholds(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- d %>%
    dplyr::mutate(
      text_color = factor(text_color, levels = color_rsvp_color_levels)
    ) %>%
    dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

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

  ggplot2::ggplot(
    summary_df,
    ggplot2::aes(
      x = text_color,
      y = mean_val,
      color = text_color,
      group = 1
    )
  ) +
    ggplot2::geom_line(color = "gray40", linewidth = 0.6) +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        ymin = pmax(mean_val - se_lower, 1e-6),
        ymax = mean_val + se_upper
      ),
      width = 0.12,
      linewidth = 0.6,
      color = "black"
    ) +
    ggplot2::geom_point(size = 3.2) +
    ggplot2::scale_color_manual(values = color_rsvp_text_colors, name = "Text color") +
    ggplot2::scale_y_log10() +
    ggplot2::annotation_logticks(sides = "l") +
    ggplot2::labs(
      subtitle = "Geometric mean transparency threshold vs text color",
      x = "Text color",
      y = "Threshold transparency"
    ) +
    color_rsvp_theme()
}

# 3) Individual speed vs normalized transparency
plot_color_speed_normalized_individual <- function(data_list, summary_list = NULL) {
  d <- prepare_color_rsvp_normalized_speed(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- d %>%
    dplyr::mutate(
      text_color = factor(text_color, levels = color_rsvp_color_levels)
    ) %>%
    dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  ggplot2::ggplot(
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
    ggplot2::geom_point(size = 2.6) +
    ggplot2::scale_color_manual(values = color_rsvp_text_colors, name = "Text color") +
    color_rsvp_shape_scale(d$participant) +
    ggplot2::scale_x_log10() +
    ggplot2::scale_y_log10() +
    ggplot2::annotation_logticks(sides = "lb") +
    ggplot2::labs(
      subtitle = "Individual RSVP speed vs normalized transparency",
      x = "Transparency / threshold transparency",
      y = "RSVP reading speed (word/min)"
    ) +
    color_rsvp_theme()
}

# 4) Geometric mean speed vs normalized transparency ±SE
plot_color_speed_normalized_geomean <- function(data_list, summary_list = NULL) {
  d <- prepare_color_rsvp_normalized_speed(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- d %>%
    dplyr::mutate(
      text_color = factor(text_color, levels = color_rsvp_color_levels),
      # Bin by nominal actual transparency so geomean is at each tested level.
      actual_transparency = factor(
        actual_transparency,
        levels = c(1, 0.22, 0.05)
      )
    ) %>%
    dplyr::filter(!is.na(text_color), !is.na(actual_transparency))
  if (nrow(d) == 0) return(NULL)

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

  ggplot2::ggplot(
    summary_df,
    ggplot2::aes(
      x = x,
      y = y,
      color = text_color,
      group = text_color
    )
  ) +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        ymin = pmax(y - y_se_lower, 1e-3),
        ymax = y + y_se_upper
      ),
      width = 0,
      linewidth = 0.55,
      color = "black"
    ) +
    ggplot2::geom_point(size = 3.2) +
    ggplot2::scale_color_manual(values = color_rsvp_text_colors, name = "Text color") +
    ggplot2::scale_x_log10() +
    ggplot2::scale_y_log10() +
    ggplot2::annotation_logticks(sides = "lb") +
    ggplot2::labs(
      subtitle = "Geometric mean RSVP speed vs normalized transparency",
      x = "Transparency / threshold transparency",
      y = "RSVP reading speed (word/min)"
    ) +
    color_rsvp_theme()
}

plot_color_transparency_plots <- function(data_list, summary_list = NULL) {
  list(
    threshold_individual = plot_color_threshold_individual(data_list, summary_list),
    threshold_geomean = plot_color_threshold_geomean(data_list, summary_list),
    speed_normalized_individual = plot_color_speed_normalized_individual(
      data_list, summary_list
    ),
    speed_normalized_geomean = plot_color_speed_normalized_geomean(
      data_list, summary_list
    )
  )
}
