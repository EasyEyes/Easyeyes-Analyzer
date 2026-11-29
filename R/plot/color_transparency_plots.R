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

# Always 2 columns so long prolific IDs stay readable at normal PNG legend
# text size; grow plot height instead of shrinking the font.
color_rsvp_participant_legend_ncol <- function(n) {
  n <- max(0L, as.integer(n)[1])
  if (n <= 0L) return(1L)
  2L
}

# Inches per legend column for ~20-char IDs at normal PNG legend text (~20pt).
color_rsvp_legend_col_width_in <- 4.0
# Inches per legend row at that text size (key + label + spacing).
color_rsvp_legend_row_height_in <- 0.52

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
    guide = ggplot2::guide_legend(
      ncol = color_rsvp_participant_legend_ncol(n),
      override.aes = list(size = 2.4, colour = "black", alpha = 1)
    )
  )
}

# 3 cm per log decade (factor of 10), converted to inches for Plots PNG sizing.
color_rsvp_in_per_log_decade <- 3 / 2.54

color_rsvp_threshold_breaks <- c(0.01, 0.02, 0.04, 0.10, 0.20)
color_rsvp_threshold_break_labels <- c("0.01", "0.02", "0.04", "0.10", "0.20")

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

# Residuals cluster near 1, so auto limits span << 1 decade and 3 cm/decade
# sizing collapses under the participant legend. Force at least [0.1, 1]
# (one decade); expand if data fall outside.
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
  # Tiny pad so points at the forced edges are not clipped.
  color_rsvp_log_limits(lo, hi, 1, pad_frac = 0.04, min_span = 1)
}

color_rsvp_log_breaks_1_3 <- function(lims) {
  lims <- lims[is.finite(lims) & lims > 0]
  if (length(lims) == 0) return(numeric())
  lo <- floor(log10(min(lims))) - 1L
  hi <- ceiling(log10(max(lims))) + 1L
  br <- as.vector(outer(c(1, 3), 10^(lo:hi)))
  sort(unique(br[br >= min(lims) * 0.999 & br <= max(lims) * 1.001]))
}

# Tag PNG canvas so each log decade is ~3 cm in the panel (plus chrome).
# `n_legend` reserves vertical + horizontal space for the top participant
# shape legend (long prolific IDs). Width floors at 7 in; grows only as
# needed so legend columns are not clipped.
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
    # Discrete x (4 colors): keep panel width comparable to height.
    n_cat_x <- if (is.null(n_cat_x)) 4L else as.integer(n_cat_x)
    panel_w <- max(n_cat_x * (1.4 / 2.54), panel_h * 0.9)
  }
  n_legend <- max(0L, as.integer(n_legend)[1])
  legend_ncol <- color_rsvp_participant_legend_ncol(n_legend)
  # Participant legend on top (2 cols) + text-color legend row.
  # Grow height with row count so names stay at normal font size.
  legend_h <- if (n_legend > 0) {
    n_rows <- ceiling(n_legend / legend_ncol)
    1.1 + n_rows * color_rsvp_legend_row_height_in
  } else {
    0.35
  }
  legend_w <- if (n_legend > 0) {
    legend_ncol * color_rsvp_legend_col_width_in + 0.5
  } else {
    0
  }
  # Width fits 2 long-ID columns; height grows with legend rows.
  attr(p, "plots_display_width_in") <- max(panel_w + margin_w_in, 7, legend_w)
  attr(p, "plots_display_height_in") <- panel_h + margin_h_in + legend_h
  color_rsvp_tag_plot(p)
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
    plot.margin = ggplot2::margin(
      t = 0.15, r = 0.45, b = 0.15, l = 0.2, unit = "inch"
    )
  )
}

color_rsvp_n_label <- function(n) {
  tibble::tibble(label = paste0("N=", as.integer(n)))
}

color_rsvp_theme <- function() {
  # Title/subtitle sizes come from plt_theme_scatter at render
  # (experiment name → title size 9; plot name → subtitle size 18).
  # Offsets are finalized by color_rsvp_title_offset_theme() after that.
  ggplot2::theme_bw(base_size = 14) +
    color_rsvp_title_offset_theme() +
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

  d <- d %>%
    dplyr::mutate(
      text_color = factor(text_color, levels = color_rsvp_color_levels)
    ) %>%
    dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  n_part <- dplyr::n_distinct(d$participant)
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
    ggplot2::geom_point(size = 2.8) +
    ggpp::geom_text_npc(
      data = color_rsvp_n_label(n_part),
      mapping = ggplot2::aes(npcx = "left", npcy = "top", label = label),
      inherit.aes = FALSE,
      size = 5
    ) +
    ggplot2::scale_color_manual(values = color_rsvp_text_colors, name = "Text color") +
    color_rsvp_shape_scale(d$participant) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_threshold_breaks,
      labels = color_rsvp_threshold_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::annotation_logticks(sides = "l") +
    ggplot2::labs(
      subtitle = "Individual transparency vs text color",
      x = "Text color",
      y = "Transparency"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(
    p, ylim = ylim, n_cat_x = 4L, n_legend = n_part
  )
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

  n_part <- dplyr::n_distinct(d$participant)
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
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = y_lo, ymax = y_hi),
      linewidth = 0.6,
      color = "black"
    ) +
    ggplot2::geom_point(size = 3.2) +
    ggpp::geom_text_npc(
      data = color_rsvp_n_label(n_part),
      mapping = ggplot2::aes(npcx = "left", npcy = "top", label = label),
      inherit.aes = FALSE,
      size = 5
    ) +
    ggplot2::scale_color_manual(values = color_rsvp_text_colors, name = "Text color") +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_threshold_breaks,
      labels = color_rsvp_threshold_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::annotation_logticks(sides = "l") +
    ggplot2::labs(
      subtitle = "Geometric mean transparency vs text color",
      x = "Text color",
      y = "Transparency"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(p, ylim = ylim, n_cat_x = 4L)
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

  n_part <- dplyr::n_distinct(d$participant)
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
    ggplot2::geom_point(size = 2.6) +
    ggpp::geom_text_npc(
      data = color_rsvp_n_label(n_part),
      mapping = ggplot2::aes(npcx = "left", npcy = "top", label = label),
      inherit.aes = FALSE,
      size = 5
    ) +
    ggplot2::scale_color_manual(values = color_rsvp_text_colors, name = "Text color") +
    color_rsvp_shape_scale(d$participant) +
    ggplot2::scale_x_log10(
      limits = xlim,
      breaks = color_rsvp_log_breaks_1_3(xlim),
      expand = c(0, 0)
    ) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
      expand = c(0, 0)
    ) +
    ggplot2::coord_fixed(ratio = 1, xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::annotation_logticks(sides = "lb") +
    ggplot2::labs(
      subtitle = "Individual RSVP speed vs\ntransparency / threshold transparency",
      x = "Transparency /\nthreshold transparency",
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

  n_part <- dplyr::n_distinct(d$participant)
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
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = y_lo, ymax = y_hi),
      linewidth = 0.55,
      color = "black"
    ) +
    ggplot2::geom_point(size = 3.2) +
    ggpp::geom_text_npc(
      data = color_rsvp_n_label(n_part),
      mapping = ggplot2::aes(npcx = "left", npcy = "top", label = label),
      inherit.aes = FALSE,
      size = 5
    ) +
    ggplot2::scale_color_manual(values = color_rsvp_text_colors, name = "Text color") +
    ggplot2::scale_x_log10(
      limits = xlim,
      breaks = color_rsvp_log_breaks_1_3(xlim),
      expand = c(0, 0)
    ) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
      expand = c(0, 0)
    ) +
    ggplot2::coord_fixed(ratio = 1, xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::annotation_logticks(sides = "lb") +
    ggplot2::labs(
      subtitle = "Geometric mean RSVP speed vs\ntransparency / threshold transparency",
      x = "Transparency /\nthreshold transparency",
      y = "RSVP speed (word/min)"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(p, ylim = ylim, xlim = xlim)
}

# Residual threshold = individual / geometric mean (within text color).
prepare_color_rsvp_residual_threshold <- function(data_list, summary_list = NULL) {
  empty <- tibble::tibble(
    participant = character(),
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
      participant, text_color, threshold_transparency,
      geomean_threshold, residual_threshold
    )
}

# Residual speed = individual / geometric mean
# (within text color × nominal actual transparency).
prepare_color_rsvp_residual_speed <- function(data_list, summary_list = NULL) {
  empty <- tibble::tibble(
    participant = character(),
    text_color = character(),
    actual_transparency = numeric(),
    normalized_transparency = numeric(),
    wpm = numeric(),
    geomean_wpm = numeric(),
    residual_wpm = numeric()
  )
  d <- prepare_color_rsvp_normalized_speed(data_list, summary_list)
  if (nrow(d) == 0) return(empty)

  d %>%
    dplyr::group_by(text_color, actual_transparency) %>%
    dplyr::mutate(
      geomean_wpm = exp(mean(log(wpm), na.rm = TRUE)),
      residual_wpm = wpm / geomean_wpm
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(
      is.finite(residual_wpm), residual_wpm > 0,
      is.finite(normalized_transparency), normalized_transparency > 0
    ) %>%
    dplyr::select(
      participant, text_color, actual_transparency,
      normalized_transparency, wpm, geomean_wpm, residual_wpm
    )
}

# 5) Residual threshold transparency vs text color
plot_color_threshold_residual <- function(data_list, summary_list = NULL) {
  d <- prepare_color_rsvp_residual_threshold(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- d %>%
    dplyr::mutate(
      text_color = factor(text_color, levels = color_rsvp_color_levels)
    ) %>%
    dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  n_part <- dplyr::n_distinct(d$participant)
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
    ggplot2::geom_point(size = 2.8) +
    ggpp::geom_text_npc(
      data = color_rsvp_n_label(n_part),
      mapping = ggplot2::aes(npcx = "left", npcy = "top", label = label),
      inherit.aes = FALSE,
      size = 5
    ) +
    ggplot2::scale_color_manual(values = color_rsvp_text_colors, name = "Text color") +
    color_rsvp_shape_scale(d$participant) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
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
    p, ylim = ylim, n_cat_x = 4L, n_legend = n_part
  )
}

# 6) Residual reading speed vs normalized transparency
plot_color_speed_normalized_residual <- function(data_list, summary_list = NULL) {
  d <- prepare_color_rsvp_residual_speed(data_list, summary_list)
  if (nrow(d) == 0) return(NULL)

  d <- d %>%
    dplyr::mutate(
      text_color = factor(text_color, levels = color_rsvp_color_levels)
    ) %>%
    dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  n_part <- dplyr::n_distinct(d$participant)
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
    ggplot2::geom_point(size = 2.6) +
    ggpp::geom_text_npc(
      data = color_rsvp_n_label(n_part),
      mapping = ggplot2::aes(npcx = "left", npcy = "top", label = label),
      inherit.aes = FALSE,
      size = 5
    ) +
    ggplot2::scale_color_manual(values = color_rsvp_text_colors, name = "Text color") +
    color_rsvp_shape_scale(d$participant) +
    ggplot2::scale_x_log10(
      limits = xlim,
      breaks = color_rsvp_log_breaks_1_3(xlim),
      expand = c(0, 0)
    ) +
    ggplot2::scale_y_log10(
      limits = ylim,
      breaks = color_rsvp_log_breaks_1_3(ylim),
      expand = c(0, 0)
    ) +
    ggplot2::coord_fixed(ratio = 1, xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::annotation_logticks(sides = "lb") +
    ggplot2::labs(
      subtitle = "Residual reading speed vs\ntransparency / threshold transparency",
      x = "Transparency /\nthreshold transparency",
      y = "Residual reading speed"
    ) +
    color_rsvp_theme()

  color_rsvp_tag_panel_size(
    p, ylim = ylim, xlim = xlim, n_legend = n_part
  )
}

plot_color_transparency_plots <- function(data_list, summary_list = NULL) {
  list(
    threshold_individual = plot_color_threshold_individual(data_list, summary_list),
    threshold_geomean = plot_color_threshold_geomean(data_list, summary_list),
    threshold_residual = plot_color_threshold_residual(data_list, summary_list),
    speed_normalized_individual = plot_color_speed_normalized_individual(
      data_list, summary_list
    ),
    speed_normalized_geomean = plot_color_speed_normalized_geomean(
      data_list, summary_list
    ),
    speed_normalized_residual = plot_color_speed_normalized_residual(
      data_list, summary_list
    )
  )
}
