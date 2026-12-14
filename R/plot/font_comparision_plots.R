library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)

# Function to calculate geometric mean and standard error
geometric_mean_se <- function(x) {
  x <- x[!is.na(x) & x > 0]
  
  if (length(x) == 0) {
    return(c(mean = NA, se_lower = NA, se_upper = NA))
  }
  
  # CRITICAL FIX: Handle single data points properly
  if (length(x) == 1) {
    # For single data point, mean is the value itself, SE is 0
    geom_mean <- x[1]
    return(c(mean = geom_mean, se_lower = 0, se_upper = 0))
  }
  
  # For multiple data points, calculate geometric mean and SE normally
  log_x <- log(x)
  log_mean <- mean(log_x)
  log_se <- sd(log_x) / sqrt(length(log_x))
  geom_mean <- exp(log_mean)
  se_lower <- geom_mean - exp(log_mean - log_se)
  se_upper <- exp(log_mean + log_se) - geom_mean
  
  c(mean = geom_mean, se_lower = se_lower, se_upper = se_upper)
}

# Function to calculate ordinary mean and standard error
ordinary_mean_se <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(c(mean = NA, se = NA))
  c(mean = mean(x), se = sd(x) / sqrt(length(x)))
}

# Main function to create font comparison plots (fixed)
# font_colors_map: optional tibble with columns font,color OR named vector font->color
plot_font_comparison <- function(df_list, font_colors_map = NULL) {
  # Extract data for each measure
  crowding_data <- df_list$crowding %>%
    mutate(measure = 10^log_crowding_distance_deg) %>%
    select(participant, font, measure, any_of("phase"))
  
  rsvp_data <- df_list$rsvp %>%
    mutate(measure = 10^block_avg_log_WPM) %>%
    select(participant, font, measure, any_of("phase"))
  
  reading_data <- df_list$reading %>%
    mutate(measure =  10^log_WPM) %>%
    select(participant, font, measure, any_of("phase"))
  
  acuity_data <- df_list$acuity %>%
    mutate(measure = 10^questMeanAtEndOfTrialsLoop) %>%
    select(participant, font, measure, any_of("phase"))
  
  comfort_data <- df_list$comfort %>%
    mutate(measure = questionAndAnswerResponse) %>%
    filter(!is.na(measure)) %>%
    select(participant, font, measure, any_of("phase"))
  
  beauty_data <- df_list$beauty %>%
    mutate(measure = questionAndAnswerResponse) %>%
    filter(!is.na(measure)) %>%
    select(participant, font, measure, any_of("phase"))
  
  familiarity_data <- df_list$familiarity %>%
    mutate(measure = questionAndAnswerResponse) %>%
    filter(!is.na(measure)) %>%
    select(participant, font, measure, any_of("phase"))

  # ---- helper: dynamic y-limits from mean ± SE ----
  compute_y_limits <- function(df_summary, use_log) {
    if (nrow(df_summary) == 0) return(NULL)
    low  <- pmax(df_summary$mean_val - df_summary$se_lower, if (use_log) 1e-4 else -Inf)
    high <- df_summary$mean_val + df_summary$se_upper
    rng  <- range(c(low, high), na.rm = TRUE)
    if (use_log) {
      # multiplicative padding; keep > 0
      lo <- max(rng[1] / 1.25, 1e-4)
      hi <- rng[2] * 1.25
    } else {
      pad <- diff(rng) * 0.10
      if (!is.finite(pad) || pad == 0) pad <- max(1, rng[2] * 0.10)
      lo <- max(0, rng[1] - pad)   # clamp to 0 for linear scales
      hi <- rng[2] + pad
    }
    c(lo, hi)
  }

  # ---- helper: one plot ----
  create_font_plot <- function(data, title, ylabel,
                               use_log_scale = TRUE,
                               use_geometric_mean = TRUE,
                               abbreviate_fonts = FALSE) {
    if (nrow(data) == 0) return(NULL)

    # Each participant counts once per font (and phase): average their
    # sessions / repeats first, then take mean ± SE across participants.
    if (!"phase" %in% names(data)) data$phase <- ""
    data <- data %>%
      mutate(phase = ifelse(is.na(phase), "", as.character(phase))) %>%
      filter(is.finite(measure), !use_geometric_mean | measure > 0) %>%
      group_by(participant, font, phase) %>%
      summarise(
        measure = if (use_geometric_mean) exp(mean(log(measure))) else mean(measure),
        .groups = "drop"
      )
    if (nrow(data) == 0) return(NULL)
    by_phase <- any(data$phase %in% c("pre", "training", "post"))
    if (by_phase) {
      phase_levels <- c(pre = "Pre-test", post = "Post-test", training = "Training")
      data <- data %>%
        filter(phase %in% names(phase_levels)) %>%
        mutate(phase = factor(unname(phase_levels[phase]), levels = unname(phase_levels)))
    }
    
    # summary stats
    if (use_geometric_mean) {
      summary_data <- data %>%
        group_by(font, phase) %>%
        summarise(stats = list(geometric_mean_se(measure)), .groups = "drop") %>%
        mutate(
          mean_val = map_dbl(stats, ~ .x["mean"]),
          se_lower = map_dbl(stats, ~ .x["se_lower"]),
          se_upper = map_dbl(stats, ~ .x["se_upper"])
        ) %>%
        select(-stats)
    } else {
      summary_data <- data %>%
        group_by(font, phase) %>%
        summarise(stats = list(ordinary_mean_se(measure)), .groups = "drop") %>%
        mutate(
          mean_val = map_dbl(stats, ~ .x["mean"]),
          se_val   = map_dbl(stats, ~ .x["se"]),
          se_lower = se_val,
          se_upper = se_val
        ) %>%
        select(-stats, -se_val)
    }
    
    summary_data <- summary_data %>%
      filter(!is.na(mean_val), !is.na(se_lower), !is.na(se_upper), mean_val > 0)

    if (nrow(summary_data) == 0) return(ggplot())

    # add participant counts
    participant_counts <- data %>%
      group_by(font, phase) %>%
      summarise(n_participants = n_distinct(participant), .groups = "drop")
    summary_data <- left_join(summary_data, participant_counts, by = c("font", "phase"))

         # ---- alphabetical font order ----
     font_levels <- summary_data %>% distinct(font) %>% arrange(font) %>% pull(font) %>% as.character()
     summary_data$font <- factor(summary_data$font, levels = font_levels)

    # colors from provided mapping; fallback if missing
    if (!is.null(font_colors_map)) {
      if (is.data.frame(font_colors_map) && all(c("font","color") %in% names(font_colors_map))) {
        cols_map <- stats::setNames(font_colors_map$color, font_colors_map$font)
      } else if (is.vector(font_colors_map) && !is.null(names(font_colors_map))) {
        cols_map <- font_colors_map
      } else {
        cols_map <- NULL
      }
    } else {
      cols_map <- NULL
    }
    needed <- levels(summary_data$font)
    if (!is.null(cols_map)) {
      # Use mapped where available, fill missing with a palette
      missing <- setdiff(needed, names(cols_map))
      if (length(missing) > 0) {
        fill <- grDevices::rainbow(length(missing))
        names(fill) <- missing
        cols_map <- c(cols_map, fill)
      }
      font_colors <- cols_map[needed]
      names(font_colors) <- needed
    } else {
      cols <- grDevices::rainbow(length(needed))
      names(cols) <- needed
      font_colors <- cols
    }

    # ---- dynamic y-limits ----
    y_limits <- compute_y_limits(summary_data, use_log = (use_log_scale && use_geometric_mean))
    baseline <- y_limits[1]

    # label as low as possible without touching the axis
    label_y <- if (use_log_scale && use_geometric_mean) {
      baseline * 1.06
    } else {
      baseline + diff(y_limits) * 0.02
    }

    # 140% of prior sizes; leave plot subtitle/title (filename) alone for plt_theme
    text_scale <- 1.4

    # Size N= labels to nearly fill each bar's width (bars get narrower with more fonts).
    # geom_rect uses ±0.35 → bar fills 70% of a category slot; panel ~6" of the 8" plot.
    n_fonts <- dplyr::n_distinct(summary_data$font)
    bar_width_mm <- (6 * 0.70 / max(n_fonts, 1)) * 25.4
    # "~N=" / "XX" ≈ 2 glyphs; ggplot size is mm (~0.55×size per character width).
    n_label_size <- (0.90 * bar_width_mm) / (2 * 0.55)
    n_label_size <- max(2.2, min(7.5, n_label_size))

    # plot
    p <- ggplot(summary_data, aes(x = font, fill = font)) +
      # bars drawn with explicit baseline to support log scale
      geom_rect(
        aes(
          xmin = as.numeric(font) - 0.35,
          xmax = as.numeric(font) + 0.35,
          ymin = baseline,
          ymax = mean_val
        ),
        alpha = 0.85,
        color = NA
      ) +
      geom_errorbar(
        aes(ymin = pmax(mean_val - se_lower, if (use_log_scale && use_geometric_mean) 1e-4 else -Inf),
            ymax = mean_val + se_upper),
        width = 0, linewidth = 1, color = "black"
      ) +
      geom_text(
        aes(label = paste0("N=\n", n_participants), y = label_y),
        vjust = 0,
        size = n_label_size,
        lineheight = 0.95,
        color = "black",
        fontface = "plain"
      ) +
      scale_fill_manual(values = font_colors, guide = "none") +
      theme_minimal(base_size = 12) +
      theme(
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA),
        axis.text.x = element_text(size = 9 * text_scale, color = "black", angle = 45, hjust = 1, vjust = 1),
        axis.ticks.x = element_line(color = "black"),
        axis.text.y = element_text(size = 10 * text_scale, color = "black"),
        axis.title.x = element_text(size = 12 * text_scale, margin = margin(t = 10), color = "black"),
        axis.title.y = element_text(size = 12 * text_scale, margin = margin(r = 10), color = "black"),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        panel.grid.major.y = element_line(color = "gray90", size = 0.3),
        panel.grid.minor.y = element_blank(),
        axis.line = element_line(color = "black", size = 0.5)
      ) +
      labs(x = "Font", y = ylabel)

    if (abbreviate_fonts) {
      p <- p + scale_x_discrete(labels = font_comparison_axis_label)
    }

    if (use_log_scale && use_geometric_mean) {
      p <- p + scale_y_log10(limits = y_limits, expand = c(0, 0)) +
        annotation_logticks(sides = "l",
                            short = unit(2, "pt"),
                            mid   = unit(2, "pt"),
                            long  = unit(7, "pt"))
    } else {
      p <- p + scale_y_continuous(limits = y_limits, expand = c(0, 0))
    }
    if (by_phase) {
      n_panels <- dplyr::n_distinct(summary_data$phase)
      p <- p +
        facet_wrap(~phase, nrow = 1, drop = TRUE) +
        theme(strip.text = element_text(size = 12 * text_scale, color = "black"))
      attr(p, "plots_display_width_in") <- max(8, 1 + n_panels * (0.9 * n_fonts + 1.2))
    }
    p
  }

  # Build plots (ylims now dynamic—don’t pass them)
  plots <- list(
    rsvp    = create_font_plot(rsvp_data,    "RSVP",   "RSVP Reading Speed (WPM)",            use_log_scale = TRUE,  use_geometric_mean = TRUE),
    crowding= create_font_plot(crowding_data,"Crowding","Crowding Distance (deg)",            use_log_scale = TRUE,  use_geometric_mean = TRUE),
    reading = create_font_plot(reading_data, "Reading","Ordinary Reading Speed (WPM)",        use_log_scale = TRUE,  use_geometric_mean = TRUE),
    acuity  = create_font_plot(acuity_data,  "Acuity", "Acuity (deg)",
                               use_log_scale = TRUE,  use_geometric_mean = TRUE,
                               abbreviate_fonts = TRUE),
    comfort = create_font_plot(comfort_data, "Comfort","Comfort Rating",                      use_log_scale = FALSE, use_geometric_mean = FALSE),
    beauty  = create_font_plot(beauty_data,  "Beauty", "Beauty Rating",                       use_log_scale = FALSE, use_geometric_mean = FALSE),
    familiarity  = create_font_plot(familiarity_data,  "Familiarity", "Familiarity",          use_log_scale = FALSE, use_geometric_mean = FALSE)
  )

  return(plots)
}
