# ColorRSVP transparency-threshold separability analysis.
# Tests whether individual thresholds separate into a text-color factor and an
# observer factor (leave-one-out, means on log10 scale).
#
# Terminology: Anna's "opacity" == transparency / threshold transparency.
# White is included when present in the uploaded data.
#
# Coefficient inference prefers observer-clustered SEs (Liang–Zeger / CR1);
# bootstrap-over-observers is available as a fallback.

color_rsvp_separability_threshold_max <- 1

# Cluster-robust sandwich VCOV for lm (CR1 finite-sample correction).
color_rsvp_vcov_cluster <- function(model, cluster) {
  cluster <- droplevels(as.factor(cluster))
  X <- stats::model.matrix(model)
  e <- stats::residuals(model)
  n <- nrow(X)
  k <- ncol(X)
  if (n < 2 || k < 1) {
    return(stats::vcov(model))
  }
  meat <- matrix(0, k, k)
  for (g in levels(cluster)) {
    idx <- which(cluster == g)
    if (length(idx) < 1) next
    Xi <- X[idx, , drop = FALSE]
    ei <- e[idx]
    score <- crossprod(Xi, ei)
    meat <- meat + tcrossprod(as.numeric(score))
  }
  bread <- tryCatch(solve(crossprod(X)), error = function(err) NULL)
  if (is.null(bread)) {
    return(stats::vcov(model))
  }
  G <- nlevels(cluster)
  dfc <- if (G > 1 && n > k) {
    (G / (G - 1)) * ((n - 1) / (n - k))
  } else {
    1
  }
  v <- dfc * bread %*% meat %*% bread
  colnames(v) <- rownames(v) <- colnames(X)
  v
}

color_rsvp_coef_table_clustered <- function(model, cluster, se_method = "clustered_by_observer") {
  b <- stats::coef(model)
  V <- color_rsvp_vcov_cluster(model, cluster)
  se <- sqrt(pmax(diag(V), 0))
  G <- nlevels(droplevels(as.factor(cluster)))
  df <- max(G - 1L, 1L)
  tstat <- b / se
  p <- 2 * stats::pt(-abs(tstat), df = df)
  crit <- stats::qt(0.975, df = df)
  tibble::tibble(
    term = names(b),
    estimate = as.numeric(b),
    std_error = as.numeric(se),
    ci_low = as.numeric(b - crit * se),
    ci_high = as.numeric(b + crit * se),
    p_value = as.numeric(p),
    df_cluster = df,
    se_method = se_method
  )
}

# Prepare one threshold per person × color; exclude threshold > 1.
# Returns list(data, n_excluded_gt1, n_participants, colors_used).
prepare_color_rsvp_separability_data <- function(data_list,
                                                  summary_list = NULL,
                                                  max_threshold = color_rsvp_separability_threshold_max) {
  empty <- list(
    data = tibble::tibble(
      person_id = character(),
      participant = character(),
      prolific_id = character(),
      text_color = character(),
      threshold_transparency = numeric(),
      log_threshold = numeric(),
      color_factor = numeric(),
      observer_factor = numeric(),
      residual = numeric()
    ),
    n_excluded_gt1 = 0L,
    n_before_gt1 = 0L,
    n_participants = 0L,
    colors_used = character(),
    note = "No ColorRSVP threshold data"
  )

  if (!exists("extract_color_rsvp_thresholds", mode = "function")) {
    empty$note <- "extract_color_rsvp_thresholds() unavailable"
    return(empty)
  }
  thr <- extract_color_rsvp_thresholds(data_list, summary_list)
  if (is.null(thr) || nrow(thr) == 0) return(empty)

  thr <- thr %>%
    dplyr::filter(
      is.finite(threshold_transparency),
      threshold_transparency > 0,
      !is.na(text_color),
      nzchar(as.character(text_color))
    )
  if (!"person_id" %in% names(thr)) {
    thr <- color_rsvp_tag_persons(thr)
  }
  thr <- thr %>%
    dplyr::mutate(
      text_color = as.character(text_color),
      person_id = as.character(person_id)
    )

  n_before <- nrow(thr)
  n_excl <- sum(thr$threshold_transparency > max_threshold, na.rm = TRUE)
  thr <- thr %>% dplyr::filter(threshold_transparency <= max_threshold)
  if (nrow(thr) == 0) {
    empty$n_excluded_gt1 <- as.integer(n_excl)
    empty$n_before_gt1 <- as.integer(n_before)
    empty$note <- paste0(
      "All ", n_before, " thresholds were > ", max_threshold
    )
    return(empty)
  }

  # One row per person × color (geo-mean already applied upstream).
  thr <- thr %>%
    dplyr::group_by(person_id, text_color) %>%
    dplyr::summarize(
      participant = dplyr::first(participant),
      prolific_id = dplyr::first(prolific_id),
      threshold_transparency = exp(mean(log(threshold_transparency), na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    dplyr::mutate(log_threshold = log10(threshold_transparency))

  # Leave-one-out color factor: mean log threshold for that color, excluding person.
  thr <- thr %>%
    dplyr::group_by(text_color) %>%
    dplyr::mutate(
      .color_sum = sum(log_threshold),
      .color_n = dplyr::n(),
      color_factor = dplyr::if_else(
        .color_n > 1,
        (.color_sum - log_threshold) / (.color_n - 1),
        NA_real_
      )
    ) %>%
    dplyr::ungroup()

  # Residual vs LOO color factor; observer factor = mean residual excluding current color.
  thr <- thr %>%
    dplyr::mutate(residual = log_threshold - color_factor) %>%
    dplyr::group_by(person_id) %>%
    dplyr::mutate(
      .obs_sum = sum(residual, na.rm = TRUE),
      .obs_n = sum(is.finite(residual)),
      observer_factor = dplyr::if_else(
        .obs_n > 1 & is.finite(residual),
        (.obs_sum - residual) / (.obs_n - 1),
        NA_real_
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      -dplyr::any_of(c(".color_sum", ".color_n", ".obs_sum", ".obs_n"))
    ) %>%
    dplyr::filter(
      is.finite(log_threshold),
      is.finite(color_factor),
      is.finite(observer_factor)
    )

  list(
    data = thr,
    n_excluded_gt1 = as.integer(n_excl),
    n_before_gt1 = as.integer(n_before),
    n_participants = as.integer(dplyr::n_distinct(thr$person_id)),
    colors_used = sort(unique(thr$text_color)),
    note = NULL
  )
}

color_rsvp_fit_separability_models <- function(d) {
  if (is.null(d) || nrow(d) < 4) {
    return(NULL)
  }
  d <- as.data.frame(d)
  models <- list(
    M1 = tryCatch(
      stats::lm(
        log_threshold ~ color_factor * observer_factor,
        data = d
      ),
      error = function(e) NULL
    ),
    M2 = tryCatch(
      stats::lm(
        log_threshold ~ color_factor + observer_factor,
        data = d
      ),
      error = function(e) NULL
    ),
    M3 = tryCatch(
      stats::lm(log_threshold ~ color_factor, data = d),
      error = function(e) NULL
    ),
    M4 = tryCatch(
      stats::lm(log_threshold ~ observer_factor, data = d),
      error = function(e) NULL
    )
  )
  models
}

color_rsvp_model_formulas <- c(
  M1 = "log10(threshold) ~ color_factor * observer_factor",
  M2 = "log10(threshold) ~ color_factor + observer_factor",
  M3 = "log10(threshold) ~ color_factor",
  M4 = "log10(threshold) ~ observer_factor"
)

color_rsvp_model_metrics <- function(model, d) {
  if (is.null(model)) {
    return(tibble::tibble(
      r_squared = NA_real_, adj_r_squared = NA_real_,
      aic = NA_real_, rmse = NA_real_, n = 0L
    ))
  }
  s <- summary(model)
  pred <- stats::predict(model, newdata = d)
  obs <- d$log_threshold
  tibble::tibble(
    r_squared = unname(s$r.squared),
    adj_r_squared = unname(s$adj.r.squared),
    aic = stats::AIC(model),
    rmse = sqrt(mean((obs - pred)^2, na.rm = TRUE)),
    n = length(stats::residuals(model))
  )
}

# Full analysis bundle for ANOVA page + plots/script.
analyze_color_rsvp_separability <- function(data_list, summary_list = NULL) {
  prep <- prepare_color_rsvp_separability_data(data_list, summary_list)
  d <- prep$data
  if (nrow(d) == 0) {
    return(list(
      ok = FALSE,
      prep = prep,
      models = NULL,
      coef_tables = list(),
      metrics = tibble::tibble(),
      comparisons = tibble::tibble(),
      predictions = tibble::tibble(),
      se_method = "clustered_by_observer",
      footnote = if (!is.null(prep$note)) prep$note else "No data"
    ))
  }

  models <- color_rsvp_fit_separability_models(d)
  se_method <- "clustered_by_observer"
  coef_tables <- list()
  metrics_rows <- list()
  pred_rows <- list()

  for (nm in names(models)) {
    m <- models[[nm]]
    if (is.null(m)) next
    coef_tables[[nm]] <- color_rsvp_coef_table_clustered(
      m, d$person_id, se_method = se_method
    )
    met <- color_rsvp_model_metrics(m, d)
    met$model <- nm
    met$formula <- unname(color_rsvp_model_formulas[[nm]])
    metrics_rows[[nm]] <- met
    pred_rows[[nm]] <- tibble::tibble(
      model = nm,
      person_id = d$person_id,
      participant = d$participant,
      text_color = d$text_color,
      actual = d$threshold_transparency,
      actual_log10 = d$log_threshold,
      predicted_log10 = as.numeric(stats::predict(m, newdata = d)),
      predicted = 10^as.numeric(stats::predict(m, newdata = d))
    )
  }

  metrics <- dplyr::bind_rows(metrics_rows)
  predictions <- dplyr::bind_rows(pred_rows)

  # Nested model comparisons (OLS ANOVA; coefficient SEs remain clustered).
  comparisons <- tibble::tibble()
  if (!is.null(models$M1) && !is.null(models$M2) &&
        !is.null(models$M3) && !is.null(models$M4)) {
    comparisons <- tryCatch({
      a12 <- stats::anova(models$M2, models$M1)
      a23 <- stats::anova(models$M3, models$M2)
      a24 <- stats::anova(models$M4, models$M2)
      tibble::tibble(
        comparison = c("M1 vs M2 (interaction)", "M2 vs M3 (add observer)", "M2 vs M4 (add color)"),
        rss_reduced = c(a12$RSS[1], a23$RSS[1], a24$RSS[1]),
        rss_full = c(a12$RSS[2], a23$RSS[2], a24$RSS[2]),
        F = c(a12$F[2], a23$F[2], a24$F[2]),
        p_value = c(a12$`Pr(>F)`[2], a23$`Pr(>F)`[2], a24$`Pr(>F)`[2])
      )
    }, error = function(e) {
      tibble::tibble(
        comparison = character(),
        rss_reduced = numeric(),
        rss_full = numeric(),
        F = numeric(),
        p_value = numeric(),
        note = conditionMessage(e)
      )
    })
  }

  footnote <- paste(
    "DV = log10(transparency threshold).",
    paste0(
      "Color/observer factors are leave-one-out means on log10 scale ",
      "(observer factor = mean residual vs color factor, excluding the current color)."
    ),
    "Coefficient SEs/CIs/p-values use observer-clustered robust SEs (CR1).",
    paste0(
      "Thresholds > 1 excluded: ",
      prep$n_excluded_gt1, " of ", prep$n_before_gt1, "."
    ),
    paste0("Colors: ", paste(prep$colors_used, collapse = ", "), "."),
    sep = "\n"
  )

  list(
    ok = TRUE,
    prep = prep,
    # Keep lm fits only when explicitly requested (publication script).
    # ANOVA / Plots UI must not retain model environments (can freeze Shiny).
    models = NULL,
    coef_tables = coef_tables,
    metrics = metrics,
    comparisons = comparisons,
    predictions = predictions,
    data = d,
    se_method = se_method,
    footnote = footnote
  )
}

# Lean payload for Shiny ANOVA tables (no lm models / LOO rows / predictions).
color_rsvp_separability_ui_payload <- function(analysis) {
  if (is.null(analysis)) return(NULL)
  list(
    ok = isTRUE(analysis$ok),
    prep = analysis$prep,
    metrics = analysis$metrics,
    coef_tables = analysis$coef_tables,
    comparisons = analysis$comparisons,
    se_method = analysis$se_method,
    footnote = analysis$footnote
  )
}

# Format helpers for Shiny tables / script console.
color_rsvp_separability_metrics_table <- function(analysis) {
  if (is.null(analysis) || !isTRUE(analysis$ok)) return(NULL)
  analysis$metrics %>%
    dplyr::select(model, formula, n, r_squared, adj_r_squared, aic, rmse) %>%
    dplyr::mutate(
      dplyr::across(
        c(r_squared, adj_r_squared, aic, rmse),
        ~ round(.x, 4)
      )
    )
}

color_rsvp_separability_coef_table <- function(analysis) {
  if (is.null(analysis) || !isTRUE(analysis$ok)) return(NULL)
  dplyr::bind_rows(analysis$coef_tables, .id = "model") %>%
    dplyr::mutate(
      dplyr::across(
        c(estimate, std_error, ci_low, ci_high, p_value),
        ~ round(.x, 4)
      )
    )
}

color_rsvp_separability_comparison_table <- function(analysis) {
  if (is.null(analysis) || !isTRUE(analysis$ok)) return(NULL)
  cmp <- analysis$comparisons
  if (is.null(cmp) || nrow(cmp) == 0) return(NULL)
  cmp %>%
    dplyr::mutate(
      dplyr::across(
        dplyr::any_of(c("rss_reduced", "rss_full", "F", "p_value")),
        ~ round(.x, 4)
      )
    )
}

# Short multi-line plot caption (fits narrow 3 cm/decade PNG width).
# Full coefficients live on the ANOVA tab / script console.
color_rsvp_separability_model_footnote <- function(analysis, model_name) {
  if (is.null(analysis) || !isTRUE(analysis$ok)) return("")
  met <- analysis$metrics %>% dplyr::filter(model == model_name)
  if (nrow(met) < 1) return("")
  paste(
    c(
      sprintf("%s: %s", model_name, met$formula[[1]]),
      sprintf(
        "AIC=%.1f; RMSE=%.3f (log10); SE clustered by observer (CR1)",
        met$aic[[1]],
        met$rmse[[1]]
      ),
      sprintf(
        "Thresholds > 1 excluded: %d. Coefs / CIs / p: ANOVA tab.",
        analysis$prep$n_excluded_gt1
      )
    ),
    collapse = "\n"
  )
}

# Full model report for console / publication script (not for plot captions).
color_rsvp_separability_model_footnote_full <- function(analysis, model_name) {
  if (is.null(analysis) || !isTRUE(analysis$ok)) return("")
  met <- analysis$metrics %>% dplyr::filter(model == model_name)
  coefs <- analysis$coef_tables[[model_name]]
  if (nrow(met) < 1 || is.null(coefs)) {
    return(analysis$footnote)
  }
  coef_lines <- apply(coefs, 1, function(r) {
    sprintf(
      "%s: est=%.4f, SE=%.4f, 95%% CI [%.4f, %.4f], p=%.4g",
      r[["term"]],
      as.numeric(r[["estimate"]]),
      as.numeric(r[["std_error"]]),
      as.numeric(r[["ci_low"]]),
      as.numeric(r[["ci_high"]]),
      as.numeric(r[["p_value"]])
    )
  })
  paste(
    c(
      paste0("Model ", model_name, ": ", met$formula[[1]]),
      sprintf(
        "R²=%.4f, AIC=%.2f, RMSE=%.4f (log10 units), N=%d observers / %d thresholds",
        met$r_squared[[1]], met$aic[[1]], met$rmse[[1]],
        analysis$prep$n_participants, met$n[[1]]
      ),
      "SEs clustered by observer (CR1).",
      coef_lines,
      analysis$footnote
    ),
    collapse = "\n"
  )
}

# Predicted vs actual plot for one model (log–log).
# Matches the other ColorRSVP plots: color_rsvp_theme, 1/3 log ticks,
# annotation_logticks, coord_fixed, and 3 cm/decade panel sizing.
plot_color_rsvp_separability_pred_vs_actual <- function(analysis, model_name) {
  if (is.null(analysis) || !isTRUE(analysis$ok)) return(NULL)
  if (!exists("color_rsvp_theme", mode = "function") ||
        !exists("color_rsvp_log_limits", mode = "function") ||
        !exists("color_rsvp_tag_panel_size", mode = "function")) {
    return(NULL)
  }

  d <- analysis$predictions %>% dplyr::filter(model == model_name)
  if (nrow(d) == 0) return(NULL)
  met <- analysis$metrics %>% dplyr::filter(model == model_name)
  n_part <- analysis$prep$n_participants
  r2 <- if (nrow(met) >= 1) met$r_squared[[1]] else NA_real_

  if (exists("color_rsvp_apply_color_factor", mode = "function")) {
    d <- color_rsvp_apply_color_factor(d)
    color_levels <- attr(d, "color_levels")
  } else {
    color_levels <- c("White", "Black", "Blue", "Red", "Green", "Yellow")
    d$text_color <- factor(as.character(d$text_color), levels = color_levels)
  }
  d <- d %>% dplyr::filter(!is.na(text_color))
  if (nrow(d) == 0) return(NULL)

  lims <- color_rsvp_log_limits(d$actual, d$predicted)
  if (length(lims) < 2 || any(!is.finite(lims))) return(NULL)

  ann <- tibble::tibble(
    label = sprintf(
      "italic(N)~\"=\"~%d*\",\"~R^2~\"=\"~%.3f",
      as.integer(n_part),
      r2
    )
  )

  p <- ggplot2::ggplot(
    d,
    ggplot2::aes(x = actual, y = predicted, color = text_color)
  ) +
    ggplot2::geom_abline(
      intercept = 0, slope = 1, linetype = "dashed", color = "gray40"
    )

  # White as empty black circle; other colors solid (same helper as other plots).
  if (exists("color_rsvp_geom_points", mode = "function")) {
    p <- p + color_rsvp_geom_points(d, size = 2.6)
  } else {
    p <- p + ggplot2::geom_point(size = 2.6, alpha = 0.9)
  }

  p <- p +
    ggpp::geom_text_npc(
      data = ann,
      mapping = ggplot2::aes(npcx = "left", npcy = "top", label = label),
      inherit.aes = FALSE,
      parse = TRUE,
      size = 5
    ) +
    color_rsvp_scale_color(color_levels) +
    ggplot2::scale_x_log10(
      limits = lims,
      breaks = color_rsvp_log_breaks_1_3(lims),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::scale_y_log10(
      limits = lims,
      breaks = color_rsvp_log_breaks_1_3(lims),
      labels = color_rsvp_log_break_labels,
      expand = c(0, 0)
    ) +
    ggplot2::coord_fixed(ratio = 1, xlim = lims, ylim = lims, expand = FALSE) +
    ggplot2::annotation_logticks(sides = "lb") +
    ggplot2::labs(
      subtitle = paste0(
        model_name, ": predicted vs actual threshold"
      ),
      x = "Actual threshold transparency",
      y = "Predicted threshold transparency",
      caption = color_rsvp_separability_model_footnote(analysis, model_name)
    ) +
    color_rsvp_theme() +
    ggplot2::theme(
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 8,
        lineheight = 1.15,
        margin = ggplot2::margin(t = 6, r = 0, b = 2, l = 0)
      ),
      plot.caption.position = "plot",
      # Extra bottom chrome so the 3-line caption is not clipped.
      plot.margin = ggplot2::margin(
        t = 0.15, r = 0.65, b = 0.55, l = 0.2, unit = "inch"
      )
    )

  # Same 3 cm/decade physical panel sizing as the other ColorRSVP figures.
  # Extra bottom margin for the multi-line caption.
  color_rsvp_tag_panel_size(
    p,
    ylim = lims,
    xlim = lims,
    margin_h_in = 2.6
  )
}

plot_color_rsvp_separability_all <- function(analysis) {
  out <- list()
  for (nm in c("M1", "M2", "M3", "M4")) {
    out[[nm]] <- plot_color_rsvp_separability_pred_vs_actual(analysis, nm)
  }
  out
}
