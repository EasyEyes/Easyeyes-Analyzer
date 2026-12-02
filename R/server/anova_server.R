#### ANOVA server module ####
anovaTabServer <- function(id,
                           df_list,
                           experiment_names,
                           data_list = NULL,
                           summary_list = NULL,
                           tab_active = NULL,
                           app_profiler = NULL) {
  moduleServer(id, function(input, output, session) {
    anova_results <- reactive({
      app_profile_time(app_profiler, "ANOVA results", {
        calculate_anova(df_list())
      })
    })

    # Only run ColorRSVP separability while the ANOVA tab is visible.
    # Returns a lean payload (no lm model environments) for tables.
    color_rsvp_sep <- reactive({
      if (is.function(tab_active) && !isTRUE(tab_active())) {
        return(NULL)
      }
      if (is.null(data_list)) return(NULL)
      dl <- tryCatch(data_list(), error = function(e) NULL)
      if (is.null(dl) || length(dl) == 0) return(NULL)
      sm <- if (!is.null(summary_list)) {
        tryCatch(summary_list(), error = function(e) NULL)
      } else {
        NULL
      }
      app_profile_time(app_profiler, "ColorRSVP separability", {
        color_rsvp_separability_ui_payload(
          analyze_color_rsvp_separability(dl, sm)
        )
      })
    })

    safe_anova_summary_df <- function(measure) {
      if (is.null(measure) || is.null(measure$summary)) return(NULL)
      s <- measure$summary
      if (is.character(s)) {
        return(data.frame(message = s, stringsAsFactors = FALSE))
      }
      if (is.list(s) && length(s) >= 1) {
        tab <- tryCatch(as.data.frame(s[[1]]), error = function(e) NULL)
        return(tab)
      }
      NULL
    }

    safe_anova_pairwise_df <- function(measure) {
      if (is.null(measure) || is.null(measure$pairwise)) return(NULL)
      tryCatch(
        as.data.frame(measure$pairwise$p.value),
        error = function(e) NULL
      )
    }

    render_anova_summary <- function(measure_key) {
      renderTable({
        safe_anova_summary_df(anova_results()[[measure_key]])
      }, rownames = TRUE)
    }

    render_anova_pairwise <- function(measure_key) {
      renderTable({
        safe_anova_pairwise_df(anova_results()[[measure_key]])
      }, rownames = TRUE)
    }

    output$readingANOVA <- render_anova_summary("reading")
    output$crowdingANOVA <- render_anova_summary("crowding")
    output$rsvpANOVA <- render_anova_summary("rsvp")
    output$beautyANOVA <- render_anova_summary("beauty")
    output$comfortANOVA <- render_anova_summary("comfort")

    output$readingPairwise <- render_anova_pairwise("reading")
    output$crowdingPairwise <- render_anova_pairwise("crowding")
    output$rsvpPairwise <- render_anova_pairwise("rsvp")
    output$beautyPairwise <- render_anova_pairwise("beauty")
    output$comfortPairwise <- render_anova_pairwise("comfort")

    output$colorRsvpSepFootnote <- renderText({
      a <- tryCatch(color_rsvp_sep(), error = function(e) {
        list(ok = FALSE, footnote = paste("Separability error:", conditionMessage(e)))
      })
      if (is.null(a)) {
        if (is.function(tab_active) && !isTRUE(tab_active())) {
          return("Open this tab after uploading ColorRSVP results to run separability.")
        }
        return("Upload ColorRSVP results to run the separability analysis.")
      }
      if (!isTRUE(a$ok)) {
        msg <- a$footnote
        if (is.null(msg) || !nzchar(as.character(msg)[1])) {
          msg <- if (!is.null(a$prep)) a$prep$note else NULL
        }
        if (is.null(msg) || !nzchar(as.character(msg)[1])) {
          msg <- "No ColorRSVP threshold data."
        }
        return(as.character(msg)[1])
      }
      paste0(
        a$footnote, "\n",
        "Excluded thresholds > 1: ", a$prep$n_excluded_gt1,
        " / ", a$prep$n_before_gt1,
        ". Participants (N): ", a$prep$n_participants, "."
      )
    })

    output$colorRsvpSepMetrics <- renderTable({
      a <- tryCatch(color_rsvp_sep(), error = function(e) NULL)
      tab <- color_rsvp_separability_metrics_table(a)
      if (is.null(tab) || nrow(tab) == 0) return(NULL)
      as.data.frame(tab, stringsAsFactors = FALSE)
    }, digits = 4)

    output$colorRsvpSepCoefs <- renderTable({
      a <- tryCatch(color_rsvp_sep(), error = function(e) NULL)
      tab <- color_rsvp_separability_coef_table(a)
      if (is.null(tab) || nrow(tab) == 0) return(NULL)
      as.data.frame(tab, stringsAsFactors = FALSE)
    }, digits = 4)

    output$colorRsvpSepComparisons <- renderTable({
      a <- tryCatch(color_rsvp_sep(), error = function(e) NULL)
      tab <- color_rsvp_separability_comparison_table(a)
      if (is.null(tab) || nrow(tab) == 0) return(NULL)
      as.data.frame(tab, stringsAsFactors = FALSE)
    }, digits = 4)

    output$downloadAnovaTables <- downloadHandler(
      filename = function() {
        paste0(get_short_experiment_name(experiment_names()), "anova-tables.pdf")
      },
      content = function(file) {
        pdf(file, width = 8.5, height = 11, onefile = TRUE)

        anova_data <- anova_results()
        measures <- list(
          list(key = "reading", name = "Reading Speed"),
          list(key = "crowding", name = "Crowding Distance"),
          list(key = "rsvp", name = "RSVP Reading Speed"),
          list(key = "beauty", name = "Beauty Rating"),
          list(key = "comfort", name = "Comfort Rating")
        )

        for (measure in measures) {
          grid.newpage()
          grid.text(
            paste("ANOVA Analysis:", measure$name),
            x = 0.5, y = 0.95,
            gp = gpar(fontsize = 16, fontface = "bold"),
            just = "center"
          )

          measure_data <- anova_data[[measure$key]]
          anova_table <- safe_anova_summary_df(measure_data)
          pairwise_table <- safe_anova_pairwise_df(measure_data)

          if (!is.null(anova_table) && nrow(anova_table) > 0) {
            anova_grob <- tableGrob(
              anova_table,
              rows = rownames(anova_table),
              theme = ttheme_default(
                core = list(fg_params = list(cex = 0.6)),
                colhead = list(fg_params = list(cex = 0.7, fontface = "bold")),
                rowhead = list(fg_params = list(cex = 0.6, fontface = "bold"))
              )
            )
            grid.text(
              "ANOVA Results",
              x = 0.5, y = 0.8,
              gp = gpar(fontsize = 12, fontface = "bold"),
              just = "center"
            )
            vp_anova <- viewport(x = 0.5, y = 0.65, width = 0.9, height = 0.15)
            pushViewport(vp_anova)
            grid.draw(anova_grob)
            popViewport()
          }

          if (!is.null(pairwise_table) && nrow(pairwise_table) > 0) {
            pairwise_grob <- tableGrob(
              pairwise_table,
              rows = rownames(pairwise_table),
              theme = ttheme_default(
                core = list(fg_params = list(cex = 0.6)),
                colhead = list(fg_params = list(cex = 0.7, fontface = "bold")),
                rowhead = list(fg_params = list(cex = 0.6, fontface = "bold"))
              )
            )
            grid.text(
              "Pairwise Comparisons (Bonferroni corrected)",
              x = 0.5, y = 0.45,
              gp = gpar(fontsize = 12, fontface = "bold"),
              just = "center"
            )
            vp_pairwise <- viewport(x = 0.5, y = 0.3, width = 0.9, height = 0.25)
            pushViewport(vp_pairwise)
            grid.draw(pairwise_grob)
            popViewport()
          }

          if (is.null(anova_table) && is.null(pairwise_table)) {
            grid.text(
              "No data available for this measure",
              x = 0.5, y = 0.5,
              gp = gpar(fontsize = 12, col = "red"),
              just = "center"
            )
          }
        }

        sep <- tryCatch(color_rsvp_sep(), error = function(e) NULL)
        if (!is.null(sep) && isTRUE(sep$ok)) {
          grid.newpage()
          grid.text(
            "ColorRSVP transparency separability",
            x = 0.5, y = 0.96,
            gp = gpar(fontsize = 14, fontface = "bold"),
            just = "center"
          )
          grid.text(
            sep$footnote,
            x = 0.05, y = 0.88,
            gp = gpar(fontsize = 7),
            just = c("left", "top")
          )
          met <- color_rsvp_separability_metrics_table(sep)
          if (!is.null(met) && nrow(met) > 0) {
            g <- tableGrob(
              as.data.frame(met),
              rows = NULL,
              theme = ttheme_default(
                core = list(fg_params = list(cex = 0.55)),
                colhead = list(fg_params = list(cex = 0.55, fontface = "bold"))
              )
            )
            grid.text("Model fit", x = 0.5, y = 0.62, gp = gpar(fontsize = 11, fontface = "bold"))
            vp <- viewport(x = 0.5, y = 0.48, width = 0.95, height = 0.22)
            pushViewport(vp)
            grid.draw(g)
            popViewport()
          }
          cmp <- color_rsvp_separability_comparison_table(sep)
          if (!is.null(cmp) && nrow(cmp) > 0) {
            g2 <- tableGrob(
              as.data.frame(cmp),
              rows = NULL,
              theme = ttheme_default(
                core = list(fg_params = list(cex = 0.55)),
                colhead = list(fg_params = list(cex = 0.55, fontface = "bold"))
              )
            )
            grid.text(
              "Model comparisons (nested OLS ANOVA)",
              x = 0.5, y = 0.28,
              gp = gpar(fontsize = 11, fontface = "bold")
            )
            vp2 <- viewport(x = 0.5, y = 0.16, width = 0.95, height = 0.18)
            pushViewport(vp2)
            grid.draw(g2)
            popViewport()
          }

          coefs <- color_rsvp_separability_coef_table(sep)
          if (!is.null(coefs) && nrow(coefs) > 0) {
            grid.newpage()
            grid.text(
              "ColorRSVP separability coefficients (clustered SE)",
              x = 0.5, y = 0.96,
              gp = gpar(fontsize = 13, fontface = "bold")
            )
            g3 <- tableGrob(
              as.data.frame(coefs),
              rows = NULL,
              theme = ttheme_default(
                core = list(fg_params = list(cex = 0.5)),
                colhead = list(fg_params = list(cex = 0.5, fontface = "bold"))
              )
            )
            vp3 <- viewport(x = 0.5, y = 0.5, width = 0.95, height = 0.85)
            pushViewport(vp3)
            grid.draw(g3)
            popViewport()
          }
        }

        dev.off()
      }
    )
  })
}
