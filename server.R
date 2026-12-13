#
# This is the server logic of a Shiny web application. You can run the
# application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#
options(shiny.maxRequestSize = 3000 * 1024 ^ 2)
library(shiny)
library(dplyr)
library(readr)
library(stringr)
library(emojifont) # enables showtext_auto(TRUE); do not turn it off globally
# (that changes text sizes for every plot). Abbrev plots temporarily disable
# showtext only inside ggsave_plots_display_png(), then restore it.
library(ggpubr)
library(shinyjs)
library(lubridate)
library(ggpp)
library(svglite)
library(patchwork)
library(grid)
library(gridExtra)
library(ggnewscale)

source("R/load_app.R")

is_local <- Sys.getenv("SHINY_PORT") == ""
init_logger(enabled = is_local)

#### server code ####

shinyServer(function(input, output, session) {
  app_profiler <- create_app_profiler(
    name = paste0("session-", substr(session$token, 1, 6)),
    enabled = identical(Sys.getenv("EASYEYES_PROFILE", if (is_local) "true" else "false"), "true")
  )
  emptyArchives <- reactiveVal(character())
  # When uploading while already on Plots, defer threshold/plot work one flush so
  # the Processing modal can close and the Plots progress panel can paint first.
  plots_upload_gate <- reactiveVal(TRUE)

  # Explanation maps for Sessions summary popups (CSV kept in sync by GitHub Action).
  send_summary_explanations <- function() {
    session$sendCustomMessage("setErrorExplanations", load_error_explanations())
    session$sendCustomMessage("setUnmetNeedsExplanations", load_unmet_needs_explanations())
    session$sendCustomMessage("setWarningExplanations", load_warning_explanations())
  }
  send_summary_explanations()
  # Re-send after the client registers handlers (avoids a startup race).
  observeEvent(input$summaryExplanationsReady, {
    send_summary_explanations()
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  observeEvent(input$file_click,
               {
                 app_profiler$reset("file upload dialog opened")
                 shinyalert(
                   title = "Uploading \u2026",
                   text = paste0(
                     '<div style="margin-top: 20px; padding: 0 10px;">',
                     '  <div style="background-color: #e0e0e0; border-radius: 8px; overflow: hidden; height: 28px; box-shadow: inset 0 1px 3px rgba(0,0,0,0.15);">',
                     '    <div id="file-progress-bar" style="width: 0%; height: 100%; background: linear-gradient(90deg, #004192, #0066cc); border-radius: 8px; transition: width 0.3s ease; display: flex; align-items: center; justify-content: flex-end; padding-right: 8px;">',
                     '      <span id="file-progress-pct" style="color: white; font-size: 13px; font-weight: bold;">0%</span>',
                     '    </div>',
                     '  </div>',
                     '  <p id="file-progress-detail" style="margin-top: 14px; color: #555; font-size: 14px; white-space: pre-line; line-height: 1.45;">',
                     "Starting \u2026",
                     '</p>',
                     '</div>'
                   ),
                   size = "m",
                   closeOnEsc = FALSE,
                   closeOnClickOutside = FALSE,
                   html = TRUE,
                   type = "",
                   showConfirmButton = FALSE,
                   confirmButtonCol = "#004192",
                   showCancelButton = FALSE,
                   imageUrl = "",
                   animation = TRUE
                 )
               },
               ignoreNULL = FALSE,
               ignoreInit = TRUE)

  # Ping the modal as soon as Shiny accepts the upload, before heavy
  # files()/read_files work. Keeps the UI from sitting on "Starting...".
  observeEvent(input$file, {
    req(input$file)
    session$sendCustomMessage("updateFileProgress", list(
      value = 0,
      detail = "Reading...",
      phase = "reading",
      close = FALSE
    ))
  }, ignoreInit = TRUE)
  
  
  #### reactive objects ####
  files <- reactive({
    req(input$file)
    # Gap since "dialog opened" is OS file picker + browser HTTP upload
    # (no R work yet). report_previous prints that wait, then restarts the
    # clock so read_files timings start from here.
    app_profiler$reset(
      "file upload received (picker + browser upload)",
      report_previous = TRUE
    )
    app_profiler$mark(
      "uploaded files available",
      paste(
        length(input$file$name),
        "file(s):",
        paste(basename(input$file$name), collapse = ", ")
      )
    )
    check <- check_file_names(input$file)
    empty_zips <- empty_archive_names(input$file)
    if (is.null(check)) {
      session$sendCustomMessage("updateFileProgress", list(
        value = 0,
        detail = "Reading...",
        phase = "reading",
        close = FALSE
      ))
      t <- app_profile_time(app_profiler, "read_files", {
        read_files(input$file, progress = function(value, message, detail) {
        session$sendCustomMessage('updateFileProgress', list(
          value = round(value * 100, 1),
          detail = detail,
          phase = "reading",
          close = FALSE
        ))
      })
      })
      # Reading is done; keep the modal open as animated "Processing…" while
      # generate_summary_table (and related work) runs. Closed when the
      # Sessions table is ready (see observeEvent(summary_table())).
      session$sendCustomMessage('updateFileProgress', list(
        value = 100,
        detail = "Processing...",
        phase = "processing",
        close = FALSE
      ))
      log_info("File reading complete")
      emptyArchives(empty_zips)
      return(t)
    } else {
      closeAlert()
      emptyArchives(character())
      log_warn("Invalid file name(s) uploaded")
      shinyalert(
        title = check,
        closeOnEsc = TRUE,
        closeOnClickOutside = TRUE,
        size = 'l',
        html = TRUE,
        type = "",
        showConfirmButton = FALSE,
        showCancelButton = FALSE,
        animation = TRUE,
        imageUrl = ""
      )
      return(NULL)
    }
  })
  
  output$fileStatusMessage <- renderUI({
    empty_note <- empty_archive_warning_html(emptyArchives())
    if (!is.null(files())) {
      prolific_counts <-
        get_prolific_file_counts(files()$prolific, summary_table())
      prolific_file_count <- if (prolific_counts$prolific_count > 0) 1 else 0
      HTML(
        paste0(
          'Analyzed ',
          length(files()$data_list),
          ' sessions and ',
          ifelse(nrow(files()$pretest) > 0, 1, 0),
          ' pretest file.<br>',
          'Read ',
          prolific_file_count,
          ' prolific record.<br>',
          'Read ',
          prolific_counts$formSpree_count,
          ' formSpree records.',
          if (!is.null(empty_note)) paste0('<br>', empty_note) else ''
        )
      )
    } else if (!is.null(empty_note)) {
      HTML(empty_note)
    }
  })
  
  experiment_names <- reactive({
    if (is.null(files())) {
      return(NULL)
    }
    exp_names <-files()[[3]]
    
    return(exp_names)
  })
  
  app_title <- reactiveValues(default = "EasyEyes Analyze")
  output$app_title <- renderText({
    "EasyEyes Analyze"
  })
  
  soundTabServer("sound", app_profiler = app_profiler)
  profileTabServer("profile", app_profiler = app_profiler)
  formSpreeTabServer("formSpree", app_profiler = app_profiler)
  
  #### reactive dataframes ####
  
  summary_table <- reactive({
    if (is.null(files())) {
      return(NULL)
    }
    app_profile_time(app_profiler, "generate_summary_table", {
    generate_summary_table(
      files()$data_list,
      files()$stairs,
      files()$pretest,
      files()$prolific)
    })

  })

  output$ex1 <- DT::renderDataTable({
    summary <- summary_table()
    if (is.null(summary) || nrow(summary) == 0) {
      return(empty_summary_datatable())
    }
    # Grouping defaults ON: one primary attempt per Prolific submission.
    # Completion wins, otherwise use the latest-ended attempt. In Prolific mode,
    # multi-attempt groups get Finder-like expandable child rows.
    grouped <- isTRUE(input$groupByProlificSession)
    if (grouped) {
      summary <- primary_sessions_per_submission(summary)
    } else {
      summary <- label_non_primary_attempts(summary)
    }
    prolific_id <- unique(summary$`Prolific participant ID`)
    render_summary_datatable(
      summary,
      prolific_id,
      all_attempts = if (grouped) summary_table() else NULL
    )
  })
  
  minNQuestTrials <-reactive({input$NQuestTrials}) %>% debounce(1000)
  maxQuestSD <- reactive({input$maxQuestSD}) %>% debounce(1000)
  # NULL means "all conditions" to generate_threshold and the plot helpers.
  # Selecting every available condition (including the checkbox echo after
  # upload, which checks them all) is normalized to NULL.
  # reactiveVal always invalidates on write — even when the value is unchanged —
  # so only assign when effective actually changes, or the post-upload
  # updateCheckboxGroupInput echo re-runs generate_threshold (~30s).
  conditionNameInput <- reactive(input$conditionName) %>% debounce(5000)
  allConditionNames <- reactiveVal(NULL)
  conditionNames <- reactiveVal(NULL)
  setConditionNames <- function(value) {
    if (!identical(conditionNames(), value)) {
      conditionNames(value)
    }
  }
  setAllConditionNames <- function(value) {
    if (!identical(allConditionNames(), value)) {
      allConditionNames(value)
    }
  }
  observe({
    selected <- conditionNameInput()
    available <- isolate(allConditionNames())
    effective <- if (length(selected) == 0 ||
                     (length(available) > 0 && setequal(selected, available))) {
      NULL
    } else {
      sort(unique(selected))
    }
    setConditionNames(effective)
  })
  # A new upload starts unfiltered; runs before df_list() consumers pull it.
  observeEvent(files(), {
    setAllConditionNames(NULL)
    setConditionNames(NULL)
  }, priority = 100)
  calibrateTrackDistanceCheckLengthSDLogAllowed <- 
    reactive({
      input$calibrateTrackDistanceCheckLengthSDLogAllowed
    }) %>% debounce(2000)
  minWrongTrials <- reactive(input$NWrongTrials) %>% debounce(5000)
  maxReadingSpeed <- reactive(input$maxReadingSpeed) %>% debounce(2000)
  minRulerCm <- reactive({input$minRulerCm}) %>% debounce(2000)
  minCQAccuracy <- reactive({
    cutoff <- input$minCQAccuracy
    message("[CQ filter] UI cutoff received: ", cutoff, "% (debounced 2s)")
    cutoff
  }) %>% debounce(2000)

  # Single short-ruler exclusion list shared by threshold, Distance, and Stats.
  shortRulerParticipantIDs <- reactive({
    st <- summary_table()
    if (is.null(st)) {
      return(character())
    }
    short_ruler_participant_ids(st, minRulerCm())
  })

  df_list <- reactive({
    if (is.null(files())) {
      return(NULL)
    }
    # After an upload on Plots, wait one flush so the Processing modal can close
    # and the Plots progress panel can show "Preparing plots …" before thresholds.
    req(isTRUE(plots_upload_gate()))
    # Depend on summary_table() so Sessions compute is shared (not rebuilt inside generate_threshold).
    sessions_summary <- summary_table()
    if (is.null(sessions_summary)) {
      return(NULL)
    }
    df_list <- app_profile_time(app_profiler, "generate_threshold", {
      generate_threshold(
      files()$data_list,
      files()$summary_list,
      files()$df,
      files()$pretest,
      files()$stairs,
      files()$prolific,
      input$filterInput,
      input$skillFilter,
      minNQuestTrials(),
      minWrongTrials(),
      maxQuestSD(),
      conditionNames(),
      maxReadingSpeed(),
      minCQAccuracy(),
      sessions_summary = sessions_summary,
      shortRulerParticipantIDs = shortRulerParticipantIDs(),
      persian_status_path = files()$persian_status_path
    )
    })
    return(
      df_list
    )
  })
  
  crowdingBySide <- reactive({
    if (is.null(files())) {
      return(NULL)
    }
    app_profile_time(app_profiler, "Plots crowding by side", {
      crowding_by_side(df_list()$crowding)
    })
  })
  
  reading_rsvp_crowding_df <- reactive({
    if (is.null(files())) {
      return(NULL)
    }
    app_profile_time(app_profiler, "Plots reading RSVP crowding df", {
      get_mean_median_df(df_list())
    })
  })
  
  corrMatrix <- reactive({
    if (is.null(files())) {
      return(NULL)
    }
    app_profile_time(app_profiler, "Plots correlation matrix data", {
      getCorrMatrix(df_list(), files()$pretest)
    })
  })

  # Lightweight minDeg table (one data_list walk). Shared by hist spacingMinDeg
  # and Quality/Plots minDeg plots so append_hist_list does not re-walk archives.
  minDeg_table <- reactive({
    if (is.null(files())) {
      return(NULL)
    }
    app_profile_time(app_profiler, "Plots minDeg table", {
      compute_minDeg(files()$data_list)
    })
  })

  minDegPlots <- reactive({
    if (is.null(files()) || is.null(df_list())) {
      return(NULL)
    }
    app_profile_time(app_profiler, "Plots minDeg plots", {
      get_minDeg_plots(
        files()$data_list,
        df_list()$acuity,
        df_list()$crowding,
        df_list()$quest,
        minDeg = minDeg_table()
      )
    })
  })
  
  downloadFileType <- reactive(input$fileType)

  observeEvent(input$navbar, {
    session$sendCustomMessage("updateControlPanel", input$navbar)
  }, ignoreNULL = TRUE)

  distanceTabActive <- reactive({
    isTRUE(input$navbar == "Distance")
  })
  timingTabActive <- reactive({
    isTRUE(input$navbar == "Timing")
  })
  qualityTabActive <- reactive({
    isTRUE(input$navbar == "Quality")
  })
  
  distanceModule <- distanceTabServer(
    "distance",
    files = files,
    df_list = df_list,
    summary_table = summary_table,
    experiment_names = experiment_names,
    shortRulerParticipantIDs = shortRulerParticipantIDs,
    calibrateTrackDistanceCheckLengthSDLogAllowed = calibrateTrackDistanceCheckLengthSDLogAllowed,
    fileType = downloadFileType,
    uploaded_file = reactive(input$file),
    tab_active = distanceTabActive,
    app_profiler = app_profiler
  )

  statTabServer(
    "stats",
    df_list = df_list,
    summary_table = summary_table,
    shortRulerParticipantIDs = shortRulerParticipantIDs,
    experiment_names = experiment_names,
    mergedParticipantDistanceTable = distanceModule$mergedParticipantDistanceTable,
    uploaded_file = reactive(input$file)
  )
  
  staircasesModule <- staircasesTabServer(
    "staircases",
    files = files,
    df_list = df_list,
    conditionNames = conditionNames,
    thresholdParameter = reactive(input$thresholdParameter),
    fileType = downloadFileType,
    app_profiler = app_profiler
  )
  timingModule <- timingTabServer(
    "timing",
    files = files,
    conditionNames = conditionNames,
    experiment_names = experiment_names,
    fileType = downloadFileType,
    uploaded_file = reactive(input$file),
    tab_active = timingTabActive,
    app_profiler = app_profiler
  )
  qualityModule <- qualityTabServer(
    "quality",
    files = files,
    df_list = df_list,
    conditionNames = conditionNames,
    minDegPlots = minDegPlots,
    experiment_names = experiment_names,
    fileType = downloadFileType,
    uploaded_file = reactive(input$file),
    tab_active = qualityTabActive,
    app_profiler = app_profiler
  )

  anovaTabServer(
    "anova",
    df_list = df_list,
    experiment_names = experiment_names,
    data_list = reactive(if (!is.null(files())) files()$data_list else NULL),
    summary_list = reactive(if (!is.null(files())) files()$summary_list else NULL),
    tab_active = reactive(identical(input$navbar, "Anova")),
    app_profiler = app_profiler
  )

  languagesModule <- languagesTabServer(
    "languages",
    df_list = df_list,
    experiment_names = experiment_names,
    fileType = downloadFileType,
    data_list = reactive(files()$data_list),
    app_profiler = app_profiler
  )
  
  #### reactive plots #####
  
  #### rsvpCrowding reactive ####
  
  rsvpCrowding <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots RSVP crowding ggiraph", {
      plot_rsvp_crowding(df_list())
    })
  })
  
  rsvpAcuityFoveal <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots RSVP foveal acuity ggiraph", {
      plot_acuity_rsvp(df_list()$acuity, df_list()$rsvp, 'foveal')
    })
  })
  
  rsvpAcuityPeripheral <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots RSVP peripheral acuity ggiraph", {
      plot_acuity_rsvp(df_list()$acuity, df_list()$rsvp, 'peripheral')
    })
  })

  ordinaryAcuityFoveal <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots ordinary foveal acuity ggiraph", {
      plot_acuity_reading(df_list()$acuity, df_list()$reading, 'foveal')
    })
  })

  ordinaryAcuityPeripheral <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots ordinary peripheral acuity ggiraph", {
      plot_acuity_reading(df_list()$acuity, df_list()$reading, 'peripheral')
    })
  })
  
  rsvp_repeated_letter_crowding <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots RSVP repeated letter crowding ggiraph", {
      plot_rsvp_repeated_letter_crowding(df_list())
    })
  })

  ordinaryCrowdingPlots <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots ordinary crowding ggiraph", {
      plot_reading_crowding(df_list())
    })
  })

  readingRepeatedPlots <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots reading repeated letter ggiraph", {
      plot_reading_repeated_letter_crowding(df_list())
    })
  })

  fontAggregatedReadingRsvpCrowding <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots font-aggregated reading RSVP crowding", {
      plot_font_aggregated_reading_rsvp_crowding(df_list())
    })
  })

  fontAggregatedOrdinaryReadingCrowding <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots font-aggregated ordinary reading crowding", {
      plot_font_aggregated_ordinary_reading_crowding(df_list())
    })
  })

  fontAggregatedRsvpCrowding <- reactive({
    req(input$file)
    app_profile_time(app_profiler, "Plots font-aggregated RSVP crowding", {
      plot_font_aggregated_rsvp_crowding(df_list())
    })
  })

  plotsTab <- register_plots_tab_server(
    output = output,
    session = session,
    input = input,
    files = files,
    df_list = df_list,
    experiment_names = experiment_names,
    downloadFileType = downloadFileType,
    corrMatrix = corrMatrix,
    minDegPlots = minDegPlots,
    conditionNames = conditionNames,
    minCQAccuracy = minCQAccuracy,
    crowdingBySide = crowdingBySide,
    fontAggregatedReadingRsvpCrowding = fontAggregatedReadingRsvpCrowding,
    fontAggregatedOrdinaryReadingCrowding = fontAggregatedOrdinaryReadingCrowding,
    fontAggregatedRsvpCrowding = fontAggregatedRsvpCrowding,
    summary_table = summary_table,
    minDeg_table = minDeg_table,
    app_profiler = app_profiler
  )

  register_plots_reading_rsvp_ggiraph_outputs(
    output = output,
    experiment_names = experiment_names,
    rsvpCrowding = rsvpCrowding,
    rsvpAcuityFoveal = rsvpAcuityFoveal,
    rsvpAcuityPeripheral = rsvpAcuityPeripheral,
    rsvp_repeated_letter_crowding = rsvp_repeated_letter_crowding,
    ordinaryAcuityFoveal = ordinaryAcuityFoveal,
    ordinaryAcuityPeripheral = ordinaryAcuityPeripheral,
    ordinaryCrowdingPlots = ordinaryCrowdingPlots,
    readingRepeatedPlots = readingRepeatedPlots,
    later_sections_ready = plotsTab$laterSectionsReady
  )

  #### Event Handler ####
  
  close_upload_processing_modal <- function() {
    session$sendCustomMessage("updateFileProgress", list(
      value = 100,
      detail = "Done",
      phase = "processing",
      close = TRUE
    ))
    closeAlert()
  }

  show_empty_archive_alert_if_needed <- function() {
    empty_zips <- emptyArchives()
    if (length(empty_zips) == 0) return(invisible(NULL))
    shinyalert(
      title = empty_archive_warning_html(empty_zips),
      closeOnEsc = TRUE,
      closeOnClickOutside = TRUE,
      size = "m",
      html = TRUE,
      type = "",
      showConfirmButton = TRUE,
      confirmButtonText = "OK",
      confirmButtonCol = "#004192",
      showCancelButton = FALSE,
      animation = TRUE,
      imageUrl = ""
    )
  }

  # Upload while already on Plots: close the blocking Processing modal as soon as
  # files() is ready, then open the next reactive flush for summary/thresholds/
  # plots so the small Plots progress window can show real stages.
  observeEvent(files(), {
    if (is.null(files())) {
      plots_upload_gate(TRUE)
      return(invisible(NULL))
    }
    on_plots <- isTRUE(isolate(input$navbar) == "Plots")
    if (on_plots) {
      plots_upload_gate(FALSE)
      close_upload_processing_modal()
      show_empty_archive_alert_if_needed()
      # Next flush: Plots tab starts its progress panel; df_list() is gated
      # until then so this close message can reach the browser first.
      session$onFlushed(function() {
        plots_upload_gate(TRUE)
      }, once = TRUE)
    } else {
      plots_upload_gate(TRUE)
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE, priority = 200)

  # Close the upload/Processing modal once the Sessions table is ready
  # (Sessions tab path — on Plots we already closed after read_files).
  # Use shinyalert::closeAlert() — client swal.close() does not dismiss these modals.
  observeEvent(summary_table(), {
    req(files())
    if (!isTRUE(isolate(input$navbar) == "Plots")) {
      close_upload_processing_modal()
      show_empty_archive_alert_if_needed()
    }
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  observeEvent(files(),
               {
                 if (!is.null(files())) {
                   # Extract file names from the uploaded files
                   names <- input$file$name
                   
                   # Filter out the names that end with "zip" in a case-insensitive manner
                   zip_names <-
                     names[grepl("\\.zip$", names, ignore.case = TRUE)]
                   
                   if (length(zip_names) > 0) {
                     # If there are any ZIP files, use the name of the first ZIP file
                     app_title$default <-
                       tools::file_path_sans_ext(basename(zip_names[1]))
                   } else {
                     # If there are no ZIP files but there are CSV files, concatenate their names
                     csv_names <-
                       names[grepl("\\.csv$", names, ignore.case = TRUE)]
                     if (length(csv_names) > 0) {
                       concatenated_names <-
                         tools::file_path_sans_ext(basename(csv_names[1]))
                       app_title$default <- concatenated_names
                     } else {
                       # Fallback if no ZIP or CSV files are uploaded
                       app_title$default <- "EasyEyes Analyze"
                     }
                   }
                   output$app_title <- renderText({
                     ifelse(app_title$default == "",
                            "EasyEyes Analysis",
                            app_title$default)
                   })
                   session$sendCustomMessage("updateTitle", "Hello")
                                     set.seed(2023)
                  #### summary page ####
                  output$experiment <-
                    renderText(experiment_names())
                   
                   updateSelectInput(
                     session,
                     'thresholdParameter',
                     choices = unique(files()$stairs$thresholdParameter),
                     selected = unique(files()$stairs$thresholdParameter)[1],
                   )
                   
                   setAllConditionNames(df_list()$conditionNames)
                   updateCheckboxGroupInput(
                     session,
                     inputId = 'conditionName',
                     label = "Include these conditionNames:",
                     choices = sort(df_list()$conditionNames),
                     selected = df_list()$conditionNames,
                     inline = FALSE
                   )
                 }
               })
  
  #### download handlers ####
  
  
  plotsTabDownloadSpecs <- reactive({
    specs <- list()
    correlation <- corrMatrix()
    if (!is.null(correlation) && !is.null(correlation$plot)) {
      specs <- c(specs, list(plot_download_spec(
        correlation$plot,
        "correlation-matrix",
        width = correlation$width,
        height = correlation$height,
        disp_w = 700,
        use_png_theme = TRUE
      )))
      if (!is.null(correlation$n_plot)) {
        specs <- c(specs, list(plot_download_spec(
          correlation$n_plot,
          "pairwise-count-matrix",
          width = correlation$width,
          height = correlation$height,
          disp_w = 700,
          use_png_theme = TRUE
        )))
      }
    }

      ggiraph_plots <- list(
        plotList = list(
          rsvpCrowding()$p_grade,                   
          rsvpCrowding()$f_grade,   
          rsvpCrowding()$p_font,                   
          rsvpCrowding()$residual,                   
          rsvpCrowding()$f_font,                  
          rsvpAcuityFoveal()[[2]],             
          rsvpAcuityPeripheral()[[2]],         
          rsvp_repeated_letter_crowding()[[2]],  
          ordinaryAcuityFoveal()[[2]],           
          ordinaryAcuityPeripheral()[[2]],       
          ordinaryCrowdingPlots()[[1]],         
          ordinaryCrowdingPlots()[[2]], 
          ordinaryCrowdingPlots()[[3]],          
          ordinaryCrowdingPlots()[[4]],          
          readingRepeatedPlots()[[2]]            
        ),
        fileNames = list(
          "rsvp-vs-peripheral-crowding-by-grade",
          "rsvp-vs-foveal-crowding-by-grade",
          "rsvp-vs-peripheral-crowding-by-font",
          "residual-rsvp-vs-residual-peripheral-crowding-by-font", 
          "rsvp-vs-foveal-crowding-by-font",
          "rsvp-foveal-acuity-by-grade",
          "rsvp-peripheral-acuity-by-grade",
          "rsvp-repeated-letter-by-grade",
          "ordinary-foveal-acuity-by-grade",
          "ordinary-peripheral-acuity-by-grade",
          "ordinary-peripheral-crowding-by-age",
          "ordinary-peripheral-crowding-by-grade",
          "ordinary-foveal-crowding-by-age",
          "ordinary-foveal-crowding-by-grade",
          "reading-repeated-letter-by-grade"
        )
      )

    c(
      specs,
      plot_list_download_specs(
        plotsTab$histograms()$plotList, plotsTab$histograms()$fileNames,
        theme = hist_theme, width = 3.5, height = 3.5, disp_w = 280,
        use_png_theme = TRUE, png_theme_profile = "histogram"
      ),
      plot_list_download_specs(
        plotsTab$scatterDiagrams()$plotList, plotsTab$scatterDiagrams()$fileNames,
        theme = plt_theme_scatter, width = 7, height = 7, disp_w = 700,
        use_png_theme = TRUE
      ),
      plot_list_download_specs(
        plotsTab$agePlots()$plotList, plotsTab$agePlots()$fileNames,
        theme = plt_theme, width = 6, height = 6, disp_w = 700,
        use_png_theme = TRUE
      ),
      plot_list_download_specs(
        ggiraph_plots$plotList, ggiraph_plots$fileNames,
        theme = plt_theme_ggiraph, disp_w = 700, use_png_theme = TRUE
      ),
      plot_list_download_specs(
        plotsTab$violinPlots()$plotList, plotsTab$violinPlots()$fileNames,
        theme = plt_theme, width = 8, height = 6, disp_w = 700,
        use_png_theme = TRUE, text_scale = 1.4
      ),
      plot_list_download_specs(
        plotsTab$fontComparisonPlots()$plotList, plotsTab$fontComparisonPlots()$fileNames,
        theme = plt_theme, width = 8, height = 6, disp_w = 700,
        use_png_theme = TRUE, text_scale = 1.4
      )
    )
  })

  currentTabDownloadSpecs <- reactive({
    tab <- input$navbar
    if (is.null(tab)) {
      tab <- "Plots"
    }

    switch(
      tab,
      "Plots" = plotsTabDownloadSpecs(),
      "Languages" = languagesModule$downloadSpecs(),
      "Distance" = distanceModule$downloadSpecs(),
      "Quality" = qualityModule$downloadSpecs(),
      "Timing" = timingModule$downloadSpecs(),
      "Staircases" = staircasesModule$downloadSpecs(),
      list()
    )
  })

  output$downloadAll = downloadHandler(
    filename = function() {
      tab <- input$navbar
      if (is.null(tab)) tab <- "plots"
      paste0(tolower(tab), "-plots.zip")
    },
    content = function(file) {
      tab <- input$navbar
      if (is.null(tab)) tab <- "Plots"
      save_download_specs_zip(
        specs = currentTabDownloadSpecs(),
        zip_file = file,
        fileType = downloadFileType(),
        prefix = get_short_experiment_name(experiment_names()),
        empty_message = paste0("No plot bundle is available for the ", tab, " tab.")
      )
    }
  )
  
  output$sessionCsv <- downloadHandler(
    filename = function() {
      ifelse(
        app_title$default == "EasyEyes Analysis",
        "sessions.xlsx",
        paste0(app_title$default, "-sessions.xlsx")
      )
    },
    content = function(filename) {
      # Full attempt history for analysis: primary keeps Prolific fields;
      # non-primary attempts retain the historical Analyzer marker.
      openxlsx::write.xlsx(label_non_primary_attempts(summary_table()), file = filename)
    }
  )
  
  output$report <- downloadHandler(
    filename = function() {
      ifelse(
        experiment_names() == "",
        "error report.html",
        paste0(get_short_experiment_name(experiment_names()), "error-report.html")
      )
    },
    content = function(file) {
      tempReport <- file.path(tempdir(), "error_report.Rmd")
      file.copy("dev/reports/error_report.Rmd", tempReport, overwrite = TRUE)
      
      rmarkdown::render(
        tempReport,
        output_file = file,
        params = list(
          data = label_non_primary_attempts(summary_table()) %>%
            mutate(experiment = experiment_names()),
          instruction = instruction_export
        ),
        envir = new.env(parent = globalenv())
      )
    }
  )
  
  
  
  output$ratingSummary <- downloadHandler(
    filename = function() {
      ifelse(
        experiment_names() == "",
        "RatingSummary.xlsx",
        paste0(get_short_experiment_name(experiment_names()), "RatingSummary.xlsx")
      )
    },
    content = function(filename) {
      openxlsx::write.xlsx(df_list()$ratings, file = filename)  # Using openxlsx
    }
  )
  
  #### download plot handlers ####
  
  # download plot handlers
    ##### download handler for grade plots #####
    
    output$downloadCrowdingAgePlot <- downloadHandler(
      filename = function() paste0('crowding-vs-age',
                        '.',
                        downloadFileType()),
      content = function(file) {
        if (downloadFileType() == "png") {
          ggsave(
            "tmp.svg",
            plot = plot_crowding_vs_age(df_list()$crowding) + plt_theme,
            unit = "in",
            limitsize = F,
            device = svglite
          )
          rsvg::rsvg_png("tmp.svg",
                         file,
                         height = 1800,
                         width = 1800)
        } else {
          ggsave(
            file,
            plot = plot_crowding_vs_age(df_list()$crowding) + plt_theme,
            unit = "in",
            limitsize = F,
            device = ifelse(
              downloadFileType() == "svg",
              svglite::svglite,
              downloadFileType()
            )
          )
        }
      }
      
    )
    
    output$downloadAcuityAgePlot <- downloadHandler(
      filename = function() paste0('acuity-vs-age',
                        '.',
                        downloadFileType()),
      content = function(file) {
        if (downloadFileType() == "png") {
          ggsave(
            "tmp.svg",
            plot = plot_acuity_vs_age(df_list()) + plt_theme,
            unit = "in",
            limitsize = F,
            device = svglite
          )
          rsvg::rsvg_png("tmp.svg",
                         file,
                         height = 1800,
                         width = 1800)
        } else {
          ggsave(
            file,
            plot = plot_acuity_vs_age(df_list()) + plt_theme,
            unit = "in",
            limitsize = F,
            device = ifelse(
              downloadFileType() == "svg",
              svglite::svglite,
              downloadFileType()
            )
          )
        }
      }
    )
    
    output$downloadRsvpCrowdingPeripheralGradePlot <- downloadHandler(
      filename = function() paste(
        app_title$default,
        paste0('rsvp-vs-peripheral-crowding-by-grade.', downloadFileType()),
        sep = "-"
      ),
      content = function(file) {
        base_plot <- rsvpCrowding()$p_grade + plt_theme
        plot_with_title <- add_experiment_title(base_plot, experiment_names())
        savePlot(
          plot = plot_with_title,
          filename = file,
          fileType = downloadFileType(),
          width = 8,
          height = 6
        )
      }
    )
    
    output$downloadRsvpCrowdingPeripheralFontPlot <- downloadHandler(
      filename = function() paste(
        app_title$default,
        paste0('rsvp-vs-peripheral-crowding-by-font.', downloadFileType()),
        sep = "-"
      ),
      content = function(file) {
        base_plot <- rsvpCrowding()$p_font + plt_theme
        plot_with_title <- add_experiment_title(base_plot, experiment_names())
        savePlot(
          plot = plot_with_title,
          filename = file,
          fileType = downloadFileType(),
          width = 8,
          height = 6
        )
      }
    )
    
    output$downloadRsvpResidualCrowding <- downloadHandler(
      filename = function() paste(
        app_title$default,
        paste0(
          'residual-rsvp-vs-residual-peripheral-crowding-by-grade.',
          downloadFileType()
        ),
        sep = "-"
      ),
      content = function(file) {
        base_plot <- rsvpCrowding()$residual + plt_theme
        plot_with_title <- add_experiment_title(base_plot, experiment_names())
        savePlot(
          plot = plot_with_title,
          filename = file,
          fileType = downloadFileType(),
          width = 8,
          height = 6
        )
      }
    )
    
    output$downloadRsvpCrowdingFovealGradePlot <- downloadHandler(
      filename = function() {
        paste0(
          experiment_names(),
          'rsvp-vs-foveal-crowding-by-grade.',
          downloadFileType()
        )
      },
      content = function(file) {
        plot <- rsvpCrowding()$f_grade + plt_theme
        savePlot(
          plot = plot,
          filename = file,
          fileType = downloadFileType(),
          width = 8,
          height = 6
        )
      }
    )
    
    output$downloadRsvpFovealAcuityGradePlot <- downloadHandler(
      filename = function () {
        paste0(get_short_experiment_name(experiment_names()),
               'rsvp-vs-fovel-acuity-by-grade.',
               downloadFileType())
      },
      content = function(file) {
        if (downloadFileType() == "png") {
          base_plot <- rsvpAcuityFoveal()[[2]] + plt_theme
          plot_with_title <- add_experiment_title(base_plot, experiment_names())
          ggsave(
            "tmp.svg",
            plot = plot_with_title,
            width = 8,
            height = 6,
            device = svglite,
            limitsize = FALSE
          )
          rsvg::rsvg_png("tmp.svg",
                         file,
                         width = 2400,
                         height = 1800)
        } else {
          base_plot <- rsvpAcuityFoveal()[[2]] + plt_theme
          plot_with_title <- add_experiment_title(base_plot, experiment_names())
          ggsave(
            file = file,
            plot = plot_with_title,
            device = svg,
            width = 8,
            height = 6,
            dpi = 300
          )
        }
      }
    )
    
    output$downloadFactorOutAgePlot <- downloadHandler(
      filename = function () {
        paste0(get_short_experiment_name(experiment_names()),
               'rsvp-vs-crowding-factored-age.',
               downloadFileType())
      },
      content = function(file) {
        if (downloadFileType() == "png") {
          ggsave(
            "tmp.svg",
            plot = factor_out_age_and_plot(df_list()) +
              plt_theme,
            width = 6,
            device = svglite,
            limitsize = FALSE
          )
          rsvg::rsvg_png("tmp.svg",
                         file,
                         width = 2400,
                         height = 1800)
        } else {
          ggsave(
            file = file,
            plot = factor_out_age_and_plot(df_list()) +
              plt_theme,
            device = svg,
            width = 6
          )
        }
      }
    )
    
    
    output$downloadRsvpPeripheralAcuityGradePlot <-
      downloadHandler(
        filename = function () {
          paste0(get_short_experiment_name(experiment_names()),
                 'rsvp-vs-periphreal-acuity-by-grade.',
                 downloadFileType())
        },
        content = function(file) {
          base_plot <- rsvpAcuityPeripheral()$grade + plt_theme
          plot_with_title <- add_experiment_title(base_plot, experiment_names())
          savePlot(plot = plot_with_title,
                   filename = file,
                   fileType = downloadFileType(),
                   width = 8,
                   height = 6
                   )
        }
      )
    
    output$downloadRsvpPeripheralAcuityFontPlot <-
      downloadHandler(
        filename = function () {
          paste0(get_short_experiment_name(experiment_names()),
                 'rsvp-vs-periphreal-acuity-by-font.',
                 downloadFileType())
        },
        content = function(file) {
          if (downloadFileType() == "png") {
            base_plot <- rsvpAcuityPeripheral()$font + plt_theme
            plot_with_title <- add_experiment_title(base_plot, experiment_names())
            ggsave(
              "tmp.svg",
              plot = plot_with_title,
              width = 8,
              height = 6,
              device = svglite,
              limitsize = FALSE
            )
            rsvg::rsvg_png("tmp.svg",
                           file,
                           width = 2400,
                           height = 1800)
          } else {
            base_plot <- rsvpAcuityPeripheral()$font + plt_theme
            plot_with_title <- add_experiment_title(base_plot, experiment_names())
            ggsave(
              file = file,
              plot = plot_with_title,
              device = svg,
              width = 8,
              height = 6,
              dpi = 300
            )
          }
        }
      )
    
    output$downloadrsvpRepeatedGradePlot <- downloadHandler(
      filename = function () {
        paste0(
          experiment_names(),
          'rsvp-vs-repeated-letter-crowding-by-grade.',
          downloadFileType()
        )
      },
      content = function(file) {
        if (downloadFileType() == "png") {
          ggsave(
            "tmp.svg",
            plot = rsvp_repeated_letter_crowding()[[2]] +
              plt_theme,
            width = 8,
            height = 6,
            device = svglite,
            limitsize = FALSE
          )
          rsvg::rsvg_png("tmp.svg",
                         file,
                         width = 2400,
                         height = 1800)
        } else {
          ggsave(
            file = file,
            plot = rsvp_repeated_letter_crowding()[[2]] +
              plt_theme,
            device = svg,
            width = 8,
            height = 6
          )
        }
      }
    )
    
    
    #### reading plots downlaod ####
    output$downloadOrdinaryPeripheralAcuityGradePlot <- downloadHandler(
      filename = function() paste0(
        get_short_experiment_name(experiment_names()),
        'reading-vs-peripheral-acuity-by-grade.',
        downloadFileType()
      ),
      content = function(file) {
        plot <- ordinaryAcuityPeripheral()$grade + plt_theme
        savePlot(
          plot = plot,
          filename = file,
          fileType = downloadFileType(),
          width = 6
        )
      }
    )
    
    output$downloadOrdinaryPeripheralAcuityFontPlot <- downloadHandler(
      filename = function() paste0(
        get_short_experiment_name(experiment_names()),
        'reading-vs-peripheral-acuity-by-font.',
        downloadFileType()
      ),
      content = function(file) {
        plot <- ordinaryAcuityPeripheral()$font + plt_theme
        savePlot(
          plot = plot,
          filename = file,
          fileType = downloadFileType(),
          width = 6
        )
      }
    )
    
    output$downloadOrdinaryFovealAcuityGradePlot <-
      downloadHandler(
        filename = function() {
          paste0("ordinary_foveal_acuity_grade", downloadFileType(), sep = ".")
        },
        content = function(file) {
          if (downloadFileType() == "png") {
            ggsave(
              "tmp.svg",
              plot = ordinaryAcuityFoveal()[[2]] +
                plt_theme,
              width = 8,
              height = 6,
              device = svglite,
              limitsize = FALSE
            )
            rsvg::rsvg_png("tmp.svg",
                           file,
                           width = 2400,
                           height = 1800)
          } else {
            ggsave(
              file = file,
              plot =  ordinaryAcuityFoveal()[[2]] +
                plt_theme,
              device = svg,
              width = 8,
              height = 6,
            )
          }
        }
      )
    output$downloadOrdinaryFovealCrowdingFontPlot <-
      downloadHandler(
        filename = function() {
          paste0(
            get_short_experiment_name(experiment_names()),
            "ordinary-reading-vs-foveal-crowding-by-font.",
            downloadFileType()
          )
        },
        content = function(file) {
          if (downloadFileType() == "png") {
            ggsave(
              "tmp.svg",
              plot = ordinaryCrowdingPlots()[[2]] + plt_theme,
              width = 8,
              height = 6,
              device = svglite,
              limitsize = FALSE
            )
            rsvg::rsvg_png("tmp.svg", file,
                           width = 1800)
          } else {
            ggsave(
              file = file,
              plot =  ordinaryCrowdingPlots()[[2]] + plt_theme,
              device = svg,
              width = 6,
            )
          }
        }
      )
    
    
    output$downloadOrdinaryFovealCrowdingGradePlot <-
      downloadHandler(
        filename = function() {
          paste0(
            get_short_experiment_name(experiment_names()),
            "ordinary-reading-vs-foveal-crowding-by-grade.",
            downloadFileType()
          )
        },
        content = function(file) {
          if (downloadFileType() == "png") {
            base_plot <- ordinaryCrowdingPlots()[[4]] + plt_theme
            plot_with_title <- add_experiment_title(base_plot, experiment_names())
            ggsave(
              "tmp.svg",
              plot = plot_with_title,
              width = 8,
              height = 6,
              device = svglite,
              limitsize = FALSE
            )
            rsvg::rsvg_png("tmp.svg", file,
                           width = 1800)
          } else {
            base_plot <- ordinaryCrowdingPlots()[[4]] + plt_theme
            plot_with_title <- add_experiment_title(base_plot, experiment_names())
            ggsave(
              file = file,
              plot = plot_with_title,
              device = svg,
              width = 6,
            )
          }
        }
      )
    
    # Font-aggregated plot download handlers
    output$downloadFontAggregatedReadingRsvpCrowdingPlot <-
      downloadHandler(
        filename = function() {
          paste0(
            get_short_experiment_name(experiment_names()),
            "font-aggregated-reading-rsvp-vs-peripheral-crowding.",
            downloadFileType()
          )
        },
        content = function(file) {
          plot <- fontAggregatedReadingRsvpCrowding()
          if (!is.null(plot)) {
            plot_with_title <- add_experiment_title(plot + plt_theme, experiment_names())
            if (downloadFileType() == "png") {
              ggsave(
                "tmp.svg",
                plot = plot_with_title,
                width = 8,
                height = 6,
                unit = "in",
                device = svglite,
                limitsize = FALSE
              )
              rsvg::rsvg_png("tmp.svg",
                             file,
                             width = 2400,
                             height = 1800)
            } else {
              ggsave(
                file = file,
                plot = plot_with_title,
                width = 8,
                height = 6,
                unit = "in",
                device = ifelse(
                  downloadFileType() == "svg",
                  svglite::svglite,
                  downloadFileType()
                ),
                limitsize = FALSE
              )
            }
          }
        }
      )
    
    output$downloadFontAggregatedOrdinaryReadingCrowdingPlot <-
      downloadHandler(
        filename = function() {
          paste0(
            get_short_experiment_name(experiment_names()),
            "font-aggregated-ordinary-reading-vs-peripheral-crowding.",
            downloadFileType()
          )
        },
        content = function(file) {
          plot <- fontAggregatedOrdinaryReadingCrowding()
          if (!is.null(plot)) {
            plot_with_title <- add_experiment_title(plot + plt_theme, experiment_names())
            if (downloadFileType() == "png") {
              ggsave(
                "tmp.svg",
                plot = plot_with_title,
                width = 8,
                height = 6,
                unit = "in",
                device = svglite,
                limitsize = FALSE
              )
              rsvg::rsvg_png("tmp.svg",
                             file,
                             width = 2400,
                             height = 1800)
            } else {
              ggsave(
                file = file,
                plot = plot_with_title,
                width = 8,
                height = 6,
                unit = "in",
                device = ifelse(
                  downloadFileType() == "svg",
                  svglite::svglite,
                  downloadFileType()
                ),
                limitsize = FALSE
              )
            }
          }
        }
      )
    
    output$downloadFontAggregatedRsvpCrowdingPlot <-
      downloadHandler(
        filename = function() {
          paste0(
            get_short_experiment_name(experiment_names()),
            "font-aggregated-rsvp-vs-peripheral-crowding.",
            downloadFileType()
          )
        },
        content = function(file) {
          plot <- fontAggregatedRsvpCrowding()
          if (!is.null(plot)) {
            plot_with_title <- add_experiment_title(plot + plt_theme, experiment_names())
            if (downloadFileType() == "png") {
              ggsave(
                "tmp.svg",
                plot = plot_with_title,
                width = 8,
                height = 6,
                unit = "in",
                device = svglite,
                limitsize = FALSE
              )
              rsvg::rsvg_png("tmp.svg",
                             file,
                             width = 2400,
                             height = 1800)
            } else {
              ggsave(
                file = file,
                plot = plot_with_title,
                width = 8,
                height = 6,
                unit = "in",
                device = ifelse(
                  downloadFileType() == "svg",
                  svglite::svglite,
                  downloadFileType()
                ),
                limitsize = FALSE
              )
            }
          }
        }
      )
    
    output$downloadOrdinaryPeripheralCrowdingFontPlot <-
      downloadHandler(
        filename = function() {
          paste0(
            get_short_experiment_name(experiment_names()),
            "ordinary-reading-vs-peripheral-crowding-by-font.",
            downloadFileType()
          )
        },
        content = function(file) {
          if (downloadFileType() == "png") {
            base_plot <- ordinaryCrowdingPlots()[[1]] + plt_theme
            plot_with_title <- add_experiment_title(base_plot, experiment_names())
            ggsave(
              "tmp.svg",
              plot = plot_with_title,
              width = 8,
              height = 6,
              device = svglite,
              limitsize = FALSE
            )
            rsvg::rsvg_png("tmp.svg",
                           file,
                           width = 2400,
                           height = 1800)
          } else {
            base_plot <- ordinaryCrowdingPlots()[[1]] + plt_theme
            plot_with_title <- add_experiment_title(base_plot, experiment_names())
            ggsave(
              file = file,
              plot = plot_with_title,
              device = svg,
              width = 8,
              height = 6,
            )
          }
        }
      )
    
    output$downloadOrdinaryPeripheralCrowdingGradePlot <-
      downloadHandler(
        filename = function() {
          paste0(
            get_short_experiment_name(experiment_names()),
            "ordinary-reading-vs-peripheral-crowding-by-grade.",
            downloadFileType()
          )
        },
        content = function(file) {
          if (downloadFileType() == "png") {
            ggsave(
              "tmp.svg",
              plot = ordinaryCrowdingPlots()[[3]] +
                plt_theme,
              width = 8,
              height = 6,
              device = svglite,
              limitsize = FALSE
            )
            rsvg::rsvg_png("tmp.svg",
                           file,
                           width = 2400,
                           height = 1800)
          } else {
            ggsave(
              file = file,
              plot =  ordinaryCrowdingPlots()[[3]] +
                plt_theme,
              device = svg,
              width = 8,
              height = 6,
            )
          }
        }
      )
    
    output$downloadReadingRepeatedGradePlot <- downloadHandler(
      filename =  function() {
        paste0(
          experiment_names(),
          "reading-vs-repeated-letter-crowding-by-grade.",
          downloadFileType()
        )
      },
      content = function(file) {
        if (downloadFileType() == "png") {
          ggsave(
            "tmp.svg",
            plot = readingRepeatedPlots()[[2]] +
              plt_theme,
            width = 8,
            height = 6,
            device = svglite,
            limitsize = FALSE
          )
          rsvg::rsvg_png("tmp.svg",
                         file,
                         width = 2400,
                         height = 1800)
        } else {
          ggsave(
            file = file,
            plot = readingRepeatedPlots()[[2]] +
              plt_theme,
            device = svg,
            width = 8,
            height = 6
          )
        }
      }
    )
    
    output$downloadCorrMatrixPlot <- downloadHandler(
      filename = function() paste0(get_short_experiment_name(experiment_names()),
                        'correlation-matrix.',
                        downloadFileType()),
      content = function(file) {
        p <- add_experiment_title(corrMatrix()$plot, experiment_names())
        save_plots_display_download(
          file = file,
          plot = p,
          file_type = downloadFileType(),
          width_in = corrMatrix()$width,
          height_in = corrMatrix()$height,
          disp_w = 700,
          limitsize = FALSE,
          vector_size_scale = 1.4
        )
      }
    )
    
    output$downloadNMatrixPlot <- downloadHandler(
      filename = function() paste0(get_short_experiment_name(experiment_names()), "n-matrix.", downloadFileType()),
      content = function(file) {
        p <- add_experiment_title(corrMatrix()$n_plot, experiment_names())
        save_plots_display_download(
          file = file,
          plot = p,
          file_type = downloadFileType(),
          width_in = corrMatrix()$width,
          height_in = corrMatrix()$height,
          disp_w = 700,
          limitsize = FALSE,
          vector_size_scale = 1.4
        )
      }
    )
    

  
})
