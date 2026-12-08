# Tab modules
source("R/load_ui.R")
source("R/report/error_explanations.R")
source("R/report/warning_explanations.R")
source("R/report/unmet_needs_explanations.R")
# Cache-bust www/ assets so browser picks up JS/CSS edits on refresh.
www_asset_version <- function(filename) {
  info <- file.info(file.path("www", filename))
  if (is.null(info) || is.na(info$mtime[[1]])) {
    return(as.character(as.integer(Sys.time())))
  }
  as.character(as.integer(info$mtime[[1]]))
}
summary_table_js_v <- www_asset_version("summaryTable.js")
ui_css_v <- www_asset_version("ui.css")
plots_page_progress_js_v <- www_asset_version("plotsPageProgress.js")
file_upload_progress_js_v <- www_asset_version("fileUploadProgress.js")
# packages
library(shiny)
library(shinytitle)
library(svglite)
library(shinycssloaders)
library(shinyjs)
library(shinyalert)
shinyUI(
  navbarPage(
    id = "navbar",
    title = div(
      # Seed the static default so the header is visible in the initial HTML.
      # Shiny can still replace it with the experiment name after upload.
      htmltools::tagAppendChild(
        textOutput("app_title"),
        "EasyEyes Analyze"
      ),
      div(id = "timer", "00:00:00")
    ),
    windowTitle = "EasyEyes Analysis",
    use_shiny_title(),
    header = tagList(
      tags$head(
        tags$script(type = "text/javascript",
                    src = "https://cdnjs.cloudflare.com/ajax/libs/mathjax/2.7.7/MathJax.js?config=TeX-MML-AM_CHTML"),
        # JSZip used to DEFLATE STORE zips / pack CSVs before Shiny upload
        tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/jszip/3.10.1/jszip.min.js"),
            tags$script(src = paste0("ui.js?v=", www_asset_version("ui.js"))),
        tags$script(src = "controlPanel.js?v=languages"),
        tags$script(src = "compressBeforeUpload.js"),
        tags$script(src = paste0("fileUploadProgress.js?v=", file_upload_progress_js_v)),
        tags$script(src = paste0("plotsPageProgress.js?v=", plots_page_progress_js_v)),
        tags$script(src = paste0("summaryTable.js?v=", summary_table_js_v)),
        tags$script(HTML(paste0(
          "window.errorExplanations = ",
          error_explanations_json(),
          ";\nwindow.unmetNeedsExplanations = ",
          unmet_needs_explanations_json(),
          ";\nwindow.warningExplanations = ",
          warning_explanations_json(),
          ";"
        ))),
        tags$link(
          rel = "stylesheet",
          type = "text/css",
          href = paste0("ui.css?v=", ui_css_v)
        ),
        tags$script(HTML("
          Shiny.addCustomMessageHandler('updateFileProgress', function(data) {
            if (data.close) {
              if (window.EasyEyesFileProgress &&
                  window.EasyEyesFileProgress.finish) {
                window.EasyEyesFileProgress.finish();
              } else if (window.EasyEyesFileProgress) {
                window.EasyEyesFileProgress.reset();
              }
              return;
            }
            var phase = data.phase || 'reading';
            if (window.EasyEyesFileProgress) {
              if (phase === 'uploading') {
                window.EasyEyesFileProgress.setUploading(
                  data.value, data.detail
                );
              } else if (phase === 'processing') {
                window.EasyEyesFileProgress.setProcessing(data.detail);
              } else {
                window.EasyEyesFileProgress.setReading(
                  data.value, data.detail
                );
              }
            } else {
              var bar = document.getElementById('file-progress-bar');
              var pct = document.getElementById('file-progress-pct');
              var detail = document.getElementById('file-progress-detail');
              if (bar) bar.style.width = data.value + '%';
              if (pct) pct.innerText = Math.round(data.value) + '%';
              if (detail) detail.innerText = data.detail || '';
            }
          });
        "))
      ),
      div(
        style = "background-color: #e6f2ff;border-radius: 10px; padding: 3pt; margin-bottom: 3pt;",
        id = "controlPanel",
        useShinyjs(),
        div(
          style = "margin-left:12px;",
          div(
            fileInput(
              "file",
              NULL,
              accept = c(".csv", ".zip", '.xlsx'),
              buttonLabel = "Select CSV files or ZIP file",
              multiple = T,
              width = '1000px'
            ) |>
              tagAppendAttributes(onInput = "const id = $(this).find('input[type=\"file\"]').attr('id');
                         Shiny.setInputValue(id + '_click', Math.random());")
          ),
          htmlOutput("fileStatusMessage"),
          radioButtons(
            "fileType",
            "Select download file type:",
            c(
              "eps" = "eps",
              "pdf" = "pdf",
              "png" = "png",
              "svg" = "svg"
            ),
            inline = TRUE,
            selected = "png"
          ),
          downloadButton("downloadAll", "Download All"),
          radioButtons(
            "filterInput",
            "Select participants by reading speed:",
            c(
              'all' = 'all',
              'slowest 25%' = 'slowest',
              'fastest 75%' = 'fastest'
            ),
            inline = TRUE,
            selected = "all"
          ),
          radioButtons(
            "skillFilter",
            "Select participants by skill level:",
            c(
              "all participants"    = "all",
              "only skilled readers"   = "skilled",
              "only unskilled readers" = "unskilled"
            ),
            inline = TRUE,
            selected = "all"
          ),
          div(
            style = "display: flex; align-items: center; flex-wrap: wrap; gap: 5px;",
            tags$span("Exclude spacingDeg thresholds with fewer than"),
            numericInput(
              'NQuestTrials',
              NULL,
              value = 10,
              min = 1,
              width = '60px'
            ),
            tags$span("good Quest trials.")
          ),
          div(
            style = "display: flex; align-items: center; flex-wrap: wrap; gap: 5px;",
            tags$span("Exclude thresholds with fewer than"),
            numericInput(
              'NWrongTrials',
              NULL,
              value = 0,
              min = 0,
              width = '60px'
            ),
            tags$span("wrong Quest trials.")
          ),
          div(
            style = "display: flex; align-items: center; gap: 5px;",
            tags$span("Exclude thresholds with QUEST SD >"),
            numericInput(
              'maxQuestSD',
              NULL,
              value = 0.2,
              min = 0,
              width = '60px'
            ),
            tags$span(".")
          ),
          div(
            style = "display: flex; align-items: center; gap: 5px;",
            tags$span("Exclude ordinary reading speeds over"),
            numericInput(
              'maxReadingSpeed',
              NULL,
              value = 10000,
              min = 0,
              width = '90px'
            ),
            tags$span("words/min.")
          ),
          div(
            style = "display: flex; align-items: center; gap: 5px;",
            tags$span("  Exclude participants with rulerCm <"),
            numericInput(
              'minRulerCm',
              NULL,
              value = 0,
              min = 0,
              width = '90px'
            ),
            tags$span(" cm")
          ),
          div(
            style = "display: flex; align-items: center; gap: 5px;",
            tags$span("calibrateDistanceCheckLengthSDLogAllowed:"),
            numericInput(
              'calibrateTrackDistanceCheckLengthSDLogAllowed',
              NULL,
              value = 0.012,
              min = 0,
              width = '90px'
            )
          ),
          div(
            style = "display: flex; align-items: center; gap: 5px;",
            tags$span("Exclude ordinary reading speeds with less than "),
            numericInput(
              'minCQAccuracy',
              NULL,
              value = 80,
              min = 0,
              max = 100,
              width = '50px'
            ),
            tags$span("% comprehension.")
          ),
          checkboxGroupInput(
            inputId = "conditionName",
            label = "Include these conditionNames:",
            inline = FALSE,
            choices = NULL,
            selected = NULL
          ),
          div(
            id = "thresholdParameterSelector",
            style = "display: none;",
            selectInput(
              'thresholdParameter',
              'thresholdParameter:',
              choices =  NULL,
              selected = NULL
            )
          ),
          HTML("In all plots, unless otherwise indicated: <br> 
     <ul>
         <li>Each point represents all the relevant data for one participant.</li>
         <li>Each font (and language) is represented by a different color.</li>
     </ul>")
        )
      )
    ),
    # tabs
    tabPanel("Sessions", value = "Sessions", sessionTab),
    tabPanel("Stats", value = "Stats", statTabUI("stats")),
    tabPanel("Plots", value = "Plots", plotsTabUI()),
    tabPanel("Languages", value = "Languages", languagesTabUI("languages")),
    tabPanel("ANOVA", value = "Anova", anovaTabUI("anova")),
    tabPanel("Distance", value = "Distance", distanceTabUI("distance")),
    tabPanel("Quality", value = "Quality", qualityTabUI("quality")),
    tabPanel("Timing", value = 'Timing', timingTabUI("timing")),
    tabPanel("Staircases", value = "Staircases", staircasesTabUI("staircases")),
    tabPanel("Sound", value = "Sound", soundTabUI("sound")),
    tabPanel("Profile", value = "Profile", profileTabUI("profile")),
    tabPanel("FormSpree", value = "FormSpree", formSpreeTabUI("formSpree"))
  )
)
