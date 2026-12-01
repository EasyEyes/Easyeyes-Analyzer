sessionTab <- tabPanel(
  'Sessions',
    div(
      class = "sessions-toolbar",
      div(
        class = "sessions-toolbar-downloads",
        downloadButton("report", "Download HTML"),
        downloadButton("sessionCsv", "Download xlsx")
      ),
      div(
        class = "sessions-toolbar-search",
        HTML('<input type="text" id="search"/>')
      ),
      div(
        class = "group-attempts-toggle",
        tags$span(class = "group-mode-title", "Group by"),
        tags$span(class = "group-mode-name group-mode-pavlovia", "Pavlovia"),
        checkboxInput(
          "groupByProlificSession",
          label = NULL,
          value = TRUE
        ),
        tags$span(
          class = "group-mode-name group-mode-prolific active", "Prolific"
        )
      )
    ),
    shinycssloaders::withSpinner(DT::dataTableOutput('ex1'), type = 4)
)
