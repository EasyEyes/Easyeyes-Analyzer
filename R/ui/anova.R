anovaTabUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        12,
        h3("ANOVA Analysis by Font"),
        p("Analysis of variance and pairwise comparisons between fonts for each measure."),
        br(),
        downloadButton(ns("downloadAnovaTables"), "Download")
      )
    ),
    fluidRow(
      column(
        6,
        h4("Reading Speed"),
        h5("ANOVA Results"),
        tableOutput(ns("readingANOVA")),
        h5("Pairwise Comparisons (Bonferroni corrected)"),
        tableOutput(ns("readingPairwise"))
      ),
      column(
        6,
        h4("Crowding Distance"),
        h5("ANOVA Results"),
        tableOutput(ns("crowdingANOVA")),
        h5("Pairwise Comparisons (Bonferroni corrected)"),
        tableOutput(ns("crowdingPairwise"))
      )
    ),
    fluidRow(
      column(
        6,
        h4("RSVP Reading Speed"),
        h5("ANOVA Results"),
        tableOutput(ns("rsvpANOVA")),
        h5("Pairwise Comparisons (Bonferroni corrected)"),
        tableOutput(ns("rsvpPairwise"))
      ),
      column(
        6,
        h4("Beauty Rating"),
        h5("ANOVA Results"),
        tableOutput(ns("beautyANOVA")),
        h5("Pairwise Comparisons (Bonferroni corrected)"),
        tableOutput(ns("beautyPairwise"))
      )
    ),
    fluidRow(
      column(
        6,
        h4("Comfort Rating"),
        h5("ANOVA Results"),
        tableOutput(ns("comfortANOVA")),
        h5("Pairwise Comparisons (Bonferroni corrected)"),
        tableOutput(ns("comfortPairwise"))
      ),
      column(6)
    ),
    hr(),
    fluidRow(
      column(
        12,
        h3("Color RSVP Transparency Separability"),
        p(paste(
          "Leave-one-out color and observer factors on log10(threshold).",
          "Models M1–M4; coefficient SEs clustered by observer (CR1).",
          "Thresholds > 1 are excluded. White is included when present in the data.",
          "Predicted-vs-actual plots for M1–M4 are on the Plots tab."
        )),
        downloadButton(
          ns("downloadColorRsvpSeparability"),
          "Download Color RSVP Transparency Separability"
        ),
        br(), br(),
        div(
          class = "color-rsvp-sep-footnote",
          style = paste(
            "white-space: pre-wrap; overflow: visible; max-height: none;",
            "word-break: break-word; font-family: monospace; font-size: 12px;",
            "line-height: 1.45; background: #f7f7f7; padding: 10px 12px;",
            "border: 1px solid #ddd;"
          ),
          verbatimTextOutput(ns("colorRsvpSepFootnote"), placeholder = FALSE)
        ),
        h4("Model fit (R², AIC, RMSE)"),
        tableOutput(ns("colorRsvpSepMetrics")),
        h4("Coefficients (clustered SE, 95% CI, p)"),
        div(
          style = "overflow: visible; max-height: none;",
          tableOutput(ns("colorRsvpSepCoefs"))
        ),
        h4("Model comparisons (nested OLS ANOVA)"),
        p("M1 vs M2: interaction; M2 vs M3 / M2 vs M4: both factors needed?"),
        tableOutput(ns("colorRsvpSepComparisons"))
      )
    )
  )
}
