#!/usr/bin/env Rscript
# Standalone ColorRSVP transparency-threshold separability analysis.
#
# Prints metrics, clustered coefficients, and nested model ANOVA to the console.
# Does NOT write files by default (results also appear in the Analyzer:
#   ANOVA tab = tables; Plots tab = M1–M4 predicted-vs-actual plots).
#
# Optional publication export:
#   Rscript --vanilla scripts/color_rsvp_separability_analysis.R --save DIR [zips...]
#
# Usage (from repo root):
#   Rscript --vanilla scripts/color_rsvp_separability_analysis.R
#   Rscript --vanilla scripts/color_rsvp_separability_analysis.R \
#     local-test-data/ColorRsvp24.results.zip
#   Rscript --vanilla scripts/color_rsvp_separability_analysis.R --save /tmp/sep_out \
#     local-test-data/ColorRsvp17.results.zip \
#     local-test-data/ColorRsvp21.results.zip \
#     local-test-data/ColorRsvp24.results.zip

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tibble)
  library(rlang)
  library(ggplot2)
  library(ggpp)
})

args <- commandArgs(trailingOnly = TRUE)

save_dir <- NULL
if (length(args) >= 1 && identical(args[[1]], "--save")) {
  if (length(args) < 2) {
    stop("--save requires an output directory path.")
  }
  save_dir <- args[[2]]
  args <- args[-c(1, 2)]
}

if (file.exists("R/plot/color_transparency_plots.R")) {
  root <- normalizePath(".")
} else if (file.exists("../R/plot/color_transparency_plots.R")) {
  root <- normalizePath("..")
} else {
  stop("Run from the Easyeyes-Analyzer repo root.")
}
setwd(root)

source("R/plot/font_comparision_plots.R")
source("R/plot/color_transparency_plots.R")
source("R/utils/color_rsvp_separability.R")

default_zips <- c(
  "local-test-data/ColorRsvp17.results.zip",
  "local-test-data/ColorRsvp21.results.zip",
  "local-test-data/ColorRsvp24.results.zip"
)
zips <- if (length(args) >= 1) args else default_zips
zips <- zips[file.exists(zips)]
if (length(zips) < 1) {
  stop("No ColorRSVP zip files found. Pass paths as arguments.")
}

load_zip_dfs <- function(zip) {
  files <- unzip(zip, list = TRUE)$Name
  csvs <- files[grepl("_UTC.*\\.csv$", files, ignore.case = TRUE)]
  out <- list()
  for (f in csvs) {
    con <- unz(zip, f)
    df <- tryCatch(
      read.csv(con, stringsAsFactors = FALSE, check.names = FALSE),
      error = function(e) NULL
    )
    try(close(con), silent = TRUE)
    if (is.null(df) || !is.data.frame(df)) next
    if (!"questMeanAtEndOfTrialsLoop" %in% names(df)) next
    if (!"conditionName" %in% names(df)) next
    out[[length(out) + 1L]] <- df
  }
  out
}

cat("Loading zips:\n")
data_list <- list()
for (z in zips) {
  cat("  ", z, "\n")
  data_list <- c(data_list, load_zip_dfs(z))
}
cat("Sessions with quest ends:", length(data_list), "\n")

analysis <- analyze_color_rsvp_separability(data_list, summary_list = NULL)
if (!isTRUE(analysis$ok)) {
  cat("Analysis failed:", analysis$footnote, "\n")
  quit(status = 1)
}

cat("\n=== Prep ===\n")
cat("Participants (N):", analysis$prep$n_participants, "\n")
cat("Colors:", paste(analysis$prep$colors_used, collapse = ", "), "\n")
cat(
  "Excluded thresholds > 1:",
  analysis$prep$n_excluded_gt1, "/", analysis$prep$n_before_gt1, "\n"
)
cat("SE method:", analysis$se_method, "\n")
cat("\n", analysis$footnote, "\n", sep = "")

cat("\n=== Model metrics ===\n")
print(as.data.frame(color_rsvp_separability_metrics_table(analysis)))

cat("\n=== Coefficients (clustered by observer) ===\n")
print(as.data.frame(color_rsvp_separability_coef_table(analysis)))

cat("\n=== Nested model comparisons (OLS ANOVA) ===\n")
print(as.data.frame(color_rsvp_separability_comparison_table(analysis)))

cat("\n=== Per-model footnotes (publication detail) ===\n")
for (nm in c("M1", "M2", "M3", "M4")) {
  cat("\n---- ", nm, " ----\n", sep = "")
  cat(color_rsvp_separability_model_footnote_full(analysis, nm), "\n")
}

if (is.null(save_dir)) {
  cat(
    "\nNo files written (console only). ",
    "In the Analyzer: ANOVA tab = tables; Plots tab = M1–M4 plots. ",
    "For a publication bundle, re-run with --save DIR.\n",
    sep = ""
  )
  quit(status = 0)
}

dir.create(save_dir, showWarnings = FALSE, recursive = TRUE)
utils::write.csv(
  color_rsvp_separability_metrics_table(analysis),
  file.path(save_dir, "metrics.csv"),
  row.names = FALSE
)
utils::write.csv(
  color_rsvp_separability_coef_table(analysis),
  file.path(save_dir, "coefficients_clustered.csv"),
  row.names = FALSE
)
utils::write.csv(
  color_rsvp_separability_comparison_table(analysis),
  file.path(save_dir, "model_comparisons.csv"),
  row.names = FALSE
)
utils::write.csv(
  analysis$data,
  file.path(save_dir, "loo_factors.csv"),
  row.names = FALSE
)

plots <- plot_color_rsvp_separability_all(analysis)
for (nm in names(plots)) {
  p <- plots[[nm]]
  if (is.null(p)) next
  f <- file.path(save_dir, paste0("pred_vs_actual_", nm, ".png"))
  ggplot2::ggsave(
    f, p,
    width = 7.5, height = 7.2, units = "in", dpi = 200, limitsize = FALSE
  )
  cat("Wrote", f, "\n")
}

pdf_file <- file.path(save_dir, "color_rsvp_separability_plots.pdf")
grDevices::pdf(pdf_file, width = 7.5, height = 7.5, onefile = TRUE)
for (nm in names(plots)) {
  if (!is.null(plots[[nm]])) print(plots[[nm]])
}
grDevices::dev.off()
cat("Wrote", pdf_file, "\n")
cat("Done. Outputs in", normalizePath(save_dir), "\n")
