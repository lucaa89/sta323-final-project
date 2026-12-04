# ==============================================================================
# STA323 FINAL PROJECT - REPRODUCE ALL RESULTS
# ------------------------------------------------------------------------------
# Open sta323-final-project.Rproj in RStudio and run this file
# (Source, or source("makeResults.R")). It runs every step in order and
# renders the report to report/final_report.pdf.
#
# Everything needed is in the repo:
#   - data/raw/ holds a cached snapshot of the TDCJ website, so step 1 runs
#     offline and always gives the same 605 inmates;
#   - data/processed/emotion_scores_raw.rds holds the cached model scores,
#     so step 2 does not need Python. (Python with torch and transformers is
#     only needed to classify the statements again; see 02_text_analysis.R.)
#
# Generated files (output/, report/*.pdf, report/*.html) are not tracked in
# git; this script recreates them.
# ==============================================================================

library(here)

steps <- c(
  "R/01_data_cleaning.R",          # scrape (from cache) and clean
  "R/02_text_analysis.R",          # emotion scores (from cache)
  "R/03_statistical_analysis.R",   # models and tables -> output/tables/
  "R/04_visualizations.R"          # figures -> output/figures/
)

for (step in steps) {
  path <- here(step)
  if (!file.exists(path) || file.size(path) == 0) {
    message("Skipping ", step, " (missing or empty)")
    next
  }
  message("\n==== Running ", step, " ====")
  # Each script runs in its own environment, so objects from one step
  # cannot silently leak into the next; steps communicate only via files.
  source(path, local = new.env())
}

# Render the report ------------------------------------------------------------
report <- here("report", "final_report.qmd")
message("\n==== Rendering ", report, " ====")

old_wd <- setwd(here("report"))
if (requireNamespace("quarto", quietly = TRUE)) {
  quarto::quarto_render("final_report.qmd", output_format = "typst")
} else {
  system2("quarto", c("render", "final_report.qmd", "--to", "typst"))
}
setwd(old_wd)

message("\nDone. Report: report/final_report.pdf")