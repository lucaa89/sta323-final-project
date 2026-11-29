# Famous Last Words: A Textual Analysis of Texas Death Row Last Statements

Yuhan Dong and Luca Gragnoli — STA 323, Fall 2026

We scrape the last statements of all 605 people executed in Texas between 1982 and 2026 from the Texas Department of Criminal Justice, score each statement on 28 emotions with a pretrained RoBERTa classifier (GoEmotions), and study how emotional content varies with execution year, age, and race, and which words are distinctive of each emotion. A Shiny app lets users explore the results.

## How to reproduce the results

1. Download and install [R from CRAN](https://cran.r-project.org/mirrors.html) and [RStudio](https://posit.co/download/rstudio-desktop/). RStudio includes Quarto, which renders the report.
2. Clone this repository:
   `git clone https://github.com/lucaa89/sta323-final-project`
3. Open `sta323-final-project.Rproj` in RStudio and install the required packages:
   ```r
   install.packages(c("tidyverse", "rvest", "janitor", "here", "reticulate",
                      "nnet", "sandwich", "lmtest", "tidytext", "tidylo",
                      "shiny", "quarto", "ragg"))
   ```
4. Run `makeResults.R`. It runs the scripts in `R/` in order and renders the report to `report/final_report.pdf`.
5. To launch the Shiny app, open `app.R` and click **Run App**.

## Notes

- **No internet or Python needed.** `data/raw/` holds a cached snapshot of the TDCJ website (accessed November 28, 2026), and `data/processed/emotion_scores_raw.rds` holds the cached model scores. Python with `torch` and `transformers` is only needed to re-classify the statements (set `RERUN_MODEL <- TRUE` in `R/02_text_analysis.R`).
- **Repository structure:** `R/` analysis scripts (run in numbered order), `data/` raw and processed data, `report/` report source, `slides/` presentation slides (PDF), `app.R` Shiny app.