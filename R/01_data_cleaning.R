
# ==============================================================================
# STA323 FINAL PROJECT
# 01 - DATA COLLECTION AND CLEANING
# ------------------------------------------------------------------------------
# Authors : Luca, Yuhan
# Updated : 2026-11-29 (v3: adds language detection)
# Source  : Texas Department of Criminal Justice (TDCJ), "Executed Inmates"
#           https://www.tdcj.texas.gov/death_row/executed_inmates.html
#
# What this script does
#   Scrapes the TDCJ table of executed inmates, follows each inmate's
#   "Last Statement" link, extracts the statement text, classifies whether a
#   statement was given, and writes a clean, analysis-ready dataset.
#
# How to run
#   Source the whole file from inside the project (here() finds the project
#   root through the .Rproj or .here file). The first run downloads one page
#   per inmate with a pause between requests, which takes roughly 10-15
#   minutes. The main table and all pages are cached in data/raw/, so later
#   runs take seconds, work offline, and always use the same snapshot.
#   Set REFRESH_CACHE <- TRUE to download everything again.
#
# Outputs
#   data/raw/executed_inmates_table_raw.csv    main table as scraped, plus URLs
#   data/raw/last_statements_raw.csv           statement text as extracted
#   data/raw/executed_inmates.html             cached main table (snapshot)
#   data/raw/html/                             cached statement pages
#   data/processed/executed_inmates_clean.csv
#   data/processed/executed_inmates_clean.rds  same data, keeps column types
#                                              (includes `language`: English,
#                                              Spanish, Mixed, Other, Undetermined)
#                                              (read this one in later scripts)
#
# Sections
#   0. Setup: packages, settings, folders
#   1. Helper functions
#   2. Scrape the main table
#   3. Extract per-inmate URLs
#   4. Download statement pages (cached)
#   5. Extract and classify statements
#   6. Clean and type variables
#   7. Validate
#   8. Save
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. SETUP
# ------------------------------------------------------------------------------

library(tidyverse)  # dplyr, readr, stringr, purrr, tidyr, lubridate (>= 2.0)
library(rvest)      # read_html(), html_elements(), html_table(), url_absolute()
library(janitor)    # clean_names()
library(here)       # project-relative paths

# Settings ---------------------------------------------------------------------
SOURCE_URL    <- "https://www.tdcj.texas.gov/death_row/executed_inmates.html"
REQUEST_DELAY <- 1      # seconds between requests, to be polite to the server
REFRESH_CACHE <- FALSE  # TRUE = re-download pages that are already cached

# Texts at most this long are checked for "no statement" wording (section 5).
NO_STATEMENT_MAX_CHARS <- 100

# Folders ----------------------------------------------------------------------
RAW_DIR       <- here("data", "raw")
HTML_CACHE    <- here("data", "raw", "html")
PROCESSED_DIR <- here("data", "processed")

# Create folders before anything is written to them.
walk(c(RAW_DIR, HTML_CACHE, PROCESSED_DIR),
     dir.create, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------------------------
# 1. HELPER FUNCTIONS
# ------------------------------------------------------------------------------

# Return the absolute URL of the first link in a table row whose text matches
# `text_pattern` or whose address matches `href_pattern`, or NA if none does.
# Matching on text/address, rather than on the link's position in the row,
# means a missing or reordered link cannot put a URL in the wrong column.
# The address fallback is needed because a few rows on the TDCJ page have a
# typo in the link text ("Last Statemen", e.g. executions 394, 416, 419).
extract_link <- function(row, text_pattern, href_pattern = NULL,
                         base_url = SOURCE_URL) {
  links <- html_elements(row, "a")
  texts <- html_text2(links)
  hrefs <- html_attr(links, "href")
  
  hit <- str_detect(texts, regex(text_pattern, ignore_case = TRUE))
  if (!is.null(href_pattern)) {
    hit <- hit | str_detect(hrefs, regex(href_pattern, ignore_case = TRUE))
  }
  hit[is.na(hit)] <- FALSE
  
  if (!any(hit)) return(NA_character_)
  url_absolute(hrefs[which(hit)[1]], base_url)
}

# Local file where a page is cached.
cache_file <- function(url) file.path(HTML_CACHE, basename(url))

# Download one page into the cache unless it is already there.
# Returns NA on success and the error message on failure, so failures are
# recorded instead of being silently turned into missing values.
download_page <- function(url) {
  path <- cache_file(url)
  if (file.exists(path) && !REFRESH_CACHE) return(NA_character_)
  
  Sys.sleep(REQUEST_DELAY)
  fail <- function(cond) {
    if (file.exists(path)) file.remove(path)  # never cache a partial page
    conditionMessage(cond)
  }
  tryCatch({
    download.file(url, path, quiet = TRUE, mode = "wb")
    NA_character_
  }, error = fail, warning = fail)
}

# Extract the last statement from a cached statement page.
# The pages put the label in its own paragraph, followed by the statement:
#   <p><strong>Last Statement:</strong></p>
#   <p>First paragraph of the statement.</p>
#   <p>Second paragraph ...</p>
# All paragraphs after the label are kept (multi-paragraph statements are
# common), plus any text that shares the label's own paragraph.
# Returns a one-row tibble: the text (paragraphs separated by a blank line)
# and a note saying whether extraction worked.
extract_statement <- function(path) {
  result <- function(text, note) tibble(statement_raw = text, extract_note = note)
  
  if (is.na(path) || !file.exists(path)) {
    return(result(NA_character_, "page not available"))
  }
  
  page  <- read_html(path)
  label <- html_element(
    page,
    xpath = "//p[starts-with(normalize-space(), 'Last Statement')]"
  )
  if (inherits(label, "xml_missing")) {
    return(result(NA_character_, "label not found"))
  }
  
  inline <- html_text2(label) %>%
    str_remove(regex("^\\s*Last Statement:?", ignore_case = TRUE))
  following <- html_elements(label, xpath = "following-sibling::p") %>%
    html_text2()
  
  paragraphs <- str_trim(c(inline, following))
  paragraphs <- paragraphs[paragraphs != ""]
  if (length(paragraphs) == 0) {
    return(result(NA_character_, "label found, no text"))
  }
  result(str_c(paragraphs, collapse = "\n\n"), "ok")
}

# Wording TDCJ uses when no statement was made, e.g. "No statement given.",
# "This inmate declined to make a last statement.", "None.", "No".
# It is only applied to short texts (NO_STATEMENT_MAX_CHARS), so a real
# statement that happens to contain "no statement" is not misclassified.
# Rule used: if the inmate said anything on the record, it is a statement
# (so "I have no last words. I am ready." counts as a statement).
NO_STATEMENT_PATTERN <- regex(
  str_c(
    "^\\W*no\\W*$",                                     # "No"
    "^\\W*none\\b",                                     # "None", "None. But as he lay..."
    "(?:\\bno|declined|refused)\\b[^.]{0,40}\\bstatement", # "... no (last) statement ..." (same sentence)
    "did not (?:wish|want|make|give)",
    "^\\W*spoken:\\s*no\\W*$",                        # only if no written statement follows
    sep = "|"
  ),
  ignore_case = TRUE
)

# Short texts written by TDCJ staff about the statement rather than the
# inmate's own words, e.g. "Thanked his family.", "(Mumbled something ...)",
# "He spoke in Irish, ...". They count as statements (he spoke), but are
# flagged so text analysis can leave them out.
STAFF_NOTE_PATTERN <- regex(
  "^\\([^)]*\\)?[\\s.]*$|^(?:he|she)\\b|^thanked|^profanity|\\bpoem\\)",  # whole text in (...), or a description
  ignore_case = TRUE
)

# Language detection ----------------------------------------------------------
# The emotion model only reads English, so each statement is labeled by the
# share of common English vs Spanish words it contains (Spanish is the other
# language that appears in the data). Words that are common in both languages
# ("a", "no", "me", "he", "son") are left out of both lists.
EN_WORDS <- c(
  "the", "and", "to", "of", "i", "you", "my", "is", "it", "that", "in",
  "for", "this", "love", "all", "be", "have", "with", "your", "we", "am",
  "will", "want", "thank", "know", "what", "are", "not", "just", "sorry",
  "family", "god", "y'all", "ya'll", "yall", "would", "like", "say"
)
ES_WORDS <- c(
  "el", "la", "los", "las", "de", "del", "que", "y", "en", "mi", "mis",
  "te", "lo", "se", "su", "yo", "es", "por", "para", "con", "una", "un",
  "pero", "como", "muy", "esta", "estoy", "quiero", "amo", "dios",
  "gracias", "todos", "familia", "madre", "hermanos", "perdón", "perdon",
  "señor", "senor", "nada", "siempre", "usted", "ustedes"
)

# Returns "English", "Spanish", "Mixed", "Other" or "Undetermined":
#   Undetermined  fewer than 3 words from either list (very short texts)
#   Other         15+ words but under 15% from either list (another language)
#   Spanish       80%+ of matched words are Spanish
#   Mixed         20-80% Spanish (e.g. a statement in both languages)
#   English       otherwise
classify_language <- function(text) {
  if (is.na(text)) return(NA_character_)
  words <- text %>%
    str_to_lower() %>%
    str_replace_all("[\u2018\u2019]", "'") %>%   # curly apostrophes, y’all
    str_extract_all("[\\p{L}']+") %>%
    pluck(1)
  n_en <- sum(words %in% EN_WORDS)
  n_es <- sum(words %in% ES_WORDS)
  matched <- n_en + n_es
  
  if (matched < 3) {
    if (length(words) >= 15) "Other" else "Undetermined"
  } else if (length(words) >= 15 && matched / length(words) < 0.15) {
    "Other"
  } else if (n_es / matched >= 0.8) {
    "Spanish"
  } else if (n_es / matched >= 0.2) {
    "Mixed"
  } else {
    "English"
  }
}

# Stop (hard = TRUE) or warn (hard = FALSE) when a validation check fails.
check <- function(ok, message, hard = TRUE) {
  if (!anyNA(ok) && all(ok)) {
    cat("  [ok]  ", message, "\n")
  } else if (hard) {
    stop("Check failed: ", message, call. = FALSE)
  } else {
    warning("Check failed: ", message, call. = FALSE)
    cat("  [!!]  ", message, "\n")
  }
}


# ------------------------------------------------------------------------------
# 2. SCRAPE THE MAIN TABLE
# ------------------------------------------------------------------------------

# The main table is cached too, so every run (and every grader) uses the
# same snapshot of the list, even after new executions are added online.
MAIN_PAGE_CACHE <- file.path(RAW_DIR, "executed_inmates.html")
if (!file.exists(MAIN_PAGE_CACHE) || REFRESH_CACHE) {
  download.file(SOURCE_URL, MAIN_PAGE_CACHE, quiet = TRUE, mode = "wb")
}
main_page <- read_html(MAIN_PAGE_CACHE)
tables    <- html_elements(main_page, "table")

# Identify the table by its content rather than its position, so a change in
# the page layout makes the script stop instead of scraping the wrong table.
table_text  <- map_chr(tables, html_text2)
table_index <- which(
  str_detect(table_text, fixed("Execution")) &
    str_detect(table_text, fixed("Last Name")) &
    str_detect(table_text, fixed("TDCJ"))
)
if (length(table_index) != 1) {
  stop("Expected exactly one executed-inmates table, found ",
       length(table_index), ".")
}
inmate_table <- tables[[table_index]]

# convert = FALSE keeps every column as text (TDCJ numbers keep any leading
# zeros); types are set deliberately in section 6.
inmates_raw <- html_table(inmate_table, convert = FALSE) %>%
  clean_names()


# ------------------------------------------------------------------------------
# 3. EXTRACT PER-INMATE URLS
# ------------------------------------------------------------------------------
# html_table() keeps only the link text ("Inmate Information", "Last
# Statement"), not the addresses, so the links are read from the HTML rows.

data_rows <- html_elements(inmate_table, "tr") %>%
  keep(~ length(html_elements(.x, "td")) > 0)   # drop header rows (<th> only)

# Rows must line up one-to-one with the data frame before we attach URLs.
stopifnot(length(data_rows) == nrow(inmates_raw))

inmates_raw <- inmates_raw %>%
  select(-starts_with("link")) %>%               # link text only; replaced by URLs
  mutate(
    inmate_info_url    = map_chr(data_rows, extract_link,
                                 text_pattern = "inmate info"),
    last_statement_url = map_chr(data_rows, extract_link,
                                 text_pattern = "last statem",
                                 href_pattern = "last(?:_statement)?\\.html$")
  )

cat("\nURL EXTRACTION\n",
    " Inmates:                       ", nrow(inmates_raw), "\n",
    " Missing inmate-information URL:", sum(is.na(inmates_raw$inmate_info_url)), "\n",
    " Missing last-statement URL:    ", sum(is.na(inmates_raw$last_statement_url)), "\n")

if (all(is.na(inmates_raw$last_statement_url))) {
  stop("No 'Last Statement' links matched. Check the link text on the page.")
}

write_csv(inmates_raw, file.path(RAW_DIR, "executed_inmates_table_raw.csv"))


# ------------------------------------------------------------------------------
# 4. DOWNLOAD STATEMENT PAGES (CACHED)
# ------------------------------------------------------------------------------
# Unique URLs only: if several rows link to the same page, it is fetched once.

statement_urls <- unique(na.omit(inmates_raw$last_statement_url))

download_log <- tibble(
  last_statement_url = statement_urls,
  download_error     = map_chr(statement_urls, download_page,
                               .progress = "Downloading statement pages")
)

cat("\nDOWNLOADS\n",
    " Unique statement pages:", nrow(download_log), "\n",
    " Failed downloads:      ", sum(!is.na(download_log$download_error)), "\n")


# ------------------------------------------------------------------------------
# 5. EXTRACT AND CLASSIFY STATEMENTS
# ------------------------------------------------------------------------------

statements_raw <- download_log %>%
  mutate(
    cache_path = cache_file(last_statement_url),
    extracted  = map(cache_path, extract_statement)
  ) %>%
  unnest(extracted) %>%
  select(last_statement_url, statement_raw, extract_note, download_error)

write_csv(statements_raw, file.path(RAW_DIR, "last_statements_raw.csv"))

inmates_raw <- inmates_raw %>%
  left_join(statements_raw, by = "last_statement_url",
            relationship = "many-to-one") %>%
  mutate(
    extract_note = if_else(is.na(last_statement_url),
                           "no link in table", extract_note),
    statement_status = case_when(
      is.na(statement_raw) ~ "Not retrieved",
      str_length(statement_raw) <= NO_STATEMENT_MAX_CHARS &
        str_detect(statement_raw, NO_STATEMENT_PATTERN) ~ "No statement",
      TRUE ~ "Statement"
    )
  )


# ------------------------------------------------------------------------------
# 6. CLEAN AND TYPE VARIABLES
# ------------------------------------------------------------------------------

inmates_clean <- inmates_raw %>%
  mutate(
    execution_number = parse_integer(execution),
    age              = parse_integer(age),
    execution_date   = mdy(date),
    across(c(first_name, last_name, tdcj_number, race, county), str_squish),
    full_name        = str_c(first_name, last_name, sep = " "),
    
    # Two versions of the text: paragraphs kept, and a single line for
    # text analysis.
    last_statement_raw = statement_raw,
    last_statement     = str_squish(statement_raw),
    
    # 1 = gave a statement, 0 = did not, NA = could not be retrieved.
    statement_available = case_when(
      statement_status == "Statement"    ~ 1L,
      statement_status == "No statement" ~ 0L,
      TRUE                               ~ NA_integer_
    ),
    
    # TRUE = text is a staff description, not the inmate's own words.
    staff_note = statement_status == "Statement" &
      str_length(last_statement) <= NO_STATEMENT_MAX_CHARS &
      str_detect(last_statement, STAFF_NOTE_PATTERN),
    
    # Language of the statement (NA when there is no statement).
    language = if_else(statement_status == "Statement",
                       map_chr(last_statement, classify_language),
                       NA_character_)
  ) %>%
  select(
    execution_number, tdcj_number,
    first_name, last_name, full_name,
    age, execution_date, race, county,
    statement_status, statement_available, staff_note, language,
    last_statement, last_statement_raw,
    extract_note, download_error,
    inmate_info_url, last_statement_url
  ) %>%
  arrange(execution_number)


# ------------------------------------------------------------------------------
# 7. VALIDATE
# ------------------------------------------------------------------------------
# Hard checks stop the script; soft checks warn and let you inspect.

n <- nrow(inmates_clean)
cat("\nVALIDATION (", n, " rows, ", ncol(inmates_clean), " columns)\n", sep = "")

check(!is.na(inmates_clean$execution_number),       "every execution number parses")
check(!duplicated(inmates_clean$execution_number),  "execution numbers are unique")
check(!duplicated(inmates_clean$tdcj_number),       "TDCJ numbers are unique")
check(setequal(inmates_clean$execution_number, seq_len(n)),
      "execution numbers run 1 to n with no gaps", hard = FALSE)
check(!is.na(inmates_clean$execution_date),         "every execution date parses", hard = FALSE)
check(!is.na(inmates_clean$age),                    "every age parses",            hard = FALSE)
check(between(inmates_clean$age, 17, 90) | is.na(inmates_clean$age),
      "ages are between 17 and 90", hard = FALSE)
check(inmates_clean$statement_status != "Not retrieved",
      "every statement was retrieved", hard = FALSE)

# If many statements end with identical text, the extraction is probably
# picking up page footer text after the statement.
repeated_endings <- inmates_clean %>%
  filter(statement_status == "Statement") %>%
  count(ending = str_sub(last_statement, -60)) %>%
  filter(n > 3)
check(nrow(repeated_endings) == 0,
      "no repeated statement endings (footer text not captured)", hard = FALSE)

# Summaries --------------------------------------------------------------------
cat("\nStatement status:\n")
print(count(inmates_clean, statement_status))

cat("\nStaff notes (flagged, not the inmate's own words):",
    sum(inmates_clean$staff_note, na.rm = TRUE), "\n")
print(filter(inmates_clean, staff_note) %>% select(execution_number, last_statement))

cat("\nLanguage of statements:\n")
print(count(filter(inmates_clean, statement_status == "Statement"), language))

# Read these: everything not plainly English, to confirm the labels.
cat("\nStatements not labeled English or Undetermined:\n")
inmates_clean %>%
  filter(language %in% c("Spanish", "Mixed", "Other")) %>%
  transmute(execution_number, language,
            last_statement = str_trunc(last_statement, 120)) %>%
  print(n = Inf, width = Inf)

cat("\nShare giving a statement (of those retrieved):",
    round(mean(inmates_clean$statement_available, na.rm = TRUE), 3), "\n")

cat("\nExecution dates:",
    format(range(inmates_clean$execution_date, na.rm = TRUE)), "\n")

# Statement length and paragraphs: multi-paragraph share should be well
# above 0 (the original script kept only the first paragraph).
cat("\nStatement length:\n")
inmates_clean %>%
  filter(statement_status == "Statement") %>%
  summarise(n = n(),
            median_chars = median(str_length(last_statement)),
            max_chars    = max(str_length(last_statement)),
            share_multi_paragraph =
              mean(str_count(last_statement_raw, "\n\n") > 0)) %>%
  print()

cat("\nAge:\n")
print(summary(inmates_clean$age))

cat("\nRace:\n")
print(count(inmates_clean, race, sort = TRUE))

# Manual review ----------------------------------------------------------------
# Every short text and how it was classified: read this list once to confirm
# the "no statement" rule, and extend NO_STATEMENT_PATTERN if needed.
cat("\nShort texts and their classification:\n")
inmates_clean %>%
  filter(str_length(last_statement) <= NO_STATEMENT_MAX_CHARS) %>%
  count(statement_status, last_statement, sort = TRUE) %>%
  print(n = Inf)

if (any(inmates_clean$statement_status == "Not retrieved")) {
  cat("\nRows not retrieved:\n")
  inmates_clean %>%
    filter(statement_status == "Not retrieved") %>%
    select(execution_number, full_name, extract_note, download_error,
           last_statement_url) %>%
    print(n = Inf)
}

# Three random statements to compare against the website by eye.
set.seed(323)
cat("\nSpot check:\n")
inmates_clean %>%
  filter(statement_status == "Statement") %>%
  slice_sample(n = 3) %>%
  select(execution_number, full_name, last_statement_url, last_statement) %>%
  pwalk(function(execution_number, full_name, last_statement_url, last_statement) {
    cat("\n#", execution_number, full_name, "\n", last_statement_url, "\n",
        str_trunc(last_statement, 300), "\n")
  })


# ------------------------------------------------------------------------------
# 8. SAVE
# ------------------------------------------------------------------------------

write_csv(inmates_clean, file.path(PROCESSED_DIR, "executed_inmates_clean.csv"))
saveRDS(inmates_clean,   file.path(PROCESSED_DIR, "executed_inmates_clean.rds"))

message("\nDone: ", n, " inmates saved to ", PROCESSED_DIR)