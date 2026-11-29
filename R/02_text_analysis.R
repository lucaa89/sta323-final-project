
# ==============================================================================
# STA323 FINAL PROJECT
# 02 - TEXT ANALYSIS: EMOTION CLASSIFICATION OF LAST STATEMENTS
# ------------------------------------------------------------------------------
# Authors : Luca, Yuhan
# Updated : 2026-11-29 (excludes non-English statements)
#
# What this script does
#   Scores every last statement on the 28 GoEmotions categories (27 emotions
#   plus "neutral") with a pretrained RoBERTa classifier, turns the scores into
#   yes/no indicators at several thresholds, and saves one row per inmate.
#
# Model
#   SamLowe/roberta-base-go_emotions (Hugging Face), fine-tuned on GoEmotions
#   (Reddit comments). It is multi-label: each of the 28 scores is an
#   independent probability between 0 and 1, so scores do not sum to 1 and a
#   statement can express several emotions at once.
#   The model reads at most 512 tokens; longer statements are scored on
#   their first 512 tokens only. The script counts how many are affected.
#
# How to run
#   Requires Python with `torch` and `transformers`, reachable via reticulate
#   (set the environment in section 0 if it is not the default). The first run
#   downloads the model (~500 MB) and classifies all statements (a few minutes
#   on a laptop CPU). Raw scores are cached, so later runs skip the model.
#   Set RERUN_MODEL <- TRUE to classify again.
#
# Input
#   data/processed/executed_inmates_clean.rds    from 01_data_cleaning.R
#
# Outputs
#   data/processed/emotion_scores_raw.rds        cached model output (long)
#   data/processed/emotion_results.rds / .csv    one row per statement:
#       score_<emotion>         probability, 0-1
#       flag_<emotion>_t30/40/50  1 if score >= 0.30 / 0.40 / 0.50
#       top_emotion, top_score  highest-scoring emotion other than neutral
#       n_tokens, truncated     statement length in tokens, TRUE if > 512
#   data/processed/emotion_summary.csv           one row per emotion
#
# Sections
#   0. Setup
#   1. Select statements
#   2. Classify statements (cached)
#   3. Reshape scores and validate
#   4. Indicators and top emotion
#   5. Summaries
#   6. Inspect top-scoring statements
#   7. Save
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. SETUP
# ------------------------------------------------------------------------------

library(tidyverse)
library(here)
library(reticulate)

# Settings ---------------------------------------------------------------------
MODEL_NAME  <- "SamLowe/roberta-base-go_emotions"
MAX_TOKENS  <- 512L               # RoBERTa's input limit
BATCH_SIZE  <- 16L
THRESHOLDS  <- c(0.30, 0.40, 0.50)

# The model only reads English. Statements labeled Spanish or Other by
# 01_data_cleaning.R are excluded; Mixed (English with some Spanish) and
# Undetermined (very short texts) are kept. 
ANALYSIS_LANGUAGES <- c("English", "Mixed", "Undetermined")
N_EMOTIONS  <- 28L                # 27 emotions + neutral
RERUN_MODEL <- FALSE              # TRUE = ignore the cache and classify again

PROCESSED_DIR <- here("data", "processed")
SCORES_CACHE  <- file.path(PROCESSED_DIR, "emotion_scores_raw.rds")


# ------------------------------------------------------------------------------
# 1. SELECT STATEMENTS
# ------------------------------------------------------------------------------
# Keep inmates who made a statement, excluding
#   - the 5 staff notes (TDCJ descriptions such as "Thanked his family.",
#     not the inmate's own words), and
#   - statements not in English.
# See 01_data_cleaning.R for how these are classified.

inmates_clean <- readRDS(file.path(PROCESSED_DIR, "executed_inmates_clean.rds"))

statements <- inmates_clean %>%
  filter(statement_status == "Statement", !staff_note,
         language %in% ANALYSIS_LANGUAGES) %>%
  select(execution_number, full_name, age, execution_date, race, county,
         language, last_statement)

# Report what was excluded and why.
inmates_clean %>%
  filter(statement_status == "Statement") %>%
  mutate(reason = case_when(
    staff_note                          ~ "Excluded: staff note",
    !language %in% ANALYSIS_LANGUAGES   ~ str_c("Excluded: ", language),
    TRUE                                ~ "Included"
  )) %>%
  count(reason) %>%
  print()

expected_n <- sum(inmates_clean$statement_status == "Statement" &
                    !inmates_clean$staff_note &
                    inmates_clean$language %in% ANALYSIS_LANGUAGES)

stopifnot(
  nrow(statements) > 0,                        
  nrow(statements) == expected_n,
  !anyNA(statements$last_statement),
  all(str_trim(statements$last_statement) != "")
)

message("Statements selected: ", nrow(statements))


# ------------------------------------------------------------------------------
# 2. CLASSIFY STATEMENTS (CACHED)
# ------------------------------------------------------------------------------
# Output is stored in long form: one row per statement x emotion.

predictions_to_long <- function(predictions, ids) {
  map2_dfr(predictions, ids, function(pred, id) {
    tibble(
      execution_number = id,
      emotion          = map_chr(pred, "label"),
      score            = map_dbl(pred, "score")
    )
  })
}

# The cache is reused if it covers every selected statement (it may hold
# more, e.g. statements since excluded; those are dropped). Otherwise the
# model runs again.
cache_ok <- file.exists(SCORES_CACHE) && !RERUN_MODEL &&
  all(statements$execution_number %in% readRDS(SCORES_CACHE)$execution_number)

if (cache_ok) {
  
  scores_long <- readRDS(SCORES_CACHE) %>%
    filter(execution_number %in% statements$execution_number)
  message("Loaded cached scores from ", SCORES_CACHE)
  
} else {
  
  transformers <- import("transformers")
  
  # top_k = NULL (Python None) returns all 28 scores, not just the top one.
  classifier <- transformers$pipeline(
    task  = "text-classification",
    model = MODEL_NAME,
    top_k = NULL
  )
  
  # as.list() makes reticulate pass a Python list even for a single text
  # (a length-1 character vector would otherwise become a plain string and
  # change the shape of the output).
  classify <- function(texts) {
    classifier(as.list(texts),
               truncation = TRUE,
               max_length = MAX_TOKENS,
               batch_size = BATCH_SIZE)
  }
  
  # Quick test on 5 statements before the full run ---------------------------
  test <- predictions_to_long(classify(statements$last_statement[1:5]),
                              statements$execution_number[1:5])
  stopifnot(nrow(test) == 5 * N_EMOTIONS)
  print(test %>% group_by(execution_number) %>% slice_max(score, n = 3))
  
  # Full run -----------------------------------------------------------------
  predictions <- classify(statements$last_statement)
  stopifnot(length(predictions) == nrow(statements))
  
  # Token counts, to know how many statements were truncated.
  n_tokens <- map_int(statements$last_statement,
                      ~ length(classifier$tokenizer$encode(.x)))
  
  scores_long <- predictions_to_long(predictions, statements$execution_number) %>%
    left_join(tibble(execution_number = statements$execution_number,
                     n_tokens = n_tokens),
              by = "execution_number")
  
  saveRDS(scores_long, SCORES_CACHE)
  message("Classified ", nrow(statements), " statements; cached to ", SCORES_CACHE)
}


# ------------------------------------------------------------------------------
# 3. RESHAPE SCORES AND VALIDATE
# ------------------------------------------------------------------------------

stopifnot(
  setequal(unique(scores_long$execution_number), statements$execution_number),
  all(count(scores_long, execution_number)$n == N_EMOTIONS),
  n_distinct(scores_long$emotion) == N_EMOTIONS,
  !anyNA(scores_long$score),
  all(between(scores_long$score, 0, 1))
)

emotions <- sort(unique(scores_long$emotion))

# One row per statement, one score_<emotion> column per emotion
# (alphabetical order).
scores_wide <- scores_long %>%
  mutate(emotion = factor(emotion, levels = emotions)) %>%
  arrange(execution_number, emotion) %>%
  pivot_wider(id_cols = c(execution_number, n_tokens),
              names_from = emotion, values_from = score,
              names_prefix = "score_")

emotion_cols <- str_c("score_", emotions)

emotion_results <- statements %>%
  left_join(scores_wide, by = "execution_number",
            relationship = "one-to-one") %>%
  mutate(truncated = n_tokens > MAX_TOKENS)

stopifnot(nrow(emotion_results) == nrow(statements),
          !anyNA(emotion_results[emotion_cols]))

message("Statements longer than ", MAX_TOKENS, " tokens (scored on the first ",
        MAX_TOKENS, " only): ", sum(emotion_results$truncated))


# ------------------------------------------------------------------------------
# 4. INDICATORS AND TOP EMOTION
# ------------------------------------------------------------------------------

# Binary indicators: flag_<emotion>_t30 = 1 if score >= 0.30, etc.
# Named flag_* (not score_*) so starts_with("score_") still selects only scores.
for (threshold in THRESHOLDS) {
  suffix <- sprintf("t%02d", round(threshold * 100))
  emotion_results <- emotion_results %>%
    mutate(across(all_of(emotion_cols),
                  ~ as.integer(.x >= threshold),
                  .names = "{str_replace(.col, '^score_', 'flag_')}_{suffix}"))
}

# Highest-scoring emotion, ignoring "neutral" (often the top label for short
# or matter-of-fact statements, which would hide the strongest emotion).
top_emotion <- scores_long %>%
  filter(emotion != "neutral") %>%
  group_by(execution_number) %>%
  slice_max(score, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(execution_number, top_emotion = emotion, top_score = score)

emotion_results <- emotion_results %>%
  left_join(top_emotion, by = "execution_number", relationship = "one-to-one")


# ------------------------------------------------------------------------------
# 5. SUMMARIES
# ------------------------------------------------------------------------------

# One row per emotion: distribution of scores and share of statements
# at or above each threshold.
emotion_summary <- scores_long %>%
  group_by(emotion) %>%
  summarise(
    mean   = mean(score),
    median = median(score),
    sd     = sd(score),
    q75    = quantile(score, 0.75),
    q90    = quantile(score, 0.90),
    max    = max(score),
    pct_t30 = 100 * mean(score >= 0.30),
    pct_t40 = 100 * mean(score >= 0.40),
    pct_t50 = 100 * mean(score >= 0.50),
    .groups = "drop"
  ) %>%
  arrange(desc(mean))

print(emotion_summary, n = Inf)

# How often each emotion is the dominant (non-neutral) one.
cat("\nTop emotion per statement:\n")
emotion_results %>%
  count(top_emotion, sort = TRUE) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  print(n = Inf)

# How many emotions each statement expresses at each threshold.
cat("\nNumber of emotions flagged per statement (excluding neutral):\n")
map_dfr(sprintf("t%02d", round(THRESHOLDS * 100)), function(suffix) {
  flags <- emotion_results %>%
    select(matches(str_c("^flag_.*_", suffix, "$")),
           -starts_with("flag_neutral"))
  tibble(threshold = suffix,
         none      = mean(rowSums(flags) == 0),
         one       = mean(rowSums(flags) == 1),
         two_plus  = mean(rowSums(flags) >= 2))
}) %>%
  mutate(across(-threshold, ~ round(100 * .x, 1))) %>%
  print()


# ------------------------------------------------------------------------------
# 6. INSPECT TOP-SCORING STATEMENTS
# ------------------------------------------------------------------------------
top_statements <- function(emotion, n = 5) {
  score_col <- str_c("score_", emotion)
  stopifnot(score_col %in% names(emotion_results))
  emotion_results %>%
    slice_max(.data[[score_col]], n = n, with_ties = FALSE) %>%
    transmute(full_name, execution_date,
              score = round(.data[[score_col]], 3),
              last_statement = str_trunc(last_statement, 200))
}

walk(c("love", "gratitude", "remorse", "fear"), function(emotion) {
  cat("\n=== Top statements:", emotion, "===\n")
  print(top_statements(emotion), width = Inf)
})


# ------------------------------------------------------------------------------
# 7. SAVE
# ------------------------------------------------------------------------------

saveRDS(emotion_results, file.path(PROCESSED_DIR, "emotion_results.rds"))
write_csv(emotion_results, file.path(PROCESSED_DIR, "emotion_results.csv"))
write_csv(emotion_summary, file.path(PROCESSED_DIR, "emotion_summary.csv"))

message("\nDone: ", nrow(emotion_results), " statements x ",
        ncol(emotion_results), " columns saved to ", PROCESSED_DIR)