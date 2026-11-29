# ==============================================================================
# STA323 FINAL PROJECT
# 03 - STATISTICAL ANALYSIS
# ------------------------------------------------------------------------------
# Authors : Luca, Yuhan
# Updated : 2026-11-29
#
# What this script does
#   Stage 1  Logit: who makes a last statement? (all executed inmates)
#            Outcome: statement_available. Reported as odds ratios (OR).
#   Stage 2  Fractional logit (primary analysis): how covariates relate to the
#            continuous emotion scores of six emotions. Reported as ORs with
#            robust standard errors; p-values also adjusted for multiple
#            comparisons (Benjamini-Hochberg).
#   Stage 3  Multinomial logit: which emotion dominates a statement?
#            Outcome: top emotion, grouped into love / gratitude / caring /
#            remorse / other (reference: love). Reported as relative risk
#            ratios (RRR).
#   Stage 4  Logit on binary emotion indicators (secondary analysis and
#            robustness): the six emotions at thresholds 0.5, 0.4 and 0.3.
#   Stage 5  Linguistic heterogeneity: distinctive words and two-word phrases
#            for each dominant-emotion group, by weighted log-odds
#            (Monroe, Colaresi & Quinn, 2008).
#
#   Covariates in stages 1-4: age at execution (per 10 years), race
#   (reference: White) and execution year (per 10 years, centered at 2000).
#
# Inputs
#   data/processed/executed_inmates_clean.rds   from 01_data_cleaning.R
#   data/processed/emotion_results.rds          from 02_text_analysis.R
#
# Outputs (output/tables/)
#   stage1_statement_or.csv
#   stage2_fractional_or.csv
#   stage3_top_emotion_rrr.csv
#   stage3_overall_tests.csv
#   stage4_binary_or.csv
#   stage5_top_words.csv, stage5_top_bigrams.csv
#   stage5_log_odds.rds           full word and bigram results, for plotting
#
# Modeling choices
#   - Race "Other" (n = 4) is excluded from stages 1-4: all 4 made a
#     statement, so its odds ratio is not estimable in stage 1, and 4 cases
#     are too few for the other models. Stage 5 uses all statements.
#   - Stage 2 uses heteroskedasticity-robust (sandwich) standard errors, as
#     recommended for fractional logit (Papke & Wooldridge, 1996).
#   - Stage 4 skips any model with fewer than MIN_EVENTS statements in either
#     outcome category (too few to estimate reliably) and says so in the table.
#   - Confidence intervals are Wald 95% intervals; numbers are reported to
#     3 significant digits.
#
# Sections
#   0. Setup
#   1. Helper functions
#   2. Prepare data
#   3. Stage 1: making a statement
#   4. Stage 2: emotion scores (fractional logit)
#   5. Stage 3: dominant emotion (multinomial logit)
#   6. Stage 4: binary emotion indicators
#   7. Stage 5: distinctive words and phrases
#   8. Save
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. SETUP
# ------------------------------------------------------------------------------

library(tidyverse)
library(here)
library(nnet)       # multinom()
library(sandwich)   # vcovHC(): robust standard errors
library(lmtest)     # coeftest()
library(tidytext)   # unnest_tokens(), stop_words
library(tidylo)     # bind_log_odds()

# Settings ---------------------------------------------------------------------
SCORE_EMOTIONS <- c("love", "gratitude", "caring", "remorse", "sadness", "fear")
THRESHOLDS     <- c("t50", "t40", "t30")   # flag_<emotion>_<t> from 02 script
MIN_CATEGORY_N <- 30   # stage 3: top emotions with fewer statements -> "other"
MIN_EVENTS     <- 10   # stage 4: minimum statements in each outcome category
MIN_WORD_STATEMENTS   <- 5   # stage 5: keep words used in >= 5 statements
MIN_BIGRAM_STATEMENTS <- 3   # stage 5: keep bigrams used in >= 3 statements
TOP_N          <- 10   # stage 5: distinctive words reported per group
SIG_DIGITS     <- 3

# Each emotion's own label words, removed in stage 5 so that, e.g., "love"
# does not come out as distinctive of the love group simply because the model
# labeled those statements "love" partly for containing it. They are removed
# from ALL statements: removing them only within their own group would make
# them look distinctive of the other groups instead.
LABEL_WORDS <- list(
  love      = c("love", "loved", "loves", "loving", "lovin"),
  gratitude = c("thank", "thanks", "thanked", "thankful", "grateful",
                "gratitude", "appreciate", "appreciated"),
  caring    = c("care", "cares", "cared", "caring"),
  remorse   = c("sorry", "regret", "regrets", "remorse", "apologize",
                "apologise", "apology", "apologies")
)
label_words <- unlist(LABEL_WORDS, use.names = FALSE)

# Also drop two-word phrases that contain a label word ("i love", "thank you",
# "i'm sorry"), for the same reason. Set to FALSE to keep them.
DROP_LABEL_BIGRAMS <- TRUE

PROCESSED_DIR <- here("data", "processed")
TABLE_DIR     <- here("output", "tables")
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------------------------
# 1. HELPER FUNCTIONS
# ------------------------------------------------------------------------------

# Format to SIG_DIGITS significant digits as text, keeping trailing zeros
# (1.20, not 1.2).
fmt <- function(x) {
  formatC(signif(x, SIG_DIGITS), digits = SIG_DIGITS, format = "fg",
          flag = "#") %>%
    str_remove("\\.$")
}
fmt_p <- function(p) if_else(p < 0.001, "<0.001", fmt(p))

term_labels <- c(
  "(Intercept)"  = "Intercept",
  "age10"        = "Age (per 10 years)",
  "raceBlack"    = "Race: Black (vs White)",
  "raceHispanic" = "Race: Hispanic (vs White)",
  "year10"       = "Execution year (per 10 years)"
)

COVARIATES <- c("age10", "race", "year10")

# Coefficients on the log scale -> ratio (OR or RRR) with Wald 95% CI.
summarise_coefs <- function(term, estimate, se, p) {
  tibble(
    term, estimate, se, p,
    ratio   = exp(estimate),
    ci_low  = exp(estimate - qnorm(0.975) * se),
    ci_high = exp(estimate + qnorm(0.975) * se)
  )
}

# The same from lmtest::coeftest() output (estimate, SE, statistic, p).
from_coeftest <- function(ct) {
  summarise_coefs(rownames(ct), unname(ct[, 1]), unname(ct[, 2]),
                  unname(ct[, 4]))
}

# Turn a coefficient table into a formatted table for the report. Any
# identifier columns (emotion, outcome, threshold, ...) are kept in front.
format_ratios <- function(df, ratio_name) {
  out <- df %>%
    mutate(
      Term     = unname(term_labels[term]),
      !!ratio_name := fmt(ratio),
      `95% CI` = str_c(fmt(ci_low), "\u2013", fmt(ci_high)),
      p_fmt    = fmt_p(p)
    )
  if ("p_bh" %in% names(df)) out <- mutate(out, `p (BH)` = fmt_p(p_bh))
  
  out %>%
    select(-any_of(c("term", "estimate", "se", "p", "ratio", "ci_low",
                     "ci_high", "p_bh", "note"))) %>%
    rename(p = p_fmt) %>%
    relocate(Term, all_of(ratio_name), `95% CI`, p, any_of("p (BH)"),
             .after = last_col())
}

covariate_formula <- function(response) reformulate(COVARIATES, response)


# ------------------------------------------------------------------------------
# 2. PREPARE DATA
# ------------------------------------------------------------------------------

inmates_clean   <- readRDS(file.path(PROCESSED_DIR, "executed_inmates_clean.rds"))
emotion_results <- readRDS(file.path(PROCESSED_DIR, "emotion_results.rds"))

# Age and year are rescaled to per 10 years; year is centered at 2000, so the
# intercept refers to an execution in 2000.
add_covariates <- function(df) {
  df %>%
    mutate(
      year   = as.integer(format(execution_date, "%Y")),
      year10 = (year - 2000) / 10,
      age10  = age / 10,
      race   = factor(race, levels = c("White", "Black", "Hispanic", "Other"))
    )
}
drop_other_race <- function(df) {
  df %>% filter(race != "Other") %>% mutate(race = droplevels(race))
}

# Dominant-emotion groups (stages 3 and 5): emotions that are the top emotion
# of fewer than MIN_CATEGORY_N statements are grouped as "other".
emotion_results <- emotion_results %>%
  add_covariates() %>%
  mutate(
    top_group = fct_lump_min(top_emotion, min = MIN_CATEGORY_N,
                             other_level = "other"),
    top_group = fct_relevel(top_group, "love")
  )

stage1_data <- inmates_clean %>%
  filter(!is.na(statement_available)) %>%
  add_covariates() %>%
  drop_other_race()

statement_data <- emotion_results %>% drop_other_race()

cat("\nSAMPLES\n",
    " Stage 1 (all inmates):          ", nrow(stage1_data), "\n",
    " Stages 2-4 (statements):        ", nrow(statement_data), "\n",
    " Stage 5 (statements, all races):", nrow(emotion_results), "\n",
    " Excluded, race Other:           ", sum(inmates_clean$race == "Other"), "\n")

cat("\nDominant-emotion groups:\n")
print(count(emotion_results, top_group))

stopifnot(
  !anyNA(stage1_data[c("statement_available", COVARIATES)]),
  !anyNA(statement_data[c("top_group", COVARIATES)]),
  all(str_c("score_", SCORE_EMOTIONS) %in% names(statement_data)),
  all(count(emotion_results, top_group)$n >= MIN_CATEGORY_N)
)


# ------------------------------------------------------------------------------
# 3. STAGE 1: MAKING A STATEMENT (LOGIT)
# ------------------------------------------------------------------------------
# log[ P(statement) / P(no statement) ]
#   = b0 + b1 age10 + b2 Black + b3 Hispanic + b4 year10

stage1_model <- glm(covariate_formula("statement_available"),
                    data = stage1_data, family = binomial)

stage1 <- from_coeftest(coeftest(stage1_model)) %>%
  filter(term != "(Intercept)")

cat("\nSTAGE 1: odds of making a last statement (n =", nobs(stage1_model), ")\n")
stage1_out <- format_ratios(stage1, "OR")
print(stage1_out)

# Is a straight-line year effect enough? Compare with a flexible spline.
stage1_spline <- glm(statement_available ~ age10 + race + splines::ns(year, df = 3),
                     data = stage1_data, family = binomial)
cat("Non-linear year effect (LR test, spline vs linear): p =",
    fmt_p(anova(stage1_model, stage1_spline, test = "LRT")$`Pr(>Chi)`[2]), "\n")


# ------------------------------------------------------------------------------
# 4. STAGE 2: EMOTION SCORES (FRACTIONAL LOGIT)
# ------------------------------------------------------------------------------
# For each emotion k, with s_k the score (0-1):
# logit E[s_k] = b0k + b1k age10 + b2k Black + b3k Hispanic + b4k year10
# exp(b) is the multiplicative change in the odds of the expected score.

stage2 <- map_dfr(SCORE_EMOTIONS, function(emo) {
  model <- glm(covariate_formula(str_c("score_", emo)),
               data = statement_data, family = quasibinomial(link = "logit"))
  ct <- coeftest(model, vcov. = vcovHC(model, type = "HC0"))
  from_coeftest(ct) %>% mutate(emotion = emo, .before = 1)
}) %>%
  filter(term != "(Intercept)") %>%
  # Benjamini-Hochberg across all emotion x covariate tests in this stage.
  mutate(p_bh = p.adjust(p, method = "BH"))

cat("\nSTAGE 2: fractional logit on emotion scores (n =", nrow(statement_data), ")\n")
stage2_out <- format_ratios(stage2, "OR") %>% rename(Emotion = emotion)
print(stage2_out, n = Inf)


# ------------------------------------------------------------------------------
# 5. STAGE 3: DOMINANT EMOTION (MULTINOMIAL LOGIT)
# ------------------------------------------------------------------------------
# For each group j other than love:
# log[ P(top = j) / P(top = love) ]
#   = b0j + b1j age10 + b2j Black + b3j Hispanic + b4j year10

stage3_model <- multinom(covariate_formula("top_group"),
                         data = statement_data, trace = FALSE)

coefs <- summary(stage3_model)$coefficients
ses   <- summary(stage3_model)$standard.errors

stage3 <- map_dfr(rownames(coefs), function(category) {
  est <- unname(coefs[category, ])
  se  <- unname(ses[category, ])
  summarise_coefs(colnames(coefs), est, se, 2 * pnorm(-abs(est / se))) %>%
    mutate(outcome = str_c(category, " (vs love)"), .before = 1)
}) %>%
  filter(term != "(Intercept)")

cat("\nSTAGE 3: dominant emotion vs love (n =", nrow(statement_data), ")\n")
stage3_out <- format_ratios(stage3, "RRR") %>% rename(Outcome = outcome)
print(stage3_out, n = Inf)

# Overall effect of each covariate across all categories (LR tests).
stage3_overall <- map_dfr(COVARIATES, function(v) {
  reduced <- multinom(reformulate(setdiff(COVARIATES, v), "top_group"),
                      data = statement_data, trace = FALSE)
  lr <- anova(reduced, stage3_model)
  tibble(Covariate = v, df = lr$`   Df`[2], p = fmt_p(lr$`Pr(Chi)`[2]))
})
cat("\nStage 3, overall effect of each covariate (likelihood-ratio tests):\n")
print(stage3_overall)


# ------------------------------------------------------------------------------
# 6. STAGE 4: BINARY EMOTION INDICATORS (LOGIT)
# ------------------------------------------------------------------------------
# Outcome: flag_<emotion>_<threshold> = 1 if the score is at or above the
# threshold. Threshold 0.5 is the secondary analysis; 0.4 and 0.3 are
# robustness checks.

model_grid <- expand_grid(emotion = SCORE_EMOTIONS, threshold = THRESHOLDS)

stage4 <- map2_dfr(model_grid$emotion, model_grid$threshold, function(emo, th) {
  flag     <- str_c("flag_", emo, "_", th)
  n_events <- sum(statement_data[[flag]])
  n_non    <- nrow(statement_data) - n_events
  info     <- tibble(emotion = emo, threshold = th, n_events = n_events)
  
  if (min(n_events, n_non) < MIN_EVENTS) {
    return(mutate(info, note = "too few events, not estimated"))
  }
  model <- glm(covariate_formula(flag), data = statement_data, family = binomial)
  bind_cols(info, from_coeftest(coeftest(model))) %>%
    mutate(note = NA_character_)
}) %>%
  filter(is.na(term) | term != "(Intercept)") %>%
  # Benjamini-Hochberg within each threshold.
  group_by(threshold) %>%
  mutate(p_bh = p.adjust(p, method = "BH")) %>%
  ungroup()

cat("\nSTAGE 4: logit on binary indicators (n =", nrow(statement_data), ")\n")
stage4_out <- stage4 %>%
  filter(!is.na(term)) %>%
  format_ratios("OR") %>%
  rename(Emotion = emotion, Threshold = threshold, Events = n_events)
print(stage4_out, n = Inf)

stage4_skipped <- filter(stage4, !is.na(note))
if (nrow(stage4_skipped) > 0) {
  cat("\nStage 4 models not estimated:\n")
  print(select(stage4_skipped, emotion, threshold, n_events, note))
}


# ------------------------------------------------------------------------------
# 7. STAGE 5: DISTINCTIVE WORDS AND PHRASES (WEIGHTED LOG-ODDS)
# ------------------------------------------------------------------------------
# For each word w and group g, tidylo::bind_log_odds() returns the weighted
# log-odds ratio standardized by its standard error (column
# log_odds_weighted, the z-score in the report). The prior is based on each
# word's overall frequency. Each word is counted once per statement.

stop_list <- stop_words$word

text_data <- emotion_results %>%
  transmute(
    execution_number,
    group = top_group,
    text  = str_replace_all(last_statement, "[‘’]", "'")  # curly apostrophes
  )

# Single words ------------------------------------------------------------------
word_counts <- text_data %>%
  unnest_tokens(word, text) %>%
  filter(!word %in% stop_list,
         !word %in% label_words,
         !str_detect(word, "^[0-9]+$")) %>%
  distinct(execution_number, group, word) %>%       # once per statement
  add_count(word, name = "n_statements") %>%
  filter(n_statements >= MIN_WORD_STATEMENTS) %>%
  count(group, word, name = "y")

word_log_odds <- word_counts %>%
  bind_log_odds(set = group, feature = word, n = y) %>%
  rename(z = log_odds_weighted)

# Two-word phrases ---------------------------------------------------------------
# Statements are split into sentences first, so phrases do not run across
# sentence boundaries ("...love you. I am..." would give "you i").
bigram_counts <- text_data %>%
  unnest_tokens(sentence, text, token = "sentences") %>%
  mutate(sentence_id = row_number()) %>%
  unnest_tokens(bigram, sentence, token = "ngrams", n = 2) %>%
  filter(!is.na(bigram)) %>%
  separate(bigram, into = c("w1", "w2"), sep = " ", remove = FALSE) %>%
  # Drop a phrase only if BOTH words are stop words (keeps "see you").
  filter(!(w1 %in% stop_list & w2 %in% stop_list)) %>%
  filter(!DROP_LABEL_BIGRAMS | !(w1 %in% label_words | w2 %in% label_words)) %>%
  distinct(execution_number, group, bigram) %>%
  add_count(bigram, name = "n_statements") %>%
  filter(n_statements >= MIN_BIGRAM_STATEMENTS) %>%
  count(group, bigram, name = "y")

bigram_log_odds <- bigram_counts %>%
  bind_log_odds(set = group, feature = bigram, n = y) %>%
  rename(z = log_odds_weighted)

# Top TOP_N per group ----------------------------------------------------------------
top_terms <- function(log_odds, term_col) {
  log_odds %>%
    group_by(group) %>%
    slice_max(z, n = TOP_N, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(Group = group, Term = {{ term_col }},
              Statements = y, z = fmt(z))
}

top_words   <- top_terms(word_log_odds, word)
top_bigrams <- top_terms(bigram_log_odds, bigram)

cat("\nSTAGE 5: words kept:", n_distinct(word_counts$word),
    "| bigrams kept:", n_distinct(bigram_counts$bigram), "\n")
cat("\nMost distinctive words per group:\n")
print(top_words, n = Inf)
cat("\nMost distinctive two-word phrases per group:\n")
print(top_bigrams, n = Inf)


# ------------------------------------------------------------------------------
# 8. SAVE
# ------------------------------------------------------------------------------

write_csv(stage1_out,     file.path(TABLE_DIR, "stage1_statement_or.csv"))
write_csv(stage2_out,     file.path(TABLE_DIR, "stage2_fractional_or.csv"))
write_csv(stage3_out,     file.path(TABLE_DIR, "stage3_top_emotion_rrr.csv"))
write_csv(stage3_overall, file.path(TABLE_DIR, "stage3_overall_tests.csv"))
write_csv(stage4_out,     file.path(TABLE_DIR, "stage4_binary_or.csv"))
write_csv(top_words,      file.path(TABLE_DIR, "stage5_top_words.csv"))
write_csv(top_bigrams,    file.path(TABLE_DIR, "stage5_top_bigrams.csv"))
saveRDS(list(words = word_log_odds, bigrams = bigram_log_odds),
        file.path(TABLE_DIR, "stage5_log_odds.rds"))

message("\nDone: tables saved to ", TABLE_DIR)