# ==============================================================================
# STA323 FINAL PROJECT - STEP 4: VISUALIZATIONS
# ------------------------------------------------------------------------------
# Reads the processed data and the tables saved by 03_statistical_analysis.R
# and saves the report figures to output/figures/ (PNG, via ragg).
#
#   fig1_emotion_means.png    mean predicted probability of each emotion
#   fig2_emotion_trends.png   main emotions over execution year (LOESS)
#   fig3_fractional_or.png    stage 2 odds ratios with 95% CIs (forest plot)
#   fig4_log_odds_words.png   most distinctive words per dominant emotion
#   fig5_log_odds_bigrams.png most distinctive bigrams per dominant emotion
#
# No Shiny code here: makeResults.R sources this script, and a running app
# would block the pipeline. The app lives in app.R.
# ==============================================================================

library(tidyverse)
library(tidytext)   # reorder_within(), scale_y_reordered()
library(here)
library(ragg)

fig_dir <- here("output", "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

emotions  <- readRDS(here("data", "processed", "emotion_results.rds"))
log_odds  <- readRDS(here("output", "tables", "stage5_log_odds.rds"))
stage2    <- read_csv(here("output", "tables", "stage2_fractional_or.csv"),
                      col_types = cols(.default = "c"))

MAIN_EMOTIONS <- c("love", "gratitude", "caring", "remorse")
TOP_N_PLOT    <- 8

# One palette for the emotion groups, shared by every figure.
group_colors <- c(love = "#C8475B", caring = "#E39B3B", gratitude = "#3B8B6E",
                  remorse = "#4A6FA5", other = "#8A8A8A",
                  sadness = "#7B5EA7", fear = "#333333")

# Use the report's font (Libertinus Serif, the Typst default) in every figure.
# The font files ship in fonts/, so figures look the same on any machine
# without installing anything.
systemfonts::register_font(
  name       = "Libertinus Serif",
  plain      = here("fonts", "LibertinusSerif-Regular.otf"),
  bold       = here("fonts", "LibertinusSerif-Bold.otf"),
  italic     = here("fonts", "LibertinusSerif-Italic.otf"),
  bolditalic = here("fonts", "LibertinusSerif-BoldItalic.otf")
)

theme_set(theme_minimal(base_size = 11, base_family = "Libertinus Serif") +
            theme(panel.grid.minor = element_blank(),
                  plot.title.position = "plot",
                  strip.text = element_text(face = "bold")))

save_fig <- function(plot, name, width = 7, height = 4.5) {
  ggsave(file.path(fig_dir, name), plot, device = agg_png,
         width = width, height = height, dpi = 300, bg = "white")
  message("Saved ", name)
}

# Long format: one row per statement x emotion -------------------------------
scores_long <- emotions %>%
  select(execution_number, execution_date, age, race, starts_with("score_")) %>%
  pivot_longer(starts_with("score_"), names_to = "emotion",
               names_prefix = "score_", values_to = "score") %>%
  mutate(year = lubridate::year(as.Date(execution_date)))

# Figure 1: mean predicted probability per emotion ----------------------------
fig1 <- scores_long %>%
  group_by(emotion) %>%
  summarise(mean = mean(score), .groups = "drop") %>%
  mutate(highlight = case_when(emotion %in% MAIN_EMOTIONS ~ emotion,
                               emotion == "fear" ~ "fear",
                               TRUE ~ "rest"),
         emotion = fct_reorder(emotion, mean)) %>%
  ggplot(aes(mean, emotion, fill = highlight)) +
  geom_col(width = 0.75) +
  scale_fill_manual(values = c(group_colors, rest = "grey75"), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Mean predicted probability", y = NULL,
       title = "Love, gratitude and caring dominate; fear is almost absent")
save_fig(fig1, "fig1_emotion_means.png", width = 6, height = 5.5)

# Figure 2: main emotions over time -------------------------------------------
fig2 <- scores_long %>%
  filter(emotion %in% MAIN_EMOTIONS, !is.na(year)) %>%
  mutate(emotion = factor(emotion, levels = MAIN_EMOTIONS)) %>%
  ggplot(aes(year, score, color = emotion)) +
  geom_point(alpha = 0.12, size = 0.8) +
  geom_smooth(method = "loess", formula = y ~ x, se = TRUE, span = 0.75,
              linewidth = 1, alpha = 0.15) +
  facet_wrap(~ emotion, nrow = 1) +
  scale_color_manual(values = group_colors, guide = "none") +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = "Execution year", y = "Predicted probability",
       title = "Gratitude and remorse rise over time")
save_fig(fig2, "fig2_emotion_trends.png", width = 8, height = 3.2)

# Figure 3: stage 2 odds ratios -----------------------------------------------
term_labels <- c("Age (per 10 years)"            = "Age (+10 y)",
                 "Execution year (per 10 years)" = "Year (+10 y)",
                 "Race: Black (vs White)"        = "Black vs White",
                 "Race: Hispanic (vs White)"     = "Hispanic vs White")

or_data <- stage2 %>%
  filter(Emotion %in% c(MAIN_EMOTIONS, "sadness")) %>%
  # The CI is "lo<en dash>hi"; split on any non-numeric run (locale-safe).
  separate(`95% CI`, into = c("lo", "hi"), sep = "[^0-9.]+") %>%
  mutate(across(c(OR, lo, hi), as.numeric),
         p_bh = suppressWarnings(as.numeric(str_remove(`p (BH)`, "<"))),
         sig = if_else(p_bh < 0.05, "BH-adjusted p < 0.05", "not significant"),
         Term = factor(term_labels[Term], levels = rev(term_labels)),
         Emotion = factor(Emotion, levels = c(MAIN_EMOTIONS, "sadness")))

fig3 <- ggplot(or_data, aes(OR, Term, color = sig)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
  geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.3) +
  facet_wrap(~ Emotion, nrow = 1) +
  scale_x_log10() +
  scale_color_manual(values = c("BH-adjusted p < 0.05" = "#C8475B",
                                "not significant" = "grey55")) +
  labs(x = "Odds ratio (log scale, 95% CI)", y = NULL, color = NULL,
       title = "Fractional logit models of emotion scores") +
  theme(legend.position = "bottom")
save_fig(fig3, "fig3_fractional_or.png", width = 9, height = 3.6)

# Figures 4-5: most distinctive words and bigrams per dominant emotion --------
plot_log_odds <- function(df, term_col, title) {
  df %>%
    rename(term = {{ term_col }}) %>%
    group_by(group) %>%
    slice_max(z, n = TOP_N_PLOT, with_ties = FALSE) %>%
    ungroup() %>%
    mutate(term = reorder_within(term, z, group)) %>%
    ggplot(aes(z, term, fill = group)) +
    geom_col(width = 0.75) +
    facet_wrap(~ group, scales = "free_y", nrow = 1) +
    scale_y_reordered() +
    scale_fill_manual(values = group_colors, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.05))) +
    labs(x = "Weighted log-odds (z-score)", y = NULL, title = title)
}

fig4 <- plot_log_odds(log_odds$words, word,
                      "Most distinctive words by dominant emotion")
save_fig(fig4, "fig4_log_odds_words.png", width = 10, height = 3.6)

fig5 <- plot_log_odds(log_odds$bigrams, bigram,
                      "Most distinctive bigrams by dominant emotion")
save_fig(fig5, "fig5_log_odds_bigrams.png", width = 10, height = 3.6)

message("\nDone: figures saved to ", fig_dir)
