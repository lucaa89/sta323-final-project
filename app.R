# ==============================================================================
# STA323 FINAL PROJECT - SHINY APP
# ------------------------------------------------------------------------------
# Explore the emotion scores of Texas death row last statements.
# Run makeResults.R first (the app reads output/tables/stage5_log_odds.rds),
# then open this file in RStudio and click "Run App".
#
# Tabs:
#   1. Emotions over time  - pick emotions, years and race; LOESS trends
#   2. Distinctive words   - weighted log-odds of words/bigrams per emotion
#   3. Read the statements - filter by dominant emotion and year
# ==============================================================================

library(shiny)
library(tidyverse)
library(tidytext)
library(here)

# Data -------------------------------------------------------------------------
emotions <- readRDS(here("data", "processed", "emotion_results.rds"))

log_odds_path <- here("output", "tables", "stage5_log_odds.rds")
if (!file.exists(log_odds_path)) {
  stop("output/tables/stage5_log_odds.rds not found: run makeResults.R first.")
}
log_odds <- readRDS(log_odds_path)

score_cols   <- grep("^score_", names(emotions), value = TRUE)
emotion_list <- sort(sub("^score_", "", score_cols))

statements <- emotions %>%
  mutate(year = lubridate::year(as.Date(execution_date)),
         race = as.character(race)) %>%
  rowwise() %>%
  mutate(dominant = sub("^score_", "",
                        score_cols[which.max(c_across(all_of(score_cols)))])) %>%
  ungroup()

scores_long <- statements %>%
  select(execution_number, year, race, all_of(score_cols)) %>%
  pivot_longer(all_of(score_cols), names_to = "emotion",
               names_prefix = "score_", values_to = "score")

year_range <- range(statements$year, na.rm = TRUE)
races      <- sort(unique(statements$race))
groups     <- levels(log_odds$words$group)

group_colors <- c(love = "#C8475B", caring = "#E39B3B", gratitude = "#3B8B6E",
                  remorse = "#4A6FA5", other = "#8A8A8A")

# UI ---------------------------------------------------------------------------
ui <- fluidPage(
  titlePanel("Famous Last Words: emotions in Texas death row last statements"),
  p("Emotion scores from a pretrained RoBERTa classifier (GoEmotions) for",
    nrow(statements), "last statements published by the Texas Department",
    "of Criminal Justice, 1982–2026."),
  tabsetPanel(
    tabPanel(
      "Emotions over time",
      sidebarLayout(
        sidebarPanel(
          selectizeInput("emo", "Emotions", choices = emotion_list,
                         selected = c("love", "gratitude", "remorse"),
                         multiple = TRUE, options = list(maxItems = 6)),
          sliderInput("years", "Execution years", min = year_range[1],
                      max = year_range[2], value = year_range, sep = ""),
          checkboxGroupInput("race", "Race", choices = races, selected = races),
          checkboxInput("points", "Show individual statements", FALSE)
        ),
        mainPanel(plotOutput("trend_plot", height = "420px"),
                  tableOutput("trend_table"))
      )
    ),
    tabPanel(
      "Distinctive words",
      sidebarLayout(
        sidebarPanel(
          radioButtons("unit", "Unit", c("Words" = "words", "Bigrams" = "bigrams")),
          checkboxGroupInput("groups", "Dominant emotion", choices = groups,
                             selected = groups),
          sliderInput("top_n", "Terms per group", min = 5, max = 20, value = 10),
          helpText("Weighted log-odds (Monroe et al., 2008) with an informative",
                   "Dirichlet prior. Larger z = more distinctive of the group",
                   "than of the other groups.")
        ),
        mainPanel(plotOutput("words_plot", height = "520px"))
      )
    ),
    tabPanel(
      "Read the statements",
      sidebarLayout(
        sidebarPanel(
          selectInput("dom", "Dominant emotion",
                      c("Any", sort(unique(statements$dominant)))),
          sliderInput("years2", "Execution years", min = year_range[1],
                      max = year_range[2], value = year_range, sep = ""),
          textInput("search", "Contains word (optional)", "")
        ),
        mainPanel(textOutput("n_found"), tableOutput("statement_table"))
      )
    )
  )
)

# Server -----------------------------------------------------------------------
server <- function(input, output, session) {

  trend_data <- reactive({
    req(input$emo, input$race)
    scores_long %>%
      filter(emotion %in% input$emo, race %in% input$race,
             between(year, input$years[1], input$years[2]))
  })

  output$trend_plot <- renderPlot({
    d <- trend_data()
    validate(need(nrow(d) > 10, "Too few statements for this selection."))
    p <- ggplot(d, aes(year, score, color = emotion))
    if (input$points) p <- p + geom_point(alpha = 0.2, size = 1)
    p + geom_smooth(method = "loess", formula = y ~ x, se = TRUE,
                    span = 0.75, linewidth = 1.1) +
      coord_cartesian(ylim = c(0, 1)) +
      labs(x = "Execution year", y = "Predicted probability", color = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "top")
  })

  output$trend_table <- renderTable({
    trend_data() %>%
      group_by(Emotion = emotion) %>%
      summarise(Statements = n_distinct(execution_number),
                Mean = mean(score), Median = median(score),
                `Share > 0.5` = mean(score > 0.5), .groups = "drop") %>%
      arrange(desc(Mean))
  }, digits = 3)

  output$words_plot <- renderPlot({
    req(input$groups)
    d <- log_odds[[input$unit]]
    names(d)[2] <- "term"
    d %>%
      filter(group %in% input$groups) %>%
      group_by(group) %>%
      slice_max(z, n = input$top_n, with_ties = FALSE) %>%
      ungroup() %>%
      mutate(term = reorder_within(term, z, group)) %>%
      ggplot(aes(z, term, fill = group)) +
      geom_col() +
      facet_wrap(~ group, scales = "free_y") +
      scale_y_reordered() +
      scale_fill_manual(values = group_colors, guide = "none") +
      labs(x = "Weighted log-odds (z-score)", y = NULL) +
      theme_minimal(base_size = 14)
  })

  found <- reactive({
    d <- statements %>%
      filter(between(year, input$years2[1], input$years2[2]))
    if (input$dom != "Any") d <- filter(d, dominant == input$dom)
    if (nzchar(trimws(input$search))) {
      d <- filter(d, str_detect(str_to_lower(last_statement),
                                fixed(str_to_lower(trimws(input$search)))))
    }
    d
  })

  output$n_found <- renderText(paste(nrow(found()), "statements found"))

  output$statement_table <- renderTable({
    found() %>%
      arrange(desc(year)) %>%
      transmute(Name = full_name, Year = as.integer(year), Age = as.integer(age),
                Dominant = dominant, Statement = last_statement) %>%
      head(50)
  })
}

shinyApp(ui, server)
