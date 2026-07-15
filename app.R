# app.R
# Shiny dashboard for data quality control.
# Use case: anomaly detection on a student enrollment dataset
# (completeness, duplicates, outliers, business rule consistency).

library(shiny)
library(dplyr)
library(ggplot2)

source("R/data_quality_checks.R")

raw_data <- read.csv("data/student_enrollment_raw.csv", stringsAsFactors = FALSE)
raw_data$enrollment_date <- as.Date(raw_data$enrollment_date)
raw_data$quality_score <- compute_quality_score(raw_data)

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { font-family: 'Helvetica Neue', Arial, sans-serif; }
    .metric-box { background:#f4f6fb; border-left:4px solid #003399;
                  padding:12px 16px; margin-bottom:10px; border-radius:4px; }
    .metric-value { font-size:26px; font-weight:bold; color:#003399; }
    .metric-label { font-size:13px; color:#555; }
    h2, h3 { color:#003399; }
    table.simple-table { border-collapse: collapse; width:100%; font-size:13px; }
    table.simple-table th { background:#003399; color:white; padding:6px 8px; text-align:left; }
    table.simple-table td { padding:5px 8px; border-bottom:1px solid #ddd; }
  "))),

  titlePanel("Data Quality Dashboard — Student Enrollment"),
  h4("Anomaly detection: completeness, duplicates, outliers, business rules"),

  fluidRow(
    column(3, div(class = "metric-box",
      div(class = "metric-value", textOutput("n_total")),
      div(class = "metric-label", "Total rows"))),
    column(3, div(class = "metric-box",
      div(class = "metric-value", textOutput("n_duplicates")),
      div(class = "metric-label", "Exact duplicates detected"))),
    column(3, div(class = "metric-box",
      div(class = "metric-value", textOutput("n_missing")),
      div(class = "metric-label", "Missing values (total)"))),
    column(3, div(class = "metric-box",
      div(class = "metric-value", textOutput("pct_clean")),
      div(class = "metric-label", "% rows with perfect score")))
  ),

  tabsetPanel(
    tabPanel("Completeness",
      br(),
      plotOutput("completeness_plot", height = "300px"),
      br(),
      tableOutput("completeness_table")
    ),
    tabPanel("Duplicates",
      br(),
      h4("Exact duplicates"),
      tableOutput("exact_dup_table"),
      h4("Near-duplicates (same student, divergent values)"),
      tableOutput("near_dup_table")
    ),
    tabPanel("Outliers",
      br(),
      selectInput("outlier_col", "Numeric column:",
                  choices = c("age", "gpa", "credits_earned")),
      plotOutput("outlier_plot", height = "300px"),
      br(),
      tableOutput("outlier_table")
    ),
    tabPanel("Business Rules",
      br(),
      h4("Summary of rule violations"),
      tableOutput("business_rules_summary"),
      br(),
      selectInput("rule_choice", "Rule detail:",
                  choices = c("invalid_age", "gpa_out_of_range", "invalid_credits",
                              "master_zero_credits", "malformed_email", "invalid_date")),
      tableOutput("business_rule_detail")
    ),
    tabPanel("Quality Score",
      br(),
      plotOutput("score_distribution", height = "300px"),
      br(),
      p("The quality score (0-100) penalizes each row based on the severity of detected anomalies: missing values (-5 to -10), out-of-range values (-25 to -30).")
    )
  )
)

server <- function(input, output, session) {

  output$n_total <- renderText({ format(nrow(raw_data), big.mark = ",") })

  dups <- check_duplicates(raw_data)
  output$n_duplicates <- renderText({ format(round(dups$n_exact), big.mark = ",") })

  output$n_missing <- renderText({
    format(sum(is.na(raw_data)), big.mark = ",")
  })

  output$pct_clean <- renderText({
    paste0(round(mean(raw_data$quality_score == 100) * 100, 1), "%")
  })

  # --- Completeness ---
  output$completeness_plot <- renderPlot({
    comp <- check_completeness(raw_data)
    comp <- comp[comp$n_missing > 0, ]
    ggplot(comp, aes(x = reorder(column, pct_missing), y = pct_missing)) +
      geom_col(fill = "#003399") +
      coord_flip() +
      labs(x = NULL, y = "% missing values",
           title = "Missing value rate by column") +
      theme_minimal(base_size = 13)
  })

  output$completeness_table <- renderTable({
    check_completeness(raw_data)
  })

  # --- Duplicates ---
  output$exact_dup_table <- renderTable({
    head(dups$exact, 10)
  })

  output$near_dup_table <- renderTable({
    head(dups$near %>% arrange(first_name, last_name), 15)
  })

  # --- Outliers ---
  output$outlier_plot <- renderPlot({
    ggplot(raw_data, aes_string(x = input$outlier_col)) +
      geom_histogram(bins = 40, fill = "#4a6fd1", color = "white") +
      labs(title = paste("Distribution of", input$outlier_col),
           y = "Count") +
      theme_minimal(base_size = 13)
  })

  output$outlier_table <- renderTable({
    check_outliers_iqr(raw_data, input$outlier_col) %>%
      select(student_id, first_name, last_name, all_of(input$outlier_col), study_level) %>%
      head(15)
  })

  # --- Business rules ---
  rules <- reactive({ check_business_rules(raw_data) })

  output$business_rules_summary <- renderTable({
    r <- rules()
    data.frame(
      rule = c("Invalid age (outside 16-80)", "GPA outside 0-20 scale",
               "Invalid credits (< 0 or > 240)", "Master's student with 0 credits",
               "Malformed email", "Enrollment date outside academic window"),
      n_rows_affected = sapply(r, nrow)
    )
  })

  output$business_rule_detail <- renderTable({
    r <- rules()
    head(r[[input$rule_choice]], 15)
  })

  # --- Quality score ---
  output$score_distribution <- renderPlot({
    ggplot(raw_data, aes(x = quality_score)) +
      geom_histogram(binwidth = 5, fill = "#003399", color = "white") +
      labs(title = "Distribution of per-row quality score",
           x = "Quality score (0-100)", y = "Count") +
      theme_minimal(base_size = 13)
  })
}

shinyApp(ui, server)
