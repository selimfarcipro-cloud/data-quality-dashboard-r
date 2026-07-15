# data_quality_checks.R
# Reusable data quality control functions: completeness, duplicates,
# outlier detection, business rule validation.
# Designed to be called from app.R (Shiny) or run in batch (Rscript).

library(dplyr)

#' Completeness summary per column
check_completeness <- function(df) {
  data.frame(
    column = names(df),
    n_missing = sapply(df, function(x) sum(is.na(x))),
    pct_missing = round(sapply(df, function(x) mean(is.na(x)) * 100), 2)
  )
}

#' Detect exact duplicates and near-duplicates (same person, divergent values)
check_duplicates <- function(df) {
  exact <- df[duplicated(df) | duplicated(df, fromLast = TRUE), ]

  near_key <- df %>%
    group_by(first_name, last_name, department) %>%
    filter(n() > 1) %>%
    ungroup()

  list(
    n_exact = nrow(exact) / 2,
    exact = exact,
    n_near = nrow(near_key),
    near = near_key
  )
}

#' Outlier detection on numeric columns using the IQR method
check_outliers_iqr <- function(df, col, k = 1.5) {
  x <- df[[col]]
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  lower <- q1 - k * iqr
  upper <- q3 + k * iqr
  idx <- which(x < lower | x > upper)
  df[idx, ]
}

#' Business rules for logical consistency
check_business_rules <- function(df) {
  issues <- list()

  # Age outside plausible range (16-80 years)
  issues$invalid_age <- df %>% filter(!is.na(age) & (age < 16 | age > 80))

  # GPA outside the 0-20 scale
  issues$gpa_out_of_range <- df %>% filter(!is.na(gpa) & (gpa < 0 | gpa > 20))

  # Negative credits or > 240 (implausible for a full study track)
  issues$invalid_credits <- df %>% filter(credits_earned < 0 | credits_earned > 240)

  # Master's student with 0 credits earned (inconsistent with normal progress)
  issues$master_zero_credits <- df %>%
    filter(study_level %in% c("Master 1", "Master 2") & credits_earned == 0)

  # Malformed email (simple regex check)
  issues$malformed_email <- df %>%
    filter(!is.na(email) & !grepl("^[a-zA-Z0-9._-]+@[a-zA-Z0-9.-]+\\.[a-zA-Z]{2,}$", email))

  # Enrollment date outside the valid academic intake window
  issues$invalid_date <- df %>%
    filter(enrollment_date < as.Date("2025-09-01") | enrollment_date > as.Date("2025-12-31"))

  issues
}

#' Compute a per-row data quality score (0-100)
compute_quality_score <- function(df) {
  score <- rep(100, nrow(df))
  score <- score - is.na(df$age) * 10
  score <- score - is.na(df$gpa) * 10
  score <- score - is.na(df$email) * 5
  score <- score - (!is.na(df$age) & (df$age < 16 | df$age > 80)) * 30
  score <- score - (!is.na(df$gpa) & (df$gpa < 0 | df$gpa > 20)) * 30
  score <- score - (df$credits_earned < 0 | df$credits_earned > 240) * 25
  score <- pmax(score, 0)
  score
}

#' Suggested cleaning (only "safe" corrections — does not replace human review)
clean_dataset <- function(df) {
  df_clean <- df %>%
    distinct() %>%                                          # remove exact duplicates
    filter(age >= 16 & age <= 80 | is.na(age)) %>%           # remove impossible ages
    filter(gpa >= 0 & gpa <= 20 | is.na(gpa)) %>%
    filter(credits_earned >= 0 & credits_earned <= 240) %>%
    filter(enrollment_date >= as.Date("2025-09-01") & enrollment_date <= as.Date("2025-12-31"))

  df_clean
}
