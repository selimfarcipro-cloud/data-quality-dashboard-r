# run_quality_report.R
# Runs data quality checks in batch mode (no UI) and prints a summary
# report to the console. Useful for integration into a DataOps pipeline
# (e.g. scheduled job, CI step, or a stage in an Argo/Airflow DAG).

source("R/data_quality_checks.R")
library(dplyr)

df <- read.csv("data/student_enrollment_raw.csv", stringsAsFactors = FALSE)
df$enrollment_date <- as.Date(df$enrollment_date)
df$quality_score <- compute_quality_score(df)

cat("=========================================\n")
cat(" DATA QUALITY CONTROL REPORT\n")
cat(" Dataset :", "data/student_enrollment_raw.csv\n")
cat(" Rows    :", nrow(df), "\n")
cat("=========================================\n\n")

cat("--- Completeness ---\n")
print(check_completeness(df))

cat("\n--- Duplicates ---\n")
dups <- check_duplicates(df)
cat("Exact duplicates (pairs) :", dups$n_exact, "\n")
cat("Near-duplicates (name+department) :", dups$n_near, "\n")

cat("\n--- Business rules ---\n")
rules <- check_business_rules(df)
for (name in names(rules)) {
  cat(sprintf("%-25s : %d row(s)\n", name, nrow(rules[[name]])))
}

cat("\n--- Overall quality score ---\n")
cat("Average score          :", round(mean(df$quality_score), 2), "/100\n")
cat("% rows with score = 100:", round(mean(df$quality_score == 100) * 100, 2), "%\n")
cat("% rows with score < 70 :", round(mean(df$quality_score < 70) * 100, 2), "%\n")

cat("\n--- Suggested cleaning ---\n")
df_clean <- clean_dataset(df)
cat("Rows before cleaning :", nrow(df), "\n")
cat("Rows after cleaning  :", nrow(df_clean), "\n")
cat("Rows removed         :", nrow(df) - nrow(df_clean),
    sprintf("(%.1f%%)\n", (nrow(df) - nrow(df_clean)) / nrow(df) * 100))

dir.create("data", showWarnings = FALSE)
write.csv(df_clean, "data/student_enrollment_clean.csv", row.names = FALSE)
cat("\nCleaned dataset exported -> data/student_enrollment_clean.csv\n")
