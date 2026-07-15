# generate_data.R
# Generates a synthetic dataset simulating student enrollment records,
# with deliberately injected anomalies: duplicates, missing values,
# outliers, and logical inconsistencies.
# Purpose: provide a realistic base dataset for a data quality control
# pipeline (DataOps use case).

set.seed(42)

n <- 2000

departments <- c("Mathematics", "Computer Science", "Physics", "Biology",
                  "Social Sciences", "Economics", "Law", "Literature")

levels_study <- c("Bachelor 1", "Bachelor 2", "Bachelor 3", "Master 1", "Master 2")

first_names <- c("Lea","Noah","Emma","Louis","Chloe","Gabriel","Manon","Arthur",
                  "Camille","Jules","Ines","Adam","Sarah","Hugo","Lina","Nathan",
                  "Anna","Lucas","Zoe","Ethan","Julie","Thomas","Sofia","Maxime",
                  "Clara","Antoine","Alice","Victor","Eva","Oceane","Jade","Leo",
                  "Mila","Paul","Rose","Tom","Juliette","Mathis","Elena","Theo",
                  "Lou","Enzo","Anais","Raphael","Lena","Baptiste","Iris","Axel",
                  "Nora","Timothe")
last_names <- c("Dubois","Martin","Bernard","Petit","Robert","Richard","Durand",
                 "Moreau","Simon","Laurent","Michel","Garcia","David","Bertrand",
                 "Roux","Vincent","Fournier","Morel","Girard","Andre","Lefebvre",
                 "Mercier","Dupont","Lambert","Bonnet","Francois","Martinez","Legrand",
                 "Garnier","Faure","Rousseau","Blanc","Guerin","Muller","Henry",
                 "Roussel","Nicolas","Perrin","Morin","Mathieu","Clement","Gauthier",
                 "Dumont","Marchand","Renard","Chevalier","Robin","Masson","Sanchez","Gerard")

students <- data.frame(
  student_id = 1:n,
  first_name = sample(first_names, n, replace = TRUE),
  last_name = sample(last_names, n, replace = TRUE),
  age = round(rnorm(n, mean = 22, sd = 3)),
  department = sample(departments, n, replace = TRUE),
  study_level = sample(levels_study, n, replace = TRUE, prob = c(0.25, 0.2, 0.2, 0.2, 0.15)),
  gpa = round(rnorm(n, mean = 13, sd = 2.5), 2),
  credits_earned = sample(0:60, n, replace = TRUE),
  enrollment_date = as.Date("2025-09-01") + sample(0:60, n, replace = TRUE),
  email = NA_character_,
  stringsAsFactors = FALSE
)

# Generate consistent emails
students$email <- paste0(
  tolower(students$first_name), ".",
  tolower(students$last_name), "@university.edu"
)

# --- Inject deliberate anomalies ---

# 1. Exact duplicates (2% of rows duplicated)
dup_idx <- sample(1:n, size = round(n * 0.02))
students <- rbind(students, students[dup_idx, ])

# 2. Near-duplicates (same student, slightly different GPA -> re-entry error)
near_dup_idx <- sample(1:n, size = round(n * 0.015))
near_dups <- students[near_dup_idx, ]
near_dups$student_id <- max(students$student_id) + (1:nrow(near_dups))
near_dups$gpa <- near_dups$gpa + sample(c(-0.5, 0.5, 1), nrow(near_dups), replace = TRUE)
students <- rbind(students, near_dups)

# 3. Missing values (age, gpa, email) ~5%
na_age_idx <- sample(1:nrow(students), size = round(nrow(students) * 0.04))
students$age[na_age_idx] <- NA

na_gpa_idx <- sample(1:nrow(students), size = round(nrow(students) * 0.05))
students$gpa[na_gpa_idx] <- NA

na_email_idx <- sample(1:nrow(students), size = round(nrow(students) * 0.03))
students$email[na_email_idx] <- NA

# 4. Outliers
out_age_idx <- sample(1:nrow(students), size = 15)
students$age[out_age_idx] <- sample(c(-5, 0, 150, 999), 15, replace = TRUE)

out_gpa_idx <- sample(1:nrow(students), size = 20)
students$gpa[out_gpa_idx] <- sample(c(-10, 25, 42, -3), 20, replace = TRUE)

out_credits_idx <- sample(1:nrow(students), size = 10)
students$credits_earned[out_credits_idx] <- sample(c(-10, 500, 9999), 10, replace = TRUE)

# 5. Logical inconsistencies: Master level with 0 credits earned,
#    or Bachelor 1 with 60+ credits
incons_idx <- sample(1:nrow(students), size = 25)
students$credits_earned[incons_idx] <- ifelse(
  students$study_level[incons_idx] %in% c("Master 1", "Master 2"),
  0,
  70
)

# 6. Malformed emails
bad_email_idx <- sample(1:nrow(students), size = 12)
students$email[bad_email_idx] <- c(
  "no-at-sign-university.edu", "double@@university.edu", "space here@university.edu",
  "@university.edu", "firstname.lastname@", "uppercase@UNIVERSITY.EDU"
)[sample(1:6, 12, replace = TRUE)]

# 7. Inconsistent enrollment dates (before intake opened or in the future)
bad_date_idx <- sample(1:nrow(students), size = 8)
students$enrollment_date[bad_date_idx] <- sample(
  c(as.Date("2020-01-01"), as.Date("2027-01-01"), as.Date("2025-08-01")),
  8, replace = TRUE
)

# Final shuffle
students <- students[sample(1:nrow(students)), ]
rownames(students) <- NULL

dir.create("data", showWarnings = FALSE)
write.csv(students, "data/student_enrollment_raw.csv", row.names = FALSE)

cat("Dataset generated:", nrow(students), "rows ->", "data/student_enrollment_raw.csv\n")
