# ============================================================================
# Create Sample Data for Testing
# ============================================================================
# Run this script to generate sample surveys.csv and registration.csv
# for testing the app before you have real data

set.seed(123)

# Number of students
n <- 150

cat("Creating sample data with", n, "students...\n")

# Create sample surveys.csv
# Simulating realistic patterns: 
# - Students with high initial ratings tend to have higher final ratings
# - Some noise/variation

surveys <- data.frame(
  student_id = 1:n,
  
  # First survey responses (1-10)
  survey_first_excite = sample(5:10, n, replace = TRUE, prob = c(1, 1, 2, 3, 4, 5)),
  survey_first_teach = sample(5:10, n, replace = TRUE, prob = c(1, 1, 2, 3, 4, 5)),
  survey_first_likeme = sample(4:10, n, replace = TRUE, prob = c(1, 1, 2, 3, 4, 5, 6)),
  survey_first_belong = sample(4:10, n, replace = TRUE, prob = c(1, 1, 2, 3, 4, 5, 6))
)

# Last survey - correlated with first but with some change
surveys$survey_last_teach <- pmin(10, pmax(1, 
  0.3 * surveys$survey_first_teach + 
  0.2 * surveys$survey_first_excite + 
  0.2 * surveys$survey_first_belong +
  rnorm(n, mean = 4, sd = 1.5)
))

# Add some missing values to be realistic
surveys$survey_last_teach[sample(1:n, 15)] <- NA

# Round to one decimal place
surveys$survey_last_teach <- round(surveys$survey_last_teach, 1)

# Add some additional realistic columns (optional)
surveys$cohort <- sample(2021:2024, n, replace = TRUE)
surveys$survey_first_confident <- sample(1:10, n, replace = TRUE)
surveys$survey_last_confident <- sample(1:10, n, replace = TRUE)

# Save surveys
write.csv(surveys, "data/surveys.csv", row.names = FALSE)
cat("✓ Created data/surveys.csv with", n, "rows\n")

# Create sample registration.csv (for lab report)
registration <- data.frame(
  student_id = 1:n,
  name = paste("Student", 1:n),
  cohort = sample(2021:2024, n, replace = TRUE),
  registration_date = sample(seq(as.Date("2021-01-01"), as.Date("2024-12-31"), by = "day"), n),
  program = sample(c("Intro to CS", "Web Development", "Data Science"), n, replace = TRUE)
)

write.csv(registration, "data/registration.csv", row.names = FALSE)
cat("✓ Created data/registration.csv with", n, "rows\n")

# Show preview
cat("\n=== Preview of surveys.csv ===\n")
print(head(surveys[, c("survey_first_excite", "survey_first_teach", 
                       "survey_first_likeme", "survey_first_belong", 
                       "survey_last_teach")]))

cat("\n=== Data Summary ===\n")
cat("Complete cases (no missing survey_last_teach):", sum(!is.na(surveys$survey_last_teach)), "\n")
cat("Missing survey_last_teach:", sum(is.na(surveys$survey_last_teach)), "\n")
cat("Mean survey_last_teach:", round(mean(surveys$survey_last_teach, na.rm = TRUE), 2), "\n")

cat("\n✓ Sample data created successfully!\n")
cat("\nNext step: Run the app again with shiny::runApp('app.R')\n")

