# ==============================================================
# PROJECT: Indian Children's Screen Time and Sleep Analysis
# MODULE: 7COM1079
# FILE: Analysis.R
# LANGUAGE: R
# DATASET: Indian_Kids_Screen_Time.csv
# ==============================================================

# PROJECT AIM:
# Investigate whether daily screen time differs significantly
# between children with and without recorded poor sleep.

# RESEARCH QUESTION:
# Is there a statistically significant difference in mean daily
# screen time between Indian children aged 8-18 years with
# and without recorded poor sleep?

# ==============================================================
# SECTION 1: PROJECT INITIALISATION
# ==============================================================

# Configure the number of digits displayed in numerical outputs.
options(digits = 6)

# Prevent excessive wrapping of console output.
options(width = 100)

# Define the significance level for hypothesis testing.
alpha <- 0.05

# Define the confidence level.
confidence_level <- 0.95

# Print a project startup message.
cat("\n")
cat("====================================================\n")
cat("INDIAN CHILDREN'S SCREEN TIME AND SLEEP ANALYSIS\n")
cat("====================================================\n")

# Display the date and time of execution.
cat("Execution date:", format(Sys.time()), "\n")

# Display the installed R version.
cat("R version:", R.version.string, "\n")

# Display the selected significance and confidence levels.
cat("Significance level:", alpha, "\n")
cat("Confidence level:", confidence_level, "\n")

# --------------------------------------------------------------
# Define the input dataset filename.
# --------------------------------------------------------------

dataset_filename <- "Indian_Kids_Screen_Time.csv"

# Define the output directory for statistical results.
results_directory <- "Results"

# Define the output directory for graphs.
visualisation_directory <- "Visualisations"

# Check whether the Results directory already exists.
# Create it only if it does not exist.
if (!dir.exists(results_directory)) {
  dir.create(results_directory)
}

# Create the Visualisations directory if required.
if (!dir.exists(visualisation_directory)) {
  dir.create(visualisation_directory)
}

# Verify that the dataset exists in the working directory.
# Stop execution with an informative message if it is missing.
if (!file.exists(dataset_filename)) {
  stop(
    "Dataset not found. Check the filename and working directory."
  )
}

# Confirm the dataset has been located successfully.
cat("\nDataset located successfully.\n")

# --------------------------------------------------------------
# Import the CSV dataset into R.
# --------------------------------------------------------------

screen_time_data <- read.csv(
  file = dataset_filename,
  header = TRUE,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA"),
  strip.white = TRUE
)

# Preserve the original imported dataset.
# Subsequent preprocessing will use a separate data frame.
raw_data <- screen_time_data

# Display a successful import message.
cat("\nDataset imported successfully.\n")

# Display the first six observations.
cat("\nFirst six observations:\n")
print(head(screen_time_data))

# Display the final six observations.
cat("\nLast six observations:\n")
print(tail(screen_time_data))

# Display the dimensions of the dataset.
cat("\nDataset dimensions:\n")
print(dim(screen_time_data))

# Calculate the number of observations.
total_observations <- nrow(screen_time_data)

# Calculate the number of variables.
total_variables <- ncol(screen_time_data)

# Display the calculated dataset dimensions.
cat("\nTotal observations:", total_observations, "\n")
cat("Total variables:", total_variables, "\n")

# ==============================================================
# SECTION 2: DATA QUALITY ASSESSMENT
# ==============================================================

# Display all variable names.
cat("\nVariable names:\n")
print(names(screen_time_data))

# Display the structure and data types of the dataset.
cat("\nDataset structure:\n")
str(screen_time_data)

# Generate an initial statistical summary.
cat("\nInitial dataset summary:\n")
print(summary(screen_time_data))

# Identify the data type of every variable.
variable_types <- sapply(
  screen_time_data,
  class
)

# Display variable data types.
cat("\nVariable data types:\n")
print(variable_types)

# --------------------------------------------------------------
# Verify that all expected variables exist.
# --------------------------------------------------------------

expected_variables <- c(
  "Age",
  "Gender",
  "Avg_Daily_Screen_Time_hr",
  "Primary_Device",
  "Exceeded_Recommended_Limit",
  "Educational_to_Recreational_Ratio",
  "Health_Impacts",
  "Urban_or_Rural"
)

# Identify expected columns that are absent.
missing_variables <- setdiff(
  expected_variables,
  names(screen_time_data)
)

# Stop execution if required columns are missing.
if (length(missing_variables) > 0) {
  
  stop(
    paste(
      "Missing dataset variables:",
      paste(missing_variables, collapse = ", ")
    )
  )
  
}

# Confirm that the dataset contains observations.
if (nrow(screen_time_data) == 0) {
  stop("The imported dataset contains no observations.")
}

# Confirm the dataset schema is valid.
cat("\nDataset schema validation passed.\n")

# --------------------------------------------------------------
# Identify missing values.
# --------------------------------------------------------------

# Calculate missing values for every variable.
missing_value_counts <- colSums(
  is.na(screen_time_data)
)

# Display missing values by variable.
cat("\nMissing values by variable:\n")
print(missing_value_counts)

# Calculate the total number of missing values.
total_missing_values <- sum(
  missing_value_counts
)

# Calculate the percentage of missing cells.
missing_value_percentage <- (
  total_missing_values /
    (nrow(screen_time_data) * ncol(screen_time_data))
) * 100

# Display the missing data summary.
cat("\nTotal missing values:", total_missing_values, "\n")

cat(
  "Percentage of missing cells:",
  round(missing_value_percentage, 2),
  "%\n"
)

# Identify rows containing at least one missing value.
incomplete_rows <- sum(
  !complete.cases(screen_time_data)
)

cat(
  "Rows containing missing values:",
  incomplete_rows,
  "\n"
)

# --------------------------------------------------------------
# Identify potentially duplicate observations.
# --------------------------------------------------------------

# Identify rows identical to an earlier observation.
duplicate_indicator <- duplicated(
  screen_time_data
)

# Calculate the number of identical rows.
duplicate_count <- sum(
  duplicate_indicator
)

# Calculate their percentage.
duplicate_percentage <- (
  duplicate_count / nrow(screen_time_data)
) * 100

# Display duplicate-record information.
cat("\nIdentical rows:", duplicate_count, "\n")

cat(
  "Percentage of identical rows:",
  round(duplicate_percentage, 2),
  "%\n"
)

# Extract identical observations for inspection.
duplicate_records <- screen_time_data[
  duplicate_indicator,
]

# Display examples if identical observations exist.
if (duplicate_count > 0) {
  
  cat("\nExamples of identical observations:\n")
  
  print(head(duplicate_records))
  
}

# --------------------------------------------------------------
# Validate age and daily screen time.
# --------------------------------------------------------------

# Verify that Age is stored as a numerical variable.
if (!is.numeric(screen_time_data$Age)) {
  stop("Age must be numerical.")
}

# Verify that daily screen time is numerical.
if (!is.numeric(screen_time_data$Avg_Daily_Screen_Time_hr)) {
  stop("Average daily screen time must be numerical.")
}

# Identify invalid age values.
# The dataset is intended to represent ages 8-18 years.
invalid_age_count <- sum(
  screen_time_data$Age < 8 |
    screen_time_data$Age > 18 |
    !is.finite(screen_time_data$Age),
  na.rm = TRUE
)

# Identify invalid screen time values.
# Daily screen time must be between 0 and 24 hours.
invalid_screen_time_count <- sum(
  screen_time_data$Avg_Daily_Screen_Time_hr < 0 |
    screen_time_data$Avg_Daily_Screen_Time_hr > 24 |
    !is.finite(screen_time_data$Avg_Daily_Screen_Time_hr),
  na.rm = TRUE
)

# Display validation results.
cat("\nInvalid age values:", invalid_age_count, "\n")

cat(
  "Invalid screen time values:",
  invalid_screen_time_count,
  "\n"
)

# Stop execution if invalid numerical values are identified.
if (invalid_age_count > 0 ||
    invalid_screen_time_count > 0) {
  
  stop("Invalid numerical values detected. Review the dataset.")
  
}

# Display observed age limits.
cat("\nObserved age range:\n")
print(range(screen_time_data$Age, na.rm = TRUE))

# Display observed screen time limits.
cat("\nObserved daily screen time range:\n")

print(
  range(
    screen_time_data$Avg_Daily_Screen_Time_hr,
    na.rm = TRUE
  )
)

# --------------------------------------------------------------
# Explore the recorded categorical values.
# --------------------------------------------------------------

cat("\nGender distribution:\n")
print(table(screen_time_data$Gender, useNA = "ifany"))

cat("\nPrimary device distribution:\n")
print(table(screen_time_data$Primary_Device, useNA = "ifany"))

cat("\nResidential area distribution:\n")
print(table(screen_time_data$Urban_or_Rural, useNA = "ifany"))

cat("\nRecommended screen time limit status:\n")

print(
  table(
    screen_time_data$Exceeded_Recommended_Limit,
    useNA = "ifany"
  )
)

cat("\nRecorded health impact combinations:\n")
print(table(screen_time_data$Health_Impacts, useNA = "ifany"))

# --------------------------------------------------------------
# Create a structured data quality summary.
# --------------------------------------------------------------

data_quality_summary <- data.frame(
  
  Quality_Check = c(
    "Total observations",
    "Total variables",
    "Missing values",
    "Incomplete observations",
    "Identical rows",
    "Invalid age values",
    "Invalid screen time values"
  ),
  
  Result = c(
    total_observations,
    total_variables,
    total_missing_values,
    incomplete_rows,
    duplicate_count,
    invalid_age_count,
    invalid_screen_time_count
  )
  
)

# Display the quality assessment table.
cat("\nData quality summary:\n")
print(data_quality_summary, row.names = FALSE)

# Export the table as a CSV file.
write.csv(
  data_quality_summary,
  file = file.path(
    results_directory,
    "01_Data_Quality_Summary.csv"
  ),
  row.names = FALSE
)

cat("\nData quality assessment completed.\n")
