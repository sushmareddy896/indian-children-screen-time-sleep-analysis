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

# ==============================================================
# SECTION 3: DATA PREPROCESSING
# ==============================================================

cat("\n")
cat("====================================================\n")
cat("SECTION 3: DATA PREPROCESSING\n")
cat("====================================================\n")

# Create a separate working dataset.
# This preserves the original data for reference.
analysis_data <- screen_time_data

# Define variables required for the primary analysis.
required_analysis_variables <- c(
  "Age",
  "Avg_Daily_Screen_Time_hr",
  "Health_Impacts"
)

# Check whether the required variables contain missing values.
required_missing_values <- sum(
  is.na(analysis_data[, required_analysis_variables])
)

# Stop execution if essential analytical data are missing.
# The supplied dataset has no missing values in these variables.
if (required_missing_values > 0) {
  
  stop(
    "Required analysis variables contain missing values."
  )
  
}

# --------------------------------------------------------------
# Convert categorical variables to appropriate R data types.
# --------------------------------------------------------------

# Gender is a nominal categorical variable.
analysis_data$Gender <- factor(
  analysis_data$Gender
)

# Primary device is a nominal categorical variable.
analysis_data$Primary_Device <- factor(
  analysis_data$Primary_Device
)

# Residential area is a nominal categorical variable.
analysis_data$Urban_or_Rural <- factor(
  analysis_data$Urban_or_Rural
)

# Recommended limit status is a binary categorical variable.
analysis_data$Exceeded_Recommended_Limit <- factor(
  analysis_data$Exceeded_Recommended_Limit
)

# Preserve Health_Impacts as character data because it
# contains multiple health impacts within individual records.
analysis_data$Health_Impacts <- as.character(
  analysis_data$Health_Impacts
)

# Display the updated dataset structure.
cat("\nUpdated dataset structure:\n")
str(analysis_data)

# --------------------------------------------------------------
# Separate individual health impacts within each observation.
# --------------------------------------------------------------

# Remove unnecessary whitespace.
health_impact_text <- trimws(
  analysis_data$Health_Impacts
)

# Convert the text to lowercase.
# This ensures matching is not affected by capitalisation.
health_impact_text <- tolower(
  health_impact_text
)

# Separate comma-delimited health impacts.
health_impact_list <- strsplit(
  health_impact_text,
  split = ",",
  fixed = TRUE
)

# Remove whitespace surrounding individual health impacts.
health_impact_list <- lapply(
  health_impact_list,
  trimws
)

# Display examples of separated health impacts.
cat("\nExamples of processed health impacts:\n")
print(head(health_impact_list))

# --------------------------------------------------------------
# Create a binary indicator for recorded poor sleep.
# --------------------------------------------------------------

# Check each observation for the exact health impact
# "poor sleep".
#
# Exact matching avoids incorrectly identifying unrelated text.

poor_sleep_indicator <- vapply(
  
  health_impact_list,
  
  FUN = function(impacts) {
    
    "poor sleep" %in% impacts
    
  },
  
  FUN.VALUE = logical(1)
  
)

# Convert the logical indicator into a numerical binary variable.
#
# 1 = Poor sleep recorded
# 0 = Poor sleep not recorded

analysis_data$Poor_Sleep <- as.integer(
  poor_sleep_indicator
)

# Create descriptive group labels.
analysis_data$Sleep_Status <- ifelse(
  analysis_data$Poor_Sleep == 1,
  "Poor sleep",
  "No poor sleep"
)

# Convert the sleep status variable into a factor.
#
# Poor sleep is placed first so that the primary test reports
# the mean difference as:
# Mean poor sleep - Mean no poor sleep.

analysis_data$Sleep_Status <- factor(
  analysis_data$Sleep_Status,
  levels = c(
    "Poor sleep",
    "No poor sleep"
  )
)

# Display the original health impacts and derived variables.
cat("\nExamples of derived sleep status:\n")

print(
  
  head(
    
    analysis_data[, c(
      "Health_Impacts",
      "Poor_Sleep",
      "Sleep_Status"
    )],
    
    10
    
  )
  
)


# --------------------------------------------------------------
# Check the distribution of poor sleep status.
# --------------------------------------------------------------

sleep_status_frequency <- table(
  analysis_data$Sleep_Status
)

# Display the number of observations in each group.
cat("\nSleep status frequency:\n")
print(sleep_status_frequency)

# Calculate the percentage of observations in each group.
sleep_status_percentage <- prop.table(
  sleep_status_frequency
) * 100

cat("\nSleep status percentage:\n")
print(round(sleep_status_percentage, 2))

# Verify that both groups contain sufficient observations.
if (any(sleep_status_frequency < 2)) {
  
  stop(
    "Both sleep status groups must contain at least two observations."
  )
  
}

# Verify that preprocessing has not removed observations.
stopifnot(
  nrow(analysis_data) == nrow(raw_data)
)

# Verify that the derived binary variable is consistent
# with the descriptive grouping variable.
stopifnot(
  all(
    (analysis_data$Poor_Sleep == 1) ==
      (analysis_data$Sleep_Status == "Poor sleep")
  )
)

# Display a cross-tabulation to verify classification.
cat("\nVerification of sleep status classification:\n")

print(
  table(
    analysis_data$Health_Impacts,
    analysis_data$Sleep_Status
  )
)


# --------------------------------------------------------------
# Extract the daily screen time values for both groups.
# --------------------------------------------------------------

# Group 1: Children with recorded poor sleep.
poor_sleep_screen_time <- analysis_data$Avg_Daily_Screen_Time_hr[
  analysis_data$Sleep_Status == "Poor sleep"
]

# Group 2: Children without recorded poor sleep.
no_poor_sleep_screen_time <- analysis_data$Avg_Daily_Screen_Time_hr[
  analysis_data$Sleep_Status == "No poor sleep"
]

# Calculate the sample size of each group.
n_poor_sleep <- length(
  poor_sleep_screen_time
)

n_no_poor_sleep <- length(
  no_poor_sleep_screen_time
)

# Display the sample sizes.
cat("\nPoor sleep sample size:", n_poor_sleep, "\n")

cat(
  "No poor sleep sample size:",
  n_no_poor_sleep,
  "\n"
)

# Verify that the two groups account for all observations.
stopifnot(
  n_poor_sleep + n_no_poor_sleep ==
    nrow(analysis_data)
)

cat("\nData preprocessing completed successfully.\n")

# ==============================================================
# SECTION 4: DESCRIPTIVE STATISTICAL ANALYSIS
# ==============================================================

cat("\n")
cat("====================================================\n")
cat("SECTION 4: DESCRIPTIVE STATISTICS\n")
cat("====================================================\n")

# Calculate the average age of all observations.
overall_mean_age <- mean(
  analysis_data$Age
)

# Calculate the overall mean daily screen time.
overall_mean_screen_time <- mean(
  analysis_data$Avg_Daily_Screen_Time_hr
)

# Calculate the overall median daily screen time.
overall_median_screen_time <- median(
  analysis_data$Avg_Daily_Screen_Time_hr
)

# Calculate the overall standard deviation.
overall_sd_screen_time <- sd(
  analysis_data$Avg_Daily_Screen_Time_hr
)

# Display overall descriptive statistics.
cat("\nOverall descriptive statistics:\n")

cat(
  "Mean age:",
  round(overall_mean_age, 2),
  "years\n"
)

cat(
  "Mean daily screen time:",
  round(overall_mean_screen_time, 2),
  "hours\n"
)

cat(
  "Median daily screen time:",
  round(overall_median_screen_time, 2),
  "hours\n"
)

cat(
  "Standard deviation:",
  round(overall_sd_screen_time, 2),
  "hours\n"
)

# --------------------------------------------------------------
# Define a reusable descriptive statistics function.
# --------------------------------------------------------------

calculate_descriptive_statistics <- function(values) {
  
  # Calculate sample size.
  sample_size <- length(values)
  
  # Calculate arithmetic mean.
  mean_value <- mean(values)
  
  # Calculate median.
  median_value <- median(values)
  
  # Calculate sample standard deviation.
  standard_deviation <- sd(values)
  
  # Calculate sample variance.
  variance_value <- var(values)
  
  # Calculate minimum value.
  minimum_value <- min(values)
  
  # Calculate maximum value.
  maximum_value <- max(values)
  
  # Calculate the first quartile.
  first_quartile <- quantile(
    values,
    probs = 0.25,
    names = FALSE
  )
  
  # Calculate the third quartile.
  third_quartile <- quantile(
    values,
    probs = 0.75,
    names = FALSE
  )
  
  # Calculate interquartile range.
  interquartile_range <- IQR(values)
  
  # Calculate standard error of the mean.
  standard_error <- standard_deviation / sqrt(sample_size)
  
  # Combine calculated statistics into a data frame.
  descriptive_results <- data.frame(
    
    Sample_Size = sample_size,
    Mean = mean_value,
    Median = median_value,
    Standard_Deviation = standard_deviation,
    Variance = variance_value,
    Minimum = minimum_value,
    Q1 = first_quartile,
    Q3 = third_quartile,
    Maximum = maximum_value,
    IQR = interquartile_range,
    Standard_Error = standard_error
    
  )
  
  # Return the calculated statistics.
  return(descriptive_results)
  
}


# --------------------------------------------------------------
# Calculate descriptive statistics for the poor sleep group.
# --------------------------------------------------------------

poor_sleep_statistics <- calculate_descriptive_statistics(
  poor_sleep_screen_time
)

# Calculate descriptive statistics for the comparison group.
no_poor_sleep_statistics <- calculate_descriptive_statistics(
  no_poor_sleep_screen_time
)

# Calculate descriptive statistics for the complete dataset.
overall_statistics <- calculate_descriptive_statistics(
  analysis_data$Avg_Daily_Screen_Time_hr
)

# Display results separately.
cat("\nDescriptive statistics - Poor sleep:\n")
print(poor_sleep_statistics)

cat("\nDescriptive statistics - No poor sleep:\n")
print(no_poor_sleep_statistics)

cat("\nDescriptive statistics - Overall dataset:\n")
print(overall_statistics)

# --------------------------------------------------------------
# Add descriptive labels to the statistical results.
# --------------------------------------------------------------

poor_sleep_statistics <- data.frame(
  Sleep_Status = "Poor sleep",
  poor_sleep_statistics
)

no_poor_sleep_statistics <- data.frame(
  Sleep_Status = "No poor sleep",
  no_poor_sleep_statistics
)

overall_statistics <- data.frame(
  Sleep_Status = "Overall",
  overall_statistics
)

# Combine the results into a single data frame.
descriptive_statistics_table <- rbind(
  
  poor_sleep_statistics,
  
  no_poor_sleep_statistics,
  
  overall_statistics
  
)

# Display the combined descriptive statistics.
cat("\nCombined descriptive statistics:\n")

print(
  descriptive_statistics_table,
  row.names = FALSE
)

# Export the combined table.
write.csv(
  
  descriptive_statistics_table,
  
  file = file.path(
    results_directory,
    "02_Descriptive_Statistics.csv"
  ),
  
  row.names = FALSE
  
)

# --------------------------------------------------------------
# Compare the means and medians between both groups.
# --------------------------------------------------------------

mean_poor_sleep <- mean(
  poor_sleep_screen_time
)

mean_no_poor_sleep <- mean(
  no_poor_sleep_screen_time
)

median_poor_sleep <- median(
  poor_sleep_screen_time
)

median_no_poor_sleep <- median(
  no_poor_sleep_screen_time
)

# Calculate the difference between group means in hours.
mean_difference_hours <- (
  mean_poor_sleep - mean_no_poor_sleep
)

# Convert the difference from hours to minutes.
mean_difference_minutes <- (
  mean_difference_hours * 60
)

# Calculate the difference between group medians.
median_difference <- (
  median_poor_sleep - median_no_poor_sleep
)

# Display the preliminary comparisons.
cat("\nPreliminary group comparisons:\n")

cat(
  "Mean difference:",
  round(mean_difference_hours, 3),
  "hours\n"
)

cat(
  "Mean difference:",
  round(mean_difference_minutes, 2),
  "minutes\n"
)

cat(
  "Median difference:",
  round(median_difference, 3),
  "hours\n"
)

cat("\nDescriptive statistical analysis completed.\n")


