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

# ==============================================================
# SECTION 5: DATA VISUALISATION
# ==============================================================

cat("\n")
cat("====================================================\n")
cat("SECTION 5: DATA VISUALISATION\n")
cat("====================================================\n")

# Define consistent colours for both analytical groups.
poor_sleep_colour <- "#D69243"

no_poor_sleep_colour <- "#5486B8"

# Combine colours in the same order as the factor levels.
group_colours <- c(
  poor_sleep_colour,
  no_poor_sleep_colour
)

# Define the dimensions of the exported images.
image_width <- 2400

image_height <- 1800

# Define image resolution in dots per inch.
# 300 DPI is appropriate for academic reports.
image_resolution <- 300

# Define common group labels.
group_labels <- c(
  "Poor sleep",
  "No poor sleep"
)

# --------------------------------------------------------------
# FIGURE 1: Comparative boxplot
# --------------------------------------------------------------

# Define the output filename.
boxplot_filename <- file.path(
  visualisation_directory,
  "01_Screen_Time_Boxplot.png"
)

# Open a PNG graphics device.
png(
  
  filename = boxplot_filename,
  
  width = image_width,
  
  height = image_height,
  
  res = image_resolution
  
)

# Configure the plot margins.
par(
  mar = c(5, 5, 5, 2)
)

# Generate the comparative boxplot.
boxplot(
  
  Avg_Daily_Screen_Time_hr ~ Sleep_Status,
  
  data = analysis_data,
  
  # Main plot title.
  main = "Daily Screen Time by Recorded Poor Sleep Status",
  
  # Horizontal axis label.
  xlab = "Recorded sleep status",
  
  # Vertical axis label with measurement units.
  ylab = "Average daily screen time (hours)",
  
  # Group-specific colours.
  col = group_colours,
  
  # Border colour.
  border = "grey30",
  
  # Display potential outliers.
  outline = TRUE,
  
  # Define outlier appearance.
  pch = 16,
  
  cex = 0.5,
  
  # Start the vertical scale at zero.
  ylim = c(
    0,
    max(analysis_data$Avg_Daily_Screen_Time_hr) + 1
  ),
  
  # Provide group labels and sample sizes.
  names = c(
    
    paste0(
      "Poor sleep\n(n = ",
      n_poor_sleep,
      ")"
    ),
    
    paste0(
      "No poor sleep\n(n = ",
      n_no_poor_sleep,
      ")"
    )
    
  )
  
)

# Add horizontal reference gridlines.
abline(
  h = seq(0, 14, by = 2),
  col = "grey85",
  lty = 3
)

# Add points indicating the mean screen time of each group.
points(
  
  x = c(1, 2),
  
  y = c(
    mean_poor_sleep,
    mean_no_poor_sleep
  ),
  
  pch = 18,
  
  col = "black",
  
  cex = 1.8
  
)

# Add an informative legend.
legend(
  
  "topright",
  
  legend = c(
    "Poor sleep",
    "No poor sleep",
    "Group mean"
  ),
  
  pch = c(15, 15, 18),
  
  col = c(
    group_colours,
    "black"
  ),
  
  bty = "n",
  
  cex = 0.8
  
)

# Close the graphics device and save the image.
dev.off()

# Confirm that the plot was generated.
cat("\nFigure 1 generated:", boxplot_filename, "\n")

# --------------------------------------------------------------
# FIGURE 2: Grouped histogram
# --------------------------------------------------------------

# Define common histogram bin width in hours.
histogram_bin_width <- 0.5

# Calculate an appropriate upper boundary for both histograms.
histogram_upper_limit <- ceiling(
  
  max(
    analysis_data$Avg_Daily_Screen_Time_hr
  ) / histogram_bin_width
  
) * histogram_bin_width

# Define identical bin boundaries for both groups.
histogram_breaks <- seq(
  
  from = 0,
  
  to = histogram_upper_limit,
  
  by = histogram_bin_width
  
)

# Calculate histogram information for the poor sleep group.
poor_sleep_histogram <- hist(
  
  poor_sleep_screen_time,
  
  breaks = histogram_breaks,
  
  plot = FALSE,
  
  include.lowest = TRUE
  
)

# Calculate histogram information for the no poor sleep group.
no_poor_sleep_histogram <- hist(
  
  no_poor_sleep_screen_time,
  
  breaks = histogram_breaks,
  
  plot = FALSE,
  
  include.lowest = TRUE
  
)

# Calculate a shared vertical axis limit.
maximum_histogram_density <- max(
  
  poor_sleep_histogram$density,
  
  no_poor_sleep_histogram$density
  
)

# Define the output filename.
histogram_filename <- file.path(
  visualisation_directory,
  "02_Screen_Time_Histogram.png"
)

# Open the PNG graphics device.
png(
  
  filename = histogram_filename,
  
  width = image_width,
  
  height = image_height,
  
  res = image_resolution
  
)

# Configure the margins.
par(
  mar = c(5, 5, 5, 2)
)

# Plot the poor sleep histogram.
plot(
  
  poor_sleep_histogram,
  
  freq = FALSE,
  
  main = "Distribution of Daily Screen Time by Sleep Status",
  
  xlab = "Average daily screen time (hours)",
  
  ylab = "Probability density (per hour)",
  
  col = adjustcolor(
    poor_sleep_colour,
    alpha.f = 0.55
  ),
  
  border = "white",
  
  xlim = c(
    0,
    histogram_upper_limit
  ),
  
  ylim = c(
    0,
    maximum_histogram_density * 1.20
  )
  
)

# Overlay the histogram for children without recorded poor sleep.
plot(
  
  no_poor_sleep_histogram,
  
  freq = FALSE,
  
  add = TRUE,
  
  col = adjustcolor(
    no_poor_sleep_colour,
    alpha.f = 0.55
  ),
  
  border = "white"
  
)

# Add a vertical line showing the poor sleep group mean.
abline(
  
  v = mean_poor_sleep,
  
  col = poor_sleep_colour,
  
  lwd = 3,
  
  lty = 2
  
)

# Add a vertical line showing the comparison group mean.
abline(
  
  v = mean_no_poor_sleep,
  
  col = no_poor_sleep_colour,
  
  lwd = 3,
  
  lty = 2
  
)

# Add a legend describing the distributions and mean lines.
legend(
  
  "topright",
  
  legend = c(
    "Poor sleep",
    "No poor sleep",
    "Poor sleep mean",
    "No poor sleep mean"
  ),
  
  col = c(
    group_colours,
    group_colours
  ),
  
  pch = c(15, 15, NA, NA),
  
  lty = c(0, 0, 2, 2),
  
  lwd = 2,
  
  bty = "n",
  
  cex = 0.8
  
)

# Save the histogram.
dev.off()

cat("\nFigure 2 generated:", histogram_filename, "\n")

# --------------------------------------------------------------
# FIGURE 3: Normal Q-Q plots
# --------------------------------------------------------------

# Define the output filename.
qqplot_filename <- file.path(
  visualisation_directory,
  "03_Normality_QQ_Plots.png"
)

# Open a wider PNG graphics device for two plots.
png(
  
  filename = qqplot_filename,
  
  width = 3000,
  
  height = 1500,
  
  res = image_resolution
  
)

# Create a layout containing one row and two columns.
par(
  
  mfrow = c(1, 2),
  
  mar = c(5, 5, 4, 2),
  
  oma = c(0, 0, 3, 0)
  
)

# Generate a normal Q-Q plot for the poor sleep group.
qqnorm(
  
  poor_sleep_screen_time,
  
  main = "Poor Sleep Group",
  
  xlab = "Theoretical normal quantiles",
  
  ylab = "Observed screen time (hours)",
  
  col = poor_sleep_colour,
  
  pch = 16,
  
  cex = 0.4
  
)

# Add the theoretical normal reference line.
qqline(
  
  poor_sleep_screen_time,
  
  col = "black",
  
  lwd = 2,
  
  lty = 2
  
)

# Add a legend.
legend(
  
  "topleft",
  
  legend = c(
    "Observed values",
    "Normal reference"
  ),
  
  col = c(
    poor_sleep_colour,
    "black"
  ),
  
  pch = c(16, NA),
  
  lty = c(0, 2),
  
  bty = "n",
  
  cex = 0.7
  
)

# Generate a normal Q-Q plot for the no poor sleep group.
qqnorm(
  
  no_poor_sleep_screen_time,
  
  main = "No Poor Sleep Group",
  
  xlab = "Theoretical normal quantiles",
  
  ylab = "Observed screen time (hours)",
  
  col = no_poor_sleep_colour,
  
  pch = 16,
  
  cex = 0.4
  
)

# Add the theoretical normal reference line.
qqline(
  
  no_poor_sleep_screen_time,
  
  col = "black",
  
  lwd = 2,
  
  lty = 2
  
)

# Add a legend.
legend(
  
  "topleft",
  
  legend = c(
    "Observed values",
    "Normal reference"
  ),
  
  col = c(
    no_poor_sleep_colour,
    "black"
  ),
  
  pch = c(16, NA),
  
  lty = c(0, 2),
  
  bty = "n",
  
  cex = 0.7
  
)

# Add a shared title above both plots.
mtext(
  
  "Normal Q-Q Plots of Daily Screen Time",
  
  outer = TRUE,
  
  cex = 1.3,
  
  font = 2
  
)

# Save both plots into the same PNG file.
dev.off()

cat("\nFigure 3 generated:", qqplot_filename, "\n")

# --------------------------------------------------------------
# Calculate confidence intervals for individual group means.
# --------------------------------------------------------------

calculate_mean_confidence_interval <- function(
    values,
    conf_level = 0.95
) {
  
  # Calculate sample size.
  sample_size <- length(values)
  
  # Calculate the group mean.
  sample_mean <- mean(values)
  
  # Calculate the group standard deviation.
  sample_sd <- sd(values)
  
  # Calculate standard error.
  standard_error <- sample_sd / sqrt(sample_size)
  
  # Calculate the critical t-value.
  critical_t_value <- qt(
    
    p = (1 + conf_level) / 2,
    
    df = sample_size - 1
    
  )
  
  # Calculate margin of error.
  margin_of_error <- critical_t_value * standard_error
  
  # Calculate the lower confidence limit.
  lower_limit <- sample_mean - margin_of_error
  
  # Calculate the upper confidence limit.
  upper_limit <- sample_mean + margin_of_error
  
  # Return the calculated information.
  return(
    
    data.frame(
      
      Mean = sample_mean,
      
      Lower_CI = lower_limit,
      
      Upper_CI = upper_limit
      
    )
    
  )
  
}

# Calculate the confidence interval for the poor sleep group.
poor_sleep_ci <- calculate_mean_confidence_interval(
  poor_sleep_screen_time,
  confidence_level
)

# Calculate the confidence interval for the comparison group.
no_poor_sleep_ci <- calculate_mean_confidence_interval(
  no_poor_sleep_screen_time,
  confidence_level
)

# Combine the confidence interval information.
mean_comparison_data <- rbind(
  
  data.frame(
    Sleep_Status = "Poor sleep",
    poor_sleep_ci
  ),
  
  data.frame(
    Sleep_Status = "No poor sleep",
    no_poor_sleep_ci
  )
  
)

cat("\nGroup mean confidence intervals:\n")
print(mean_comparison_data)

# --------------------------------------------------------------
# FIGURE 4: Group mean comparison with 95% confidence intervals
# --------------------------------------------------------------

# Define the output filename.
mean_comparison_filename <- file.path(
  
  visualisation_directory,
  
  "04_Mean_Screen_Time_Comparison.png"
  
)

# Open a PNG graphics device.
png(
  
  filename = mean_comparison_filename,
  
  width = image_width,
  
  height = image_height,
  
  res = image_resolution
  
)

# Configure the margins.
par(
  mar = c(5, 5, 5, 2)
)

# Define horizontal positions for the two groups.
group_positions <- c(1, 2)

# Generate the main plot containing both group means.
plot(
  
  x = group_positions,
  
  y = mean_comparison_data$Mean,
  
  main = "Mean Daily Screen Time with 95% Confidence Intervals",
  
  xlab = "Recorded sleep status",
  
  ylab = "Mean daily screen time (hours)",
  
  xlim = c(0.5, 2.5),
  
  ylim = c(
    0,
    max(mean_comparison_data$Upper_CI) + 0.7
  ),
  
  xaxt = "n",
  
  pch = 19,
  
  cex = 2,
  
  col = group_colours
  
)

# Add descriptive horizontal axis labels.
axis(
  
  side = 1,
  
  at = group_positions,
  
  labels = group_labels
  
)

# Add light horizontal reference gridlines.
abline(
  
  h = seq(0, 6, by = 1),
  
  col = "grey85",
  
  lty = 3
  
)

# Add vertical confidence interval error bars.
arrows(
  
  x0 = group_positions,
  
  y0 = mean_comparison_data$Lower_CI,
  
  x1 = group_positions,
  
  y1 = mean_comparison_data$Upper_CI,
  
  angle = 90,
  
  code = 3,
  
  length = 0.10,
  
  lwd = 3,
  
  col = group_colours
  
)

# Add the numerical group means above each point.
text(
  
  x = group_positions,
  
  y = mean_comparison_data$Upper_CI + 0.2,
  
  labels = paste0(
    round(mean_comparison_data$Mean, 2),
    " hours"
  ),
  
  cex = 1
  
)

# Add a legend.
legend(
  
  "bottomright",
  
  legend = c(
    "Poor sleep mean",
    "No poor sleep mean",
    "95% confidence interval"
  ),
  
  col = c(
    group_colours,
    "black"
  ),
  
  pch = c(19, 19, NA),
  
  lty = c(0, 0, 1),
  
  bty = "n",
  
  cex = 0.8
  
)

# Save the mean comparison figure.
dev.off()

cat(
  "\nFigure 4 generated:",
  mean_comparison_filename,
  "\n"
)

# --------------------------------------------------------------
# Identify potential outliers using the IQR method.
# --------------------------------------------------------------

identify_outliers <- function(values) {
  
  # Calculate the first quartile.
  q1 <- quantile(
    values,
    0.25,
    names = FALSE
  )
  
  # Calculate the third quartile.
  q3 <- quantile(
    values,
    0.75,
    names = FALSE
  )
  
  # Calculate the interquartile range.
  iqr_value <- q3 - q1
  
  # Calculate lower and upper outlier boundaries.
  lower_boundary <- q1 - (1.5 * iqr_value)
  
  upper_boundary <- q3 + (1.5 * iqr_value)
  
  # Identify values outside the boundaries.
  outlier_values <- values[
    values < lower_boundary |
      values > upper_boundary
  ]
  
  # Return a summary of the potential outliers.
  return(
    
    data.frame(
      
      Lower_Boundary = lower_boundary,
      
      Upper_Boundary = upper_boundary,
      
      Potential_Outliers = length(outlier_values),
      
      Outlier_Percentage = (
        length(outlier_values) / length(values)
      ) * 100
      
    )
    
  )
  
}

# Calculate potential outliers for both groups.
poor_sleep_outliers <- identify_outliers(
  poor_sleep_screen_time
)

no_poor_sleep_outliers <- identify_outliers(
  no_poor_sleep_screen_time
)

# Combine the outlier assessment results.
outlier_summary <- rbind(
  
  data.frame(
    Sleep_Status = "Poor sleep",
    poor_sleep_outliers
  ),
  
  data.frame(
    Sleep_Status = "No poor sleep",
    no_poor_sleep_outliers
  )
  
)

cat("\nPotential outlier assessment:\n")
print(outlier_summary, row.names = FALSE)

# --------------------------------------------------------------
# Assess the assumptions relevant to Welch's t-test.
# --------------------------------------------------------------

cat("\nStatistical assumption assessment:\n")

# Assumption 1: Numerical dependent variable.
cat(
  
  "Numerical dependent variable:",
  
  is.numeric(
    analysis_data$Avg_Daily_Screen_Time_hr
  ),
  
  "\n"
  
)

# Assumption 2: Two non-overlapping comparison groups.
cat(
  
  "Number of sleep status groups:",
  
  nlevels(analysis_data$Sleep_Status),
  
  "\n"
  
)

# Assumption 3: Independence.
# Independence cannot be established through the CSV alone.
cat(
  
  "Independence: assumed but cannot be verified",
  
  "without participant and sampling documentation.\n"
  
)

# Assumption 4: Distribution of the sample means.
# Large group sample sizes support approximate normality
# of the sampling distributions under suitable conditions.
cat("\nGroup sample sizes:\n")
print(table(analysis_data$Sleep_Status))

# Assumption 5: Comparison of group variances.
# Welch's t-test does not require equal population variances.
variance_poor_sleep <- var(
  poor_sleep_screen_time
)

variance_no_poor_sleep <- var(
  no_poor_sleep_screen_time
)

# Display sample variances.
cat(
  
  "\nPoor sleep group variance:",
  
  round(variance_poor_sleep, 4),
  
  "\n"
  
)

cat(
  
  "No poor sleep group variance:",
  
  round(variance_no_poor_sleep, 4),
  
  "\n"
  
)

# Calculate the ratio of the larger variance to the smaller.
variance_ratio <- max(
  
  variance_poor_sleep,
  
  variance_no_poor_sleep
  
) / min(
  
  variance_poor_sleep,
  
  variance_no_poor_sleep
  
)

cat(
  
  "Larger-to-smaller sample variance ratio:",
  
  round(variance_ratio, 4),
  
  "\n"
  
)

cat("\nVisualisation and assumption assessment completed.\n")

# ==============================================================
# SECTION 6: INFERENTIAL STATISTICAL ANALYSIS
# ==============================================================

cat("\n")
cat("====================================================\n")
cat("SECTION 6: HYPOTHESIS TESTING\n")
cat("====================================================\n")

# Display the research question.
cat("\nResearch question:\n")

cat(
  
  "Is there a statistically significant difference in mean",
  
  "daily screen time between children with and without",
  
  "recorded poor sleep?\n"
  
)

# Display the null hypothesis.
cat("\nNull hypothesis (H0):\n")

cat(
  
  "Mean daily screen time is equal between the two groups.\n"
  
)

# Display the alternative hypothesis.
cat("\nAlternative hypothesis (H1):\n")

cat(
  
  "Mean daily screen time differs between the two groups.\n"
  
)

# Display the selected test.
cat("\nStatistical test: Welch's independent samples t-test\n")

# Display the type of alternative hypothesis.
cat("Alternative hypothesis: Two-sided\n")

# Display the significance and confidence levels.
cat("Significance level:", alpha, "\n")

cat(
  "Confidence level:",
  confidence_level * 100,
  "%\n"
)

# --------------------------------------------------------------
# Perform the primary statistical hypothesis test.
# --------------------------------------------------------------

welch_test_result <- t.test(
  
  # First independent sample.
  x = poor_sleep_screen_time,
  
  # Second independent sample.
  y = no_poor_sleep_screen_time,
  
  # Test for a difference in either direction.
  alternative = "two.sided",
  
  # Hypothesised difference under the null hypothesis.
  mu = 0,
  
  # The samples are independent, not paired.
  paired = FALSE,
  
  # Do not assume equal population variances.
  var.equal = FALSE,
  
  # Calculate a 95% confidence interval.
  conf.level = confidence_level
  
)

# Display the complete R statistical test output.
cat("\nWelch's independent samples t-test results:\n")

print(welch_test_result)

# --------------------------------------------------------------
# Extract the individual components of Welch's t-test.
# --------------------------------------------------------------

# Extract the calculated t-statistic.
t_statistic <- as.numeric(
  welch_test_result$statistic
)

# Extract the Welch-Satterthwaite degrees of freedom.
degrees_of_freedom <- as.numeric(
  welch_test_result$parameter
)

# Extract the calculated p-value.
p_value <- welch_test_result$p.value

# Extract the lower confidence interval boundary.
confidence_interval_lower <- welch_test_result$conf.int[1]

# Extract the upper confidence interval boundary.
confidence_interval_upper <- welch_test_result$conf.int[2]

# Extract the estimated mean for the poor sleep group.
estimated_mean_poor_sleep <- as.numeric(
  welch_test_result$estimate[1]
)

# Extract the estimated mean for the comparison group.
estimated_mean_no_poor_sleep <- as.numeric(
  welch_test_result$estimate[2]
)

# Calculate the difference between estimated group means.
estimated_mean_difference <- (
  
  estimated_mean_poor_sleep -
    
    estimated_mean_no_poor_sleep
  
)

# Display the extracted statistics.
cat("\nExtracted statistical test results:\n")

cat(
  "t-statistic:",
  round(t_statistic, 4),
  "\n"
)

cat(
  "Degrees of freedom:",
  round(degrees_of_freedom, 4),
  "\n"
)

# Display the exact computed p-value in scientific notation.
cat(
  
  "p-value:",
  
  format(
    p_value,
    scientific = TRUE,
    digits = 8
  ),
  
  "\n"
  
)

cat(
  
  "Mean difference:",
  
  round(estimated_mean_difference, 4),
  
  "hours\n"
  
)

cat(
  
  "95% confidence interval:",
  
  "[",
  
  round(confidence_interval_lower, 4),
  
  ",",
  
  round(confidence_interval_upper, 4),
  
  "] hours\n"
  
)

# --------------------------------------------------------------
# Independently verify Welch's t-test calculations.
# --------------------------------------------------------------

# Calculate the variance of the first group mean.
variance_of_mean_poor_sleep <- (
  
  variance_poor_sleep / n_poor_sleep
  
)

# Calculate the variance of the second group mean.
variance_of_mean_no_poor_sleep <- (
  
  variance_no_poor_sleep / n_no_poor_sleep
  
)

# Calculate the standard error of the difference.
standard_error_difference <- sqrt(
  
  variance_of_mean_poor_sleep +
    
    variance_of_mean_no_poor_sleep
  
)

# Calculate Welch's t-statistic manually.
manual_t_statistic <- (
  
  mean_poor_sleep - mean_no_poor_sleep
  
) / standard_error_difference

# Calculate the numerator of the degrees-of-freedom formula.
df_numerator <- (
  
  variance_of_mean_poor_sleep +
    
    variance_of_mean_no_poor_sleep
  
)^2

# Calculate the denominator of the degrees-of-freedom formula.
df_denominator <- (
  
  variance_of_mean_poor_sleep^2 /
    
    (n_poor_sleep - 1)
  
) + (
  
  variance_of_mean_no_poor_sleep^2 /
    
    (n_no_poor_sleep - 1)
  
)

# Calculate Welch-Satterthwaite degrees of freedom.
manual_degrees_of_freedom <- (
  
  df_numerator / df_denominator
  
)

# Calculate the two-tailed p-value manually.
manual_p_value <- 2 * pt(
  
  q = -abs(manual_t_statistic),
  
  df = manual_degrees_of_freedom
  
)

# Display the independently calculated results.
cat("\nManual statistical verification:\n")

cat(
  
  "Manually calculated t-statistic:",
  
  round(manual_t_statistic, 6),
  
  "\n"
  
)

cat(
  
  "Manually calculated degrees of freedom:",
  
  round(manual_degrees_of_freedom, 6),
  
  "\n"
  
)

cat(
  
  "Manually calculated p-value:",
  
  format(
    manual_p_value,
    scientific = TRUE,
    digits = 8
  ),
  
  "\n"
  
)

# Verify that manual and built-in results agree.
stopifnot(
  
  isTRUE(
    
    all.equal(
      manual_t_statistic,
      t_statistic
    )
    
  ),
  
  isTRUE(
    
    all.equal(
      manual_degrees_of_freedom,
      degrees_of_freedom
    )
    
  ),
  
  isTRUE(
    
    all.equal(
      log(manual_p_value),
      log(p_value)
    )
    
  )
  
)

cat("\nManual verification passed successfully.\n")

# --------------------------------------------------------------
# Determine whether the null hypothesis should be rejected.
# --------------------------------------------------------------

cat("\nHypothesis testing decision:\n")

# Compare the calculated p-value with alpha.
if (p_value < alpha) {
  
  hypothesis_decision <- "Reject H0"
  
  cat("The p-value is less than the significance level.\n")
  
  cat("Decision: Reject the null hypothesis.\n")
  
  cat(
    
    "There is a statistically significant difference in",
    
    "mean daily screen time between the two groups.\n"
    
  )
  
} else {
  
  hypothesis_decision <- "Do not reject H0"
  
  cat(
    
    "The p-value is greater than or equal to",
    
    "the significance level.\n"
    
  )
  
  cat("Decision: Do not reject the null hypothesis.\n")
  
  cat(
    
    "There is insufficient statistical evidence to",
    
    "conclude that the group means differ.\n"
    
  )
  
}

# --------------------------------------------------------------
# Calculate the standardised effect size using Cohen's d.
# --------------------------------------------------------------

calculate_cohens_d <- function(group_one, group_two) {
  
  # Calculate the sample sizes.
  n1 <- length(group_one)
  
  n2 <- length(group_two)
  
  # Calculate the group means.
  mean1 <- mean(group_one)
  
  mean2 <- mean(group_two)
  
  # Calculate the group variances.
  variance1 <- var(group_one)
  
  variance2 <- var(group_two)
  
  # Calculate the weighted pooled variance.
  pooled_variance <- (
    
    ((n1 - 1) * variance1) +
      
      ((n2 - 1) * variance2)
    
  ) / (n1 + n2 - 2)
  
  # Calculate the pooled standard deviation.
  pooled_standard_deviation <- sqrt(
    pooled_variance
  )
  
  # Prevent division by zero.
  if (pooled_standard_deviation == 0) {
    return(NA_real_)
  }
  
  # Calculate Cohen's d.
  effect_size <- (
    
    mean1 - mean2
    
  ) / pooled_standard_deviation
  
  # Return the standardised effect size.
  return(effect_size)
  
}

# Calculate the primary effect size.
cohens_d <- calculate_cohens_d(
  
  poor_sleep_screen_time,
  
  no_poor_sleep_screen_time
  
)

# Display the effect size.
cat("\nEffect size assessment:\n")

cat(
  "Cohen's d:",
  round(cohens_d, 4),
  "\n"
)

# --------------------------------------------------------------
# Interpret Cohen's d using conventional reference thresholds.
# --------------------------------------------------------------

# Use the absolute value to classify effect magnitude.
absolute_effect_size <- abs(cohens_d)

# Classify the effect size.
if (is.na(absolute_effect_size)) {
  
  effect_size_interpretation <- "Undefined"
  
} else if (absolute_effect_size < 0.20) {
  
  effect_size_interpretation <- "Negligible"
  
} else if (absolute_effect_size < 0.50) {
  
  effect_size_interpretation <- "Small"
  
} else if (absolute_effect_size < 0.80) {
  
  effect_size_interpretation <- "Medium"
  
} else {
  
  effect_size_interpretation <- "Large"
  
}

# Display the effect size classification.
cat(
  
  "Conventional effect size classification:",
  
  effect_size_interpretation,
  
  "\n"
  
)

# --------------------------------------------------------------
# Create a structured table containing hypothesis test results.
# --------------------------------------------------------------

statistical_test_summary <- data.frame(
  
  Statistical_Test = "Welch Two Sample t-test",
  
  Alternative_Hypothesis = "Two-sided",
  
  Sample_Size_Poor_Sleep = n_poor_sleep,
  
  Sample_Size_No_Poor_Sleep = n_no_poor_sleep,
  
  Mean_Poor_Sleep = estimated_mean_poor_sleep,
  
  Mean_No_Poor_Sleep = estimated_mean_no_poor_sleep,
  
  Mean_Difference_Hours = estimated_mean_difference,
  
  Mean_Difference_Minutes = estimated_mean_difference * 60,
  
  Standard_Error = standard_error_difference,
  
  T_Statistic = t_statistic,
  
  Degrees_Of_Freedom = degrees_of_freedom,
  
  P_Value = p_value,
  
  Significance_Level = alpha,
  
  Confidence_Level = confidence_level,
  
  Lower_Confidence_Interval = confidence_interval_lower,
  
  Upper_Confidence_Interval = confidence_interval_upper,
  
  Cohens_D = cohens_d,
  
  Effect_Size_Classification = effect_size_interpretation,
  
  Hypothesis_Decision = hypothesis_decision
  
)

# Display the complete statistical results table.
cat("\nComplete statistical test summary:\n")

print(
  statistical_test_summary,
  row.names = FALSE
)

# Export the results as a CSV file.
write.csv(
  
  statistical_test_summary,
  
  file = file.path(
    
    results_directory,
    
    "03_Welch_T_Test_Results.csv"
    
  ),
  
  row.names = FALSE
  
)

cat("\nInferential statistical analysis completed.\n")

# ==============================================================
# SECTION 7: SENSITIVITY ANALYSIS
# ==============================================================

cat("\n")
cat("====================================================\n")
cat("SECTION 7: SENSITIVITY ANALYSIS\n")
cat("====================================================\n")

# Create a separate dataset containing unique observations.
# This does not modify the primary analytical dataset.
sensitivity_data <- unique(
  analysis_data
)

# Calculate the original sample size.
original_sample_size <- nrow(
  analysis_data
)

# Calculate the sensitivity analysis sample size.
sensitivity_sample_size <- nrow(
  sensitivity_data
)

# Calculate the number of identical rows excluded.
excluded_records <- (
  
  original_sample_size -
    
    sensitivity_sample_size
  
)

# Display the sensitivity analysis sample sizes.
cat(
  
  "\nOriginal sample size:",
  
  original_sample_size,
  
  "\n"
  
)

cat(
  
  "Sensitivity analysis sample size:",
  
  sensitivity_sample_size,
  
  "\n"
  
)

cat(
  
  "Identical rows excluded:",
  
  excluded_records,
  
  "\n"
  
)


# --------------------------------------------------------------
# Extract screen time observations after excluding identical rows.
# --------------------------------------------------------------

sensitivity_poor_sleep <- sensitivity_data$Avg_Daily_Screen_Time_hr[
  sensitivity_data$Sleep_Status == "Poor sleep"
]

sensitivity_no_poor_sleep <- sensitivity_data$Avg_Daily_Screen_Time_hr[
  sensitivity_data$Sleep_Status == "No poor sleep"
]

# Calculate updated sample sizes.
sensitivity_n_poor_sleep <- length(
  sensitivity_poor_sleep
)

sensitivity_n_no_poor_sleep <- length(
  sensitivity_no_poor_sleep
)

# Display updated group sample sizes.
cat(
  
  "\nSensitivity analysis - Poor sleep group:",
  
  sensitivity_n_poor_sleep,
  
  "\n"
  
)

cat(
  
  "Sensitivity analysis - No poor sleep group:",
  
  sensitivity_n_no_poor_sleep,
  
  "\n"
  
)

# --------------------------------------------------------------
# Repeat the statistical test using unique observations only.
# --------------------------------------------------------------

sensitivity_test_result <- t.test(
  
  x = sensitivity_poor_sleep,
  
  y = sensitivity_no_poor_sleep,
  
  alternative = "two.sided",
  
  mu = 0,
  
  paired = FALSE,
  
  var.equal = FALSE,
  
  conf.level = confidence_level
  
)

# Display the sensitivity analysis test output.
cat("\nSensitivity analysis Welch's t-test:\n")

print(sensitivity_test_result)

# Extract the sensitivity analysis p-value.
sensitivity_p_value <- sensitivity_test_result$p.value

# Calculate the updated mean difference.
sensitivity_mean_difference <- (
  
  mean(sensitivity_poor_sleep) -
    
    mean(sensitivity_no_poor_sleep)
  
)

# Calculate the updated standardised effect size.
sensitivity_cohens_d <- calculate_cohens_d(
  
  sensitivity_poor_sleep,
  
  sensitivity_no_poor_sleep
  
)

# Determine the sensitivity analysis hypothesis decision.
if (sensitivity_p_value < alpha) {
  
  sensitivity_decision <- "Reject H0"
  
} else {
  
  sensitivity_decision <- "Do not reject H0"
  
}

cat(
  
  "\nSensitivity analysis decision:",
  
  sensitivity_decision,
  
  "\n"
  
)

# --------------------------------------------------------------
# Compare results before and after excluding identical rows.
# --------------------------------------------------------------

sensitivity_comparison_table <- data.frame(
  
  Analysis_Type = c(
    
    "Primary analysis",
    
    "Sensitivity analysis"
    
  ),
  
  Total_Observations = c(
    
    original_sample_size,
    
    sensitivity_sample_size
    
  ),
  
  Poor_Sleep_Sample_Size = c(
    
    n_poor_sleep,
    
    sensitivity_n_poor_sleep
    
  ),
  
  No_Poor_Sleep_Sample_Size = c(
    
    n_no_poor_sleep,
    
    sensitivity_n_no_poor_sleep
    
  ),
  
  Mean_Difference_Hours = c(
    
    estimated_mean_difference,
    
    sensitivity_mean_difference
    
  ),
  
  T_Statistic = c(
    
    t_statistic,
    
    as.numeric(
      sensitivity_test_result$statistic
    )
    
  ),
  
  Degrees_Of_Freedom = c(
    
    degrees_of_freedom,
    
    as.numeric(
      sensitivity_test_result$parameter
    )
    
  ),
  
  P_Value = c(
    
    p_value,
    
    sensitivity_p_value
    
  ),
  
  Lower_Confidence_Interval = c(
    
    confidence_interval_lower,
    
    sensitivity_test_result$conf.int[1]
    
  ),
  
  Upper_Confidence_Interval = c(
    
    confidence_interval_upper,
    
    sensitivity_test_result$conf.int[2]
    
  ),
  
  Cohens_D = c(
    
    cohens_d,
    
    sensitivity_cohens_d
    
  ),
  
  Hypothesis_Decision = c(
    
    hypothesis_decision,
    
    sensitivity_decision
    
  )
  
)

# Display the combined sensitivity analysis results.
cat("\nPrimary and sensitivity analysis comparison:\n")

print(
  
  sensitivity_comparison_table,
  
  row.names = FALSE
  
)

# Export the sensitivity analysis results.
write.csv(
  
  sensitivity_comparison_table,
  
  file = file.path(
    
    results_directory,
    
    "04_Sensitivity_Analysis.csv"
    
  ),
  
  row.names = FALSE
  
)

# --------------------------------------------------------------
# Determine whether the hypothesis testing decision changes.
# --------------------------------------------------------------

cat("\nRobustness assessment:\n")

# Compare the decisions of both statistical tests.
if (hypothesis_decision == sensitivity_decision) {
  
  cat(
    
    "The hypothesis testing decision remains unchanged",
    
    "after excluding identical observations.\n"
    
  )
  
  cat(
    
    "The statistical conclusion is robust to this",
    
    "specific preprocessing decision.\n"
    
  )
  
} else {
  
  cat(
    
    "The hypothesis testing decision changes after",
    
    "excluding identical observations.\n"
    
  )
  
  cat(
    
    "The influence of identical observations requires",
    
    "further investigation.\n"
    
  )
  
}

# Calculate the absolute change in the estimated mean difference.
absolute_mean_difference_change <- abs(
  
  estimated_mean_difference -
    
    sensitivity_mean_difference
  
)

# Display the change in the estimated difference.
cat(
  
  "\nAbsolute change in mean difference:",
  
  round(absolute_mean_difference_change, 4),
  
  "hours\n"
  
)

# Convert the change to minutes.
cat(
  
  "Absolute change in mean difference:",
  
  round(absolute_mean_difference_change * 60, 2),
  
  "minutes\n"
  
)

cat("\nSensitivity analysis completed successfully.\n")

# ==============================================================
# SECTION 8: FINAL PROJECT SUMMARY
# ==============================================================

cat("\n")
cat("====================================================\n")
cat("FINAL PROJECT SUMMARY\n")
cat("====================================================\n")

# Display the total number of observations.
cat(
  
  "\nTotal observations analysed:",
  
  nrow(analysis_data),
  
  "\n"
  
)

# Display the group sample sizes.
cat(
  
  "Poor sleep group sample size:",
  
  n_poor_sleep,
  
  "\n"
  
)

cat(
  
  "No poor sleep group sample size:",
  
  n_no_poor_sleep,
  
  "\n"
  
)

# Display the estimated group means.
cat(
  
  "\nMean screen time - Poor sleep:",
  
  round(mean_poor_sleep, 4),
  
  "hours\n"
  
)

cat(
  
  "Mean screen time - No poor sleep:",
  
  round(mean_no_poor_sleep, 4),
  
  "hours\n"
  
)

# Display the difference between the group means.
cat(
  
  "Mean difference:",
  
  round(mean_difference_hours, 4),
  
  "hours\n"
  
)

cat(
  
  "Mean difference:",
  
  round(mean_difference_minutes, 2),
  
  "minutes\n"
  
)

# Display the main statistical test results.
cat(
  
  "\nWelch t-statistic:",
  
  round(t_statistic, 4),
  
  "\n"
  
)

cat(
  
  "Degrees of freedom:",
  
  round(degrees_of_freedom, 4),
  
  "\n"
  
)

cat(
  
  "p-value:",
  
  format(
    p_value,
    scientific = TRUE,
    digits = 8
  ),
  
  "\n"
  
)

cat(
  
  "95% confidence interval:",
  
  round(confidence_interval_lower, 4),
  
  "to",
  
  round(confidence_interval_upper, 4),
  
  "hours\n"
  
)

# Display the effect size.
cat(
  
  "Cohen's d:",
  
  round(cohens_d, 4),
  
  "\n"
  
)

cat(
  
  "Effect size classification:",
  
  effect_size_interpretation,
  
  "\n"
  
)

# Display the final hypothesis decision.
cat(
  
  "\nFinal hypothesis decision:",
  
  hypothesis_decision,
  
  "\n"
  
)

# Display the sensitivity analysis decision.
cat(
  
  "Sensitivity analysis decision:",
  
  sensitivity_decision,
  
  "\n"
  
)

# --------------------------------------------------------------
# Verify that the expected output files exist.
# --------------------------------------------------------------

expected_output_files <- c(
  
  file.path(
    results_directory,
    "01_Data_Quality_Summary.csv"
  ),
  
  file.path(
    results_directory,
    "02_Descriptive_Statistics.csv"
  ),
  
  file.path(
    results_directory,
    "03_Welch_T_Test_Results.csv"
  ),
  
  file.path(
    results_directory,
    "04_Sensitivity_Analysis.csv"
  ),
  
  file.path(
    visualisation_directory,
    "01_Screen_Time_Boxplot.png"
  ),
  
  file.path(
    visualisation_directory,
    "02_Screen_Time_Histogram.png"
  ),
  
  file.path(
    visualisation_directory,
    "03_Normality_QQ_Plots.png"
  ),
  
  file.path(
    visualisation_directory,
    "04_Mean_Screen_Time_Comparison.png"
  )
  
)

# Check whether each expected file exists.
output_verification <- data.frame(
  
  Output_File = expected_output_files,
  
  File_Generated = file.exists(
    expected_output_files
  )
  
)

# Display output verification results.
cat("\nOutput file verification:\n")

print(
  
  output_verification,
  
  row.names = FALSE
  
)

# Stop execution if any expected output is missing.
if (!all(output_verification$File_Generated)) {
  
  stop(
    
    "One or more expected output files were not generated."
    
  )
  
}

cat("\nAll expected output files are available.\n")
