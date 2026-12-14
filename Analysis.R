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
