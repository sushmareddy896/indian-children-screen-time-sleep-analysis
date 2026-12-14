
# ==============================================================
# PROJECT: Indian Children's Screen Time and Sleep Analysis
# MODULE: 7COM1079
# FILE: Analysis.R
# DATASET: Indian_Kids_Screen_Time.csv
#
# Research Question:
# Is there a statistically significant difference in mean daily
# screen time between Indian children aged 8-18 years with
# and without recorded poor sleep?
#
# H0: Mean daily screen time is equal between both groups.
# H1: Mean daily screen time differs between both groups.
#
# Statistical Method: Welch's independent samples t-test
# ==============================================================


# ==============================================================
# SECTION 1: PROJECT INITIALISATION AND DATA IMPORT
# ==============================================================

options(digits = 6, width = 120)

alpha <- 0.05
confidence_level <- 0.95

dataset_filename <- "Indian_Kids_Screen_Time.csv"
results_directory <- "Results"
visualisation_directory <- "Visualisations"

# Create output directories.
dir.create(results_directory, showWarnings = FALSE)
dir.create(visualisation_directory, showWarnings = FALSE)

# Import the original dataset, preserving "None" as a valid value.
if (!file.exists(dataset_filename)) {
  stop("Dataset not found. Check the working directory.")
}

screen_time_data <- read.csv(
  dataset_filename,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA"),
  strip.white = TRUE
)

cat("\nSECTION 1: DATA IMPORT\n")

cat("Total observations:", nrow(screen_time_data), "\n")
cat("Total variables:", ncol(screen_time_data), "\n")

print(head(screen_time_data))
str(screen_time_data)


# ==============================================================
# SECTION 2: DATA QUALITY ASSESSMENT
# ==============================================================

cat("\nSECTION 2: DATA QUALITY ASSESSMENT\n")

# Validate variables required for the research question.
required_variables <- c(
  "Age",
  "Avg_Daily_Screen_Time_hr",
  "Health_Impacts"
)

if (!all(required_variables %in% names(screen_time_data))) {
  stop("Required dataset variables are missing.")
}

if (nrow(screen_time_data) == 0 ||
    !is.numeric(screen_time_data$Age) ||
    !is.numeric(screen_time_data$Avg_Daily_Screen_Time_hr)) {
  stop("Invalid dataset structure.")
}

# Assess missing values and identical observations.
missing_values <- colSums(is.na(screen_time_data))
duplicate_count <- sum(duplicated(screen_time_data))

invalid_age_count <- sum(
  screen_time_data$Age < 8 |
    screen_time_data$Age > 18 |
    !is.finite(screen_time_data$Age),
  na.rm = TRUE
)

invalid_screen_time_count <- sum(
  screen_time_data$Avg_Daily_Screen_Time_hr < 0 |
    screen_time_data$Avg_Daily_Screen_Time_hr > 24 |
    !is.finite(screen_time_data$Avg_Daily_Screen_Time_hr),
  na.rm = TRUE
)

print(missing_values)
print(summary(screen_time_data))

# Summarise data quality.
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
    nrow(screen_time_data),
    ncol(screen_time_data),
    sum(missing_values),
    sum(!complete.cases(screen_time_data)),
    duplicate_count,
    invalid_age_count,
    invalid_screen_time_count
  )
)

print(data_quality_summary, row.names = FALSE)

write.csv(
  data_quality_summary,
  file.path(results_directory, "01_Data_Quality_Summary.csv"),
  row.names = FALSE
)

# Stop if essential analytical variables contain invalid data.
if (anyNA(screen_time_data[, required_variables]) ||
    invalid_age_count > 0 ||
    invalid_screen_time_count > 0) {
  stop("Missing or invalid analytical values require investigation.")
}


# ==============================================================
# SECTION 3: DATA PREPROCESSING
# ==============================================================

cat("\nSECTION 3: DATA PREPROCESSING\n")

analysis_data <- screen_time_data

# Convert available categorical variables into factors.
categorical_variables <- intersect(
  c(
    "Gender",
    "Primary_Device",
    "Urban_or_Rural",
    "Exceeded_Recommended_Limit"
  ),
  names(analysis_data)
)

analysis_data[categorical_variables] <- lapply(
  analysis_data[categorical_variables],
  factor
)

# Separate multiple health impacts and identify exact matches.
health_impact_list <- strsplit(
  tolower(trimws(analysis_data$Health_Impacts)),
  split = ",",
  fixed = TRUE
)

health_impact_list <- lapply(health_impact_list, trimws)

analysis_data$Poor_Sleep <- as.integer(
  vapply(
    health_impact_list,
    function(impacts) "poor sleep" %in% impacts,
    logical(1)
  )
)

# Create two mutually exclusive sleep status groups.
group_labels <- c("Poor sleep", "No poor sleep")

analysis_data$Sleep_Status <- factor(
  ifelse(
    analysis_data$Poor_Sleep == 1,
    "Poor sleep",
    "No poor sleep"
  ),
  levels = group_labels
)

# Examine group frequencies and percentages.
sleep_status_frequency <- table(analysis_data$Sleep_Status)

sleep_status_summary <- data.frame(
  Sleep_Status = names(sleep_status_frequency),
  Frequency = as.integer(sleep_status_frequency),
  Percentage = round(
    as.numeric(prop.table(sleep_status_frequency)) * 100,
    2
  )
)

print(sleep_status_summary, row.names = FALSE)

# Verify classification against original health impact responses.
print(
  table(
    analysis_data$Health_Impacts,
    analysis_data$Sleep_Status
  )
)

# Extract screen time values for both comparison groups.
poor_sleep <- analysis_data$Avg_Daily_Screen_Time_hr[
  analysis_data$Sleep_Status == "Poor sleep"
]

no_poor_sleep <- analysis_data$Avg_Daily_Screen_Time_hr[
  analysis_data$Sleep_Status == "No poor sleep"
]

if (length(poor_sleep) < 2 || length(no_poor_sleep) < 2) {
  stop("Insufficient observations in one or both groups.")
}

screen_time_groups <- list(
  "Poor sleep" = poor_sleep,
  "No poor sleep" = no_poor_sleep
)

group_sizes <- sapply(screen_time_groups, length)
group_means <- sapply(screen_time_groups, mean)
group_variances <- sapply(screen_time_groups, var)


# ==============================================================
# SECTION 4: DESCRIPTIVE STATISTICAL ANALYSIS
# ==============================================================

cat("\nSECTION 4: DESCRIPTIVE STATISTICS\n")

# Calculate descriptive statistics using a reusable function.
descriptive_statistics <- function(values) {
  data.frame(
    Sample_Size = length(values),
    Mean = mean(values),
    Median = median(values),
    Standard_Deviation = sd(values),
    Variance = var(values),
    Minimum = min(values),
    Q1 = quantile(values, 0.25, names = FALSE),
    Q3 = quantile(values, 0.75, names = FALSE),
    Maximum = max(values),
    IQR = IQR(values),
    Standard_Error = sd(values) / sqrt(length(values))
  )
}

# Combine group-specific and overall statistics.
descriptive_statistics_table <- rbind(
  data.frame(
    Sleep_Status = "Poor sleep",
    descriptive_statistics(poor_sleep)
  ),
  data.frame(
    Sleep_Status = "No poor sleep",
    descriptive_statistics(no_poor_sleep)
  ),
  data.frame(
    Sleep_Status = "Overall",
    descriptive_statistics(
      analysis_data$Avg_Daily_Screen_Time_hr
    )
  )
)

print(descriptive_statistics_table, row.names = FALSE)

write.csv(
  descriptive_statistics_table,
  file.path(results_directory, "02_Descriptive_Statistics.csv"),
  row.names = FALSE
)

mean_difference <- mean(poor_sleep) - mean(no_poor_sleep)

cat("\nMean age:", mean(analysis_data$Age), "years\n")
cat("Mean screen time difference:", mean_difference, "hours\n")
cat("Mean screen time difference:", mean_difference * 60, "minutes\n")


# ==============================================================
# SECTION 5: DATA VISUALISATION AND ASSUMPTION ASSESSMENT
# ==============================================================

cat("\nSECTION 5: DATA VISUALISATION\n")

group_colours <- c("#D69243", "#5486B8")

image_width <- 2400
image_height <- 1800
image_resolution <- 300


# --------------------------------------------------------------
# Figure 1: Comparative boxplot
# --------------------------------------------------------------

png(
  file.path(visualisation_directory, "01_Screen_Time_Boxplot.png"),
  width = image_width,
  height = image_height,
  res = image_resolution
)

par(mar = c(5, 5, 4, 2))

boxplot(
  Avg_Daily_Screen_Time_hr ~ Sleep_Status,
  data = analysis_data,
  main = "Daily Screen Time by Poor Sleep Status",
  xlab = "Recorded sleep status",
  ylab = "Average daily screen time (hours)",
  col = group_colours,
  border = "grey30",
  outline = TRUE,
  pch = 16,
  cex = 0.5,
  ylim = c(
    0,
    max(analysis_data$Avg_Daily_Screen_Time_hr) + 1
  ),
  names = paste0(group_labels, " (n = ", group_sizes, ")")
)

points(
  x = 1:2,
  y = group_means,
  pch = 18,
  col = "black",
  cex = 1.8
)

legend(
  "topright",
  legend = c(group_labels, "Group mean"),
  col = c(group_colours, "black"),
  pch = c(15, 15, 18),
  bty = "n",
  cex = 0.8
)

dev.off()


# --------------------------------------------------------------
# Figure 2: Grouped histogram
# --------------------------------------------------------------

# Use identical half-hour intervals for both groups.
histogram_upper_limit <- ceiling(
  max(analysis_data$Avg_Daily_Screen_Time_hr) * 2
) / 2

histogram_breaks <- seq(
  0,
  max(0.5, histogram_upper_limit),
  by = 0.5
)

poor_sleep_histogram <- hist(
  poor_sleep,
  breaks = histogram_breaks,
  include.lowest = TRUE,
  plot = FALSE
)

no_poor_sleep_histogram <- hist(
  no_poor_sleep,
  breaks = histogram_breaks,
  include.lowest = TRUE,
  plot = FALSE
)

maximum_density <- max(
  poor_sleep_histogram$density,
  no_poor_sleep_histogram$density
)

histogram_colours <- adjustcolor(
  group_colours,
  alpha.f = 0.55
)

png(
  file.path(visualisation_directory, "02_Screen_Time_Histogram.png"),
  width = image_width,
  height = image_height,
  res = image_resolution
)

par(mar = c(5, 5, 4, 2))

plot(
  poor_sleep_histogram,
  freq = FALSE,
  main = "Distribution of Daily Screen Time by Sleep Status",
  xlab = "Average daily screen time (hours)",
  ylab = "Probability density (per hour)",
  col = histogram_colours[1],
  border = "white",
  xlim = range(histogram_breaks),
  ylim = c(0, maximum_density * 1.2)
)

plot(
  no_poor_sleep_histogram,
  freq = FALSE,
  add = TRUE,
  col = histogram_colours[2],
  border = "white"
)

abline(
  v = group_means,
  col = group_colours,
  lwd = 2,
  lty = 2
)

legend(
  "topright",
  legend = c(
    group_labels,
    "Poor sleep mean",
    "No poor sleep mean"
  ),
  col = c(histogram_colours, group_colours),
  pch = c(15, 15, NA, NA),
  lty = c(0, 0, 2, 2),
  lwd = 2,
  bty = "n",
  cex = 0.8
)

dev.off()


# --------------------------------------------------------------
# Figure 3: Normal Q-Q plots
# --------------------------------------------------------------

png(
  file.path(visualisation_directory, "03_Normality_QQ_Plots.png"),
  width = 3000,
  height = 1500,
  res = image_resolution
)

par(
  mfrow = c(1, 2),
  mar = c(5, 5, 4, 2),
  oma = c(0, 0, 3, 0)
)

for (i in seq_along(screen_time_groups)) {
  
  values <- screen_time_groups[[i]]
  
  qqnorm(
    values,
    main = group_labels[i],
    xlab = "Theoretical normal quantiles",
    ylab = "Observed screen time (hours)",
    col = group_colours[i],
    pch = 16,
    cex = 0.4
  )
  
  qqline(
    values,
    col = "black",
    lwd = 2,
    lty = 2
  )
  
  legend(
    "topleft",
    legend = c("Observed values", "Normal reference"),
    col = c(group_colours[i], "black"),
    pch = c(16, NA),
    lty = c(0, 2),
    bty = "n",
    cex = 0.7
  )
}

mtext(
  "Normal Q-Q Plots of Daily Screen Time",
  outer = TRUE,
  font = 2,
  cex = 1.3
)

dev.off()


# --------------------------------------------------------------
# Figure 4: Group means with 95% confidence intervals
# --------------------------------------------------------------

# Calculate individual group mean confidence intervals.
mean_confidence_interval <- function(values) {
  
  sample_mean <- mean(values)
  
  margin_of_error <- qt(
    (1 + confidence_level) / 2,
    df = length(values) - 1
  ) * sd(values) / sqrt(length(values))
  
  c(
    Mean = sample_mean,
    Lower_CI = sample_mean - margin_of_error,
    Upper_CI = sample_mean + margin_of_error
  )
}

mean_comparison_data <- as.data.frame(
  t(sapply(screen_time_groups, mean_confidence_interval))
)

print(mean_comparison_data)

png(
  file.path(
    visualisation_directory,
    "04_Mean_Screen_Time_Comparison.png"
  ),
  width = image_width,
  height = image_height,
  res = image_resolution
)

par(mar = c(5, 5, 4, 2))

plot(
  x = 1:2,
  y = mean_comparison_data$Mean,
  main = "Mean Screen Time with 95% Confidence Intervals",
  xlab = "Recorded sleep status",
  ylab = "Mean daily screen time (hours)",
  xlim = c(0.5, 2.5),
  ylim = c(0, max(mean_comparison_data$Upper_CI) + 0.7),
  xaxt = "n",
  pch = 19,
  cex = 2,
  col = group_colours
)

axis(1, at = 1:2, labels = group_labels)

arrows(
  x0 = 1:2,
  y0 = mean_comparison_data$Lower_CI,
  x1 = 1:2,
  y1 = mean_comparison_data$Upper_CI,
  angle = 90,
  code = 3,
  length = 0.1,
  lwd = 2,
  col = group_colours
)

text(
  x = 1:2,
  y = mean_comparison_data$Upper_CI + 0.2,
  labels = sprintf("%.2f hours", mean_comparison_data$Mean)
)

legend(
  "bottomright",
  legend = c(
    "Poor sleep mean",
    "No poor sleep mean",
    "95% confidence interval"
  ),
  col = c(group_colours, "black"),
  pch = c(19, 19, NA),
  lty = c(0, 0, 1),
  bty = "n",
  cex = 0.8
)

dev.off()


# --------------------------------------------------------------
# Statistical assumption assessment
# --------------------------------------------------------------

# Identify potential outliers without removing valid observations.
outlier_summary <- data.frame(
  Sleep_Status = group_labels,
  Potential_Outliers = sapply(
    screen_time_groups,
    function(values) length(boxplot.stats(values)$out)
  ),
  row.names = NULL
)

cat("\nPotential outliers:\n")
print(outlier_summary, row.names = FALSE)

cat("\nGroup variances:\n")
print(group_variances)

cat(
  "Variance ratio:",
  max(group_variances) / min(group_variances),
  "\n"
)

# Welch's t-test accommodates unequal population variances.
# Large sample sizes support approximate normality of sample means.
# Independence is assumed but cannot be verified from the CSV.


# ==============================================================
# SECTION 6: HYPOTHESIS TESTING AND EFFECT SIZE
# ==============================================================

cat("\nSECTION 6: HYPOTHESIS TESTING\n")

cat("H0: Mean daily screen time is equal between both groups.\n")
cat("H1: Mean daily screen time differs between both groups.\n")
cat("Significance level:", alpha, "\n")

# Perform a two-tailed Welch's independent samples t-test.
welch_test_result <- t.test(
  x = poor_sleep,
  y = no_poor_sleep,
  alternative = "two.sided",
  mu = 0,
  paired = FALSE,
  var.equal = FALSE,
  conf.level = confidence_level
)

print(welch_test_result)

# Calculate Cohen's d using the pooled sample standard deviation.
calculate_cohens_d <- function(x, y) {
  
  n1 <- length(x)
  n2 <- length(y)
  
  pooled_sd <- sqrt(
    ((n1 - 1) * var(x) + (n2 - 1) * var(y)) /
      (n1 + n2 - 2)
  )
  
  if (pooled_sd == 0) {
    return(NA_real_)
  }
  
  (mean(x) - mean(y)) / pooled_sd
}

cohens_d <- calculate_cohens_d(
  poor_sleep,
  no_poor_sleep
)

# Interpret the effect size using conventional thresholds.
absolute_d <- abs(cohens_d)

effect_size_classification <- if (is.na(absolute_d)) {
  "Undefined"
} else if (absolute_d < 0.2) {
  "Negligible"
} else if (absolute_d < 0.5) {
  "Small"
} else if (absolute_d < 0.8) {
  "Medium"
} else {
  "Large"
}

# Determine the hypothesis testing decision.
hypothesis_decision <- if (
  welch_test_result$p.value < alpha
) {
  "Reject H0"
} else {
  "Do not reject H0"
}

# Summarise the primary statistical results.
statistical_test_summary <- data.frame(
  Statistical_Test = "Welch Two Sample t-test",
  Alternative_Hypothesis = "Two-sided",
  Sample_Size_Poor_Sleep = length(poor_sleep),
  Sample_Size_No_Poor_Sleep = length(no_poor_sleep),
  Mean_Poor_Sleep = mean(poor_sleep),
  Mean_No_Poor_Sleep = mean(no_poor_sleep),
  Mean_Difference_Hours = mean_difference,
  Mean_Difference_Minutes = mean_difference * 60,
  Standard_Error = sqrt(
    var(poor_sleep) / length(poor_sleep) +
      var(no_poor_sleep) / length(no_poor_sleep)
  ),
  T_Statistic = unname(welch_test_result$statistic),
  Degrees_Of_Freedom = unname(welch_test_result$parameter),
  P_Value = welch_test_result$p.value,
  Significance_Level = alpha,
  Confidence_Level = confidence_level,
  Lower_Confidence_Interval = welch_test_result$conf.int[1],
  Upper_Confidence_Interval = welch_test_result$conf.int[2],
  Cohens_D = cohens_d,
  Effect_Size_Classification = effect_size_classification,
  Hypothesis_Decision = hypothesis_decision
)

print(statistical_test_summary, row.names = FALSE)

write.csv(
  statistical_test_summary,
  file.path(results_directory, "03_Welch_T_Test_Results.csv"),
  row.names = FALSE
)

cat("\nCohen's d:", cohens_d, "\n")
cat("Effect size:", effect_size_classification, "\n")
cat("Hypothesis decision:", hypothesis_decision, "\n")


# ==============================================================
# SECTION 7: SENSITIVITY ANALYSIS
# ==============================================================

cat("\nSECTION 7: SENSITIVITY ANALYSIS\n")

# Retain identical rows in the primary analysis because unique
# participant identifiers are unavailable. Exclude them only
# for the sensitivity analysis.

sensitivity_data <- analysis_data[
  !duplicated(screen_time_data),
]

sensitivity_poor_sleep <- sensitivity_data$Avg_Daily_Screen_Time_hr[
  sensitivity_data$Sleep_Status == "Poor sleep"
]

sensitivity_no_poor_sleep <- sensitivity_data$Avg_Daily_Screen_Time_hr[
  sensitivity_data$Sleep_Status == "No poor sleep"
]

# Repeat Welch's t-test after excluding identical records.
sensitivity_test_result <- t.test(
  sensitivity_poor_sleep,
  sensitivity_no_poor_sleep,
  alternative = "two.sided",
  var.equal = FALSE,
  conf.level = confidence_level
)

print(sensitivity_test_result)

sensitivity_mean_difference <- (
  mean(sensitivity_poor_sleep) -
    mean(sensitivity_no_poor_sleep)
)

sensitivity_cohens_d <- calculate_cohens_d(
  sensitivity_poor_sleep,
  sensitivity_no_poor_sleep
)

sensitivity_decision <- if (
  sensitivity_test_result$p.value < alpha
) {
  "Reject H0"
} else {
  "Do not reject H0"
}

# Compare primary and sensitivity analysis results.
sensitivity_comparison_table <- data.frame(
  Analysis_Type = c(
    "Primary analysis",
    "Sensitivity analysis"
  ),
  Total_Observations = c(
    nrow(analysis_data),
    nrow(sensitivity_data)
  ),
  Excluded_Records = c(0, duplicate_count),
  Poor_Sleep_Sample_Size = c(
    length(poor_sleep),
    length(sensitivity_poor_sleep)
  ),
  No_Poor_Sleep_Sample_Size = c(
    length(no_poor_sleep),
    length(sensitivity_no_poor_sleep)
  ),
  Mean_Difference_Hours = c(
    mean_difference,
    sensitivity_mean_difference
  ),
  T_Statistic = c(
    unname(welch_test_result$statistic),
    unname(sensitivity_test_result$statistic)
  ),
  Degrees_Of_Freedom = c(
    unname(welch_test_result$parameter),
    unname(sensitivity_test_result$parameter)
  ),
  P_Value = c(
    welch_test_result$p.value,
    sensitivity_test_result$p.value
  ),
  Lower_Confidence_Interval = c(
    welch_test_result$conf.int[1],
    sensitivity_test_result$conf.int[1]
  ),
  Upper_Confidence_Interval = c(
    welch_test_result$conf.int[2],
    sensitivity_test_result$conf.int[2]
  ),
  Cohens_D = c(cohens_d, sensitivity_cohens_d),
  Hypothesis_Decision = c(
    hypothesis_decision,
    sensitivity_decision
  )
)

print(sensitivity_comparison_table, row.names = FALSE)

write.csv(
  sensitivity_comparison_table,
  file.path(results_directory, "04_Sensitivity_Analysis.csv"),
  row.names = FALSE
)

cat("\nIdentical records excluded:", duplicate_count, "\n")

cat(
  "Absolute change in mean difference:",
  abs(mean_difference - sensitivity_mean_difference),
  "hours\n"
)

if (hypothesis_decision == sensitivity_decision) {
  cat("Hypothesis decision remains unchanged.\n")
} else {
  cat("Hypothesis decision changes after excluding identical rows.\n")
}


# ==============================================================
# SECTION 8: FINAL ANALYSIS SUMMARY
# ==============================================================

cat("\n====================================================\n")
cat("FINAL STATISTICAL ANALYSIS RESULTS\n")
cat("====================================================\n")

cat("Total observations:", nrow(analysis_data), "\n")

cat("Poor sleep group:", length(poor_sleep), "\n")
cat("No poor sleep group:", length(no_poor_sleep), "\n")

cat(
  "Mean screen time - Poor sleep:",
  round(mean(poor_sleep), 4),
  "hours\n"
)

cat(
  "Mean screen time - No poor sleep:",
  round(mean(no_poor_sleep), 4),
  "hours\n"
)

cat(
  "Mean difference:",
  round(mean_difference, 4),
  "hours\n"
)

cat(
  "Mean difference:",
  round(mean_difference * 60, 2),
  "minutes\n"
)

cat("Welch t-statistic:", welch_test_result$statistic, "\n")
cat("Degrees of freedom:", welch_test_result$parameter, "\n")

cat(
  "P-value:",
  format(welch_test_result$p.value, scientific = TRUE),
  "\n"
)

cat(
  "95% confidence interval:",
  round(welch_test_result$conf.int, 4),
  "hours\n"
)

cat("Cohen's d:", round(cohens_d, 4), "\n")
cat("Effect size:", effect_size_classification, "\n")
cat("Primary analysis decision:", hypothesis_decision, "\n")
cat("Sensitivity analysis decision:", sensitivity_decision, "\n")

cat("\nAnalysis completed successfully.\n")
