
# Indian Children's Screen Time and Sleep Analysis

## Project Overview

This project investigates the relationship between daily screen time and recorded poor sleep among Indian children aged 8–18 years using R. It was developed as part of the 7COM1079 module.

## Research Question

Is there a statistically significant difference in mean daily screen time between children with and without recorded poor sleep?

## Dataset

- File: `Indian_Kids_Screen_Time.csv`
- Observations: 9,712
- Variables: 8

## Methodology

- Data quality assessment and preprocessing
- Descriptive statistical analysis
- Exploratory data visualisation
- Welch's independent samples t-test
- Cohen's d effect size estimation
- Sensitivity analysis

## Key Findings

- Mean screen time with poor sleep: 4.93 hours
- Mean screen time without poor sleep: 3.77 hours
- Mean difference: 1.16 hours
- P-value: < 0.001
- Cohen's d: 0.717
- Hypothesis decision: Reject H0

The findings indicate a statistically significant association between daily screen time and recorded poor sleep within the dataset.

## Repository Structure

- `Analysis.R` – Complete statistical analysis script
- `Indian_Kids_Screen_Time.csv` – Original dataset
- `Results/` – Statistical output tables
- `Visualisations/` – R-generated graphs
- `Rscript.log` – Analysis execution log

## How to Run

Requires R. No additional packages are needed.

Run the analysis from the project directory:

```bash
Rscript Analysis.R > Rscript.log 2>&1
```

## Limitations

Dataset provenance and participant independence remain unverified. The findings demonstrate statistical association rather than causation and should not be directly generalised to the wider population.

## Technologies

R | RStudio | Git | GitHub
