# Purine Metabolites, CGM Metrics, and Pregnancy Outcomes

An R package for analyzing associations between serum purine metabolites, continuous glucose monitoring (CGM)-derived glycemic metrics, and pregnancy outcomes.

## Overview

This package provides modular functions for:

- **Data preprocessing**: Transformations (arcsine, log, Z-score), score calculation
- **PERMANOVA analysis**: Association of metabolite panels with outcomes
- **Regression analysis**: Linear and logistic models with multiple covariate sets
- **Mediation analysis**: Mediation analysis

## Installation

```r
# Install required dependencies
install.packages(c(
  "vegan",        # PERMANOVA
  "mediation",    # Mediation analysis
  "ggplot2",      # General plotting
  "plyr",         # Data manipulation
  "dplyr",        # Data manipulation
))

# Load functions
source("R/01_data_preprocessing.R")
source("R/02_permanova_analysis.R")
source("R/03_linear_regression.R")
source("R/04_logistic_regression.R")
source("R/05_mediation_analysis.R")
```

## Quick Start

```r
# 1. Preprocess data
data <- preprocess_data(
  raw_data,
  metabolite_cols = 2:18,
  cgm_percent_cols = c("LPT_allday", "HPT_allday", "MPT_allday"),
  zscore_cols = c(2:66, 76:78)
)

# 2. Run linear regression
results <- run_linear_models(
  data,
  outcomes = c("MODD_allday", "CV_allday", "MAGE_allday"),
  exposures = c("purine", "uric_acid", "adenine"),
  covariate_sets = list(
    "1" = c("age", "bmi", "gestational_week", "parity"),
    "2" = c("age", "bmi", "gestational_week", "parity", "energy", "physical_activity")
    "3" = c("age", "bmi", "gestational_week", "parity", "energy", "physical_activity","edu","income","smoke","alc")
  )
)

# 3. Apply FDR correction
results <- apply_fdr_correction(results, group_cols = c("group", "model"))
```

## Data Format

See `data/README.md` for expected data structure.

### Required Columns

| Column | Description |
|--------|-------------|
| id | Subject identifier |
| age | Maternal age (years) |
| bmi | Pre-pregnancy BMI (kg/m²) |
| gestational_week | Gestational age at baseline |
| parity | Parity (0/1+) |
| metabolite_* | Purine metabolite levels (17 variables) |
| *_allday, *_daytime, *_nighttime | CGM metrics (14 metrics × 3 windows) |
| ptb | Preterm birth outcome (0/1) |
| gdm | GDM outcome (0/1) |