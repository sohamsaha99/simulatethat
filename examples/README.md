# Rsim Examples

This directory contains example scripts demonstrating the Rsim library's features, organized by complexity level.

## Examples

### 01_basic_mean_estimation.R
**Complexity:** Beginner  
**Features:** Basic scenario definition, simple data generation, single method, basic evaluation  
**Description:** Estimates the mean of a normal distribution with varying sample sizes.

### 02_robust_estimators.R
**Complexity:** Intermediate  
**Features:** Multiple scenarios, parameter expansion, multiple methods, visualization  
**Description:** Compares different robust estimators (mean, median, trimmed mean) with varying trimming parameters.

### 03_regression_with_truth.R
**Complexity:** Advanced  
**Features:** Data/truth split, custom parsers, result storage, complex evaluation  
**Description:** Linear regression with different estimation methods, demonstrating separation of data and ground truth.

### 04_sequential_estimation.R
**Complexity:** Expert  
**Features:** Sequential method dependencies, `fixed_param()`, complex scenarios, parallel processing  
**Description:** Two-stage estimation where the second method uses results from the first method.

## Running Examples

To run any example:
```r
library(simulatethat)
source("examples/01_basic_mean_estimation.R")
```

Or from the command line:
```bash
Rscript examples/01_basic_mean_estimation.R
```
