# Example 2: Comparing Robust Estimators
# Demonstrates: Multiple scenarios, parameter expansion, multiple methods, visualization

library(simulatethat)
library(dplyr)
library(ggplot2)

# Define scenarios: varying sample sizes and contamination levels
scenarios <- define_scenarios(
    n = c(50, 100),
    contamination = c(0, 0.1, 0.2) # proportion of outliers
)

# Data generation with contamination
generate_contaminated <- function(params) {
    n_clean <- round(params$n * (1 - params$contamination))
    n_outliers <- params$n - n_clean

    data.frame(
        x = c(
            rnorm(n_clean, mean = 0, sd = 1),
            rnorm(n_outliers, mean = 10, sd = 1) # outliers
        )
    )
}

# Estimation methods
estimate_mean <- function(data) {
    mean(data$x)
}

estimate_median <- function(data) {
    median(data$x)
}

estimate_trimmed <- function(data, alpha) {
    mean(data$x, trim = alpha)
}

# Evaluation function
evaluate <- function(estimate, data) {
    c(
        estimate = estimate,
        bias = estimate - 0, # true mean is 0
        abs_bias = abs(estimate - 0)
    )
}

# Create simulation with multiple methods
sim <- new_simulation("Robust_Estimators", scenarios, n_reps = 200) %>%
    set_generate(generate_contaminated) %>%
    add_method("Mean", estimate_mean) %>%
    add_method("Median", estimate_median) %>%
    add_method("Trimmed", estimate_trimmed, alpha = c(0.05, 0.1, 0.2)) %>%
    set_evaluate(evaluate)

# Run simulation
cat("Running simulation...\n")
results <- run_simulation(sim, parallel = TRUE, cores = 2)

# Summarize results
summary_stats <- results$results %>%
    group_by(Method, n, contamination) %>%
    summarise(
        mean_bias = mean(bias),
        rmse = sqrt(mean(bias^2)),
        .groups = "drop"
    )

print("Summary Statistics:")
print(summary_stats)

# Visualization
p1 <- ggplot(summary_stats, aes(
    x = contamination, y = abs(mean_bias),
    color = Method, linetype = factor(n)
)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    labs(
        title = "Bias vs Contamination Level",
        x = "Contamination Proportion",
        y = "Absolute Bias",
        linetype = "Sample Size"
    ) +
    theme_minimal()

p2 <- ggplot(summary_stats, aes(
    x = contamination, y = rmse,
    color = Method, linetype = factor(n)
)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    labs(
        title = "RMSE vs Contamination Level",
        x = "Contamination Proportion",
        y = "RMSE",
        linetype = "Sample Size"
    ) +
    theme_minimal()

print(p1)
print(p2)

cat("\nKey insights:\n")
cat("- Mean is sensitive to outliers (bias increases with contamination)\n")
cat("- Median is robust (bias stays near 0)\n")
cat("- Trimmed means offer a middle ground\n")
