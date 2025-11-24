# Example 1: Basic Mean Estimation
# Demonstrates: Basic scenario definition, simple data generation, single method

library(simulatethat)
library(dplyr)

# Define scenarios: varying sample sizes
scenarios <- define_scenarios(
    n = c(10, 30, 50, 100)
)

# Data generation function
generate_data <- function(params) {
    # Generate normal data with mean=5, sd=2
    data.frame(
        x = rnorm(params$n, mean = 5, sd = 2)
    )
}

# Estimation method: sample mean
estimate_mean <- function(data) {
    mean(data$x)
}

# Evaluation function
evaluate <- function(estimate, data) {
    c(
        estimate = estimate,
        true_mean = 5,
        bias = estimate - 5
    )
}

# Create and run simulation
sim <- new_simulation("Basic_Mean_Estimation", scenarios, n_reps = 100) %>%
    set_generate(generate_data) %>%
    add_method("SampleMean", estimate_mean) %>%
    set_evaluate(evaluate)

# Run simulation
results <- run_simulation(sim, parallel = FALSE)

# Summarize results
summary_stats <- results$results %>%
    group_by(n) %>%
    summarise(
        mean_estimate = mean(estimate),
        mean_bias = mean(bias),
        sd_estimate = sd(estimate),
        .groups = "drop"
    )

print("Summary Statistics:")
print(summary_stats)

# Expected: bias should be near 0, sd should decrease with n
cat("\nExpected behavior:\n")
cat("- Bias should be close to 0 for all sample sizes\n")
cat("- Standard deviation should decrease as n increases\n")
cat("- Approximate SD formula: 2/sqrt(n)\n")
