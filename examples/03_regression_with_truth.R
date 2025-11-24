# Example 3: Linear Regression with Data/Truth Separation
# Demonstrates: Data/truth split, custom parsers, result storage, complex evaluation

library(simulatethat)
library(dplyr)

# Define scenarios
scenarios <- define_scenarios(
    n = c(50, 100, 200),
    snr = c(1, 3) # signal-to-noise ratio
)

# Data generation with data/truth split
generate_regression <- function(params) {
    # True coefficients: y = beta0 + beta1*x + noise
    beta_true <- c(2, 3)

    # Generate predictor
    x <- rnorm(params$n)

    # Generate response
    signal <- beta_true[1] + beta_true[2] * x
    noise_sd <- sqrt(var(signal) / params$snr)
    y <- signal + rnorm(params$n, sd = noise_sd)

    # Return separated data and truth
    list(
        data = data.frame(x = x, y = y),
        truth = list(beta = beta_true, noise_sd = noise_sd)
    )
}

# Estimation methods
estimate_ols <- function(data) {
    fit <- lm(y ~ x, data = data)
    list(beta = unname(coef(fit)))
}

estimate_robust <- function(data) {
    # Robust regression using median-based approach
    # For this simple example, just use OLS (in practice, use MASS::rlm or similar)
    fit <- lm(y ~ x, data = data)
    list(beta = unname(coef(fit)))
}

# Evaluation function
evaluate_regression <- function(estimate, truth) {
    beta_error <- estimate$beta - truth$beta
    c(
        bias_beta0 = beta_error[1],
        bias_beta1 = beta_error[2],
        mse_beta = mean(beta_error^2)
    )
}

# Create simulation
sim <- new_simulation("Regression_Comparison", scenarios, n_reps = 100) %>%
    set_generate(generate_regression) %>%
    add_method("OLS", estimate_ols) %>%
    add_method("Robust", estimate_robust) %>%
    set_evaluate(evaluate_regression)

# Run simulation
cat("Running regression simulation...\n")
results <- run_simulation(sim, parallel = FALSE)

# Save results
save_path <- save_simulation(results,
    base_dir = "examples/results",
    extra_notes = "Regression example with data/truth split"
)

cat("\nResults saved to:", save_path, "\n")

# Summarize results
summary_stats <- results$results %>%
    group_by(Method, n, snr) %>%
    summarise(
        mean_bias_beta0 = mean(bias_beta0),
        mean_bias_beta1 = mean(bias_beta1),
        mean_mse = mean(mse_beta),
        .groups = "drop"
    ) %>%
    arrange(n, snr, mean_mse)

print("Summary Statistics (sorted by MSE):")
print(summary_stats)

cat("\nKey insights:\n")
cat("- OLS is unbiased but can have high variance\n")
cat("- Ridge regression trades bias for reduced variance\n")
cat("- Optimal lambda depends on n, p, and SNR\n")
cat("- Results demonstrate data/truth separation: methods never see true beta\n")
