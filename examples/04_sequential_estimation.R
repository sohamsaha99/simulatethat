# Example 4: Sequential Estimation (Simplified)
# Demonstrates: Sequential dependencies using evaluated results

library(simulatethat)
library(dplyr)

# Define scenarios
scenarios <- define_scenarios(
    n = c(100, 200)
)

# Data generation
generate_data <- function(params) {
    x <- rnorm(params$n)
    y <- 2 + 3 * x + rnorm(params$n)

    data.frame(x = x, y = y)
}

# Stage 1: Estimate regression coefficients AND variance
estimate_ols <- function(data) {
    fit <- lm(y ~ x, data = data)
    list(
        beta0 = unname(coef(fit)[1]),
        beta1 = unname(coef(fit)[2]),
        sigma2 = sum(residuals(fit)^2) / (nrow(data) - 2)
    )
}

# Stage 2: Use sigma from OLS to compute standardized coefficients
estimate_standardized <- function(data, prev_res = NULL) {
    fit <- lm(y ~ x, data = data)
    beta <- unname(coef(fit))

    # Get sigma from OLS method if available
    sigma <- NA
    if (!is.null(prev_res) && "OLS" %in% names(prev_res)) {
        sigma <- sqrt(prev_res[["OLS"]]$sigma2_est[1])
    } else {
        sigma <- sqrt(sum(residuals(fit)^2) / (nrow(data) - 2))
    }

    list(
        beta0_std = beta[1] / sigma,
        beta1_std = beta[2] / sigma
    )
}

# Evaluation function - returns same columns for all methods
evaluate_methods <- function(estimate, data) {
    # Initialize all metrics
    result <- c(
        beta0_est = NA,
        beta1_est = NA,
        sigma2_est = NA,
        beta0_std_est = NA,
        beta1_std_est = NA
    )

    # For OLS: regular estimates
    if ("beta0" %in% names(estimate)) {
        result["beta0_est"] <- estimate$beta0
        result["beta1_est"] <- estimate$beta1
        result["sigma2_est"] <- estimate$sigma2
    }

    # For standardized: standardized estimates
    if ("beta0_std" %in% names(estimate)) {
        result["beta0_std_est"] <- estimate$beta0_std
        result["beta1_std_est"] <- estimate$beta1_std
    }

    result
}

# Create simulation with sequential methods
sim <- new_simulation("Sequential_Example", scenarios, n_reps = 100) %>%
    set_generate(generate_data) %>%
    add_method("OLS", estimate_ols) %>%
    add_method("Standardized", estimate_standardized) %>%
    set_evaluate(evaluate_methods)

# Run simulation
cat("Running sequential estimation simulation...\n")
results <- run_simulation(sim, parallel = FALSE)

# Analyze OLS results
ols_results <- results$results %>%
    filter(Method == "OLS") %>%
    group_by(n) %>%
    summarise(
        mean_beta0 = mean(beta0_est, na.rm = TRUE),
        mean_beta1 = mean(beta1_est, na.rm = TRUE),
        mean_sigma2 = mean(sigma2_est, na.rm = TRUE),
        .groups = "drop"
    )

cat("\nOLS Results:\n")
print(ols_results)

# Analyze standardized results
std_results <- results$results %>%
    filter(Method == "Standardized") %>%
    group_by(n) %>%
    summarise(
        mean_beta0_std = mean(beta0_std_est, na.rm = TRUE),
        mean_beta1_std = mean(beta1_std_est, na.rm = TRUE),
        .groups = "drop"
    )

cat("\nStandardized Results:\n")
print(std_results)

cat("\nKey insights:\n")
cat("- Sequential methods: Standardized method uses sigma2 from OLS\n")
cat("- True values: beta0=2, beta1=3, sigma^2=1\n")
cat("- Standardized coefficients are regular coefficients divided by sigma\n")
cat("- This demonstrates prev_res mechanism using evaluated results\n")
