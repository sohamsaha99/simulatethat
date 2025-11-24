# Load Rsim package
library(simulatethat)
library(MASS)
library(dplyr)
library(ggplot2)
library(parallel)
library(tidyr)

# ==============================================================================
# 1. Define Functions (Interfaces)
# ==============================================================================

# Data Generation
# Params: n (n0=n1), mu0, mu1, sigma
gen_fun <- function(p) {
  n <- p$n
  mu0 <- p$mu0
  mu1 <- p$mu1
  sigma <- p$sigma

  x <- rnorm(n, mean = mu0, sd = sigma)
  y <- rnorm(n, mean = mu1, sd = sigma)

  # Return separated data and truth
  list(
    data = list(x = x, y = y),
    truth = list(mu0 = mu0, mu1 = mu1, sigma = sigma)
  )
}

# Helper: Pooled Variance
pooled_var <- function(x, y) {
  n_x <- length(x)
  n_y <- length(y)
  var_x <- var(x)
  var_y <- var(y)

  # Pooled variance formula
  ((n_x - 1) * var_x + (n_y - 1) * var_y) / (n_x + n_y - 2)
}

# Helper: Truncated Mean and Variance
# Truncates top and bottom alpha fraction
trunc_stats <- function(vec, alpha) {
  n <- length(vec)
  k <- floor(n * alpha)
  sorted_vec <- sort(vec)
  # Remove k smallest and k largest
  if (k > 0) {
    truncated_vec <- sorted_vec[(k + 1):(n - k)]
  } else {
    truncated_vec <- sorted_vec
  }
  list(mean = mean(truncated_vec), var = var(truncated_vec), vec = truncated_vec)
}

# Methods

# 1. Simple Mean Difference
est_mean <- function(dat) {
  theta_hat <- mean(dat$y) - mean(dat$x)
  sigma_sq_hat <- pooled_var(dat$x, dat$y)
  c(theta_hat = theta_hat, sigma_hat = sqrt(sigma_sq_hat))
}

# 3. Truncated Mean Difference (Generic)
# Accepts alpha as a parameter
est_trunc <- function(dat, alpha = 0.05, ...) {
  stats_x <- trunc_stats(dat$x, alpha)
  stats_y <- trunc_stats(dat$y, alpha)

  theta_hat <- stats_y$mean - stats_x$mean

  # Pooled variance of truncated data
  n_x <- length(stats_x$vec)
  n_y <- length(stats_y$vec)
  p_var <- ((n_x - 1) * stats_x$var + (n_y - 1) * stats_y$var) / (n_x + n_y - 2)

  c(theta_hat = theta_hat, sigma_hat = sqrt(p_var))
}

# 2. Median Difference (Sequential)
# Uses sigma from Mean method if available
est_median <- function(dat, prev_res = NULL) {
  theta_hat <- median(dat$y) - median(dat$x)

  sigma_hat <- NA

  # Try to get sigma from 'Mean' method result
  if (!is.null(prev_res) && "Mean" %in% names(prev_res)) {
    # prev_res[["Mean"]] is a dataframe with columns Theta_Hat, Sigma_Hat, etc.
    # We take the first row (should be only one per rep)
    sigma_hat <- prev_res[["Mean"]]$Sigma_Hat[1]
  } else {
    # Fallback if Mean not run or failed
    sigma_sq_hat <- pooled_var(dat$x, dat$y)
    sigma_hat <- sqrt(sigma_sq_hat)
  }

  c(theta_hat = theta_hat, sigma_hat = sigma_hat)
}

# Evaluation
# Returns estimates and true values for post-processing
eval_fun <- function(est, dat) {
  theta_true <- dat$mu1 - dat$mu0
  sigma_true <- dat$sigma

  c(
    Theta_Hat = est[["theta_hat"]],
    Sigma_Hat = est[["sigma_hat"]],
    Theta_True = theta_true,
    Sigma_True = sigma_true
  )
}

# ==============================================================================
# 2. Define Simulation
# ==============================================================================

# Define Scenarios
# n0=n1 in all scenarios
scens <- define_scenarios(
  n = c(50, 100),
  mu0 = 0,
  mu1 = c(0, 0.5),
  sigma = 1
)

# Build Simulation Object
# Note: Order matters for sequential dependence. Mean must be before Median.
sim <- new_simulation("Simple_Mean_Diff_Sim", scens, n_reps = 100) %>%
  set_generate(gen_fun) %>%
  add_method("Mean", est_mean) %>%
  add_method("Median", est_median) %>%
  add_method("Trunc", est_trunc, alpha = c(0.01, 0.05, 0.10)) %>%
  set_evaluate(eval_fun)

print(sim)

# ==============================================================================
# 3. Run
# ==============================================================================

# Run with parallel processing if available
cores <- detectCores(logical = FALSE)
results <- run_simulation(sim, parallel = TRUE, cores = max(1, cores - 1))

print(results)

# ==============================================================================
# 4. Evaluate and Visualize
# ==============================================================================

# Calculate Bias and RMSE
summary_stats <- results$results %>%
  mutate(
    Error_Theta = Theta_Hat - Theta_True,
    Error_Sigma = Sigma_Hat - Sigma_True
  ) %>%
  group_by(Method, n, mu1) %>%
  summarise(
    Bias_Theta = mean(Error_Theta),
    RMSE_Theta = sqrt(mean(Error_Theta^2)),
    Bias_Sigma = mean(Error_Sigma),
    .groups = "drop"
  )

print(summary_stats)

# Plot Bias of Theta
p_bias <- ggplot(summary_stats, aes(x = factor(n), y = Bias_Theta, fill = Method)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  facet_wrap(~mu1, labeller = label_both) +
  labs(title = "Bias of Theta Estimator", x = "Sample Size (n)", y = "Bias") +
  theme_bw()

ggsave("sim_bias_theta.png", p_bias, width = 8, height = 6)

# Plot RMSE of Theta
p_rmse <- ggplot(summary_stats, aes(x = factor(n), y = RMSE_Theta, fill = Method)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  facet_wrap(~mu1, labeller = label_both) +
  labs(title = "RMSE of Theta Estimator", x = "Sample Size (n)", y = "RMSE") +
  theme_bw()

ggsave("sim_rmse_theta.png", p_rmse, width = 8, height = 6)

# Plot Bias of Sigma
p_bias_sigma <- ggplot(summary_stats, aes(x = factor(n), y = Bias_Sigma, fill = Method)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  facet_wrap(~mu1, labeller = label_both) +
  labs(title = "Bias of Sigma Estimator", x = "Sample Size (n)", y = "Bias") +
  theme_bw()

ggsave("sim_bias_sigma.png", p_bias_sigma, width = 8, height = 6)
