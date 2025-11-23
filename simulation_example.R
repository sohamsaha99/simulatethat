library(MASS)
library(dplyr)
library(ggplot2)
library(tidyr)
library(parallel)

# ==============================================================================
# 1. Setup & Scenarios
# ==============================================================================

# Define the grid of simulation scenarios
scenarios <- expand.grid(
  n = c(50, 100),
  mu0 = 0,
  mu1 = c(0, 0.5),
  sigma = 1,
  stringsAsFactors = FALSE
)
scenarios$id <- 1:nrow(scenarios)

# Fixed parameters
B <- 100 # Number of replications

# ==============================================================================
# 2. Helper Functions
# ==============================================================================

pooled_var <- function(x, y) {
  n_x <- length(x)
  n_y <- length(y)
  var_x <- var(x)
  var_y <- var(y)
  ((n_x - 1) * var_x + (n_y - 1) * var_y) / (n_x + n_y - 2)
}

trunc_stats <- function(vec, alpha) {
  n <- length(vec)
  k <- floor(n * alpha)
  sorted_vec <- sort(vec)
  if (k > 0) {
    truncated_vec <- sorted_vec[(k + 1):(n - k)]
  } else {
    truncated_vec <- sorted_vec
  }
  list(mean = mean(truncated_vec), var = var(truncated_vec), vec = truncated_vec)
}

# ==============================================================================
# 3. Simulation Loop (Naive)
# ==============================================================================

run_simulation <- function(scenarios, B, cores = 1) {
  results_list <- mclapply(1:nrow(scenarios), function(i) {
    scen <- scenarios[i, ]

    # Storage for this scenario
    res_scen <- list()

    for (b in 1:B) {
      set.seed(1000 * i + b) # Reproducibility

      # 1. Generate Data
      x <- rnorm(scen$n, mean = scen$mu0, sd = scen$sigma)
      y <- rnorm(scen$n, mean = scen$mu1, sd = scen$sigma)

      # 2. Methods

      # Method 1: Mean Difference
      theta_mean <- mean(y) - mean(x)
      sigma_mean <- sqrt(pooled_var(x, y))

      # Method 2: Median Difference
      theta_median <- median(y) - median(x)
      sigma_median <- sqrt(pooled_var(x, y))

      # Method 3: Truncated Mean Difference (0.01)
      alpha_01 <- 0.01
      stats_x_01 <- trunc_stats(x, alpha_01)
      stats_y_01 <- trunc_stats(y, alpha_01)
      theta_trunc_01 <- stats_y_01$mean - stats_x_01$mean
      n_x_01 <- length(stats_x_01$vec)
      n_y_01 <- length(stats_y_01$vec)
      p_var_01 <- ((n_x_01 - 1) * stats_x_01$var + (n_y_01 - 1) * stats_y_01$var) / (n_x_01 + n_y_01 - 2)
      sigma_trunc_01 <- sqrt(p_var_01)

      # Method 4: Truncated Mean Difference (0.05)
      alpha_05 <- 0.05
      stats_x_05 <- trunc_stats(x, alpha_05)
      stats_y_05 <- trunc_stats(y, alpha_05)
      theta_trunc_05 <- stats_y_05$mean - stats_x_05$mean
      n_x_05 <- length(stats_x_05$vec)
      n_y_05 <- length(stats_y_05$vec)
      p_var_05 <- ((n_x_05 - 1) * stats_x_05$var + (n_y_05 - 1) * stats_y_05$var) / (n_x_05 + n_y_05 - 2)
      sigma_trunc_05 <- sqrt(p_var_05)

      # Method 5: Truncated Mean Difference (0.10)
      alpha_10 <- 0.10
      stats_x_10 <- trunc_stats(x, alpha_10)
      stats_y_10 <- trunc_stats(y, alpha_10)
      theta_trunc_10 <- stats_y_10$mean - stats_x_10$mean
      n_x_10 <- length(stats_x_10$vec)
      n_y_10 <- length(stats_y_10$vec)
      p_var_10 <- ((n_x_10 - 1) * stats_x_10$var + (n_y_10 - 1) * stats_y_10$var) / (n_x_10 + n_y_10 - 2)
      sigma_trunc_10 <- sqrt(p_var_10)

      # Store
      # We store estimates directly
      res_scen[[b]] <- rbind(
        data.frame(Theta_Hat = theta_mean, Sigma_Hat = sigma_mean, Method = "Mean", Replicate = b, ScenarioID = i),
        data.frame(Theta_Hat = theta_median, Sigma_Hat = sigma_median, Method = "Median", Replicate = b, ScenarioID = i),
        data.frame(Theta_Hat = theta_trunc_01, Sigma_Hat = sigma_trunc_01, Method = "Trunc_01", Replicate = b, ScenarioID = i),
        data.frame(Theta_Hat = theta_trunc_05, Sigma_Hat = sigma_trunc_05, Method = "Trunc_05", Replicate = b, ScenarioID = i),
        data.frame(Theta_Hat = theta_trunc_10, Sigma_Hat = sigma_trunc_10, Method = "Trunc_10", Replicate = b, ScenarioID = i)
      )
    }

    do.call(rbind, res_scen)
  }, mc.cores = cores)

  do.call(rbind, results_list)
}

# ==============================================================================
# 4. Execution
# ==============================================================================

cat("Starting Naive Simulation...\n")
start_time <- Sys.time()
cores <- detectCores(logical = FALSE)
results <- run_simulation(scenarios, B = B, cores = max(1, cores - 1))
end_time <- Sys.time()
cat("Naive Simulation finished in:", round(difftime(end_time, start_time, units = "secs"), 2), "seconds.\n")

# Merge scenario info
full_results <- results %>%
  left_join(scenarios, by = c("ScenarioID" = "id")) %>%
  mutate(
    Theta_True = mu1 - mu0,
    Sigma_True = sigma
  )

# ==============================================================================
# 5. Evaluation and Visualization
# ==============================================================================

summary_stats <- full_results %>%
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
  labs(title = "Naive: Bias of Theta Estimator", x = "Sample Size (n)", y = "Bias") +
  theme_bw()

ggsave("naive_sim_bias_theta.png", p_bias, width = 8, height = 6)

# Plot RMSE of Theta
p_rmse <- ggplot(summary_stats, aes(x = factor(n), y = RMSE_Theta, fill = Method)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  facet_wrap(~mu1, labeller = label_both) +
  labs(title = "Naive: RMSE of Theta Estimator", x = "Sample Size (n)", y = "RMSE") +
  theme_bw()

ggsave("naive_sim_rmse_theta.png", p_rmse, width = 8, height = 6)

# Plot Bias of Sigma
p_bias_sigma <- ggplot(summary_stats, aes(x = factor(n), y = Bias_Sigma, fill = Method)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  facet_wrap(~mu1, labeller = label_both) +
  labs(title = "Naive: Bias of Sigma Estimator", x = "Sample Size (n)", y = "Bias") +
  theme_bw()

ggsave("naive_sim_bias_sigma.png", p_bias_sigma, width = 8, height = 6)
