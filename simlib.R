library(dplyr)
library(purrr)
library(parallel)

# ==============================================================================
# 1. Scenario Management
# ==============================================================================

#' Define Simulation Scenarios
#'
#' Creates a grid of scenarios from provided named arguments.
#' @param ... Named vectors of parameters.
#' @return A data frame where each row is a scenario.
define_scenarios <- function(...) {
  expand.grid(..., stringsAsFactors = FALSE) %>%
    mutate(scenario_id = 1:n()) %>%
    dplyr::select(scenario_id, everything())
}

# ==============================================================================
# 2. Simulation Object Definition
# ==============================================================================

#' Create a New Simulation Object
#'
#' @param name Name of the simulation study.
#' @param scenarios A data frame of scenarios (from define_scenarios).
#' @param n_reps Number of replications per scenario.
#' @return A `simulation_def` object.
new_simulation <- function(name, scenarios, n_reps = 100) {
  structure(
    list(
      name = name,
      scenarios = scenarios,
      n_reps = n_reps,
      generate_func = NULL,
      methods = list(),
      evaluate_func = NULL
    ),
    class = "simulation_def"
  )
}

#' Set Data Generation Function
#'
#' @param sim A `simulation_def` object.
#' @param func A function that takes scenario parameters and returns a list containing data.
set_generate <- function(sim, func) {
  sim$generate_func <- func
  sim
}

#' Add a Method/Estimator
#'
#' @param sim A `simulation_def` object.
#' @param name Name of the method.
#' @param func A function that takes generated data and returns estimates.
#' @param ... Tuning parameters. If provided, expands into a grid and registers multiple methods.
add_method <- function(sim, name, func, ...) {
  dots <- list(...)

  if (length(dots) == 0) {
    # No tuning parameters, just add the function
    sim$methods[[name]] <- func
  } else {
    # Expand grid of parameters
    param_grid <- expand.grid(dots, stringsAsFactors = FALSE)

    for (i in 1:nrow(param_grid)) {
      # Create a specific parameter set
      params <- param_grid[i, , drop = FALSE]

      # Construct a name suffix: e.g., _alpha_0.01
      suffix <- paste0("_", names(params), "_", params, collapse = "")
      method_name <- paste0(name, suffix)

      # Create a wrapper function that captures 'params'
      # We force evaluation of params to avoid lazy evaluation issues in the loop
      wrapper <- (function(f, p) {
        force(p)
        function(dat, ...) {
          # Pass parameters to the function
          # We use do.call to pass named arguments
          do.call(f, c(list(dat), p, list(...)))
        }
      })(func, as.list(params))

      sim$methods[[method_name]] <- wrapper
    }
  }
  sim
}

#' Set Evaluation Function
#'
#' @param sim A `simulation_def` object.
#' @param func A function that takes estimates and true parameters/data and returns metrics.
set_evaluate <- function(sim, func) {
  sim$evaluate_func <- func
  sim
}

# ==============================================================================
# 3. Printing
# ==============================================================================

print.simulation_def <- function(x, ...) {
  cat("Simulation Study:", x$name, "\n")
  cat("Scenarios:", nrow(x$scenarios), "\n")
  cat("Replications:", x$n_reps, "\n")
  cat("Methods:", paste(names(x$methods), collapse = ", "), "\n")
  invisible(x)
}

# ==============================================================================
# 4. Execution Engine
# ==============================================================================

#' Run the Simulation
#'
#' @param sim A `simulation_def` object.
#' @param parallel Logical, whether to use parallel processing.
#' @param cores Number of cores to use.
#' @param seed_start Integer, starting seed.
#' @return A `simulation_results` object.
run_simulation <- function(sim, parallel = FALSE, cores = 1, seed_start = 1000) {
  # 1. Validate
  if (is.null(sim$generate_func)) stop("No generate function defined.")
  if (length(sim$methods) == 0) stop("No methods defined.")
  if (is.null(sim$evaluate_func)) stop("No evaluate function defined.")

  # 2. Create Work Grid (Scenario x Replicate)
  # We flatten this to ensure better load balancing
  work_grid <- expand.grid(
    scenario_id = sim$scenarios$scenario_id,
    replicate = 1:sim$n_reps
  )

  # 3. Worker Function
  worker <- function(idx) {
    # Identify task
    task <- work_grid[idx, ]
    scen_id <- task$scenario_id
    rep_id <- task$replicate

    # Get scenario parameters
    scen_params <- sim$scenarios[sim$scenarios$scenario_id == scen_id, ]

    # Set Seed (Unique per task)
    # Ideally use L'Ecuyer-CMRG for parallel, but for simple usage:
    set.seed(seed_start + idx)

    # A. Generate
    dat <- sim$generate_func(scen_params)

    # B. Iterate Methods
    res_rows <- list()

    # We need to store results in a way that subsequent methods can access them
    # 'res_rows' contains the data frames of results.
    # We might also want to store the raw estimates if the user wants to pass them.
    # For now, let's pass the list of result dataframes 'res_rows'.

    for (m_name in names(sim$methods)) {
      m_func <- sim$methods[[m_name]]

      # Estimate
      # Check if function accepts 'prev_res'
      # We can check formal arguments
      arg_names <- names(formals(m_func))

      # Try-catch to prevent one failure from stopping everything
      est <- tryCatch(
        {
          if ("prev_res" %in% arg_names || "..." %in% arg_names) {
            m_func(dat, prev_res = res_rows)
          } else {
            m_func(dat)
          }
        },
        error = function(e) {
          warning(paste("Method", m_name, "failed in scenario", scen_id, "rep", rep_id, ":", e$message))
          return(NULL)
        }
      )

      if (!is.null(est)) {
        # Evaluate
        metrics <- sim$evaluate_func(est, dat)

        # Store (append metadata)
        # Metrics should be a named vector or list
        row_df <- as.data.frame(as.list(metrics))
        row_df$Method <- m_name
        row_df$Replicate <- rep_id
        row_df$ScenarioID <- scen_id

        res_rows[[m_name]] <- row_df
      }
    }

    do.call(rbind, res_rows)
  }

  # 4. Execute
  cat("Starting simulation with", nrow(work_grid), "tasks...\n")
  start_time <- Sys.time()

  if (parallel && cores > 1) {
    raw_results <- mclapply(1:nrow(work_grid), worker, mc.cores = cores)
  } else {
    raw_results <- lapply(1:nrow(work_grid), worker)
  }

  end_time <- Sys.time()
  cat("Finished in", round(difftime(end_time, start_time, units = "secs"), 2), "seconds.\n")

  # 5. Aggregate
  # Filter out NULLs (failures)
  raw_results <- Filter(Negate(is.null), raw_results)

  full_results <- do.call(rbind, raw_results)

  # Join with scenario metadata
  final_df <- full_results %>%
    left_join(sim$scenarios, by = c("ScenarioID" = "scenario_id"))

  structure(
    list(
      results = final_df,
      meta = sim
    ),
    class = "simulation_results"
  )
}

# ==============================================================================
# 5. Result Methods
# ==============================================================================

print.simulation_results <- function(x, ...) {
  cat("Simulation Results\n")
  cat("Rows:", nrow(x$results), "\n")
  print(head(x$results))
  invisible(x)
}
