#' Run the Simulation
#'
#' @param sim A `simulation_def` object.
#' @param parallel Logical, whether to use parallel processing.
#' @param cores Number of cores to use.
#' @param seed_start Integer, starting seed.
#' @return A `simulation_results` object.
#' @export
run_simulation <- function(sim, parallel = FALSE, cores = 1, seed_start = 1000) {
    # 1. Validate
    if (is.null(sim$generate_func)) stop("No generate function defined.")
    if (length(sim$methods) == 0) stop("No methods defined.")
    if (is.null(sim$evaluate_func)) stop("No evaluate function defined.")

    # 2. Create Work Grid (Scenario x Replicate)
    work_grid <- tidyr::expand_grid(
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

        # Unpack parameters: Convert 1-row tibble to list, unwrapping list-columns
        scen_params_list <- lapply(as.list(scen_params), function(x) {
            if (is.list(x) && length(x) == 1) x[[1]] else x
        })

        # Set Seed (Unique per task)
        set.seed(seed_start + idx)

        # A. Generate
        gen_res <- sim$generate_func(scen_params_list)

        # Check for Data/Truth Split
        if (is.list(gen_res) && all(c("data", "truth") %in% names(gen_res))) {
            input_data <- gen_res$data
            eval_truth <- gen_res$truth
        } else {
            # Legacy/Simple mode: Everything is both data and truth
            input_data <- gen_res
            eval_truth <- gen_res
        }

        # B. Iterate Methods
        res_rows <- list()

        for (m_name in names(sim$methods)) {
            m_func <- sim$methods[[m_name]]

            # Estimate
            arg_names <- names(formals(m_func))

            # Try-catch to prevent one failure from stopping everything
            est <- tryCatch(
                {
                    if ("prev_res" %in% arg_names || "..." %in% arg_names) {
                        m_func(input_data, prev_res = res_rows)
                    } else {
                        m_func(input_data)
                    }
                },
                error = function(e) {
                    warning(paste("Method", m_name, "failed in scenario", scen_id, "rep", rep_id, ":", e$message))
                    return(NULL)
                }
            )

            if (!is.null(est)) {
                # Parse Estimate
                m_parser <- attr(m_func, "parser")
                if (is.null(m_parser)) {
                    m_parser <- sim$default_parser
                }

                parsed_est <- m_parser(est)

                # Evaluate
                metrics <- sim$evaluate_func(parsed_est, eval_truth)

                # Store (append metadata)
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
        raw_results <- pbapply::pblapply(1:nrow(work_grid), worker, cl = cores)
    } else {
        raw_results <- pbapply::pblapply(1:nrow(work_grid), worker)
    }

    end_time <- Sys.time()
    cat("Finished in", round(difftime(end_time, start_time, units = "secs"), 2), "seconds.\n")

    # 5. Aggregate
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

#' Print Simulation Results
#' @export
print.simulation_results <- function(x, ...) {
    cat("Simulation Results\n")
    cat("Rows:", nrow(x$results), "\n")
    print(head(x$results))
    invisible(x)
}
