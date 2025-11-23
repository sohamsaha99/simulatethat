#' Save Simulation Results
#'
#' Saves the simulation results to a structured directory.
#' Structure: base_dir/sim_name/timestamp/
#'
#' @param results A `simulation_results` object.
#' @param base_dir Base directory for storing results.
#' @param extra_notes Optional string to add to the info file.
#' @return The path to the saved directory (invisibly).
#' @export
save_simulation <- function(results, base_dir = "sim_results", extra_notes = NULL) {
    sim_name <- results$meta$name
    timestamp <- format(Sys.time(), "%Y-%m-%d_%H-%M-%S")

    # Create directory
    save_dir <- file.path(base_dir, sim_name, timestamp)
    if (!dir.exists(save_dir)) {
        dir.create(save_dir, recursive = TRUE)
    }

    # 1. Save RDS (Full Object)
    saveRDS(results, file = file.path(save_dir, "results.rds"))

    # 2. Save Info Text
    info_file <- file.path(save_dir, "info.txt")
    sink(info_file)
    cat("Simulation:", sim_name, "\n")
    cat("Date:", timestamp, "\n")
    if (!is.null(extra_notes)) {
        cat("Notes:", extra_notes, "\n")
    }
    cat("--------------------------------------------------\n")
    print(results$meta)
    cat("--------------------------------------------------\n")
    cat("Scenarios:", nrow(results$meta$scenarios), "\n")
    cat("Replications:", results$meta$n_reps, "\n")
    cat("Methods:", paste(names(results$meta$methods), collapse = ", "), "\n")
    sink()

    # 3. Save Scenarios CSV (if possible)
    scens <- results$meta$scenarios
    tryCatch(
        {
            # Convert list columns to string representation for CSV
            scens_flat <- scens %>%
                dplyr::mutate(across(where(is.list), ~ sapply(., function(x) paste(deparse(x), collapse = ""))))

            write.csv(scens_flat, file = file.path(save_dir, "scenarios.csv"), row.names = FALSE)
        },
        error = function(e) {
            warning("Could not save scenarios.csv due to complex structure.")
        }
    )

    cat("Simulation saved to:", save_dir, "\n")
    invisible(save_dir)
}
