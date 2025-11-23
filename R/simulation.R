#' Create a New Simulation Object
#'
#' @param name Name of the simulation study.
#' @param scenarios A data frame of scenarios (from define_scenarios).
#' @param n_reps Number of replications per scenario.
#' @return A `simulation_def` object.
#' @export
new_simulation <- function(name, scenarios, n_reps = 100) {
    structure(
        list(
            name = name,
            scenarios = scenarios,
            n_reps = n_reps,
            generate_func = NULL,
            methods = list(),
            evaluate_func = NULL,
            default_parser = identity
        ),
        class = "simulation_def"
    )
}

#' Set Data Generation Function
#'
#' @param sim A `simulation_def` object.
#' @param func A function that takes scenario parameters and returns a list containing data.
#' @export
set_generate <- function(sim, func) {
    sim$generate_func <- func
    sim
}

#' Add a Method/Estimator
#'
#' @param sim A `simulation_def` object.
#' @param name Name of the method.
#' @param func A function that takes generated data and returns estimates.
#' @param parser Optional function to parse the estimate before evaluation.
#' @param ... Tuning parameters. If provided, expands into a grid and registers multiple methods.
#'            Use `fixed_param()` to pass a vector or list as a single argument without expansion.
#' @export
add_method <- function(sim, name, func, parser = NULL, ...) {
    dots <- list(...)

    if (length(dots) == 0) {
        # No tuning parameters, just add the function
        attr(func, "parser") <- parser
        sim$methods[[name]] <- func
    } else {
        # Expand grid of parameters using tidyr for consistency
        param_grid <- tidyr::expand_grid(...)

        for (i in seq_len(nrow(param_grid))) {
            # Create a specific parameter set
            params <- param_grid[i, , drop = FALSE]

            # Construct a name suffix: e.g., _alpha_0.01
            name_params <- params %>% dplyr::select(where(is.atomic))

            if (ncol(name_params) > 0) {
                # Use unlist to flatten for paste
                suffix <- paste0("_", names(name_params), "_", unlist(name_params), collapse = "")
            } else {
                suffix <- paste0("_v", i)
            }

            method_name <- paste0(name, suffix)

            # Create a wrapper function that captures 'params'
            params_list <- lapply(as.list(params), function(x) {
                if (is.list(x) && length(x) == 1) x[[1]] else x
            })

            wrapper <- (function(f, p) {
                force(p)
                # Inspect the underlying function's arguments once
                f_args <- names(formals(f))
                accepts_dots <- "..." %in% f_args

                function(dat, ...) {
                    # Combine all potential arguments: data, fixed params, and dynamic args (like prev_res)
                    all_args <- c(list(dat), p, list(...))

                    if (accepts_dots) {
                        # Pass everything if function accepts ...
                        do.call(f, all_args)
                    } else {
                        # Only pass arguments that match the function signature
                        named_args <- all_args[-1] # Exclude dat
                        valid_names <- intersect(names(named_args), f_args)
                        args_to_pass <- c(list(dat), named_args[valid_names])

                        do.call(f, args_to_pass)
                    }
                }
            })(func, params_list)

            # Attach parser to the wrapper
            attr(wrapper, "parser") <- parser
            sim$methods[[method_name]] <- wrapper
        }
    }
    sim
}

#' Protect a Parameter from Expansion
#'
#' Wraps a value in a list so that `add_method` treats it as a single unit
#' instead of expanding it into a grid.
#' @param x The value to protect (e.g., a vector or list).
#' @return A list containing `x`.
#' @export
fixed_param <- function(x) {
    list(x)
}

#' Set Evaluation Function
#'
#' @param sim A `simulation_def` object.
#' @param func A function that takes estimates and true parameters/data and returns metrics.
#' @param parser Default parser function to apply to estimates before evaluation.
#' @export
set_evaluate <- function(sim, func, parser = NULL) {
    sim$evaluate_func <- func
    if (!is.null(parser)) {
        sim$default_parser <- parser
    }
    sim
}

#' Print Simulation Definition
#' @export
print.simulation_def <- function(x, ...) {
    cat("Simulation Study:", x$name, "\n")
    cat("Scenarios:", nrow(x$scenarios), "\n")
    cat("Replications:", x$n_reps, "\n")
    cat("Methods:", paste(names(x$methods), collapse = ", "), "\n")
    invisible(x)
}
