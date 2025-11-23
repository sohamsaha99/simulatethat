add_method_mock <- function(methods_list, name, func, ...) {
    dots <- list(...)
    param_grid <- expand.grid(dots, stringsAsFactors = FALSE)

    for (i in 1:nrow(param_grid)) {
        params <- param_grid[i, , drop = FALSE]
        suffix <- paste0("_", names(params), "_", params, collapse = "")
        method_name <- paste0(name, suffix)

        wrapper <- (function(f, p) {
            function(dat, ...) {
                cat("Wrapper for", method_name, "called with p =", p$alpha, "\n")
                do.call(f, c(list(dat), p, list(...)))
            }
        })(func, as.list(params))

        methods_list[[method_name]] <- wrapper
    }
    methods_list
}

est_trunc <- function(dat, alpha = 0.05, ...) {
    cat("est_trunc called with alpha =", alpha, "\n")
}

methods <- list()
methods <- add_method_mock(methods, "Trunc", est_trunc, alpha = c(0.01, 0.05, 0.10))

cat("Calling methods:\n")
methods[["Trunc_alpha_0.01"]](1)
methods[["Trunc_alpha_0.05"]](1)
methods[["Trunc_alpha_0.1"]](1)
