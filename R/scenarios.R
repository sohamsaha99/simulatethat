#' Define Simulation Scenarios
#'
#' Creates a grid of scenarios from provided named arguments.
#' Supports list-columns for complex parameters.
#' @param ... Named vectors or lists of parameters.
#' @return A tibble where each row is a scenario.
#' @export
define_scenarios <- function(...) {
    # Use tidyr::expand_grid which handles list-columns much better than expand.grid
    tidyr::expand_grid(...) %>%
        mutate(scenario_id = seq_len(n())) %>%
        dplyr::select(scenario_id, everything())
}

#' Create Scenarios from a List
#'
#' Converts a list of named lists (scenarios) into the standard scenario tibble format.
#' Useful for defining irregular scenarios that don't fit a grid.
#' @param scenario_list A list where each element is a named list of parameters.
#' @return A tibble where each row is a scenario.
#' @export
scenarios_from_list <- function(scenario_list) {
    # Convert each scenario list to a 1-row tibble
    scens <- lapply(scenario_list, function(s) {
        # Wrap complex elements in a list to preserve them as list-columns
        s_wrapped <- lapply(s, function(x) {
            if (length(x) > 1 || !is.atomic(x)) {
                list(x)
            } else {
                x
            }
        })
        as_tibble(s_wrapped)
    })

    dplyr::bind_rows(scens) %>%
        mutate(scenario_id = seq_len(n())) %>%
        dplyr::select(scenario_id, everything())
}
