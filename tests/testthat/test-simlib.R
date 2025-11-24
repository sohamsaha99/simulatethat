# Load Rsim package
library(simulatethat)

library(testthat)
library(dplyr)

context("simlib Features")

# ==============================================================================
# 1. Scenario Definition
# ==============================================================================

test_that("define_scenarios creates correct tibble", {
    scens <- define_scenarios(n = c(10, 20), mu = 0)
    expect_s3_class(scens, "tbl_df")
    expect_equal(nrow(scens), 2)
    expect_true("scenario_id" %in% names(scens))
})

test_that("scenarios_from_list handles complex parameters", {
    s1 <- list(n = 10, mat = diag(2))
    s2 <- list(n = 20, mat = diag(3))
    scens <- scenarios_from_list(list(s1, s2))

    expect_equal(nrow(scens), 2)
    expect_true(is.list(scens$mat))
    expect_equal(dim(scens$mat[[1]]), c(2, 2))
    expect_equal(dim(scens$mat[[2]]), c(3, 3))
})

# ==============================================================================
# 2. Execution & Data/Truth Split
# ==============================================================================

test_that("run_simulation handles data/truth split", {
    # Setup
    scens <- define_scenarios(n = 10)

    # Generation function returning split
    gen_split <- function(p) {
        list(
            data = list(x = 1),
            truth = list(mu = 0)
        )
    }

    # Method checking it only sees data
    method_check <- function(dat) {
        if (!is.null(dat$mu)) stop("Method saw truth!")
        if (dat$x != 1) stop("Method didn't see data!")
        1
    }

    # Evaluation checking it sees truth
    eval_check <- function(est, truth) {
        if (is.null(truth$mu)) stop("Evaluation didn't see truth!")
        c(val = est)
    }

    sim <- new_simulation("Split_Test", scens, n_reps = 1) %>%
        set_generate(gen_split) %>%
        add_method("Check", method_check) %>%
        set_evaluate(eval_check)

    res <- run_simulation(sim)
    expect_equal(nrow(res$results), 1)
})

# ==============================================================================
# 3. Parameter Handling
# ==============================================================================

test_that("fixed_param prevents expansion", {
    scens <- define_scenarios(n = 10)
    gen_fun <- function(p) list(x = 1)

    # Method expecting vector
    method_vec <- function(dat, vec) {
        length(vec)
    }

    sim <- new_simulation("Param_Test", scens, n_reps = 1) %>%
        set_generate(gen_fun) %>%
        add_method("Vec", method_vec, vec = fixed_param(c(1, 2))) %>%
        set_evaluate(function(est, dat) c(len = est))

    res <- run_simulation(sim)

    # Should be 1 row, length 2
    expect_equal(nrow(res$results), 1)
    expect_equal(res$results$len, 2)
    expect_equal(res$results$Method, "Vec_v1") # Name defaults to _v1 for complex params
})

test_that("add_method handles unused arguments gracefully", {
    scens <- define_scenarios(n = 10)
    gen_fun <- function(p) list(x = 1)

    # Method NOT accepting ... or prev_res
    method_strict <- function(dat) {
        1
    }

    sim <- new_simulation("Strict_Test", scens, n_reps = 1) %>%
        set_generate(gen_fun) %>%
        add_method("Strict", method_strict) %>%
        set_evaluate(function(est, dat) c(val = est))

    # Should not error despite run_simulation passing prev_res
    res <- run_simulation(sim)
    expect_equal(res$results$val, 1)
})

# ==============================================================================
# 4. Output Parsing
# ==============================================================================

test_that("parsers work correctly", {
    scens <- define_scenarios(n = 10)
    gen_fun <- function(p) list(x = 1)

    method_raw <- function(dat) 99
    parser_raw <- function(x) list(val = x)

    sim <- new_simulation("Parser_Test", scens, n_reps = 1) %>%
        set_generate(gen_fun) %>%
        add_method("Raw", method_raw, parser = parser_raw) %>%
        set_evaluate(function(est, dat) c(res = est$val))

    res <- run_simulation(sim)
    expect_equal(res$results$res, 99)
})

# ==============================================================================
# 5. Storage
# ==============================================================================

test_that("save_simulation creates files", {
    scens <- define_scenarios(n = 10)
    gen_fun <- function(p) list(x = 1)
    sim <- new_simulation("Save_Test", scens, n_reps = 1) %>%
        set_generate(gen_fun) %>%
        add_method("Dummy", function(dat) 1) %>%
        set_evaluate(function(est, dat) c(val = 1))

    res <- run_simulation(sim)

    test_dir <- tempdir()
    save_path <- save_simulation(res, base_dir = test_dir)

    expect_true(dir.exists(save_path))
    expect_true(file.exists(file.path(save_path, "results.rds")))
    expect_true(file.exists(file.path(save_path, "info.txt")))
})
