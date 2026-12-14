library(testthat)

# ==============================================================================
# Block 1
# Auxiliary objects and mocks
# ==============================================================================

make_fuzzy_data <- function(n = 5) {

  lapply(
    seq_len(n),
    function(i) {
      matrix(
        c(
          1, 2, 3,
          2, 3, 4,
          3, 4, 5
        ),
        nrow = 3,
        ncol = 3,
        byrow = TRUE
      )
    }
  )

}

# ------------------------------------------------------------------------------
# Mock clustering result
# ------------------------------------------------------------------------------

make_clustering_result <- function(k) {

  U <- matrix(
    1 / k,
    nrow = 5,
    ncol = k
  )

  prototypes <- lapply(
    seq_len(k),
    function(g) {

      matrix(
        c(
          1, 2, 3,
          2, 3, 4,
          3, 4, 5
        ),
        nrow = 3,
        ncol = 3,
        byrow = TRUE
      )

    }
  )

  list(
    U = U,
    prototypes = prototypes,
    wc = 0.5,
    ws = 0.5
  )

}

# ==============================================================================
# Block 2
# Normal operation
# ==============================================================================

test_that("Returns a valid result for multiple candidate k values", {

  fuzzy_data <- make_fuzzy_data()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(
    fuzzy_data,
    k,
    m,
    epsilon,
    max_iter,
    n_init,
    seed
    ) {

      make_clustering_result(k)

    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(
    fuzzy_data,
    U,
    prototypes,
    wc,
    ws,
    m
    ) {

      1 / ncol(U)

    }
  )

  result <- select_optimal_k(
    fuzzy_data = fuzzy_data,
    k_values = 2:4,
    verbose = FALSE
  )

  expect_type(
    result,
    "list"
  )

  expect_named(
    result,
    c(
      "best_k",
      "best_index",
      "k_values",
      "xb_values",
      "results"
    )
  )

  expect_equal(
    result$k_values,
    c(2, 3, 4)
  )

  expect_equal(
    result$xb_values,
    c(0.5, 1 / 3, 0.25)
  )

  expect_equal(
    result$best_k,
    4
  )

  expect_equal(
    result$best_index,
    3
  )

  expect_length(
    result$results,
    3
  )

})

# ==============================================================================
# Block 3
# Input validation
# ==============================================================================

test_that("Errors if fuzzy_data is not a non-empty list", {

  expect_error(
    select_optimal_k(
      fuzzy_data = NULL,
      k_values = 2:3
    ),
    "'fuzzy_data' must be a non-empty list."
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if k_values is not numeric", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = c("2", "3")
    ),
    "'k_values' must be a non-empty numeric vector."
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if k_values is empty", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = numeric(0)
    ),
    "'k_values' must be a non-empty numeric vector."
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if k_values contains non-finite values", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = c(2, Inf)
    ),
    "'k_values' must contain only finite values."
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if k_values contains values below two", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = c(1, 2)
    ),
    "greater than or equal to 2"
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if k_values contains non-integer values", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = c(2, 2.5)
    ),
    "'k_values' must contain integer values."
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if k_values exceeds number of observations", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(n = 3),
      k_values = 4
    ),
    "cannot exceed the number of observations"
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if m is invalid", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = 2,
      m = 1
    ),
    "greater than 1"
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if epsilon is invalid", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = 2,
      epsilon = 0
    ),
    "positive"
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if max_iter is invalid", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = 2,
      max_iter = 1.5
    ),
    "positive integer"
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if n_init is invalid", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = 2,
      n_init = 0
    ),
    "positive integer"
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if seed is invalid", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = 2,
      seed = c(1, 2)
    ),
    "NULL or a single finite numeric value"
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if verbose is invalid", {

  expect_error(
    select_optimal_k(
      fuzzy_data = make_fuzzy_data(),
      k_values = 2,
      verbose = NA
    ),
    "TRUE or FALSE"
  )

})

# ==============================================================================
# Block 4
# Candidate handling and internal consistency
# ==============================================================================

test_that("Sorts and removes duplicated candidate k values", {

  fuzzy_data <- make_fuzzy_data(n = 6)

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(
    fuzzy_data,
    k,
    m,
    epsilon,
    max_iter,
    n_init,
    seed
    ) {

      make_clustering_result(k)

    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(
    fuzzy_data,
    U,
    prototypes,
    wc,
    ws,
    m
    ) {

      1 / ncol(U)

    }
  )

  result <- select_optimal_k(
    fuzzy_data = fuzzy_data,
    k_values = c(4, 2, 4, 3, 2),
    verbose = FALSE
  )

  expect_equal(
    result$k_values,
    c(2, 3, 4)
  )

  expect_length(
    result$results,
    3
  )

  expect_length(
    result$xb_values,
    3
  )

})

# ------------------------------------------------------------------------------

test_that("Accepts a single candidate k", {

  fuzzy_data <- make_fuzzy_data()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(
    fuzzy_data,
    k,
    m,
    epsilon,
    max_iter,
    n_init,
    seed
    ) {

      make_clustering_result(k)

    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(
    fuzzy_data,
    U,
    prototypes,
    wc,
    ws,
    m
    ) {

      0.25

    }
  )

  result <- select_optimal_k(
    fuzzy_data = fuzzy_data,
    k_values = 2,
    verbose = FALSE
  )

  expect_equal(
    result$best_k,
    2
  )

  expect_equal(
    result$best_index,
    1
  )

  expect_equal(
    result$k_values,
    2
  )

})

# ------------------------------------------------------------------------------

test_that("Passes algorithm parameters correctly", {

  fuzzy_data <- make_fuzzy_data()

  calls <- list()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(
    fuzzy_data,
    k,
    m,
    epsilon,
    max_iter,
    n_init,
    seed
    ) {

      calls[[length(calls) + 1]] <<- list(
        k = k,
        m = m,
        epsilon = epsilon,
        max_iter = max_iter,
        n_init = n_init,
        seed = seed
      )

      make_clustering_result(k)

    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(...) {

      1

    }
  )

  select_optimal_k(
    fuzzy_data = fuzzy_data,
    k_values = c(2, 3),
    m = 2.5,
    epsilon = 1e-5,
    max_iter = 50,
    n_init = 3,
    seed = 123,
    verbose = FALSE
  )

  expect_equal(
    length(calls),
    2
  )

  expect_equal(
    calls[[1]]$m,
    2.5
  )

  expect_equal(
    calls[[1]]$epsilon,
    1e-5
  )

  expect_equal(
    calls[[1]]$max_iter,
    50
  )

  expect_equal(
    calls[[1]]$n_init,
    3
  )

  expect_equal(
    calls[[1]]$seed,
    123
  )

})

# ==============================================================================
# Block 5
# Extreme cases and internal errors
# ==============================================================================

test_that("Errors if clustering algorithm returns invalid object", {

  fuzzy_data <- make_fuzzy_data()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(...) {

      list(
        U = matrix(0, 1, 1)
      )

    }
  )

  expect_error(
    select_optimal_k(
      fuzzy_data = fuzzy_data,
      k_values = 2,
      verbose = FALSE
    ),
    "returned an invalid object"
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if all candidate solutions are degenerate (Inf)", {

  fuzzy_data <- make_fuzzy_data()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(fuzzy_data, k, m, epsilon, max_iter, n_init, seed) {
      make_clustering_result(k)
    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(...) Inf
  )

  expect_error(
    select_optimal_k(
      fuzzy_data = fuzzy_data,
      k_values = 2,
      verbose = FALSE
    ),
    "degenerate"
  )

})

# ------------------------------------------------------------------------------

test_that("Excludes degenerate k (Inf) from the selection", {

  fuzzy_data <- make_fuzzy_data()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(fuzzy_data, k, m, epsilon, max_iter, n_init, seed) {
      make_clustering_result(k)
    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(fuzzy_data, U, prototypes, wc, ws, m) {
      if (ncol(U) >= 4) Inf else 1 / ncol(U)
    }
  )

  result <- select_optimal_k(
    fuzzy_data = fuzzy_data,
    k_values = 2:4,
    verbose = FALSE
  )

  expect_equal(result$xb_values, c(0.5, 1 / 3, Inf))
  expect_equal(result$best_k, 3)
  expect_equal(result$best_index, 2)

})

# ------------------------------------------------------------------------------

test_that("Errors if Xie-Beni index is NaN", {

  fuzzy_data <- make_fuzzy_data()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(fuzzy_data, k, m, epsilon, max_iter, n_init, seed) {
      make_clustering_result(k)
    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(...) NaN
  )

  expect_error(
    select_optimal_k(
      fuzzy_data = fuzzy_data,
      k_values = 2,
      verbose = FALSE
    ),
    "Xie-Beni index returned an invalid value"
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if Xie-Beni index is negative", {

  fuzzy_data <- make_fuzzy_data()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(fuzzy_data, k, m, epsilon, max_iter, n_init, seed) {
      make_clustering_result(k)
    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(...) -1
  )

  expect_error(
    select_optimal_k(
      fuzzy_data = fuzzy_data,
      k_values = 2,
      verbose = FALSE
    ),
    "Xie-Beni index returned an invalid value"
  )

})

# ------------------------------------------------------------------------------

test_that("Errors if Xie-Beni index has invalid length", {

  fuzzy_data <- make_fuzzy_data()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(...) {

      make_clustering_result(2)

    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(...) {

      c(0.1, 0.2)

    }
  )

  expect_error(
    select_optimal_k(
      fuzzy_data = fuzzy_data,
      k_values = 2,
      verbose = FALSE
    ),
    "Xie-Beni index returned an invalid value"
  )

})

# ------------------------------------------------------------------------------

test_that("Verbose output is generated when requested", {

  fuzzy_data <- make_fuzzy_data()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(...) {

      make_clustering_result(2)

    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(...) {

      0.25

    }
  )

  expect_output(

    select_optimal_k(
      fuzzy_data = fuzzy_data,
      k_values = 2,
      verbose = TRUE
    ),

    "Evaluating k = 2"

  )

})

# ------------------------------------------------------------------------------

test_that("Verbose output reports the optimal number of clusters", {

  fuzzy_data <- make_fuzzy_data()

  mockery::stub(
    select_optimal_k,
    "fkm_f_algorithm",
    function(...) {

      make_clustering_result(2)

    }
  )

  mockery::stub(
    select_optimal_k,
    "compute_xie_beni_index",
    function(...) {

      0.25

    }
  )

  expect_output(

    select_optimal_k(
      fuzzy_data = fuzzy_data,
      k_values = 2,
      verbose = TRUE
    ),

    "Optimal number of clusters: 2"

  )

})

