library(testthat)

# ============================================================
# Convergence
# ============================================================

test_that("Identical matrices converge", {

  U_old <- matrix(
    c(
      0.2, 0.8,
      0.6, 0.4
    ),
    nrow = 2,
    byrow = TRUE
  )

  U_new <- U_old

  expect_true(
    check_convergence(U_old, U_new)
  )

})

test_that("Very small difference converges", {

  U_old <- matrix(
    c(
      0.2, 0.8,
      0.6, 0.4
    ),
    nrow = 2,
    byrow = TRUE
  )

  U_new <- U_old + 1e-8

  expect_true(
    check_convergence(
      U_old,
      U_new,
      epsilon = 1e-6
    )
  )

})

test_that("Difference equal to epsilon does not converge", {

  U_old <- matrix(
    0,
    nrow = 2,
    ncol = 2
  )

  U_new <- matrix(
    1e-6,
    nrow = 2,
    ncol = 2
  )

  expect_false(
    check_convergence(
      U_old,
      U_new,
      epsilon = 1e-6
    )
  )

})

test_that("Large difference does not converge", {

  U_old <- matrix(
    0,
    nrow = 3,
    ncol = 2
  )

  U_new <- matrix(
    1,
    nrow = 3,
    ncol = 2
  )

  expect_false(
    check_convergence(
      U_old,
      U_new,
      epsilon = 1e-6
    )
  )

})

# ============================================================
# Different epsilon values
# ============================================================

test_that("Large epsilon allows convergence", {

  U_old <- matrix(
    c(
      0.1, 0.9,
      0.4, 0.6
    ),
    nrow = 2,
    byrow = TRUE
  )

  U_new <- U_old + 0.01

  expect_true(
    check_convergence(
      U_old,
      U_new,
      epsilon = 0.1
    )
  )

})

test_that("Small epsilon rejects convergence", {

  U_old <- matrix(
    c(
      0.1, 0.9,
      0.4, 0.6
    ),
    nrow = 2,
    byrow = TRUE
  )

  U_new <- U_old + 1e-5

  expect_false(
    check_convergence(
      U_old,
      U_new,
      epsilon = 1e-8
    )
  )

})

# ============================================================
# Input validation
# ============================================================

test_that("U_old must be a matrix", {

  U_old <- data.frame(
    a = c(0.2,0.6),
    b = c(0.8,0.4)
  )

  U_new <- as.matrix(U_old)

  expect_error(
    check_convergence(
      U_old,
      U_new
    ),
    "must be matrices"
  )

})

test_that("U_new must be a matrix", {

  U_old <- matrix(
    c(0.2,0.8),
    nrow = 1
  )

  U_new <- data.frame(
    a = c(0.2),
    b = c(0.8)
  )

  expect_error(
    check_convergence(
      U_old,
      U_new
    ),
    "must be matrices"
  )

})

test_that("Matrices must have identical dimensions", {

  U_old <- matrix(
    1,
    nrow = 2,
    ncol = 2
  )

  U_new <- matrix(
    1,
    nrow = 3,
    ncol = 2
  )

  expect_error(
    check_convergence(
      U_old,
      U_new
    ),
    "identical dimensions"
  )

})

test_that("epsilon must be positive", {

  U_old <- diag(2)

  U_new <- diag(2)

  expect_error(
    check_convergence(
      U_old,
      U_new,
      epsilon = 0
    ),
    "positive"
  )

})

test_that("Negative epsilon generates error", {

  U_old <- diag(2)

  U_new <- diag(2)

  expect_error(
    check_convergence(
      U_old,
      U_new,
      epsilon = -1
    ),
    "positive"
  )

})

# ============================================================
# Matrix sizes
# ============================================================

test_that("Works for 1x1 matrix", {

  U_old <- matrix(0.5)

  U_new <- matrix(0.5)

  expect_true(
    check_convergence(
      U_old,
      U_new
    )
  )

})

test_that("Works for larger matrices", {

  set.seed(123)

  U_old <- matrix(
    runif(100),
    nrow = 20
  )

  U_new <- U_old

  expect_true(
    check_convergence(
      U_old,
      U_new
    )
  )

})
