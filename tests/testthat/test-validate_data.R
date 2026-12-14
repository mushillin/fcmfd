library(testthat)

# ============================================================
# Valid objects
# ============================================================

test_that("Valid data.frame passes", {

  df <- data.frame(
    A = 1:5,
    B = 6:10
  )

  expect_true(
    validate_data(df)
  )

})

test_that("Valid matrix passes", {

  x <- matrix(
    1:12,
    nrow = 4
  )

  expect_true(
    validate_data(x)
  )

})

test_that("Single row data.frame passes", {

  df <- data.frame(
    A = 1,
    B = 2
  )

  expect_true(
    validate_data(df)
  )

})

test_that("Single column data.frame passes", {

  df <- data.frame(
    A = 1:5
  )

  expect_true(
    validate_data(df)
  )

})

test_that("Single cell matrix passes", {

  x <- matrix(
    1,
    nrow = 1,
    ncol = 1
  )

  expect_true(
    validate_data(x)
  )

})

test_that("Character data.frame passes", {

  df <- data.frame(
    A = c("a","b"),
    B = c("c","d")
  )

  expect_true(
    validate_data(df)
  )

})

test_that("Character matrix passes", {

  x <- matrix(
    c("a","b","c","d"),
    nrow = 2
  )

  expect_true(
    validate_data(x)
  )

})

test_that("Matrix with dimnames passes", {

  x <- matrix(
    1:9,
    nrow = 3
  )

  rownames(x) <- letters[1:3]
  colnames(x) <- LETTERS[1:3]

  expect_true(
    validate_data(x)
  )

})

test_that("Data.frame with row names passes", {

  df <- data.frame(
    A = 1:3,
    B = 4:6
  )

  rownames(df) <- letters[1:3]

  expect_true(
    validate_data(df)
  )

})

# ============================================================
# Missing values
# ============================================================

test_that("NA generates error", {

  df <- data.frame(
    A = c(1, NA),
    B = c(2,3)
  )

  expect_error(
    validate_data(df)
  )

})

test_that("NA in matrix generates error", {

  x <- matrix(
    c(1,2,NA,4),
    nrow = 2
  )

  expect_error(
    validate_data(x)
  )

})

test_that("NaN generates error", {

  x <- matrix(
    c(1, NaN, 3, 4),
    nrow = 2
  )

  expect_error(
    validate_data(x)
  )

})

# ============================================================
# Wrong dimensions
# ============================================================

test_that("Zero rows generate error", {

  df <- data.frame(
    A = numeric(0),
    B = numeric(0)
  )

  expect_error(
    validate_data(df)
  )

})

test_that("Zero columns generate error", {

  x <- matrix(
    numeric(0),
    nrow = 5,
    ncol = 0
  )

  expect_error(
    validate_data(x)
  )

})

# ============================================================
# Wrong object types
# ============================================================

test_that("NULL generates error", {

  expect_error(
    validate_data(NULL)
  )

})

test_that("Vector generates error", {

  expect_error(
    validate_data(1:10)
  )

})

test_that("List generates error", {

  expect_error(
    validate_data(list(1,2,3))
  )

})

test_that("Factor generates error", {

  expect_error(
    validate_data(factor(c("A","B")))
  )

})

test_that("Logical generates error", {

  expect_error(
    validate_data(TRUE)
  )

})

test_that("Numeric generates error", {

  expect_error(
    validate_data(10)
  )

})

# ============================================================
# Missing argument
# ============================================================

test_that("Missing argument generates error", {

  expect_error(
    validate_data()
  )

})

# ============================================================
# Invisible return
# ============================================================

test_that("Returns invisible TRUE", {

  df <- data.frame(
    A = 1:3,
    B = 4:6
  )

  expect_true(
    validate_data(df)
  )

})
