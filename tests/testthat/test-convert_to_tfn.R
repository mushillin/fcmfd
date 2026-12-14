library(testthat)

# ============================================================
# Helper dictionary
# ============================================================

dict_A <- default_symmetric_dictionary("A")

# ============================================================
# Basic functionality
# ============================================================

test_that("Returns a list", {

  data <- data.frame(
    V1 = c(1, 2),
    V2 = c(3, 4)
  )

  out <- convert_to_tfn(data, dict_A)

  expect_type(out, "list")
  expect_length(out, 2)

})

test_that("Each observation is a matrix", {

  data <- data.frame(
    V1 = c(1,2),
    V2 = c(3,4)
  )

  out <- convert_to_tfn(data, dict_A)

  expect_true(is.matrix(out[[1]]))
  expect_true(is.matrix(out[[2]]))

})

test_that("Matrix dimensions are correct", {

  data <- data.frame(
    A = c(1,2),
    B = c(3,4),
    C = c(5,1)
  )

  out <- convert_to_tfn(data, dict_A)

  expect_equal(dim(out[[1]]), c(3,3))
  expect_equal(dim(out[[2]]), c(3,3))

})

test_that("Column names are l, c, r", {

  data <- data.frame(
    A = 1,
    B = 2
  )

  out <- convert_to_tfn(data, dict_A)

  expect_equal(
    colnames(out[[1]]),
    c("l","c","r")
  )

})

# ============================================================
# Exact conversion
# ============================================================

test_that("Dictionary values are correctly assigned", {

  data <- data.frame(
    A = 1,
    B = 5
  )

  out <- convert_to_tfn(data, dict_A)

  expect_equal(
    out[[1]][1, ],
    dict_A[["1"]]
  )

  expect_equal(
    out[[1]][2, ],
    dict_A[["5"]]
  )

})

test_that("Character values are accepted", {

  data <- data.frame(
    A = c("1","2"),
    B = c("4","5")
  )

  out <- convert_to_tfn(data, dict_A)

  expect_equal(
    out[[1]][1, ],
    dict_A[["1"]]
  )

})

test_that("Matrix input is accepted", {

  data <- matrix(
    c(
      1,3,
      2,5
    ),
    nrow = 2,
    byrow = TRUE
  )

  out <- convert_to_tfn(data, dict_A)

  expect_length(out,2)

})

# ============================================================
# Different dictionaries
# ============================================================

test_that("Dictionary B works", {

  dict <- default_symmetric_dictionary("B")

  data <- data.frame(
    A = c(1,7),
    B = c(4,5)
  )

  out <- convert_to_tfn(data, dict)

  expect_length(out,2)

})

test_that("Dictionary D works", {

  dict <- default_symmetric_dictionary("D")

  data <- data.frame(
    A = c(0,10),
    B = c(5,8)
  )

  out <- convert_to_tfn(data, dict)

  expect_length(out,2)

})

# ============================================================
# Error branch
# ============================================================

test_that("Unknown value generates error", {

  data <- data.frame(
    A = c(1,9),
    B = c(2,3)
  )

  expect_error(

    convert_to_tfn(
      data,
      dict_A
    ),

    "Value not found"

  )

})

# ============================================================
# Single observation
# ============================================================

test_that("One observation works", {

  data <- data.frame(
    A = 1,
    B = 2,
    C = 5
  )

  out <- convert_to_tfn(data, dict_A)

  expect_length(out,1)

})

test_that("One variable works", {

  data <- data.frame(
    A = c(1,2,3)
  )

  out <- convert_to_tfn(data, dict_A)

  expect_length(out,3)

  expect_equal(
    dim(out[[1]]),
    c(1,3)
  )

})

# ============================================================
# Output structure
# ============================================================

test_that("Output contains no missing values", {

  data <- data.frame(
    A = c(1,2),
    B = c(3,4)
  )

  out <- convert_to_tfn(data, dict_A)

  expect_false(anyNA(out[[1]]))
  expect_false(anyNA(out[[2]]))

})

test_that("Output is numeric", {

  data <- data.frame(
    A = c(1,2),
    B = c(3,4)
  )

  out <- convert_to_tfn(data, dict_A)

  expect_type(
    out[[1]],
    "double"
  )

})

test_that("Returned matrices have three columns", {

  data <- data.frame(
    A = c(1,2),
    B = c(3,4)
  )

  out <- convert_to_tfn(data, dict_A)

  expect_equal(
    ncol(out[[1]]),
    3
  )

})
