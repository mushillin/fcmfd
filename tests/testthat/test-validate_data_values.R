library(testthat)

# ============================================================
# Helper dictionaries
# ============================================================

dict_A <- default_symmetric_dictionary("A")
dict_B <- default_symmetric_dictionary("B")
dict_C <- default_symmetric_dictionary("C")
dict_D <- default_symmetric_dictionary("D")

# ============================================================
# Valid data
# ============================================================

test_that("Valid data.frame passes", {

  data <- data.frame(
    A = c(1, 2, 3),
    B = c(4, 5, 1)
  )

  expect_true(
    validate_data_values(data, dict_A)
  )

})

test_that("Valid matrix passes", {

  data <- matrix(
    c(1,2,3,4,5,1),
    nrow = 3
  )

  expect_true(
    validate_data_values(data, dict_A)
  )

})

test_that("Repeated values are accepted", {

  data <- matrix(
    rep(3, 20),
    nrow = 5
  )

  expect_true(
    validate_data_values(data, dict_A)
  )

})

test_that("Character values matching dictionary pass", {

  data <- data.frame(
    A = c("1","2","3"),
    B = c("4","5","1")
  )

  expect_true(
    validate_data_values(data, dict_A)
  )

})

# ============================================================
# Different dictionaries
# ============================================================

test_that("Option B dictionary passes", {

  data <- matrix(
    c(1,3,5,7),
    nrow = 2
  )

  expect_true(
    validate_data_values(data, dict_B)
  )

})

test_that("Option C dictionary passes", {

  data <- matrix(
    c(1,5,8,10),
    nrow = 2
  )

  expect_true(
    validate_data_values(data, dict_C)
  )

})

test_that("Option D dictionary passes", {

  data <- matrix(
    c(0,2,5,10),
    nrow = 2
  )

  expect_true(
    validate_data_values(data, dict_D)
  )

})

# ============================================================
# Invalid values
# ============================================================

test_that("Invalid value generates error", {

  data <- matrix(
    c(1,2,6),
    nrow = 3
  )

  expect_error(
    validate_data_values(data, dict_A),
    "Invalid values"
  )

})

test_that("Several invalid values generate error", {

  data <- matrix(
    c(6,7,8),
    nrow = 3
  )

  expect_error(
    validate_data_values(data, dict_A),
    "Invalid values"
  )

})

test_that("Negative values generate error", {

  data <- matrix(
    c(-1,1,2),
    nrow = 3
  )

  expect_error(
    validate_data_values(data, dict_A)
  )

})

test_that("Decimal values generate error", {

  data <- matrix(
    c(1.5,2,3),
    nrow = 3
  )

  expect_error(
    validate_data_values(data, dict_A)
  )

})

test_that("Character outside dictionary generates error", {

  data <- data.frame(
    A = c("A","B"),
    B = c("1","2")
  )

  expect_error(
    validate_data_values(data, dict_A)
  )

})

# ============================================================
# Boundary values
# ============================================================

test_that("Minimum and maximum values are accepted", {

  data <- matrix(
    c(1,5),
    nrow = 1
  )

  expect_true(
    validate_data_values(data, dict_A)
  )

})

test_that("Dictionary D accepts zero", {

  data <- matrix(
    c(0,10),
    nrow = 1
  )

  expect_true(
    validate_data_values(data, dict_D)
  )

})

# ============================================================
# Invisible return
# ============================================================

test_that("Function returns invisible TRUE", {

  data <- matrix(
    c(1,2,3),
    nrow = 3
  )

  expect_true(
    validate_data_values(data, dict_A)
  )

})
