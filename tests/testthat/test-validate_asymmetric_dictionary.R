library(testthat)

# ---------------------------------------------------------
# Valid dictionaries
# ---------------------------------------------------------

dict_A <- cbind(
  l = c(1,1,2.5,3.3,3.8),
  c = 1:5,
  r = c(2.2,2.7,3.5,5,5)
)

dict_B <- cbind(
  l = 1:7,
  c = 1:7,
  r = 1:7
)

dict_C <- cbind(
  l = 1:10,
  c = 1:10,
  r = 1:10
)

dict_D <- cbind(
  l = 0:10,
  c = 0:10,
  r = 0:10
)

# ---------------------------------------------------------
# Valid dictionaries
# ---------------------------------------------------------

test_that("Option A is valid", {
  expect_true(validate_asymmetric_dictionary(dict_A, "A"))
})

test_that("Option B is valid", {
  expect_true(validate_asymmetric_dictionary(dict_B, "B"))
})

test_that("Option C is valid", {
  expect_true(validate_asymmetric_dictionary(dict_C, "C"))
})

test_that("Option D is valid", {
  expect_true(validate_asymmetric_dictionary(dict_D, "D"))
})

test_that("Lowercase option is accepted", {
  expect_true(validate_asymmetric_dictionary(dict_A, "a"))
})

# ---------------------------------------------------------
# Matrix validation
# ---------------------------------------------------------

test_that("Input must be a matrix", {
  expect_error(
    validate_asymmetric_dictionary(
      data.frame(dict_A),
      "A"
    )
  )
})

test_that("Matrix must be numeric", {

  m <- matrix(
    letters[1:15],
    ncol = 3
  )

  expect_error(
    validate_asymmetric_dictionary(m,"A")
  )

})

test_that("Matrix cannot be empty", {

  m <- matrix(
    numeric(0),
    0,
    3
  )

  expect_error(
    validate_asymmetric_dictionary(m,"A")
  )

})

test_that("Matrix must have three columns", {

  m <- matrix(
    1:10,
    ncol = 2
  )

  expect_error(
    validate_asymmetric_dictionary(m,"A")
  )

})

test_that("NA values generate an error", {

  m <- dict_A
  m[1,1] <- NA

  expect_error(
    validate_asymmetric_dictionary(m,"A")
  )

})

test_that("Inf values generate an error", {

  m <- dict_A
  m[1,1] <- Inf

  expect_error(
    validate_asymmetric_dictionary(m,"A")
  )

})

# ---------------------------------------------------------
# Option validation
# ---------------------------------------------------------

test_that("Invalid option generates an error", {

  expect_error(
    validate_asymmetric_dictionary(
      dict_A,
      "Z"
    )
  )

})

test_that("Option must have length one", {

  expect_error(
    validate_asymmetric_dictionary(
      dict_A,
      c("A","B")
    )
  )

})

# ---------------------------------------------------------
# Dictionary structure
# ---------------------------------------------------------

test_that("Incorrect number of rows generates an error", {

  expect_error(
    validate_asymmetric_dictionary(
      dict_A[-1,],
      "A"
    )
  )

})

test_that("Incorrect modal values generate an error", {

  m <- dict_A

  m[,2] <- 2:6

  expect_error(
    validate_asymmetric_dictionary(m,"A")
  )

})

test_that("l must be <= c", {

  m <- dict_A

  m[1,1] <- 2

  expect_error(
    validate_asymmetric_dictionary(m,"A")
  )

})

test_that("c must be <= r", {

  m <- dict_A

  m[5,3] <- 4

  expect_error(
    validate_asymmetric_dictionary(m,"A")
  )

})

test_that("Lower bound is respected", {

  m <- dict_A

  m[1,1] <- 0

  expect_error(
    validate_asymmetric_dictionary(m,"A")
  )

})

test_that("Upper bound is respected", {

  m <- dict_A

  m[5,3] <- 6

  expect_error(
    validate_asymmetric_dictionary(m,"A")
  )

})
