library(testthat)

make_valid_U <- function() {

  matrix(

    c(
      0.40,0.60,
      0.20,0.80,
      0.75,0.25
    ),

    byrow = TRUE,

    ncol = 2

  )

}

test_that("initialize_U returns a valid membership matrix", {

  U <- initialize_U(

    n = 20,

    k = 3,

    seed = 123

  )

  expect_true(is.matrix(U))

  expect_equal(dim(U), c(20,3))

  expect_true(

    all(U >= 0)

  )

  expect_equal(

    rowSums(U),

    rep(1,20),

    tolerance = sqrt(.Machine$double.eps)

  )

})

test_that("initialize_U is reproducible with the same seed", {

  U1 <- initialize_U(

    30,

    4,

    seed = 100

  )

  U2 <- initialize_U(

    30,

    4,

    seed = 100

  )

  expect_equal(U1,U2)

})

test_that("Different seeds generate different memberships", {

  U1 <- initialize_U(

    20,

    2,

    seed = 1

  )

  U2 <- initialize_U(

    20,

    2,

    seed = 2

  )

  expect_false(

    identical(U1,U2)

  )

})

test_that("Invalid n", {

  expect_error(

    initialize_U(0,2),

    "'n'"

  )

  expect_error(

    initialize_U(-1,2),

    "'n'"

  )

  expect_error(

    initialize_U(2.5,2),

    "'n'"

  )

  expect_error(

    initialize_U("10",2),

    "'n'"

  )

})

test_that("Invalid k", {

  expect_error(

    initialize_U(10,0),

    "'k'"

  )

  expect_error(

    initialize_U(10,-2),

    "'k'"

  )

  expect_error(

    initialize_U(10,2.4),

    "'k'"

  )

})

test_that("Invalid seed", {

  expect_error(

    initialize_U(

      10,

      2,

      seed = c(1,2)

    ),

    "'seed'"

  )

  expect_error(

    initialize_U(

      10,

      2,

      seed = "abc"

    ),

    "'seed'"

  )

})

test_that("normalize_membership normalizes rows", {

  U <- matrix(

    c(

      2,2,

      1,3

    ),

    byrow = TRUE,

    ncol = 2

  )

  U2 <- normalize_membership(U)

  expect_equal(

    rowSums(U2),

    c(1,1)

  )

})

test_that("normalize_membership detects zero rows", {

  U <- matrix(

    c(

      0,0,

      1,2

    ),

    byrow = TRUE,

    ncol = 2

  )

  expect_error(

    normalize_membership(U),

    "Unable to normalize"

  )

})

test_that("validate_membership_matrix accepts a valid matrix", {

  expect_invisible(

    validate_membership_matrix(

      make_valid_U()

    )

  )

})

test_that("Rows not summing to one produce an error", {

  U <- matrix(

    c(

      0.20,0.20,

      0.40,0.60

    ),

    byrow = TRUE,

    ncol = 2

  )

  expect_error(

    validate_membership_matrix(U),

    "Rows of the membership matrix"

  )

})

test_that("Non-finite memberships produce an error", {

  U <- make_valid_U()

  U[1,1] <- NA

  expect_error(

    validate_membership_matrix(U),

    "Membership matrix contains non-finite values."

  )

})

test_that("Tiny numerical deviations are accepted", {

  U <- make_valid_U()

  U[1,1] <- U[1,1] + 1e-16

  U[1,2] <- U[1,2] - 1e-16

  expect_invisible(

    validate_membership_matrix(U)

  )

})

test_that("Large numerical deviations are rejected", {

  U <- make_valid_U()

  U[1,1] <- 0.80

  U[1,2] <- 0.40

  expect_error(

    validate_membership_matrix(U),

    "Rows of the membership matrix"

  )

})

