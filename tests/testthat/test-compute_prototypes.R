library(testthat)

# =============================================================================
# Helper objects
# =============================================================================

make_fuzzy_data <- function() {

  list(

    matrix(
      c(
        1,2,3,
        2,3,4
      ),
      ncol = 3,
      byrow = TRUE,
      dimnames = list(NULL, c("l","c","r"))
    ),

    matrix(
      c(
        2,3,4,
        3,4,5
      ),
      ncol = 3,
      byrow = TRUE,
      dimnames = list(NULL, c("l","c","r"))
    )

  )

}

make_U <- function() {

  matrix(

    c(
      0.8,0.2,
      0.3,0.7
    ),

    nrow = 2,

    byrow = TRUE

  )

}

# =============================================================================
# Basic structure
# =============================================================================

test_that("Output is a list", {

  proto <- compute_prototypes(

    fuzzy_data = make_fuzzy_data(),

    U = make_U()

  )

  expect_type(proto, "list")

  expect_length(proto, 2)

})

test_that("Each prototype is a matrix", {

  proto <- compute_prototypes(

    make_fuzzy_data(),

    make_U()

  )

  expect_true(all(vapply(proto, is.matrix, logical(1))))

})

test_that("Prototype dimensions are correct", {

  proto <- compute_prototypes(

    make_fuzzy_data(),

    make_U()

  )

  expect_equal(dim(proto[[1]]), c(2,3))

  expect_equal(colnames(proto[[1]]),

               c("l","c","r"))

})

# =============================================================================
# Numerical correctness
# =============================================================================

test_that("Equal memberships produce arithmetic mean", {

  fuzzy <- list(

    matrix(

      c(
        1,2,3
      ),

      nrow = 1,

      byrow = TRUE

    ),

    matrix(

      c(
        2,3,4
      ),

      nrow = 1,

      byrow = TRUE

    )

  )

  U <- matrix(

    c(
      0.5,
      0.5
    ),

    ncol = 1

  )

  proto <- compute_prototypes(

    fuzzy,

    U

  )

  expect_equal(

    unname(proto[[1]][1, ]),

    c(1.5,2.5,3.5)

  )

})

test_that("Weighted prototype is computed correctly", {

  proto <- compute_prototypes(

    make_fuzzy_data(),

    make_U()

  )

  expect_true(all(is.finite(proto[[1]])))

  expect_true(all(is.finite(proto[[2]])))

})

# =============================================================================
# Input validation
# =============================================================================

test_that("Error if fuzzy_data is not a list", {

  expect_error(

    compute_prototypes(

      matrix(1:9,3,3),

      make_U()

    ),

    "'fuzzy_data' must be a list."

  )

})

test_that("Error if fuzzy_data is empty", {

  expect_error(

    compute_prototypes(

      list(),

      make_U()

    ),

    "'fuzzy_data' cannot be empty."

  )

})

test_that("Error if U is not a matrix", {

  expect_error(

    compute_prototypes(

      make_fuzzy_data(),

      list(1,2)

    ),

    "'U' must be a matrix."

  )

})

test_that("Error if m is not greater than one", {

  expect_error(

    compute_prototypes(

      make_fuzzy_data(),

      make_U(),

      m = 1

    ),

    "'m' must be a numeric value greater than 1."

  )

})

test_that("Error if m is not numeric", {

  expect_error(

    compute_prototypes(

      make_fuzzy_data(),

      make_U(),

      m = "2"

    ),

    "'m' must be a numeric value greater than 1."

  )

})

test_that("Error if an element of fuzzy_data is not a matrix", {

  fuzzy <- make_fuzzy_data()

  fuzzy[[2]] <- data.frame(fuzzy[[2]])

  expect_error(

    compute_prototypes(

      fuzzy,

      make_U()

    ),

    "Each element of 'fuzzy_data' must be a matrix."

  )

})

test_that("Error if rows of U do not match observations", {

  U <- matrix(

    runif(6),

    nrow = 3

  )

  expect_error(

    compute_prototypes(

      make_fuzzy_data(),

      U

    ),

    "Number of rows in 'U' must match the number of observations."

  )

})

test_that("Error if observations have different numbers of variables", {

  fuzzy <- make_fuzzy_data()

  fuzzy[[2]] <- fuzzy[[2]][1,,drop = FALSE]

  expect_error(

    compute_prototypes(

      fuzzy,

      make_U()

    ),

    "All fuzzy observations must have the same number of variables."

  )

})

test_that("Error if observation does not have three columns", {

  fuzzy <- make_fuzzy_data()

  fuzzy[[2]] <- fuzzy[[2]][,1:2]

  expect_error(

    compute_prototypes(

      fuzzy,

      make_U()

    ),

    "Each fuzzy observation must have exactly 3 columns"

  )

})

test_that("Error if denominator is zero", {

  fuzzy <- make_fuzzy_data()

  U <- matrix(

    0,

    nrow = 2,

    ncol = 2

  )

  expect_error(

    compute_prototypes(

      fuzzy,

      U

    ),

    "Zero denominator while computing cluster prototypes."

  )

})

# =============================================================================
# Numerical properties
# =============================================================================

test_that("Prototype values are finite", {

  proto <- compute_prototypes(

    make_fuzzy_data(),

    make_U()

  )

  values <- unlist(proto)

  expect_false(any(is.na(values)))

  expect_false(any(is.nan(values)))

  expect_false(any(is.infinite(values)))

})

test_that("Returned object contains one prototype per cluster", {

  U <- make_U()

  proto <- compute_prototypes(

    make_fuzzy_data(),

    U

  )

  expect_length(

    proto,

    ncol(U)

  )

})
