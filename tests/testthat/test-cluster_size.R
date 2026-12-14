library(testthat)

# ==============================================================================
# Helper functions
# ==============================================================================

# ------------------------------------------------------------------------------
# Membership matrix
# ------------------------------------------------------------------------------

make_membership_matrix <- function() {

  matrix(

    c(

      0.90, 0.10,
      0.20, 0.80,
      0.60, 0.40,
      0.10, 0.90,
      0.70, 0.30

    ),

    nrow = 5,

    byrow = TRUE

  )

}

# ------------------------------------------------------------------------------
# Valid fcmTFN object
# ------------------------------------------------------------------------------

make_fcm_object <- function() {

  structure(

    list(

      U = make_membership_matrix()

    ),

    class = "fcmTFN"

  )

}

# ------------------------------------------------------------------------------
# Membership matrix with ties
# ------------------------------------------------------------------------------

make_tie_membership_matrix <- function() {

  matrix(

    c(

      0.50, 0.50,
      0.50, 0.50,
      0.50, 0.50

    ),

    nrow = 3,

    byrow = TRUE

  )

}

# ------------------------------------------------------------------------------
# Membership matrix with a single cluster
# ------------------------------------------------------------------------------

make_single_cluster_matrix <- function() {

  matrix(

    c(

      1,
      1,
      1,
      1

    ),

    ncol = 1

  )

}

# ------------------------------------------------------------------------------
# Membership matrix with invalid row sums
# ------------------------------------------------------------------------------

make_invalid_membership_matrix <- function() {

  matrix(

    c(

      0.30, 0.30,
      0.40, 0.40,
      0.20, 0.20

    ),

    nrow = 3,

    byrow = TRUE

  )

}

# ==============================================================================
# Block 2
# Normal behavior
# ==============================================================================

test_that("Returns a data.frame", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_s3_class(result, "data.frame")

})

# ------------------------------------------------------------------------------

test_that("Returns the expected columns", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_equal(

    names(result),

    c(

      "Cluster",

      "Hard_Size",

      "Fuzzy_Size"

    )

  )

})

# ------------------------------------------------------------------------------

test_that("Returns one row per cluster", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_equal(

    nrow(result),

    ncol(object$U)

  )

})

# ------------------------------------------------------------------------------

test_that("Hard cluster sizes sum to the number of observations", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_equal(

    sum(result$Hard_Size),

    nrow(object$U)

  )

})

# ------------------------------------------------------------------------------

test_that("Fuzzy cluster sizes sum to the number of observations", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_equal(

    sum(result$Fuzzy_Size),

    nrow(object$U),

    tolerance = 1e-3

  )

})

# ------------------------------------------------------------------------------

test_that("Cluster labels are correctly generated", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_equal(

    result$Cluster,

    c(

      "Cluster_1",

      "Cluster_2"

    )

  )

})

# ------------------------------------------------------------------------------

test_that("Hard_Size is integer-valued", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_true(

    all(result$Hard_Size == as.integer(result$Hard_Size))

  )

})

# ------------------------------------------------------------------------------

test_that("Fuzzy_Size is numeric", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_true(

    is.numeric(result$Fuzzy_Size)

  )

})

# ------------------------------------------------------------------------------

test_that("Results are reproducible", {

  object <- make_fcm_object()

  result1 <- cluster_size(object)

  result2 <- cluster_size(object)

  expect_equal(

    result1,

    result2

  )

})

# ==============================================================================
# Block 3
# Input validation
# ==============================================================================

test_that("Error if object is not an fcmTFN object", {

  object <- list(
    U = make_membership_matrix()
  )

  expect_error(

    cluster_size(object),

    "Argument 'object' must be an object of class 'fcmTFN'."

  )

})

# ------------------------------------------------------------------------------

test_that("Error if object is NULL", {

  expect_error(

    cluster_size(NULL),

    "Argument 'object' must be an object of class 'fcmTFN'."

  )

})

# ------------------------------------------------------------------------------

test_that("Error if membership matrix U is missing", {

  object <- structure(

    list(),

    class = "fcmTFN"

  )

  expect_error(

    cluster_size(object),

    "Membership matrix 'U' was not found."

  )

})

# ------------------------------------------------------------------------------

test_that("Error if U is not a matrix", {

  object <- structure(

    list(

      U = list(
        c(0.5, 0.5),
        c(0.4, 0.6)
      )

    ),

    class = "fcmTFN"

  )

  expect_error(

    cluster_size(object),

    "Component 'U' must be a numeric matrix."

  )

})

# ------------------------------------------------------------------------------

test_that("Error if U is not numeric", {

  object <- structure(

    list(

      U = matrix(

        c(
          "0.5", "0.5",
          "0.4", "0.6"
        ),

        nrow = 2,

        byrow = TRUE

      )

    ),

    class = "fcmTFN"

  )

  expect_error(

    cluster_size(object),

    "Component 'U' must be a numeric matrix."

  )

})

# ------------------------------------------------------------------------------

test_that("Error if U has zero rows", {

  U <- matrix(

    numeric(0),

    nrow = 0,

    ncol = 2

  )

  object <- structure(

    list(U = U),

    class = "fcmTFN"

  )

  expect_error(

    cluster_size(object),

    "Membership matrix 'U' cannot be empty."

  )

})

# ------------------------------------------------------------------------------

test_that("Error if U has zero columns", {

  U <- matrix(

    numeric(0),

    nrow = 5,

    ncol = 0

  )

  object <- structure(

    list(U = U),

    class = "fcmTFN"

  )

  expect_error(

    cluster_size(object),

    "Membership matrix 'U' cannot be empty."

  )

})

# ------------------------------------------------------------------------------

test_that("Error if U contains NA", {

  U <- make_membership_matrix()

  U[1, 1] <- NA_real_

  object <- structure(

    list(U = U),

    class = "fcmTFN"

  )

  expect_error(

    cluster_size(object),

    "Membership matrix 'U' contains non-finite values."

  )

})

# ------------------------------------------------------------------------------

test_that("Error if U contains NaN", {

  U <- make_membership_matrix()

  U[1, 1] <- NaN

  object <- structure(

    list(U = U),

    class = "fcmTFN"

  )

  expect_error(

    cluster_size(object),

    "Membership matrix 'U' contains non-finite values."

  )

})

# ------------------------------------------------------------------------------

test_that("Error if U contains positive infinity", {

  U <- make_membership_matrix()

  U[1, 1] <- Inf

  object <- structure(

    list(U = U),

    class = "fcmTFN"

  )

  expect_error(

    cluster_size(object),

    "Membership matrix 'U' contains non-finite values."

  )

})

# ------------------------------------------------------------------------------

test_that("Error if U contains negative infinity", {

  U <- make_membership_matrix()

  U[1, 1] <- -Inf

  object <- structure(

    list(U = U),

    class = "fcmTFN"

  )

  expect_error(

    cluster_size(object),

    "Membership matrix 'U' contains non-finite values."

  )

})

# ==============================================================================
# Block 4
# Dimensions, partition property and hard assignments
# ==============================================================================

test_that("Works with a single observation", {

  U <- matrix(
    c(
      0.7, 0.3
    ),
    nrow = 1,
    byrow = TRUE
  )

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expect_equal(
    nrow(result),
    2
  )

  expect_equal(
    result$Hard_Size,
    c(1, 0)
  )

  expect_equal(
    result$Fuzzy_Size,
    c(0.7, 0.3)
  )

})

# ------------------------------------------------------------------------------

test_that("Works with a single cluster", {

  U <- make_single_cluster_matrix()

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expect_equal(
    nrow(result),
    1
  )

  expect_equal(
    result$Cluster,
    "Cluster_1"
  )

  expect_equal(
    result$Hard_Size,
    4
  )

  expect_equal(
    result$Fuzzy_Size,
    4
  )

})

# ------------------------------------------------------------------------------

test_that("Works with more than two clusters", {

  U <- matrix(
    c(
      0.8, 0.1, 0.1,
      0.1, 0.7, 0.2,
      0.2, 0.2, 0.6,
      0.7, 0.2, 0.1,
      0.1, 0.8, 0.1,
      0.2, 0.3, 0.5
    ),
    nrow = 6,
    byrow = TRUE
  )

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expect_equal(
    nrow(result),
    3
  )

  expect_equal(
    result$Cluster,
    c(
      "Cluster_1",
      "Cluster_2",
      "Cluster_3"
    )
  )

})

# ------------------------------------------------------------------------------

test_that("Warns when membership rows do not sum to one", {

  object <- structure(
    list(
      U = make_invalid_membership_matrix()
    ),
    class = "fcmTFN"
  )

  expect_warning(

    result <- cluster_size(object),

    "Some rows of the membership matrix do not sum to one."

  )

  expect_s3_class(
    result,
    "data.frame"
  )

})

# ------------------------------------------------------------------------------

test_that("Correctly assigns observations to the cluster with highest membership", {

  U <- matrix(
    c(
      0.80, 0.20,
      0.30, 0.70,
      0.60, 0.40,
      0.10, 0.90,
      0.75, 0.25
    ),
    nrow = 5,
    byrow = TRUE
  )

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expect_equal(
    result$Hard_Size,
    c(3, 2)
  )

})

# ------------------------------------------------------------------------------

test_that("Preserves all clusters when a cluster has no hard assignments", {

  U <- matrix(
    c(
      0.90, 0.09, 0.01,
      0.80, 0.15, 0.05,
      0.70, 0.20, 0.10,
      0.60, 0.30, 0.10
    ),
    nrow = 4,
    byrow = TRUE
  )

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expect_equal(
    result$Hard_Size,
    c(4, 0, 0)
  )

  expect_equal(
    result$Fuzzy_Size,
    c(3.0, 0.74, 0.26)
  )

})

# ------------------------------------------------------------------------------

test_that("Hard sizes are non-negative", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_true(
    all(result$Hard_Size >= 0)
  )

})

# ------------------------------------------------------------------------------

test_that("Fuzzy sizes are non-negative", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_true(
    all(result$Fuzzy_Size >= 0)
  )

})

# ==============================================================================
# Block 5
# Extreme cases and numerical behavior
# ==============================================================================

test_that("Uses the first cluster when memberships are tied", {

  U <- make_tie_membership_matrix()

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expect_equal(
    result$Hard_Size,
    c(3, 0)
  )

})

# ------------------------------------------------------------------------------

test_that("Handles memberships equal to zero and one", {

  U <- matrix(
    c(
      1, 0,
      0, 1,
      1, 0,
      0, 1
    ),
    nrow = 4,
    byrow = TRUE
  )

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expect_equal(
    result$Hard_Size,
    c(2, 2)
  )

  expect_equal(
    result$Fuzzy_Size,
    c(2, 2)
  )

})

# ------------------------------------------------------------------------------

test_that("Handles extremely small membership differences", {

  U <- matrix(
    c(
      0.5000001, 0.4999999,
      0.4999999, 0.5000001,
      0.5000001, 0.4999999
    ),
    nrow = 3,
    byrow = TRUE
  )

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expect_equal(
    result$Hard_Size,
    c(2, 1)
  )

})

# ------------------------------------------------------------------------------

test_that("Handles very large number of observations", {

  U <- matrix(
    rep(
      c(0.7, 0.3),
      1000
    ),
    ncol = 2,
    byrow = TRUE
  )

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expect_equal(
    sum(result$Hard_Size),
    1000
  )

  expect_equal(
    sum(result$Fuzzy_Size),
    1000,
    tolerance = 1e-3
  )

})

# ------------------------------------------------------------------------------

test_that("Fuzzy sizes are rounded to three decimal places", {

  U <- matrix(
    c(
      0.123456, 0.876544,
      0.234567, 0.765433,
      0.345678, 0.654322
    ),
    nrow = 3,
    byrow = TRUE
  )

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expected <- round(
    colSums(U),
    3
  )

  expect_equal(
    result$Fuzzy_Size,
    expected
  )

})

# ------------------------------------------------------------------------------

test_that("All output values are finite", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_true(
    all(is.finite(result$Hard_Size))
  )

  expect_true(
    all(is.finite(result$Fuzzy_Size))
  )

})

# ------------------------------------------------------------------------------

test_that("Output contains no missing values", {

  object <- make_fcm_object()

  result <- cluster_size(object)

  expect_false(
    anyNA(result)
  )

})

# ------------------------------------------------------------------------------

test_that("Cluster labels remain unique", {

  U <- matrix(
    c(
      0.8, 0.1, 0.1,
      0.1, 0.8, 0.1,
      0.1, 0.1, 0.8
    ),
    nrow = 3,
    byrow = TRUE
  )

  object <- structure(
    list(U = U),
    class = "fcmTFN"
  )

  result <- cluster_size(object)

  expect_length(
    unique(result$Cluster),
    3
  )

})

# ------------------------------------------------------------------------------

test_that("Hard and fuzzy sizes are stable across repeated evaluations", {

  object <- make_fcm_object()

  result1 <- cluster_size(object)

  result2 <- cluster_size(object)

  expect_equal(
    result1$Hard_Size,
    result2$Hard_Size
  )

  expect_equal(
    result1$Fuzzy_Size,
    result2$Fuzzy_Size
  )

})

