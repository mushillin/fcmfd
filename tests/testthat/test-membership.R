library(testthat)

set.seed(123)

# ---------------------------------------------------------
# Example object
# ---------------------------------------------------------

data_example <- data.frame(

  V1 = c(1,2,3,4,5,2),

  V2 = c(2,3,4,5,1,3),

  V3 = c(3,4,5,1,2,4)

)

result <- fcmTFN(

  data = data_example,

  k_values = 2:3,

  seed = 123,

  verbose = FALSE

)

# ---------------------------------------------------------
# Returns a matrix
# ---------------------------------------------------------

test_that(
  "membership returns a matrix",
  {

    U <- membership(result)

    expect_true(
      is.matrix(U)
    )

  }
)

# ---------------------------------------------------------
# Matrix dimensions
# ---------------------------------------------------------

test_that(
  "Membership matrix has correct dimensions",
  {

    U <- membership(result)

    expect_equal(

      dim(U),

      dim(result$U)

    )

  }
)

# ---------------------------------------------------------
# Column names
# ---------------------------------------------------------

test_that(
  "Membership matrix has cluster names",
  {

    U <- membership(result)

    expect_identical(

      colnames(U),

      paste0(
        "Cluster_",
        seq_len(result$best_k)
      )

    )

  }
)

# ---------------------------------------------------------
# Membership values between 0 and 1
# ---------------------------------------------------------

test_that(
  "Membership values are valid",
  {

    U <- membership(result)

    expect_true(

      all(U >= 0)

    )

    expect_true(

      all(U <= 1)

    )

  }
)

# ---------------------------------------------------------
# Rows sum to one
# ---------------------------------------------------------

test_that(
  "Membership rows sum to one",
  {

    U <- membership(result)

    expect_equal(

      rowSums(U),

      rep(1, nrow(U)),

      tolerance = 1e-6

    )

  }
)

# ---------------------------------------------------------
# Invalid object
# ---------------------------------------------------------

test_that(
  "Invalid object generates an error",
  {

    expect_error(

      membership(list())

    )

  }
)

# ---------------------------------------------------------
# Missing membership matrix
# ---------------------------------------------------------

test_that(
  "Missing membership matrix generates an error",
  {

    obj <- result

    obj$U <- NULL

    expect_error(

      membership(obj)

    )

  }
)

# ---------------------------------------------------------
# Membership matrix must be a matrix
# ---------------------------------------------------------

test_that(
  "Membership matrix must be a matrix",
  {

    obj <- result

    obj$U <- list(1,2,3)

    expect_error(

      membership(obj)

    )

  }
)

# ---------------------------------------------------------
# Empty membership matrix
# ---------------------------------------------------------

test_that(
  "Empty membership matrix generates an error",
  {

    obj <- result

    obj$U <- matrix(
      numeric(0),
      0,
      0
    )

    expect_error(

      membership(obj)

    )

  }
)

# ---------------------------------------------------------
# Non-finite values
# ---------------------------------------------------------

test_that(
  "Non-finite memberships generate an error",
  {

    obj <- result

    obj$U <- result$U

    obj$U[1,1] <- NA

    expect_error(

      membership(obj)

    )

  }
)
