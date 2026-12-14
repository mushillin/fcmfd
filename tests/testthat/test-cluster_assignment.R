library(testthat)

set.seed(123)

# ---------------------------------------------------------
# Example object
# ---------------------------------------------------------

data_example <- data.frame(

  V1 = c(1, 2, 3, 4, 5, 2),

  V2 = c(2, 3, 4, 5, 1, 3),

  V3 = c(3, 4, 5, 1, 2, 4)

)

result <- fcmTFN(

  data = data_example,

  k_values = 2:3,

  seed = 123,

  verbose = FALSE

)

# ---------------------------------------------------------
# Returns an integer vector
# ---------------------------------------------------------

test_that(
  "cluster_assignment returns an integer vector",
  {

    clusters <- cluster_assignment(result)

    expect_type(
      clusters,
      "integer"
    )

  }
)

# ---------------------------------------------------------
# Correct length
# ---------------------------------------------------------

test_that(
  "Assignment length equals number of observations",
  {

    clusters <- cluster_assignment(result)

    expect_equal(

      length(clusters),

      nrow(result$U)

    )

  }
)

# ---------------------------------------------------------
# Cluster labels are valid
# ---------------------------------------------------------

test_that(
  "Assignments belong to existing clusters",
  {

    clusters <- cluster_assignment(result)

    expect_true(

      all(

        clusters %in%

          seq_len(result$best_k)

      )

    )

  }
)

# ---------------------------------------------------------
# Equivalent to which.max()
# ---------------------------------------------------------

test_that(
  "Assignments match maximum memberships",
  {

    expected <- apply(

      result$U,

      1,

      which.max

    )

    obtained <- cluster_assignment(result)

    expect_identical(

      obtained,

      expected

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

      cluster_assignment(list())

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

      cluster_assignment(obj)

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

      cluster_assignment(obj)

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

      cluster_assignment(obj)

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

      cluster_assignment(obj)

    )

  }
)
