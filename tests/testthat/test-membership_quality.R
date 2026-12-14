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
# Returns a list
# ---------------------------------------------------------

test_that(
  "membership_quality returns a list",
  {

    q <- membership_quality(result)

    expect_true(is.list(q))

  }
)

# ---------------------------------------------------------
# Expected components
# ---------------------------------------------------------

test_that(
  "Output contains expected components",
  {

    q <- membership_quality(result)

    expect_true(
      all(
        c(
          "cluster_summary",
          "partition_coefficient",
          "partition_entropy"
        ) %in% names(q)
      )
    )

  }
)

# ---------------------------------------------------------
# cluster_summary is a data.frame
# ---------------------------------------------------------

test_that(
  "cluster_summary is a data.frame",
  {

    q <- membership_quality(result)

    expect_s3_class(
      q$cluster_summary,
      "data.frame"
    )

  }
)

# ---------------------------------------------------------
# Correct number of clusters
# ---------------------------------------------------------

test_that(
  "One row per cluster",
  {

    q <- membership_quality(result)

    expect_equal(

      nrow(q$cluster_summary),

      result$best_k

    )

  }
)

# ---------------------------------------------------------
# Expected column names
# ---------------------------------------------------------

test_that(
  "cluster_summary has expected columns",
  {

    q <- membership_quality(result)

    expect_identical(

      names(q$cluster_summary),

      c(
        "Cluster",
        "Hard_Size",
        "Avg_Membership",
        "Avg_Margin"
      )

    )

  }
)

# ---------------------------------------------------------
# Hard sizes sum to observations
# ---------------------------------------------------------

test_that(
  "Hard sizes sum to number of observations",
  {

    q <- membership_quality(result)

    expect_equal(

      sum(q$cluster_summary$Hard_Size),

      nrow(result$U)

    )

  }
)

# ---------------------------------------------------------
# Membership averages
# ---------------------------------------------------------

test_that(
  "Average memberships are valid",
  {

    q <- membership_quality(result)

    expect_true(

      all(
        q$cluster_summary$Avg_Membership >= 0
      )

    )

    expect_true(

      all(
        q$cluster_summary$Avg_Membership <= 1
      )

    )

  }
)

# ---------------------------------------------------------
# Margins
# ---------------------------------------------------------

test_that(
  "Margins are non-negative",
  {

    q <- membership_quality(result)

    expect_true(

      all(
        q$cluster_summary$Avg_Margin >= 0
      )

    )

  }
)

# ---------------------------------------------------------
# Partition coefficient
# ---------------------------------------------------------

test_that(
  "Partition coefficient is valid",
  {

    q <- membership_quality(result)

    expect_true(

      q$partition_coefficient >= 0

    )

    expect_true(

      q$partition_coefficient <= 1

    )

  }
)

# ---------------------------------------------------------
# Partition entropy
# ---------------------------------------------------------

test_that(
  "Partition entropy is non-negative",
  {

    q <- membership_quality(result)

    expect_true(

      q$partition_entropy >= 0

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

      membership_quality(list())

    )

  }
)

# ---------------------------------------------------------
# Missing membership matrix
# ---------------------------------------------------------

test_that(
  "Missing U generates an error",
  {

    obj <- result

    obj$U <- NULL

    expect_error(

      membership_quality(obj)

    )

  }
)

# ---------------------------------------------------------
# U must be a matrix
# ---------------------------------------------------------

test_that(
  "Membership matrix must be a matrix",
  {

    obj <- result

    obj$U <- list(1,2)

    expect_error(

      membership_quality(obj)

    )

  }
)

# ---------------------------------------------------------
# Empty matrix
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

      membership_quality(obj)

    )

  }
)

# ---------------------------------------------------------
# NA values
# ---------------------------------------------------------

test_that(
  "NA memberships generate an error",
  {

    obj <- result

    obj$U <- result$U

    obj$U[1,1] <- NA

    expect_error(

      membership_quality(obj)

    )

  }
)

# ---------------------------------------------------------
# Invalid partition generates a warning
# ---------------------------------------------------------

test_that(
  "Invalid partition generates a warning",
  {

    obj <- result

    obj$U <- result$U

    # Force the first row to violate the partition constraint
    # (the memberships no longer sum to one)

    obj$U[1, ] <- rep(

      1,

      ncol(obj$U)

    )

    expect_warning(

      membership_quality(obj)

    )

  }
)
