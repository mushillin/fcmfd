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
# Returns object invisibly
# ---------------------------------------------------------

test_that(
  "summary.fcmTFN returns the object invisibly",
  {

    expect_identical(

      summary(result),

      result

    )

  }
)

# ---------------------------------------------------------
# Prints header
# ---------------------------------------------------------

test_that(
  "Summary header is printed",
  {

    expect_output(

      summary(result),

      "Fuzzy C-Means Clustering for TFN"

    )

  }
)

# ---------------------------------------------------------
# Prints optimal number of clusters
# ---------------------------------------------------------

test_that(
  "Optimal number of clusters is printed",
  {

    expect_output(

      summary(result),

      "Optimal number of clusters"

    )

  }
)

# ---------------------------------------------------------
# Prints weights
# ---------------------------------------------------------

test_that(
  "Weights are printed",
  {

    expect_output(

      summary(result),

      "Weights"

    )

  }
)

# ---------------------------------------------------------
# Prints iterations
# ---------------------------------------------------------

test_that(
  "Iterations are printed",
  {

    expect_output(

      summary(result),

      "Iterations"

    )

  }
)

# ---------------------------------------------------------
# Prints scale configuration
# ---------------------------------------------------------

test_that(
  "Scale configuration is printed",
  {

    expect_output(

      summary(result),

      "Scale configuration"

    )

  }
)

# ---------------------------------------------------------
# Prints Xie-Beni section
# ---------------------------------------------------------

test_that(
  "Xie-Beni values are printed",
  {

    expect_output(

      summary(result),

      "Xie-Beni"

    )

  }
)

# ---------------------------------------------------------
# Every candidate k is displayed
# ---------------------------------------------------------

test_that(
  "All candidate k values are displayed",
  {

    output <- capture.output(

      summary(result)

    )

    for (k in result$k_values) {

      expect_true(

        any(

          grepl(

            paste0("k = ", k),

            output,

            fixed = TRUE

          )

        )

      )

    }

  }
)

# ---------------------------------------------------------
# Invalid class
# ---------------------------------------------------------

test_that(
  "Invalid object generates an error",
  {

    expect_error(

      summary.fcmTFN(list())

    )

  }
)

# ---------------------------------------------------------
# Missing required components
# ---------------------------------------------------------

test_that(
  "Incomplete object generates an error",
  {

    obj <- structure(

      list(

        best_k = 2

      ),

      class = "fcmTFN"

    )

    expect_error(

      summary(obj)

    )

  }
)
