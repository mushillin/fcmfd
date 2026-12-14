library(testthat)

# ---------------------------------------------------------
# Example matrix
# ---------------------------------------------------------

mat <- matrix(

  c(
    1.0, 1.0, 2.2,
    1.0, 2.0, 2.7,
    2.5, 3.0, 3.5,
    3.3, 4.0, 5.0,
    3.8, 5.0, 5.0
  ),

  byrow = TRUE,

  ncol = 3

)

# ---------------------------------------------------------
# Returns a list
# ---------------------------------------------------------

test_that(
  "Returns a list",
  {

    x <- convert_matrix_to_list(mat)

    expect_true(

      is.list(x)

    )

  }
)

# ---------------------------------------------------------

test_that(
  "List length equals number of rows",
  {

    x <- convert_matrix_to_list(mat)

    expect_equal(

      length(x),

      nrow(mat)

    )

  }
)

# ---------------------------------------------------------

test_that(
  "Names correspond to modal values",
  {

    x <- convert_matrix_to_list(mat)

    expect_identical(

      names(x),

      as.character(mat[,2])

    )

  }
)

# ---------------------------------------------------------

test_that(
  "Each element has names l c r",
  {

    x <- convert_matrix_to_list(mat)

    expect_identical(

      names(x[[1]]),

      c("l","c","r")

    )

  }
)

# ---------------------------------------------------------

test_that(
  "Values are correctly copied",
  {

    x <- convert_matrix_to_list(mat)

    expect_equal(

      unname(x[[3]]),

      mat[3,]

    )

  }
)

# ---------------------------------------------------------

test_that(
  "Non-matrix input generates an error",
  {

    expect_error(

      convert_matrix_to_list(data.frame(mat))

    )

  }
)

# ---------------------------------------------------------

test_that(
  "Matrix must be numeric",
  {

    m <- matrix(

      letters[1:9],

      ncol = 3

    )

    expect_error(

      convert_matrix_to_list(m)

    )

  }
)

# ---------------------------------------------------------

test_that(
  "Empty matrix generates an error",
  {

    m <- matrix(

      numeric(0),

      0,

      3

    )

    expect_error(

      convert_matrix_to_list(m)

    )

  }
)

# ---------------------------------------------------------

test_that(
  "Matrix must have three columns",
  {

    m <- matrix(

      1:8,

      ncol = 2

    )

    expect_error(

      convert_matrix_to_list(m)

    )

  }
)

# ---------------------------------------------------------

test_that(
  "NA values generate an error",
  {

    m <- mat

    m[1,1] <- NA

    expect_error(

      convert_matrix_to_list(m)

    )

  }
)

# ---------------------------------------------------------

test_that(
  "Infinite values generate an error",
  {

    m <- mat

    m[1,2] <- Inf

    expect_error(

      convert_matrix_to_list(m)

    )

  }
)

# ---------------------------------------------------------

test_that(
  "NaN values generate an error",
  {

    m <- mat

    m[2,3] <- NaN

    expect_error(

      convert_matrix_to_list(m)

    )

  }
)
