#' Validate Asymmetric Fuzzy Dictionary
#'
#' Validates a user-defined asymmetric triangular fuzzy number (TFN)
#' dictionary to ensure structural consistency with the selected scale.
#'
#' The function verifies:
#' - Object type
#' - Numeric values
#' - Number of columns
#' - Number of rows
#' - Modal values
#' - Logical ordering
#' - Allowed scale limits
#'
#' @param matrix Numeric matrix with columns (l, c, r).
#' @param option Character string indicating the scale option
#' ("A", "B", "C", or "D").
#'
#' @return Invisibly returns TRUE if validation succeeds.
#'
#' @keywords internal

validate_asymmetric_dictionary <- function(
    matrix,
    option
) {

  # --------------------------------
  # Validate matrix
  # --------------------------------

  if (!is.matrix(matrix)) {

    stop(
      "Argument 'matrix' must be a matrix."
    )

  }

  if (!is.numeric(matrix)) {

    stop(
      "Argument 'matrix' must be numeric."
    )

  }

  if (nrow(matrix) == 0) {

    stop(
      "Dictionary matrix cannot be empty."
    )

  }

  if (ncol(matrix) != 3) {

    stop(
      "Dictionary matrix must contain exactly three columns (l, c, r)."
    )

  }

  if (any(!is.finite(matrix))) {

    stop(
      "Dictionary matrix contains non-finite values."
    )

  }

  # --------------------------------
  # Validate option
  # --------------------------------

  if (!is.character(option) || length(option) != 1) {

    stop(
      "Argument 'option' must be a single character."
    )

  }

  option <- toupper(option)

  # --------------------------------
  # Expected configuration
  # --------------------------------

  switch(

    option,

    A = {

      expected_rows  <- 5
      expected_modes <- 1:5
      min_val <- 1
      max_val <- 5

    },

    B = {

      expected_rows  <- 7
      expected_modes <- 1:7
      min_val <- 1
      max_val <- 7

    },

    C = {

      expected_rows  <- 10
      expected_modes <- 1:10
      min_val <- 1
      max_val <- 10

    },

    D = {

      expected_rows  <- 11
      expected_modes <- 0:10
      min_val <- 0
      max_val <- 10

    },

    stop(
      "Argument 'option' must be one of 'A', 'B', 'C' or 'D'."
    )

  )

  # --------------------------------
  # Validate dimensions
  # --------------------------------

  if (nrow(matrix) != expected_rows) {

    stop(
      "Incorrect number of rows for the selected option."
    )

  }

  l_vals <- matrix[, 1]
  c_vals <- matrix[, 2]
  r_vals <- matrix[, 3]

  # --------------------------------
  # Validate modal values
  # --------------------------------

  if (!all(c_vals == expected_modes)) {

    stop(
      "Column 'c' does not match the expected modal values."
    )

  }

  # --------------------------------
  # Logical ordering
  # --------------------------------

  if (!all(l_vals <= c_vals)) {

    stop(
      "All rows must satisfy l <= c."
    )

  }

  if (!all(c_vals <= r_vals)) {

    stop(
      "All rows must satisfy c <= r."
    )

  }

  # --------------------------------
  # Bounds
  # --------------------------------

  if (!all(l_vals >= min_val)) {

    stop(
      "Column 'l' contains values below the allowed minimum."
    )

  }

  if (!all(r_vals <= max_val)) {

    stop(
      "Column 'r' contains values above the allowed maximum."
    )

  }

  # --------------------------------
  # Successful validation
  # --------------------------------

  return(
    invisible(TRUE)
  )

}