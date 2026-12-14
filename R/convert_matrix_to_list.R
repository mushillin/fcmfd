#' Convert Matrix to Dictionary List
#'
#' Converts a matrix representation of triangular fuzzy numbers (TFNs)
#' into the named list format used internally by the package.
#'
#' The input matrix must contain exactly three columns:
#' (l, c, r), where:
#'   l = left endpoint
#'   c = modal value
#'   r = right endpoint
#'
#' @param matrix A numeric matrix with three columns (l, c, r).
#'
#' @return A named list of triangular fuzzy numbers.
#'
#' @keywords internal

convert_matrix_to_list <- function(
    matrix
) {

  # --------------------------------
  # Validate input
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
      "Input matrix cannot be empty."
    )

  }

  if (ncol(matrix) != 3) {

    stop(
      "Input matrix must have exactly three columns (l, c, r)."
    )

  }

  if (any(!is.finite(matrix))) {

    stop(
      "Input matrix contains non-finite values."
    )

  }

  # --------------------------------
  # Convert matrix to list
  # --------------------------------

  dictionary <- vector(
    "list",
    nrow(matrix)
  )

  names(dictionary) <- as.character(
    matrix[, 2]
  )

  for (i in seq_len(nrow(matrix))) {

    dictionary[[i]] <- c(

      l = matrix[i, 1],

      c = matrix[i, 2],

      r = matrix[i, 3]

    )

  }

  return(dictionary)

}