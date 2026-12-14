#' Check Convergence of Membership Matrix
#'
#' Evaluates convergence based on the
#' normalized Frobenius norm between two
#' consecutive membership matrices.
#'
#' @param U_old Previous membership matrix.
#' @param U_new Updated membership matrix.
#' @param epsilon Convergence tolerance.
#'
#' @return Logical indicating convergence.
#'
#' @keywords internal

check_convergence <- function(
    U_old,
    U_new,
    epsilon = 1e-6
) {

  # --------------------------------
  # Validate inputs
  # --------------------------------

  if (!is.matrix(U_old) ||
      !is.matrix(U_new)) {

    stop(
      "'U_old' and 'U_new' must be matrices."
    )

  }

  if (!all(dim(U_old) == dim(U_new))) {

    stop(
      "'U_old' and 'U_new' must have identical dimensions."
    )

  }

  if (epsilon <= 0) {

    stop(
      "'epsilon' must be positive."
    )

  }

  # --------------------------------
  # Compute normalized Frobenius norm
  # --------------------------------

  diff_norm <- sqrt(

    sum((U_new - U_old)^2) /

      length(U_new)

  )

  # --------------------------------
  # Check convergence
  # --------------------------------

  diff_norm < epsilon

}