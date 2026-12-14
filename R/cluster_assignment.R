#' Hard Cluster Assignment
#'
#' Assigns each observation to the cluster
#' with the highest membership value.
#'
#' @param object An object of class "fcmTFN".
#'
#' @return An integer vector indicating the assigned
#' cluster for each observation.
#'
#' @export

cluster_assignment <- function(
    object
) {

  # --------------------------------
  # Validate object
  # --------------------------------

  if (!inherits(object, "fcmTFN")) {

    stop(
      "Argument 'object' must be an object of class 'fcmTFN'."
    )

  }

  # --------------------------------
  # Validate membership matrix
  # --------------------------------

  U <- object$U

  if (is.null(U)) {

    stop(
      "Membership matrix 'U' was not found."
    )

  }

  if (!is.matrix(U)) {

    stop(
      "Component 'U' must be a matrix."
    )

  }

  if (nrow(U) == 0 || ncol(U) == 0) {

    stop(
      "Membership matrix 'U' cannot be empty."
    )

  }

  if (any(!is.finite(U))) {

    stop(
      "Membership matrix 'U' contains non-finite values."
    )

  }

  # --------------------------------
  # Compute hard assignments
  # --------------------------------

  assignments <- apply(

    U,

    1,

    which.max

  )

  return(assignments)

}