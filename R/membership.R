#' Extract Membership Matrix
#'
#' Returns the fuzzy membership matrix obtained
#' from the Fuzzy C-Means clustering process.
#'
#' @param object An object of class "fcmTFN".
#'
#' @return A numeric matrix where rows represent
#' observations and columns represent clusters.
#'
#' @export

membership <- function(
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
  # Assign column names
  # --------------------------------

  colnames(U) <- paste0(

    "Cluster_",

    seq_len(ncol(U))

  )

  return(U)

}