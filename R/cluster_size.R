#' Cluster Sizes
#'
#' Computes the size of each cluster using both
#' hard assignments and fuzzy memberships.
#'
#' Hard size is obtained by assigning each observation
#' to the cluster with the highest membership degree.
#'
#' Fuzzy size is computed as the sum of membership
#' degrees for each cluster.
#'
#' @param object An object of class "fcmTFN".
#'
#' @return A data.frame containing:
#' \describe{
#'   \item{Cluster}{Cluster label.}
#'   \item{Hard_Size}{Number of observations assigned
#'   to the cluster.}
#'   \item{Fuzzy_Size}{Sum of membership degrees.}
#' }
#'
#' @export

cluster_size <- function(object) {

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

  if (

    !is.matrix(U) ||

    !is.numeric(U)

  ) {

    stop(
      "Component 'U' must be a numeric matrix."
    )

  }

  if (

    nrow(U) == 0 ||

    ncol(U) == 0

  ) {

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
  # Validate partition property
  # --------------------------------

  tolerance <- sqrt(.Machine$double.eps)

  row_sum <- rowSums(U)

  if (

    any(

      abs(row_sum - 1) > tolerance

    )

  ) {

    warning(
      "Some rows of the membership matrix do not sum to one."
    )

  }

  # --------------------------------
  # Hard cluster sizes
  # --------------------------------

  hard_assign <- max.col(

    U,

    ties.method = "first"

  )

  hard_size <- tabulate(

    hard_assign,

    nbins = ncol(U)

  )

  # --------------------------------
  # Fuzzy cluster sizes
  # --------------------------------

  fuzzy_size <- colSums(U)

  # --------------------------------
  # Build output
  # --------------------------------

  result <- data.frame(

    Cluster = paste0(

      "Cluster_",

      seq_len(ncol(U))

    ),

    Hard_Size = hard_size,

    Fuzzy_Size = round(

      fuzzy_size,

      3

    ),

    row.names = NULL

  )

  return(result)

}