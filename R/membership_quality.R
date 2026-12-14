#' Membership Quality Assessment
#'
#' Evaluates the quality of fuzzy assignments
#' for each cluster using membership-based measures.
#'
#' @details
#' This function computes both cluster-specific metrics based on
#' hardened assignments (maximum membership rule) and global partition
#' criteria to evaluate how well-defined the fuzzy boundaries are.
#'
#' @param object An object of class "fcmTFN".
#'
#' @return A list containing:
#' \describe{
#'   \item{cluster_summary}{
#'   Data frame with one row per cluster containing:
#'   \itemize{
#'     \item Hard_Size
#'     \item Avg_Membership
#'     \item Avg_Margin
#'   }}
#'   \item{partition_coefficient}{Partition Coefficient (PC).}
#'   \item{partition_entropy}{Partition Entropy (PE).}
#' }
#'
#' @export

membership_quality <- function(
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

  if (any(abs(rowSums(U) - 1) > 1e-6)) {

    warning(
      "Some rows of the membership matrix do not sum to one."
    )

  }

  n <- nrow(U)
  k <- ncol(U)

  # --------------------------------
  # Hard assignments
  # --------------------------------

  hard_cluster <- apply(
    U,
    1,
    which.max
  )

  # --------------------------------
  # Membership margins
  # --------------------------------

  margin <- apply(

    U,

    1,

    function(x) {

      s <- sort(
        x,
        decreasing = TRUE
      )

      s[1] - s[2]

    }

  )

  # --------------------------------
  # Cluster summary
  # --------------------------------

  cluster_summary <- data.frame(

    Cluster = paste0(
      "Cluster_",
      seq_len(k)
    ),

    Hard_Size = integer(k),

    Avg_Membership = numeric(k),

    Avg_Margin = numeric(k),

    row.names = NULL

  )

  for (g in seq_len(k)) {

    idx <- which(
      hard_cluster == g
    )

    cluster_summary$Hard_Size[g] <- length(idx)

    if (length(idx) > 0) {

      cluster_summary$Avg_Membership[g] <-

        round(
          mean(U[idx, g]),
          3
        )

      cluster_summary$Avg_Margin[g] <-

        round(
          mean(margin[idx]),
          3
        )

    }

  }

  # --------------------------------
  # Global partition measures
  # --------------------------------

  partition_coefficient <-

    round(
      sum(U^2) / n,
      3
    )

  partition_entropy <-

    round(
      -sum(U * log(U + 1e-12)) / n,
      3
    )

  # --------------------------------
  # Return results
  # --------------------------------

  list(

    cluster_summary = cluster_summary,

    partition_coefficient = partition_coefficient,

    partition_entropy = partition_entropy

  )

}