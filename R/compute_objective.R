#' Compute Objective Function
#'
#' Computes the value of the Fuzzy K-Means objective
#' function for triangular fuzzy numbers (TFNs).
#'
#' The objective function is evaluated using the
#' current membership matrix, cluster prototypes,
#' and adaptive weights.
#'
#' @param fuzzy_data List of TFN matrices.
#' @param prototypes List of prototype matrices.
#' @param U Membership matrix.
#' @param wc Numeric. Adaptive weight for modal component.
#' @param ws Numeric. Adaptive weight for spread components.
#' @param m Fuzzifier parameter.
#'
#' @return A single numeric value corresponding
#' to the objective function evaluated for the
#' current membership matrix, cluster prototypes
#' and adaptive weights.
#'
#' @keywords internal

compute_objective <- function(
    fuzzy_data,
    prototypes,
    U,
    wc,
    ws,
    m = 2
) {

  n <- length(fuzzy_data)
  k <- length(prototypes)

  # --------------------------------
  # Validate arguments
  # --------------------------------

  if (m <= 1) {
    stop("Parameter 'm' must be greater than 1.")
  }

  if (k == 0) {
    stop(
      "Argument 'prototypes' must contain at least one prototype."
    )
  }

  if (!all(dim(U) == c(n, k))) {
    stop(
      "Membership matrix 'U' has incompatible dimensions."
    )
  }

  # --------------------------------
  # Compute objective function
  # --------------------------------

  J <- 0

  for (i in seq_len(n)) {

    for (g in seq_len(k)) {

      d <- fuzzy_distance(
        fuzzy_data[[i]],
        prototypes[[g]],
        wc,
        ws
      )

      J <- J +
        (U[i, g]^m) * d

    }

  }

  return(J)

}