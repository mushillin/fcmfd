#' Compute Xie-Beni Cluster Validity Index
#'
#' Computes the Xie-Beni (XB) index used to evaluate
#' the compactness and separation of fuzzy clusters.
#'
#' @param fuzzy_data List of TFN matrices.
#' @param U Membership matrix.
#' @param prototypes List of cluster prototypes.
#' @param wc Weight associated with modal values.
#' @param ws Weight associated with spread values.
#' @param m Numeric. Fuzzifier parameter (default = 2).
#'
#' @return Numeric value corresponding to the
#' Xie-Beni validity index. Returns \code{Inf} when two
#' prototypes are (nearly) coincident, which flags a
#' degenerate partition. Two prototypes are considered
#' coincident when their squared fuzzy distance is below
#' \code{1e-6} or below \code{1e-4} times the largest
#' squared fuzzy distance between any pair of prototypes.
#'
#' @keywords internal
compute_xie_beni_index <- function(
    fuzzy_data, U, prototypes, wc, ws, m = 2
) {
  # --------------------------------
  # Validate fuzzy_data
  # --------------------------------
  if (!is.list(fuzzy_data) || length(fuzzy_data) == 0) {
    stop("'fuzzy_data' must be a non-empty list.")
  }
  if (!all(vapply(fuzzy_data, is.matrix, logical(1)))) {
    stop("Each element of 'fuzzy_data' must be a matrix.")
  }

  # --------------------------------
  # Validate prototypes
  # --------------------------------
  if (!is.list(prototypes) || length(prototypes) < 2) {
    stop("Xie-Beni index requires at least two cluster prototypes.")
  }
  if (!all(vapply(prototypes, is.matrix, logical(1)))) {
    stop("Each element of 'prototypes' must be a matrix.")
  }

  # --------------------------------
  # Validate membership matrix
  # --------------------------------
  if (!is.matrix(U) || !is.numeric(U)) {
    stop("'U' must be a numeric matrix.")
  }
  if (any(!is.finite(U))) {
    stop("'U' contains non-finite values.")
  }

  # --------------------------------
  # Validate parameters
  # --------------------------------
  if (!is.numeric(m) || length(m) != 1 || m <= 1) {
    stop("'m' must be a numeric value greater than 1.")
  }
  if (!is.numeric(wc) || length(wc) != 1 || !is.finite(wc)) {
    stop("'wc' must be a finite numeric value.")
  }
  if (!is.numeric(ws) || length(ws) != 1 || !is.finite(ws)) {
    stop("'ws' must be a finite numeric value.")
  }
  if (wc < 0 || wc > 1) {
    stop("'wc' must belong to the interval [0,1].")
  }
  if (ws < 0 || ws > 1) {
    stop("'ws' must belong to the interval [0,1].")
  }

  tolerance <- sqrt(.Machine$double.eps)
  if (abs(wc + ws - 1) > tolerance) {
    stop("'wc' and 'ws' must sum to one.")
  }

  # --------------------------------
  # Dimensions
  # --------------------------------
  n <- length(fuzzy_data)
  k <- length(prototypes)

  if (nrow(U) != n) {
    stop("Number of rows in 'U' must match the number of observations.")
  }
  if (ncol(U) != k) {
    stop("Number of columns in 'U' must match the number of prototypes.")
  }

  reference_dim <- dim(fuzzy_data[[1]])
  if (reference_dim[2] != 3) {
    stop("Each fuzzy observation must have exactly 3 columns (l, c, r).")
  }

  for (i in seq_len(n)) {
    if (!all(dim(fuzzy_data[[i]]) == reference_dim)) {
      stop("All fuzzy observations must have identical dimensions.")
    }
  }

  for (g in seq_len(k)) {
    if (!all(dim(prototypes[[g]]) == reference_dim)) {
      stop("All prototype matrices must have the same dimensions as the observations.")
    }
  }

  # --------------------------------
  # Precompute memberships (with underflow control)
  # --------------------------------
  Um <- U^m
  Um[Um < .Machine$double.xmin] <- 0

  # --------------------------------
  # Numerator
  # --------------------------------
  numerator <- 0
  for (i in seq_len(n)) {
    x <- fuzzy_data[[i]]
    for (g in seq_len(k)) {
      # Skip negligible memberships
      if (Um[i, g] == 0) next

      d2 <- fuzzy_distance(x, prototypes[[g]], wc, ws)
      if (!is.finite(d2)) {
        stop("Non-finite distance detected while computing the numerator.")
      }
      numerator <- numerator + Um[i, g] * d2
    }
  }

  # --------------------------------
  # Denominator: smallest and largest pairwise prototype distances
  # --------------------------------
  min_dist <- Inf
  max_dist <- 0
  for (g in seq_len(k - 1)) {
    idx_next <- (g + 1):k
    for (gp in idx_next) {
      d2 <- fuzzy_distance(prototypes[[g]], prototypes[[gp]], wc, ws)
      if (!is.finite(d2)) {
        stop("Non-finite distance detected while computing the denominator.")
      }
      if (d2 < min_dist) {
        min_dist <- d2
      }
      if (d2 > max_dist) {
        max_dist <- d2
      }
    }
  }

  # --------------------------------
  # Degenerate partitions
  # --------------------------------
  # Prototypes are treated as coincident when their squared fuzzy distance is
  # below an absolute threshold, or negligible relative to the largest
  # pairwise prototype distance. Iterative convergence leaves duplicated
  # prototypes at small but non-zero distances.
  coincidence_tol <- 1e-6
  relative_tol <- 1e-4
  if (!is.finite(min_dist) ||
      min_dist < coincidence_tol ||
      min_dist < relative_tol * max_dist) {
    return(Inf)
  }

  denominator <- n * min_dist
  xb <- numerator / denominator

  # --------------------------------
  # Final validation
  # --------------------------------
  if (!is.finite(xb)) {
    stop("The Xie-Beni index is not finite.")
  }

  return(xb)
}
