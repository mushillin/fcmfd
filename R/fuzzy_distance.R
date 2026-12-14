#' Compute Fuzzy Distance Between TFNs
#'
#' Computes the weighted squared Euclidean distance between
#' two triangular fuzzy number (TFN) matrices.
#'
#' @param x A numeric matrix representing one observation.
#' @param h A numeric matrix representing one prototype.
#' @param wc Weight associated with modal values.
#' @param ws Weight associated with spread values.
#'
#' @return A non-negative numeric value.
#'
#' @keywords internal
fuzzy_distance <- function(x, h, wc, ws) {

  # --------------------------------
  # Validate matrices
  # --------------------------------
  if (!is.matrix(x)) {
    stop("'x' must be a matrix.")
  }
  if (!is.matrix(h)) {
    stop("'h' must be a matrix.")
  }
  if (!all(dim(x) == dim(h))) {
    stop("Matrices 'x' and 'h' must have identical dimensions.")
  }
  if (ncol(x) != 3) {
    stop("TFN matrices must have exactly 3 columns (l, c, r).")
  }

  # --------------------------------
  # Validate weights
  # --------------------------------
  if (!is.numeric(wc) || length(wc) != 1) {
    stop("'wc' must be a numeric scalar.")
  }
  if (!is.numeric(ws) || length(ws) != 1) {
    stop("'ws' must be a numeric scalar.")
  }
  if (wc < 0 || ws < 0) {
    stop("'wc' and 'ws' must be non-negative.")
  }
  if (abs(wc + ws - 1) > sqrt(.Machine$double.eps)) {
    stop("'wc' and 'ws' must satisfy wc + ws = 1.")
  }

  # --------------------------------
  # Compute distance (Mantiene arquitectura de bucle original)
  # --------------------------------
  p <- nrow(x)
  distance <- 0

  for (j in seq_len(p)) {
    # dispersiones izquierda y derecha (alpha = c - l, beta = r - c)
    ax <- x[j, 2] - x[j, 1];  ah <- h[j, 2] - h[j, 1]
    bx <- x[j, 3] - x[j, 2];  bh <- h[j, 3] - h[j, 2]

    distance <- distance +
      wc^2 * (x[j, 2] - h[j, 2])^2 +
      ws^2 * ((ax - ah)^2 + (bx - bh)^2)
  }

  # --------------------------------
  # Numerical safeguard
  # --------------------------------
  if (!is.finite(distance)) {
    stop("Computed distance is not finite.")
  }

  return(distance)
}
