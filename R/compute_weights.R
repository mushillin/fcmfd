#' Compute Adaptive Weights
#'
#' Computes the adaptive weights associated with the
#' modal and spread components according to the
#' FkM-F algorithm for triangular fuzzy numbers.
#'
#' @param fuzzy_data List of TFN matrices.
#' @param prototypes List of prototype matrices.
#' @param U Membership matrix.
#' @param m Numeric. Fuzzifier parameter (default = 2).
#'
#' @return A list containing:
#' \itemize{
#'   \item wc Weight associated with modal values.
#'   \item ws Weight associated with spread values.
#' }
#'
#' @keywords internal

compute_weights <- function(
    fuzzy_data,
    prototypes,
    U,
    m = 2
) {

  # --------------------------------
  # Validate fuzzy_data
  # --------------------------------

  if (!is.list(fuzzy_data) ||
      length(fuzzy_data) == 0) {

    stop("'fuzzy_data' must be a non-empty list.")

  }

  if (!all(vapply(fuzzy_data, is.matrix, logical(1)))) {

    stop("Each element of 'fuzzy_data' must be a matrix.")

  }

  # --------------------------------
  # Validate prototypes
  # --------------------------------

  if (!is.list(prototypes) ||
      length(prototypes) == 0) {

    stop("'prototypes' must be a non-empty list.")

  }

  if (!all(vapply(prototypes, is.matrix, logical(1)))) {

    stop("Each element of 'prototypes' must be a matrix.")

  }

  # --------------------------------
  # Validate membership matrix
  # --------------------------------

  if (!is.matrix(U) ||
      !is.numeric(U)) {

    stop("'U' must be a numeric matrix.")

  }

  if (any(!is.finite(U))) {

    stop("'U' contains non-finite values.")

  }

  # --------------------------------
  # Validate m
  # --------------------------------

  if (!is.numeric(m) ||
      length(m) != 1 ||
      m <= 1) {

    stop("'m' must be a numeric value greater than 1.")

  }

  # --------------------------------
  # Dimensions
  # --------------------------------

  n <- length(fuzzy_data)

  k <- length(prototypes)

  if (nrow(U) != n) {

    stop(
      "Number of rows in 'U' must match the number of observations."
    )

  }

  if (ncol(U) != k) {

    stop(
      "Number of columns in 'U' must match the number of prototypes."
    )

  }

  # --------------------------------
  # Validate TFN dimensions
  # --------------------------------

  reference_dim <- dim(fuzzy_data[[1]])

  if (reference_dim[2] != 3) {

    stop(
      "Each fuzzy observation must have exactly 3 columns (l, c, r)."
    )

  }

  for (i in seq_len(n)) {

    if (!all(dim(fuzzy_data[[i]]) == reference_dim)) {

      stop(
        "All fuzzy observations must have identical dimensions."
      )

    }

  }

  for (g in seq_len(k)) {

    if (!all(dim(prototypes[[g]]) == reference_dim)) {

      stop(
        "All prototype matrices must have the same dimensions as the observations."
      )

    }

  }

  # --------------------------------
  # Precompute U^m
  # --------------------------------

  Um <- U^m

  # --------------------------------
  # Initialize accumulators
  # --------------------------------

  center_sum <- 0.0

  spread_sum <- 0.0

  p <- reference_dim[1]

  # --------------------------------
  # Compute weighted distances
  # --------------------------------

  for (i in seq_len(n)) {

    x <- fuzzy_data[[i]]

    for (g in seq_len(k)) {

      h <- prototypes[[g]]

      u_m <- Um[i, g]

      d_center <- 0.0

      d_spread <- 0.0

      for (j in seq_len(p)) {

        # dispersiones izquierda y derecha (alpha = c - l, beta = r - c)
        ax <- x[j, 2] - x[j, 1];  ah <- h[j, 2] - h[j, 1]
        bx <- x[j, 3] - x[j, 2];  bh <- h[j, 3] - h[j, 2]

        d_center <- d_center + (x[j, 2] - h[j, 2])^2

        d_spread <- d_spread + (ax - ah)^2 + (bx - bh)^2

      }

      center_sum <- center_sum +

        u_m * d_center

      spread_sum <- spread_sum +

        u_m * d_spread

    }

  }

  # --------------------------------
  # Total distance
  # --------------------------------

  total_sum <- center_sum + spread_sum

  if (!is.finite(total_sum) ||
      total_sum <= 0) {

    stop(
      "Unable to compute adaptive weights because the total distance is zero."
    )

  }

  # --------------------------------
  # Adaptive weights
  # --------------------------------

  wc <- spread_sum / total_sum

  ws <- 1 - wc

  # --------------------------------
  # FkM-F constraint
  # --------------------------------

  if (ws > 0.5) {

    wc <- 0.5

    ws <- 0.5

  }

  # --------------------------------
  # Numerical validation
  # --------------------------------

  if (!is.finite(wc) ||
      !is.finite(ws)) {

    stop(
      "Adaptive weights are not finite."
    )

  }

  if (wc < 0 ||
      wc > 1) {

    stop(
      "'wc' is outside the interval [0,1]."
    )

  }

  if (ws < 0 ||
      ws > 1) {

    stop(
      "'ws' is outside the interval [0,1]."
    )

  }

  if (

    abs(wc + ws - 1) >

      sqrt(.Machine$double.eps)

  ) {

    stop(
      "Adaptive weights do not satisfy wc + ws = 1."
    )

  }

  # --------------------------------
  # Return
  # --------------------------------

  return(

    list(

      wc = wc,

      ws = ws

    )

  )

}
