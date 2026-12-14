#' Compute Cluster Prototypes
#'
#' Computes fuzzy cluster prototypes (centroids)
#' using membership degrees and triangular fuzzy numbers.
#'
#' Each prototype is calculated as a weighted average
#' of fuzzy observations using membership degrees raised
#' to the fuzzifier parameter m.
#'
#' @param fuzzy_data A list of TFN matrices.
#' @param U Membership matrix.
#' @param m Numeric. Fuzzifier parameter (default = 2).
#'
#' @return A list of prototype matrices.
#'
#' @keywords internal

compute_prototypes <- function(
    fuzzy_data,
    U,
    m = 2
) {

  # --------------------------------
  # Validate inputs
  # --------------------------------

  if (!is.list(fuzzy_data)) {

    stop("'fuzzy_data' must be a list.")

  }

  if (length(fuzzy_data) == 0) {

    stop("'fuzzy_data' cannot be empty.")

  }

  if (!is.matrix(U)) {

    stop("'U' must be a matrix.")

  }

  if (!is.numeric(m) ||
      length(m) != 1 ||
      m <= 1) {

    stop("'m' must be a numeric value greater than 1.")

  }

  if (!all(vapply(fuzzy_data, is.matrix, logical(1)))) {

    stop("Each element of 'fuzzy_data' must be a matrix.")

  }

  n <- length(fuzzy_data)

  if (nrow(U) != n) {

    stop(
      "Number of rows in 'U' must match the number of observations."
    )

  }

  k <- ncol(U)

  p <- nrow(fuzzy_data[[1]])

  # --------------------------------
  # Validate dimensions
  # --------------------------------

  for (i in seq_len(n)) {

    if (nrow(fuzzy_data[[i]]) != p) {

      stop(
        "All fuzzy observations must have the same number of variables."
      )

    }

    if (ncol(fuzzy_data[[i]]) != 3) {

      stop(
        "Each fuzzy observation must have exactly 3 columns (l, c, r)."
      )

    }

  }

  # --------------------------------
  # Initialize prototypes
  # --------------------------------

  prototypes <- vector(
    "list",
    k
  )

  # --------------------------------
  # Loop over clusters
  # --------------------------------

  for (g in seq_len(k)) {

    proto <- matrix(

      NA_real_,

      nrow = p,

      ncol = 3

    )

    colnames(proto) <- c(
      "l",
      "c",
      "r"
    )

    # ------------------------------
    # Loop over variables
    # ------------------------------

    for (j in seq_len(p)) {

      numerator <- c(0, 0, 0)

      denominator <- 0

      # ----------------------------
      # Loop over observations
      # ----------------------------

      for (i in seq_len(n)) {

        u_m <- U[i, g]^m

        x <- fuzzy_data[[i]][j, ]

        numerator <- numerator + u_m * x

        denominator <- denominator + u_m

      }

      # ----------------------------
      # Numerical safeguard
      # ----------------------------

      if (denominator == 0) {

        stop(
          "Zero denominator while computing cluster prototypes."
        )

      }

      proto[j, ] <- numerator / denominator

    }

    colnames(proto) <- c(
      "l",
      "c",
      "r"
    )

    prototypes[[g]] <- proto

  }

  return(prototypes)

}