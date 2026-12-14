#' Update Membership Matrix
#'
#' Updates the fuzzy membership matrix (U)
#' based on distances between observations
#' and cluster prototypes.
#'
#' @param fuzzy_data List of TFN matrices.
#' @param prototypes List of cluster prototypes.
#' @param wc Modal weight.
#' @param ws Spread weight.
#' @param m Numeric. Fuzzifier parameter (default = 2).
#'
#' @return Updated membership matrix U.
#'
#' @keywords internal

update_membership <- function(
    fuzzy_data,
    prototypes,
    wc,
    ws,
    m = 2
) {

  # --------------------------------
  # Validate fuzzy_data
  # --------------------------------

  if (
    !is.list(fuzzy_data) ||
    length(fuzzy_data) == 0
  ) {

    stop(
      "'fuzzy_data' must be a non-empty list."
    )

  }

  if (
    !all(
      vapply(
        fuzzy_data,
        is.matrix,
        logical(1)
      )
    )
  ) {

    stop(
      "Each element of 'fuzzy_data' must be a matrix."
    )

  }

  # --------------------------------
  # Validate prototypes
  # --------------------------------

  if (
    !is.list(prototypes) ||
    length(prototypes) == 0
  ) {

    stop(
      "'prototypes' must be a non-empty list."
    )

  }

  if (
    !all(
      vapply(
        prototypes,
        is.matrix,
        logical(1)
      )
    )
  ) {

    stop(
      "Each element of 'prototypes' must be a matrix."
    )

  }

  # --------------------------------
  # Validate parameters
  # --------------------------------

  if (
    !is.numeric(m) ||
    length(m) != 1 ||
    !is.finite(m) ||
    m <= 1
  ) {

    stop(
      "Parameter 'm' must be a finite numeric value greater than 1."
    )

  }

  if (
    !is.numeric(wc) ||
    length(wc) != 1 ||
    !is.finite(wc)
  ) {

    stop(
      "'wc' must be a single finite numeric value."
    )

  }

  if (
    !is.numeric(ws) ||
    length(ws) != 1 ||
    !is.finite(ws)
  ) {

    stop(
      "'ws' must be a single finite numeric value."
    )

  }

  if (
    wc < 0 ||
    wc > 1
  ) {

    stop(
      "'wc' must belong to the interval [0,1]."
    )

  }

  if (
    ws < 0 ||
    ws > 1
  ) {

    stop(
      "'ws' must belong to the interval [0,1]."
    )

  }

  tolerance <- sqrt(.Machine$double.eps)

  if (
    abs(wc + ws - 1) > tolerance
  ) {

    stop(
      "'wc' and 'ws' must sum to one."
    )

  }

  # --------------------------------
  # Dimensions
  # --------------------------------

  n <- length(fuzzy_data)
  k <- length(prototypes)

  # --------------------------------
  # Validate prototype structure
  # --------------------------------

  reference_dim <- dim(
    prototypes[[1]]
  )

  if (
    length(reference_dim) != 2 ||
    reference_dim[1] == 0 ||
    reference_dim[2] == 0
  ) {

    stop(
      "Prototype matrices cannot be empty."
    )

  }

  if (
    reference_dim[2] != 3
  ) {

    stop(
      "Prototype matrices must have exactly 3 columns."
    )

  }

  # --------------------------------
  # Validate fuzzy observations
  # --------------------------------

  for (i in seq_len(n)) {

    x <- fuzzy_data[[i]]

    if (
      !identical(
        dim(x),
        reference_dim
      )
    ) {

      stop(
        "Each fuzzy observation must have the same dimensions as the prototypes."
      )

    }

    if (
      any(!is.finite(x))
    ) {

      stop(
        "Fuzzy observations contain non-finite values."
      )

    }

  }

  # --------------------------------
  # Validate prototypes
  # --------------------------------

  for (g in seq_len(k)) {

    proto <- prototypes[[g]]

    if (
      !identical(
        dim(proto),
        reference_dim
      )
    ) {

      stop(
        "All prototype matrices must have identical dimensions."
      )

    }

    if (
      any(!is.finite(proto))
    ) {

      stop(
        "Prototype matrices contain non-finite values."
      )

    }

  }

  # --------------------------------
  # Initialize membership matrix
  # --------------------------------

  U <- matrix(
    0,
    nrow = n,
    ncol = k
  )

  exponent <- 1 / (m - 1)

  # --------------------------------
  # Update memberships
  # --------------------------------

  for (i in seq_len(n)) {

    # Compute distances from observation i
    # to all cluster prototypes

    dist_vec <- vapply(

      seq_len(k),

      function(g) {

        fuzzy_distance(
          x = fuzzy_data[[i]],
          h = prototypes[[g]],
          wc = wc,
          ws = ws
        )

      },

      numeric(1)

    )

    # ------------------------------
    # Validate distances
    # ------------------------------

    if (
      any(!is.finite(dist_vec))
    ) {

      stop(
        "Non-finite distance detected while updating memberships."
      )

    }

    if (
      any(dist_vec < 0)
    ) {

      stop(
        "Distances must be non-negative."
      )

    }

    # ------------------------------
    # Exact coincidence
    # ------------------------------

    zero_distance <- which(
      dist_vec <= tolerance
    )

    if (
      length(zero_distance) > 0
    ) {

      U[i, ] <- 0

      U[
        i,
        zero_distance[1]
      ] <- 1

      next

    }

    # ------------------------------
    # Standard FCM update
    # ------------------------------
    #
    # u_ig =
    #
    # 1
    # -------------------------------
    # sum_g' (
    #   d_ig / d_ig'
    # )^(1/(m-1))

    for (g in seq_len(k)) {

      U[i, g] <-

        1 /

        sum(

          (

            dist_vec[g] /

              dist_vec

          )^exponent

        )

    }

  }

  # --------------------------------
  # Numerical validation
  # --------------------------------

  row_sums <- rowSums(U)

  if (
    any(!is.finite(row_sums))
  ) {

    stop(
      "Updated membership matrix contains non-finite row sums."
    )

  }

  if (
    any(
      abs(row_sums - 1) > tolerance
    )
  ) {

    stop(
      "Rows of the updated membership matrix do not sum to one."
    )

  }

  if (
    any(!is.finite(U))
  ) {

    stop(
      "Updated membership matrix contains non-finite values."
    )

  }

  if (
    any(U < 0) ||
    any(U > 1)
  ) {

    stop(
      "Updated membership values must belong to the interval [0,1]."
    )

  }

  # --------------------------------
  # Return
  # --------------------------------

  return(U)

}