#' Initialize Membership Matrix
#'
#' Generates an initial fuzzy membership matrix (U)
#' with random values and normalizes each row so that
#' memberships sum to one.
#'
#' @param n Integer. Number of observations.
#' @param k Integer. Number of clusters.
#' @param seed Optional integer used to initialize
#' the random number generator. If NULL,
#' the current random state is used.
#'
#' @return A numeric matrix of size n × k representing
#' initial membership degrees.
#'
#' @keywords internal

initialize_U <- function(
    n,
    k,
    seed = NULL
) {

  # --------------------------------
  # Validate n
  # --------------------------------

  if (
    !is.numeric(n) ||
    length(n) != 1 ||
    is.na(n) ||
    n <= 0 ||
    n != as.integer(n)
  ) {

    stop(
      "'n' must be a positive integer."
    )

  }

  # --------------------------------
  # Validate k
  # --------------------------------

  if (
    !is.numeric(k) ||
    length(k) != 1 ||
    is.na(k) ||
    k <= 0 ||
    k != as.integer(k)
  ) {

    stop(
      "'k' must be a positive integer."
    )

  }

  # --------------------------------
  # Validate seed
  # --------------------------------

  if (!is.null(seed)) {

    if (
      !is.numeric(seed) ||
      length(seed) != 1 ||
      is.na(seed)
    ) {

      stop(
        "'seed' must be NULL or a single numeric value."
      )

    }

    set.seed(seed)

  }

  # --------------------------------
  # Generate random memberships
  # --------------------------------

  U <- matrix(

    runif(n * k),

    nrow = n,

    ncol = k

  )

  # --------------------------------
  # Normalize memberships
  # --------------------------------

  U <- normalize_membership(U)

  # --------------------------------
  # Validate result
  # --------------------------------

  validate_membership_matrix(U)

  return(U)

}

# --------------------------------
# Normalize membership matrix
# --------------------------------

normalize_membership <- function(U) {

  row_totals <- rowSums(U)

  if (

    any(row_totals <= 0)

  ) {

    stop(

      "Unable to normalize the membership matrix because at least one row sum is zero."

    )

  }

  U <- U / row_totals

  return(U)

}

# --------------------------------
# Validate membership matrix
# --------------------------------

validate_membership_matrix <- function(U) {

  tolerance <- sqrt(.Machine$double.eps)

  # --------------------------------
  # Check finite values first
  # --------------------------------

  if (

    any(

      !is.finite(U)

    )

  ) {

    stop(

      "Membership matrix contains non-finite values."

    )

  }

  # --------------------------------
  # Check row sums
  # --------------------------------

  if (

    any(

      abs(

        rowSums(U) - 1

      ) > tolerance

    )

  ) {

    stop(

      "Rows of the membership matrix do not sum to one."

    )

  }

  invisible(TRUE)

}
