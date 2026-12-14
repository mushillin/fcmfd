#' Fuzzy K-Means for Triangular Fuzzy Numbers
#'
#' Core implementation of the Fuzzy K-Means for Fuzzy Data (FkM-F)
#' algorithm using triangular fuzzy numbers (TFNs).
#'
#' @param fuzzy_data A non-empty list of triangular fuzzy observations.
#' @param k Integer. Number of clusters.
#' @param m Numeric. Fuzzifier parameter. Must be greater than 1.
#' @param epsilon Numeric. Convergence tolerance.
#' @param max_iter Integer. Maximum number of iterations.
#' @param n_init Integer. Number of random initializations.
#' @param seed Optional numeric value used to initialize the RNG.
#'
#' @return A list containing the best clustering solution.
#' @keywords internal
fkm_f_algorithm <- function(
    fuzzy_data,
    k,
    m = 2,
    epsilon = 1e-6,
    max_iter = 1000,
    n_init = 10,
    seed = NULL
) {

  # --------------------------------
  # Validate arguments
  # --------------------------------
  if (!is.list(fuzzy_data)) stop("'fuzzy_data' must be a list.")
  if (length(fuzzy_data) == 0) stop("'fuzzy_data' cannot be empty.")
  if (!all(vapply(fuzzy_data, is.matrix, logical(1)))) {
    stop("Each element of 'fuzzy_data' must be a matrix.")
  }

  if (!is.numeric(k) || length(k) != 1 || is.na(k) || k != as.integer(k) || k < 2) {
    stop("'k' must be an integer greater than or equal to 2.")
  }
  if (k > length(fuzzy_data)) stop("'k' cannot exceed the number of observations.")

  if (!is.numeric(m) || length(m) != 1 || is.na(m) || m <= 1) {
    stop("'m' must be a numeric value greater than 1.")
  }
  if (!is.numeric(epsilon) || length(epsilon) != 1 || is.na(epsilon) || epsilon <= 0) {
    stop("'epsilon' must be a positive numeric value.")
  }
  if (!is.numeric(max_iter) || length(max_iter) != 1 || is.na(max_iter) || max_iter != as.integer(max_iter) || max_iter < 1) {
    stop("'max_iter' must be a positive integer.")
  }
  if (!is.numeric(n_init) || length(n_init) != 1 || is.na(n_init) || n_init != as.integer(n_init) || n_init < 1) {
    stop("'n_init' must be a positive integer.")
  }

  if (!is.null(seed)) {
    if (!is.numeric(seed) || length(seed) != 1 || is.na(seed)) {
      stop("'seed' must be NULL or a single numeric value.")
    }
  }

  # --------------------------------
  # Validate TFN structure
  # --------------------------------
  reference_dim <- dim(fuzzy_data[[1]])
  if (length(reference_dim) != 2 || reference_dim[2] != 3) {
    stop("Each TFN matrix must have exactly three columns.")
  }

  p <- reference_dim[1]
  for (i in seq_along(fuzzy_data)) {
    current_dim <- dim(fuzzy_data[[i]])
    if (length(current_dim) != 2 || current_dim[2] != 3) {
      stop("Each TFN matrix must have exactly three columns.")
    }
    if (current_dim[1] != p) {
      stop("All TFN matrices must have the same number of variables.")
    }
    if (!is.numeric(fuzzy_data[[i]])) {
      stop("Each TFN matrix must contain only numeric values.")
    }
    if (any(!is.finite(fuzzy_data[[i]]))) {
      stop("TFN matrices cannot contain NA, NaN or Inf values.")
    }
  }

  # --------------------------------
  # Basic dimensions & RNG Setup
  # --------------------------------
  n <- length(fuzzy_data)

  if (!is.null(seed)) {
    set.seed(seed)
  }

  best_J <- Inf
  best_result <- NULL

  # --------------------------------
  # Loop for Multiple Initializations
  # --------------------------------
  for (init in 1:n_init) {

    # Initialize random membership matrix U (n x k) normalized by row
    U <- matrix(runif(n * k), nrow = n, ncol = k)
    U <- U / rowSums(U)

    J_old <- Inf
    converged <- FALSE
    iter <- 0

    # ------------------------------
    # Optimization Loop
    # ------------------------------
    while (!converged && iter < max_iter) {
      iter <- iter + 1

      # Step 1: Compute prototypes
      prototypes <- compute_prototypes(
        fuzzy_data = fuzzy_data,
        U = U,
        m = m
      )

      # Step 2: Compute adaptive weights
      weights <- compute_weights(
        fuzzy_data = fuzzy_data,
        prototypes = prototypes,
        U = U,
        m = m
      )

      wc <- weights$wc
      ws <- weights$ws

      # Numerical validation for weights
      if (!is.finite(wc) || !is.finite(ws)) {
        stop("Adaptive weights contain non-finite values.")
      }

      # Step 3: Update memberships
      U <- update_membership(
        fuzzy_data = fuzzy_data,
        prototypes = prototypes,
        wc = wc,
        ws = ws,
        m = m
      )

      # Validate updated memberships
      if (any(!is.finite(U))) {
        stop("Updated membership matrix contains non-finite values.")
      }
      if (any(U < 0 | U > 1)) {
        stop("Membership degrees must belong to the interval [0,1].")
      }

      # Step 4: Evaluate objective function
      # (Se requiere la función externa 'compute_objective')
      J <- compute_objective(
        fuzzy_data = fuzzy_data,
        prototypes = prototypes,
        U = U,
        wc = wc,
        ws = ws,
        m = m
      )

      # Check convergence
      if (abs(J - J_old) < epsilon) {
        converged <- TRUE
      }
      J_old <- J
    }

    # --------------------------------
    # Keep best solution
    # --------------------------------
    if (is.finite(J) && J < best_J) {
      best_J <- J
      best_result <- list(
        U = U,
        prototypes = prototypes,
        wc = wc,
        ws = ws,
        objective = J,
        iterations = iter,
        initialization = init,
        k = k,
        converged = converged
      )
    }
  }

  # --------------------------------
  # Final validation
  # --------------------------------
  if (is.null(best_result)) {
    stop("Unable to obtain a valid clustering solution.")
  }
  if (!is.matrix(best_result$U)) {
    stop("Internal error: invalid membership matrix.")
  }
  if (!is.list(best_result$prototypes)) {
    stop("Internal error: invalid prototypes.")
  }
  if (!is.numeric(best_result$wc) || !is.numeric(best_result$ws)) {
    stop("Internal error: invalid adaptive weights.")
  }
  if (abs(best_result$wc + best_result$ws - 1) > sqrt(.Machine$double.eps)) {
    stop("Internal error: adaptive weights do not sum to one.")
  }
  if (!is.finite(best_result$objective)) {
    stop("Internal error: objective function is not finite.")
  }
  if (any(abs(rowSums(best_result$U) - 1) > sqrt(.Machine$double.eps))) {
    stop("Internal error: membership matrix is not normalized.")
  }
  if (!best_result$converged) {
    warning("Maximum iterations reached without convergence (k = ", k, ").")
  }

  return(best_result)
}
