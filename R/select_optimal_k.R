#' Select Optimal Number of Clusters
#'
#' Runs the FkM-F clustering algorithm for
#' multiple candidate numbers of clusters,
#' evaluates each solution using the Xie-Beni
#' validity index, and selects the optimal one.
#'
#' @param fuzzy_data List of TFN matrices.
#' @param k_values Numeric vector of candidate
#' numbers of clusters.
#' @param m Numeric. Fuzzifier parameter.
#' @param epsilon Positive numeric value specifying
#' the convergence tolerance.
#' @param max_iter Positive integer specifying the
#' maximum number of iterations.
#' @param n_init Positive integer specifying the
#' number of random initializations for each
#' candidate value of k.
#' @param seed Optional integer used to initialize
#' the random number generator. If NULL, the current
#' random state is used.
#' @param verbose Logical; if TRUE, progress
#' information is printed during execution.
#'
#' @return A list containing:
#' \itemize{
#' \item best_k Optimal number of clusters.
#' \item best_index Position of the optimal solution.
#' \item k_values Candidate numbers of clusters evaluated.
#' \item xb_values Xie-Beni index for each candidate k.
#' \item results List of clustering solutions.
#' }
#'
#' @keywords internal

select_optimal_k <- function(
    fuzzy_data,
    k_values,
    m = 2,
    epsilon = 1e-6,
    max_iter = 1000,
    n_init = 10,
    seed = NULL,
    verbose = TRUE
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

  # --------------------------------
  # Validate k_values
  # --------------------------------

  if (
    !is.numeric(k_values) ||
    length(k_values) == 0
  ) {

    stop(
      "'k_values' must be a non-empty numeric vector."
    )

  }

  if (any(!is.finite(k_values))) {

    stop(
      "'k_values' must contain only finite values."
    )

  }

  if (any(k_values < 2)) {

    stop(
      "All values in 'k_values' must be greater than or equal to 2."
    )

  }

  if (any(k_values != as.integer(k_values))) {

    stop(
      "'k_values' must contain integer values."
    )

  }

  if (any(k_values > length(fuzzy_data))) {

    stop(
      "Candidate values in 'k_values' cannot exceed the number of observations."
    )

  }

  # --------------------------------
  # Validate m
  # --------------------------------

  if (
    !is.numeric(m) ||
    length(m) != 1 ||
    !is.finite(m) ||
    m <= 1
  ) {

    stop(
      "'m' must be a finite numeric value greater than 1."
    )

  }

  # --------------------------------
  # Validate epsilon
  # --------------------------------

  if (
    !is.numeric(epsilon) ||
    length(epsilon) != 1 ||
    !is.finite(epsilon) ||
    epsilon <= 0
  ) {

    stop(
      "'epsilon' must be a finite positive numeric value."
    )

  }

  # --------------------------------
  # Validate max_iter
  # --------------------------------

  if (
    !is.numeric(max_iter) ||
    length(max_iter) != 1 ||
    !is.finite(max_iter) ||
    max_iter < 1 ||
    max_iter != as.integer(max_iter)
  ) {

    stop(
      "'max_iter' must be a positive integer."
    )

  }

  # --------------------------------
  # Validate n_init
  # --------------------------------

  if (
    !is.numeric(n_init) ||
    length(n_init) != 1 ||
    !is.finite(n_init) ||
    n_init < 1 ||
    n_init != as.integer(n_init)
  ) {

    stop(
      "'n_init' must be a positive integer."
    )

  }

  # --------------------------------
  # Validate seed
  # --------------------------------

  if (!is.null(seed)) {

    if (
      !is.numeric(seed) ||
      length(seed) != 1 ||
      !is.finite(seed)
    ) {

      stop(
        "'seed' must be NULL or a single finite numeric value."
      )

    }

  }

  # --------------------------------
  # Validate verbose
  # --------------------------------

  if (
    !is.logical(verbose) ||
    length(verbose) != 1 ||
    is.na(verbose)
  ) {

    stop(
      "'verbose' must be TRUE or FALSE."
    )

  }

  # --------------------------------
  # Prepare candidate values
  # --------------------------------

  k_values <- sort(unique(as.integer(k_values)))

  xb_values <- numeric(
    length(k_values)
  )

  results_list <- vector(
    "list",
    length(k_values)
  )

  required_result <- c(
    "U",
    "prototypes",
    "wc",
    "ws"
  )

  # --------------------------------
  # Evaluate candidate solutions
  # --------------------------------

  for (i in seq_along(k_values)) {

    k <- k_values[i]

    if (verbose) {

      cat(
        "Evaluating k =",
        k,
        "\n"
      )

    }

    result <- fkm_f_algorithm(

      fuzzy_data = fuzzy_data,

      k = k,

      m = m,

      epsilon = epsilon,

      max_iter = max_iter,

      n_init = n_init,

      seed = seed

    )

    # ------------------------------
    # Validate algorithm output
    # ------------------------------

    if (
      !is.list(result) ||
      !all(required_result %in% names(result))
    ) {

      stop(
        "Internal error: 'fkm_f_algorithm()' returned an invalid object."
      )

    }

    # ------------------------------
    # Compute Xie-Beni index
    # ------------------------------

    xb <- compute_xie_beni_index(

      fuzzy_data = fuzzy_data,

      U = result$U,

      prototypes = result$prototypes,

      wc = result$wc,

      ws = result$ws,

      m = m

    )

    # ------------------------------
    # Validate Xie-Beni index
    # ------------------------------

    if (
      !is.numeric(xb) ||
      length(xb) != 1 ||
      is.na(xb) ||
      xb < 0
    ) {

      stop(
        "Xie-Beni index returned an invalid value."
      )

    }

    xb_values[i] <- xb

    results_list[[i]] <- result

    if (verbose) {

      cat(
        "   Xie-Beni =",
        round(xb, 6),
        "\n"
      )

    }

  }


  if (all(is.infinite(xb_values))) {
    stop("All candidate solutions are degenerate (coincident prototypes). ",
         "Try a different range of 'k_values' or a different 'm'.")
  }

  # --------------------------------
  # Select optimal solution
  # --------------------------------

  best_index <- which.min(
    xb_values
  )

  best_k <- k_values[best_index]

  if (verbose) {

    cat(
      "\nOptimal number of clusters:",
      best_k,
      "\n"
    )

  }

  # --------------------------------
  # Return result
  # --------------------------------

  list(

    best_k = best_k,

    best_index = best_index,

    k_values = k_values,

    xb_values = xb_values,

    results = results_list

  )

}
