#' Fuzzy C-Means Clustering for Triangular Fuzzy Numbers
#'
#' Performs fuzzy clustering on ordinal Likert-type data
#' represented as triangular fuzzy numbers (TFNs).
#'
#' The function automatically determines the optimal
#' number of clusters based on the Xie-Beni validity index.
#'
#' @references
#' Coppi, R., D'Urso, P., & Giordani, P. (2012).
#' Fuzzy and possibilistic clustering for fuzzy data.
#' <doi:10.1016/j.csda.2010.09.013>
#'
#' D'Urso, P., Disegna, M., Massari, R., & Osti, L. (2016).
#' Fuzzy segmentation of postmodern tourists.
#' Tourism Management, 55, 297-308.
#' <doi:10.1016/j.tourman.2016.03.018>
#'
#' Xie, X. L., & Beni, G. (1991).
#' A validity measure for fuzzy clustering.
#' <doi:10.1109/34.85677>
#'
#' @importFrom graphics axis box lines par segments text
#' @importFrom stats runif
#'
#' @param data A data.frame or matrix containing ordinal
#' Likert-type responses.
#'
#' @param type Character string specifying the fuzzy
#' dictionary type ("symmetric" or "asymmetric").
#'
#' @param option Character string specifying the Likert
#' scale option ("A", "B", "C", or "D").
#'
#' @param dictionary Optional custom fuzzy dictionary.
#'
#' @param k_values Numeric vector containing candidate
#' numbers of clusters to be evaluated.
#'
#' @param m Numeric. Fuzzifier parameter (m > 1).
#'
#' @param epsilon Positive numeric value specifying the
#' convergence tolerance.
#'
#' @param max_iter Positive integer specifying the
#' maximum number of iterations.
#'
#' @param n_init Positive integer specifying the number
#' of random initializations performed for each candidate
#' value of k. The solution with the smallest objective
#' function is retained.
#'
#' @param seed Optional integer used to initialize the
#' random number generator. If NULL, the current random
#' state is used.
#'
#' @param verbose Logical; if TRUE, progress information
#' is printed during execution.
#'
#' @return An object of class `"fcmTFN"` and `"fcm"`
#' containing:
#' \itemize{
#' \item the optimal number of clusters;
#' \item the membership matrix;
#' \item the fuzzy cluster prototypes;
#' \item the adaptive weights;
#' \item the objective function value;
#' \item the Xie-Beni validity index;
#' \item the original and fuzzy-transformed data;
#' \item whether the optimization converged.
#' }
#'
#' @examples
#' data(sim_likert7)
#' small <- sim_likert7[c(1:10, 201:210), ]
#' res <- fcmTFN(small, option = "B", k_values = 2, n_init = 1,
#'               seed = 123, verbose = FALSE)
#' summary(res)
#'
#' @export

fcmTFN <- function(
    data,
    type = "symmetric",
    option = "B",
    dictionary = NULL,
    k_values = 2:6,
    m = 2,
    epsilon = 1e-6,
    max_iter = 1000,
    n_init = 10,
    seed = NULL,
    verbose = TRUE
) {

  # ----------------------------------------
  # Parameter validation
  # ----------------------------------------

  if (missing(data)) {

    stop(
      "Argument 'data' is required."
    )

  }

  # m

  if (!is.numeric(m) ||
      length(m) != 1 ||
      !is.finite(m) ||
      m <= 1) {

    stop(
      "Parameter 'm' must be a finite numeric value greater than 1."
    )

  }

  # k_values

  if (!is.numeric(k_values) ||
      length(k_values) == 0 ||
      any(!is.finite(k_values))) {

    stop(
      "'k_values' must be a non-empty numeric vector of finite values."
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

  # epsilon

  if (!is.numeric(epsilon) ||
      length(epsilon) != 1 ||
      !is.finite(epsilon) ||
      epsilon <= 0) {

    stop(
      "'epsilon' must be a finite positive numeric value."
    )

  }

  # max_iter

  if (!is.numeric(max_iter) ||
      length(max_iter) != 1 ||
      !is.finite(max_iter) ||
      max_iter < 1 ||
      max_iter != as.integer(max_iter)) {

    stop(
      "'max_iter' must be a positive integer."
    )

  }

  # n_init

  if (!is.numeric(n_init) ||
      length(n_init) != 1 ||
      !is.finite(n_init) ||
      n_init < 1 ||
      n_init != as.integer(n_init)) {

    stop(
      "'n_init' must be a positive integer."
    )

  }

  # seed

  if (!is.null(seed)) {

    if (!is.numeric(seed) ||
        length(seed) != 1 ||
        !is.finite(seed) ||
        seed != as.integer(seed)) {

      stop(
        "'seed' must be NULL or a finite integer value."
      )

    }

  }

  # verbose

  if (!is.logical(verbose) ||
      length(verbose) != 1 ||
      is.na(verbose)) {

    stop(
      "'verbose' must be TRUE or FALSE."
    )

  }

  # ----------------------------------------
  # Candidate values
  # ----------------------------------------

  k_values <- sort(
    unique(
      as.integer(k_values)
    )
  )

  # ----------------------------------------
  # STEP 1 — Prepare input system
  # ----------------------------------------

  input_system <- prepare_input_system(

    data = data,

    type = type,

    option = option,

    dictionary = dictionary

  )

  # ----------------------------------------
  # STEP 2 — Determine optimal clustering
  # ----------------------------------------

  opt <- select_optimal_k(

    fuzzy_data = input_system$fuzzy_data,

    k_values = k_values,

    m = m,

    epsilon = epsilon,

    max_iter = max_iter,

    n_init = n_init,

    seed = seed,

    verbose = verbose

  )

  # ----------------------------------------
  # Validate optimization result
  # ----------------------------------------

  required_components <- c(
    "best_k",
    "best_index",
    "k_values",
    "xb_values",
    "results"
  )

  if (!is.list(opt) ||
      !all(required_components %in% names(opt))) {

    stop(
      "Internal error: 'select_optimal_k()' returned an invalid object."
    )

  }

  if (length(opt$results) == 0) {

    stop(
      "Internal error: no clustering solutions were returned."
    )

  }

  if (length(opt$best_index) != 1 ||
      !is.numeric(opt$best_index) ||
      opt$best_index < 1 ||
      opt$best_index > length(opt$results)) {

    stop(
      "Internal error: invalid optimal solution index."
    )

  }

  # ----------------------------------------
  # STEP 3 — Extract optimal solution
  # ----------------------------------------

  final_result <- opt$results[[opt$best_index]]

  required_result <- c(
    "U",
    "prototypes",
    "wc",
    "ws",
    "objective",
    "iterations",
    "initialization"
  )

  if (!is.list(final_result) ||
      !all(required_result %in% names(final_result))) {

    stop(
      "Internal error: invalid optimal clustering solution."
    )

  }

  # ----------------------------------------
  # STEP 4 — Build output object
  # ----------------------------------------

  result <- list(

    call = match.call(),

    # Optimal solution

    best_k = opt$best_k,

    best_index = opt$best_index,

    k_values = k_values,

    xb_values = opt$xb_values,

    # Clustering results

    U = final_result$U,

    prototypes = final_result$prototypes,

    # Adaptive weights

    wc = final_result$wc,

    ws = final_result$ws,

    # Optimization

    objective = final_result$objective,

    iterations = final_result$iterations,

    initialization = final_result$initialization,

    converged = final_result$converged,

    # Input data

    raw_data = input_system$raw_data,

    fuzzy_data = input_system$fuzzy_data,

    dictionary = input_system$dictionary,

    # Metadata

    type = input_system$type,

    option = input_system$option

  )

  # ----------------------------------------
  # Assign class
  # ----------------------------------------

  class(result) <- c(
    "fcmTFN",
    "fcm"
  )

  return(result)

}
