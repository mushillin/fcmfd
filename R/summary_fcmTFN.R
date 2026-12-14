#' Summary Method for fcmTFN Objects
#'
#' Displays a summary of the fitted fuzzy C-means
#' clustering model for triangular fuzzy numbers.
#'
#' @param object An object of class "fcmTFN".
#' @param ... Additional arguments (not used).
#'
#' @return The input object, invisibly.
#'
#' @export

summary.fcmTFN <- function(
    object,
    ...
) {

  # --------------------------------
  # Validate object class
  # --------------------------------

  if (!inherits(object, "fcmTFN")) {

    stop(
      "Argument 'object' must be an object of class 'fcmTFN'."
    )

  }

  # --------------------------------
  # Validate required components
  # --------------------------------

  required <- c(

    "best_k",

    "k_values",

    "xb_values",

    "iterations",

    "wc",

    "ws",

    "type",

    "option"

  )

  missing <- setdiff(
    required,
    names(object)
  )

  if (length(missing) > 0) {

    stop(

      "Object 'object' is missing required component(s): ",

      paste(
        missing,
        collapse = ", "
      )

    )

  }

  # --------------------------------
  # Print summary
  # --------------------------------

  cat("\n")

  cat(
    "Fuzzy C-Means Clustering for TFN\n"
  )

  cat(
    "---------------------------------\n\n"
  )

  cat(
    "Optimal number of clusters : ",
    object$best_k,
    "\n\n",
    sep = ""
  )

  cat("Weights:\n")

  cat(
    "wc = ",
    round(object$wc, 6),
    "\n",
    sep = ""
  )

  cat(
    "ws = ",
    round(object$ws, 6),
    "\n\n",
    sep = ""
  )

  cat(
    "Iterations : ",
    object$iterations,
    "\n",
    sep = ""
  )

  if (!is.null(object$converged)) {
    cat(
      "Converged  : ",
      object$converged,
      "\n",
      sep = ""
    )
  }

  cat("\n")

  cat("Scale configuration:\n")

  cat(
    "Type   : ",
    object$type,
    "\n",
    sep = ""
  )

  cat(
    "Option : ",
    object$option,
    "\n\n",
    sep = ""
  )

  cat("Xie-Beni index:\n")

  for (i in seq_along(object$k_values)) {

    xb_i <- object$xb_values[i]

    cat(
      "k = ",
      object$k_values[i],
      " : ",
      if (is.infinite(xb_i)) "Inf (degenerate: coincident prototypes)" else round(xb_i, 6),
      "\n",
      sep = ""
    )

  }

  cat("\n")

  invisible(object)

}
