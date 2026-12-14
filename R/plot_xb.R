#' Plot Xie-Beni Index
#'
#' Plots the Xie-Beni validity index
#' across candidate numbers of clusters.
#' Values of k whose solution is degenerate
#' (Xie-Beni = Inf, coincident prototypes) are
#' marked with a cross at the top of the plot.
#'
#' @importFrom graphics par plot points text
#'
#' @param object An object of class "fcmTFN".
#' @param mark_optimal Logical. If TRUE (default),
#' highlights the selected optimal number of clusters.
#' @param type Character string indicating the plotting
#' style (see graphics::plot).
#' @param show_title Logical. If TRUE (default),
#' displays the plot title.
#' @param ... Additional graphical parameters.
#'
#' @return Invisibly returns NULL.
#'
#' @export

plot_xb <- function(
    object,
    mark_optimal = TRUE,
    type = "b",
    show_title = TRUE,
    ...
) {

  # --------------------------------
  # Validate object
  # --------------------------------

  if (!inherits(object, "fcmTFN")) {

    stop("object must be of class 'fcmTFN'.")

  }

  # --------------------------------
  # Validate arguments
  # --------------------------------

  if (!is.logical(mark_optimal) ||
      length(mark_optimal) != 1 ||
      is.na(mark_optimal)) {

    stop("'mark_optimal' must be a single logical value.")

  }

  if (!is.logical(show_title) ||
      length(show_title) != 1 ||
      is.na(show_title)) {

    stop("'show_title' must be a single logical value.")

  }

  if (!is.character(type) ||
      length(type) != 1 ||
      is.na(type)) {

    stop("'type' must be a single character string.")

  }

  # --------------------------------
  # Validate stored results
  # --------------------------------

  if (is.null(object$k_values)) {

    stop("'k_values' not found in object.")

  }

  if (is.null(object$xb_values)) {

    stop("'xb_values' not found in object.")

  }

  if (is.null(object$best_k)) {

    stop("'best_k' not found in object.")

  }

  k_vals <- object$k_values

  xb_vals <- object$xb_values

  if (length(k_vals) != length(xb_vals)) {

    stop("Mismatch between 'k_values' and 'xb_values'.")

  }

  if (length(k_vals) == 0) {

    stop("No Xie-Beni values available.")

  }

  if (any(is.na(k_vals)) ||
      any(is.na(xb_vals))) {

    stop("'k_values' and 'xb_values' cannot contain missing values.")

  }

  # k must be finite; Inf is allowed in xb_values
  # (it flags a degenerate solution)
  if (any(!is.finite(k_vals))) {

    stop("'k_values' must contain finite values.")

  }

  if (!(object$best_k %in% k_vals)) {

    stop("'best_k' is not contained in 'k_values'.")

  }

  finite_idx <- is.finite(xb_vals)
  inf_idx <- !finite_idx

  if (!any(finite_idx)) {

    stop("All Xie-Beni values are Inf; nothing to plot.")

  }

  # --------------------------------
  # Title
  # --------------------------------

  plot_title <- if (show_title) {

    "Cluster Validation: Xie-Beni Index"

  } else {

    ""

  }

  top_margin <- if (show_title) 4 else 1

  op <- par(

    mar = c(5, 4, top_margin, 2) + 0.1

  )

  on.exit(par(op))

  # --------------------------------
  # Axis limits (finite values only)
  # --------------------------------

  y_range <- range(xb_vals[finite_idx])

  span <- diff(y_range)

  if (span == 0) {

    span <- max(abs(y_range[2]), 1) * 0.1

  }

  # Headroom at the top to place the Inf markers
  y_top <- y_range[2] + 0.15 * span

  y_lim <- if (any(inf_idx)) {

    c(y_range[1], y_top)

  } else {

    y_range

  }

  # --------------------------------
  # Plot
  # --------------------------------

  plot(

    x = k_vals[finite_idx],

    y = xb_vals[finite_idx],

    type = type,

    xlim = range(k_vals),

    ylim = y_lim,

    xlab = "Number of clusters (k)",

    ylab = "Xie-Beni Index",

    main = plot_title,

    ...

  )

  # --------------------------------
  # Mark degenerate solutions (Inf)
  # --------------------------------

  if (any(inf_idx)) {

    points(

      k_vals[inf_idx],

      rep(y_top, sum(inf_idx)),

      pch = 4

    )

    text(

      k_vals[inf_idx],

      rep(y_top, sum(inf_idx)),

      labels = "Inf",

      pos = 1,

      cex = 0.8

    )

  }

  # --------------------------------
  # Highlight optimum
  # --------------------------------

  if (mark_optimal) {

    idx <- which(k_vals == object$best_k)

    points(

      k_vals[idx],

      xb_vals[idx],

      pch = 19

    )

    text(

      k_vals[idx],

      xb_vals[idx],

      labels = paste0("Optimal k = ", object$best_k),

      pos = 3

    )

  }

  invisible(NULL)

}
