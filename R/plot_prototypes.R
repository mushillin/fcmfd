#' Plot Cluster Prototypes
#'
#' Visualizes cluster prototypes as interval plots
#' using triangular fuzzy numbers (TFNs).
#'
#' @importFrom graphics axis box legend par plot points segments
#'
#' @param object An object of class "fcmTFN".
#' @param cluster Integer specifying the cluster to plot
#' when \code{view = "single"}.
#' @param view Character string indicating the visualization
#' mode. Either \code{"single"} or \code{"global"}.
#' @param use_var_names Logical. If TRUE, custom variable
#' names are displayed.
#' @param var_names Optional character vector containing
#' variable names.
#' @param show_title Logical. If TRUE (default),
#' displays the plot title.
#' @param ... Additional graphical arguments passed to
#' \code{plot()}.
#'
#' @return Invisibly returns NULL.
#'
#' @export

plot_prototypes <- function(
    object,
    cluster = 1,
    view = c("single", "global"),
    use_var_names = FALSE,
    var_names = NULL,
    show_title = TRUE,
    ...
) {

  # --------------------------------
  # Validate object
  # --------------------------------

  if (!inherits(object, "fcmTFN")) {

    stop(
      "Argument 'object' must be of class 'fcmTFN'."
    )

  }

  if (is.null(object$prototypes)) {

    stop(
      "Prototypes not found in object."
    )

  }

  if (!is.list(object$prototypes)) {

    stop(
      "Prototypes must be stored as a list."
    )

  }

  if (length(object$prototypes) == 0) {

    stop(
      "No prototypes available."
    )

  }

  prototypes <- object$prototypes

  # --------------------------------
  # Validate arguments
  # --------------------------------

  if (!is.logical(show_title) ||
      length(show_title) != 1 ||
      is.na(show_title)) {

    stop(
      "Argument 'show_title' must be a single logical value."
    )

  }

  if (!is.logical(use_var_names) ||
      length(use_var_names) != 1 ||
      is.na(use_var_names)) {

    stop(
      "Argument 'use_var_names' must be a single logical value."
    )

  }

  if (!is.numeric(cluster) ||
      length(cluster) != 1 ||
      is.na(cluster)) {

    stop(
      "Argument 'cluster' must be a single numeric value."
    )

  }

  view <- match.arg(view)

  # --------------------------------
  # Validate prototypes
  # --------------------------------

  p <- NULL

  for (g in seq_along(prototypes)) {

    proto <- prototypes[[g]]

    if (!is.matrix(proto)) {

      stop(
        "Each prototype must be a matrix."
      )

    }

    if (ncol(proto) != 3) {

      stop(
        "Each prototype must contain three columns (l, c, r)."
      )

    }

    if (any(!is.finite(proto))) {

      stop(
        "Prototype contains non-finite values."
      )

    }

    if (is.null(p)) {

      p <- nrow(proto)

    } else if (nrow(proto) != p) {

      stop(
        "All prototypes must have the same number of variables."
      )

    }

  }

  k <- length(prototypes)

  # --------------------------------
  # Validate cluster
  # --------------------------------

  if (view == "single") {

    if (cluster < 1 || cluster > k) {

      stop(
        "Invalid cluster index."
      )

    }

  }

  # --------------------------------
  # Variable names
  # --------------------------------

  if (use_var_names) {

    if (is.null(var_names)) {

      stop(
        "Provide 'var_names' when use_var_names = TRUE."
      )

    }

    if (!is.character(var_names)) {

      stop(
        "'var_names' must be a character vector."
      )

    }

    if (length(var_names) != p) {

      stop(
        "Length of 'var_names' must match the number of variables."
      )

    }

  } else {

    var_names <- paste0(

      "Var",

      seq_len(p)

    )

  }

  # =================================
  # SINGLE VIEW
  # =================================

  if (view == "single") {

    proto <- prototypes[[cluster]]

    xmin <- min(proto[,1])

    xmax <- max(proto[,3])

    range_width <- xmax - xmin

    margin <- if (range_width == 0) 0.5 else 0.05 * range_width

    x_limits <- c(

      xmin - margin,

      xmax + margin

    )

    plot_title <- if (show_title) {

      paste(
        "Cluster",
        cluster,
        "Prototype"
      )

    } else {

      ""

    }

    top_margin <- if (show_title) 4 else 1

    op <- par(

      mar = c(5,4,top_margin,2) + 0.1

    )

    on.exit(

      par(op),

      add = TRUE

    )

    plot(

      NA,

      xlim = x_limits,

      ylim = c(1,p),

      xlab = "TFN values",

      ylab = "",

      yaxt = "n",

      main = plot_title,

      ...

    )

    axis(

      2,

      at = seq_len(p),

      labels = var_names,

      las = 1

    )

    for (j in seq_len(p)) {

      segments(

        proto[j,1],

        j,

        proto[j,3],

        j,

        lwd = 2

      )

      points(

        proto[j,2],

        j,

        pch = 19

      )

    }

    box()

    return(

      invisible(NULL)

    )

  }

  # =================================
  # GLOBAL VIEW
  # =================================

  all_proto <- do.call(

    rbind,

    prototypes

  )

  xmin <- min(all_proto[,1])

  xmax <- max(all_proto[,3])

  range_width <- xmax - xmin

  margin <- if (range_width == 0) 0.5 else 0.05 * range_width

  x_limits <- c(

    xmin - margin,

    xmax + margin

  )

  cols <- c(

    "#1B9E77",
    "#377EB8",
    "#E41A1C",
    "#984EA3",
    "#FF7F00",
    "#A65628",
    "#F781BF",
    "#4DAF4A"

  )

  cols <- rep(

    cols,

    length.out = k

  )

  plot_title <- if (show_title) {

    "Cluster Prototypes"

  } else {

    ""

  }

  top_margin <- if (show_title) 4 else 1

  op <- par(

    mar = c(5,4,top_margin,8) + 0.1,

    xpd = TRUE

  )

  on.exit(

    par(op),

    add = TRUE

  )

  plot(

    NA,

    xlim = x_limits,

    ylim = c(1,p),

    xlab = "TFN values",

    ylab = "",

    yaxt = "n",

    main = plot_title,

    ...

  )

  axis(

    2,

    at = seq_len(p),

    labels = var_names,

    las = 1

  )

  for (g in seq_len(k)) {

    proto <- prototypes[[g]]

    for (j in seq_len(p)) {

      segments(

        proto[j,1],

        j,

        proto[j,3],

        j,

        lwd = 2,

        col = cols[g]

      )

      points(

        proto[j,2],

        j,

        pch = 19,

        col = cols[g]

      )

    }

  }

  usr <- par("usr")

  offset <- 0.05 * (usr[2] - usr[1])

  legend(

    x = usr[2] + offset,

    y = usr[4],

    legend = paste(

      "Cluster",

      seq_len(k)

    ),

    col = cols[seq_len(k)],

    pch = 19,

    pt.cex = 1.3,

    lty = 0,

    bty = "n",

    xpd = TRUE,

    xjust = 0,

    yjust = 1

  )

  box()

  return(

    invisible(NULL)

  )

}