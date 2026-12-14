#' Prototype Results
#'
#' Returns cluster prototypes either as a flat data frame
#' or as a list of tables containing l, c and r values
#' for each variable.
#'
#' @param object An object of class "fcmTFN".
#' @param use_var_names Logical. If TRUE, variable names
#' are taken from `var_names`.
#' @param var_names Optional character vector of variable names.
#' @param format Character string specifying the output
#' format. Either "flat" (default) or "table".
#'
#' @return
#' If format = "flat", a data.frame containing all
#' prototype values.
#'
#' If format = "table", a named list of data.frames,
#' one for each cluster.
#'
#' @export

prototype_results <- function(
    object,
    use_var_names = FALSE,
    var_names = NULL,
    format = c("flat", "table")
) {

  # --------------------------------
  # Validate format
  # --------------------------------

  format <- match.arg(format)

  # --------------------------------
  # Validate object
  # --------------------------------

  if (!inherits(object, "fcmTFN")) {

    stop(
      "Argument 'object' must be an object of class 'fcmTFN'."
    )

  }

  prototypes <- object$prototypes

  if (is.null(prototypes)) {

    stop(
      "Cluster prototypes were not found."
    )

  }

  if (
    !is.list(prototypes) ||
    length(prototypes) == 0
  ) {

    stop(
      "Cluster prototypes must be a non-empty list."
    )

  }

  # --------------------------------
  # Validate use_var_names
  # --------------------------------

  if (
    !is.logical(use_var_names) ||
    length(use_var_names) != 1 ||
    is.na(use_var_names)
  ) {

    stop(
      "'use_var_names' must be TRUE or FALSE."
    )

  }

  # --------------------------------
  # Validate first prototype
  # --------------------------------

  first_proto <- prototypes[[1]]

  if (!is.matrix(first_proto)) {

    stop(
      "Each prototype must be a matrix."
    )

  }

  if (
    nrow(first_proto) == 0 ||
    ncol(first_proto) == 0
  ) {

    stop(
      "Prototype matrices cannot be empty."
    )

  }

  if (ncol(first_proto) != 3) {

    stop(
      "Each prototype must contain exactly three columns (l, c, r)."
    )

  }

  if (any(!is.finite(first_proto))) {

    stop(
      "Prototype matrices contain non-finite values."
    )

  }

  p <- nrow(first_proto)

  # --------------------------------
  # Validate all prototypes
  # --------------------------------

  for (g in seq_along(prototypes)) {

    proto <- prototypes[[g]]

    if (!is.matrix(proto)) {

      stop(
        "Each prototype must be a matrix."
      )

    }

    if (!identical(dim(proto), dim(first_proto))) {

      stop(
        "All prototype matrices must have identical dimensions."
      )

    }

    if (any(!is.finite(proto))) {

      stop(
        "Prototype matrices contain non-finite values."
      )

    }

  }

  k <- length(prototypes)

  # --------------------------------
  # Validate / generate variable names
  # --------------------------------

  if (use_var_names) {

    if (is.null(var_names)) {

      stop(
        "Argument 'var_names' must be supplied when use_var_names = TRUE."
      )

    }

    if (
      !is.character(var_names) ||
      length(var_names) != p
    ) {

      stop(
        "'var_names' must be a character vector with one name per variable."
      )

    }

    if (anyNA(var_names) || any(!nzchar(var_names))) {

      stop(
        "'var_names' must contain non-empty, non-missing names."
      )

    }

  } else {

    var_names <- paste0(
      "Var",
      seq_len(p)
    )

  }

  # --------------------------------
  # Flat representation
  # --------------------------------

  proto_mat <- matrix(
    NA_real_,
    nrow = p * 3,
    ncol = k
  )

  for (g in seq_len(k)) {

    proto_mat[, g] <- as.vector(
      prototypes[[g]]
    )

  }

  colnames(proto_mat) <- paste0(
    "Cluster_",
    seq_len(k)
  )

  row_names <- rep(
    paste0(var_names, "_"),
    each = 3
  )

  row_names <- paste0(
    row_names,
    rep(
      c("l", "c", "r"),
      times = p
    )
  )

  rownames(proto_mat) <- row_names

  if (format == "flat") {

    return(
      round(
        as.data.frame(proto_mat),
        3
      )
    )

  }

  # --------------------------------
  # Table representation
  # --------------------------------

  proto_tables <- lapply(

    prototypes,

    function(proto) {

      tbl <- round(
        as.data.frame(proto),
        3
      )

      colnames(tbl) <- c(
        "l",
        "c",
        "r"
      )

      rownames(tbl) <- var_names

      tbl

    }

  )

  names(proto_tables) <- paste0(
    "Cluster_",
    seq_len(k)
  )

  proto_tables

}