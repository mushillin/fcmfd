#' Default Symmetric Fuzzy Dictionary
#'
#' Generates predefined symmetric triangular fuzzy number (TFN)
#' dictionaries for ordinal Likert-type scales.
#'
#' Available options:
#' A: 5-point scale
#' B: 7-point scale
#' C: 10-point scale (1–10)
#' D: 11-point scale (0–10)
#'
#' @param option Character. Dictionary option
#' ("A", "B", "C", or "D").
#'
#' @return A named list containing triangular fuzzy numbers.
#'
#' @keywords internal

default_symmetric_dictionary <- function(option = "A") {

  # --------------------------------
  # Validate argument
  # --------------------------------

  if (!is.character(option) ||
      length(option) != 1 ||
      is.na(option)) {

    stop("'option' must be a single character value.")

  }

  option <- toupper(option)

  # --------------------------------
  # Dictionary selection
  # --------------------------------

  dictionary <- switch(

    option,

    "A" = list(

      "1" = c(l = 1, c = 1, r = 2),
      "2" = c(l = 1, c = 2, r = 3),
      "3" = c(l = 2, c = 3, r = 4),
      "4" = c(l = 3, c = 4, r = 5),
      "5" = c(l = 4, c = 5, r = 5)

    ),

    "B" = list(

      "1" = c(l = 1, c = 1, r = 2),
      "2" = c(l = 1, c = 2, r = 3),
      "3" = c(l = 2, c = 3, r = 4),
      "4" = c(l = 3, c = 4, r = 5),
      "5" = c(l = 4, c = 5, r = 6),
      "6" = c(l = 5, c = 6, r = 7),
      "7" = c(l = 6, c = 7, r = 7)

    ),

    "C" = list(

      "1"  = c(l = 1, c = 1, r = 2),
      "2"  = c(l = 1, c = 2, r = 3),
      "3"  = c(l = 2, c = 3, r = 4),
      "4"  = c(l = 3, c = 4, r = 5),
      "5"  = c(l = 4, c = 5, r = 6),
      "6"  = c(l = 5, c = 6, r = 7),
      "7"  = c(l = 6, c = 7, r = 8),
      "8"  = c(l = 7, c = 8, r = 9),
      "9"  = c(l = 8, c = 9, r = 10),
      "10" = c(l = 9, c = 10, r = 10)

    ),

    "D" = list(

      "0"  = c(l = 0, c = 0, r = 1),
      "1"  = c(l = 0, c = 1, r = 2),
      "2"  = c(l = 1, c = 2, r = 3),
      "3"  = c(l = 2, c = 3, r = 4),
      "4"  = c(l = 3, c = 4, r = 5),
      "5"  = c(l = 4, c = 5, r = 6),
      "6"  = c(l = 5, c = 6, r = 7),
      "7"  = c(l = 6, c = 7, r = 8),
      "8"  = c(l = 7, c = 8, r = 9),
      "9"  = c(l = 8, c = 9, r = 10),
      "10" = c(l = 9, c = 10, r = 10)

    ),

    NULL

  )

  # --------------------------------
  # Validate option
  # --------------------------------

  if (is.null(dictionary)) {

    stop(
      "Invalid symmetric dictionary option. ",
      "Available options are 'A', 'B', 'C', or 'D'."
    )

  }

  invisible(dictionary)

}