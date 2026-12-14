#' Build Fuzzy Dictionary
#'
#' Constructs a fuzzy dictionary according to the selected
#' scale type (symmetric or asymmetric).
#'
#' For symmetric dictionaries, predefined triangular fuzzy
#' numbers (TFNs) are returned. For asymmetric dictionaries,
#' the supplied matrix is validated and converted into the
#' internal list representation.
#'
#' @param type Character. Dictionary type.
#'   Either "symmetric" or "asymmetric".
#' @param option Character. Scale option
#'   ("A", "B", "C", or "D").
#' @param dictionary Optional numeric matrix defining an
#'   asymmetric fuzzy dictionary.
#'
#' @return A named list containing triangular fuzzy numbers.
#'
#' @keywords internal

build_dictionary <- function(
    type,
    option,
    dictionary = NULL
) {

  # --------------------------------
  # Validate type
  # --------------------------------

  if (!is.character(type) ||
      length(type) != 1 ||
      is.na(type)) {

    stop("'type' must be a single character value.")

  }

  type <- tolower(type)

  # --------------------------------
  # Symmetric dictionary
  # --------------------------------

  if (type == "symmetric") {

    dictionary_out <- default_symmetric_dictionary(
      option = option
    )

  }

  # --------------------------------
  # Asymmetric dictionary
  # --------------------------------

  else if (type == "asymmetric") {

    if (is.null(dictionary)) {

      stop(
        "A dictionary matrix must be provided ",
        "for asymmetric dictionaries."
      )

    }

    validate_asymmetric_dictionary(

      matrix = dictionary,

      option = option

    )

    dictionary_out <- convert_matrix_to_list(

      matrix = dictionary

    )

  }

  # --------------------------------
  # Invalid type
  # --------------------------------

  else {

    stop(
      "Invalid dictionary type. ",
      "Available types are ",
      "'symmetric' and 'asymmetric'."
    )

  }

  invisible(dictionary_out)

}