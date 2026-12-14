library(testthat)

# ============================================================
# Helper dictionaries
# ============================================================

dict_A <- matrix(
  c(
    1.0, 1, 2.2,
    1.0, 2, 2.7,
    2.5, 3, 3.5,
    3.3, 4, 5.0,
    3.8, 5, 5.0
  ),
  ncol = 3,
  byrow = TRUE
)

dict_B <- matrix(
  c(
    1.0,1,2.0,
    1.2,2,3.0,
    2.2,3,4.0,
    3.2,4,5.0,
    4.2,5,6.0,
    5.2,6,7.0,
    6.2,7,7.0
  ),
  ncol = 3,
  byrow = TRUE
)

dict_C <- cbind(
  l = c(1,1,2,3,4,5,6,7,8,9),
  c = 1:10,
  r = c(2,3,4,5,6,7,8,9,10,10)
)

dict_D <- cbind(
  l = c(0,0,1,2,3,4,5,6,7,8,9),
  c = 0:10,
  r = c(1,2,3,4,5,6,7,8,9,10,10)
)

# ============================================================
# Symmetric dictionaries
# ============================================================

test_that("Symmetric option A", {

  expect_equal(

    build_dictionary("symmetric","A"),

    default_symmetric_dictionary("A")

  )

})

test_that("Symmetric option B", {

  expect_equal(

    build_dictionary("symmetric","B"),

    default_symmetric_dictionary("B")

  )

})

test_that("Symmetric option C", {

  expect_equal(

    build_dictionary("symmetric","C"),

    default_symmetric_dictionary("C")

  )

})

test_that("Symmetric option D", {

  expect_equal(

    build_dictionary("symmetric","D"),

    default_symmetric_dictionary("D")

  )

})

# ============================================================
# Lowercase type
# ============================================================

test_that("Lowercase symmetric type works", {

  expect_equal(

    build_dictionary("sYmMeTrIc","A"),

    default_symmetric_dictionary("A")

  )

})

# ============================================================
# Asymmetric dictionaries
# ============================================================

test_that("Asymmetric option A", {

  expect_equal(

    build_dictionary(

      type = "asymmetric",

      option = "A",

      dictionary = dict_A

    ),

    convert_matrix_to_list(dict_A)

  )

})

test_that("Asymmetric option B", {

  expect_equal(

    build_dictionary(

      "asymmetric",

      "B",

      dict_B

    ),

    convert_matrix_to_list(dict_B)

  )

})

test_that("Asymmetric option C", {

  expect_equal(

    build_dictionary(

      "asymmetric",

      "C",

      dict_C

    ),

    convert_matrix_to_list(dict_C)

  )

})

test_that("Asymmetric option D", {

  expect_equal(

    build_dictionary(

      "asymmetric",

      "D",

      dict_D

    ),

    convert_matrix_to_list(dict_D)

  )

})

# ============================================================
# Returned object
# ============================================================

test_that("Output is list", {

  dic <- build_dictionary(

    "symmetric",

    "A"

  )

  expect_type(dic,"list")

})

test_that("Returned dictionary has expected length", {

  expect_length(

    build_dictionary(

      "symmetric",

      "B"

    ),

    7

  )

})

# ============================================================
# Errors
# ============================================================

test_that("Invalid type", {

  expect_error(

    build_dictionary(

      "invalid",

      "A"

    )

  )

})

test_that("Numeric type", {

  expect_error(

    build_dictionary(

      1,

      "A"

    )

  )

})

test_that("Logical type", {

  expect_error(

    build_dictionary(

      TRUE,

      "A"

    )

  )

})

test_that("NA type", {

  expect_error(

    build_dictionary(

      NA_character_,

      "A"

    )

  )

})

test_that("Vector type", {

  expect_error(

    build_dictionary(

      c("symmetric","asymmetric"),

      "A"

    )

  )

})

test_that("Missing asymmetric dictionary", {

  expect_error(

    build_dictionary(

      "asymmetric",

      "A"

    )

  )

})

test_that("Asymmetric dictionary must be matrix", {

  expect_error(

    build_dictionary(

      "asymmetric",

      "A",

      dictionary = list()

    )

  )

})

test_that("Incorrect asymmetric dimensions", {

  bad <- matrix(

    1:10,

    ncol = 2

  )

  expect_error(

    build_dictionary(

      "asymmetric",

      "A",

      bad

    )

  )

})

# ============================================================
# Structural checks
# ============================================================

test_that("Dictionary names correspond to modal values", {

  dic <- build_dictionary(

    "symmetric",

    "A"

  )

  expect_equal(

    names(dic),

    c("1","2","3","4","5")

  )

})

test_that("Each TFN has three components", {

  dic <- build_dictionary(

    "symmetric",

    "D"

  )

  expect_true(

    all(

      vapply(

        dic,

        length,

        integer(1)

      ) == 3

    )

  )

})

test_that("Each TFN is numeric", {

  dic <- build_dictionary(

    "symmetric",

    "C"

  )

  expect_true(

    all(

      vapply(

        dic,

        is.numeric,

        logical(1)

      )

    )

  )

})

test_that("Each TFN has names", {

  dic <- build_dictionary(

    "symmetric",

    "A"

  )

  ok <- vapply(

    dic,

    function(x)

      identical(

        names(x),

        c("l","c","r")

      ),

    logical(1)

  )

  expect_true(all(ok))

})

test_that("TFNs satisfy l <= c <= r", {

  dic <- build_dictionary(

    "symmetric",

    "D"

  )

  ok <- vapply(

    dic,

    function(x)

      x["l"] <= x["c"] &&
      x["c"] <= x["r"],

    logical(1)

  )

  expect_true(all(ok))

})

# ============================================================
# Invisible return
# ============================================================

test_that("Function returns invisibly", {

  expect_type(

    build_dictionary(

      "symmetric",

      "A"

    ),

    "list"

  )

})
