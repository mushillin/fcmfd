library(testthat)

# ============================================================
# default_symmetric_dictionary()
# ============================================================

test_that("Option A returns correct dictionary", {

  dic <- default_symmetric_dictionary("A")

  expect_type(dic, "list")
  expect_length(dic, 5)

  expect_equal(
    dic[["1"]],
    c(l = 1, c = 1, r = 2)
  )

  expect_equal(
    dic[["5"]],
    c(l = 4, c = 5, r = 5)
  )

})

test_that("Option B returns correct dictionary", {

  dic <- default_symmetric_dictionary("B")

  expect_type(dic, "list")
  expect_length(dic, 7)

  expect_equal(
    dic[["1"]],
    c(l = 1, c = 1, r = 2)
  )

  expect_equal(
    dic[["7"]],
    c(l = 6, c = 7, r = 7)
  )

})

test_that("Option C returns correct dictionary", {

  dic <- default_symmetric_dictionary("C")

  expect_type(dic, "list")
  expect_length(dic, 10)

  expect_equal(
    dic[["1"]],
    c(l = 1, c = 1, r = 2)
  )

  expect_equal(
    dic[["10"]],
    c(l = 9, c = 10, r = 10)
  )

})

test_that("Option D returns correct dictionary", {

  dic <- default_symmetric_dictionary("D")

  expect_type(dic, "list")
  expect_length(dic, 11)

  expect_equal(
    dic[["0"]],
    c(l = 0, c = 0, r = 1)
  )

  expect_equal(
    dic[["10"]],
    c(l = 9, c = 10, r = 10)
  )

})

# ============================================================
# Lowercase options
# ============================================================

test_that("Lowercase options are accepted", {

  expect_length(default_symmetric_dictionary("a"), 5)
  expect_length(default_symmetric_dictionary("b"), 7)
  expect_length(default_symmetric_dictionary("c"), 10)
  expect_length(default_symmetric_dictionary("d"), 11)

})

# ============================================================
# Default option
# ============================================================

test_that("Default option is A", {

  expect_equal(

    default_symmetric_dictionary(),

    default_symmetric_dictionary("A")

  )

})

# ============================================================
# Returned object
# ============================================================

test_that("Returned object is a list", {

  dic <- default_symmetric_dictionary()

  expect_type(dic, "list")

})

test_that("Each TFN is numeric", {

  dic <- default_symmetric_dictionary()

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

test_that("Each TFN has exactly three values", {

  dic <- default_symmetric_dictionary()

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

test_that("Each TFN has names l c r", {

  dic <- default_symmetric_dictionary()

  expect_true(

    all(

      vapply(

        dic,

        function(x)

          identical(

            names(x),

            c("l","c","r")

          ),

        logical(1)

      )

    )

  )

})

# ============================================================
# Structural properties
# ============================================================

test_that("All TFNs satisfy l <= c <= r", {

  for(opt in c("A","B","C","D")){

    dic <- default_symmetric_dictionary(opt)

    ok <- vapply(

      dic,

      function(x){

        x["l"] <= x["c"] &&
          x["c"] <= x["r"]

      },

      logical(1)

    )

    expect_true(all(ok))

  }

})

test_that("Modal values equal dictionary names", {

  for(opt in c("A","B","C","D")){

    dic <- default_symmetric_dictionary(opt)

    keys <- names(dic)

    modes <- unname(

      vapply(

        dic,

        function(x)

          as.character(x[["c"]]),

        character(1)

      )

    )

    expect_equal(keys, modes)

  }

})

test_that("Boundary values are correct", {

  expect_equal(

    default_symmetric_dictionary("A")[["1"]][["l"]],

    1

  )

  expect_equal(

    default_symmetric_dictionary("D")[["0"]][["l"]],

    0

  )

  expect_equal(

    default_symmetric_dictionary("C")[["10"]][["r"]],

    10

  )

})

# ============================================================
# Invalid options
# ============================================================

test_that("Invalid option generates error", {

  expect_error(

    default_symmetric_dictionary("Z")

  )

})

test_that("Numeric option generates error", {

  expect_error(

    default_symmetric_dictionary(1)

  )

})

test_that("Logical option generates error", {

  expect_error(

    default_symmetric_dictionary(TRUE)

  )

})

test_that("NA option generates error", {

  expect_error(

    default_symmetric_dictionary(NA_character_)

  )

})

test_that("Vector option generates error", {

  expect_error(

    default_symmetric_dictionary(

      c("A","B")

    )

  )

})

test_that("Empty string generates error", {

  expect_error(

    default_symmetric_dictionary("")

  )

})
