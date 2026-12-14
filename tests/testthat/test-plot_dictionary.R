library(testthat)

# ------------------------------------------------------------
# Helper object
# ------------------------------------------------------------

create_test_object <- function() {

  dictionary <- list(

    "1" = c(l = 1.0, c = 1.0, r = 2.2),
    "2" = c(l = 1.0, c = 2.0, r = 2.7),
    "3" = c(l = 2.5, c = 3.0, r = 3.5),
    "4" = c(l = 3.3, c = 4.0, r = 5.0),
    "5" = c(l = 3.8, c = 5.0, r = 5.0)

  )

  obj <- list(

    dictionary = dictionary

  )

  class(obj) <- "fcmTFN"

  obj

}

# ------------------------------------------------------------
# Basic execution
# ------------------------------------------------------------

test_that("plot_dictionary runs without error", {

  obj <- create_test_object()

  expect_invisible(

    plot_dictionary(obj)

  )

})

test_that("plot_dictionary works without title", {

  obj <- create_test_object()

  expect_invisible(

    plot_dictionary(

      obj,

      show_title = FALSE

    )

  )

})

# ------------------------------------------------------------
# Graphical arguments
# ------------------------------------------------------------

test_that("Additional graphical arguments are accepted", {

  obj <- create_test_object()

  expect_invisible(

    plot_dictionary(

      obj,

      col = "blue",

      lwd = 2

    )

  )

})

# ------------------------------------------------------------
# Object validation
# ------------------------------------------------------------

test_that("Object must be fcmTFN", {

  expect_error(

    plot_dictionary(list())

  )

})

test_that("Dictionary must exist", {

  obj <- create_test_object()

  obj$dictionary <- NULL

  expect_error(

    plot_dictionary(obj)

  )

})

test_that("Dictionary must be a list", {

  obj <- create_test_object()

  obj$dictionary <- matrix(

    1:9,

    ncol = 3

  )

  expect_error(

    plot_dictionary(obj)

  )

})

test_that("Dictionary cannot be empty", {

  obj <- create_test_object()

  obj$dictionary <- list()

  expect_error(

    plot_dictionary(obj)

  )

})

# ------------------------------------------------------------
# show_title validation
# ------------------------------------------------------------

test_that("show_title must be logical", {

  obj <- create_test_object()

  expect_error(

    plot_dictionary(

      obj,

      show_title = "TRUE"

    )

  )

})

test_that("show_title must have length one", {

  obj <- create_test_object()

  expect_error(

    plot_dictionary(

      obj,

      show_title = c(TRUE,FALSE)

    )

  )

})

test_that("show_title cannot be NA", {

  obj <- create_test_object()

  expect_error(

    plot_dictionary(

      obj,

      show_title = NA

    )

  )

})

# ------------------------------------------------------------
# Dictionary validation
# ------------------------------------------------------------

test_that("Dictionary must have three columns", {

  obj <- create_test_object()

  obj$dictionary <- list(

    c(1,2),

    c(2,3)

  )

  expect_error(

    plot_dictionary(obj)

  )

})

test_that("Dictionary cannot contain NA", {

  obj <- create_test_object()

  obj$dictionary[[2]][2] <- NA

  expect_error(

    plot_dictionary(obj)

  )

})

test_that("Dictionary cannot contain Inf", {

  obj <- create_test_object()

  obj$dictionary[[2]][2] <- Inf

  expect_error(

    plot_dictionary(obj)

  )

})

test_that("Dictionary cannot contain NaN", {

  obj <- create_test_object()

  obj$dictionary[[2]][2] <- NaN

  expect_error(

    plot_dictionary(obj)

  )

})

# ------------------------------------------------------------
# Return value
# ------------------------------------------------------------

test_that("Function returns invisible NULL", {

  obj <- create_test_object()

  expect_null(

    plot_dictionary(obj)

  )

})

# ------------------------------------------------------------
# Different dictionary sizes
# ------------------------------------------------------------

test_that("Dictionary with seven categories works", {

  obj <- create_test_object()

  obj$dictionary <- lapply(

    1:7,

    function(i)

      c(

        l = i,

        c = i,

        r = i

      )

  )

  expect_invisible(

    plot_dictionary(obj)

  )

})

test_that("Dictionary with eleven categories works", {

  obj <- create_test_object()

  obj$dictionary <- lapply(

    0:10,

    function(i)

      c(

        l = i,

        c = i,

        r = i

      )

  )

  expect_invisible(

    plot_dictionary(obj)

  )

})
