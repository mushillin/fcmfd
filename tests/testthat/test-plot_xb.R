library(testthat)

# ------------------------------------------------------------
# Helper object
# ------------------------------------------------------------

create_test_object <- function() {

  obj <- list(

    k_values = c(2, 3, 4, 5),

    xb_values = c(0.184, 0.092, 0.115, 0.138),

    best_k = 3

  )

  class(obj) <- "fcmTFN"

  obj

}

# ------------------------------------------------------------
# Basic execution
# ------------------------------------------------------------

test_that("Default plot runs correctly", {

  obj <- create_test_object()

  expect_invisible(

    plot_xb(obj)

  )

})

test_that("Plot without optimal marker", {

  obj <- create_test_object()

  expect_invisible(

    plot_xb(

      obj,

      mark_optimal = FALSE

    )

  )

})

test_that("Plot without title", {

  obj <- create_test_object()

  expect_invisible(

    plot_xb(

      obj,

      show_title = FALSE

    )

  )

})

test_that("Plot accepts different plot types", {

  obj <- create_test_object()

  expect_invisible(plot_xb(obj, type = "p"))

  expect_invisible(plot_xb(obj, type = "l"))

  expect_invisible(plot_xb(obj, type = "b"))

})

test_that("Additional graphical arguments are accepted", {

  obj <- create_test_object()

  expect_invisible(

    plot_xb(

      obj,

      lwd = 2,

      cex = 1.2

    )

  )

})

# ------------------------------------------------------------
# Object validation
# ------------------------------------------------------------

test_that("Object must inherit from fcmTFN", {

  expect_error(

    plot_xb(list())

  )

})

# ------------------------------------------------------------
# Missing components
# ------------------------------------------------------------

test_that("Missing k_values generates error", {

  obj <- create_test_object()

  obj$k_values <- NULL

  expect_error(

    plot_xb(obj)

  )

})

test_that("Missing xb_values generates error", {

  obj <- create_test_object()

  obj$xb_values <- NULL

  expect_error(

    plot_xb(obj)

  )

})

test_that("Missing best_k generates error", {

  obj <- create_test_object()

  obj$best_k <- NULL

  expect_error(

    plot_xb(obj)

  )

})

# ------------------------------------------------------------
# Argument validation
# ------------------------------------------------------------

test_that("mark_optimal must be logical", {

  obj <- create_test_object()

  expect_error(

    plot_xb(

      obj,

      mark_optimal = "TRUE"

    )

  )

})

test_that("mark_optimal cannot be NA", {

  obj <- create_test_object()

  expect_error(

    plot_xb(

      obj,

      mark_optimal = NA

    )

  )

})

test_that("mark_optimal must have length one", {

  obj <- create_test_object()

  expect_error(

    plot_xb(

      obj,

      mark_optimal = c(TRUE, FALSE)

    )

  )

})

test_that("show_title must be logical", {

  obj <- create_test_object()

  expect_error(

    plot_xb(

      obj,

      show_title = "TRUE"

    )

  )

})

test_that("show_title cannot be NA", {

  obj <- create_test_object()

  expect_error(

    plot_xb(

      obj,

      show_title = NA

    )

  )

})

test_that("show_title must have length one", {

  obj <- create_test_object()

  expect_error(

    plot_xb(

      obj,

      show_title = c(TRUE, FALSE)

    )

  )

})

test_that("type must be character", {

  obj <- create_test_object()

  expect_error(

    plot_xb(

      obj,

      type = 1

    )

  )

})

test_that("type cannot be NA", {

  obj <- create_test_object()

  expect_error(

    plot_xb(

      obj,

      type = NA_character_

    )

  )

})

test_that("type must have length one", {

  obj <- create_test_object()

  expect_error(

    plot_xb(

      obj,

      type = c("b", "p")

    )

  )

})

# ------------------------------------------------------------
# Stored values
# ------------------------------------------------------------

test_that("Length mismatch generates error", {

  obj <- create_test_object()

  obj$xb_values <- obj$xb_values[-1]

  expect_error(

    plot_xb(obj)

  )

})

test_that("Empty vectors generate error", {

  obj <- create_test_object()

  obj$k_values <- numeric()

  obj$xb_values <- numeric()

  expect_error(

    plot_xb(obj)

  )

})

test_that("NA values generate error", {

  obj <- create_test_object()

  obj$xb_values[2] <- NA

  expect_error(

    plot_xb(obj)

  )

})

test_that("NaN values generate error", {

  obj <- create_test_object()

  obj$xb_values[2] <- NaN

  expect_error(

    plot_xb(obj)

  )

})

test_that("Inf values (degenerate solutions) are accepted", {

  obj <- create_test_object()

  obj$xb_values[2] <- Inf

  obj$best_k <- 2

  expect_invisible(

    plot_xb(obj)

  )

})

test_that("Several Inf values are accepted and marked", {

  obj <- create_test_object()

  obj$xb_values[3:4] <- Inf

  expect_invisible(

    plot_xb(obj)

  )

})

test_that("All Inf values generate error", {

  obj <- create_test_object()

  obj$xb_values[] <- Inf

  expect_error(

    plot_xb(obj),

    "All Xie-Beni values are Inf"

  )

})

test_that("best_k must belong to k_values", {

  obj <- create_test_object()

  obj$best_k <- 10

  expect_error(

    plot_xb(obj)

  )

})

# ------------------------------------------------------------
# Return value
# ------------------------------------------------------------

test_that("Returns invisible NULL", {

  obj <- create_test_object()

  expect_null(

    plot_xb(obj)

  )

})
