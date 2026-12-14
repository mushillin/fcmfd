library(testthat)

# ------------------------------------------------------------
# Helper object
# ------------------------------------------------------------

create_test_object <- function() {

  proto1 <- matrix(

    c(

      1, 2, 3,
      2, 3, 4,
      3, 4, 5

    ),

    ncol = 3,

    byrow = TRUE

  )

  proto2 <- matrix(

    c(

      1.5, 2.5, 3.5,
      2.5, 3.5, 4.5,
      3.5, 4.5, 5.5

    ),

    ncol = 3,

    byrow = TRUE

  )

  obj <- list(

    prototypes = list(

      proto1,

      proto2

    )

  )

  class(obj) <- "fcmTFN"

  obj

}

# ------------------------------------------------------------
# Basic execution
# ------------------------------------------------------------

test_that("Single view runs correctly", {

  obj <- create_test_object()

  expect_invisible(

    plot_prototypes(obj)

  )

})

test_that("Global view runs correctly", {

  obj <- create_test_object()

  expect_invisible(

    plot_prototypes(

      obj,

      view = "global"

    )

  )

})

test_that("Single view without title", {

  obj <- create_test_object()

  expect_invisible(

    plot_prototypes(

      obj,

      show_title = FALSE

    )

  )

})

test_that("Global view without title", {

  obj <- create_test_object()

  expect_invisible(

    plot_prototypes(

      obj,

      view = "global",

      show_title = FALSE

    )

  )

})

# ------------------------------------------------------------
# Variable names
# ------------------------------------------------------------

test_that("Custom variable names work", {

  obj <- create_test_object()

  expect_invisible(

    plot_prototypes(

      obj,

      use_var_names = TRUE,

      var_names = c(

        "Security",

        "Transport",

        "Health"

      )

    )

  )

})

# ------------------------------------------------------------
# Additional graphical arguments
# ------------------------------------------------------------

test_that("Additional graphical arguments are accepted", {

  obj <- create_test_object()

  expect_invisible(

    plot_prototypes(

      obj,

      lwd = 2

    )

  )

})

# ------------------------------------------------------------
# Object validation
# ------------------------------------------------------------

test_that("Object must inherit from fcmTFN", {

  expect_error(

    plot_prototypes(list())

  )

})

test_that("Missing prototypes generates error", {

  obj <- create_test_object()

  obj$prototypes <- NULL

  expect_error(

    plot_prototypes(obj)

  )

})

test_that("Prototypes must be a list", {

  obj <- create_test_object()

  obj$prototypes <- matrix(

    1:9,

    ncol = 3

  )

  expect_error(

    plot_prototypes(obj)

  )

})

test_that("Prototype list cannot be empty", {

  obj <- create_test_object()

  obj$prototypes <- list()

  expect_error(

    plot_prototypes(obj)

  )

})

# ------------------------------------------------------------
# show_title
# ------------------------------------------------------------

test_that("show_title must be logical", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      show_title = "TRUE"

    )

  )

})

test_that("show_title cannot be NA", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      show_title = NA

    )

  )

})

test_that("show_title must have length one", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      show_title = c(TRUE, FALSE)

    )

  )

})

# ------------------------------------------------------------
# use_var_names
# ------------------------------------------------------------

test_that("use_var_names must be logical", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      use_var_names = "TRUE"

    )

  )

})

test_that("use_var_names cannot be NA", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      use_var_names = NA

    )

  )

})

# ------------------------------------------------------------
# cluster
# ------------------------------------------------------------

test_that("Cluster index below range", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      cluster = 0

    )

  )

})

test_that("Cluster index above range", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      cluster = 10

    )

  )

})

test_that("Cluster must be numeric", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      cluster = "1"

    )

  )

})

test_that("Cluster cannot be NA", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      cluster = NA

    )

  )

})

# ------------------------------------------------------------
# Variable names
# ------------------------------------------------------------

test_that("Missing var_names generates error", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      use_var_names = TRUE

    )

  )

})

test_that("Incorrect number of variable names", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      use_var_names = TRUE,

      var_names = c(

        "A",

        "B"

      )

    )

  )

})

test_that("var_names must be character", {

  obj <- create_test_object()

  expect_error(

    plot_prototypes(

      obj,

      use_var_names = TRUE,

      var_names = 1:3

    )

  )

})

# ------------------------------------------------------------
# Prototype validation
# ------------------------------------------------------------

test_that("Each prototype must be matrix", {

  obj <- create_test_object()

  obj$prototypes[[1]] <- data.frame(

    obj$prototypes[[1]]

  )

  expect_error(

    plot_prototypes(obj)

  )

})

test_that("Prototype must contain three columns", {

  obj <- create_test_object()

  obj$prototypes[[1]] <-

    matrix(

      1:8,

      ncol = 2

    )

  expect_error(

    plot_prototypes(obj)

  )

})

test_that("Prototype dimensions must agree", {

  obj <- create_test_object()

  obj$prototypes[[2]] <-

    matrix(

      1:12,

      ncol = 3

    )

  expect_error(

    plot_prototypes(obj)

  )

})

test_that("Prototype cannot contain NA", {

  obj <- create_test_object()

  obj$prototypes[[1]][1,1] <- NA

  expect_error(

    plot_prototypes(obj)

  )

})

test_that("Prototype cannot contain Inf", {

  obj <- create_test_object()

  obj$prototypes[[1]][1,1] <- Inf

  expect_error(

    plot_prototypes(obj)

  )

})

test_that("Prototype cannot contain NaN", {

  obj <- create_test_object()

  obj$prototypes[[1]][1,1] <- NaN

  expect_error(

    plot_prototypes(obj)

  )

})

# ------------------------------------------------------------
# Return value
# ------------------------------------------------------------

test_that("Function returns invisible NULL", {

  obj <- create_test_object()

  expect_null(

    plot_prototypes(obj)

  )

})
