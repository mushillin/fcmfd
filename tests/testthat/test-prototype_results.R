library(testthat)

# ==============================================================================
# Block 1
# Auxiliary objects
# ==============================================================================

make_prototype_object <- function(p = 3, k = 2) {
  prototypes <- lapply(seq_len(k), function(g) {
    matrix(
      c(
        1.111, 2.222, 3.333,
        2.444, 3.555, 4.666,
        3.777, 4.888, 5.999
      )[seq_len(p * 3)],
      nrow = p,
      ncol = 3,
      byrow = TRUE
    )
  })
  structure(
    list(prototypes = prototypes),
    class = "fcmTFN"
  )
}

make_simple_prototype_object <- function() {
  structure(
    list(
      prototypes = list(
        matrix(c(1, 2, 3, 4, 5, 6), nrow = 2, ncol = 3, byrow = TRUE),
        matrix(c(2, 3, 4, 5, 6, 7), nrow = 2, ncol = 3, byrow = TRUE)
      )
    ),
    class = "fcmTFN"
  )
}

# ==============================================================================
# Block 2
# Normal operation
# ==============================================================================

test_that("Returns flat prototype results by default", {
  object <- make_simple_prototype_object()
  result <- prototype_results(object = object)
  expect_s3_class(result, "data.frame")
  expect_equal(dim(result), c(6, 2))
  expect_equal(colnames(result), c("Cluster_1", "Cluster_2"))
  expect_equal(rownames(result), c("Var1_l", "Var1_c", "Var1_r", "Var2_l", "Var2_c", "Var2_r"))
})

# ------------------------------------------------------------------------------

test_that("Flat representation contains correct prototype values", {
  object <- make_simple_prototype_object()
  result <- prototype_results(object = object, format = "flat")
  expect_equal(as.numeric(result$Cluster_1), c(1, 4, 2, 5, 3, 6))
  expect_equal(as.numeric(result$Cluster_2), c(2, 5, 3, 6, 4, 7))
})

# ------------------------------------------------------------------------------

test_that("Returns table representation correctly", {
  object <- make_simple_prototype_object()
  result <- prototype_results(object = object, format = "table")
  expect_type(result, "list")
  expect_length(result, 2)
  expect_named(result, c("Cluster_1", "Cluster_2"))
  expect_s3_class(result$Cluster_1, "data.frame")
  expect_equal(dim(result$Cluster_1), c(2, 3))
  expect_equal(colnames(result$Cluster_1), c("l", "c", "r"))
})

# ------------------------------------------------------------------------------

test_that("Prototype values are rounded to three decimals", {
  object <- make_prototype_object(p = 3, k = 2)
  result <- prototype_results(object = object, format = "flat")
  expect_equal(
    as.numeric(result$Cluster_1),
    c(1.111, 2.444, 3.777, 2.222, 3.555, 4.888, 3.333, 4.666, 5.999)
  )
})

# ==============================================================================
# Block 3
# Variable names and input validation
# ==============================================================================

test_that("Uses custom variable names", {
  object <- make_simple_prototype_object()
  result <- prototype_results(
    object = object,
    use_var_names = TRUE,
    var_names = c("Security", "Transport"),
    format = "flat"
  )
  expect_equal(rownames(result), c("Security_l", "Security_c", "Security_r", "Transport_l", "Transport_c", "Transport_r"))
})

# ------------------------------------------------------------------------------

test_that("Uses custom variable names in table format", {
  object <- make_simple_prototype_object()
  result <- prototype_results(
    object = object,
    use_var_names = TRUE,
    var_names = c("Security", "Transport"),
    format = "table"
  )
  expect_equal(rownames(result$Cluster_1), c("Security", "Transport"))
})

# ------------------------------------------------------------------------------

test_that("Errors if object is not fcmTFN", {
  expect_error(
    prototype_results(object = list(prototypes = list(matrix(1:6, nrow = 2, ncol = 3)))),
    "must be an object of class 'fcmTFN'"
  )
})

# ------------------------------------------------------------------------------

test_that("Errors if prototypes are missing", {
  object <- structure(list(), class = "fcmTFN")
  expect_error(prototype_results(object), "Cluster prototypes were not found")
})

# ------------------------------------------------------------------------------

test_that("Errors if prototypes are not a list", {
  object <- structure(list(prototypes = matrix(1:6, nrow = 2, ncol = 3)), class = "fcmTFN")
  expect_error(prototype_results(object), "must be a non-empty list")
})

# ------------------------------------------------------------------------------

test_that("Errors if prototype list is empty", {
  object <- structure(list(prototypes = list()), class = "fcmTFN")
  expect_error(prototype_results(object), "must be a non-empty list")
})

# ------------------------------------------------------------------------------

test_that("Errors if use_var_names is not logical", {
  object <- make_simple_prototype_object()
  expect_error(prototype_results(object = object, use_var_names = "TRUE"), "must be TRUE or FALSE")
})

# ------------------------------------------------------------------------------

test_that("Errors if var_names is missing when requested", {
  object <- make_simple_prototype_object()
  expect_error(prototype_results(object = object, use_var_names = TRUE), "var_names.*must be supplied")
})

# ------------------------------------------------------------------------------

test_that("Errors if var_names has incorrect length", {
  object <- make_simple_prototype_object()
  expect_error(prototype_results(object = object, use_var_names = TRUE, var_names = "Security"), "one name per variable")
})

# ------------------------------------------------------------------------------

test_that("Errors if var_names is not character", {
  object <- make_simple_prototype_object()
  expect_error(
    prototype_results(object = object, use_var_names = TRUE, var_names = c(1, 2)),
    "character vector"
  )
})

# ------------------------------------------------------------------------------

test_that("Errors if var_names contains empty names", {
  object <- make_simple_prototype_object()
  expect_error(
    prototype_results(object = object, use_var_names = TRUE, var_names = c("Security", "")),
    "non-empty"
  )
})

# ==============================================================================
# Block 4
# Dimensions and structural validation
# ==============================================================================

test_that("Errors if prototype is not a matrix", {
  object <- structure(list(prototypes = list(list(1, 2, 3))), class = "fcmTFN")
  expect_error(prototype_results(object), "Each prototype must be a matrix")
})

# ------------------------------------------------------------------------------

test_that("Errors if prototype does not have three columns", {
  object <- structure(list(prototypes = list(matrix(1:4, nrow = 2, ncol = 2))), class = "fcmTFN")
  expect_error(prototype_results(object), "exactly three columns")
})

# ------------------------------------------------------------------------------

test_that("Errors if prototype dimensions differ", {
  object <- structure(list(prototypes = list(matrix(1:6, nrow = 2, ncol = 3), matrix(1:9, nrow = 3, ncol = 3))), class = "fcmTFN")
  expect_error(prototype_results(object), "identical dimensions")
})

# ------------------------------------------------------------------------------

test_that("Errors if first prototype contains non-finite values", {
  proto_invalido <- matrix(c(1, 2, 3, 4, NaN, 6), nrow = 2, ncol = 3, byrow = TRUE)
  object <- structure(list(prototypes = list(proto_invalido)), class = "fcmTFN")
  expect_error(prototype_results(object), "Prototype matrices contain non-finite values")
})

# ------------------------------------------------------------------------------

test_that("Errors if subsequent prototypes contain non-finite values", {
  proto_valido <- matrix(c(1, 2, 3, 4, 5, 6), nrow = 2, ncol = 3, byrow = TRUE)
  proto_invalido <- matrix(c(1, 2, 3, 4, NaN, 6), nrow = 2, ncol = 3, byrow = TRUE)
  object <- structure(list(prototypes = list(proto_valido, proto_invalido)), class = "fcmTFN")
  expect_error(prototype_results(object), "Prototype matrices contain non-finite values")
})

# ------------------------------------------------------------------------------

test_that("Errors if first prototype is not a matrix", {
  object <- make_simple_prototype_object()
  object$prototypes[[1]] <- "no_soy_una_matriz"
  expect_error(prototype_results(object), "Each prototype must be a matrix")
})

# ------------------------------------------------------------------------------

test_that("Errors if subsequent prototypes element is not a matrix", {
  object <- make_simple_prototype_object()
  object$prototypes[[2]] <- "no_soy_una_matriz"
  expect_error(prototype_results(object), "Each prototype must be a matrix")
})

# ------------------------------------------------------------------------------

test_that("Errors if prototype matrix is empty", {
  object <- structure(
    list(prototypes = list(matrix(numeric(0), nrow = 0, ncol = 3))),
    class = "fcmTFN"
  )
  expect_error(
    prototype_results(object),
    "Prototype matrices cannot be empty"
  )
})

# ==============================================================================
# Block 5
# Edge cases
# ==============================================================================

test_that("Handles a single cluster", {
  object <- structure(list(prototypes = list(matrix(c(1, 2, 3, 4, 5, 6), nrow = 2, ncol = 3, byrow = TRUE))), class = "fcmTFN")
  result <- prototype_results(object = object, format = "flat")
  expect_equal(dim(result), c(6, 1))
  expect_equal(colnames(result), "Cluster_1")
})

# ------------------------------------------------------------------------------

test_that("Handles a single cluster in table format", {
  object <- structure(list(prototypes = list(matrix(c(1, 2, 3, 4, 5, 6), nrow = 2, ncol = 3, byrow = TRUE))), class = "fcmTFN")
  result <- prototype_results(object = object, format = "table")
  expect_length(result, 1)
  expect_named(result, "Cluster_1")
})

# ------------------------------------------------------------------------------

test_that("Errors if format is invalid", {
  object <- make_simple_prototype_object()
  expect_error(
    prototype_results(object = object, format = "invalid"),
    "should be one of"
  )
})

# ------------------------------------------------------------------------------

test_that("Repeated calls return identical results", {
  object <- make_simple_prototype_object()
  result_1 <- prototype_results(object = object, format = "flat")
  result_2 <- prototype_results(object = object, format = "flat")
  expect_identical(result_1, result_2)
})
