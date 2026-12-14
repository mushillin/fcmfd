library(testthat)

set.seed(123)

data_example <- data.frame(

  V1 = c(1,2,3,4,5,2),

  V2 = c(2,3,4,5,1,3),

  V3 = c(3,4,5,1,2,4)

)

result <- fcmTFN(

  data = data_example,

  k_values = 2:3,

  seed = 123,

  verbose = FALSE

)

#---------------------------------------------------
# Returns object invisibly
#---------------------------------------------------

test_that("print.fcmTFN returns the object invisibly", {

  expect_identical(

    print(result),

    result

  )

})

#---------------------------------------------------
# Produces console output
#---------------------------------------------------

test_that("print.fcmTFN prints model summary", {

  expect_output(

    print(result),

    "Fuzzy C-Means Clustering for TFN"

  )

})

#---------------------------------------------------
# Displays optimal number of clusters
#---------------------------------------------------

test_that("Optimal number of clusters is printed", {

  expect_output(

    print(result),

    "Optimal number of clusters"

  )

})

#---------------------------------------------------
# Displays iterations
#---------------------------------------------------

test_that("Iterations are printed", {

  expect_output(

    print(result),

    "Iterations"

  )

})

#---------------------------------------------------
# Displays weights
#---------------------------------------------------

test_that("Weights are printed", {

  expect_output(

    print(result),

    "Weights"

  )

})

#---------------------------------------------------
# Displays scale configuration
#---------------------------------------------------

test_that("Scale configuration is printed", {

  expect_output(

    print(result),

    "Scale configuration"

  )

})

#---------------------------------------------------
# Invalid object
#---------------------------------------------------

test_that("Invalid object generates an error", {

  expect_error(

    print.fcmTFN(list())

  )

})

#---------------------------------------------------
# Missing required components
#---------------------------------------------------

test_that("Incomplete object generates an error", {

  obj <- structure(

    list(

      best_k = 2

    ),

    class = "fcmTFN"

  )

  expect_error(

    print(obj)

  )

})
