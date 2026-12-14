library(testthat)

# -------------------------------------------------------
# Example data
# -------------------------------------------------------

set.seed(123)

data_example <- data.frame(

  V1 = c(1, 2, 3, 4, 5, 2),

  V2 = c(2, 3, 4, 5, 1, 3),

  V3 = c(3, 4, 5, 1, 2, 4)

)

result <- fcmTFN(

  data = data_example,

  type = "symmetric",

  option = "B",

  k_values = 2:3,

  m = 2,

  epsilon = 1e-6,

  max_iter = 100,

  n_init = 3,

  seed = 123,

  verbose = FALSE

)

# -------------------------------------------------------
# Object class
# -------------------------------------------------------

test_that("Returns an object of class fcmTFN", {

  expect_s3_class(result, "fcmTFN")

})

test_that("Returns an object of class fcm", {

  expect_s3_class(result, "fcm")

})

# -------------------------------------------------------
# Object structure
# -------------------------------------------------------

test_that("Result contains expected components", {

  expected <- c(
    "call",
    "best_k",
    "best_index",
    "k_values",
    "xb_values",
    "U",
    "prototypes",
    "wc",
    "ws",
    "objective",
    "iterations",
    "initialization",
    "converged",
    "raw_data",
    "fuzzy_data",
    "dictionary",
    "type",
    "option"
  )

  for (component in expected) {

    expect_true(

      component %in% names(result)

    )

  }

})

# -------------------------------------------------------
# Membership matrix
# -------------------------------------------------------

test_that("Membership matrix is valid", {

  expect_true(

    is.matrix(result$U)

  )

})

test_that("Membership rows sum to one", {

  expect_equal(

    rowSums(result$U),

    rep(1, nrow(result$U)),

    tolerance = 1e-12

  )

})

# -------------------------------------------------------
# Weights
# -------------------------------------------------------

test_that("Weights sum to one", {

  expect_equal(

    as.numeric(result$wc) +

      as.numeric(result$ws),

    1,

    tolerance = 1e-12

  )

})

# -------------------------------------------------------
# Prototypes
# -------------------------------------------------------

test_that("Prototype list length equals best_k", {

  expect_length(

    result$prototypes,

    result$best_k

  )

})

# -------------------------------------------------------
# Objective function
# -------------------------------------------------------

test_that("Objective is finite", {

  expect_true(

    is.finite(result$objective)

  )

})

test_that("Objective is non-negative", {

  expect_gte(

    result$objective,

    0

  )

})

# -------------------------------------------------------
# Iterations and convergence
# -------------------------------------------------------

test_that("Iterations are valid", {

  expect_true(

    result$iterations >= 1

  )

})

test_that("Converged is a single logical value", {

  expect_type(result$converged, "logical")

  expect_length(result$converged, 1)

})

# -------------------------------------------------------
# Dictionary
# -------------------------------------------------------

test_that("Dictionary exists", {

  expect_false(

    is.null(result$dictionary)

  )

})

# -------------------------------------------------------
# Fuzzy data
# -------------------------------------------------------

test_that("Fuzzy data exists", {

  expect_true(

    is.list(result$fuzzy_data)

  )

})

# -------------------------------------------------------
# Raw data
# -------------------------------------------------------

test_that("Raw data exists", {

  expect_true(

    is.data.frame(result$raw_data)

  )

})

# -------------------------------------------------------
# Best k
# -------------------------------------------------------

test_that("best_k belongs to k_values", {

  expect_true(

    result$best_k %in%

      result$k_values

  )

})

# -------------------------------------------------------
# Reproducibility
# -------------------------------------------------------

test_that("Same seed gives same solution", {

  # Same seed AND same remaining parameters as 'result'
  # (n_init and max_iter change the random starts and the
  # stopping point, so they must be identical).
  result2 <- fcmTFN(

    data = data_example,

    type = "symmetric",

    option = "B",

    k_values = 2:3,

    m = 2,

    epsilon = 1e-6,

    max_iter = 100,

    n_init = 3,

    seed = 123,

    verbose = FALSE

  )

  expect_equal(

    result$best_k,

    result2$best_k

  )

  expect_equal(

    result$U,

    result2$U

  )

  expect_equal(

    result$xb_values,

    result2$xb_values

  )

  expect_equal(

    result$objective,

    result2$objective

  )

})

test_that("Different seeds can be run and give valid solutions", {

  result3 <- fcmTFN(

    data = data_example,

    type = "symmetric",

    option = "B",

    k_values = 2:3,

    n_init = 3,

    seed = 456,

    verbose = FALSE

  )

  expect_equal(

    rowSums(result3$U),

    rep(1, nrow(result3$U)),

    tolerance = 1e-12

  )

})

# -------------------------------------------------------
# Invalid arguments
# -------------------------------------------------------

test_that("Invalid m produces error", {

  expect_error(

    fcmTFN(

      data_example,

      m = 1

    )

  )

})

test_that("Invalid epsilon produces error", {

  expect_error(

    fcmTFN(

      data_example,

      epsilon = 0

    )

  )

})

test_that("Invalid max_iter produces error", {

  expect_error(

    fcmTFN(

      data_example,

      max_iter = 0

    )

  )

})

test_that("Invalid n_init produces error", {

  expect_error(

    fcmTFN(

      data_example,

      n_init = 0

    )

  )

})

test_that("Invalid k_values produces error", {

  expect_error(

    fcmTFN(

      data_example,

      k_values = 1

    )

  )

})

test_that("Missing data produces error", {

  expect_error(

    fcmTFN()

  )

})

test_that(
  "Error if k_values contains non-finite values",
  {

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = c(2, Inf),
        verbose = FALSE
      ),

      "'k_values' must be a non-empty numeric vector of finite values."

    )

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = c(2, -Inf),
        verbose = FALSE
      ),

      "'k_values' must be a non-empty numeric vector of finite values."

    )

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = c(2, NaN),
        verbose = FALSE
      ),

      "'k_values' must be a non-empty numeric vector of finite values."

    )

  }
)

test_that(
  "Error if k_values contains non-integer values",
  {

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = c(2, 2.5),
        verbose = FALSE
      ),

      "'k_values' must contain integer values."

    )

  }
)

test_that(
  "Error if seed is not a finite integer",
  {

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = 2:3,
        seed = 1.5,
        verbose = FALSE
      ),

      "'seed' must be NULL or a finite integer value."

    )

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = 2:3,
        seed = Inf,
        verbose = FALSE
      ),

      "'seed' must be NULL or a finite integer value."

    )

  }
)

test_that(
  "Error if verbose is not logical or is missing",
  {

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = 2:3,
        verbose = 1
      ),

      "'verbose' must be TRUE or FALSE."

    )

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = 2:3,
        verbose = NA
      ),

      "'verbose' must be TRUE or FALSE."

    )

  }
)

test_that(
  "Error if select_optimal_k returns an invalid object",
  {

    testthat::local_mocked_bindings(

      select_optimal_k = function(...) {
        list(
          best_k = 2
        )
      },

      .package = "fcmfd"

    )

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = 2:3,
        verbose = FALSE
      ),

      "Internal error: 'select_optimal_k\\(\\)' returned an invalid object."

    )

  }
)

test_that(
  "Error if select_optimal_k returns no clustering solutions",
  {

    testthat::local_mocked_bindings(

      select_optimal_k = function(...) {

        list(

          best_k = 2,

          best_index = 1,

          k_values = 2:3,

          xb_values = c(0.10, 0.05),

          results = list()

        )

      },

      .package = "fcmfd"

    )

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = 2:3,
        verbose = FALSE
      ),

      "Internal error: no clustering solutions were returned."

    )

  }
)

test_that(
  "Error if select_optimal_k returns an invalid optimal solution index",
  {

    testthat::local_mocked_bindings(

      select_optimal_k = function(...) {

        list(

          best_k = 2,

          best_index = 3,

          k_values = 2:3,

          xb_values = c(0.10, 0.05),

          results = list(
            list(),
            list()
          )

        )

      },

      .package = "fcmfd"

    )

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = 2:3,
        verbose = FALSE
      ),

      "Internal error: invalid optimal solution index."

    )

  }
)

test_that(
  "Error if optimal clustering solution is invalid",
  {

    testthat::local_mocked_bindings(

      select_optimal_k = function(...) {

        list(

          best_k = 2,

          best_index = 1,

          k_values = 2:3,

          xb_values = c(0.10, 0.05),

          results = list(
            list()
          )

        )

      },

      .package = "fcmfd"

    )

    expect_error(

      fcmTFN(
        data = sim_likert7,
        k_values = 2:3,
        verbose = FALSE
      ),

      "Internal error: invalid optimal clustering solution."

    )

  }
)
