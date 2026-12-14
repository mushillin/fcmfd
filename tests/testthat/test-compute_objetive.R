library(testthat)

# -------------------------------------------------------
# Helper objects
# -------------------------------------------------------

fuzzy_data <- list(

  matrix(
    c(
      1, 2, 3,
      2, 3, 4
    ),
    ncol = 3,
    byrow = TRUE
  ),

  matrix(
    c(
      2, 3, 4,
      3, 4, 5
    ),
    ncol = 3,
    byrow = TRUE
  )

)

U <- matrix(

  c(
    0.8, 0.2,
    0.3, 0.7
  ),

  ncol = 2,

  byrow = TRUE

)

prototypes <- compute_prototypes(

  fuzzy_data = fuzzy_data,

  U = U,

  m = 2

)

weights <- compute_weights(

  fuzzy_data = fuzzy_data,

  prototypes = prototypes,

  U = U,

  m = 2

)

# -------------------------------------------------------
# Tests
# -------------------------------------------------------

test_that(
  "compute_objective returns a numeric value",
  {

    J <- compute_objective(

      fuzzy_data = fuzzy_data,

      prototypes = prototypes,

      U = U,

      wc = weights$wc,

      ws = weights$ws

    )

    expect_true(is.numeric(J))

    expect_length(J, 1)

  }

)

test_that(
  "Objective value is finite",
  {

    J <- compute_objective(

      fuzzy_data,

      prototypes,

      U,

      weights$wc,

      weights$ws

    )

    expect_false(is.na(J))

    expect_false(is.infinite(J))

  }

)

test_that(
  "Objective value is non-negative",
  {

    J <- compute_objective(

      fuzzy_data,

      prototypes,

      U,

      weights$wc,

      weights$ws

    )

    expect_gte(J, 0)

  }

)

test_that(
  "Objective function is reproducible",
  {

    J1 <- compute_objective(

      fuzzy_data,

      prototypes,

      U,

      weights$wc,

      weights$ws

    )

    J2 <- compute_objective(

      fuzzy_data,

      prototypes,

      U,

      weights$wc,

      weights$ws

    )

    expect_equal(

      J1,

      J2,

      tolerance = 1e-12

    )

  }

)

test_that(
  "Changing memberships changes the objective value",
  {

    U2 <- matrix(

      c(
        0.6, 0.4,
        0.5, 0.5
      ),

      ncol = 2,

      byrow = TRUE

    )

    J1 <- compute_objective(

      fuzzy_data,

      prototypes,

      U,

      weights$wc,

      weights$ws

    )

    J2 <- compute_objective(

      fuzzy_data,

      prototypes,

      U2,

      weights$wc,

      weights$ws

    )

    expect_false(

      isTRUE(all.equal(J1, J2))

    )

  }

)

test_that(
  "Invalid value of m produces an error",
  {

    expect_error(

      compute_objective(

        fuzzy_data,

        prototypes,

        U,

        weights$wc,

        weights$ws,

        m = 1

      ),

      "greater than 1"

    )

  }

)

test_that(
  "Empty prototype list produces an error",
  {

    expect_error(

      compute_objective(

        fuzzy_data,

        list(),

        U,

        weights$wc,

        weights$ws

      ),

      "at least one prototype"

    )

  }

)

test_that(
  "Invalid membership dimensions produce an error",
  {

    U_bad <- matrix(

      runif(9),

      nrow = 3,

      ncol = 3

    )

    expect_error(

      compute_objective(

        fuzzy_data,

        prototypes,

        U_bad,

        weights$wc,

        weights$ws

      ),

      "incompatible dimensions"

    )

  }

)
