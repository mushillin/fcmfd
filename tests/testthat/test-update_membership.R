library(testthat)

# ==============================================================================
# BLOQUE 1
# Funciones auxiliares para construir datos controlados
# ==============================================================================

make_fuzzy_data <- function() {
  list(
    matrix(c(0, 1, 2, 0, 2, 3), nrow = 2, byrow = TRUE),
    matrix(c(0, 2, 3, 0, 3, 4), nrow = 2, byrow = TRUE),
    matrix(c(0, 3, 4, 0, 4, 5), nrow = 2, byrow = TRUE)
  )
}

make_prototypes <- function() {
  list(
    matrix(c(0, 0, 1, 0, 1, 2), nrow = 2, byrow = TRUE),
    matrix(c(0, 3, 4, 0, 4, 5), nrow = 2, byrow = TRUE)
  )
}

make_simple_data <- function() {
  list(matrix(c(0, 1, 2), nrow = 1, byrow = TRUE))
}

make_simple_prototypes <- function() {
  list(
    matrix(c(0, 0, 2), nrow = 1, byrow = TRUE),
    matrix(c(0, 3, 2), nrow = 1, byrow = TRUE)
  )
}

# ==============================================================================
# BLOQUE 2
# Funcionamiento normal
# ==============================================================================

test_that("update_membership returns a numeric matrix", {
  U <- update_membership(
    fuzzy_data = make_fuzzy_data(),
    prototypes = make_prototypes(),
    wc = 0.6,
    ws = 0.4
  )
  expect_true(is.matrix(U))
  expect_true(is.numeric(U))
})

# ------------------------------------------------------------------------------

test_that("Membership matrix has correct dimensions", {
  fuzzy_data <- make_fuzzy_data()
  prototypes <- make_prototypes()
  U <- update_membership(
    fuzzy_data = fuzzy_data,
    prototypes = prototypes,
    wc = 0.6,
    ws = 0.4
  )
  expect_equal(dim(U), c(length(fuzzy_data), length(prototypes)))
})

# ------------------------------------------------------------------------------

test_that("Membership values are between zero and one", {
  U <- update_membership(
    fuzzy_data = make_fuzzy_data(),
    prototypes = make_prototypes(),
    wc = 0.6,
    ws = 0.4
  )
  expect_true(all(U >= 0))
  expect_true(all(U <= 1))
})

# ------------------------------------------------------------------------------

test_that("Rows of membership matrix sum to one", {
  U <- update_membership(
    fuzzy_data = make_fuzzy_data(),
    prototypes = make_prototypes(),
    wc = 0.6,
    ws = 0.4
  )
  expect_equal(rowSums(U), rep(1, nrow(U)), tolerance = 1e-10)
})

# ------------------------------------------------------------------------------

test_that("Membership matrix contains finite values", {
  U <- update_membership(
    fuzzy_data = make_fuzzy_data(),
    prototypes = make_prototypes(),
    wc = 0.6,
    ws = 0.4
  )
  expect_true(all(is.finite(U)))
})

# ------------------------------------------------------------------------------

test_that("Exact coincidence assigns membership one to the coincident prototype", {
  fuzzy_data <- list(matrix(c(0, 1, 2), nrow = 1, byrow = TRUE))
  prototypes <- list(
    matrix(c(0, 1, 2), nrow = 1, byrow = TRUE),
    matrix(c(0, 4, 5), nrow = 1, byrow = TRUE)
  )
  U <- update_membership(
    fuzzy_data = fuzzy_data,
    prototypes = prototypes,
    wc = 0.6,
    ws = 0.4
  )
  expect_equal(U, matrix(c(1, 0), nrow = 1))
})

# ------------------------------------------------------------------------------

test_that("Membership values agree with the mathematical FCM formula", {
  fuzzy_data <- make_simple_data()
  prototypes <- make_simple_prototypes()
  wc <- 1; ws <- 0; m <- 2
  U <- update_membership(
    fuzzy_data = fuzzy_data,
    prototypes = prototypes,
    wc = wc,
    ws = ws,
    m = m
  )
  d1 <- 1; d2 <- 4
  exponent <- 1 / (m - 1)
  expected_u1 <- 1 / sum((d1 / c(d1, d2))^exponent)
  expected_u2 <- 1 / sum((d2 / c(d1, d2))^exponent)
  expected <- matrix(c(expected_u1, expected_u2), nrow = 1)
  expect_equal(U, expected, tolerance = 1e-10)
})

# ------------------------------------------------------------------------------

test_that("Different fuzzifier values produce the expected memberships", {
  fuzzy_data <- make_simple_data()
  prototypes <- make_simple_prototypes()

  U_m2 <- update_membership(fuzzy_data = fuzzy_data, prototypes = prototypes, wc = 1, ws = 0, m = 2)
  expect_equal(as.numeric(U_m2), c(0.8, 0.2), tolerance = 1e-10)

  U_m3 <- update_membership(fuzzy_data = fuzzy_data, prototypes = prototypes, wc = 1, ws = 0, m = 3)
  expected_u1 <- 1 / (1 + (1 / 4)^(1 / 2))
  expected_u2 <- 1 / (1 + (4 / 1)^(1 / 2))
  expect_equal(as.numeric(U_m3), c(expected_u1, expected_u2), tolerance = 1e-10)
})

# ------------------------------------------------------------------------------

test_that("Repeated calls are deterministic", {
  fuzzy_data <- make_fuzzy_data()
  prototypes <- make_prototypes()
  U1 <- update_membership(fuzzy_data = fuzzy_data, prototypes = prototypes, wc = 0.6, ws = 0.4, m = 2)
  U2 <- update_membership(fuzzy_data = fuzzy_data, prototypes = prototypes, wc = 0.6, ws = 0.4, m = 2)
  expect_equal(U1, U2)
})

# ==============================================================================
# BLOQUE 3
# Validaciones de argumentos
# ==============================================================================

test_that("Error if fuzzy_data is not a list", {
  expect_error(
    update_membership(
      fuzzy_data = matrix(1:9, 3, 3),
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4
    ),
    "must be a non-empty list"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if fuzzy_data is empty", {
  expect_error(
    update_membership(
      fuzzy_data = list(),
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4
    ),
    "'fuzzy_data' must be a non-empty list"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if fuzzy_data contains non-matrix elements", {
  # CORRECCIÓN: Dejamos el primer elemento válido para obligar a entrar al bucle (Pinta línea 101)
  fuzzy_data <- list(
    matrix(c(0, 1, 2), nrow = 1, byrow = TRUE),
    "no_soy_una_matriz"
  )
  expect_error(
    update_membership(
      fuzzy_data = fuzzy_data,
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4
    ),
    "Each element of 'fuzzy_data' must be a matrix"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if prototypes is not a list", {
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = matrix(1:6, nrow = 2),
      wc = 0.6,
      ws = 0.4
    ),
    "must be a non-empty list"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if prototypes is empty", {
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = list(),
      wc = 0.6,
      ws = 0.4
    ),
    "'prototypes' must be a non-empty list"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if prototypes contain non-matrix elements", {
  # CORRECCIÓN: Dejamos el primer elemento válido para obligar a entrar al bucle (Pinta línea 113)
  prototypes <- list(
    make_prototypes()[[1]],
    "no_soy_una_matriz"
  )
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = prototypes,
      wc = 0.6,
      ws = 0.4
    ),
    "Each element of 'prototypes' must be a matrix"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if m is not greater than one", {
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4,
      m = 1
    ),
    "m.*greater than 1"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if m is non-finite", {
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4,
      m = Inf
    ),
    "m.*finite"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if wc is invalid", {
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = -0.1,
      ws = 1.1
    ),
    "wc.*\\[0,1\\]"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if ws is invalid", {
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = 1.1,
      ws = -0.1
    ),
    "wc.*\\[0,1\\]"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if wc and ws do not sum to one", {
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.3
    ),
    "wc.*ws.*sum to one"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if wc is non-finite", {
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = Inf,
      ws = 0
    ),
    "wc.*finite"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if ws is non-finite", {
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = 0,
      ws = Inf
    ),
    "ws.*finite"
  )
})

# ==============================================================================
# BLOQUE 4
# Dimensiones y estructura matricial
# ==============================================================================

test_that("Error if prototypes do not have three columns", {
  prototypes <- list(
    matrix(1:4, nrow = 2, ncol = 2)
  )
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = prototypes,
      wc = 0.6,
      ws = 0.4
    ),
    "exactly 3 columns"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if a fuzzy observation has incompatible dimensions", {
  fuzzy_data <- make_fuzzy_data()
  fuzzy_data[[1]] <- matrix(1:9, nrow = 3, ncol = 3)
  expect_error(
    update_membership(
      fuzzy_data = fuzzy_data,
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4
    ),
    "same dimensions as the prototypes"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if prototypes have different dimensions", {
  prototypes <- make_prototypes()
  prototypes[[2]] <- matrix(1:3, nrow = 1, ncol = 3)
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = prototypes,
      wc = 0.6,
      ws = 0.4
    ),
    "identical dimensions"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if fuzzy observations contain non-finite values", {
  fuzzy_data <- make_fuzzy_data()
  fuzzy_data[[1]][1, 1] <- NA_real_
  expect_error(
    update_membership(
      fuzzy_data = fuzzy_data,
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4
    ),
    "non-finite values"
  )
})

# ------------------------------------------------------------------------------

test_that("Error if prototypes contain non-finite values", {
  prototypes <- make_prototypes()
  prototypes[[1]][1, 1] <- Inf
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = prototypes,
      wc = 0.6,
      ws = 0.4
    ),
    "non-finite values"
  )
})

# ------------------------------------------------------------------------------

test_that("Single observation and two prototypes produce a 1 x 2 matrix", {
  U <- update_membership(
    fuzzy_data = make_simple_data(),
    prototypes = make_simple_prototypes(),
    wc = 1,
    ws = 0
  )
  expect_equal(dim(U), c(1, 2))
})

# ------------------------------------------------------------------------------

test_that("Error if prototype matrix is empty", {
  prototypes <- list(
    matrix(numeric(0), nrow = 0, ncol = 3),
    matrix(c(0, 3, 4, 0, 4, 5), nrow = 2, byrow = TRUE)
  )
  expect_error(
    update_membership(
      fuzzy_data = make_fuzzy_data(),
      prototypes = prototypes,
      wc = 0.6,
      ws = 0.4
    ),
    "Prototype matrices cannot be empty."
  )
})

# ==============================================================================
# BLOQUE 5
# Casos extremos y salvaguardas numéricas
# ==============================================================================

test_that("Coincident observations are assigned completely to one prototype", {
  fuzzy_data <- list(matrix(c(1, 2, 3, 2, 3, 4), nrow = 2, byrow = TRUE))
  prototypes <- list(
    matrix(c(1, 2, 3, 2, 3, 4), nrow = 2, byrow = TRUE),
    matrix(c(5, 6, 7, 6, 7, 8), nrow = 2, byrow = TRUE)
  )
  U <- update_membership(
    fuzzy_data = fuzzy_data,
    prototypes = prototypes,
    wc = 0.6,
    ws = 0.4
  )
  expect_equal(U[1, 1], 1)
  expect_equal(U[1, 2], 0)
})

# ------------------------------------------------------------------------------

test_that("Equal distances produce equal memberships", {
  fuzzy_data <- list(matrix(c(0, 1, 2), nrow = 1, byrow = TRUE))
  prototypes <- list(
    matrix(c(0, 0, 2), nrow = 1, byrow = TRUE),
    matrix(c(0, 2, 2), nrow = 1, byrow = TRUE)
  )
  U <- update_membership(
    fuzzy_data = fuzzy_data,
    prototypes = prototypes,
    wc = 1,
    ws = 0
  )
  expect_equal(as.numeric(U), c(0.5, 0.5), tolerance = 1e-10)
})

# ------------------------------------------------------------------------------

test_that("Zero spread weight is valid", {
  U <- update_membership(
    fuzzy_data = make_fuzzy_data(),
    prototypes = make_prototypes(),
    wc = 1,
    ws = 0
  )
  expect_true(all(is.finite(U)))
  expect_equal(rowSums(U), rep(1, nrow(U)), tolerance = 1e-10)
})

# ------------------------------------------------------------------------------

test_that("Zero modal weight is valid", {
  U <- update_membership(
    fuzzy_data = make_fuzzy_data(),
    prototypes = make_prototypes(),
    wc = 0,
    ws = 1
  )
  expect_true(all(is.finite(U)))
  expect_equal(rowSums(U), rep(1, nrow(U)), tolerance = 1e-10)
})

# ------------------------------------------------------------------------------

test_that("Membership update remains stable for m close to one", {
  U <- update_membership(
    fuzzy_data = make_fuzzy_data(),
    prototypes = make_prototypes(),
    wc = 0.6,
    ws = 0.4,
    m = 1.01
  )
  expect_true(all(is.finite(U)))
  expect_true(all(U >= 0 & U <= 1))
  expect_equal(rowSums(U), rep(1, nrow(U)), tolerance = 1e-10)
})

# ------------------------------------------------------------------------------

test_that("Membership update is deterministic for identical inputs", {
  fuzzy_data <- make_fuzzy_data()
  prototypes <- make_prototypes()
  result1 <- update_membership(fuzzy_data = fuzzy_data, prototypes = prototypes, wc = 0.55, ws = 0.45, m = 2)
  result2 <- update_membership(fuzzy_data = fuzzy_data, prototypes = prototypes, wc = 0.55, ws = 0.45, m = 2)
  expect_identical(result1, result2)
})

# ------------------------------------------------------------------------------

test_that("ws must belong to the interval [0,1]", {
  expect_error(
    update_membership(fuzzy_data = make_fuzzy_data(), prototypes = make_prototypes(), wc = 0.5, ws = -0.1),
    "'ws' must belong to the interval \\[0,1\\]\\."
  )
  expect_error(
    update_membership(fuzzy_data = make_fuzzy_data(), prototypes = make_prototypes(), wc = 0.5, ws = 1.1),
    "'ws' must belong to the interval \\[0,1\\]\\."
  )
})

# ------------------------------------------------------------------------------

test_that("Error if a non-finite distance is detected", {
  testthat::local_mocked_bindings(
    fuzzy_distance = function(...) Inf,
    .package = "fcmfd"
  )
  expect_error(
    update_membership(fuzzy_data = make_fuzzy_data(), prototypes = make_prototypes(), wc = 0.6, ws = 0.4),
    "Non-finite distance detected while updating memberships."
  )
})

# ------------------------------------------------------------------------------

test_that("Error if a negative distance is detected", {
  testthat::local_mocked_bindings(
    fuzzy_distance = function(...) -1,
    .package = "fcmfd"
  )
  expect_error(
    update_membership(fuzzy_data = make_fuzzy_data(), prototypes = make_prototypes(), wc = 0.6, ws = 0.4),
    "Distances must be non-negative."
  )
})


# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------

test_that("Error if updated membership matrix contains non-finite row sums", {
  # Creamos una copia de la función original pero inyectándole nuestro rowSums falso al inicio
  update_membership_mock <- update_membership
  body(update_membership_mock) <- bquote({
    rowSums <- function(...) NA_real_
    .(body(update_membership))
  })

  expect_error(
    update_membership_mock(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4
    ),
    "Updated membership matrix contains non-finite row sums"
  )
})

test_that("Error if rows of the updated membership matrix do not sum to one", {
  update_membership_mock <- update_membership
  body(update_membership_mock) <- bquote({
    rowSums <- function(...) 2
    .(body(update_membership))
  })

  expect_error(
    update_membership_mock(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4
    ),
    "Rows of the updated membership matrix do not sum to one"
  )
})

test_that("Error if updated membership matrix contains non-finite values", {
  update_membership_mock <- update_membership
  body(update_membership_mock) <- bquote({
    rowSums <- function(x, ...) {
      env <- parent.frame()
      # Conservamos la estructura de la matriz pero corrompemos la primera celda
      U_corrupta <- x
      U_corrupta[1] <- NA_real_
      assign("U", U_corrupta, envir = env)

      # Ahora nrow(x) conserva el valor numérico correcto y no da NULL
      return(rep(1, nrow(x)))
    }
    .(body(update_membership))
  })

  expect_error(
    update_membership_mock(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4
    ),
    "Updated membership matrix contains non-finite values"
  )
})


test_that("Error if updated membership values are outside the interval", {
  update_membership_mock <- update_membership
  body(update_membership_mock) <- bquote({
    rowSums <- function(x, ...) {
      env <- parent.frame()
      # Conservamos la estructura de la matriz pero metemos un valor fuera de rango
      U_fuera <- x
      U_fuera[1] <- -1
      assign("U", U_fuera, envir = env)

      return(rep(1, nrow(x)))
    }
    .(body(update_membership))
  })

  expect_error(
    update_membership_mock(
      fuzzy_data = make_fuzzy_data(),
      prototypes = make_prototypes(),
      wc = 0.6,
      ws = 0.4
    ),
    "Updated membership values must belong to the interval"
  )
})
