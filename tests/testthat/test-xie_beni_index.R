library(testthat)

# -------------------------------------------------------------------------
# SETUP: Datos sintéticos válidos
# -------------------------------------------------------------------------
setup_valid_data <- function() {
  obs1 <- matrix(c(1, 2, 3,  2, 3, 4,  4, 5, 6), nrow = 3, byrow = TRUE)
  obs2 <- matrix(c(2, 3, 4,  3, 4, 5,  5, 6, 7), nrow = 3, byrow = TRUE)
  fuzzy_data <- list(obs1, obs2)

  proto1 <- matrix(c(1.2, 2.1, 3.1,  2.1, 3.1, 4.1,  4.1, 5.1, 6.1), nrow = 3, byrow = TRUE)
  proto2 <- matrix(c(1.9, 2.9, 3.9,  2.9, 3.9, 4.9,  4.9, 5.9, 6.9), nrow = 3, byrow = TRUE)
  prototypes <- list(proto1, proto2)

  # Incluye un 0 exacto para forzar la activación de la línea 118 (next)
  U <- matrix(c(1.0, 0.0,
                0.3, 0.7), nrow = 2, byrow = TRUE)
  list(fuzzy_data = fuzzy_data, prototypes = prototypes, U = U)
}

# -------------------------------------------------------------------------
# TESTS: Casos de éxito
# -------------------------------------------------------------------------
test_that("compute_xie_beni_index funciona correctamente con entradas validas", {
  d <- setup_valid_data()
  resultado <- compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, 0.6, 0.4, 2)
  expect_type(resultado, "double")
  expect_length(resultado, 1)
  expect_true(is.finite(resultado))
})

test_that("funciona correctamente en el limite inferior permitido de m", {
  d <- setup_valid_data()
  resultado <- compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, 0.5, 0.5, 1.0001)
  expect_true(is.finite(resultado))
})

# -------------------------------------------------------------------------
# TESTS: Validaciones de Estructura de Listas
# -------------------------------------------------------------------------
test_that("lanza error si fuzzy_data o prototypes no cumplen con el formato", {
  d <- setup_valid_data()
  expect_error(compute_xie_beni_index(list(), d$U, d$prototypes, 0.5, 0.5), "must be a non-empty list")
  expect_error(compute_xie_beni_index(list("error"), d$U, d$prototypes, 0.5, 0.5), "must be a matrix")
  expect_error(compute_xie_beni_index(d$fuzzy_data, d$U, list(d$prototypes[[1]]), 0.5, 0.5), "requires at least two")
  expect_error(compute_xie_beni_index(d$fuzzy_data, d$U, list("err1", "err2"), 0.5, 0.5), "must be a matrix")
})

# -------------------------------------------------------------------------
# TESTS: Validaciones de la Matriz U
# -------------------------------------------------------------------------
test_that("lanza error si la matriz de membresia U es invalida", {
  d <- setup_valid_data()
  expect_error(compute_xie_beni_index(d$fuzzy_data, "error", d$prototypes, 0.5, 0.5), "must be a numeric matrix")

  U_con_na <- d$U; U_con_na[] <- NA
  expect_error(compute_xie_beni_index(d$fuzzy_data, U_con_na, d$prototypes, 0.5, 0.5), "contains non-finite values")

  expect_error(compute_xie_beni_index(d$fuzzy_data, matrix(0.5, 3, 2), d$prototypes, 0.5, 0.5), "number of observations")
  expect_error(compute_xie_beni_index(d$fuzzy_data, matrix(0.5, 2, 3), d$prototypes, 0.5, 0.5), "number of prototypes")
})

# -------------------------------------------------------------------------
# TESTS: Validaciones de Parámetros m, wc, ws
# -------------------------------------------------------------------------
test_that("lanza error si m, wc o ws son incorrectos", {
  d <- setup_valid_data()
  expect_error(compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, 0.5, 0.5, m = 1), "greater than 1")
  expect_error(compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, wc = NA, ws = 0.5), "finite numeric value")
  expect_error(compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, wc = 0.5, ws = Inf), "finite numeric value")
  expect_error(compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, wc = 1.5, ws = 0.5), "belong to the interval")
  expect_error(compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, wc = 0.5, ws = -0.5), "belong to the interval")
  expect_error(compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, wc = 0.5, ws = 0.2), "must sum to one")
})

# -------------------------------------------------------------------------
# TESTS: Validaciones de Dimensiones de Matrices TFN
# -------------------------------------------------------------------------
test_that("lanza error si las dimensiones de las matrices difusas fallan", {
  d <- setup_valid_data()

  d$fuzzy_data[[1]] <- matrix(1:4, nrow = 2, ncol = 2)
  expect_error(compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, 0.5, 0.5), "exactly 3 columns")

  d2 <- setup_valid_data()
  d2$fuzzy_data[[1]] <- matrix(1:12, nrow = 4, ncol = 3)
  expect_error(compute_xie_beni_index(d2$fuzzy_data, d2$U, d2$prototypes, 0.5, 0.5), "identical dimensions")

  d3 <- setup_valid_data()
  d3$prototypes[[1]] <- matrix(1:12, nrow = 4, ncol = 3)
  expect_error(compute_xie_beni_index(d3$fuzzy_data, d3$U, d3$prototypes, 0.5, 0.5), "same dimensions as the observations")
})

# -------------------------------------------------------------------------
# TESTS: Salvaguardas Numéricas e Infecciones No Finitas
# -------------------------------------------------------------------------
test_that("lanza error si ocurren distancias no finitas en los bucles", {

  # --- CASO 1: Forzar error en el Numerador (Línea 122) ---
  compute_xie_beni_index_mock1 <- compute_xie_beni_index
  body(compute_xie_beni_index_mock1) <- bquote({
    # Obligamos a que todas las distancias sean NA
    fuzzy_distance <- function(...) NA_real_
    .(body(compute_xie_beni_index))
  })

  d1 <- setup_valid_data()
  expect_error(
    compute_xie_beni_index_mock1(d1$fuzzy_data, d1$U, d1$prototypes, 0.5, 0.5, m = 2),
    "computing the numerator"
  )

  # --- CASO 2: Forzar error en el Denominador (Línea 137) ---
  compute_xie_beni_index_mock2 <- compute_xie_beni_index
  body(compute_xie_beni_index_mock2) <- bquote({
    # La distancia siempre devuelve NA para cuando sea consultada
    fuzzy_distance <- function(...) NA_real_
    .(body(compute_xie_beni_index))
  })

  d2 <- setup_valid_data()
  d2$U[] <- 0 # <-- Engaña al numerador por completo mediante la línea 118 (next)

  expect_error(
    compute_xie_beni_index_mock2(d2$fuzzy_data, d2$U, d2$prototypes, 0.5, 0.5, m = 2),
    "computing the denominator"
  )
})

# -------------------------------------------------------------------------
# TESTS: Salvaguardas Finales (min_dist y xb final)
# -------------------------------------------------------------------------
test_that("devuelve Inf cuando los prototipos son identicos", {
  d <- setup_valid_data()
  d$prototypes[[2]] <- d$prototypes[[1]]
  resultado <- compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, 0.5, 0.5)
  expect_identical(resultado, Inf)
})

test_that("devuelve Inf cuando los prototipos son casi coincidentes", {
  d <- setup_valid_data()
  # Distancia al cuadrado ~7.5e-9, por debajo del umbral de 1e-6
  d$prototypes[[2]] <- d$prototypes[[1]] + 1e-4
  resultado <- compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, 0.5, 0.5)
  expect_identical(resultado, Inf)
})

test_that("no devuelve Inf cuando los prototipos estan separados", {
  d <- setup_valid_data()
  resultado <- compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, 0.5, 0.5)
  expect_true(is.finite(resultado))
})

test_that("lanza error si el indice final xb no es finito", {
  d <- setup_valid_data()
  for (i in seq_along(d$fuzzy_data)) d$fuzzy_data[[i]][] <- 1e150
  # Prototipos distintos entre si: la distancia minima no es degenerada,
  # pero el numerador se desborda (1e300 * ~1e299)
  d$prototypes[[1]][] <- 0
  d$prototypes[[2]][] <- 1
  d$U[] <- 1e150

  expect_error(
    compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, 0.5, 0.5, m = 2),
    "index is not finite"
  )
})

test_that("devuelve Inf cuando un par es despreciable frente a los demas", {
  d <- setup_valid_data()
  p1 <- d$prototypes[[1]]
  # Par (1, 2) a distancia ~7.5e-5: por encima del umbral absoluto (1e-6)
  # pero minuscula frente a la distancia al tercer prototipo (~18)
  d$prototypes <- list(p1, p1 + 1e-2, p1 + 5)
  d$U <- matrix(c(0.5, 0.3, 0.2,
                  0.2, 0.3, 0.5), nrow = 2, byrow = TRUE)

  resultado <- compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, 0.5, 0.5)
  expect_identical(resultado, Inf)
})

test_that("no devuelve Inf con tres prototipos bien separados", {
  d <- setup_valid_data()
  p1 <- d$prototypes[[1]]
  d$prototypes <- list(p1, p1 + 2, p1 + 5)
  d$U <- matrix(c(0.5, 0.3, 0.2,
                  0.2, 0.3, 0.5), nrow = 2, byrow = TRUE)

  resultado <- compute_xie_beni_index(d$fuzzy_data, d$U, d$prototypes, 0.5, 0.5)
  expect_true(is.finite(resultado))
})

#---

