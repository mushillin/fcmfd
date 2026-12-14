library(testthat)

# SETUP: Matrices TFN válidas para las pruebas
setup_dist_data <- function() {
  # Matriz de 2 variables (filas) y 3 columnas (l, c, r)
  x <- matrix(c(1, 2, 3,
                2, 3, 4), nrow = 2, byrow = TRUE)

  h <- matrix(c(1.5, 2.5, 3.5,
                2.5, 3.5, 4.5), nrow = 2, byrow = TRUE)

  list(x = x, h = h)
}

# TESTS: Casos de éxito y cálculo matemático
test_that("fuzzy_distance calcula la distancia correcta con entradas validas", {
  d <- setup_dist_data()

  # Caso con pesos equitativos
  res <- fuzzy_distance(d$x, d$h, wc = 0.5, ws = 0.5)
  expect_type(res, "double")
  expect_length(res, 1)
  expect_true(res >= 0)

  # Caso extremo: peso total en los centros (wc = 1, ws = 0)
  # Diferencias en centros al cuadrado: (2 - 2.5)^2 + (3 - 3.5)^2 = 0.25 + 0.25 = 0.5
  # Multiplicado por wc^2 (1^2) = 0.5
  res_centros <- fuzzy_distance(d$x, d$h, wc = 1, ws = 0)
  expect_equal(res_centros, 0.5)
})

# TESTS: Validaciones de formato de matrices
test_that("lanza error si las matrices son invalidas o no coinciden", {
  d <- setup_dist_data()

  expect_error(fuzzy_distance("no_soy_matriz", d$h, 0.5, 0.5), "'x' must be a matrix")
  expect_error(fuzzy_distance(d$x, "no_soy_matriz", 0.5, 0.5), "'h' must be a matrix")

  # Dimensiones distintas entre x e h
  h_incorrecto <- matrix(1:9, nrow = 3, ncol = 3)
  expect_error(fuzzy_distance(d$x, h_incorrecto, 0.5, 0.5), "identical dimensions")

  # Matriz TFN que no tiene exactamente 3 columnas
  x_4_cols <- matrix(1:8, nrow = 2, ncol = 4)
  h_4_cols <- matrix(1:8, nrow = 2, ncol = 4)
  expect_error(fuzzy_distance(x_4_cols, h_4_cols, 0.5, 0.5), "exactly 3 columns")
})

# TESTS: Validaciones de pesos (wc, ws)
test_that("lanza error si los pesos son invalidos", {
  d <- setup_dist_data()

  expect_error(fuzzy_distance(d$x, d$h, wc = c(0.5, 0.5), ws = 0.5), "numeric scalar")
  expect_error(fuzzy_distance(d$x, d$h, wc = 0.5, ws = "error"), "numeric scalar")
  expect_error(fuzzy_distance(d$x, d$h, wc = -0.1, ws = 1.1), "must be non-negative")
  expect_error(fuzzy_distance(d$x, d$h, wc = 0.5, ws = 0.4), "must satisfy wc \\+ ws = 1")
})

# TESTS: Salvaguarda de valores no finitos
test_that("lanza error si el resultado no es finito", {
  d <- setup_dist_data()
  d$x[1, 1] <- Inf

  expect_error(fuzzy_distance(d$x, d$h, 0.5, 0.5), "distance is not finite")
})
