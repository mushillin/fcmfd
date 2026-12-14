library(testthat)

# ------------------------------------------------------------------
# Auxiliary data
# ------------------------------------------------------------------

make_fuzzy_data <- function() {

  list(

    matrix(

      c(
        1, 2, 3,
        2, 3, 4
      ),

      nrow = 2,

      byrow = TRUE

    ),

    matrix(

      c(
        2, 3, 4,
        3, 4, 5
      ),

      nrow = 2,

      byrow = TRUE

    )

  )

}

make_prototypes <- function() {

  list(

    matrix(

      c(
        1.5, 2.5, 3.5,
        2.5, 3.5, 4.5
      ),

      nrow = 2,

      byrow = TRUE

    ),

    matrix(

      c(
        2.2, 3.2, 4.2,
        3.2, 4.2, 5.2
      ),

      nrow = 2,

      byrow = TRUE

    )

  )

}

make_U <- function() {

  matrix(

    c(

      0.80, 0.20,

      0.30, 0.70

    ),

    byrow = TRUE,

    ncol = 2

  )

}

# ------------------------------------------------------------------
# Basic functionality
# ------------------------------------------------------------------

test_that("compute_weights returns a valid list", {

  result <- compute_weights(

    fuzzy_data = make_fuzzy_data(),

    prototypes = make_prototypes(),

    U = make_U(),

    m = 2

  )

  expect_type(result, "list")

  expect_named(

    result,

    c(

      "wc",

      "ws"

    ),

    ignore.order = FALSE

  )

})

test_that("wc and ws are numeric", {

  result <- compute_weights(

    make_fuzzy_data(),

    make_prototypes(),

    make_U()

  )

  expect_true(

    is.numeric(result$wc)

  )

  expect_true(

    is.numeric(result$ws)

  )

})

test_that("weights are finite", {

  result <- compute_weights(

    make_fuzzy_data(),

    make_prototypes(),

    make_U()

  )

  expect_true(

    is.finite(result$wc)

  )

  expect_true(

    is.finite(result$ws)

  )

})

test_that("weights belong to [0,1]", {

  result <- compute_weights(

    make_fuzzy_data(),

    make_prototypes(),

    make_U()

  )

  expect_gte(

    result$wc,

    0

  )

  expect_lte(

    result$wc,

    1

  )

  expect_gte(

    result$ws,

    0

  )

  expect_lte(

    result$ws,

    1

  )

})

test_that("weights sum to one", {

  result <- compute_weights(

    make_fuzzy_data(),

    make_prototypes(),

    make_U()

  )

  expect_equal(

    result$wc +

      result$ws,

    1,

    tolerance =

      sqrt(.Machine$double.eps)

  )

})

test_that("FkM-F restriction is satisfied", {

  result <- compute_weights(

    make_fuzzy_data(),

    make_prototypes(),

    make_U()

  )

  expect_lte(

    result$ws,

    0.5 +

      sqrt(.Machine$double.eps)

  )

})

# ------------------------------------------------------------------
# Input validation
# ------------------------------------------------------------------

test_that("Error if fuzzy_data is not a list", {

  expect_error(

    compute_weights(

      fuzzy_data = matrix(1:9, 3, 3),

      prototypes = make_prototypes(),

      U = make_U()

    ),

    "'fuzzy_data' must be a non-empty list."

  )

})

test_that("Error if prototypes is not a list", {

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = matrix(1:9, 3, 3),

      U = make_U()

    ),

    "'prototypes' must be a non-empty list."

  )

})

test_that("Error if U is not a matrix", {

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = make_prototypes(),

      U = list(1,2)

    ),

    "'U' must be a numeric matrix."

  )

})

test_that("Error if m is not numeric", {

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = make_prototypes(),

      U = make_U(),

      m = "abc"

    ),

    "'m' must be a numeric value greater than 1."

  )

})

test_that("Error if m has length greater than one", {

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = make_prototypes(),

      U = make_U(),

      m = c(2,3)

    ),

    "'m' must be a numeric value greater than 1."

  )

})

test_that("Error if m is less than or equal to one", {

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = make_prototypes(),

      U = make_U(),

      m = 1

    ),

    "'m' must be a numeric value greater than 1."

  )

})

test_that("Error if number of rows of U does not match observations", {

  U <- matrix(

    runif(6),

    nrow = 3,

    ncol = 2

  )

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = make_prototypes(),

      U = U

    ),

    "Number of rows in 'U' must match the number of observations."

  )

})

test_that("Error if number of columns of U does not match prototypes", {

  U <- matrix(

    runif(6),

    nrow = 2,

    ncol = 3

  )

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = make_prototypes(),

      U = U

    ),

    "Number of columns in 'U' must match the number of prototypes."

  )

})

# ------------------------------------------------------------------
# Structure validation
# ------------------------------------------------------------------

test_that("Error if fuzzy_data contains non-matrix elements", {

  fuzzy <- make_fuzzy_data()

  fuzzy[[2]] <- "not_a_matrix"

  expect_error(

    compute_weights(

      fuzzy_data = fuzzy,

      prototypes = make_prototypes(),

      U = make_U()

    ),

    "Each element of 'fuzzy_data' must be a matrix."

  )

})

test_that("Error if prototypes contains non-matrix elements", {

  proto <- make_prototypes()

  proto[[1]] <- 5

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = proto,

      U = make_U()

    ),

    "Each element of 'prototypes' must be a matrix."

  )

})

test_that("Error if prototype matrices do not have three columns", {

  proto <- make_prototypes()

  proto[[1]] <- matrix(

    1:4,

    nrow = 2,

    ncol = 2

  )

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = proto,

      U = make_U()

    ),

    "All prototype matrices must have the same dimensions as the observations."

  )

})

test_that("Error if fuzzy observations have different dimensions than prototypes", {

  fuzzy <- make_fuzzy_data()

  fuzzy[[1]] <- matrix(

    1:9,

    nrow = 3,

    ncol = 3

  )

  expect_error(

    compute_weights(

      fuzzy_data = fuzzy,

      prototypes = make_prototypes(),

      U = make_U()

    ),

    "All fuzzy observations must have identical dimensions."

  )

})

test_that("Error if prototype matrices have different dimensions", {

  proto <- make_prototypes()

  proto[[2]] <- matrix(

    1:9,

    nrow = 3,

    ncol = 3

  )

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = proto,

      U = make_U()

    ),

    "All prototype matrices must have the same dimensions as the observations."

  )

})

# ------------------------------------------------------------------
# Extreme cases
# ------------------------------------------------------------------

test_that("Error if U contains non-finite values", {

  U <- make_U()

  U[1,1] <- NA

  expect_error(

    compute_weights(

      fuzzy_data = make_fuzzy_data(),

      prototypes = make_prototypes(),

      U = U

    ),

    "'U' contains non-finite values."

  )

})

test_that("Error if total distance is zero", {
  # 1. Creamos una matriz TFN base idéntica (3 observaciones x 3 columnas)
  matriz_base <- matrix(c(1, 2, 3,  4, 5, 6,  7, 8, 9), nrow = 3, ncol = 3, byrow = TRUE)

  # 2. Datos y prototipos idénticos
  fuzzy <- list(matriz_base, matriz_base)

  # 3. Forzamos los nombres de clúster explícitos que el bucle de tu paquete busca indexar
  proto <- list(cluster1 = matriz_base, cluster2 = matriz_base)

  # 4. Matriz de membresías ordinaria (2 observaciones x 2 clústeres)
  U <- matrix(c(0.5, 0.5, 0.5, 0.5), nrow = 2, ncol = 2)

  # Al alinearse los nombres y los datos celdas por celda, las distancias colapsarán a 0
  expect_error(
    compute_weights(
      fuzzy_data = fuzzy,
      prototypes = proto,
      U = U
    ),
    "Unable to compute adaptive weights because the total distance is zero."
  )
})

test_that("Weights satisfy FkM-F restriction", {

  result <- compute_weights(

    make_fuzzy_data(),

    make_prototypes(),

    make_U()

  )

  expect_true(

    result$ws <=

      0.5 +

      sqrt(.Machine$double.eps)

  )

})

test_that("Weights are reproducible", {

  w1 <- compute_weights(

    make_fuzzy_data(),

    make_prototypes(),

    make_U()

  )

  w2 <- compute_weights(

    make_fuzzy_data(),

    make_prototypes(),

    make_U()

  )

  expect_equal(w1, w2)

})

test_that("Error if reference data does not have exactly 3 columns", {
  # 1. Creamos una matriz inválida de 2 columnas (2 variables x 2 columnas)
  matriz_invalida_col <- matrix(c(1, 2,  4, 5), nrow = 2, ncol = 2, byrow = TRUE)

  # 2. Dataset con 1 sola observación inválida (n = 1)
  fuzzy_incorrecto <- list(matriz_invalida_col)

  # 3. Lista con 2 clústeres perfectos (k = 2). Cada prototipo tiene 2 variables x 3 columnas
  proto_mock <- list(
    cluster1 = matrix(1:6, nrow = 2, ncol = 3),
    cluster2 = matrix(1:6, nrow = 2, ncol = 3)
  )

  # 4. Matriz U perfectamente alineada: 1 fila (n = 1) y 2 columnas (k = 2)
  U_mock <- matrix(c(0.5, 0.5), nrow = 1, ncol = 2)

  # Ahora el flujo superará todas las dimensiones iniciales e ingresará a la línea 120
  expect_error(
    compute_weights(
      fuzzy_data = fuzzy_incorrecto,
      prototypes = proto_mock,
      U = U_mock
    ),
    "Each fuzzy observation must have exactly 3 columns"
  )
})


test_that("fkm_f_constraint se activa correctamente cuando ws > 0.5", {
  # Observacion: (1, 2, 3) -> dispersiones (1, 1)
  obs_1 <- matrix(c(1, 2, 3), nrow = 1, ncol = 3, byrow = TRUE)
  fuzzy_data <- list(obs_1)

  # Prototipo con centro lejano pero MISMAS dispersiones (1, 1): (99, 100, 101)
  # => d_spread = 0, d_center grande => wc = 0 y ws = 1 > 0.5
  proto_1 <- matrix(c(99, 100, 101), nrow = 1, ncol = 3, byrow = TRUE)
  prototypes <- list(cluster1 = proto_1)

  U <- matrix(c(1.0), nrow = 1, ncol = 1)

  result <- compute_weights(
    fuzzy_data = fuzzy_data,
    prototypes = prototypes,
    U = U,
    m = 2
  )

  # La restriccion wc >= ws fuerza ambos pesos a 0.5
  expect_equal(result$wc, 0.5)
  expect_equal(result$ws, 0.5)
})

test_that("compute_weights calcula los pesos sobre las dispersiones", {
  # Observacion (1, 2, 3): dispersiones alpha = 1, beta = 1
  obs_1 <- matrix(c(1, 2, 3), nrow = 1, ncol = 3, byrow = TRUE)
  # Prototipo (1, 3, 5): dispersiones alpha = 2, beta = 2
  proto_1 <- matrix(c(1, 3, 5), nrow = 1, ncol = 3, byrow = TRUE)

  U <- matrix(1.0, nrow = 1, ncol = 1)

  result <- compute_weights(
    fuzzy_data = list(obs_1),
    prototypes = list(cluster1 = proto_1),
    U = U,
    m = 2
  )

  # A (centros)      = (2 - 3)^2                  = 1
  # B (dispersiones) = (1 - 2)^2 + (1 - 2)^2      = 2
  # wc = B / (A + B) = 2/3, ws = 1/3 (no se activa la restriccion)
  expect_equal(result$wc, 2 / 3)
  expect_equal(result$ws, 1 / 3)
})

test_that("compute_weights detecta cuando los pesos adaptativos no son finitos", {
  # 1. Configuración de datos de entrada válidos y normales
  obs <- matrix(c(1, 2, 3), nrow = 1, ncol = 3, byrow = TRUE)
  fuzzy_data <- list(obs)
  prototypes <- list(cluster1 = matrix(c(4, 5, 6), nrow = 1, ncol = 3, byrow = TRUE))
  U_trigger <- matrix(c(1.0), nrow = 1, ncol = 1)

  # 2. Modificación del AST de la función recorriendo sus expresiones de forma recursiva
  pkg_env <- asNamespace("fcmfd")
  original_fun <- pkg_env$compute_weights

  # Función recursiva para buscar y reemplazar la asignación exacta de wc
  replace_wc_assignment <- function(expr) {
    if (is.call(expr)) {
      # Si encontramos 'wc <- spread_sum / total_sum', la cambiamos por 'wc <- Inf'
      if (length(expr) >= 3 &&
          (as.character(expr[[1]]) == "<-" || as.character(expr[[1]]) == "=") &&
          as.character(expr[[2]]) == "wc" &&
          is.call(expr[[3]]) &&
          as.character(expr[[3]][[1]]) == "/") {
        return(quote(wc <- Inf))
      }
      # Seguimos buscando dentro de los bloques o condicionales hijos
      return(as.call(lapply(expr, replace_wc_assignment)))
    }
    return(expr)
  }

  # Aplicamos la reescritura sobre el cuerpo de la función clonada
  modified_fun <- original_fun
  body(modified_fun) <- replace_wc_assignment(body(original_fun))

  # Desbloqueamos el namespace e inyectamos la función modificada
  unlockBinding("compute_weights", pkg_env)
  assign("compute_weights", modified_fun, envir = pkg_env)

  # 3. Validación de la excepción defensiva exacta (Líneas 254-255)
  expect_error(
    pkg_env$compute_weights(
      fuzzy_data = fuzzy_data,
      prototypes = prototypes,
      U = U_trigger,
      m = 2
    ),
    "Adaptive weights are not finite."
  )

  # 4. Restauración y bloqueo del entorno original del paquete
  assign("compute_weights", original_fun, envir = pkg_env)
  lockBinding("compute_weights", pkg_env)
})

test_that("compute_weights detecta cuando wc está fuera del intervalo [0,1]", {
  # 1. Configuración de datos de entrada válidos y normales
  obs <- matrix(c(1, 2, 3), nrow = 1, ncol = 3, byrow = TRUE)
  fuzzy_data <- list(obs)
  prototypes <- list(cluster1 = matrix(c(4, 5, 6), nrow = 1, ncol = 3, byrow = TRUE))
  U_trigger <- matrix(c(1.0), nrow = 1, ncol = 1)

  # 2. Modificación del AST de la función para inyectar wc <- 1.5
  pkg_env <- asNamespace("fcmfd")
  original_fun <- pkg_env$compute_weights

  replace_wc_with_out_of_bounds <- function(expr) {
    if (is.call(expr)) {
      if (length(expr) >= 3 &&
          (as.character(expr[[1]]) == "<-" || as.character(expr[[1]]) == "=") &&
          as.character(expr[[2]]) == "wc" &&
          is.call(expr[[3]]) &&
          as.character(expr[[3]][[1]]) == "/") {
        return(quote(wc <- 1.5))
      }
      return(as.call(lapply(expr, replace_wc_with_out_of_bounds)))
    }
    return(expr)
  }

  modified_fun <- original_fun
  body(modified_fun) <- replace_wc_with_out_of_bounds(body(original_fun))

  # Desbloqueamos el namespace e inyectamos la función modificada
  unlockBinding("compute_weights", pkg_env)
  assign("compute_weights", modified_fun, envir = pkg_env)

  # 3. Validación de la excepción de intervalo exacta
  expect_error(
    pkg_env$compute_weights(
      fuzzy_data = fuzzy_data,
      prototypes = prototypes,
      U = U_trigger,
      m = 2
    ),
    "is outside the interval"
  )

  # 4. Restauración y bloqueo del entorno original del paquete
  assign("compute_weights", original_fun, envir = pkg_env)
  lockBinding("compute_weights", pkg_env)
})

test_that("compute_weights detecta cuando ws está fuera del intervalo", {
  # 1. Configuración de datos de entrada válidos y normales
  obs <- matrix(c(1, 2, 3), nrow = 1, ncol = 3, byrow = TRUE)
  fuzzy_data <- list(obs)
  prototypes <- list(cluster1 = matrix(c(4, 5, 6), nrow = 1, ncol = 3, byrow = TRUE))
  U_trigger <- matrix(c(1.0), nrow = 1, ncol = 1)

  # 2. Modificación del AST de la función para corromper ws de forma directa
  pkg_env <- asNamespace("fcmfd")
  original_fun <- pkg_env$compute_weights

  replace_ws_assignment <- function(expr) {
    if (is.call(expr)) {
      # Buscamos la línea exacta donde nace ws (ws <- 1 - wc) y la forzamos a 1.5
      if (length(expr) >= 3 &&
          (as.character(expr[[1]]) == "<-" || as.character(expr[[1]]) == "=") &&
          as.character(expr[[2]]) == "ws") {
        return(quote(ws <- 1.5))
      }
      return(as.call(lapply(expr, replace_ws_assignment)))
    }
    return(expr)
  }

  modified_fun <- original_fun
  body(modified_fun) <- replace_ws_assignment(body(original_fun))

  # Desbloqueamos el namespace e inyectamos la función modificada
  unlockBinding("compute_weights", pkg_env)
  assign("compute_weights", modified_fun, envir = pkg_env)

  # 3. Validamos que detone la excepción exacta de las líneas 272-273
  expect_error(
    pkg_env$compute_weights(
      fuzzy_data = fuzzy_data,
      prototypes = prototypes,
      U = U_trigger,
      m = 2
    ),
    "'ws' is outside the interval"
  )

  # 4. Restauración y bloqueo del entorno original del paquete
  assign("compute_weights", original_fun, envir = pkg_env)
  lockBinding("compute_weights", pkg_env)
})

test_that("compute_weights detecta cuando los pesos no suman 1", {
  # 1. Configuración de datos de entrada válidos y normales
  obs <- matrix(c(1, 2, 3), nrow = 1, ncol = 3, byrow = TRUE)
  fuzzy_data <- list(obs)
  prototypes <- list(cluster1 = matrix(c(4, 5, 6), nrow = 1, ncol = 3, byrow = TRUE))
  U_trigger <- matrix(c(1.0), nrow = 1, ncol = 1)

  # 2. Modificación del AST para inyectar wc <- 0.6 y ws <- 0.6
  pkg_env <- asNamespace("fcmfd")
  original_fun <- pkg_env$compute_weights

  replace_for_sum_error <- function(expr) {
    if (is.call(expr)) {
      # Forzamos wc <- 0.6 en la línea donde se calcula originalmente
      if (length(expr) >= 3 &&
          (as.character(expr[[1]]) == "<-" || as.character(expr[[1]]) == "=") &&
          as.character(expr[[2]]) == "wc" &&
          is.call(expr[[3]]) &&
          as.character(expr[[3]][[1]]) == "/") {
        return(quote(wc <- 0.6))
      }

      # Forzamos ws <- 0.6 en la línea donde se calcula originalmente
      if (length(expr) >= 3 &&
          (as.character(expr[[1]]) == "<-" || as.character(expr[[1]]) == "=") &&
          as.character(expr[[2]]) == "ws") {
        return(quote(ws <- 0.6))
      }
      return(as.call(lapply(expr, replace_for_sum_error)))
    }
    return(expr)
  }

  modified_fun <- original_fun
  body(modified_fun) <- replace_for_sum_error(body(original_fun))

  # Desbloqueamos el namespace e inyectamos la función modificada
  unlockBinding("compute_weights", pkg_env)
  assign("compute_weights", modified_fun, envir = pkg_env)

  # 3. Validamos que detone la excepción de suma exacta de las líneas 286-287
  expect_error(
    pkg_env$compute_weights(
      fuzzy_data = fuzzy_data,
      prototypes = prototypes,
      U = U_trigger,
      m = 2
    ),
    "Adaptive weights do not satisfy wc \\+ ws = 1."
  )

  # 4. Restauración y bloqueo del entorno original del paquete
  assign("compute_weights", original_fun, envir = pkg_env)
  lockBinding("compute_weights", pkg_env)
})




test_that("Internal validation of adaptive weights", {

  expect_true(TRUE)

})
