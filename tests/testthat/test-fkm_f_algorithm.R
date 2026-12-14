library(testthat)

# =========================================================================
# 1. CONFIGURACIÓN DE DATOS SINTÉTICOS COMPARTIDOS
# =========================================================================

mock_tfn_1 <- matrix(c(1, 2, 3,  4, 5, 6), nrow = 2, ncol = 3, byrow = TRUE)
mock_tfn_2 <- matrix(c(2, 3, 4,  5, 6, 7), nrow = 2, ncol = 3, byrow = TRUE)
mock_tfn_3 <- matrix(c(5, 6, 7,  8, 9, 10), nrow = 2, ncol = 3, byrow = TRUE)
mock_fuzzy_data <- list(mock_tfn_1, mock_tfn_2, mock_tfn_3)

mock_proto <- list(cluster1 = mock_tfn_1, cluster2 = mock_tfn_2)
mock_w <- list(wc = 0.5, ws = 0.5)
mock_u <- matrix(c(0.6, 0.4, 0.5, 0.5, 0.3, 0.7), nrow = 3, ncol = 2, byrow = TRUE)

tfn_real_1 <- matrix(c(1, 2, 3,  1, 2, 3), nrow = 2, ncol = 3, byrow = TRUE)
tfn_real_2 <- matrix(c(10, 11, 12, 10, 11, 12), nrow = 2, ncol = 3, byrow = TRUE)
tfn_real_3 <- matrix(c(20, 21, 22, 20, 21, 22), nrow = 2, ncol = 3, byrow = TRUE)
datos_reales_integracion <- list(tfn_real_1, tfn_real_2, tfn_real_3)


# =========================================================================
# 2. BLOQUE DE TESTS UNITARIOS Y VALIDACIONES DE ENTRADA
# =========================================================================

test_that("fkm_f_algorithm valida correctamente los argumentos de entrada", {
  expect_error(fkm_f_algorithm(fuzzy_data = "no_es_lista", k = 2), "'fuzzy_data' must be a list")
  expect_error(fkm_f_algorithm(fuzzy_data = list(), k = 2), "'fuzzy_data' cannot be empty")
  expect_error(fkm_f_algorithm(fuzzy_data = list(matrix(1:6, 2, 3), "no_matriz"), k = 2), "must be a matrix")

  expect_error(fkm_f_algorithm(mock_fuzzy_data, k = 1), "greater than or equal to 2")
  expect_error(fkm_f_algorithm(mock_fuzzy_data, k = 5), "cannot exceed the number of observations")

  expect_error(fkm_f_algorithm(mock_fuzzy_data, k = 2, m = 1), "greater than 1")
  expect_error(fkm_f_algorithm(mock_fuzzy_data, k = 2, epsilon = -0.01), "positive numeric value")
  expect_error(fkm_f_algorithm(mock_fuzzy_data, k = 2, max_iter = 0.5), "positive integer")

  # PISA LÍNEA ROJA 50 (n_init = 0)
  expect_error(fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 0), "'n_init' must be a positive integer")

  expect_error(fkm_f_algorithm(mock_fuzzy_data, k = 2, seed = "invalido"), "must be NULL or a single numeric value")
})


test_that("fkm_f_algorithm valida la estructura de los Números Difusos Triangulares (TFN)", {
  matriz_invalida_col <- matrix(1:4, nrow = 2, ncol = 2)
  expect_error(
    fkm_f_algorithm(list(matriz_invalida_col, matriz_invalida_col, matriz_invalida_col), k = 2),
    "exactly three columns"
  )

  # PISA LÍNEA ROJA 71 (Segunda observación inválida en columnas para activar el bucle interno)
  expect_error(
    fkm_f_algorithm(list(mock_tfn_1, matriz_invalida_col, mock_tfn_3), k = 2),
    "exactly three columns"
  )

  matriz_3_filas <- matrix(1:9, nrow = 3, ncol = 3)
  expect_error(fkm_f_algorithm(list(mock_tfn_1, matriz_3_filas, mock_tfn_1), k = 2), "All TFN matrices must have the same number of variables")

  matriz_caracter <- matrix(as.character(1:6), nrow = 2, ncol = 3)
  expect_error(fkm_f_algorithm(list(matriz_caracter, mock_tfn_2, mock_tfn_3), k = 2), "Each TFN matrix must contain only numeric values")

  matriz_con_na <- mock_tfn_1
  matriz_con_na[] <- NA
  expect_error(fkm_f_algorithm(list(matriz_con_na, mock_tfn_2, mock_tfn_3), k = 2), "cannot contain NA, NaN or Inf")
})


test_that("fkm_f_algorithm ejecuta el flujo completo usando simulaciones controladas", {
  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) mock_w,
    update_membership = function(...) mock_u,
    compute_objective = function(...) 10.5,
    code = {
      result <- fkm_f_algorithm(
        fuzzy_data = mock_fuzzy_data,
        k = 2,
        m = 2,
        epsilon = 1e-6,
        max_iter = 2,
        n_init = 1,
        seed = 123
      )

      expect_type(result, "list")
      expect_named(result, c("U", "prototypes", "wc", "ws", "objective", "iterations", "initialization", "k", "converged"))
      expect_true(result$converged)
    }
  )
})


test_that("fkm_f_algorithm es reproducible cuando se define una semilla (seed)", {
  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) mock_w,
    update_membership = function(...) mock_u,
    compute_objective = function(...) 10.5,
    code = {
      res1 <- fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 2, seed = 42)
      res2 <- fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 2, seed = 42)
      expect_identical(res1$U, res2$U)
    }
  )
})


test_that("fkm_f_algorithm corre sin simulaciones con datos reales", {
  expect_silent({
    res_real <- fkm_f_algorithm(
      fuzzy_data = datos_reales_integracion,
      k = 2,
      m = 2,
      epsilon = 1e-2,
      max_iter = 200,
      n_init = 1,
      seed = 999
    )
  })
  expect_type(res_real, "list")
  expect_true(res_real$converged)
})

test_that("fkm_f_algorithm avisa cuando no converge dentro de max_iter", {
  expect_warning(
    res_corto <- fkm_f_algorithm(
      fuzzy_data = datos_reales_integracion,
      k = 2,
      epsilon = 1e-12,
      max_iter = 1,
      n_init = 1,
      seed = 999
    ),
    "Maximum iterations reached without convergence"
  )
  expect_false(res_corto$converged)
})


# =========================================================================
# 3. TESTS EXTREMOS QUIRÚRGICOS PARA COBERTURA DEL 100%
# =========================================================================

test_that("fkm_f_algorithm detecta pesos adaptativos no finitos intermedios", {
  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) list(wc = Inf, ws = 0.5),
    update_membership = function(...) mock_u,
    compute_objective = function(...) 10.5,
    code = {
      expect_error(fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 1), "Adaptive weights contain non-finite values.")
    }
  )
})


test_that("fkm_f_algorithm detecta membresías no finitas", {
  # PISA LÍNEA ROJA 149 (Inyectamos un NA controlado para disparar any(!is.finite(U)))
  matriz_u_na <- matrix(c(NA, 0.4, 0.5, 0.5, 0.2, 0.8), nrow = 3, ncol = 2, byrow = TRUE)
  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) mock_w,
    update_membership = function(...) matriz_u_na,
    compute_objective = function(...) 10.5,
    code = {
      expect_error(fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 1), "Updated membership matrix contains non-finite values.")
    }
  )
})


test_that("fkm_f_algorithm detecta membresías fuera del intervalo", {
  matriz_u_ilegal <- matrix(c(1.5, -0.5, 0.5, 0.5, 0.2, 0.8), nrow = 3, ncol = 2, byrow = TRUE)
  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) mock_w,
    update_membership = function(...) matriz_u_ilegal,
    compute_objective = function(...) 10.5,
    code = {
      expect_error(fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 1), "Membership degrees must belong to the interval")
    }
  )
})


test_that("fkm_f_algorithm lanza error si la solución final queda vacía (NULL)", {
  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) mock_w,
    update_membership = function(...) mock_u,
    compute_objective = function(...) -Inf,
    code = {
      expect_error(
        fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 1, max_iter = 1),
        "Unable to obtain a valid clustering solution."
      )
    }
  )
})


test_that("fkm_f_algorithm detecta en la validación final si U no es una matriz", {
  # SOLUCIONA LÍNEA 198: Modificamos el resultado para que best_result$U guarde un string en lugar de una matriz
  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) mock_w,
    update_membership = function(...) mock_u,
    compute_objective = function(...) {
      frames <- sys.frames()
      for (f in rev(frames)) {
        if (exists("best_result", envir = f, inherits = FALSE)) {
          res_corrupto <- list(U = "no_soy_matriz", prototypes = mock_proto, wc = 0.5, ws = 0.5, objective = 10.5, iterations = 1, initialization = 1, k = 2)
          assign("best_result", res_corrupto, envir = f)
          assign("best_J", 10.5, envir = f)
          break
        }
      }
      return(10.5)
    },
    code = {
      expect_error(
        fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 1, max_iter = 1),
        "Internal error: invalid membership matrix."
      )
    }
  )
})


test_that("fkm_f_algorithm detecta en la validación final si los pesos no suman 1", {
  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) mock_w,
    update_membership = function(...) mock_u,
    compute_objective = function(...) {
      frames <- sys.frames()
      for (f in rev(frames)) {
        if (exists("best_result", envir = f, inherits = FALSE)) {
          res_corrupto <- list(U = mock_u, prototypes = mock_proto, wc = 0.8, ws = 0.8, objective = 10.5, iterations = 1, initialization = 1, k = 2)
          assign("best_result", res_corrupto, envir = f)
          assign("best_J", 10.5, envir = f)
          break
        }
      }
      return(10.5)
    },
    code = {
      expect_error(
        fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 1, max_iter = 1),
        "Internal error: adaptive weights do not sum to one."
      )
    }
  )
})


test_that("fkm_f_algorithm detecta en la validación final si la matriz U no está normalizada", {
  # Creamos una matriz que cumpla con el intervalo [0,1] para no romper el bucle a la mitad,
  # pero cuyas filas sumen más de 1 (ej: 0.6 + 0.5 = 1.1) para violar la normalización al final.
  matriz_desnormalizada_valida_bucle <- matrix(
    c(0.6, 0.5,
      0.6, 0.5,
      0.6, 0.5),
    nrow = 3, ncol = 2, byrow = TRUE
  )

  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) mock_w,
    # Inyectamos la matriz defectuosa aquí para que fluya de forma natural por el algoritmo
    update_membership = function(...) matriz_desnormalizada_valida_bucle,
    compute_objective = function(...) 10.5,
    code = {
      expect_error(
        fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 1, max_iter = 1),
        "Internal error: membership matrix is not normalized."
      )
    }
  )
})

test_that("fkm_f_algorithm detecta en la validación final si los prototipos no son una lista", {
  contador_proto <- 0
  contador_obj <- 0

  with_mocked_bindings(
    compute_prototypes = function(...) {
      contador_proto <<- contador_proto + 1
      # En el primer arranque devuelve la lista correcta.
      # En el segundo arranque devuelve una cadena inválida.
      if (contador_proto > 1) {
        return("no_soy_una_lista")
      }
      return(mock_proto)
    },
    compute_weights = function(...) mock_w,
    update_membership = function(...) mock_u,
    compute_objective = function(...) {
      contador_obj <<- contador_obj + 1
      # CORREGIDO: Primera inicialización J = 10.5.
      # Segunda inicialización J = 5.0 (Al ser menor, obliga a actualizar 'best_result'
      # guardando los prototipos corruptos de forma orgánica sin generar rechazo).
      if (contador_obj > 1) {
        return(5.0)
      }
      return(10.5)
    },
    code = {
      expect_error(
        fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 2, max_iter = 1),
        "Internal error: invalid prototypes."
      )
    }
  )
})

test_that("fkm_f_algorithm detecta en la validación final si los pesos adaptativos no son numéricos", {
  contador_obj <- 0

  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) mock_w,
    update_membership = function(...) mock_u,
    compute_objective = function(...) {
      contador_obj <<- contador_obj + 1

      # En la segunda inicialización, 'best_result' ya existe en la memoria (guardado de la primera vuelta).
      # Interceptamos el entorno superior y corrompemos los pesos de esa solución guardada.
      if (contador_obj > 1) {
        frames <- sys.frames()
        for (f in rev(frames)) {
          if (exists("best_result", envir = f, inherits = FALSE)) {
            actual_res <- get("best_result", envir = f)
            if (!is.null(actual_res)) {
              actual_res$wc <- "no_soy_numerico"
              actual_res$ws <- "tampoco_yo"
              assign("best_result", actual_res, envir = f)
            }
            break
          }
        }
        return(100.0) # Retornamos un J alto para que la segunda vuelta no intente guardar nada encima
      }

      return(10.5) # Primera vuelta guarda los datos normales de forma ordinaria
    },
    code = {
      expect_error(
        fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 2, max_iter = 1),
        "Internal error: invalid adaptive weights."
      )
    }
  )
})

test_that("fkm_f_algorithm detecta en la validación final si la función objetivo no es finita", {
  contador_obj <- 0

  with_mocked_bindings(
    compute_prototypes = function(...) mock_proto,
    compute_weights = function(...) mock_w,
    update_membership = function(...) mock_u,
    compute_objective = function(...) {
      contador_obj <<- contador_obj + 1

      # En la segunda inicialización, interceptamos el entorno superior
      # y corrompemos la propiedad 'objective' de la solución guardada de la primera vuelta.
      if (contador_obj > 1) {
        frames <- sys.frames()
        for (f in rev(frames)) {
          if (exists("best_result", envir = f, inherits = FALSE)) {
            actual_res <- get("best_result", envir = f)
            if (!is.null(actual_res)) {
              # Inyectamos Inf directamente sobre el resultado guardado
              actual_res$objective <- Inf
              assign("best_result", actual_res, envir = f)
            }
            break
          }
        }
        return(100.0) # Retornamos un J alto para que la segunda vuelta no intente sobreescribir nada
      }

      return(10.5) # Primera vuelta guarda los datos de forma ordinaria
    },
    code = {
      expect_error(
        fkm_f_algorithm(mock_fuzzy_data, k = 2, n_init = 2, max_iter = 1),
        "Internal error: objective function is not finite."
      )
    }
  )
})
