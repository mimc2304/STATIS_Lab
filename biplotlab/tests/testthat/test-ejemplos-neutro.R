# Bases dummy de los métodos neutrosóficos: están en el menú, traen sus parámetros
# estándar y esos parámetros corren de principio a fin.

base_de_ternas <- function(d) sub("_T$", "", grep("_T$", names(d), value = TRUE))

test_that("las tres bases dummy están en el menú con el método entre paréntesis", {
  etiquetas <- names(EJEMPLOS_STATIS)[EJEMPLOS_STATIS %in% c("neutro_statis", "neutro_dual", "neutro_encuesta")]
  expect_length(etiquetas, 3)
  expect_match(etiquetas[1], "\\(STATIS Neutrosófico\\)$")
  expect_match(etiquetas[2], "\\(DUAL Neutrosófico\\)$")
  expect_match(etiquetas[3], "\\(STATIS Neutrosófico y DUAL Neutrosófico\\)$")
  for (n in c("neutro_statis", "neutro_dual", "neutro_encuesta")) {
    expect_true(nzchar(INFO_EJEMPLOS[[n]]), info = n)
    expect_true(n %in% BASES_KTABLA, info = n)
  }
})

test_that("STATIS Neutrosófico corre con los parámetros estándar de neutro_statis", {
  d <- ejemplo_statis("neutro_statis"); b <- BLOQUES_EJEMPLO$neutro_statis
  expect_equal(dim(d), c(24, 32))
  v <- base_de_ternas(d)
  expect_length(v, 10)
  res <- statis_neutro(d, v, b$ocasion, b$individuo, formato = b$formato, pesos = b$pesos,
                       preparacion = b$preparacion_x, ejes = 3)
  expect_lt(res$control[["baricentro"]], 1e-10)
  expect_lt(res$comparacion$procrustes, 1)               # I aporta información
  expect_equal(dim(res$indeterminacion), c(4, 10))
  # Con «parcial» también corre aquí, porque I aporta variación a la puntuación; el estándar
  # es «total», la preparación de las pruebas validadas contra ade4
  expect_s3_class(statis_neutro(d, v, b$ocasion, b$individuo, formato = b$formato, pesos = b$pesos,
                                preparacion = "parcial"), "statislab")
})

test_that("DUAL Neutrosófico corre con los parámetros estándar de neutro_dual", {
  d <- ejemplo_statis("neutro_dual"); b <- BLOQUES_EJEMPLO$neutro_dual
  expect_equal(dim(d), c(92, 20))
  v <- base_de_ternas(d)
  expect_length(v, 6)
  res <- statis_dual_neutro(d, v, b$ocasion, b$individuo, formato = b$formato, pesos = b$pesos,
                            preparacion = b$preparacion_x, ejes = 3)
  expect_lt(res$control[["baricentro"]], 1e-10)
  expect_equal(nrow(res$interestructura$X$RV), 12)       # 12 ríos
  expect_false(any(grepl("F = 1 - T|I = 0", res$avisos)))
  # Los individuos cambian entre ocasiones: el STATIS simple no puede usar esta base
  expect_error(statis_neutro(d, v, b$ocasion, b$individuo, preparacion = "total"), "mismos individuos")
})

test_that("la encuesta dummy sirve para los dos métodos con la regla propuesta por la app", {
  d <- ejemplo_statis("neutro_encuesta"); b <- BLOQUES_EJEMPLO$neutro_encuesta
  expect_equal(dim(d), c(60, 5))
  valores <- sort(unique(unlist(d[b$variables])))
  regla <- stats::setNames(vapply(valores, proponer_categoria, character(1)), valores)
  expect_equal(regla[["De acuerdo"]], "T")
  expect_equal(regla[["No sabe"]], "I")
  expect_equal(regla[["En desacuerdo"]], "F")
  expect_equal(regla[["Ni de acuerdo ni en desacuerdo"]], "N")
  r1 <- statis_neutro(d, b$variables, b$ocasion, b$individuo, formato = b$formato, regla = regla,
                      pesos = b$pesos, preparacion = b$preparacion_x)
  r2 <- statis_dual_neutro(d, b$variables, b$ocasion, b$individuo, formato = b$formato, regla = regla,
                           pesos = b$pesos, preparacion = b$preparacion_x)
  expect_equal(r1$ktablas$Individuos, c(20L, 20L, 20L))
  expect_equal(r2$ktablas$Individuos, c(20L, 20L, 20L))
})

test_that("las pantallas neutrosóficas reciben los parámetros estándar de la base elegida", {
  mensajes <- list()
  sesion <- list(ns = function(x) x, sendInputMessage = function(id, msg) mensajes[[id]] <<- msg)
  class(sesion) <- "ShinySession"
  mock <- function(nombre) list(df = ejemplo_statis(nombre), origen = list(tipo = "ejemplo", nombre = nombre))
  aplicar_bloques_neutro(sesion, mock("neutro_dual"), "prep")
  expect_equal(mensajes$ocasion$value, "Rio")
  expect_equal(mensajes$individuo$value, "Pez")
  expect_equal(mensajes$formato$value, "ternas")
  expect_equal(mensajes$prep$value, "total")
  # updateNumericInput envía el valor como texto
  expect_equal(as.numeric(c(mensajes$w_T$value, mensajes$w_I$value, mensajes$w_F$value)), c(0.5, 0.3, 0.2))
  mensajes <- list()
  aplicar_bloques_neutro(sesion, mock("neutro_encuesta"), "prep_x")
  expect_equal(mensajes$formato$value, "respuestas")
  expect_equal(mensajes$prep_x$value, "total")
  # Una base que no es neutrosófica no se toca
  mensajes <- list()
  aplicar_bloques_neutro(sesion, mock("meau"), "prep")
  expect_length(mensajes, 0)
})
