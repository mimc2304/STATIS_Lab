# Bases REALES de los métodos neutrosóficos: están en el menú, traen sus parámetros
# estándar y esos parámetros corren de principio a fin.

base_de_ternas <- function(d) sub("_T$", "", grep("_T$", names(d), value = TRUE))
NEUTRO_EJEMPLOS <- c("neutro_statis", "neutro_electricidad", "neutro_victimizacion")

test_that("las tres bases reales están en el menú con el método entre paréntesis", {
  etiquetas <- names(EJEMPLOS_STATIS)[EJEMPLOS_STATIS %in% NEUTRO_EJEMPLOS]
  expect_length(etiquetas, 3)
  expect_match(etiquetas[1], "\\(STATIS Neutrosófico\\)$")
  expect_match(etiquetas[2], "\\(STATIS Neutrosófico y DUAL Neutrosófico\\)$")
  expect_match(etiquetas[3], "\\(DUAL Neutrosófico\\)$")
  for (n in NEUTRO_EJEMPLOS) {
    expect_true(nzchar(INFO_EJEMPLOS[[n]]), info = n)
    expect_false(grepl("DUMMY", INFO_EJEMPLOS[[n]]), info = n)
    expect_true(n %in% BASES_KTABLA, info = n)
  }
})

test_that("las ternas de las bases reales son T, I, F válidas y I tiene información", {
  for (n in c("neutro_statis", "neutro_electricidad")) {
    d <- ejemplo_statis(n); v <- base_de_ternas(d)
    for (s in c("_T", "_I", "_F")) {
      m <- as.matrix(d[paste0(v, s)])
      expect_true(all(m >= 0 & m <= 1), info = paste(n, s))
    }
    expect_equal(unname(as.matrix(d[paste0(v, "_F")])), unname(1 - as.matrix(d[paste0(v, "_T")])), info = n)
    expect_gt(min(apply(as.matrix(d[paste0(v, "_I")]), 2, stats::sd)), 0)   # I no es constante
  }
})

test_that("ternas_inestabilidad: la volatilidad y la desviación se calculan como dice la regla", {
  # Un individuo en 3 ocasiones, con T = 0, 1, 0.5 tras el min-max (z = 0, 10, 5)
  d <- data.frame(oc = 1:3, id = "a", z = c(0, 10, 5))
  t <- ternas_inestabilidad(d, "z", "oc", "id")
  expect_equal(t$z_T, c(0, 1, 0.5))
  # saltos: |1-0| = 1 y |0.5-1| = 0.5 -> V = 1, 0.75, 0.5; dividido entre 1 queda igual
  # D = |T - mediana(T de la ocasión)| = 0 con un solo individuo por ocasión
  expect_equal(t$z_I, 0.5 * c(1, 0.75, 0.5))
  expect_equal(t$z_F, c(1, 0, 0.5))
  expect_error(ternas_inestabilidad(data.frame(oc = 1:2, id = "a", z = c(3, 3)), "z", "oc", "id"), "no varía")
})

test_that("STATIS Neutrosófico corre con los parámetros estándar de neutro_statis (Riaño)", {
  d <- ejemplo_statis("neutro_statis"); b <- BLOQUES_EJEMPLO$neutro_statis
  expect_equal(dim(d), c(70, 41))
  v <- base_de_ternas(d)
  expect_length(v, 13)
  res <- statis_neutro(d, v, b$ocasion, b$individuo, formato = b$formato, pesos = b$pesos,
                       preparacion = b$preparacion_x, ejes = 3)
  expect_lt(res$control[["baricentro"]], 1e-10)
  expect_equal(dim(res$indeterminacion), c(10, 13))       # 10 fechas
  expect_equal(nrow(res$interestructura$X$RV), 10)
  expect_true(any(grepl("F = 1 - T", res$avisos)))
  expect_lt(res$comparacion$procrustes, 1)                # I aporta información
})

test_that("neutro_electricidad sirve para el STATIS y el DUAL neutrosóficos", {
  d <- ejemplo_statis("neutro_electricidad"); b <- BLOQUES_EJEMPLO$neutro_electricidad
  expect_equal(dim(d), c(55, 14))
  v <- base_de_ternas(d)
  expect_setequal(v, c("H", "NCF", "Cc", "RE"))
  r1 <- statis_neutro(d, v, b$ocasion, b$individuo, formato = b$formato, pesos = b$pesos,
                      preparacion = b$preparacion_x, ejes = 3)
  r2 <- statis_dual_neutro(d, v, b$ocasion, b$individuo, formato = b$formato, pesos = b$pesos,
                           preparacion = b$preparacion_x, ejes = 3)
  expect_lt(r1$control[["baricentro"]], 1e-10)
  expect_lt(r2$control[["baricentro"]], 1e-10)
  expect_equal(nrow(r1$interestructura$X$RV), 5)          # 5 años
  expect_equal(nrow(r2$interestructura$X$RV), 5)
})

test_that("la victimización INEC por provincia es una base para el DUAL (personas distintas)", {
  d <- ejemplo_statis("neutro_victimizacion"); b <- BLOQUES_EJEMPLO$neutro_victimizacion
  expect_equal(dim(d), c(117737, 4))
  expect_equal(length(unique(d$Provincia)), 25)       # 24 provincias y el código 90
  valores <- sort(unique(unlist(d[b$variables])))
  regla <- stats::setNames(vapply(valores, proponer_categoria, character(1)), valores)
  expect_equal(regla[["Muy inseguro"]], "F"); expect_equal(regla[["Inseguro"]], "F")
  expect_equal(regla[["Seguro"]], "T");       expect_equal(regla[["Muy seguro"]], "T")
  expect_equal(regla[["No sabe"]], "I")
  expect_equal(regla[["Ni seguro  ni  inseguro"]], "N")
  expect_equal(regla[["No aplica"]], "X");    expect_equal(regla[["no responde"]], "X")
  res <- statis_dual_neutro(d, b$variables, b$ocasion, NULL, formato = b$formato, regla = regla,
                            pesos = b$pesos, preparacion = b$preparacion_x)
  expect_equal(nrow(res$interestructura$X$RV), 25)
  expect_lt(res$control[["baricentro"]], 1e-10)
  expect_equal(dim(res$indeterminacion), c(25, 3))
  # Cada provincia tiene personas distintas: el STATIS simple no se puede usar
  expect_error(statis_neutro(d[1:2000, ], b$variables, b$ocasion, NULL, formato = b$formato, regla = regla),
               "individuo")
})

test_that("las pantallas neutrosóficas reciben los parámetros estándar de la base elegida", {
  mensajes <- list()
  sesion <- list(ns = function(x) x, sendInputMessage = function(id, msg) mensajes[[id]] <<- msg)
  class(sesion) <- "ShinySession"
  mock <- function(nombre) list(df = ejemplo_statis(nombre), origen = list(tipo = "ejemplo", nombre = nombre))
  aplicar_bloques_neutro(sesion, mock("neutro_electricidad"), "prep")
  expect_equal(mensajes$ocasion$value, "year")
  expect_equal(mensajes$individuo$value, "var")
  expect_equal(mensajes$formato$value, "ternas")
  expect_equal(mensajes$prep$value, "total")
  # updateNumericInput envía el valor como texto
  expect_equal(as.numeric(c(mensajes$w_T$value, mensajes$w_I$value, mensajes$w_F$value)), c(0.5, 0.3, 0.2))
  mensajes <- list()
  aplicar_bloques_neutro(sesion, mock("neutro_victimizacion"), "prep_x")
  expect_equal(mensajes$ocasion$value, "Provincia")
  expect_equal(mensajes$individuo$value, "")
  expect_equal(mensajes$formato$value, "respuestas")
  expect_equal(mensajes$prep_x$value, "total")
  # Una base que no es neutrosófica no se toca
  mensajes <- list()
  aplicar_bloques_neutro(sesion, mock("meau"), "prep")
  expect_length(mensajes, 0)
})
