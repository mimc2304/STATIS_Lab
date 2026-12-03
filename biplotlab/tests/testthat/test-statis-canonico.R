# STATIS Canónico (Vallejo-Arboleda, Vicente-Villardón y Galindo-Villardón, 2007).
# Se valida con el álgebra del artículo y con el análisis canónico de poblaciones,
# al que se reduce cuando todas las tablas son iguales.

cacao_canonico <- function() {
  d <- ejemplo_statis("cacao"); b <- BLOQUES_EJEMPLO$cacao
  statis_canonico_bloques(d, b$bloques, b$grupo)
}

# Tres "ocasiones" de iris: la original y dos perturbadas; 50 flores por especie
iris_ocasiones <- function() {
  set.seed(7)
  do.call(rbind, lapply(1:3, function(k) {
    d <- iris
    if (k > 1) d[1:4] <- d[1:4] + matrix(stats::rnorm(600, sd = 0.15 * k), 150)
    d$Semana <- paste0("S", k)
    d
  }))
}

test_that("con tablas iguales es el análisis canónico de poblaciones (MASS::lda)", {
  X <- as.matrix(iris[1:4])
  m <- motor_statis_canonico(list(A = sweep(X, 2, colMeans(X)), B = sweep(X, 2, colMeans(X))),
                             list(iris$Species, iris$Species), 2)
  lda <- MASS::lda(Species ~ ., iris)
  expect_equal(m$Delta[1] / m$Delta[2], lda$svd[1]^2 / lda$svd[2]^2, tolerance = 1e-8)
  # Distancias entre las medias de compromiso ∝ distancias de Mahalanobis
  Xc <- sweep(X, 2, colMeans(X)); M <- rowsum(Xc, iris$Species) / 50
  S <- (crossprod(Xc) - crossprod(M * sqrt(50))) / (150 - 3)
  dm <- as.matrix(stats::dist(M %*% t(chol(solve(S)))))
  da <- as.matrix(stats::dist(m$Ac))
  r <- (dm / da)[upper.tri(dm)]
  expect_lt(diff(range(r)) / mean(r), 1e-10)
  expect_equal(unname(m$RV), matrix(1, 2, 2), tolerance = 1e-12)
})

test_that("interestructura, compromiso y biplot cumplen las ecuaciones del artículo", {
  d <- iris_ocasiones()
  res <- statis_canonico(d, names(iris)[1:4], "Semana", "Species", ejes = 2)
  m <- res$motor
  # ec. (5): X̄_k = A^c B̃_kᵀ; ec. (4): A^c es el baricentro de las trayectorias
  expect_lt(res$control[["reconstruccion"]], 1e-10)
  expect_lt(res$control[["baricentro"]], 1e-10)
  # RV con la métrica D, calculado a mano
  W <- lapply(m$estudios, `[[`, "W"); D <- diag(m$tam)
  hs <- function(a, b) sum(diag(D %*% a %*% D %*% b))
  rv12 <- hs(W[[1]], W[[2]]) / sqrt(hs(W[[1]], W[[1]]) * hs(W[[2]], W[[2]]))
  expect_equal(res$interestructura$X$RV[1, 2], rv12, tolerance = 1e-12)
  # Pesos α ∝ primer vector propio de la matriz RV; compromiso = Σ α_k W_k/||W_k||
  l1 <- abs(eigen(m$RV)$vectors[, 1])
  expect_equal(res$interestructura$X$ocasiones$`Peso (suma 1)`, l1 / sum(l1), tolerance = 1e-10)
  Wc <- Reduce(`+`, Map(function(w, a) a * w / sqrt(hs(w, w)), W, m$alfa))
  expect_equal(unname(m$Wc), unname(Wc), tolerance = 1e-10)
  # A^c A^cᵀ = W_c y A^cᵀ D A^c = Δ
  expect_equal(unname(m$Ac %*% t(m$Ac)), unname(m$Wc), tolerance = 1e-10)
  expect_equal(unname(t(m$Ac) %*% D %*% m$Ac), diag(m$Delta), tolerance = 1e-8)
  # La preparación no cambia la parte de Mahalanobis, solo las unidades de las variables
  res2 <- statis_canonico(d, names(iris)[1:4], "Semana", "Species", preparacion = "centrar")
  expect_equal(res2$inercia$`Valor propio`, res$inercia$`Valor propio`, tolerance = 1e-10)
  expect_equal(res2$interestructura$X$RV, res$interestructura$X$RV, tolerance = 1e-12)
  # Calidades en %: entre 0 y 100 y la del espacio completo es 100
  cal <- res$calidad
  expect_true(all(cal$variables$`Plano (%)` >= 0 & cal$variables$`Plano (%)` <= 100 + 1e-8))
  expect_equal(unname(rowSums(cal$grupos)), rep(100, 3), tolerance = 1e-10)
})

test_that("cacao de Marlon: bloques de variables con las regiones como grupos", {
  res <- cacao_canonico()
  expect_s3_class(res, "statislab")
  expect_equal(rownames(res$filas$X), c("Costa", "Sierra", "Amazonia"))
  expect_equal(res$interestructura$X$ocasiones$Ocasión, c("Tamano", "Aprovechamiento", "Resultados"))
  expect_equal(res$motor$tam, c(7, 7, 5))
  # Con 3 grupos hay 2 ejes y el plano lo recoge todo
  expect_equal(nrow(res$inercia), 2)
  expect_equal(sum(res$inercia$`% Inercia`), 100)
  expect_lt(max(res$control), 1e-10)
  # Valores de referencia de esta versión (para notar cambios involuntarios)
  expect_equal(res$inercia$`% Inercia`[1], 72.65, tolerance = 1e-3)
  expect_equal(res$interestructura$X$RV["Tamano", "Resultados"], 0.9109, tolerance = 1e-3)
  expect_s3_class(grafico_biplot_canonico(res), "ggplot")
  expect_s3_class(grafico_trayectorias(res, tipo = "individuos"), "ggplot")
  expect_s3_class(grafico_individuos(res), "ggplot")
  expect_true(length(lectura_statis_canonico(res)) > 5)
  b <- BGL_Create(res)
  for (g in b$Graphics$disponibles) expect_s3_class(BGL_Plot(b, g), "ggplot")
})

test_that("mensajes claros cuando los datos no sirven", {
  d <- iris_ocasiones()
  expect_error(statis_canonico(d, names(iris)[1:4], "Semana", NULL), "columna de grupos")
  expect_error(statis_canonico(d, names(iris)[1:4], "Semana", "Semana"), "distintas")
  d2 <- d[!(d$Semana == "S2" & d$Species == "setosa"), ]
  expect_error(statis_canonico(d2, names(iris)[1:4], "Semana", "Species"), "mismos grupos")
  d3 <- d[-1, ]
  expect_error(statis_canonico(d3, names(iris)[1:4], "Semana", "Species"), "mismo número")
  d4 <- d; d4$Copia <- d4$Sepal.Length * 2
  expect_error(statis_canonico(d4, c(names(iris)[1:4], "Copia"), "Semana", "Species"), "redundantes")
  dos <- d[d$Species != "virginica", ]
  expect_error(statis_canonico(dos, names(iris)[1:4], "Semana", "Species"), "un solo eje")
  cac <- ejemplo_statis("cacao")
  expect_error(statis_canonico_bloques(cac, list(A = c("ln_UPA")), "Region"), "al menos 2 bloques")
})

test_that("la pantalla calcula con el ejemplo de cacao y con formato largo", {
  d <- list(df = ejemplo_statis("cacao"), origen = list(tipo = "ejemplo", nombre = "cacao"),
            etiqueta = "cacao", carga = 1L, nominales = BLOQUES_EJEMPLO$cacao$nominales)
  shiny::testServer(mod_statis_canonico_server, args = list(datos = shiny::reactive(d)), {
    b <- BLOQUES_EJEMPLO$cacao$bloques
    session$setInputs(estructura = "bloques", grupo = "Region", n_bloques = 3, prep_x = "parcial",
                      ejes = 2, eje_h = "1", eje_v = "2",
                      bloque_nombre_1 = names(b)[1], bloque_vars_1 = b[[1]],
                      bloque_nombre_2 = names(b)[2], bloque_vars_2 = b[[2]],
                      bloque_nombre_3 = names(b)[3], bloque_vars_3 = b[[3]], tray_que = "variables.X")
    r <- resultado()
    expect_s3_class(r, "statislab")
    expect_match(output$sintaxis, "statis_canonico_bloques", fixed = TRUE)
  })
  di <- iris_ocasiones()
  d2 <- list(df = di, origen = list(tipo = "archivo", nombre = "iris.csv"), etiqueta = "iris", carga = 2L,
             nominales = c("Species", "Semana"))
  shiny::testServer(mod_statis_canonico_server, args = list(datos = shiny::reactive(d2)), {
    session$setInputs(estructura = "ocasiones", grupo = "Species", ocasion = "Semana",
                      var_x = names(iris)[1:4], prep_x = "parcial", ejes = 2, eje_h = "1", eje_v = "2")
    expect_s3_class(resultado(), "statislab")
    expect_match(output$sintaxis, "statis_canonico(", fixed = TRUE)
  })
})

test_that("registro, Fundamentos y ejemplo en el menú", {
  a <- analisis_statis_canonico()
  expect_true(a$listo)
  expect_s3_class(teoria_ui("statis_canonico"), "shiny.tag")
  expect_true("cacao" %in% opciones_ejemplos("K-tablas"))
  ids <- vapply(registro_analisis(), `[[`, "", "id")
  expect_true("statis_canonico" %in% ids)
})
