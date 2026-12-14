# STATIS DUAL Canónico (Vallejo, Vicente, Galindo et al., 2008, Rev. Colomb. Estad. 31, 321-340).
# Se valida con las ecuaciones del artículo, con el análisis canónico de poblaciones
# (al que se reduce con ocasiones iguales) y con el script de Marlon en la base de cacao.

VARS_PANEL <- c("ln_Superficie_cosechada", "ln_Produccion", "Rendimiento_t_ha")

cacao_dual <- function(...) {
  statis_dual_canonico(ejemplo_statis("cacao_panel"), VARS_PANEL, "Anio", "Region", ...)
}

iris_semanas <- function() {
  set.seed(11)
  do.call(rbind, lapply(1:3, function(k) {
    d <- iris
    d[1:4] <- d[1:4] + matrix(stats::rnorm(600, sd = 0.2), 150)
    d$Sepal.Length <- d$Sepal.Length + 0.4 * k * (d$Species == "setosa")   # la setosa cambia con el tiempo
    d$Semana <- paste0("S", k)
    d
  }))
}

test_that("con ocasiones iguales es el análisis canónico de poblaciones (MASS::lda)", {
  X <- as.matrix(iris[1:4])
  m <- motor_statis_dual_canonico(list(A = X, B = X), list(iris$Species, iris$Species))
  lda <- MASS::lda(Species ~ ., iris)
  expect_equal(m$r, 2L)                                    # G − 1 ejes
  expect_equal(m$Lambda[1] / m$Lambda[2], lda$svd[1]^2 / lda$svd[2]^2, tolerance = 1e-8)
  # Las direcciones canónicas coinciden con las de lda (salvo escala y signo)
  cosenos <- abs(diag(cor(X %*% m$coef[, 1:2], X %*% lda$scaling)))
  expect_equal(cosenos, c(1, 1), tolerance = 1e-8)
  expect_equal(unname(m$RV), matrix(1, 2, 2), tolerance = 1e-12)
})

test_that("interestructura, compromiso y biplot cumplen las ecuaciones del artículo", {
  res <- statis_dual_canonico(iris_semanas(), names(iris)[1:4], "Semana", "Species", ejes = 3)
  m <- res$motor
  expect_lt(res$control[["reconstruccion"]], 1e-10)     # ec. (10)
  expect_lt(res$control[["baricentro"]], 1e-10)         # ec. (7)
  expect_lt(res$control[["ec9"]], 1e-10)                # ec. (9)
  # Al cambiar las medias entre semanas hay más de G − 1 ejes
  expect_gt(m$r, 2L)
  # RV con tr(M_f R_k M_f R_k'), a mano
  Mf <- solve(m$S); R <- lapply(m$estudios, `[[`, "R")
  hs <- function(a, b) sum(diag(Mf %*% a %*% Mf %*% b))
  expect_equal(res$interestructura$X$RV[1, 3], hs(R[[1]], R[[3]]) / sqrt(hs(R[[1]], R[[1]]) * hs(R[[3]], R[[3]])),
               tolerance = 1e-12)
  # S = media de las S_k; α ∝ primer vector propio de RV; R_c = Σ α_k R_k/||R_k||
  expect_equal(unname(m$S), unname(Reduce(`+`, lapply(m$estudios, `[[`, "S")) / 3), tolerance = 1e-12)
  l1 <- abs(eigen(m$RV)$vectors[, 1])
  expect_equal(res$interestructura$X$ocasiones$`Peso (suma 1)`, l1 / sum(l1), tolerance = 1e-10)
  Rc <- Reduce(`+`, Map(function(r, a) a * r / sqrt(hs(r, r)), R, m$alfa))
  expect_equal(unname(m$Rc), unname(Rc), tolerance = 1e-10)
  # R_c = B^c B^cᵀ y Σ α_k A_kᵀ D A_k = I
  expect_equal(unname(m$Bc %*% t(m$Bc)), unname(m$Rc), tolerance = 1e-10)
  D <- diag(m$tam)
  ADA <- Reduce(`+`, Map(function(a, al) al * t(a) %*% D %*% a, m$Ak, m$alfa))
  expect_equal(unname(ADA), diag(m$r), tolerance = 1e-8)
  # Calidades en [0, 100] y la global es la inercia del plano
  cal <- res$calidad
  expect_true(all(cal$medias$`Plano (%)` <= 100 + 1e-9 & cal$medias$`Plano (%)` >= 0))
  expect_equal(cal$global, sum(res$inercia[[3]][1:2]), tolerance = 1e-10)
})

test_that("la escala de las variables no cambia la parte canónica", {
  d <- iris_semanas()
  a <- statis_dual_canonico(d, names(iris)[1:4], "Semana", "Species", preparacion = "global")
  b <- statis_dual_canonico(d, names(iris)[1:4], "Semana", "Species", preparacion = "centrar")
  expect_equal(a$motor$Lambda, b$motor$Lambda, tolerance = 1e-10)
  expect_equal(a$interestructura$X$RV, b$interestructura$X$RV, tolerance = 1e-12)
  expect_equal(abs(a$motor$Ak[[2]]), abs(b$motor$Ak[[2]]), tolerance = 1e-8)
  # Consenso: pesos que suman 1 y mismas ecuaciones
  c <- statis_dual_canonico(d, names(iris)[1:4], "Semana", "Species", metrica = "consenso")
  expect_equal(sum(c$motor$beta), 1)
  expect_lt(max(c$control), 1e-9)
  expect_true("Pesos del consenso de la métrica" %in% names(c$tablas))
})

test_that("cacao de Marlon: coincide con su script (ejercicio 2)", {
  res <- cacao_dual()
  m <- res$motor
  expect_equal(m$niveles_tabla, c("2023", "2024"))
  expect_equal(unname(m$tam), c(5, 7, 7))
  # Su núcleo: estandarización global, centrado por año, W = media de las covarianzas dentro
  datos <- ejemplo_statis("cacao_panel")
  Z <- scale(as.matrix(datos[VARS_PANEL]))
  reg <- c("Amazonia", "Costa", "Sierra")
  partes <- lapply(c(2023, 2024), function(a) {
    x <- Z[datos$Anio == a, ]; x <- sweep(x, 2, colMeans(x)); g <- factor(datos$Region[datos$Anio == a], reg)
    med <- rowsum(x, g) / as.numeric(table(g))
    w <- Reduce(`+`, lapply(reg, function(r) crossprod(sweep(x[g == r, , drop = FALSE], 2, med[r, ])))) / (19 - 3)
    list(R = t(med) %*% diag(as.numeric(table(g))) %*% med, W = w)
  })
  W <- (partes[[1]]$W + partes[[2]]$W) / 2; M <- solve(W)
  S <- outer(1:2, 1:2, Vectorize(function(i, j) sum(diag(M %*% partes[[i]]$R %*% M %*% partes[[j]]$R))))
  expect_equal(res$interestructura$X$RV[1, 2], S[1, 2] / sqrt(S[1, 1] * S[2, 2]), tolerance = 1e-10)
  beta <- c(0.5, 0.5)
  Rc <- beta[1] * partes[[1]]$R / sqrt(S[1, 1]) + beta[2] * partes[[2]]$R / sqrt(S[2, 2])
  e <- eigen(W, symmetric = TRUE)
  Wmh <- e$vectors %*% diag(1 / sqrt(e$values)) %*% t(e$vectors)
  lam <- eigen(Wmh %*% Rc %*% Wmh, symmetric = TRUE)$values
  expect_equal(res$inercia[[3]], 100 * lam / sum(lam), tolerance = 1e-8)
  expect_equal(m$r, 3L)                                    # min(J, K(G − 1)) = 3, no G − 1 = 2
  expect_lt(max(res$control), 1e-10)
  # Las dos variables de cantidad son las que más separan a las regiones en el eje 1
  expect_equal(rownames(m$Bc)[order(-abs(m$Bc[, 1]))][3], "Rendimiento_t_ha")
  expect_true(all(c("Variables compromiso", "Medias de los grupos en cada ocasión",
                    "Calidad de las trayectorias de los grupos") %in% names(res$tablas)))
})

test_that("errores claros y lectura, gráficos y sintaxis", {
  d <- iris_semanas()
  expect_error(statis_dual_canonico(d, names(iris)[1:4], "Semana", "Semana"), "distintas")
  d2 <- d[!(d$Semana == "S2" & seq_len(nrow(d)) %% 50 == 1), ]
  expect_error(statis_dual_canonico(d2, names(iris)[1:4], "Semana", "Species"), "mismo número")
  d3 <- d; d3$Petal.Sum <- d3$Petal.Length + d3$Petal.Width
  expect_error(statis_dual_canonico(d3, c(names(iris)[1:4], "Petal.Sum"), "Semana", "Species"), "redundantes")
  res <- cacao_dual()
  expect_true(length(lectura_statis_dual_canonico(res)) > 5)
  expect_s3_class(grafico_biplot_dual_canonico(res), "ggplot")
  expect_s3_class(grafico_biplot_dual_canonico(res, mostrar = "variables"), "ggplot")
  expect_s3_class(grafico_trayectorias(res, tipo = "variables"), "ggplot")
  expect_s3_class(grafico_biplot_dual_canonico(voltear_resultado(res, 1), destacados = "Costa"), "ggplot")
  sx <- sintaxis_statis_dual_canonico(res, list(tipo = "ejemplo", nombre = "cacao_panel"))
  expect_match(sx, "statis_dual_canonico\\(")
  bgl <- BGL_Create(res)
  expect_s3_class(BGL_Plot(bgl, "biplot"), "ggplot")
})

test_that("la pantalla calcula con el ejemplo del panel de cacao", {
  d <- list(df = ejemplo_statis("cacao_panel"), origen = list(tipo = "ejemplo", nombre = "cacao_panel"),
            etiqueta = "cacao_panel", carga = 1L, nominales = BLOQUES_EJEMPLO$cacao_panel$nominales)
  shiny::testServer(mod_statis_dual_canonico_server, args = list(datos = shiny::reactive(d)), {
    session$setInputs(grupo = "Region", ocasion = "Anio", var_x = VARS_PANEL, prep_x = "global",
                      metrica = "media", normalizar = TRUE, ejes = 2, eje_h = "1", eje_v = "2",
                      tray_que = "individuos.X")
    r <- resultado()
    expect_s3_class(r, "statislab")
    expect_equal(r$metodo, "statis_dual_canonico")
    expect_match(output$sintaxis, "statis_dual_canonico(", fixed = TRUE)
  })
  expect_s3_class(teoria_ui("statis_dual_canonico"), "shiny.tag")
  expect_true("cacao_panel" %in% opciones_ejemplos("K-tablas"))
  expect_true(any(vapply(registro_analisis(), function(a) identical(a$id, "statis_dual_canonico") && isTRUE(a$listo), TRUE)))
})
