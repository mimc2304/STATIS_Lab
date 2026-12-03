# Meta-Biplot (Martín-Rodríguez et al., 2002), validado con MultBiplot en prodelec
# (comparando variables, JK, cada año estandarizado, k = 2)

datos_prodelec <- function() ejemplo_statis("prodelec")

test_that("planos de cada ocasión", {
  cubo <- metabi_armar_cubo(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  expect_equal(dim(cubo), c(11L, 4L, 5L))
  planos <- metabi_planos(cubo)
  expect_equal(unname(round(planos$inercia_k, 1)), c(79.4, 78.5, 81.8, 74.2, 71.7))
  expect_equal(unname(round(planos$valores_singulares["2006", ], 4)), c(4.3303, 3.6070, 2.6099, 1.1945))
  expect_equal(unname(colMeans(planos$tablas_transformadas[, , "2006"])), rep(0, 4), tolerance = 1e-12)
})

test_that("consenso, similitud y variabilidad coinciden con MultBiplot (JK)", {
  cubo <- metabi_armar_cubo(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  planos <- metabi_planos(cubo)
  consenso <- metabi_consenso(planos, "columnas", "JK")
  expect_equal(round(consenso$valores_propios, 4), c(4.9948, 4.7738, 0.2274, 0.0041))
  similitud <- metabi_similitud(planos, consenso)
  expect_equal(round(similitud$similitud_global, 4), 0.9769)
  # Con JK el promedio de C es el atajo del artículo
  expect_equal(similitud$similitud_global, sum(consenso$valores_propios[1:2]) / 10, tolerance = 1e-12)
  expect_equal(unname(round(similitud$matriz_C["2010", ], 4)), c(0.9984, 0.8205))
  expect_true(all(similitud$matriz_C >= 0 & similitud$matriz_C <= 1 + 1e-12))
  variabilidad <- metabi_variabilidad(planos, consenso)
  expect_equal(unname(round(variabilidad$variabilidad_acumulada[, 2], 1)), c(79.1, 78.1, 81.1, 74.2, 69.2))
  expect_equal(unname(round(variabilidad$contribuciones[c("Cc", "RE"), 1])), c(601, 556))
  expect_equal(unname(round(variabilidad$contribuciones["H", 2])), 899)
})

test_that("con GH el consenso lleva D y la similitud sigue entre 0 y 1", {
  cubo <- metabi_armar_cubo(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  planos <- metabi_planos(cubo)
  similitud <- metabi_similitud(planos, metabi_consenso(planos, "columnas", "GH"))
  expect_equal(round(similitud$similitud_global, 4), 0.9768)
  expect_equal(unname(round(similitud$matriz_C["2010", ], 4)), c(0.8605, 0.9496))
  expect_equal(round(metabi_similitud(planos, metabi_consenso(planos, "filas", "GH"))$similitud_global, 4), 0.9684)
  expect_equal(round(metabi_similitud(planos, metabi_consenso(planos, "filas", "JK"))$similitud_global, 4), 0.9683)
  expect_error(metabi_consenso(planos, "columnas", "HJ"), "Particion no reconocida")
})

test_that("trayectorias: individuos con X B y variables como las dibuja MultBiplot", {
  cubo <- metabi_armar_cubo(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  planos <- metabi_planos(cubo)
  consenso <- metabi_consenso(planos)
  tr <- metabi_trayectorias(planos, consenso)
  a2006 <- abs(tr$trayectorias_individuos["A", , "2006"])
  expect_equal(unname(round(a2006, 3)), c(1.462, 0.992))
  # Variables: 2p (A'A)^-1 A_t' X_t; sin escalado = coordenadas de MultBiplot sin "Optimal sc."
  expect_equal(unname(round(abs(tr$trayectorias_variables["Cc", , "2007"]), 3)), c(0.956, 0.518))
})

test_that("las trayectorias de las variables coinciden con las coordenadas de MultBiplot", {
  d <- datos_prodelec()
  # Coordenadas leídas con el cursor de MultBiplot 23.0102 (prodelec, estandarizar por año, JK)
  punto <- function(variables, k, escalado, variable, ocasion) {
    res <- calcular_metabiplot(d, "var", variables, "year", k = k)
    g <- grafico_metabiplot(res, escalado_optimo = escalado)
    s <- if (escalado) as.numeric(sub(",", ".", sub(".*÷ ([0-9,]+) .*", "\\1", g$labels$caption))) else 1
    abs(res$motor$trayectorias$trayectorias_variables[variable, 1:2, ocasion]) * s
  }
  v4 <- c("H", "NCF", "Cc", "RE")
  # 4 variables, k = 2, con "Optimal sc."
  expect_equal(unname(round(punto(v4, 2, TRUE, "Cc", "2007"), 3)), c(1.467, 0.794))
  expect_equal(unname(round(punto(v4, 2, TRUE, "Cc", "2010"), 3)), c(1.385, 0.697))
  expect_equal(unname(round(punto(v4, 2, TRUE, "NCF", "2008"), 3)), c(1.176, 1.064))
  # 3 variables, k = 2, con y sin "Optimal sc."
  expect_equal(unname(round(punto(c("H", "NCF", "RE"), 2, TRUE, "NCF", "2010"), 3)), c(0.662, 1.213))
  expect_equal(unname(round(punto(c("H", "NCF", "RE"), 2, FALSE, "NCF", "2010"), 3)), c(0.482, 0.884))
  # 4 variables, k = 3, sin "Optimal sc."
  expect_equal(unname(round(punto(v4, 3, FALSE, "NCF", "2010"), 3)), c(0.282, 0.720))
})

test_that("escalado óptimo como el «Optimal sc.» de MultBiplot", {
  res <- calcular_metabiplot(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  g <- grafico_metabiplot(res, trayectoria_individuos = FALSE, trayectoria_variables = FALSE)
  expect_match(g$labels$caption, "1,535")
  # Con el escalado, A 2006 queda donde lo dibuja MultBiplot: (0,95; -0,65) salvo el signo
  gt <- grafico_metabiplot(res)
  capas_puntos <- which(vapply(gt$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))
  puntos <- ggplot2::layer_data(gt, utils::tail(capas_puntos, 1))
  a <- res$motor$trayectorias$trayectorias_individuos["A", , "2006"]
  esperado <- a / 1.535
  cerca <- which.min((puntos$x - esperado[1])^2 + (puntos$y - esperado[2])^2)
  expect_equal(unname(round(abs(c(puntos$x[cerca], puntos$y[cerca])), 2)), c(0.95, 0.65))
  # Sin escalado no hay nota y los puntos son las coordenadas de las tablas
  expect_null(grafico_metabiplot(res, escalado_optimo = FALSE)$labels$caption)
  s <- sintaxis_metabiplot(res, list(tipo = "ejemplo", nombre = "prodelec"), escalado_optimo = FALSE)
  expect_true(grepl("escalado_optimo = FALSE", s))
})

test_that("calcular_metabiplot reúne todo en el resultado común", {
  res <- calcular_metabiplot(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  expect_s3_class(res, "statislab")
  expect_equal(res$metodo, "metabiplot")
  expect_true(all(c("Similitud: cos²", "Similitud: ángulos (grados)", "Similitud: por eje y global",
                    "Contribuciones: con los datos (artículo, índice x)", "Trayectorias: individuos",
                    "Trayectorias: variables") %in% names(res$tablas)))
  # Grupos de la pestaña Tablas
  expect_equal(unique(grupo_tabla_metabiplot(names(res$tablas))),
               c("Planos de cada ocasión", "Ejes comunes", "Similitud", "Variabilidad", "Contribuciones",
                 "Calidad por ocasión", "Trayectorias"))
  global <- res$tablas[["Similitud: por eje y global"]]
  expect_equal(round(global$Similitud, 4), c(0.9990, 0.9548, 0.9769))   # índices (iv) y (iii)
  expect_equal(names(res$tablas[["Similitud: cos²"]]), c("Ocasión", "Eje común 1", "Eje común 2"))
  expect_false(is.null(attr(res$tablas[["Similitud: cos²"]], "nota")))
  expect_s3_class(grafico_metabiplot(res), "ggplot")
  expect_s3_class(ggplot2::ggplot_build(grafico_metabiplot(res, "variables")), "ggplot_built")
  expect_true(length(lectura_metabiplot(res)) > 3)
  expect_true(grepl("metabi_consenso", sintaxis_metabiplot(res, list(tipo = "ejemplo", nombre = "prodelec"))))
  # Voltear un eje solo cambia el signo de las coordenadas dibujadas
  v <- voltear_resultado(res, 1)
  expect_equal(v$variables$X[, 1], -res$variables$X[, 1])
  expect_error(calcular_metabiplot(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year", k = 2, ejes = c(1, 3)),
               "entre 1 y k")
})

test_that("las trayectorias de individuos y de variables son opcionales", {
  res <- calcular_metabiplot(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  capas <- function(g) length(g$layers)
  completo <- grafico_metabiplot(res)
  sin_ind <- grafico_metabiplot(res, trayectoria_individuos = FALSE)
  sin_var <- grafico_metabiplot(res, trayectoria_variables = FALSE)
  expect_lt(capas(sin_var), capas(completo))
  expect_s3_class(ggplot2::ggplot_build(sin_ind), "ggplot_built")
  # Sin trayectoria, cada individuo es un punto: el promedio de sus ocasiones
  capas_puntos <- which(vapply(sin_ind$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))
  puntos <- ggplot2::layer_data(sin_ind, utils::tail(capas_puntos, 1))
  expect_equal(nrow(puntos), 11)
  s <- sintaxis_metabiplot(res, list(tipo = "ejemplo", nombre = "prodelec"), trayectoria_variables = FALSE)
  expect_true(grepl("trayectoria_variables = FALSE", s))
  expect_false(grepl("trayectoria_individuos", s))
})

test_that("en la vista dinámica no salen rayas desde el origen", {
  res <- calcular_metabiplot(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  flechas <- puntas_flecha(sin_repel(grafico_metabiplot(res)))
  xy <- do.call(rbind, lapply(flechas, function(f) c(f$x, f$y, f$ax, f$ay)))
  # 4 flechas del consenso + el último tramo de las 11 trayectorias, todas con sus dos extremos
  expect_equal(nrow(xy), 15)
  expect_true(all(stats::complete.cases(xy)))
})

test_that("resaltar atenúa u oculta a los demás", {
  res <- calcular_metabiplot(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  puntos_de <- function(g) {
    capas <- which(vapply(g$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))
    ggplot2::layer_data(g, utils::tail(capas, 1))
  }
  atenuado <- grafico_metabiplot(res, resaltar_individuos = c("CyL", "A"), resaltar_variables = "RE")
  p <- puntos_de(atenuado)
  expect_equal(sum(p$colour == COLOR_FILAS), 10)     # 2 individuos × 5 años
  expect_equal(sum(p$colour == COLOR_ATENUADO), 45)
  oculto <- grafico_metabiplot(res, resaltar_individuos = c("CyL", "A"), no_resaltados = "ocultar")
  expect_equal(nrow(puntos_de(oculto)), 10)
  # Sin trayectoria de individuos, el resaltado se aplica a sus puntos promedio
  promedio <- puntos_de(grafico_metabiplot(res, trayectoria_individuos = FALSE, resaltar_individuos = "CyL"))
  expect_equal(sum(promedio$colour == COLOR_FILAS), 1)
  s <- sintaxis_metabiplot(res, list(tipo = "ejemplo", nombre = "prodelec"),
                           resaltar_individuos = c("CyL", "A"), no_resaltados = "ocultar")
  expect_true(grepl("resaltar_individuos = c\\(\"CyL\", \"A\"\\)", s))
  expect_true(grepl("no_resaltados = \"ocultar\"", s))
  expect_error(grafico_metabiplot(res, no_resaltados = "borrar"), "atenuar")
})

test_that("colores: general, propios de algunos y de los nombres", {
  res <- calcular_metabiplot(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  capas_de <- function(g, geom) which(vapply(g$layers, function(l) inherits(l$geom, geom), logical(1)))
  g <- grafico_metabiplot(res, color_individuos = "#000000", colores_individuos = c(CyL = "#e34948"),
                          color_variables = "#00aa00", colores_variables = c(RE = "#123456"),
                          color_nombres_variables = "#999999")
  p <- ggplot2::layer_data(g, utils::tail(capas_de(g, "GeomPoint"), 1))
  expect_equal(sum(p$colour == "#e34948"), 5)        # CyL en sus 5 años
  expect_equal(sum(p$colour == "#000000"), 50)       # los otros 10 individuos
  f <- ggplot2::layer_data(g, capas_de(g, "GeomSegment")[1])   # flechas del consenso
  expect_setequal(f$colour, c("#00aa00", "#123456"))
  # Por defecto, el dibujo no cambia: los colores del grupo
  p0 <- ggplot2::layer_data(grafico_metabiplot(res), utils::tail(capas_de(grafico_metabiplot(res), "GeomPoint"), 1))
  expect_true(all(p0$colour == COLOR_FILAS))
  # Resaltar sigue mandando sobre los colores propios
  r <- grafico_metabiplot(res, colores_individuos = c(CyL = "#e34948"), resaltar_individuos = "A")
  pr <- ggplot2::layer_data(r, utils::tail(capas_de(r, "GeomPoint"), 1))
  expect_equal(sum(pr$colour == "#e34948"), 0)
  s <- sintaxis_metabiplot(res, list(tipo = "ejemplo", nombre = "prodelec"),
                           color_individuos = COLOR_FILAS, colores_individuos = c(CyL = "#e34948"),
                           color_nombres_variables = "#999999")
  expect_true(grepl("colores_individuos = c\\(\"CyL\" = \"#e34948\"\\)", s))
  expect_true(grepl("color_nombres_variables = \"#999999\"", s))
  expect_false(grepl("color_individuos =", s))
})

test_that("tablas como MultBiplot: valores propios, calidades y biplot de cada ocasión", {
  res <- calcular_metabiplot(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  # Valores propios del consenso: ya no son tabla (con JK repiten el índice iv), pero el cálculo sigue = MultBiplot
  expect_null(res$tablas[["Ejes comunes: valores propios"]])
  vp <- res$motor$consenso$valores_propios
  expect_equal(round(vp[1:2], 3), c(4.995, 4.774))
  expect_equal(round(100 * vp[1:2] / sum(vp), 3), c(49.948, 47.738))
  # "Goodness of fit of the variables" de MultBiplot: ya no es tabla (casi 100 % para todas), pero F5 la calcula
  expect_null(res$tablas[["Contribuciones: reparto en el consenso (MultBiplot)"]])
  cv <- res$motor$variabilidad$calidad_consenso
  expect_equal(unname(round(cv["NCF", ], 3)), c(60.193, 39.187))
  expect_equal(unname(round(sum(cv["H", ]), 3)), 99.977)
  # "Goodness of fit of the individuals" de MultBiplot
  ci <- res$tablas[["Calidad por ocasión"]]
  fila <- function(o, i) unlist(ci[ci$Ocasión == o & ci$Individuo == i, 3:4])
  expect_equal(unname(round(fila("2006", "A"), 3)), c(42.554, 19.596))
  expect_equal(unname(round(fila("2010", "ClM"), 3)), c(0.107, 0.100))
  # "Separate Biplots" de MultBiplot (signo de cada eje arbitrario)
  b <- biplot_ocasion_metabiplot(res, "2006")
  expect_equal(round(b[["Valores singulares y variabilidad explicada"]]$`Valor singular`[1:2], 3), c(4.330, 3.607))
  expect_equal(unname(round(abs(unlist(b[["Coordenadas de los individuos"]][1, 2:3])), 3)), c(1.337, 1.084))
  expect_equal(unname(round(abs(unlist(b[["Coordenadas de las variables"]][1, 2:3])), 3)), c(0.670, 0.237))
  expect_equal(unname(round(unlist(b[["Contribuciones relativas del factor a los individuos (%)"]][1, 2:3]), 3)),
               c(35.611, 23.374))
  expect_equal(unname(round(unlist(b[["Contribuciones relativas del factor a las variables (%)"]][1, 2:3]), 3)),
               c(84.114, 7.284))
})

test_that("el filtro por calidad quita del dibujo lo que no llega", {
  res <- calcular_metabiplot(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year")
  b <- bajo_calidad_metabiplot(res, c(1, 2), 50, 60)
  expect_setequal(b$individuos, c("Ar", "ClM", "Cat"))
  expect_equal(b$variables, "NCF")
  expect_length(unlist(bajo_calidad_metabiplot(res, c(1, 2), 0, 0)), 0)
  g <- grafico_metabiplot(res, quitar_individuos = b$individuos, quitar_variables = b$variables)
  capas <- which(vapply(g$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))
  expect_equal(nrow(ggplot2::layer_data(g, utils::tail(capas, 1))), 8 * 5)
  s <- sintaxis_metabiplot(res, list(tipo = "ejemplo", nombre = "prodelec"), quitar_variables = "NCF")
  expect_true(grepl("quitar_variables = \"NCF\"", s))
})

test_that("individuos ausentes o distintos por ocasión; celdas vacías no", {
  d <- datos_prodelec()
  v <- c("H", "NCF", "Cc", "RE")
  capas_de <- function(g, geom) sum(vapply(g$layers, function(l) inherits(l$geom, geom), logical(1)))
  # Un individuo que falta en una ocasión: se calcula con los presentes y no hay trayectorias
  sin_a <- d[!(d$var == "A" & d$year == 2008), ]
  res <- calcular_metabiplot(sin_a, "var", v, "year")
  expect_equal(sum(stats::complete.cases(res$motor$planos$tablas_transformadas[, , "2008"])), 10)
  expect_false(anyNA(res$motor$consenso$ejes_comunes))
  expect_false(anyNA(res$tablas[["Trayectorias: individuos"]]))
  expect_equal(nrow(res$tablas[["Trayectorias: individuos"]]), 54)
  g <- grafico_metabiplot(res)
  expect_s3_class(ggplot2::ggplot_build(g), "ggplot_built")
  expect_equal(capas_de(g, "GeomPath"), 1)            # solo las trayectorias punteadas de las variables
  expect_true(any(grepl("sin trayectorias", lectura_metabiplot(res))))
  expect_s3_class(ggplot2::ggplot_build(grafico_metabiplot(res, trayectoria_individuos = FALSE)), "ggplot_built")
  expect_length(biplot_ocasion_metabiplot(res, "2008"), 5)
  # Con todos presentes sí hay trayectorias de individuos
  expect_equal(capas_de(grafico_metabiplot(calcular_metabiplot(d, "var", v, "year")), "GeomPath"), 2)
  # Individuos distintos en cada ocasión (otro nombre cada año): solo puntos
  distintos <- d
  distintos$var <- paste0(distintos$var, distintos$year)
  res_d <- calcular_metabiplot(distintos, "var", v, "year")
  expect_equal(round(res_d$motor$similitud$similitud_global, 4), 0.9769)   # el consenso no cambia
  expect_s3_class(ggplot2::ggplot_build(grafico_metabiplot(res_d)), "ggplot_built")
  # Celda vacía: no se calcula nada
  vacia <- d
  vacia$H[vacia$var == "A" & vacia$year == 2006] <- NA
  expect_error(calcular_metabiplot(vacia, "var", v, "year"), "celdas vacías en: A \\(2006\\)")
  # Comparando individuos tienen que estar todos en todas las ocasiones
  expect_error(calcular_metabiplot(sin_a, "var", v, "year", lado = "filas"), "mismos individuos")
})

test_that("comparando individuos y con otros centrados también funciona", {
  res <- calcular_metabiplot(datos_prodelec(), "var", c("H", "NCF", "Cc", "RE"), "year",
                             lado = "filas", particion = "GH", centrado = "tester", escalado = "no")
  expect_equal(res$llamada$lado, "filas")
  expect_s3_class(ggplot2::ggplot_build(grafico_metabiplot(res)), "ggplot_built")
  expect_equal(nrow(res$filas$X), 11)
})

test_that("el Meta-Biplot está registrado en K-tablas", {
  a <- analisis_metabiplot()
  expect_equal(a$id, "metabiplot")
  expect_true(isTRUE(a$listo))
  expect_true(!is.null(teoria_metodo("metabiplot")$titulo))
})
