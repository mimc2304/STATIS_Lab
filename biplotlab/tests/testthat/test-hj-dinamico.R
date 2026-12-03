# HJ Dinámico: debe dar lo mismo que la tesis de Egido (2015), cap. 3, con los
# datos de energía eléctrica (prodelec de dynBiplotGUI): HJ-Biplot, 2010 de
# referencia, centrado y estandarizado con la media y la desviación de 2010.

# Líneas de una llamada de la Sintaxis R, desde la que empieza con `inicio` hasta la que cierra
bloque_r <- function(codigo, inicio) {
  i <- grep(inicio, codigo)[1]
  j <- i
  while (!grepl("\\)$", codigo[j])) j <- j + 1
  codigo[i:j]
}

# Capa de los puntos de la referencia (los puntos grandes, tamaño 2)
puntos_referencia <- function(p) {
  d <- ggplot2::ggplot_build(p)$data
  es <- vapply(d, function(x) !is.null(x$size) && !"label" %in% names(x) && nrow(x) > 0 && all(x$size == 2), TRUE)
  d[[which(es)[1]]]
}

# Colores con que se dibujó cada capa (para comparar gráficos)
colores_capas <- function(p) lapply(ggplot2::ggplot_build(p)$data, function(d) d$colour)

prodelec_hj <- function(...) {
  b <- BLOQUES_EJEMPLO$prodelec
  calcular_hj_dinamico(ejemplo_statis("prodelec"), b$individuo, b$x, b$ocasion, "2010", ...)
}

test_that("la base de ejemplo es la de la tesis", {
  d <- ejemplo_statis("prodelec")
  expect_equal(names(d), c("var", "H", "NCF", "Cc", "RE", "year"))   # sin reg (no se usa)
  expect_equal(nrow(d), 55)
  expect_equal(sort(unique(d$year)), 2006:2010)
  expect_equal(d$H[d$var == "A" & d$year == 2010], 1560)
  expect_equal(ejemplo_biplot("prodelec"), d)
})

test_that("inercia y marcadores de la referencia iguales a la tesis (Fig. 3-13)", {
  res <- prodelec_hj()
  expect_equal(res$inercia$`% Inercia`, c(38.27, 33.39, 23.83, 4.50), tolerance = 1e-3)
  expect_equal(res$motor$ref$valores_singulares, c(3.9125, 3.6548, 3.0876, 1.3422), tolerance = 1e-4)
  expect_equal(unname(res$filas$X["A", 1:2]), c(-1.638, -1.432), tolerance = 1e-3)
  expect_equal(unname(res$filas$X["CyL", 1:2]), c(2.405, -1.210), tolerance = 1e-3)
  expect_equal(unname(res$variables$X["H", 1:2]), c(2.848, -1.031), tolerance = 1e-3)
  expect_equal(unname(res$variables$X["RE", 1:2]), c(0.308, -2.967), tolerance = 1e-3)
})

test_that("la referencia proyectada cae sobre sí misma y 2006 se coloca como en la tesis", {
  res <- prodelec_hj()
  m <- res$motor
  expect_equal(unname(m$proy_ind[, , "2010"]), unname(m$ref$J), tolerance = 1e-10)
  expect_equal(unname(m$proy_var[, , "2010"]), unname(m$ref$H), tolerance = 1e-10)
  expect_equal(unname(m$proy_ind["A", 1:2, "2006"]), c(-2.5436, -0.0722), tolerance = 1e-4)
  expect_equal(unname(m$proy_ind["CyL", 1:2, "2006"]), c(1.4641, 1.0229), tolerance = 1e-4)
  expect_equal(unname(m$proy_var["H", 1:2, "2006"]), c(1.7055, -0.6873), tolerance = 1e-4)
  expect_equal(unname(m$proy_var["Cc", 1:2, "2006"]), c(-3.390, -1.983), tolerance = 1e-3)
  tr <- res$trayectorias$X
  expect_equal(nrow(tr), 55)
  expect_equal(unlist(tr[tr$Individuo == "A" & tr$Ocasión == "2006", c("Eje 1", "Eje 2")], use.names = FALSE),
               c(-2.5436, -0.0722), tolerance = 1e-4)
})

test_that("R² y F de las Tablas 3-11 y 3-12", {
  b <- prodelec_hj()$tablas$`Bondad de ajuste de las variables`
  fila <- function(oc, v) b[b$Ocasión == oc & b$Variable == v, ]
  expect_equal(fila("2006", "H")$`R²`, 0.8994, tolerance = 1e-3)
  expect_equal(fila("2006", "H")$F, 35.76, tolerance = 1e-3)
  expect_equal(fila("2006", "H")$`p-valor`, 1.02e-4, tolerance = 1e-2)
  expect_equal(fila("2006", "Cc")$`R²`, 0.7648, tolerance = 1e-3)
  expect_equal(fila("2006", "Cc")$F, 13.01, tolerance = 1e-3)
  expect_equal(fila("2010", "H")$`R²`, 0.9173, tolerance = 1e-3)
  expect_equal(fila("2010", "Cc")$F, 23.95, tolerance = 1e-3)
  expect_true(all(b$`p-valor`[b$Variable == "NCF"] > 0.05))
})

test_that("GH y JK", {
  gh <- prodelec_hj(particion = "GH")$motor
  expect_equal(unname(gh$proy_ind["A", 1:2, "2006"]), c(-0.6501, -0.0197), tolerance = 1e-3)
  jk <- prodelec_hj(particion = "JK")$motor
  hj <- prodelec_hj()$motor
  expect_equal(jk$proy_ind, hj$proy_ind, tolerance = 1e-10)
})

test_that("no se aceptan datos faltantes: el cubo debe estar completo", {
  d <- ejemplo_statis("prodelec")
  v <- c("H", "NCF", "Cc", "RE")
  # Un individuo que no está en una ocasión
  sin_a <- d[!(d$var == "A" & d$year == 2006), ]
  expect_error(calcular_hj_dinamico(sin_a, "var", v, "year", "2010"), "datos faltantes en: A (2006)", fixed = TRUE)
  # Un solo valor vacío
  hueco <- d
  hueco$RE[hueco$var == "CyL" & hueco$year == 2008] <- NA
  expect_error(calcular_hj_dinamico(hueco, "var", v, "year", "2010"), "datos faltantes en: CyL (2008)", fixed = TRUE)
})

test_that("mensajes claros", {
  d <- ejemplo_statis("prodelec")
  expect_error(calcular_hj_dinamico(d, NULL, c("H", "NCF"), "year"), "columna de los individuos")
  expect_error(calcular_hj_dinamico(d, "year", c("H", "NCF"), "year"), "columnas distintas")
  expect_error(prodelec_hj(ejes = c(1, 5)), "dos ejes distintos")
  # sin referencia se usa la última ocasión
  expect_equal(calcular_hj_dinamico(d, "var", c("H", "NCF", "Cc", "RE"), "year")$llamada$referencia, "2010")
})

test_that("gráfico, volteo, lectura y Sintaxis R", {
  res <- prodelec_hj()
  for (mostrar in c("ambos", "individuos", "variables")) {
    for (nf in c("ocultar", "atenuar")) expect_s3_class(grafico_hj_dinamico(res, mostrar, nf), "ggplot")
  }
  v <- voltear_resultado(res, 1)
  m <- hj_dinamico_voltear(v$motor, v$volteados)
  expect_equal(m$proy_ind[, 1, ], -res$motor$proy_ind[, 1, ])
  expect_equal(m$ref$H[, 2], res$motor$ref$H[, 2])
  expect_s3_class(grafico_hj_dinamico(v), "ggplot")

  frases <- lectura_hj_dinamico(res)
  expect_match(frases[2], "71,66 %", fixed = TRUE)
  expect_true(any(grepl("NCF no alcanza", frases, fixed = TRUE)))

  txt <- sintaxis_hj_dinamico(res, list(tipo = "ejemplo", nombre = "prodelec"))
  codigo <- sub("^library\\(biplotlab\\)$", "", strsplit(txt, "\n")[[1]])
  e <- new.env()
  eval(parse(text = codigo), envir = e)
  expect_equal(e$bondad, res$motor$bondad)
  expect_equal(e$res$tablas, res$tablas)
  expect_s3_class(eval(parse(text = bloque_r(codigo, "^hjdinam_grafico")), envir = e), "ggplot")
  expect_s3_class(eval(parse(text = bloque_r(codigo, "^grafico_hj_dinamico")), envir = e), "ggplot")
  # Con un eje volteado en la app, la sintaxis voltea igual
  txt_v <- sintaxis_hj_dinamico(voltear_resultado(res, 2), list(tipo = "ejemplo", nombre = "prodelec"))
  expect_match(txt_v, "res <- voltear_resultado(res, 2)", fixed = TRUE)
  ev <- new.env()
  eval(parse(text = sub("^library\\(biplotlab\\)$", "", strsplit(txt_v, "\n")[[1]])), envir = ev)
  expect_equal(ev$res$variables$X[, 2], -res$variables$X[, 2])
})

test_that("con un archivo, la ocasión y los individuos los elige la persona", {
  # Leída como archivo, var es la primera nominal: antes quedaba como ocasión y
  # desaparecía de la lista de individuos
  ruta <- system.file("extdata", "prodelec.csv", package = "biplotlab")
  if (!nzchar(ruta)) ruta <- test_path("../../inst/extdata/prodelec.csv")
  df <- suppressWarnings(leer_datos(ruta, nombres_filas = TRUE))
  d <- list(df = df, nominales = detectar_nominales(df))
  sin_ocasion <- hj_dinamico_individuos(d, "")
  expect_equal(sin_ocasion$elegida, "")
  expect_true(all(c("var", "year") %in% sin_ocasion$opciones))
  ind <- hj_dinamico_individuos(d, "year")
  expect_true("var" %in% ind$opciones)
  expect_false("year" %in% ind$opciones)
  expect_equal(ind$elegida, "")
  # Lo que la persona ya eligió se respeta, salvo que pase a ser la ocasión
  expect_equal(hj_dinamico_individuos(d, "year", actual = "var")$elegida, "var")
  expect_equal(hj_dinamico_individuos(d, "var", actual = "var")$elegida, "")
  expect_true("year" %in% hj_dinamico_individuos(d, "var")$opciones)
})

test_that("colores y resaltados del gráfico", {
  res <- prodelec_hj()
  m <- res$motor
  # Por defecto, los colores del sello del grupo
  base <- unlist(colores_capas(grafico_hj_dinamico(res)))
  expect_true(all(c(COLOR_FILAS, COLOR_VECTOR) %in% base))
  # Un color propio para CyL: su punto de 2010 cambia, el de A no
  p <- grafico_hj_dinamico(res, colores_individuos = c(CyL = "#e34948"))
  puntos <- puntos_referencia(p)
  expect_equal(puntos$colour[which.max(puntos$x)], "#e34948")          # CyL es el de mayor eje 1
  expect_equal(sum(puntos$colour == COLOR_FILAS), 10)
  # Resaltar: los demás en gris; con «ocultar» no se dibujan
  p <- grafico_hj_dinamico(res, resaltar_individuos = "CyL", resaltar_variables = "H")
  puntos <- ggplot2::ggplot_build(p)$data
  expect_true(any(unlist(lapply(puntos, `[[`, "colour")) == COLOR_ATENUADO))
  p <- grafico_hj_dinamico(res, mostrar = "individuos", resaltar_individuos = c("CyL", "A"), no_resaltados = "ocultar")
  expect_equal(nrow(puntos_referencia(p)), 2)
  expect_error(grafico_hj_dinamico(res, no_resaltados = "borrar"), "atenuar u ocultar")
})

test_that("la Sintaxis R escribe solo los colores que cambian y reproduce el gráfico", {
  res <- prodelec_hj()
  origen <- list(tipo = "ejemplo", nombre = "prodelec")
  defecto <- dibujo_hjd_defecto()
  expect_length(argumentos_dibujo_hjd(defecto), 0)
  dib <- utils::modifyList(defecto, list(colores_individuos = c(A = "#1baf7a", CyL = "#e34948"),
                                         resaltar_variables = c("H", "Cc"), no_resaltados = "ocultar"))
  dib["color_nombres_variables"] <- list(NULL)     # nombres del color de su flecha
  a <- argumentos_dibujo_hjd(dib)
  expect_equal(a, c("colores_individuos = c(\"A\" = \"#1baf7a\", \"CyL\" = \"#e34948\")",
                    "color_nombres_variables = NULL",
                    "resaltar_variables = c(\"H\", \"Cc\")", "no_resaltados = \"ocultar\""))
  txt <- sintaxis_hj_dinamico(res, origen, dibujo = dib)
  codigo <- sub("^library\\(biplotlab\\)$", "", strsplit(txt, "\n")[[1]])
  e <- new.env()
  eval(parse(text = codigo), envir = e)
  esperado <- do.call(grafico_hj_dinamico, c(list(res), dib))
  expect_equal(colores_capas(eval(parse(text = bloque_r(codigo, "^grafico_hj_dinamico")), envir = e)),
               colores_capas(esperado))
  expect_equal(colores_capas(eval(parse(text = bloque_r(codigo, "^hjdinam_grafico")), envir = e)),
               colores_capas(esperado))
})

test_that("la pantalla pasa los colores y resaltados al gráfico", {
  d <- list(df = ejemplo_biplot("prodelec"), origen = list(tipo = "ejemplo", nombre = "prodelec"),
            etiqueta = "prodelec", carga = 1L, nominales = BLOQUES_EJEMPLO$prodelec$nominales,
            bloques = BLOQUES_EJEMPLO$prodelec)
  shiny::testServer(mod_hj_dinamico_server, args = list(datos = shiny::reactive(d)), {
    session$setInputs(ocasion = "year", individuo = "var", var_x = c("H", "NCF", "Cc", "RE"),
                      referencia = "2010", particion = "HJ", estandarizar = TRUE, eje_h = "1", eje_v = "2",
                      mostrar = "ambos", no_fiables = "ocultar", alfa = 0.05)
    expect_length(argumentos_dibujo_hjd(dibujo()), 0)
    # «Un color por individuo» no pinta nada solo: hasta elegir, todos con el color general
    session$setInputs(modo_color_ind = "cada")
    expect_null(dibujo()$colores_individuos)
    # Color propio para CyL y A (con el buscador y «Aplicar»); los demás, el general
    session$setInputs(cambiar_ind = c("CyL", "A"), color_cambiar_ind = "#000000",
                      aplicar_ind = 1, resaltar_var = "H", nombres_igual_var = TRUE)
    dib <- dibujo()
    expect_equal(dib$colores_individuos, c(CyL = "#000000", A = "#000000"))
    expect_equal(dib$color_individuos, COLOR_FILAS)
    expect_null(dib$color_nombres_variables)
    expect_s3_class(grafico(), "ggplot")
    expect_match(output$sintaxis, "resaltar_variables = \"H\"", fixed = TRUE)
    expect_match(output$sintaxis, "color_nombres_variables = NULL", fixed = TRUE)
    # Con «Un solo color» no se aplican, pero se guardan por si se vuelve
    session$setInputs(modo_color_ind = "uno")
    expect_null(dibujo()$colores_individuos)
    session$setInputs(modo_color_ind = "cada")
    expect_equal(dibujo()$colores_individuos, c(CyL = "#000000", A = "#000000"))
    # Se suman al aplicar otra vez y se borran con «Quitar»
    session$setInputs(cambiar_ind = "Ex", color_cambiar_ind = "#1baf7a", aplicar_ind = 2)
    expect_equal(names(dibujo()$colores_individuos), c("CyL", "A", "Ex"))
    session$setInputs(quitar_ind = 1)
    expect_null(dibujo()$colores_individuos)
    expect_equal(argumentos_dibujo_hjd(dibujo()),
                 c("color_nombres_variables = NULL", "resaltar_variables = \"H\""))
  })
})

test_that("el ejemplo sale en el menú de las dos pestañas, una sola vez", {
  for (s in c("Biplot", "K-tablas")) expect_equal(sum(opciones_ejemplos(s) == "prodelec"), 1, info = s)
  expect_false("meau" %in% opciones_ejemplos("Biplot"))
})

test_that("Fundamentos y registro", {
  expect_s3_class(teoria_ui("hj_dinamico"), "shiny.tag")
  a <- analisis_hj_dinamico()
  expect_true(a$listo)
  expect_equal(a$tambien_en, "Biplot")
})
