# =============================================================================
# Módulo Meta-Biplot: la pantalla. El cálculo está en calculo_metabiplot.R
# (las funciones metabi_* de Jhanelly). Aquí solo se reúnen en el resultado
# común del grupo, se dibujan con metabi_grafico() y se conectan con la app.
# =============================================================================

#' @rawNamespace export(metabi_armar_cubo, metabi_centrado, metabi_escalado, metabi_planos)
#' @rawNamespace export(metabi_consenso, metabi_similitud, metabi_variabilidad)
#' @rawNamespace export(metabi_trayectorias, metabi_grafico)
NULL

# -----------------------------------------------------------------------------
# A) CÁLCULO
# -----------------------------------------------------------------------------

#' Meta-Biplot (Martín-Rodríguez et al., 2002)
#'
#' Reúne las funciones `metabi_*` en el resultado común de K-tablas: el plano
#' de cada ocasión, el subespacio consenso, los índices de similitud y de
#' variabilidad, las contribuciones y las trayectorias.
#' @param datos data.frame en formato largo (una fila por individuo y ocasión).
#' @param individuo columna que identifica a los individuos.
#' @param variables variables del análisis.
#' @param ocasion columna de la ocasión (año, momento...).
#' @param lado `"columnas"` (comparar variables) o `"filas"` (comparar individuos).
#' @param particion `"JK"` o `"GH"`.
#' @param centrado,escalado transformación de cada ocasión (ver [metabi_centrado()] y [metabi_escalado()]).
#' @param k número de ejes que se comparan.
#' @param ejes plano que se dibuja (dentro de `1:k`).
#' @export
calcular_metabiplot <- function(datos, individuo, variables, ocasion, lado = "columnas",
                                particion = "JK", centrado = "tester", escalado = "std",
                                k = 2, ejes = c(1, 2)) {
  if (is.null(individuo) || !nzchar(individuo))
    stop("Elige la columna de los individuos: el Meta-Biplot sigue a cada individuo de una ocasión a otra.",
         call. = FALSE)
  if (identical(individuo, ocasion))
    stop("Los individuos y la ocasión deben ser columnas distintas.", call. = FALSE)
  variables <- setdiff(variables, c(individuo, ocasion))

  cubo <- metabi_armar_cubo(datos, individuo, variables, ocasion)
  ocasiones <- dimnames(cubo)[[3]]
  if (length(ocasiones) < 2) stop("Hacen falta al menos 2 ocasiones.", call. = FALSE)
  k <- as.integer(k)
  ejes <- as.integer(ejes)
  if (k < 2) stop("Para dibujar el plano hacen falta al menos 2 ejes comunes (k ≥ 2).", call. = FALSE)
  if (length(ejes) != 2 || ejes[1] == ejes[2] || max(ejes) > k)
    stop("El plano debe tener dos ejes distintos entre 1 y k = ", k, ".", call. = FALSE)

  avisos <- character()
  planos <- withCallingHandlers(
    metabi_planos(cubo, centrado, escalado, k),
    warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") })
  consenso <- metabi_consenso(planos, lado, particion)
  similitud <- metabi_similitud(planos, consenso)
  variabilidad <- metabi_variabilidad(planos, consenso)
  trayectorias <- metabi_trayectorias(planos, consenso)

  sin_vacios <- function(tabla) tabla[stats::complete.cases(tabla), , drop = FALSE]   # los ausentes en una ocasión
  tray_ind <- sin_vacios(hj_dinamico_trayectorias(trayectorias$trayectorias_individuos, "Individuo"))
  tray_var <- sin_vacios(hj_dinamico_trayectorias(trayectorias$trayectorias_variables, "Variable"))
  # Compromiso de los elementos que se mueven: el promedio de su trayectoria (como MultBiplot)
  promedio <- function(cubo_coord) apply(cubo_coord, c(1, 2), mean, na.rm = TRUE)
  if (lado == "columnas") {
    filas <- como_coordenadas(promedio(trayectorias$trayectorias_individuos))
    vars <- como_coordenadas(consenso$ejes_comunes)
  } else {
    filas <- como_coordenadas(consenso$ejes_comunes)
    vars <- como_coordenadas(promedio(trayectorias$trayectorias_variables))
  }
  # «Inercia» del consenso: % de la variabilidad de todas las ocasiones que recoge cada eje (ix)
  inercia <- data.frame(Eje = paste("Eje", seq_len(k)),
                        `Valor propio` = consenso$valores_propios[seq_len(k)],
                        `% Inercia` = unname(variabilidad$variabilidad_global_ejes),
                        `% Acumulado` = cumsum(unname(variabilidad$variabilidad_global_ejes)),
                        check.names = FALSE)

  centrados <- stats::setNames(names(metabi_CENTRADOS), metabi_CENTRADOS)
  escalados <- stats::setNames(names(metabi_ESCALADOS), metabi_ESCALADOS)
  prep <- sprintf("Cada ocasión con su propia transformación: %s, %s; comparando %s; partición %s; k = %d",
                  tolower(centrados[[centrado]]), tolower(escalados[[escalado]]),
                  if (lado == "columnas") "variables" else "individuos", particion, k)

  res <- nuevo_resultado(
    "metabiplot", "Meta-Biplot", nombres = c(X = "Variables"),
    preparacion = list(X = prep),
    inercia = inercia,
    filas = list(X = filas),
    variables = list(X = vars),
    trayectorias = list(X = tray_ind),
    trayectorias_variables = list(X = tray_var),
    motor = list(cubo = cubo, planos = planos, consenso = consenso, similitud = similitud,
                 variabilidad = variabilidad, trayectorias = trayectorias, avisos = avisos),
    llamada = list(individuo = individuo, variables = variables, ocasion = ocasion, lado = lado,
                   particion = particion, centrado = centrado, escalado = escalado, k = k, ejes = ejes))
  res$tablas <- metabiplot_tablas(res$motor)
  res
}

# Tablas de la pestaña Tablas (y del Excel)
metabiplot_tablas <- function(m) {
  # Nota breve que tabla_resultados() muestra debajo de la tabla
  con_nota <- function(df, nota) structure(df, nota = nota)
  con_ocasion <- function(x, nombre = "Ocasión") {
    df <- data.frame(rownames(x), x, check.names = FALSE, row.names = NULL)
    names(df)[1] <- nombre
    df
  }
  con_tilde <- function(df) { names(df) <- sub("comun", "común", names(df)); df }
  con_plano <- function(df) { df$Plano <- rowSums(df[, -1, drop = FALSE]); df }
  sin_filas_vacias <- function(df) df[stats::complete.cases(df), , drop = FALSE]   # ausentes en una ocasión
  pl <- m$planos
  si <- m$similitud
  va <- m$variabilidad
  k <- m$consenso$k
  cosenos <- do.call(rbind, lapply(names(si$cosenos), function(o) {
    data.frame(Ocasión = o, `Eje de la ocasión` = paste("Eje", seq_len(k)),
               si$cosenos[[o]], check.names = FALSE, row.names = NULL)
  }))
  cos2 <- con_tilde(con_ocasion(si$matriz_C))
  # Nombres «Grupo: tabla»: en la pestaña Tablas se elige el grupo y se ven todas sus tablas;
  # en el Excel cada tabla es una hoja
  list(
    "Planos de cada ocasión" = con_nota(data.frame(
      Ocasión = rownames(pl$valores_singulares),
      `% con k ejes` = unname(pl$inercia_k),
      pl$valores_singulares, check.names = FALSE, row.names = NULL),
      "Valores singulares de cada ocasión por separado y % de su variabilidad que recogen sus k primeros ejes (su propio plano)."),
    "Ejes comunes: coordenadas" = con_nota(con_tilde(data.frame(
      Elemento = rownames(m$consenso$ejes_comunes), m$consenso$ejes_comunes,
      check.names = FALSE, row.names = NULL)),
      "Coordenadas de cada elemento en el consenso (las flechas del gráfico, sin el escalado del dibujo)."),
    "Similitud: cos²" = con_nota(cos2,
      "Cuánto de cada eje común cabe en el plano de cada ocasión: 1 = entero, 0 = nada (índice v)."),
    "Similitud: ángulos (grados)" = con_nota(con_tilde(con_ocasion(si$angulos)),
      "Los mismos valores en grados (índice i): 0° = el eje común está dentro del plano de la ocasión; 90° = perpendicular. La columna del eje común 1 es también el índice ii (discrepancia de cada ocasión con la primera dirección común)."),
    "Similitud: por eje y global" = con_nota(
      data.frame(Eje = c(sub("comun", "común", names(si$similitud_ejes)), "Global"),
                 Similitud = c(unname(si$similitud_ejes), si$similitud_global), check.names = FALSE),
      "Promedio de la tabla cos²: de cada columna (índice iv) y de toda la tabla (índice iii). 1 = todas las ocasiones comparten el plano."),
    "Similitud: cosenos entre ejes" = con_nota(con_tilde(cosenos),
      "Coseno entre cada eje de la ocasión y cada eje común (índice vi): dice a qué eje de la ocasión corresponde cada eje común. El signo es arbitrario."),
    "Variabilidad: por eje común (%)" = con_nota(
      con_tilde(con_ocasion(va$variabilidad_ejes)),
      "Porcentaje de la variabilidad de cada ocasión que recoge cada eje común (índice vii)."),
    "Variabilidad: acumulada (%)" = con_nota(
      con_tilde(con_ocasion(va$variabilidad_acumulada)),
      "El índice vii acumulado (Tabla 4 del artículo). La última columna es el índice viii: lo que recogen todos los ejes comunes juntos."),
    "Variabilidad: global por eje (%)" = con_nota(
      data.frame(Eje = sub("comun", "común", names(va$variabilidad_global_ejes)),
                 `%` = unname(va$variabilidad_global_ejes), check.names = FALSE),
      "Porcentaje de la variabilidad de todas las ocasiones juntas que recoge cada eje común (índice ix)."),
    "Contribuciones: con los datos (artículo, índice x)" = con_nota(
      con_tilde(con_ocasion(va$contribuciones, "Elemento")),
      "Qué parte de la variabilidad real de cada elemento (todas las ocasiones apiladas) explica cada eje común: correlación al cuadrado, por mil (Martín-Rodríguez et al., 2002, ec. 27, Tabla 6). Lo que falta hasta 1000 queda fuera del plano común."),
    "Calidad por ocasión" = con_nota(
      tabla_calidad_moviles(va$calidad_moviles, if (m$consenso$lado == "columnas") "Individuo" else "Variable"),
      "Como \"Goodness of fit of the individuals\" de MultBiplot (%): de cada elemento en cada ocasión, qué parte de su largo al cuadrado cae en cada eje común. Plano = suma de los ejes comunes."),
    "Trayectorias: individuos" = sin_filas_vacias(hj_dinamico_trayectorias(m$trayectorias$trayectorias_individuos, "Individuo")),
    "Trayectorias: variables" = sin_filas_vacias(hj_dinamico_trayectorias(m$trayectorias$trayectorias_variables, "Variable"))
  )
}

# Calidad por ocasión (elementos × ejes × ocasiones) -> tabla larga Ocasión, Elemento, ejes, Plano
tabla_calidad_moviles <- function(calidad, nombre) {
  ocasiones <- dimnames(calidad)[[3]]
  tabla <- do.call(rbind, lapply(ocasiones, function(o) {
    m <- matrix(calidad[, , o], nrow = dim(calidad)[1], dimnames = dimnames(calidad)[1:2])
    m <- m[stats::complete.cases(m), , drop = FALSE]                  # sin los ausentes en esa ocasión
    data.frame(Ocasión = o, Elemento = rownames(m), m, Plano = rowSums(m),
               check.names = FALSE, row.names = NULL)
  }))
  names(tabla)[2] <- nombre
  names(tabla) <- sub("comun", "común", names(tabla))
  tabla
}

#' Biplot de una ocasión por separado (como los "Separate Biplots" de MultBiplot)
#'
#' La tabla de la ocasión ya transformada, su SVD y, con la partición elegida, las
#' coordenadas de filas y columnas en los k primeros ejes y sus contribuciones relativas
#' del factor al elemento (%), calculadas con U·D y V·D como MultBiplot.
#' @param res resultado de [calcular_metabiplot()].
#' @param ocasion nombre de la ocasión.
#' @return lista de data.frames con nombre (título de cada tabla).
#' @export
biplot_ocasion_metabiplot <- function(res, ocasion) {
  tabla <- res$motor$planos$tablas_transformadas[, , ocasion]
  tabla <- tabla[stats::complete.cases(tabla), , drop = FALSE]        # solo los individuos de esa ocasión
  k <- res$llamada$k
  descomposicion <- svd(tabla)
  d <- descomposicion$d
  rango <- sum(d > max(d) * 1e-10)
  ejes <- paste("Eje", seq_len(k))
  filas_d <- descomposicion$u[, seq_len(rango), drop = FALSE] %*% diag(d[seq_len(rango)], nrow = rango)
  columnas_d <- descomposicion$v[, seq_len(rango), drop = FALSE] %*% diag(d[seq_len(rango)], nrow = rango)
  # Coordenadas según la partición: JK filas U·D y columnas V; GH filas U y columnas V·D
  if (identical(res$llamada$particion, "GH")) {
    coord_filas <- descomposicion$u[, seq_len(k), drop = FALSE]
    coord_columnas <- columnas_d[, seq_len(k), drop = FALSE]
  } else {
    coord_filas <- filas_d[, seq_len(k), drop = FALSE]
    coord_columnas <- descomposicion$v[, seq_len(k), drop = FALSE]
  }
  contrib <- function(m) 100 * m[, seq_len(k), drop = FALSE]^2 / rowSums(m^2)
  como_tabla <- function(m, nombres, primera) {
    df <- data.frame(nombres, matrix(m, nrow = length(nombres), dimnames = list(NULL, ejes)),
                     check.names = FALSE)
    names(df)[1] <- primera
    df
  }
  inercia <- 100 * d^2 / sum(d^2)
  list(
    "Valores singulares y variabilidad explicada" = data.frame(
      Eje = paste("Eje", seq_along(d)), `Valor singular` = d, `% explicado` = inercia,
      `% acumulado` = cumsum(inercia), check.names = FALSE),
    "Coordenadas de los individuos" = como_tabla(coord_filas, rownames(tabla), "Individuo"),
    "Coordenadas de las variables" = como_tabla(coord_columnas, colnames(tabla), "Variable"),
    "Contribuciones relativas del factor a los individuos (%)" = como_tabla(contrib(filas_d), rownames(tabla), "Individuo"),
    "Contribuciones relativas del factor a las variables (%)" = como_tabla(contrib(columnas_d), colnames(tabla), "Variable")
  )
}

# Grupo de cada tabla: lo que va antes de «:» en su nombre
grupo_tabla_metabiplot <- function(nombres) sub(":.*$", "", nombres)

# «Voltear» en las coordenadas que dibuja metabi_grafico()
metabiplot_voltear <- function(trayectorias, ejes = integer()) {
  for (eje in ejes) {
    trayectorias$ejes_comunes[, eje] <- -trayectorias$ejes_comunes[, eje]
    trayectorias$trayectorias_individuos[, eje, ] <- -trayectorias$trayectorias_individuos[, eje, ]
    trayectorias$trayectorias_variables[, eje, ] <- -trayectorias$trayectorias_variables[, eje, ]
  }
  trayectorias
}

#' Gráfico del Meta-Biplot desde el resultado de [calcular_metabiplot()]
#' @param res resultado (ya volteado, si se voltearon ejes).
#' @param mostrar,nombrar_ocasiones,trayectoria_individuos,trayectoria_variables,escalado_optimo
#'   opciones de [metabi_grafico()].
#' @export
grafico_metabiplot <- function(res, mostrar = "ambos", nombrar_ocasiones = TRUE,
                               trayectoria_individuos = TRUE, trayectoria_variables = TRUE,
                               escalado_optimo = TRUE, resaltar_individuos = NULL,
                               resaltar_variables = NULL, no_resaltados = "atenuar",
                               quitar_individuos = NULL, quitar_variables = NULL, ...) {
  tr <- metabiplot_voltear(res$motor$trayectorias, res$volteados)
  metabi_grafico(tr, ejes = res$llamada$ejes, mostrar = mostrar,
                 variabilidad = res$motor$variabilidad, nombrar_ocasiones = nombrar_ocasiones,
                 trayectoria_individuos = trayectoria_individuos,
                 trayectoria_variables = trayectoria_variables,
                 escalado_optimo = escalado_optimo,
                 resaltar_individuos = resaltar_individuos,
                 resaltar_variables = resaltar_variables, no_resaltados = no_resaltados,
                 quitar_individuos = quitar_individuos, quitar_variables = quitar_variables, ...)
}

# Opciones del dibujo que la Sintaxis R escribe (solo las que cambian)
opciones_dibujo_metabiplot <- function(mostrar, nombrar_ocasiones, trayectoria_individuos,
                                       trayectoria_variables, escalado_optimo = TRUE,
                                       resaltar_individuos = NULL, resaltar_variables = NULL,
                                       no_resaltados = "atenuar", quitar_individuos = NULL,
                                       quitar_variables = NULL,
                                       color_individuos = COLOR_FILAS, color_variables = COLOR_VECTOR,
                                       colores_individuos = NULL, colores_variables = NULL,
                                       color_nombres_individuos = NULL, color_nombres_variables = NULL) {
  hay_resaltados <- length(c(resaltar_individuos, resaltar_variables)) > 0
  color_r <- function(nombre, valor, defecto = NULL) {
    if (is.null(valor) || identical(toupper(valor), toupper(defecto %||% ""))) return(NULL)
    if (!is.null(names(valor))) {
      return(sprintf("%s = c(%s)", nombre, paste(encodeString(names(valor), quote = "\""), "=",
                                                 encodeString(unname(valor), quote = "\""), collapse = ", ")))
    }
    sprintf("%s = %s", nombre, arg_r(valor))
  }
  c(sprintf("mostrar = %s", arg_r(mostrar)),
    if (!isTRUE(nombrar_ocasiones)) "nombrar_ocasiones = FALSE",
    if (!isTRUE(trayectoria_individuos)) "trayectoria_individuos = FALSE",
    if (!isTRUE(trayectoria_variables)) "trayectoria_variables = FALSE",
    if (!isTRUE(escalado_optimo)) "escalado_optimo = FALSE",
    if (length(resaltar_individuos)) sprintf("resaltar_individuos = %s", vector_a_r(resaltar_individuos)),
    if (length(resaltar_variables)) sprintf("resaltar_variables = %s", vector_a_r(resaltar_variables)),
    if (hay_resaltados && !identical(no_resaltados, "atenuar")) sprintf("no_resaltados = %s", arg_r(no_resaltados)),
    if (length(quitar_individuos)) sprintf("quitar_individuos = %s", vector_a_r(quitar_individuos)),
    if (length(quitar_variables)) sprintf("quitar_variables = %s", vector_a_r(quitar_variables)),
    color_r("color_individuos", color_individuos, COLOR_FILAS),
    color_r("color_variables", color_variables, COLOR_VECTOR),
    color_r("colores_individuos", colores_individuos),
    color_r("colores_variables", colores_variables),
    color_r("color_nombres_individuos", color_nombres_individuos),
    color_r("color_nombres_variables", color_nombres_variables))
}

#' Lectura guiada del Meta-Biplot
#' @param res resultado de [calcular_metabiplot()].
#' @param ejes plano.
#' @export
lectura_metabiplot <- function(res, ejes = res$llamada$ejes) {
  a <- res$llamada
  m <- res$motor
  si <- m$similitud
  va <- m$variabilidad
  ocasiones <- dimnames(m$cubo)[[3]]
  que <- if (a$lado == "columnas") "variables" else "individuos"
  movil <- if (a$lado == "columnas") "individuos" else "variables"
  frases <- c(
    sprintf("Se comparan los planos de %d ocasiones (k = %d ejes cada una) por el lado de las %s, con la partición %s.",
            length(ocasiones), a$k, que, a$particion),
    sprintf("Similitud global: %s (1 = todas las ocasiones tienen el mismo plano; 0 = no comparten nada).",
            num(si$similitud_global, 3)))
  peor <- which.min(rowMeans(si$matriz_C))
  frases <- c(frases, sprintf("La ocasión que menos se parece al consenso es %s (cos² medio %s).",
                              names(peor), num(mean(si$matriz_C[peor, ]), 3)))
  for (j in seq_along(si$similitud_ejes)) {
    frases <- c(frases, sprintf("Eje común %d: similitud media %s con las ocasiones; recoge el %s de la variabilidad de todas ellas.",
                                j, num(si$similitud_ejes[j], 3),
                                pct(va$variabilidad_global_ejes[j])))
  }
  perdida <- va$variabilidad_propia - va$variabilidad_ocasion
  mas <- which.max(perdida)
  frases <- c(frases, sprintf("Usar el plano común en lugar del propio cuesta como máximo %s puntos de variabilidad (%s: %s frente a %s).",
                              num(max(perdida), 1), names(perdida)[mas],
                              pct(va$variabilidad_ocasion[mas]), pct(va$variabilidad_propia[mas])))
  contrib <- va$contribuciones
  for (j in seq_len(ncol(contrib))) {
    top <- names(sort(contrib[, j], decreasing = TRUE))[seq_len(min(2, nrow(contrib)))]
    frases <- c(frases, sprintf("En el eje común %d se leen sobre todo: %s.", j, paste(top, collapse = ", ")))
  }
  # Recorrido de cada elemento que se mueve (suma de los tramos entre ocasiones seguidas)
  # (solo si todos están en todas las ocasiones: si falta alguno no hay trayectorias)
  cubo_mov <- if (a$lado == "columnas") m$trayectorias$trayectorias_individuos else m$trayectorias$trayectorias_variables
  if (anyNA(cubo_mov)) {
    frases <- c(frases, sprintf("Algún elemento no está en todas las ocasiones: los %s se dibujan como puntos de cada ocasión, sin trayectorias.",
                                movil))
  } else {
    recorrido <- vapply(dimnames(cubo_mov)[[1]], function(i) {
      xy <- t(cubo_mov[i, ejes, ])
      sum(sqrt(rowSums(diff(xy)^2)))
    }, numeric(1))
    frases <- c(frases, sprintf("Entre los %s, el que más se desplaza en el plano es %s (recorrido %s); el que menos, %s (%s).",
                                movil, names(which.max(recorrido)), num(max(recorrido), 2),
                                names(which.min(recorrido)), num(min(recorrido), 2)))
  }
  if (length(m$avisos)) frases <- c(frases, m$avisos)
  c(frases,
    "Cada ocasión se transforma con su propia media: el Meta-Biplot compara estructuras, no cambios de nivel comunes a todos.",
    "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión.")
}

#' Elementos por debajo de una calidad mínima en el plano dibujado
#'
#' Individuos (o lo que se mueve): su calidad por ocasión como MultBiplot, sumada en los dos
#' ejes dibujados y promediada en las ocasiones. Variables (o lo que se compara): lo que el
#' plano explica de sus datos, contribuciones del artículo (índice x) en %.
#' @param res resultado de [calcular_metabiplot()].
#' @param ejes plano dibujado.
#' @param minimo_individuos,minimo_variables calidades mínimas, en %.
#' @return lista con los nombres de `individuos` y `variables` que no llegan.
#' @export
bajo_calidad_metabiplot <- function(res, ejes = res$llamada$ejes, minimo_individuos = 0, minimo_variables = 0) {
  va <- res$motor$variabilidad
  moviles <- apply(va$calidad_moviles[, ejes, , drop = FALSE], c(1, 3), sum)
  calidad_moviles <- rowMeans(na.rm = TRUE, matrix(moviles, nrow = dim(va$calidad_moviles)[1],
                                     dimnames = list(dimnames(va$calidad_moviles)[[1]], NULL)))
  calidad_comparados <- rowSums(va$contribuciones[, ejes, drop = FALSE]) / 10
  fuera_moviles <- names(calidad_moviles)[calidad_moviles < minimo_individuos]
  fuera_comparados <- names(calidad_comparados)[calidad_comparados < minimo_variables]
  if (res$llamada$lado == "columnas") {
    list(individuos = fuera_moviles, variables = fuera_comparados)
  } else {
    # Comparando individuos los papeles se cambian: se mueven las variables
    fuera_moviles <- names(calidad_moviles)[calidad_moviles < minimo_variables]
    fuera_comparados <- names(calidad_comparados)[calidad_comparados < minimo_individuos]
    list(individuos = fuera_comparados, variables = fuera_moviles)
  }
}

#' Sintaxis R del Meta-Biplot
#' @param res resultado de [calcular_metabiplot()].
#' @param origen origen de los datos.
#' @param mostrar,nombrar_ocasiones,trayectoria_individuos,trayectoria_variables,escalado_optimo
#'   opciones del gráfico.
#' @export
sintaxis_metabiplot <- function(res, origen, mostrar = "ambos", nombrar_ocasiones = TRUE,
                                trayectoria_individuos = TRUE, trayectoria_variables = TRUE,
                                escalado_optimo = TRUE, resaltar_individuos = NULL,
                                resaltar_variables = NULL, no_resaltados = "atenuar",
                                quitar_individuos = NULL, quitar_variables = NULL, ...) {
  a <- res$llamada
  opciones <- opciones_dibujo_metabiplot(mostrar, nombrar_ocasiones, trayectoria_individuos,
                                         trayectoria_variables, escalado_optimo,
                                         resaltar_individuos, resaltar_variables, no_resaltados,
                                         quitar_individuos, quitar_variables, ...)
  paste(c(
    "# Meta-Biplot (Martín-Rodríguez, Galindo-Villardón y Vicente-Villardón, 2002)",
    sintaxis_paquete(), "", sintaxis_lectura(origen), "",
    "# Paso a paso, con las funciones del método",
    sprintf("cubo <- metabi_armar_cubo(datos, individuo = %s,", arg_r(a$individuo)),
    sprintf("                          variables = %s,", vector_a_r(a$variables, 38)),
    sprintf("                          situacion = %s)", arg_r(a$ocasion)),
    sprintf("planos <- metabi_planos(cubo, tipo_centrado = %s, tipo_escalado = %s, k = %d)",
            arg_r(a$centrado), arg_r(a$escalado), a$k),
    sprintf("consenso <- metabi_consenso(planos, lado = %s, tipo_particion = %s)", arg_r(a$lado), arg_r(a$particion)),
    "similitud <- metabi_similitud(planos, consenso)          # índices (i)-(vi)",
    "variabilidad <- metabi_variabilidad(planos, consenso)    # índices (vii)-(x)",
    "trayectorias <- metabi_trayectorias(planos, consenso)",
    llamada_r("metabi_grafico(", c(sprintf("trayectorias, ejes = %s", vector_a_r(a$ejes)),
                                   "variabilidad = variabilidad", opciones)),
    if (length(res$volteados)) sprintf("# En la app se voltearon los ejes %s: solo cambia el signo de esas coordenadas.",
                                       vector_a_r(res$volteados)),
    "",
    "# Lo mismo que muestra la app: gráfico, tablas y lectura guiada",
    sprintf("res <- calcular_metabiplot(datos, individuo = %s, variables = %s,", arg_r(a$individuo),
            vector_a_r(a$variables, 30)),
    sprintf("                           ocasion = %s, lado = %s, particion = %s,",
            arg_r(a$ocasion), arg_r(a$lado), arg_r(a$particion)),
    sprintf("                           centrado = %s, escalado = %s, k = %d, ejes = %s)",
            arg_r(a$centrado), arg_r(a$escalado), a$k, vector_a_r(a$ejes)),
    if (length(res$volteados)) sprintf("res <- voltear_resultado(res, %s)", vector_a_r(res$volteados)),
    llamada_r("grafico_metabiplot(", c("res", opciones)),
    "res$tablas                     # pestaña Tablas",
    "lectura_metabiplot(res)        # pestaña Lectura guiada"
  ), collapse = "\n")
}

# -----------------------------------------------------------------------------
# B) REGISTRO
# -----------------------------------------------------------------------------
#' @export
analisis_metabiplot <- function() {
  list(
    id = "metabiplot", titulo = "Meta-Biplot", grupo = "K-tablas", subgrupo = "K tablas",
    icono = "object-group",
    descripcion = "Compara los biplots de varias ocasiones: subespacio consenso, similitud entre ocasiones y trayectorias",
    listo = TRUE,
    opciones_ui = mod_metabiplot_opciones_ui,
    resultados_ui = mod_metabiplot_resultados_ui,
    server = mod_metabiplot_server
  )
}

# -----------------------------------------------------------------------------
# C) PANEL DE OPCIONES
# -----------------------------------------------------------------------------
mod_metabiplot_opciones_ui <- function(id) {
  ns <- shiny::NS(id)
  eje <- function(nombre, etiqueta, valor) shiny::selectInput(ns(nombre), etiqueta, 1:2, selected = valor)
  shiny::tagList(
    encabezado_opciones("Meta-Biplot", "Martín-Rodríguez, Galindo-Villardón y Vicente-Villardón (2002)"),
    seccion_opciones(
      "Tablas",
      shiny::selectInput(ns("ocasion"), "Ocasión (tercera vía)", choices = NULL),
      shiny::selectInput(ns("individuo"), "Individuos (obligatorio)", choices = NULL),
      shiny::selectizeInput(ns("var_x"), "Variables", choices = NULL, multiple = TRUE,
                            options = list(plugins = list("remove_button"), placeholder = "Elige variables")),
      shiny::p(class = "bl-help",
               "Hoja en formato largo: una columna con el individuo, una columna con la ocasión (año, momento) y una columna por variable. Cada fila es un individuo en una ocasión. Comparando variables, los individuos pueden cambiar o faltar en alguna ocasión (si falta alguno no se dibujan trayectorias); comparando individuos, deben estar todos en todas las ocasiones. No se aceptan celdas vacías.")
    ),
    seccion_opciones(
      "Análisis",
      shiny::radioButtons(ns("lado"), "Qué se compara entre ocasiones",
                          c("Variables (columnas)" = "columnas", "Individuos (filas)" = "filas"),
                          selected = "columnas"),
      shiny::selectInput(ns("particion"), "Partición", metabi_PARTICIONES, selected = "JK"),
      shiny::selectInput(ns("centrado"), "Centrado de cada ocasión", metabi_CENTRADOS, selected = "tester"),
      shiny::selectInput(ns("escalado"), "Escalado de cada ocasión", metabi_ESCALADOS, selected = "std"),
      shiny::numericInput(ns("k"), "Ejes que se comparan (k)", 2, min = 2, max = 10, step = 1),
      shiny::p(class = "bl-help",
               "Cada ocasión se transforma con su propia media (y desviación). Se comparan los k primeros ejes de cada una.")
    ),
    seccion_opciones(
      "Trayectorias",
      shiny::radioButtons(ns("mostrar"), "Qué se dibuja",
                          c("Individuos y variables" = "ambos", "Solo individuos" = "individuos",
                            "Solo variables" = "variables"), selected = "ambos"),
      shiny::checkboxInput(ns("tray_ind"), "Trayectoria de los individuos", TRUE),
      shiny::checkboxInput(ns("tray_var"), "Trayectoria de las variables", TRUE),
      shiny::checkboxInput(ns("nombrar_ocasiones"), "Escribir la ocasión junto a cada punto", TRUE)
    ),
    seccion_opciones(
      "Filtrar por calidad",
      shiny::sliderInput(ns("calidad_ind"), "Calidad mínima de los individuos (%)", 0, 100, 0, step = 5),
      shiny::sliderInput(ns("calidad_var"), "Calidad mínima de las variables (%)", 0, 100, 0, step = 5),
      shiny::p(class = "bl-help",
               "Sirve para quitar del gráfico lo que está mal representado en el plano que se dibuja, porque leerlo podría engañar."),
      shiny::p(class = "bl-help",
               "Individuos: en cada ocasión se mide qué porcentaje del individuo queda en el plano (100 % = se ve completo; cerca de 0 = casi todo queda fuera, en otros ejes). Se promedian sus ocasiones y, si no llega al mínimo, se oculta."),
      shiny::p(class = "bl-help",
               "Variables: qué porcentaje de los datos de la variable (todas las ocasiones juntas) explica el plano. Es el índice x del artículo, la tabla \"Contribuciones: con los datos\", pasada a %."),
      shiny::p(class = "bl-help",
               "Solo se oculta en el gráfico: las tablas no cambian."),
      abierta = FALSE
    ),
    seccion_opciones(
      "Colores",
      opciones_colores_hjd(ns, "ind", "Individuos", "Un color por individuo", COLOR_FILAS,
                           "Nombres del color de su punto", TRUE),
      opciones_colores_hjd(ns, "var", "Variables", "Un color por variable", COLOR_VECTOR,
                           "Nombres del color de su flecha", TRUE),
      shiny::actionButton(ns("restablecer_colores"), "Restablecer colores", class = "btn-sm"),
      abierta = FALSE
    ),
    seccion_opciones(
      "Resaltar",
      shiny::p(class = "bl-help", "Solo cambia el dibujo: el análisis no se recalcula."),
      shiny::selectizeInput(ns("resaltar_ind"), "Individuos que se resaltan", choices = NULL, multiple = TRUE,
                            options = list(plugins = list("remove_button"), placeholder = "Ninguno")),
      shiny::selectizeInput(ns("resaltar_var"), "Variables que se resaltan", choices = NULL, multiple = TRUE,
                            options = list(plugins = list("remove_button"), placeholder = "Ninguna")),
      shiny::radioButtons(ns("no_resaltados"), "Los demás",
                          c("Atenuar (gris, sin nombre)" = "atenuar", "Ocultar" = "ocultar"), inline = TRUE),
      abierta = FALSE
    ),
    seccion_opciones(
      "Plano",
      shiny::div(class = "bl-fila-2", eje("eje_h", "Eje horizontal", 1), eje("eje_v", "Eje vertical", 2)),
      shiny::checkboxInput(ns("voltear_h"), "Voltear eje horizontal", FALSE),
      shiny::checkboxInput(ns("voltear_v"), "Voltear eje vertical", FALSE),
      shiny::p(class = "bl-help", "Voltear cambia solo la orientación: distancias, ángulos e índices no cambian."),
      abierta = FALSE
    )
  )
}

# -----------------------------------------------------------------------------
# D) PANEL DE RESULTADOS
# -----------------------------------------------------------------------------
mod_metabiplot_resultados_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    encabezado_resultados("Meta-Biplot"),
    shiny::uiOutput(ns("error")),
    shiny::div(
      class = "bl-card",
      # Pestaña Tablas propia: se elige un grupo (Similitud, Variabilidad...) y se ven todas
      # sus tablas, cada una con su título y su nota. Las demás pestañas son las comunes
      do.call(shiny::tabsetPanel, c(list(
        shiny::tabPanel("Meta-Biplot", salida_grafico(ns, "g_metabiplot")),
        shiny::tabPanel("Tablas",
                        shiny::div(class = "bl-fila-tabla",
                                   shiny::selectInput(ns("grupo_tablas"), NULL, choices = NULL, width = "100%"),
                                   shiny::downloadButton(ns("tablas_xlsx"), "Todas en Excel", class = "btn-sm"),
                                   shiny::downloadButton(ns("bgl_rds"), "Objeto BGL (RDS)", class = "btn-sm"),
                                   shiny::downloadButton(ns("bgl_json"), "Objeto BGL (JSON)", class = "btn-sm")),
                        shiny::uiOutput(ns("tablas_del_grupo"))),
        shiny::tabPanel("Biplot de cada ocasión",
                        shiny::selectInput(ns("ocasion_biplot"), "Ocasión", choices = NULL),
                        shiny::p(class = "bl-help",
                                 "El biplot de cada ocasión por separado, con su propia transformación y la partición elegida (como los \"Separate Biplots\" de MultBiplot). El signo de cada eje es arbitrario."),
                        shiny::uiOutput(ns("biplot_ocasion")))),
        pestanas_comunes(ns, "metabiplot")[-1]))
    )
  )
}

# -----------------------------------------------------------------------------
# E) LÓGICA
# -----------------------------------------------------------------------------
mod_metabiplot_server <- function(id, datos, compartido = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    observar_tablas(session, datos, ocasion = TRUE)

    # Con un archivo, la ocasión y los individuos los elige la persona; con una base de
    # ejemplo se deja el reparto de su ficha (BLOQUES_EJEMPLO). Igual que en el HJ Dinámico.
    ultima_carga <- -1L
    shiny::observeEvent(datos(), {
      d <- datos()
      if (identical(d$carga, ultima_carga)) return()
      ultima_carga <<- d$carga
      if (is.null(bloques_de(d))) {
        shiny::updateSelectInput(session, "ocasion", choices = c("(elige una columna)" = "", names(d$df)),
                                 selected = "")
        ind <- hj_dinamico_individuos(d, "")
        shiny::updateSelectInput(session, "individuo", choices = ind$opciones, selected = "")
      }
    }, priority = -1)
    shiny::observeEvent(input$ocasion, {
      d <- datos()
      shiny::req(d, input$ocasion %in% names(d$df))
      ind <- hj_dinamico_individuos(d, input$ocasion, shiny::isolate(input$individuo))
      shiny::updateSelectInput(session, "individuo", choices = ind$opciones, selected = ind$elegida)
    }, priority = -2)

    # Los ejes del plano van de 1 a k
    shiny::observeEvent(input$k, {
      k <- max(2L, as.integer(input$k %||% 2))
      shiny::updateSelectInput(session, "eje_h", choices = seq_len(k), selected = min(as.integer(input$eje_h %||% 1), k))
      shiny::updateSelectInput(session, "eje_v", choices = seq_len(k), selected = min(as.integer(input$eje_v %||% 2), k))
    })

    ejes <- shiny::reactive({
      e <- as.integer(c(input$eje_h %||% 1, input$eje_v %||% 2))
      shiny::validate(shiny::need(e[1] != e[2], "Elige dos ejes distintos."))
      e
    })

    resultado <- shiny::reactive({
      if (is.null(datos())) return(simpleError("Primero carga una base de datos en el panel Datos."))
      df <- datos()$df
      if (!isTRUE(input$ocasion %in% names(df))) {
        return(simpleError("Elige la columna de la ocasión (año, momento...): la tercera vía."))
      }
      if (length(input$var_x) < 2) return(simpleError("Elige al menos 2 variables."))
      ind <- individuo_input(input$individuo, df)
      if (is.null(ind)) {
        return(simpleError("Elige la columna de los individuos: el Meta-Biplot sigue a cada individuo de una ocasión a otra."))
      }
      calcular_seguro(calcular_metabiplot(df, ind, input$var_x, input$ocasion,
                                          input$lado %||% "columnas", input$particion %||% "JK",
                                          input$centrado %||% "tester", input$escalado %||% "std",
                                          as.integer(input$k %||% 2), ejes()))
    })
    output$error <- render_error(resultado)
    res <- resultado_volteado(resultado_valido(resultado), ejes, input)

    # Nombres para los buscadores de Resaltar y Colores (se conservan los ya elegidos que sigan existiendo)
    nombres_mb <- shiny::reactive({
      tr <- res()$motor$trayectorias
      list(ind = rownames(tr$trayectorias_individuos), var = rownames(tr$trayectorias_variables))
    })
    shiny::observeEvent(nombres_mb(), {
      n <- nombres_mb()
      for (s in c("resaltar", "cambiar")) {
        shiny::updateSelectizeInput(session, paste0(s, "_ind"), choices = n$ind,
                                    selected = intersect(shiny::isolate(input[[paste0(s, "_ind")]]), n$ind))
        shiny::updateSelectizeInput(session, paste0(s, "_var"), choices = n$var,
                                    selected = intersect(shiny::isolate(input[[paste0(s, "_var")]]), n$var))
      }
    })

    # ---- Colores: solo cambian el dibujo, no recalculan (como en el HJ Dinámico) ----
    # Colores propios de algunos elementos: se eligen en el buscador y se aplican con el botón
    propios <- shiny::reactiveValues(ind = character(), var = character())
    for (tipo in c("ind", "var")) local({
      tipo <- tipo
      shiny::observeEvent(input[[paste0("aplicar_", tipo)]], {
        elegidos <- input[[paste0("cambiar_", tipo)]]
        shiny::req(length(elegidos))
        p <- propios[[tipo]]
        p[elegidos] <- input[[paste0("color_cambiar_", tipo)]] %||% "#e34948"
        propios[[tipo]] <- p
        shiny::updateSelectizeInput(session, paste0("cambiar_", tipo), selected = character())
      })
      shiny::observeEvent(input[[paste0("quitar_", tipo)]], propios[[tipo]] <- character())
      output[[paste0("propios_", tipo)]] <- shiny::renderUI({
        p <- propios[[tipo]]
        if (!length(p)) return(NULL)
        muestra <- lapply(names(p), function(n) shiny::span(
          style = "margin-right: 8px; white-space: nowrap;",
          shiny::span(style = sprintf("display:inline-block;width:10px;height:10px;background:%s;margin-right:3px;", p[[n]])),
          n))
        shiny::div(class = "bl-help", muestra,
                   shiny::actionLink(session$ns(paste0("quitar_", tipo)), "Quitar los colores propios"))
      })
    })
    # Solo con «Un color por individuo / variable», y solo los elegidos (los demás, el color general)
    colores_de <- function(tipo) {
      if (!identical(input[[paste0("modo_color_", tipo)]], "cada")) return(NULL)
      p <- propios[[tipo]]
      p <- p[names(p) %in% nombres_mb()[[tipo]]]
      if (length(p)) p else NULL
    }
    shiny::observeEvent(input$restablecer_colores, {
      for (tipo in c("ind", "var")) {
        shiny::updateRadioButtons(session, paste0("modo_color_", tipo), selected = "uno")
        shiny::updateCheckboxInput(session, paste0("nombres_igual_", tipo), value = TRUE)
        colourpicker::updateColourInput(session, paste0("color_nombres_", tipo), value = COLOR_TINTA)
      }
      colourpicker::updateColourInput(session, "color_ind", value = COLOR_FILAS)
      colourpicker::updateColourInput(session, "color_var", value = COLOR_VECTOR)
      propios$ind <- character()
      propios$var <- character()
    })
    # Elementos que no llegan a la calidad mínima en el plano dibujado (solo cambia el dibujo)
    bajo_calidad <- shiny::reactive(bajo_calidad_metabiplot(res(), ejes(),
                                                              input$calidad_ind %||% 0, input$calidad_var %||% 0))
    dibujo <- shiny::reactive(list(
      mostrar = input$mostrar %||% "ambos",
      nombrar_ocasiones = !isFALSE(input$nombrar_ocasiones),
      trayectoria_individuos = !isFALSE(input$tray_ind),
      trayectoria_variables = !isFALSE(input$tray_var),
      resaltar_individuos = input$resaltar_ind,
      resaltar_variables = input$resaltar_var,
      no_resaltados = input$no_resaltados %||% "atenuar",
      quitar_individuos = bajo_calidad()$individuos,
      quitar_variables = bajo_calidad()$variables,
      color_individuos = input$color_ind %||% COLOR_FILAS,
      color_variables = input$color_var %||% COLOR_VECTOR,
      colores_individuos = colores_de("ind"),
      colores_variables = colores_de("var"),
      color_nombres_individuos = if (isFALSE(input$nombres_igual_ind)) input$color_nombres_ind %||% COLOR_TINTA,
      color_nombres_variables = if (isFALSE(input$nombres_igual_var)) input$color_nombres_var %||% COLOR_TINTA))

    grafico <- shiny::reactive(do.call(grafico_metabiplot, c(list(res()), dibujo())))
    conectar_grafico(output, session, "g_metabiplot", grafico, "metabiplot")

    lectura <- function(r, e) lectura_metabiplot(r, e)
    sintaxis <- shiny::reactive(do.call(sintaxis_metabiplot, c(list(res(), datos()$origen), dibujo())))
    conectar_comunes(output, input, session, res, lectura, ejes, sintaxis, "metabiplot")

    # Pestaña Tablas: un grupo a la vez, con todas sus tablas una debajo de otra
    shiny::observeEvent(names(res()$tablas), {
      grupos <- unique(grupo_tabla_metabiplot(names(res()$tablas)))
      shiny::updateSelectInput(session, "grupo_tablas", choices = grupos,
                               selected = if (isTRUE(input$grupo_tablas %in% grupos)) input$grupo_tablas else grupos[1])
    })
    # Pestaña Biplot de cada ocasión: una ocasión a la vez
    shiny::observeEvent(res(), {
      ocasiones <- dimnames(res()$motor$cubo)[[3]]
      shiny::updateSelectInput(session, "ocasion_biplot", choices = ocasiones,
                               selected = if (isTRUE(input$ocasion_biplot %in% ocasiones)) input$ocasion_biplot else ocasiones[1])
    })
    output$biplot_ocasion <- shiny::renderUI({
      shiny::req(input$ocasion_biplot %in% dimnames(res()$motor$cubo)[[3]])
      tablas <- biplot_ocasion_metabiplot(res(), input$ocasion_biplot)
      shiny::tagList(lapply(names(tablas), function(n) {
        shiny::div(style = "margin-bottom: 18px;", shiny::h5(n), tabla_resultados(tablas[[n]], 4))
      }))
    })

    output$tablas_del_grupo <- shiny::renderUI({
      tablas <- res()$tablas
      shiny::req(input$grupo_tablas)
      elegidas <- which(grupo_tabla_metabiplot(names(tablas)) == input$grupo_tablas)
      shiny::tagList(lapply(elegidas, function(i) {
        nombre <- names(tablas)[i]
        titulo <- if (grepl(":", nombre)) sub("^[^:]*:\\s*", "", nombre) else NULL
        shiny::div(style = "margin-bottom: 18px;",
                   if (length(elegidas) > 1) shiny::h5(titulo),
                   tabla_resultados(tablas[[i]], 4))
      }))
    })
    # El informe lleva el gráfico del método
    registrar_informe(session, function() res()$titulo,
                      graficos = function() list(grafico()),
                      tablas = function() res()$tablas,
                      lectura = function() traducir_lectura(lectura(res(), ejes())),
                      preparacion = function() res()$preparacion$X)
    res
  })
}
