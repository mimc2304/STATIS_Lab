# =============================================================================
# Módulo HJ Dinámico: la pantalla. El cálculo está en calculo_hj_dinamico.R
# (las funciones hjdinam_* de Jhanelly). Aquí solo se reúnen en el resultado
# común del grupo, se dibujan con hjdinam_grafico() y se conectan con la app.
# =============================================================================

#' @rawNamespace export(hjdinam_armar_cubo, hjdinam_referencia, hjdinam_proyectar_individuos)
#' @rawNamespace export(hjdinam_proyectar_variables, hjdinam_bondad_variables, hjdinam_cubo_a_largo)
#' @rawNamespace export(hjdinam_grafico)
NULL

# -----------------------------------------------------------------------------
# A) CÁLCULO
# -----------------------------------------------------------------------------

#' HJ-Biplot dinámico (Egido, 2015)
#'
#' Reúne las funciones `hjdinam_*` en el resultado común de K-tablas: el biplot
#' de la ocasión de referencia, las demás ocasiones proyectadas (individuos y
#' variables) y la bondad de ajuste de cada variable en cada ocasión.
#' @param datos data.frame en formato largo (una fila por individuo y ocasión).
#' @param individuo columna que identifica a los individuos.
#' @param variables variables del análisis.
#' @param ocasion columna de la ocasión (año, momento...).
#' @param referencia ocasión de referencia; `NULL` = la última.
#' @param estandarizar dividir por la desviación de la referencia.
#' @param particion `"HJ"`, `"GH"` o `"JK"`.
#' @param ejes plano de la bondad de ajuste.
#' @export
calcular_hj_dinamico <- function(datos, individuo, variables, ocasion, referencia = NULL,
                                 estandarizar = TRUE, particion = "HJ", ejes = c(1, 2)) {
  if (is.null(individuo) || !nzchar(individuo))
    stop("Elige la columna de los individuos: el HJ Dinámico sigue a cada individuo de una ocasión a otra.",
         call. = FALSE)
  if (identical(individuo, ocasion))
    stop("Los individuos y la ocasión deben ser columnas distintas.", call. = FALSE)
  variables <- setdiff(variables, c(individuo, ocasion))

  cubo <- hjdinam_armar_cubo(datos, individuo, variables, ocasion)
  ocasiones <- dimnames(cubo)[[3]]
  if (length(ocasiones) < 2) stop("Hacen falta al menos 2 ocasiones.", call. = FALSE)
  if (is.null(referencia) || !nzchar(referencia)) referencia <- utils::tail(ocasiones, 1)
  ref <- hjdinam_referencia(cubo, referencia, estandarizar, particion)
  ejes <- as.integer(ejes)
  if (length(ejes) != 2 || ejes[1] == ejes[2] || max(ejes) > ncol(ref$J))
    stop("El plano debe tener dos ejes distintos entre 1 y ", ncol(ref$J), ".", call. = FALSE)

  proy_ind <- hjdinam_proyectar_individuos(cubo, ref)
  proy_var <- hjdinam_proyectar_variables(cubo, ref)
  bondad <- hjdinam_bondad_variables(cubo, ref, ejes)

  inercia <- tabla_inercia(ref$valores_singulares^2)
  tray_ind <- hj_dinamico_trayectorias(proy_ind, "Individuo")
  tray_var <- hj_dinamico_trayectorias(proy_var, "Variable")
  ajuste <- data.frame(Ocasión = bondad$Situacion, Variable = bondad$Variable, `R²` = bondad$R2,
                       F = bondad$F, `p-valor` = bondad$p, check.names = FALSE)
  prep <- sprintf("Centrado%s con la media%s de la ocasión de referencia (%s); partición %s",
                  if (estandarizar) " y estandarizado" else "",
                  if (estandarizar) " y la desviación" else "", referencia, particion)

  res <- nuevo_resultado(
    "hj_dinamico", "HJ Dinámico", nombres = c(X = "Variables"),
    preparacion = list(X = prep),
    inercia = inercia,
    filas = list(X = como_coordenadas(ref$J)),
    variables = list(X = como_coordenadas(ref$H)),
    trayectorias = list(X = tray_ind),
    trayectorias_variables = list(X = tray_var),
    motor = list(cubo = cubo, ref = ref, proy_ind = proy_ind, proy_var = proy_var, bondad = bondad),
    llamada = list(individuo = individuo, variables = variables, ocasion = ocasion,
                   referencia = referencia, estandarizar = estandarizar, particion = particion,
                   ejes = ejes))
  res$tablas <- list(
    "Inercia de la referencia" = cbind(inercia[1], `Valor singular` = ref$valores_singulares[seq_len(nrow(inercia))],
                                       inercia[-1]),
    "Individuos de la referencia" = coordenadas_a_tabla(res$filas$X, "Individuo"),
    "Variables de la referencia" = coordenadas_a_tabla(res$variables$X, "Variable"),
    "Trayectorias de los individuos" = tray_ind,
    "Trayectorias de las variables" = tray_var,
    "Bondad de ajuste de las variables" = ajuste)
  res
}

# Cubo de coordenadas (elemento × eje × ocasión) -> data.frame Elemento, Ocasión, Eje 1, ...
hj_dinamico_trayectorias <- function(proy, nombre) {
  n <- dim(proy)[1]
  ocasiones <- dimnames(proy)[[3]]
  m <- do.call(rbind, lapply(ocasiones, function(s) matrix(proy[, , s], nrow = n)))
  como_trayectorias(m, rep(dimnames(proy)[[1]], length(ocasiones)), rep(ocasiones, each = n),
                    nombre = nombre)
}

# «Voltear» en las coordenadas que dibuja hjdinam_grafico()
hj_dinamico_voltear <- function(motor, ejes = integer()) {
  for (k in ejes) {
    motor$ref$J[, k] <- -motor$ref$J[, k]
    motor$ref$H[, k] <- -motor$ref$H[, k]
    motor$proy_ind[, k, ] <- -motor$proy_ind[, k, ]
    motor$proy_var[, k, ] <- -motor$proy_var[, k, ]
  }
  motor
}

#' Gráfico del HJ Dinámico desde el resultado de [calcular_hj_dinamico()]
#' @param res resultado (ya volteado, si se voltearon ejes).
#' @param mostrar,no_fiables,alfa opciones de [hjdinam_grafico()].
#' @param ... colores y resaltados de [hjdinam_grafico()] (`color_individuos`,
#'   `colores_individuos`, `resaltar_individuos`, `no_resaltados`...).
#' @export
grafico_hj_dinamico <- function(res, mostrar = "ambos", no_fiables = "ocultar", alfa = 0.05, ...) {
  m <- hj_dinamico_voltear(res$motor, res$volteados)
  hjdinam_grafico(m$ref, m$proy_ind, m$proy_var, m$bondad, ejes = res$llamada$ejes,
                  mostrar = mostrar, no_fiables = no_fiables, alfa = alfa, ...)
}

# Valores por defecto de los colores y resaltados de hjdinam_grafico(): la Sintaxis R
# solo escribe los que el usuario cambió. Es una función porque los colores del sello
# (sello_grafico.R) se cargan después de este archivo
dibujo_hjd_defecto <- function() {
  list(color_individuos = COLOR_FILAS, color_variables = COLOR_VECTOR,
       colores_individuos = NULL, colores_variables = NULL,
       color_nombres_individuos = NULL, color_nombres_variables = COLOR_TINTA,
       color_no_fiables = COLOR_ATENUADO,
       resaltar_individuos = NULL, resaltar_variables = NULL, no_resaltados = "atenuar")
}

# Argumentos del gráfico en texto de R, solo los distintos del valor por defecto
argumentos_dibujo_hjd <- function(dibujo) {
  defecto <- dibujo_hjd_defecto()
  a <- character()
  for (n in names(defecto)) {
    if (!n %in% names(dibujo)) next
    v <- dibujo[[n]]
    if (is.null(v)) {
      # NULL elegido a propósito donde el valor por defecto no lo es (nombres = color de su flecha)
      if (!is.null(defecto[[n]])) a <- c(a, paste(n, "= NULL"))
      next
    }
    if (identical(unname(v), defecto[[n]]) && is.null(names(v))) next
    if (n == "no_resaltados" && length(c(dibujo$resaltar_individuos, dibujo$resaltar_variables)) == 0) next
    texto <- if (!is.null(names(v))) {
      paste0("c(", paste(encodeString(names(v), quote = "\""), "=", encodeString(unname(v), quote = "\""),
                         collapse = ", "), ")")
    } else vector_a_r(v)
    a <- c(a, paste(n, "=", texto))
  }
  a
}

# Una llamada en varias líneas: un argumento por línea después de la primera
llamada_r <- function(inicio, argumentos) {
  sangria <- strrep(" ", nchar(inicio))
  n <- length(argumentos)
  if (!n) return(paste0(inicio, ")"))
  paste0(c(inicio, rep(sangria, n - 1)), argumentos, c(rep(",", n - 1), ")"))
}

#' Lectura guiada del HJ Dinámico
#' @param res resultado de [calcular_hj_dinamico()].
#' @param ejes plano.
#' @param alfa nivel de significación de la bondad de ajuste.
#' @export
lectura_hj_dinamico <- function(res, ejes = res$llamada$ejes, alfa = 0.05) {
  a <- res$llamada
  m <- res$motor
  lista <- function(x) paste(x, collapse = ", ")
  ocasiones <- dimnames(m$cubo)[[3]]
  frases <- c(
    sprintf("La ocasión de referencia es %s: su biplot (%s) es el mapa fijo sobre el que se proyectan las otras %d ocasiones.",
            a$referencia, a$particion, length(ocasiones) - 1),
    sprintf("El plano %d-%d recoge el %s de la inercia de la referencia.",
            ejes[1], ejes[2], pct(sum(res$inercia[[3]][ejes]))))

  b <- m$bondad
  fiables <- tapply(b$p < alfa, b$Variable, function(x) sum(x, na.rm = TRUE))
  total <- tapply(b$p, b$Variable, length)
  siempre <- names(fiables)[fiables == total]
  nunca <- names(fiables)[fiables == 0]
  algunas <- setdiff(names(fiables), c(siempre, nunca))
  if (length(siempre))
    frases <- c(frases, sprintf("Se ajusta%s al plano en todas las ocasiones (p < %s): %s.",
                                if (length(siempre) > 1) "n" else "", num(alfa, 2), lista(siempre)))
  for (v in algunas) {
    si <- b$Situacion[b$Variable == v & b$p < alfa]
    frases <- c(frases, sprintf("%s se ajusta al plano solo en: %s; en las demás ocasiones su flecha no es fiable.",
                                v, lista(si)))
  }
  if (length(nunca))
    frases <- c(frases, sprintf("%s no alcanza%s p < %s en ninguna ocasión: su posición en este plano no es fiable.",
                                lista(nunca), if (length(nunca) > 1) "n" else "", num(alfa, 2)))

  # Recorrido de cada individuo en el plano (suma de los tramos entre ocasiones seguidas)
  recorrido <- vapply(dimnames(m$proy_ind)[[1]], function(i) {
    xy <- t(m$proy_ind[i, ejes, ])
    xy <- xy[stats::complete.cases(xy), , drop = FALSE]
    if (nrow(xy) < 2) return(NA_real_)
    sum(sqrt(rowSums(diff(xy)^2)))
  }, numeric(1))
  if (any(!is.na(recorrido))) {
    frases <- c(frases, sprintf("El individuo que más se desplaza en el plano es %s (recorrido %s); el que menos, %s (%s).",
                                names(which.max(recorrido)), num(max(recorrido, na.rm = TRUE), 2),
                                names(which.min(recorrido)), num(min(recorrido, na.rm = TRUE), 2)))
  }
  c(frases, "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión.")
}

# Con un archivo, la ocasión y los individuos los elige la persona: no se propone ninguno.
# Los individuos pueden ser cualquier columna menos la ocasión; si ya eligió una válida,
# se conserva
hj_dinamico_individuos <- function(d, ocasion, actual = NULL) {
  cand <- setdiff(names(d$df), ocasion)
  list(opciones = c("(elige una columna)" = "", cand),
       elegida = if (isTRUE(actual %in% cand)) actual else "")
}

# Nivel de significación válido (si el valor no sirve, 0,05)
alfa_valido <- function(x) {
  a <- suppressWarnings(as.numeric(x))
  if (length(a) != 1 || is.na(a) || a <= 0 || a >= 1) 0.05 else a
}

#' Sintaxis R del HJ Dinámico
#' @param res resultado de [calcular_hj_dinamico()].
#' @param origen origen de los datos.
#' @param mostrar,no_fiables,alfa opciones del gráfico.
#' @param dibujo lista con los colores y resaltados de [hjdinam_grafico()]; solo se
#'   escriben los que cambian.
#' @export
sintaxis_hj_dinamico <- function(res, origen, mostrar = "ambos", no_fiables = "ocultar", alfa = 0.05,
                                 dibujo = list()) {
  a <- res$llamada
  opciones <- c(sprintf("mostrar = %s", arg_r(mostrar)), sprintf("no_fiables = %s", arg_r(no_fiables)),
                sprintf("alfa = %s", format(alfa)), argumentos_dibujo_hjd(dibujo))
  paste(c(
    "# HJ Dinámico (Egido, 2015)", sintaxis_paquete(), "", sintaxis_lectura(origen), "",
    "# Paso a paso, con las funciones del método",
    sprintf("cubo <- hjdinam_armar_cubo(datos, individuo = %s,", arg_r(a$individuo)),
    sprintf("                           variables = %s,", vector_a_r(a$variables, 39)),
    sprintf("                           situacion = %s)", arg_r(a$ocasion)),
    sprintf("ref <- hjdinam_referencia(cubo, referencia = %s, estandarizar = %s, tipo_particion = %s)",
            arg_r(a$referencia), a$estandarizar, arg_r(a$particion)),
    "proy_ind <- hjdinam_proyectar_individuos(cubo, ref)",
    "proy_var <- hjdinam_proyectar_variables(cubo, ref)",
    sprintf("bondad <- hjdinam_bondad_variables(cubo, ref, ejes = %s)", vector_a_r(a$ejes)),
    llamada_r("hjdinam_grafico(", c(sprintf("ref, proy_ind, proy_var, bondad, ejes = %s", vector_a_r(a$ejes)),
                                    opciones)),
    if (length(res$volteados)) sprintf("# En la app se voltearon los ejes %s: solo cambia el signo de esas coordenadas.",
                                       vector_a_r(res$volteados)),
    "",
    "# Lo mismo que muestra la app: gráfico, tablas y lectura guiada",
    sprintf("res <- calcular_hj_dinamico(datos, individuo = %s, variables = %s,", arg_r(a$individuo),
            vector_a_r(a$variables, 30)),
    sprintf("                            ocasion = %s, referencia = %s, estandarizar = %s,",
            arg_r(a$ocasion), arg_r(a$referencia), a$estandarizar),
    sprintf("                            particion = %s, ejes = %s)", arg_r(a$particion), vector_a_r(a$ejes)),
    if (length(res$volteados)) sprintf("res <- voltear_resultado(res, %s)", vector_a_r(res$volteados)),
    llamada_r("grafico_hj_dinamico(", c("res", opciones)),
    "res$tablas                     # pestaña Tablas",
    sprintf("lectura_hj_dinamico(res, alfa = %s)   # pestaña Lectura guiada", format(alfa))
  ), collapse = "\n")
}

# -----------------------------------------------------------------------------
# B) REGISTRO
# -----------------------------------------------------------------------------
#' @export
analisis_hj_dinamico <- function() {
  list(
    id = "hj_dinamico", titulo = "HJ Dinámico", grupo = "K-tablas", subgrupo = "K tablas",
    tambien_en = "Biplot", icono = "chart-line",
    descripcion = "HJ-Biplot de una ocasión de referencia con las trayectorias de individuos y variables en las demás",
    listo = TRUE,
    opciones_ui = mod_hj_dinamico_opciones_ui,
    resultados_ui = mod_hj_dinamico_resultados_ui,
    server = mod_hj_dinamico_server
  )
}

# -----------------------------------------------------------------------------
# C) PANEL DE OPCIONES
# -----------------------------------------------------------------------------
mod_hj_dinamico_opciones_ui <- function(id) {
  ns <- shiny::NS(id)
  eje <- function(nombre, etiqueta, valor) shiny::selectInput(ns(nombre), etiqueta, 1:2, selected = valor)
  shiny::tagList(
    encabezado_opciones("HJ Dinámico", "Egido (2015); Egido y Galindo (2015)"),
    seccion_opciones(
      "Tablas",
      shiny::selectInput(ns("ocasion"), "Ocasión (tercera vía)", choices = NULL),
      shiny::selectInput(ns("individuo"), "Individuos (obligatorio)", choices = NULL),
      shiny::selectizeInput(ns("var_x"), "Variables", choices = NULL, multiple = TRUE,
                            options = list(plugins = list("remove_button"), placeholder = "Elige variables")),
      shiny::p(class = "bl-help",
               "Hoja en formato largo: una columna con el individuo, una columna con la ocasión (año, momento) y una columna por variable. Cada fila es un individuo en una ocasión. Todos los individuos deben estar en todas las ocasiones, sin celdas vacías.")
    ),
    seccion_opciones(
      "Referencia",
      shiny::selectInput(ns("referencia"), "Ocasión de referencia", choices = NULL),
      shiny::selectInput(ns("particion"), "Partición", c("HJ" = "HJ", "GH" = "GH", "JK" = "JK"), selected = "HJ"),
      shiny::checkboxInput(ns("estandarizar"), "Estandarizar con la desviación de la referencia", TRUE),
      shiny::p(class = "bl-help",
               "El biplot se calcula con la ocasión de referencia. Las demás ocasiones se centran con su misma media (y desviación) y se proyectan sobre él.")
    ),
    seccion_opciones(
      "Trayectorias",
      shiny::radioButtons(ns("mostrar"), "Qué se dibuja",
                          c("Individuos y variables" = "ambos", "Solo individuos" = "individuos",
                            "Solo variables" = "variables"), selected = "ambos"),
      shiny::radioButtons(ns("no_fiables"), "Ocasiones en que una variable no se ajusta al plano",
                          c("Ocultar" = "ocultar", "Atenuar" = "atenuar"), selected = "ocultar", inline = TRUE),
      shiny::numericInput(ns("alfa"), "Nivel de significación", 0.05, min = 0.001, max = 0.5, step = 0.01),
      shiny::p(class = "bl-help",
               "Una variable se ajusta al plano en una ocasión si su regresión sobre los dos ejes tiene p menor que este nivel (prueba F).")
    ),
    seccion_opciones(
      "Colores",
      opciones_colores_hjd(ns, "ind", "Individuos", "Un color por individuo", COLOR_FILAS,
                           "Nombres del color de su punto", TRUE),
      opciones_colores_hjd(ns, "var", "Variables", "Un color por variable", COLOR_VECTOR,
                           "Nombres del color de su flecha", FALSE),
      shiny::conditionalPanel(
        sprintf("input['%s'] === 'atenuar'", ns("no_fiables")),
        colourpicker::colourInput(ns("color_no_fiables"), "Ocasiones en que la variable no se ajusta",
                                  COLOR_ATENUADO)),
      shiny::actionButton(ns("restablecer_colores"), "Restablecer colores", class = "btn-sm"),
      abierta = FALSE
    ),
    seccion_opciones(
      "Resaltar",
      shiny::p(class = "bl-help", "Solo cambia el dibujo: el análisis no se recalcula y el encuadre no se mueve."),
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
      shiny::p(class = "bl-help", "Voltear cambia solo la orientación: distancias, ángulos e inercia no cambian."),
      abierta = FALSE
    )
  )
}

# Colores de un tipo de elemento (individuos o variables): uno para todos o, además, el de
# los que la persona elija (sirve igual con 5 que con 500 elementos), y el de los nombres
opciones_colores_hjd <- function(ns, tipo, titulo, cada_uno, general, nombres, nombres_igual) {
  id <- function(x) ns(paste0(x, "_", tipo))
  shiny::tagList(
    shiny::tags$strong(titulo),
    shiny::radioButtons(id("modo_color"), NULL, c("Un solo color" = "uno", stats::setNames("cada", cada_uno)),
                        inline = TRUE),
    colourpicker::colourInput(id("color"), "Color", general),
    shiny::conditionalPanel(
      sprintf("input['%s'] === 'cada'", id("modo_color")),
      shiny::p(class = "bl-help", "Los que no elijas conservan el color de arriba."),
      shiny::selectizeInput(id("cambiar"), "Elegir el color de uno o varios", choices = NULL, multiple = TRUE,
                            options = list(plugins = list("remove_button"), placeholder = "Escribe o elige")),
      shiny::div(class = "bl-fila-2",
                 colourpicker::colourInput(id("color_cambiar"), NULL, "#e34948"),
                 shiny::actionButton(id("aplicar"), "Aplicar", class = "btn-sm")),
      shiny::uiOutput(id("propios"))),
    shiny::checkboxInput(id("nombres_igual"), nombres, nombres_igual),
    shiny::conditionalPanel(sprintf("!input['%s']", id("nombres_igual")),
                            colourpicker::colourInput(id("color_nombres"), "Color de los nombres", COLOR_TINTA))
  )
}

# -----------------------------------------------------------------------------
# D) PANEL DE RESULTADOS
# -----------------------------------------------------------------------------
mod_hj_dinamico_resultados_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    encabezado_resultados("HJ Dinámico"),
    shiny::uiOutput(ns("error")),
    shiny::div(
      class = "bl-card",
      do.call(shiny::tabsetPanel, c(list(
        shiny::tabPanel("Biplot dinámico", salida_grafico(ns, "g_dinamico"))),
        pestanas_comunes(ns, "hj_dinamico")))
    )
  )
}

# -----------------------------------------------------------------------------
# E) LÓGICA
# -----------------------------------------------------------------------------
mod_hj_dinamico_server <- function(id, datos, compartido = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    observar_tablas(session, datos, ocasion = TRUE)

    # Con un archivo, la ocasión y los individuos los elige la persona (observar_tablas()
    # propondría la primera columna nominal, que aquí suele ser la de los individuos). Con
    # una base de ejemplo se deja el reparto de su ficha (BLOQUES_EJEMPLO).
    ultima_carga <- -1L
    shiny::observeEvent(datos(), {
      d <- datos()
      # Si solo se editó la misma base (celdas, nominales), se conserva lo elegido
      if (identical(d$carga, ultima_carga)) return()
      ultima_carga <<- d$carga
      if (is.null(bloques_de(d))) {
        shiny::updateSelectInput(session, "ocasion", choices = c("(elige una columna)" = "", names(d$df)),
                                 selected = "")
        ind <- hj_dinamico_individuos(d, "")
        shiny::updateSelectInput(session, "individuo", choices = ind$opciones, selected = "")
      }
    }, priority = -1)
    # La lista de individuos se rehace al cambiar la ocasión (todas las columnas menos esa)
    shiny::observeEvent(input$ocasion, {
      d <- datos()
      shiny::req(d, input$ocasion %in% names(d$df))
      ind <- hj_dinamico_individuos(d, input$ocasion, shiny::isolate(input$individuo))
      shiny::updateSelectInput(session, "individuo", choices = ind$opciones, selected = ind$elegida)
    }, priority = -2)

    # Ocasiones de la columna elegida: la referencia propuesta es la última
    shiny::observeEvent(list(datos(), input$ocasion), {
      d <- datos()
      shiny::req(d, input$ocasion %in% names(d$df))
      niveles <- sort(unique(as.character(d$df[[input$ocasion]])))
      actual <- shiny::isolate(input$referencia)
      shiny::updateSelectInput(session, "referencia", choices = niveles,
                               selected = if (isTRUE(actual %in% niveles)) actual else utils::tail(niveles, 1))
    })
    # Hay tantos ejes como variables
    shiny::observeEvent(input$var_x, {
      k <- max(2L, length(input$var_x))
      shiny::updateSelectInput(session, "eje_h", choices = seq_len(k), selected = min(as.integer(input$eje_h %||% 1), k))
      shiny::updateSelectInput(session, "eje_v", choices = seq_len(k), selected = min(as.integer(input$eje_v %||% 2), k))
    }, ignoreNULL = FALSE)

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
        return(simpleError("Elige la columna de los individuos: el HJ Dinámico sigue a cada individuo de una ocasión a otra."))
      }
      shiny::req(input$referencia %in% as.character(df[[input$ocasion]]))
      calcular_seguro(calcular_hj_dinamico(df, ind, input$var_x, input$ocasion, input$referencia,
                                           isTRUE(input$estandarizar), input$particion %||% "HJ", ejes()))
    })
    output$error <- render_error(resultado)
    res <- resultado_volteado(resultado_valido(resultado), ejes, input)

    # ---- Colores y resaltados: solo cambian el dibujo, no recalculan ----
    nombres_hjd <- shiny::reactive(list(ind = rownames(res()$motor$ref$J), var = rownames(res()$motor$ref$H)))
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
    # Colores propios: solo con «Un color por individuo / variable», y solo los que se eligieron
    # (los demás conservan el color general). Con «Un solo color» se guardan por si se vuelve
    colores_de <- function(tipo) {
      if (!identical(input[[paste0("modo_color_", tipo)]], "cada")) return(NULL)
      p <- propios[[tipo]]
      p <- p[names(p) %in% nombres_hjd()[[tipo]]]
      if (length(p)) p else NULL
    }
    shiny::observeEvent(nombres_hjd(), {
      n <- nombres_hjd()
      for (s in c("resaltar", "cambiar")) {
        shiny::updateSelectizeInput(session, paste0(s, "_ind"), choices = n$ind,
                                    selected = intersect(shiny::isolate(input[[paste0(s, "_ind")]]), n$ind))
        shiny::updateSelectizeInput(session, paste0(s, "_var"), choices = n$var,
                                    selected = intersect(shiny::isolate(input[[paste0(s, "_var")]]), n$var))
      }
    })
    shiny::observeEvent(input$restablecer_colores, {
      for (tipo in c("ind", "var")) shiny::updateRadioButtons(session, paste0("modo_color_", tipo), selected = "uno")
      colourpicker::updateColourInput(session, "color_ind", value = COLOR_FILAS)
      colourpicker::updateColourInput(session, "color_var", value = COLOR_VECTOR)
      colourpicker::updateColourInput(session, "color_nombres_ind", value = COLOR_TINTA)
      colourpicker::updateColourInput(session, "color_nombres_var", value = COLOR_TINTA)
      colourpicker::updateColourInput(session, "color_no_fiables", value = COLOR_ATENUADO)
      shiny::updateCheckboxInput(session, "nombres_igual_ind", value = TRUE)
      shiny::updateCheckboxInput(session, "nombres_igual_var", value = FALSE)
      propios$ind <- character()
      propios$var <- character()
    })
    dibujo <- shiny::reactive(list(
      color_individuos = input$color_ind %||% COLOR_FILAS,
      color_variables = input$color_var %||% COLOR_VECTOR,
      colores_individuos = colores_de("ind"),
      colores_variables = colores_de("var"),
      color_nombres_individuos = if (isFALSE(input$nombres_igual_ind)) input$color_nombres_ind %||% COLOR_TINTA,
      color_nombres_variables = if (!isTRUE(input$nombres_igual_var)) input$color_nombres_var %||% COLOR_TINTA,
      color_no_fiables = input$color_no_fiables %||% COLOR_ATENUADO,
      resaltar_individuos = input$resaltar_ind,
      resaltar_variables = input$resaltar_var,
      no_resaltados = input$no_resaltados %||% "atenuar"))

    grafico <- shiny::reactive(do.call(grafico_hj_dinamico, c(
      list(res(), input$mostrar %||% "ambos", input$no_fiables %||% "ocultar", alfa_valido(input$alfa)),
      dibujo())))
    conectar_grafico(output, session, "g_dinamico", grafico, "hj_dinamico")

    lectura <- function(r, e) lectura_hj_dinamico(r, e, alfa_valido(input$alfa))
    sintaxis <- shiny::reactive(sintaxis_hj_dinamico(res(), datos()$origen, input$mostrar %||% "ambos",
                                                     input$no_fiables %||% "ocultar", alfa_valido(input$alfa),
                                                     dibujo()))
    conectar_comunes(output, input, session, res, lectura, ejes, sintaxis, "hj_dinamico")
    # El informe lleva el gráfico del método (el objeto BGL no tiene gráficos propios del HJ Dinámico)
    registrar_informe(session, function() res()$titulo,
                      graficos = function() list(grafico()),
                      tablas = function() res()$tablas,
                      lectura = function() traducir_lectura(lectura(res(), ejes())),
                      preparacion = function() res()$preparacion$X)
    res
  })
}
