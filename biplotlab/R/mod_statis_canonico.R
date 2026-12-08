# =============================================================================
# Pantalla del STATIS Canónico (Marlon). El cálculo está en
# calculo_statis_canonico.R. Dos formas de dar las tablas:
#   - Una tabla por ocasión: hoja en formato largo con columna de ocasión y de grupo.
#   - Bloques de variables: una sola hoja (una fila por individuo) y varios
#     bloques de columnas, como la base de cacao.
# =============================================================================

#' @export
analisis_statis_canonico <- function() {
  list(
    id = "statis_canonico", titulo = "STATIS Canónico", grupo = "K-tablas", subgrupo = "K tablas",
    icono = "table-cells",
    descripcion = "Grupos definidos a priori en varias tablas: estructura común de las distancias de Mahalanobis entre las medias",
    listo = TRUE,
    opciones_ui = mod_statis_canonico_opciones_ui,
    resultados_ui = mod_statis_canonico_resultados_ui,
    server = mod_statis_canonico_server
  )
}

# ------------------------------------------------------------------ Opciones --

mod_statis_canonico_opciones_ui <- function(id) {
  ns <- shiny::NS(id)
  ayuda <- function(...) shiny::p(class = "bl-help", ...)
  shiny::tagList(
    encabezado_opciones("STATIS Canónico", "Vallejo-Arboleda, Vicente-Villardón y Galindo-Villardón (2007)"),
    seccion_opciones(
      "Datos de entrada",
      shiny::radioButtons(ns("estructura"), "¿Cómo vienen las tablas?",
                          c("Una tabla por ocasión (formato largo)" = "ocasiones",
                            "Bloques de variables (una sola hoja)" = "bloques")),
      shiny::selectInput(ns("grupo"), "Grupos (obligatorio)", choices = NULL),
      ayuda("Los grupos se definen antes del análisis (tratamientos, regiones...). Deben estar en todas las tablas y con el mismo número de individuos."),
      shiny::conditionalPanel(
        "input.estructura == 'ocasiones'", ns = ns,
        shiny::selectInput(ns("ocasion"), "Ocasión (tercera vía)", choices = NULL),
        shiny::selectizeInput(ns("var_x"), "Variables", choices = NULL, multiple = TRUE,
                              options = list(plugins = list("remove_button"), placeholder = "Elige variables")),
        ayuda("Una fila por individuo y ocasión. Los individuos pueden cambiar entre ocasiones.")),
      shiny::conditionalPanel(
        "input.estructura == 'bloques'", ns = ns,
        shiny::numericInput(ns("n_bloques"), "Número de bloques", 3, min = 2, max = 8, step = 1),
        shiny::uiOutput(ns("bloques_ui")),
        ayuda("Una fila por individuo. Cada bloque es una tabla; los bloques pueden tener variables distintas.")),
      ayuda("En cada tabla hacen falta más individuos que grupos + variables, para poder invertir la covarianza dentro de los grupos.")
    ),
    seccion_opciones(
      "Preparación",
      shiny::selectInput(ns("prep_x"), NULL, PREPARACIONES_CANONICO, selected = "parcial"),
      ayuda("La distancia de Mahalanobis no depende de la escala: la preparación solo cambia las unidades de las variables en el biplot. El artículo estandariza cada tabla.")),
    opciones_plano(ns),
    opciones_destacar(ns),
    seccion_opciones(
      "Trayectorias",
      shiny::selectInput(ns("tray_que"), "Qué se proyecta",
                         c("Variables en cada tabla (biplot)" = "variables.X",
                           "Grupos en cada tabla (trayectorias clásicas)" = "individuos.X")),
      shiny::selectizeInput(ns("tray_ocasiones"), "Tablas", choices = NULL, multiple = TRUE,
                            options = list(plugins = list("remove_button"), placeholder = "Todas")),
      shiny::checkboxInput(ns("tray_conectar"), "Unir las posiciones del mismo elemento", TRUE),
      abierta = FALSE
    )
  )
}

# ----------------------------------------------------------------- Resultados --

mod_statis_canonico_resultados_ui <- function(id) {
  ns <- shiny::NS(id)
  nota <- function(...) shiny::p(class = "bl-help", ...)
  shiny::tagList(
    encabezado_resultados("STATIS Canónico"),
    shiny::uiOutput(ns("error")),
    shiny::div(
      class = "bl-card",
      do.call(shiny::tabsetPanel, c(list(
        shiny::tabPanel("Interestructura",
                        salida_grafico(ns, "g_inter"),
                        nota("Cada tabla es una flecha: flechas largas y juntas indican que la estructura de diferencias entre grupos se repite."),
                        salida_grafico(ns, "g_pesos", plano = FALSE),
                        salida_grafico(ns, "g_rv", plano = FALSE)),
        shiny::tabPanel("Compromiso",
                        salida_grafico(ns, "g_ind"),
                        nota("Medias de compromiso de los grupos: la distancia entre ellas aproxima la distancia de Mahalanobis común a todas las tablas."),
                        salida_grafico(ns, "g_inercia", plano = FALSE)),
        shiny::tabPanel("Biplot",
                        salida_grafico(ns, "g_biplot"),
                        nota("Proyecta el punto de una variable en una tabla sobre la flecha de un grupo: aproxima el efecto de ese grupo en esa variable en esa tabla.")),
        shiny::tabPanel("Trayectorias", salida_grafico(ns, "g_tray"))),
        pestanas_comunes(ns, "statis_canonico")))
    )
  )
}

# -------------------------------------------------------------------- Servidor --

mod_statis_canonico_server <- function(id, datos, compartido = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    propuesta <- shiny::reactiveVal(NULL)   # bloques de la base de ejemplo

    shiny::observeEvent(datos(), {
      d <- datos()
      num <- variables_numericas(d)
      b <- bloques_de(d)
      via <- columnas_via(d)
      cand <- union(via, names(d$df))
      grupo <- b$grupo %||% utils::head(setdiff(via, cand[1]), 1)
      if (!length(grupo)) grupo <- cand[1]
      shiny::updateSelectInput(session, "grupo", choices = cand, selected = grupo)
      shiny::updateSelectInput(session, "ocasion", choices = setdiff(cand, grupo),
                               selected = b$ocasion %||% utils::head(setdiff(cand, grupo), 1))
      shiny::updateSelectizeInput(session, "var_x", choices = num,
                                  selected = if (!is.null(b)) intersect(b$x, num) else setdiff(num, via))
      if (!is.null(b$bloques)) {
        propuesta(b$bloques)
        shiny::updateRadioButtons(session, "estructura", selected = "bloques")
        shiny::updateNumericInput(session, "n_bloques", value = length(b$bloques))
      } else {
        propuesta(NULL)
        shiny::updateRadioButtons(session, "estructura", selected = "ocasiones")
      }
      if (!is.null(b$preparacion_x) && b$preparacion_x %in% PREPARACIONES_CANONICO) {
        shiny::updateSelectInput(session, "prep_x", selected = b$preparacion_x)
      }
    })

    # Un nombre y un selector de variables por bloque
    output$bloques_ui <- shiny::renderUI({
      shiny::req(datos())
      num <- variables_numericas(datos())
      k <- max(2L, min(8L, as.integer(input$n_bloques %||% 3)))
      prop <- propuesta()
      shiny::tagList(lapply(seq_len(k), function(i) {
        nombre <- shiny::isolate(input[[paste0("bloque_nombre_", i)]]) %||%
          (if (i <= length(prop)) names(prop)[i] else paste("Bloque", i))
        vars <- shiny::isolate(input[[paste0("bloque_vars_", i)]]) %||%
          (if (i <= length(prop)) prop[[i]] else character())
        shiny::div(class = "bl-bloque",
                   shiny::textInput(ns(paste0("bloque_nombre_", i)), sprintf("Nombre del bloque %d", i), nombre),
                   shiny::selectizeInput(ns(paste0("bloque_vars_", i)), NULL, choices = num,
                                         selected = intersect(vars, num), multiple = TRUE,
                                         options = list(plugins = list("remove_button"), placeholder = "Variables del bloque")))
      }))
    })
    # Al cargar otra base se olvidan los bloques anteriores
    shiny::observeEvent(propuesta(), {
      prop <- propuesta()
      for (i in seq_along(prop)) {
        shiny::updateTextInput(session, paste0("bloque_nombre_", i), value = names(prop)[i])
        shiny::updateSelectizeInput(session, paste0("bloque_vars_", i), selected = prop[[i]])
      }
    }, ignoreNULL = TRUE)

    bloques <- shiny::reactive({
      k <- max(2L, min(8L, as.integer(input$n_bloques %||% 3)))
      b <- lapply(seq_len(k), function(i) input[[paste0("bloque_vars_", i)]] %||% character())
      nombres <- vapply(seq_len(k), function(i) {
        n <- trimws(input[[paste0("bloque_nombre_", i)]] %||% "")
        if (nzchar(n)) n else paste("Bloque", i)
      }, "")
      stats::setNames(b, nombres)
    })

    ejes <- ejes_del_plano(input, session)

    resultado <- shiny::reactive({
      if (is.null(datos())) return(simpleError("Primero carga una base de datos en el panel Datos."))
      df <- datos()$df
      shiny::req(input$grupo %in% names(df))
      calcular_seguro(if (identical(input$estructura, "bloques")) {
        b <- bloques()
        if (any(lengths(b) == 0)) stop("Cada bloque necesita al menos una variable.", call. = FALSE)
        statis_canonico_bloques(df, b, input$grupo, input$prep_x, input$ejes %||% 2)
      } else {
        shiny::req(input$ocasion %in% names(df))
        if (length(input$var_x) < 1) stop("Elige al menos una variable.", call. = FALSE)
        statis_canonico(df, input$var_x, input$ocasion, input$grupo, input$prep_x, input$ejes %||% 2)
      })
    })
    output$error <- render_error(resultado)
    res <- resultado_volteado(resultado_valido(resultado), ejes, input)
    observar_ocasiones(session, res)
    observar_destacar(session, shiny::reactive(elementos_trayectorias(res(), input)))

    conectar_grafico(output, session, "g_inter", shiny::reactive(
      grafico_interestructura(res()$interestructura$X, "Interestructura de las tablas")),
      "statis_canonico_interestructura")
    conectar_grafico(output, session, "g_pesos", shiny::reactive(
      grafico_pesos(res()$interestructura$X)), "statis_canonico_pesos", plano = FALSE)
    conectar_grafico(output, session, "g_rv", shiny::reactive(
      grafico_rv(res()$interestructura$X)), "statis_canonico_rv", plano = FALSE)
    conectar_grafico(output, session, "g_ind", shiny::reactive(
      grafico_individuos(res(), ejes(), input$etiquetas, input$tam_texto) +
        ggplot2::labs(title = "Compromiso: medias de los grupos",
                      subtitle = "Distancias entre puntos ≈ distancias de Mahalanobis comunes a todas las tablas")),
      "statis_canonico_medias")
    conectar_grafico(output, session, "g_inercia", shiny::reactive(
      grafico_inercia(res())), "statis_canonico_inercia", plano = FALSE)
    conectar_grafico(output, session, "g_biplot", shiny::reactive(
      grafico_biplot_canonico(res(), ejes(), input$etiquetas, input$tam_texto,
                              conectar = isTRUE(input$tray_conectar), ocasiones = input$tray_ocasiones,
                              destacados = if (identical(input$tray_que, "variables.X")) input$destacar,
                              resto = input$destacar_resto %||% "atenuar")),
      "statis_canonico_biplot")
    conectar_grafico(output, session, "g_tray", shiny::reactive(
      grafico_trayectorias_input(res(), input, ejes())), "statis_canonico_trayectorias")

    conectar_comunes(output, input, session, res, lectura_statis_canonico, ejes,
                     shiny::reactive(sintaxis_statis_canonico(res(), datos()$origen)), "statis_canonico")
    res
  })
}

# ----------------------------------------------------------------- Sintaxis R --

#' Sintaxis R del STATIS Canónico
#' @param res resultado de [statis_canonico()] o [statis_canonico_bloques()].
#' @param origen origen de los datos.
#' @export
sintaxis_statis_canonico <- function(res, origen) {
  a <- res$llamada
  llamada <- if (!is.null(a$bloques)) c(
    "bloques <- list(",
    paste0("  ", sprintf("%s = %s", encodeString(names(a$bloques), quote = "`"),
                         vapply(a$bloques, vector_a_r, "", sangria = 6)),
           c(rep(",", length(a$bloques) - 1), "")),
    ")",
    sprintf("res <- statis_canonico_bloques(datos, bloques, grupo = %s,", arg_r(a$grupo)),
    sprintf("                               preparacion = %s, ejes = %d)", arg_r(a$preparacion_x), as.integer(a$ejes)))
  else c(
    "res <- statis_canonico(",
    "  datos,",
    sprintf("  variables = %s,", vector_a_r(a$variables, 16)),
    sprintf("  ocasion = %s, grupo = %s,", arg_r(a$ocasion), arg_r(a$grupo)),
    sprintf("  preparacion = %s, ejes = %d", arg_r(a$preparacion_x), as.integer(a$ejes)),
    ")")
  paste(c(
    "# STATIS Canónico (Vallejo-Arboleda, Vicente-Villardón y Galindo-Villardón, 2007)",
    sintaxis_paquete(), "", sintaxis_lectura(origen), "",
    llamada,
    "res",
    "res$tablas$`Pesos y cos²`",
    "res$tablas$`Compromiso: medias de los grupos`",
    "res$tablas$`Calidad de las variables en cada tabla`",
    "grafico_interestructura(res$interestructura$X)   # mapa de las tablas",
    "grafico_pesos(res$interestructura$X)             # pesos y cos²",
    "grafico_individuos(res)                          # medias de compromiso",
    "grafico_biplot_canonico(res)                     # biplot con las trayectorias de las variables",
    "grafico_trayectorias(res, tipo = \"individuos\")   # trayectorias clásicas de los grupos",
    if (length(res$volteados)) sprintf("# Voltear ejes: grafico_biplot_canonico(voltear_resultado(res, %s))",
                                       vector_a_r(res$volteados)),
    "",
    "# Comprobaciones: X̄_k = A^c B̃_kᵀ y A^c es el baricentro de las trayectorias de los grupos",
    "res$control"
  ), collapse = "\n")
}
