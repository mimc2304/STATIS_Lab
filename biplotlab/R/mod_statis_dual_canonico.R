# =============================================================================
# Pantalla del STATIS DUAL Canónico (Marlon). El cálculo está en
# calculo_statis_dual_canonico.R. Hoja en formato largo: una fila por individuo
# y ocasión, con una columna de ocasión y otra de grupo; las mismas variables en
# todas las ocasiones.
# =============================================================================

#' @export
analisis_statis_dual_canonico <- function() {
  list(
    id = "statis_dual_canonico", titulo = "DUAL Canónico", grupo = "K-tablas", subgrupo = "K tablas",
    icono = "table-columns",
    descripcion = "Grupos definidos a priori con las mismas variables en varias ocasiones: sistema de referencia canónico común y trayectorias de las medias",
    listo = TRUE,
    opciones_ui = mod_statis_dual_canonico_opciones_ui,
    resultados_ui = mod_statis_dual_canonico_resultados_ui,
    server = mod_statis_dual_canonico_server
  )
}

# ------------------------------------------------------------------ Opciones --

mod_statis_dual_canonico_opciones_ui <- function(id) {
  ns <- shiny::NS(id)
  ayuda <- function(...) shiny::p(class = "bl-help", ...)
  shiny::tagList(
    encabezado_opciones("STATIS DUAL Canónico", "Vallejo, Vicente, Galindo et al. (2008)"),
    seccion_opciones(
      "Datos de entrada",
      shiny::selectInput(ns("grupo"), "Grupos (obligatorio)", choices = NULL),
      ayuda("Los grupos se definen antes del análisis (tratamientos, regiones...). Deben estar en todas las ocasiones y con el mismo número de individuos."),
      shiny::selectInput(ns("ocasion"), "Ocasión (tercera vía)", choices = NULL),
      shiny::selectizeInput(ns("var_x"), "Variables (las mismas en todas las ocasiones)", choices = NULL, multiple = TRUE,
                            options = list(plugins = list("remove_button"), placeholder = "Elige variables")),
      ayuda("Una fila por individuo y ocasión. Los individuos pueden cambiar entre ocasiones; las variables no.")
    ),
    seccion_opciones(
      "Preparación y métrica",
      shiny::selectInput(ns("prep_x"), "Preparación", PREPARACIONES_DUAL_CANONICO, selected = "global"),
      ayuda("La parte canónica no depende de la escala: la preparación solo cambia las unidades de las flechas de las variables. El artículo solo centra."),
      shiny::selectInput(ns("metrica"), "Métrica de los grupos", METRICAS_DUAL_CANONICO, selected = "media"),
      ayuda("Inversa de la covarianza común dentro de los grupos. El artículo usa la media en su ejemplo; el consenso da más peso a las ocasiones con covarianzas parecidas."),
      shiny::checkboxInput(ns("normalizar"), "Normalizar cada ocasión (RV)", TRUE),
      ayuda("Recomendado: así ninguna ocasión domina el compromiso solo por separar más a los grupos.")),
    opciones_plano(ns),
    opciones_destacar(ns),
    seccion_opciones(
      "Trayectorias",
      shiny::selectInput(ns("tray_que"), "Qué se proyecta",
                         c("Medias de los grupos en cada ocasión (biplot)" = "individuos.X",
                           "Variables en cada ocasión (trayectorias clásicas)" = "variables.X")),
      shiny::selectizeInput(ns("tray_ocasiones"), "Ocasiones", choices = NULL, multiple = TRUE,
                            options = list(plugins = list("remove_button"), placeholder = "Todas")),
      shiny::checkboxInput(ns("tray_conectar"), "Unir las posiciones del mismo elemento", TRUE),
      abierta = FALSE
    )
  )
}

# ----------------------------------------------------------------- Resultados --

mod_statis_dual_canonico_resultados_ui <- function(id) {
  ns <- shiny::NS(id)
  nota <- function(...) shiny::p(class = "bl-help", ...)
  shiny::tagList(
    encabezado_resultados("STATIS DUAL Canónico"),
    shiny::uiOutput(ns("error")),
    shiny::div(
      class = "bl-card",
      do.call(shiny::tabsetPanel, c(list(
        shiny::tabPanel("Interestructura",
                        salida_grafico(ns, "g_inter"),
                        nota("Cada ocasión es una flecha: flechas largas y juntas indican una estructura común de covariación entre los grupos."),
                        salida_grafico(ns, "g_pesos", plano = FALSE),
                        salida_grafico(ns, "g_rv", plano = FALSE)),
        shiny::tabPanel("Compromiso",
                        salida_grafico(ns, "g_var"),
                        nota("Variables compromiso: el sistema de referencia común a todas las ocasiones. Una flecha larga indica una variable que separa mucho a los grupos."),
                        salida_grafico(ns, "g_inercia", plano = FALSE)),
        shiny::tabPanel("Biplot",
                        salida_grafico(ns, "g_biplot"),
                        nota("Proyecta la media de un grupo en una ocasión sobre la flecha de una variable: aproxima el valor de esa variable en ese grupo y esa ocasión.")),
        shiny::tabPanel("Trayectorias", salida_grafico(ns, "g_tray"))),
        pestanas_comunes(ns, "statis_dual_canonico")))
    )
  )
}

# -------------------------------------------------------------------- Servidor --

mod_statis_dual_canonico_server <- function(id, datos, compartido = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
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
      if (!is.null(b$preparacion_x) && b$preparacion_x %in% PREPARACIONES_DUAL_CANONICO) {
        shiny::updateSelectInput(session, "prep_x", selected = b$preparacion_x)
      }
    })

    ejes <- ejes_del_plano(input, session)

    resultado <- shiny::reactive({
      if (is.null(datos())) return(simpleError("Primero carga una base de datos en el panel Datos."))
      df <- datos()$df
      shiny::req(input$grupo %in% names(df), input$ocasion %in% names(df))
      calcular_seguro({
        if (length(input$var_x) < 2) stop("Elige al menos 2 variables.", call. = FALSE)
        statis_dual_canonico(df, input$var_x, input$ocasion, input$grupo, input$prep_x,
                             input$metrica %||% "media", isTRUE(input$normalizar), input$ejes %||% 2)
      })
    })
    output$error <- render_error(resultado)
    res <- resultado_volteado(resultado_valido(resultado), ejes, input)
    observar_ocasiones(session, res)
    observar_destacar(session, shiny::reactive(elementos_trayectorias(res(), input)))

    conectar_grafico(output, session, "g_inter", shiny::reactive(
      grafico_interestructura(res()$interestructura$X, "Interestructura de las ocasiones")),
      "statis_dual_canonico_interestructura")
    conectar_grafico(output, session, "g_pesos", shiny::reactive(
      grafico_pesos(res()$interestructura$X)), "statis_dual_canonico_pesos", plano = FALSE)
    conectar_grafico(output, session, "g_rv", shiny::reactive(
      grafico_rv(res()$interestructura$X)), "statis_dual_canonico_rv", plano = FALSE)
    conectar_grafico(output, session, "g_var", shiny::reactive(
      grafico_biplot_dual_canonico(res(), ejes(), input$etiquetas, input$tam_texto, mostrar = "variables")),
      "statis_dual_canonico_variables")
    conectar_grafico(output, session, "g_inercia", shiny::reactive(
      grafico_inercia(res())), "statis_dual_canonico_inercia", plano = FALSE)
    conectar_grafico(output, session, "g_biplot", shiny::reactive(
      grafico_biplot_dual_canonico(res(), ejes(), input$etiquetas, input$tam_texto,
                                   conectar = isTRUE(input$tray_conectar), ocasiones = input$tray_ocasiones,
                                   destacados = if (identical(input$tray_que, "individuos.X")) input$destacar,
                                   resto = input$destacar_resto %||% "atenuar")),
      "statis_dual_canonico_biplot")
    conectar_grafico(output, session, "g_tray", shiny::reactive(
      grafico_trayectorias_input(res(), input, ejes())), "statis_dual_canonico_trayectorias")

    conectar_comunes(output, input, session, res, lectura_statis_dual_canonico, ejes,
                     shiny::reactive(sintaxis_statis_dual_canonico(res(), datos()$origen)), "statis_dual_canonico")
    res
  })
}

# ----------------------------------------------------------------- Sintaxis R --

#' Sintaxis R del STATIS DUAL Canónico
#' @param res resultado de [statis_dual_canonico()].
#' @param origen origen de los datos.
#' @export
sintaxis_statis_dual_canonico <- function(res, origen) {
  a <- res$llamada
  paste(c(
    "# STATIS DUAL Canónico (Vallejo, Vicente, Galindo, Fernández, Fernández y Bécares, 2008)",
    sintaxis_paquete(), "", sintaxis_lectura(origen), "",
    "res <- statis_dual_canonico(",
    "  datos,",
    sprintf("  variables = %s,", vector_a_r(a$variables, 16)),
    sprintf("  ocasion = %s, grupo = %s,", arg_r(a$ocasion), arg_r(a$grupo)),
    sprintf("  preparacion = %s, metrica = %s,", arg_r(a$preparacion_x), arg_r(a$metrica)),
    sprintf("  normalizar = %s, ejes = %d", if (isTRUE(a$normalizar)) "TRUE" else "FALSE", as.integer(a$ejes)),
    ")",
    "res",
    "res$tablas$`Pesos y cos²`",
    "res$tablas$`Variables compromiso`",
    "res$tablas$`Medias de los grupos en cada ocasión`",
    "res$tablas$`Calidad de las trayectorias de los grupos`",
    "grafico_interestructura(res$interestructura$X)                  # mapa de las ocasiones",
    "grafico_biplot_dual_canonico(res, mostrar = \"variables\")       # variables compromiso",
    "grafico_biplot_dual_canonico(res)                               # biplot con las trayectorias de los grupos",
    "grafico_trayectorias(res, tipo = \"variables\")                   # trayectorias clásicas de las variables",
    if (length(res$volteados)) sprintf("# Voltear ejes: grafico_biplot_dual_canonico(voltear_resultado(res, %s))",
                                       vector_a_r(res$volteados)),
    "",
    "# Comprobaciones: X̄_k = A_k (B^c)ᵀ (ec. 10), B^c es el baricentro de las trayectorias clásicas y R_c = X̃ᵀX̃ (ec. 9)",
    "res$control"
  ), collapse = "\n")
}
