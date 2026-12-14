# =============================================================================
# Lectura de datos (CSV, TXT, TSV, XLS, XLSX) y bases de ejemplo.
# =============================================================================

#' Leer una base de datos para el análisis
#'
#' Detecta el formato por la extensión:
#' - CSV, TXT, TSV: detecta solo el separador (coma, punto y coma o tabulador)
#'   y el separador decimal; acepta UTF-8 y Latin-1 (los típicos de Excel en
#'   Windows).
#' - XLS, XLSX: Excel (la hoja que se indique).
#' - SAV, ZSAV, POR: SPSS. DTA: Stata. Los valores perdidos definidos por el
#'   usuario pasan a `NA`.
#' - PARQUET: Apache Parquet.
#'
#' @param ruta ruta del archivo.
#' @param hoja hoja de Excel (nombre o número). Por defecto, la primera.
#' @param nombres_filas si es `TRUE`, la primera columna pasa a ser el nombre de
#'   cada individuo (como "File includes row names" en MULTBIPLOT).
#' @param nombre_original nombre del archivo, si `ruta` es un temporal (Shiny).
#' @param etiquetas solo SPSS y Stata: si es `TRUE`, una variable cuyos valores
#'   tienen todos etiqueta (p. ej. 1 = "Hombre", 2 = "Mujer") se lee con las
#'   etiquetas, como texto, y queda como nominal. Si es `FALSE`, se leen los
#'   códigos numéricos.
#' @export
leer_datos <- function(ruta, hoja = NULL, nombres_filas = TRUE, nombre_original = ruta,
                       etiquetas = TRUE) {
  ext <- tolower(tools::file_ext(nombre_original))
  datos <- switch(
    ext,
    xls = , xlsx = as.data.frame(readxl::read_excel(ruta, sheet = hoja %||% 1),
                                 check.names = FALSE),
    csv = , txt = , tsv = , dat = leer_texto(ruta),
    sav = , zsav = convertir_etiquetadas(haven::read_sav(ruta), etiquetas),
    por = convertir_etiquetadas(haven::read_por(ruta), etiquetas),
    dta = convertir_etiquetadas(haven::read_dta(ruta), etiquetas),
    parquet = convertir_columnas(nanoparquet::read_parquet(ruta)),
    stop("Formato no soportado: .", ext,
         ". Usa CSV, TXT, Excel (XLS, XLSX), SPSS (SAV), Stata (DTA) o Parquet.", call. = FALSE)
  )
  if (!ncol(datos)) stop("El archivo no tiene columnas.", call. = FALSE)
  names(datos) <- trimws(names(datos))
  # Texto: quitar espacios sobrantes (p. ej. nombres de cantones con espacios al final)
  for (j in seq_along(datos)) {
    if (is.character(datos[[j]])) datos[[j]] <- trimws(datos[[j]])
  }
  if (nombres_filas) datos <- primera_columna_a_nombres(datos)
  datos
}

# Formatos con extensiones (SPSS, Stata, Parquet) -> data.frame simple de R:
# números, texto y nada más (sin atributos que estorben a las tablas y gráficos)
convertir_columnas <- function(datos) {
  datos <- as.data.frame(datos, check.names = FALSE, stringsAsFactors = FALSE)
  for (j in seq_along(datos)) {
    x <- datos[[j]]
    if (is.factor(x) || inherits(x, c("Date", "POSIXt", "difftime", "hms"))) {
      x <- as.character(x)
    } else if (is.logical(x)) {
      x <- as.character(x)
    } else if (inherits(x, "integer64")) {
      x <- as.numeric(x)
    }
    attributes(x) <- NULL
    datos[[j]] <- x
  }
  datos
}

# SPSS / Stata: variables con etiquetas de valor
convertir_etiquetadas <- function(datos, etiquetas = TRUE) {
  datos <- as.data.frame(datos, check.names = FALSE, stringsAsFactors = FALSE)
  for (j in seq_along(datos)) {
    x <- datos[[j]]
    if (haven::is.labelled(x)) {
      codigos <- attr(x, "labels")
      valores <- unique(stats::na.omit(as.vector(haven::zap_labels(x))))
      if (isTRUE(etiquetas) && length(codigos) && length(valores) && all(valores %in% codigos)) {
        x <- as.character(haven::as_factor(x, levels = "labels"))
      } else {
        x <- as.vector(haven::zap_labels(x))
      }
    }
    if (is.character(x)) x[!nzchar(trimws(x))] <- NA   # SPSS guarda vacíos como ""
    datos[[j]] <- x
  }
  convertir_columnas(datos)
}

leer_texto <- function(ruta) {
  lineas <- readLines(ruta, n = 5, warn = FALSE)
  codif <- if (all(validUTF8(lineas))) "UTF-8" else "latin1"
  lineas <- if (codif == "latin1") iconv(lineas, "latin1", "UTF-8") else enc2utf8(lineas)
  cab <- lineas[1]
  cuenta <- c("\t" = lengths(regmatches(cab, gregexpr("\t", cab))),
              ";"  = lengths(regmatches(cab, gregexpr(";", cab))),
              ","  = lengths(regmatches(cab, gregexpr(",", cab))))
  sep <- names(which.max(cuenta))
  if (max(cuenta) == 0) sep <- ""
  muestra <- paste(lineas[-1], collapse = "\n")
  dec <- if (sep != "," && grepl("[0-9],[0-9]", muestra) && !grepl("[0-9]\\.[0-9]", muestra)) "," else "."
  utils::read.table(ruta, header = TRUE, sep = sep, dec = dec, quote = "\"'",
                    check.names = FALSE, stringsAsFactors = FALSE,
                    fileEncoding = if (codif == "UTF-8") "UTF-8-BOM" else "latin1",
                    comment.char = "", na.strings = c("NA", "", "."), strip.white = TRUE)
}

primera_columna_a_nombres <- function(datos) {
  id <- as.character(datos[[1]])
  if (anyNA(id)) id[is.na(id)] <- paste0("Fila", which(is.na(id)))
  if (anyDuplicated(id)) {
    # Puede ser una ocasión o un grupo (formato largo de K-tablas): se conserva como columna
    warning("La primera columna tiene nombres repetidos; se numeraron para distinguirlos y la columna se conservó (por ejemplo, para usarla como ocasión).",
            call. = FALSE)
    id <- make.unique(id, sep = "_")
  } else {
    datos <- datos[-1]
  }
  rownames(datos) <- id
  datos
}

#' Bases de ejemplo
#'
#' - `"pisa"`: 90 países × indicadores PISA 2025. `REGION` sirve como
#'   variable de grupo.
#' - `"cantones"`: 218 cantones del Ecuador × 10 variables de energía.
#'   Incluye el atípico URBINA JADO.
#' - `"iris"`: 150 flores × 4 medidas; `Species` es el grupo (Canónico,
#'   Logístico, DPCA, Disjoint, Cenet).
#' - `"cesped"`: césped de Seber, 3 respuestas con dos factores (tratamiento y
#'   temperatura) para el Canónico / MANOVA-Biplot.
#' - `"ontario"`: 18 genotipos × 9 ambientes de Ontario 1993 (GGE-Biplot).
#' - `"victimizacion"`: encuesta de victimización del INEC,
#'   variables I5301, I5304 e I5309 (HJ-Biplot neutrosófico).
#' - `"riano"`: fitoplancton del embalse de Riaño (1991), 70 muestras (10 fechas ×
#'   7 niveles) × 13 grupos taxonómicos; `Fecha`, `Nivel` y `Regimen` sirven para
#'   pintar (Galindo et al., 1999).
#' - `"doubs"`, `"banco_mundial"`, `"meau"`, `"meau_sitios"`, `"frutas"`: bases de
#'   K-tablas, ver [ejemplo_statis()].
#' @param nombre nombre de la base.
#' @export
ejemplo_biplot <- function(nombre = c("riano", "pisa", "cantones", "iris", "cesped", "ontario",
                                     "victimizacion", "colores", "gastos", BASES_KTABLA)) {
  nombre <- match.arg(nombre)
  if (nombre %in% BASES_KTABLA) return(ejemplo_statis(nombre))
  if (nombre == "iris") {
    datos <- datasets::iris
    datos$Species <- as.character(datos$Species)
    rownames(datos) <- paste0(substr(datos$Species, 1, 3), sequence(table(datos$Species)))
    return(datos)
  }
  if (nombre == "victimizacion") {
    archivo <- "victimizacion_informantes.sav"
    ruta <- system.file("extdata", archivo, package = "biplotlab")
    if (!nzchar(ruta)) ruta <- file.path("inst", "extdata", archivo)
    if (!file.exists(ruta)) stop("No se encontró el archivo: ", ruta)

    variables <- c("I5301", "I5304", "I5309")
    datos <- haven::read_sav(ruta, user_na = FALSE)
    faltantes <- setdiff(variables, names(datos))
    if (length(faltantes)) {
      stop("Variables no encontradas: ", paste(faltantes, collapse = ", "))
    }
    datos <- convertir_etiquetadas(
      datos[, variables, drop = FALSE],
      etiquetas = TRUE
    )
    rownames(datos) <- paste0("Persona_", seq_len(nrow(datos)))
    return(datos)
  }
  archivo <- switch(nombre, riano = "fitoplancton_riano.csv",
                    pisa = "pisa2025_paises.csv", cantones = "cantones_energia.csv",
                    cesped = "cesped_seber.csv", ontario = "ontario.csv",
                    colores = "colour_composition_paintings.csv",
                    gastos = "dataset_gastos_hogares_enighur_2025.csv")
  ruta <- system.file("extdata", archivo, package = "biplotlab")
  if (!nzchar(ruta)) ruta <- file.path("inst", "extdata", archivo)  # durante el desarrollo
  datos <- utils::read.csv(ruta, check.names = FALSE, stringsAsFactors = FALSE,
                           fileEncoding = "UTF-8")
  if (nombre == "cesped") return(datos)  # sin columna de nombres: los factores van primero
  primera_columna_a_nombres(datos)
}

# Bases de ejemplo que ofrece el panel Datos (etiqueta = nombre en ejemplo_biplot())
EJEMPLOS_BIPLOT <- c(
  "Fitoplancton de Riaño: 70 muestras por fecha y profundidad (HJ)" = "riano",
  "PISA 2025: 90 países (HJ, Bootstrap HJ, Clúster HJ)" = "pisa",
  "Cantones del Ecuador: energía (HJ, Bootstrap HJ, Clúster HJ)" = "cantones",
  "Iris: 150 flores, 3 especies (Canónico, Logístico, DPCA, Disjoint, Cenet)" = "iris",
  "Césped de Seber: dos factores (Canónico / MANOVA)" = "cesped",
  "Ontario 1993: 18 genotipos × 9 ambientes (GGE)" = "ontario",
  "Victimización Ecuador (INEC): HJ-Biplot neutrosófico" = "victimizacion",
  "Composición de Colores de 22 pinturas: 22 muestras × 6 colores (HJ Composicional)" = "colores",
  "Composición Gastos ENIGHUR 2025: 24 Proincias x 13 categorías de gastos (HJ Composicional)" = "gastos"
)

# Mini texto de cada base: de qué va y qué probar con ella
INFO_EJEMPLOS <- list(
  riano = "Abundancia de 13 grupos de fitoplancton en el embalse de Riaño (1991): 10 fechas (A a J) y 7 niveles de profundidad. El eje 1 recoge el 28 % y el eje 2 el 15 %: muestra la sucesión del paso de la mezcla a la estratificación. Prueba en HJ-Biplot: en «Pintar solo algunos puntos» elige Fecha o Nivel para ver una parte sin recalcular el análisis. Fuente: Galindo et al. (1999).",
  pisa = "Indicadores de 90 países en PISA 2025, con REGION como grupo. Los dos primeros ejes recogen el 42 % y el 24 %. Prueba: HJ-Biplot coloreado por región, Bootstrap HJ y Clúster HJ.",
  cantones = "218 cantones del Ecuador y 10 variables de energía. Ejes de 54 % y 40 %. Sirve para ver cómo un atípico (URBINA JADO) pesa en el gráfico: exclúyelo y compara. Prueba: HJ-Biplot, Bootstrap HJ y Clúster HJ.",
  iris = "150 flores de 3 especies, 4 medidas. Clásico para métodos con grupos: la especie separa bien las flores. Prueba: Canónico, Logístico, DPCA, Disjoint y Cenet.",
  cesped = "Césped de Seber: 3 respuestas y 2 factores (tratamiento y temperatura). Su valor está en los dos factores, para el Canónico / MANOVA-Biplot; no se pensó para HJ-Biplot, porque el eje 1 recoge el 84 %.",
  ontario = "18 genotipos en 9 ambientes (Ontario, 1993). Muestra qué genotipo gana en cada ambiente. Prueba: GGE-Biplot.",
  victimizacion = "Encuesta de victimización del INEC (Ecuador): 117.737 personas y 3 variables. Prueba: HJ-Biplot neutrosófico.",
  colores = "22 pinturas y 6 colores de la composición (black, white, blue, red, yellow, other). Fuente: Aitchison, J; Greenacre, M. (2002). Prueba: HJ Composicional con enlaces y matriz de variación.",
  gastos = "24 provincias y 13 categorías de gastos (01. ALIMENTOS Y BEBIDAS NO ALCOHOLICAS, 02. BEBIDAS ALCOHOLICAS, TABACO Y ESTUPEFACIENTES, 03. PRENDAS DE VESTIR Y CALZADO, 04. VIVIENDA, AGUA, ELECTRICIDAD, GAS Y OTROS COMBUSTIBLES, 05. MUEBLES, ARTÍCULOS PARA EL HOGAR Y PARA LA CONSERVACIÓN ORDINARIA DEL HOGAR, 06. SALUD, 07. TRANSPORTE, 08. INFORMACIÓN Y COMUNICACIÓN, 09. RECREACIÓN, DEPORTE Y CULTURA, 10. SERVICIOS EDUCATIVOS, 11. SERVICIOS DE RESTAURANTES Y ALOJAMIENTO, 12. SEGUROS Y SERVICIOS FINANCIEROS, 13. CUIDADO PERSONAL, PREVISION SOCIAL Y BIENES Y SERVICIOS DIVERSOS)",
  frutas = "28 lotes de melocotones y nectarinas: 15 descriptores del fruto (X) y el orden de preferencia de 16 jueces (Y). ¿Lo que se mide del fruto explica lo que se prefiere? Tres ejes con información (60 %, 22 % y 11 %), RV = 0,49 y p = 0,001. Prueba: Co-inercia; pinta solo algunos lotes para seguir sus flechas. Fuente: Kervella (1991), en ade4.",
  meau_sitios = "Arroyo Meaudret, ambiente y efemerópteros, con los 6 sitios como ocasiones y las 4 estaciones como individuos. ¿La relación ambiente-especies se mantiene a lo largo del arroyo? Compromiso de STATICO con tres ejes útiles (47 %, 36 % y 15 %). Fuente: Thioulouse (2011), en ade4.",
  meau = "Arroyo Meaudret con las 4 estaciones como ocasiones y los 6 sitios como individuos. ¿Cómo se relacionan el ambiente estable y la fauna estable de cada sitio? En CoSTATIS los ejes recogen el 81 % y el 16 %, con RV = 0,82 y co-estructura significativa. Fuente: Thioulouse (2011), en ade4.",
  prodelec = "Producción de energía eléctrica de 11 comunidades autónomas de España, 2006-2010: hidráulica (H), nuclear + carbón + fuel/gas (NCF), ciclo combinado (Cc) y régimen especial (RE). ¿Cómo cambia cada comunidad respecto a 2010? Prueba: HJ Dinámico con 2010 de referencia (el plano 1-2 recoge el 71,66 %). Fuente: Egido (2015), cap. 3, en dynBiplotGUI.",
  neutro_statis = "Fitoplancton del embalse de Riaño (1991), datos reales: 7 profundidades (00 m, 02 m, 05 m, 10 m, 15 m, 20 m y Fondo) medidas en 10 fechas (A a J), con 13 grupos de algas como variables. Son los mismos 7 individuos en todas las fechas, por eso sirve para el STATIS Neutrosófico. Los datos son medidas, no ternas: la app no trae la indeterminación, así que T, I y F se construyen a partir de ellos (T = log(1 + abundancia) llevado a 0-1; I = 0,5 × inestabilidad entre fechas + 0,5 × distancia a la mediana de la fecha; F = 1 - T). Los parámetros ya vienen puestos: ocasión Fecha, individuos Nivel, ternas ya calculadas, pesos 0,50 / 0,30 / 0,20 y preparación Total. Como F = 1 - T, la app avisa que F no aporta información propia. Prueba: STATIS Neutrosófico y, en Comparación con T solo, qué cambia al tener en cuenta I. Fuente: Galindo et al. (1999).",
  neutro_electricidad = "Producción de energía eléctrica de 11 comunidades autónomas de España en 2006-2010, datos reales: hidráulica (H), nuclear + carbón + fuel/gas (NCF), ciclo combinado (Cc) y régimen especial (RE). Las mismas 11 comunidades aparecen en los 5 años, por eso sirve para el STATIS Neutrosófico y para el DUAL Neutrosófico. Son medidas, no ternas: T, I y F se construyen a partir de ellas (T = producción llevada a 0-1; I = 0,5 × inestabilidad entre años + 0,5 × distancia a la mediana del año; F = 1 - T). Los parámetros ya vienen puestos: ocasión year, individuos var, ternas ya calculadas, pesos 0,50 / 0,30 / 0,20 y preparación Total. Como F = 1 - T, la app avisa que F no aporta información propia. Fuente: Egido (2015), cap. 3, en dynBiplotGUI.",
  neutro_victimizacion = "Encuesta de victimización del INEC (Ecuador), datos reales: 117.737 personas y tres preguntas de percepción de seguridad (en la casa, en la calle y en las carreteras), con respuestas como Muy inseguro, Seguro o No sabe. La ocasión es la provincia, a partir del código de ciudad (25 ocasiones: las 24 provincias y el código 90, zona no delimitada, con 311 personas): en cada una contestan personas distintas con las mismas preguntas, por eso es una base para el DUAL Neutrosófico (el STATIS exige los mismos individuos). Los parámetros ya vienen puestos: ocasión Provincia, individuos (nombres de fila), respuestas categóricas con la regla Muy inseguro e Inseguro = F, Seguro y Muy seguro = T, No sabe = I, Ni seguro ni inseguro = Neutral y No aplica / no responde = excluir, pesos 0,50 / 0,30 / 0,20 y preparación Total. Por el tamaño, el cálculo tarda unos 20 segundos. Prueba: DUAL Neutrosófico; en Indeterminación se ve la proporción de «No sabe» por provincia y pregunta.",
  cacao = "Cacao de pequeños productores en 19 provincias de Ecuador, 2023, agrupadas en Costa (7), Sierra (7) y Amazonía (5): UPA, superficie plantada y cosechada, producción y rendimiento, más la fracción cosechada y los logaritmos de las cantidades. ¿Qué indicadores separan a las tres regiones y se mantiene esa separación en los tres bloques (tamaño, aprovechamiento y resultados)? Prueba: STATIS Canónico con bloques de variables. Aportada por Marlon. Fuente: RFD y Rabo Foundation (2024), con datos de INEC-ESPAC 2023.",
  cacao_panel = "Cacao en las mismas 19 provincias de Ecuador en 2023 y 2024, agrupadas en Costa (7), Sierra (7) y Amazonía (5): superficie cosechada y producción (en log(1 + x)) y rendimiento. ¿Qué indicadores separan a las regiones y cómo se mueve cada región de un año a otro? Prueba: STATIS DUAL Canónico con el año como ocasión y la región como grupo. Cuidado: 2023 viene de un estudio de pequeños productores y 2024 de las cifras provinciales generales del MAG; las fuentes no están homologadas, así que el cambio entre años no debe leerse como un cambio real de la producción. Aportada por Marlon. Fuentes: RFD y Rabo Foundation (2024), con datos de INEC-ESPAC 2023; MAG/SIPA, Panorama Agroalimentario 2025 (p. 21)."
)

# Bases de K-tablas que también se ofrecen en Biplot: las de los métodos que están en las
# dos pestañas (HJ Dinámico)
EJEMPLOS_EN_LAS_DOS <- "prodelec"

# Opciones del menú de ejemplos según el apartado activo de la cinta
opciones_ejemplos <- function(seccion = "Biplot") {
  c("Elegir una base de ejemplo..." = "",
    if (identical(seccion, "K-tablas")) EJEMPLOS_STATIS
    else c(EJEMPLOS_BIPLOT, EJEMPLOS_STATIS[EJEMPLOS_STATIS %in% EJEMPLOS_EN_LAS_DOS]))
}

#' Detectar columnas de agrupación (nominales)
#'
#' Una columna se propone como nominal (sirve para colorear o agrupar, nunca
#' para construir los ejes) si:
#' - es de texto o factor;
#' - su nombre sugiere un grupo o código (group, grupo, cod, id, clase, region,
#'   tipo, cluster, fase, bloque, tratamiento...);
#' - o es numérica entera con pocos valores distintos en una base grande (por
#'   ejemplo Groupweek: 10 semanas en 70 muestras).
#'
#' Es solo una propuesta: en el aplicativo se puede corregir a mano.
#' @param datos data.frame.
#' @return nombres de las columnas propuestas como nominales.
#' @param enteros si también se proponen los enteros con pocos valores (`FALSE` en K-tablas,
#'   donde suelen ser abundancias).
#' @export
detectar_nominales <- function(datos, enteros = TRUE) {
  # Palabras de grupo al inicio del nombre (Groupweek, Grupo_A, Region...). Las
  # cortas (id, cod, sex, tipo, nivel) solo si van solas o seguidas de _ . o
  # espacio: así un ambiente llamado ID93 no se toma por un identificador.
  patron <- paste0("^(group|grupo|grp|clase|class|region|cluster|fase|phase|bloque|block|trat|treat|",
                   "factor|semana|week|sexo|codigo|code)|^(id|cod|sex|tipo|type|nivel|level)([^a-z0-9]|$)")
  es_nominal <- vapply(names(datos), function(nm) {
    v <- datos[[nm]]
    if (!is.numeric(v)) return(TRUE)
    if (grepl(patron, tolower(nm))) return(TRUE)
    if (!enteros) return(FALSE)
    u <- unique(stats::na.omit(v))
    n <- sum(!is.na(v))
    all(u == round(u)) && length(u) <= 12 && n >= 30 && length(u) / n <= 0.2
  }, logical(1))
  names(datos)[es_nominal]
}

#' Resumen de las variables de una base
#' @param datos data.frame.
#' @param nominales columnas marcadas como nominales (de agrupación).
#' @export
resumen_variables <- function(datos, nominales = detectar_nominales(datos)) {
  data.frame(
    Variable   = names(datos),
    Tipo       = ifelse(names(datos) %in% nominales, "Nominal (agrupación)",
                        ifelse(vapply(datos, is.numeric, logical(1)), "Escala (cuantitativa)",
                               "Texto")),
    `Valores distintos` = vapply(datos, function(v) length(unique(stats::na.omit(v))), integer(1)),
    Faltantes  = vapply(datos, function(v) sum(is.na(v)), integer(1)),
    check.names = FALSE, row.names = NULL
  )
}
