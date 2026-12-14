# =============================================================================
# Bases de ejemplo de K-tablas (las de las prácticas del Módulo 4).
# =============================================================================

#' Bases de ejemplo (las de las prácticas del Módulo 4)
#'
#' - `"doubs"`: 30 sitios del río Doubs, 11 variables ambientales y 27 especies
#'   de peces (Verneaux, 1973; `ade4::doubs`). Co-inercia.
#' - `"banco_mundial"`: 7 países (2018), 5 indicadores de pobreza y 7 de
#'   protección social y trabajo (Banco Mundial). Co-inercia.
#' - `"meau"`: arroyo Meaudret, 6 sitios en 4 estaciones, 10 variables
#'   físico-químicas y 13 taxones de efemerópteros (`ade4::meau`, ejemplo de
#'   Thioulouse, 2011). STATICO y CoSTATIS.
#' - `"meau_sitios"`: los mismos datos; cambia qué columna se propone como
#'   ocasión (los sitios) y como individuos (las estaciones).
#' - `"frutas"`: 28 lotes de melocotones y nectarinas, 15 descriptores y el orden
#'   de preferencia de 16 jueces (`ade4::fruits`; Kervella, 1991). Co-inercia.
#' - `"prodelec"`: producción de energía eléctrica de 11 comunidades autónomas
#'   de España, 2006-2010, en 4 fuentes (`prodelec` de dynBiplotGUI; Egido,
#'   2015, cap. 3). HJ Dinámico.
#' - `"cacao"`: cacao de pequeños productores en Ecuador, 2023: 19 provincias en
#'   3 regiones (RFD y Rabo Foundation, 2024, con datos de INEC-ESPAC). Aportada
#'   por Marlon. STATIS Canónico con bloques de variables.
#' - `"cacao_panel"`: las mismas 19 provincias en 2023 y 2024, con superficie
#'   cosechada, producción y rendimiento (2023: RFD y Rabo Foundation, 2024;
#'   2024: MAG/SIPA). Aportada por Marlon. STATIS DUAL Canónico.
#' - `"neutro_statis"`, `"neutro_electricidad"`: fitoplancton de Riaño (7 niveles ×
#'   10 fechas) y electricidad de España (11 comunidades × 5 años), con las ternas
#'   T, I y F construidas a partir de los datos reales. STATIS y DUAL Neutrosóficos.
#' - `"neutro_victimizacion"`: encuesta de victimización del INEC con la provincia
#'   como ocasión y 3 preguntas de seguridad. DUAL Neutrosófico.
#' @param nombre nombre de la base.
#' @return data.frame en formato largo (una fila por individuo y ocasión).
#' @export
ejemplo_statis <- function(nombre = BASES_KTABLA) {
  nombre <- match.arg(nombre)
  if (nombre == "meau_sitios") nombre <- "meau"
  e <- new.env()
  switch(
    nombre,
    doubs = {
      utils::data("doubs", package = "ade4", envir = e)
      datos <- cbind(e$doubs$env, e$doubs$fish)
      rownames(datos) <- paste0("S", seq_len(nrow(datos)))
      datos
    },
    banco_mundial = {
      ruta <- system.file("extdata", "banco_mundial_coia.csv", package = "biplotlab")
      if (!nzchar(ruta)) ruta <- file.path("inst", "extdata", "banco_mundial_coia.csv")
      datos <- utils::read.csv(ruta, check.names = FALSE, stringsAsFactors = FALSE,
                               fileEncoding = "UTF-8")
      primera_columna_a_nombres(datos)
    },
    frutas = {
      utils::data("fruits", package = "ade4", envir = e)
      f <- e$fruits
      jueces <- f$jug
      names(jueces) <- paste0("Juez", seq_len(ncol(jueces)))
      datos <- data.frame(Tipo = ifelse(as.character(f$type) == "necta", "Nectarina", "Melocotón"),
                          f$var, jueces, check.names = FALSE)
      rownames(datos) <- rownames(f$var)
      datos
    },
    meau = {
      utils::data("meau", package = "ade4", envir = e)
      m <- e$meau
      datos <- data.frame(Estacion = as.character(m$design$season),
                          Sitio = as.character(m$design$site), m$env, m$spe,
                          check.names = FALSE)
      rownames(datos) <- paste(datos$Sitio, datos$Estacion, sep = "_")
      datos
    },
    prodelec = {
      ruta <- system.file("extdata", "prodelec.csv", package = "biplotlab")
      if (!nzchar(ruta)) ruta <- file.path("inst", "extdata", "prodelec.csv")
      datos <- utils::read.csv(ruta, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
      rownames(datos) <- paste(datos$var, datos$year, sep = "_")
      datos
    },
    cacao = {
      ruta <- system.file("extdata", "cacao_ecuador_2023.csv", package = "biplotlab")
      if (!nzchar(ruta)) ruta <- file.path("inst", "extdata", "cacao_ecuador_2023.csv")
      datos <- utils::read.csv(ruta, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8")
      rownames(datos) <- datos$Provincia
      datos
    },
    cacao_panel = {
      ruta <- system.file("extdata", "cacao_panel_2023_2024.csv", package = "biplotlab")
      if (!nzchar(ruta)) ruta <- file.path("inst", "extdata", "cacao_panel_2023_2024.csv")
      datos <- utils::read.csv(ruta, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8")
      rownames(datos) <- paste(datos$Provincia, datos$Anio, sep = "_")
      datos
    },
    # Bases REALES para los métodos neutrosóficos. Las dos primeras son medidas: sus ternas
    # (T, I, F) se construyen con ternas_inestabilidad() (ver ternas_datos_reales.R).
    # La tercera son respuestas categóricas, que la app recodifica a T, I, F.
    neutro_statis = {
      ruta <- system.file("extdata", "fitoplancton_riano.csv", package = "biplotlab")
      if (!nzchar(ruta)) ruta <- file.path("inst", "extdata", "fitoplancton_riano.csv")
      riano <- utils::read.csv(ruta, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
      grupos <- c("CIANOF", "CRISOF", "HAPTOF", "CRASP", "CRIPTOF", "DINOF", "DIATOM", "EUGLEN",
                  "PRASIN", "CLOROF", "ZIGOF", "XANTOF", "ALGAS")
      datos <- ternas_inestabilidad(riano, grupos, "Fecha", "Nivel", logaritmo = TRUE)
      rownames(datos) <- paste(datos$Nivel, datos$Fecha, sep = "_")
      datos
    },
    neutro_electricidad = {
      ruta <- system.file("extdata", "prodelec.csv", package = "biplotlab")
      if (!nzchar(ruta)) ruta <- file.path("inst", "extdata", "prodelec.csv")
      prodelec <- utils::read.csv(ruta, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
      datos <- ternas_inestabilidad(prodelec, c("H", "NCF", "Cc", "RE"), "year", "var")
      rownames(datos) <- paste(datos$var, datos$year, sep = "_")
      datos
    },
    neutro_victimizacion = {
      ruta <- system.file("extdata", "victimizacion_informantes.sav", package = "biplotlab")
      if (!nzchar(ruta)) ruta <- file.path("inst", "extdata", "victimizacion_informantes.sav")
      sav <- haven::read_sav(ruta, user_na = FALSE)
      preguntas <- c("I5301", "I5304", "I5309")
      datos <- convertir_etiquetadas(sav[, preguntas, drop = FALSE], etiquetas = TRUE)
      # El código de ciudad empieza con el de la provincia (CIUDAD %/% 10000); el 90 es la zona no delimitada
      datos <- data.frame(Provincia = sprintf("%02d", as.integer(sav$CIUDAD) %/% 10000L), datos,
                          check.names = FALSE)
      rownames(datos) <- paste0("Persona_", seq_len(nrow(datos)))
      datos
    }
  )
}

#' Cómo se reparten las columnas de cada base de ejemplo
#'
#' Al elegir un ejemplo, los módulos proponen estas tablas X e Y, la ocasión,
#' los individuos y la preparación de las prácticas.
#' @export
BLOQUES_EJEMPLO <- list(
  doubs = list(
    x = c("dfs", "alt", "slo", "flo", "pH", "har", "pho", "nit", "amm", "oxy", "bdo"),
    y = c("Cogo", "Satr", "Phph", "Neba", "Thth", "Teso", "Chna", "Chto", "Lele", "Lece",
          "Baba", "Spbi", "Gogo", "Eslu", "Pefl", "Rham", "Legi", "Scer", "Cyca", "Titi",
          "Abbr", "Icme", "Acce", "Ruru", "Blbj", "Alal", "Anan"),
    nombre_x = "Ambiente", nombre_y = "Peces",
    preparacion_x = "estandarizar", preparacion_y = "centrar", nominales = character()),
  banco_mundial = list(
    x = c("Brecha_Pobreza", "Incidencia_pobreza_2.15USDdia", "Poblacion_barriosTugurios",
          "Incidencia_pobreza_Nacional", "Participación_ingreso_10"),
    y = c("DesempleoMujeres", "DesempleoVarones", "DesempleoTotal", "Asalariados_mujeres",
          "Mujeres_Contribuyen", "Relación_EmpleoPoblación", "Vulnerable_Mujeres"),
    nombre_x = "Pobreza", nombre_y = "Protección social",
    preparacion_x = "estandarizar", preparacion_y = "estandarizar", nominales = "Anio"),
  meau = list(
    x = c("Temp", "Flow", "pH", "Cond", "Oxyg", "Bdo5", "Oxyd", "Ammo", "Nitr", "Phos"),
    y = c("Eda", "Bsp", "Brh", "Bni", "Bpu", "Cen", "Ecd", "Rhi", "Hla", "Hab", "Par", "Cae", "Eig"),
    ocasion = "Estacion", individuo = "Sitio", nombre_x = "Ambiente", nombre_y = "Efemerópteros",
    preparacion_x = "total", preparacion_y = "centrar", nominales = c("Estacion", "Sitio")),
  meau_sitios = list(
    x = c("Temp", "Flow", "pH", "Cond", "Oxyg", "Bdo5", "Oxyd", "Ammo", "Nitr", "Phos"),
    y = c("Eda", "Bsp", "Brh", "Bni", "Bpu", "Cen", "Ecd", "Rhi", "Hla", "Hab", "Par", "Cae", "Eig"),
    ocasion = "Sitio", individuo = "Estacion", nombre_x = "Ambiente", nombre_y = "Efemerópteros",
    preparacion_x = "total", preparacion_y = "centrar", nominales = c("Estacion", "Sitio")),
  frutas = list(
    x = c("taches", "stries", "abmucr", "irform", "allong", "suroug", "homlot", "homfru",
          "pubesc", "verrou", "foncee", "comucr", "impres", "coldom", "calibr"),
    y = paste0("Juez", 1:16),
    nombre_x = "Descriptores", nombre_y = "Preferencias",
    preparacion_x = "estandarizar", preparacion_y = "centrar", nominales = "Tipo"),
  prodelec = list(
    x = c("H", "NCF", "Cc", "RE"), y = character(),
    ocasion = "year", individuo = "var", nombre_x = "Energía", nombre_y = "Y",
    preparacion_x = "estandarizar", preparacion_y = "estandarizar", nominales = c("var", "year")),
  # STATIS Canónico (Marlon): las regiones son los grupos y los tres bloques de
  # indicadores son las tablas. Las cantidades van en logaritmo, como en su práctica
  cacao = list(
    x = c("ln_UPA", "ln_Superficie_plantada", "ln_Superficie_cosechada", "Fraccion_cosechada",
          "ln_Produccion", "Rendimiento_t_ha"), y = character(),
    individuo = "Provincia", grupo = "Region", nombre_x = "Indicadores", nombre_y = "Y",
    bloques = list(Tamano = c("ln_UPA", "ln_Superficie_plantada"),
                   Aprovechamiento = c("ln_Superficie_cosechada", "Fraccion_cosechada"),
                   Resultados = c("ln_Produccion", "Rendimiento_t_ha")),
    preparacion_x = "parcial", preparacion_y = "parcial", nominales = c("Provincia", "Region")),
  # STATIS DUAL Canónico (Marlon): las regiones son los grupos y los años, las ocasiones.
  # Las cantidades van en log(1 + x) y el rendimiento en su escala, como en su script
  cacao_panel = list(
    x = c("ln_Superficie_cosechada", "ln_Produccion", "Rendimiento_t_ha"), y = character(),
    ocasion = "Anio", individuo = "Provincia", grupo = "Region", nombre_x = "Indicadores", nombre_y = "Y",
    preparacion_x = "global", preparacion_y = "global", nominales = c("Anio", "Provincia", "Region")),
  # Bases REALES de los métodos neutrosóficos. Los módulos neutrosóficos leen de aquí la
  # ocasión, los individuos, el formato, los pesos de la puntuación S = wT·T + wI·(1-I) + wF·(1-F)
  # (los del artículo: 0,50 / 0,30 / 0,20) y la preparación. «x» lista las columnas _T solo
  # para que el resto de módulos de K-tablas tenga un reparto válido.
  neutro_statis = list(                        # Riaño: mismos 7 niveles en 10 fechas
    x = paste0(c("CIANOF", "CRISOF", "HAPTOF", "CRASP", "CRIPTOF", "DINOF", "DIATOM", "EUGLEN",
                 "PRASIN", "CLOROF", "ZIGOF", "XANTOF", "ALGAS"), "_T"),
    y = character(), ocasion = "Fecha", individuo = "Nivel", formato = "ternas",
    pesos = c(T = 0.50, I = 0.30, F = 0.20), nombre_x = "Fitoplancton (T)", nombre_y = "Y",
    preparacion_x = "total", preparacion_y = "total", nominales = c("Fecha", "Nivel")),
  neutro_electricidad = list(                  # España: mismas 11 comunidades en 5 años
    x = paste0(c("H", "NCF", "Cc", "RE"), "_T"),
    y = character(), ocasion = "year", individuo = "var", formato = "ternas",
    pesos = c(T = 0.50, I = 0.30, F = 0.20), nombre_x = "Energía (T)", nombre_y = "Y",
    preparacion_x = "total", preparacion_y = "total", nominales = c("year", "var")),
  neutro_victimizacion = list(                 # INEC: personas distintas en cada provincia
    x = character(), y = character(), ocasion = "Provincia",   # sin columna de individuos: nombres de fila
    formato = "respuestas", variables = c("I5301", "I5304", "I5309"),
    pesos = c(T = 0.50, I = 0.30, F = 0.20), nombre_x = "Preguntas", nombre_y = "Y",
    preparacion_x = "total", preparacion_y = "total",
    nominales = c("Provincia", "I5301", "I5304", "I5309"))
)

# Todas las bases que lee ejemplo_statis(). Doubs y Banco Mundial siguen disponibles
# para las pruebas y la Sintaxis R, pero no se ofrecen en el menú: en Doubs el eje 1
# absorbe el 88 % y en Banco Mundial hay solo 7 países y el test no es significativo
BASES_KTABLA <- c("doubs", "banco_mundial", "meau", "meau_sitios", "frutas", "prodelec", "cacao", "cacao_panel",
                  "neutro_statis", "neutro_electricidad", "neutro_victimizacion")

# Bases de ejemplo que ofrece el panel Datos (etiqueta = nombre en ejemplo_statis())
EJEMPLOS_STATIS <- c(
  "Frutas: descriptores y preferencias, 28 lotes (Co-inercia)" = "frutas",
  "Arroyo Meaudret por sitios: 6 sitios × 4 estaciones (STATICO)" = "meau_sitios",
  "Arroyo Meaudret por estaciones: 4 estaciones × 6 sitios (CoSTATIS)" = "meau",
  "Energía eléctrica en España: 11 comunidades × 5 años (HJ Dinámico y Meta-Biplot)" = "prodelec",
  "Cacao en Ecuador 2023: 19 provincias en 3 regiones (STATIS Canónico)" = "cacao",
  "Cacao en Ecuador 2023-2024: 19 provincias en 3 regiones (STATIS DUAL Canónico)" = "cacao_panel",
  "Fitoplancton de Riaño: 7 profundidades × 10 fechas (STATIS Neutrosófico)" = "neutro_statis",
  "Electricidad en España: 11 comunidades × 5 años (STATIS Neutrosófico y DUAL Neutrosófico)" = "neutro_electricidad",
  "Victimización INEC: 3 preguntas por provincia, 117.737 personas (DUAL Neutrosófico)" = "neutro_victimizacion"
)
