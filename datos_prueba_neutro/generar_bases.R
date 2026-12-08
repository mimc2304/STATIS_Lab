# =============================================================================
# Genera las bases de prueba (dummy) para STATIS Neutrosófico y DUAL Neutrosófico.
# No son datos reales: salen de bases de ade4 (meau, jv73) a las que se les
# construyen ternas (T, I, F) con una semilla fija, para que sean reproducibles.
#
# Uso (desde la carpeta raíz del repo):
#   Rscript datos_prueba_neutro/generar_bases.R
# Escribe los CSV en esta misma carpeta (UTF-8, formato largo: una fila por
# individuo y ocasión).
# =============================================================================

carpeta <- "datos_prueba_neutro"
if (!dir.exists(carpeta)) stop("Ejecuta el script desde la raíz del repo (STATIS_Lab_git).", call. = FALSE)

# Termina de armar la tabla: columnas nombre_T, nombre_I, nombre_F y las de identificación.
armar <- function(T, I, F, ids) {
  v <- colnames(T)
  data.frame(ids,
             stats::setNames(as.data.frame(T), paste0(v, "_T")),
             stats::setNames(as.data.frame(I), paste0(v, "_I")),
             stats::setNames(as.data.frame(F), paste0(v, "_F")),
             check.names = FALSE, row.names = NULL)
}
# Ojo: pmin/pmax conservan los atributos del primer argumento, por eso se reasigna con x[] <-
a_unidad <- function(x) { x[] <- pmin(1, pmax(0, x)); x }
guardar <- function(d, nombre) {
  utils::write.csv(d, file.path(carpeta, nombre), row.names = FALSE, fileEncoding = "UTF-8")
  cat(sprintf("%-38s %4d filas x %2d columnas\n", nombre, nrow(d), ncol(d)))
}

# ---------------------------------------------------- 1. STATIS Neutrosófico --
# Mismos individuos en todas las ocasiones: arroyo Meaudret, 6 sitios x 4 estaciones.
e <- new.env(); utils::data("meau", package = "ade4", envir = e)
env <- as.matrix(e$meau$env)
ids_meau <- data.frame(Estacion = as.character(e$meau$design$season),
                       Sitio = as.character(e$meau$design$site))
M <- apply(env, 2, function(z) (z - min(z)) / diff(range(z)))      # T = dato en [0, 1]
set.seed(2026)
I <- matrix(stats::runif(length(M), 0, 0.4), nrow(M), dimnames = dimnames(M))
F <- a_unidad(1 - M + matrix(stats::rnorm(length(M), 0, 0.1), nrow(M)))
colnames(F) <- colnames(M)
guardar(armar(M, I, F, ids_meau), "ternas_meau_statis_neutro.csv")
# Control: I = 0 y F = 1 - T  =>  debe dar el STATIS clásico
guardar(armar(M, M * 0, 1 - M, ids_meau), "ternas_meau_control_clasico.csv")

# ---------------------------------------------------- 2. DUAL Neutrosófico -----
# Mismas variables en todas las ocasiones: peces del Doubs, ocasión = río (jv73).
utils::data("jv73", package = "ade4", envir = e)
M2 <- as.matrix(e$jv73$morpho) / 9                                  # T en [0, 1]
rio <- as.character(e$jv73$fac.riv)
ids_jv <- data.frame(Rio = rio, Pez = ave(seq_along(rio), rio, FUN = seq_along))
set.seed(2027)
I2 <- matrix(stats::runif(length(M2), 0, 0.3), nrow(M2), dimnames = dimnames(M2))
F2 <- matrix(stats::runif(length(M2)), nrow(M2), dimnames = dimnames(M2))   # F independiente de T
guardar(armar(M2, I2, F2, ids_jv), "ternas_jv73_dual_neutro.csv")
guardar(armar(M2, M2 * 0, 1 - M2, ids_jv), "ternas_jv73_control_clasico.csv")

# ---------------------------------------- 3. Encuesta (respuestas categóricas) --
# Tres rondas de 20 personas con 3 preguntas; sirve para ambos métodos
# (mismas personas en las tres rondas, mismas preguntas).
set.seed(11)
resp <- function(n) sample(c("De acuerdo", "No sabe", "En desacuerdo", "Ni de acuerdo ni en desacuerdo"), n, TRUE)
guardar(data.frame(Ronda = rep(c("R1", "R2", "R3"), each = 20), Persona = rep(sprintf("p%02d", 1:20), 3),
                   P1 = resp(60), P2 = resp(60), P3 = resp(60)),
        "encuesta_respuestas_categoricas.csv")
