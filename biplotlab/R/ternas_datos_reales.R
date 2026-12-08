# =============================================================================
# Ternas (T, I, F) para bases REALES que no traen indeterminación medida.
#
# Los datos reales de las bases de ejemplo (fitoplancton de Riaño, electricidad de
# España) son medidas, no ternas. Para poder probar los métodos neutrosóficos se
# construye la terna con la misma idea de la Fase 1 de Bustos-Chiliquinga et al.
# (2026), con estas reglas simples (no son las del artículo, que fija ponderaciones
# a priori por indicador):
#   T = dato normalizado entre 0 y 1 (min-max de la variable; con `logaritmo = TRUE`
#       se normaliza log(1 + dato), para conteos muy sesgados).
#   V = volatilidad temporal: promedio de |T(t) - T(t-1)| y |T(t+1) - T(t)| del mismo
#       individuo y variable, dividida entre su máximo (0 a 1).
#   D = desviación respecto al grupo: |T - mediana de T en su ocasión|, dividida
#       entre su máximo (0 a 1).
#   I = 0,5 V + 0,5 D       (indeterminación: valores inestables o atípicos)
#   F = 1 - T
# Con F = 1 - T la puntuación es 0,70 T + 0,30 (1 - I) cuando los pesos son
# 0,50 / 0,30 / 0,20, como en el artículo; la app avisa que F no aporta información.
# =============================================================================

# Devuelve ocasión, individuo y las columnas nombre_T, nombre_I y nombre_F.
# Las ocasiones se ordenan por su orden natural (sort): años de menor a mayor, fechas A a J.
ternas_inestabilidad <- function(datos, variables, ocasion, individuo, logaritmo = FALSE) {
  faltan <- setdiff(c(variables, ocasion, individuo), names(datos))
  if (length(faltan)) stop("No se encontraron las columnas: ", paste(faltan, collapse = ", "), call. = FALSE)
  X <- as.matrix(datos[variables])
  if (logaritmo) X <- log1p(X)
  T <- apply(X, 2, function(z) {
    r <- diff(range(z))
    if (r == 0) stop("Una variable no varía y no se puede llevar a 0-1.", call. = FALSE)
    (z - min(z)) / r
  })
  oc <- datos[[ocasion]]
  orden <- match(as.character(oc), as.character(sort(unique(oc))))

  # Volatilidad temporal de cada individuo: vecinos inmediatos en el orden de las ocasiones
  V <- T * 0
  for (filas in split(seq_len(nrow(T)), datos[[individuo]])) {
    filas <- filas[order(orden[filas])]
    n <- length(filas)
    if (n < 2) next
    dif <- abs(T[filas[-1], , drop = FALSE] - T[filas[-n], , drop = FALSE])   # (n - 1) x p
    antes <- rbind(NA, dif)                                                   # fila k: salto de k-1 a k
    despues <- rbind(dif, NA)                                                 # fila k: salto de k a k+1
    V[filas, ] <- ifelse(is.na(antes), despues, ifelse(is.na(despues), antes, (antes + despues) / 2))
  }

  # Desviación respecto a la mediana de la ocasión
  mediana <- T
  for (o in unique(oc)) {
    f <- which(oc == o)
    mediana[f, ] <- matrix(apply(T[f, , drop = FALSE], 2, stats::median), length(f), ncol(T), byrow = TRUE)
  }
  D <- abs(T - mediana)

  a_unidad <- function(M) sweep(M, 2, pmax(apply(M, 2, max), .Machine$double.eps), "/")
  I <- 0.5 * a_unidad(V) + 0.5 * a_unidad(D)

  data.frame(datos[c(ocasion, individuo)],
             stats::setNames(as.data.frame(T), paste0(variables, "_T")),
             stats::setNames(as.data.frame(I), paste0(variables, "_I")),
             stats::setNames(as.data.frame(1 - T), paste0(variables, "_F")),
             check.names = FALSE, row.names = NULL)
}
