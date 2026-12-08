# =============================================================================
# Meta-Biplot (Martín-Rodríguez, Galindo-Villardón y Vicente-Villardón, 2002):
# las funciones metabi_* de Jhanelly. Copia de su "funciones metabiplot.R";
# la única diferencia es que metabi_grafico() usa el sello común del grupo.
# Reglas (Tabla 1 del artículo, extendidas a varias ocasiones):
#   1. Los ejes comunes se eligen con los marcadores de la partición
#      (con D si el lado comparado lleva D: columnas + GH, filas + JK).
#   2. Las sombras se miden sobre el plano de cada ocasión sin su D.
#   3. Similitud global (iii) = promedio de la matriz C.
# =============================================================================

# FUNCIÓN 1: Construir el cubo (individuos × variables × ocasiones) desde formato largo
metabi_armar_cubo <- function(datos, individuo, variables, situacion) {
  
  # Controles
  variables_faltantes <- variables[!(variables %in% names(datos))]
  if (length(variables_faltantes) > 0)
    stop("No existe la variable: ", paste(variables_faltantes, collapse = ", "), call. = FALSE)
  
  filas_repetidas <- duplicated(datos[, c(individuo, situacion)])
  if (any(filas_repetidas)) stop("Hay individuos repetidos en la misma situacion", call. = FALSE)
  
  if (length(variables) < 2) stop("Se necesita al menos dos variables", call. = FALSE)
  
  # Celdas vacías (el individuo está en esa ocasión pero le falta un valor): no se aceptan.
  # Un individuo que NO está en una ocasión (no tiene fila) sí se acepta: queda vacío en
  # esa ocasión y cada ocasión se calcula con los individuos que tiene.
  filas_incompletas <- which(!stats::complete.cases(datos[, variables]))
  if (length(filas_incompletas) > 0) {
    donde <- unique(paste0(datos[[individuo]][filas_incompletas], " (", datos[[situacion]][filas_incompletas], ")"))
    stop("Hay celdas vacías en: ", paste(head(donde, 8), collapse = ", "),
         if (length(donde) > 8) " y otros",
         ". Completa esos valores o elimina esas filas antes del análisis.", call. = FALSE)
  }

  # Nombres de individuos y ocasiones
  individuos <- as.character(unique(datos[[individuo]]))
  ocasiones  <- as.character(sort(unique(datos[[situacion]])))
  
  # Cubo vacío
  cubo <- array(NA,
                dim = c(length(individuos), length(variables), length(ocasiones)),
                dimnames = list(individuos, variables, ocasiones))
  
  # Llenar fila por fila
  for (fila in 1:nrow(datos)) {
    quien   <- as.character(datos[[individuo]][fila])
    cuando  <- as.character(datos[[situacion]][fila])
    valores <- unlist(datos[fila, variables])
    cubo[quien, , cuando] <- valores
  }
  
  
  return(cubo)
}


# Centrado de una tabla
metabi_CENTRADOS <- c(
  "Sin centrar"           = "ninguno",
  "Centrado global"       = "global",
  "Centrado por variable" = "tester",
  "Doble centrado"        = "doble"
)

metabi_centrado <- function(datos, tipo_centrado = "tester") {
  datos <- as.matrix(datos)
  
  if (tipo_centrado == "ninguno") {
    datos_centrados <- datos
    
  } else if (tipo_centrado == "global") {
    media_global <- mean(datos)
    datos_centrados <- datos - media_global
    
  } else if (tipo_centrado == "tester") {
    medias_columnas <- colMeans(datos)
    datos_centrados <- sweep(datos, 2, medias_columnas, "-")
    
  } else if (tipo_centrado == "doble") {
    medias_columnas <- colMeans(datos)
    medias_filas    <- rowMeans(datos)
    media_global    <- mean(datos)
    datos_centrados <- sweep(datos, 2, medias_columnas, "-")
    datos_centrados <- sweep(datos_centrados, 1, medias_filas, "-")
    datos_centrados <- datos_centrados + media_global
    
  } else {
    stop("Centrado no reconocido. Usa: ", paste(metabi_CENTRADOS, collapse = ", "),
         call. = FALSE)
  }
  return(datos_centrados)
}


# Escalado de una tabla
metabi_ESCALADOS <- c(
  "Sin escalar"         = "no",
  "Desviación estándar" = "std"
)

metabi_escalado <- function(datos, tipo_escalado = "no") {
  datos <- as.matrix(datos)
  
  if (tipo_escalado == "no") {
    datos_escalados <- datos
    
  } else if (tipo_escalado == "std") {
    desviaciones <- apply(datos, 2, stats::sd)
    
    columnas_constantes <- names(desviaciones)[desviaciones == 0]
    if (length(columnas_constantes) > 0) {
      stop("Estas columnas tienen todos sus valores iguales y no se pueden escalar: ",
           paste(columnas_constantes, collapse = ", "), call. = FALSE)
    }
    datos_escalados <- sweep(datos, 2, desviaciones, "/")
    
  } else {
    stop("Escalado no reconocido. Usa: ", paste(metabi_ESCALADOS, collapse = ", "),
         call. = FALSE)
  }
  return(datos_escalados)
}


# FUNCIÓN 2: Plano de cada ocasión (una SVD por ocasión, se guardan los k primeros ejes)
metabi_planos <- function(cubo, tipo_centrado = "tester", tipo_escalado = "std", k = 2) {
  
  n_individuos <- dim(cubo)[1]
  n_variables  <- dim(cubo)[2]
  ocasiones    <- dimnames(cubo)[[3]]
  
  # Controles
  if (k > n_variables) stop("k no puede ser mayor que el numero de variables", call. = FALSE)
  if (k >= n_individuos) stop("k debe ser menor que el numero de individuos", call. = FALSE)
  
  # Dónde guardar
  nombres_ejes <- paste("Eje", 1:k)
  n_ejes_total <- min(n_individuos, n_variables)
  marcadores_filas <- array(NA, dim = c(n_individuos, k, length(ocasiones)),
                            dimnames = list(dimnames(cubo)[[1]], nombres_ejes, ocasiones))    # U
  marcadores_columnas <- array(NA, dim = c(n_variables, k, length(ocasiones)),
                               dimnames = list(dimnames(cubo)[[2]], nombres_ejes, ocasiones)) # V
  valores_singulares <- matrix(NA, nrow = length(ocasiones), ncol = n_ejes_total,
                               dimnames = list(ocasiones, paste("Eje", 1:n_ejes_total)))      # D
  inercia_k <- rep(NA, length(ocasiones))
  names(inercia_k) <- ocasiones
  tablas_transformadas <- array(NA, dim = dim(cubo), dimnames = dimnames(cubo))
  
  # Una ocasión cada vez
  for (ocasion in ocasiones) {
    presentes <- stats::complete.cases(cubo[, , ocasion])            #    individuos de esa ocasión
    if (k >= sum(presentes))
      stop("k debe ser menor que el numero de individuos de cada ocasion (", ocasion, ": ",
           sum(presentes), ")", call. = FALSE)
    tabla_ocasion <- cubo[presentes, , ocasion, drop = FALSE][, , 1]  # 1. la tabla de esa ocasión
    tabla_ocasion <- metabi_centrado(tabla_ocasion, tipo_centrado)   # 2. centrar (primero)
    tabla_ocasion <- metabi_escalado(tabla_ocasion, tipo_escalado)   # 3. escalar (después)
    tablas_transformadas[presentes, , ocasion] <- tabla_ocasion      #    guardarla
    
    descomposicion <- svd(tabla_ocasion)                             # 4. SVD
    
    marcadores_filas[presentes, , ocasion] <- descomposicion$u[, 1:k] # 5. los k primeros ejes
    marcadores_columnas[, , ocasion] <- descomposicion$v[, 1:k]
    valores_singulares[ocasion, ]    <- descomposicion$d             #    todos los σ
    inercia_k[ocasion] <- 100 * sum(descomposicion$d[1:k]^2) / sum(descomposicion$d^2)
  }
  
  # Aviso si alguna ocasión queda mal resumida con ese k
  ocasiones_bajas <- names(inercia_k)[inercia_k < 70]
  if (length(ocasiones_bajas) > 0)
    warning("Con k = ", k, " estas ocasiones explican menos del 70 %: ",
            paste(ocasiones_bajas, collapse = ", "), call. = FALSE)
  
  return(list(marcadores_filas     = marcadores_filas,       # U de cada ocasión
              marcadores_columnas  = marcadores_columnas,    # V de cada ocasión
              valores_singulares   = valores_singulares,     # D de cada ocasión
              inercia_k            = inercia_k,              # % que explican los k ejes
              tablas_transformadas = tablas_transformadas,   # tablas centradas / escaladas
              tipo_centrado = tipo_centrado, tipo_escalado = tipo_escalado, k = k))
}


# FUNCIÓN 3: Subespacio consenso (Teorema 3 + Tabla 1)
# Se suman, ocasión por ocasión, los planos (con D si el lado comparado lleva D).
# Los k primeros vectores propios de esa suma son los ejes comunes.
metabi_PARTICIONES <- c("JK" = "JK", "GH" = "GH")

metabi_consenso <- function(planos, lado = "columnas", tipo_particion = "JK") {
  
  # Controles
  if (!(lado %in% c("columnas", "filas")))
    stop("lado debe ser 'columnas' o 'filas'", call. = FALSE)
  if (!(tipo_particion %in% metabi_PARTICIONES))
    stop("Particion no reconocida. Usa: ", paste(metabi_PARTICIONES, collapse = ", "),
         call. = FALSE)
  
  k <- planos$k
  if (lado == "filas" && anyNA(planos$marcadores_filas))
    stop("Para comparar individuos, los mismos individuos deben estar en todas las ocasiones.",
         call. = FALSE)
  
  # Marcadores del lado comparado
  if (lado == "columnas") {
    marcadores <- planos$marcadores_columnas
  } else {
    marcadores <- planos$marcadores_filas
  }
  
  # ¿Ese lado lleva D en esta partición?
  #   columnas: JK = V (sin D)  | GH = V·D (con D)
  #   filas:    GH = U (sin D)  | JK = U·D (con D)
  con_D <- (lado == "columnas" && tipo_particion == "GH") ||
    (lado == "filas"    && tipo_particion == "JK")
  
  ocasiones         <- dimnames(marcadores)[[3]]
  n_elementos       <- dim(marcadores)[1]          # nº de variables (o de individuos)
  nombres_elementos <- dimnames(marcadores)[[1]]
  
  # Suma de los planos de todas las ocasiones
  matriz_consenso <- matrix(0, nrow = n_elementos, ncol = n_elementos,
                            dimnames = list(nombres_elementos, nombres_elementos))
  
  for (ocasion in ocasiones) {
    marcadores_ocasion <- matrix(marcadores[, , ocasion], nrow = n_elementos)   # (elementos × k)
    if (con_D) {
      sigma_ocasion <- diag(planos$valores_singulares[ocasion, 1:k], nrow = k)  # los k primeros σ
      matriz_consenso <- matriz_consenso +
        marcadores_ocasion %*% sigma_ocasion^2 %*% t(marcadores_ocasion)       # V D² V' (o U D² U')
    } else {
      matriz_consenso <- matriz_consenso +
        marcadores_ocasion %*% t(marcadores_ocasion)                            # V V'    (o U U')
    }
  }
  
  # Ejes comunes: los k primeros vectores propios de la matriz consenso
  descomposicion_consenso <- eigen(matriz_consenso, symmetric = TRUE)
  ejes_comunes <- descomposicion_consenso$vectors[, 1:k, drop = FALSE]
  dimnames(ejes_comunes) <- list(nombres_elementos, paste("Eje comun", 1:k))
  
  return(list(matriz_consenso = matriz_consenso,              # G (o H con D)
              ejes_comunes    = ejes_comunes,                 # b_1, ..., b_k (cada uno mide 1)
              valores_propios = descomposicion_consenso$values,
              lado = lado, tipo_particion = tipo_particion, con_D = con_D, k = k))
}


# FUNCIÓN 4: Índices de similitud (i)-(vi) (ecs. 20-23)
# Cada casilla de la matriz C: cuánto cabe un eje común en el plano de una ocasión
# (cos², entre 0 y 1). El plano de la ocasión se usa SIN su D:
#   C[ocasión, j] = b_j' M M' b_j,   M = V de la ocasión (columnas) o U (filas)
metabi_similitud <- function(planos, consenso) {
  
  # 1. Plano de cada ocasión, sin D
  if (consenso$lado == "columnas") {
    marcadores <- planos$marcadores_columnas
  } else {
    marcadores <- planos$marcadores_filas
  }
  ejes_comunes <- consenso$ejes_comunes
  k            <- consenso$k
  n_elementos  <- dim(marcadores)[1]
  ocasiones    <- dimnames(marcadores)[[3]]
  
  # 2. Dónde guardar
  matriz_C <- matrix(NA, nrow = length(ocasiones), ncol = k,
                     dimnames = list(ocasiones, colnames(ejes_comunes)))
  cosenos <- list()
  
  # 3. Una ocasión cada vez
  for (ocasion in ocasiones) {
    marcadores_ocasion <- matrix(marcadores[, , ocasion], nrow = n_elementos)   # plano (elementos × k)
    sombras <- t(marcadores_ocasion) %*% ejes_comunes      # sombra de cada eje común sobre
    # cada eje de la ocasión (k × k)
    dimnames(sombras) <- list(paste("Eje", 1:k, ocasion), colnames(ejes_comunes))
    cosenos[[ocasion]]  <- sombras                         # índice (vi)
    matriz_C[ocasion, ] <- colSums(sombras^2)              # Pitágoras: cos² con el plano
  }
  
  # 4. Ángulos en grados, índice (i). pmin evita 1.0000001 por redondeo.
  angulos <- acos(sqrt(pmin(matriz_C, 1))) * 180 / pi
  
  return(list(
    matriz_C         = matriz_C,           # índice (v)
    angulos          = angulos,            # índice (i)
    discrepancia     = angulos[, 1],       # índice (ii): eje común 1 frente a cada ocasión
    similitud_global = mean(matriz_C),     # índice (iii): promedio de la matriz C
    similitud_ejes   = colMeans(matriz_C), # índice (iv): promedio de cada columna
    cosenos          = cosenos,            # índice (vi): con signo (signo arbitrario)
    lado = consenso$lado, tipo_particion = consenso$tipo_particion
  ))
}


# FUNCIÓN 5: Índices de variabilidad (vii)-(ix) y contribuciones (x) (ecs. 24-27)
# Usan los DATOS de cada ocasión (tablas transformadas) y los ejes comunes.
#   (vii)  % de la variabilidad de cada ocasión que recoge cada eje común
#   (viii) % de la variabilidad de cada ocasión que recogen todos los ejes comunes
#   (ix)   % de la variabilidad de TODAS las ocasiones que recoge cada eje común
#   (x)    contribución de cada eje común a cada elemento (por mil), con las
#          tablas de todas las ocasiones apiladas
# Comparando variables, cada tabla se usa tal cual (individuos × variables).
# Comparando individuos, se usa transpuesta (variables × individuos).
metabi_variabilidad <- function(planos, consenso) {
  
  ejes_comunes <- consenso$ejes_comunes
  k            <- consenso$k
  ocasiones    <- dimnames(planos$tablas_transformadas)[[3]]
  
  # 1. Dónde guardar
  variabilidad_ejes <- matrix(NA, nrow = length(ocasiones), ncol = k,
                              dimnames = list(ocasiones, colnames(ejes_comunes)))
  variabilidad_total_ocasion <- rep(NA, length(ocasiones))
  names(variabilidad_total_ocasion) <- ocasiones
  tablas_apiladas <- NULL
  tabla_primera <- planos$tablas_transformadas[, , ocasiones[1]]
  if (consenso$lado == "filas") tabla_primera <- t(tabla_primera)
  calidad_moviles <- array(NA, dim = c(nrow(tabla_primera), k, length(ocasiones)),
                           dimnames = list(rownames(tabla_primera), colnames(ejes_comunes), ocasiones))
  
  # 2. Una ocasión cada vez
  for (ocasion in ocasiones) {
    tabla_ocasion <- planos$tablas_transformadas[, , ocasion]
    if (consenso$lado == "filas") tabla_ocasion <- t(tabla_ocasion)   # variables × individuos
    presentes <- stats::complete.cases(tabla_ocasion)                  # los que están en esa ocasión
    tabla_ocasion <- tabla_ocasion[presentes, , drop = FALSE]
    
    coordenadas_ocasion <- tabla_ocasion %*% ejes_comunes             # los datos sobre los ejes comunes
    # Calidad de cada elemento en la ocasión (como "Goodness of fit of the individuals" de
    # MultBiplot): su coordenada² en cada eje común / su largo² total, en %
    calidad_moviles[presentes, , ocasion] <- 100 * coordenadas_ocasion^2 / rowSums(tabla_ocasion^2)
    variabilidad_recogida <- colSums(coordenadas_ocasion^2)           # b_j' X'X b_j, un número por eje
    variabilidad_total_ocasion[ocasion] <- sum(tabla_ocasion^2)       # traza de X'X
    
    variabilidad_ejes[ocasion, ] <- 100 * variabilidad_recogida / variabilidad_total_ocasion[ocasion]  # (vii)
    
    tablas_apiladas <- rbind(tablas_apiladas, tabla_ocasion)          # para (ix) y (x)
  }
  
  # 3. (viii): suma de los ejes (los ejes comunes son perpendiculares)
  variabilidad_ocasion <- rowSums(variabilidad_ejes)
  variabilidad_acumulada <- variabilidad_ejes                         # (vii) acumulado, como la Tabla 4
  for (eje in seq_len(k)) {
    variabilidad_acumulada[, eje] <- rowSums(variabilidad_ejes[, 1:eje, drop = FALSE])
  }
  
  # 4. (ix): todas las ocasiones juntas
  coordenadas_apiladas <- tablas_apiladas %*% ejes_comunes
  variabilidad_global_ejes <- 100 * colSums(coordenadas_apiladas^2) / sum(tablas_apiladas^2)
  
  # 5. (x): correlación² de cada elemento con cada eje común, por mil
  correlaciones <- stats::cor(tablas_apiladas, coordenadas_apiladas)
  contribuciones <- 1000 * correlaciones^2
  
  # 6. Calidad de cada elemento comparado en el consenso (como "Goodness of fit of the
  #    variables" de MultBiplot, CommonSubspaceBiplot.m): (b_ij · λ_j)² / Σ todos los ejes, en %.
  #    No usa los datos: reparte cada elemento entre los ejes del consenso.
  descomposicion_total <- eigen(consenso$matriz_consenso, symmetric = TRUE)
  peso_ejes <- descomposicion_total$vectors %*% diag(descomposicion_total$values)
  calidad_consenso <- 100 * peso_ejes^2 / rowSums(peso_ejes^2)
  calidad_consenso <- calidad_consenso[, 1:k, drop = FALSE]
  dimnames(calidad_consenso) <- dimnames(ejes_comunes)

  return(list(
    variabilidad_ejes        = variabilidad_ejes,                # (vii) %
    variabilidad_acumulada   = variabilidad_acumulada,           # (vii) acumulado, como la Tabla 4
    variabilidad_ocasion     = variabilidad_ocasion,             # (viii) %
    variabilidad_propia      = planos$inercia_k,                 # techo: % con el plano propio de cada ocasión
    variabilidad_global_ejes = variabilidad_global_ejes,         # (ix) %
    contribuciones           = contribuciones,                   # (x) por mil
    calidad_consenso         = calidad_consenso,                 # % como MultBiplot (elementos comparados)
    calidad_moviles          = calidad_moviles,                  # % como MultBiplot (los que se mueven, por ocasión)
    lado = consenso$lado, tipo_particion = consenso$tipo_particion
  ))
}


# FUNCIÓN 6: Trayectorias en el mapa del consenso
# Comparando variables (columnas):
#   - individuos de cada ocasión = tabla_ocasion × ejes_comunes   (ec. 27: X* = X B; Figs. 1-3)
#   - variables de cada ocasión  = como las dibuja MultBiplot 23.0102 (comprobado con sus
#     coordenadas en prodelec con 3 y 4 variables, k = 2 y 3):
#     2 × (nº de variables) × (A'A)⁻¹ A_t' X_t, con A = los individuos de todas las
#     ocasiones apilados y A_t = los de esa ocasión. Todas las ocasiones se miden con
#     la misma matriz (A'A), así que
#     las diferencias entre ocasiones vienen solo de sus datos (A_t' X_t).
# Comparando individuos (filas): lo mismo, con la tabla transpuesta
#   (las variables se colocan directo y los individuos por regresión).
metabi_trayectorias <- function(planos, consenso) {
  
  ejes_comunes <- consenso$ejes_comunes
  k            <- consenso$k
  ocasiones    <- dimnames(planos$tablas_transformadas)[[3]]
  
  # Tabla de cada ocasión orientada según el lado:
  #   columnas: filas de la tabla = individuos  → se colocan directo
  #   filas:    filas de la tabla = variables   → se colocan directo
  orientar <- function(ocasion) {
    tabla_ocasion <- planos$tablas_transformadas[, , ocasion]
    if (consenso$lado == "filas") tabla_ocasion <- t(tabla_ocasion)
    tabla_ocasion
  }
  tabla_ejemplo      <- orientar(ocasiones[1])
  nombres_directos   <- rownames(tabla_ejemplo)   # los que se colocan directo
  nombres_regresion  <- colnames(tabla_ejemplo)   # los que se colocan por regresión
  nombres_ejes       <- colnames(ejes_comunes)
  
  # 1. Dónde guardar
  coordenadas_directas <- array(NA, dim = c(length(nombres_directos), k, length(ocasiones)),
                                dimnames = list(nombres_directos, nombres_ejes, ocasiones))
  coordenadas_regresion <- array(NA, dim = c(length(nombres_regresion), k, length(ocasiones)),
                                 dimnames = list(nombres_regresion, nombres_ejes, ocasiones))
  
  # 2. Colocar directo: tabla × ejes comunes
  #    (también es una regresión, pero los ejes comunes son perpendiculares y miden 1,
  #     así que (B'B)⁻¹B'x se reduce a B'x)
  for (ocasion in ocasiones) {
    coordenadas_directas[, , ocasion] <- orientar(ocasion) %*% ejes_comunes
  }
  
  
  # Matriz común: A'A con los individuos de todas las ocasiones (suma de las A_t'A_t)
  producto_total <- matrix(0, k, k)
  for (ocasion in ocasiones) {
    puntos_ocasion <- matrix(coordenadas_directas[, , ocasion], ncol = k)
    puntos_ocasion <- puntos_ocasion[stats::complete.cases(puntos_ocasion), , drop = FALSE]
    producto_total <- producto_total + t(puntos_ocasion) %*% puntos_ocasion
  }
  # Factor de MultBiplot: 2 × nº de columnas de la tabla (nº de variables comparando variables)
  factor_multbiplot <- 2 * ncol(tabla_ejemplo)

  # 3. Colocar por regresión: cada columna de la tabla sobre las coordenadas directas
  for (ocasion in ocasiones) {
    tabla_ocasion   <- orientar(ocasion)
    puntos_ocasion  <- matrix(coordenadas_directas[, , ocasion], ncol = k)   # A_t (directos × k)
    presentes       <- stats::complete.cases(puntos_ocasion)                 # los que están en esa ocasión
    puntos_ocasion  <- puntos_ocasion[presentes, , drop = FALSE]
    tabla_ocasion   <- tabla_ocasion[presentes, , drop = FALSE]
    
    coeficientes <- factor_multbiplot * solve(producto_total) %*% t(puntos_ocasion) %*% tabla_ocasion
    coordenadas_regresion[, , ocasion] <- t(coeficientes)
  }
  
  # 4. Nombrar según el lado
  if (consenso$lado == "columnas") {
    trayectorias_individuos <- coordenadas_directas
    trayectorias_variables  <- coordenadas_regresion
  } else {
    trayectorias_variables  <- coordenadas_directas
    trayectorias_individuos <- coordenadas_regresion
  }
  
  return(list(
    trayectorias_individuos = trayectorias_individuos,   # individuos × ejes × ocasiones
    trayectorias_variables  = trayectorias_variables,    # variables × ejes × ocasiones
    ejes_comunes            = ejes_comunes,              # posición de consenso de los elementos comparados
    lado = consenso$lado
  ))
}


# FUNCIÓN 7: Gráfico del Meta-Biplot (mapa del consenso + trayectorias)
# Versión del repo: igual que la de Jhanelly, con el sello común del grupo
# (R/sello_grafico.R: colores, flechas, etiquetas y tema).
# Comparando variables (como la Fig. 1 del artículo):
#   - variables del consenso = flechas desde el origen hasta los ejes comunes
#   - individuos            = un punto por ocasión, unidos en orden (trayectoria)
#   - variables por ocasión = puntos de cada ocasión unidos con línea punteada
# Comparando individuos: lo mismo con los papeles cambiados.
# trayectoria_individuos / trayectoria_variables: sin la de los elementos que se
#   mueven, cada uno es UN punto (el promedio de sus ocasiones, el compromiso de
#   MultBiplot); sin la de los comparados, solo quedan sus flechas del consenso.
# escalado_optimo: como "Optimal sc." de MultBiplot (en la app siempre activado).
# resaltar_individuos / resaltar_variables: nombres que se destacan; los demás se
#   atenúan (gris, sin nombre) o se ocultan, según no_resaltados.
# quitar_individuos / quitar_variables: nombres que no se dibujan (p. ej., los que no
#   llegan a una calidad mínima). El escalado se calcula antes, con todos.
# color_individuos / color_variables: color general de cada tipo.
# colores_individuos / colores_variables: color propio de algunos, vector con nombres,
#   p. ej. c(A = "#e34948"); los demás conservan el color general.
# color_nombres_individuos / color_nombres_variables: color de los nombres
#   (NULL = el mismo color de su punto o de su flecha).
# Un elemento que no está en todas las ocasiones no tiene trayectoria: se dibuja como
#   puntos sueltos, cada uno con su nombre.
metabi_grafico <- function(trayectorias, ejes = c(1, 2), mostrar = "ambos",
                           variabilidad = NULL, nombrar_ocasiones = TRUE,
                           trayectoria_individuos = TRUE, trayectoria_variables = TRUE,
                           escalado_optimo = TRUE,
                           resaltar_individuos = NULL, resaltar_variables = NULL,
                           no_resaltados = "atenuar",
                           quitar_individuos = NULL, quitar_variables = NULL,
                           color_individuos = COLOR_FILAS, color_variables = COLOR_VECTOR,
                           colores_individuos = NULL, colores_variables = NULL,
                           color_nombres_individuos = NULL, color_nombres_variables = NULL) {

  if (!(mostrar %in% c("ambos", "individuos", "variables")))
    stop("mostrar debe ser 'ambos', 'individuos' o 'variables'", call. = FALSE)
  if (!(no_resaltados %in% c("atenuar", "ocultar")))
    stop("no_resaltados debe ser 'atenuar' u 'ocultar'", call. = FALSE)
  if (length(ejes) != 2 || any(ejes > ncol(trayectorias$ejes_comunes)))
    stop("ejes debe tener dos ejes comunes entre 1 y k", call. = FALSE)

  # 1. Pasar un cubo de coordenadas (elementos × ejes × ocasiones) a tabla larga
  cubo_a_tabla <- function(cubo_coordenadas) {
    ocasiones <- dimnames(cubo_coordenadas)[[3]]
    tabla <- NULL
    for (ocasion in ocasiones) {
      tabla <- rbind(tabla, data.frame(
        elemento = dimnames(cubo_coordenadas)[[1]],
        ocasion  = ocasion,
        x = cubo_coordenadas[, ejes[1], ocasion],
        y = cubo_coordenadas[, ejes[2], ocasion]))
    }
    tabla$orden <- match(tabla$ocasion, ocasiones)
    tabla <- tabla[!is.na(tabla$x) & !is.na(tabla$y), ]              # los ausentes en una ocasión
    tabla[order(tabla$elemento, tabla$orden), ]
  }
  n_ocasiones <- dim(trayectorias$trayectorias_individuos)[3]
  puntos_individuos <- cubo_a_tabla(trayectorias$trayectorias_individuos)
  puntos_variables  <- cubo_a_tabla(trayectorias$trayectorias_variables)

  # 2. Flechas del consenso (los elementos comparados, largo 1)
  flechas_consenso <- data.frame(
    elemento = rownames(trayectorias$ejes_comunes),
    x = trayectorias$ejes_comunes[, ejes[1]],
    y = trayectorias$ejes_comunes[, ejes[2]])

  # 3. Qué papel tiene cada tipo según el lado
  #    columnas: flechas = variables, puntos que se mueven = individuos
  #    filas:    flechas = individuos, puntos que se mueven = variables
  if (trayectorias$lado == "columnas") {
    tipo_flechas <- "variables"; tipo_moviles <- "individuos"
    puntos_moviles <- puntos_individuos; puntos_regresion <- puntos_variables
    cubo_moviles <- trayectorias$trayectorias_individuos
  } else {
    tipo_flechas <- "individuos"; tipo_moviles <- "variables"
    puntos_moviles <- puntos_variables; puntos_regresion <- puntos_individuos
    cubo_moviles <- trayectorias$trayectorias_variables
  }
  color_de <- function(tipo) if (tipo == "individuos") color_individuos else color_variables
  colores_propios_de <- function(tipo) if (tipo == "individuos") colores_individuos else colores_variables
  color_nombres_de <- function(tipo) if (tipo == "individuos") color_nombres_individuos else color_nombres_variables
  ver_flechas <- mostrar %in% c("ambos", tipo_flechas)
  ver_moviles <- mostrar %in% c("ambos", tipo_moviles)
  con_trayectoria <- function(tipo) if (tipo == "individuos") trayectoria_individuos else trayectoria_variables
  con_trayectoria_moviles   <- con_trayectoria(tipo_moviles)
  con_trayectoria_regresion <- con_trayectoria(tipo_flechas)
  ultima <- max(puntos_moviles$orden)

  # Compromiso: el promedio de las ocasiones de cada elemento que se mueve
  compromiso <- stats::aggregate(cbind(x, y) ~ elemento, data = puntos_moviles, FUN = mean)

  # Escalado óptimo (como "Optimal sc." de MultBiplot, medido en sus gráficos):
  # los puntos que se mueven se dividen entre s y las flechas se multiplican por s, con
  #   s = (largo² medio de los puntos / largo² medio de las flechas)^(1/4)
  # Las trayectorias por regresión van × s, como las flechas (igual que MultBiplot).
  # No cambia ángulos ni el orden de las proyecciones; solo el tamaño del dibujo.
  factor_escala <- 1
  if (escalado_optimo) {
    largo2_puntos  <- mean(puntos_moviles$x^2 + puntos_moviles$y^2)
    largo2_flechas <- mean(flechas_consenso$x^2 + flechas_consenso$y^2)
    factor_escala  <- (largo2_puntos / largo2_flechas)^(1/4)
    puntos_moviles[, c("x", "y")]   <- puntos_moviles[, c("x", "y")] / factor_escala
    compromiso[, c("x", "y")]       <- compromiso[, c("x", "y")] / factor_escala
    flechas_consenso[, c("x", "y")] <- flechas_consenso[, c("x", "y")] * factor_escala
    puntos_regresion[, c("x", "y")] <- puntos_regresion[, c("x", "y")] * factor_escala
  }
  nota_escala <- if (escalado_optimo) {
    sprintf("Escalado óptimo: puntos ÷ %s y flechas × %s",
            format(round(factor_escala, 3), decimal.mark = ","),
            format(round(factor_escala, 3), decimal.mark = ","))
  } else NULL

  # 4. Colores y resaltar: color de cada elemento (el general o el propio), color de su
  #    nombre y si lleva nombre. Los no resaltados se atenúan (gris, sin nombre) o se
  #    quitan. Lo atenuado se dibuja primero (debajo).
  marcar <- function(tabla, tipo) {
    resaltados <- if (tipo == "individuos") resaltar_individuos else resaltar_variables
    tabla$color <- color_de(tipo)
    colores_propios <- colores_propios_de(tipo)
    con_color_propio <- tabla$elemento %in% names(colores_propios)
    tabla$color[con_color_propio] <- colores_propios[tabla$elemento[con_color_propio]]
    color_nombres <- color_nombres_de(tipo)
    tabla$color_nombre <- if (is.null(color_nombres)) tabla$color else color_nombres
    tabla$con_nombre <- TRUE
    if (length(resaltados)) {
      apagado <- !(tabla$elemento %in% resaltados)
      if (no_resaltados == "ocultar") {
        tabla <- tabla[!apagado, , drop = FALSE]
      } else {
        tabla$color[apagado] <- COLOR_ATENUADO
        tabla$con_nombre[apagado] <- FALSE
      }
    }
    if (is.null(tabla$orden)) tabla[order(tabla$con_nombre), , drop = FALSE]
    else tabla[order(tabla$con_nombre, tabla$elemento, tabla$orden), , drop = FALSE]
  }
  puntos_moviles   <- marcar(puntos_moviles, tipo_moviles)
  compromiso       <- marcar(compromiso, tipo_moviles)
  flechas_consenso <- marcar(flechas_consenso, tipo_flechas)
  puntos_regresion <- marcar(puntos_regresion, tipo_flechas)

  # Quitar del dibujo los elementos indicados (después del escalado, que usa a todos)
  quitar <- function(tabla, tipo) {
    fuera <- if (tipo == "individuos") quitar_individuos else quitar_variables
    if (length(fuera)) tabla[!(tabla$elemento %in% fuera), , drop = FALSE] else tabla
  }
  puntos_moviles   <- quitar(puntos_moviles, tipo_moviles)
  compromiso       <- quitar(compromiso, tipo_moviles)
  flechas_consenso <- quitar(flechas_consenso, tipo_flechas)
  puntos_regresion <- quitar(puntos_regresion, tipo_flechas)

  # Trayectorias solo si TODOS están en todas las ocasiones; si falta uno, ninguna
  # (todos se dibujan como puntos sueltos, cada uno con su nombre)
  hay_trayectorias <- !anyNA(cubo_moviles)
  puntos_trayectoria <- if (hay_trayectorias) puntos_moviles else puntos_moviles[0, , drop = FALSE]
  puntos_sueltos     <- if (hay_trayectorias) puntos_moviles[0, , drop = FALSE] else puntos_moviles

  # Último tramo de cada trayectoria: solo ahí va la punta de flecha (como segmento,
  # para que también se vea bien en la vista dinámica de la app)
  ultimo_tramo <- do.call(rbind, lapply(split(puntos_trayectoria, puntos_trayectoria$elemento), function(d) {
    d <- d[order(d$orden), ]
    n <- nrow(d)
    if (n < 2) return(NULL)
    data.frame(elemento = d$elemento[n], x0 = d$x[n - 1], y0 = d$y[n - 1], x = d$x[n], y = d$y[n],
               color = d$color[n], con_nombre = d$con_nombre[n])
  }))
  hay <- function(tabla) !is.null(tabla) && nrow(tabla) > 0

  # 5. Títulos de los ejes
  titulo_eje <- function(eje) {
    if (is.null(variabilidad)) return(paste("Eje común", eje))
    sub("^Eje", "Eje común", titulo_eje_sello(eje, variabilidad$variabilidad_global_ejes[eje]))
  }

  # 6. Dibujar por capas
  grafico <- ggplot2::ggplot() + ejes_cero()

  if (ver_flechas) {
    if (con_trayectoria_regresion && hay(puntos_regresion)) {
      grafico <- grafico +
        ggplot2::geom_path(data = puntos_regresion,
                           ggplot2::aes(x = x, y = y, group = elemento, colour = color),
                           linetype = "dotted", alpha = 0.8) +
        ggplot2::geom_point(data = puntos_regresion, ggplot2::aes(x = x, y = y, colour = color),
                            size = 0.8, alpha = 0.8)
    }
    if (hay(flechas_consenso)) {
      grafico <- grafico +
        ggplot2::geom_segment(data = flechas_consenso,
                              ggplot2::aes(x = 0, y = 0, xend = x, yend = y, colour = color),
                              arrow = flecha_sello())
    }
    if (hay(flechas_consenso[flechas_consenso$con_nombre, ])) {
      grafico <- grafico +
        etiqueta_vector(flechas_consenso[flechas_consenso$con_nombre, ],
                        ggplot2::aes(x = x, y = y, label = elemento, colour = color_nombre))
    }
  }

  if (ver_moviles && !con_trayectoria_moviles && hay(compromiso)) {
    grafico <- grafico +
      ggplot2::geom_point(data = compromiso, ggplot2::aes(x = x, y = y, colour = color), size = 2)
    if (hay(compromiso[compromiso$con_nombre, ])) {
      grafico <- grafico +
        etiqueta_punto(compromiso[compromiso$con_nombre, ],
                       ggplot2::aes(x = x, y = y, label = elemento, colour = color_nombre), max.overlaps = Inf)
    }
  }

  if (ver_moviles && con_trayectoria_moviles && hay(puntos_moviles)) {
    if (hay(puntos_trayectoria)) {
      grafico <- grafico +
        ggplot2::geom_path(data = puntos_trayectoria,
                           ggplot2::aes(x = x, y = y, group = elemento, colour = color), alpha = 0.6)
    }
    grafico <- grafico +
      ggplot2::geom_point(data = puntos_moviles, ggplot2::aes(x = x, y = y, colour = color), size = 1.5)
    if (hay(ultimo_tramo)) {
      grafico <- grafico +
        ggplot2::geom_segment(data = ultimo_tramo,
                              ggplot2::aes(x = x0, y = y0, xend = x, yend = y, colour = color),
                              alpha = 0.6, arrow = flecha_sello())
    }
    con_nombre <- puntos_moviles[puntos_moviles$con_nombre, ]
    if (hay(con_nombre)) {
      # Con trayectorias, el nombre va en la última ocasión; sin ellas, en cada punto
      nombres <- if (hay_trayectorias) con_nombre[con_nombre$orden == ultima, ] else con_nombre
      grafico <- grafico +
        etiqueta_punto(nombres, ggplot2::aes(x = x, y = y, label = elemento, colour = color_nombre),
                       max.overlaps = Inf)
      if (nombrar_ocasiones) {
        grafico <- grafico +
          ggplot2::geom_text(data = con_nombre, ggplot2::aes(x = x, y = y, label = ocasion),
                             colour = COLOR_SUAVE, size = 2.3, vjust = -0.8)
      }
    }
  }

  grafico +
    ggplot2::scale_colour_identity() +
    ggplot2::coord_equal() +
    ggplot2::labs(x = titulo_eje(ejes[1]), y = titulo_eje(ejes[2]), caption = nota_escala) +
    tema_sello()
}
