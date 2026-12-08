# =============================================================================
# STATIS Canónico (CANOSTATIS; Vallejo-Arboleda, Vicente-Villardón y
# Galindo-Villardón, 2007): K tablas con individuos clasificados a priori en
# G grupos (tratamientos, regiones...). Es STATIS-ACT con la métrica de
# Mahalanobis entre las medias de los grupos, así que separa la variabilidad
# «entre» grupos de la variabilidad «dentro» de los grupos.
#
# Cada tabla k es un «estudio» (X̄_k, S_k⁻¹, D):
#   X̄_k  medias de los grupos (G × J_k) de la tabla centrada
#   S_k  covarianza dentro de los grupos, combinada:
#        S_k = (X_kᵀX_k − X̄_kᵀ D X̄_k) / (I_k − G)
#   D    diag(I_1, ..., I_G), los tamaños de los grupos
#   W_k = X̄_k S_k⁻¹ X̄_kᵀ  (productos escalares de Mahalanobis entre medias)
#
#   1. Interestructura: <W_k|W_k'> = tr(D W_k D W_k'); con los estudios
#      normalizados es el RV. Coordenadas E = L Γ^(1/2).
#   2. Compromiso: W_c = Σ α_k W_k, α_k = (Σ_τ √s_ττ / √γ1) l_k1, y
#      D^(1/2) W_c D^(1/2) = P Δ Pᵀ. Medias de compromiso A^c = D^(-1/2) P Δ^(1/2) (ec. 3).
#   3. Biplot (intraestructura): B̃_k = X̄_kᵀ D^(1/2) P Δ^(-1/2), de modo que
#      X̄_k = A^c B̃_kᵀ (ec. 5). La fila j de B̃_k es la variable j en la
#      ocasión k: unidas en orden forman su trayectoria.
#   4. Trayectorias clásicas de los grupos (ec. 4): W_k D U Δ^(-1/2), con U =
#      D^(-1/2) P. Se multiplican por Σα para que A^c sea su baricentro con pesos
#      α/Σα, como en el STATIS de la app. El artículo las imprime con Δ^(1/2); el
#      exponente solo cambia la escala de cada eje, no la calidad (cos²).
#
# Base de ejemplo: cacao en Ecuador, 2023 (19 provincias en 3 regiones), aportada
# por Marlon. Las regiones son los grupos y los tres bloques de indicadores son las
# tablas: el método vale para tablas con variables distintas (sección 1 del artículo).
# =============================================================================

PREPARACIONES_CANONICO <- c(
  "Estandarizar en cada tabla (media y desviación de la tabla)" = "parcial",
  "Solo centrar en cada tabla" = "centrar"
)

# ------------------------------------------------------------------ Motor ----

#' Motor del STATIS Canónico
#'
#' @param tablas lista con nombre de matrices numéricas (individuos × variables),
#'   una por ocasión o bloque, ya preparadas (se vuelven a centrar).
#' @param grupos lista paralela con el grupo de cada fila de cada tabla.
#' @param ejes ejes del compromiso que se conservan.
#' @return lista con todas las piezas del método.
#' @export
motor_statis_canonico <- function(tablas, grupos, ejes = 2) {
  K <- length(tablas)
  niveles_tabla <- names(tablas)
  if (K < 2) stop("Se necesitan al menos 2 tablas (ocasiones o bloques).", call. = FALSE)
  niveles_grupo <- unique(as.character(grupos[[1]]))
  for (k in seq_len(K)) {
    g <- unique(as.character(grupos[[k]]))
    if (!setequal(g, niveles_grupo)) {
      stop("Los mismos grupos deben estar en todas las tablas. En «", niveles_tabla[k], "» ",
           if (length(setdiff(niveles_grupo, g))) paste0("faltan: ", paste(setdiff(niveles_grupo, g), collapse = ", "))
           else paste0("sobran: ", paste(setdiff(g, niveles_grupo), collapse = ", ")), ".", call. = FALSE)
    }
  }
  G <- length(niveles_grupo)
  if (G < 2) stop("Se necesitan al menos 2 grupos.", call. = FALSE)

  # Un estudio por tabla: medias de grupo, covarianza dentro y operador W_k
  estudios <- lapply(seq_len(K), function(k) {
    X <- as.matrix(tablas[[k]])
    g <- factor(as.character(grupos[[k]]), levels = niveles_grupo)
    n <- nrow(X); J <- ncol(X)
    if (n - G < J) {
      stop("En «", niveles_tabla[k], "» hay ", n, " individuos, ", G, " grupos y ", J,
           " variables: la covarianza dentro de los grupos necesita al menos ", J + G,
           " individuos (I − G ≥ número de variables).", call. = FALSE)
    }
    X <- sweep(X, 2, colMeans(X))
    tam <- as.numeric(table(g))
    medias <- rowsum(X, g)[niveles_grupo, , drop = FALSE] / tam
    S <- (crossprod(X) - crossprod(medias * sqrt(tam))) / (n - G)
    inv <- tryCatch(solve(S), error = function(e) NULL)
    if (is.null(inv) || rcond(S) < 1e-12) {
      stop("En «", niveles_tabla[k], "» la covarianza dentro de los grupos no se puede invertir: ",
           "hay variables redundantes (una es combinación de otras) o constantes dentro de los grupos.",
           call. = FALSE)
    }
    W <- medias %*% inv %*% t(medias)
    dimnames(W) <- list(niveles_grupo, niveles_grupo)
    list(medias = medias, S = S, W = W, tam = tam, n = n)
  })
  tam <- estudios[[1]]$tam
  D <- diag(tam, nrow = G)
  Dm <- diag(sqrt(tam), nrow = G)          # D^(1/2)
  Dmi <- diag(1 / sqrt(tam), nrow = G)     # D^(-1/2)
  # Los tamaños de grupo deben ser los mismos en todas las tablas (D es única)
  for (k in seq_len(K)) {
    if (!isTRUE(all.equal(estudios[[k]]$tam, tam))) {
      stop("Cada grupo debe tener el mismo número de individuos en todas las tablas (la métrica D es común). ",
           "En «", niveles_tabla[k], "» cambia.", call. = FALSE)
    }
  }

  # 1. Interestructura: producto de Hilbert-Schmidt con la métrica D
  W <- lapply(estudios, `[[`, "W")
  hs <- function(a, b) sum(diag(D %*% a %*% D %*% b))
  SW <- outer(seq_len(K), seq_len(K), Vectorize(function(i, j) hs(W[[i]], W[[j]])))
  if (any(diag(SW) < 1e-14)) {
    stop("En alguna tabla las medias de los grupos son todas iguales: no hay nada que discriminar.", call. = FALSE)
  }
  normas <- sqrt(diag(SW))
  RV <- SW / outer(normas, normas)
  dimnames(RV) <- list(niveles_tabla, niveles_tabla)
  Wn <- Map(`/`, W, normas)                           # estudios normalizados
  eR <- eigen(RV, symmetric = TRUE)
  l1 <- eR$vectors[, 1]
  if (sum(l1) < 0) l1 <- -l1
  gamma <- pmax(eR$values, 0)
  coord_inter <- eR$vectors %*% diag(sqrt(gamma), nrow = K)

  # 2. Compromiso. Con estudios normalizados s_ττ = 1, así que Σ √s_ττ = K
  alfa <- K / sqrt(gamma[1]) * l1
  Wc <- Reduce(`+`, Map(`*`, Wn, alfa))
  dimnames(Wc) <- list(niveles_grupo, niveles_grupo)
  M <- Dm %*% Wc %*% Dm
  eM <- eigen((M + t(M)) / 2, symmetric = TRUE)
  r <- sum(eM$values > max(eM$values) * 1e-10)
  if (r < 2) stop("El compromiso tiene un solo eje (con 2 grupos solo hay una dirección): no se puede dibujar un plano. Usa al menos 3 grupos.", call. = FALSE)
  P <- eM$vectors[, seq_len(r), drop = FALSE]
  Delta <- eM$values[seq_len(r)]
  Ac <- Dmi %*% P %*% diag(sqrt(Delta), nrow = r)     # ec. (3)
  U <- Dmi %*% P
  rownames(Ac) <- niveles_grupo
  colnames(Ac) <- paste("Eje", seq_len(r))
  cos2 <- vapply(seq_len(K), function(k) hs(Wn[[k]], Wc)^2 / (hs(Wn[[k]], Wn[[k]]) * hs(Wc, Wc)), 0)

  # 3. Biplot: marcadores de las variables en cada tabla (ec. 5)
  B <- lapply(seq_len(K), function(k) {
    b <- t(estudios[[k]]$medias) %*% Dm %*% P %*% diag(1 / sqrt(Delta), nrow = r)
    colnames(b) <- paste("Eje", seq_len(r))
    b
  })
  names(B) <- niveles_tabla
  reconstruccion <- max(vapply(seq_len(K), function(k) max(abs(estudios[[k]]$medias - Ac %*% t(B[[k]]))), 0))

  # 4. Trayectorias clásicas de los grupos (ec. 4), con A^c como baricentro
  Ak <- lapply(Wn, function(w) {
    a <- sum(alfa) * w %*% D %*% U %*% diag(1 / sqrt(Delta), nrow = r)
    dimnames(a) <- list(niveles_grupo, paste("Eje", seq_len(r)))
    a
  })
  baricentro <- max(abs(Reduce(`+`, Map(`*`, Ak, alfa / sum(alfa))) - Ac))

  list(estudios = estudios, niveles_tabla = niveles_tabla, niveles_grupo = niveles_grupo,
       tam = tam, RV = RV, SW = SW, gamma = gamma, coord_inter = coord_inter, l1 = l1, alfa = alfa,
       cos2 = cos2, Wc = Wc, Delta = Delta, Ac = Ac, B = B, Ak = Ak, r = r,
       nf = max(2L, min(as.integer(ejes), r)),
       control = c(reconstruccion = reconstruccion, baricentro = baricentro))
}

# ------------------------------------------------------------ Calidades ----

# Calidades del artículo (%). Suma de cuadrados de las medias con la métrica D:
# el eje s explica Δ_s · b_js² de la variable j en la tabla k.
calidades_canonico <- function(m, ejes = seq_len(m$nf)) {
  r <- m$r
  # Tabla 1: medias de compromiso (cos² en el espacio completo)
  total_g <- rowSums(m$Ac^2)
  grupos <- 100 * m$Ac^2 / total_g
  # Tabla 2: cada grupo en cada tabla (trayectorias clásicas)
  grupos_tabla <- do.call(rbind, lapply(seq_along(m$Ak), function(k) {
    a <- m$Ak[[k]]
    data.frame(Grupo = rownames(a), Ocasión = m$niveles_tabla[k],
               `Calidad plano (%)` = 100 * rowSums(a[, ejes, drop = FALSE]^2) / rowSums(a^2),
               check.names = FALSE, row.names = NULL)
  }))
  # Tablas 3 y 4: variables en el biplot
  ss <- lapply(m$B, function(b) sweep(b^2, 2, m$Delta, "*"))
  var_tabla <- do.call(rbind, lapply(seq_along(ss), function(k) {
    s <- ss[[k]]
    data.frame(Variable = rownames(s), Ocasión = m$niveles_tabla[k],
               `Eje 1 (%)` = 100 * s[, 1] / rowSums(s),
               `Plano (%)` = 100 * rowSums(s[, ejes, drop = FALSE]) / rowSums(s),
               check.names = FALSE, row.names = NULL)
  }))
  mismas <- all(vapply(m$B, function(b) setequal(rownames(b), rownames(m$B[[1]])), TRUE))
  var_global <- if (mismas) {
    v <- rownames(m$B[[1]])
    tot <- Reduce(`+`, lapply(ss, function(s) s[v, , drop = FALSE]))
    data.frame(Variable = v, `Eje 1 (%)` = 100 * tot[, 1] / rowSums(tot),
               `Plano (%)` = 100 * rowSums(tot[, ejes, drop = FALSE]) / rowSums(tot),
               check.names = FALSE, row.names = NULL)
  }
  # Calidad global y de cada tabla (sección 3 del artículo)
  ss_tabla <- t(vapply(ss, colSums, numeric(r)))
  total <- sum(ss_tabla)
  tablas <- data.frame(Ocasión = m$niveles_tabla,
                       `Plano, % de la tabla` = 100 * rowSums(ss_tabla[, ejes, drop = FALSE]) / rowSums(ss_tabla),
                       `Plano, % del total` = 100 * rowSums(ss_tabla[, ejes, drop = FALSE]) / total,
                       check.names = FALSE, row.names = NULL)
  list(grupos = grupos, grupos_tabla = grupos_tabla, variables_tabla = var_tabla,
       variables = var_global, tablas = tablas,
       global = 100 * sum(ss_tabla[, ejes]) / total)
}

# ---------------------------------------------------------- Resultado ----

resultado_statis_canonico <- function(m, preparacion, llamada, resumen) {
  nf <- m$nf
  ejes_plano <- 1:2
  cal <- calidades_canonico(m, ejes_plano)
  inter <- interestructura_pta(list(RV = m$RV, tabw = m$l1, cos2 = m$cos2,
                                    RV.coo = m$coord_inter[, 1:2, drop = FALSE], RV.eig = m$gamma),
                               m$niveles_tabla)
  Ac <- m$Ac[, seq_len(nf), drop = FALSE]
  b_todas <- do.call(rbind, m$B)[, seq_len(nf), drop = FALSE]
  nombres_b <- unlist(lapply(m$B, rownames))
  ocas_b <- rep(m$niveles_tabla, vapply(m$B, nrow, 1L))
  tray_var <- como_trayectorias(b_todas, nombres_b, ocas_b, nf, "Variable")
  tray_grupos <- como_trayectorias(do.call(rbind, m$Ak)[, seq_len(nf), drop = FALSE],
                                   rep(m$niveles_grupo, length(m$Ak)),
                                   rep(m$niveles_tabla, each = length(m$niveles_grupo)), nf, "Grupo")
  vars <- b_todas
  rownames(vars) <- paste0(nombres_b, " (", ocas_b, ")")

  res <- nuevo_resultado(
    "statis_canonico", "STATIS Canónico", nombres = c(X = "las tablas", Y = "las tablas"),
    preparacion = list(X = etiqueta_canonico(preparacion)),
    inercia = tabla_inercia(m$Delta),
    interestructura = list(X = inter),
    filas = list(X = Ac),
    variables = list(X = como_coordenadas(vars, nf), Y = como_coordenadas(vars, nf)[0, , drop = FALSE]),
    trayectorias = list(X = tray_grupos),
    trayectorias_variables = list(X = tray_var),
    motor = m, llamada = llamada)
  res$ktablas <- resumen
  res$compromiso <- m$Wc
  res$control <- m$control
  res$calidad <- cal
  medias <- data.frame(Grupo = rownames(Ac), Tamaño = m$tam, Ac,
                       `Calidad eje 1 (%)` = cal$grupos[, 1],
                       `Calidad plano 1-2 (%)` = rowSums(cal$grupos[, 1:2, drop = FALSE]),
                       check.names = FALSE, row.names = NULL)
  res$tablas <- c(list(
    "Tablas" = resumen,
    "Interestructura (RV)" = tabla_rv(inter$RV),
    "Pesos y cos²" = inter$ocasiones,
    "Valores propios de la interestructura" = inter$inercia,
    "Valores propios del compromiso" = res$inercia,
    "Compromiso: medias de los grupos" = medias),
    if (!is.null(cal$variables)) list("Calidad de las variables (todas las tablas)" = cal$variables),
    list(
    "Calidad de las variables en cada tabla" = cal$variables_tabla,
    "Calidad de cada tabla en el plano" = cal$tablas,
    "Trayectorias: variables (biplot)" = tray_var,
    "Trayectorias: grupos" = merge(tray_grupos, cal$grupos_tabla, by = c("Grupo", "Ocasión"), sort = FALSE),
    "Compromiso (productos de Mahalanobis)" = coordenadas_a_tabla(m$Wc, "Grupo")))
  res
}

etiqueta_canonico <- function(codigo) {
  names(PREPARACIONES_CANONICO)[match(codigo, PREPARACIONES_CANONICO)] %||% codigo
}

preparar_tabla_canonico <- function(X, preparacion, nombre) {
  if (!preparacion %in% PREPARACIONES_CANONICO) {
    stop("Preparación no reconocida: ", preparacion, ". Usa «parcial» o «centrar».", call. = FALSE)
  }
  X <- sweep(X, 2, colMeans(X))
  if (preparacion == "parcial") {
    comprobar_no_constantes(X, nombre)
    X <- sweep(X, 2, sqrt(colMeans(X^2)), "/")
  }
  X
}

columna_grupo <- function(datos, grupo) {
  if (is.null(grupo) || !nzchar(grupo) || !grupo %in% names(datos)) {
    stop("Indica la columna de grupos: el STATIS Canónico compara grupos definidos a priori.", call. = FALSE)
  }
  g <- as.character(datos[[grupo]])
  if (anyNA(g) || any(!nzchar(g))) stop("La columna de grupos «", grupo, "» tiene valores vacíos.", call. = FALSE)
  g
}

# ------------------------------------------------------------- Funciones ----

#' STATIS Canónico (una tabla por ocasión)
#'
#' Individuos clasificados a priori en grupos y medidos en varias ocasiones
#' (formato largo). Compara las ocasiones por la estructura de las distancias
#' de Mahalanobis entre las medias de los grupos (Vallejo-Arboleda et al., 2007).
#' Los individuos pueden cambiar de una ocasión a otra, pero cada grupo debe
#' tener el mismo tamaño en todas.
#' @param datos data.frame en formato largo (una fila por individuo y ocasión).
#' @param variables variables numéricas.
#' @param ocasion columna de la ocasión.
#' @param grupo columna de los grupos a priori.
#' @param preparacion `"parcial"` (estandarizar en cada ocasión, como el
#'   artículo) o `"centrar"`. La métrica de Mahalanobis no depende de la escala:
#'   la preparación solo cambia las unidades de los marcadores de las variables.
#' @param ejes ejes del compromiso.
#' @return objeto `statislab`.
#' @export
statis_canonico <- function(datos, variables, ocasion, grupo, preparacion = "parcial", ejes = 2) {
  datos <- as.data.frame(datos, check.names = FALSE)
  if (identical(ocasion, grupo)) stop("La ocasión y los grupos deben ser columnas distintas.", call. = FALSE)
  g <- columna_grupo(datos, grupo)
  if (grupo %in% variables) stop("La columna de grupos no puede ser también una variable.", call. = FALSE)
  kt <- ktabla_larga(cbind(datos, .fila = seq_len(nrow(datos))), variables, ocasion, ".fila")
  g <- g[as.integer(kt$individuo)]
  tablas <- lapply(stats::setNames(kt$niveles, kt$niveles), function(k) {
    preparar_tabla_canonico(kt$X[kt$ocasion == k, , drop = FALSE], preparacion, k)
  })
  grupos <- lapply(kt$niveles, function(k) g[kt$ocasion == k])
  m <- motor_statis_canonico(tablas, grupos, ejes)
  resumen <- data.frame(Ocasión = kt$niveles, Individuos = as.integer(kt$n), Grupos = length(m$niveles_grupo),
                        Variables = length(variables), check.names = FALSE, row.names = NULL)
  resultado_statis_canonico(m, preparacion,
                            list(variables = variables, ocasion = ocasion, grupo = grupo,
                                 preparacion_x = preparacion, ejes = ejes), resumen)
}

#' STATIS Canónico con bloques de variables (una sola hoja)
#'
#' Los mismos individuos, clasificados en grupos, descritos por varios bloques
#' de variables (tablas con variables distintas, sección 1 del artículo).
#' @param datos data.frame: una fila por individuo.
#' @param bloques lista con nombre: las variables de cada bloque.
#' @inheritParams statis_canonico
#' @examples
#' cacao <- ejemplo_statis("cacao")
#' b <- BLOQUES_EJEMPLO$cacao
#' res <- statis_canonico_bloques(cacao, b$bloques, b$grupo)
#' res$tablas$`Pesos y cos²`
#' @export
statis_canonico_bloques <- function(datos, bloques, grupo, preparacion = "parcial", ejes = 2) {
  datos <- as.data.frame(datos, check.names = FALSE)
  if (!is.list(bloques) || length(bloques) < 2 || is.null(names(bloques)) || any(!nzchar(names(bloques)))) {
    stop("Indica al menos 2 bloques con nombre: list(Tabla1 = c(...), Tabla2 = c(...)).", call. = FALSE)
  }
  if (anyDuplicated(names(bloques))) stop("Cada bloque necesita un nombre distinto.", call. = FALSE)
  g <- columna_grupo(datos, grupo)
  usadas <- unlist(bloques)
  if (grupo %in% usadas) stop("La columna de grupos no puede ser también una variable.", call. = FALSE)
  tablas <- lapply(names(bloques), function(b) {
    v <- bloques[[b]]
    if (!length(v)) stop("El bloque «", b, "» no tiene variables.", call. = FALSE)
    X <- matriz_numerica(datos, v)
    preparar_tabla_canonico(X, preparacion, b)
  })
  names(tablas) <- names(bloques)
  m <- motor_statis_canonico(tablas, rep(list(g), length(bloques)), ejes)
  resumen <- data.frame(Ocasión = names(bloques), Individuos = nrow(datos), Grupos = length(m$niveles_grupo),
                        Variables = vapply(bloques, length, 1L), check.names = FALSE, row.names = NULL)
  resultado_statis_canonico(m, preparacion,
                            list(bloques = bloques, grupo = grupo, preparacion_x = preparacion, ejes = ejes),
                            resumen)
}

# ----------------------------------------------------------------- Lectura ----

#' Lectura guiada del STATIS Canónico
#' @param res resultado de [statis_canonico()] o [statis_canonico_bloques()].
#' @param ejes plano que se interpreta.
#' @export
lectura_statis_canonico <- function(res, ejes = c(1, 2)) {
  m <- res$motor
  cal <- calidades_canonico(m, ejes)
  cg <- rowSums(cal$grupos[, ejes, drop = FALSE])
  bien <- rownames(m$Ac)[cg >= 50]; mal <- rownames(m$Ac)[cg < 50]
  vt <- cal$variables %||% NULL
  c(
    lectura_interestructura(res$interestructura$X, "las tablas"),
    sprintf("El plano %d-%d del compromiso recoge el %s de la estructura común de distancias de Mahalanobis entre los %d grupos.",
            ejes[1], ejes[2], pct(sum(res$inercia[[3]][ejes])), length(m$niveles_grupo)),
    if (length(bien)) sprintf("Medias de grupo bien representadas en el plano (calidad ≥ 50 %%): %s.", paste(bien, collapse = ", ")),
    if (length(mal)) sprintf("Medias de grupo con calidad menor que 50 %% (no interpretar su posición): %s.", paste(mal, collapse = ", ")),
    sprintf("Eje %d: los grupos que más se separan son %s.", ejes[1], destacadas(m$Ac, ejes[1])),
    sprintf("El biplot recoge el %s de la variabilidad de las medias de todas las tablas (suma de cuadrados con la métrica D).",
            pct(cal$global)),
    if (!is.null(vt)) {
      buenas <- vt$Variable[vt$`Plano (%)` >= 50]
      malas <- vt$Variable[vt$`Plano (%)` < 50]
      c(if (length(buenas)) sprintf("Variables que más discriminan entre los grupos (calidad del plano ≥ 50 %%): %s.", paste(buenas, collapse = ", ")),
        if (length(malas)) sprintf("Variables mal representadas (no interpretar su trayectoria): %s.", paste(malas, collapse = ", ")))
    },
    "En el biplot, la proyección del punto de una variable en una tabla sobre el vector de un grupo aproxima el efecto de ese grupo en esa variable: lejos del origen y en la dirección del grupo, efecto alto; hacia el lado opuesto, bajo.",
    "Si los puntos de la trayectoria de una variable están juntos, la diferencia entre grupos en esa variable es estable entre tablas; si se alejan, cambia (interacción con la ocasión).",
    "La distancia entre las medias de compromiso aproxima la distancia de Mahalanobis: tiene en cuenta la variabilidad dentro de los grupos.",
    "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión.")
}

# ----------------------------------------------------------------- Gráfico ----

#' Biplot del STATIS Canónico
#'
#' Medias de compromiso de los grupos como vectores y la trayectoria de cada
#' variable (un punto por tabla), como la figura 4 de Vallejo-Arboleda et al.
#' (2007). Las variables se dibujan multiplicadas por una constante para que se
#' vean a la escala de los grupos: el biplot es el mismo, porque todos los
#' productos escalares cambian en la misma proporción.
#' @param res resultado de [statis_canonico()].
#' @param ejes plano.
#' @param etiquetas,tam_texto etiquetas y su tamaño.
#' @param conectar unir los puntos de cada variable.
#' @param ocasiones tablas que se muestran (`NULL` = todas).
#' @param destacados,resto variables que se pintan y qué hacer con las demás.
#' @export
grafico_biplot_canonico <- function(res, ejes = c(1, 2), etiquetas = TRUE, tam_texto = 3.2, conectar = TRUE,
                                    ocasiones = NULL, destacados = NULL, resto = c("atenuar", "ocultar")) {
  resto <- match.arg(resto)
  A <- res$filas$X
  comprobar_ejes(A, ejes)
  tr <- res$trayectorias_variables$X
  cols <- paste("Eje", ejes)
  niveles <- levels(tr$Ocasión)
  escala <- sqrt(sum(A[, ejes]^2) / max(sum(as.matrix(tr[cols])^2), 1e-12) * nrow(tr) / nrow(A))
  df <- data.frame(elemento = tr$Variable, Ocasión = factor(tr$Ocasión, levels = niveles),
                   x = tr[[cols[1]]] * escala, y = tr[[cols[2]]] * escala)
  if (length(ocasiones)) df <- df[df$Ocasión %in% ocasiones, , drop = FALSE]
  df <- df[order(df$elemento, as.integer(df$Ocasión)), ]
  g <- data.frame(x = A[, ejes[1]], y = A[, ejes[2]], etiqueta = rownames(A))
  encuadre <- rbind(df[c("x", "y")], g[c("x", "y")])
  p <- base_plano() +
    ggplot2::geom_segment(data = g, ggplot2::aes(x = 0, y = 0, xend = .data$x, yend = .data$y),
                          colour = COLOR_FILAS, arrow = flecha_sello())
  if (length(destacados)) {
    otros <- df[!as.character(df$elemento) %in% destacados, , drop = FALSE]
    if (resto == "atenuar" && nrow(otros)) {
      p <- p + ggplot2::geom_point(data = otros, ggplot2::aes(.data$x, .data$y), colour = COLOR_ATENUADO, size = 1.6)
    }
    df <- df[as.character(df$elemento) %in% destacados, , drop = FALSE]
  }
  if (conectar && any(duplicated(df$elemento))) {
    p <- p + ggplot2::geom_path(data = df, ggplot2::aes(.data$x, .data$y, group = .data$elemento),
                                colour = "#c9c8c2", linewidth = 0.45)
  }
  p <- p + ggplot2::geom_point(data = df, ggplot2::aes(.data$x, .data$y, colour = .data$Ocasión), size = 2.1) +
    ggplot2::scale_colour_manual(values = colores_ocasiones(niveles), name = NULL, drop = TRUE)
  if (etiquetas) {
    ultimo <- df[!duplicated(df$elemento, fromLast = TRUE), , drop = FALSE]
    p <- p + etiqueta_vector(g, ggplot2::aes(.data$x, .data$y, label = .data$etiqueta), size = tam_texto,
                             fontface = "bold", colour = COLOR_FILAS) +
      etiqueta_punto(ultimo, ggplot2::aes(.data$x, .data$y, label = .data$elemento), size = tam_texto * 0.85,
                     colour = COLOR_TINTA)
  }
  plano(p, encuadre$x, encuadre$y, etiqueta_eje(res, ejes[1]), etiqueta_eje(res, ejes[2]),
        titulo = "Biplot del STATIS Canónico",
        subtitulo = sprintf("Flechas: medias de compromiso de los grupos. Puntos: cada variable en cada tabla (dibujadas ×%s).",
                            num(escala, 3)))
}
