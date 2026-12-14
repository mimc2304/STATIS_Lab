# =============================================================================
# STATIS DUAL Canónico (Vallejo, Vicente, Galindo, Fernández, Fernández y
# Bécares, 2008, Rev. Colomb. Estad. 31(2), 321-340). Versión dual del STATIS
# Canónico: individuos clasificados a priori en G grupos y medidos con las MISMAS
# J variables en K ocasiones. Compara las ocasiones por la covariación ENTRE
# grupos de las variables, medida con la métrica de la covarianza común DENTRO
# de los grupos, y da un biplot con las trayectorias de las medias de los grupos.
#
# Cada ocasión k es un estudio (X̄_k, M_f, D):
#   X̄_k  medias de los grupos (G × J) de la tabla centrada
#   D    diag(I_1, ..., I_G), los tamaños de los grupos (métrica de las columnas)
#   S_k  covarianza dentro de los grupos: (X_kᵀX_k − X̄_kᵀ D X̄_k) / (I − G)
#   M_f  = S⁻¹, con S = media de las S_k (el artículo usa esta en el ejemplo) o
#        el consenso STATIS-ACT de las S_k (segunda opción de la sección 2.1)
#   R_k  = X̄_kᵀ D X̄_k (J × J), el objeto de la ocasión
#
#   1. Interestructura (2.2): <R_k|R_k'> = tr(M_f R_k M_f R_k'); con los objetos
#      normalizados es el RV (ec. 1). Coordenadas E = L Γ^(1/2).
#   2. Compromiso (2.3): R_c = Σ α_k R_k (ec. 2), α_k = (Σ_τ √s_ττ / √γ1) l_k1
#      (ec. 3). M_f^(1/2) R_c M_f^(1/2) = Q Λ Qᵀ (ec. 4); V = M_f^(-1/2) Q.
#      Variables compromiso B^c = M_f^(-1/2) Q Λ^(1/2) (ec. 6).
#   3. Trayectorias clásicas de las variables (ec. 7): R_k M_f V Λ^(-1/2). Se
#      multiplican por Σα para que B^c sea su baricentro con pesos α/Σα.
#   4. Biplot (2.4): con X̃ = [√α_k D^(1/2) X̄_k] apiladas, R_c = X̃ᵀX̃ (ec. 9) y
#      X̄_k = A_k (B^c)ᵀ (ec. 10), con A_k = X̄_k M_f^(1/2) Q Λ^(-1/2): las
#      medias de los grupos en cada ocasión, que unidas forman su trayectoria.
#      Con objetos normalizados, X̄_k se divide por ||R_k||^(1/2).
#   5. Calidades (2.4 y tablas 3 a 5 del artículo): cos² de cada variable
#      compromiso, de cada media en cada ocasión y de cada trayectoria completa,
#      y la parte de cada ocasión recogida por el plano.
#
# Base de ejemplo: cacao en Ecuador 2023-2024 (19 provincias en 3 regiones),
# aportada por Marlon. Su script (rama «Statist-canónico-y-dual-canónico») sigue
# este mismo esquema; aquí se completan el biplot de los grupos (ec. 10), las
# trayectorias de las variables (ec. 7), las calidades y la métrica de consenso,
# y no se limitan los ejes a G − 1: el compromiso reúne las K ocasiones y puede
# tener hasta min(J, K(G − 1)) ejes.
# =============================================================================

PREPARACIONES_DUAL_CANONICO <- c(
  "Estandarizar con todas las ocasiones y centrar cada ocasión" = "global",
  "Solo centrar cada ocasión (como el artículo)" = "centrar"
)

METRICAS_DUAL_CANONICO <- c(
  "Media de las covarianzas dentro de los grupos" = "media",
  "Consenso STATIS-ACT de las covarianzas dentro de los grupos" = "consenso"
)

# Raíz y raíz inversa de una matriz simétrica definida positiva
raiz_simetrica <- function(S, p = 1 / 2) {
  e <- eigen((S + t(S)) / 2, symmetric = TRUE)
  e$vectors %*% diag(e$values^p, nrow = length(e$values)) %*% t(e$vectors)
}

# ------------------------------------------------------------------ Motor ----

#' Motor del STATIS DUAL Canónico
#'
#' @param tablas lista con nombre de matrices numéricas (individuos × variables),
#'   una por ocasión, con las mismas variables; se vuelven a centrar.
#' @param grupos lista paralela con el grupo de cada fila de cada tabla.
#' @param metrica `"media"` (S = media de las covarianzas dentro de los grupos)
#'   o `"consenso"` (compromiso STATIS-ACT de esas covarianzas).
#' @param normalizar dividir cada objeto por su norma (el RV); el artículo lo
#'   recomienda en general.
#' @param ejes ejes del compromiso que se conservan.
#' @return lista con todas las piezas del método.
#' @export
motor_statis_dual_canonico <- function(tablas, grupos, metrica = "media", normalizar = TRUE, ejes = 2) {
  K <- length(tablas)
  ocas <- names(tablas)
  if (K < 2) stop("Se necesitan al menos 2 ocasiones.", call. = FALSE)
  if (!metrica %in% METRICAS_DUAL_CANONICO) stop("Métrica no reconocida: usa «media» o «consenso».", call. = FALSE)
  vars <- colnames(tablas[[1]])
  for (k in seq_len(K)) {
    if (!identical(colnames(tablas[[k]]), vars)) {
      stop("El STATIS DUAL Canónico exige las mismas variables en todas las ocasiones; «", ocas[k], "» tiene otras.",
           call. = FALSE)
    }
  }
  J <- length(vars)
  if (J < 2) stop("Se necesitan al menos 2 variables.", call. = FALSE)
  niveles_grupo <- unique(as.character(grupos[[1]]))
  for (k in seq_len(K)) {
    g <- unique(as.character(grupos[[k]]))
    if (!setequal(g, niveles_grupo)) {
      stop("Los mismos grupos deben estar en todas las ocasiones. En «", ocas[k], "» ",
           if (length(setdiff(niveles_grupo, g))) paste0("faltan: ", paste(setdiff(niveles_grupo, g), collapse = ", "))
           else paste0("sobran: ", paste(setdiff(g, niveles_grupo), collapse = ", ")), ".", call. = FALSE)
    }
  }
  G <- length(niveles_grupo)
  if (G < 2) stop("Se necesitan al menos 2 grupos.", call. = FALSE)

  estudios <- lapply(seq_len(K), function(k) {
    X <- as.matrix(tablas[[k]])
    g <- factor(as.character(grupos[[k]]), levels = niveles_grupo)
    n <- nrow(X)
    if (n <= G) stop("En «", ocas[k], "» hay ", n, " individuos y ", G, " grupos: hace falta al menos un individuo más que grupos.", call. = FALSE)
    X <- sweep(X, 2, colMeans(X))
    tam <- as.numeric(table(g))
    medias <- rowsum(X, g)[niveles_grupo, , drop = FALSE] / tam
    S <- (crossprod(X) - crossprod(medias * sqrt(tam))) / (n - G)
    R <- crossprod(medias * sqrt(tam))                     # X̄ᵀ D X̄
    dimnames(S) <- dimnames(R) <- list(vars, vars)
    list(medias = medias, S = S, R = R, tam = tam, n = n)
  })
  tam <- estudios[[1]]$tam
  for (k in seq_len(K)) {
    if (!isTRUE(all.equal(estudios[[k]]$tam, tam))) {
      stop("Cada grupo debe tener el mismo número de individuos en todas las ocasiones (la métrica D es común). ",
           "En «", ocas[k], "» cambia.", call. = FALSE)
    }
  }
  D <- diag(tam, nrow = G)

  # Métrica de las filas M_f = S⁻¹ (sección 2.1)
  Sk <- lapply(estudios, `[[`, "S")
  beta <- rep(1 / K, K)
  SS <- NULL
  if (metrica == "consenso") {
    SS <- outer(seq_len(K), seq_len(K), Vectorize(function(i, j) sum(Sk[[i]] * Sk[[j]])))   # tr(S_i S_j)
    eS <- eigen(SS, symmetric = TRUE)
    p1 <- eS$vectors[, 1]; if (sum(p1) < 0) p1 <- -p1
    beta <- sum(sqrt(diag(SS))) / sqrt(eS$values[1]) * p1
    beta <- beta / sum(beta)        # suma 1: S sigue siendo una covarianza (solo cambia una constante)
    dimnames(SS) <- list(ocas, ocas)
  }
  S <- Reduce(`+`, Map(`*`, Sk, beta))
  S <- (S + t(S)) / 2
  vS <- eigen(S, symmetric = TRUE, only.values = TRUE)$values
  if (min(vS) <= max(vS) * 1e-12) {
    stop("La covarianza común dentro de los grupos no se puede invertir: hay variables redundantes ",
         "(una es combinación de otras) o constantes dentro de los grupos.", call. = FALSE)
  }
  Mf <- solve(S)
  Mh <- raiz_simetrica(S, -1 / 2)      # M_f^(1/2)
  Mhi <- raiz_simetrica(S, 1 / 2)      # M_f^(-1/2)
  dimnames(S) <- list(vars, vars)

  # 1. Interestructura: producto de Hilbert-Schmidt con las métricas M_f y D
  R <- lapply(estudios, `[[`, "R")
  hs <- function(a, b) sum(diag(Mf %*% a %*% Mf %*% b))
  SR <- outer(seq_len(K), seq_len(K), Vectorize(function(i, j) hs(R[[i]], R[[j]])))
  if (any(diag(SR) < 1e-14)) {
    stop("En alguna ocasión las medias de los grupos son todas iguales: no hay nada que discriminar.", call. = FALSE)
  }
  normas <- sqrt(diag(SR))
  RV <- SR / outer(normas, normas)
  dimnames(RV) <- dimnames(SR) <- list(ocas, ocas)
  fac <- if (normalizar) normas else rep(1, K)
  Rn <- Map(`/`, R, fac)
  SRn <- SR / outer(fac, fac)
  eR <- eigen(SRn, symmetric = TRUE)
  l1 <- eR$vectors[, 1]
  if (sum(l1) < 0) l1 <- -l1
  gamma <- pmax(eR$values, 0)
  coord_inter <- eR$vectors %*% diag(sqrt(gamma), nrow = K)

  # 2. Compromiso (ec. 2 a 6)
  alfa <- sum(sqrt(diag(SRn))) / sqrt(gamma[1]) * l1
  Rc <- Reduce(`+`, Map(`*`, Rn, alfa))
  Rc <- (Rc + t(Rc)) / 2
  dimnames(Rc) <- list(vars, vars)
  eC <- eigen(Mh %*% Rc %*% Mh, symmetric = TRUE)
  r <- sum(eC$values > max(eC$values) * 1e-10)
  if (r < 2) {
    stop("El compromiso tiene un solo eje: con 2 grupos que se separan igual en todas las ocasiones solo hay una dirección de discriminación. Usa al menos 3 grupos.", call. = FALSE)
  }
  Q <- eC$vectors[, seq_len(r), drop = FALSE]
  Lambda <- eC$values[seq_len(r)]
  ejes_n <- paste("Eje", seq_len(r))
  V <- Mhi %*% Q
  Bc <- Mhi %*% Q %*% diag(sqrt(Lambda), nrow = r)                       # ec. (6)
  coef <- Mh %*% Q                                                        # puntuaciones = X̄ M_f^(1/2) Q
  dimnames(Bc) <- dimnames(coef) <- list(vars, ejes_n)
  cos2 <- vapply(seq_len(K), function(k) hs(Rn[[k]], Rc)^2 / (hs(Rn[[k]], Rn[[k]]) * hs(Rc, Rc)), 0)

  # 3. Trayectorias clásicas de las variables (ec. 7), con B^c como baricentro
  Bk <- lapply(Rn, function(rk) {
    b <- sum(alfa) * rk %*% Mf %*% V %*% diag(1 / sqrt(Lambda), nrow = r)
    dimnames(b) <- list(vars, ejes_n)
    b
  })
  names(Bk) <- ocas
  baricentro <- max(abs(Reduce(`+`, Map(`*`, Bk, alfa / sum(alfa))) - Bc))

  # 4. Biplot: medias de los grupos en cada ocasión (ec. 10)
  Ak <- lapply(seq_len(K), function(k) {
    a <- (estudios[[k]]$medias / sqrt(fac[k])) %*% Mh %*% Q %*% diag(1 / sqrt(Lambda), nrow = r)
    dimnames(a) <- list(niveles_grupo, ejes_n)
    a
  })
  names(Ak) <- ocas
  reconstruccion <- max(vapply(seq_len(K), function(k) {
    max(abs(estudios[[k]]$medias / sqrt(fac[k]) - Ak[[k]] %*% t(Bc)))
  }, 0))
  Xt <- do.call(rbind, lapply(seq_len(K), function(k) sqrt(alfa[k]) * sqrt(tam) * estudios[[k]]$medias / sqrt(fac[k])))
  ec9 <- max(abs(crossprod(Xt) - Rc))

  list(estudios = estudios, niveles_tabla = ocas, niveles_grupo = niveles_grupo, variables = vars,
       tam = tam, metrica = metrica, beta = beta, SS = SS, S = S, normalizar = normalizar,
       RV = RV, SR = SR, gamma = gamma, coord_inter = coord_inter, l1 = l1, alfa = alfa, cos2 = cos2,
       Rc = Rc, Lambda = Lambda, Q = Q, V = V, Bc = Bc, coef = coef, Bk = Bk, Ak = Ak, r = r,
       nf = max(2L, min(as.integer(ejes), r)),
       control = c(reconstruccion = reconstruccion, baricentro = baricentro, ec9 = ec9))
}

# ------------------------------------------------------------ Calidades ----

# Calidades (%) con las métricas del método: la media g en la ocasión k aporta
# Λ_s a_kgs² al eje s (es su puntuación canónica al cuadrado).
calidades_dual_canonico <- function(m, ejes = 1:2) {
  pct_fila <- function(s) 100 * s / rowSums(s)
  # Tabla 3: variables compromiso (cos² de B^c, R_c = B^c B^cᵀ)
  variables <- pct_fila(m$Bc^2)
  # Tabla 4: cada media en cada ocasión
  ss <- lapply(m$Ak, function(a) sweep(a^2, 2, m$Lambda, "*"))
  medias <- do.call(rbind, lapply(seq_along(ss), function(k) {
    q <- pct_fila(ss[[k]])
    data.frame(Grupo = rownames(q), Ocasión = m$niveles_tabla[k],
               `Eje 1 (%)` = q[, 1], `Plano (%)` = rowSums(q[, ejes, drop = FALSE]),
               check.names = FALSE, row.names = NULL)
  }))
  # Tabla 5: trayectoria completa de cada grupo (pesos α de la ec. 9)
  tot <- Reduce(`+`, Map(`*`, ss, m$alfa))
  q <- pct_fila(tot)
  trayectorias <- data.frame(Grupo = rownames(q), `Eje 1 (%)` = q[, 1],
                             `Plano (%)` = rowSums(q[, ejes, drop = FALSE]),
                             check.names = FALSE, row.names = NULL)
  # Cada ocasión: suma de cuadrados de X̃_k M_f^(1/2) por eje
  por_ocasion <- t(vapply(seq_along(ss), function(k) m$alfa[k] * colSums(ss[[k]] * m$tam), numeric(m$r)))
  ocasiones <- data.frame(Ocasión = m$niveles_tabla,
                          `Plano, % de la ocasión` = 100 * rowSums(por_ocasion[, ejes, drop = FALSE]) / rowSums(por_ocasion),
                          `Plano, % del total` = 100 * rowSums(por_ocasion[, ejes, drop = FALSE]) / sum(por_ocasion),
                          check.names = FALSE, row.names = NULL)
  list(variables = variables, medias = medias, trayectorias = trayectorias, ocasiones = ocasiones,
       global = 100 * sum(m$Lambda[ejes]) / sum(m$Lambda))
}

# ---------------------------------------------------------- Resultado ----

resultado_statis_dual_canonico <- function(m, preparacion, llamada, resumen) {
  nf <- m$nf
  cal <- calidades_dual_canonico(m, 1:2)
  inter <- interestructura_pta(list(RV = m$RV, tabw = m$l1, cos2 = m$cos2,
                                    RV.coo = m$coord_inter[, 1:2, drop = FALSE], RV.eig = m$gamma),
                               m$niveles_tabla)
  K <- length(m$niveles_tabla)
  tray_grupos <- como_trayectorias(do.call(rbind, m$Ak)[, seq_len(nf), drop = FALSE],
                                   rep(m$niveles_grupo, K), rep(m$niveles_tabla, each = length(m$niveles_grupo)),
                                   nf, "Grupo")
  tray_var <- como_trayectorias(do.call(rbind, m$Bk)[, seq_len(nf), drop = FALSE],
                                rep(m$variables, K), rep(m$niveles_tabla, each = length(m$variables)),
                                nf, "Variable")
  media_grupos <- Reduce(`+`, Map(`*`, m$Ak, m$alfa / sum(m$alfa)))
  Bc <- como_coordenadas(m$Bc, nf)

  res <- nuevo_resultado(
    "statis_dual_canonico", "STATIS DUAL Canónico", nombres = c(X = "las ocasiones", Y = "las ocasiones"),
    preparacion = list(X = paste0(etiqueta_dual_canonico(preparacion), "; métrica: ",
                                  tolower(names(METRICAS_DUAL_CANONICO)[match(m$metrica, METRICAS_DUAL_CANONICO)]))),
    inercia = tabla_inercia(m$Lambda),
    interestructura = list(X = inter),
    filas = list(X = como_coordenadas(media_grupos, nf)),
    variables = list(X = Bc, Y = Bc[0, , drop = FALSE]),
    trayectorias = list(X = tray_grupos),
    trayectorias_variables = list(X = tray_var),
    motor = m, llamada = llamada)
  res$ktablas <- resumen
  res$compromiso <- m$Rc
  res$control <- m$control
  res$calidad <- cal
  variables <- data.frame(Variable = rownames(m$Bc), m$Bc[, seq_len(nf), drop = FALSE],
                          `Calidad eje 1 (%)` = cal$variables[, 1],
                          `Calidad plano 1-2 (%)` = rowSums(cal$variables[, 1:2, drop = FALSE]),
                          check.names = FALSE, row.names = NULL)
  metrica <- coordenadas_a_tabla(m$S, "Variable")
  res$tablas <- c(list(
    "Tablas" = resumen,
    "Interestructura (RV)" = tabla_rv(inter$RV),
    "Pesos y cos²" = inter$ocasiones,
    "Valores propios de la interestructura" = inter$inercia,
    "Valores propios del compromiso" = res$inercia,
    "Variables compromiso" = variables,
    "Coeficientes canónicos" = coordenadas_a_tabla(m$coef[, seq_len(nf), drop = FALSE], "Variable"),
    "Medias de los grupos en cada ocasión" = merge(tray_grupos, cal$medias, by = c("Grupo", "Ocasión"), sort = FALSE),
    "Calidad de las trayectorias de los grupos" = cal$trayectorias,
    "Calidad de cada ocasión en el plano" = cal$ocasiones,
    "Trayectorias: variables (clásicas)" = tray_var,
    "Métrica: covarianza dentro de los grupos" = metrica),
    if (!is.null(m$SS)) list("Pesos del consenso de la métrica" =
                               data.frame(Ocasión = m$niveles_tabla, Peso = m$beta, check.names = FALSE)),
    list("Compromiso R_c" = coordenadas_a_tabla(m$Rc, "Variable")))
  res
}

etiqueta_dual_canonico <- function(codigo) {
  names(PREPARACIONES_DUAL_CANONICO)[match(codigo, PREPARACIONES_DUAL_CANONICO)] %||% codigo
}

# ------------------------------------------------------------- Función ----

#' STATIS DUAL Canónico
#'
#' Individuos clasificados a priori en grupos y medidos con las mismas variables
#' en varias ocasiones (formato largo). Busca un sistema de referencia común
#' para el análisis canónico de todas las ocasiones y dibuja las trayectorias de
#' las medias de los grupos (Vallejo et al., 2008). Los individuos pueden cambiar
#' de una ocasión a otra, pero cada grupo debe tener el mismo tamaño en todas.
#' @param datos data.frame en formato largo (una fila por individuo y ocasión).
#' @param variables variables numéricas (las mismas en todas las ocasiones).
#' @param ocasion columna de la ocasión.
#' @param grupo columna de los grupos a priori.
#' @param preparacion `"global"` (estandarizar con la media y la desviación de
#'   todas las ocasiones juntas y luego centrar cada ocasión) o `"centrar"`
#'   (como el artículo). La parte canónica no depende de la escala: solo cambian
#'   las unidades de las variables compromiso.
#' @param metrica `"media"` o `"consenso"` (ver [motor_statis_dual_canonico()]).
#' @param normalizar dividir cada ocasión por su norma (RV).
#' @param ejes ejes del compromiso.
#' @return objeto `statislab`.
#' @examples
#' panel <- ejemplo_statis("cacao_panel")
#' res <- statis_dual_canonico(panel, c("ln_Superficie_cosechada", "ln_Produccion", "Rendimiento_t_ha"),
#'                             ocasion = "Anio", grupo = "Region")
#' res$tablas$`Variables compromiso`
#' @export
statis_dual_canonico <- function(datos, variables, ocasion, grupo, preparacion = "global",
                                 metrica = "media", normalizar = TRUE, ejes = 2) {
  datos <- as.data.frame(datos, check.names = FALSE)
  if (identical(ocasion, grupo)) stop("La ocasión y los grupos deben ser columnas distintas.", call. = FALSE)
  if (!preparacion %in% PREPARACIONES_DUAL_CANONICO) {
    stop("Preparación no reconocida: ", preparacion, ". Usa «global» o «centrar».", call. = FALSE)
  }
  g <- columna_grupo(datos, grupo)
  if (grupo %in% variables) stop("La columna de grupos no puede ser también una variable.", call. = FALSE)
  if (length(variables) < 2) stop("Elige al menos 2 variables.", call. = FALSE)
  kt <- ktabla_larga(cbind(datos, .fila = seq_len(nrow(datos))), variables, ocasion, ".fila")
  g <- g[as.integer(kt$individuo)]
  X <- kt$X
  if (preparacion == "global") {
    comprobar_no_constantes(X)
    X <- sweep(sweep(X, 2, colMeans(X)), 2, apply(X, 2, stats::sd), "/")
  }
  tablas <- lapply(stats::setNames(kt$niveles, kt$niveles), function(k) X[kt$ocasion == k, , drop = FALSE])
  grupos <- lapply(kt$niveles, function(k) g[kt$ocasion == k])
  m <- motor_statis_dual_canonico(tablas, grupos, metrica, normalizar, ejes)
  resumen <- data.frame(Ocasión = kt$niveles, Individuos = as.integer(kt$n), Grupos = length(m$niveles_grupo),
                        Variables = length(variables), check.names = FALSE, row.names = NULL)
  resultado_statis_dual_canonico(m, preparacion,
                                 list(variables = variables, ocasion = ocasion, grupo = grupo,
                                      preparacion_x = preparacion, metrica = metrica,
                                      normalizar = normalizar, ejes = ejes), resumen)
}

# ----------------------------------------------------------------- Lectura ----

#' Lectura guiada del STATIS DUAL Canónico
#' @param res resultado de [statis_dual_canonico()].
#' @param ejes plano que se interpreta.
#' @export
lectura_statis_dual_canonico <- function(res, ejes = c(1, 2)) {
  m <- res$motor
  cal <- calidades_dual_canonico(m, ejes)
  cv <- rowSums(cal$variables[, ejes, drop = FALSE])
  tr <- cal$trayectorias
  bien_t <- tr$Grupo[tr$`Plano (%)` >= 50]; mal_t <- tr$Grupo[tr$`Plano (%)` < 50]
  c(
    lectura_interestructura(res$interestructura$X, "las ocasiones"),
    sprintf("El plano %d-%d del compromiso recoge el %s de la covariación entre grupos común a las ocasiones (medida con la covarianza dentro de los grupos).",
            ejes[1], ejes[2], pct(cal$global)),
    if (any(cv >= 50)) sprintf("Variables compromiso bien representadas (calidad ≥ 50 %%): %s.", paste(names(cv)[cv >= 50], collapse = ", ")),
    if (any(cv < 50)) sprintf("Variables compromiso con calidad menor que 50 %% (no interpretar su dirección): %s.", paste(names(cv)[cv < 50], collapse = ", ")),
    sprintf("Eje %d: las variables que más pesan son %s.", ejes[1], destacadas(m$Bc, ejes[1])),
    if (length(bien_t)) sprintf("Trayectorias de grupos bien representadas (calidad ≥ 50 %%): %s.", paste(bien_t, collapse = ", ")),
    if (length(mal_t)) sprintf("Trayectorias de grupos con calidad menor que 50 %%: %s.", paste(mal_t, collapse = ", ")),
    "En el biplot, la proyección de la media de un grupo en una ocasión sobre la flecha de una variable aproxima el valor de esa variable en ese grupo y esa ocasión: lejos del origen y en la dirección de la flecha, valor alto; hacia el lado opuesto, bajo.",
    "Si la trayectoria de un grupo se desplaza en la dirección de una variable, esa variable explica su cambio entre ocasiones; una trayectoria corta indica que el grupo apenas cambió.",
    "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión.")
}

# ----------------------------------------------------------------- Gráfico ----

#' Biplot del STATIS DUAL Canónico
#'
#' Variables compromiso como flechas y la trayectoria de las medias de cada
#' grupo a lo largo de las ocasiones, como la figura 3 de Vallejo et al. (2008).
#' Las medias se multiplican por una constante para verlas a la escala de las
#' variables: el biplot es el mismo, porque todos los productos escalares
#' cambian en la misma proporción.
#' @param res resultado de [statis_dual_canonico()].
#' @param ejes plano.
#' @param etiquetas,tam_texto etiquetas y su tamaño.
#' @param conectar unir las posiciones de cada grupo.
#' @param ocasiones ocasiones que se muestran (`NULL` = todas).
#' @param destacados,resto grupos que se pintan y qué hacer con los demás.
#' @param mostrar `"biplot"` o solo las `"variables"` compromiso (figura 2).
#' @export
grafico_biplot_dual_canonico <- function(res, ejes = c(1, 2), etiquetas = TRUE, tam_texto = 3.2, conectar = TRUE,
                                         ocasiones = NULL, destacados = NULL, resto = c("atenuar", "ocultar"),
                                         mostrar = c("biplot", "variables")) {
  resto <- match.arg(resto); mostrar <- match.arg(mostrar)
  B <- res$variables$X
  comprobar_ejes(B, ejes)
  cols <- paste("Eje", ejes)
  v <- data.frame(x = B[, ejes[1]], y = B[, ejes[2]], etiqueta = rownames(B))
  p <- base_plano() +
    ggplot2::geom_segment(data = v, ggplot2::aes(x = 0, y = 0, xend = .data$x, yend = .data$y),
                          colour = COLOR_VECTOR, linewidth = 0.6, arrow = flecha_sello())
  if (etiquetas) p <- p + etiqueta_vector(v, ggplot2::aes(.data$x, .data$y, label = .data$etiqueta), size = tam_texto,
                                          fontface = "bold", colour = COLOR_VECTOR)
  if (mostrar == "variables") {
    return(plano(p, v$x, v$y, etiqueta_eje(res, ejes[1]), etiqueta_eje(res, ejes[2]),
                 titulo = "Variables compromiso",
                 subtitulo = "Sistema de referencia común a todas las ocasiones (métrica de la covarianza dentro de los grupos)"))
  }
  tr <- res$trayectorias$X
  niveles <- levels(tr$Ocasión)
  escala <- sqrt(sum(B[, ejes]^2) / nrow(B) / max(sum(as.matrix(tr[cols])^2) / nrow(tr), 1e-12))
  df <- data.frame(elemento = tr$Grupo, Ocasión = factor(tr$Ocasión, levels = niveles),
                   x = tr[[cols[1]]] * escala, y = tr[[cols[2]]] * escala)
  if (length(ocasiones)) df <- df[df$Ocasión %in% ocasiones, , drop = FALSE]
  df <- df[order(df$elemento, as.integer(df$Ocasión)), ]
  encuadre <- rbind(df[c("x", "y")], v[c("x", "y")])
  if (length(destacados)) {
    otros <- df[!as.character(df$elemento) %in% destacados, , drop = FALSE]
    if (resto == "atenuar" && nrow(otros)) {
      p <- p + ggplot2::geom_point(data = otros, ggplot2::aes(.data$x, .data$y), colour = COLOR_ATENUADO, size = 1.8)
    }
    df <- df[as.character(df$elemento) %in% destacados, , drop = FALSE]
  }
  if (conectar && any(duplicated(df$elemento))) {
    p <- p + ggplot2::geom_path(data = df, ggplot2::aes(.data$x, .data$y, group = .data$elemento),
                                colour = COLOR_FILAS, linewidth = 0.55,
                                arrow = grid::arrow(length = grid::unit(0.14, "cm"), type = "closed"))
  }
  p <- p + ggplot2::geom_point(data = df, ggplot2::aes(.data$x, .data$y, colour = .data$Ocasión), size = 2.4) +
    ggplot2::scale_colour_manual(values = colores_ocasiones(niveles), name = NULL, drop = TRUE)
  if (etiquetas) {
    # Como en el artículo: el nombre del grupo va al inicio de su trayectoria
    inicio <- df[!duplicated(df$elemento), , drop = FALSE]
    p <- p + etiqueta_punto(inicio, ggplot2::aes(.data$x, .data$y, label = .data$elemento), size = tam_texto * 0.9,
                            colour = COLOR_FILAS, fontface = "bold")
  }
  plano(p, encuadre$x, encuadre$y, etiqueta_eje(res, ejes[1]), etiqueta_eje(res, ejes[2]),
        titulo = "Biplot del STATIS DUAL Canónico",
        subtitulo = sprintf("Flechas: variables. Puntos unidos: medias de los grupos por ocasión (×%s); el nombre marca el inicio.",
                            num(escala, 3)))
}
