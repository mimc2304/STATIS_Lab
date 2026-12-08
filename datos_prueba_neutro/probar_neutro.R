# =============================================================================
# Prueba completa de STATIS Neutrosófico y DUAL Neutrosófico con las bases de
# datos_prueba_neutro/. Corre cada método con los parámetros recomendados,
# compara contra el método clásico y construye todos los gráficos y tablas.
#
# Uso (desde la raíz del repo):  Rscript datos_prueba_neutro/probar_neutro.R
# =============================================================================

pkgload::load_all("biplotlab", quiet = TRUE)
carpeta <- "datos_prueba_neutro"
leer <- function(f) utils::read.csv(file.path(carpeta, f), check.names = FALSE, fileEncoding = "UTF-8",
                                    stringsAsFactors = FALSE)
base_ternas <- function(d) sub("_T$", "", grep("_T$", names(d), value = TRUE))
ok <- function(msg, cond) { cat(sprintf("  [%s] %s\n", if (isTRUE(cond)) "OK" else "FALLA", msg)); if (!isTRUE(cond)) fallas <<- fallas + 1 }
fallas <- 0
pesos_articulo <- c(T = 0.50, I = 0.30, F = 0.20)       # S = 0,50 T + 0,30 (1-I) + 0,20 (1-F)

# Construye todos los gráficos de un resultado; devuelve cuántos salieron como ggplot
graficos_ok <- function(res, tipo_tray) {
  b <- BGL_Create(res)
  g <- vapply(b$Graphics$disponibles, function(n) inherits(BGL_Plot(b, n), "ggplot"), logical(1))
  g <- c(g, tray = inherits(grafico_trayectorias(res, tipo = tipo_tray), "ggplot"))
  all(g)
}

# ------------------------------------------------ 1. STATIS Neutrosófico ----
cat("\n== STATIS NEUTROSÓFICO: ternas_meau_statis_neutro.csv ==\n")
d <- leer("ternas_meau_statis_neutro.csv"); v <- base_ternas(d)
# Preparación "total": con "parcial" falla porque Oxyg es constante en una estación (esperado)
rn <- statis_neutro(d, v, ocasion = "Estacion", individuo = "Sitio", formato = "ternas",
                    pesos = pesos_articulo, preparacion = "total", ejes = 3)
print(rn$inercia[1:3, ])
print(rn$interestructura$X$ocasiones)
ok("el baricentro de las trayectorias coincide con el compromiso", rn$control[["baricentro"]] < 1e-10)
ok("la puntuación con I y F propios cambia el resultado frente a T sola (Procrustes < 1)", rn$comparacion$procrustes < 1)
ok("existe la tabla 'Comparación con T solo'", "Comparación con T solo" %in% names(rn$tablas))
ok("matriz de indeterminación 4 ocasiones x variables", all(dim(rn$indeterminacion) == c(4, length(v))))
ok("todos los gráficos se construyen", graficos_ok(rn, "individuos"))
ok("la sintaxis R se genera", grepl("statis_neutro\\(", sintaxis_statis(rn, list(tipo = "archivo", nombre = "x.csv"))))

cat("\n-- Control: I = 0 y F = 1 - T debe dar el STATIS clásico --\n")
dc <- leer("ternas_meau_control_clasico.csv")
rc <- statis_neutro(dc, v, "Estacion", "Sitio", formato = "ternas", preparacion = "total", ejes = 3)
M <- dc[paste0(v, "_T")]; names(M) <- v
rcl <- statis_directo(cbind(M, dc[c("Estacion", "Sitio")]), v, "Estacion", "Sitio", preparacion = "total", ejes = 3)
ok("valores propios iguales al STATIS clásico", isTRUE(all.equal(rc$inercia$`Valor propio`, rcl$inercia$`Valor propio`, tolerance = 1e-10)))
ok("matriz RV igual al STATIS clásico", isTRUE(all.equal(rc$interestructura$X$RV, rcl$interestructura$X$RV, tolerance = 1e-12)))
ok("la app avisa F = 1 - T e I = 0 (2 avisos)", length(rc$avisos) == 2)

# ------------------------------------------------ 2. DUAL Neutrosófico ------
cat("\n== DUAL NEUTROSÓFICO: ternas_jv73_dual_neutro.csv ==\n")
d <- leer("ternas_jv73_dual_neutro.csv"); v <- base_ternas(d)
rd <- statis_dual_neutro(d, v, ocasion = "Rio", individuo = NULL, formato = "ternas",
                         pesos = pesos_articulo, preparacion = "total", ejes = 3)
print(rd$inercia[1:3, ])
print(rd$interestructura$X$ocasiones)
ok("el baricentro de las trayectorias coincide con el compromiso", rd$control[["baricentro"]] < 1e-10)
ok("círculo: cada variable tiene longitud 1 con todos los ejes",
   { rd6 <- statis_dual_neutro(d, v, "Rio", pesos = pesos_articulo, preparacion = "total", ejes = length(v))
     isTRUE(all.equal(unname(rowSums(rd6$variables$X^2)), rep(1, length(v)), tolerance = 1e-8)) })
ok("sin avisos de F = 1 - T ni I = 0 (F es independiente de T)", !any(grepl("F = 1 - T|I = 0", rd$avisos)))
ok("todos los gráficos se construyen", graficos_ok(rd, "variables"))
ok("la sintaxis R se genera", grepl("statis_dual_neutro\\(", sintaxis_statis_dual_neutro(rd, list(tipo = "archivo", nombre = "x.csv"))))
ok("la preparación 'parcial' también corre", !inherits(try(statis_dual_neutro(d, v, "Rio", pesos = pesos_articulo, preparacion = "parcial"), silent = TRUE), "try-error"))

cat("\n-- Control: I = 0 y F = 1 - T debe dar el STATIS DUAL clásico --\n")
dc <- leer("ternas_jv73_control_clasico.csv")
rc <- statis_dual_neutro(dc, v, "Rio", formato = "ternas", preparacion = "total", ejes = 3)
M <- dc[paste0(v, "_T")]; names(M) <- v
rcl <- statis_dual(cbind(M, Rio = dc$Rio), v, "Rio", preparacion = "total", ejes = 3)
ok("valores propios iguales al STATIS DUAL clásico", isTRUE(all.equal(rc$inercia$`Valor propio`, rcl$inercia$`Valor propio`, tolerance = 1e-10)))
ok("matriz RV igual al STATIS DUAL clásico", isTRUE(all.equal(rc$interestructura$X$RV, rcl$interestructura$X$RV, tolerance = 1e-12)))
ok("la app avisa F = 1 - T e I = 0 (2 avisos)", length(rc$avisos) == 2)

cat("\n-- Validación contra ade4 del DUAL clásico (jv73) --\n")
e <- new.env(); utils::data("jv73", package = "ade4", envir = e)
st <- ade4::statis(ade4::ktab.within(ade4::withinpca(e$jv73$morpho, e$jv73$fac.riv, scaling = "total", scannf = FALSE)),
                   scannf = FALSE, nf = 3)
ok("valores propios del compromiso = ade4::statis()$C.eig", isTRUE(all.equal(rcl$inercia$`Valor propio`[1:3], st$C.eig[1:3], tolerance = 1e-10)))

# ------------------------------------------------ 3. Respuestas categóricas --
cat("\n== AMBOS: encuesta_respuestas_categoricas.csv (formato = 'respuestas') ==\n")
d <- leer("encuesta_respuestas_categoricas.csv")
regla <- c("De acuerdo" = "T", "No sabe" = "I", "En desacuerdo" = "F", "Ni de acuerdo ni en desacuerdo" = "N")
r1 <- statis_neutro(d, c("P1", "P2", "P3"), "Ronda", "Persona", formato = "respuestas", regla = regla, preparacion = "total")
r2 <- statis_dual_neutro(d, c("P1", "P2", "P3"), "Ronda", "Persona", formato = "respuestas", regla = regla, preparacion = "total")
ok("STATIS neutrosófico: 3 ocasiones de 20 personas", all(r1$ktablas$Individuos == 20L))
ok("DUAL neutrosófico: 3 ocasiones de 20 personas", all(r2$ktablas$Individuos == 20L))
ok("indeterminación = proporción de 'No sabe' en la ronda R1 / P1",
   isTRUE(all.equal(unname(r2$indeterminacion[1, "P1"]), mean(d$P1[d$Ronda == "R1"] == "No sabe"))))
ok("sin regla de recodificación da error", inherits(try(statis_dual_neutro(d, c("P1", "P2", "P3"), "Ronda", formato = "respuestas"), silent = TRUE), "try-error"))

cat(sprintf("\nResultado: %s\n", if (fallas == 0) "TODO OK" else paste(fallas, "comprobaciones fallaron")))
quit(status = if (fallas == 0) 0 else 1)
