# ================================================================
# PRODUCCION DE CACAO EN ECUADOR
# STATIS CANONICO (VERSION ORIGINAL DEL REPOSITORIO)
# STATIS DUAL CANONICO (2023-2024)
# ================================================================

# LIBRERIAS 
library(statisR)
library(ggplot2)

# STATIS CANONICO - CACAO ECUADOR 2023

# 2. Base de datos 

datos <- read.csv(file.choose(), stringsAsFactors = FALSE,
                  check.names = FALSE, fileEncoding = "UTF-8")
head(datos)
str(datos)
table(datos$Region)

# 3. Crear y transformación de variables 
datos$Fraccion_cosechada <- datos$Superficie_cosechada_ha /
                            datos$Superficie_plantada_ha

variables <- c("UPA", "Superficie_plantada_ha", "Superficie_cosechada_ha",
               "Fraccion_cosechada", "Produccion_t", "Rendimiento_t_ha")
X <- datos[, variables]

# Logaritmo a las cantidades de superficie, produccion y UPA.
con_log <- c("UPA", "Superficie_plantada_ha",
             "Superficie_cosechada_ha", "Produccion_t")
X[con_log] <- lapply(X[con_log], log1p)

# Variables en escala comparable.
Z <- scale(X)
rownames(Z) <- datos$Provincia

# 4. Organización de tablas
# CANONICO: provincias
tablas_can <- list(
  Tamano = Z[, c("UPA", "Superficie_plantada_ha"), drop = FALSE],
  Aprovechamiento = Z[, c("Superficie_cosechada_ha", "Fraccion_cosechada"), drop = FALSE],
  Resultados = Z[, c("Produccion_t", "Rendimiento_t_ha"), drop = FALSE]
)


# 5. ANALISIS STATIS CANONICO 
# 5. Calculo el STATIS canonico 
can <- statisR::statis(tablas_can, table.labels = names(tablas_can))

# Calculo la similitud RV entre los bloques.
W <- can$W
S_can <- matrix(0, length(W), length(W))
for (i in seq_along(W)) {
  for (j in seq_along(W)) {
    S_can[i, j] <- sum(as.matrix(W[[i]]) * as.matrix(W[[j]]))
  }
}
RV_can <- S_can / sqrt(outer(diag(S_can), diag(S_can)))
dimnames(RV_can) <- list(names(tablas_can), names(tablas_can))

# Calculo los autovalores, los pesos y la inercia de la interestructura.
aut_can <- eigen(RV_can, symmetric = TRUE)
auto_can <- pmax(aut_can$values, 0)
inercia_can <- 100 * auto_can / sum(auto_can)
pesos_can <- abs(aut_can$vectors[, 1])
pesos_can <- pesos_can / sum(pesos_can)
resumen_can <- data.frame(Eje = seq_along(auto_can),
                          Autovalor = auto_can,
                          Inercia_pct = inercia_can,
                          Acumulada_pct = cumsum(inercia_can))

# Cálculo de autovalores de la matriz de compromiso.
matriz_comp_can <- as.matrix(can$XT)
if (nrow(matriz_comp_can) == ncol(matriz_comp_can)) {
  matriz_comp_can <- (matriz_comp_can + t(matriz_comp_can)) / 2
  auto_comp_can <- pmax(eigen(matriz_comp_can, symmetric = TRUE,
                             only.values = TRUE)$values, 0)
} else {
  auto_comp_can <- svd(matriz_comp_can, nu = 0, nv = 0)$d^2
}
resumen_comp_can <- data.frame(
  Eje = seq_along(auto_comp_can), Autovalor = auto_comp_can,
  Inercia_pct = 100 * auto_comp_can / sum(auto_comp_can)
)

cat("\n=== STATIS CANONICO ===\n")
cat("Similitud RV entre bloques:\n"); print(round(RV_can, 3))
cat("Pesos relativos del primer autovector RV:\n")
print(round(setNames(pesos_can, names(tablas_can)), 3))
cat("Autovalores e inercia de la interestructura:\n"); print(round(resumen_can, 2))
cat("Inercia del circulo de bloques (%):\n"); print(can$circle.inter$inertia)
cat("Autovalores de la matriz de compromiso:\n"); print(round(resumen_comp_can, 2))
cat("Inercia del plano de provincias (%):\n"); print(can$plane.individuals$inertia)
cat("Coordenadas de las provincias:\n"); print(can$plane.individuals$points)

# Comparación de las variables originales con los ejes del compromiso.
coord_can <- as.data.frame(can$plane.individuals$points)
coord_can$Provincia <- as.character(can$plane.individuals$labels)
cor_can <- cor(Z[coord_can$Provincia, , drop = FALSE],
               coord_can[, 1:2, drop = FALSE])
cat("Correlaciones de variables y ejes:\n"); print(round(cor_can, 3))


# 6. DISENO DE GRAFICOS CANONICOS 
colores <- c("Tamano" = "#176B55", "Aprovechamiento" = "#C69C49",
             "Resultados" = "#275D83")
colores_reg <- c("Costa" = "#176B55", "Sierra" = "#C69C49",
                 "Amazonia" = "#275D83")

tema <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", color = "#183C34"),
        panel.grid.minor = element_blank(),
        legend.position = "bottom")

# Circulos con etiquetas separadas.
circulo <- function(puntos, etiquetas, titulo, sub = "") {
  d <- data.frame(Dim1 = puntos[, 1], Dim2 = puntos[, 2],
                  Etiqueta = as.character(etiquetas))
  d$Lado <- ifelse(d$Dim1 < 0, -1, 1)
  d$TextoX <- 1.15 * d$Lado
  d$TextoY <- numeric(nrow(d))
  for (lado in c(-1, 1)) {
    idx <- which(d$Lado == lado)
    if (length(idx) == 1) {
      d$TextoY[idx] <- max(-0.80, min(0.80, d$Dim2[idx]))
    } else if (length(idx) > 1) {
      idx <- idx[order(d$Dim2[idx])]
      d$TextoY[idx] <- seq(-0.80, 0.80, length.out = length(idx))
    }
  }
  circ <- data.frame(x = cos(seq(0, 2*pi, length.out = 250)),
                     y = sin(seq(0, 2*pi, length.out = 250)))
  ggplot(d, aes(Dim1, Dim2)) +
    geom_path(data = circ, aes(x, y), inherit.aes = FALSE,
              color = "grey65", linewidth = 0.4) +
    geom_hline(yintercept = 0, color = "grey80") +
    geom_vline(xintercept = 0, color = "grey80") +
    geom_segment(aes(x = 0, y = 0, xend = Dim1, yend = Dim2),
                 color = "#176B55", linewidth = 0.6) +
    geom_point(color = "#176B55", size = 2.6) +
    geom_segment(aes(xend = TextoX, yend = TextoY),
                 color = "grey70", linewidth = 0.3) +
    geom_text(aes(x = TextoX, y = TextoY, label = Etiqueta,
                  hjust = ifelse(Lado == -1, 1, 0)), size = 3.0) +
    coord_equal(xlim = c(-2, 2), ylim = c(-1.25, 1.25), clip = "off") +
    labs(title = titulo, subtitle = sub, x = "Dimension 1", y = "Dimension 2") +
    tema + theme(legend.position = "none")
}

# 8. Graficos del STATIS canonico 

# Grafico 1: comparación de los tres bloques.
g_can1 <- circulo(as.matrix(can$circle.inter$points),
                  c("Tamano", "Aprovechamiento", "Resultados"),
                  "1. Comparacion de bloques",
                  paste0("STATIS canonico | Inercia: ",
                         round(as.numeric(can$circle.inter$inertia)[1], 1), "%"))

# Grafico 2: ubicación de las provincias en el compromiso.
d_can <- data.frame(Dim1 = can$plane.individuals$points[, 1],
                    Dim2 = can$plane.individuals$points[, 2],
                    Provincia = can$plane.individuals$labels)
d_can$Etiqueta <- ifelse(d_can$Provincia %in%
                         c("Santa Elena", "Morona Santiago"), d_can$Provincia, "")
g_can2 <- ggplot(d_can, aes(Dim1, Dim2)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey75") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey75") +
  geom_point(color = "#176B55", size = 2.8) +
  geom_text(aes(label = Etiqueta), nudge_y = 0.22, size = 3.1,
            check_overlap = TRUE) +
  labs(title = "2. Comparacion de provincias",
       subtitle = paste0("STATIS canonico | Inercia: ",
                         round(as.numeric(can$plane.individuals$inertia)[1], 1), "%"),
       x = "Dimension 1", y = "Dimension 2") + tema

# Grafico 3: observación de las relaciones entre variables.
nombres_cortos <- c("UPA", "Sup. plantada", "Sup. cosechada",
                   "Fraccion cosechada", "Produccion", "Rendimiento")
rotulos_can <- as.character(can$circle.intra$labels)
rotulos_can <- sub("^[^:]+:", "", rotulos_can)
rotulos_can <- gsub("Superficie_plantada_ha", "Sup. plantada", rotulos_can)
rotulos_can <- gsub("Superficie_cosechada_ha", "Sup. cosechada", rotulos_can)
rotulos_can <- gsub("Fraccion_cosechada", "Fraccion cosechada", rotulos_can)
rotulos_can <- gsub("Produccion_t", "Produccion", rotulos_can)
rotulos_can <- gsub("Rendimiento_t_ha", "Rendimiento", rotulos_can)
g_can3 <- circulo(as.matrix(can$circle.intra$points), rotulos_can,
                  "3. Relaciones entre variables",
                  paste0("STATIS canonico | Inercia: ",
                         round(as.numeric(can$circle.intra$inertia)[1], 1), "%"))

# Grafico 4: observación de cada provincia en los tres bloques.
d_evol <- data.frame(Dim1 = can$plane.evolution$points[, 1],
                     Dim2 = can$plane.evolution$points[, 2],
                     Etiqueta = as.character(can$plane.evolution$labels))
d_evol$Bloque <- ifelse(grepl("Tamano|Tamaño", d_evol$Etiqueta), "Tamano",
                       ifelse(grepl("Aprovechamiento", d_evol$Etiqueta),
                              "Aprovechamiento", "Resultados"))
d_evol$Provincia <- sub(":.*$", "", d_evol$Etiqueta)
d_evol$Resaltar <- ifelse(d_evol$Provincia %in%
                          c("Santa Elena", "Morona Santiago") &
                          d_evol$Bloque == "Resultados", d_evol$Provincia, "")
g_can4 <- ggplot(d_evol, aes(Dim1, Dim2, color = Bloque)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey80") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey80") +
  geom_point(size = 2.7, alpha = 0.85) +
  geom_text(aes(label = Resaltar), nudge_y = 3, size = 3.0,
            check_overlap = TRUE, show.legend = FALSE) +
  scale_color_manual(values = colores) +
  labs(title = "4. Provincias por grupo de indicadores",
       subtitle = paste0("STATIS canonico | Inercia: ",
                         round(as.numeric(can$plane.evolution$inertia)[1], 1), "%"),
       x = "Dimension 1", y = "Dimension 2", color = "Bloque") + tema


# 8. EXPORTAR LOS RESULTADOS Y GRAFICOS CANONICOS
dir.create("resultados", showWarnings = FALSE)
write.csv(RV_can, "resultados/canonico_similitud_RV.csv")
write.csv(resumen_can, "resultados/canonico_autovalores_inercia_RV.csv", row.names = FALSE)
write.csv(resumen_comp_can, "resultados/canonico_autovalores_compromiso.csv", row.names = FALSE)
write.csv(data.frame(Bloque = names(tablas_can), Peso = pesos_can),
          "resultados/canonico_pesos_RV.csv", row.names = FALSE)
write.csv(cor_can, "resultados/canonico_correlaciones_ejes.csv")
write.csv(coord_can, "resultados/canonico_coordenadas_provincias.csv", row.names = FALSE)
mis_graficos_can <- list(
  "01_canonico_bloques" = g_can1,
  "02_canonico_provincias" = g_can2,
  "03_canonico_variables" = g_can3,
  "04_canonico_provincias_por_bloque" = g_can4
)
for (nombre in names(mis_graficos_can)) {
  ggsave(file.path("resultados", paste0(nombre, ".png")),
         plot = mis_graficos_can[[nombre]], width = 11, height = 7,
         dpi = 300, bg = "white")
}

# 9. VISUALIZACIÓN DE GRAFICOS
# Grafico 1. Comparacion de bloques
print(g_can1)

# Grafico 2. Comparacion de provincias
print(g_can2)

# Grafico 3. Relacion entre variables
print(g_can3)

# Grafico 4. Provincias por bloque
print(g_can4)



cat("\nEJERCICIO 1 COMPLETADO: cuatro graficos canonicos en resultados/.\n")

# EJERCICIO 2. STATIS DUAL CANONICO - CACAO ECUADOR 2023-2024

# 1. BASE DE DATOS 
archivo <- file.path('datos', 'cacao_panel_2023_2024.csv')
if (!file.exists(archivo)) {
  message('Seleccione la base integrada cacao_panel_2023_2024.csv')
  archivo <- file.choose()
}

datos <- read.csv(archivo, check.names = FALSE, fileEncoding = 'UTF-8')
variables <- c('Superficie_cosechada_ha', 'Produccion_t', 'Rendimiento_t_ha')
stopifnot(all(c('Provincia','Region','Anio',variables) %in% names(datos)))
if (anyNA(datos[, c('Provincia','Region','Anio',variables)])) stop('Existen NA en variables esenciales')
if (anyDuplicated(datos[,c('Anio','Provincia')])) stop('Hay provincias repetidas dentro del mismo anio')
if (any(!is.finite(as.matrix(datos[,variables])))) stop('Hay valores no finitos')
if (any(as.matrix(datos[,variables]) < 0)) stop('Hay valores negativos')
anios <- sort(unique(datos$Anio)); regiones <- c('Costa','Sierra','Amazonia')
if (length(anios)<2L) stop('El metodo multitabla exige dos o mas ocasiones reales')
if (!setequal(unique(datos$Region),regiones)) stop('Las regiones no coinciden con Costa, Sierra y Amazonia')
prov <- sort(unique(datos$Provincia)); n <- length(prov)
for (a in anios) {
 dd <- datos[datos$Anio==a,]; if (!setequal(dd$Provincia,prov)) stop('Provincias distintas entre ocasiones')
 dd <- dd[match(prov,dd$Provincia),]
 if (!all(dd$Region==datos$Region[match(dd$Provincia, datos$Provincia)])) stop('Region inconsistente')
 if (any(table(factor(dd$Region,levels=regiones))<2)) stop('Se requieren al menos 2 provincias por grupo y anio')
}
cat('\nDATOS:',length(anios),'anios;',n,'provincias;',length(regiones),'grupos\n')
print(with(datos,table(Anio,Region)))

cat('\nPASO 2. Preparacion y estandarizacion de las variables\n')
# Variables comparables en ambos anios: superficie cosechada, produccion, rendimiento.
# Transformar cantidades sesgadas y conservar rendimiento en su escala.
# Estandarizacion GLOBAL

X0 <- datos[,variables]
X0$Superficie_cosechada_ha <- log1p(X0$Superficie_cosechada_ha)
X0$Produccion_t <- log1p(X0$Produccion_t)
mu <- colMeans(X0); desv <- apply(X0,2,sd)
if (any(desv<1e-12)) stop('Hay variables constantes')
Z <- sweep(sweep(as.matrix(X0),2,mu,'-'),2,desv,'/')
colnames(Z) <- c('log Superficie cosechada','log Produccion','Rendimiento')

cat('\nPASO 3. Tablas por anio y grupos regionales internos\n')

# Matriz Y: columnas de indicadoras de grupos; centrar cada tabla por anio.
K <- length(anios); G <- length(regiones); p <- ncol(Z)
X <- vector('list', K); Xbar <- vector('list',K); Win <- vector('list',K)
R <- vector('list',K); names(X) <- names(Xbar) <- names(Win) <- names(R) <- as.character(anios)
Dd <- NULL
for (k in seq_along(anios)) {
 dd <- datos[datos$Anio==anios[k],]
 ord <- match(prov,dd$Provincia); dd <- dd[ord,]
 xx <- Z[which(datos$Anio==anios[k])[ord],,drop=FALSE]
 
 # Centrar por anio; la geometria grupal se calcula respecto de la media anual.
 xx <- sweep(xx,2,colMeans(xx),'-')
 gr <- factor(dd$Region,levels=regiones)
 ng <- as.numeric(table(gr)); if(is.null(Dd)) Dd <- diag(ng)
 if (!identical(as.numeric(diag(Dd)),ng)) stop('Tamano grupal variable: revisar D por anio')
 medios <- t(vapply(regiones,function(g) colMeans(xx[gr==g,,drop=FALSE]),numeric(p)))
 dimnames(medios) <- list(regiones,colnames(xx))
 
 # Covarianza dentro de grupos; matriz de medias agrupadas para cada anio.
 w <- matrix(0,p,p,dimnames=list(colnames(xx),colnames(xx)))
 for (g in regiones) {
   tmp <- xx[gr==g,,drop=FALSE]
   cent <- sweep(tmp,2,colMeans(tmp),'-')
   w <- w + crossprod(cent)
 }
 w <- w/(n-G)
 X[[k]] <- xx; Xbar[[k]] <- medios; Win[[k]] <- w
 R[[k]] <- t(medios)%*%Dd%*%medios  # variabilidad entre grupos
}

cat('\nPASO 4. Matrices intragrupos y metrica canonica\n')

# Metrica canonica: inversa de la covarianza DENTRO de grupos (comun).
W <- Reduce('+',Win)/K
W <- (W+t(W))/2
valW <- eigen(W,symmetric=TRUE)$values
if (min(valW)<=1e-10) stop('Covarianza intragrupos singular. Reduzca variables redundantes; no se puede invertir W sin regularizacion.')
if (max(valW)/min(valW)>1e8) warning('W mal condicionada: interpretar ejes con precaucion')
eiW <- eigen(W,symmetric=TRUE)
Wmhalf <- eiW$vectors %*% diag(1/sqrt(eiW$values),p) %*% t(eiW$vectors)
Whalf <- eiW$vectors %*% diag(sqrt(eiW$values),p) %*% t(eiW$vectors)
M <- solve(W) # metrica de variables: inversa de covarianza dentro

cat('\nPASO 5. Interestructura canonica, RV y pesos\n')

# Interestructura canonica: objetos entre-grupos con la metrica M.
# Normas con producto escalar tr(M R_i M R_j).
S <- matrix(0,K,K,dimnames=list(as.character(anios),as.character(anios)))
for (i in seq_len(K)) for(j in seq_len(K)) S[i,j] <- sum(diag(M%*%R[[i]]%*%M%*%R[[j]]))
if (any(diag(S)<=0)) stop('Sin separacion de grupos en una ocasion')
RV <- S/sqrt(outer(diag(S),diag(S))); diag(RV) <- 1

# Peso de compromiso no negativo del primer autovector de la RV.
E <- eigen((RV+t(RV))/2,symmetric=TRUE)
vec <- E$vectors[,1]; if (sum(vec)<0) vec <- -vec
if(any(vec<0)) stop('Pesos RV negativos: revise las tablas')
beta <- vec/sum(vec)
normR <- lapply(seq_len(K),function(k) R[[k]]/sqrt(S[k,k]))
Rc <- Reduce('+',Map(function(r,b) r*b,normR,as.list(beta)))
Rc <- (Rc+t(Rc))/2

cat('\nPASO 6. Ejes canonicos de separacion e inercia\n')

# Compromiso CANONICO: autovectores de W^(-1/2) Rc W^(-1/2).
C <- Wmhalf%*%Rc%*%Wmhalf
EC <- eigen((C+t(C))/2,symmetric=TRUE)
lambda <- pmax(EC$values,0)
rango <- min(G-1,sum(lambda>1e-10))
if(rango<2L) stop('Menos de dos ejes de separacion. No se puede representar un plano 2D')
A <- Wmhalf%*%EC$vectors[,1:rango,drop=FALSE] # coeficientes canonicos
rownames(A)<-colnames(Z);colnames(A)<-paste0('Can',seq_len(rango))

# Cargas/markers variables en biplot inducido (Vallejo et al., 2008).
Bc <- Whalf%*%EC$vectors[,1:rango,drop=FALSE]%*%diag(sqrt(lambda[1:rango]),rango)
rownames(Bc) <- colnames(Z);colnames(Bc)<-colnames(A)

# Centroide en ejes comunes para cada anio y grupo; lineas describen trayectorias.
centroides <- do.call(rbind,lapply(seq_len(K),function(k){
 cr <- Xbar[[k]]%*%A
 data.frame(Anio=anios[k],Region=regiones,Can1=cr[,1],Can2=cr[,2])
}))

# Proyecciones provinciales por anio; solo para inspeccion adicional.
provincias <- do.call(rbind,lapply(seq_len(K),function(k){
 pr <- X[[k]]%*%A
 data.frame(Anio=anios[k],Provincia=prov,Region=datos$Region[match(prov,datos$Provincia)],Can1=pr[,1],Can2=pr[,2])
}))

# Interestructura: ejes basados en RV de ocasiones.
coord_anios <- E$vectors[,1:K,drop=FALSE]%*%diag(sqrt(pmax(E$values,0)),K)
if (coord_anios[1,1]<0) coord_anios[,1]<- -coord_anios[,1]
res_anios <- data.frame(Anio=anios,Dim1=coord_anios[,1],Dim2=if(K>=2)coord_anios[,2] else 0)
inercia <- data.frame(Eje=seq_along(lambda),Autovalor=lambda,Inercia_pct=100*lambda/sum(lambda),Acumulada_pct=cumsum(100*lambda/sum(lambda)))
cat('\n=== STATIS DUAL CANONICO (NO dual ordinario) ===\n')
cat('Matriz intragrupos comun W:\n'); print(round(W,4))
cat('Matriz productos escalares S (metricas canonicas):\n'); print(round(S,4))
cat('RV entre anios:\n');print(round(RV,4))
cat('Pesos de compromiso:\n');print(round(setNames(beta,anios),4))
cat('Autovalores / inercia de ejes CANONICOS:\n');print(round(inercia,3))
cat('Coeficientes canonicos:\n');print(round(A,4))
cat('Centroides de grupos por anio:\n');print(round(centroides[,c('Can1','Can2')],3))

cat('\nPASO 7. Exportacion de tablas y graficos\n')

# Guardar resultados numericos; nunca usar resultados antiguos del STATIS dual comun.
dir.create('resultados_dual_canonico',showWarnings=FALSE)
write.csv(datos,'resultados_dual_canonico/01_panel_auditado.csv',row.names=FALSE)
write.csv(W,'resultados_dual_canonico/02_covarianza_intragrupos_comun.csv')
write.csv(S,'resultados_dual_canonico/03_productos_escalares_canonicos.csv')
write.csv(RV,'resultados_dual_canonico/04_RV_canonico_entre_anios.csv')
write.csv(data.frame(Anio=anios,Peso=beta),'resultados_dual_canonico/05_pesos_compromiso.csv',row.names=FALSE)
write.csv(Rc,'resultados_dual_canonico/06_matriz_compromiso_canonico.csv')
write.csv(inercia,'resultados_dual_canonico/07_inercia_ejes_canonicos.csv',row.names=FALSE)
write.csv(A,'resultados_dual_canonico/08_coeficientes_canonicos.csv')
write.csv(Bc,'resultados_dual_canonico/09_marcadores_variables_biplot.csv')
write.csv(centroides,'resultados_dual_canonico/10_centroides_regionales.csv',row.names=FALSE)
write.csv(provincias,'resultados_dual_canonico/11_provincias_ejes_canonicos.csv',row.names=FALSE)

if (TRUE) {
 cols <- c('Costa'='#176B55','Sierra'='#C69C49','Amazonia'='#275D83')
 tema <- theme_minimal(base_size=12)+theme(plot.title=element_text(face='bold'),legend.position='bottom',panel.grid.minor=element_blank())
 subt <- sprintf('Eje 1: %.1f%% | Eje 2: %.1f%% (inercia discriminante)',inercia$Inercia_pct[1],inercia$Inercia_pct[2])
 g1 <- ggplot(centroides,aes(Can1,Can2,color=Region,group=Region))+
   geom_hline(yintercept=0,color='grey85')+geom_vline(xintercept=0,color='grey85')+
   geom_path(linewidth=.85,alpha=.8,arrow=grid::arrow(length=grid::unit(.15,'cm')))+
   geom_point(aes(shape=factor(Anio)),size=3.5)+
   geom_text(aes(label=paste(Region,Anio)),vjust=-.8,check_overlap=TRUE,size=3.2,show.legend=FALSE)+
   scale_color_manual(values=cols)+labs(title='STATIS dual canonico: separacion de grupos',subtitle=subt,x='Eje canonico 1',y='Eje canonico 2',shape='Anio')+tema
 g2 <- ggplot(provincias,aes(Can1,Can2,color=Region))+
   geom_hline(yintercept=0,color='grey85')+geom_vline(xintercept=0,color='grey85')+
   geom_point(size=2.5,alpha=.85)+stat_ellipse(aes(group=Region),level=.68,linewidth=.5,show.legend=FALSE)+
   scale_color_manual(values=cols)+facet_wrap(~Anio)+
   labs(title='Provincias proyectadas en los ejes canonicos comunes',subtitle='Comparacion descriptiva; fuentes 2023 y 2024 no homologadas',x='Eje 1',y='Eje 2')+tema
 vars <- data.frame(Variable=rownames(Bc),Can1=Bc[,1],Can2=Bc[,2])
 g3 <- ggplot(vars,aes(Can1,Can2,label=Variable))+
   geom_hline(yintercept=0,color='grey85')+geom_vline(xintercept=0,color='grey85')+
   geom_segment(aes(x=0,y=0,xend=Can1,yend=Can2),arrow=grid::arrow(length=grid::unit(.15,'cm')),color='#176B55')+
   geom_text(vjust=-.8,size=3.5)+geom_point(color='#176B55',size=2)+
   labs(title='Variables del compromiso canonico',subtitle=subt,x='Eje 1',y='Eje 2')+tema
 g4 <- ggplot(res_anios,aes(Dim1,Dim2,label=Anio))+
   geom_hline(yintercept=0,color='grey85')+geom_vline(xintercept=0,color='grey85')+
   geom_point(size=3.5,color='#275D83')+geom_text(vjust=-.8,size=4)+
   labs(title='Interestructura: semejanza entre los anos',subtitle='Metrica canonica intragrupos, no STATIS dual convencional',x='Dimension 1',y='Dimension 2')+tema
 figs<-list('12_trayectorias_centroides'=g1,'13_provincias_por_anio'=g2,'14_variables_compromiso'=g3,'15_interestructura_anios'=g4)
 for (nmg in names(figs)) ggsave(file.path('resultados_dual_canonico',paste0(nmg,'.png')),figs[[nmg]],width=11,height=7,dpi=300,bg='white')
 print(g1);print(g2);print(g3);print(g4)
 message('Graficos creados en resultados_dual_canonico/ y enviados a Plots. Si usa Source en RStudio, ejecute print(g1).')
}
cat('\nFINALIZADO. El metodo es multitabla CANONICO con agrupacion interna por Region.\n')
cat('PRECAUCION: los universos de origen 2023 y 2024 no son equivalentes; no interpretar trayectorias como cambio poblacional.\n')
