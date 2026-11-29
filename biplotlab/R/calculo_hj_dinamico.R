#FUNCION 1: Construir el cubo de datos si los datos vienen en formato largo
hjdinam_armar_cubo <- function(datos, individuo , variables , situacion ){

  #Controles
  faltan <- variables[!(variables %in% names(datos))]
  if ( length(faltan) > 0) stop("No existe la variable: ", paste(faltan,collapse = ", ") , call. = FALSE)
  
  dup <- duplicated(datos[, c(individuo, situacion)])
  if (any(dup)) stop("Hay individuos repetidos en la misma situacion", call. = FALSE)
  
  if(length(variables)<2) stop("Para los biplot dinamicos necesita al menos dos variables", call. = FALSE)
  #Extraer datos
  
  individuos <- as.character(unique(datos[[individuo]]))
  situaciones <- as.character(sort(unique(datos[[situacion]])))
  
  #Armar array              
  datos_array <- array(NA,
                       dim=c(length(individuos),length(variables),length(situaciones)),
                       dimnames=list(individuos,variables,situaciones))
  
  for (i in 1:nrow(datos)) { 
  quien <- as.character(datos[[individuo]][i])
  cuando <- as.character(datos[[situacion]][i])
  valores <- unlist( datos[ i , variables ] )
  
  datos_array[quien , , cuando ] <- valores } 
  
  if (anyNA(datos_array)) {
    huecos <- which(is.na(datos_array), arr.ind = TRUE)
    huecos <- huecos[order(huecos[, 3], huecos[, 1]), , drop = FALSE]
    donde <- unique(paste0(individuos[huecos[, 1]], " (", situaciones[huecos[, 3]], ")"))
    stop("Hay datos faltantes en: ", paste(head(donde, 8), collapse = ", "),
         if (length(donde) > 8) " y otros",
         ". Completa o elimina esos datos antes del analisis.", call. = FALSE)
  }
  
  
  return(datos_array)
}



#FUNCION 2: Seleccionar la situación de referencia
hjdinam_PARTICIONES <- c("HJ", "GH", "JK")

hjdinam_referencia <- function(datos_array, referencia, estandarizar=TRUE, tipo_particion = "HJ"){
  
  referencia <- as.character(referencia)
  
  if (!(referencia %in% dimnames(datos_array)[[3]])) stop("La referencia seleccionada no existe", call. = FALSE)
  
  tabla_referencia <- datos_array[,,referencia]
  if (anyNA(tabla_referencia)) stop("La tabla de referencia tiene valores NA", call. = FALSE)
  
  media_ref <- colMeans(tabla_referencia)
  desv_ref  <- apply(tabla_referencia, 2 , sd )
  
  tabla_preparada<- sweep(tabla_referencia, 2, media_ref)
  
  if (estandarizar){
    tabla_preparada <- sweep(tabla_preparada, 2, desv_ref,"/")
  } else {
    desv_ref[] <- 1
  }
  
  descomposicion <- svd(tabla_preparada)
  u <- descomposicion$u
  v <- descomposicion$v
  d <- descomposicion$d
  
  if(tipo_particion=="JK"){
    filas <- u %*% diag(d, nrow = length(d))
    columnas <- v
    
  } else if (tipo_particion=="GH"){
    filas <- u
    columnas <- v %*% diag(d, nrow = length(d))
    
  }else if (tipo_particion=="HJ"){
    filas <- u%*% diag(d, nrow = length(d))
    columnas <- v %*% diag(d, nrow = length(d))
    
  }else {
    stop("Partición no reconocida. Usa: ",
         paste(hjdinam_PARTICIONES, collapse = ", "), call. = FALSE)
  }

  
  rownames(filas) <- rownames(tabla_referencia)
  rownames(columnas) <- colnames(tabla_referencia)
  
  colnames(filas) <-  paste("Eje", seq_along(d))
  colnames(columnas) <-  paste("Eje", seq_along(d))
  
  
  inercia <-((d*d)/sum(d*d))*100
  
  return(list(tipo_particion=tipo_particion,J = filas, H = columnas, valores_singulares=d, 
              media_ref=media_ref, desv_ref=desv_ref, inercia = inercia, tabla_referencia=referencia))
}

#FUNCION 3: Coordenadas de los individuos de las variables para ubicar en el plano de referencias

hjdinam_proyectar_individuos <- function(datos_array, ref) {
  #Etiquetas
  individuos <- dimnames(datos_array)[[1]]
  situaciones <- dimnames(datos_array)[[3]]
  ejes <- colnames(ref$H)
  H <- ref$H
  
  #Cubo vacio para las coordenadas
  proy <- array(NA,
                dim = c(length(individuos),length(ejes),length(situaciones)),
                dimnames = list(individuos,ejes,situaciones))
  
  #proyectar un año a la vez
  
  for (s in situaciones) {
    tabla <- datos_array[,,s]
    tabla <- sweep(tabla, 2, ref$media_ref)
    tabla <- sweep(tabla, 2, ref$desv_ref, "/")
    
    beta <- solve(t(H) %*% H) %*% t(H) %*% t(tabla)
     
    # corrección: cada eje por su σ
    if (ref$tipo_particion == "HJ") {
      beta <- diag(ref$valores_singulares,nrow = length(ref$valores_singulares))   %*% beta                                    
    }

    proy[, , s] <- t(beta) 
  }
    return(proy)
}                        
  

#FUNCION 4: Coordenadas de las trayectorias de las variables para ubicar en el plano de referencias

hjdinam_proyectar_variables <- function(datos_array, ref) {
  #Etiquetas
  variables <- dimnames(datos_array)[[2]]
  situaciones <- dimnames(datos_array)[[3]]
  ejes <- colnames(ref$J)
  J <- ref$J
  
  #Cubo vacio para las coordenadas
  proy <- array(NA,
                dim = c(length(variables),length(ejes),length(situaciones)),
                dimnames = list(variables,ejes,situaciones))
  
  #proyectar un año a la vez
  
  for (s in situaciones) {
    tabla <- datos_array[,,s]
    tabla <- sweep(tabla, 2, ref$media_ref)
    tabla <- sweep(tabla, 2, ref$desv_ref, "/")
    
    beta <- solve(t(J) %*% J) %*% t(J) %*% tabla
    
    # corrección: cada eje por su σ
    if (ref$tipo_particion == "HJ") {
      beta <- diag(ref$valores_singulares,nrow = length(ref$valores_singulares))   %*% beta                                    
    }
    
    proy[, , s] <- t(beta) 
  }
  return(proy)
}                        


#FUNCION 5: Medidas de bondad de ajuste de cada variable en cada situacion


hjdinam_bondad_variables <- function(datos_array, ref, ejes = c(1, 2)) {
  #Etiquetas
  variables   <- dimnames(datos_array)[[2]]
  situaciones <- dimnames(datos_array)[[3]]
  
  x <- ref$J[, ejes]
  
  resultados <- data.frame()
  
  for (s in situaciones) {
    for (v in variables) {
      y <- datos_array[, v, s]
      
      resumen <- summary(lm(y ~ x))
      f <- resumen$fstatistic          
      p <- pf(f[1], f[2], f[3], lower.tail = FALSE)
      
      fila <- data.frame(Situacion = s, Variable = v,
                         R2 = resumen$r.squared, F = f[1], p = p)
      resultados <- rbind(resultados, fila)
    }
  }
  rownames(resultados) <- NULL   
  return(resultados)
}



#FUNCION 6: Coordenadas en formato largo para graficar, se elimina el array

hjdinam_cubo_a_largo <- function(proy, ejes = c(1, 2)) {
  #Etiquetas
  nombres     <- dimnames(proy)[[1]]
  situaciones <- dimnames(proy)[[3]]
  
  #Hoja en blanco
  largo <- data.frame()
  
  #Un año a la vez: se pega un bloque con TODOS los nombres de ese año
  for (s in situaciones) {
    bloque <- data.frame(Nombre = nombres, Situacion = s,
                         x = proy[, ejes[1], s], y = proy[, ejes[2], s])
    largo <- rbind(largo, bloque)
  }
  
  rownames(largo) <- NULL
  return(largo)
}


#FUNCION 7: Gráfico del biplot dinámico (referencia + trayectorias)
hjdinam_grafico <- function(ref, proy_ind, proy_var, bondad, ejes = c(1, 2),
                            mostrar = "ambos", no_fiables = "ocultar", alfa = 0.05,
                            color_individuos = COLOR_FILAS, color_variables = COLOR_VECTOR,
                            colores_individuos = NULL, colores_variables = NULL,
                            color_nombres_individuos = NULL, color_nombres_variables = COLOR_TINTA,
                            color_no_fiables = COLOR_ATENUADO,
                            resaltar_individuos = NULL, resaltar_variables = NULL,
                            no_resaltados = "atenuar") {
  #Controles
  if (!(mostrar %in% c("ambos", "individuos", "variables")))
    stop("mostrar debe ser: ambos, individuos o variables", call. = FALSE)
  if (!(no_fiables %in% c("ocultar", "atenuar")))
    stop("no_fiables debe ser: ocultar o atenuar", call. = FALSE)
  if (!(no_resaltados %in% c("atenuar", "ocultar")))
    stop("no_resaltados debe ser: atenuar u ocultar", call. = FALSE)
  
  #1. El biplot de referencia (siempre se dibuja)
  puntos_ref <- data.frame(Nombre = rownames(ref$J),
                           x = ref$J[, ejes[1]], y = ref$J[, ejes[2]])
  flechas_ref <- data.frame(Nombre = rownames(ref$H),
                            x = ref$H[, ejes[1]], y = ref$H[, ejes[2]])
  
  #2. Las trayectorias en formato largo
  tray_ind <- hjdinam_cubo_a_largo(proy_ind, ejes)
  tray_ind <- tray_ind[!is.na(tray_ind$x), ]
  
  tray_var <- hjdinam_cubo_a_largo(proy_var, ejes)
  tray_var <- merge(tray_var, bondad[, c("Situacion", "Variable", "p")],
                    by.x = c("Situacion", "Nombre"), by.y = c("Situacion", "Variable"))
  tray_var <- tray_var[order(tray_var$Nombre, tray_var$Situacion), ]
  tray_var$fiable <- tray_var$p < alfa
  if (no_fiables == "ocultar") tray_var <- tray_var[tray_var$fiable, ]
  
  #3. Color de cada elemento: el general, salvo los que tienen uno propio
  colorear <- function(nombres, general, propios) {
    color <- rep(general, length(nombres))
    tiene <- nombres %in% names(propios)
    color[tiene] <- propios[nombres[tiene]]
    color
  }
  puntos_ref$color  <- colorear(puntos_ref$Nombre, color_individuos, colores_individuos)
  tray_ind$color    <- colorear(tray_ind$Nombre, color_individuos, colores_individuos)
  flechas_ref$color <- colorear(flechas_ref$Nombre, color_variables, colores_variables)
  tray_var$color_estela <- colorear(tray_var$Nombre, color_variables, colores_variables)
  tray_var$color    <- tray_var$color_estela
  tray_var$color[which(!tray_var$fiable)] <- color_no_fiables
  
  #Nombres: sin un color propio, cada nombre lleva el color de su elemento
  puntos_ref$color_nombre <- if (is.null(color_nombres_individuos)) puntos_ref$color else color_nombres_individuos
  flechas_ref$color_nombre <- if (is.null(color_nombres_variables)) flechas_ref$color else color_nombres_variables
  
  #4. Resaltar: si se eligen algunos, los demás quedan en gris y sin nombre, o no se dibujan
  apagar <- function(tabla, resaltados) {
    tabla$apagado <- length(resaltados) > 0 & !(tabla$Nombre %in% resaltados)
    if (no_resaltados == "ocultar") return(tabla[!tabla$apagado, ])
    tabla$color[tabla$apagado] <- COLOR_ATENUADO
    if (!is.null(tabla$color_estela)) tabla$color_estela[tabla$apagado] <- COLOR_ATENUADO
    tabla[order(!tabla$apagado), ]   # los apagados se dibujan primero (debajo)
  }
  puntos_ref  <- apagar(puntos_ref, resaltar_individuos)
  tray_ind    <- apagar(tray_ind, resaltar_individuos)
  flechas_ref <- apagar(flechas_ref, resaltar_variables)
  tray_var    <- apagar(tray_var, resaltar_variables)
  
  #5. Títulos de los ejes con su % de inercia (formato del grupo)
  titulo_x <- titulo_eje_sello(ejes[1], ref$inercia[ejes[1]])
  titulo_y <- titulo_eje_sello(ejes[2], ref$inercia[ejes[2]])
  
  #6. Lienzo con las guías por el cero (las del grupo)
  g <- ggplot() + ejes_cero()
  
  #7. Estelas de los individuos
  if (mostrar %in% c("ambos", "individuos")) {
    g <- g +
      geom_path(data = tray_ind, aes(x, y, group = Nombre, colour = color), linetype = "dotted") +
      geom_point(data = tray_ind, aes(x, y, colour = color), size = 1) +
      geom_text(data = tray_ind[tray_ind$Situacion != ref$tabla_referencia & !tray_ind$apagado, ],
                aes(x, y, label = Situacion, colour = color), size = 2.3, vjust = -0.7)
  }
  
  #8. Estelas de las variables (puntas de flecha año a año)
  if (mostrar %in% c("ambos", "variables")) {
    g <- g +
      geom_path(data = tray_var, aes(x, y, group = Nombre, colour = color_estela), linetype = "dotted") +
      geom_point(data = tray_var, aes(x, y, colour = color), size = 1) +
      geom_text(data = tray_var[tray_var$Situacion != ref$tabla_referencia & !tray_var$apagado, ],
                aes(x, y, label = Situacion, colour = color), size = 2.3, vjust = -0.7)
  }
  
  #9. Encima de todo: puntos y flechas de la referencia, con sus nombres
  g <- g +
    geom_segment(data = flechas_ref, aes(x = 0, y = 0, xend = x, yend = y, colour = color),
                 arrow = flecha_sello()) +
    etiqueta_vector(flechas_ref[!flechas_ref$apagado, ], aes(x, y, label = Nombre, colour = color_nombre)) +
    geom_point(data = puntos_ref, aes(x, y, colour = color), size = 2) +
    etiqueta_punto(puntos_ref[!puntos_ref$apagado, ], aes(x, y, label = Nombre, colour = color_nombre),
                   fontface = "bold") +
    scale_colour_identity() +
    labs(x = titulo_x, y = titulo_y,
         subtitle = paste("Referencia:", ref$tabla_referencia)) +
    coord_equal() +
    tema_sello()
  
  return(g)
}
