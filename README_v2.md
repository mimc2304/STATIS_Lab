# Análisis STATIS aplicado a la producción de cacao en Ecuador

## 1. Descripción

Este repositorio presenta dos ejercicios de análisis multivariante sobre indicadores de producción de cacao (*Theobroma cacao* L.) en Ecuador. Los ejercicios son independientes y están organizados en un único script de exposición con las librerías al inicio, subtítulos por etapa, resultados numéricos, gráficos y exportación de archivos.

- STATIS canónico 
- STATIS dual canónico 

> **Precisión metodológica:** el primer ejercicio utiliza `statisR::statis()`, que implementa STATIS sobre tablas con los mismos individuos; su denominación como «STATIS canónico» corresponde al ejercicio previamente entregado y **no implica** que incorpore el criterio canónico supervisado por grupos. No se modifica ese ejercicio por ser parte del trabajo ya publicado. El segundo es una **implementación matricial propuesta** inspirada en el STATIS dual canónico; queda pendiente su validación formal frente a una implementación de referencia y con datos de cobertura homogénea.

## 2. Archivos necesarios

```text
STATIS-cacao-Ecuador/
├── analisis_statis_cacao.R                 # Original de GitHub: NO MODIFICAR
├── README.md                               # Original de GitHub: NO MODIFICAR
├── cacao_ecuador_2023_pequenos_productores.csv
├── STATIS_DOS_EJERCICIOS_PRESENTACION.R     # Script de presentación (dos secciones)
└── datos/
    └── cacao_panel_2023_2024.csv           # Base del ejercicio 2
```

El script de presentación abre la base 2023 mediante `file.choose()`. Para el ejercicio 2 busca `datos/cacao_panel_2023_2024.csv` y, si no está allí, permite seleccionarla con `file.choose()`.

**Para agregar los resultados sin alterar GitHub:** conservar intactos `analisis_statis_cacao.R` y `README.md`; añadir el script de presentación y la carpeta `datos/`. Este README puede subirse como `README_STATIS_DOS_EJERCICIOS.md`, sin reemplazar el README original.

## 3. Requisitos

- R y RStudio.
- Paquetes `statisR` y `ggplot2`.

Instalación inicial, si es necesaria:

```r
install.packages(c("statisR", "ggplot2"))
```

El script de presentación comienza cargando las librerías:

```r
library(statisR)
library(ggplot2)
```

## 4. Ejercicio 1 — STATIS canónico 

**Objetivo:** explorar las similitudes entre bloques de indicadores productivos medidos en las mismas 19 provincias durante 2023, y representar su estructura común.

### Base y variables

**Archivo:** `cacao_ecuador_2023_pequenos_productores.csv`.

Las columnas incluyen `Provincia`, `Region`, `UPA`, `Superficie_plantada_ha`, `Superficie_cosechada_ha`, `Produccion_t` y `Rendimiento_t_ha`. El código crea `Fraccion_cosechada` como superficie cosechada dividida para superficie plantada. Algunas cantidades se transforman con `log1p()` y las seis variables cuantitativas se estandarizan.

Se organizan tres tablas con las **mismas 19 provincias**:

| Tabla | Indicadores |
|---|---|
| Tamaño | UPA; superficie plantada |
| Aprovechamiento | Superficie cosechada; fracción cosechada |
| Resultados | Producción; rendimiento |

### Cálculos y resultados

El código original obtiene la matriz de similitud RV, autovalores e inercia de la interestructura, pesos exploratorios de los bloques, matriz de compromiso, coordenadas provinciales y correlaciones de indicadores con los dos primeros ejes.

**Gráficos originales:** 1) comparación de bloques; 2) comparación de provincias; 3) relaciones entre variables; 4) provincias por bloque de indicadores.


## 5. STATIS dual canónico (2023–2024)

**Objetivo:** construir un compromiso multitabla basado en la estructura **entre** grupos regionales y encontrar ejes canónicos que destaquen la separación de Costa, Sierra y Amazonía, considerando conjuntamente las tablas de 2023 y 2024.

### Base de datos

**Archivo:** `datos/cacao_panel_2023_2024.csv`.

La base contiene **38 filas**: 19 provincias en 2023 y las mismas 19 en 2024, sin registros duplicados por año y provincia ni datos faltantes en las seis columnas esenciales. En cada año hay **7 provincias de Costa, 7 de Sierra y 5 de Amazonía**.

| Columna | Uso |
|---|---|
| `Anio` | Identifica la tabla (2023 o 2024) |
| `Provincia` | Identifica al individuo, observado en ambos años |
| `Region` | Grupo regional de cada individuo |
| `Superficie_cosechada_ha` | Indicador cuantitativo, hectáreas |
| `Produccion_t` | Indicador cuantitativo, toneladas |
| `Rendimiento_t_ha` | Indicador cuantitativo, t/ha |

`Provincia` y `Region` **no** se incorporan como columnas numéricas. Superficie cosechada y producción se transforman mediante `log1p()`; las tres variables se estandarizan globalmente para ambas tablas y posteriormente se centran por año.

### Pasos de cálculo

1. **Construcción de tablas:** `X_2023` y `X_2024`, con las mismas provincias y variables, y los tres grupos regionales dentro de cada tabla.
2. **Variabilidad intragrupos:** se estiman las matrices de covarianza residual `W_2023` y `W_2024`, y la matriz común `W`, como su promedio.
3. **Variabilidad entre grupos:** se construye para cada año la matriz `R_k` a partir de las medias regionales centradas y del número de provincias de cada región.
4. **Métrica canónica:** se utiliza `M = W⁻¹`, después de comprobar que `W` pueda invertirse.
5. **Interestructura:** se calcula una matriz de productos escalares `S` entre las estructuras anuales, con la métrica canónica, y su normalización `RV`.
6. **Compromiso:** se calculan pesos desde el primer autovector de `RV` y se obtiene un compromiso ponderado de las matrices normalizadas.
7. **Ejes canónicos:** se diagonaliza el compromiso en la métrica intragrupos; se reportan autovalores, inercia discriminante, coeficientes canónicos, coordenadas de provincias y centroides regionales por año.

Los dos ejes canónicos del análisis discriminante se orientan a la **separación regional**. La inercia que muestran estos ejes no debe confundirse con la inercia de la interestructura anual, que se obtiene mediante otra descomposición.

### Gráficos del ejercicio 2

| Gráfico | Qué representa |
|---|---|
| `12_trayectorias_centroides.png` | Centroides regionales de 2023 y 2024 sobre los ejes canónicos comunes |
| `13_provincias_por_anio.png` | Proyección de las provincias y sus regiones, en paneles por año |
| `14_variables_compromiso.png` | Marcadores de las variables en el plano canónico |
| `15_interestructura_anios.png` | Semejanza de las **dos tablas anuales** en las dimensiones de interestructura |


### Resultados exportados

El script crea la carpeta `resultados_dual_canonico/` con los siguientes archivos:

- `01_panel_auditado.csv` a `11_provincias_ejes_canonicos.csv`: base auditada; covarianza intragrupos; productos escalares; RV; pesos; compromiso; inercia; coeficientes canónicos; marcadores de variables; centroides regionales y coordenadas provinciales.
- `12_trayectorias_centroides.png` a `15_interestructura_anios.png`: cuatro figuras en PNG.

## 6. Ejecución en RStudio

1. Abra `STATIS_DOS_EJERCICIOS_PRESENTACION.R`.
2. Compruebe que `statisR` y `ggplot2` estén instalados.
3. Ejecute el script desde la primera línea y seleccione `cacao_ecuador_2023_pequenos_productores.csv` cuando aparezca el selector para **Ejercicio 1**.
4. Para **Ejercicio 2**, ubique la base `cacao_panel_2023_2024.csv` en la carpeta `datos/` del directorio de trabajo o selecciónela cuando el script lo solicite.
5. Consulte los resultados numéricos en **Console**. En **Plots**, ejecute `print(g_can1)` a `print(g_can4)` para el ejercicio 1, o `print(g1)` a `print(g4)` para el ejercicio 2.
6. Revise los CSV y PNG creados en `resultados/` (ejercicio 1) y `resultados_dual_canonico/` (ejercicio 2).

**Nota:** al ejecutar el script de presentación, en el segundo ejercicio se reutiliza el nombre `datos` para la base del panel; si desea examinar el objeto `datos` del primer ejercicio, ejecútelo antes de comenzar el segundo o vuelva a cargarlo. Esta reutilización no altera los archivos originales.

## 7. Alcance y limitaciones metodológicas

1. **Coberturas de fuentes no comparables:** el archivo 2023 está atribuido a una fuente sobre **pequeños productores**, mientras que la tabla MAG 2024 describe cifras provinciales generales. Aunque coincidan las 19 provincias, los universos estadísticos **no están homologados**. **No interpretar las diferencias de posiciones como cambios efectivos de la producción entre 2023 y 2024**. Se requiere información de 2023 y 2024 con la misma definición y cobertura antes de hacer inferencias longitudinales.
2. **Dependencia entre variables:** superficie cosechada, producción y rendimiento están matemáticamente relacionadas; esto puede provocar colinealidad e inestabilidad de la matriz intragrupos. Deben revisarse los condicionamientos y la sensibilidad a la selección de variables.
3. **Tamaño de muestra:** solo hay 19 provincias y cinco son amazónicas. Los resultados tienen carácter exploratorio.
4. **Validación algorítmica:** el segundo ejercicio sigue una construcción matricial orientada a la separación de grupos, 
5. **No implica causalidad:** los ejes y las similitudes describen estructuras multivariantes; no demuestran que la región cause determinados rendimientos.

## 8. Referencias

- Vallejo, A., Vicente, J. L., Galindo, P., Fernández, M., Fernández, M. C., y Bécares, E. (2008). *Análisis de la evolución en el tiempo para datos con estructura de grupos: STATIS dual canónico y modelo de medidas repetidas doblemente multivariantes*. **Revista Colombiana de Estadística, 31**(2), 321–340. https://revistas.unal.edu.co/index.php/estad/article/view/29748
- Sistema de Información Pública Agropecuaria / MAG. *Panorama Agroalimentario Ecuador 2025*, tabla provincial de cacao con cifras de 2024 (p. 21). https://fliphtml5.com/ijia/yrky/Atlas_Agroecon%C3%B3mico_del_Ecuador_2024/21/
- RFD y Rabo Foundation (2024). *Estudio sobre crédito rural y crédito agropecuario en el Ecuador, con enfoque en pequeños productores*; fuente atribuida en el README original del proyecto para el archivo 2023. https://estudios.rfd.org.ec/publicaciones/estudio-sobre-credito-rural-y-credito-agropecuario-en-el-ecuador-con-enfoque-en
- Paquete `statisR`: https://cran.r-project.org/package=statisR

---


