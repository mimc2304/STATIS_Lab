# =============================================================================
# Contenido de la pestaña «Fundamentos» (una entrada por método). Para agregar
# el de un método nuevo, copia una entrada completa y cambia sus textos; la
# prueba tests/testthat/test-teoria.R comprueba que no falte ninguna sección.
# =============================================================================

REF <- list(
  abdi2012 = "Abdi, H., Williams, L. J., Valentin, D. y Bennani-Dosse, M. (2012). STATIS and DISTATIS: optimum multitable principal component analysis and three way metric multidimensional scaling. <i>WIREs Computational Statistics, 4</i>(2), 124-167. https://doi.org/10.1002/wics.198",
  doledec1994 = "Dolédec, S. y Chessel, D. (1994). Co-inertia analysis: an alternative method for studying species-environment relationships. <i>Freshwater Biology, 31</i>(3), 277-294. https://doi.org/10.1111/j.1365-2427.1994.tb01741.x",
  dray2003 = "Dray, S., Chessel, D. y Thioulouse, J. (2003). Co-inertia analysis and the linking of ecological data tables. <i>Ecology, 84</i>(11), 3078-3089. https://doi.org/10.1890/03-0178",
  dray2007 = "Dray, S. y Dufour, A. B. (2007). The ade4 package: implementing the duality diagram for ecologists. <i>Journal of Statistical Software, 22</i>(4), 1-20. https://doi.org/10.18637/jss.v022.i04",
  gonzalez2021 = "González-Narváez, M., Fernández-Gómez, M. J., Mendes, S., Molina, J. L., Ruiz-Barzola, O. y Galindo-Villardón, P. (2021). Study of temporal variations in species-environment association through an innovative multivariate method: MixSTATICO. <i>Sustainability, 13</i>(11), 5924. https://doi.org/10.3390/su13115924",
  robert1976 = "Robert, P. y Escoufier, Y. (1976). A unifying tool for linear multivariate statistical methods: the RV-coefficient. <i>Applied Statistics, 25</i>(3), 257-265. https://doi.org/10.2307/2347233",
  simier1999 = "Simier, M., Blanc, L., Pellegrin, F. y Nandris, D. (1999). Approche simultanée de K couples de tableaux: application à l'étude des relations pathologie végétale-environnement. <i>Revue de Statistique Appliquée, 47</i>, 31-46.",
  thioulouse2004 = "Thioulouse, J., Simier, M. y Chessel, D. (2004). Simultaneous analysis of a sequence of paired ecological tables. <i>Ecology, 85</i>(1), 272-283. https://doi.org/10.1890/02-0605",
  bustos2026 = "Bustos-Chiliquinga, G. V., Galindo-Villardón, P., Vicente-Galindo, P. y Cornejo Gaete, C. (2026). Modeling financial structural dynamics under uncertainty: a neutrosophic-score dual STATIS approach for cooperative financial systems. <i>Mathematics, 14</i>, 3278.",
  escoufier1973 = "Escoufier, Y. (1973). Le traitement des variables vectorielles. <i>Biometrics, 29</i>(4), 751-760. https://doi.org/10.2307/2529140",
  lhermier1976 = "L'Hermier des Plantes, H. (1976). <i>Structuration des tableaux à trois indices de la statistique: théorie et application d'une méthode d'analyse conjointe</i> (Tesis doctoral). Université de Montpellier II.",
  lavit1988 = "Lavit, C. (1988). <i>Analyse conjointe de tableaux quantitatifs</i>. Masson.",
  lavit1994 = "Lavit, C., Escoufier, Y., Sabatier, R. y Traissac, P. (1994). The ACT (STATIS method). <i>Computational Statistics & Data Analysis, 18</i>(1), 97-119. https://doi.org/10.1016/0167-9473(94)90134-1",
  peres2001 = "Peres-Neto, P. R. y Jackson, D. A. (2001). How well do multivariate data sets match? The advantages of a Procrustean superimposition approach over the Mantel test. <i>Oecologia, 129</i>(2), 169-178. https://doi.org/10.1007/s004420100720",
  smarandache2014 = "Smarandache, F. (2014). <i>Introduction to neutrosophic statistics</i>. Sitech & Education Publishing.",
  thioulouse2011 = "Thioulouse, J. (2011). Simultaneous analysis of a sequence of paired ecological tables: a comparison of several methods. <i>The Annals of Applied Statistics, 5</i>(4), 2300-2325. https://doi.org/10.1214/10-AOAS372",
  egido2015 = "Egido Miguélez, J. F. (2015). <i>Biplot dinámico</i> [Tesis doctoral, Universidad de Salamanca]. Directora: M. P. Galindo-Villardón.",
  egido2015b = "Egido, J. y Galindo, P. (2015). Dynamic Biplot. Evolution of the economic freedom in the European Union. <i>British Journal of Applied Science & Technology, 11</i>(3), 1-13. https://doi.org/10.9734/BJAST/2015/20289",
  egido2020 = "Egido, J. (2020). <i>dynBiplotGUI: Full interactive GUI for dynamic biplot in R</i> (versión 1.1.6) [Paquete de R]. CRAN.",
  galindo1986 = "Galindo-Villardón, P. (1986). Una alternativa de representación simultánea: HJ-Biplot. <i>Qüestiió, 10</i>(1), 13-23.",
  martin2002 = "Martín-Rodríguez, J., Galindo-Villardón, M. P. y Vicente-Villardón, J. L. (2002). Comparison and integration of subspaces from a biplot perspective. <i>Journal of Statistical Planning and Inference, 102</i>(2), 411-423. https://doi.org/10.1016/S0378-3758(01)00101-X",
  krzanowski1979 = "Krzanowski, W. J. (1979). Between-groups comparison of principal components. <i>Journal of the American Statistical Association, 74</i>(367), 703-707.",
  vallejo2008 = "Vallejo, A., Vicente, J. L., Galindo, P., Fernández, M., Fernández, C. y Bécares, E. (2008). Análisis de la evolución en el tiempo para datos con estructura de grupos: STATIS dual canónico y modelo de medidas repetidas doblemente multivariantes. <i>Revista Colombiana de Estadística, 31</i>(2), 321-340. https://revistas.unal.edu.co/index.php/estad/article/view/29748",
  mag2025 = "Ministerio de Agricultura y Ganadería (MAG) - SIPA (2025). <i>Panorama Agroalimentario Ecuador 2025</i>, tabla provincial de cacao con cifras de 2024 (p. 21).",
  vallejo2007 = "Vallejo-Arboleda, A., Vicente-Villardón, J. L. y Galindo-Villardón, M. P. (2007). Canonical STATIS: biplot analysis of multi-table group structured data based on STATIS-ACT methodology. <i>Computational Statistics & Data Analysis, 51</i>(9), 4193-4205. https://doi.org/10.1016/j.csda.2006.04.032",
  gabriel1995 = "Gabriel, K. R. (1995). Biplot display of multivariate categorical data, with comments on multiple correspondence analysis. En W. J. Krzanowski (Ed.), <i>Recent advances in descriptive multivariate analysis</i> (pp. 190-226). Oxford University Press.",
  rfd2024 = "Red de Instituciones Financieras de Desarrollo (RFD) y Rabo Foundation (2024). <i>Estudio sobre crédito rural y crédito agropecuario en el Ecuador, con enfoque en pequeños productores</i> (tabla 13, con datos de INEC-ESPAC 2023)."
)

# Fórmulas comunes del PTA (STATICO y CoSTATIS)
FORMULAS_PTA <- c(
  "<b>Interestructura.</b> Cada tabla \\(A_k\\) se compara con las demás con el producto escalar de Hilbert-Schmidt y su versión normada, el coeficiente RV: \\[ C_{kl}=\\operatorname{tr}(A_k^{\\top}A_l),\\qquad RV_{kl}=\\frac{C_{kl}}{\\sqrt{C_{kk}C_{ll}}}. \\] La diagonalización de la matriz RV da el mapa de las ocasiones.",
  "<b>Pesos y compromiso.</b> Los pesos \\(\\alpha_k\\) son los elementos del primer vector propio de la matriz RV; por el teorema de Perron-Frobenius todos tienen el mismo signo. El compromiso combina las tablas sin normalizarlas: \\[ A_{+}=\\sum_k \\alpha_k A_k \\] y es la tabla más próxima, en conjunto, a todas las ocasiones. La calidad con que representa a cada ocasión es su \\(\\cos^2\\)."
)

TEORIA_KTABLAS <- list(

  # ------------------------------------------------------------ Co-inercia ----
  coinercia = list(
    titulo = "Co-inercia",
    subtitulo = "Co-estructura entre dos tablas medidas sobre los mismos individuos (Dolédec y Chessel, 1994)",
    resumen = list(
      para_que = "Saber si dos grupos de variables medidos sobre los mismos individuos (por ejemplo, ambiente y especies) varían juntos, y en qué sentido.",
      entrada = "Dos tablas cuantitativas con los mismos individuos en las filas: X (p variables) e Y (q variables).",
      no_usar = "Individuos distintos en las dos tablas, datos faltantes o una secuencia de ocasiones (para eso, STATICO o CoSTATIS).",
      lectura = "Cada individuo es una flecha de su posición según X a su posición según Y: flecha corta, co-estructura fuerte. Variables de X (flechas) y de Y (puntos) en la misma dirección se asocian directamente."),
    para_que = c(
      "La Co-inercia relaciona dos tablas medidas sobre los mismos individuos. Busca los ejes en los que las coordenadas de los individuos según X y según Y tienen la <b>máxima covarianza</b>: la co-estructura. A diferencia del análisis canónico, no necesita más individuos que variables ni invertir matrices de covarianza, por lo que admite tablas con muchas variables (como las de especies).",
      "Un test de permutación dice si la co-estructura es mayor que la esperada por azar. Es la base de STATICO y CoSTATIS, que la extienden a una secuencia de pares de tablas."),
    entrada = c(
      "Dos grupos de variables cuantitativas medidos sobre los mismos individuos, sin datos faltantes.",
      "Cada tabla con su preparación: ACP estandarizado (unidades distintas), ACP centrado (misma unidad) o AFC (abundancias o frecuencias). Si una tabla usa AFC, la otra toma sus pesos de filas.",
      "Al menos 3 individuos y 2 variables por tabla."),
    no_usar = c(
      "Tablas con individuos distintos o en otro orden: cada fila debe ser el mismo individuo en X y en Y.",
      "Una secuencia de ocasiones (tiempos, estaciones): una Co-inercia por ocasión no da una estructura común; para eso están STATICO y CoSTATIS.",
      "Concluir causalidad: la co-inercia mide asociación."),
    calculos = c(
      "<b>1. Preparación.</b> Cada tabla es un triplete (tabla, pesos de columnas, pesos de filas): \\((X, Q_X, D)\\) y \\((Y, Q_Y, D)\\), con los mismos pesos \\(D\\) para los individuos.",
      "<b>2. Tabla cruzada.</b> \\[ Z = Y^{\\top} D X \\qquad (q \\times p), \\] que reúne las covarianzas entre las variables de Y y las de X.",
      "<b>3. Ejes de co-inercia.</b> La descomposición de \\(Z\\) da los vectores \\(u_k\\) (en X) y \\(v_k\\) (en Y) que maximizan \\[ \\operatorname{cov}^2(XQ_Xu_k,\\,YQ_Yv_k)=\\operatorname{corr}^2\\cdot\\operatorname{var}(XQ_Xu_k)\\cdot\\operatorname{var}(YQ_Yv_k). \\] El valor propio \\(\\lambda_k\\) es esa co-inercia. Por eso el método equilibra la correlación entre las tablas con la inercia propia de cada una.",
      "<b>4. Diagnósticos.</b> La correlación entre las coordenadas según X y según Y en cada eje, y la razón entre la inercia que recogen los ejes de co-inercia y la máxima posible en cada tabla (la de su propio análisis).",
      "<b>5. Coeficiente RV</b> (Robert y Escoufier, 1976), con \\(W_X=XQ_XX^{\\top}\\): \\[ RV=\\frac{\\operatorname{tr}(W_XDW_YD)}{\\sqrt{\\operatorname{tr}\\big((W_XD)^2\\big)\\operatorname{tr}\\big((W_YD)^2\\big)}}\\in[0,1]. \\]",
      "<b>6. Test de permutación.</b> Se permutan las filas de una tabla \\(B\\) veces y se recalcula el RV. H0: no existe co-estructura. El p-valor es la proporción de RV simulados mayores o iguales que el observado."),
    lectura = c(
      "<b>Co-estructura</b>: el círculo es la posición del individuo según X y la punta, según Y (coordenadas normadas). Una flecha corta indica que X e Y describen igual a ese individuo (co-estructura fuerte); una larga, que lo describen de forma distinta.",
      "<b>Variables</b>: las de X como flechas y las de Y como puntos en el mismo plano. Una variable de Y en la dirección de una flecha de X se asocia directamente con ella; en dirección opuesta, inversamente.",
      "<b>Test</b>: si el RV observado queda en la cola derecha de los simulados (p < 0,05), hay co-estructura. Con pocos individuos el test tiene poca potencia.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/preparar_ktabla.R</code>: <code>preparar_par_tablas()</code> (ACP o AFC de cada tabla con <code>ade4</code>).",
      "<code>R/calculo_coinercia.R</code>: <code>coinercia()</code> (<code>ade4::coinertia()</code> y <code>randtest()</code>) y la lectura guiada.",
      "<code>R/diagnosticos_ktabla.R</code>: descomposición de la co-inercia, RV y longitud de las flechas; <code>R/grafico_ktabla.R</code>: los gráficos.",
      "Validado con <code>ade4::coinertia()</code>, con las prácticas del módulo (ríos del Doubs: eje 1 = 88,36 %, RV = 0,4506; Banco Mundial: RV = 0,516, p = 0,213) y con el cálculo algebraico directo de la tabla cruzada y del RV, en <code>tests/testthat/test-coinercia.R</code> y <code>test-validacion-modulo4.R</code>."),
    referencias = list(
      modulo = c(REF$doledec1994),
      original = c(REF$dray2003, REF$robert1976, REF$dray2007))),

  # --------------------------------------------------------------- STATICO ----
  statico = list(
    titulo = "STATICO",
    subtitulo = "STATIS sobre la co-estructura de una secuencia de pares de tablas (Simier et al., 1999)",
    resumen = list(
      para_que = "Encontrar la parte estable de la relación entre dos grupos de variables (X e Y) a lo largo de varias ocasiones, y ver en qué ocasiones esa relación se cumple mejor.",
      entrada = "Pares de K tablas: en cada ocasión, X e Y sobre los mismos individuos; siempre las mismas variables. Los individuos pueden cambiar de una ocasión a otra.",
      no_usar = "Una sola ocasión (usar Co-inercia) o variables distintas en cada ocasión.",
      lectura = "Interestructura: ocasiones con flechas cercanas tienen co-estructuras parecidas. Compromiso: variables de X y de Y en la misma dirección se asocian de forma estable. Trayectorias: cómo se ubica cada individuo en cada ocasión."),
    para_que = c(
      "STATICO combina la Co-inercia con el Análisis Triádico Parcial (PTA o X-STATIS). Primero calcula, en cada ocasión, la tabla cruzada que resume la co-estructura entre X e Y; después aplica un PTA a esa secuencia de tablas cruzadas.",
      "El resultado es la <b>parte estable</b> de la relación X-Y (el compromiso), el grado en que cada ocasión comparte esa relación (pesos y cos²) y la posición de los individuos y variables de cada ocasión respecto a ella. Es el método de la secuencia ambiente-especies de Thioulouse et al. (2004) y la base de MixSTATICO (González-Narváez et al., 2021)."),
    entrada = c(
      "Hoja en formato largo: una fila por individuo y ocasión, con una columna que indique la ocasión.",
      "Las mismas variables de X y de Y en todas las ocasiones; en cada ocasión X e Y describen a los mismos individuos (la misma fila).",
      "Los individuos pueden ser distintos en cada ocasión; si se repiten y se indica su columna, las trayectorias los unen.",
      "Al menos 2 ocasiones y 3 individuos por ocasión, sin datos faltantes."),
    no_usar = c(
      "Una sola ocasión: es una Co-inercia.",
      "Variables que cambian de una ocasión a otra: las tablas cruzadas deben tener el mismo tamaño.",
      "Datos mixtos (cualitativos y cuantitativos): para ellos se propuso MixSTATICO, que no está implementado aquí."),
    calculos = c(
      "<b>1. Preparación.</b> En tres vías importa con qué se transforma: sin transformar; centrar con la media de cada ocasión o con la global; o estandarizar. Las dos estandarizaciones de Bouroche (<code>withinpca()</code>) centran cada ocasión y dividen por la desviación de la ocasión (parcial) o por una sola desviación común, la de la tabla ya centrada por ocasión (total); la opción global usa la media y la desviación de todas las ocasiones juntas.",
      "<b>2. Co-estructura de cada ocasión.</b> \\[ Z_k = X_k^{\\top} D_k\\, Y_k \\qquad (p \\times q), \\] la tabla cruzada de la Co-inercia de la ocasión \\(k\\).",
      paste("<b>3. PTA de la secuencia</b> \\(Z_1,\\dots,Z_K\\).", FORMULAS_PTA[1]),
      FORMULAS_PTA[2],
      "<b>4. Compromiso.</b> La descomposición de \\(Z_{+}=\\sum_k\\alpha_kZ_k\\) da las coordenadas de las variables de X (filas) y de Y (columnas), ambas escaladas por los valores singulares, como en un HJ-Biplot de la tabla cruzada.",
      "<b>5. Intraestructura.</b> Los individuos de cada ocasión (filas de \\(X_k\\) y de \\(Y_k\\)) y las variables vistas desde cada ocasión se proyectan sobre los ejes del compromiso: son las trayectorias."),
    lectura = c(
      "<b>Interestructura</b>: cada ocasión es una flecha. Ángulo pequeño entre dos ocasiones: co-estructuras parecidas (RV alto). Una ocasión apartada tiene una relación X-Y distinta de las demás.",
      "<b>Pesos y cos²</b>: las ocasiones con más peso construyen el compromiso; las de cos² alto están bien representadas por él. El compromiso no describe bien a una ocasión con cos² bajo.",
      "<b>Compromiso</b>: variables de X (flechas) y de Y (puntos) en la misma dirección están asociadas en forma estable; en direcciones opuestas, inversamente.",
      "<b>Trayectorias</b>: muestran dónde queda cada individuo (o cada variable) en cada ocasión respecto a la estructura común; los saltos grandes señalan ocasiones en que se aparta de ella.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/ktabla.R</code>: <code>par_ktablas()</code> arma las dos series desde la hoja en formato largo y valida los datos.",
      "<code>R/preparar_ktabla.R</code>: <code>preparar_ktabla()</code> (<code>withinpca()</code> o <code>wca()</code> y <code>ktab.within()</code> de ade4).",
      "<code>R/calculo_statico.R</code>: <code>statico()</code> (<code>ktab.match2ktabs()</code> y <code>pta()</code> de ade4, los mismos pasos de <code>ade4::statico()</code> con el número de ejes elegido) y la lectura guiada.",
      "Validado con <code>ade4::statico()</code>, la base <code>meau</code> de Thioulouse (2011), la práctica del fitoplancton del módulo (primer valor propio = 56,928) y el cálculo algebraico directo del RV y del compromiso, en <code>tests/testthat/test-statico.R</code> y <code>test-validacion-modulo4.R</code>."),
    referencias = list(
      modulo = c(REF$abdi2012, REF$gonzalez2021, REF$thioulouse2011),
      original = c(REF$simier1999, REF$thioulouse2004))),

  # -------------------------------------------------------------- CoSTATIS ----
  costatis = list(
    titulo = "CoSTATIS",
    subtitulo = "Co-inercia de los compromisos de dos análisis K-tablas (Thioulouse, 2011)",
    resumen = list(
      para_que = "Relacionar la estructura estable de una serie de tablas X con la estructura estable de una serie de tablas Y medidas sobre los mismos individuos en varias ocasiones.",
      entrada = "Dos series de K tablas con los mismos individuos en todas las ocasiones y las mismas variables en cada serie.",
      no_usar = "Individuos que cambian de una ocasión a otra (usar STATICO) o una sola ocasión (usar Co-inercia).",
      lectura = "Se lee como una Co-inercia de los dos compromisos: flechas cortas, individuos con co-estructura fuerte; variables de X y de Y en la misma dirección, asociadas. Cada interestructura dice cuán estable es cada serie."),
    para_que = c(
      "CoSTATIS invierte el orden de STATICO: primero obtiene la parte estable de cada serie con un PTA (un compromiso de X y otro de Y) y después relaciona esos dos compromisos con una Co-inercia.",
      "Responde a cómo se relacionan las estructuras estables de X y de Y, mientras que STATICO responde a cuán estable es la relación entre X e Y. Thioulouse (2011) compara los dos enfoques con los mismos datos."),
    entrada = c(
      "Hoja en formato largo: una fila por individuo y ocasión, con una columna de ocasión y una de individuos.",
      "Los mismos individuos en todas las ocasiones (el aplicativo los ordena igual en cada una) y las mismas variables en cada serie.",
      "Al menos 2 ocasiones y 3 individuos, sin datos faltantes."),
    no_usar = c(
      "Individuos que no se repiten en todas las ocasiones: cada PTA necesita el cubo completo. En ese caso, STATICO.",
      "Series en las que el compromiso representa mal a varias ocasiones (cos² bajos): la Co-inercia de los compromisos describiría solo una parte de los datos."),
    calculos = c(
      "<b>1. Preparación</b>, con las mismas opciones de tres vías que en STATICO.",
      paste("<b>2. PTA de cada serie</b>, \\(X_1,\\dots,X_K\\) y \\(Y_1,\\dots,Y_K\\).", FORMULAS_PTA[1]),
      FORMULAS_PTA[2],
      "<b>3. Co-inercia de los compromisos.</b> Cada compromiso, \\(X_{+}\\) e \\(Y_{+}\\), entra a un ACP sin centrar y con las columnas normadas a varianza 1, como en <code>ade4::costatis()</code>. Con ellos: tabla cruzada \\(Z=Y_{+}^{\\top}DX_{+}\\), ejes de máxima covarianza y coeficiente RV entre los dos compromisos.",
      "<b>4. Ocasiones suplementarias.</b> Cada \\(X_k\\) e \\(Y_k\\) se proyecta sobre los ejes de co-inercia (coordenadas normadas): son las trayectorias.",
      "<b>5. Test de permutación</b> sobre la Co-inercia de los compromisos (H0: no hay co-estructura)."),
    lectura = c(
      "<b>Interestructura</b> de cada serie: como en STATICO, dice qué ocasiones se parecen y cuáles representa bien su compromiso.",
      "<b>Co-estructura</b>: cada individuo va de su posición según el compromiso de X a su posición según el de Y; flecha corta, co-estructura fuerte.",
      "<b>Variables</b>: las de X como flechas y las de Y como puntos; en la misma dirección, asociadas.",
      "<b>Trayectorias</b>: la posición de cada individuo en cada ocasión sobre los ejes de co-inercia.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/ktabla.R</code>: <code>par_ktablas(mismos_individuos = TRUE)</code> comprueba que todas las ocasiones tengan los mismos individuos y los ordena.",
      "<code>R/calculo_costatis.R</code>: <code>costatis()</code> (<code>pta()</code>, <code>dudi.pca()</code>, <code>coinertia()</code> y <code>randtest()</code> de ade4, los mismos pasos de <code>ade4::costatis()</code> con el número de ejes elegido).",
      "Validado con <code>ade4::costatis()</code>, la base <code>meau</code> (RV = 0,8205), la práctica del fitoplancton del módulo (RV = 0,5375) y el cálculo algebraico directo de los compromisos, en <code>tests/testthat/test-costatis.R</code> y <code>test-validacion-modulo4.R</code>."),
    referencias = list(
      modulo = c(REF$abdi2012, REF$thioulouse2011),
      original = c(REF$doledec1994, REF$thioulouse2004))),

  # ------------------------------------------------------------ HJ Dinámico ----
  hj_dinamico = list(
    titulo = "HJ Dinámico",
    subtitulo = "Biplot dinámico: trayectorias sobre el HJ-Biplot de una ocasión de referencia (Egido, 2015)",
    resumen = list(
      para_que = "Seguir la evolución de los mismos individuos y variables a lo largo de varias ocasiones (años, momentos) sobre un mapa fijo: el biplot de una ocasión de referencia.",
      entrada = "Hoja en formato largo: una columna de individuos, una de ocasión y una por variable; las mismas variables en todas las ocasiones.",
      no_usar = "Variables distintas en cada ocasión, una sola ocasión o datos faltantes.",
      lectura = "Puntos y flechas con nombre: la referencia. Estelas punteadas: dónde queda cada individuo, y hacia dónde apunta cada variable, en cada ocasión. De las variables solo se dibujan las ocasiones en que se ajustan al plano."),
    para_que = c(
      "El Biplot dinámico (Egido, 2015; Egido y Galindo, 2015) representa una serie de tablas con los mismos individuos y las mismas variables medidas en momentos distintos. Se elige una ocasión de referencia, se calcula su biplot y las demás ocasiones se proyectan sobre él como elementos suplementarios.",
      "Como el mapa no cambia, las diferencias entre ocasiones se leen como desplazamientos: la estela de un individuo muestra hacia qué variables se mueve y la de una variable muestra cómo cambia su relación con los individuos. La elección de la referencia depende del propósito del estudio; en la aplicación de la tesis es el último año disponible."),
    entrada = c(
      "Hoja en formato largo: una fila por individuo y ocasión, con una columna que identifique al individuo y otra a la ocasión.",
      "Las mismas variables en todas las ocasiones. Los individuos se emparejan por su nombre, no por el orden de las filas.",
      "El cubo debe estar completo: todos los individuos, con todas las variables, en todas las ocasiones. Si hay datos faltantes, hay que completarlos o eliminarlos antes del análisis, como se hace en la aplicación de la tesis (Egido, 2015, cap. 5)."),
    no_usar = c(
      "Una sola ocasión: es un HJ-Biplot.",
      "Variables que cambian de una ocasión a otra: las ocasiones se proyectan con los marcadores de las variables de la referencia.",
      "Individuos distintos en cada ocasión sin ninguno en común con la referencia: las flechas de esas ocasiones no se pueden colocar."),
    calculos = c(
      "<b>1. Cubo.</b> La hoja larga se ordena como un cubo individuos × variables × ocasiones.",
      "<b>2. Biplot de referencia.</b> La tabla de la ocasión de referencia \\(X_r\\) se centra con su media y, si se elige, se divide por su desviación típica. Su descomposición en valores singulares \\[ X_r = U D V^{\\top} \\] da los marcadores. En el HJ-Biplot (Galindo-Villardón, 1986), \\(J = UD\\) para los individuos y \\(H = VD\\) para las variables; en GH, \\(G = U\\) y \\(H = VD\\); en JK, \\(J = UD\\) y \\(K = V\\).",
      "<b>3. Individuos de cada ocasión.</b> Cada ocasión se centra (y estandariza) con la media (y la desviación) de la referencia. Cada individuo \\(x\\) se coloca por mínimos cuadrados sobre los marcadores de las variables: \\[ \\hat{\\beta} = (H^{\\top}H)^{-1}H^{\\top}x. \\]",
      "<b>4. Variables de cada ocasión.</b> Cada variable \\(y\\) (sus valores en todos los individuos) se coloca sobre los marcadores de los individuos: \\[ \\hat{\\gamma} = (J^{\\top}J)^{-1}J^{\\top}y. \\]",
      "<b>5. Redimensionamiento.</b> En el HJ-Biplot las dos regresiones devuelven \\(U\\) y \\(V\\); se multiplican por \\(D\\) para que la propia referencia caiga sobre sus marcadores \\(J\\) y \\(H\\) (Egido, 2015, sec. 2.3.4, Tabla 2-1). En GH y JK no hace falta. Las regresiones usan todos los ejes; como son ortogonales, las coordenadas del plano son las mismas que con solo esos dos ejes.",
      "<b>6. Bondad de ajuste.</b> Para cada variable y ocasión se ajusta la regresión, con intercepto, de la variable sobre las coordenadas de los individuos de la referencia en los dos ejes del plano. El intercepto equivale a centrar la variable con su propia media (Egido, 2015, sec. 2.4). \\(R^2\\) mide la calidad de la flecha y \\[ F = \\frac{R^2/2}{(1-R^2)/(n-3)} \\sim F_{2,\\,n-3} \\] da el p-valor. Con p mayor o igual que el nivel elegido, la posición de la flecha en esa ocasión no es fiable: la app la oculta, como dynBiplotGUI, o la atenúa."),
    lectura = c(
      "<b>Referencia</b>: puntos y flechas con nombre. Se lee como un HJ-Biplot: puntos cercanos, individuos parecidos; ángulo pequeño entre flechas, variables relacionadas; un punto hacia donde apunta una flecha tiene valores altos en esa variable.",
      "<b>Estelas de los individuos</b>: cada punto pequeño es el individuo en una ocasión, con su etiqueta. La estela muestra hacia qué variables se desplaza respecto a la referencia.",
      "<b>Estelas de las variables</b>: la punta de la flecha en cada ocasión. Si se desplaza, la variable cambió su relación con los individuos.",
      "<b>Bondad de ajuste</b>: en la pestaña Tablas, el R², la F y el p-valor de cada variable en cada ocasión. Una variable con p alto en todas las ocasiones no está bien representada en el plano: conviene mirar otro plano.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/calculo_hj_dinamico.R</code>: las funciones del método, <code>hjdinam_armar_cubo()</code>, <code>hjdinam_referencia()</code>, <code>hjdinam_proyectar_individuos()</code>, <code>hjdinam_proyectar_variables()</code>, <code>hjdinam_bondad_variables()</code>, <code>hjdinam_cubo_a_largo()</code> y <code>hjdinam_grafico()</code>.",
      "<code>R/mod_hj_dinamico.R</code>: <code>calcular_hj_dinamico()</code> (las reúne en el resultado común), la pantalla, la lectura guiada y la Sintaxis R.",
      "Validado con los datos de energía eléctrica de la tesis (cap. 3; <code>prodelec</code> de dynBiplotGUI), con 2010 de referencia: inercia 38,27 / 33,39 / 23,83 / 4,50 % y los R² y F de las Tablas 3-11 y 3-12, en <code>tests/testthat/test-hj-dinamico.R</code>. El gráfico coincide con el de dynBiplotGUI."),
    referencias = list(
      modulo = c(REF$egido2015, REF$egido2015b, REF$egido2020),
      original = c(REF$galindo1986))),

  # ------------------------------------------------------------ Meta-Biplot ----
  metabiplot = list(
    titulo = "Meta-Biplot",
    subtitulo = "Comparación e integración de los subespacios de varios biplots (Martín-Rodríguez, Galindo-Villardón y Vicente-Villardón, 2002)",
    resumen = list(
      para_que = "Comparar los biplots de varias ocasiones (años, momentos) y saber si comparten la misma estructura: un subespacio consenso, índices de similitud y de variabilidad, y las trayectorias de individuos y variables sobre ese mapa común.",
      entrada = "Hoja en formato largo: una columna de individuos, una de ocasión y una por variable; las mismas variables en todas las ocasiones (comparando individuos, también los mismos individuos), sin celdas vacías.",
      no_usar = "Con una sola ocasión: no hay nada que comparar. Con celdas vacías: un individuo presente en una ocasión debe tener todos sus valores (sí puede faltar entero en alguna ocasión). Cuando interesa saber si todos subieron o bajaron a la vez (por ejemplo, si en todas las comunidades crecieron las renovables): eso no se ve, porque cada ocasión se centra con su propia media; para eso está el HJ Dinámico.",
      lectura = "Flechas: los elementos comparados en el subespacio consenso. Trayectorias: dónde queda cada individuo (y cada variable) en cada ocasión. Similitud global cercana a 1: todas las ocasiones tienen casi el mismo plano."),
    para_que = c(
      "Dos conjuntos de marcadores de aspecto distinto pueden generar el mismo subespacio. Por eso el Meta-Biplot no compara los marcadores sino los <b>subespacios</b> que generan los biplots de cada ocasión, siguiendo a Krzanowski (1979) en componentes principales.",
      "Busca el subespacio consenso de dimensión \\(k\\) que más se parece a los de todas las ocasiones, mide cuánto se parece cada ocasión a él (similitud) y cuánta información de cada ocasión recoge (variabilidad). Sobre el consenso se siguen los individuos y las variables de una ocasión a otra (sus trayectorias).",
      "Como cada ocasión se transforma con su propia media, el Meta-Biplot compara estructuras: un cambio de nivel común a todos los individuos no se ve. Para eso está el HJ Dinámico, con una ocasión de referencia."),
    entrada = c(
      "Hoja en formato largo: una fila por individuo y ocasión, con una columna que identifique al individuo y otra a la ocasión.",
      "Comparando variables (el caso del artículo), las mismas variables en todas las ocasiones; los individuos pueden cambiar o faltar en alguna. Si no están todos en todas las ocasiones, no se dibujan trayectorias de individuos, solo sus puntos de cada ocasión. Comparando individuos, los mismos individuos en todas las ocasiones.",
      "No se aceptan celdas vacías (un individuo presente en una ocasión al que le falta un valor): hay que completarlas o eliminar esas filas."),
    no_usar = c(
      "Una sola ocasión: es un biplot.",
      "Un \\(k\\) igual al número de variables comparando variables: todos los subespacios son el espacio completo y la similitud vale 1 siempre.",
      "Cuando la pregunta es hacia dónde se mueve todo el conjunto (cambio de nivel): cada ocasión se centra con su propia media."),
    calculos = c(
      "<b>1. Plano de cada ocasión.</b> Cada tabla \\(X_t\\) se centra (y, si se elige, se escala) con su propia media y desviación, y se descompone: \\(X_t = U_t D_t V_t^{\\top}\\). Se guardan los \\(k\\) primeros ejes.",
      "<b>2. Subespacio consenso.</b> Comparando variables con JK, \\(G = \\sum_t V_t V_t^{\\top}\\); con GH, los marcadores de las variables llevan \\(D\\) y \\(H = \\sum_t V_t D_t^{2} V_t^{\\top}\\) (Teorema 3). Comparando individuos es igual con \\(U_t\\): sin \\(D\\) con GH y con \\(D\\) con JK. Los ejes comunes \\(b_1, \\dots, b_k\\) son los \\(k\\) primeros vectores propios.",
      "<b>3. Similitud (índices i-vi).</b> Cada eje común se proyecta sobre el plano de cada ocasión, sin su \\(D\\) (Tabla 1: \\(c = V_2 V_2^{\\top} e\\)): \\[ c_{tj} = \\cos^{2}\\theta_{tj} = b_j^{\\top} V_t V_t^{\\top} b_j \\] Estos valores forman la matriz \\(C\\). Ángulo (i): \\(\\theta_{tj}\\); similitud de cada eje (iv): promedio de su columna; similitud global (iii): promedio de \\(C\\), que con JK es \\(\\sum_{j\\le k}\\lambda_j/(g\\,k)\\).",
      "<b>4. Variabilidad (índices vii-ix).</b> Proporción de la variabilidad de cada ocasión que recoge cada eje común: \\(b_j^{\\top} X_t^{\\top} X_t b_j / \\mathrm{traza}(X_t^{\\top} X_t)\\); la suma sobre los ejes da la del plano común, que se compara con la del plano propio de la ocasión.",
      "<b>5. Contribuciones (índice x).</b> Con las tablas de todas las ocasiones apiladas, \\(X^{*} = X B\\); la contribución del eje a cada variable es el cuadrado de su correlación con él (por mil)."),
    lectura = c(
      "<b>Flechas</b>: los elementos comparados en el subespacio consenso (variables, comparando variables). Ángulo pequeño entre ellas: se comportan parecido en el conjunto de ocasiones.",
      "<b>Trayectorias de los individuos</b>: un punto por ocasión unido en orden. Una trayectoria corta indica un individuo estable; una que va y vuelve, un comportamiento que alterna.",
      "<b>Trayectorias de las variables</b>: la parte de cada ocasión en la flecha del consenso.",
      "<b>Tablas</b>: matriz \\(C\\) y ángulos (qué ocasión se aparta del consenso y en qué eje), similitud global, variabilidad de cada ocasión en el plano común frente al propio, y contribuciones.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/calculo_metabiplot.R</code>: las funciones del método, <code>metabi_armar_cubo()</code>, <code>metabi_planos()</code>, <code>metabi_consenso()</code>, <code>metabi_similitud()</code>, <code>metabi_variabilidad()</code>, <code>metabi_trayectorias()</code> y <code>metabi_grafico()</code>.",
      "<code>R/mod_metabiplot.R</code>: <code>calcular_metabiplot()</code> (las reúne en el resultado común), la pantalla, la lectura guiada y la Sintaxis R.",
      "Validado con MultBiplot (Vicente-Villardón) en los datos de energía eléctrica (<code>prodelec</code>), comparando variables con JK, estandarizando cada año y \\(k = 2\\): valores propios del consenso 4,9948 y 4,7738, similitud global 0,9769 y variabilidad acumulada del plano común 79,1 / 78,1 / 81,1 / 74,2 / 69,2 %."),
    referencias = list(
      modulo = c(REF$martin2002),
      original = c(REF$krzanowski1979))),

  # ------------------------------------------------------- STATIS Canónico ----
  statis_canonico = list(
    titulo = "STATIS Canónico",
    subtitulo = "STATIS con la métrica de Mahalanobis entre las medias de grupos definidos a priori (Vallejo-Arboleda, Vicente-Villardón y Galindo-Villardón, 2007)",
    resumen = list(
      para_que = "Saber si las diferencias entre grupos definidos a priori (tratamientos, regiones) se mantienen en varias tablas, ocasiones o bloques de variables, y qué variables las producen.",
      entrada = "Una columna de grupos y varias tablas: una por ocasión (formato largo) o bloques de variables de una sola hoja. Los mismos grupos, con el mismo tamaño, en todas las tablas.",
      no_usar = "Sin grupos a priori (usa STATIS). Con tablas en las que no hay más individuos que grupos + variables: la covarianza dentro de los grupos no se puede invertir.",
      lectura = "Flechas: medias de compromiso de los grupos. Puntos unidos: cada variable en cada tabla. La proyección de una variable sobre la flecha de un grupo aproxima el efecto del grupo en esa variable."),
    para_que = c(
      "Con individuos clasificados en grupos y medidos en varias ocasiones, un MANOVA o un análisis canónico por ocasión no muestra la evolución en el tiempo, y STATIS sobre los datos brutos confunde la variabilidad entre grupos con la de dentro de los grupos.",
      "El STATIS Canónico aplica las tres etapas de STATIS (interestructura, compromiso e intraestructura) a las distancias de <b>Mahalanobis</b> entre las medias de los grupos: busca la dirección de máxima discriminación común a todas las tablas.",
      "Su aporte es un <b>biplot</b> sobre ese sistema de referencia común: las medias de compromiso de los grupos y la trayectoria de cada variable a lo largo de las tablas, de mejor calidad que las trayectorias clásicas de STATIS."),
    entrada = c(
      "Una columna con el grupo de cada individuo (definido antes del análisis) y las tablas de una de estas dos formas:",
      "<b>Una tabla por ocasión</b>: hoja en formato largo, una fila por individuo y ocasión, con columna de ocasión. Los individuos pueden cambiar entre ocasiones.",
      "<b>Bloques de variables</b>: una sola hoja, una fila por individuo, y varios bloques de columnas. El método vale con tablas de variables distintas (sección 1 del artículo).",
      "Los mismos grupos en todas las tablas y con el mismo número de individuos (la métrica \\(D\\) es común). En cada tabla, más individuos que grupos + variables."),
    no_usar = c(
      "Sin grupos a priori: usa STATIS o STATIS DUAL.",
      "Con 2 grupos: solo hay una dirección de discriminación y no se puede dibujar un plano. Con 3 grupos el plano recoge toda la información (\\(G - 1 = 2\\) ejes).",
      "Con variables redundantes o constantes dentro de los grupos: la covarianza dentro de los grupos no se puede invertir."),
    calculos = c(
      "<b>1. Estudio de cada tabla.</b> Con la tabla centrada \\(X_k\\), las medias de los grupos \\(\\bar X_k\\) (\\(G \\times J_k\\)), la métrica \\(D = \\mathrm{diag}(I_1, \\dots, I_G)\\) y la covarianza dentro de los grupos \\[ S_k = \\frac{X_k^{\\top}X_k - \\bar X_k^{\\top} D \\bar X_k}{I - G}, \\] el objeto de la tabla es \\(W_k = \\bar X_k S_k^{-1} \\bar X_k^{\\top}\\): los productos escalares de Mahalanobis entre las medias.",
      "<b>2. Interestructura.</b> \\(\\langle W_k | W_{k'} \\rangle = \\mathrm{tr}(D W_k D W_{k'})\\). Con los estudios normalizados es el coeficiente RV. Las tablas se representan con \\(E = L\\,\\Gamma^{1/2}\\), de \\(S^W = L \\Gamma L^{\\top}\\).",
      "<b>3. Compromiso.</b> \\(W_c = \\sum_k \\alpha_k W_k\\), con \\(\\alpha_k = \\frac{1}{\\sqrt{\\gamma_1}} \\left( \\sum_{\\tau} \\sqrt{s_{\\tau\\tau}} \\right) l_{k1}\\). De \\(D^{1/2} W_c D^{1/2} = P \\Delta P^{\\top}\\) salen las medias de compromiso \\(A^c = D^{-1/2} P \\Delta^{1/2}\\) (ec. 3).",
      "<b>4. Biplot.</b> Los marcadores de las variables de la tabla \\(k\\) son \\(\\tilde B_k = \\bar X_k^{\\top} D^{1/2} P \\Delta^{-1/2}\\), de modo que \\(\\bar X_k = A^c \\tilde B_k^{\\top}\\) (ec. 5). Es un biplot RMP: conserva las distancias de Mahalanobis entre las medias.",
      "<b>5. Calidades.</b> De cada media de compromiso: su cos² con el plano (tabla 1 del artículo). De cada variable, en cada tabla y en todas: la parte de su suma de cuadrados (con la métrica \\(D\\)) que recoge el plano (tablas 3 y 4).",
      "<b>6. Trayectorias clásicas de los grupos</b> (ec. 4): \\(W_k D U \\Delta^{-1/2}\\), con \\(U = D^{-1/2} P\\). En la app se multiplican por \\(\\sum \\alpha\\) para que el compromiso sea su baricentro con pesos \\(\\alpha / \\sum \\alpha\\), como en el STATIS de la app. El artículo imprime \\(\\Delta^{1/2}\\); el exponente solo cambia la escala de cada eje y no la calidad (cos²)."),
    lectura = c(
      "<b>Interestructura</b>: tablas con flechas largas y juntas comparten la misma estructura de diferencias entre grupos; los pesos dicen cuánto aporta cada tabla al compromiso.",
      "<b>Medias de compromiso</b>: la distancia entre dos grupos aproxima su distancia de Mahalanobis común; grupos cerca del origen apenas se distinguen.",
      "<b>Biplot</b>: la proyección del punto de una variable en una tabla sobre la flecha de un grupo aproxima el efecto de ese grupo en esa variable. Una trayectoria con los puntos juntos indica que la diferencia entre grupos en esa variable es estable; puntos alejados, que cambia entre tablas.",
      "Las variables se dibujan multiplicadas por una constante (se indica en el subtítulo) para verlas a la escala de los grupos; la lectura no cambia.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/calculo_statis_canonico.R</code>: <code>motor_statis_canonico()</code>, <code>statis_canonico()</code> (formato largo), <code>statis_canonico_bloques()</code> (bloques de variables), las calidades, la lectura guiada y <code>grafico_biplot_canonico()</code>.",
      "<code>R/mod_statis_canonico.R</code>: la pantalla y la Sintaxis R.",
      "Base de ejemplo aportada por Marlon: cacao de pequeños productores en 19 provincias de Ecuador (2023), con las regiones como grupos y tres bloques de indicadores (tamaño, aprovechamiento y resultados).",
      "Comprobado en <code>tests/testthat/test-statis-canonico.R</code>: con tablas idénticas el compromiso es el análisis canónico de poblaciones (los valores propios son proporcionales a los de \\(S^{-1}B\\), como <code>MASS::lda</code>) y las distancias entre las medias de compromiso son proporcionales a las de Mahalanobis; se cumplen \\(\\bar X_k = A^c \\tilde B_k^{\\top}\\) y el baricentro."),
    referencias = list(
      modulo = c(REF$vallejo2007),
      original = c(REF$lavit1994, REF$gabriel1995, REF$rfd2024))),

  # ------------------------------------------------- STATIS DUAL Canónico ----
  statis_dual_canonico = list(
    titulo = "STATIS DUAL Canónico",
    subtitulo = "Versión dual del STATIS Canónico: un sistema de referencia canónico común a varias ocasiones y las trayectorias de las medias de los grupos (Vallejo, Vicente, Galindo et al., 2008)",
    resumen = list(
      para_que = "Ver si la forma en que las variables separan a unos grupos definidos a priori se mantiene en varias ocasiones, y cómo se mueve cada grupo de una ocasión a otra.",
      entrada = "Formato largo: una fila por individuo y ocasión, con columna de ocasión y columna de grupos. Las mismas variables en todas las ocasiones y el mismo número de individuos por grupo.",
      no_usar = "Sin grupos a priori (usa STATIS DUAL). Con variables distintas en cada ocasión (usa STATIS Canónico). Con variables redundantes: la covarianza dentro de los grupos no se puede invertir.",
      lectura = "Flechas: variables compromiso. Puntos unidos: la trayectoria de la media de cada grupo; su proyección sobre una flecha aproxima el valor de esa variable en ese grupo y esa ocasión."),
    para_que = c(
      "En un diseño de medidas repetidas con grupos (tratamientos, regiones) interesa saber qué variables separan a los grupos, si esa separación tiene una estructura común en todas las ocasiones y cómo cambia cada grupo con el tiempo.",
      "El STATIS DUAL Canónico tiene la estructura del STATIS-ACT dual (Lavit, 1988): compara las ocasiones por la covariación <b>entre</b> grupos de las variables, \\(R_k = \\bar X_k^{\\top} D \\bar X_k\\), medida con la métrica de la covarianza común <b>dentro</b> de los grupos. Busca las combinaciones de variables que maximizan la dispersión entre grupos relativa a la de dentro, comunes a todas las ocasiones.",
      "Su aporte es un <b>biplot</b> sobre ese sistema común: las variables compromiso como flechas y la trayectoria de la media de cada grupo a lo largo de las ocasiones."),
    entrada = c(
      "Una hoja en formato largo: una fila por individuo y ocasión, una columna de ocasión y una columna con el grupo de cada individuo (definido antes del análisis).",
      "Las <b>mismas variables</b> en todas las ocasiones. Los individuos pueden cambiar, pero cada grupo debe tener el mismo número de individuos en todas (la métrica \\(D\\) es común).",
      "Se supone que la covarianza dentro de los grupos es homogénea entre ocasiones: por eso se estima una sola, \\(S\\), con la media o con el consenso STATIS-ACT."),
    no_usar = c(
      "Sin grupos a priori: usa STATIS DUAL.",
      "Con variables distintas en cada ocasión o con bloques de variables: usa STATIS Canónico.",
      "Con variables redundantes (por ejemplo, rendimiento = producción / superficie sin logaritmos) o constantes dentro de los grupos: \\(S\\) no se puede invertir o queda mal condicionada.",
      "Si las ocasiones vienen de fuentes no comparables, las trayectorias no muestran un cambio real: muestran la diferencia entre fuentes."),
    calculos = c(
      "<b>1. Estudio de cada ocasión.</b> Con la tabla centrada \\(X_k\\), las medias de los grupos \\(\\bar X_k\\) (\\(G \\times J\\)), \\(D = \\mathrm{diag}(I_1, \\dots, I_G)\\) y \\(S_k = \\frac{X_k^{\\top}X_k - \\bar X_k^{\\top} D \\bar X_k}{I - G}\\), el objeto es \\(R_k = \\bar X_k^{\\top} D \\bar X_k\\) y la métrica de los grupos es \\(M_f = S^{-1}\\), con \\(S = \\frac{1}{K}\\sum_k S_k\\) o el consenso STATIS-ACT de las \\(S_k\\) (producto \\(\\mathrm{tr}(S_k S_{k'})\\); en la app sus pesos suman 1).",
      "<b>2. Interestructura.</b> \\(\\langle R_k | R_{k'} \\rangle = \\mathrm{tr}(M_f R_k M_f R_{k'})\\); con los objetos normalizados es el RV (ec. 1). \\(S^R = L \\Gamma L^{\\top}\\) y \\(E = L\\,\\Gamma^{1/2}\\).",
      "<b>3. Compromiso.</b> \\(R_c = \\sum_k \\alpha_k R_k\\), \\(\\alpha_k = \\frac{1}{\\sqrt{\\gamma_1}} \\left(\\sum_\\tau \\sqrt{s_{\\tau\\tau}}\\right) l_{k1}\\) (ec. 2-3). De \\(M_f^{1/2} R_c M_f^{1/2} = Q \\Lambda Q^{\\top}\\) (ec. 4) salen las variables compromiso \\(B^c = M_f^{-1/2} Q \\Lambda^{1/2}\\) (ec. 6) y los coeficientes canónicos \\(M_f^{1/2} Q\\). Hay hasta \\(\\min(J, K(G-1))\\) ejes, no solo \\(G - 1\\).",
      "<b>4. Biplot.</b> Con \\(\\tilde X = [\\sqrt{\\alpha_k} D^{1/2} \\bar X_k]\\) apiladas, \\(R_c = \\tilde X^{\\top} \\tilde X\\) (ec. 9) y \\(\\bar X_k = A_k (B^c)^{\\top}\\) (ec. 10), con \\(A_k = \\bar X_k M_f^{1/2} Q \\Lambda^{-1/2}\\): las medias de los grupos en la ocasión \\(k\\). Con objetos normalizados, \\(\\bar X_k\\) se divide por \\(\\lVert R_k \\rVert^{1/2}\\).",
      "<b>5. Trayectorias clásicas de las variables</b> (ec. 7): \\(R_k M_f V \\Lambda^{-1/2}\\), con \\(V = M_f^{-1/2} Q\\). En la app se multiplican por \\(\\sum \\alpha\\) para que \\(B^c\\) sea su baricentro con pesos \\(\\alpha / \\sum \\alpha\\). El artículo advierte que suelen tener baja calidad.",
      "<b>6. Calidades</b> (tablas 3 a 5 del artículo): cos² de cada variable compromiso, de la media de cada grupo en cada ocasión y de la trayectoria completa de cada grupo; la parte de cada ocasión que recoge el plano y la global, \\(\\sum_{s \\le 2} \\lambda_s / \\sum_s \\lambda_s\\)."),
    lectura = c(
      "<b>Interestructura</b>: ocasiones con flechas largas y juntas comparten la misma estructura de covariación entre los grupos; los pesos dicen cuánto aporta cada ocasión al compromiso.",
      "<b>Variables compromiso</b>: las flechas largas son las variables que más separan a los grupos en el conjunto de las ocasiones; el ángulo entre dos flechas indica si separan en el mismo sentido.",
      "<b>Biplot</b>: la proyección de la media de un grupo en una ocasión sobre la flecha de una variable aproxima su valor. Una trayectoria que avanza en la dirección de una variable indica que esa variable explica el cambio del grupo; una trayectoria corta, que apenas cambió.",
      "Las medias se dibujan multiplicadas por una constante (se indica en el subtítulo) para verlas a la escala de las variables; la lectura no cambia.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/calculo_statis_dual_canonico.R</code>: <code>motor_statis_dual_canonico()</code>, <code>statis_dual_canonico()</code>, las calidades, la lectura guiada y <code>grafico_biplot_dual_canonico()</code>.",
      "<code>R/mod_statis_dual_canonico.R</code>: la pantalla y la Sintaxis R.",
      "Base de ejemplo aportada por Marlon: cacao en las mismas 19 provincias de Ecuador en 2023 y 2024, con las regiones como grupos. Las fuentes de los dos años no están homologadas: sirve para aprender el método, no para concluir sobre la evolución de la producción.",
      "Comprobado en <code>tests/testthat/test-statis-dual-canonico.R</code>: con ocasiones iguales es el análisis canónico de poblaciones (como <code>MASS::lda</code>); se cumplen las ecuaciones 7, 9 y 10; la escala de las variables no cambia la parte canónica; y en la base de cacao coincide con el script de Marlon (RV, inercias y variables compromiso)."),
    referencias = list(
      modulo = c(REF$vallejo2008),
      original = c(REF$vallejo2007, REF$lavit1988, REF$escoufier1973, REF$gabriel1995, REF$rfd2024, REF$mag2025))),

  # ---------------------------------------------------- DUAL Neutrosófico ----
  statis_dual_neutro = list(
    titulo = "DUAL Neutrosófico",
    subtitulo = "STATIS DUAL sobre puntuaciones neutrosóficas (Lavit, 1988; Bustos-Chiliquinga et al., 2026)",
    resumen = list(
      para_que = "Encontrar la estructura común de relaciones entre variables a lo largo de varias ocasiones cuando cada dato es una terna neutrosófica (verdad, indeterminación, falsedad), y ver qué ocasiones se apartan de ella.",
      entrada = "Formato largo con una columna de ocasión. Las mismas variables en todas las ocasiones, cada una con sus columnas _T, _I y _F (o respuestas que se recodifican). Los individuos pueden cambiar entre ocasiones.",
      no_usar = "Variables distintas en cada ocasión, una sola ocasión, o ternas construidas con datos de otras ocasiones (por ejemplo, una volatilidad que usa el año anterior y el siguiente).",
      lectura = "Interestructura: ocasiones con flechas cercanas tienen relaciones entre variables parecidas. Círculo: variables bien representadas con ángulo pequeño se relacionan directamente en el conjunto de las ocasiones. Trayectorias: cómo se ve cada variable desde cada ocasión."),
    para_que = c(
      "El STATIS DUAL compara K tablas que tienen <b>las mismas variables</b> medidas sobre individuos que pueden ser otros en cada ocasión. En lugar de comparar individuos, compara las <b>matrices de relaciones entre variables</b> de cada ocasión y busca su compromiso: la estructura de relaciones que comparten.",
      "En la versión neutrosófica, cada dato es una terna \\((T, I, F)\\) de la lógica neutrosófica de Smarandache: grados de verdad, indeterminación y falsedad entre 0 y 1, que no tienen por qué sumar 1. Como el STATIS no está definido para ternas, cada una se convierte en un número con una función de puntuación (deneutrosificación) y el STATIS DUAL se aplica a la K-tabla de puntuaciones, como proponen Bustos-Chiliquinga et al. (2026). Es el mismo enfoque pragmático del HJ neutrosófico."),
    entrada = c(
      "Hoja en formato largo: una fila por individuo y ocasión, con una columna que indique la ocasión.",
      "Para cada variable, tres columnas <code>nombre_T</code>, <code>nombre_I</code> y <code>nombre_F</code> con valores entre 0 y 1; o preguntas de encuesta que se recodifican a T, I y F con una regla justificada.",
      "Las mismas variables en todas las ocasiones; los individuos pueden coincidir o no.",
      "Al menos 2 ocasiones y 3 individuos por ocasión. Con la estandarización parcial, ninguna puntuación puede ser constante dentro de una ocasión."),
    no_usar = c(
      "Variables que cambian entre ocasiones: usar STATIS (mismos individuos) u otro método.",
      "Ternas en las que T, I o F de una ocasión se calcularon con datos de otras ocasiones: las tablas dejan de ser independientes y el RV entre ocasiones vecinas sube de forma artificial.",
      "Indeterminación que en realidad es un dato faltante: un faltante no equivale a I = 1; esas filas se excluyen."),
    calculos = c(
      "<b>1. Puntuación.</b> \\[ S_{ijk}=w_T\\,T_{ijk}+w_I\\,(1-I_{ijk})+w_F\\,(1-F_{ijk}),\\qquad w_T+w_I+w_F=1. \\] Al centrar cada ocasión, la constante desaparece y \\(S\\) equivale a \\(w_T T - w_I I - w_F F\\); con pesos iguales es la puntuación \\(T-I-F\\) del HJ neutrosófico. Si en los datos \\(F=1-T\\), entonces \\(S=(w_T+w_F)\\,T+w_I(1-I)\\): la falsedad no aporta nada propio y solo importa la razón \\(w_I/(w_T+w_F)\\). La app lo avisa.",
      "<b>2. Preparación y matrices entre variables.</b> Cada ocasión se prepara (por defecto, estandarización parcial) y da \\[ W_k = X_k^{\\top} D_k X_k \\qquad (p\\times p), \\] con \\(D_k\\) los pesos de sus individuos (\\(1/n_k\\)). Con la parcial, \\(W_k\\) es la matriz de correlaciones de la ocasión. Cada \\(W_k\\) se normaliza a norma 1, como en <code>ade4::statis()</code> y en Abdi et al. (2012).",
      "<b>3. Interestructura.</b> \\[ RV_{kl}=\\frac{\\operatorname{tr}(W_kW_l)}{\\sqrt{\\operatorname{tr}(W_k^2)\\operatorname{tr}(W_l^2)}}. \\] Los pesos \\(\\alpha_k\\) son el primer vector propio de la matriz RV (todos del mismo signo, por Perron-Frobenius). La calidad con que el compromiso representa a cada ocasión es su \\(\\cos^2\\).",
      "<b>4. Compromiso.</b> \\(W_{+}=\\sum_k\\alpha_kW_k=U\\Lambda U^{\\top}\\). Las coordenadas de las variables son \\(G=U\\Lambda^{1/2}\\). Para el <b>círculo de correlaciones</b> cada variable se lleva a longitud total 1: \\(g_{jd}/\\sqrt{(W_{+})_{jj}}\\), que es el coseno del ángulo entre la variable y el eje. En el plano, el largo de la flecha es la raíz de su calidad.",
      "<b>5. Calidad y contribución.</b> Calidad de la variable \\(j\\) en el eje \\(d\\): \\(g_{jd}^2/(W_{+})_{jj}\\), sobre la inercia <b>total</b> de la variable (no solo la de los ejes conservados). Contribución: \\(g_{jd}^2/\\lambda_d\\). Ambas en por mil.",
      "<b>6. Trayectorias.</b> Las variables vistas desde cada ocasión, \\(P_k=s\\,W_kU\\Lambda^{-1/2}\\) con \\(s=\\sum_k\\alpha_k\\), tienen como baricentro (pesos que suman 1) al compromiso; la app lo comprueba en cada cálculo. Los individuos de cada ocasión se proyectan como en <code>ade4</code> (<code>C.Co</code>).",
      "<b>7. Comparación con T solo.</b> El mismo STATIS DUAL se repite con la verdad sola. La correlación entre las matrices RV, la de Spearman entre los pesos y la correlación de Procrustes entre las configuraciones de variables (Peres-Neto y Jackson, 2001) dicen cuánto cambian la estructura la indeterminación y la falsedad."),
    lectura = c(
      "<b>Interestructura</b>: cada ocasión es una flecha. Ángulo pequeño: relaciones entre variables parecidas (RV alto). Una ocasión apartada tiene otra estructura de relaciones.",
      "<b>Pesos y cos²</b>: las ocasiones con más peso construyen el compromiso; con cos² bajo, el compromiso no las describe bien.",
      "<b>Círculo de correlaciones</b>: solo se interpretan los ángulos entre flechas que llegan cerca del círculo (calidad alta). Ángulo pequeño: relación directa; cerca de 180°: inversa; cerca de 90°: sin relación lineal.",
      "<b>Trayectorias</b>: una variable cuyas posiciones cambian mucho de una ocasión a otra no mantiene sus relaciones con las demás.",
      "<b>Indeterminación</b>: el mapa muestra en qué variables y ocasiones la información es más incierta. La indeterminación entra en la puntuación, pero no hace que una observación pese menos.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/calculo_statis_dual_neutro.R</code>: <code>puntuacion_neutrosofica()</code>, <code>ternas_ktabla()</code> (lee las ternas como el HJ neutrosófico), <code>statis_dual()</code>, <code>statis_dual_neutro()</code> y la lectura guiada. Motor: <code>preparar_ktabla()</code> y <code>statis()</code> de ade4.",
      "<code>R/grafico_ktabla.R</code>: <code>grafico_circulo()</code> y <code>grafico_indeterminacion()</code>, además de los gráficos comunes de interestructura, pesos y trayectorias.",
      "Validado con <code>ade4::statis(ktab.within(withinpca(...)))</code> en los ríos del Doubs (<code>jv73</code>, 65,29 / 14,38 / 8,36 % con la estandarización total), con ternas T = dato, I = 0, F = 1 − T (da el STATIS DUAL clásico) y con el cálculo algebraico directo del RV, el compromiso y el baricentro, en <code>tests/testthat/test-statis-dual-neutro.R</code>."),
    referencias = list(
      modulo = c(REF$abdi2012, REF$bustos2026),
      original = c(REF$lavit1988, REF$lavit1994, REF$robert1976, REF$smarandache2014, REF$peres2001))),

  # ---------------------------------------------------------------- STATIS ----
  statis = list(
    titulo = "STATIS",
    subtitulo = "Estructuración de tablas de tres vías: los mismos individuos en K ocasiones (Escoufier, 1973; L'Hermier des Plantes, 1976; Lavit et al., 1994)",
    resumen = list(
      para_que = "Encontrar la configuración común de los individuos a lo largo de varias ocasiones, y ver qué ocasiones se parecen, cuáles pesan más y cómo se mueve cada individuo respecto a esa configuración común.",
      entrada = "Formato largo: una fila por individuo y ocasión, con una columna de ocasión y otra de individuos. Los mismos individuos en todas las ocasiones; las variables pueden coincidir o no (con bloques de columnas, <code>statis_bloques()</code>).",
      no_usar = "Individuos que cambian de una ocasión a otra (usar STATIS DUAL), una sola ocasión (usar un ACP o un HJ-Biplot) o datos faltantes.",
      lectura = "Interestructura: ocasiones con flechas cercanas tienen configuraciones parecidas. Compromiso: individuos cercanos se parecen en el conjunto de las ocasiones; el círculo dice qué variables definen cada eje. Trayectorias: cómo se mueve cada individuo de una ocasión a otra."),
    para_que = c(
      "El STATIS compara K tablas que describen a <b>los mismos individuos</b> en K ocasiones (años, estaciones, evaluadores, condiciones). En lugar de comparar las tablas variable por variable, compara la <b>configuración de los individuos</b> de cada ocasión (la matriz de productos escalares entre individuos) y construye con ellas un compromiso: la configuración que mejor resume a todas. El método nace en la tesis de L'Hermier des Plantes (1976), que lo llamó STATIS (<i>Structuration des Tableaux à Trois Indices de la Statistique</i>), y se desarrolla en Lavit et al. (1994).",
      "Responde a tres preguntas: <b>¿se parecen las ocasiones?</b> (interestructura), <b>¿cómo es la configuración común?</b> (compromiso) y <b>¿cómo se aparta cada ocasión de ella?</b> (intraestructura, trayectorias). Cada tabla puede tener sus propias variables, siempre que los individuos sean los mismos."),
    entrada = c(
      "Hoja en formato largo: una fila por individuo y ocasión, con una columna que indique la ocasión y otra con el nombre del individuo.",
      "Los mismos individuos en todas las ocasiones; el aplicativo los ordena igual en cada una. Si faltan individuos en alguna ocasión, avisa cuáles.",
      "Variables numéricas, sin datos faltantes; al menos 2 variables, 3 individuos y 2 ocasiones.",
      "Con la estandarización parcial, ninguna variable puede ser constante dentro de una ocasión (si lo es, elige «centrar» o la estandarización total)."),
    no_usar = c(
      "Individuos distintos en cada ocasión: la matriz n × n de cada ocasión no es comparable. Usa STATIS DUAL, que compara las variables.",
      "Una sola ocasión: no hay tercera vía.",
      "Variables que no son numéricas: las columnas de agrupación no entran como variables."),
    calculos = c(
      "<b>1. Preparación.</b> Cada tabla \\(X_k\\) (\\(n\\times p_k\\)) se centra y se escala según la opción elegida (parcial: media y desviación de cada ocasión; total: una sola desviación para todas; centrar; ninguna; o las versiones globales).",
      "<b>2. Operadores entre individuos.</b> \\[ W_k = X_k Q_k X_k^{\\top}\\qquad (n\\times n), \\] con \\(D\\) los pesos de los individuos (\\(1/n\\)) y \\(Q_k\\) los de las variables. Cada operador \\(W_kD\\) se normaliza para que \\(\\operatorname{tr}\\big((W_kD)^2\\big)=1\\).",
      paste("<b>3. Interestructura.</b>", FORMULAS_PTA[1]),
      "<b>4. Pesos y compromiso.</b> Los pesos \\(\\alpha_k\\) son el primer vector propio de la matriz RV, de norma 1 (las tablas muestran también los pesos normalizados a suma 1). El compromiso es \\[ W_{+}=\\sum_k\\alpha_k\\,W_k, \\] y su descomposición espectral \\(W_{+}D\\,v_d=\\lambda_d v_d\\) da las coordenadas de los individuos \\(G=V\\Lambda^{1/2}\\). La calidad de la ocasión \\(k\\) es su \\(\\cos^2\\) con el compromiso.",
      "<b>5. Calidad y contribución.</b> Calidad del individuo \\(i\\) en el eje \\(d\\): \\(g_{id}^2/(W_{+})_{ii}\\); contribución: \\(d_i\\,g_{id}^2/\\lambda_d\\). Ambas en por mil.",
      "<b>6. Intraestructura.</b> Los individuos de cada ocasión se proyectan sobre el compromiso: \\(F_k=s\\,W_kD\\,G\\,\\Lambda^{-1}\\) con \\(s=\\sum_k\\alpha_k\\); su media ponderada por \\(\\alpha_k/s\\) es exactamente \\(G\\) (la app lo comprueba en cada cálculo). Las variables de cada ocasión se proyectan como su correlación con los ejes del compromiso: el <b>círculo de correlaciones</b>."),
    lectura = c(
      "<b>Interestructura</b>: cada ocasión es una flecha. Ángulo pequeño: configuraciones de individuos parecidas (RV alto). Una ocasión apartada tiene otra estructura.",
      "<b>Pesos y cos²</b>: las ocasiones con más peso construyen el compromiso; con cos² bajo, el compromiso no las describe bien.",
      "<b>Matriz RV</b>: el mismo contenido de la interestructura, par por par: celdas oscuras = ocasiones parecidas.",
      "<b>Compromiso: individuos</b>: individuos cercanos se parecen en el conjunto de las ocasiones. Interpreta las distancias solo en los bien representados (calidad ≥ 500 ‰).",
      "<b>Círculo de correlaciones</b>: una variable con flecha larga apunta hacia los individuos donde toma valores altos. Ángulo pequeño entre dos flechas: relación directa; 180°: inversa; 90°: sin relación.",
      "<b>Trayectorias</b>: un recorrido corto es un individuo estable; uno largo, un individuo que cambia mucho respecto al patrón común. También se pueden ver las variables de cada ocasión.",
      "<b>Inercia</b>: los primeros ejes con la mayor parte de la inercia son los que se interpretan.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/ktabla.R</code>: <code>ktabla_larga()</code> y <code>ordenar_individuos_comunes()</code> arman la K-tabla y comprueban que los individuos coincidan.",
      "<code>R/calculo_statis.R</code>: <code>statis_directo()</code>, <code>statis_bloques()</code> (tablas con variables distintas), <code>statis_neutro()</code> y la lectura guiada. Motor: <code>ktab.list.dudi()</code> y <code>statis()</code> de ade4.",
      "<code>R/grafico_statis.R</code> (individuos, inercia, matriz RV y las descripciones de cada gráfico) y <code>R/grafico_ktabla.R</code> (interestructura, pesos, círculo, trayectorias). La pantalla está en <code>R/mod_statis_familia.R</code>.",
      "Validado con <code>ade4::statis()</code> (valores propios y coordenadas del compromiso iguales hasta la precisión de la máquina, base <code>meau</code>), con el cálculo algebraico directo del RV y del compromiso y con el baricentro de las trayectorias, en <code>tests/testthat/test-statis.R</code>."),
    referencias = list(
      modulo = c(REF$abdi2012, REF$lavit1994),
      original = c(REF$escoufier1973, REF$lhermier1976, REF$robert1976, REF$dray2007))),

  # ----------------------------------------------------------- STATIS DUAL ----
  statis_dual = list(
    titulo = "STATIS DUAL",
    subtitulo = "Estructuración de tablas de tres vías con las mismas variables en K ocasiones (Lavit, 1988)",
    resumen = list(
      para_que = "Encontrar la estructura común de relaciones entre variables a lo largo de varias ocasiones, y ver qué ocasiones se apartan de ella y cómo cambia cada variable.",
      entrada = "Formato largo con una columna de ocasión. Las mismas variables en todas las ocasiones; los individuos pueden coincidir o no.",
      no_usar = "Variables distintas en cada ocasión (usar STATIS con bloques) o una sola ocasión.",
      lectura = "Interestructura: ocasiones con flechas cercanas tienen relaciones entre variables parecidas. Círculo: variables bien representadas con ángulo pequeño se relacionan directamente en el conjunto de las ocasiones. Trayectorias: cómo se ve cada variable desde cada ocasión."),
    para_que = c(
      "El STATIS DUAL compara K tablas que tienen <b>las mismas variables</b> medidas sobre individuos que pueden ser otros en cada ocasión. En lugar de comparar individuos, compara las <b>matrices de relaciones entre variables</b> de cada ocasión (correlaciones o covarianzas) y busca su estructura común. La versión dual del STATIS se presenta en Lavit (1988), el libro de referencia de la familia STATIS, y se detalla en Lavit et al. (1994).",
      "Responde a tres preguntas: <b>¿se mantienen las relaciones entre variables a lo largo de las ocasiones?</b> (interestructura), <b>¿cuál es la estructura común?</b> (compromiso y círculo de correlaciones) y <b>¿qué variables y ocasiones se desvían de ella?</b> (trayectorias). Es el equivalente, en variables, del STATIS."),
    entrada = c(
      "Hoja en formato largo: una fila por individuo y ocasión, con una columna que indique la ocasión.",
      "Las mismas variables numéricas en todas las ocasiones; los individuos pueden coincidir o no.",
      "Al menos 2 ocasiones y 3 individuos por ocasión, sin datos faltantes.",
      "Con la estandarización parcial, ninguna variable puede ser constante dentro de una ocasión."),
    no_usar = c(
      "Variables que cambian entre ocasiones: las matrices p × p no serían comparables.",
      "Una sola ocasión: no hay tercera vía.",
      "Pocas variables (menos de 3): el círculo de correlaciones dice muy poco."),
    calculos = c(
      "<b>1. Preparación y matrices entre variables.</b> Cada ocasión se prepara (por defecto, estandarización parcial) y da \\[ W_k = X_k^{\\top} D_k X_k \\qquad (p\\times p), \\] con \\(D_k\\) los pesos de sus individuos. Con la parcial, \\(W_k\\) es la matriz de correlaciones de la ocasión.",
      paste("<b>2. Interestructura.</b>", FORMULAS_PTA[1]),
      "<b>3. Compromiso.</b> \\(W_{+}=\\sum_k\\alpha_k\\,W_k/\\lVert W_k\\rVert=U\\Lambda U^{\\top}\\). Las coordenadas de las variables son \\(G=U\\Lambda^{1/2}\\); para el <b>círculo de correlaciones</b> cada variable se lleva a longitud total 1.",
      "<b>4. Calidad y contribución.</b> Calidad de la variable \\(j\\) en el eje \\(d\\): \\(g_{jd}^2/(W_{+})_{jj}\\), sobre la inercia total de la variable; contribución: \\(g_{jd}^2/\\lambda_d\\). Ambas en por mil.",
      "<b>5. Trayectorias.</b> Las variables vistas desde cada ocasión, \\(P_k=s\\,W_kU\\Lambda^{-1/2}\\), tienen como baricentro (pesos que suman 1) al compromiso; la app lo comprueba en cada cálculo. Los individuos de cada ocasión se proyectan como suplementarios."),
    lectura = c(
      "<b>Interestructura</b>, <b>pesos y cos²</b> y <b>matriz RV</b>: dicen si las relaciones entre variables son parecidas en todas las ocasiones y cuáles se apartan.",
      "<b>Círculo de correlaciones</b>: solo se interpretan los ángulos entre flechas que llegan cerca del círculo (calidad alta). Ángulo pequeño: relación directa; cerca de 180°: inversa; cerca de 90°: sin relación lineal.",
      "<b>Trayectorias</b>: una variable cuyas posiciones cambian mucho de una ocasión a otra no mantiene sus relaciones con las demás.",
      "<b>Inercia</b>: cuántos ejes conservar.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/calculo_statis_dual_neutro.R</code>: <code>statis_dual()</code>, el motor <code>motor_statis_dual()</code> (<code>withinpca()</code>, <code>ktab.within()</code> y <code>statis()</code> de ade4) y la lectura guiada.",
      "<code>R/grafico_ktabla.R</code> y <code>R/grafico_statis.R</code>: los gráficos y sus descripciones. La pantalla está en <code>R/mod_statis_familia.R</code>.",
      "Validado con <code>ade4::statis(ktab.within(withinpca(...)))</code> en los ríos del Doubs (<code>jv73</code>, 65,29 / 14,38 / 8,36 % con la estandarización total) y con el cálculo algebraico directo, en <code>tests/testthat/test-statis-dual-neutro.R</code>."),
    referencias = list(
      modulo = c(REF$abdi2012),
      original = c(REF$lavit1988, REF$lavit1994, REF$robert1976, REF$dray2007))),

  # ----------------------------------------------------- STATIS Neutrosófico ----
  statis_neutro = list(
    titulo = "STATIS Neutrosófico",
    subtitulo = "STATIS sobre puntuaciones neutrosóficas (L'Hermier des Plantes, 1976; Lavit et al., 1994; Bustos-Chiliquinga et al., 2026)",
    resumen = list(
      para_que = "Encontrar la configuración común de los individuos a lo largo de varias ocasiones cuando cada dato es una terna neutrosófica (verdad, indeterminación, falsedad), y ver qué cambia al incluir la indeterminación.",
      entrada = "Formato largo con una columna de ocasión y otra de individuos. Los mismos individuos en todas las ocasiones; para cada variable, columnas _T, _I y _F (o respuestas que se recodifican).",
      no_usar = "Individuos que cambian entre ocasiones (usar DUAL Neutrosófico), una sola ocasión, o ternas construidas con datos de otras ocasiones (por ejemplo, una volatilidad que usa el año anterior y el siguiente).",
      lectura = "Se lee como el STATIS, pero sobre las puntuaciones S. Además, el mapa de indeterminación muestra dónde la información es más incierta y la comparación con T solo, cuánto cambian I y F el resultado."),
    para_que = c(
      "En la lógica neutrosófica de Smarandache cada dato es una terna \\((T, I, F)\\): grados de verdad, indeterminación y falsedad entre 0 y 1, que no tienen por qué sumar 1. Como el STATIS no está definido para ternas, cada una se resume en una <b>puntuación</b> y el STATIS se aplica a la K-tabla de puntuaciones.",
      "Se obtiene así la configuración común de los individuos teniendo en cuenta la incertidumbre de los datos. Para saber si la indeterminación importa, se compara con el STATIS de la verdad sola (T)."),
    entrada = c(
      "Hoja en formato largo: una fila por individuo y ocasión, con una columna de ocasión y otra de individuos.",
      "Para cada variable, tres columnas <code>nombre_T</code>, <code>nombre_I</code> y <code>nombre_F</code> con valores entre 0 y 1; o preguntas de encuesta que se recodifican a T, I y F con una regla justificada.",
      "Los mismos individuos en todas las ocasiones; al menos 2 ocasiones y 3 individuos.",
      "Con la estandarización parcial, ninguna puntuación puede ser constante dentro de una ocasión."),
    no_usar = c(
      "Individuos distintos en cada ocasión: usar el DUAL Neutrosófico.",
      "Ternas en las que T, I o F de una ocasión se calcularon con datos de otras ocasiones: las tablas dejan de ser independientes y el RV entre ocasiones vecinas sube de forma artificial.",
      "Indeterminación que en realidad es un dato faltante: un faltante no equivale a I = 1; esas filas se excluyen."),
    calculos = c(
      "<b>1. Puntuación.</b> \\[ S_{ijk}=w_T\\,T_{ijk}+w_I\\,(1-I_{ijk})+w_F\\,(1-F_{ijk}),\\qquad w_T+w_I+w_F=1. \\] Al centrar cada ocasión, \\(S\\) equivale a \\(w_T T - w_I I - w_F F\\); con pesos iguales es la puntuación \\(T-I-F\\) del HJ neutrosófico.",
      "<b>2. STATIS.</b> Sobre las tablas \\(S_k\\) se aplica el STATIS: operadores \\(W_k\\) entre individuos, interestructura, pesos, compromiso e intraestructura, como en el STATIS clásico.",
      "<b>3. Indeterminación media.</b> Promedio de \\(I\\) por variable y ocasión, para ver dónde la información es más incierta.",
      "<b>4. Comparación con T solo.</b> Se repite el STATIS con la verdad sola. La correlación entre las matrices RV, la de Spearman entre los pesos y la correlación de Procrustes entre las configuraciones de individuos (Peres-Neto y Jackson, 2001) miden cuánto cambian I y F el resultado: valores cercanos a 1, poco.",
      "<b>5. Avisos.</b> Si \\(F = 1-T\\) en todos los datos, la falsedad no aporta información propia y solo importa la razón entre los pesos de T y de 1 − I; si \\(I = 0\\), no hay indeterminación."),
    lectura = c(
      "<b>Interestructura, pesos, matriz RV, compromiso, círculo y trayectorias</b>: se leen como en el STATIS, pero los datos son las puntuaciones S, no los valores originales.",
      "<b>Indeterminación</b>: el mapa muestra en qué variables y ocasiones la información es más incierta. La indeterminación entra en la puntuación, pero no hace que una observación pese menos.",
      "<b>Comparación con T solo</b> (pestaña Tablas): valores cercanos a 1 indican que la indeterminación y la falsedad cambian poco la estructura; valores bajos, que la modifican de forma importante.",
      "El signo de los ejes es arbitrario: voltear el gráfico no cambia ninguna conclusión."),
    donde = c(
      "<code>R/calculo_statis_dual_neutro.R</code>: <code>puntuacion_neutrosofica()</code> y <code>ternas_ktabla()</code> (leen las ternas como el HJ neutrosófico).",
      "<code>R/calculo_statis.R</code>: <code>statis_neutro()</code>, el motor <code>motor_statis()</code> y la lectura guiada.",
      "Validado con ternas T = dato, I = 0 y F = 1 − T, que dan el STATIS clásico, y con el cálculo algebraico de la puntuación, en <code>tests/testthat/test-statis.R</code>."),
    referencias = list(
      modulo = c(REF$abdi2012, REF$bustos2026),
      original = c(REF$lhermier1976, REF$lavit1994, REF$robert1976, REF$smarandache2014, REF$peres2001)))
)
