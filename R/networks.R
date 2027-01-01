# Redes con netCoin -----------------------------------------------------------------

net_types <- list(
  factorial = list(
    titulo = "Nube de puntos (factorial)",
    desc = "Casos en un plano, con variables activas cualitativas, cuantitativas o ambas, con conglomerados y variables pasivas (surScat)",
    vars = "categóricas o numéricas", min = 2),
  multiple = list(
    titulo = "Incidencias",
    desc = "Qué opciones de una o varias preguntas de respuesta múltiple se marcan juntas (allNet)",
    vars = "al menos un conjunto de respuesta múltiple", min = 1),
  coincidencias = list(
    titulo = "Coincidencias",
    desc = "Qué categorías aparecen juntas más de lo esperado (surCoin)",
    vars = "categóricas", min = 2),
  loglineal = list(
    titulo = "Log-lineal",
    desc = "Asociaciones entre categorías controlando las demás (logCoin)",
    vars = "categóricas", min = 2),
  correlaciones = list(
    titulo = "Correlaciones",
    desc = "Red entre variables numéricas (netCorr)",
    vars = "numéricas", min = 2),
  arbol = list(
    titulo = "Árbol de segmentación",
    desc = "Qué variables separan mejor los valores de otra (CHAID o AID, paquete mchaid)",
    vars = "una dependiente y varias explicativas", min = 1),
  regresion = list(
    titulo = "Regresión múltiple",
    desc = "Qué variables explican otra (glmCoin)",
    vars = "una o varias dependientes y varias independientes", min = 1),
  trayectorias = list(
    titulo = "Ecuaciones estructurales",
    desc = "Modelo de rutas, con variables latentes si hace falta (lavaan y netCoin)",
    vars = "un modelo", min = 0),
  evolucion = list(
    titulo = "Evolución temporal",
    desc = "Cada caso como un periodo (inicio y fin) en una línea de tiempo (timeCoin)",
    vars = "nombre, inicio y fin", min = 0)
)

# Opciones del panel «Filtros», en dos grupos y por este orden: las que afectan a las relaciones (enlaces)
# y las que afectan a los nodos (en la nube de puntos, los puntos que se dibujan).
filtros_relaciones <- c("pmax", "bonferroni", "hide_neg", "twotails")

# Tipos cuyos enlaces salen de un contraste unilateral (la asociación es positiva): con p mayor que 0,5 solo
# habría asociaciones negativas, que no se dibujan, así que 0,5 ya equivale a no filtrar. (El log-lineal
# puede pasar a dos colas con la casilla «twotails»; Coincidencias e Incidencias, no.)
tipos_unilaterales <- c("coincidencias", "multiple", "loglineal")

# Máximo de p con el que se dibuja una relación. Las recetas nuevas traen spec$pmax (de 0 a 1; 1 = sin filtro).
# Las antiguas guardaban signif: TRUE era 0,05 y FALSE el criterio amplio (0,5; sin filtro en las correlaciones).
net_pmax <- function(spec) {
  p <- suppressWarnings(as.numeric(spec$pmax))
  if (length(p) != 1 || is.na(p)) {
    p <- if (isFALSE(spec$signif)) (if (identical(spec$type, "correlaciones")) 1 else 0.5) else 0.05
  }
  p <- max(min(p, 1), 1e-12)
  # En el log-lineal, con «dos colas» (spec$twotails) el contraste es bilateral y p llega hasta 1
  if (isTRUE(spec$type %in% tipos_unilaterales) && !(identical(spec$type, "loglineal") && isTRUE(spec$twotails))) p <- min(p, 0.5)
  p
}

# El valor de p como se escribe en los textos: 0,05
pmax_txt <- function(p) format(p, decimal.mark = ",", scientific = FALSE, trim = TRUE)
filtros_nodos <- c("min_freq", "degree", "isolated")

# Opciones que tienen sentido en cada tipo de análisis (las demás no se muestran).
net_options <- function(type) {
  switch(type,
    coincidencias = c("otros", "pmax", "community", "bonferroni", "min_freq", "degree", "layout", "labels"),
    correlaciones = c("method", "otros", "pairwise", "pmax", "community", "bonferroni", "degree", "layout", "labels"),
    factorial = c("axes", "procrustes", "nclusters", "clusters", "biplot", "maxn"),
    loglineal = c("order", "pmax", "twotails", "community", "degree", "layout", "labels"),
    regresion = c("pmax", "hide_neg", "isolated", "layout", "labels"),
    multiple = c("otros", "pmax", "community", "bonferroni", "min_freq", "degree", "layout", "labels"),
    trayectorias = c("layout", "labels"),
    character())
}

similarity_measures <- c(
  "Haberman (residuos ajustados)" = "Haberman", "Coincidencias" = "coincidences",
  "Esperadas" = "expected", "Relativas" = "relative", "Jaccard" = "Jaccard",
  "Dice" = "dice", "Ochiai" = "Ochiai", "Pearson (phi)" = "Pearson",
  "Yule" = "Yule", "Odds ratio" = "odds", "Tetracórica" = "tetrachoric",
  "Probabilidad condicional" = "c.conditional"
)

# Estadísticos que se pueden añadir a los enlaces de Coincidencias e Incidencias. Haberman (con su
# significación) siempre está: decide qué enlaces se dibujan. Estos son columnas de más en los enlaces.
# («c.conditional» no se ofrece: es una clasificación en categorías, no un número, y netCoin devuelve
# en su lugar la razón de ventajas, que ya está.)
otros_estadisticos <- similarity_measures[!similarity_measures %in% c("Haberman", "c.conditional")]
otros_ayuda <- list(
  coincidences = "Número de casos que tienen las dos categorías a la vez",
  expected = "Número de coincidencias que habría si las dos fueran independientes",
  relative = "Coincidencias entre el total de casos (Russell y Rao)",
  Jaccard = "Coincidencias entre los casos que tienen al menos una de las dos (0 a 1)",
  dice = "Dos veces las coincidencias entre la suma de los casos de cada una (0 a 1)",
  Ochiai = "Coincidencias entre la raíz del producto de los casos de cada una (0 a 1)",
  Pearson = "Correlación entre las dos categorías como variables 0/1 (phi)",
  Yule = "Coeficiente de Yule (−1 a 1)",
  odds = "Razón de ventajas (odds ratio): mayor que 1 si coinciden más de lo esperado",
  tetrachoric = "Correlación tetracórica (−1 a 1)"
)

# Estadísticos que se piden a netCoin (procedures). Haberman siempre va el primero y, con él, la
# significación (p(Z)); spec$otros añade más. Los informes antiguos guardaban una sola medida
# (spec$procedure) y se rehacen igual que se hicieron.
net_procedures <- function(spec) {
  if (is.null(spec$otros) && !is.null(spec$procedure)) return(spec$procedure)
  union("Haberman", intersect(as.character(unlist(spec$otros)), otros_estadisticos))
}

# Métodos de correlación de netCorr. El primero que se elige decide los enlaces; los demás se añaden.
cor_metodos <- c(
  "Pearson (relación lineal)" = "pearson",
  "Spearman (por rangos)" = "spearman",
  "Kendall (por rangos, muestras pequeñas)" = "kendall",
  "Parcial (controlando las demás variables)" = "partial",
  "Distancia (detecta también relaciones no lineales)" = "dcor")
cor_ayuda <- list(
  pearson = "Relación en línea recta entre dos variables numéricas",
  spearman = "Como Pearson pero con los rangos: no le afectan los valores extremos",
  kendall = "Por rangos, indicada para pocos casos. No admite pesos",
  partial = "Correlación de cada pareja quitando el efecto de las demás variables; usa solo los casos completos",
  dcor = "Correlación de distancia corregida del sesgo: cerca de 0 si no hay relación; detecta también relaciones que no son rectas. No admite pesos")
cor_sin_pesos <- c("kendall", "dcor")
cor_metodo_nombre <- function(m) {
  n <- names(cor_metodos)[cor_metodos == m][1]
  if (is.na(n)) m else t_(sub(" \\(.*$", "", n))
}

# Métodos que se piden a netCorr: el principal y los que se añaden (sin repetir)
cor_metodos_spec <- function(spec) {
  unique(c(intersect(spec$method %||% "pearson", cor_metodos),
           intersect(as.character(unlist(spec$otros)), cor_metodos)))
}

community_methods <- c(
  "Ninguno" = "", "Louvain" = "louvain", "Leiden" = "leiden", "Fast greedy" = "fast_greedy",
  "Walktrap" = "walktrap", "Propagación de etiquetas" = "label_prop",
  "Vector propio principal" = "leading_eigen", "Edge betweenness" = "edge_betweenness"
)

# El nombre con el que se ve un método en pantalla
community_nombre <- function(m) {
  # en los análisis guardados antes, el vector propio principal es «leiden_eigen»
  n <- names(community_methods)[match(sub("^leiden_eigen$", "leading_eigen", m), community_methods)]
  if (is.na(n)) m else t_(n)
}

# Métodos de conglomerados adicionales de la nube de puntos (se pueden marcar varios a la vez)
cluster_methods <- c(
  "K-medias sobre las variables (sin estandarizar)" = "kmeans",
  "PAM (k-medoides)" = "pam",
  "Jerárquico" = "hclust",
  "Clases latentes (perfiles, si las variables son numéricas)" = "latent"
)

# Criterios para elegir solo el número de grupos (`auto`)
cluster_criteria <- c("Calinski-Harabasz" = "ch", "Silueta" = "silhouette", "BIC (clases o perfiles latentes)" = "bic")

# ¿Se elige solo el número de grupos? (solo entonces cuenta el criterio)
nclusters_auto <- function(x) {
  nc <- tryCatch(parse_nclusters(x), error = function(e) NULL)
  is.character(nc) && "auto" %in% nc
}

# Formas adicionales de construir el plano de la nube de puntos (argumento layouts de surScat).
# Se pueden marcar varias: cada una añade un plano que se elige en el propio gráfico.
axes_methods <- c("PCA" = "pca", "t-SNE" = "tsne", "MDS" = "cmds", "NMF" = "nmf", "UMAP" = "umap")

# Rotaciones de los componentes principales (solo existen con análisis factorial, no con correspondencias)
axes_rotations <- c("Varimax" = "varimax", "Quartimax" = "quartimax", "Equamax" = "equamax")

# Significado de las siglas: se muestra al acercar el ratón
axes_help <- c(
  pca = "Componentes principales",
  tsne = "t-SNE: proyección que conserva los vecinos cercanos (lenta con muchos casos)",
  cmds = "Escalamiento multidimensional clásico",
  nmf = "Factorización no negativa (solo con datos sin valores negativos)",
  umap = "UMAP: proyección que conserva la vecindad (lenta con muchos casos)",
  varimax = "Rotación varimax de los componentes",
  quartimax = "Rotación quartimax de los componentes",
  equamax = "Rotación equamax de los componentes"
)

# Sufijo con el que surScat nombra los planos duplicados y ajustados por Procrustes
procrustes_suffix <- " (Procrustes)"

node_label_styles <- c(
  "Categoría (Variable) · Mujer (Género)" = "legible",
  "Solo la categoría · Mujer" = "categoria",
  "Como en los datos · genero:Mujer" = "original"
)

# En las redes de variables (correlaciones) el nodo es la variable: su etiqueta o su nombre
node_label_styles_var <- c(
  "Etiqueta de la variable · Edad" = "legible",
  "Nombre de la variable · edad" = "original"
)

# En Incidencias los nodos son opciones (y categorías de las variables cruzadas): su etiqueta o su
# nombre de variable, solos o con el conjunto (o la variable) entre paréntesis
node_label_styles_mr <- c(
  "Etiqueta · Usa internet" = "etiqueta",
  "Nombre de variable · internet" = "nombre",
  "Etiqueta (Conjunto) · Usa internet (Medios)" = "etiqueta_conjunto",
  "Nombre de variable (Conjunto) · internet (medios)" = "nombre_conjunto"
)

# Cómo se escribe cada nodo de Incidencias. `mr` es attr(red, "mr_nodos"). Si dos nodos quedaran con el
# mismo texto (por ejemplo, «Sí» de dos variables cruzadas), a esos se les añade el conjunto o la variable.
mr_etiquetas <- function(mr, estilo) {
  nombre <- startsWith(estilo, "nombre")
  op <- if (nombre) mr$opcion_id else mr$opcion
  gr <- if (nombre) mr$grupo_id else mr$grupo
  con_conjunto <- grepl("_conjunto$", estilo)
  lab <- if (con_conjunto) paste0(op, " (", gr, ")") else op
  if (!con_conjunto) {
    dup <- duplicated(lab) | duplicated(lab, fromLast = TRUE)
    lab[dup] <- paste0(op[dup], " (", gr[dup], ")")
  }
  lab
}

layout_methods <- c(
  "Automática (fuerzas)" = "", "Fruchterman-Reingold" = "fruchterman.reingold",
  "Kamada-Kawai" = "kamada.kawai", "Círculo" = "circle", "Estrella" = "star",
  "Cuadrícula" = "grid", "MDS" = "mds", "DrL" = "drl", "Force Atlas 2" = "Force-Atlas-2"
)

# Disposiciones que se pueden marcar (la automática es no marcar ninguna)
layout_planes <- layout_methods[nzchar(layout_methods)]

# Ayuda de cada disposición: se muestra al acercar el ratón
layout_help <- c(
  fruchterman.reingold = "Fuerzas: los nodos se repelen y los enlaces los acercan",
  kamada.kawai = "Fuerzas, con las distancias de la red: bueno en redes pequeñas",
  circle = "Todos los nodos en un círculo", star = "Un nodo en el centro y los demás alrededor",
  grid = "Nodos en una cuadrícula", mds = "Escalamiento multidimensional de las distancias entre nodos",
  drl = "Fuerzas para redes grandes (más lento)", `Force-Atlas-2` = "Fuerzas con la gravedad de Force Atlas 2"
)

# Disposición que se le pasa a netCoin. spec$layout puede ser un texto (informes antiguos), vacío
# (la automática) o varios nombres: cada uno añade un plano, que se rotula con su nombre en español.
# Devuelve NULL (automática), un nombre, o una lista con nombre de cada plano.
net_layout <- function(x) {
  x <- unique(as.character(unlist(x)))
  x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) return(NULL)
  if (length(x) == 1) return(x)
  lab <- names(layout_planes)[match(x, layout_planes)]
  as.list(stats::setNames(x, ifelse(is.na(lab), x, lab)))
}

# Qué análisis corresponde a las variables activas (argumento type de surScat): componentes principales si todas
# son numéricas, correspondencias si ninguna lo es y, si las hay de los dos tipos, análisis factorial de datos
# mixtos (Pagès, 2004). NULL si no hay ninguna.
scat_tipo <- function(d, vars) {
  vars <- intersect(as.character(unlist(vars)), names(d))
  if (!length(vars)) return(NULL)
  num <- vapply(vars, function(v) is.numeric(d[[v]]), logical(1))
  if (all(num)) "pca" else if (any(num)) "famd" else "mca"
}

# Los argumentos con los que se llama a surScat (con sus comprobaciones). Los usa también el «Código R».
scat_args <- function(d, spec, common) {
  vars <- spec$vars %||% character()
  w <- if (length(spec$weight) && nzchar(spec$weight)) spec$weight else NULL
  min_need <- net_types$factorial$min
  if (length(vars) < min_need) stop(t_("Elige al menos %s variables activas.", min_need))
  for (v in vars) need_var(d, v)
  # El análisis lo deciden las activas, tal como están ahora en los datos. Las pasivas no construyen los ejes.
  spec$ftype <- ftype <- scat_tipo(d, vars)
  ex <- scat_eje(spec$xaxis, 1L); ey <- scat_eje(spec$yaxis, 2L)
  if (identical(ex, ey)) stop(t_("El eje horizontal y el vertical deben ser distintos."))
  for (v in stats::na.omit(c(ex$var, ey$var))) {
    need_var(d, v)
    if (!is.numeric(d[[v]]) && !is.ordered(d[[v]]))
      stop(t_("«%s» no puede ir en un eje: sus categorías no tienen orden. Elige una variable numérica u ordinal.", var_label(d, v)))
  }
  # una variable puesta en un eje es además pasiva: así cuenta para saber qué casos entran y cuáles son iguales
  passive <- scat_pasivas(spec)
  for (v in passive) need_var(d, v)
  dd <- d[c(vars, passive, w)]
  args <- c(compact(list(data = dd, variables = c(vars, passive), active = vars, weight = w, type = ftype)), common)
  args$layout <- NULL
  args$degreeFilter <- NULL
  args$community <- NULL
  # Máximo de puntos a dibujar: si hay más casos (o patrones), surScat dibuja una muestra al azar.
  # Sin valor (informes antiguos) se usa el de surScat (2000).
  mx <- suppressWarnings(as.integer(spec$maxn))
  if (length(mx) == 1 && !is.na(mx) && mx >= 1) args$maxN <- mx
  nc <- parse_nclusters(spec$nclusters)
  if (!is.null(nc)) args$nclusters <- nc
  # El BIC sale de las clases o perfiles latentes, que no existen con datos mixtos: queda Calinski-Harabasz
  if (isTRUE(spec$index %in% c("silhouette", "bic")) && nclusters_auto(spec$nclusters) &&
      !(spec$index == "bic" && ftype == "famd")) {
    pide <- if (spec$index == "silhouette") "cluster" else if (identical(ftype, "pca")) "mclust" else "poLCA"
    if (!requireNamespace(pide, quietly = TRUE))
      stop(t_("Para elegir el número de grupos con este criterio hace falta el paquete «%s».", pide))
    args$clusterIndex <- spec$index
  }
  # La solución principal («Grupos») es siempre k-medias sobre los factores. Los métodos de
  # spec$clusters ("kmeans" sobre las variables sin estandarizar, "pam", "hclust") son adicionales
  # y solo tienen sentido si hay grupos (no con 0 o 1; con «auto» se calculan para el K elegido);
  # ninguno marcado = ninguno.
  extra <- extra_clusters(spec)
  if (ftype == "famd") extra <- setdiff(extra, "latent")
  if (length(extra)) {
    # netCoin llama «lca» o «lpa» a las latentes, según sean cualitativas o numéricas las activas
    args$clusters <- replace(extra, extra == "latent", if (ftype == "pca") "lpa" else "lca")
    # Con más de 5000 casos surScat omite pam y hclust, salvo que se fuerce (lento y con mucha memoria)
    if (isTRUE(spec$force_clusters)) args$force_execution <- TRUE
  }
  # Otros planos (spec$axes) además del de por defecto (MCA, PCA o FAMD). Con Procrustes, cada uno se duplica
  # ajustado (rotación, traslación y escala) al plano de por defecto, que es el primero.
  ax <- extra_axes(spec)
  if (length(ax)) {
    args$layouts <- ax
    if (isTRUE(spec$procrustes)) {
      args$suffix <- procrustes_suffix
      args$alignTo <- axes_align_to(spec)
    }
  }
  # Factores (o variables) que van en cada eje (por defecto los factores 1 y 2), factores que se usan (por defecto 2) y
  # si se tipifican los ejes (por defecto sí). Solo se pasan si se cambian.
  if (!identical(ex$factor, 1L) || !identical(ey$factor, 2L)) {
    args$xaxis <- if (is.na(ex$var)) ex$factor else ex$var
    args$yaxis <- if (is.na(ey$var)) ey$factor else ey$var
  }
  nf <- axes_int(spec$nfactors, 2L)
  if (nf != 2L) args$nfactors <- nf
  if (isFALSE(spec$scale_axes)) args$scaleAxes <- FALSE
  # Biplot: las variables sobre el plano. Sin las opciones (informes antiguos) no se dibujan.
  bi <- c(if (isTRUE(spec$biplot_act)) vars, if (isTRUE(spec$biplot_pas)) setdiff(spec$passive, vars))
  if (length(bi)) args$biplot <- bi
  # Puntos que se tapan: separarlos un poco al azar, o juntar en uno los casos con las mismas respuestas
  if (identical(spec$overlap, "jitter")) args$jitter <- TRUE
  if (identical(spec$overlap, "patterns")) args$patterns <- TRUE
  args
}

# spec: list(type, vars, dep, weight, pmax, otros, community, layout,
#            title, note, sep, bonferroni, min_freq, degree, nclusters, maxn, order, cex,
#            axes, procrustes)
net_build <- function(d, spec) {
  type <- spec$type
  if (identical(type, "arbol")) return(arbol_build(d, spec))     # no es una red (R/arbol.R)
  vars <- spec$vars %||% character()
  if (type != "multiple") for (v in c(vars, spec$dep)) need_var(d, v)
  w <- if (length(spec$weight) && nzchar(spec$weight)) spec$weight else NULL
  if (!is.null(w)) need_var(d, w)
  common <- compact(list(
    language = idioma(),
    main = nz(spec$title),
    note = nz(spec$note),
    community = nz(spec$community),
    layout = net_layout(spec$layout),
    degreeFilter = if (isTRUE(spec$degree > 0)) spec$degree,
    cex = if (!is.null(spec$cex) && spec$cex != 1) spec$cex
  ))
  maxL <- net_pmax(spec)
  min_need <- net_types[[type]]$min

  # Sin ningún enlace que cumpla los umbrales netCoin avisa («Check max and min values»); no es un error:
  # la red sale vacía y la interfaz ya lo explica en el título. Se silencia solo ese aviso.
  net <- withCallingHandlers(switch(type,
    coincidencias = {
      check_types(d, vars, "cat", min_need)
      do.call(netCoin::surCoin, c(compact(list(
        data = d[c(vars, w)], variables = vars, weight = w,
        procedures = net_procedures(spec), criteria = "Z", maxL = maxL, frequency = TRUE,
        Bonferroni = isTRUE(spec$bonferroni),
        minimum = if (isTRUE(spec$min_freq > 0)) spec$min_freq,
        color = "variable")),
        common))
    },
    correlaciones = {
      check_types(d, vars, "num", min_need)
      metodos <- cor_metodos_spec(spec)
      if (!is.null(w) && any(metodos %in% cor_sin_pesos)) {
        stop(t_("Con ponderación no se puede calcular %s: quita la ponderación o elige otro método.", paste(vapply(intersect(metodos, cor_sin_pesos), cor_metodo_nombre, ""), collapse = " ni ")))
      }
      # El primer método decide qué enlaces se dibujan (valor, z y p); los demás son columnas de más.
      # frequency = TRUE da los casos de cada variable; con pairwise cada pareja lleva además su n.
      do.call(netCoin::netCorr, c(compact(list(
        variables = d[vars], weight = if (!is.null(w)) d[[w]],
        method = metodos, pairwise = isTRUE(spec$pairwise), frequency = TRUE,
        criteria = "p", maxL = maxL,
        Bonferroni = isTRUE(spec$bonferroni))), common))
    },
    factorial = {
      args <- scat_args(d, spec, common)
      dd <- args$data
      net <- biplot_rotulado(do.call(netCoin::surScat, args), d, isTRUE(spec$biplot_fit))
      net <- scat_comunidades(net, d, spec, args)
      if (identical(spec$overlap, "patterns")) attr(net, "nodoCaso") <- scat_nodo_de_caso(net, dd, args$variables, w)
      scat_colorear(net, spec$color)
    },
    loglineal = {
      check_types(d, vars, "cat", min_need)
      do.call(netCoin::logCoin, c(compact(list(
        data = d[c(vars, w)], variables = vars, weight = w,
        # logCoin llama «var» (y no «variable») a la columna con la variable de cada categoría
        # Por defecto, una cola: solo asociaciones positivas. Con twotails también las negativas (otro color)
        order = spec$order %||% 2, pmax = maxL, twotails = isTRUE(spec$twotails), color = "var")), common))
    },
    regresion = {
      dep <- spec$dep[nzchar(spec$dep)]
      if (!length(dep)) stop(t_("Elige la variable que quieres explicar."))
      if (!length(setdiff(vars, dep))) stop(t_("Elige al menos una variable explicativa."))
      prep <- glm_prepare(d, dep, vars, w)
      args <- c(list(formulas = prep$formula, data = prep$data, pmax = maxL), common)
      args$community <- NULL
      if (!is.null(w)) args$weights <- prep$weights
      # Siempre enlaces bipolares (el color distingue el signo del efecto). Por defecto se ocultan los
      # efectos negativos y los nodos que se quedan sin ningún enlace visible (grado 0).
      if (!all(c("hideNegative", "hideIsolated") %in% names(formals(netCoin::glmCoin)))) {
        stop(t_("Esta regresión necesita una versión más reciente de netCoin (con hideNegative y hideIsolated)."))
      }
      args$linkBipolar <- TRUE
      args$hideNegative <- !isFALSE(spec$hide_neg)
      args$hideIsolated <- !isFALSE(spec$isolated)
      do.call(netCoin::glmCoin, args)
    },
    multiple = {
      inc <- mr_network_incidences(d, spec)
      w_all <- if (!is.null(w)) d[[w]] else rep(1, nrow(d))
      ok <- stats::complete.cases(inc$m) & !is.na(w_all)
      m <- inc$m[ok, , drop = FALSE]
      keep <- colSums(m) > 0
      if (sum(keep) < 2) {
        vacias <- names(m)[!keep]
        stop(t_("Hacen falta al menos dos opciones con respuestas para dibujar la red%s.", if (length(vacias)) paste0(t_(". Sin ninguna respuesta: "), paste(utils::head(vacias, 8), collapse = ", "),
                                        t_(". Revisa en Datos qué valor cuenta como «marcado» en el conjunto."))))
      }
      m <- m[, keep, drop = FALSE]
      nodes <- data.frame(nombre = names(m), grupo = inc$grupo[keep], check.names = FALSE)
      red <- do.call(netCoin::allNet, c(compact(list(
        incidences = m, weight = if (!is.null(w)) w_all[ok],
        nodes = nodes, name = "nombre", color = "grupo",   # name: si no, netCoin la busca con el nombre del idioma
        procedures = net_procedures(spec), criteria = "Z", maxL = maxL, frequency = TRUE,
        Bonferroni = isTRUE(spec$bonferroni),
        minimum = if (isTRUE(spec$min_freq > 0)) spec$min_freq)), common))
      # Cómo se llama cada nodo por dentro (variable o conjunto, opción) para las tablas del análisis
      attr(red, "mr_nodos") <- data.frame(nombre = names(m), ident = inc$ident[keep], grupo = inc$grupo[keep],
                                          grupo_id = inc$grupo_id[keep], opcion = inc$opcion[keep],
                                          opcion_id = inc$opcion_id[keep], stringsAsFactors = FALSE)
      # Texto de los nodos (los identificadores no cambian). Las recetas antiguas, sin `labels`, se dejan como estaban.
      if (!is.null(spec$labels)) {
        mr <- attr(red, "mr_nodos")
        red$nodes$etiqueta <- mr_etiquetas(mr, spec$labels)[match(as.character(red$nodes$nombre), mr$nombre)]
        red$options$nodeLabel <- "etiqueta"
      }
      red
    },
    evolucion = {
      p <- time_periods(d, spec)
      # los controles de timeCoin muestran los nombres de columna: se usan las etiquetas
      g_lab <- if ("grupo" %in% names(p)) var_label(d, spec$group)
      if (identical(g_lab, "Nombre") || identical(g_lab, "Inicio") || identical(g_lab, "Fin")) g_lab <- paste(g_lab, "(grupo)")
      cn <- t_(c("Nombre", "Inicio", "Fin", "Información"))         # nombres de columna que ve la persona
      names(p)[names(p) == "nombre"] <- cn[1]; names(p)[names(p) == "inicio"] <- cn[2]; names(p)[names(p) == "fin"] <- cn[3]
      if (!is.null(g_lab)) names(p)[names(p) == "grupo"] <- g_lab
      if ("info" %in% names(p)) names(p)[names(p) == "info"] <- cn[4]
      do.call(netCoin::timeCoin, compact(list(periods = p, name = cn[1], start = cn[2], end = cn[3],
                                              group = g_lab,
                                              info = if (cn[4] %in% names(p)) cn[4],
                                              main = nz(spec$title), note = nz(spec$note), language = idioma(),
                                              cex = if (!is.null(spec$cex) && spec$cex != 1) spec$cex)))
    },
    trayectorias = {
      fit <- sem_fit(d, spec$model, w)
      g <- sem_graph(fit, sem_parse(spec$model))
      res <- sem_resumen(fit, sem_parse(spec$model), d, !is.null(w))
      if (is.null(net_layout(spec$layout))) common$layout <- g$layout
      args <- c(list(nodes = g$nodes, links = g$links, name = "nombre", color = "tipo", shape = "tipo",
                     lwidth = "|beta|", lcolor = "beta", linkBipolar = TRUE, showArrows = TRUE,
                     ltext = "texto"), common)
      args$community <- NULL; args$degreeFilter <- NULL; args$note <- NULL
      net <- do.call(netCoin::netCoin, args)
      net$options$note <- paste0("<p>", t_("Ajuste del modelo: "), sem_fit_text(res$ajuste), "</p>",
                                 paste(sprintf("<p>%s</p>", htmltools::htmlEscape(c(res$nominales, res$avisos))), collapse = ""),
                                 if (nzchar(spec$note %||% "")) paste0("<p>", htmltools::htmlEscape(spec$note), "</p>"))
      attr(net, "fit_text") <- sem_fit_text(res$ajuste)
      attr(net, "sem") <- res
      attr(net, "escala_enlaces") <- "BuWhOr"
      net
    },
    stop(t_("Tipo de red desconocido"))
  ), warning = function(w) {
    if (startsWith(conditionMessage(w), "Check max and min values")) invokeRestart("muffleWarning")
  })
  if (identical(type, "multiple")) return(net)         # sus nodos ya llevan su texto (mr_etiquetas)
  net_readable(net, d, spec$labels %||% "legible")
}

# Nombres de nodo legibles: en vez de "genero:Mujer", "Mujer (Género)" usando las
# etiquetas de variable. Solo cambia el texto que se ve (columna etiqueta y nodeLabel);
# los identificadores de los nodos y los enlaces no se tocan.
net_readable <- function(net, d, style = "legible") {
  nodes <- net$nodes
  if (identical(style, "original") || is.null(nodes) || !nrow(nodes) || is.null(net$options)) return(net)
  name_col <- net$options$nodeName %||% "nombre"
  ids <- as.character(nodes[[name_col]] %||% rownames(nodes))
  var_col <- Filter(function(k) is.character(nodes[[k]]) || is.factor(nodes[[k]]), intersect(c("variable", "var"), names(nodes)))[1]
  if (is.null(var_col)) var_col <- NA
  lab <- ids
  if (!is.na(var_col)) {
    vv <- as.character(nodes[[var_col]])
    cat <- if ("cat" %in% names(nodes)) as.character(nodes$cat) else rep(NA_character_, nrow(nodes))
    for (i in seq_along(ids)) {
      v <- vv[i]
      if (is.na(v) || !v %in% names(d)) next
      ci <- cat[i]
      if (is.na(ci) || !nzchar(ci)) {
        ci <- if (startsWith(ids[i], paste0(v, ":"))) substring(ids[i], nchar(v) + 2)
              else if (startsWith(ids[i], v) && ids[i] != v) substring(ids[i], nchar(v) + 1)
              else NA_character_
      }
      lab[i] <- if (is.na(ci)) var_label(d, v)
                else if (style == "categoria") ci
                else paste0(ci, " (", var_label(d, v), ")")
    }
  } else {
    # redes de variables (correlaciones): el nodo es la propia variable
    es_var <- ids %in% names(d)
    lab[es_var] <- vapply(ids[es_var], function(v) var_label(d, v), "")
  }
  if (identical(lab, ids)) return(net)
  # la leyenda de colores muestra también la etiqueta de la variable
  if (!is.na(var_col)) {
    vv <- as.character(nodes[[var_col]])
    hit <- !is.na(vv) & vv %in% names(d)
    vv[hit] <- vapply(vv[hit], function(v) var_label(d, v), "")
    nodes[[var_col]] <- vv
  }
  nodes$etiqueta <- lab
  net$nodes <- nodes
  net$options$nodeLabel <- "etiqueta"
  net
}

# Tabla de incidencias para la red de Incidencias: uno o varios conjuntos
# (spec$vars: "mr:nombre"; los análisis guardados antes pueden llevar una variable de texto) y, opcionalmente, otras variables
# categóricas (spec$cross) cuyas categorías se añaden como nodos de otro grupo.
mr_network_incidences <- function(d, spec) {
  ids <- unlist(spec$vars)
  if (!length(ids)) stop(t_("Elige al menos un conjunto de respuesta múltiple."))
  sets <- mrsets(d)
  partes <- list(); grupo <- character()
  # Además de los nombres de los nodos, cómo se llaman «por dentro» (nombre de la variable o del conjunto):
  # ident = nodo completo, grupo_id = conjunto o variable, opcion / opcion_id = la opción (o la categoría)
  ident <- character(); grupo_id <- character(); opcion <- character(); opcion_id <- character()
  for (id in ids) {
    s <- if (startsWith(id, "mr:")) sets[[sub("^mr:", "", id)]]
         else if (id %in% names(d)) list(name = id, label = var_label(d, id), type = "texto", vars = id, sep = spec$sep %||% ";")
    if (is.null(s)) stop(t_("No existe el conjunto «%s».", sub("^mr:", "", id)))
    # en la red solo van las opciones: ni «Ninguno» ni «NS/NC», y quien no contesta una cuenta como que no la marca
    s[c("ninguno", "fila_nsnc", "base")] <- NULL
    m <- mr_incidences(d, s)
    if (ncol(m) < 1) stop(t_("El conjunto «%s» no tiene opciones con respuestas.", mr_label(s)))
    op <- names(m)
    # en las dicotomías la opción lleva el nombre de su variable (si no se ha juntado con otras)
    op_id <- if (identical(s$type, "dicotomias")) {
      nv <- stats::setNames(s$vars, mr_option_names(d, s$vars))
      ifelse(op %in% names(nv), nv[op], op)
    } else op
    op_id <- unname(op_id)
    if (length(ids) > 1) names(m) <- paste0(mr_label(s), ": ", names(m))
    partes[[length(partes) + 1]] <- m
    grupo <- c(grupo, rep(mr_label(s), ncol(m)))
    grupo_id <- c(grupo_id, rep(s$name, ncol(m)))
    opcion <- c(opcion, op); opcion_id <- c(opcion_id, op_id)
    ident <- c(ident, if (length(ids) > 1) paste0(s$name, ": ", op_id) else op_id)
  }
  for (v in unlist(spec$cross)) {
    need_var(d, v)
    f <- d[[v]]
    if (!is.factor(f)) stop(t_("Para cruzar, «%s» debe ser categórica (puedes agruparla en tramos en Datos).", var_label(d, v)))
    f <- droplevels(f)
    dm <- vapply(levels(f), function(l) ifelse(is.na(f), NA_integer_, as.integer(f == l)), integer(length(f)))
    dm <- as.data.frame(matrix(dm, nrow = length(f)), check.names = FALSE)
    names(dm) <- paste0(var_label(d, v), ": ", levels(f))
    partes[[length(partes) + 1]] <- dm
    grupo <- c(grupo, rep(var_label(d, v), ncol(dm)))
    grupo_id <- c(grupo_id, rep(v, ncol(dm)))
    opcion <- c(opcion, levels(f)); opcion_id <- c(opcion_id, levels(f))
    ident <- c(ident, paste0(v, ": ", levels(f)))
  }
  m <- do.call(cbind, partes)
  names(m) <- make.unique(names(m), sep = " ")
  list(m = m, grupo = grupo, ident = ident, grupo_id = grupo_id, opcion = opcion, opcion_id = opcion_id)
}

nz <- function(x) if (is.null(x) || length(x) == 0 || identical(x, "") || all(is.na(x))) NULL else x

compact <- function(x) x[!vapply(x, is.null, logical(1))]

# Número de conglomerados de la nube de puntos. Acepta "3", "2:4", "3, 5, 3", "auto" o "auto, 2:6"
# (el último es la solución principal). "0" = sin conglomerados; vacío = el valor de surScat (2).
# Devuelve NULL, un vector de enteros, o un vector de texto si incluye "auto".
parse_nclusters <- function(x) {
  if (is.null(x) || !length(x) || all(is.na(x))) return(NULL)
  # Informes antiguos guardaban un número (0 = sin indicar)
  if (is.numeric(x) && length(x) == 1 && x < 2) return(NULL)
  txt <- tolower(gsub("^\\s*c\\(|\\)\\s*$", "", paste(x, collapse = ",")))
  tok <- strsplit(txt, "[,;[:space:]]+")[[1]]
  tok <- tok[nzchar(tok)]
  if (!length(tok)) return(NULL)
  out <- list()
  for (t in tok) {
    if (t == "auto") out <- c(out, "auto")
    else if (grepl("^[0-9]+$", t)) out <- c(out, as.integer(t))
    else if (grepl("^[0-9]+:[0-9]+$", t)) {
      ab <- as.integer(strsplit(t, ":")[[1]])
      out <- c(out, as.list(ab[1]:ab[2]))
    } else stop(t_("No entiendo «%s» en el número de conglomerados. Usa, por ejemplo, 3 · 2:4 · 3, 5 · auto · auto, 2:6.", t))
  }
  v <- unlist(out)
  if (is.character(v)) v else as.integer(v)
}

# Métodos de conglomerados adicionales que se le piden a surScat: los marcados, siempre que haya
# grupos que hacer (no con 0 o 1 grupo). Con «auto» surScat los calcula para el número de grupos elegido.
extra_clusters <- function(spec) {
  nc <- tryCatch(parse_nclusters(spec$nclusters), error = function(e) NULL)
  extra <- intersect(spec$clusters, cluster_methods)
  if (length(extra) && (is.null(nc) || is.character(nc) || any(nc >= 2))) extra else character()
}

# Planos adicionales que se le piden a surScat. «mds» se acepta como otro nombre de «cmds».
extra_axes <- function(spec) {
  ax <- tolower(as.character(spec$axes))
  ax[ax == "mds"] <- "cmds"
  # Las rotaciones solo existen con componentes principales: en los otros análisis surScat las ignoraría
  pos <- if (isTRUE(spec$ftype %in% c("mca", "famd"))) axes_methods else c(axes_methods, axes_rotations)
  intersect(pos, ax)
}

# Nombre con el que surScat conoce el plano de cada método (el de «pca» es «cPC»)
axes_plane_name <- function(x) ifelse(x == "pca", "cPC", x)

# Plano al que se ajustan las copias de Procrustes: el elegido (spec$align) si está entre los pedidos;
# si no, el de por defecto (el primero).
axes_align_to <- function(spec) {
  a <- tolower(as.character(spec$align %||% ""))[1]
  a <- if (identical(a, "mds")) "cmds" else a
  if (!is.na(a) && nzchar(a) && a %in% extra_axes(spec)) axes_plane_name(a) else 1
}

# Entero positivo de un campo del formulario; vacío o NA = el valor por defecto.
axes_int <- function(x, default) {
  if (is.null(x) || !length(x) || is.na(x) || !nzchar(as.character(x))) return(default)
  v <- suppressWarnings(as.numeric(x)[1])
  if (is.na(v) || v < 1 || v != round(v)) stop(t_("Los factores de los ejes deben ser números enteros positivos (1, 2, 3…)."))
  as.integer(v)
}

# Qué va en un eje: un factor (su número; vacío = el de por defecto) o una variable (su nombre).
# Devuelve list(var, factor), con NA en lo que no es.
scat_eje <- function(x, default) {
  if (length(x) && !is.na(x[[1]]) && is.character(x) && nzchar(x[1]) && is.na(suppressWarnings(as.numeric(x[1]))))
    return(list(var = x[1], factor = NA_integer_))
  list(var = NA_character_, factor = axes_int(x, default))
}

# Las pasivas de la nube: las elegidas y las variables puestas en los ejes (salvo que ya sean activas)
scat_pasivas <- function(spec) {
  ejes <- c(scat_eje(spec$xaxis, 1L)$var, scat_eje(spec$yaxis, 2L)$var)
  setdiff(unique(c(as.character(unlist(spec$passive)), ejes[!is.na(ejes)])), spec$vars)
}

# Con los casos iguales juntos, en qué punto está cada caso completo (NA si su punto no se dibuja). Los
# puntos salen en el orden en que aparece cada combinación de respuestas; con muestra, netCoin dice cuáles.
scat_nodo_de_caso <- function(net, dd, vars, w = NULL) {
  ok <- stats::complete.cases(dd[c(vars, w)])
  k <- clave_casos(dd, vars, w)[ok]
  stats::setNames(match(match(k, unique(k)), attr(net, "sampledNodes") %||% seq_len(nrow(net$nodes))), rownames(dd)[ok])
}

# Los vectores del biplot vienen con el nombre de cada variable: se escribe su etiqueta (recortada si es muy
# larga). Con `solo_buenas`, fuera las que el plano apenas recoge (ajuste menor de 0,05), que se amontonan.
biplot_rotulado <- function(net, d, solo_buenas = FALSE, umbral = 0.05, largo = 40) {
  for (i in seq_along(net$vectors)) {
    it <- net$vectors[[i]]$items
    if (solo_buenas) it <- it[which(it$fit >= umbral), , drop = FALSE]
    et <- vapply(as.character(it$variable), function(v) var_label(d, v), "", USE.NAMES = FALSE)
    it$variable <- ifelse(nchar(et) > largo, paste0(substr(et, 1, largo - 1), "…"), et)
    net$vectors[[i]]$items <- it
  }
  net
}

# Paquetes que faltan para los conglomerados que no se han calculado (PAM y jerárquico)
paquetes_que_faltan <- function(metodos, hay = function(p) requireNamespace(p, quietly = TRUE), ftype = NULL) {
  pide <- list(pam = c("fpc", "cluster"), hclust = c("fpc", "dendextend"), latent = if (identical(ftype, "pca")) "mclust" else "poLCA")
  p <- unique(unlist(pide[metodos], use.names = FALSE))
  p[!vapply(p, hay, logical(1))]
}

# Planos pedidos que surScat no ha llegado a calcular (no hay plano con ese nombre). Lo habitual:
# NMF necesita datos sin valores negativos y se omite con variables tipificadas o con negativos.
# En surScat el plano de «pca» se llama «cPC»; los demás, como el método (las rotaciones, con el par de factores).
net_axes_omitidos <- function(net, spec) {
  pedidos <- extra_axes(spec)
  planos <- names(net$layouts)
  # Con 3 factores o más las rotaciones salen por pares de factores: «varimax 1-2», «varimax 1-3»…
  esta <- vapply(axes_plane_name(pedidos), function(p) any(planos == p | startsWith(planos, paste0(p, " "))), logical(1))
  pedidos[!esta]
}

# Métodos pedidos que surScat no ha llegado a calcular (no hay columna de grupos para ellos).
# Lo habitual: con más de 5000 casos omite pam y hclust, porque necesitan todas las distancias
# entre casos, y solo lo dice con un aviso.
net_clusters_omitidos <- function(net, spec) {
  pedidos <- extra_clusters(spec)
  nodos <- names(net$nodes)
  pedidos[!vapply(pedidos, function(m) length(columnas_de_metodo(nodos, m)) > 0, logical(1))]
}

# Las columnas de grupos de un método («pam(3)»; las latentes se llaman «LCA(3)» o «LPA(3)»)
columnas_de_metodo <- function(nombres, metodo) {
  grep(paste0("^", if (metodo == "latent") "L[CP]A" else metodo, "\\("), nombres, value = TRUE)
}

# «Colorear por»: una variable, o los grupos de otro método («g:pam»). Sin nada, los de K-medias (lo de netCoin).
scat_colorear <- function(net, color) {
  if (!length(color) || !nzchar(color[1])) return(net)
  col <- if (startsWith(color, "g:")) utils::tail(columnas_de_metodo(names(net$nodes), sub("^g:", "", color)), 1) else color
  if (length(col) && col %in% names(net$nodes)) net$options$nodeColor <- col
  net
}

# Lo que conviene avisar sobre el criterio elegido para el número de grupos (NULL si nada)
net_aviso_criterio <- function(net, spec) {
  if (!identical(spec$index, "bic") || !nclusters_auto(spec$nclusters)) return(NULL)
  if (identical(spec$ftype, "famd"))
    return(t_("Con variables activas de los dos tipos no hay BIC: se ha usado Calinski-Harabasz."))
  if (!length(scat_agrupaciones(net))) return(t_("Con el criterio BIC sale un solo grupo: no hay conglomerados que colorear."))
  usado <- names(attr(net, "clusterIndex"))[2]
  if (length(usado) && !identical(usado, "bic"))
    return(t_("No se ha podido calcular el BIC (suelen faltar variables o casos): se ha usado Calinski-Harabasz."))
  NULL
}

check_types <- function(d, vars, kind, min_need) {
  if (length(vars) < min_need) stop(t_("Elige al menos %s variables.", min_need))
  bad <- if (kind == "cat") vars[!vapply(d[vars], is.factor, logical(1))]
         else vars[!vapply(d[vars], is.numeric, logical(1))]
  if (length(bad)) {
    stop(if (kind == "cat") t_("Estas variables no son categóricas: ") else t_("Estas variables no son numéricas: "),
         paste(bad, collapse = ", "),
         if (kind == "cat") t_(". Puedes agruparlas en tramos en el paso Datos.") else ".")
  }
}

# Prepara datos y fórmulas para glmCoin: una ecuación por cada variable dependiente.
# `indep` son las variables explicativas; una dependiente no se explica a sí misma.
# Los casos con datos perdidos en cualquier variable se excluyen de todas las ecuaciones.
glm_prepare <- function(d, dep, indep, w = NULL) {
  dep <- unique(dep)
  usadas <- setdiff(indep, character())
  dd <- d[unique(c(dep, indep))]
  wt <- if (!is.null(w)) d[[w]]
  formulas <- character()
  for (dv in dep) {
    x <- setdiff(indep, dv)
    if (!length(x)) stop(t_("Elige al menos una variable explicativa distinta de «%s».", dv))
    y <- dd[[dv]]
    if (is.numeric(y)) {
      fam <- "gaussian"
      yname <- dv
    } else {
      y <- factor(y)
      if (nlevels(y) == 2) {
        fam <- "binomial"
        yname <- make.names(paste0(dv, "_", levels(y)[1]))
        dd[[yname]] <- as.numeric(y == levels(y)[1])
        if (!dv %in% usadas) dd[[dv]] <- NULL   # si explica a otra, se conserva
      } else {
        fam <- "multinomial"
        yname <- dv
      }
    }
    formulas <- c(formulas, paste(yname, "~", paste(x, collapse = " + "), ",", fam))
  }
  for (v in names(dd)) if (is.factor(dd[[v]])) dd[[v]] <- factor(dd[[v]], ordered = FALSE)
  ok <- stats::complete.cases(dd) & (if (is.null(wt)) TRUE else !is.na(wt))
  list(data = dd[ok, , drop = FALSE], weights = if (!is.null(wt)) wt[ok], formula = formulas)
}

# Evolución temporal ----------------------------------------------------------------------------
# Una fila por caso: nombre, inicio y fin (años, números o fechas), y grupo opcional.
time_periods <- function(d, spec) {
  for (k in c("name", "start", "end")) {
    if (!length(spec[[k]]) || !nzchar(spec[[k]])) {
      stop(t_(switch(k, name = "Elige la variable con el nombre de cada caso.", start = "Elige la variable de inicio.", "Elige la variable de fin.")))
    }
    need_var(d, spec[[k]])
  }
  tiempo <- function(v) {
    x <- d[[v]]
    if (inherits(x, c("Date", "POSIXct"))) return(as.Date(x))
    if (is.numeric(x)) return(x)
    y <- suppressWarnings(as.numeric(as.character(x)))
    if (sum(!is.na(y)) < 0.8 * sum(!is.na(x))) stop(t_("La variable %s no contiene años, números ni fechas.", v))
    y
  }
  ini <- tiempo(spec$start); fin <- tiempo(spec$end)
  if (inherits(ini, "Date") != inherits(fin, "Date")) stop(t_("El inicio y el fin tienen que ser del mismo tipo (los dos fechas o los dos números)."))
  nom <- as.character(d[[spec$name]])
  ok <- !is.na(ini) & !is.na(nom) & nzchar(nom)
  if (!any(ok)) stop(t_("Ningún caso tiene nombre e inicio."))
  hoy <- if (inherits(ini, "Date")) Sys.Date() else max(c(ini, fin), na.rm = TRUE)
  fin[is.na(fin)] <- hoy                                  # sin fin: sigue hasta hoy (o el último año)
  if (sum(ok) > 3000) stop(t_("Hay demasiados casos para una línea de tiempo (%s; máximo 3.000). Filtra antes los casos en el paso Datos.", fmt_int(sum(ok))))
  if (any(fin[ok] < ini[ok])) stop(t_("Hay casos que terminan antes de empezar: revisa las variables de inicio y fin."))
  p <- data.frame(nombre = make.unique(nom[ok], sep = " "), inicio = ini[ok], fin = fin[ok], stringsAsFactors = FALSE)
  if (length(spec$group) && nzchar(spec$group)) {
    need_var(d, spec$group)
    g <- as.character(d[[spec$group]])[ok]; g[is.na(g)] <- t_("(sin grupo)")
    p$grupo <- g
  }
  if (length(spec$info) && nzchar(spec$info)) {
    need_var(d, spec$info)
    p$info <- htmltools::htmlEscape(as.character(d[[spec$info]])[ok])
  }
  if (inherits(p$inicio, "Date")) { p$inicio <- format(p$inicio, "%Y-%m-%d"); p$fin <- format(p$fin, "%Y-%m-%d") }
  p
}

# Ecuaciones estructurales ---------------------------------------------------------------------
# Solo se aceptan las partes del lenguaje de lavaan que no ejecutan código:
#   latente =~ indicadores · dependiente ~ explicativas · a ~~ b
# con multiplicadores numéricos o etiquetas (0.5*x, a*x). No se permiten «:=», restricciones
# (==, <, >) ni funciones: lavaan las evaluaría como código de R.
# Nombre de variable en el modelo: una letra (con o sin acento) y después letras, números, «_» o «.»
sem_nombre <- "\\p{L}[\\p{L}\\p{M}\\p{N}_.]*"

sem_parse <- function(model) {
  txt <- gsub("#[^\n]*", "", enc2utf8(model %||% ""))
  partes <- trimws(unlist(strsplit(txt, "[\n;]")))
  partes <- partes[nzchar(partes)]
  if (!length(partes)) stop(t_("Escribe el modelo: al menos una relación (por ejemplo, satisfaccion ~ edad + ingresos)."))
  nombre <- sem_nombre
  termino <- paste0("(([0-9]+(\\.[0-9]+)?|NA|", nombre, ")\\s*\\*\\s*)?(", nombre, "|1)")
  patron <- paste0("^(", nombre, ")\\s*(=~|~~|~)\\s*(", termino, "(\\s*\\+\\s*", termino, ")*)$")
  out <- lapply(partes, function(l) {
    if (!grepl(patron, l, perl = TRUE)) {
      stop(t_("No se entiende esta línea del modelo: «%s». Usa solo =~ (variable latente), ~ (regresión) y ~~ (correlación).", l))
    }
    m <- regmatches(l, regexec(patron, l, perl = TRUE))[[1]]
    rhs <- trimws(strsplit(m[4], "+", fixed = TRUE)[[1]])
    rhs <- sub(".*\\*\\s*", "", rhs)
    list(lhs = m[2], op = m[3], rhs = rhs[rhs != "1"], line = l)
  })
  out
}

# Cuando R arranca sin UTF-8 (puede pasar en un servidor) lavaan no entiende las letras con acento: los
# nombres que las llevan se le pasan con un alias. Devuelve las líneas y, por alias, el nombre original.
sem_alias <- function(lineas) {
  m <- gregexpr(sem_nombre, lineas, perl = TRUE)
  nombres <- unique(unlist(regmatches(lineas, m)))
  raros <- nombres[vapply(nombres, function(x) any(utf8ToInt(x) > 127), logical(1))]
  alias <- if (length(raros)) paste0("v_caring", seq_along(raros)) else character()
  regmatches(lineas, m) <- lapply(regmatches(lineas, m), function(x) {
    i <- match(x, raros)
    x[!is.na(i)] <- alias[i[!is.na(i)]]
    x
  })
  list(lineas = lineas, alias = stats::setNames(raros, alias))
}

# De alias a nombre original
sem_original <- function(x, alias) {
  i <- match(x, names(alias))
  x[!is.na(i)] <- unname(alias)[i[!is.na(i)]]
  x
}

# Estimaciones, parámetros y R² de lavaan con los nombres originales
sem_pe <- function(fit) {
  pe <- lavaan::parameterEstimates(fit, standardized = TRUE)
  pe$lhs <- sem_original(pe$lhs, attr(fit, "alias")); pe$rhs <- sem_original(pe$rhs, attr(fit, "alias"))
  pe
}

sem_partable <- function(fit) {
  pt <- lavaan::parTable(fit)
  pt$lhs <- sem_original(pt$lhs, attr(fit, "alias")); pt$rhs <- sem_original(pt$rhs, attr(fit, "alias"))
  pt
}

sem_r2 <- function(fit) {
  r2 <- tryCatch(lavaan::lavInspect(fit, "r2"), error = function(e) NULL)
  if (!length(r2)) return(numeric())
  stats::setNames(as.numeric(r2), sem_original(names(r2), attr(fit, "alias")))
}

sem_fit <- function(d, model, weight = NULL) {
  if (!requireNamespace("lavaan", quietly = TRUE)) stop(t_("Falta el paquete lavaan para los modelos de ecuaciones estructurales."))
  ps <- sem_parse(model)
  latentes <- unique(vapply(Filter(function(p) p$op == "=~", ps), `[[`, "", "lhs"))
  usadas <- unique(c(unlist(lapply(ps, function(p) c(p$lhs, p$rhs)))))
  observadas <- setdiff(usadas, latentes)
  falta <- setdiff(observadas, names(d))
  if (length(falta)) stop(t_("Estas variables no existen: %s. Las variables latentes se definen con =~.", paste(falta, collapse = ", ")))
  if (length(intersect(latentes, names(d)))) stop(t_("El nombre de una variable latente no puede coincidir con el de una variable de los datos: %s.", paste(intersect(latentes, names(d)), collapse = ", ")))
  dd <- d[observadas]
  for (v in observadas) {
    x <- dd[[v]]
    if (is.factor(x)) {
      if (nlevels(x) == 2 || is.ordered(x) || nlevels(x) <= 11) dd[[v]] <- as.numeric(as.integer(x))
      else stop(t_("La variable %s es categórica con muchas categorías: no puede entrar en el modelo.", v))
    } else if (!is.numeric(x)) stop(t_("La variable %s no es numérica.", v))
  }
  al <- sem_alias(vapply(ps, `[[`, "", "line"))
  names(dd) <- ifelse(names(dd) %in% al$alias, names(al$alias)[match(names(dd), al$alias)], names(dd))
  args <- list(model = paste(al$lineas, collapse = "\n"), data = dd, missing = "ml")
  if (!is.null(weight)) {
    dd$.peso <- d[[weight]]
    args$data <- dd[!is.na(dd$.peso) & dd$.peso > 0, , drop = FALSE]
    args$sampling.weights <- ".peso"
    args$estimator <- "MLR"
  }
  avisos <- character()
  fit <- withCallingHandlers(tryCatch(do.call(lavaan::sem, args), error = function(e) {
    stop(t_("lavaan no ha podido estimar el modelo: %s", conditionMessage(e)))
  }), warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") })
  if (!isTRUE(lavaan::lavInspect(fit, "converged"))) stop(t_("El modelo no converge. Prueba con menos variables o revisa las relaciones."))
  attr(fit, "avisos") <- avisos
  attr(fit, "alias") <- al$alias
  attr(fit, "datos") <- args$data
  fit
}

# Red del modelo a partir de las estimaciones de lavaan (como pathCoin, pero también con
# las variables latentes, sus indicadores y las correlaciones que se piden en el modelo).
sem_graph <- function(fit, ps) {
  rel <- sem_relaciones(sem_pe(fit), ps)
  if (!nrow(rel)) stop(t_("El modelo no tiene relaciones que dibujar."))
  links <- data.frame(
    Source = rel$Source, Target = rel$Target, relacion = rel$relacion,
    b = round(rel$b, 3), se = round(rel$se, 3), z = round(rel$z, 2), pvalue = round(rel$p, 4),
    beta = round(rel$beta, 3), stringsAsFactors = FALSE)
  links$`|beta|` <- abs(links$beta)
  links$texto <- fmt_num(links$beta, 2)
  # una correlación no tiene dirección: una flecha en cada sentido y el valor escrito en una sola
  cor <- links[links$relacion == "Correlación", , drop = FALSE]
  if (nrow(cor)) {
    vuelta <- cor
    vuelta$Source <- cor$Target; vuelta$Target <- cor$Source; vuelta$texto <- ""
    links <- rbind(links, vuelta)
  }
  latentes <- unique(rel$Source[rel$relacion == "Carga factorial"])
  nombres <- unique(c(links$Source, links$Target))
  nodes <- data.frame(nombre = nombres, tipo = ifelse(nombres %in% latentes, "Latente", "Observada"), stringsAsFactors = FALSE)
  r2 <- sem_r2(fit)
  nodes$R2 <- if (length(r2)) round(unname(r2[nodes$nombre]), 3) else NA
  list(nodes = nodes, links = links, layout = sem_layout(nodes$nombre, links, latentes))
}

# Disposición de izquierda a derecha: las explicativas a la izquierda, después lo que
# explican; los indicadores de cada variable latente, en la columna siguiente a ella.
sem_layout <- function(nombres, links, latentes) {
  reg <- links[links$relacion == "Regresión", , drop = FALSE]
  carga <- links[links$relacion == "Carga factorial", , drop = FALSE]
  indicadores <- setdiff(unique(carga$Target), c(reg$Target, reg$Source, latentes))
  estructurales <- setdiff(nombres, indicadores)
  nivel <- stats::setNames(rep(0, length(estructurales)), estructurales)
  for (it in seq_along(estructurales)) {               # camino más largo (sin ciclos infinitos)
    for (k in seq_len(nrow(reg))) {
      a <- reg$Source[k]; b <- reg$Target[k]
      if (a %in% estructurales && b %in% estructurales) nivel[b] <- max(nivel[b], nivel[a] + 1)
    }
  }
  x <- stats::setNames(numeric(length(nombres)), nombres)
  y <- x
  x[estructurales] <- 2 * nivel[estructurales]
  for (i in indicadores) {
    padre <- carga$Source[carga$Target == i][1]
    x[i] <- 2 * nivel[padre] + 1
  }
  # dentro de cada columna, repartidos de arriba abajo; los indicadores, junto a su latente
  orden <- function(v) {
    padre <- carga$Source[match(v, carga$Target)]
    ifelse(is.na(padre), v, paste(padre, v))
  }
  for (cx in unique(x)) {
    en <- names(x)[x == cx]
    en <- en[order(orden(en))]
    y[en] <- if (length(en) == 1) 0 else seq(1, -1, length.out = length(en)) * min(1, length(en) / 4)
  }
  mx <- max(x)
  if (mx > 0) x <- x / mx * 2 - 1
  sem_separar(x, y, links$Source, links$Target)
}

# Aparta los nodos que caen sobre una flecha que no es suya: en una mediación (x → m → y y además x → y)
# los tres quedan en línea y la flecha directa no se ve. Se mueve lo menos posible: arriba o abajo y, si la
# flecha es vertical (dos variables de la misma columna), a un lado. Devuelve las coordenadas.
sem_separar <- function(x, y, de, a, margen = 0.15) {
  i <- match(de, names(x)); j <- match(a, names(x))
  encima <- function(v, x, y) {                # cuántas flechas ajenas pasan por el nodo v
    dx <- x[j] - x[i]; dy <- y[j] - y[i]
    l2 <- dx^2 + dy^2
    t <- ((x[v] - x[i]) * dx + (y[v] - y[i]) * dy) / l2
    d <- abs((x[v] - x[i]) * dy - (y[v] - y[i]) * dx) / sqrt(l2)
    sum(i != v & j != v & t > 0.01 & t < 0.99 & d < margen, na.rm = TRUE)
  }
  todos <- function(x, y) vapply(seq_along(x), encima, numeric(1), x = x, y = y)
  conflictos <- function(x, y) sum(todos(x, y)) + sum(stats::dist(cbind(x, y)) < margen)
  # movimientos, del preferido al último
  pasos <- data.frame(x = c(0, 0, -0.3, 0.3, 0, 0, 0, 0), y = c(0.4, -0.4, 0, 0, 0.8, -0.8, 1.2, -1.2))
  for (vez in seq_len(2 * length(x))) {
    tapan <- which(todos(x, y) > 0)
    if (!length(tapan)) break
    pruebas <- expand.grid(v = tapan, k = seq_len(nrow(pasos)))
    quedan <- mapply(function(v, k) {
      x[v] <- x[v] + pasos$x[k]; y[v] <- y[v] + pasos$y[k]
      conflictos(x, y)
    }, pruebas$v, pruebas$k)
    if (min(quedan) >= conflictos(x, y)) break
    m <- which.min(quedan)
    v <- pruebas$v[m]; k <- pruebas$k[m]
    x[v] <- x[v] + pasos$x[k]; y[v] <- y[v] + pasos$y[k]
  }
  cbind(x, y)
}

net_summary <- function(net) {
  if (es_arbol(net)) return(list(nodes = attr(net, "arbol")$nodos, links = 0))
  if (inherits(net, "timeCoin")) return(list(nodes = nrow(net$periods), links = 0))
  n <- if (!is.null(net$nodes)) nrow(net$nodes) else NA
  l <- if (!is.null(net$links)) nrow(net$links) else 0
  # En las ecuaciones estructurales cada correlación lleva dos flechas, pero es una sola relación
  if (!is.null(attr(net, "sem"))) l <- nrow(attr(net, "sem")$relaciones)
  # En la regresión, glmCoin guarda todos los enlaces y nodos y marca como «hidden» los que se filtran
  # (no significativos, negativos, sin enlaces): solo cuentan los visibles.
  if (!is.null(net$equations)) {
    if (!is.null(net$links$hidden)) l <- sum(!as.logical(net$links$hidden))
    if (!is.null(net$nodes$hidden)) n <- sum(!as.logical(net$nodes$hidden))
  }
  list(nodes = n, links = l)
}

# Renderizado -------------------------------------------------------------------------

# rD3plot colorea los enlaces con signo de rojo (negativos) a verde (positivos) y no tiene un argumento
# para cambiarlo: se cambia en la página ya generada. `escala` es una de las de rD3plot («BuWhOr» va de
# azul, negativos, a naranja, positivos). Se puede elegir otra pulsando la barra de color del gráfico.
escala_enlaces <- function(html, escala) {
  if (is.null(escala)) return(html)
  sub('options.colorScalelinkColor = "RdWhGn";', sprintf('options.colorScalelinkColor = "%s";', escala),
      html, fixed = TRUE)
}

# Genera la red como un único HTML autocontenido (sin archivos externos).
net_render_html <- function(net, out_file) {
  if (es_arbol(net)) return(arbol_render_html(net, out_file))
  tmp <- tempfile("red-")
  # netCoin abre la página en el navegador cuando R es interactivo: aquí solo se quiere el
  # archivo (la red se ve dentro de caring2; pantalla completa y descarga usan este HTML).
  old <- options(browser = function(url, ...) invisible(NULL))
  on.exit({ options(old); unlink(tmp, recursive = TRUE) })
  suppressMessages(utils::capture.output(plot(net, dir = tmp)))
  html <- escala_enlaces(inline_html(tmp), attr(net, "escala_enlaces"))
  writeLines(html, out_file, useBytes = TRUE)
  invisible(out_file)
}

data_uri <- function(path, mime) {
  paste0("data:", mime, ";base64,", base64enc::base64encode(path))
}

inline_html <- function(dir) {
  # leer_texto() lee los bytes tal cual: readLines() en Windows se come los 0x1A de plotly.min.js
  read <- function(p) leer_texto(p)
  html <- read(file.path(dir, "index.html"))
  # CSS (con las fuentes incrustadas)
  for (m in regmatches(html, gregexpr('<link[^>]*href="([^"]+\\.css)"[^>]*>(</link>)?', html))[[1]]) {
    href <- sub('.*href="([^"]+)".*', "\\1", m)
    css <- read(file.path(dir, href))
    cssdir <- dirname(file.path(dir, href))
    for (u in unique(regmatches(css, gregexpr("url\\(([^)]+\\.woff2)\\)", css))[[1]])) {
      f <- sub("url\\(([^)]+)\\)", "\\1", u)
      css <- gsub(u, paste0("url(", data_uri(file.path(cssdir, f), "font/woff2"), ")"), css, fixed = TRUE)
    }
    html <- sub(m, paste0("<style>\n", css, "\n</style>"), html, fixed = TRUE)
  }
  # JavaScript
  for (m in regmatches(html, gregexpr('<script src="([^"]+)"></script>', html))[[1]]) {
    src <- sub('.*src="([^"]+)".*', "\\1", m)
    js <- read(file.path(dir, src))
    icons <- file.path(dir, "stats-icons")
    if (dir.exists(icons)) {
      for (f in list.files(icons)) {
        js <- gsub(paste0("stats-icons/", f), data_uri(file.path(icons, f), "image/png"), js, fixed = TRUE)
      }
    }
    js <- gsub("</script", "<\\/script", js, fixed = TRUE)
    html <- sub(m, paste0("<script>\n", js, "\n</script>"), html, fixed = TRUE)
  }
  html
}

# Genera el HTML interactivo y una imagen PNG sin controles. Devuelve las rutas.
net_render <- function(net, html_file, png_file = NULL) {
  net_render_html(net, html_file)
  if (es_arbol(net)) return(list(html = html_file, png = if (!is.null(png_file)) arbol_png(net, png_file)))
  png <- NULL
  if (!is.null(png_file)) {
    clean <- net
    if (!is.null(clean$options)) clean$options$controls <- 0
    tmp <- tempfile(fileext = ".html")
    on.exit(unlink(tmp))
    ok <- tryCatch({ net_render_html(clean, tmp); TRUE }, error = function(e) FALSE)
    if (ok) png <- net_render_png(tmp, png_file)
  }
  list(html = html_file, png = png)
}

# Captura una imagen PNG de la red (para miniaturas, PowerPoint y Word).
# Necesita Chrome/Chromium; si no está disponible devuelve NULL.
net_render_png <- function(html_file, png_file, width = 1200, height = 750) {
  .caring$png_error <- NULL
  ok <- tryCatch({
    suppressMessages(webshot2::webshot(paste0("file://", normalizePath(html_file)), png_file,
                                       vwidth = width, vheight = height, delay = 1.5, zoom = 2, quiet = TRUE))
    crop_net_png(png_file)
    file.exists(png_file)
  }, error = function(e) {
    message("No se pudo capturar la imagen de la red: ", conditionMessage(e))   # queda en el registro del servidor
    png_registrar_error(e)
    FALSE
  })
  if (!ok && is.null(.caring$png_error)) .caring$png_error <- t_("Chrome no ha creado el archivo de la imagen.")
  if (ok) png_file else NULL
}

# Motivo del último fallo al crear una imagen con Chrome (red o tabla); NULL si no ha habido.
png_registrar_error <- function(e) {
  msg <- error_es(e)
  .caring$png_error <- if (grepl(t_("detalle técnico"), msg, fixed = TRUE)) msg
                       else paste0(msg, t_(" (detalle técnico: %s)", trimws(conditionMessage(e))))
  invisible(NULL)
}
png_ultimo_error <- function() .caring$png_error

# Aviso en pantalla cuando no se ha podido crear la imagen de un resultado (lo más habitual: en el servidor
# no hay Chrome o Chromium, o no funciona para el usuario que ejecuta la aplicación). El resultado se guarda
# igualmente: en el editor de informes saldrá un recuadro gris con su título, y sin imagen no se puede
# exportar a PowerPoint, Word ni PDF. `png` es la ruta de la imagen (o NULL).
avisar_sin_imagen <- function(png, que = "El resultado") {
  if (!is.null(png) && file.exists(png)) return(invisible(FALSE))
  shiny::showNotification(type = "warning", duration = 30,
    paste0(t_("%s se ha guardado, pero sin imagen: no se ha podido crear con Chrome. ", t_(que)),
           t_("En Informes saldrá un recuadro gris y no podrás exportarlo a PowerPoint, Word ni PDF. "),
           t_("Avisa a quien administre el servidor: hace falta Google Chrome o Chromium. "),
           png_ultimo_error() %||% ""))
  invisible(TRUE)
}

# Recorta la captura: quita la barra del título y el sello inferior de la página de
# netCoin y el espacio en blanco alrededor de la red, dejando un margen pequeño.
crop_net_png <- function(png_file, header = 37, footer = 32, margin = 24, zoom = 2) {
  if (!requireNamespace("magick", quietly = TRUE)) return(invisible(png_file))
  tryCatch({
    img <- magick::image_read(png_file)
    info <- magick::image_info(img)
    h <- info$height - (header + footer) * zoom
    if (h < 50) return(invisible(png_file))
    img <- magick::image_crop(img, magick::geometry_area(info$width, h, 0, header * zoom))
    img <- magick::image_trim(img, fuzz = 4)
    img <- magick::image_border(img, "white", paste0(margin * zoom, "x", margin * zoom))
    magick::image_write(img, png_file, format = "png")
  }, error = function(e) NULL)
  invisible(png_file)
}
