# El «Código R» de las redes de Análisis: R y netCoin (sin caring2), con la misma red que se ve

# Lo que ve el script: R, netCoin y lavaan. Sin library(), que taparía funciones de caring2 en las pruebas siguientes.
entorno_red <- function(datos) {
  exportar <- function(pkg) {
    n <- getNamespaceExports(pkg)
    setNames(lapply(n, getExportedValue, ns = pkg), n)
  }
  funciones <- exportar("netCoin")
  if (requireNamespace("lavaan", quietly = TRUE)) funciones <- c(exportar("lavaan"), funciones)
  e <- new.env(parent = list2env(funciones, parent = as.environment("package:stats")))
  e$datos <- datos
  e
}

igual_red <- function(codigo, datos, vista, info) {
  testthat::expect_false(grepl("caring2::", codigo), info = info)
  sin_cargar <- gsub("\n(library\\([a-zA-Z]+\\)|plot\\(red\\)[^\n]*|summary\\(ajuste[^\n]*)", "", codigo)
  e <- entorno_red(datos)
  set.seed(1)
  suppressWarnings(eval(parse(text = sin_cargar, encoding = "UTF-8"), e))
  red <- e$red
  testthat::expect_equal(class(red), class(vista), info = info)
  for (k in c("nodes", "links", "periods", "vectors")) {
    testthat::expect_equal(red[[k]], vista[[k]], info = paste(info, k), ignore_attr = TRUE)
  }
  for (k in c("nodeName", "nodeLabel", "nodeColor", "main", "note", "community", "cex")) {
    testthat::expect_equal(red$options[[k]], vista$options[[k]], info = paste(info, k))
  }
}

test_that("el código de cada tipo de red da lo mismo que la pantalla", {
  d <- read_any(demo_sav())
  env <- new.env()
  eval(parse(text = recipe_to_code(list(), demo_sav()), encoding = "UTF-8"), env)
  nube <- list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet"), nclusters = "3")
  pca <- list(type = "factorial", ftype = "pca", vars = c("edad", "ingresos", "ideologia"), nclusters = 2)
  casos <- list(
    coincidencias = list(type = "coincidencias", vars = c("genero", "educacion", "internet"), pmax = 0.5),
    coincidencias2 = list(type = "coincidencias", vars = c("genero", "region", "educacion"), pmax = 0.5, weight = "peso",
                          otros = "Jaccard", min_freq = 3, community = "louvain", layout = c("circle", "star"),
                          title = "Una \"red\"", labels = "categoria", bonferroni = TRUE, degree = 1),
    original = list(type = "coincidencias", vars = c("genero", "internet"), pmax = 0.5, labels = "original"),
    correlaciones = list(type = "correlaciones", vars = c("edad", "ingresos", "confianza_ciencia", "ideologia"), pmax = 1),
    correlaciones2 = list(type = "correlaciones", vars = c("edad", "ingresos", "ideologia"), pmax = 0.5,
                          method = "spearman", otros = "pearson", pairwise = TRUE, weight = "peso"),
    loglineal = list(type = "loglineal", vars = c("genero", "educacion", "internet"), pmax = 0.5, weight = "peso"),
    loglineal2 = list(type = "loglineal", vars = c("genero", "educacion", "internet"), pmax = 1, twotails = TRUE),
    regresion = list(type = "regresion", vars = c("edad", "genero", "educacion"), dep = c("satisfaccion", "internet"), pmax = 0.5),
    regresion2 = list(type = "regresion", vars = c("edad", "internet"), dep = "region", pmax = 1, weight = "peso",
                      hide_neg = FALSE, isolated = FALSE),
    nube = nube,
    nube2 = c(nube, list(passive = c("region", "edad"), xaxis = "edad", overlap = "patterns", weight = "peso",
                         biplot_act = TRUE, biplot_pas = TRUE, biplot_fit = TRUE, axes = "tsne", maxn = 500)),
    nube3 = c(pca, list(overlap = "jitter", clusters = "kmeans", axes = c("varimax", "cmds"), procrustes = TRUE,
                        biplot_act = TRUE, yaxis = 3, nfactors = 3, scale_axes = FALSE)),
    nube4 = list(type = "factorial", ftype = "famd", vars = c("genero", "internet", "edad", "ingresos"), nclusters = "3",
                 passive = "prensa", biplot_act = TRUE, weight = "peso"),
    sem = list(type = "trayectorias", model = "conf =~ confianza_ciencia + satisfaccion + ideologia\nconf ~ edad + ingresos\nedad ~~ ingresos"),
    sem2 = list(type = "trayectorias", model = "confianza_ciencia ~ edad + genero", weight = "peso", layout = "circle"))
  for (k in names(casos)) {
    s <- casos[[k]]
    if (s$type == "trayectorias" && !requireNamespace("lavaan", quietly = TRUE)) next
    s$weight <- s$weight %||% ""
    set.seed(1)
    vista <- suppressWarnings(net_build(d, s))
    igual_red(net_code(s, d, vista), env$datos, vista, k)
  }
})

test_that("el código de Evolución temporal da los mismos periodos", {
  d <- data.frame(name = c("A", "B", "C", "A", NA), birth = c(1600, 1650, 1700, 1710, 1720),
                  death = c(1660, NA, 1780, 1790, 1800), school = c("x", "y", NA, "x", "y"),
                  nota = c("<a>", "b", "c", "d", "e"), stringsAsFactors = FALSE)
  attr(d$school, "label") <- "Escuela"
  s <- list(type = "evolucion", name = "name", start = "birth", end = "death", group = "school", info = "nota")
  igual_red(net_code(s, d), d, net_build(d, s), "números")
  d$birth <- as.Date(paste0(d$birth, "-01-01")); d$death <- as.Date(ifelse(is.na(d$death), NA, paste0(d$death, "-05-01")))
  s <- list(type = "evolucion", name = "name", start = "birth", end = "death", title = "Fechas")
  igual_red(net_code(s, d), d, net_build(d, s), "fechas")
})

test_that("la versión con caring2 da la misma red, también con conjuntos de respuesta múltiple", {
  receta <- list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias",
                      vars = c("internet", "prensa", "tv"), value = "Sí"))
  d <- apply_recipe(read_any(demo_sav()), receta)
  env <- new.env()
  eval(parse(text = recipe_to_code(receta, demo_sav()), encoding = "UTF-8"), env)
  casos <- list(
    coincidencias = list(type = "coincidencias", vars = c("genero", "region", "educacion"), pmax = 0.5, weight = "peso",
                         otros = "Jaccard", min_freq = 3, layout = c("circle", "star"), title = "Una \"red\"", degree = 1),
    incidencias = list(type = "multiple", vars = c("mr:medios", "aficiones"), sep = ";", cross = "genero", pmax = 0.5,
                       weight = "peso", labels = "etiqueta", bonferroni = TRUE),
    nube = list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet"), nclusters = "3",
                passive = "region", xaxis = "edad", overlap = "patterns", weight = ""))
  for (k in names(casos)) {
    s <- casos[[k]]
    codigo <- net_code_caring(s, d)
    e <- new.env(parent = as.environment("package:stats"))
    e$datos <- env$datos
    set.seed(1)
    suppressWarnings(eval(parse(text = sub("\nplot\\(red\\)[^\n]*", "", codigo), encoding = "UTF-8"), e))
    set.seed(1)
    vista <- suppressWarnings(net_build(d, s))
    for (x in c("nodes", "links")) expect_equal(e$red[[x]], vista[[x]], ignore_attr = TRUE, info = paste(k, x))
  }
})
