nube <- function(ftype, ...) {
  d <- read_any(demo_sav())
  spec <- c(list(type = "factorial", ftype = ftype, nclusters = "3", clusters = "hclust",
                 vars = if (ftype == "pca") c("edad", "ingresos", "ideologia", "confianza_ciencia") else c("genero", "internet", "prensa", "tv"),
                 passive = c("region", "satisfaccion")), list(...))
  list(d = d, spec = spec, net = suppressWarnings(net_build(d, spec)))
}

test_that("nube de puntos: las contribuciones de cada eje suman 100, también rotadas", {
  x <- nube("pca", nfactors = 3, axes = "varimax", weight = "peso")
  sols <- scat_soluciones(x$net, x$spec)
  expect_equal(length(sols), 4)                       # sin rotar y los tres pares de varimax
  for (s in names(sols)) {
    t <- scat_contrib(x$d, x$net, x$spec, s)$tab
    expect_equal(c(sum(t$p1), sum(t$p2)), c(100, 100))
    expect_equal(nrow(scat_varianza(x$net, x$spec, s)$tab), 2)
  }
})

test_that("nube de puntos: perfil, rasgos y cruce de los grupos", {
  x <- nube("pca", weight = "peso")
  a <- scat_agrupaciones(x$net)
  expect_equal(length(a), 2)
  for (g in a) {
    p <- scat_perfil(x$d, x$net, x$spec, grupo = g)
    expect_match(p$cols[[5]]$name, "^Grupo [0-9]+\nn = [0-9.]+\n[0-9,]+%$")
    expect_equal(sum(startsWith(p$tab$c1, "Eje ")), 2)
    # el total de cada variable cualitativa suma 100%
    cual <- p$tab[p$tab$c3 == "%", ]
    expect_equal(as.numeric(tapply(cual$g1, cual$c1, sum)), rep(100, length(unique(cual$c1))))
    expect_true(all(scat_rasgos(x$d, x$net, x$spec, g)$tab$c8 < 0.05))
  }
  cr <- scat_cruce(x$net, x$spec)$tab
  expect_equal(unname(rowSums(cr[grep("^p", names(cr))])), rep(100, nrow(cr)))
  expect_null(scat_categorias(x$d, x$net, x$spec))    # solo en correspondencias
})

test_that("nube de puntos: correspondencias, categorías y muestra dibujada", {
  x <- nube("mca", maxn = 500)
  t <- scat_contrib(x$d, x$net, x$spec)$tab
  expect_equal(sum(t$p1), 100)
  expect_true(all(c("Activa", "Pasiva") %in% scat_categorias(x$d, x$net, x$spec)$tab$c3))
  expect_match(scat_muestra_nota(x$d, x$spec, x$net), "500")
})

test_that("nube de puntos: las tablas se dibujan, se guardan y se rehacen", {
  dir <- withr::local_tempdir()
  claves <- c("scat_contrib", "scat_perfil", "scat_varianza", "scat_rasgos", "scat_categorias", "scat_cruce")
  r <- probar_tabla_modulo(list(type = "factorial", f_type = "mca", vars = c("genero", "internet", "prensa", "tv"),
                                nclusters = "3", clusters = "hclust"),
                           stats::setNames(vector("list", 6), claves) |> lapply(function(x) NULL), dir)
  expect_match(r$html, "Tablas que se muestran")
  expect_match(r$html, "Orden inicial")
  # las de los factores van antes que las de los grupos, con la varianza la primera
  expect_equal(names(tablas_de("factorial")), c("scat_varianza", "scat_contrib", "scat_categorias", "scat_perfil", "scat_rasgos", "scat_cruce"))
  expect_equal(length(r$res), 6)
  expect_equal(refresh_results(dir, read_any(demo_sav()), "otro"), 6)
})

test_that("nube de puntos: las tablas largas se filtran por una o varias variables", {
  x <- nube("mca")
  pv <- tablas_de("factorial")
  genero <- var_label(x$d, "genero"); region <- var_label(x$d, "region")
  filtrada <- function(k, sel) pv[[k]]$df(x$d, x$net, c(x$spec, list(scat_filtro = sel)), NULL)
  expect_equal(unique(filtrada("scat_categorias", genero)$Variable), genero)
  expect_setequal(filtrada("scat_perfil", c(genero, region))$Variable, c(genero, region))
  expect_true(all(startsWith(filtrada("scat_perfil", scat_ejes)$Variable, "Eje ")))
  expect_true(all(filtrada("scat_rasgos", genero)$Variable == genero))
  expect_gt(nrow(filtrada("scat_categorias", NULL)), nrow(filtrada("scat_categorias", genero)))
  expect_true(all(c(genero, region) %in% pv$scat_perfil$filtro(x$d, x$net, x$spec)))
  expect_null(pv$scat_contrib$filtro)
})

test_that("nube de puntos: biplot con etiquetas, solo las pedidas, y ajuste de cada categoría", {
  sin <- nube("mca")
  expect_length(sin$net$vectors, 0)                              # informes antiguos: sin biplot
  x <- nube("mca", biplot_act = TRUE)
  it <- x$net$vectors[[1]]$items
  expect_setequal(unique(it$variable), vapply(x$spec$vars, function(v) var_label(x$d, v), "", USE.NAMES = FALSE))
  todas <- nube("mca", biplot_act = TRUE, biplot_pas = TRUE)$net$vectors[[1]]$items
  expect_gt(nrow(todas), nrow(it))
  buenas <- nube("mca", biplot_act = TRUE, biplot_pas = TRUE, biplot_fit = TRUE)$net$vectors[[1]]$items
  expect_true(all(buenas$fit >= 0.05))
  expect_lt(nrow(buenas), nrow(todas))
  # el ajuste de la tabla es el mismo que calcula netCoin para el biplot
  t <- scat_categorias(x$d, x$net, x$spec)$tab
  k <- match(paste(it$variable, it$category), paste(t$c1, t$c2))
  expect_equal(t$c7[k], it$fit, tolerance = 1e-6)
})

test_that("nube de puntos: se sabe qué paquetes faltan para PAM y jerárquico", {
  expect_equal(paquetes_que_faltan(c("pam", "hclust"), hay = function(p) p == "cluster"), c("fpc", "dendextend"))
  expect_length(paquetes_que_faltan("kmeans"), 0)
  expect_length(paquetes_que_faltan(character()), 0)
})
