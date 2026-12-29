# Nube de puntos: puntos que se tapan (separar o juntar) y variables en los ejes

nube <- function(ftype = "mca", ..., d = read_any(demo_sav())) {
  spec <- c(list(type = "factorial", ftype = ftype, nclusters = "3",
                 vars = if (ftype == "pca") c("edad", "ingresos", "ideologia", "confianza_ciencia") else c("genero", "internet", "educacion", "tv"),
                 passive = "region"), list(...))
  list(d = d, spec = spec, net = suppressWarnings(net_build(d, spec)))
}
# Todas las tablas de la nube
tablas <- function(x) list(
  contrib = scat_contrib(x$d, x$net, x$spec), varianza = scat_varianza(x$net, x$spec),
  perfil = scat_perfil(x$d, x$net, x$spec), rasgos = scat_rasgos(x$d, x$net, x$spec),
  categorias = scat_categorias(x$d, x$net, x$spec))

test_that("juntar los casos iguales no cambia las tablas, con y sin pesos", {
  for (w in list(NULL, "peso")) {
    a <- nube(weight = w, clusters = "hclust")
    b <- nube(weight = w, clusters = "hclust", overlap = "patterns")
    expect_lt(nrow(b$net$nodes), nrow(a$net$nodes))
    expect_equal(sum(scat_casos(b$net, b$spec)$casos), nrow(a$net$nodes))
    if (is.null(w)) expect_equal(scat_casos(b$net, b$spec)$casos, as.numeric(b$net$nodes$n))
    ta <- tablas(a); tb <- tablas(b)
    for (k in names(ta)) expect_equal(tb[[k]]$tab, ta[[k]]$tab, info = paste(k, w), tolerance = 1e-6)
  }
})

test_that("juntar y separar: se guardan en los datos los mismos valores que sin tocar los puntos", {
  base <- nube(clusters = "pam")
  o <- puntuaciones_opciones(base$d, base$net, base$spec)
  ref <- apply_recipe(base$d, list(paso_puntuaciones(base$d, base$net, base$spec, o)))
  for (ov in c("patterns", "jitter")) for (mx in list(NULL, 20)) {
    x <- nube(clusters = "pam", overlap = ov, maxn = mx)
    d <- apply_recipe(x$d, list(paso_puntuaciones(x$d, x$net, x$spec, puntuaciones_opciones(x$d, x$net, x$spec))))
    for (v in c("F1", "F2", "grupos_3")) expect_equal(d[[v]], ref[[v]], info = paste(ov, mx, v))
    # PAM: los mismos grupos, numerados como se ven (con muestra netCoin puede numerarlos de otra forma)
    expect_equal(sum(table(d$grupos_pam_3, ref$grupos_pam_3) > 0), 3, info = paste(ov, mx))
    nc <- attr(x$net, "nodoCaso")
    punto <- if (is.null(nc)) seq_len(nrow(x$net$nodes)) else nc[!is.na(nc)]
    caso <- if (is.null(nc)) as.character(x$net$nodes[[x$net$options$nodeName]]) else names(punto)
    expect_equal(as.integer(d$grupos_pam_3[match(caso, rownames(x$d))]), numero_grupo(x$net$nodes[["pam(3)"]][punto]), info = paste(ov, mx))
    for (t in tablas(x)) expect_true(is.null(t) || nrow(t$tab) > 0)
  }
})

test_that("juntar con muestra: la nota habla de puntos", {
  x <- nube(overlap = "patterns", maxn = 20)
  expect_equal(nrow(x$net$nodes), 20)
  expect_match(scat_muestra_nota(x$d, x$spec, x$net), "puntos que se dibuja")
})

test_that("una variable en un eje: tablas del otro eje, y también las dos a la vez", {
  for (ftype in c("mca", "pca")) {
    x <- nube(ftype, xaxis = if (ftype == "pca") "ideologia" else "edad")
    t <- tablas(x)
    expect_equal(t$varianza$tab$c1, paste0(if (ftype == "pca") "PC" else "F", 2))
    expect_false("% de los dos ejes" %in% vapply(t$varianza$cols, `[[`, "", "name"))
    expect_false(any(c("m1", "p1") %in% names(t$contrib$tab)))
    expect_true(all(is.finite(t$perfil$tab$g1)))
    expect_length(grep("^Eje", t$perfil$tab$c1), 1)
    o <- puntuaciones_opciones(x$d, x$net, x$spec)
    d <- apply_recipe(x$d, list(paso_puntuaciones(x$d, x$net, x$spec, o)))
    expect_equal(sum(!is.na(d[[o$nombre[1]]])), nrow(x$net$nodes))
    y <- nube(ftype, xaxis = "edad", yaxis = "ingresos", overlap = "patterns", biplot_act = TRUE, biplot_pas = TRUE, axes = "cmds")
    t <- tablas(y)
    expect_null(t$varianza); expect_null(t$contrib); expect_true(nrow(t$perfil$tab) > 0)
    expect_true(all(c("edad", "ingresos") %in% scat_casos(y$net, y$spec)$vars))
    f <- tempfile(fileext = ".html"); net_render_html(y$net, f); expect_gt(file.size(f), 1000)
  }
  expect_error(nube(xaxis = "region"), "no tienen orden")
  expect_error(nube(xaxis = "edad", yaxis = "edad"), "distintos")
})

test_that("el módulo y el código R: ejes como listas y puntos que se tapan", {
  d <- read_any(demo_sav())
  dir <- withr::local_tempdir()
  r <- probar_tabla_modulo(list(type = "factorial", f_type = "mca", vars = c("genero", "internet", "educacion", "tv"),
                                nclusters = "3", xaxis = "edad", yaxis = "2", nfactors = 2, overlap = "patterns"),
                           list(scat_perfil = NULL), dir)
  sp <- load_result(dir, r$res[[1]]$id)$object$spec
  expect_equal(c(sp$xaxis, sp$overlap), c("edad", "patterns"))
  expect_null(sp$yaxis)
  expect_match(net_code(sp, d), 'xaxis = "edad"', fixed = TRUE)
  expect_match(net_code(sp, d), "patterns = TRUE", fixed = TRUE)
  expect_equal(valor_eje("3"), 3L)
  expect_true("edad" %in% unlist(opciones_eje(d)))
  expect_false("region" %in% unlist(opciones_eje(d)))
})
