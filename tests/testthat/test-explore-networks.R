test_that("explorar una variable", {
  d <- read_any(demo_sav())
  r <- explore_one(d, "educacion")
  expect_s3_class(r$plot, "ggplot")
  expect_true("Total" %in% r$table$Categoría)
  r <- explore_one(d, "ingresos", weight = "peso")
  expect_match(r$subtitle, "ponderado")
  expect_equal(nrow(r$table), 9)
  r <- explore_one(d, "aficiones")
  expect_null(r$plot)
})

test_that("explorar dos variables", {
  d <- read_any(demo_sav())
  r <- explore_two(d, "internet", "educacion")
  expect_match(r$stats, "Cramér")
  expect_s3_class(r$plot, "ggplot")
  r <- explore_two(d, "internet", "educacion", pct = "row", chart = "apiladas")
  expect_true("n" %in% names(r$table))
  r <- explore_two(d, "edad", "internet")
  expect_match(r$stats, "ANOVA")
  r <- explore_two(d, "genero", "ingresos", weight = "peso")
  expect_match(r$stats, "ANOVA")
  r <- explore_two(d, "edad", "ingresos")
  expect_match(r$table$Medida[1], "Pearson")
  expect_error(explore_two(d, "aficiones", "edad"), "texto")
})

test_that("todos los tipos de red se construyen", {
  d <- read_any(demo_sav())
  specs <- list(
    list(type = "coincidencias", vars = c("genero", "educacion", "internet", "prensa"), community = "louvain"),
    list(type = "coincidencias", vars = c("genero", "educacion", "internet"), weight = "peso", signif = FALSE),
    list(type = "correlaciones", vars = c("edad", "ingresos", "ideologia", "confianza_ciencia")),
    list(type = "factorial", vars = c("genero", "educacion", "internet", "prensa"), nclusters = 3),
    list(type = "loglineal", vars = c("genero", "educacion", "internet")),
    list(type = "regresion", dep = "internet", vars = c("edad", "educacion"), weight = "peso"),
    list(type = "regresion", dep = "ingresos", vars = c("edad", "genero")),
    list(type = "multiple", vars = "aficiones", sep = ";")
  )
  for (s in specs) {
    net <- net_build(d, s)
    expect_true(inherits(net, "netCoin"), info = s$type)
  }
  expect_error(net_build(d, list(type = "coincidencias", vars = c("edad", "genero"))), "no son categóricas")
  expect_error(net_build(d, list(type = "regresion", vars = "edad")), "explicar")
})

test_that("Coincidencias y Respuesta múltiple admiten otros estadísticos además de Haberman", {
  d <- read_any(demo_sav())
  vars <- c("genero", "educacion", "internet", "prensa")
  # Sin extras: Haberman con su significación, como siempre
  expect_equal(net_procedures(list(type = "coincidencias", otros = character())), "Haberman")
  expect_equal(net_procedures(list(type = "coincidencias")), "Haberman")
  n0 <- net_build(d, list(type = "coincidencias", vars = vars, otros = character()))
  expect_true(all(c("Haberman", "p(Z)") %in% names(n0$links)))
  expect_false("Jaccard" %in% names(n0$links))
  # Con extras: columnas de más, los mismos enlaces
  n1 <- net_build(d, list(type = "coincidencias", vars = vars, otros = c("Jaccard", "odds", "coincidences")))
  expect_true(all(c("Haberman", "Jaccard", "odds", "coincidences", "p(Z)") %in% names(n1$links)))
  expect_equal(n1$links[c("Source", "Target")], n0$links[c("Source", "Target")])
  expect_equal(n1$links$Haberman, n0$links$Haberman)
  # Lo que no es un estadístico ofrecido se ignora (también «c.conditional», que no es numérico)
  expect_equal(net_procedures(list(otros = c("Jaccard", "c.conditional", "nada"))), c("Haberman", "Jaccard"))
  expect_false(any(c("Haberman", "c.conditional") %in% otros_estadisticos))
  expect_true(all(names(otros_estadisticos) != ""))
  expect_setequal(names(otros_ayuda), unname(otros_estadisticos))
  # Respuesta múltiple (con los datos de demostración ninguna pareja es significativa: criterio amplio)
  m <- net_build(d, list(type = "multiple", vars = "aficiones", sep = ";", otros = c("Jaccard", "Ochiai"), signif = FALSE))
  expect_true(all(c("Haberman", "Jaccard", "Ochiai", "p(Z)") %in% names(m$links)))
  # Informes antiguos: una sola medida en spec$procedure, se rehace igual
  v <- net_build(d, list(type = "coincidencias", vars = vars, procedure = "Jaccard"))
  expect_true("Jaccard" %in% names(v$links))
  expect_false("Haberman" %in% names(v$links))
  # Las opciones, el código y la explicación
  expect_true("otros" %in% net_options("coincidencias") && "otros" %in% net_options("multiple"))
  expect_false("otros" %in% net_options("loglineal"))
  cod <- net_code(list(type = "coincidencias", vars = vars, otros = c("Jaccard", "odds"), signif = TRUE, weight = ""), d)
  expect_match(cod, 'procedures = c("Haberman", "Jaccard", "odds")', fixed = TRUE)
  h <- as.character(explain_network(d, list(type = "coincidencias", vars = vars, otros = c("Jaccard", "odds")), n1))
  expect_match(h, "Jaccard")
  expect_match(h, "Haberman")
})

test_that("la red se guarda como HTML autocontenido", {
  d <- read_any(demo_sav())
  net <- net_build(d, list(type = "coincidencias", vars = c("genero", "internet", "prensa")))
  f <- tempfile(fileext = ".html")
  net_render_html(net, f)
  html <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_false(grepl('src="scripts/', html, fixed = TRUE))
  expect_false(grepl('href="styles/', html, fixed = TRUE))
  expect_match(html, "font/woff2")
})

test_that("todos los tipos de gráfico de Explorar se dibujan", {
  d <- read_any(demo_sav())
  casos <- list(cat = list("educacion"), num = list("ingresos"),
                catcat = list("internet", "educacion"), numcat = list("edad", "educacion"),
                numnum = list("edad", "ingresos"))
  for (k in names(casos)) {
    v <- casos[[k]]
    expect_equal(chart_kind(d, v[[1]], if (length(v) > 1) v[[2]]), k)
    for (ch in chart_choices(k)) {
      for (pct in if (k == "catcat") c("col", "row", "total") else "col") {
        r <- if (length(v) == 1) explore_one(d, v[[1]], weight = "peso", chart = ch)
             else explore_two(d, v[[1]], v[[2]], weight = "peso", pct = pct, chart = ch)
        f <- tempfile(fileext = ".png")
        expect_silent(suppressMessages(save_plot_png(r$plot, f)))
        expect_gt(file.size(f), 5000)
      }
    }
  }
  expect_equal(pick_chart("inventado", "cat"), "barras_h")
  expect_equal(chart_kind(d, "aficiones"), "texto")
})

test_that("cada tipo de red tiene sus propias opciones y las usa", {
  expect_true("order" %in% net_options("loglineal"))
  for (t in setdiff(names(net_types), "loglineal")) expect_false("order" %in% net_options(t), info = t)
  expect_false("pmax" %in% net_options("factorial"))
  expect_true(all(c("nclusters", "clusters") %in% net_options("factorial")))
  expect_true("method" %in% net_options("correlaciones"))
  d <- read_any(demo_sav())
  for (m in c("pearson", "spearman", "kendall")) {
    expect_true(inherits(net_build(d, list(type = "correlaciones", vars = c("edad", "ingresos", "ideologia"), method = m)), "netCoin"))
  }
  for (cl in c("kmeans", "pam", "hclust")) {
    expect_true(inherits(suppressWarnings(net_build(d, list(type = "factorial", vars = c("genero", "educacion", "internet"),
                                                     nclusters = 3, clusters = cl))), "netCoin"))
  }
  expect_true(inherits(suppressWarnings(net_build(d, list(type = "loglineal", vars = c("genero", "internet", "prensa"), order = 3))), "netCoin"))
})

test_that("nube de puntos: tipo, variables pasivas y número de conglomerados", {
  d <- read_any(demo_sav())
  expect_equal(parse_nclusters("3"), 3L)
  expect_equal(parse_nclusters("2:4"), 2:4)
  expect_equal(parse_nclusters("3, 5, 3"), c(3L, 5L, 3L))
  expect_equal(parse_nclusters("auto, 2:3"), c("auto", "2", "3"))
  expect_equal(parse_nclusters("0"), 0L)
  expect_null(parse_nclusters(""))
  expect_error(parse_nclusters("tres"), "No entiendo")
  v <- c("genero", "educacion", "internet")
  for (nc in c("3", "2:4", "3, 5", "auto", "auto, 2:4", "0")) {
    expect_true(inherits(suppressWarnings(net_build(d, list(type = "factorial", ftype = "mca", vars = v,
      passive = c("edad", "prensa"), nclusters = nc))), "netCoin"), info = nc)
  }
  expect_true(inherits(suppressWarnings(net_build(d, list(type = "factorial", ftype = "pca",
    vars = c("edad", "ingresos"), passive = "genero"))), "netCoin"))
  # el análisis lo deciden las activas, no lo que traiga la receta (las guardadas antes traen «ftype»)
  tipo <- function(...) attr(suppressWarnings(net_build(d, list(type = "factorial", ...))), "loadings")$type
  expect_equal(tipo(vars = c("edad", "ingresos")), "pca")
  expect_equal(tipo(vars = v, ftype = "pca"), "mca")
  expect_equal(tipo(vars = c("genero", "edad", "ingresos")), "famd")
})

test_that("nube de puntos: métodos de conglomerados adicionales, seleccionables y combinables", {
  expect_setequal(cluster_methods, c("kmeans", "pam", "hclust", "latent"))
  d <- read_any(demo_sav())
  grupos <- function(...) {
    net <- suppressWarnings(net_build(d, list(type = "factorial", ftype = "mca",
      vars = c("genero", "educacion", "internet"), ...)))
    grep("^(Grupos|kmeans|pam|hclust)\\(", names(net$nodes), value = TRUE)
  }
  expect_equal(grupos(nclusters = 3), "Grupos(3)")                        # ninguno marcado: solo los Grupos
  expect_equal(grupos(nclusters = 3, clusters = character()), "Grupos(3)")
  expect_equal(grupos(nclusters = 3, clusters = "pam"), c("Grupos(3)", "pam(3)"))
  expect_setequal(grupos(nclusters = 3, clusters = c("kmeans", "pam", "hclust")),
                  c("Grupos(3)", "kmeans(3)", "pam(3)", "hclust(3)"))
  expect_equal(grupos(clusters = "hclust"), c("Grupos(2)", "hclust(2)"))  # sin número: el 2 de surScat
  auto <- grupos(nclusters = "auto", clusters = c("kmeans", "pam", "hclust"))   # con «auto»: los extra, para el K elegido
  k <- sub("^Grupos\\((\\d+)\\)$", "\\1", grep("^Grupos\\(", auto, value = TRUE))
  expect_setequal(auto, paste0(c("Grupos", "kmeans", "pam", "hclust"), "(", k, ")"))
  expect_equal(grupos(nclusters = "1", clusters = "pam"), character())    # 1 grupo: no hay conglomerados
  expect_equal(grupos(nclusters = "0", clusters = "pam"), character())
})

test_that("nube de puntos: se detectan los métodos pedidos que surScat no calcula (más de 5000 casos)", {
  d <- read_any(demo_sav())
  s <- list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet", "prensa", "tv"),   # con tres no hay clases latentes
            nclusters = "3", clusters = c("kmeans", "pam", "hclust", "latent"))
  expect_equal(extra_clusters(s), c("kmeans", "pam", "hclust", "latent"))
  expect_equal(extra_clusters(modifyList(s, list(nclusters = "auto"))), c("kmeans", "pam", "hclust", "latent"))
  expect_equal(extra_clusters(modifyList(s, list(nclusters = "auto, 2:4"))), c("kmeans", "pam", "hclust", "latent"))
  expect_equal(extra_clusters(modifyList(s, list(nclusters = "1"))), character())
  expect_equal(extra_clusters(modifyList(s, list(nclusters = "0"))), character())
  expect_equal(extra_clusters(modifyList(s, list(clusters = NULL))), character())
  expect_equal(net_clusters_omitidos(suppressWarnings(net_build(d, s)), s), character())   # pocos casos: todo se calcula
  grande <- d[sample(nrow(d), 6000, replace = TRUE), ]
  net <- suppressWarnings(net_build(grande, s))
  expect_equal(net_clusters_omitidos(net, s), c("pam", "hclust"))                          # pam y hclust no; lo demás sí
  expect_true("kmeans(3)" %in% names(net$nodes))
})

test_that("nube de puntos: forzar PAM y jerárquico con muchos casos solo se pide si se marca (y hay métodos)", {
  d <- read_any(demo_sav())
  pedido <- NULL
  testthat::local_mocked_bindings(surScat = function(...) { pedido <<- list(...); stop("capturado") }, .package = "netCoin")
  llamar <- function(...) {
    pedido <<- NULL
    s <- modifyList(list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet"), nclusters = "3"), list(...))
    try(net_build(d, s), silent = TRUE)
    pedido
  }
  expect_null(llamar(clusters = c("pam", "hclust"))$force_execution)                     # sin marcar: no se fuerza
  expect_true(llamar(clusters = c("pam", "hclust"), force_clusters = TRUE)$force_execution)
  expect_null(llamar(force_clusters = TRUE)$force_execution)                             # sin métodos: nada que forzar
  expect_true(llamar(clusters = "pam", force_clusters = TRUE, nclusters = "auto")$force_execution)   # con «auto» también
  expect_null(llamar(clusters = "pam", force_clusters = TRUE, nclusters = "0")$force_execution)     # sin grupos: nada que forzar
  expect_match(net_code(list(type = "factorial", vars = c("genero", "internet"), clusters = "pam", force_clusters = TRUE), read_any(demo_sav())),
               "force_execution = TRUE", fixed = TRUE)
})

test_that("nube de puntos: los ejes adicionales se piden a surScat como layouts, con Procrustes opcional", {
  d <- read_any(demo_sav())
  pedido <- NULL
  testthat::local_mocked_bindings(surScat = function(...) { pedido <<- list(...); stop("capturado") }, .package = "netCoin")
  llamar <- function(...) {
    pedido <<- NULL
    s <- modifyList(list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet"), nclusters = "3"), list(...))
    try(net_build(d, s), silent = TRUE)
    pedido
  }
  expect_null(llamar()$layouts)                                                 # sin marcar: solo el plano por defecto
  expect_equal(llamar(axes = c("tsne", "umap"))$layouts, c("tsne", "umap"))
  expect_equal(llamar(axes = "mds")$layouts, "cmds")                           # «mds» es otro nombre de «cmds»
  expect_equal(llamar(axes = c("zzz", "nmf"))$layouts, "nmf")                  # lo desconocido se ignora
  expect_null(llamar(axes = "tsne")$suffix)                                     # sin Procrustes: sin duplicados
  p <- llamar(axes = c("tsne", "cmds"), procrustes = TRUE)
  expect_equal(p$suffix, procrustes_suffix)
  expect_equal(p$alignTo, 1)                                                    # alineados al plano por defecto
  expect_null(llamar(procrustes = TRUE)$suffix)                                 # Procrustes sin planos: nada que ajustar
  expect_true("axes" %in% net_options("factorial") && "procrustes" %in% net_options("factorial"))
  expect_false("axes" %in% net_options("coincidencias"))
  expect_equal(extra_axes(list(axes = c("umap", "mds", "pca"))), c("pca", "cmds", "umap"))
  cod <- net_code(list(type = "factorial", vars = c("genero", "internet"), axes = c("tsne", "cmds"), procrustes = TRUE), d)
  expect_match(cod, 'layouts = c("tsne", "cmds")', fixed = TRUE)
  expect_match(cod, 'suffix = " (Procrustes)"', fixed = TRUE)
})

test_that("nube de puntos: se construyen los planos pedidos y sus copias de Procrustes; se avisa de los omitidos", {
  d <- read_any(demo_sav())
  s <- list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet"), nclusters = "0",
            axes = c("pca", "tsne", "cmds"), procrustes = TRUE)
  net <- suppressWarnings(net_build(d, s))
  expect_equal(names(net$layouts),
               c("MCA", "cPC", paste0("cPC", procrustes_suffix), "tsne", paste0("tsne", procrustes_suffix),
                 "cmds", paste0("cmds", procrustes_suffix)))
  expect_equal(net_axes_omitidos(net, s), character())
  sin <- suppressWarnings(net_build(d, modifyList(s, list(procrustes = NULL))))
  expect_equal(names(sin$layouts), c("MCA", "cPC", "tsne", "cmds"))
  # NMF no admite negativos: con variables numéricas tipificadas surScat lo omite
  n <- data.frame(x = rnorm(60), y = rnorm(60), z = rnorm(60))
  sn <- list(type = "factorial", ftype = "pca", vars = c("x", "y", "z"), nclusters = "0", axes = c("nmf", "cmds"))
  expect_equal(net_axes_omitidos(suppressWarnings(net_build(n, sn)), sn), "nmf")
})

test_that("nube de puntos: rotaciones, plano de Procrustes, ejes, factores y tipificación", {
  d <- read_any(demo_sav())
  pedido <- NULL
  testthat::local_mocked_bindings(surScat = function(...) { pedido <<- list(...); stop("capturado") }, .package = "netCoin")
  llamar <- function(...) {
    pedido <<- NULL
    s <- modifyList(list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet"), nclusters = "3"), list(...))
    try(net_build(d, s), silent = TRUE)
    pedido
  }
  # Las rotaciones solo con componentes principales
  expect_equal(extra_axes(list(ftype = "pca", axes = c("varimax", "tsne"))), c("tsne", "varimax"))
  expect_equal(extra_axes(list(ftype = "mca", axes = c("varimax", "tsne"))), "tsne")
  # Plano al que se ajusta Procrustes: el elegido si está entre los pedidos; si no, el de por defecto
  expect_equal(llamar(axes = c("pca", "tsne"), procrustes = TRUE, align = "pca")$alignTo, "cPC")
  expect_equal(llamar(axes = c("pca", "tsne"), procrustes = TRUE, align = "tsne")$alignTo, "tsne")
  expect_equal(llamar(axes = "tsne", procrustes = TRUE, align = "umap")$alignTo, 1)
  expect_equal(llamar(axes = "tsne", procrustes = TRUE, align = "")$alignTo, 1)
  # Ejes, factores y tipificación: solo se pasan si cambian
  p <- llamar()
  expect_null(p$xaxis); expect_null(p$yaxis); expect_null(p$nfactors); expect_null(p$scaleAxes)
  p <- llamar(xaxis = 1, yaxis = 3, nfactors = 3, scale_axes = FALSE)
  expect_equal(c(p$xaxis, p$yaxis, p$nfactors), c(1L, 3L, 3L))
  expect_false(p$scaleAxes)
  expect_equal(llamar(yaxis = 3)$xaxis, 1L)                                    # si cambia uno, se pasan los dos
  expect_error(net_build(d, list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet"),
                                 xaxis = 2, yaxis = 2)), "distintos")
  expect_error(net_build(d, list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet"),
                                 nfactors = 0)), "enteros positivos")
  cod <- net_code(list(type = "factorial", vars = c("genero", "educacion", "internet"), axes = "tsne", procrustes = TRUE,
                       align = "tsne", xaxis = 1, yaxis = 3, nfactors = 3, scale_axes = FALSE), d)
  for (x in c('alignTo = "tsne"', "yaxis = 3", "nfactors = 3L", "scaleAxes = FALSE")) expect_match(cod, x, fixed = TRUE)
})

test_that("nube de puntos: rotaciones y Procrustes sobre un plano elegido se construyen de verdad", {
  n <- as.data.frame(scale(iris[, 1:4]))
  s <- list(type = "factorial", ftype = "pca", vars = names(n), nclusters = "0",
            axes = c("varimax", "cmds"), procrustes = TRUE, align = "cmds", xaxis = 1, yaxis = 3, nfactors = 3)
  net <- suppressWarnings(net_build(n, s))
  expect_true(all(c("varimax 1-2", "cmds", "PC1-PC3 (Procrustes)", "varimax 1-2 (Procrustes)") %in% names(net$layouts)))   # con 3 factores, rotaciones por pares
  expect_false("cmds (Procrustes)" %in% names(net$layouts))                    # el plano de referencia no se duplica
  expect_equal(net_axes_omitidos(net, s), character())
})

test_that("el botón «Código R» de la nube de puntos incluye conglomerados y máximo de puntos, y lo reproduce", {
  d <- read_any(demo_sav())
  s <- list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet"),
            nclusters = "3", clusters = c("pam", "hclust"), maxn = 500, signif = FALSE)
  codigo <- net_code(s, d)
  expect_match(codigo, "nclusters = 3L", fixed = TRUE)
  expect_match(codigo, 'clusters = c("pam", "hclust")', fixed = TRUE)
  expect_match(codigo, "maxN = 500L", fixed = TRUE)
  expect_match(net_code(modifyList(s, list(clusters = "pam")), d), 'clusters = "pam"', fixed = TRUE)
  # sin métodos marcados no aparece «clusters»
  expect_false(grepl("clusters = ", gsub("nclusters = ", "", net_code(modifyList(s, list(clusters = NULL)), d), fixed = TRUE), fixed = TRUE))
  # el código es R válido y, ejecutado con los datos, da las mismas columnas de grupos
  lineas <- strsplit(codigo, "\n")[[1]]
  llamada <- paste(lineas[(grep("^red <- ", lineas)):(grep("^plot\\(red\\)", lineas) - 1)], collapse = "\n")
  datos <- d
  surScat <- netCoin::surScat
  red <- suppressWarnings(eval(parse(text = llamada)))
  esperado <- suppressWarnings(net_build(d, s))
  expect_equal(names(red$nodes), names(esperado$nodes))
  expect_true(all(c("Grupos(3)", "pam(3)", "hclust(3)") %in% names(red$nodes)))
})

test_that("nube de puntos: el máximo de puntos se puede cambiar", {
  expect_true("maxn" %in% net_options("factorial"))
  expect_false("maxn" %in% net_options("coincidencias"))
  set.seed(1)
  g <- data.frame(a = rnorm(2500), b = rnorm(2500), c = rnorm(2500))
  nodos <- function(...) net_summary(suppressWarnings(net_build(g, list(
    type = "factorial", ftype = "pca", vars = c("a", "b", "c"), nclusters = 0, ...))))$nodes
  expect_equal(nodos(), 2000)                  # sin valor: el de surScat
  expect_equal(nodos(maxn = 1000), 1000)       # bajarlo
  expect_equal(nodos(maxn = 2500), 2500)       # subirlo: se dibujan todos
  expect_equal(nodos(maxn = NA), 2000)         # valor vacío en la interfaz: el de surScat
})

test_that("tabla cruzada: porcentajes verticales, horizontales y totales, en ambos sentidos", {
  d <- read_any(demo_sav())
  num <- function(x) as.numeric(gsub(",", ".", gsub("%.*| \\(.*", "", x)))
  r <- explore_two(d, "internet", "educacion", pct = "col")
  expect_equal(r$table[[1]], c("Sí", "No", "Total", "n"))
  cols <- setdiff(names(r$table), names(r$table)[1])
  expect_true(all(r$table[r$table[[1]] == "Total", cols] == "100,0%"))   # cada columna suma 100
  suma <- colSums(sapply(r$table[1:2, cols], num))
  expect_true(all(abs(suma - 100) < 0.2))
  expect_match(r$subtitle, "Usa internet en filas · Nivel educativo en columnas")

  v <- explore_two(d, "educacion", "internet", pct = "col")              # dado la vuelta
  expect_equal(names(v$table)[1], "Nivel educativo")
  expect_true(all(c("Sí", "No", "Total") %in% names(v$table)))
  expect_equal(nrow(v$table), nlevels(d$educacion) + 2)

  h <- explore_two(d, "internet", "educacion", pct = "row")
  expect_true(all(h$table$Total[1:2] == "100,0%"))                     # cada fila suma 100
  t <- explore_two(d, "internet", "educacion", pct = "total")
  expect_equal(t$table$Total[t$table[[1]] == "Total"], "100,0%")

  rc <- explore_two(d, "internet", "educacion", pct = "col", counts = TRUE)
  expect_match(rc$table[1, 2], "^[0-9]+,[0-9]% \\([0-9]+\\)\\**$")      # con sus asteriscos, si los tiene
  expect_false("n" %in% rc$table[[1]])
})
