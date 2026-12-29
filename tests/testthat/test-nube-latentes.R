# Nube de puntos, fase 4: clases y perfiles latentes, criterio del número de grupos y «Colorear por»
base_mca <- list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet", "prensa", "tv"), nclusters = "3")
base_pca <- list(type = "factorial", ftype = "pca", vars = c("edad", "ingresos", "ideologia"), nclusters = "3")
nube <- function(d, s) suppressWarnings(suppressMessages(net_build(d, s)))

test_that("clases latentes con correspondencias y perfiles latentes con factorial", {
  skip_if_not_installed("poLCA"); skip_if_not_installed("mclust")
  d <- read_any(demo_sav())
  for (s in list(base_mca, base_pca)) {
    s$clusters <- "latent"
    net <- nube(d, s)
    col <- columnas_de_metodo(names(net$nodes), "latent")
    expect_equal(col, if (s$ftype == "mca") "LCA(3)" else "LPA(3)")
    expect_length(net_clusters_omitidos(net, s), 0)
    expect_true(any(grepl("latentes", names(scat_agrupaciones(net)))))
    expect_false(is.null(scat_perfil <- tryCatch(scat_agrupacion(net, col), error = function(e) NULL)))
  }
  expect_equal(paquetes_que_faltan("latent", function(p) FALSE, "pca"), "mclust")
  expect_equal(paquetes_que_faltan("latent", function(p) FALSE, "mca"), "poLCA")
})

test_that("los grupos latentes se guardan en los datos como se vieron, también con muestra", {
  skip_if_not_installed("poLCA")
  d <- read_any(demo_sav())
  s <- c(base_mca, list(clusters = "latent", maxn = 300))
  net <- nube(d, s)
  o <- puntuaciones_opciones(d, net, s)
  el <- o[o$id == "g:LCA(3)", ]
  expect_equal(el$nombre, "grupos_lca_3")
  nuevo <- aplicar_puntuaciones(d, paso_puntuaciones(d, net, s, el))
  visto <- numero_grupo(net$nodes[["LCA(3)"]])
  guardado <- as.integer(nuevo$grupos_lca_3[match(net$nodes[[net$options$nodeName]], rownames(d))])
  expect_equal(guardado, visto)                         # la regla «mismas respuestas, mismo grupo» vale también aquí
})

test_that("el criterio solo se pasa con «auto», y se avisa si BIC no puede", {
  d <- read_any(demo_sav())
  args <- function(s) scat_args(d, s, list())
  expect_equal(args(modifyList(base_mca, list(nclusters = "auto", index = "silhouette")))$clusterIndex, "silhouette")
  expect_null(args(c(base_mca, list(index = "silhouette")))$clusterIndex)        # con un número, no cuenta
  expect_null(args(modifyList(base_mca, list(nclusters = "auto")))$clusterIndex)
  skip_if_not_installed("mclust")
  s <- modifyList(base_pca, list(nclusters = "auto", index = "bic"))
  net <- nube(d, s)
  if (!length(scat_agrupaciones(net))) expect_match(net_aviso_criterio(net, s), "un solo grupo")
  else expect_equal(names(attr(net, "clusterIndex"))[2], "bic")
})

test_that("«Colorear por» una variable o los grupos de otro método, y el código nativo lo repite", {
  d <- read_any(demo_sav())
  expect_equal(nube(d, c(base_mca, list(color = "genero")))$options$nodeColor, "genero")
  s <- c(base_mca, list(clusters = "kmeans", color = "g:kmeans"))
  expect_equal(nube(d, s)$options$nodeColor, "kmeans(3)")
  expect_match(nube(d, base_mca)$options$nodeColor, "^Gr")                        # sin elegir, lo de siempre
  env <- new.env()
  eval(parse(text = recipe_to_code(list(), demo_sav()), encoding = "UTF-8"), env)
  solo <- list2env(list(surScat = netCoin::surScat), parent = as.environment("package:stats"))
  casos <- list(c(base_mca, list(color = "educacion", biplot_act = TRUE, weight = "")), c(s, list(weight = "")),
                modifyList(base_mca, list(nclusters = "auto", index = "silhouette", weight = "")))
  for (k in casos) {
    codigo <- net_code(k, d)
    expect_false(grepl("caring2::", codigo))
    e <- new.env(parent = solo); e$datos <- env$datos
    suppressWarnings(suppressMessages(eval(parse(text = gsub("\n(library\\(netCoin\\)|plot\\(red\\)[^\n]*)", "", codigo), encoding = "UTF-8"), e)))
    visto <- nube(d, k)
    expect_equal(e$red$options$nodeColor, visto$options$nodeColor, info = codigo)
    expect_equal(e$red$nodes$x, visto$nodes$x)
    expect_equal(names(e$red$nodes), names(visto$nodes))
  }
})

test_that("la pantalla ofrece «Colorear por» y el criterio, y solo envía lo que sigue valiendo", {
  d <- read_any(demo_sav())
  proj <- shiny::reactiveValues(recipe = list(), original = d, dir = withr::local_tempdir())
  ctx <- list(data = shiny::reactive(d), proj = proj, state = shiny::reactiveValues(redes_preset = NULL),
              can_edit = shiny::reactive(TRUE), results_changed = function() NULL)
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    session$setInputs(type = "factorial", f_type = "mca", vars = c("genero", "educacion"), clusters = "latent",
                      nclusters = "auto", index = "bic", color = "genero")
    html <- as.character(output$color_ui$html)
    for (x in c("Colorear por", "g:latent", "Género")) expect_match(html, x, fixed = TRUE)
    expect_equal(spec()$color, "genero")
    expect_equal(spec()$index, "bic")
    session$setInputs(vars = c("educacion", "internet"), nclusters = "3")
    expect_null(spec()$color)                              # genero ya no está en el análisis
    expect_null(spec()$index)
    session$setInputs(color = "g:latent")
    expect_equal(spec()$color, "g:latent")
  })
})

test_that("«Opciones gráficas» va entre la ponderación y las opciones de texto, solo en la nube", {
  html <- as.character(mod_redes_ui("r"))
  pos <- function(x) regexpr(x, html, fixed = TRUE)[1]
  expect_true(pos("Ponderar por") < pos("r-graph_opts") && pos("r-graph_opts") < pos("Opciones de texto"))
  d <- read_any(demo_sav())
  proj <- shiny::reactiveValues(recipe = list(), original = d, dir = withr::local_tempdir())
  ctx <- list(data = shiny::reactive(d), proj = proj, state = shiny::reactiveValues(redes_preset = NULL),
              can_edit = shiny::reactive(TRUE), results_changed = function() NULL)
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    session$setInputs(type = "factorial")
    expect_match(as.character(output$graph_opts$html), "Opciones gráficas", fixed = TRUE)
    expect_false(grepl("Opciones gráficas", as.character(output$main_opts$html), fixed = TRUE))
    session$setInputs(type = "coincidencias")
    expect_false(grepl("Opciones gráficas", paste(output$graph_opts$html, collapse = ""), fixed = TRUE))
  })
})
