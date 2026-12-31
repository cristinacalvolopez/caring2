# Nube de puntos: comunidades de casos (netCoin::addCommunities)
base_com <- list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet", "prensa", "tv"),
                 nclusters = "3", comunidades = c("louvain", "walktrap"))
nube_com <- function(d, s) suppressWarnings(suppressMessages(net_build(d, s)))
columnas_com <- function(net, m) columnas_de_metodo(names(net$nodes), m)

test_that("cada algoritmo añade su columna de grupos, con su nombre en las tablas y en «Colorear por»", {
  d <- read_any(demo_sav())
  net <- nube_com(d, base_com)
  expect_null(attr(net, "comunidadesFallos"))
  expect_length(columnas_com(net, "louvain"), 1)
  expect_length(columnas_com(net, "walktrap"), 1)
  ag <- scat_agrupaciones(net)
  expect_true(any(startsWith(names(ag), "Comunidades (Louvain)")))
  g <- columnas_com(net, "louvain")
  perfil <- scat_perfil(d, net, base_com, grupo = g)
  expect_true(any(grepl("^Grupo 1\n", vapply(perfil$cols, `[[`, "", "name"))))
  expect_false(is.null(scat_cruce(net, base_com, grupo = g)))
  scat_rasgos(d, net, base_com, grupo = g)
  expect_equal(nube_com(d, c(base_com, list(color = "g:louvain")))$options$nodeColor, g)
  f <- tempfile(fileext = ".html")
  net_render_html(net, f)
  expect_true(file.exists(f))
})

test_that("argumentos: nominales, medida, vecinos y parecido mínimo", {
  d <- read_any(demo_sav())
  com <- function(s) com_args(d, s, scat_args(d, s, list()))
  a <- com(base_com)
  expect_setequal(a$nominal, base_com$vars[!vapply(d[base_com$vars], is.ordered, logical(1))])
  expect_null(a$method); expect_null(a$k); expect_null(a$minL)        # lo de netCoin: coseno y 0,3
  expect_equal(com(c(base_com, list(com_min = 0.5)))$minL, 0.5)
  expect_equal(com(c(base_com, list(com_enlace = "k", com_k = 20)))$k, 20)
  auto <- com(c(base_com, list(com_enlace = "k", com_k = NA)))$k
  expect_equal(auto, max(2, round(nrow(unique(d[stats::complete.cases(d[base_com$vars]), base_com$vars])) / 10)))
  e <- com(c(base_com, list(com_medida = "euclidean", com_min = 0.5)))   # una distancia va con vecinos
  expect_false(is.null(e$k)); expect_null(e$minL)
  for (s in list(list(com_enlace = "k"), list(com_medida = "euclidean"), list(com_medida = "spearman"))) {
    net <- nube_com(d, c(base_com, s))
    expect_null(attr(net, "comunidadesFallos"), info = paste(unlist(s)))
    expect_length(columnas_com(net, "louvain"), 1)
  }
})

test_that("si las comunidades no salen, la nube se dibuja igual y se dice por qué", {
  d <- read_any(demo_sav())
  net <- nube_com(d, modifyList(base_com, list(comunidades = c("edgeBetweenness", "louvain"))))
  expect_match(attr(net, "comunidadesFallos"), "300")
  expect_length(columnas_com(net, "louvain"), 1)
  pocas <- nube_com(d, modifyList(base_com, list(vars = c("genero", "educacion"))))
  expect_match(attr(pocas, "comunidadesFallos"), "tres variables")
  expect_gt(nrow(pocas$nodes), 0)
})

test_that("se guardan en los datos como se ven: con muestra, con casos juntos y con vecinos", {
  d <- read_any(demo_sav())
  for (extra in list(list(), list(maxn = 300), list(overlap = "patterns"), list(com_enlace = "k"))) {
    s <- c(base_com, extra)
    net <- nube_com(d, s)
    col <- columnas_com(net, "louvain")
    expect_length(col, 1)
    o <- puntuaciones_opciones(d, net, s)
    el <- o[o$id == paste0("g:", col), ]
    expect_match(el$nombre, "^grupos_louvain_")
    nuevo <- aplicar_puntuaciones(d, paso_puntuaciones(d, net, s, el))
    caso <- if (length(s$overlap)) names(attr(net, "nodoCaso")) else net$nodes[[net$options$nodeName]]
    punto <- if (length(s$overlap)) attr(net, "nodoCaso") else seq_along(caso)
    visto <- numero_grupo(net$nodes[[col]])[punto]
    guardado <- as.integer(nuevo[[el$nombre]])[match(caso, rownames(d))]
    expect_equal(guardado[!is.na(visto)], unname(visto[!is.na(visto)]), info = paste(unlist(extra)))
  }
})

test_that("el grupo residual se guarda como «Resto», detrás de los demás", {
  x <- factor(c("Louvain: 2", "Louvain: resto", "Louvain: 1"), levels = c("Louvain: 1", "Louvain: 2", "Louvain: resto"))
  expect_equal(numero_grupo(x), c(2L, 3L, 1L))
  expect_equal(scat_grupo_corto(levels(x)), c("Grupo 1", "Grupo 2", "Resto"))
})

test_that("el «Código R» nativo repite las comunidades", {
  d <- read_any(demo_sav())
  for (extra in list(list(weight = ""), list(weight = "", com_enlace = "k", maxn = 300, color = "g:louvain", biplot_act = TRUE))) {
    s <- c(base_com, extra)
    vista <- nube_com(d, s)
    codigo <- net_code(s, d, vista)
    expect_false(grepl("caring2::", codigo))
    env <- new.env()
    eval(parse(text = recipe_to_code(list(), demo_sav()), encoding = "UTF-8"), env)
    solo <- list2env(list(surScat = netCoin::surScat, addCommunities = netCoin::addCommunities),
                     parent = as.environment("package:stats"))
    e <- new.env(parent = solo)
    e$datos <- env$datos
    sin_cargar <- gsub("\n(library\\([a-zA-Z]+\\)|plot\\(red\\)[^\n]*)", "", codigo)
    suppressWarnings(suppressMessages(eval(parse(text = sin_cargar, encoding = "UTF-8"), e)))
    expect_equal(e$red$nodes, vista$nodes, ignore_attr = TRUE)
    expect_equal(e$red$options$nodeColor, vista$options$nodeColor)
  }
})

test_that("Leiden en la nube: su columna, su nombre en las tablas y lo que se guarda", {
  d <- read_any(demo_sav())
  s <- modifyList(base_com, list(comunidades = "leiden"))
  net <- nube_com(d, s)
  expect_null(attr(net, "comunidadesFallos"))
  col <- columnas_com(net, "leiden")
  expect_length(col, 1)
  expect_true(any(startsWith(names(scat_agrupaciones(net)), "Comunidades (Leiden)")))
  expect_equal(scat_grupo_corto("Leiden: 2"), "Grupo 2")
  o <- puntuaciones_opciones(d, net, s)
  expect_match(o$nombre[o$id == paste0("g:", col)], "^grupos_leiden_")
})

test_that("en las demás redes, «Leiden» es Leiden y no el vector propio principal", {
  d <- read_any(demo_sav())
  cuales <- c("genero", "educacion", "internet", "prensa", "tv")
  for (tipo in c("coincidencias", "loglineal")) {
    s <- list(type = tipo, vars = cuales, weight = "", pmax = 0.5, community = "leiden")
    set.seed(1)
    net <- suppressWarnings(net_build(d, s))
    g <- netCoin::toIgraph(net)
    set.seed(1)
    propio <- suppressWarnings(net_build(d, modifyList(s, list(community = "leading_eigen"))))
    expect_false(is.null(net$nodes$community), info = tipo)
    expect_false(is.null(propio$nodes$community), info = tipo)
    # la partición de Leiden maximiza la modularidad: no puede ser peor que la del otro método
    q <- function(x) igraph::modularity(g, as.integer(factor(x$nodes$community)))
    expect_gte(q(net), q(propio) - 1e-8)
    codigo <- net_code(s, d, net)
    expect_match(codigo, 'community = "leiden"', fixed = TRUE)
  }
  # Incidencias (allNet)
  inc <- apply_recipe(d, list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias",
                                   vars = c("internet", "prensa", "tv"), value = "Sí")))
  s <- list(type = "multiple", vars = "mr:medios", weight = "", pmax = 0.5, community = "leiden")
  expect_false(is.null(suppressWarnings(net_build(inc, s))$nodes$community))
  expect_equal(community_nombre("leiden"), "Leiden")
  # lo guardado antes con el nombre antiguo sigue siendo el vector propio principal
  expect_equal(community_nombre("leiden_eigen"), "Vector propio principal")
})
