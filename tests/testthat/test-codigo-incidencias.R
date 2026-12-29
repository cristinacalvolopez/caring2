# El «Código R» de Incidencias: netCoin::allNet, sin caring2, con la misma red que se ve
receta_inc <- list(
  list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias", vars = c("internet", "prensa", "tv"), value = "Sí"),
  list(op = "mrset", name = "redes", label = "Redes", type = "dicotomias", vars = c("prensa", "tv", "redes_sociales"),
       value = "Sí", ninguno = TRUE, fila_nsnc = TRUE, base = "opcion"))

test_that("el código de Incidencias da los mismos nodos y enlaces, sin caring2", {
  original <- read_any(demo_sav())
  # huecos, para que la base por opción tenga algo que hacer
  original$internet[1:60] <- NA
  original$prensa[30:90] <- NA
  original$tv[50:70] <- NA
  d <- apply_recipe(original, receta_inc)
  env <- new.env()
  eval(parse(text = recipe_to_code(receta_inc, demo_sav()), encoding = "UTF-8"), env)
  # los mismos huecos en los datos del script
  env$datos$internet[1:60] <- NA; env$datos$prensa[30:90] <- NA; env$datos$tv[50:70] <- NA
  env$conjuntos$medios <- mr_incidences(env$datos, mrsets(d)$medios)
  env$conjuntos$redes <- mr_incidences(env$datos, mrsets(d)$redes)

  casos <- list(
    uno = list(vars = "mr:medios", pmax = 0.5),
    dos = list(vars = c("mr:medios", "mr:redes"), pmax = 0.5, weight = "peso", labels = "etiqueta_conjunto"),
    cruce = list(vars = "mr:redes", cross = c("genero", "region"), pmax = 0.5, weight = "peso", otros = "Jaccard",
                 min_freq = 2, community = "louvain", layout = c("circle", "star"), title = "Una \"red\"", labels = "nombre"),
    texto = list(vars = "aficiones", sep = ";", pmax = 0.5, labels = "etiqueta", bonferroni = TRUE))
  solo_netcoin <- list2env(list(allNet = netCoin::allNet), parent = as.environment("package:stats"))
  for (k in names(casos)) {
    s <- c(list(type = "multiple", weight = ""), casos[[k]][setdiff(names(casos[[k]]), "weight")])
    if (!is.null(casos[[k]]$weight)) s$weight <- casos[[k]]$weight
    codigo <- net_code(s, d)
    expect_false(grepl("caring2::", codigo), info = k)
    codigo <- gsub("\n(library\\(netCoin\\)|plot\\(red\\)[^\n]*)", "", codigo)
    e <- new.env(parent = solo_netcoin)
    e$datos <- env$datos; e$conjuntos <- env$conjuntos
    set.seed(1)
    eval(parse(text = codigo, encoding = "UTF-8"), e)
    set.seed(1)
    vista <- suppressWarnings(net_build(d, s))
    expect_equal(as.character(e$red$nodes$nombre), as.character(vista$nodes$nombre), info = k)
    expect_equal(as.data.frame(e$red$links), as.data.frame(vista$links), info = k)
    expect_equal(as.data.frame(e$red$nodes)[names(vista$nodes)], as.data.frame(vista$nodes), info = k)
    expect_equal(e$red$options$nodeLabel, vista$options$nodeLabel, info = k)
  }
})
