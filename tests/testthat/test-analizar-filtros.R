# Filtros del paso Analizar: el p máximo de las relaciones, y los dos grupos del panel.

test_that("el p máximo: nuevo número de 0 a 1 y compatibilidad con las recetas antiguas", {
  # recetas nuevas
  expect_equal(net_pmax(list(type = "correlaciones", pmax = 0.01)), 0.01)
  expect_equal(net_pmax(list(type = "correlaciones", pmax = 1)), 1)
  expect_equal(net_pmax(list(type = "regresion", pmax = 1)), 1)
  expect_equal(net_pmax(list(type = "regresion")), 0.05)                       # sin nada, lo habitual
  # fuera de 0-1 o sin sentido
  expect_equal(net_pmax(list(type = "correlaciones", pmax = 7)), 1)
  expect_gt(net_pmax(list(type = "correlaciones", pmax = -1)), 0)
  expect_equal(net_pmax(list(type = "correlaciones", pmax = NA)), 0.05)
  expect_equal(net_pmax(list(type = "correlaciones", pmax = "0,2")), 0.05)     # un texto que no es número
  # en los contrastes unilaterales solo hay asociaciones positivas: 0,5 ya es no filtrar
  for (tp in tipos_unilaterales) expect_equal(net_pmax(list(type = tp, pmax = 1)), 0.5, info = tp)
  expect_equal(net_pmax(list(type = "coincidencias", pmax = 0.2)), 0.2)
  # recetas antiguas con signif
  expect_equal(net_pmax(list(type = "coincidencias", signif = TRUE)), 0.05)
  expect_equal(net_pmax(list(type = "coincidencias", signif = FALSE)), 0.5)
  expect_equal(net_pmax(list(type = "regresion", signif = FALSE)), 0.5)
  expect_equal(net_pmax(list(type = "correlaciones", signif = FALSE)), 1)
  expect_equal(pmax_txt(0.05), "0,05")
  expect_equal(pmax_txt(1), "1")
})

test_that("el p máximo cambia los enlaces que salen", {
  d <- read_any(demo_sav())
  v <- c("edad", "ingresos", "ideologia", "confianza_ciencia")
  n <- function(...) nrow(suppressWarnings(net_build(d, list(type = "correlaciones", vars = v, ...)))$links)
  expect_equal(n(), n(pmax = 0.05))                                           # lo habitual por defecto
  expect_lt(n(pmax = 0.05), n(pmax = 1))
  expect_lt(n(pmax = 0.001), n(pmax = 0.05))
  expect_equal(n(pmax = 1), choose(4, 2))                                     # sin filtro: todas las parejas
  expect_equal(n(pmax = 1), n(signif = FALSE))                                # y es lo que antes era desmarcar la casilla
  expect_equal(n(pmax = 0.05), n(signif = TRUE))
  # coincidencias: 1 y 0,5 dan lo mismo (solo asociaciones positivas)
  m <- function(p) nrow(net_build(d, list(type = "coincidencias", vars = c("genero", "educacion", "internet", "prensa"), pmax = p))$links)
  expect_equal(m(1), m(0.5))
  expect_lt(m(0.05), m(0.5))
  expect_equal(m(0.5), nrow(net_build(d, list(type = "coincidencias", vars = c("genero", "educacion", "internet", "prensa"), signif = FALSE))$links))
  # log-lineal: un p mayor que 0,5 no debe quitar enlaces (logCoin lo interpretaría al revés)
  l <- function(p) nrow(net_build(d, list(type = "loglineal", vars = c("genero", "educacion", "internet", "prensa"), pmax = p))$links)
  expect_equal(l(1), l(0.5))
  expect_gte(l(0.5), l(0.05))
})

test_that("Log-lineal: por defecto una cola (solo positivas); con dos colas también salen las negativas", {
  d <- read_any(demo_sav())
  v <- c("genero", "educacion", "internet", "prensa")
  s1 <- list(type = "loglineal", vars = v, pmax = 0.05)
  s2 <- modifyList(s1, list(twotails = TRUE))
  n1 <- net_build(d, s1); n2 <- net_build(d, s2)
  expect_true(all(n1$links$Estimate > 0))                                      # una cola: solo positivas
  expect_true(any(n2$links$Estimate < 0) && any(n2$links$Estimate > 0))        # dos colas: de las dos clases
  expect_gt(nrow(n2$links), nrow(n1$links))
  expect_equal(nrow(net_build(d, modifyList(s1, list(twotails = FALSE)))$links), nrow(n1$links))
  # el p máximo: con una cola, más de 0,5 no cambia nada; con dos colas llega hasta 1 (todas las asociaciones)
  expect_equal(net_pmax(modifyList(s1, list(pmax = 1))), 0.5)
  expect_equal(net_pmax(modifyList(s2, list(pmax = 1))), 1)
  expect_gt(nrow(net_build(d, modifyList(s2, list(pmax = 1)))$links), nrow(net_build(d, modifyList(s2, list(pmax = 0.5)))$links))
  # solo es para el log-lineal: Coincidencias y Respuesta múltiple siguen con una cola aunque se pida
  expect_equal(net_pmax(list(type = "coincidencias", pmax = 1, twotails = TRUE)), 0.5)
  expect_equal(net_pmax(list(type = "multiple", pmax = 1, twotails = TRUE)), 0.5)
  # la tabla de asociaciones trae los dos signos, ordenada de mayor a menor efecto
  pr <- loglin_parts(n2)
  expect_true(any(pr$efecto < 0) && !is.unsorted(rev(pr$efecto)))
  expect_equal(pr$s, -log2(pr$p))
  expect_true("Pr(>|z|)" %in% names(n2$links) && "Pr(>z)" %in% names(n1$links))
  # opciones, código y explicación
  expect_true("twotails" %in% net_options("loglineal"))
  expect_false(any(c("twotails") %in% unlist(lapply(setdiff(names(net_types), "loglineal"), net_options))))
  expect_true("twotails" %in% filtros_relaciones)
  expect_false(grepl("twotails", paste(net_code(modifyList(s1, list(weight = ""))), collapse = "\n")))
  expect_match(paste(net_code(modifyList(s2, list(weight = ""))), collapse = "\n"), "twotails = TRUE", fixed = TRUE)
  expect_match(as.character(explain_network(d, s2, n2)), "los dos lados")
  expect_match(as.character(explain_network(d, s1, n1)), "un solo lado")
})

test_that("Log-lineal: la casilla de dos colas está en Filtros y llega a la receta, apagada por defecto", {
  d <- read_any(demo_sav())
  proj <- shiny::reactiveValues(recipe = list(), original = d, dir = withr::local_tempdir())
  ctx <- list(data = shiny::reactive(d), proj = proj, state = shiny::reactiveValues(redes_preset = NULL),
              can_edit = shiny::reactive(TRUE), results_changed = function() NULL)
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    session$setInputs(type = "loglineal", vars = c("genero", "internet"))
    html <- as.character(output$main_opts$html)
    expect_match(html, "Incluir también las asociaciones negativas", fixed = TRUE)
    expect_match(html, "una cola", fixed = TRUE)
    expect_false(isTRUE(spec()$twotails))
    session$setInputs(twotails = TRUE)
    expect_true(spec()$twotails)
    session$setInputs(type = "coincidencias")
    expect_false(grepl("Incluir también las asociaciones negativas", as.character(output$main_opts$html), fixed = TRUE))
    expect_null(spec()$twotails)
  })
})

test_that("«Opciones de texto»: el nombre de los nodos va al final, tras el tamaño del texto", {
  d <- read_any(demo_sav())
  proj <- shiny::reactiveValues(recipe = list(), original = d, dir = withr::local_tempdir())
  ctx <- list(data = shiny::reactive(d), proj = proj, state = shiny::reactiveValues(redes_preset = NULL),
              can_edit = shiny::reactive(TRUE), results_changed = function() NULL)
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    for (tp in c("coincidencias", "correlaciones", "loglineal", "regresion", "trayectorias")) {
      session$setInputs(type = tp)
      texto <- as.character(output$adv_opts$html)
      expect_match(texto, "Nombres de los nodos", fixed = TRUE, info = tp)
      expect_lt(regexpr("Tamaño del texto", texto, fixed = TRUE), regexpr("Nombres de los nodos", texto, fixed = TRUE))
      expect_false(grepl("Nombres de los nodos", as.character(output$main_opts$html), fixed = TRUE), info = tp)
    }
    session$setInputs(type = "correlaciones")
    expect_match(as.character(output$adv_opts$html), "Etiqueta de la variable", fixed = TRUE)
    expect_false(grepl("Solo la categoría", as.character(output$adv_opts$html), fixed = TRUE))
    session$setInputs(type = "coincidencias")
    expect_match(as.character(output$adv_opts$html), "Solo la categoría", fixed = TRUE)
    # donde no hay nombres de nodos que elegir, solo queda el tamaño del texto
    session$setInputs(type = "factorial")
    expect_false(grepl("Nombres de los nodos", as.character(output$adv_opts$html), fixed = TRUE))
    expect_match(as.character(output$adv_opts$html), "Tamaño del texto", fixed = TRUE)
    session$setInputs(type = "coincidencias", labels = "original")
    expect_equal(spec()$labels, "original")
  })
})

test_that("Respuesta múltiple admite la corrección de Bonferroni, igual que Coincidencias", {
  expect_true("bonferroni" %in% net_options("multiple"))
  d <- read_any(demo_sav())
  s <- list(type = "multiple", vars = "aficiones", sep = ";", cross = c("genero", "educacion", "internet", "prensa"), pmax = 0.05)
  sin <- nrow(net_build(d, s)$links)
  con <- nrow(net_build(d, modifyList(s, list(bonferroni = TRUE)))$links)
  expect_gt(sin, 0)
  expect_lt(con, sin)                                                          # más exigente: salen menos enlaces
  expect_match(as.character(explain_network(d, modifyList(s, list(bonferroni = TRUE)), net_build(d, modifyList(s, list(bonferroni = TRUE))))),
               "Bonferroni")
})

test_that("el p máximo sale en las notas, la explicación y el código", {
  d <- read_any(demo_sav())
  v <- c("edad", "ingresos", "ideologia", "confianza_ciencia")
  s <- list(type = "correlaciones", vars = v, pmax = 0.2)
  net <- suppressWarnings(net_build(d, s))
  expect_match(cor_nota(d, net, s), "p < 0,2")
  expect_match(cor_nota(d, net, modifyList(s, list(pmax = 1))), "sin filtrar")
  expect_match(as.character(explain_network(d, s, net)), "p &lt; 0,2|p < 0,2")
  expect_match(as.character(explain_network(d, modifyList(s, list(pmax = 1)), net)), "sin filtrar")
  expect_match(as.character(explain_network(d, modifyList(s, list(pmax = 0.01)), net)), "estadísticamente significativas")
  expect_match(paste(net_code(modifyList(s, list(weight = ""))), collapse = "\n"), "pmax = 0.2", fixed = TRUE)
  expect_false(grepl("signif", paste(net_code(modifyList(s, list(weight = ""))), collapse = "\n")))
})

test_that("el panel Filtros tiene primero las relaciones y después los nodos, y se rellena según el tipo", {
  expect_equal(filtros_relaciones, c("pmax", "bonferroni", "hide_neg", "twotails"))
  expect_equal(filtros_nodos, c("min_freq", "degree", "isolated", "maxn"))
  todos <- unlist(lapply(names(net_types), net_options))
  expect_false("signif" %in% todos)
  expect_true(all(c("pmax") %in% net_options("coincidencias")))
  expect_true(all(c("pmax", "hide_neg", "isolated") %in% net_options("regresion")))
  expect_false(any(c(filtros_relaciones, filtros_nodos) %in% net_options("evolucion")))
  expect_equal(intersect(net_options("factorial"), c(filtros_relaciones, filtros_nodos)), "maxn")
})

test_that("el control del p máximo existe en la interfaz y llega a la receta", {
  d <- read_any(demo_sav())
  proj <- shiny::reactiveValues(recipe = list(), original = d, dir = withr::local_tempdir())
  ctx <- list(data = shiny::reactive(d), proj = proj, state = shiny::reactiveValues(redes_preset = NULL),
              can_edit = shiny::reactive(TRUE), results_changed = function() NULL)
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    session$setInputs(type = "correlaciones")
    html <- as.character(output$main_opts$html)
    expect_match(html, "Mostrar solo las relaciones con p menor que", fixed = TRUE)
    expect_match(html, "no se filtra nada", fixed = TRUE)
    expect_false(grepl("solo se dibujan asociaciones positivas|Aquí solo", html))
    session$setInputs(vars = c("edad", "ingresos"), pmax = 0.2)
    expect_equal(spec()$pmax, 0.2)
    session$setInputs(pmax = 3);   expect_equal(spec()$pmax, 1)                    # se acota a 0-1
    session$setInputs(pmax = NA);  expect_equal(spec()$pmax, 0.05)                 # vacío: lo habitual
    session$setInputs(type = "coincidencias")
    expect_match(as.character(output$main_opts$html), "Aquí solo se dibujan asociaciones positivas", fixed = TRUE)
    session$setInputs(type = "factorial")
    expect_null(spec()$pmax)
  })
})
