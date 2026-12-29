# Tablas de Coincidencias y Respuesta múltiple (paso Analizar): relaciones entre categorías y frecuencias.

vars_coin <- c("genero", "educacion", "internet", "prensa")

test_that("Coincidencias y Respuesta múltiple tienen las mismas dos tablas, y las demás no", {
  for (tp in c("coincidencias", "multiple")) {
    expect_equal(names(tablas_de(tp)), c("relaciones", "frecuencias"), info = tp)
    pv <- tabla_proveedor(tp)
    expect_equal(pv$clave, "relaciones", info = tp)                    # la de por defecto
    campos <- c("titulo", "resultado", "tipos", "opts", "ui_extra", "hint", "build", "df", "nota", "spec_extra", "tipos_spec", "vacio")
    for (k in c("relaciones", "frecuencias")) {
      p <- tabla_proveedor(tp, k)
      expect_true(all(campos %in% names(p)), info = paste(tp, k))
      expect_type(p$hint(p$opts(list())), "character")
    }
  }
  expect_false(any(c("relaciones", "frecuencias") %in% names(tablas_de("loglineal"))))
  expect_false(any(c("relaciones", "frecuencias") %in% names(tablas_de("regresion"))))
})

test_that("las medidas de las relaciones son las de la red: Haberman y los estadísticos que se hayan añadido", {
  s <- list(type = "coincidencias", otros = c("Jaccard", "odds"))
  expect_equal(names(rel_tipos(s)), c("Haberman", "Jaccard", "odds", "p", "S", "Sig."))
  expect_equal(names(rel_tipos(list(type = "multiple"))), c("Haberman", "p", "S", "Sig."))
  pv <- tabla_proveedor("coincidencias", "relaciones")
  expect_equal(names(tipos_prov(pv, s)), names(rel_tipos(s)))
  # informe antiguo con una sola medida: no se inventa Haberman
  expect_equal(names(rel_tipos(list(type = "coincidencias", procedure = "Jaccard"))), c("Jaccard", "p", "S", "Sig."))
})

test_that("relaciones: nombres de las variables o etiquetas, ordenadas por Haberman, con p y S exactos", {
  d <- read_any(demo_sav())
  s <- list(type = "coincidencias", vars = vars_coin, signif = FALSE, otros = c("Jaccard", "coincidences", "relative"))
  net <- net_build(d, s)
  pn <- rel_parts(d, net, s, "nombre")
  pe <- rel_parts(d, net, s, "etiqueta")
  expect_equal(nrow(pn), nrow(net$links))
  expect_true(all(grepl(":", c(pn$a, pn$b))))                          # «educacion:Postgrado»
  expect_true(all(grepl("\\(.+\\)$", c(pe$a, pe$b))))                  # «Postgrado (Nivel educativo)»
  expect_true("Sin estudios (Nivel educativo)" %in% c(pe$a, pe$b))
  expect_true("educacion:Sin estudios" %in% c(pn$a, pn$b))
  expect_false(is.unsorted(rev(pn$Haberman)))                          # de mayor a menor
  expect_equal(pn$s, -log2(pn$p))                                      # S sin aproximar
  expect_equal(attr(pn, "medidas"), c("Haberman", "Jaccard", "coincidences", "relative"))
  # «relative» es la columna «Russell» de los enlaces
  expect_equal(sort(pn$relative), sort(net$links$Russell))
  tab <- rel_df(d, net, s)
  expect_equal(names(tab), c("Categoría 1", "Categoría 2", "Haberman", "Jaccard", "Coincidencias", "Relativas", "p", "S", "Sig."))
  expect_equal(names(rel_df(d, net, s, c("Haberman", "S"))), c("Categoría 1", "Categoría 2", "Haberman", "S"))
  # con etiquetas, la tabla guardada las usa
  tab_e <- rel_df(d, net, c(s, list(tabla_nombres = "etiqueta")))
  expect_true(any(grepl("(Nivel educativo)", tab_e$`Categoría 1`, fixed = TRUE)))
  # un widget con una columna por medida
  b <- tabla_proveedor("coincidencias", "relaciones")$build(d, net, s, list(nombres = "etiqueta"), ocultas = "Jaccard")
  expect_s3_class(b$widget, "reactable")
  expect_equal(names(b$ids), names(rel_tipos(s)))
  expect_true(all(lengths(b$ids) == 1))
  expect_match(b$note, "parejas")
})

test_that("relaciones sin enlaces: no hay tabla", {
  d <- read_any(demo_sav())
  s <- list(type = "multiple", vars = "aficiones", sep = ";", signif = TRUE)       # con los datos de demostración, ninguna es significativa
  net <- net_build(d, s)
  expect_null(rel_parts(d, net, s))
  expect_null(rel_df(d, net, s))
  expect_null(rel_reactable(d, net, s))
  expect_equal(rel_nota(d, net, s), "")
})

test_that("frecuencias de Coincidencias: casos y porcentaje por categoría, con etiquetas o nombres", {
  d <- read_any(demo_sav())
  s <- list(type = "coincidencias", vars = vars_coin, signif = FALSE)
  net <- net_build(d, s)
  pe <- frec_parts(d, net, s, "etiqueta")
  pn <- frec_parts(d, net, s, "nombre")
  expect_equal(nrow(pe), sum(vapply(d[vars_coin], function(x) nlevels(droplevels(x)), 1L)))
  expect_true(all(c("Género", "Nivel educativo") %in% pe$grupo))
  expect_true(all(c("genero", "educacion") %in% pn$grupo))
  f <- pe$n[pe$grupo == "Género" & pe$opcion == "Mujer"]
  expect_equal(f, sum(d$genero == "Mujer"))                              # casos reales
  expect_equal(pe$pct[pe$grupo == "Género" & pe$opcion == "Mujer"], 100 * f / nrow(d))
  tab <- frec_df(d, net, s)
  expect_equal(names(tab), c("Variable", "Categoría", "Casos", "%"))
  expect_equal(names(frec_df(d, net, s, "pct")), c("Variable", "Categoría", "%"))
  expect_equal(names(frec_df(d, net, c(s, list(tabla_nombres = "nombre"))))[1], "Variable")
  expect_true("genero" %in% frec_df(d, net, c(s, list(tabla_nombres = "nombre")))$Variable)
  # con pesos las frecuencias son ponderadas, y la nota lo dice
  sw <- c(s, list(weight = "peso"))
  netw <- net_build(d, sw)
  pw <- frec_parts(d, netw, sw)
  expect_equal(pw$n[pw$grupo == "Género" & pw$opcion == "Mujer"], sum(d$peso[d$genero == "Mujer"]))
  expect_match(frec_nota(d, netw, sw), "ponderadas")
  expect_false(grepl("ponderadas", frec_nota(d, net, s)))
  b <- tabla_proveedor("coincidencias", "frecuencias")$build(d, net, s, list(nombres = "etiqueta"), ocultas = "pct")
  expect_s3_class(b$widget, "reactable")
  expect_equal(names(b$ids), names(frec_tipos))
})

test_that("Incidencias: frecuencias y relaciones con las opciones y las variables cruzadas", {
  d <- read_any(demo_sav())
  s <- list(type = "multiple", vars = "aficiones", sep = ";", signif = FALSE, cross = "genero", otros = "Jaccard")
  net <- net_build(d, s)
  inc <- mr_network_incidences(d, s)
  expect_setequal(inc$ident[inc$grupo_id == "genero"], c("genero: Hombre", "genero: Mujer"))
  pe <- frec_parts(d, net, s, "etiqueta")
  pn <- frec_parts(d, net, s, "nombre")
  expect_true(all(c("cine", "deporte") %in% pe$opcion))
  expect_true("Género" %in% pe$grupo && "genero" %in% pn$grupo)
  expect_true("Aficiones (respuesta múltiple)" %in% pe$grupo && "aficiones" %in% pn$grupo)
  # los casos son los que marcan cada opción (entre los que contestan)
  m <- inc$m[stats::complete.cases(inc$m), ]
  expect_equal(pe$n[pe$opcion == "cine"], sum(m$cine))
  expect_equal(frec_cab(s), c("Conjunto o variable", "Opción"))
  rn <- rel_parts(d, net, s, "nombre"); re <- rel_parts(d, net, s, "etiqueta")
  expect_true("genero: Hombre" %in% c(rn$a, rn$b)); expect_true("Género: Hombre" %in% c(re$a, re$b))
  expect_equal(names(rel_df(d, net, s)), c("Categoría 1", "Categoría 2", "Haberman", "Jaccard", "p", "S", "Sig."))
})

test_that("Incidencias con varios conjuntos y opciones de dicotomías: el nombre de la variable", {
  d <- read_any(demo_sav())
  vs <- c("internet", "prensa")
  d <- apply_step(d, list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias", vars = vs, value = "Sí"))
  s <- list(type = "multiple", vars = c("mr:medios", "aficiones"), sep = ";", signif = FALSE)
  inc <- mr_network_incidences(d, s)
  expect_true(all(vs %in% inc$opcion_id))                                  # las opciones de las dicotomías llevan el nombre de su variable
  expect_false(any(vs %in% inc$opcion))                                    # y la etiqueta, el texto
  expect_true(all(startsWith(inc$ident, "medios: ") | startsWith(inc$ident, "aficiones: ")))
  net <- net_build(d, s)
  pn <- frec_parts(d, net, s, "nombre")
  expect_true(all(c("medios", "aficiones") %in% pn$grupo))
  expect_true("internet" %in% pn$opcion)
  pe <- frec_parts(d, net, s, "etiqueta")
  expect_true("Medios" %in% pe$grupo && !any(vs %in% pe$opcion))
})

test_that("el módulo muestra las tablas de Coincidencias y Respuesta múltiple y guarda las dos", {
  dir <- withr::local_tempdir()
  r <- probar_tabla_modulo(list(type = "coincidencias", vars = vars_coin, pmax = 0.5, otros = c("Jaccard", "odds")),
                           list(relaciones = c("Haberman", "Jaccard", "S"), frecuencias = NULL), dir)
  expect_match(r$html, "Relaciones entre categorías", fixed = TRUE)
  expect_match(r$html, "Frecuencias", fixed = TRUE)
  expect_length(r$res, 2)
  tit <- vapply(r$res, function(x) load_result(r$dir, x$id)$title, "")
  expect_setequal(sub(" · .*", "", tit), c("Relaciones", "Frecuencias"))
  rel <- load_result(r$dir, r$res[[which(startsWith(tit, "Relaciones"))]]$id)
  expect_equal(names(rel$object$table), c("Categoría 1", "Categoría 2", "Haberman", "Jaccard", "S"))
  expect_equal(rel$object$spec$tabla, "relaciones")
  expect_equal(rel$object$spec$tabla_nombres, "nombre")                    # por defecto, los nombres de las variables
  fr <- load_result(r$dir, r$res[[which(startsWith(tit, "Frecuencias"))]]$id)
  expect_equal(names(fr$object$table), c("Variable", "Categoría", "Casos", "%"))
  expect_equal(fr$object$spec$tabla_nombres, "etiqueta")                    # por defecto, las etiquetas
  expect_true("Género" %in% fr$object$table$Variable)
})

test_that("las tablas guardadas de Coincidencias se rehacen con los datos nuevos", {
  d <- read_any(demo_sav())
  s <- list(type = "coincidencias", vars = vars_coin, signif = FALSE, title = "Prueba", otros = "Jaccard")
  net <- net_build(d, s)
  dir <- withr::local_tempdir()
  ids <- lapply(c("relaciones", "frecuencias"), function(k) {
    pv <- tabla_proveedor("coincidencias", k)
    sp <- c(s, pv$spec_extra(list(nombres = "etiqueta"), NULL))
    save_result(dir, "tabla", paste0(pv$resultado, " · Prueba"), list(table = pv$df(d, net, sp, NULL), spec = sp), data_hash = "viejo")
  })
  expect_equal(suppressWarnings(refresh_results(dir, d, "nuevo")), 2)
  rel <- load_result(dir, ids[[1]])
  expect_equal(rel$title, "Relaciones · Prueba")
  expect_true(any(grepl("(Nivel educativo)", rel$object$table$`Categoría 1`, fixed = TRUE)))
  expect_equal(names(load_result(dir, ids[[2]])$object$table), c("Variable", "Categoría", "Casos", "%"))
})

test_that("Incidencias: el texto de los nodos puede ser la etiqueta o el nombre de la variable, con o sin el conjunto", {
  d <- read_any(demo_sav())
  s <- list(type = "multiple", vars = "aficiones", sep = ";", pmax = 0.5, cross = c("genero", "internet", "prensa"))
  et <- function(estilo) { n <- net_build(d, modifyList(s, list(labels = estilo))); stats::setNames(n$nodes$etiqueta, n$nodes$nombre) }
  e <- et("etiqueta")
  expect_equal(unname(e[["cine"]]), "cine")
  expect_equal(unname(e[["Género: Hombre"]]), "Hombre")
  # «Sí» y «No» se repiten en dos variables cruzadas: a esos se les añade la variable para distinguirlos
  expect_true(all(c("Sí (Usa internet)", "Sí (Lee prensa)") %in% e))
  expect_false(any(duplicated(e)))
  expect_equal(unname(et("etiqueta_conjunto")[["Género: Hombre"]]), "Hombre (Género)")
  expect_equal(unname(et("etiqueta_conjunto")[["cine"]]), "cine (Aficiones (respuesta múltiple))")
  expect_equal(unname(et("nombre_conjunto")[["Género: Hombre"]]), "Hombre (genero)")
  expect_equal(unname(et("nombre_conjunto")[["cine"]]), "cine (aficiones)")
  expect_true("Sí (internet)" %in% et("nombre"))
  # los identificadores de los nodos y los enlaces no cambian, y la red usa la columna nueva
  n <- net_build(d, modifyList(s, list(labels = "etiqueta")))
  expect_equal(n$options$nodeLabel, "etiqueta")
  expect_equal(n$options$nodeName, "nombre")
  expect_true("Género: Hombre" %in% n$nodes$nombre)
  expect_equal(n$links[c("Source", "Target")], net_build(d, modifyList(s, list(labels = "nombre")))$links[c("Source", "Target")])
  # una receta antigua, sin `labels`, se queda como estaba
  v <- net_build(d, s)
  expect_false("etiqueta" %in% names(v$nodes))
  expect_equal(v$options$nodeLabel, "nombre")
})

test_that("Incidencias ofrece cuatro maneras de escribir los nodos, con la etiqueta por defecto", {
  expect_equal(unname(node_label_styles_mr), c("etiqueta", "nombre", "etiqueta_conjunto", "nombre_conjunto"))
  expect_true("labels" %in% net_options("multiple"))
  d <- read_any(demo_sav())
  proj <- shiny::reactiveValues(recipe = list(), original = d, dir = withr::local_tempdir())
  ctx <- list(data = shiny::reactive(d), proj = proj, state = shiny::reactiveValues(redes_preset = NULL),
              can_edit = shiny::reactive(TRUE), results_changed = function() NULL)
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    session$setInputs(type = "multiple")
    html <- as.character(output$adv_opts$html)
    expect_match(html, "Nombres de los nodos", fixed = TRUE)
    for (x in names(node_label_styles_mr)) expect_match(html, x, fixed = TRUE)
    expect_match(html, 'value="etiqueta" selected', fixed = TRUE)                 # la etiqueta, por defecto
    expect_false(grepl("Solo la categoría", html, fixed = TRUE))
    session$setInputs(vars = "aficiones", labels = "nombre_conjunto")
    expect_equal(spec()$labels, "nombre_conjunto")
  })
  cod <- paste(net_code(list(type = "multiple", vars = "aficiones", labels = "etiqueta_conjunto", pmax = 0.05, weight = ""), d), collapse = "\n")
  expect_match(cod, 'cine (Aficiones (respuesta múltiple))', fixed = TRUE)   # el texto de los nodos
  expect_match(cod, 'red$options$nodeLabel <- "etiqueta"', fixed = TRUE)
})

test_that("Incidencias solo ofrece conjuntos, y avisa si no hay ninguno", {
  d <- read_any(demo_sav())                     # tiene una variable de texto (aficiones) y ningún conjunto
  con <- apply_recipe(d, list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias",
                                   vars = c("internet", "prensa", "tv"), value = "Sí")))
  for (datos in list(d, con)) {
    proj <- shiny::reactiveValues(recipe = list(), original = datos, dir = withr::local_tempdir())
    ctx <- list(data = shiny::reactive(datos), proj = proj, state = shiny::reactiveValues(redes_preset = NULL),
                can_edit = shiny::reactive(TRUE), results_changed = function() NULL)
    shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
      session$setInputs(type = "multiple")
      html <- as.character(output$var_inputs$html)
      expect_match(html, "necesita al menos un conjunto", fixed = TRUE)
      expect_false(grepl("aficiones|Separador de las opciones", html))
      if (identical(datos, d)) {
        expect_match(html, "Todavía no hay ningún conjunto", fixed = TRUE)
        expect_false(grepl("Cruzar con", html, fixed = TRUE))
      } else {
        expect_match(html, "mr:medios", fixed = TRUE)
        expect_match(html, "Cruzar con", fixed = TRUE)
      }
    })
  }
})
