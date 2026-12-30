# Árbol de segmentación (paso Análisis): CHAID si la dependiente es categórica y AID si es numérica.

spec_arbol <- function(...) {
  modifyList(list(type = "arbol", dep = "ingresos", vars = c("genero", "educacion", "edad", "tv"), title = "Árbol"), list(...))
}

test_that("según la dependiente se usa mchaid o maid, con los mínimos de la muestra", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  a <- net_build(d, spec_arbol())
  expect_s3_class(a, "maid")
  expect_equal(attr(a, "arbol")[c("metodo", "minsplit", "minnode")], list(metodo = "AID", minsplit = 200, minnode = 100))
  expect_true(var_label(d, "educacion") %in% names(a$predictors))     # se ven las etiquetas
  c <- net_build(d, spec_arbol(dep = "educacion", vars = c("ingresos", "internet", "edad")))
  expect_s3_class(c, "mchaid")
  chico <- net_build(d[1:450, ], spec_arbol())
  expect_equal(attr(chico, "arbol")[c("minsplit", "minnode")], list(minsplit = 100, minnode = 50))
  expect_equal(arbol_minimos(500), list(minsplit = 200, minnode = 100))
})

test_that("los pesos se ajustan para que sumen los casos de la muestra", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  d$grande <- d$peso * 1000
  a <- net_build(d, spec_arbol(weight = "peso"))
  b <- net_build(d, spec_arbol(weight = "grande"))
  expect_equal(sum(b$w), attr(b, "arbol")$n)
  expect_equal(b$splitstat, a$splitstat)
})

test_that("avisos: sin dependiente, sin explicativas o sin ninguna división", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  expect_error(net_build(d, spec_arbol(dep = "")), "quieres explicar")
  expect_error(net_build(d, spec_arbol(vars = "ingresos")), "explicativa")
  expect_error(net_build(d, spec_arbol(minsplit = 5000)), "ninguna división")
})

test_that("el árbol se crea en Análisis y se guarda para los informes con página e imagen", {
  skip_if_not_installed("mchaid")
  res <- probar_tabla_modulo(list(type = "arbol", a_dep = "ingresos", vars = c("genero", "educacion"), weight = ""),
                             list(), withr::local_tempdir())
  d <- read_any(demo_sav())
  a <- net_build(d, spec_arbol(vars = c("genero", "educacion")))
  r <- net_render(a, tempfile(fileext = ".html"), tempfile(fileext = ".png"))
  expect_true(file.exists(r$png))
  expect_match(leer_texto(r$html), "application/json", fixed = TRUE)
  expect_false(grepl("src=\"scripts/", leer_texto(r$html), fixed = TRUE))   # todo dentro del archivo
})

test_that("los criterios de significación llegan al ajuste", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  a <- net_build(d, spec_arbol())
  expect_equal(net_build(d, spec_arbol(mergalpha = 0.95, spltalpha = 0.05))$splitstat, a$splitstat)   # los de partida
  estricto <- net_build(d, spec_arbol(spltalpha = 1e-20))           # solo quedan las divisiones muy claras
  expect_lt(attr(estricto, "arbol")$nodos, attr(a, "arbol")$nodos)
  fusion <- net_build(d, spec_arbol(mergalpha = 0.999999))          # casi no fusiona: sale otro árbol
  expect_false(identical(fusion$splitstat, a$splitstat))
})

test_that("cada modalidad del dibujo sale en la página y en la imagen", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  expect_equal(arbol_grafico(list(treestyle = "classic", nodeplot = "box"), "AID", FALSE), list(treestyle = "classic"))
  expect_equal(arbol_grafico(list(nodeplot = "dots"), "CHAID", TRUE), list(treestyle = "boxes"))
  casos <- list(list(), list(treestyle = "classic"), list(nodeplot = "bar", shade = FALSE),
                list(nodeplot = "both", whisker = "tukey"), list(nodeplot = "dots", whisker = "minmax"))
  for (x in casos) {
    a <- net_build(d, do.call(spec_arbol, x))
    expect_no_warning(r <- net_render(a, tempfile(fileext = ".html"), tempfile(fileext = ".png")))
    expect_true(file.exists(r$png))
  }
})

test_that("en Análisis se cambia el dibujo y se pasa al gráfico fijo sin recalcular", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  ctx <- list(data = shiny::reactive(d), proj = shiny::reactiveValues(recipe = list(), original = d, dir = tempdir()),
              state = shiny::reactiveValues(redes_preset = NULL), can_edit = shiny::reactive(TRUE),
              results_changed = function() NULL)
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    session$setInputs(type = "arbol", a_dep = "ingresos", vars = c("genero", "educacion"), weight = "", go = 1)
    antes <- current$html
    session$setInputs(a_treestyle = "boxes")
    session$setInputs(a_treestyle = "classic")
    expect_equal(current$spec$treestyle, "classic")
    expect_false(identical(current$html, antes))
    session$setInputs(ver_fijo = 1)
    expect_match(output$net_view$html, "data:image/png", fixed = TRUE)
    expect_match(output$net_actions$html, "Descargar imagen", fixed = TRUE)
  })
})

test_that("las tablas usan los números de nodo del dibujo y cuadran con los casos", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  for (dep in c("ingresos", "educacion")) {
    s <- spec_arbol(dep = dep, vars = setdiff(c("genero", "educacion", "edad", "tv", "ingresos"), dep))
    a <- net_build(d, s)
    s$metodo <- attr(a, "arbol")$metodo
    provs <- tablas_de("arbol")
    nodos <- provs$nodos$df(d, a, s, NULL)
    expect_equal(nrow(nodos), attr(a, "arbol")$nodos)
    expect_equal(sum(arbol_nodos_parts(a)$n), attr(a, "arbol")$n)
    expect_false(is.unsorted(arbol_nodos_parts(a)$nodo))
    for (p in provs) {
      r <- p$build(d, a, s, list(), character())
      if (p$clave == "clasificacion" && dep == "ingresos") expect_null(r) else expect_gt(r$n, 0)
    }
    expect_equal(sum(arbol_imp_parts(a)$imp), 100)
    expect_no_error(htmltools::renderTags(explain_network(d, s, a)))
  }
  w <- net_build(d, spec_arbol(weight = "peso"))
  expect_null(arbol_imp_parts(w))
})

test_that("la tabla de clasificación nombra las categorías bajo un título común «Pronosticado»", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  s <- spec_arbol(dep = "educacion", vars = c("ingresos", "edad", "genero"))
  a <- net_build(d, s)
  cats <- colnames(a$freq)
  clas <- tablas_de("arbol")$clasificacion
  df <- clas$df(d, a, s, NULL)
  expect_equal(names(df), c("Observado", cats, "Total", "Sensibilidad (%)", "Precisión (%)", "F1 (%)", "Especificidad (%)"))
  sup <- attr(df, "cab_superior")
  expect_equal(sup$texto, c("Pronosticado", rep("", 5)))
  expect_equal(sup$desde, c(2, length(cats) + 2:6))
  expect_equal(sup$hasta, c(length(cats) + 1, length(cats) + 2:6))
  # las medidas, calculadas aparte a partir de la tabla de aciertos y fallos
  C <- mchaid::classification(a)$class
  tp <- diag(C); casos <- rowSums(C); pron <- colSums(C); n <- sum(C)
  t <- arbol_clas_parts(a)$tabla
  expect_equal(t$sens, unname(c(100 * tp / casos, 100 * sum(tp) / n)))
  expect_equal(t$espec[seq_along(cats)], unname(100 * (n - casos - pron + tp) / (n - casos)))
  expect_equal(t$f1[seq_along(cats)], unname(200 * tp / (casos + pron)))
  prec <- unname(100 * tp / pron)                             # sin ningún pronóstico, NaN: en el total cuenta como 0
  expect_equal(t$prec[seq_along(cats)], prec)
  expect_equal(t$prec[length(cats) + 1], sum(prec * casos, na.rm = TRUE) / n)
  expect_equal(t$f1[length(cats) + 1], sum(t$f1[seq_along(cats)] * casos) / n)
  nota <- clas$nota(d, a, s)                                  # las tres del conjunto, resumidas bajo la tabla
  for (m in c("sens", "espec", "prec", "f1")) expect_match(nota, paste(fmt_num(t[[m]][nrow(t)], 1), "%"), fixed = TRUE)
  lambda <- (sum(tp) / n - max(casos) / n) / (1 - max(casos) / n)
  expect_match(nota, paste("λ =", fmt_num(lambda, 3)), fixed = TRUE)
  X <- suppressWarnings(stats::chisq.test(C[, pron > 0], correct = FALSE))$statistic
  if (sum(pron > 0) > 1) expect_equal(arbol_clas_parts(a)$v, unname(sqrt(X / (n * (min(length(cats), sum(pron > 0)) - 1)))))
  expect_equal(arbol_v(matrix(c(10, 0, 0, 0, 10, 0, 0, 0, 0), 3)), 1)      # la categoría vacía no cuenta
  expect_true(is.na(arbol_v(matrix(c(10, 5, 0, 0), 2))))                  # todos pronosticados en la misma
  solo <- clas$df(d, a, s, "sens")                              # sin los casos no queda nada que agrupar
  expect_null(attr(solo, "cab_superior"))
  for (p in tablas_de("arbol")) {                                  # los nombres de fila no salen como columna
    columnas <- p$build(d, a, s, list(), character())$widget$x$tag$attribs$columns
    expect_false(".rownames" %in% vapply(columnas, function(x) x$id, ""))
  }
  grupos <- clas$build(d, a, s, list(), character())$widget$x$tag$attribs$columnGroups
  expect_length(grupos, 1)
  expect_no_error(flextable_caring(df))
})

test_that("las variables forzadas dividen los primeros niveles", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  a <- net_build(d, spec_arbol(forcevars = "genero", exhaust = TRUE))
  expect_equal(names(a$predictors)[a$paths[[1]][[1]]$v], var_label(d, "genero"))
  expect_error(net_build(d, spec_arbol(forcevars = c("genero", "tv"), depth = 1)), "forzadas")
})

test_that("el «Código R» del árbol repite el mismo ajuste, con y sin caring2", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  for (s in list(spec_arbol(), spec_arbol(dep = "educacion", vars = c("ingresos", "edad"), weight = "peso"),
                 spec_arbol(forcevars = "genero", missing = TRUE, nodeplot = "both"))) {
    a <- net_build(d, s)
    e <- new.env(parent = globalenv()); e$datos <- d
    grDevices::pdf(NULL)
    lineas <- strsplit(net_code(s, d, a), "\n")[[1]]
    code <- lineas[!startsWith(lineas, "tree_html(")]            # la página se abriría en el navegador
    invisible(utils::capture.output(eval(parse(text = code), e)))
    expect_equal(e$arbol$splitstat, a$splitstat)
    e2 <- new.env(parent = globalenv()); e2$datos <- d
    invisible(utils::capture.output(eval(parse(text = net_code_caring(s, d)), e2)))
    expect_equal(e2$red$splitstat, a$splitstat)
    grDevices::dev.off()
  }
})


test_that("las tablas del árbol se añaden al informe desde Análisis", {
  skip_if_not_installed("mchaid")
  res <- probar_tabla_modulo(list(type = "arbol", a_dep = "educacion", vars = c("ingresos", "edad", "genero"), weight = ""),
                             list(nodos = c("n", "pred"), clasificacion = c("frec", "sens", "f1"), importancia = "imp"),
                             withr::local_tempdir())
  expect_equal(res$cambios, 3)
  expect_equal(length(res$res), 3)
  expect_match(res$html, "Nodos finales", fixed = TRUE)
})

test_that("los segmentos se guardan como variable nominal, igual que los ve el árbol", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  d$educacion[1:40] <- NA
  d$ingresos[41:60] <- NA
  for (s in list(spec_arbol(), spec_arbol(missing = TRUE, weight = "peso"), spec_arbol(forcevars = "genero"))) {
    a <- net_build(d, s)
    o <- puntuaciones_opciones(d, a, s)
    paso <- paso_puntuaciones(d, a, s, o[o$id == "segmento", ])
    nuevo <- apply_recipe(d, list(paso))
    x <- nuevo$segmento
    expect_true(is.factor(x) && !is.ordered(x))
    expect_equal(levels(x), attr(a, "arbol")$defs[order(attr(a, "arbol")$numeros)])
    expect_equal(as.vector(table(x)[attr(a, "arbol")$defs]), as.vector(tabulate(a$node)))   # sin pesos: casos de cada nodo
    expect_equal(which(!is.na(x)), attr(a, "arbol")$filas)
    expect_equal(as.character(x[attr(a, "arbol")$filas]), attr(a, "arbol")$defs[a$node])
    expect_equal(vgroup_vars(nuevo, "Segmentos"), "segmento")
    e <- new.env(); e$datos <- as.data.frame(d)
    eval(parse(text = codigo_puntuaciones(paso)), e)
    expect_equal(as.character(e$datos$segmento), as.character(x))
  }
})

test_that("en Análisis, «Guardar en los datos» añade el paso de los segmentos", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  pasos <- list()
  ctx <- list(data = shiny::reactive(d), proj = shiny::reactiveValues(recipe = list(), original = d, dir = tempdir()),
              state = shiny::reactiveValues(redes_preset = NULL), can_edit = shiny::reactive(TRUE),
              results_changed = function() NULL, add_step = function(p) { pasos[[length(pasos) + 1]] <<- p; TRUE })
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    session$setInputs(type = "arbol", a_dep = "ingresos", vars = c("genero", "educacion"), weight = "", go = 1)
    expect_match(output$net_actions$html, "Guardar en los datos", fixed = TRUE)
    session$setInputs(guardar = 1)
    session$setInputs(gu_si_1 = TRUE, gu_nom_1 = "tramo", guardar_ok = 1)
  })
  expect_equal(pasos[[1]]$vars[[1]]$to, "tramo")
  expect_match(step_label(pasos[[1]]), "árbol de segmentación")
})

test_that("la predicción es opcional: la media del nodo o su categoría más frecuente", {
  skip_if_not_installed("mchaid")
  d <- read_any(demo_sav())
  for (dep in c("ingresos", "educacion")) {
    s <- spec_arbol(dep = dep, vars = setdiff(c("genero", "educacion", "edad", "ingresos"), dep))
    a <- net_build(d, s)
    o <- puntuaciones_opciones(d, a, s)
    expect_equal(o$marcado, c(TRUE, FALSE))
    paso <- paso_puntuaciones(d, a, s, o)
    nuevo <- apply_recipe(d, list(paso))
    expect_equal(vgroup_vars(nuevo, "Predicciones"), "prediccion")
    y <- nuevo$prediccion[attr(a, "arbol")$filas]
    if (dep == "ingresos") {
      expect_equal(as.numeric(y), unname(a$nodes[a$node, "mean"]))
    } else {
      expect_equal(levels(y), colnames(a$freq))
      expect_equal(is.ordered(y), is.ordered(d$educacion))
      expect_equal(as.integer(y), unname(apply(a$freq, 1, which.max))[a$node])
    }
    e <- new.env(); e$datos <- as.data.frame(d)
    eval(parse(text = codigo_puntuaciones(paso)), e)
    expect_equal(as.vector(e$datos$prediccion), as.vector(nuevo$prediccion))
    expect_equal(is.ordered(e$datos$prediccion), is.ordered(nuevo$prediccion))
  }
})

