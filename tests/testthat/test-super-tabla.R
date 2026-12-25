# Explorar: tabla de varias variables a la vez («supertabla»)

st_datos <- function() {
  d <- data.frame(
    f = factor(rep(c("a", "b", "c"), c(5, 2, 8)), levels = c("a", "b", "c")),                  # 15 casos
    o = factor(rep(c("bajo", "medio", "alto", NA), c(6, 2, 5, 2)), levels = c("bajo", "medio", "alto"), ordered = TRUE),
    n = c(1:13, NA, NA),                                                                         # 13 válidos, 2 perdidos
    t = rep(c("x", "y", "z"), 5), stringsAsFactors = FALSE,
    p = rep(c(1, 3), length.out = 15))
  attr(d$f, "label") <- "Pregunta F"
  attr(d$n, "label") <- "Números"
  attr(d$o, "label") <- "Escala"
  attr(d$t, "label") <- "Texto"
  d
}

# Las filas de una variable de la tabla que se ve (sin su fila de encabezado)
bloque <- function(r, lab) {
  cab <- attr(r$table, "cabeceras")
  i <- cab[match(lab, r$table[[1]][cab])]
  fin <- c(cab[cab > i], nrow(r$table) + 1)[1] - 1
  r$table[seq(i + 1, fin), , drop = FALSE]
}

test_that("la supertabla pone el nombre de cada variable en su propia fila y comparte las columnas", {
  d <- st_datos()
  r <- explore_super(d, c("f", "n", "o"))
  expect_equal(names(r$table), c("Categoría", "n", "% / Media", "% válido / Desv. típica"))
  expect_equal(r$kind, "super")
  expect_null(r$plot)
  expect_equal(attr(r$table, "cabeceras"), c(1, 5, 8))
  expect_equal(r$cabeceras, c(1, 5, 8))
  expect_equal(r$table[[1]][c(1, 5, 8)], c("Pregunta F", "Números", "Escala"))
  expect_true(all(unlist(r$table[c(1, 5, 8), 2:4]) == ""))                 # las filas de encabezado no llevan cifras
  # categórica: una fila por categoría
  b <- bloque(r, "Pregunta F")
  expect_equal(b$Categoría, c("a", "b", "c"))
  expect_equal(b$n, c("5", "2", "8"))
  expect_equal(b[[3]], fmt_pct(c(5, 2, 8) / 15))
  expect_equal(b[[4]], fmt_pct(c(5, 2, 8) / 15))
  # numérica: n válidos, media y desviación típica, más sus perdidos
  b <- bloque(r, "Números")
  expect_equal(b$Categoría, c("Media y desv. típica", "Perdidos"))
  expect_equal(b$n, c("13", "2"))
  expect_equal(b[[3]], c(fmt_num(mean(1:13)), fmt_pct(2 / 15)))
  expect_equal(b[[4]], c(fmt_num(stats::sd(1:13)), ""))
  # ordinal: como categórica, con perdidos; % válido sin ellos
  b <- bloque(r, "Escala")
  expect_equal(b$Categoría, c("bajo", "medio", "alto", "Perdidos"))
  expect_equal(b[[3]][1], fmt_pct(6 / 15)); expect_equal(b[[4]][1], fmt_pct(6 / 13))
  expect_equal(b[[4]][4], "")
  # el CSV: sin encabezados y con la variable en cada fila
  expect_equal(names(r$plana), c("Variable", "Categoría", "n", "% / Media", "% válido / Desv. típica"))
  expect_equal(nrow(r$plana), nrow(r$table) - 3)
  expect_equal(r$plana$Variable[1:3], rep("Pregunta F", 3))
  expect_equal(r$plana$Categoría[1:4], c("a", "b", "c", "Media y desv. típica"))
  expect_equal(r$plana$Variable[4], "Números")
})

test_that("la supertabla respeta los pesos y salta el texto avisando", {
  d <- st_datos()
  r <- explore_super(d, c("f", "t", "n"), weight = "p")
  expect_match(r$subtitle, "ponderado")
  w <- d$p
  expect_equal(bloque(r, "Pregunta F")$n, fmt_int(c(sum(w[d$f == "a"]), sum(w[d$f == "b"]), sum(w[d$f == "c"]))))
  m <- sum(w[1:13] * (1:13)) / sum(w[1:13])
  expect_equal(bloque(r, "Números")[[3]][1], fmt_num(m))
  expect_match(r$stats, "No se han incluido por ser de texto: Texto\\.")
  expect_equal(r$saltadas, "Texto")
  expect_false("Texto" %in% r$table[[1]])
  # sin ninguna variable válida, error claro; una variable que no existe también
  expect_error(explore_super(d, "t"), "nada que resumir")
  expect_error(explore_super(d, c("f", "no_existe")), "no existe")
})

test_that("cada variable se ordena por su propia frecuencia", {
  d <- st_datos()                                      # f por frecuencia: c, a, b
  expect_equal(bloque(explore_super(d, c("f", "n"), orden = "desc"), "Pregunta F")$Categoría, c("c", "a", "b"))
  expect_equal(bloque(explore_super(d, c("f", "n")), "Pregunta F")$Categoría, c("a", "b", "c"))
  # las ordinales conservan su escala salvo que se pida
  o <- function(...) bloque(explore_super(d, c("o", "f"), ...), "Escala")$Categoría[1:3]
  expect_equal(o(orden = "desc"), c("bajo", "medio", "alto"))
  expect_equal(o(orden = "desc", ordinales = TRUE), c("bajo", "alto", "medio"))
})

test_that("la fila de perdidos y la de total se pueden mostrar o no, en todas las variables", {
  d <- st_datos()
  cuantas <- function(r, cat) sum(r$table[[1]] == cat)
  # perdidos: una por variable que los tiene (n y o), también las categóricas
  r <- explore_super(d, c("f", "n", "o"))
  expect_equal(cuantas(r, "Perdidos"), 2)
  r1 <- explore_super(d, c("f", "n", "o"), perdidos = FALSE)
  expect_equal(cuantas(r1, "Perdidos"), 0)
  expect_equal(nrow(r1$table), nrow(r$table) - 2)
  expect_equal(bloque(r1, "Escala")$Categoría, c("bajo", "medio", "alto"))
  expect_equal(bloque(r1, "Números")$n, "13")                                     # los válidos no cambian
  expect_equal(bloque(r1, "Escala")[[4]][1], fmt_pct(6 / 13))                      # el % válido tampoco
  expect_equal(cuantas(r1, "Total"), 0)                                            # sin totales por defecto
  # totales: todos los casos de la variable, perdidos incluidos aunque su fila no se vea
  for (pd in c(TRUE, FALSE)) {
    t <- explore_super(d, c("f", "n", "o"), perdidos = pd, totales = TRUE)
    expect_equal(cuantas(t, "Total"), 3)
    for (v in c("Pregunta F", "Números", "Escala")) {
      b <- bloque(t, v)
      expect_equal(b$Categoría[nrow(b)], "Total"); expect_equal(b$n[nrow(b)], "15")
      expect_equal(b[[3]][nrow(b)], "100,0 %"); expect_equal(b[[4]][nrow(b)], "")
    }
  }
  expect_match(explore_super(d, c("f", "n"), totales = TRUE)$stats, "El total de cada variable cuenta todos sus casos")
  expect_equal(r$raw$rol[r$raw$Categoría %in% "Perdidos"], c("perdidos", "perdidos"))
  # con pesos, el total pesa
  tp <- explore_super(d, c("f", "n"), weight = "p", totales = TRUE)
  expect_equal(bloque(tp, "Pregunta F")$n[4], fmt_int(sum(d$p)))
})

test_that("la receta con varias variables se regenera igual", {
  d <- st_datos()
  sp <- list(mode = "one", v1 = "f", vars = c("f", "n"), weight = NULL, orden = "original")
  r <- explore_from_spec(d, sp)
  expect_equal(r$kind, "super")
  expect_equal(r$table, explore_super(d, c("f", "n"))$table)
  # las opciones de la receta, y las recetas guardadas con el nombre anterior de la de perdidos
  sp2 <- c(sp, list(perdidos = FALSE, totales = TRUE, listwise = TRUE))
  expect_equal(explore_from_spec(d, sp2)$table, explore_super(d, c("f", "n"), perdidos = FALSE, totales = TRUE, listwise = TRUE)$table)
  expect_equal(explore_from_spec(d, c(sp, list(perdidos_num = FALSE)))$table, explore_super(d, c("f", "n"), perdidos = FALSE)$table)
  # una sola variable en `vars` (o ninguna) sigue siendo la tabla de siempre
  expect_equal(explore_from_spec(d, list(mode = "one", v1 = "f", vars = "f"))$table$Categoría[1:3], c("a", "b", "c"))
  expect_null(explore_from_spec(d, list(mode = "one", v1 = "f"))$kind)
  # al cambiar los datos se recalcula con los nuevos
  d2 <- d[d$f != "a", ]
  d2$f <- droplevels(d2$f)
  expect_equal(bloque(explore_from_spec(d2, sp), "F")$Categoría, c("b", "c"))     # (al recortar filas se pierden las etiquetas)
})

test_that("las filas de encabezado se combinan en pantalla, en Word/PowerPoint y en el Excel", {
  d <- st_datos()
  r <- explore_super(d, c("f", "n"))
  # HTML (Explorar, editor e informes): una celda que ocupa todo el ancho
  h <- as.character(html_table(r$table, num_cols = names(r$table)[-1]))
  expect_equal(lengths(regmatches(h, gregexpr('<tr class="grp"', h))), 2)
  expect_equal(lengths(regmatches(h, gregexpr('colspan="4"', h))), 2)
  expect_match(h, "Pregunta F")
  # una tabla normal no cambia
  expect_no_match(as.character(html_table(explore_one(d, "f")$table)), "colspan")
  # flextable: las filas de encabezado se combinan, y se dibuja la imagen
  ft <- flextable_caring(r$table)
  expect_equal(unname(ft$body$spans$rows[1, ]), c(4, 0, 0, 0))
  expect_equal(unname(ft$body$spans$rows[2, ]), c(1, 1, 1, 1))
  png <- tempfile(fileext = ".png"); on.exit(unlink(png))
  expect_false(is.null(save_table_png(r$table, r$title, png)))
  expect_true(file.exists(png) && file.size(png) > 0)
  # la tabla de otro tipo no lleva marcas
  expect_no_error(flextable_caring(explore_one(d, "f")$table))
})

test_that("el Excel lleva números de verdad, combina cada variable y el CSV es plano", {
  d <- st_datos()
  r <- explore_super(d, c("f", "n"), totales = TRUE)
  f <- tempfile(fileext = ".xlsx")
  on.exit(unlink(f))
  export_super_xlsx(r, f)
  x <- openxlsx::read.xlsx(f, startRow = 4, sep.names = " ")
  x <- x[!is.na(x[[1]]) & !grepl("^En las", x[[1]]), ]
  expect_equal(names(x), c("Categoría", "n", "% / Media", "% válido / Desv. típica"))
  expect_equal(nrow(x), nrow(r$table))
  expect_true(is.numeric(x$n) && is.numeric(x[[3]]))
  expect_equal(x[[3]][x$Categoría == "a"], 5 / 15)
  expect_equal(x[[3]][x$Categoría == "Media y desv. típica"], mean(1:13))
  expect_true(is.na(x$n[x$Categoría == "Pregunta F"]))                      # la fila de encabezado no lleva cifras
  expect_equal(x[[3]][x$Categoría == "Total"], c(1, 1))
  expect_true(is.na(x[[4]][x$Categoría == "Perdidos"]))
  expect_length(openxlsx::loadWorkbook(f)$worksheets[[1]]$mergeCells, 2)    # una variable, una celda combinada
  # el CSV, plano: cinco columnas y la variable en cada fila
  expect_equal(names(r$plana), c("Variable", "Categoría", "n", "% / Media", "% válido / Desv. típica"))
  expect_false(any(is.na(r$plana$Variable)) || any(r$plana$Variable == ""))
  expect_equal(r$plana$Categoría, r$table$Categoría[-r$cabeceras])
})

test_that("Explorar: una variable como siempre, con varias sale la tabla conjunta sin gráfico", {
  d <- st_datos()
  ctx <- list(data = shiny::reactive(d), can_edit = shiny::reactive(TRUE), proj = NULL)
  shiny::testServer(mod_explorar_server, args = list(ctx = ctx), {
    session$setInputs(mode = "one", vs = "f", v1 = "f", v2 = "o", v3 = "f", weight = "", vgroup = "")
    expect_null(super_vars())
    expect_equal(output$es_super, "no")
    expect_null(result()$kind)
    expect_null(explore_spec()$vars)
    expect_equal(explore_spec()$v1, "f")
    expect_match(result()$title, "Pregunta F")
    # con varias en la misma caja
    session$setInputs(vs = c("f", "n", "o"))
    expect_equal(super_vars(), c("f", "n", "o"))
    expect_equal(output$es_super, "si")
    expect_equal(kind(), "super")
    expect_equal(result()$kind, "super")
    expect_equal(explore_spec()$vars, c("f", "n", "o"))
    expect_equal(explore_spec()$v1, "f")
    html <- as.character(output$table$html)
    expect_match(html, "Pregunta F"); expect_match(html, 'class="grp"'); expect_match(html, 'colspan="4"')
    expect_match(as.character(output$tabla_head$html), "Resumen de 3 variables")
    # las opciones: orden, perdidos, totales y listwise
    op <- as.character(output$options$html)
    expect_match(op, "Orden de las categorías"); expect_match(op, "fila de perdidos de cada variable")
    expect_match(op, "total de cada variable"); expect_match(op, "todas las variables")
    session$setInputs(orden = "desc")
    expect_equal(bloque(result(), "Pregunta F")$Categoría, c("c", "a", "b"))
    expect_true(explore_spec()$perdidos); expect_false(explore_spec()$totales); expect_false(explore_spec()$listwise)
    expect_equal(sum(result()$table[[1]] == "Perdidos"), 2)
    session$setInputs(perdidos = FALSE)
    expect_false(explore_spec()$perdidos)
    expect_equal(sum(result()$table[[1]] == "Perdidos"), 0)
    session$setInputs(totales = TRUE)
    expect_true(explore_spec()$totales)
    expect_equal(sum(result()$table[[1]] == "Total"), 3)
    session$setInputs(listwise = TRUE)
    expect_true(explore_spec()$listwise)
    expect_equal(bloque(result(), "Números")$n[1], "13")
    # una variable repetida no se duplica; quedándose con una, vuelve el resultado de siempre
    session$setInputs(vs = c("f", "f"))
    expect_null(super_vars())
    expect_null(result()$kind)
    expect_null(explore_spec()$perdidos)                    # las opciones de la tabla conjunta no van en otras recetas
    # en dos variables no hay tabla conjunta, y la primera variable se conserva
    session$setInputs(vs = c("o", "n", "f"))
    session$setInputs(mode = "two", fs = "o", cs = "f")
    expect_null(super_vars())
    expect_null(result()$kind)
    expect_equal(explore_spec()$v1, "o")
    expect_null(explore_spec()$vars)
    # al volver, las variables siguen en la caja
    session$setInputs(mode = "one")
    expect_equal(super_vars(), c("o", "n", "f"))
  })
})

test_that("en el navegador: la tabla conjunta sustituye al gráfico y vuelve al quitar las variables", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-super-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  srv <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
    env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "super.sqlite"),
            CARING_HTML_DIR = file.path(storage, "caring")),
    stdout = "|", stderr = "2>&1")
  withr::defer(srv$kill())
  url <- sprintf("http://127.0.0.1:%d", port)
  for (i in 1:60) {
    ok <- tryCatch({ suppressWarnings(readLines(url, warn = FALSE)); TRUE }, error = function(e) FALSE)
    if (ok) break
    Sys.sleep(1)
  }
  expect_true(ok, info = "la aplicación no ha arrancado")
  app <- shinytest2::AppDriver$new(url, name = "super", width = 1400, height = 1000, load_timeout = 60000, timeout = 60000)
  withr::defer(app$stop(), priority = "first")
  idle <- function(ms = 1200) app$wait_for_idle(ms)
  js <- function(x) app$get_js(x)
  idle()
  app$click("login-guest"); idle(2500)
  app$click("projects-demo"); idle(5000)
  app$run_js("Shiny.setInputValue('project-step', 'explorar', {priority: 'event'})"); idle(3000)

  visible <- function(sel) js(sprintf("(function(){var e=document.querySelector('%s'); return !!e && e.offsetParent !== null})()", sel))
  # una variable: gráfico visible, sin botón de Excel, selector de más variables a la vista
  app$set_inputs(`project-explorar-vs` = "educacion"); idle()
  expect_true(visible("#project-explorar-plotly"))
  expect_false(visible("#project-explorar-dl_xlsx"))
  expect_true(visible("#project-explorar-vs + .selectize-control"))
  # con más variables: tabla conjunta, sin gráfico, con Excel
  app$set_inputs(`project-explorar-vs` = c("educacion", "edad", "internet", "ingresos")); idle(2500)
  expect_false(visible("#project-explorar-plotly"))
  expect_false(visible("#project-explorar-add_plot"))
  expect_true(visible("#project-explorar-dl_xlsx"))
  expect_equal(js("document.querySelectorAll('#project-explorar-table tr.grp').length"), 4)
  expect_match(js("document.querySelector('#project-explorar-tabla_head h2').textContent"), "Resumen de 4 variables")
  # al quitarlas, todo como antes
  app$set_inputs(`project-explorar-vs` = "educacion"); idle(2500)
  expect_true(visible("#project-explorar-plotly"))
  expect_false(visible("#project-explorar-dl_xlsx"))
})

st_mr <- function() {
  d <- data.frame(tv = factor(rep(c("Sí", "No"), c(12, 8)), levels = c("Sí", "No")),
                  radio = factor(c(rep("Sí", 5), rep("No", 13), NA, NA), levels = c("Sí", "No")),
                  sexo = factor(rep(c("H", "M"), 10)), edad = c(21:38, NA, NA))
  d$tv[19:20] <- NA                                                     # los dos últimos casos no contestan al conjunto
  attr(d$tv, "label") <- "Ve la tele"
  apply_recipe(d, list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias", vars = c("tv", "radio"), value = "Sí")))
}

test_that("la tabla conjunta incluye los conjuntos de respuesta múltiple", {
  d <- st_mr()
  r <- explore_super(d, c("sexo", "mr:medios", "edad"))
  expect_equal(r$kind, "super")
  expect_equal(r$table[[1]][r$cabeceras], c("Sexo", "Medios", "Edad"))
  b <- bloque(r, "Medios")                                               # dos opciones y «Perdidos»
  expect_equal(b$Categoría, c("Ve la tele", "Radio", "Perdidos"))
  expect_equal(b$n[1:2], c("12", "5"))                                   # marcan la opción
  expect_equal(b[[3]][1:2], fmt_pct(c(12, 5) / 20))                      # % sobre todos los casos
  expect_equal(b[[4]][1:2], fmt_pct(c(12, 5) / 18))                      # % sobre los que responden al conjunto
  expect_equal(b$n[3], "2"); expect_equal(b[[3]][3], fmt_pct(2 / 20))
  expect_match(r$subtitle, "1 de respuesta múltiple"); expect_match(r$stats, "respuesta múltiple")
  # perdidos y total también en los conjuntos: el total es el de casos, no el de marcas
  t <- bloque(explore_super(d, "mr:medios", totales = TRUE), "Medios")
  expect_equal(t$Categoría, c("Ve la tele", "Radio", "Perdidos", "Total")); expect_equal(t$n[4], "20")
  expect_equal(bloque(explore_super(d, c("mr:medios", "sexo"), perdidos = FALSE), "Medios")$Categoría, c("Ve la tele", "Radio"))
  # se ordena por frecuencia como los demás
  d2 <- apply_recipe(d, list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias", vars = c("radio", "tv"), value = "Sí")))
  expect_equal(bloque(explore_super(d2, c("mr:medios", "sexo"), orden = "desc"), "Medios")$Categoría[1:2], c("Ve la tele", "Radio"))
  expect_equal(bloque(explore_super(d2, c("mr:medios", "sexo")), "Medios")$Categoría[1:2], c("Radio", "Ve la tele"))
  # en el Excel, números de verdad
  f <- tempfile(fileext = ".xlsx"); on.exit(unlink(f))
  export_super_xlsx(r, f)
  x <- openxlsx::read.xlsx(f, startRow = 4, check.names = FALSE)
  expect_equal(x[[3]][x$Categoría == "Ve la tele"], 12 / 20)
  expect_error(explore_super(d, c("sexo", "mr:no_existe")), "No existe el conjunto")
})

test_that("listwise: solo los casos con datos en todas las variables", {
  d <- st_datos()
  d$n[1] <- NA                                                          # «n» pierde los casos 1, 14 y 15; «o», el 14 y el 15
  l <- explore_super(d, c("f", "o", "n"), listwise = TRUE)
  expect_equal(sum(l$table[[1]] == "Perdidos"), 0)
  expect_equal(bloque(l, "Números")$n, "12")
  ok <- !is.na(d$n) & !is.na(d$o)
  expect_equal(sum(ok), 12)
  expect_equal(bloque(l, "Números")[[3]], fmt_num(mean(d$n[ok])))
  nf <- as.numeric(table(d$f[ok]))
  expect_equal(bloque(l, "Pregunta F")$n, as.character(nf))
  expect_equal(bloque(l, "Pregunta F")[[3]], fmt_pct(nf / 12))
  expect_equal(unique(bloque(explore_super(d, c("f", "o", "n"), listwise = TRUE, totales = TRUE), "Escala")$n[4]), "12")
  expect_match(l$subtitle, "12 casos con datos en todas las variables \\(3 excluidos\\)")
  expect_match(l$stats, "Solo se han usado los casos con datos en todas")
  # sin listwise, cada variable cuenta sus propios casos
  expect_equal(bloque(explore_super(d, c("f", "o", "n")), "Números")$n[1], "12")
  expect_equal(bloque(explore_super(d, c("f", "o", "n")), "Pregunta F")$n, c("5", "2", "8"))
  # con un conjunto
  m <- st_mr()
  lm <- explore_super(m, c("mr:medios", "edad", "sexo"), listwise = TRUE)
  expect_equal(sum(lm$table[[1]] == "Perdidos"), 0)
  expect_equal(bloque(lm, "Edad")$n, "18")
  expect_error(explore_super(data.frame(a = factor(c("x", NA)), b = c(NA, 1)), c("a", "b"), listwise = TRUE), "Ningún caso")
})

test_that("las listas de Explorar llevan los conjuntos en su sitio, como m.nombre", {
  d <- st_mr()          # variables: tv (con etiqueta), radio, sexo, edad; el conjunto va antes de «tv»
  ctx <- list(data = shiny::reactive(d), can_edit = shiny::reactive(TRUE), proj = NULL)
  shiny::testServer(mod_explorar_server, args = list(ctx = ctx), {
    session$setInputs(mode = "one", vs = "sexo", v1 = "sexo", v2 = "sexo", v3 = "sexo", weight = "", vgroup = "")
    ch <- var_choices(data())
    expect_equal(unname(ch), c("mr:medios", "tv", "radio", "sexo", "edad"))
    # por defecto, la etiqueta o, si no hay, el nombre
    expect_equal(names(ch), c("Medios", "Ve la tele", "radio", "sexo", "edad"))
    expect_false(any(grepl("Conjunto", names(ch))))
    expect_equal(unname(var_choices(data(), mr = FALSE)), c("tv", "radio", "sexo", "edad"))
    session$setInputs(nombres = "nombre")
    expect_equal(names(var_choices(data())), c("m.medios", "tv", "radio", "sexo", "edad"))
    session$setInputs(nombres = "ambos")
    expect_equal(names(var_choices(data())), c("m.medios: Medios", "tv: Ve la tele", "radio", "sexo", "edad"))
  })
  expect_equal(choice_label("mr:x", apply_recipe(data.frame(a = factor("s"), b = factor("s")),
    list(list(op = "mrset", name = "x", label = "", type = "dicotomias", vars = c("a", "b"), value = "s")))), "m.x")
})

test_that("nombre_mostrado: etiqueta, solo el nombre o nombre y etiqueta", {
  expect_equal(nombre_mostrado("edad", "Edad del entrevistado"), "Edad del entrevistado")
  expect_equal(nombre_mostrado("edad", "Edad del entrevistado", "nombre"), "edad")
  expect_equal(nombre_mostrado("edad", "Edad del entrevistado", "ambos"), "edad: Edad del entrevistado")
  for (m in c("etiqueta", "nombre", "ambos")) {                 # sin etiqueta (o igual al nombre): siempre el nombre
    expect_equal(nombre_mostrado("edad", NULL, m), "edad"); expect_equal(nombre_mostrado("edad", "", m), "edad")
    expect_equal(nombre_mostrado("edad", NA_character_, m), "edad"); expect_equal(nombre_mostrado("edad", "edad", m), "edad")
  }
  expect_setequal(unname(nombres_choices), c("etiqueta", "nombre", "ambos"))
})

test_that("los resultados de Explorar nombran las variables según la opción elegida", {
  d <- st_mr()                  # «tv» lleva etiqueta; «sexo» y «edad», no; el conjunto «medios» se llama «Medios»
  attr(d$edad, "label") <- "Edad cumplida"
  cab <- function(sp) { r <- explore_from_spec(d, c(list(mode = "one", v1 = "sexo"), sp)); r$table[[1]][r$cabeceras] }
  vars <- c("sexo", "edad", "mr:medios")
  expect_equal(cab(list(vars = vars)), c("Sexo", "Edad cumplida", "Medios"))                 # sin la opción: como siempre
  expect_equal(cab(list(vars = vars, nombres = "etiqueta")), c("sexo", "Edad cumplida", "Medios"))   # sin etiqueta, el nombre tal cual
  expect_equal(cab(list(vars = vars, nombres = "nombre")), c("sexo", "edad", "m.medios"))
  expect_equal(cab(list(vars = vars, nombres = "ambos")), c("sexo", "edad: Edad cumplida", "m.medios: Medios"))
  # también en un resultado de una o de dos variables
  expect_equal(explore_from_spec(d, list(mode = "one", v1 = "edad", nombres = "ambos"))$title, "edad: Edad cumplida")
  expect_equal(explore_from_spec(d, list(mode = "one", v1 = "mr:medios", nombres = "nombre"))$title, "m.medios")
  x <- explore_from_spec(d, list(mode = "two", v1 = "sexo", v2 = "tv", nombres = "ambos"))
  expect_equal(names(x$table)[1], "sexo"); expect_match(x$title, "sexo según")
  # la opción no se queda puesta fuera de Explorar
  expect_null(getOption("caring.nombres"))
  expect_equal(var_label(d, "sexo"), "Sexo")
  expect_equal(mr_label(mrsets(d)$medios), "Medios")
})

test_that("Explorar: el control de nombres cambia las listas y se guarda en la receta", {
  d <- st_mr()
  ctx <- list(data = shiny::reactive(d), can_edit = shiny::reactive(TRUE), proj = NULL)
  shiny::testServer(mod_explorar_server, args = list(ctx = ctx), {
    session$setInputs(mode = "one", vs = c("tv", "sexo"), v1 = "tv", v2 = "sexo", v3 = "sexo", weight = "", vgroup = "")
    expect_equal(explore_spec()$nombres, "etiqueta")                        # por defecto, etiqueta
    expect_equal(result()$table[[1]][result()$cabeceras], c("Ve la tele", "sexo"))
    session$setInputs(nombres = "ambos")
    expect_equal(explore_spec()$nombres, "ambos")
    expect_equal(result()$table[[1]][result()$cabeceras], c("tv: Ve la tele", "sexo"))
    session$setInputs(nombres = "nombre")
    expect_equal(result()$table[[1]][result()$cabeceras], c("tv", "sexo"))
    session$setInputs(vs = "tv")                                            # una variable: el título también
    expect_equal(result()$title, "tv")
    # un valor raro se toma como el de por defecto
    session$setInputs(nombres = "otra cosa")
    expect_equal(explore_spec()$nombres, "etiqueta")
  })
})

test_that("con un conjunto en la caja: una variable es como siempre y con varias entra en la tabla", {
  d <- st_mr()
  ctx <- list(data = shiny::reactive(d), can_edit = shiny::reactive(TRUE), proj = NULL)
  shiny::testServer(mod_explorar_server, args = list(ctx = ctx), {
    session$setInputs(mode = "one", vs = "mr:medios", v1 = "mr:medios", v2 = "sexo", v3 = "sexo", weight = "", vgroup = "")
    expect_null(super_vars())
    expect_equal(kind(), "mr")
    expect_null(explore_spec()$vars)
    session$setInputs(vs = c("mr:medios", "sexo", "edad"))
    expect_equal(super_vars(), c("mr:medios", "sexo", "edad"))
    expect_equal(result()$kind, "super")
    expect_equal(explore_spec()$v1, "mr:medios")
    expect_true("Medios" %in% result()$table[[1]])
  })
})

test_that("la tabla conjunta dentro de un informe: HTML, Word, PowerPoint y Excel", {
  d <- read_any(demo_sav())
  r <- explore_super(d, c("educacion", "edad", "internet"))
  dir <- withr::local_tempdir()
  png <- withr::local_tempfile(fileext = ".png"); save_table_png(r$table, r$title, png)
  t <- save_result(dir, "tabla", r$title, list(table = r$table, subtitle = r$subtitle, stats = r$stats), png = png)
  doc <- new_document("Prueba", "slides")
  doc$pages[[1]]$elements <- list(list(id = "r1", kind = "result", ref = t, x = 40, y = 40, w = 600, h = 400))
  # la marca de encabezados sobrevive al guardado del resultado
  expect_equal(attr(load_result(dir, t)$object$table, "cabeceras"), r$cabeceras)
  h <- withr::local_tempfile(fileext = ".html"); export_html(dir, doc, h)
  html <- paste(readLines(h, warn = FALSE), collapse = "")
  expect_match(html, "colspan=\"4\""); expect_match(html, "Nivel educativo")
  x <- withr::local_tempfile(fileext = ".xlsx"); export_tables_xlsx(dir, doc, x)
  expect_length(openxlsx::loadWorkbook(x)$worksheets[[1]]$mergeCells, 4)              # una celda combinada por variable, y la nota
  w <- withr::local_tempfile(fileext = ".docx"); export_tables_docx(dir, doc, w)
  expect_true(any(grepl("Nivel educativo", officer::docx_summary(officer::read_docx(w))$text)))
  dx <- withr::local_tempfile(fileext = ".docx"); export_docx(dir, doc, dx)
  expect_true(any(grepl("Nivel educativo", officer::docx_summary(officer::read_docx(dx))$text)))
  pp <- withr::local_tempfile(fileext = ".pptx"); expect_no_error(export_pptx(dir, doc, pp))
  expect_true(file.exists(pp))
})
