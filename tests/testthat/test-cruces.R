# Explorar · Dos variables: cruces múltiples (tabla amplia), fase 1: el cálculo y la tabla de pantalla

cr_datos <- function() {
  d <- data.frame(
    sx = factor(rep(c("H", "M"), each = 10)),
    ed = factor(c(rep(c("jov", "mad", "may"), c(4, 3, 3)), rep(c("jov", "mad", "may"), c(2, 3, 5))), levels = c("jov", "mad", "may")),
    es = factor(c(rep(NA, 5), rep(c("bajo", "alto"), length.out = 15)), levels = c("bajo", "alto")),   # solo la contestan 15
    num = 1:20 + 0,
    peso = rep(c(0.5, 1.5), 10))
  attr(d$sx, "label") <- "Sexo"
  attr(d$ed, "label") <- "Edad"
  attr(d$es, "label") <- "Estudios"
  d
}

# Una fila de la tabla por su etiqueta, dentro del bloque de una variable de fila
cr_fila <- function(tab, bloque, etiqueta) {
  cab <- attr(tab, "cabeceras")
  i <- cab[match(bloque, tab[[1]][cab])]
  fin <- c(cab[cab > i], nrow(tab) + 1)[1] - 1
  b <- tab[seq(i + 1, fin), , drop = FALSE]
  b[match(etiqueta, b[[1]]), , drop = FALSE]
}

test_that("el cálculo guarda las frecuencias de cada cruce, con y sin ponderar", {
  d <- cr_datos()
  cu <- cruces_calcular(d, c("sx", "es"), c("ed", "sx"), weight = "peso")
  expect_true(cu$ponderado)
  expect_equal(names(cu$filas), c("sx", "es")); expect_equal(names(cu$columnas), c("ed", "sx"))
  sp <- cu$filas$sx$cruces$ed$n_sp
  expect_equal(unname(sp), unname(unclass(table(d$sx, d$ed))), ignore_attr = TRUE)
  expect_equal(unname(cu$filas$sx$cruces$ed$n_w), unname(unclass(stats::xtabs(peso ~ sx + ed, d))), ignore_attr = TRUE)
  expect_equal(unname(cu$filas$sx$cruces$ed$n2), unname(unclass(stats::xtabs(peso^2 ~ sx + ed, d))), ignore_attr = TRUE)
  # la variable de fila con filtro: sus perdidos no cuentan, en su Total ni en el cruce
  expect_equal(unname(cu$filas$es$total_sp), c(8, 7))
  expect_equal(sum(cu$filas$es$cruces$ed$n_sp), 15)
  # bases de cada columna: todos los casos
  expect_equal(unname(cu$columnas$ed$n_sp), c(6, 6, 8))
  expect_equal(cu$bases$total_sp, 20); expect_equal(cu$bases$total_w, 20)
})

test_that("la prueba χ² coincide con la de siempre y se marca cuando no se puede calcular o hay pocos casos", {
  d <- cr_datos()
  cu <- cruces_calcular(d, c("sx", "ed"), c("sx", "ed", "es"))
  p <- cu$filas$sx$cruces$ed$prueba_w
  e <- suppressWarnings(stats::chisq.test(table(d$sx, d$ed), correct = FALSE))
  expect_equal(p$statistic, unname(e$statistic)); expect_equal(p$p, e$p.value)
  expect_equal(p$marca, "d")                                            # todas las esperadas (3 a 4) son < 5, pero ninguna < 1
  expect_equal(cu$filas$sx$cruces$sx$prueba_w$marca, "a")                 # una variable consigo misma
  expect_true(is.na(cu$filas$sx$cruces$sx$prueba_w$p))
  expect_equal(cu$filas$sx$cruces$ed$prueba_sp, p)                      # sin pesos, la versión sin ponderar es la misma
  cp <- cruces_calcular(d, "sx", "ed", weight = "peso")
  expect_false(is.null(cp$filas$sx$cruces$ed$prueba_sp))
  expect_equal(cp$filas$sx$cruces$ed$prueba_sp$p, e$p.value)
  expect_equal(cruces_sig_txt(0.0061, "d"), "0,006*,d")
  expect_equal(cruces_sig_txt(0.31, ""), fmt_num(0.31, 3))
  expect_equal(cruces_sig_txt(NA, "a"), ".a")
})

test_that("la tabla de % verticales lleva bases, bloques, Total y la prueba debajo de cada bloque", {
  d <- cr_datos()
  cu <- cruces_calcular(d, c("sx", "es"), c("ed", "sx"))
  tab <- cruces_tabla(cu, "pct_col")
  expect_equal(names(tab), c("Categoría", "Total", "jov", "mad", "may", "H", "M"))
  sup <- attr(tab, "cab_superior")
  expect_equal(sup$texto, c("", "Edad", "Sexo"))
  expect_equal(sup$desde, c(2, 3, 6)); expect_equal(sup$hasta, c(2, 5, 7))
  roles <- attr(tab, "roles")
  expect_equal(roles[1], "base"); expect_equal(sum(roles == "base"), 2)           # base del total + base propia de «es»
  expect_equal(attr(tab, "cabeceras"), which(roles == "cab"))
  expect_equal(tab[[1]][attr(tab, "cabeceras")], c("Sexo", "Estudios"))
  expect_equal(unlist(tab[1, ]), c(`Categoría` = "Casos", Total = "20", jov = "6", mad = "6", may = "8", H = "10", M = "10"), ignore_attr = TRUE)
  # % vertical de Sexo: Total 50/50; en «jov», 4 de 6 son H
  h <- cr_fila(tab, "Sexo", "H")
  expect_equal(h$Total, fmt_pct(0.5)); expect_equal(h$jov, fmt_pct(4 / 6)); expect_equal(h$may, fmt_pct(3 / 8))
  expect_equal(h$H, fmt_pct(1)); expect_equal(h$M, fmt_pct(0))
  # base propia de Estudios (solo 15 contestan) y sus % sobre esas bases
  b <- cr_fila(tab, "Estudios", "Base de esta variable")
  expect_equal(b$Total, "15")
  expect_equal(cr_fila(tab, "Estudios", "bajo")$Total, fmt_pct(8 / 15))
  # la prueba: dos filas al final del bloque, con el valor en la primera columna de cada variable de columna
  chi <- cr_fila(tab, "Sexo", "Chi-cuadrado"); sig <- cr_fila(tab, "Sexo", "Sig.")
  expect_equal(chi$jov, fmt_num(cu$filas$sx$cruces$ed$prueba_w$statistic)); expect_equal(chi$mad, ""); expect_equal(chi$Total, "")
  expect_equal(sig$jov, cruces_sig_txt(cu$filas$sx$cruces$ed$prueba_w$p, "d"))
  expect_equal(sig$H, ".a"); expect_equal(chi$H, "")                              # Sexo con Sexo: no se calcula
})

test_that("con ponderación hay dos filas de bases y se puede ver la versión sin ponderar", {
  d <- cr_datos()
  cu <- cruces_calcular(d, "sx", c("ed", "sx"), weight = "peso")
  tp <- cruces_tabla(cu, "n", ponderado = TRUE)
  expect_equal(tp[[1]][1:2], c("Casos", "Casos (sin ponderar)"))
  expect_equal(tp$Total[1:2], c("20", "20"))                                   # pesos 0,5 y 1,5: suman 20
  # ponderado: H pesa 5 (0,5×5 + 1,5×5 = 10) → 10; en «jov» (H: casos 1-4, M: 11-12) …
  w <- cu$filas$sx$cruces$ed$n_w
  expect_equal(cr_fila(tp, "Sexo", "H")$jov, fmt_int(round(w["H", "jov"])))
  ts <- cruces_tabla(cu, "n", ponderado = FALSE)
  expect_equal(tp[[1]][1], "Casos"); expect_equal(ts[[1]][1], "Casos")          # una sola fila de bases
  expect_equal(nrow(ts), nrow(tp) - 1)
  expect_equal(cr_fila(ts, "Sexo", "H")$jov, "4")
  # sin variable de peso, «ponderado» no cambia nada
  sin <- cruces_calcular(d, "sx", "ed")
  expect_equal(cruces_tabla(sin, "n", ponderado = TRUE), cruces_tabla(sin, "n", ponderado = FALSE))
})

test_that("los % horizontales y totales suman 100 % y llevan su fila de Total (sin prueba)", {
  d <- cr_datos()
  cu <- cruces_calcular(d, "sx", "ed")
  th <- cruces_tabla(cu, "pct_row")
  expect_false(any(c("chi", "sig") %in% attr(th, "roles")))
  h <- cr_fila(th, "Sexo", "H")
  expect_equal(h$Total, "10")                                                       # la columna Total lleva las frecuencias
  expect_equal(h$jov, fmt_pct(0.4)); expect_equal(h$mad, fmt_pct(0.3)); expect_equal(h$may, fmt_pct(0.3))
  tot <- cr_fila(th, "Sexo", "Total")
  expect_equal(tot$jov, fmt_pct(6 / 20)); expect_equal(tot$Total, "20")
  tt <- cruces_tabla(cu, "pct_tot")
  expect_equal(cr_fila(tt, "Sexo", "H")$jov, fmt_pct(4 / 20)); expect_equal(cr_fila(tt, "Sexo", "H")$Total, fmt_pct(0.5))
  tn <- cruces_tabla(cu, "n")
  expect_equal(cr_fila(tn, "Sexo", "Total")$Total, "20"); expect_equal(cr_fila(tn, "Sexo", "Total")$may, "8")
  # la prueba se puede pedir también en otras vistas
  expect_true("sig" %in% attr(cruces_tabla(cu, "n", pruebas = TRUE), "roles"))
})

test_that("se pueden mostrar solo algunas variables de columna", {
  d <- cr_datos()
  cu <- cruces_calcular(d, c("sx", "es"), c("ed", "sx", "es"))
  tab <- cruces_tabla(cu, "pct_col", cols = c("es", "ed"))               # el orden es el de las columnas del cálculo
  expect_equal(names(tab), c("Categoría", "Total", "jov", "mad", "may", "bajo", "alto"))
  expect_equal(attr(tab, "cab_superior")$texto, c("", "Edad", "Estudios"))
  expect_error(cruces_tabla(cu, "pct_col", cols = "no_existe"), "al menos una variable de columna")
})

test_that("en columnas solo caben categóricas y se avisa de cómo arreglarlo", {
  d <- cr_datos()
  expect_error(cruces_calcular(d, "sx", "num"), "solo caben variables categóricas")
  expect_error(cruces_calcular(d, "sx", "num"), "Datos")
  d$txt <- as.character(d$sx); attr(d$txt, "label") <- "Texto"
  expect_error(cruces_calcular(d, "txt", "sx"), "es de texto")                 # en filas, las de texto no valen
  expect_error(cruces_calcular(d, "sx", "txt"), "es de texto")
  expect_error(cruces_calcular(d, "sx", "mr:no_existe"), "No existe el conjunto")
  expect_error(cruces_calcular(d, character(), "sx"), "al menos una variable en filas")
})

test_that("explore_cruces devuelve un resultado con la forma de los demás", {
  d <- cr_datos()
  r <- explore_cruces(d, c("sx", "es"), c("ed"), weight = "peso")
  expect_equal(r$kind, "cruces"); expect_null(r$plot)
  expect_equal(r$title, "Cruce de 2 variables en filas por 1 variable en columnas")
  expect_match(r$subtitle, "% verticales (por columna) · 20 casos · ponderado", fixed = TRUE)
  expect_match(r$stats, "Rao-Scott"); expect_match(r$stats, "\\.a: no se puede calcular"); expect_match(r$stats, "más del 20 %")
  expect_equal(r$cabeceras, attr(r$table, "cabeceras"))
  expect_match(explore_cruces(d, "sx", "ed", weight = "peso", ponderado = FALSE)$subtitle, "sin ponderar")
})

# --- Fase 2: receta, tabla en pantalla, CSV y módulo de Explorar --------------------------------------------------

test_that("la receta de un cruce múltiple se vuelve a calcular con explore_from_spec", {
  d <- cr_datos()
  sp <- list(mode = "two", v1 = "sx", v2 = "ed", filas = c("sx", "es"), columnas = c("ed", "sx"), weight = "peso",
             estadistico = "pct_row", ponderado = FALSE, cols = "ed")
  r <- explore_from_spec(d, sp)
  expect_equal(r$kind, "cruces")
  expect_equal(names(r$table), c("Categoría", "Total", "jov", "mad", "may"))      # solo las columnas visibles
  expect_match(r$subtitle, "% horizontales (por fila) · 20 casos · sin ponderar", fixed = TRUE)
  # con el cálculo ya hecho da lo mismo
  expect_equal(explore_from_spec(d, sp, cubo = cruces_cubo_de_spec(d, sp))$table, r$table)
  # una variable en cada lado sigue siendo el cruce de siempre, con su gráfico
  r1 <- explore_from_spec(d, list(mode = "two", v1 = "sx", v2 = "ed", filas = "sx", columnas = "ed"))
  expect_false(identical(r1$kind, "cruces"))
  expect_false(is.null(r1$plot))
})

test_that("la tabla amplia se dibuja con cabecera de dos filas y los nombres repetidos no se confunden", {
  d <- cr_datos()
  d$sx2 <- d$sx; attr(d$sx2, "label") <- "Sexo (otra vez)"
  d$es2 <- factor(ifelse(d$ed == "jov", "alto", "bajo"), levels = c("bajo", "alto")); attr(d$es2, "label") <- "Otra"
  r <- explore_cruces(d, "sx", c("es", "es2"))                                  # «bajo» y «alto» en dos variables
  h <- as.character(html_table(r$table, num_cols = names(r$table)[-1]))
  expect_match(h, 'colspan="2"', fixed = TRUE)
  expect_match(h, ">Estudios<", fixed = TRUE); expect_match(h, ">Otra<", fixed = TRUE)
  expect_equal(lengths(regmatches(h, gregexpr("<thead>", h))), 1)
  expect_equal(lengths(regmatches(h, gregexpr("<tr>", h)))[1] >= 3, TRUE)         # dos filas de cabecera y las del cuerpo
  expect_false(grepl("bajo 1", h, fixed = TRUE))                                  # sin los nombres con sufijo
  expect_equal(lengths(regmatches(h, gregexpr(">bajo<", h))), 2)
  expect_match(h, "c-wide", fixed = TRUE)
  # la tabla de una variable no cambia
  expect_no_match(as.character(html_table(data.frame(a = "x", b = "1"))), "c-wide")
  # flextable: dos filas de cabecera
  ft <- flextable_caring(r$table)
  expect_equal(flextable::nrow_part(ft, "header"), 2)
  expect_equal(flextable::nrow_part(flextable_caring(data.frame(a = "x", b = "1")), "header"), 1)
})

test_that("el CSV lleva una sola cabecera con «Variable: categoría» y todas las variables de columna", {
  d <- cr_datos()
  cu <- cruces_calcular(d, c("sx", "es"), c("ed", "sx"))
  p <- cruces_plana(cu, "pct_col")
  expect_equal(names(p), c("Variable", "Categoría", "Total", "Edad: jov", "Edad: mad", "Edad: may", "Sexo: H", "Sexo: M"))
  expect_false(any(p$Categoría %in% c("Sexo", "Estudios") & p$Variable != "Todos los casos"))   # sin filas de encabezado
  expect_equal(p$Variable[1], "Todos los casos")
  h <- p[p$Variable == "Sexo" & p$Categoría == "H", ]
  expect_equal(h$`Edad: jov`, fmt_pct(4 / 6)); expect_equal(h$Total, fmt_pct(0.5))
})

test_that("las variables de columna visibles por defecto son una o dos, y solo caben las que caben", {
  expect_equal(cruces_cols_defecto(c(a = 3L, b = 4L, c = 2L)), c("a", "b"))
  expect_equal(cruces_cols_defecto(c(a = 5L, b = 4L)), "a")                       # 9 > 8
  expect_equal(cruces_cols_defecto(c(a = 30L)), "a")
  expect_equal(cruces_cols_defecto(integer()), character())
  expect_true(cruces_caben(c(a = 30L))); expect_true(cruces_caben(c(a = 4L, b = 4L))); expect_false(cruces_caben(c(a = 4L, b = 5L)))
})

cr_ctx <- function(d) list(data = shiny::reactive(d), can_edit = shiny::reactive(TRUE), proj = NULL)

test_that("en Dos variables, añadir variables en filas o columnas da la tabla amplia, sin gráfico", {
  d <- cr_datos()
  d$g <- factor(rep(c("x", "y", "z", "w"), 5), levels = c("x", "y", "z", "w")); attr(d$g, "label") <- "Grupo"
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d)), {
    session$setInputs(mode = "two", vs = "sx", fs = "sx", cs = "ed", v1 = "sx", v2 = "ed", v3 = "es", weight = "", vgroup = "", nombres = "etiqueta")
    expect_false(es_cruces())
    expect_equal(result()$kind %||% "", "")                       # un cruce de siempre
    session$setInputs(fs = c("sx", "es"), cs = c("ed", "g", "es"))
    expect_true(es_cruces())
    expect_equal(cr_filas(), c("sx", "es")); expect_equal(cr_columnas(), c("ed", "g", "es"))
    expect_equal(kind(), "cruces")
    expect_equal(result()$kind, "cruces")
    # al empezar se ven la primera variable de columna y, si caben, la segunda
    expect_equal(cols_prev(), c("ed", "g"))                       # 3 + 4 categorías
    expect_equal(names(result()$table), c("Categoría", "Total", "jov", "mad", "may", "x", "y", "z", "w"))
    # otro estadístico: la receta y la tabla cambian, sin repetir el cálculo
    cubo0 <- cubo_cache$cubo
    session$setInputs(cr_est = "n")
    expect_equal(explore_spec()$estadistico, "n")
    expect_match(result()$subtitle, "Frecuencias")
    expect_identical(cubo_cache$cubo, cubo0)
    # cambiar las columnas visibles
    session$setInputs(cols_vis = c("ed", "es"))
    expect_equal(cols_prev(), c("ed", "es"))
    expect_equal(explore_spec()$cols, c("ed", "es"))
    expect_equal(names(result()$table)[3:5], c("jov", "mad", "may"))
    expect_identical(cubo_cache$cubo, cubo0)
    # se puede dejar sin ninguna: la tabla se queda con el Total
    session$setInputs(cols_vis = character(0))
    expect_equal(cols_prev(), character(0))
    expect_equal(names(result()$table), c("Categoría", "Total"))
    session$setInputs(cols_vis = c("ed", "es"))
    # la receta lleva todo lo necesario para volver a dibujarla
    sp <- explore_spec()
    expect_equal(sp$filas, c("sx", "es")); expect_equal(sp$columnas, c("ed", "g", "es")); expect_equal(sp$mode, "two")
    # la opciones: sin gráfico, con lo del cruce
    h <- as.character(output$options$html)
    expect_match(h, "Qué mostrar en las casillas"); expect_no_match(h, "Tipo de gráfico")
    # volver a una variable en cada lado
    session$setInputs(fs = "sx", cs = "ed")
    expect_false(es_cruces())
    expect_null(explore_spec()$filas)
  })
})

test_that("si no caben más columnas, se queda como estaba y se avisa; una numérica en columnas da el aviso de siempre", {
  d <- cr_datos()
  d$big <- factor(rep(letters[1:10], 2)); attr(d$big, "label") <- "Grande"
  d$big2 <- factor(rep(letters[11:15], 4)); attr(d$big2, "label") <- "Grande 2"
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d)), {
    session$setInputs(mode = "two", vs = "sx", v1 = "sx", v2 = "big", v3 = "es", weight = "", vgroup = "", nombres = "etiqueta",
                      fs = c("sx", "ed"), cs = c("big", "big2"))
    expect_equal(cols_prev(), "big")                              # 10 + 5 > 8: solo la primera
    session$setInputs(cols_vis = c("big", "big2"))
    expect_equal(cols_prev(), "big")
    session$setInputs(cols_vis = "big2")                          # una sola siempre cabe
    expect_equal(cols_prev(), "big2")
    session$setInputs(cs = c("big", "num"))                       # una numérica no vale en columnas
    expect_match(result()$error, "solo caben variables categóricas")
  })
})

test_that("en el navegador: la tabla amplia sustituye al gráfico, con sus botones de columnas", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-cruces-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  srv <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
    env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "cruces.sqlite"),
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
  app <- shinytest2::AppDriver$new(url, name = "cruces", width = 1400, height = 1100, load_timeout = 60000, timeout = 60000)
  withr::defer(app$stop(), priority = "first")
  idle <- function(ms = 1200) app$wait_for_idle(ms)
  js <- function(x) app$get_js(x)
  idle()
  app$click("login-guest"); idle(2500)
  app$click("projects-demo"); idle(5000)
  app$run_js("Shiny.setInputValue('project-step', 'explorar', {priority: 'event'})"); idle(3000)

  visible <- function(sel) js(sprintf("(function(){var e=document.querySelector('%s'); return !!e && e.offsetParent !== null})()", sel))
  app$set_inputs(`project-explorar-mode` = "two"); idle()
  app$set_inputs(`project-explorar-fs` = "internet", `project-explorar-cs` = "genero"); idle(2000)
  # una variable en cada lado: el cruce de siempre, con gráfico y sin los botones de columnas
  expect_true(visible("#project-explorar-plotly"))
  expect_false(visible("#project-explorar-cols_vis"))
  expect_false(visible("#project-explorar-dl_xlsx"))
  expect_true(visible("#project-explorar-fs + .selectize-control"))
  # con más variables: tabla amplia, sin gráfico, con botones de columnas
  app$set_inputs(`project-explorar-fs` = c("internet", "redes_sociales"), `project-explorar-cs` = c("genero", "educacion", "region")); idle(3000)
  expect_false(visible("#project-explorar-plotly"))
  expect_false(visible("#project-explorar-add_plot"))
  expect_true(visible("#project-explorar-cols_vis"))
  expect_true(visible("#project-explorar-dl_xlsx"))                                         # el botón Excel
  expect_equal(js("document.querySelectorAll('#project-explorar-table thead tr').length"), 2)
  expect_equal(js("document.querySelectorAll('#project-explorar-table tr.grp').length"), 2)
  expect_equal(js("document.querySelectorAll('#project-explorar-cols_vis input').length"), 3)
  expect_equal(js("document.querySelectorAll('#project-explorar-cols_vis input:checked').length"), 2)    # género y educación
  # cómo comparar está siempre a la vista: en los % verticales, casillas en cursiva; en los horizontales, con asteriscos
  expect_true(visible("#project-explorar-cr_ast"))
  expect_gt(js("document.querySelectorAll('#project-explorar-table span.ast').length"), 0)
  expect_equal(js("document.querySelectorAll('#project-explorar-table td.sig').length"), 0)
  app$set_inputs(`project-explorar-cr_est_ast` = FALSE); idle(2500)
  expect_gt(js("document.querySelectorAll('#project-explorar-table td.sig').length"), 0)
  expect_equal(js("document.querySelectorAll('#project-explorar-table span.ast').length"), 0)
  app$set_inputs(`project-explorar-cr_est_ast` = TRUE); idle(2000)
  app$set_inputs(`project-explorar-cr_est` = "pct_row"); idle(2500)
  expect_true(visible("#project-explorar-cr_est_ast"))                                  # la misma casilla en horizontales
  expect_false(visible("#project-explorar-cr_sig"))
  expect_true(visible("#project-explorar-cr_ast"))
  expect_gt(js("(document.querySelector('#project-explorar-table').textContent.match(/\\*/g) || []).length"), 0)
  app$set_inputs(`project-explorar-cr_ast` = "no"); idle(2500)
  expect_equal(js("(document.querySelector('#project-explorar-table').textContent.match(/\\*/g) || []).length"), 0)
  expect_equal(js("document.querySelectorAll('#project-explorar-table td.sig').length"), 0)
  app$set_inputs(`project-explorar-cr_ast` = "total"); idle(2500)
  if (nzchar(Sys.getenv("CARING_SCREENSHOT_DIR"))) {            # solo para mirarla a ojo
    f <- file.path(Sys.getenv("CARING_SCREENSHOT_DIR"), "cruces.png"); unlink(f); app$get_screenshot(f)
  }
  # sobre el total: asteriscos de Haberman, con la misma casilla y con cualquiera de las dos referencias
  app$set_inputs(`project-explorar-cr_est` = "pct_tot"); idle(2500)
  expect_true(visible("#project-explorar-cr_est_ast"))
  expect_gt(js("document.querySelectorAll('#project-explorar-table span.ast').length"), 0)
  if (nzchar(Sys.getenv("CARING_SCREENSHOT_DIR"))) {
    f <- file.path(Sys.getenv("CARING_SCREENSHOT_DIR"), "cruces_total.png"); unlink(f); app$get_screenshot(f)
  }
  app$set_inputs(`project-explorar-cr_est` = "pct_row"); idle(2000)
  # con clics: se desmarcan todas (queda el Total) y se marca otra
  marcadas <- function() js("Array.from(document.querySelectorAll('#project-explorar-cols_vis input:checked')).map(function(i){return i.value}).join(',')")
  pulsar <- function(v) { js(sprintf("document.querySelector('#project-explorar-cols_vis input[value=\"%s\"]').click()", v)); idle(2000) }
  anchura <- function() js("document.querySelectorAll('#project-explorar-table tbody tr:not(.grp):first-child td').length")
  for (v in strsplit(marcadas(), ",")[[1]]) pulsar(v)
  expect_equal(marcadas(), "")
  expect_equal(anchura(), 2)                                            # la categoría y el Total
  pulsar("region")
  expect_equal(marcadas(), "region")
  expect_gt(anchura(), 2)
  # las columnas salen en el orden en que se introducen, no en el de los datos
  columnas <- function() js("Shiny.shinyapp.$inputValues['project-explorar-cs'] || Shiny.shinyapp.$inputValues['project-explorar-cs:shiny.ignore']")
  cabecera <- function() js("Array.from(document.querySelectorAll('#project-explorar-cols_vis input')).map(function(i){return i.value}).join(',')")
  cs <- "document.querySelector('#project-explorar-cs').selectize"
  js(paste0(cs, ".clear()")); idle(600)
  for (v in c("region", "genero", "educacion")) { js(sprintf("%s.addItem('%s')", cs, v)); idle(800) }
  idle(2000)
  expect_equal(unlist(columnas()), c("region", "genero", "educacion"))
  expect_equal(cabecera(), "region,genero,educacion")
  # y arrastrando un rectángulo (aquí, el último delante del primero) cambia el orden
  centro <- function(v) js(sprintf("(function(){var r=document.querySelector('#project-explorar-cs + .selectize-control [data-value=\"%s\"]').getBoundingClientRect(); return [r.left + 8, r.top + r.height / 2]})()", v))
  de <- unlist(centro("educacion")); a <- unlist(centro("region"))
  raton <- function(tipo, p) app$get_chromote_session()$Input$dispatchMouseEvent(type = tipo, x = p[1], y = p[2], button = "left", buttons = 1, clickCount = 1)
  raton("mousePressed", de)
  for (k in 1:10) raton("mouseMoved", de + (a - c(4, 0) - de) * k / 10)
  raton("mouseReleased", a - c(4, 0)); idle(3000)
  expect_equal(unlist(columnas()), c("educacion", "region", "genero"))
  expect_equal(cabecera(), "educacion,region,genero")
  # al cambiar los nombres de las variables (las listas se rehacen) el orden se conserva
  app$set_inputs(`project-explorar-nombres` = "nombre"); idle(3000)
  expect_equal(unlist(columnas()), c("educacion", "region", "genero"))
  # de vuelta a una variable en cada lado
  app$set_inputs(`project-explorar-fs` = "internet", `project-explorar-cs` = "genero"); idle(2500)
  expect_true(visible("#project-explorar-plotly"))
})

# --- Numéricas en filas, conjuntos de respuesta múltiple y V de Cramér ---------------------------------------------

cr_mr <- function() {
  d <- data.frame(
    tv = factor(rep(c("Sí", "No"), c(12, 8)), levels = c("Sí", "No")),
    radio = factor(c(rep("Sí", 5), rep("No", 13), NA, NA), levels = c("Sí", "No")),
    sx = factor(rep(c("H", "M"), 10)), edad = c(21:38, NA, NA) + 0, peso = rep(c(0.5, 1.5), 10))
  d$tv[19:20] <- NA                                    # los casos 19 y 20 no responden al conjunto
  attr(d$tv, "label") <- "Ve la tele"; attr(d$radio, "label") <- "Oye la radio"; attr(d$sx, "label") <- "Sexo"
  attr(d$edad, "label") <- "Edad"
  apply_recipe(d, list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias", vars = c("tv", "radio"), value = "Sí")))
}

test_that("la V de Cramér va en su fila bajo la significación, con su fórmula", {
  d <- cr_datos()
  cu <- cruces_calcular(d, "sx", "ed")
  tab <- cruces_tabla(cu, "pct_col")
  roles <- attr(tab, "roles")
  expect_equal(utils::tail(roles, 3), c("chi", "sig", "v"))
  expect_equal(tab[[1]][nrow(tab)], "V de Cramér")
  tb <- table(d$sx, d$ed)
  e <- suppressWarnings(stats::chisq.test(tb, correct = FALSE))
  v <- sqrt(unname(e$statistic) / (sum(tb) * (min(dim(tb)) - 1)))
  expect_equal(cu$filas$sx$cruces$ed$prueba_w$v, v)
  expect_equal(cr_fila(tab, "Sexo", "V de Cramér")$jov, fmt_num(v, 3))
  expect_equal(cr_fila(tab, "Sexo", "V de Cramér")$mad, "")
  # Sexo con Sexo: sin V
  cu2 <- cruces_calcular(d, "sx", c("sx", "ed"))
  expect_equal(cr_fila(cruces_tabla(cu2, "pct_col"), "Sexo", "V de Cramér")$H, "")
})

test_that("una numérica en filas da media, desviación típica y ANOVA por cada variable de columna", {
  d <- cr_datos()
  cu <- cruces_calcular(d, c("num", "sx"), c("ed", "sx"), weight = "peso")
  b <- cu$filas$num
  expect_equal(b$tipo, "num")
  w <- d$peso
  expect_equal(unname(b$total$media_w), sum(w * d$num) / sum(w))
  expect_equal(b$total$sd_w, wsd(d$num, w))
  # media de «jov»: casos 1-4 y 11-12
  s <- d$ed == "jov"
  expect_equal(unname(b$cruces$ed$media_w["jov"]), sum(w[s] * d$num[s]) / sum(w[s]))
  expect_equal(unname(b$cruces$ed$media_sp["jov"]), mean(d$num[s]))
  expect_equal(unname(b$cruces$ed$n_sp), c(6, 6, 8))
  # ANOVA sin ponderar: igual que aov
  a <- summary(stats::aov(num ~ ed, d))[[1]]
  pr <- b$cruces$ed$prueba_sp
  expect_equal(pr$statistic, a[1, "F value"]); expect_equal(pr$p, a[1, "Pr(>F)"])
  expect_equal(pr$v, sqrt(a[1, "Sum Sq"] / sum(a[, "Sum Sq"])))
  # la tabla: Media, Desv. típica y la prueba, en su sitio
  tab <- cruces_tabla(cu, "pct_col", ponderado = FALSE, simbolos = character())
  expect_equal(tab[[1]][attr(tab, "cabeceras")], c(var_label(d, "num"), "Sexo"))
  m <- cr_fila(tab, var_label(d, "num"), "Media")
  expect_equal(m$Total, fmt_num(mean(d$num))); expect_equal(m$jov, fmt_num(mean(d$num[s])))
  ds <- cr_fila(tab, var_label(d, "num"), "Desv. típica")
  expect_equal(ds$Total, fmt_num(stats::sd(d$num)))
  f <- cr_fila(tab, var_label(d, "num"), "F (ANOVA)"); sg <- cr_fila(tab, var_label(d, "num"), "Sig."); et <- cr_fila(tab, var_label(d, "num"), "Eta")
  expect_equal(f$jov, fmt_num(pr$statistic)); expect_equal(sg$jov, cruces_sig_txt(pr$p, "")); expect_equal(et$jov, fmt_num(pr$v, 3))
  expect_equal(f$H, fmt_num(b$cruces$sx$prueba_sp$statistic))
  # frecuencias: casos con dato; % horizontales y totales: no sale (una media no es un porcentaje)
  tn <- cruces_tabla(cu, "n")
  expect_equal(cr_fila(tn, var_label(d, "num"), "Casos con dato")$Total, "20")
  th <- cruces_tabla(cu, "pct_row")
  expect_equal(th[[1]][attr(th, "cabeceras")], "Sexo")
  # con datos perdidos en la numérica sale su base propia
  d$num[1:5] <- NA
  tb <- cruces_tabla(cruces_calcular(d, "num", "sx"), "pct_col")
  expect_equal(cr_fila(tb, var_label(d, "num"), "Base de esta variable")$Total, "15")
})

test_that("un conjunto de respuesta múltiple en filas: una fila por opción, % de los casos que responden", {
  d <- cr_mr()
  cu <- cruces_calcular(d, "mr:medios", "sx")
  b <- cu$filas[["mr:medios"]]
  expect_equal(b$tipo, "mr")
  op <- b$niveles; expect_length(op, 2)
  # 18 casos responden (los otros dos no contestan al conjunto): 9 H y 9 M
  expect_equal(unname(b$base_sp), 18)
  expect_equal(unname(cu$filas[["mr:medios"]]$cruces$sx$base_col_sp), c(9, 9))
  tab <- cruces_tabla(cu, "pct_col")
  expect_equal(tab[[1]][attr(tab, "cabeceras")], "Medios")
  tv <- cr_fila(tab, "Medios", op[1]); rd <- cr_fila(tab, "Medios", op[2])
  expect_equal(tv$Total, fmt_pct(12 / 18)); expect_equal(rd$Total, fmt_pct(5 / 18))        # suman más de 100 %
  expect_equal(tv$H, fmt_pct(6 / 9)); expect_equal(tv$M, fmt_pct(6 / 9))
  expect_equal(rd$H, fmt_pct(3 / 9)); expect_equal(rd$M, fmt_pct(2 / 9))
  expect_false(any(c("chi", "sig", "v") %in% attr(tab, "roles")))                           # sin χ²
  expect_equal(cr_fila(tab, "Medios", "Base de esta variable")$Total, "18")
  # frecuencias: con su fila de casos
  tn <- cruces_tabla(cu, "n")
  expect_equal(cr_fila(tn, "Medios", op[1])$H, "6")
  expect_equal(cr_fila(tn, "Medios", "Casos (n)")$H, "9"); expect_equal(cr_fila(tn, "Medios", "Casos (n)")$Total, "18")
  # % horizontales: de los que marcan la opción, cuántos son de cada columna
  th <- cruces_tabla(cu, "pct_row")
  expect_equal(cr_fila(th, "Medios", op[2])$H, fmt_pct(3 / 5)); expect_equal(cr_fila(th, "Medios", op[2])$Total, "5")
  expect_false("total" %in% attr(th, "roles"))
  # % sobre el total: sobre los casos con dato en las dos variables
  tt <- cruces_tabla(cu, "pct_tot")
  expect_equal(cr_fila(tt, "Medios", op[2])$H, fmt_pct(3 / 18))
  # el cálculo guarda también las bases y la suma de cuadrados de los pesos para las pruebas por casilla
  cr <- cu$filas[["mr:medios"]]$cruces$sx
  expect_equal(unname(cr$base_row_sp), c(12, 5)); expect_equal(cr$base_tot_sp, 18); expect_equal(cr$base_tot_w2, 18)
})

test_that("un conjunto de respuesta múltiple en columnas: cada opción es una columna, sin χ²", {
  d <- cr_mr()
  cu <- cruces_calcular(d, c("sx", "edad"), "mr:medios")
  op <- cu$columnas[["mr:medios"]]$niveles
  tab <- cruces_tabla(cu, "pct_col", simbolos = character())
  expect_equal(names(tab), c("Categoría", "Total", op))
  expect_equal(attr(tab, "cab_superior")$texto, c("", "Medios"))
  # los que marcan la tele (12 casos, 6 H y 6 M): 50 % de cada sexo; los casos «Casos» de cada columna son los que marcan
  expect_equal(unname(cu$columnas[["mr:medios"]]$n_sp), c(12, 5))
  h <- cr_fila(tab, "Sexo", "H")
  expect_equal(h[[op[1]]], fmt_pct(0.5)); expect_equal(h[[op[2]]], fmt_pct(3 / 5))
  expect_false("Chi-cuadrado" %in% tab[[1]])                                                # con múltiples en columnas no hay χ²
  # la numérica por opción: media de edad de quienes ven la tele (casos 1-12)
  m <- cr_fila(tab, "Edad", "Media")
  expect_equal(m[[op[1]]], fmt_num(mean(21:32)))
  expect_equal(m$Total, fmt_num(mean(21:38)))
  expect_false("F (ANOVA)" %in% tab[[1]])                                                   # ni ANOVA
  # y los dos juntos, en filas y en columnas
  c2 <- cruces_calcular(d, "mr:medios", "mr:medios")
  t2 <- cruces_tabla(c2, "pct_col")
  expect_equal(cr_fila(t2, "Medios", op[1])[[op[1]]], fmt_pct(1))
  expect_equal(cr_fila(t2, "Medios", op[2])[[op[1]]], fmt_pct(sum(d$tv == "Sí" & d$radio == "Sí", na.rm = TRUE) / 12))
})

test_that("con ponderación, los múltiples y las numéricas usan los pesos", {
  d <- cr_mr()
  cu <- cruces_calcular(d, c("mr:medios", "edad"), "sx", weight = "peso")
  w <- d$peso; v <- 1:18
  tv <- v[d$tv[v] == "Sí" & d$sx[v] == "H"]
  op <- cu$filas[["mr:medios"]]$niveles
  expect_equal(unname(cu$filas[["mr:medios"]]$cruces$sx$n_w[op[1], "H"]), sum(w[tv]))
  expect_equal(unname(cu$filas[["mr:medios"]]$cruces$sx$base_col_w["H"]), sum(w[v[d$sx[v] == "H"]]))
  tab <- cruces_tabla(cu, "pct_col")
  expect_equal(cr_fila(tab, "Medios", op[1])$H, fmt_pct(sum(w[tv]) / sum(w[v[d$sx[v] == "H"]])))
  ts <- cruces_tabla(cu, "pct_col", ponderado = FALSE)
  expect_equal(cr_fila(ts, "Medios", op[1])$H, fmt_pct(6 / 9))
})

test_that("el orden por frecuencia también reordena las opciones de un múltiple", {
  d <- cr_mr()
  op <- cruces_calcular(d, "mr:medios", "sx", orden = "desc")$filas[["mr:medios"]]$niveles
  op0 <- cruces_calcular(d, "mr:medios", "sx")$filas[["mr:medios"]]$niveles
  expect_equal(op, op0)                                                     # la tele (12) ya iba antes que la radio (5)
  expect_equal(cruces_calcular(d, "mr:medios", "sx", orden = "asc")$filas[["mr:medios"]]$niveles, rev(op0))
})

test_that("las numéricas y los múltiples entran también por la receta", {
  d <- cr_mr()
  sp <- list(mode = "two", v1 = "sx", v2 = "mr:medios", filas = c("sx", "edad"), columnas = "mr:medios")
  r <- explore_from_spec(d, sp)
  expect_equal(r$kind, "cruces")
  expect_match(r$stats, "ANOVA"); expect_match(r$stats, "respuesta múltiple")
  expect_match(explore_from_spec(d, c(sp, list(estadistico = "pct_row")))$stats, "numéricas no salen")
})

test_that("en Dos variables se pueden añadir numéricas y múltiples a la tabla amplia", {
  d <- cr_mr()
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d)), {
    session$setInputs(mode = "two", vs = "sx", v1 = "sx", v2 = "radio", v3 = "sx", weight = "", vgroup = "", nombres = "etiqueta",
                      fs = c("sx", "edad", "mr:medios"), cs = c("radio", "mr:medios"))
    expect_true(es_cruces())
    expect_equal(cr_filas(), c("sx", "edad", "mr:medios")); expect_equal(cr_columnas(), c("radio", "mr:medios"))
    expect_equal(cols_prev(), c("radio", "mr:medios"))                         # 2 + 2 columnas: caben las dos
    r <- result()
    expect_equal(r$kind, "cruces")
    expect_equal(r$table[[1]][attr(r$table, "cabeceras")], c("Sexo", "Edad", "Medios"))
    expect_equal(explore_spec()$filas, c("sx", "edad", "mr:medios"))
    expect_equal(cruces_n_categorias(d, "mr:medios"), 2L); expect_equal(cruces_n_categorias(d, "radio"), 2L)
    # el CSV lleva todo, con «Variable: categoría»
    p <- cruces_plana(r$cubo, "pct_col")
    expect_true(all(c("Variable", "Categoría", "Total") %in% names(p)))
    expect_true(any(grepl("^Medios: ", names(p))))
    # una numérica en columnas, el aviso de siempre
    session$setInputs(cs = c("radio", "edad"))
    expect_match(result()$error, "solo caben variables categóricas o de respuesta múltiple")
  })
})

test_that("las marcas c y d son independientes y pueden salir juntas, como en el modelo", {
  y <- factor(rep(c("u", "v"), length.out = 201))
  marca <- function(x, y) cruces_prueba(factor(x), y, NULL)$marca
  # c sola: una categoría con 1 caso (esperada 0,5) pero solo 2 de las 12 casillas (17 %) por debajo de 5
  x <- c(rep(letters[1:5], each = 40), "f")
  expect_equal(marca(x, y), "c")
  # c y d: la categoría de 1 caso (esperada 0,5) son 2 de las 6 casillas (33 %)
  x2 <- c(rep("a", 100), rep("b", 100), "c")
  expect_equal(marca(x2, y), "c,d")
  # d sola: esperadas entre 1 y 5 en más del 20 % de las casillas, ninguna por debajo de 1
  x3 <- rep(c("a", "b"), c(97, 3)); y3 <- factor(rep(c("u", "v"), 50))
  expect_equal(marca(x3, y3), "d")
  # sin aviso
  expect_equal(marca(rep(c("a", "b"), each = 100), factor(rep(c("u", "v"), 100))), "")
  # en el texto de la significación
  expect_equal(cruces_sig_txt(0.0004, "c,d"), "0,000*,c,d")
})

test_that("las pruebas de la tabla amplia se pueden quitar por separado", {
  d <- cr_datos()
  cu <- cruces_calcular(d, c("sx", "num"), "ed")
  filas <- function(...) cruces_tabla(cu, "pct_col", ...)[[1]]
  expect_equal(filas()[filas() %in% c("Chi-cuadrado", "F (ANOVA)", "Sig.", "V de Cramér", "Eta")],
               c("Chi-cuadrado", "Sig.", "V de Cramér", "F (ANOVA)", "Sig.", "Eta"))
  expect_false(any(c("Chi-cuadrado", "F (ANOVA)") %in% filas(mostrar = c("sig", "v"))))
  expect_true(all(c("Sig.", "V de Cramér", "Eta") %in% filas(mostrar = c("sig", "v"))))
  expect_false(any(c("Sig.") %in% filas(mostrar = c("chi", "v"))))
  expect_true(all(c("Chi-cuadrado", "F (ANOVA)", "V de Cramér", "Eta") %in% filas(mostrar = c("chi", "v"))))
  expect_false(any(c("V de Cramér", "Eta") %in% filas(mostrar = c("chi", "sig"))))
  # ninguna: sin filas de prueba (y la nota bajo la tabla no las explica)
  expect_false(any(c("Chi-cuadrado", "F (ANOVA)", "Sig.", "V de Cramér", "Eta") %in% filas(mostrar = character())))
  r <- explore_cruces(d, "sx", "ed", mostrar = character())
  expect_no_match(r$stats, "Sig\\.")
  expect_match(explore_cruces(d, "sx", "ed", mostrar = "v")$stats, "V de Cramér")
  expect_no_match(explore_cruces(d, "sx", "ed", mostrar = "v")$stats, "indica p")
  # por la receta
  sp <- list(mode = "two", v1 = "sx", v2 = "ed", filas = c("sx", "es"), columnas = "ed", mostrar = "sig")
  tb <- explore_from_spec(d, sp)$table
  expect_equal(sum(tb[[1]] == "Sig."), 2); expect_false(any(tb[[1]] %in% c("Chi-cuadrado", "V de Cramér")))
  # las recetas guardadas antes no tienen «mostrar»: salen las tres
  sp$mostrar <- NULL
  expect_true(all(c("Chi-cuadrado", "Sig.", "V de Cramér") %in% explore_from_spec(d, sp)$table[[1]]))
  # el CSV también lo respeta
  cu2 <- cruces_calcular(d, "sx", "ed")
  expect_false("V de Cramér" %in% cruces_plana(cu2, "pct_col", mostrar = c("chi", "sig"))$Categoría)
})

test_that("en el módulo, cada prueba tiene su casilla y todas empiezan marcadas", {
  d <- cr_datos()
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d)), {
    session$setInputs(mode = "two", vs = "sx", fs = c("sx", "es"), cs = "ed", v1 = "sx", v2 = "ed", v3 = "es", weight = "", vgroup = "",
                      nombres = "etiqueta")
    h <- as.character(output$options$html)
    expect_match(h, "Pruebas que se muestran"); expect_match(h, "V de Cramér \\(Eta"); expect_match(h, "Significación")
    expect_equal(explore_spec()$mostrar, c("chi", "sig", "v"))
    session$setInputs(cr_v = FALSE)
    expect_equal(explore_spec()$mostrar, c("chi", "sig"))
    expect_false("V de Cramér" %in% result()$table[[1]])
    session$setInputs(cr_chi = FALSE, cr_sig = FALSE)
    expect_equal(explore_spec()$mostrar, character())
    expect_false(any(c("Chi-cuadrado", "Sig.") %in% result()$table[[1]]))
    session$setInputs(cr_chi = TRUE, cr_sig = TRUE, cr_v = TRUE)
    expect_true("V de Cramér" %in% result()$table[[1]])
  })
})

test_that("hay un solo selector por lado, y v1 y v2 son su primera variable", {
  d <- cr_datos()
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d)), {
    session$setInputs(mode = "two", vs = "sx", fs = "sx", cs = "ed", v1 = "sx", v2 = "ed", v3 = "es", weight = "", vgroup = "",
                      nombres = "etiqueta")
    expect_equal(v1_(), "sx"); expect_equal(v2_(), "ed")
    expect_equal(explore_spec()$v1, "sx"); expect_equal(explore_spec()$v2, "ed")
    expect_null(explore_spec()$filas)                                  # una variable por lado: el cruce de siempre
    session$setInputs(fs = c("es", "sx"))
    expect_equal(v1_(), "es"); expect_equal(explore_spec()$filas, c("es", "sx"))
    expect_equal(explore_spec()$v1, "es")
    # «Tres variables» usa los mismos selectores, y la tabla amplia sale siempre
    session$setInputs(mode = "three", fs = "es", cs = "ed", v3 = "sx")
    expect_equal(v1_(), "es"); expect_equal(v2_(), "ed")
    expect_equal(explore_spec()$filas, "es"); expect_equal(explore_spec()$columnas, "ed")
  })
})

# --- Fase 3: el Excel ----------------------------------------------------------------------------------------------

cr_leer_xlsx <- function(f, hoja = 1) {
  x <- openxlsx::read.xlsx(f, sheet = hoja, colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE)
  wb <- openxlsx::loadWorkbook(f)
  list(x = x, merged = sub('.*ref="([^"]+)".*', "\\1", unlist(wb$worksheets[[hoja]]$mergeCells)), hojas = names(wb),
       xml = paste(readLines(unz(f, paste0("xl/worksheets/sheet", hoja, ".xml")), warn = FALSE), collapse = ""),
       styles = paste(readLines(unz(f, "xl/styles.xml"), warn = FALSE), collapse = ""))
}
cr_celda <- function(l, fila, col) { v <- l$x[fila, col]; if (is.na(v)) "" else as.character(v) }

test_that("el Excel tiene la forma del modelo: cabecera de dos filas, bases, bloques separados y números de verdad", {
  d <- cr_datos()
  cu <- cruces_calcular(d, c("sx", "es"), c("ed", "sx"))
  f <- withr::local_tempfile(fileext = ".xlsx")
  export_cruces_xlsx(cu, f)
  l <- cr_leer_xlsx(f)
  expect_equal(l$hojas, c("%Vertical", "%Horizontal", "%Total", "Frecuencias"))            # sin peso, una pestaña por vista
  # cabecera
  expect_equal(cr_celda(l, 1, 1), "% VERTICAL con estadísticos"); expect_equal(cr_celda(l, 1, 2), "Total")
  expect_equal(c(cr_celda(l, 1, 3), cr_celda(l, 1, 6)), c("Edad", "Sexo"))
  expect_equal(unlist(lapply(3:7, function(j) cr_celda(l, 2, j))), c("jov", "mad", "may", "H", "M"))
  expect_setequal(l$merged, c("A1:A2", "B1:B2", "C1:E1", "F1:G1"))
  # paneles inmovilizados: cabecera y fila de casos; primera columna y Total
  expect_match(l$xml, 'topLeftCell="C4"', fixed = TRUE)
  # bases: una fila (sin ponderar), y luego una línea en blanco y el primer bloque
  expect_equal(cr_celda(l, 3, 1), "Casos"); expect_equal(as.numeric(cr_celda(l, 3, 2)), 20)
  expect_equal(as.numeric(unlist(lapply(3:7, function(j) cr_celda(l, 3, j)))), c(6, 6, 8, 10, 10))
  expect_equal(cr_celda(l, 4, 1), ""); expect_equal(cr_celda(l, 5, 1), "Sexo")
  # los % están en puntos (como el modelo) y son números
  expect_equal(cr_celda(l, 6, 1), "H")
  expect_equal(as.numeric(cr_celda(l, 6, 2)), 50); expect_equal(as.numeric(cr_celda(l, 6, 3)), 4 / 6 * 100)
  # la prueba, debajo de su bloque: valor en la primera columna de cada variable de columna
  expect_equal(unlist(lapply(7:10, function(i) cr_celda(l, i, 1))), c("M", "Chi-cuadrado", "Sig.", "V de Cramér"))
  p <- cu$filas$sx$cruces$ed$prueba_w
  expect_equal(as.numeric(cr_celda(l, 8, 3)), p$statistic)
  expect_equal(cr_celda(l, 9, 3), cruces_sig_txt(p$p, p$marca))
  expect_equal(cr_celda(l, 9, 6), ".a")
  expect_equal(as.numeric(cr_celda(l, 10, 3)), p$v)
  expect_equal(cr_celda(l, 8, 4), "")
  # el siguiente bloque, tras una línea en blanco, con su base propia (solo contestan 15)
  expect_equal(unlist(lapply(11:13, function(i) cr_celda(l, i, 1))), c("", "Estudios", "Base de esta variable"))
  expect_equal(as.numeric(cr_celda(l, 13, 2)), 15)
  # las notas, al pie
  expect_true(any(grepl("Prueba de cada variable", l$x[[1]])))
})

test_that("el Excel respeta las tres casillas de las pruebas", {
  d <- cr_datos()
  cu <- cruces_calcular(d, c("sx", "num"), "ed")
  filas_de <- function(...) { f <- withr::local_tempfile(fileext = ".xlsx"); export_cruces_xlsx(cu, f, ...); cr_leer_xlsx(f)$x[[1]] }
  todas <- filas_de()
  expect_true(all(c("Chi-cuadrado", "F (ANOVA)", "Sig.", "V de Cramér", "Eta") %in% todas))
  solo_sig <- filas_de(mostrar = "sig")
  expect_false(any(c("Chi-cuadrado", "F (ANOVA)", "V de Cramér", "Eta") %in% solo_sig)); expect_true("Sig." %in% solo_sig)
  expect_false(any(c("Sig.") %in% filas_de(mostrar = c("chi", "v"))))
  ninguna <- filas_de(mostrar = character())
  expect_false(any(c("Chi-cuadrado", "F (ANOVA)", "Sig.", "V de Cramér", "Eta") %in% ninguna))
  expect_equal(cr_celda(list(x = data.frame(a = filas_de(mostrar = character()))), 1, 1), "% VERTICAL")     # sin pruebas, sin «con estadísticos»
  # numéricas: media y desviación, como números
  f <- withr::local_tempfile(fileext = ".xlsx"); export_cruces_xlsx(cu, f); l <- cr_leer_xlsx(f)
  i <- which(l$x[[1]] == "Media")
  expect_equal(as.numeric(cr_celda(l, i, 2)), mean(d$num)); expect_equal(as.numeric(cr_celda(l, i + 1, 2)), stats::sd(d$num))
})

test_that("el Excel lleva todas las variables de columna y, con pesos, las dos filas de bases; con múltiples, una fila por opción", {
  d <- cr_mr()
  cu <- cruces_calcular(d, c("sx", "mr:medios"), c("sx", "mr:medios"), weight = "peso")
  f <- withr::local_tempfile(fileext = ".xlsx"); export_cruces_xlsx(cu, f); l <- cr_leer_xlsx(f)
  expect_equal(c(cr_celda(l, 3, 1), cr_celda(l, 4, 1)), c("Casos", "Casos (sin ponderar)"))
  expect_equal(as.numeric(cr_celda(l, 3, 2)), sum(d$peso)); expect_equal(as.numeric(cr_celda(l, 4, 2)), 20)
  # con pesos quedan fijas las dos filas de casos; en la pestaña sin ponderar, la única que hay. Y en los % horizontales
  fijo <- function(hoja) sub('.*topLeftCell="([A-Z]+[0-9]+)".*', "\\1", cr_leer_xlsx(f, hoja)$xml)
  expect_equal(c(fijo(1), fijo(2), fijo(3), fijo(4)), c("C5", "C4", "C5", "C4"))
  # frecuencias (pestañas 7 y 8): también en los conjuntos, la línea del nombre lleva los casos, ponderados o sin ponderar
  for (h in 7:8) {
    lh <- cr_leer_xlsx(f, h); b <- cu$filas[["mr:medios"]]
    expect_equal(as.numeric(cr_celda(lh, which(lh$x[[1]] == "Medios"), 2)), if (h == 7) b$base_w else b$base_sp)
    expect_false(any(c("Casos (n)", "Total", "Base de esta variable") %in% lh$x[[1]]))
  }
  expect_equal(unlist(lapply(c(2, 3, 5), function(j) cr_celda(l, 1, j))), c("Total", "Sexo", "Medios"))
  op <- cu$columnas[["mr:medios"]]$niveles
  expect_true(all(op %in% unlist(l$x[2, ])))
  expect_true("Medios" %in% l$x[[1]]); expect_true(all(op %in% l$x[[1]]))
})

test_that("en las frecuencias del Excel, los casos de cada variable van una sola vez, en la línea de su nombre", {
  d <- cr_datos()
  cu <- cruces_calcular(d, c("es", "num", "sx"), "ed")           # es: con perdidos; num: cuantitativa
  f <- withr::local_tempfile(fileext = ".xlsx"); export_cruces_xlsx(cu, f); l <- cr_leer_xlsx(f, 4)
  expect_equal(cr_celda(l, 1, 1), "FRECUENCIAS")
  # la numérica ocupa una línea; las categóricas, la del nombre y una por categoría
  expect_equal(vapply(3:13, function(i) cr_celda(l, i, 1), ""),
               c("Casos", "", var_label(d, "es"), "bajo", "alto", "", var_label(d, "num"), "", "Sexo", "H", "M"))
  fila <- function(i) as.numeric(unlist(lapply(2:5, function(j) cr_celda(l, i, j))))
  expect_equal(fila(5), c(15, as.numeric(table(d$ed[!is.na(d$es)]))))                # los válidos, no todos los casos
  expect_equal(fila(9), c(20, as.numeric(table(d$ed)))); expect_equal(fila(11), c(20, as.numeric(table(d$ed))))
  expect_equal(fila(6) + fila(7), fila(5))
  expect_false(any(c("Base de esta variable", "Casos con dato", "Total") %in% l$x[[1]]))
  expect_true(any(grepl("En la línea del nombre", l$x[[1]])))
  # en pantalla y en el resto de pestañas todo sigue igual
  expect_true("Casos con dato" %in% cruces_tabla(cu, "n")[[1]])
  expect_true("Base de esta variable" %in% cr_leer_xlsx(f, 1)$x[[1]])
})

test_that("el botón Excel del módulo descarga el libro de la tabla amplia", {
  d <- cr_datos()
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d)), {
    session$setInputs(mode = "two", vs = "sx", fs = c("sx", "es"), cs = c("ed", "sx"), v1 = "sx", v2 = "ed", v3 = "es", weight = "",
                      vgroup = "", nombres = "etiqueta", cr_sig = FALSE, cr_chi = FALSE)
    f <- output$dl_xlsx
    expect_true(file.exists(f))
    l <- cr_leer_xlsx(f)
    expect_equal(l$hojas[1], "%Vertical")
    expect_true("V de Cramér" %in% l$x[[1]]); expect_false(any(c("Sig.", "Chi-cuadrado") %in% l$x[[1]]))   # respeta las casillas
    # lleva todas las variables de columna aunque en pantalla se vea solo una
    session$setInputs(cols_vis = "ed")
    l <- cr_leer_xlsx(output$dl_xlsx)
    expect_true(all(c("Edad", "Sexo") %in% unlist(l$x[1, ])))
  })
})

test_that("se pueden desmarcar todas las columnas, para cambiar una por otra que no cabe con ella", {
  d <- cr_datos()
  d$siete <- factor(rep(letters[1:7], length.out = 20)); attr(d$siete, "label") <- "Siete"
  # sin ninguna columna, en todas las vistas queda la tabla con el Total
  cu <- cruces_calcular(d, c("es", "num", "ed"), c("sx", "siete"), weight = "peso")
  for (e in c("pct_col", "pct_row", "pct_tot", "n")) {
    expect_equal(names(cruces_tabla(cu, e, cols = character())), c("Categoría", "Total"))
  }
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d)), {
    session$setInputs(mode = "two", vs = "sx", v1 = "sx", v2 = "ed", v3 = "es", weight = "", vgroup = "", nombres = "etiqueta",
                      fs = c("es", "ed"), cs = c("sx", "siete"))
    expect_equal(cols_prev(), "sx")                                   # 2 + 7 > 8
    session$setInputs(cols_vis = c("sx", "siete"))
    expect_equal(cols_prev(), "sx")
    session$setInputs(cols_vis = character(0))
    expect_equal(cols_prev(), character(0))
    expect_null(result()$error)
    expect_no_error(session$setInputs(add_table = 1))                 # sin columnas no se añade al informe
    l <- cr_leer_xlsx(output$dl_xlsx)                                 # el Excel las sigue llevando todas
    expect_true(all(c("Sexo", "Siete") %in% unlist(l$x[1, ])))
    session$setInputs(cols_vis = "siete")
    expect_equal(cols_prev(), "siete")
    expect_equal(names(result()$table), c("Categoría", "Total", letters[1:7]))
  })
})


# --- Fase 4: pruebas t por casilla, asteriscos y el resto de pestañas ------------------------------------------------

cr_t_datos <- function() {
  # 100 casos: sexo (H 60, M 40) y una pregunta sí/no; los H dicen «sí» mucho más que las M
  d <- data.frame(sx = factor(rep(c("H", "M"), c(60, 40))),
                  p = factor(c(rep("sí", 45), rep("no", 15), rep("sí", 10), rep("no", 30)), levels = c("sí", "no")),
                  w = rep(c(0.5, 1.5), 50))
  attr(d$sx, "label") <- "Sexo"; attr(d$p, "label") <- "Pregunta"
  d
}

test_that("la t de «con el resto» coincide con la z de dos proporciones con varianza común", {
  d <- cr_t_datos()
  cu <- cruces_calcular(d, "p", "sx")
  cr <- cu$filas$p$cruces$sx
  b <- cu$filas$p
  r <- cruces_t_casillas(cr, b$total_sp, b$base_sp, pond = FALSE, metodo = "resto")
  pt2 <- suppressWarnings(stats::prop.test(c(45, 10), c(60, 40), correct = FALSE))
  expect_equal(unname(r$t["sí", "H"])^2, unname(pt2$statistic), tolerance = 1e-8)         # t² = χ² de las dos proporciones
  gl <- 60 + 40 - 2
  expect_equal(unname(r$p["sí", "H"]), 2 * stats::pt(-abs(r$t["sí", "H"]), gl))
  expect_equal(unname(r$estrellas["sí", "H"]), 3); expect_equal(unname(r$estrellas["no", "M"]), 3)   # p < 0,001
  # una diferencia pequeña no marca
  d2 <- d; d2$p <- factor(c(rep("sí", 31), rep("no", 29), rep("sí", 20), rep("no", 20)), levels = c("sí", "no"))
  c2 <- cruces_calcular(d2, "p", "sx"); b2 <- c2$filas$p
  expect_equal(unname(cruces_t_casillas(b2$cruces$sx, b2$total_sp, b2$base_sp, FALSE, "resto")$estrellas["sí", ]), c(0, 0))
})

test_that("la t de «con el total» toma el total como valor de referencia", {
  d <- cr_t_datos()
  cu <- cruces_calcular(d, "p", "sx"); b <- cu$filas$p; cr <- b$cruces$sx
  r <- cruces_t_casillas(cr, b$total_sp, b$base_sp, pond = FALSE, metodo = "total")
  ptot <- 55 / 100; pj <- 45 / 60
  t <- (pj - ptot) / sqrt(ptot * (1 - ptot) / 60)
  expect_equal(unname(r$t["sí", "H"]), t)
  expect_equal(unname(r$p["sí", "H"]), 2 * stats::pt(-abs(t), 59))
  # es más conservadora que «con el resto» (la columna forma parte del total): t_total = √(1 − n_j/N) · t_resto
  rr <- cruces_t_casillas(cr, b$total_sp, b$base_sp, FALSE, "resto")
  expect_equal(unname(r$t["sí", "H"]), unname(rr$t["sí", "H"]) * sqrt(1 - 60 / 100))
  expect_equal(unname(r$t["no", "M"]), unname(rr$t["no", "M"]) * sqrt(1 - 40 / 100))
  expect_lt(unname(rr$p["sí", "H"]), unname(r$p["sí", "H"]))
})

test_that("con pesos se usan los tamaños efectivos de Kish", {
  d <- cr_t_datos()
  cu <- cruces_calcular(d, "p", "sx", weight = "w"); b <- cu$filas$p; cr <- b$cruces$sx
  r <- cruces_t_casillas(cr, b$total_w, b$base_w, pond = TRUE, metodo = "total")
  w <- d$w; h <- d$sx == "H"
  neff <- sum(w[h])^2 / sum(w[h]^2)
  pj <- sum(w[h & d$p == "sí"]) / sum(w[h]); ptot <- sum(w[d$p == "sí"]) / sum(w)
  expect_equal(unname(r$t["sí", "H"]), (pj - ptot) / sqrt(ptot * (1 - ptot) / neff))
  # el mismo cruce sin ponderar da otra cosa
  expect_false(isTRUE(all.equal(r$t, cruces_t_casillas(cr, b$total_sp, b$base_sp, pond = FALSE, metodo = "total")$t)))
  # una variable consigo misma no se compara
  c3 <- cruces_calcular(d, "sx", "sx"); b3 <- c3$filas$sx
  expect_true(all(cruces_t_casillas(b3$cruces$sx, b3$total_sp, b3$base_sp)$estrellas == 0))
})

test_that("los % verticales y horizontales llevan asteriscos; las demás vistas, no", {
  d <- cr_t_datos()
  cu <- cruces_calcular(d, "p", "sx")
  th <- cruces_tabla(cu, "pct_row")
  expect_equal(cr_fila(th, "Pregunta", "sí")$H, paste0(fmt_pct(45 / 55), "***"))
  expect_equal(cr_fila(th, "Pregunta", "sí")$Total, "55")                                  # el Total lleva la frecuencia y no se marca
  expect_equal(cr_fila(th, "Pregunta", "Total")$H, fmt_pct(60 / 100))
  expect_equal(cr_fila(cruces_tabla(cu, "pct_row", asteriscos = "no"), "Pregunta", "sí")$H, fmt_pct(45 / 55))
  expect_match(cr_fila(cruces_tabla(cu, "pct_col"), "Pregunta", "sí")$H, "[*]{3}$")
  expect_false(grepl("[*]", cr_fila(cruces_tabla(cu, "pct_col", simbolos = "pct_row"), "Pregunta", "sí")$H))
  expect_false(grepl("[*]", cr_fila(cruces_tabla(cu, "pct_row", simbolos = character()), "Pregunta", "sí")$H))
  expect_match(cr_fila(cruces_tabla(cu, "pct_tot"), "Pregunta", "sí")$H, "[*]{3}$")        # residuos de Haberman
  expect_false(grepl("\\*", cr_fila(cruces_tabla(cu, "n"), "Pregunta", "sí")$H))
  # con el total (más conservador) también marca este caso, que es muy claro
  tt <- cruces_tabla(cu, "pct_row", asteriscos = "total")
  expect_match(cr_fila(tt, "Pregunta", "sí")$H, "\\*")
  # la nota lo explica según la referencia
  expect_match(explore_cruces(d, "p", "sx", estadistico = "pct_row")$stats, "demás columnas juntas")
  expect_match(explore_cruces(d, "p", "sx", estadistico = "pct_row", asteriscos = "total")$stats, "% horizontal de la fila en esa columna")
  expect_no_match(explore_cruces(d, "p", "sx", estadistico = "pct_row", asteriscos = "no")$stats, "prueba t")
  # por la receta
  sp <- list(mode = "two", v1 = "p", v2 = "sx", filas = c("p", "sx"), columnas = "sx", estadistico = "pct_row", asteriscos = "total")
  expect_match(explore_from_spec(d, sp)$stats, "horizontal de la fila")
  sp$asteriscos <- NULL
  expect_match(explore_from_spec(d, sp)$stats, "demás columnas")                           # recetas sin la opción: «con el resto»
})

test_that("los múltiples también se marcan, y las numéricas no", {
  d <- cr_mr()
  cu <- cruces_calcular(d, c("mr:medios", "edad"), "sx")
  th <- cruces_tabla(cu, "pct_row")
  expect_equal(th[[1]][attr(th, "cabeceras")], "Medios")                                    # la numérica no sale en horizontales
  op <- cu$filas[["mr:medios"]]$niveles
  b <- cu$filas[["mr:medios"]]; cr <- b$cruces$sx
  r <- cruces_t_casillas(cr, b$total_sp, b$base_sp, FALSE, "resto")
  expect_equal(dim(r$estrellas), c(2, 2)); expect_true(all(r$estrellas %in% 0:3))
  # radio: 3 de 9 H frente a 2 de 9 M: sin diferencia
  expect_equal(unname(r$estrellas[op[2], ]), c(0, 0))
})

test_that("el Excel lleva todas las pestañas, con y sin ponderar, y los asteriscos como formato", {
  d <- cr_t_datos()
  cu <- cruces_calcular(d, "p", "sx", weight = "w")
  expect_equal(vapply(cruces_hojas(cu), function(h) h$nombre, ""),
               c("%Vertical", "%Vertical s.p.", "%Horizontal", "%Horizontal s.p.", "%Total", "%Total s.p.", "Frecuencias", "Frecuencias s.p."))
  expect_equal(length(cruces_hojas(cruces_calcular(d, "p", "sx"))), 4)
  f <- withr::local_tempfile(fileext = ".xlsx"); export_cruces_xlsx(cu, f)
  h <- cr_leer_xlsx(f, 3)                                                                   # %Horizontal (ponderada)
  expect_equal(h$hojas[3], "%Horizontal")
  expect_equal(cr_celda(h, 1, 1), "% HORIZONTAL · ponderado")
  i <- which(h$x[[1]] == "sí")
  w <- d$w
  expect_equal(as.numeric(cr_celda(h, i, 3)), 100 * sum(w[d$sx == "H" & d$p == "sí"]) / sum(w[d$p == "sí"]))   # en puntos
  # los asteriscos van en su propia columna (el número queda alineado a la derecha): H en la 3, sus asteriscos en la 4
  expect_equal(cr_celda(h, i, 4), "***"); expect_equal(cr_celda(h, i, 6), "***")
  expect_no_match(h$styles, '&quot;**', fixed = TRUE)
  expect_equal(as.numeric(cr_celda(h, i, 2)), sum(w[d$p == "sí"]))                         # la primera columna: frecuencias
  expect_equal(c(cr_celda(h, 3, 1), as.numeric(cr_celda(h, 3, 2))), c("Todos los casos", as.character(sum(w))))
  expect_equal(as.numeric(cr_celda(h, 3, 3)), 100 * sum(w[d$sx == "H"]) / sum(w))          # la primera fila: % horizontales
  expect_equal(as.numeric(cr_celda(h, 3, 5)), 100 * sum(w[d$sx == "M"]) / sum(w))
  expect_setequal(h$merged, c("A1:A2", "B1:B2", "C1:F1", "C2:D2", "E2:F2"))
  expect_equal(cr_celda(cr_leer_xlsx(f, 4), 1, 1), "% HORIZONTAL · sin ponderar")
  # frecuencias: enteros; la sin ponderar, con su fila de bases única
  fr <- cr_leer_xlsx(f, 7); fs <- cr_leer_xlsx(f, 8)
  expect_equal(cr_celda(fr, 1, 1), "FRECUENCIAS · ponderado")
  expect_equal(c(cr_celda(fr, 3, 1), cr_celda(fr, 4, 1)), c("Casos", "Casos (sin ponderar)"))
  expect_equal(cr_celda(fs, 3, 1), "Casos"); expect_equal(cr_celda(fs, 4, 1), "")
  # sin asteriscos, no hay columnas de estrellas
  f2 <- withr::local_tempfile(fileext = ".xlsx"); export_cruces_xlsx(cu, f2, asteriscos = "no")
  h2 <- cr_leer_xlsx(f2, 3)
  expect_false(is.na(suppressWarnings(as.numeric(cr_celda(h2, i, 4)))))                    # la 4 es el valor de M
  # la prueba solo en los verticales
  expect_false(any(c("Chi-cuadrado", "Sig.") %in% h$x[[1]]))
  expect_true("Chi-cuadrado" %in% cr_leer_xlsx(f, 1)$x[[1]])
})

test_that("en el módulo, el modo de comparar aparece con los % horizontales y llega a la receta y al Excel", {
  d <- cr_t_datos()
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d)), {
    session$setInputs(mode = "two", vs = "p", fs = c("p", "sx"), cs = "sx", v1 = "p", v2 = "sx", v3 = "sx", weight = "", vgroup = "",
                      nombres = "etiqueta", cr_est = "pct_row")
    expect_match(as.character(output$options$html), "Marcar las casillas que difieren")
    expect_equal(explore_spec()$asteriscos, "resto")
    expect_match(result()$stats, "demás columnas")
    expect_equal(explore_spec()$simbolos, c("pct_col", "pct_row", "pct_tot"))
    expect_match(as.character(output$options$html), "Significación (***)", fixed = TRUE)
    session$setInputs(cr_est_ast = FALSE)
    expect_equal(explore_spec()$simbolos, character())
    expect_match(result()$stats, "La cursiva indica")
    session$setInputs(cr_est_ast = TRUE)
    session$setInputs(cr_ast = "total")
    expect_equal(explore_spec()$asteriscos, "total")
    expect_match(result()$stats, "horizontal de la fila")
    l <- cr_leer_xlsx(output$dl_xlsx, 2)                                                    # %Horizontal
    expect_match(paste(l$x[[1]], collapse = " "), "horizontal de la fila en esa columna")
    session$setInputs(cr_ast = "no")
    expect_no_match(result()$stats, "prueba t")
  })
})


# --- Rectificaciones: grupos como añadidores, % horizontales con frecuencias, cursiva en pantalla -------------------

test_that("un grupo de variables añade sus variables a un selector, sin filtrar las listas", {
  d <- cr_mr()
  d$extra <- factor(rep(c("a", "b"), 10))
  attr(d, "vgroups") <- list(Medios = list(name = "Medios", vars = c("tv", "radio")),
                             Demo = list(name = "Demo", vars = c("sx", "edad", "extra")))
  ch <- c("tv", "radio", "mr:medios", "sx", "edad", "peso", "extra")
  expect_equal(explorar_grupo_claves(d, "Demo", ch), c("sx", "edad", "extra"))
  expect_equal(explorar_grupo_claves(d, "Demo", ch, solo_cat = TRUE), c("sx", "extra"))                 # en columnas, sin numéricas
  expect_equal(explorar_grupo_claves(d, "Medios", ch), c("mr:medios", "tv", "radio"))                  # y el conjunto formado por ellas
  expect_equal(explorar_grupo_claves(d, "Nada", ch), character())
  # las ocultas no se añaden
  attr(d, "hidden") <- "extra"
  expect_equal(explorar_grupo_claves(d, "Demo", ch), c("sx", "edad"))
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d)), {
    session$setInputs(mode = "two", vs = "sx", fs = "sx", cs = "radio", v1 = "sx", v2 = "radio", v3 = "sx", weight = "", vgroup = "",
                      nombres = "etiqueta")
    # un desplegable bajo cada selector (en lugar del filtro de grupo)
    for (k in c("vs", "fs", "cs")) {
      h <- paste(as.character(output[[paste0(k, "_grp_ui")]]$html), collapse = "")
      expect_match(h, "Añadir las variables de un grupo", fixed = TRUE); expect_match(h, "Medios (2)", fixed = TRUE)
    }
    expect_no_match(as.character(output$options$html), "Grupo de variables")
  })
  # sin grupos, no hay desplegable
  d0 <- cr_mr()
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d0)), {
    session$setInputs(mode = "two", vs = "sx", fs = "sx", cs = "radio", v1 = "sx", v2 = "radio", v3 = "sx", weight = "", vgroup = "",
                      nombres = "etiqueta")
    expect_equal(paste(as.character(output$fs_grp_ui$html), collapse = ""), "")
  })
})

test_that("en los % horizontales la primera fila lleva %, y la primera columna, frecuencias", {
  d <- cr_t_datos()
  cu <- cruces_calcular(d, "p", "sx", weight = "w")
  th <- cruces_tabla(cu, "pct_row", asteriscos = "no")
  w <- d$w
  expect_equal(th[[1]][1:2], c("Todos los casos", "Todos los casos (sin ponderar)"))
  expect_equal(th$Total[1:2], c(fmt_int(round(sum(w))), "100"))                         # el número de casos
  expect_equal(th$H[1], fmt_pct(sum(w[d$sx == "H"]) / sum(w)))                          # y cómo se reparten entre columnas
  expect_equal(th$H[2], fmt_pct(0.6)); expect_equal(th$M[2], fmt_pct(0.4))
  sí <- cr_fila(th, "Pregunta", "sí")
  expect_equal(sí$Total, fmt_int(round(sum(w[d$p == "sí"])))); expect_equal(sí$H, fmt_pct(sum(w[d$sx == "H" & d$p == "sí"]) / sum(w[d$p == "sí"])))
  expect_equal(cr_fila(th, "Pregunta", "Total")$Total, fmt_int(round(sum(w))))
  # las demás vistas no cambian
  tv <- cruces_tabla(cu, "pct_col")
  expect_equal(tv[[1]][1], "Casos"); expect_equal(cr_fila(tv, "Pregunta", "sí")$Total, fmt_pct(sum(w[d$p == "sí"]) / sum(w)))
  # base propia de una variable con filtro: también en % y con su frecuencia
  d2 <- d; d2$p[1:20] <- NA
  th2 <- cruces_tabla(cruces_calcular(d2, "p", "sx"), "pct_row", asteriscos = "no")
  b <- cr_fila(th2, "Pregunta", "Base de esta variable")
  expect_equal(b$Total, "80"); expect_equal(b$H, fmt_pct(40 / 80)); expect_equal(b$M, fmt_pct(40 / 80))
})

test_that("las casillas que difieren llevan el signo, con asteriscos en color o, sin ellos, en cursiva", {
  d <- cr_t_datos()
  cu <- cruces_calcular(d, "p", "sx")
  tv <- cruces_tabla(cu, "pct_col")
  sig <- attr(tv, "sig_celdas")
  expect_equal(dim(sig), dim(tv))
  i <- which(tv[[1]] == "sí")
  expect_equal(unname(sig[i, ]), c(0, 0, 3, -3))                                         # Total no; H por encima, M por debajo
  expect_match(tv$H[i], "[*]{3}$"); expect_true(attr(tv, "sig_ast"))
  expect_match(attr(tv, "sig_texto"), "resto")
  expect_match(attr(cruces_tabla(cu, "pct_col", asteriscos = "total"), "sig_texto"), "total")
  expect_null(attr(cruces_tabla(cu, "pct_col", asteriscos = "no"), "sig_celdas"))
  for (v in c("pct_tot", "n", "pct_row")) expect_false(is.null(attr(cruces_tabla(cu, v), "sig_celdas")))
  # HTML: asteriscos naranjas (por encima) y azules (por debajo), sin cursiva
  h <- as.character(html_table(tv, num_cols = names(tv)[-1]))
  expect_equal(lengths(regmatches(h, gregexpr("color:#B45309", h))), 2)
  expect_equal(lengths(regmatches(h, gregexpr("color:#0B63B0", h))), 2)
  expect_no_match(h, 'class="num +sig"')
  expect_match(h, 'title="Por encima del resto de las columnas (p &lt; 0,001)"', fixed = TRUE)
  expect_match(h, 'title="Por debajo del resto de las columnas (p &lt; 0,001)"', fixed = TRUE)
  # sin asteriscos: cursiva
  tc <- cruces_tabla(cu, "pct_col", simbolos = character())
  hc <- as.character(html_table(tc, num_cols = names(tc)[-1]))
  expect_equal(lengths(regmatches(hc, gregexpr('class="num +sig"', hc))), 4)
  expect_no_match(hc, "%[*]")
  it <- flextable_caring(tc)$body$styles$text$italic$data
  expect_true(all(it[i, 3:4])); expect_false(any(it[i, 1:2])); expect_false(any(it[1, ]))
  # la imagen del informe, con los asteriscos en color
  trozos <- flextable::information_data_chunk(flextable_caring(tv))
  expect_setequal(trozos$color[grepl("^[*]+$", trozos$txt)], unname(cruces_colores))
  # ninguna casilla marcada: sin atributo (las tablas sin diferencias salen como siempre)
  d2 <- d; d2$p <- factor(rep(c("sí", "no"), 50), levels = c("sí", "no"))
  expect_null(attr(cruces_tabla(cruces_calcular(d2, "p", "sx"), "pct_col"), "sig_celdas"))
  # la nota lo explica
  expect_match(explore_cruces(d, "p", "sx")$stats, "en naranja")
  expect_match(explore_cruces(d, "p", "sx", simbolos = character())$stats, "La cursiva indica")
  expect_no_match(explore_cruces(d, "p", "sx", simbolos = character())$stats, "naranja")
})

test_that("sobre el total, las marcas son los residuos ajustados de Haberman y son simétricas", {
  set.seed(3)
  n <- 300
  a <- sample(c("a1", "a2", "a3"), n, TRUE, c(.5, .3, .2))
  d <- data.frame(a = factor(a), w = stats::runif(n, .3, 2),
                  b = factor(ifelse(a == "a1" & stats::runif(n) < .5, "b1", sample(c("b1", "b2", "b3"), n, TRUE))))
  cu <- cruces_calcular(d, "a", "b")
  h <- cruces_haberman(cu$filas$a$cruces$b)
  ref <- stats::chisq.test(table(d$a, d$b))$stdres                        # los residuos ajustados, según R
  expect_equal(c(h$t), c(ref))
  p <- 2 * stats::pt(-abs(ref), n - 2); est <- (p < .05) + (p < .01) + (p < .001)
  expect_equal(c(h$estrellas), c(est))
  expect_true(any(est * sign(ref) > 0) && any(est * sign(ref) < 0))       # las hay positivas y negativas
  marcas <- function(x, niveles, k) unname(attr(x, "sig_celdas")[x[[1]] %in% niveles, k])
  tt <- cruces_tabla(cu, "pct_tot")
  expect_equal(c(marcas(tt, levels(d$a), 3:5)), c(est * sign(ref)))
  # simétricas: al cambiar filas por columnas, la tabla de marcas se traspone (también con pesos)
  tr <- cruces_tabla(cruces_calcular(d, "b", "a"), "pct_tot")
  expect_equal(marcas(tr, levels(d$b), 3:5), t(marcas(tt, levels(d$a), 3:5)))
  cw <- cruces_calcular(d, "a", "b", weight = "w"); cw2 <- cruces_calcular(d, "b", "a", weight = "w")
  expect_equal(cruces_haberman(cw$filas$a$cruces$b, TRUE)$t, t(cruces_haberman(cw2$filas$b$cruces$a, TRUE)$t))
  # cómo se explica, en la nota y al pasar por encima; y «No marcar» las quita
  expect_match(explore_cruces(d, "a", "b", estadistico = "pct_tot")$stats, "Haberman")
  expect_no_match(explore_cruces(d, "a", "b", estadistico = "pct_tot")$stats, "prueba t")
  expect_match(as.character(html_table(tt, num_cols = names(tt)[-1])), "de lo esperado sin asociación")
  expect_null(attr(cruces_tabla(cu, "pct_tot", asteriscos = "no"), "sig_celdas"))
  # en el Excel, la pestaña %Total los lleva en color
  f <- withr::local_tempfile(fileext = ".xlsx"); export_cruces_xlsx(cu, f); l <- cr_leer_xlsx(f, 3)
  expect_equal(cr_celda(l, 1, 1), "% TOTAL")
  expect_true("***" %in% unlist(l$x)); expect_match(l$styles, "B45309"); expect_match(l$styles, "0B63B0")
})

test_that("con el total, cada vista contrasta su propio porcentaje", {
  d <- cr_t_datos()
  cu <- cruces_calcular(d, "p", "sx"); cr <- cu$filas$p$cruces$sx
  r <- cruces_t_filas(cr)
  # % horizontal de «sí» en H (45 de 55) frente al % de H en el total (60 de 100)
  t <- (45 / 55 - 0.6) / sqrt(0.6 * 0.4 / 55)
  expect_equal(unname(r$t["sí", "H"]), t)
  expect_equal(unname(r$p["sí", "H"]), 2 * stats::pt(-abs(t), 54))
  expect_equal(dimnames(r$t), dimnames(cr$n_sp))
  # las marcas de cada vista salen de su propia prueba
  marcas <- function(v) { x <- cruces_tabla(cu, v, asteriscos = "total"); unname(attr(x, "sig_celdas")[x[[1]] == "sí", 3:4]) }
  col <- cruces_t_casillas(cr, cu$filas$p$total_sp, cu$filas$p$base_sp, FALSE, "total")
  expect_equal(marcas("pct_col"), unname((col$estrellas * sign(col$t))["sí", ]))
  expect_equal(marcas("pct_row"), unname((r$estrellas * sign(r$t))["sí", ]))
  # frecuencias: sin marcas (ni frase en la nota); sobre el total, Haberman, que no depende de la referencia
  expect_null(attr(cruces_tabla(cu, "n", asteriscos = "total"), "sig_celdas"))
  expect_no_match(explore_cruces(d, "p", "sx", estadistico = "n", asteriscos = "total")$stats, "prueba t")
  expect_equal(attr(cruces_tabla(cu, "pct_tot", asteriscos = "total"), "sig_celdas"), attr(cruces_tabla(cu, "pct_tot"), "sig_celdas"))
  # Excel: con asteriscos, columna aparte y color también en los verticales; sin ellos, cursiva
  f <- withr::local_tempfile(fileext = ".xlsx"); export_cruces_xlsx(cu, f, asteriscos = "total")
  v <- cr_leer_xlsx(f, 1)
  expect_true("***" %in% unlist(v$x)); expect_match(v$styles, "B45309"); expect_match(v$styles, "0B63B0")
  export_cruces_xlsx(cu, f, simbolos = character())
  v <- cr_leer_xlsx(f, 1)
  expect_false("***" %in% unlist(v$x)); expect_match(v$styles, "<i ?/>|<i val")
})

test_that("en las numéricas, la media de cada columna se compara con el resto o con el total (prueba t)", {
  set.seed(5)
  d <- data.frame(g = factor(rep(c("A", "B", "C"), c(40, 50, 60))), y = c(rnorm(40, 2), rnorm(110)),
                  p = runif(150, 0.5, 2))
  cu <- cruces_calcular(d, "y", "g")
  cr <- cu$filas$y$cruces$g
  r <- cruces_t_medias(cr, cu$filas$y$total)
  for (l in levels(d$g)) {
    ref <- stats::t.test(d$y[d$g == l], d$y[d$g != l], var.equal = TRUE)
    expect_equal(r$t[[l]], unname(ref$statistic))
    expect_equal(r$p[[l]], ref$p.value)
  }
  tt <- cruces_t_medias(cr, cu$filas$y$total, metodo = "total")
  expect_equal(tt$t[["A"]], (mean(d$y[d$g == "A"]) - mean(d$y)) / (stats::sd(d$y) / sqrt(40)))
  # la fila de la media lleva la marca (cursiva, sin asteriscos) y la nota lo explica
  tab <- cruces_tabla(cu, "pct_col")
  i <- which(tab[[1]] == "Media")
  expect_equal(unname(attr(tab, "sig_celdas")[i, 3]), 3)
  expect_match(tab[i, 3], "[*]{3}$")
  expect_null(attr(cruces_tabla(cu, "pct_col", asteriscos = "no"), "sig_celdas"))
  expect_match(explore_cruces(d, "y", "g")$stats, "la media con asteriscos difiere")
  expect_match(explore_cruces(d, "y", "g", simbolos = character())$stats, "la media en cursiva difiere")
  expect_match(explore_cruces(d, "y", "g", asteriscos = "total")$stats, "media total")
  # con pesos, medias y desviaciones ponderadas; con todos los pesos iguales, lo mismo que sin ponderar
  d$uno <- 2
  cu1 <- cruces_calcular(d, "y", "g", weight = "uno")
  expect_equal(cruces_t_medias(cu1$filas$y$cruces$g, cu1$filas$y$total, pond = TRUE)$t, r$t)
  cup <- cruces_calcular(d, "y", "g", weight = "p")
  expect_true(all(is.finite(cruces_t_medias(cup$filas$y$cruces$g, cup$filas$y$total, pond = TRUE)$t)))
  # una columna con un solo caso no se compara
  d2 <- d; d2$g <- factor(c("A", rep("B", 149)))
  c2 <- cruces_calcular(d2, "y", "g")
  expect_equal(unname(cruces_t_medias(c2$filas$y$cruces$g, c2$filas$y$total)$estrellas), c(0, 0))
})

test_that("en el módulo, la tabla de un resultado sin `kind` (una variable, dos variables) se dibuja sin error", {
  d <- cr_t_datos()
  shiny::testServer(mod_explorar_server, args = list(ctx = cr_ctx(d)), {
    session$setInputs(mode = "one", v1 = "p", vs = "p", fs = "p", cs = "sx", v2 = "sx", v3 = "sx", weight = "", vgroup = "",
                      nombres = "etiqueta", pct = "col")
    expect_match(as.character(output$table$html), "<table")
    session$setInputs(mode = "two")
    expect_match(as.character(output$table$html), "<table")
  })
})
