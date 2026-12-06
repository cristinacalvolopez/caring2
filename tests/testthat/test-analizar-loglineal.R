# Tabla de asociaciones del log-lineal (paso Analizar)

red_loglin <- function(...) {
  d <- read_any(demo_sav())
  suppressWarnings(net_build(d, modifyList(
    list(type = "loglineal", vars = c("genero", "educacion", "internet"), signif = TRUE), list(...))))
}

test_that("la tabla tiene una fila por enlace, con etiquetas legibles", {
  net <- red_loglin()
  tab <- loglin_df(net)
  expect_equal(nrow(tab), nrow(net$links))
  expect_true(all(c("Asociación", "Efecto (λ)", "p", "Sig.") %in% names(tab)))
  expect_true(all(grepl(" — ", tab$`Asociación`)))
  expect_true(any(grepl("\\(Usa internet\\)", tab$`Asociación`)))
  expect_true(all(grepl(",", tab$`Efecto (λ)`)))   # coma decimal
})

test_that("los nodos se colorean por la variable (columna que existe en los nodos)", {
  net <- red_loglin()
  expect_true(net$options$nodeColor %in% names(net$nodes))
})

test_that("las medidas se pueden elegir y el orden 3 junta las interacciones", {
  tab <- loglin_df(red_loglin(), c("Efecto", "p"))
  expect_equal(names(tab), c("Asociación", "Efecto (λ)", "p"))
  net3 <- red_loglin(order = 3, signif = FALSE)
  tab3 <- loglin_df(net3)
  expect_true("Orden" %in% names(tab3))
  expect_true(any(grepl(" × ", tab3$`Asociación`)))
  # una fila por interacción, no una por cada categoría unida al nodo auxiliar
  expect_lt(nrow(tab3), nrow(net3$links))
})

test_that("sin enlaces no hay tabla, y el ajuste se lee de la nota", {
  expect_null(loglin_df(red_loglin(vars = c("genero", "internet"))))
  expect_match(loglin_ajuste(red_loglin()), "L² = .*gl = 4, p = 0,121")
})

test_that("la tabla guardada se rehace con refresh_results", {
  d <- read_any(demo_sav())
  dir <- withr::local_tempdir()
  rec <- list()
  net <- red_loglin()
  sp <- list(type = "loglineal", vars = c("genero", "educacion", "internet"), signif = TRUE, title = "Prueba", tabla_cols = c("Efecto", "p"))
  id <- save_result(dir, "tabla", "Asociaciones · Prueba", list(table = loglin_df(net), spec = sp), data_hash = "viejo")
  n <- suppressWarnings(refresh_results(dir, d, "nuevo"))
  expect_equal(n, 1)
  r <- load_result(dir, id)
  expect_equal(names(r$object$table), c("Asociación", "Efecto (λ)", "p"))
  expect_equal(r$title, "Asociaciones · Prueba")
})

test_that("varias disposiciones añaden un plano cada una, con nombre en español", {
  d <- read_any(demo_sav())
  v <- c("genero", "educacion", "internet")
  expect_null(net_layout(NULL)); expect_null(net_layout("")); expect_equal(net_layout("circle"), "circle")
  expect_equal(names(net_layout(c("circle", "kamada.kawai", "circle"))), c("Círculo", "Kamada-Kawai"))
  net <- suppressWarnings(net_build(d, list(type = "loglineal", vars = v, signif = FALSE, layout = c("circle", "kamada.kawai"))))
  expect_equal(names(net$layouts), c("Círculo", "Kamada-Kawai"))
  uno <- suppressWarnings(net_build(d, list(type = "coincidencias", vars = v, layout = "circle")))
  expect_null(uno$layouts)
  auto <- suppressWarnings(net_build(d, list(type = "coincidencias", vars = v, layout = "")))
  expect_s3_class(auto, "netCoin")
  expect_true("layout" %in% net_options("regresion"))
})

test_that("el código reproducible incluye las disposiciones", {
  s <- list(type = "loglineal", vars = c("genero", "internet"), signif = TRUE, layout = c("circle", "star"))
  expect_match(net_code(s), 'layout = c("circle", "star")', fixed = TRUE)
})

test_that("los proveedores de tabla describen cada análisis con la misma interfaz", {
  expect_null(tabla_proveedor("coincidencias")); expect_null(tabla_proveedor(NULL))
  campos <- c("titulo", "resultado", "tipos", "opts", "ui_extra", "hint", "build", "df", "nota", "spec_extra", "tipos_spec", "vacio")
  d <- read_any(demo_sav())
  for (tp in c("loglineal", "regresion")) {
    pv <- tabla_proveedor(tp)
    expect_true(all(campos %in% names(pv)), info = tp)
    expect_type(pv$hint(pv$opts(list())), "character")
  }
  net <- red_loglin()
  pv <- tabla_proveedor("loglineal")
  b <- pv$build(d, net, list(type = "loglineal"), list(), ocultas = "EE")
  expect_s3_class(b$widget, "reactable")
  expect_match(b$note, "L²")
  expect_true(all(names(pv$tipos) %in% names(b$ids)))
  expect_equal(pv$spec_extra(list(), c("Efecto"))$tabla_cols, "Efecto")
})

test_that("el proveedor de la regresión da los ids de columna de cada medida", {
  d <- read_any(demo_sav())
  s <- list(type = "regresion", dep = c("ingresos", "internet"), vars = c("edad", "genero"), weight = "peso")
  skip_if_not(all(c("hideNegative", "hideIsolated") %in% names(formals(netCoin::glmCoin))))
  net <- suppressWarnings(net_build(d, s))
  pv <- tabla_proveedor("regresion")
  b <- pv$build(d, net, s, list(contrast = "gw", vs = TRUE), ocultas = character())
  expect_equal(names(b$ids), names(margins_tipos))
  expect_equal(lengths(b$ids)[["M.Ef."]], 2)            # una columna por cada variable explicada
  expect_equal(lengths(b$ids)[["(n)"]], 1)              # el n es común a todas
  sp <- c(s, pv$spec_extra(list(contrast = "base", vs = FALSE), c("M.Ef.")))
  expect_equal(c(sp$margins_contrast, sp$margins_vs, sp$margins_cols), c("base", FALSE, "M.Ef."))
  expect_equal(ncol(pv$df(d, net, sp, pv$tipos_spec(sp))), 1 + 2)
})

# El módulo entero: crear la red, ver las tablas comunes y guardarlas como resultado.
# `tablas` es una lista nombrada (clave de la tabla → medidas marcadas, o NULL para todas).
probar_tabla_modulo <- function(entradas, tablas, dir) {
  d <- read_any(demo_sav())
  proj <- shiny::reactiveValues(recipe = list(), original = d, dir = dir)
  estado <- shiny::reactiveValues(redes_preset = NULL)
  cambios <- 0
  html <- NULL
  ctx <- list(data = shiny::reactive(d), proj = proj, state = estado, can_edit = shiny::reactive(TRUE),
              results_changed = function() cambios <<- cambios + 1)
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    do.call(session$setInputs, c(entradas, list(go = 1)))
    html <<- as.character(output$net_tabla$html)
    for (k in names(tablas)) {
      sel <- list(tablas[[k]]); names(sel) <- paste0("tabla_cols_", k)
      do.call(session$setInputs, sel)
      expect_true(nzchar(as.character(output[[paste0("tabla_hint_", k)]]$html)))
      inp <- list(1); names(inp) <- paste0("add_tabla_", k)
      do.call(session$setInputs, inp)
    }
  })
  list(res = list_results(dir), cambios = cambios, dir = dir, html = html)
}

test_that("el módulo muestra la tabla común del log-lineal y la guarda como resultado", {
  dir <- withr::local_tempdir()
  r <- probar_tabla_modulo(list(type = "loglineal", vars = c("genero", "educacion", "internet"), signif = TRUE, order = 2),
                           list(asociaciones = c("Efecto", "p", "S")), dir)
  expect_match(r$html, "Asociaciones del modelo", fixed = TRUE)
  expect_length(r$res, 1)
  expect_equal(r$cambios, 1)
  full <- load_result(r$dir, r$res[[1]]$id)
  expect_equal(full$kind, "tabla")
  expect_equal(names(full$object$table), c("Asociación", "Efecto (λ)", "p", "S"))
  expect_equal(full$object$spec$tabla, "asociaciones")
  expect_match(full$title, "^Asociaciones · ")
})

test_that("el módulo muestra las dos tablas de la regresión y guarda cada una", {
  skip_if_not(all(c("hideNegative", "hideIsolated") %in% names(formals(netCoin::glmCoin))))
  dir <- withr::local_tempdir()
  r <- probar_tabla_modulo(list(type = "regresion", dep = "internet", vars = c("edad", "educacion"), signif = TRUE,
                                hide_neg = TRUE, isolated = TRUE),
                           list(margenes = NULL, coeficientes = c("b", "p", "S")), dir)
  expect_match(r$html, "Efectos marginales", fixed = TRUE)
  expect_match(r$html, "Coeficientes de los modelos", fixed = TRUE)
  expect_length(r$res, 2)
  tit <- vapply(r$res, function(x) load_result(r$dir, x$id)$title, "")
  expect_setequal(sub(" · .*", "", tit), c("Efectos marginales", "Coeficientes"))
  coef <- load_result(r$dir, r$res[[which(grepl("^Coeficientes", tit))]]$id)
  expect_equal(names(coef$object$table), c("Variable", "b", "p", "S"))
  expect_equal(coef$object$spec$tabla, "coeficientes")
})

test_that("las tablas guardadas se rehacen: la de coeficientes y la de márgenes antigua sin clave", {
  skip_if_not(all(c("hideNegative", "hideIsolated") %in% names(formals(netCoin::glmCoin))))
  d <- read_any(demo_sav())
  s <- list(type = "regresion", dep = c("ingresos", "internet"), vars = c("edad", "genero"), weight = "peso", title = "Prueba")
  net <- suppressWarnings(net_build(d, s))
  dir <- withr::local_tempdir()
  pv <- tabla_proveedor("regresion", "coeficientes")
  sp <- c(s, pv$spec_extra(list(), c("b", "S")))
  id1 <- save_result(dir, "tabla", "Coeficientes · Prueba", list(table = pv$df(d, net, sp, c("b", "S")), spec = sp), data_hash = "viejo")
  sp0 <- c(s, list(margins_cols = "M.Ef."))                       # receta de antes de que hubiera clave
  id2 <- save_result(dir, "tabla", "Efectos marginales · Prueba",
                     list(table = margins_df(d, net, sp0, tipos = "M.Ef."), spec = sp0), data_hash = "viejo")
  expect_equal(suppressWarnings(refresh_results(dir, d, "nuevo")), 2)
  expect_equal(names(load_result(dir, id1)$object$table), c("Variable explicada", "Variable", "b", "S"))
  expect_equal(load_result(dir, id2)$title, "Efectos marginales · Prueba")
})

test_that("la tabla de coeficientes trae p y S exactos, odds ratio solo en los logísticos y el ajuste", {
  skip_if_not(all(c("hideNegative", "hideIsolated") %in% names(formals(netCoin::glmCoin))))
  d <- read_any(demo_sav())
  s <- list(type = "regresion", dep = c("ingresos", "internet"), vars = c("edad", "genero"), weight = "peso")
  net <- suppressWarnings(net_build(d, s))
  pr <- coef_parts(d, net, s)
  expect_false(any(grepl("Intercept", pr$variable)))
  expect_equal(pr$s, pmin(-log2(pr$p), -log2(.Machine$double.xmin)))   # S = -log2(p), sin aproximar
  expect_true(all(is.na(pr$or[grepl("^Ingresos|ingresos", pr$explicada, ignore.case = TRUE)])))
  expect_true(all(!is.na(pr$or[grepl("internet|Internet|Usa", pr$explicada)])))
  tab <- coef_df(d, net, s)
  expect_true(all(c("Variable explicada", "b", "p", "S", "IC 95 %", "Odds ratio", "Sig.") %in% names(tab)))
  nota <- coef_nota(d, net, s)
  expect_match(nota, "R²"); expect_match(nota, "AIC"); expect_match(nota, "BIC")
})

test_that("la columna S del log-lineal es -log2(p) y se puede elegir", {
  net <- red_loglin()
  pr <- loglin_parts(net)
  expect_equal(pr$s, -log2(pr$p))
  expect_true("S" %in% names(loglin_df(net)))
  expect_false("S" %in% names(loglin_df(net, c("Efecto", "p"))))
})
