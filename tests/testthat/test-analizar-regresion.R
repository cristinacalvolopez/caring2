# Regresión en red (paso Analizar): varias dependientes, ocultar negativos y aislados,
# tabla de efectos marginales y su guardado como resultado.

necesita_netcoin_nuevo <- function() {
  skip_if_not(all(c("hideNegative", "hideIsolated") %in% names(formals(netCoin::glmCoin))),
              "hace falta una versión de netCoin con hideNegative e hideIsolated")
}

spec_reg <- function(...) {
  modifyList(list(type = "regresion", dep = c("ingresos", "internet"),
                  vars = c("edad", "genero", "educacion"), weight = "peso"), list(...))
}

test_that("glm_prepare crea una ecuación por cada dependiente", {
  d <- read_any(demo_sav())
  p <- glm_prepare(d, c("ingresos", "internet"), c("edad", "genero"), "peso")
  expect_length(p$formula, 2)
  expect_match(p$formula[1], "gaussian")
  expect_match(p$formula[2], "binomial")
  expect_equal(nrow(p$data), length(p$weights))
  expect_error(glm_prepare(d, "edad", "edad"), "explicativa")
})

test_that("una dependiente no se explica a sí misma, pero puede explicar a otra", {
  d <- read_any(demo_sav())
  p <- glm_prepare(d, c("ingresos", "edad"), c("edad", "genero"))
  expect_false(grepl("edad.*~.*edad", p$formula[2]))
  expect_match(p$formula[1], "edad")
})

test_that("por defecto se ocultan los efectos negativos y los nodos sin enlaces", {
  necesita_netcoin_nuevo()
  d <- read_any(demo_sav())
  todo <- suppressWarnings(net_build(d, spec_reg(hide_neg = FALSE, isolated = FALSE)))
  def <- suppressWarnings(net_build(d, spec_reg()))
  vis <- function(n) sum(!n$links$hidden)
  expect_lt(vis(def), vis(todo))
  expect_true(all(def$links$estimate[!def$links$hidden] > 0))
  expect_true(any(todo$links$estimate[!todo$links$hidden] < 0))
  expect_false("hidden" %in% names(todo$nodes) && any(todo$nodes$hidden))
  expect_true("hidden" %in% names(def$nodes) && any(def$nodes$hidden))
})

test_that("la tabla de efectos marginales cambia de base y de etiquetas", {
  necesita_netcoin_nuevo()
  d <- read_any(demo_sav())
  s <- spec_reg()
  net <- suppressWarnings(net_build(d, s))
  gw <- margins_df(d, net, s)
  base <- margins_df(d, net, s, contrast = "base")
  sin_vs <- margins_df(d, net, s, contrast = "base", vs = FALSE)
  expect_equal(gw[[1]][1], "Total")
  expect_true(all(c("n", "R²") %in% gw[[1]]))
  expect_false(any(grepl("ref[.]", unlist(base))))                 # se quitan las filas de referencia
  expect_lt(nrow(base), nrow(gw))
  expect_true(any(grepl(" vs[.] ", base[[1]])))
  expect_false(any(grepl(" vs[.] ", sin_vs[[1]])))
  expect_equal(nrow(base), nrow(sin_vs))
})

test_that("la tabla de efectos marginales admite elegir las columnas", {
  necesita_netcoin_nuevo()
  d <- read_any(demo_sav())
  s <- spec_reg()
  net <- suppressWarnings(net_build(d, s))
  todas <- margins_df(d, net, s)
  menos <- margins_df(d, net, s, tipos = c("M.Ef.", "sig."))
  expect_lt(ncol(menos), ncol(todas))
  expect_equal(ncol(menos), 1 + 2 * 2)                              # Variable + 2 medidas x 2 dependientes
  expect_false(any(c("n", "R²") %in% menos[[1]]))                  # n y R² viven en «Marg.»
  expect_equal(ncol(margins_df(d, net, s, tipos = character())), 1)
})

test_that("la tabla ordenable se construye y se guarda como resultado rehacible", {
  necesita_netcoin_nuevo()
  d <- read_any(demo_sav())
  s <- spec_reg()
  net <- suppressWarnings(net_build(d, s))
  r <- margins_reactable(d, net, s, contrast = "base", ocultas = c("St.Er.", "sig."))
  expect_s3_class(r$widget, "reactable")
  expect_match(r$note, "R²")
  dir <- tempfile(); dir.create(dir)
  tab <- margins_df(d, net, s)
  id <- save_result(dir, "tabla", "Efectos marginales · prueba", list(table = tab, spec = s), source = "Analizar", data_hash = "viejo")
  expect_equal(refresh_results(dir, d, "nuevo"), 1)
  full <- load_result(dir, id)
  expect_equal(full$data_hash, "nuevo")
  expect_equal(full$object$table[[1]][1], "Total")
})

test_that("el resumen de la red de regresión cuenta solo lo que se ve", {
  necesita_netcoin_nuevo()
  d <- read_any(demo_sav())
  todo <- suppressWarnings(net_build(d, spec_reg(hide_neg = FALSE, isolated = FALSE)))
  def <- suppressWarnings(net_build(d, spec_reg()))
  expect_equal(net_summary(def)$links, sum(!def$links$hidden))
  expect_lt(net_summary(def)$links, nrow(def$links))               # hay enlaces ocultos que no cuentan
  expect_lt(net_summary(def)$links, net_summary(todo)$links)
  expect_lte(net_summary(def)$nodes, nrow(def$nodes))
})

test_that("el código reproducible de la regresión usa los mismos nombres que net_build", {
  codigo <- net_code(list(type = "regresion", vars = c("edad", "genero"), dep = c("ingresos", "satisfaccion"), signif = TRUE,
                          hide_neg = FALSE), read_any(demo_sav()))
  expect_match(codigo, 'formulas = c("ingresos ~ edad + genero', fixed = TRUE)
  expect_match(codigo, "hideNegative = FALSE", fixed = TRUE)
  expect_false(grepl("significativas|dependiente|maxL = ", codigo))
})
