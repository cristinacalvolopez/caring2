# Intervalos de confianza en las barras de Tablas (R/intervalos.R)

encuesta <- function(n = 300) {
  set.seed(5)
  d <- data.frame(op = factor(sample(c("Sí", "No", "Duda"), n, TRUE, c(.5, .3, .2)), levels = c("Sí", "No", "Duda")),
                  sexo = factor(sample(c("Mujer", "Hombre"), n, TRUE)),
                  zona = factor(sample(c("Norte", "Sur"), n, TRUE)), edad = round(runif(n, 18, 80)), pw = runif(n, 0.2, 3))
  for (j in 1:3) { d[[paste0("a", j)]] <- as.numeric(runif(n) < .4); d[[paste0("b", j)]] <- as.numeric(runif(n) < .6) }
  apply_recipe(d, list(
    list(op = "mrset", name = "a", label = "Conjunto A", type = "dicotomias", vars = paste0("a", 1:3), value = "1"),
    list(op = "mrset", name = "b", label = "Conjunto B", type = "dicotomias", vars = paste0("b", 1:3), value = "1")))
}

casos <- list(
  una = list(mode = "one", v1 = "op"),
  conjunto = list(mode = "one", v1 = "mr:a", orden = "desc"),
  dos = list(mode = "two", v1 = "op", v2 = "sexo"),
  dos_filas = list(mode = "two", v1 = "op", v2 = "sexo", pct = "row"),
  dos_total = list(mode = "two", v1 = "op", v2 = "sexo", pct = "total"),
  conjunto_cat = list(mode = "two", v1 = "mr:a", v2 = "sexo"),
  dos_conjuntos = list(mode = "two", v1 = "mr:a", v2 = "mr:b", chart = "agrupadas"),
  tres = list(mode = "three", v1 = "op", v2 = "sexo", v3 = "zona"))

test_that("el intervalo de Wilson de una proporción", {
  x <- ic_proporcion(c(0.5, 0, 1, NaN), c(100, 20, 20, 0))
  expect_equal(round(c(x$lo[1], x$hi[1]), 4), c(0.4038, 0.5962))
  expect_equal(x$lo[2], 0); expect_gt(x$hi[2], 0)               # sin ningún caso todavía hay margen por arriba
  expect_equal(x$hi[3], 1); expect_lt(x$lo[3], 1)
  expect_true(is.na(x$lo[4]) && is.na(x$hi[4]))
})

test_that("cada tipo de gráfico de barras sale con sus intervalos, fijo e interactivo, con y sin pesos", {
  d <- encuesta()
  for (peso in list(NULL, "pw")) for (n in names(casos)) {
    r <- explore_from_spec(d, c(casos[[n]], list(ic = TRUE, weight = peso)))
    expect_true(isTRUE(r$ic), info = n)
    expect_match(r$subtitle, "intervalos de confianza", info = n)
    expect_true(all(c("pct", "lo", "hi") %in% names(r$pd)) && nrow(r$pd) > 0, info = n)
    expect_true(all(r$pd$lo <= r$pd$pct + 1e-9 & r$pd$hi >= r$pd$pct - 1e-9), info = n)
    expect_true(all(r$pd$lo >= 0 & r$pd$hi <= 1), info = n)
    expect_s3_class(ggplot2::ggplot_build(r$plot), "ggplot2::ggplot_built")
    w <- suppressWarnings(plotly::plotly_build(to_plotly(r)))
    lineas <- length(w$x$layout$shapes) + sum(vapply(w$x$data, function(t) identical(t$mode, "lines"), logical(1)))
    expect_gt(lineas, 0)                                          # los trazos llegan al gráfico interactivo
  }
})

test_that("la base de cada intervalo es la de su porcentaje; con pesos, la efectiva de Kish", {
  d <- encuesta()
  barra <- function(spec, ...) {
    pd <- explore_from_spec(d, c(spec, list(ic = TRUE)))$pd
    f <- list(...); pd[Reduce(`&`, Map(function(k, v) pd[[k]] == v, names(f), f)), ]
  }
  esperado <- function(si, base, w = rep(1, nrow(d))) {
    ww <- w[base]
    ic_proporcion(sum(w[si & base]) / sum(ww), sum(ww)^2 / sum(ww^2))
  }
  si <- d$op == "Sí"; mujer <- d$sexo == "Mujer"; todos <- rep(TRUE, nrow(d))
  expect_equal(barra(casos$una, cat = "Sí")$lo, esperado(si, todos)$lo)
  expect_equal(barra(casos$dos, a = "Sí", b = "Mujer")$lo, esperado(si, mujer)$lo)
  expect_equal(barra(casos$dos_filas, a = "Sí", b = "Mujer")$hi, esperado(mujer, si)$hi)
  expect_equal(barra(casos$dos_total, a = "Sí", b = "Mujer")$hi, esperado(si & mujer, todos)$hi)
  con_peso <- c(casos$dos, list(weight = "pw"))
  expect_equal(barra(con_peso, a = "Sí", b = "Mujer")$lo, esperado(si, mujer, d$pw)$lo)
  marca <- d$a1 == 1
  opcion <- levels(explore_from_spec(d, list(mode = "one", v1 = "mr:a"))$pd$cat)[1]
  expect_equal(barra(casos$conjunto, cat = opcion)$lo, esperado(marca, todos)$lo)
  expect_equal(barra(casos$conjunto_cat, serie = opcion, grupo = "Mujer")$hi, esperado(marca, mujer)$hi)
})

test_that("sin pedirlos, o en un gráfico que no los admite, no hay intervalos", {
  d <- encuesta()
  sin <- list(casos$una, c(casos$una, list(ic = TRUE, chart = "sectores")), c(casos$dos, list(ic = TRUE, chart = "apiladas")),
              c(casos$dos, list(ic = TRUE, chart = "calor")), c(casos$tres, list(ic = TRUE, chart = "apiladas")),
              list(mode = "two", v1 = "edad", v2 = "sexo", ic = TRUE))
  for (s in sin) {
    r <- explore_from_spec(d, s)
    expect_false(isTRUE(r$ic))
    expect_false(grepl("intervalos de confianza", r$subtitle))
  }
  expect_length(explore_from_spec(d, casos$una)$plot$layers, 2)   # las barras y sus cifras, como siempre
})

test_that("el color del intervalo dentro de la barra contrasta con ella", {
  expect_equal(ic_color_dentro(c("#236CDB", "#222222", "#CCCCCC", "#FFFFFF")), c("#FFFFFF", "#FFFFFF", "#222222", "#222222"))
})

test_that("«Sobre tus datos» explica los intervalos cuando están", {
  d <- encuesta()
  for (s in list(casos$una, casos$dos, casos$tres)) {
    spec <- c(s, list(ic = TRUE))
    expect_match(as.character(explain_explore(d, spec, explore_from_spec(d, spec))), "intervalo de confianza del 95%")
    expect_false(grepl("intervalo de confianza del 95%", as.character(explain_explore(d, s, explore_from_spec(d, s)))))
  }
})
