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
