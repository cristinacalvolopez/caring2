# Correlaciones (paso Analizar): métodos, casos usados, tablas de relaciones y descriptivos.

vars_cor <- c("edad", "ingresos", "ideologia", "confianza_ciencia")

test_that("los métodos de correlación: el principal decide los enlaces y los demás se añaden sin repetir", {
  expect_equal(cor_metodos_spec(list()), "pearson")
  expect_equal(cor_metodos_spec(list(method = "spearman", otros = c("dcor", "spearman", "nada"))), c("spearman", "dcor"))
  expect_equal(cor_metodo_nombre("partial"), "Parcial")
  expect_equal(cor_metodo_nombre("dcor"), "Distancia")
  expect_true(all(unname(cor_metodos) %in% names(cor_ayuda)))
  expect_true(all(c("method", "otros", "pairwise") %in% net_options("correlaciones")))
  expect_false("pairwise" %in% net_options("coincidencias"))
  # los nombres de los nodos: solo etiqueta o nombre de la variable
  expect_equal(unname(node_label_styles_var), c("legible", "original"))
  expect_true(all(node_label_styles_var %in% node_label_styles))
})

test_that("Kendall y Distancia no admiten pesos y se avisa en español", {
  d <- read_any(demo_sav())
  expect_error(net_build(d, list(type = "correlaciones", vars = vars_cor, method = "kendall", weight = "peso")), "ponderación.*Kendall")
  expect_error(net_build(d, list(type = "correlaciones", vars = vars_cor, otros = c("dcor", "kendall"), weight = "peso")), "Distancia ni Kendall")
  expect_s3_class(net_build(d, list(type = "correlaciones", vars = vars_cor, method = "kendall")), "netCoin")
  expect_s3_class(net_build(d, list(type = "correlaciones", vars = vars_cor, otros = "partial", weight = "peso")), "netCoin")
})

test_that("las dos tablas de Correlaciones y sus medidas", {
  expect_equal(names(tablas_de("correlaciones")), c("correlaciones", "descriptivos"))
  campos <- c("titulo", "resultado", "tipos", "opts", "ui_extra", "hint", "build", "df", "nota", "spec_extra", "tipos_spec", "vacio")
  for (k in c("correlaciones", "descriptivos")) {
    pv <- tabla_proveedor("correlaciones", k)
    expect_true(all(campos %in% names(pv)), info = k)
    expect_type(pv$hint(pv$opts(list())), "character")
  }
  expect_equal(names(cor_tipos(list())), c("r", "z", "p", "S", "Sig."))
  expect_equal(names(cor_tipos(list(pairwise = TRUE, otros = c("spearman", "partial")))),
               c("r", "n", "z", "p", "S", "Sig.", "spearman", "partial"))
})

test_that("relaciones entre variables: ordenadas por |r|, con nombres o etiquetas, p y S exactos y métodos añadidos", {
  d <- read_any(demo_sav())
  s <- list(type = "correlaciones", vars = vars_cor, signif = FALSE, otros = c("spearman", "partial"), pairwise = TRUE)
  net <- suppressWarnings(net_build(d, s))
  pn <- cor_parts(d, net, s, "nombre"); pe <- cor_parts(d, net, s, "etiqueta")
  expect_equal(nrow(pn), choose(length(vars_cor), 2))
  expect_true(all(c(pn$a, pn$b) %in% vars_cor))
  expect_true(all(c(pe$a, pe$b) %in% vapply(vars_cor, function(v) var_label(d, v), "")))
  expect_false(is.unsorted(rev(abs(pn$r))))
  expect_equal(pn$s, -log2(pn$p))
  expect_true(all(c("spearman", "p_spearman", "partial", "p_partial") %in% names(pn)))
  expect_true(all(!is.na(pn$n)) && all(pn$n <= nrow(d)))                   # con pares, cada una lleva su n
  tab <- cor_df(d, net, s)
  expect_equal(names(tab), c("Variable 1", "Variable 2", "Correlación", "n", "z", "p", "S", "Sig.",
                             "Spearman", "p (Spearman)", "Parcial", "p (Parcial)"))
  expect_equal(names(cor_df(d, net, s, c("r", "S", "partial"))), c("Variable 1", "Variable 2", "Correlación", "S", "Parcial", "p (Parcial)"))
  expect_true(any(grepl("Edad", cor_df(d, net, c(s, list(tabla_nombres = "etiqueta")))$`Variable 1`)))
  b <- tabla_proveedor("correlaciones", "correlaciones")$build(d, net, s, list(nombres = "nombre"), ocultas = "partial")
  expect_s3_class(b$widget, "reactable")
  expect_equal(names(b$ids), names(cor_tipos(s)))
  expect_length(b$ids$partial, 2)                                          # su correlación y su p
  expect_match(b$note, "parejas")
  # sin enlaces no hay tabla
  net0 <- suppressWarnings(net_build(d, list(type = "correlaciones", vars = c("ideologia", "confianza_ciencia"), signif = TRUE)))
  expect_null(cor_parts(d, net0, list(type = "correlaciones", vars = c("ideologia", "confianza_ciencia"))))
})

test_that("los casos que entran: completos en todas las variables o por pares", {
  d <- read_any(demo_sav())
  completos <- sum(stats::complete.cases(d[vars_cor]))
  expect_lt(completos, nrow(d))
  s <- list(type = "correlaciones", vars = vars_cor)
  pc <- cor_casos(d, s)
  expect_equal(c(pc$total, pc$completos), c(nrow(d), completos))
  expect_match(cor_casos_texto(d, s), paste0("Se han usado ", completos, " de ", nrow(d)))
  expect_match(cor_casos_texto(d, c(s, list(pairwise = TRUE))), "sus dos variables")
  expect_match(cor_casos_texto(d, c(s, list(pairwise = TRUE, method = "partial"))), "Se han usado")      # la parcial usa solo los completos
  expect_match(cor_casos_texto(d, list(type = "correlaciones", vars = c("edad", "genero"))), paste0("Se han usado los ", nrow(d), " casos"))
  net <- suppressWarnings(net_build(d, s))
  expect_match(as.character(explain_network(d, s, net)), as.character(completos))
})

test_that("descriptivos: casos, media, desviación típica, mínimo y máximo de lo que entra en la red", {
  d <- read_any(demo_sav())
  s <- list(type = "correlaciones", vars = vars_cor, signif = FALSE)
  net <- suppressWarnings(net_build(d, s))
  pr <- desc_parts(d, net, s, "nombre")
  cc <- d[stats::complete.cases(d[vars_cor]), vars_cor]
  expect_equal(pr$variable, vars_cor)
  expect_equal(pr$n, rep(nrow(cc), 4))
  expect_equal(round(pr$media, 2), round(vapply(cc, mean, 0), 2), ignore_attr = TRUE)
  expect_equal(pr$min, vapply(cc, min, 0), ignore_attr = TRUE)
  expect_true("Edad" %in% desc_parts(d, net, s, "etiqueta")$variable)
  expect_equal(names(desc_df(d, net, s)), c("Variable", "n", "Media", "Desv. típica", "Mínimo", "Máximo"))
  expect_equal(names(desc_df(d, net, s, c("n", "media"))), c("Variable", "n", "Media"))
  # con pesos, medias ponderadas y la nota lo dice
  sw <- c(s, list(weight = "peso"))
  netw <- suppressWarnings(net_build(d, sw))
  expect_match(desc_nota(d, netw, sw), "ponderadas")
  b <- tabla_proveedor("correlaciones", "descriptivos")$build(d, net, s, list(nombres = "etiqueta"), ocultas = "sd")
  expect_s3_class(b$widget, "reactable")
  expect_equal(names(b$ids), names(desc_tipos))
})

test_that("el módulo muestra y guarda las dos tablas de Correlaciones y se rehacen", {
  dir <- withr::local_tempdir()
  r <- probar_tabla_modulo(list(type = "correlaciones", vars = vars_cor, pmax = 1, method = "spearman", otros = "partial"),
                           list(correlaciones = c("r", "p", "S"), descriptivos = NULL), dir)
  expect_match(r$html, "Relaciones entre variables", fixed = TRUE)
  expect_match(r$html, "Descriptivos de las variables", fixed = TRUE)
  expect_length(r$res, 2)
  tit <- vapply(r$res, function(x) load_result(r$dir, x$id)$title, "")
  expect_setequal(sub(" · .*", "", tit), c("Relaciones", "Descriptivos"))
  rel <- load_result(r$dir, r$res[[which(startsWith(tit, "Relaciones"))]]$id)
  expect_equal(names(rel$object$table), c("Variable 1", "Variable 2", "Correlación", "p", "S"))
  expect_equal(rel$object$spec$tabla_nombres, "nombre")
  des <- load_result(r$dir, r$res[[which(startsWith(tit, "Descriptivos"))]]$id)
  expect_equal(des$object$spec$tabla_nombres, "etiqueta")
  expect_true("Edad" %in% des$object$table$Variable)
  # se rehacen cuando cambian los datos (otra «huella»)
  expect_equal(suppressWarnings(refresh_results(r$dir, read_any(demo_sav()), "nuevo")), 2)
  rel2 <- load_result(r$dir, r$res[[which(startsWith(tit, "Relaciones"))]]$id)
  expect_equal(names(rel2$object$table), c("Variable 1", "Variable 2", "Correlación", "p", "S"))
})

test_that("el código de R de Correlaciones incluye el método, los otros métodos y los casos por pares", {
  cod <- paste(net_code(list(type = "correlaciones", vars = vars_cor, method = "spearman", otros = "dcor", pairwise = TRUE,
                             signif = TRUE, weight = "")), collapse = "\n")
  expect_match(cod, 'method = c("spearman", "dcor")', fixed = TRUE)
  expect_match(cod, "pairwise = TRUE", fixed = TRUE)
  expect_match(cod, 'otros = c("dcor")', fixed = TRUE)
})
