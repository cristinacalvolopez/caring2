# Ecuaciones estructurales: nombres con acento, tablas y avisos

datos_sem <- function() {
  set.seed(7); n <- 400
  d <- data.frame(edad = stats::rnorm(n, 45, 12))
  d$formacion <- 0.1 * d$edad + stats::rnorm(n)
  d$ingresos <- 0.5 * d$formacion + 0.05 * d$edad + stats::rnorm(n)
  d$animo <- 0.4 * d$ingresos + 0.3 * d$formacion + stats::rnorm(n)
  d$peso <- stats::runif(n, 0.5, 1.5)
  d$region <- factor(sample(c("Norte", "Sur", "Este"), n, TRUE), levels = c("Norte", "Sur", "Este"))
  names(d)[1:4] <- c("año", "formación", "ingresos", "ánimo")
  d
}
modelo <- "formación ~ año\ningresos ~ formación + año\nánimo ~ ingresos + formación"
red_sem <- function(d, ...) suppressWarnings(net_build(d, list(type = "trayectorias", model = modelo, ...)))

test_that("el modelo admite nombres con acentos y eñes", {
  expect_length(sem_parse("satisfacción =~ opinión + ánimo\nsatisfacción ~ año"), 2)
  expect_error(sem_parse("año ~ log(x)"), "modelo")
  al <- sem_alias(c("ánimo ~ año + 0.5*edad", "año ~~ edad"))
  expect_equal(al$lineas, c("v_caring1 ~ v_caring2 + 0.5*edad", "v_caring2 ~~ edad"))
  expect_equal(unname(al$alias), c("ánimo", "año"))

  net <- red_sem(datos_sem())
  expect_setequal(net$nodes$nombre, c("año", "formación", "ingresos", "ánimo"))
  expect_false(any(grepl("v_caring", c(net$links$Source, net$links$Target, unlist(attr(net, "sem")$variables)))))
})

test_that("los efectos indirectos y totales coinciden con los de lavaan", {
  d <- datos_sem()
  e <- attr(red_sem(d), "sem")$efectos
  names(d) <- c("x", "m1", "m2", "y", "peso", "region")
  fit <- lavaan::sem("m1 ~ a*x\n m2 ~ b*m1 + c*x\n y ~ e*m2 + f*m1
    ind := a*b*e + a*f + c*e\n tot := a*b*e + a*f + c*e", data = d, missing = "ml")
  pe <- lavaan::parameterEstimates(fit, standardized = TRUE)
  ind <- pe[pe$label == "ind", ]
  fila <- e[e$de == "año" & e$a == "ánimo", ]
  expect_equal(fila$indirecto, ind$est, tolerance = 1e-5)
  expect_equal(fila$ee_i, ind$se, tolerance = 1e-4)
  expect_equal(fila$beta_i, ind$std.all, tolerance = 1e-5)
  expect_equal(fila$total, fila$directo + fila$indirecto)
  expect_equal(fila$directo, 0)                                        # no hay flecha directa de año a ánimo
  expect_true(is.na(e$indirecto[e$de == "año" & e$a == "formación"]))  # ni camino a través de otra
})

test_that("con pesos se muestran las medidas corregidas", {
  d <- datos_sem()
  m <- "ingresos ~ año\nánimo ~ ingresos"
  net <- suppressWarnings(net_build(d, list(type = "trayectorias", model = m, weight = "peso")))
  fit <- suppressWarnings(sem_fit(d, m, "peso"))
  f <- lavaan::fitMeasures(fit)
  a <- attr(net, "sem")$ajuste
  expect_equal(a$chisq, f[["chisq.scaled"]]); expect_equal(a$pvalue, f[["pvalue.scaled"]])
  expect_equal(a$rmsea, f[["rmsea.robust"]])
  expect_false(isTRUE(all.equal(a$chisq, f[["chisq"]])))
  expect_match(attr(net, "fit_text"), fmt_num(f[["chisq.scaled"]]), fixed = TRUE)
})

test_that("avisos: casos perdidos, categorías sin orden y modelo sin grados de libertad", {
  d <- datos_sem()
  d$año[1:9] <- NA
  net <- suppressWarnings(net_build(d, list(type = "trayectorias", model = "ingresos ~ año + region")))
  avisos <- sem_est_nota(net)
  expect_match(avisos, "9 casos quedan fuera")
  expect_match(avisos, "region (1 = Norte, 2 = Sur, 3 = Este)", fixed = TRUE)
  expect_match(avisos, "grados de libertad")
  expect_match(attr(net, "fit_text"), "no evaluable")
  expect_false(grepl("CFI", net$options$note))
  expect_false("CFI" %in% sem_aj_filas(net)$medida)
})

test_that("las cuatro tablas se ven y se añaden a los informes", {
  d <- datos_sem()
  spec <- list(type = "trayectorias", model = modelo)
  net <- red_sem(d)
  claves <- names(tablas_de("trayectorias"))
  expect_equal(claves, c("estimaciones", "ajuste", "variables", "efectos"))
  for (pv in tablas_de("trayectorias")) {
    expect_s3_class(pv$df(d, net, spec, NULL), "data.frame")
    expect_s3_class(pv$df(d, net, spec, character()), "data.frame")
    expect_s3_class(pv$build(d, net, spec, pv$opts(list()), character())$widget, "reactable")
    expect_true(nzchar(pv$nota(d, net, spec)))
  }
  # una variable latente: su primera carga está fija
  l <- suppressWarnings(net_build(d, list(type = "trayectorias", model = "bienestar =~ ánimo + ingresos + formación")))
  est <- sem_est_df(d, l, spec)
  expect_equal(sum(est$p == "fijo"), 1)
  expect_null(attr(l, "sem")$efectos)
})

test_that("en una mediación el nodo intermedio se aparta de la flecha directa", {
  disposicion <- function(m) {
    net <- red_sem_de(datos_sem(), m)
    l <- sem_layout(net$nodes$nombre, net$links, character())
    rownames(l) <- net$nodes$nombre
    l
  }
  red_sem_de <- function(d, m) suppressWarnings(net_build(d, list(type = "trayectorias", model = m)))
  # sin efecto directo, la cadena sigue recta
  l <- disposicion("formación ~ año\ningresos ~ formación")
  expect_equal(unname(l[, 2]), c(0, 0, 0))
  # con él, solo se mueve el intermedio
  l <- disposicion("formación ~ año\ningresos ~ formación + año")
  expect_equal(l["formación", 2], c(y = 0.4), ignore_attr = TRUE)
  expect_equal(unname(l[c("año", "ingresos"), 2]), c(0, 0))
  # dos mediadores seguidos: ninguno queda sobre una flecha ajena
  l <- disposicion("formación ~ año\ningresos ~ formación\nánimo ~ ingresos + año")
  expect_equal(unname(l[c("año", "ánimo"), 2]), c(0, 0))
  expect_true(all(l[c("formación", "ingresos"), 2] != 0))
})

test_that("una correlación lleva una flecha en cada sentido y el valor en una sola", {
  d <- datos_sem()
  m <- "ánimo ~ año + formación + ingresos\naño ~~ formación\naño ~~ ingresos\nformación ~~ ingresos"
  net <- suppressWarnings(net_build(d, list(type = "trayectorias", model = m)))
  cor <- net$links[net$links$relacion == "Correlación", ]
  expect_equal(nrow(cor), 6)
  expect_setequal(paste(cor$Source, cor$Target), paste(cor$Target, cor$Source))
  expect_equal(sum(cor$texto != ""), 3)
  expect_equal(net_summary(net)$links, 6)                               # 3 regresiones y 3 correlaciones
  expect_equal(sum(sem_est_df(d, net, list())$Relación == "Correlación"), 3)
  # las tres explicativas están en una columna: la de en medio se aparta de la flecha que une las otras dos
  l <- sem_layout(net$nodes$nombre, net$links, character())
  rownames(l) <- net$nodes$nombre
  expect_equal(sum(l[c("año", "formación", "ingresos"), "x"] == -1), 2)
  # y el código R dibuja las mismas flechas
  env <- new.env(); env$datos <- d
  cod <- net_code(list(type = "trayectorias", model = m), d)
  suppressWarnings(suppressMessages(eval(parse(text = sub("\nplot\\(red\\)[^\n]*", "", cod)), env)))
  expect_equal(nrow(env$red$links), nrow(net$links))
})

test_that("las flechas van de azul (negativas) a naranja (positivas)", {
  f <- withr::local_tempfile(fileext = ".html")
  net_render_html(red_sem(datos_sem()), f)
  html <- leer_texto(f)
  # si rD3plot cambia esa línea, el cambio de escala dejaría de hacerse sin avisar
  expect_match(html, 'options.colorScalelinkColor = "BuWhOr";', fixed = TRUE)
  expect_false(grepl('options.colorScalelinkColor = "RdWhGn";', html, fixed = TRUE))
  expect_match(html, '"BuWhOr": ["#1f77b4","#ffffff","#ff7f0e"]', fixed = TRUE)
})

test_that("los coeficientes pequeños no salen como cero", {
  expect_equal(sem_num(c(1.2345, -0.00061, 0, NA, 0.012)), c("1,234", "-0,00061", "0,000", "", "0,012"))
})

test_that("desde Análisis las cuatro tablas se guardan como resultados", {
  medidas <- list(estimaciones = names(sem_est_tipos), ajuste = names(sem_aj_tipos),
                  variables = names(sem_var_tipos), efectos = names(sem_ef_tipos))
  r <- probar_tabla_modulo(list(type = "trayectorias", model = "confianza_ciencia ~ edad + ingresos\ningresos ~ edad"),
                           medidas, withr::local_tempdir())
  expect_equal(r$cambios, 4)
  expect_equal(length(r$res), 4)
  expect_true(all(vapply(r$res, function(x) identical(x$kind, "tabla"), logical(1))))
})

test_that("el código R de un modelo con acentos se puede ejecutar", {
  d <- datos_sem()
  cod <- net_code(list(type = "trayectorias", model = modelo), d)
  env <- new.env(); env$datos <- d
  suppressWarnings(suppressMessages(eval(parse(text = sub("\nplot\\(red\\)[^\n]*", "", cod)), env)))
  expect_s3_class(env$red, "netCoin")
})
