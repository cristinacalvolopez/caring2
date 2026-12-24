# Explorar · Tres variables con la tabla amplia: la variable de control abarca a las columnas (cálculo y Excel)

cc_datos <- function(n = 240) {
  set.seed(7)
  f <- function(x) factor(sample(x, n, TRUE), levels = x)
  d <- data.frame(sx = f(c("H", "M")), ed = f(c("jov", "mad", "may")), es = f(c("bajo", "alto")),
                  ctl = f(c("norte", "centro", "sur")), num = stats::rnorm(n, 50, 10), peso = stats::runif(n, 0.5, 2),
                  tv = f(c("Sí", "No")), radio = f(c("Sí", "No")))
  d$es[which(d$ctl == "sur")[1:10]] <- NA      # pregunta con filtro: solo en «sur» le faltan casos
  d$ctl[c(3, 50, 111)] <- NA                   # casos sin dato en la de control: no entran
  d$dif <- factor(ifelse(d$ed == "jov", "x", "y"))      # muy asociada con la edad: da asteriscos en todos los bloques
  attr(d$sx, "label") <- "Sexo"; attr(d$ed, "label") <- "Edad"; attr(d$es, "label") <- "Estudios"
  attr(d$ctl, "label") <- "Zona"
  apply_recipe(d, list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias",
                            vars = c("tv", "radio"), value = "Sí")))
}

zonas <- paste0("Zona: ", c("norte", "centro", "sur"))

test_that("cada bloque es la tabla de dos variables de su categoría de control", {
  d <- cc_datos()
  filas <- c("sx", "es", "num", "mr:medios"); cols <- c("ed", "sx")
  estrellas <- function(f) unname(f$estrellas %||% numeric(length(f$valores)))
  for (peso in list(NULL, "peso")) {
    cu <- cruces_calcular(d, filas, cols, weight = peso, control = "ctl")
    expect_equal(cu$control$niveles, c("norte", "centro", "sur"))
    for (est in names(cruces_estadisticos)) for (ast in c("resto", "total")) {
      e <- cruces_estructura(cu, est, asteriscos = ast)
      ancho <- diff(c(e$tot_cols, length(e$nombres) + 1))
      for (k in 1:3) {
        sub <- subset_rows(d, !is.na(d$ctl) & d$ctl == cu$control$niveles[k])
        dos <- cruces_estructura(cruces_calcular(sub, filas, cols, weight = peso), est, asteriscos = ast, con_base = "es")
        j <- seq(e$tot_cols[k], length.out = ancho[k])
        expect_equal(e$nombres[j], dos$nombres)
        expect_equal(vapply(e$filas, function(f) f$etiqueta, ""), vapply(dos$filas, function(f) f$etiqueta, ""))
        expect_equal(lapply(e$filas, function(f) unname(f$valores[j])), lapply(dos$filas, function(f) unname(f$valores)))
        expect_equal(lapply(e$filas, function(f) estrellas(f)[j]), lapply(dos$filas, estrellas))
      }
    }
  }
})

test_that("«Todos» es opcional, va a la izquierda o a la derecha y es la suma de los grupos", {
  d <- cc_datos()
  cu <- cruces_calcular(d, "sx", "ed", control = "ctl")
  tab <- cruces_tabla(cu)
  expect_equal(attr(tab, "cab_control")$texto, zonas)
  expect_equal(attr(tab, "cab_control")$desde, c(2, 6, 10)); expect_equal(attr(tab, "cab_control")$hasta, c(5, 9, 13))
  sup <- attr(tab, "cab_superior")
  expect_equal(sup$texto, rep(c("", "Edad"), 3)); expect_equal(sup$desde, c(2, 3, 6, 7, 10, 11))

  izq <- cruces_tabla(cu, todos = "izq"); der <- cruces_tabla(cu, todos = "der")
  expect_equal(attr(izq, "cab_control")$texto, c("Todos", zonas))
  expect_equal(attr(der, "cab_control")$texto, c(zonas, "Todos"))
  expect_equal(c(ncol(tab), ncol(izq), ncol(der)), c(13, 17, 17))
  # «Todos»: los casos con dato en la variable de control
  # (salvo las filas de las pruebas: ese bloque lleva las de interacción)
  dos <- cruces_tabla(cruces_calcular(subset_rows(d, !is.na(d$ctl)), "sx", "ed"))
  datos <- function(t, j = seq_len(ncol(t))) unname(as.matrix(t[!attr(t, "roles") %in% c("chi", "sig", "v"), j]))
  expect_equal(datos(izq, 1:5), datos(dos))
  expect_equal(datos(der, c(1, 14:17)), datos(dos))
  e <- cruces_estructura(cu, "n", todos = "izq")
  for (f in Filter(function(f) f$rol %in% c("base", "dato", "total"), e$filas)) {
    expect_equal(unname(f$valores[1:4]), unname(f$valores[5:8] + f$valores[9:12] + f$valores[13:16]))
  }
  # sin variable de control, todo como antes
  expect_null(cruces_calcular(d, "sx", "ed", control = "")$control)
  expect_null(attr(cruces_tabla(cruces_calcular(d, "sx", "ed")), "cab_control"))
})

test_that("las bases propias de una variable con filtro salen en todos los bloques", {
  d <- cc_datos()
  e <- cruces_estructura(cruces_calcular(d, "es", "ed", control = "ctl"))
  base <- which(vapply(e$filas, function(f) f$etiqueta == "Base de esta variable", TRUE))
  expect_length(base, 1)
  expect_equal(unname(e$filas[[base]]$valores[e$tot_cols]), as.numeric(table(d$ctl[!is.na(d$es)])))
})

test_that("el orden por frecuencia es el mismo en todos los bloques, también el de las categorías de control", {
  d <- cc_datos()
  cu <- cruces_calcular(d, "sx", "ed", orden = "desc", control = "ctl")
  expect_equal(cu$control$niveles, names(sort(table(d$ctl), decreasing = TRUE)))
  for (g in cu$grupos) expect_equal(g$columnas$ed$niveles, cu$columnas$ed$niveles)
})

test_that("errores claros de la variable de control", {
  d <- cc_datos()
  d$muchas <- factor(rep(letters[1:13], length.out = nrow(d)))
  expect_error(cruces_calcular(d, "sx", "ed", control = "num"), "tiene que ser categórica")
  expect_error(cruces_calcular(d, "sx", "ed", control = "sx"), "quítala de las filas")
  expect_error(cruces_calcular(d, "sx", "ed", control = "mr:medios"), "no puede ser la variable de control")
  expect_error(cruces_calcular(d, "sx", "ed", control = "muchas"), "demasiadas categorías")
})

test_that("las notas y el CSV nombran la categoría de control", {
  d <- cc_datos()
  cu <- cruces_calcular(d, "sx", "ed", control = "ctl")
  expect_match(cruces_notas(cu), "dentro de cada categoría de «Zona»")
  p <- cruces_plana(cu, todos = "izq")
  expect_equal(names(p)[1:5], c("Variable", "Categoría", "Todos · Total", "Todos · Edad: jov", "Todos · Edad: mad"))
  expect_true("Zona: sur · Edad: may" %in% names(p))
})

# La pestaña leída celda a celda, sin saltarse filas ni columnas vacías
cc_hoja <- function(f, hoja = "%Vertical") {
  openxlsx::read.xlsx(f, hoja, colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE)
}
cc_combinadas <- function(f) {
  x <- openxlsx::loadWorkbook(f)$worksheets[[1]]$mergeCells
  sub('.*ref="([A-Z0-9:]+)".*', "\\1", x)
}

test_that("el Excel lleva tres filas de cabecera, con cada categoría de control sobre su bloque", {
  d <- cc_datos()
  cu <- cruces_calcular(d, "sx", "ed", weight = "peso", control = "ctl")
  f <- tempfile(fileext = ".xlsx"); on.exit(unlink(f))
  export_cruces_xlsx(cu, f, todos = "izq", asteriscos = "no")
  expect_length(openxlsx::getSheetNames(f), 8)
  h <- cc_hoja(f)
  expect_equal(unname(unlist(h[1, c(2, 6, 10, 14)])), c("Todos", zonas))
  expect_equal(unname(unlist(h[2, c(2, 3, 6, 7)])), c("Total", "Edad", "Total", "Edad"))
  expect_equal(unname(unlist(h[3, 3:5])), c("jov", "mad", "may"))
  expect_true(all(c("A1:A3", "B1:E1", "F1:I1", "J1:M1", "N1:Q1", "B2:B3", "C2:E2", "F2:F3", "G2:I2") %in% cc_combinadas(f)))
  expect_equal(h[4, 1], "Casos")
  expect_equal(as.numeric(h[4, 2]), cu$bases$total_w)
  expect_equal(as.numeric(h[4, 6]), cu$grupos$norte$bases$total_w)
  # % vertical en puntos: la categoría «H» entre los jóvenes del norte
  i <- which(h[[1]] == "H")
  g <- cu$grupos$norte$filas$sx$cruces$ed
  expect_equal(as.numeric(h[i, 7]), unname(100 * g$n_w["H", "jov"] / g$base_col_w["jov"]))
})

test_that("con asteriscos, los Total de cada bloque no llevan columna de estrellas", {
  d <- cc_datos()
  cu <- cruces_calcular(d, "dif", "ed", control = "ctl")
  f <- tempfile(fileext = ".xlsx"); on.exit(unlink(f))
  export_cruces_xlsx(cu, f, todos = "der")
  h <- cc_hoja(f)
  # cada bloque: el Total (1 columna) y tres categorías con su columna de estrellas (6)
  expect_equal(unname(unlist(h[1, c(2, 9, 16, 23)])), c(zonas, "Todos"))
  expect_true(all(c("B1:H1", "I1:O1", "B2:B3", "C2:H2", "C3:D3", "I2:I3", "J2:O2") %in% cc_combinadas(f)))
  i <- which(h[[1]] == "x")
  expect_equal(unname(unlist(h[i, c(4, 11, 18)])), rep("***", 3))
  expect_true(is.na(h[i, 25]))             # en «Todos» no se comparan las columnas, y aquí no hay interacción
  expect_false(any(grepl("[*]", unlist(h[i, c(2, 9, 16, 23)]))))
})

test_that("con variable de control, cada variable de columna va en sus propias pestañas", {
  d <- cc_datos()
  attr(d$sx, "label") <- "Sexo: con un nombre larguísimo [de prueba] que no cabe"
  cu <- cruces_calcular(d, c("es", "num"), c("ed", "sx"), control = "ctl")
  f <- tempfile(fileext = ".xlsx"); on.exit(unlink(f))
  export_cruces_xlsx(cu, f)
  h <- openxlsx::getSheetNames(f)
  expect_length(h, 8)                                                            # 4 vistas × 2 variables de columna
  expect_equal(h[1], "%Vertical · Edad")
  expect_match(h[2], "^%Vertical · Sexo +con un.*…$")
  expect_true(all(nchar(h) <= 31) && !anyDuplicated(tolower(h)))
  cab <- function(i) unlist(openxlsx::read.xlsx(f, sheet = i, rows = 1:3, colNames = FALSE))
  expect_true("Edad" %in% cab(1)); expect_false(any(grepl("^Sexo", cab(1))))
  expect_true(all(zonas %in% cab(1)))                                            # con todos los bloques
  # con una sola variable de columna, las pestañas de siempre
  export_cruces_xlsx(cruces_calcular(d, "es", "ed", control = "ctl"), f)
  expect_equal(openxlsx::getSheetNames(f), c("%Vertical", "%Horizontal", "%Total", "Frecuencias"))
  # y sin variable de control, también: todas las columnas en la misma hoja
  export_cruces_xlsx(cruces_calcular(d, "es", c("ed", "sx")), f)
  expect_length(openxlsx::getSheetNames(f), 4)
  expect_equal(cruces_nombre_hoja("a/b", "A B"), "a b 2")
})

# --- El test de interacción (bloque «Todos») ------------------------------------------------------------------------

# «resp» se asocia con «trat» al revés en una zona que en la otra (interacción); «igual», del mismo modo en las dos
cc_inter <- function(n = 600) {
  set.seed(3)
  d <- data.frame(zona = factor(sample(c("a", "b"), n, TRUE)), trat = factor(sample(c("x", "y", "z"), n, TRUE)),
                  peso = stats::runif(n, 0.5, 2))
  p <- ifelse(d$zona == "a", c(x = 0.8, y = 0.5, z = 0.2)[as.character(d$trat)], c(x = 0.2, y = 0.5, z = 0.8)[as.character(d$trat)])
  d$resp <- factor(ifelse(stats::runif(n) < p, "sí", "no"), levels = c("sí", "no"))
  d$igual <- factor(sample(c("p", "q"), n, TRUE))
  d$num <- stats::rnorm(n, 10) + 2 * (d$resp == "sí")
  d$y1 <- factor(sample(c("Sí", "No"), n, TRUE), levels = c("Sí", "No")); d$y2 <- d$resp
  levels(d$y2) <- c("Sí", "No")
  apply_recipe(d, list(list(op = "mrset", name = "m", label = "M", type = "dicotomias", vars = c("y1", "y2"), value = "Sí")))
}

test_that("las pruebas de interacción coinciden con las de glm y lm", {
  d <- cc_inter()
  cu <- cruces_calcular(d, c("resp", "num"), "trat", control = "zona")
  modelo <- function(tab) stats::glm(Freq ~ (f + c + k)^2, stats::poisson, as.data.frame(tab))
  x <- cu$inter$pruebas$resp$trat$sp
  g <- modelo(table(f = d$resp, c = d$trat, k = d$zona))
  expect_equal(x$global$statistic, sum(stats::residuals(g, "pearson")^2), tolerance = 1e-5)
  expect_equal(x$global$df, stats::df.residual(g))
  # cada casilla, en su tabla 2 × 2 × K (fila y columna frente a las demás)
  for (i in 1:2) for (j in 1:3) {
    g <- modelo(table(f = d$resp == levels(d$resp)[i], c = d$trat == levels(d$trat)[j], k = d$zona))
    p <- stats::pchisq(sum(stats::residuals(g, "pearson")^2), stats::df.residual(g), lower.tail = FALSE)
    expect_equal(unname(x$cel[i, j]), (p < 0.05) + (p < 0.01) + (p < 0.001))
  }
  expect_equal(unname(x$cel[, "x"]), c(3L, 3L)); expect_equal(unname(x$cel[, "y"]), c(0L, 0L))
  a <- stats::anova(stats::lm(num ~ trat * zona, d))
  n <- cu$inter$pruebas$num$trat$sp$global
  expect_equal(c(n$statistic, n$df, n$df2), c(a["trat:zona", "F value"], a["trat:zona", "Df"], a["Residuals", "Df"]))
  # con pesos iguales, lo mismo que sin ellos
  d$uno <- 2
  w <- cruces_calcular(d, c("resp", "num"), "trat", weight = "uno", control = "zona")$inter$pruebas
  expect_equal(w$resp$trat$w$global$statistic, x$global$statistic)
  expect_equal(w$resp$trat$w$cel, x$cel)
  expect_equal(w$num$trat$w$global$statistic, n$statistic)
})

test_that("las de interacción van en «Todos», en lugar de las de dos variables, y los demás bloques no cambian", {
  d <- cc_inter()
  cu <- cruces_calcular(d, c("resp", "num"), c("trat", "igual"), control = "zona")
  sin <- cruces_tabla(cu)
  con <- cruces_tabla(cu, todos = "der")
  expect_false(any(grepl("interacción", sin[[1]])))
  expect_null(attr(sin, "inter_celdas"))
  todos <- attr(con, "cab_control")$desde[3]:attr(con, "cab_control")$hasta[3]
  otros <- setdiff(2:ncol(con), todos)
  fila <- function(etq) which(con[[1]] == etq)
  inter <- which(grepl("interacción", con[[1]]))
  expect_equal(unname(con[[1]][inter]), c("Chi-cuadrado de interacción", "Sig. de la interacción", "F de interacción",
                                          "Sig. de la interacción"))
  # las filas de interacción, solo en «Todos»; las de dos variables, solo en los bloques
  expect_true(all(con[inter, otros] == ""))
  expect_true(all(con[c(fila("Chi-cuadrado"), fila("F (ANOVA)"), fila("Sig."), fila("V de Cramér"), fila("Eta")), todos] == ""))
  expect_match(con[fila("Sig. de la interacción")[1], todos[2]], "^0,000\\*$")
  # los bloques de control, como sin «Todos»
  expect_equal(unname(as.matrix(con[-inter, otros])), unname(as.matrix(sin[otros])))
  # las casillas: cruces en «Todos» y asteriscos solo fuera
  h <- attr(con, "inter_celdas"); s <- attr(con, "sig_celdas")
  expect_true(all(h[, otros] == 0)); expect_true(all(s[, todos] == 0)); expect_true(any(h[, todos] > 0))
  expect_match(con[fila("sí"), todos[2]], "†††$")
  expect_false(any(grepl("\\*", con[fila("sí"), todos])))
  expect_match(cruces_notas(cu, todos = "der"), "En el bloque «Todos», en cambio, las pruebas son de interacción")
  expect_no_match(cruces_notas(cu), "interacción")
  # sin marcas, ni cruces; en las frecuencias, sin símbolos (cursiva) y sin filas de prueba
  expect_null(attr(cruces_tabla(cu, todos = "der", asteriscos = "no"), "inter_celdas"))
  n <- cruces_tabla(cu, "n", todos = "der")
  expect_false(is.null(attr(n, "inter_celdas"))); expect_false(any(grepl("†", unlist(n))))
  expect_false(any(grepl("interacción", n[[1]])))
})

test_that("la pestaña «Todos» sola, el Excel, la pantalla y la imagen llevan la interacción", {
  d <- cc_inter()
  cu <- cruces_calcular(d, c("resp", "mr:m"), "trat", control = "zona")
  solo <- cruces_tabla(cruces_bloque(cu, cruces_todos))
  expect_false(any(solo[[1]] %in% c("Chi-cuadrado", "Sig.", "V de Cramér")))
  expect_true(all(c("Chi-cuadrado de interacción", "Sig. de la interacción") %in% solo[[1]]))
  expect_equal(sum(solo[[1]] == "Chi-cuadrado de interacción"), 1)            # el conjunto solo lleva la de cada casilla
  # con el conjunto en columnas no hay prueba global, tampoco en las numéricas
  cm <- cruces_calcular(d, c("num", "trat"), "mr:m", control = "zona")
  expect_false(any(grepl("interacción|ANOVA|Chi", cruces_tabla(cm, todos = "der")[[1]])))
  expect_null(cm$inter$pruebas$num$`mr:m`$sp$global)
  expect_true(any(attr(solo, "inter_celdas") > 0))
  notas <- cruces_notas(cruces_bloque(cu, cruces_todos))
  expect_match(notas, "^Las pruebas|Las pruebas son de interacción")
  expect_no_match(notas, "Prueba de cada variable|difiere")
  expect_null(attr(cruces_tabla(cruces_bloque(cu, "a")), "inter_celdas"))
  h <- as.character(html_table(solo))
  expect_match(h, 'class="daga"'); expect_match(h, "no es igual en todas las categorías de «zona»|categorías de «Zona»")
  expect_s3_class(flextable_caring(solo), "flextable")
  f <- tempfile(fileext = ".xlsx"); on.exit(unlink(f))
  export_cruces_xlsx(cu, f, todos = "izq")
  x <- openxlsx::read.xlsx(f, sheet = 1, colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE)
  expect_true("Chi-cuadrado de interacción" %in% x[[1]])
  expect_true(any(grepl("†", unlist(x[-1]))))
  export_cruces_xlsx(cu, f)                                                    # sin «Todos», nada
  x <- openxlsx::read.xlsx(f, sheet = 1, colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE)
  expect_false(any(grepl("†|interacción", unlist(x))))
})

# --- La interfaz ----------------------------------------------------------------------------------------------------

cc_ctx <- function(d, dir = NULL) list(data = shiny::reactive(d), can_edit = shiny::reactive(TRUE),
                                       proj = if (!is.null(dir)) list(dir = dir, recipe = list()), results_changed = function() NULL)

cc_poner <- function(session, ...) {
  ini <- list(mode = "three", vs = "sx", fs = "sx", cs = "ed", v3 = "ctl", weight = "", nombres = "etiqueta")
  do.call(session$setInputs, utils::modifyList(ini, list(...)))
}

test_that("con una variable a cada lado hay tabla amplia y gráfico, y las opciones de tres variables", {
  d <- cc_datos()
  shiny::testServer(mod_explorar_server, args = list(ctx = cc_ctx(d)), {
    cc_poner(session)
    expect_true(es_cruces()); expect_true(hay_grafico3())
    expect_equal(output$sin_grafico, "no"); expect_equal(output$elegir_cols, "no")
    r <- result()
    expect_null(r$error)
    expect_s3_class(r$plot, "ggplot")
    expect_equal(attr(r$table, "cab_control")$texto, zonas)
    h <- as.character(output$options$html)
    expect_match(h, "Bloque «Todos»"); expect_match(h, "Tipo de gráfico"); expect_match(h, "Qué mostrar en las casillas")
    expect_no_match(h, "Con varias variables a la vez no hay gráfico")
    # 3 bloques × 3 columnas = 9 > 8: en pestañas, una por categoría de control
    h <- as.character(output$table$html)
    for (z in c("norte", "centro", "sur")) expect_match(h, paste0('data-value="', z, '"'), fixed = TRUE)
    expect_no_match(h, 'data-value="__todos__"', fixed = TRUE)
    # con dos categorías en columnas caben los tres bloques en una sola tabla, con tres filas de cabecera
    session$setInputs(cs = "es", v3 = "ctl", fs = "sx")
    h <- as.character(output$table$html)
    expect_no_match(h, "data-value=")
    expect_match(h, 'class="gh bloque" colspan="3">Zona: norte|colspan="3" class="gh bloque">Zona: norte')
    expect_match(h, 'rowspan="3"')
    # «Todos», a la derecha: ya son 4 × 2 = 8, y sigue en una tabla
    session$setInputs(cr_todos = "der")
    expect_equal(utils::tail(attr(result()$table, "cab_control")$texto, 1), "Todos")
    expect_equal(explore_spec()$todos, "der")
    # CSV con «Todos»
    csv <- utils::read.csv(output$dl_csv, check.names = FALSE)
    expect_true(any(startsWith(names(csv), "Todos · ")))
  })
})

test_that("varias variables a un lado: sin gráfico; la numérica de columnas pasa a las filas; el intercambio", {
  d <- cc_datos()
  shiny::testServer(mod_explorar_server, args = list(ctx = cc_ctx(d)), {
    cc_poner(session, fs = c("sx", "mr:medios"), cs = c("ed", "es"))
    expect_true(es_cruces()); expect_false(hay_grafico3())
    expect_equal(output$sin_grafico, "si"); expect_equal(output$elegir_cols, "si")
    expect_null(result()$error); expect_null(result()$plot)
    expect_match(as.character(output$tabla_head$html), "Cruce de 2 variables en filas por 2 variables en columnas, por zona")
    f <- output$dl_xlsx
    expect_true(file.exists(f))
    expect_match(as.character(explain_explore(d, explore_spec(), result())), "variable de control")
    # una numérica en columnas y una categórica en filas: se cambian de sitio en la tabla
    session$setInputs(fs = "sx", cs = "num")
    expect_equal(cr_filas(), "num"); expect_equal(cr_columnas(), "sx")
    expect_equal(explore_spec()$filas, "sx"); expect_equal(explore_spec()$columnas, "num")    # la elección no cambia
    expect_null(result()$error); expect_true(hay_grafico3())
    expect_true(result()$sin_leyenda)                                              # en la caja, sin leyenda
    expect_false(isTRUE(plotly::plotly_build(to_plotly(result()))$x$layout$showlegend))
    expect_match(as.character(explain_explore(d, explore_spec(), result())), "Se cruzan .*num.*\\(filas\\)")
    # la variable de control no puede estar además en las filas
    session$setInputs(fs = "ctl", cs = "ed")
    expect_match(result()$error, "variable de control")
  })
})

test_that("al informe va solo la pestaña visible, y el resultado se vuelve a dibujar", {
  d <- cc_datos()
  dir <- tempfile(); dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  shiny::testServer(mod_explorar_server, args = list(ctx = cc_ctx(d, dir)), {
    cc_poner(session, cr_tab = "sur")
    suppressMessages(session$setInputs(add_table = 1))
    rs <- list_results(dir)
    expect_equal(nrow(as.data.frame(do.call(rbind, lapply(rs, function(x) data.frame(id = x$id))))), 1)
    o <- load_result(dir, rs[[1]]$id)$object
    expect_equal(o$spec$pestana, "sur")
    expect_null(attr(o$table, "cab_control"))                                    # es la tabla de dos variables de «sur»
    expect_match(rs[[1]]$title, "Zona: sur")
    otra <- explore_from_spec(d, o$spec)
    expect_equal(otra$table, o$table)
    expect_null(otra$plot)
    # el gráfico se añade con todos los paneles
    suppressMessages(session$setInputs(add_plot = 1))
    g <- Filter(function(x) x$kind == "grafico", list_results(dir))[[1]]
    expect_null(load_result(dir, g$id)$object$spec$pestana)
    expect_match(g$title, "por zona")
  })
})

test_that("la opción de sumar 0,5 a las casillas vacías en las pruebas de interacción", {
  lleno <- array(c(5, 20, 20, 10, 20, 5, 5, 20), c(2, 2, 2))
  expect_equal(cruces_int_tabla(lleno, TRUE), cruces_int_tabla(lleno))                  # sin ceros, nada cambia
  vacia <- lleno; vacia[1, 1, 1] <- 0
  medio <- vacia; medio[1, 1, 1] <- 0.5
  expect_equal(cruces_int_tabla(vacia, TRUE), cruces_int_tabla(medio))
  # una categoría sin ningún caso se quita, no se rellena
  sobra <- array(0, c(3, 2, 2)); sobra[1:2, , ] <- vacia
  expect_equal(cruces_int_tabla(sobra, TRUE), cruces_int_tabla(vacia, TRUE))
  # desde la receta: otro resultado y la nota lo dice
  d <- cc_inter(40)
  d$resp[d$zona == "a" & d$trat == "x"] <- "sí"                                          # una casilla vacía
  sp <- list(mode = "three", filas = "resp", columnas = "trat", v3 = "zona", todos = "der")
  a <- explore_from_spec(d, sp); b <- explore_from_spec(d, c(sp, list(medio = TRUE)))
  j <- attr(a$table, "cab_control")$desde[3] + 1
  i <- which(a$table[[1]] == "Chi-cuadrado de interacción")
  expect_false(a$table[i, j] == b$table[i, j])
  expect_no_match(a$stats, "sumado 0,5"); expect_match(b$stats, "sumado 0,5 a las casillas vacías")
  expect_match(as.character(explain_explore(d, c(sp, list(medio = TRUE)), b)), "sumado 0,5")
  # los demás bloques no cambian
  expect_equal(a$table[seq_len(j - 2)], b$table[seq_len(j - 2)], ignore_attr = TRUE)
  # y en la pantalla: la casilla solo cuenta en «Tres variables»
  shiny::testServer(mod_explorar_server, args = list(ctx = cc_ctx(d)), {
    cc_poner(session, fs = "resp", cs = "trat", v3 = "zona", cr_todos = "der")
    expect_false(explore_spec()$medio)
    antes <- result()$stats
    session$setInputs(cr_medio = TRUE)
    expect_true(explore_spec()$medio)
    expect_match(result()$stats, "sumado 0,5")
    expect_no_match(antes, "sumado 0,5")
    expect_match(as.character(output$options$html), "Sumar 0,5 a las casillas vacías")
  })
})
