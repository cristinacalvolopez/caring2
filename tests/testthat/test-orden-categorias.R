# Explorar: orden de las categorías por frecuencia (opción de vista, reversible)

od_datos <- function() {
  # a: 5 casos, b: 2, c: 8  → por frecuencia: c, a, b
  # g: x 6, y 9 (sin ordenar: queda y, x)
  d <- data.frame(
    f = factor(rep(c("a", "b", "c"), c(5, 2, 8)), levels = c("a", "b", "c")),
    g = factor(rep(c("x", "y"), c(6, 9)), levels = c("x", "y")),
    o = factor(rep(c("bajo", "medio", "alto"), c(6, 2, 7)), levels = c("bajo", "medio", "alto"), ordered = TRUE),
    n = seq_len(15), p = rep(c(1, 3), length.out = 15))
  attr(d$f, "label") <- "Pregunta F"
  d
}

test_that("reordenar_categorias ordena por frecuencia y es reversible", {
  d <- od_datos()
  expect_identical(reordenar_categorias(d, "f", NULL, "original"), d)       # sin cambios
  r <- reordenar_categorias(d, "f", NULL, "desc")
  expect_equal(levels(r$f), c("c", "a", "b"))
  expect_equal(as.character(r$f), as.character(d$f))                         # los datos no cambian
  expect_equal(attr(r$f, "label"), "Pregunta F")                             # conserva la etiqueta
  expect_equal(levels(reordenar_categorias(d, "f", NULL, "asc")$f), c("b", "a", "c"))
  # las ordinales y las numéricas no se tocan
  r <- reordenar_categorias(d, c("o", "n"), NULL, "desc")
  expect_identical(r$o, d$o); expect_identical(r$n, d$n)
  # empates: se mantiene el orden de partida
  e <- data.frame(f = factor(c("p", "q", "r", "q", "p"), levels = c("r", "q", "p")))
  expect_equal(levels(reordenar_categorias(e, "f", NULL, "desc")$f), c("q", "p", "r"))
  # con pesos cuenta el peso, no los casos
  d$w <- ifelse(d$f == "b", 10, 1)
  expect_equal(levels(reordenar_categorias(d, "f", "w", "desc")$f), c("b", "c", "a"))
  # variables que no existen o conjuntos (mr:…) se ignoran
  expect_identical(reordenar_categorias(d, c("mr:x", "no_existe"), NULL, "desc"), d)
})

test_that("una variable: tabla y gráfico siguen el orden elegido", {
  d <- od_datos()
  orig <- explore_from_spec(d, list(mode = "one", v1 = "f"))
  expect_equal(orig$table[[1]][1:3], c("a", "b", "c"))                       # por defecto, como antes
  expect_equal(explore_from_spec(d, list(mode = "one", v1 = "f", orden = "original"))$table, orig$table)
  des <- explore_from_spec(d, list(mode = "one", v1 = "f", orden = "desc"))
  expect_equal(des$table[[1]][1:3], c("c", "a", "b"))
  expect_equal(des$table$n[1:3], c(8, 5, 2))
  expect_equal(tail(des$table[[1]], 1), "Total")                             # el total sigue al final
  expect_equal(levels(des$pd$cat), c("c", "a", "b"))
  expect_equal(explore_from_spec(d, list(mode = "one", v1 = "f", orden = "asc"))$table[[1]][1:3], c("b", "a", "c"))
  # volver a «original» devuelve exactamente la tabla de partida
  expect_equal(explore_from_spec(d, list(mode = "one", v1 = "f", orden = "original"))$table, orig$table)
  # la ordinal conserva su escala aunque se pida frecuencia
  expect_equal(explore_from_spec(d, list(mode = "one", v1 = "o", orden = "desc"))$table[[1]][1:3], c("bajo", "medio", "alto"))
  # los gráficos de todos los tipos se dibujan
  for (ch in chart_choices("cat")) {
    r <- explore_from_spec(d, list(mode = "one", v1 = "f", orden = "desc", chart = ch))
    expect_s3_class(plotly::plotly_build(to_plotly(r)), "plotly")
  }
})

test_that("dos y tres variables: filas, columnas y capas por frecuencia", {
  d <- od_datos()
  r <- explore_from_spec(d, list(mode = "two", v1 = "f", v2 = "g", orden = "desc"))
  expect_equal(r$table[[1]][1:3], c("c", "a", "b"))                          # filas
  expect_equal(names(r$table)[2:3], c("y", "x"))                             # columnas
  expect_equal(levels(r$pd$a), c("c", "a", "b")); expect_equal(levels(r$pd$b), c("y", "x"))
  r0 <- explore_from_spec(d, list(mode = "two", v1 = "f", v2 = "g"))
  expect_equal(r0$table[[1]][1:3], c("a", "b", "c"))
  # los mismos números, solo cambia el orden
  expect_equal(sort(r$test$statistic), sort(r0$test$statistic))
  # numérica según categórica: los grupos van por frecuencia
  m <- explore_from_spec(d, list(mode = "two", v1 = "n", v2 = "f", orden = "desc"))
  expect_equal(m$table[[1]], c("c", "a", "b"))
  m <- explore_from_spec(d, list(mode = "two", v1 = "f", v2 = "n", orden = "asc"))
  expect_equal(m$table[[1]], c("b", "a", "c"))
  # tres variables: también la variable de control
  d$h <- factor(rep(c("u", "v", "w"), c(2, 9, 4)), levels = c("u", "v", "w"))
  t3 <- explore_from_spec(d, list(mode = "three", v1 = "f", v2 = "g", v3 = "h", orden = "desc"))
  expect_equal(unique(t3$table[[1]][nzchar(t3$table[[1]])])[1], "v")
  expect_equal(unique(t3$table[[1]][nzchar(t3$table[[1]])]), c("v", "w", "u"))
  expect_s3_class(plotly::plotly_build(to_plotly(t3)), "plotly")
})

test_that("respuesta múltiple: las opciones van por casos que las marcan", {
  d <- data.frame(a = factor(rep(c("No", "Sí"), c(10, 5)), levels = c("No", "Sí")),
                  b = factor(rep(c("No", "Sí"), c(4, 11)), levels = c("No", "Sí")),
                  c = factor(rep(c("No", "Sí"), c(7, 8)), levels = c("No", "Sí")),
                  a2 = factor(rep(c("No", "Sí"), c(3, 12)), levels = c("No", "Sí")),
                  b2 = factor(rep(c("No", "Sí"), c(9, 6)), levels = c("No", "Sí")),
                  g = factor(rep(c("x", "y"), c(5, 10)), levels = c("x", "y")), n = seq_len(15))
  d <- apply_recipe(d, list(
    list(op = "mrset", name = "m1", type = "dicotomias", vars = c("a", "b", "c"), value = "Sí"),
    list(op = "mrset", name = "m2", type = "dicotomias", vars = c("a2", "b2"), value = "Sí")))
  opc <- function(r) tolower(sub(" \\*+$", "", r$table[[1]]))      # los nombres salen humanizados (A, B…)
  expect_equal(opc(explore_from_spec(d, list(mode = "one", v1 = "mr:m1")))[1:3], c("a", "b", "c"))
  r <- explore_from_spec(d, list(mode = "one", v1 = "mr:m1", orden = "desc"))
  expect_equal(opc(r)[1:3], c("b", "c", "a")); expect_equal(tolower(levels(r$pd$cat)), c("b", "c", "a"))
  expect_equal(tail(r$table[[1]], 1), "Total")
  expect_equal(opc(explore_from_spec(d, list(mode = "one", v1 = "mr:m1", orden = "asc")))[1:3], c("a", "c", "b"))
  # cruzado con categórica (opciones en filas, grupos en columnas), con numérica y con otro conjunto
  r <- explore_from_spec(d, list(mode = "two", v1 = "mr:m1", v2 = "g", orden = "desc"))
  expect_equal(opc(r)[1:3], c("b", "c", "a")); expect_equal(names(r$table)[2:3], c("y", "x"))
  r <- explore_from_spec(d, list(mode = "two", v1 = "n", v2 = "mr:m1", orden = "desc"))
  expect_equal(opc(r)[1:3], c("b", "c", "a"))
  r <- explore_from_spec(d, list(mode = "two", v1 = "mr:m1", v2 = "mr:m2", orden = "desc"))
  expect_equal(opc(r)[1:3], c("b", "c", "a")); expect_equal(names(r$table)[2:3], c("a2", "b2"))
  for (sp in list(list(v1 = "mr:m1"), list(v1 = "mr:m1", v2 = "g"), list(v1 = "mr:m1", v2 = "mr:m2"), list(v1 = "n", v2 = "mr:m1"))) {
    x <- explore_from_spec(d, c(list(mode = if (is.null(sp$v2)) "one" else "two", orden = "desc"), sp))
    expect_s3_class(plotly::plotly_build(to_plotly(x)), "plotly")
  }
})

test_that("NS/NC, Otros y similares van al final, y es opcional", {
  # reconocimiento por el nombre
  si <- c("NS/NC", "Ns/Nr", "N.S./N.C.", "No sabe", "No contesta", "No sabe / No contesta", "No sabe/No contesta",
          "No responde", "No procede", "Otros", "otra", "Otros (especificar)", "Otro partido", "Sin respuesta", "Resto", "NS", "NC")
  no <- c("Sí", "No", "Nunca", "Norte", "Nosotros", "Ninguno", "Otoño", "Oto", "Casi nunca", "Sabe leer", "Nsa")
  expect_true(all(es_residual(si)))
  expect_false(any(es_residual(no)))
  # las posiciones: el residual al final aunque sea el más frecuente
  expect_equal(orden_pos(c(1, 9, 5), "desc", c("a", "NS/NC", "b"), TRUE), c(3, 1, 2))
  expect_equal(orden_pos(c(1, 9, 5), "desc", c("a", "NS/NC", "b"), FALSE), c(2, 3, 1))
  expect_equal(orden_pos(c(1, 9, 5), "asc", c("a", "NS/NC", "b"), TRUE), c(1, 3, 2))
  # en una variable
  d <- data.frame(f = factor(rep(c("Sí", "NS/NC", "No", "Otros"), c(3, 9, 5, 7)), levels = c("Sí", "NS/NC", "No", "Otros")))
  tf <- function(sp) explore_from_spec(d, c(list(mode = "one", v1 = "f"), sp))$table[[1]][1:4]
  expect_equal(tf(list(orden = "desc")), c("No", "Sí", "NS/NC", "Otros"))                     # por defecto, al final
  expect_equal(tf(list(orden = "desc", finales = TRUE)), c("No", "Sí", "NS/NC", "Otros"))   # y entre ellas, por frecuencia
  expect_equal(tf(list(orden = "desc", finales = FALSE)), c("NS/NC", "Otros", "No", "Sí"))
  expect_equal(tf(list(orden = "asc")), c("Sí", "No", "Otros", "NS/NC"))
  expect_equal(tf(list(orden = "original", finales = TRUE)), c("Sí", "NS/NC", "No", "Otros"))  # sin ordenar no hace nada
  # en un cruce y en un conjunto de respuesta múltiple
  d$g <- factor(rep(c("x", "y"), length.out = nrow(d)))
  r <- explore_from_spec(d, list(mode = "two", v1 = "f", v2 = "g", orden = "desc"))
  expect_equal(r$table[[1]][1:4], c("No", "Sí", "NS/NC", "Otros"))
  m <- data.frame(a = factor(rep(c("No", "Sí"), c(3, 12))), b = factor(rep(c("No", "Sí"), c(6, 9))),
                  c = factor(rep(c("No", "Sí"), c(11, 4))))
  names(m) <- c("ns_nc", "tv", "otros")
  attr(m$ns_nc, "label") <- "NS/NC"; attr(m$tv, "label") <- "Televisión"; attr(m$otros, "label") <- "Otros"
  m <- apply_recipe(m, list(list(op = "mrset", name = "med", type = "dicotomias", vars = c("ns_nc", "tv", "otros"), value = "Sí")))
  opc <- function(sp) tolower(sub(" \\*+$", "", explore_from_spec(m, c(list(mode = "one", v1 = "mr:med"), sp))$table[[1]][1:3]))
  expect_equal(opc(list(orden = "desc")), c("televisión", "ns/nc", "otros"))
  expect_equal(opc(list(orden = "desc", finales = FALSE)), c("ns/nc", "televisión", "otros"))
})

test_that("la casilla de «dejar al final» sale al ordenar y se guarda en la receta", {
  d <- data.frame(f = factor(rep(c("a", "NS/NC", "b"), c(3, 9, 5))), n = 1:17)
  ctx <- list(data = shiny::reactive(d), can_edit = shiny::reactive(TRUE), proj = NULL)
  shiny::testServer(mod_explorar_server, args = list(ctx = ctx), {
    session$setInputs(mode = "one", v1 = "f", v2 = "f", v3 = "f", weight = "", vgroup = "", orden = "desc")
    expect_match(as.character(output$options$html), "Dejar al final")
    expect_true(explore_spec()$finales)
    expect_equal(result()$table[[1]][1:3], c("b", "a", "NS/NC"))
    session$setInputs(finales = FALSE)
    expect_false(explore_spec()$finales)
    expect_equal(result()$table[[1]][1:3], c("NS/NC", "b", "a"))
    expect_match(as.character(explain_explore(d, explore_spec(), result())), "de más a menos")
    expect_no_match(as.character(explain_explore(d, explore_spec(), result())), "van al final")
    session$setInputs(finales = TRUE)
    expect_match(as.character(explain_explore(d, explore_spec(), result())), "van al final")
  })
})

test_that("las ordinales solo se reordenan si se pide", {
  d <- od_datos()                                   # o: bajo 6, medio 2, alto 7
  # por defecto conservan la escala; con `ordinales` pasan a ir por frecuencia y siguen siendo ordinales
  expect_equal(levels(reordenar_categorias(d, "o", NULL, "desc")$o), c("bajo", "medio", "alto"))
  r <- reordenar_categorias(d, "o", NULL, "desc", ordinales = TRUE)
  expect_equal(levels(r$o), c("alto", "bajo", "medio")); expect_true(is.ordered(r$o))
  expect_equal(as.character(r$o), as.character(d$o))
  expect_equal(levels(reordenar_categorias(d, "o", NULL, "asc", ordinales = TRUE)$o), c("medio", "bajo", "alto"))
  # desde la receta del resultado
  tb <- function(sp) explore_from_spec(d, c(list(mode = "one", v1 = "o"), sp))$table[[1]][1:3]
  expect_equal(tb(list(orden = "desc")), c("bajo", "medio", "alto"))
  expect_equal(tb(list(orden = "desc", ordinales = FALSE)), c("bajo", "medio", "alto"))
  expect_equal(tb(list(orden = "desc", ordinales = TRUE)), c("alto", "bajo", "medio"))
  expect_equal(tb(list(orden = "original", ordinales = TRUE)), c("bajo", "medio", "alto"))     # sin ordenar, nada
  # en un cruce la casilla afecta solo a las ordinales; la otra variable se ordena igual
  r <- explore_from_spec(d, list(mode = "two", v1 = "o", v2 = "f", orden = "desc"))
  expect_equal(r$table[[1]][1:3], c("bajo", "medio", "alto")); expect_equal(names(r$table)[2:4], c("c", "a", "b"))
  r <- explore_from_spec(d, list(mode = "two", v1 = "o", v2 = "f", orden = "desc", ordinales = TRUE))
  expect_equal(r$table[[1]][1:3], c("alto", "bajo", "medio")); expect_equal(names(r$table)[2:4], c("c", "a", "b"))
  # el gráfico se dibuja
  x <- explore_from_spec(d, list(mode = "one", v1 = "o", orden = "desc", ordinales = TRUE))
  expect_s3_class(plotly::plotly_build(to_plotly(x)), "plotly")
  # «Sobre tus datos» lo cuenta
  sp <- list(mode = "one", v1 = "o", orden = "desc", ordinales = TRUE)
  expect_match(as.character(explain_explore(d, sp, explore_from_spec(d, sp))), "también se han ordenado las variables ordinales", ignore.case = TRUE)
  sp$ordinales <- FALSE
  expect_match(as.character(explain_explore(d, sp, explore_from_spec(d, sp))), "conservan el orden de su escala")
})

test_that("la casilla de ordinales solo sale cuando hay una ordinal elegida", {
  d <- od_datos()
  ctx <- list(data = shiny::reactive(d), can_edit = shiny::reactive(TRUE), proj = NULL)
  shiny::testServer(mod_explorar_server, args = list(ctx = ctx), {
    session$setInputs(mode = "one", v1 = "f", v2 = "g", v3 = "g", weight = "", vgroup = "", orden = "desc")
    expect_no_match(as.character(output$options$html), "Incluir también las variables ordinales")
    expect_false(explore_spec()$ordinales)
    session$setInputs(v1 = "o")
    expect_match(as.character(output$options$html), "Incluir también las variables ordinales")
    expect_equal(result()$table[[1]][1:3], c("bajo", "medio", "alto"))
    session$setInputs(ordinales = TRUE)
    expect_true(explore_spec()$ordinales)
    expect_equal(result()$table[[1]][1:3], c("alto", "bajo", "medio"))
    session$setInputs(ordinales = FALSE)                                    # reversible
    expect_equal(result()$table[[1]][1:3], c("bajo", "medio", "alto"))
    # en dos variables sale si cualquiera de las dos es ordinal
    session$setInputs(mode = "two", v1 = "f", v2 = "o")
    expect_match(as.character(output$options$html), "Incluir también las variables ordinales")
    session$setInputs(v2 = "g")
    expect_no_match(as.character(output$options$html), "Incluir también las variables ordinales")
  })
})

test_that("«Sobre tus datos» menciona el orden y el resultado guardado antes sigue funcionando", {
  d <- od_datos()
  sp <- list(mode = "one", v1 = "f", orden = "desc")
  h <- as.character(explain_explore(d, sp, explore_from_spec(d, sp)))
  expect_match(h, "de más a menos")
  sp0 <- list(mode = "one", v1 = "f")                                         # receta sin «orden»
  expect_no_match(as.character(explain_explore(d, sp0, explore_from_spec(d, sp0))), "ordenadas")
  expect_equal(unname(orden_choices), c("original", "desc", "asc"))
})
