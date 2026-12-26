test_that("datos de ejemplo de evolución temporal", {
  f <- system.file("extdata", "sociologos_clasicos.sav", package = "caring2")
  if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "extdata", "sociologos_clasicos.sav")
  d <- read_any(f)
  expect_equal(nrow(d), 16)
  expect_equal(var_label(d, "nacimiento"), "Año de nacimiento")
  expect_true(is.factor(d$escuela) && "Positivismo" %in% levels(d$escuela))
  expect_false(any(c("USA", "EEUU", "France") %in% levels(d$pais_nacimiento)))
  net <- net_build(d, list(type = "evolucion", name = "nombre", start = "nacimiento", end = "muerte", group = "escuela"))
  expect_s3_class(net, "timeCoin")
})

test_that("ayuda: cada análisis tiene su «¿Cómo se lee?» y la visita guiada sus pasos", {
  for (t in names(net_types)) expect_false(is.null(net_help_ui(t)), info = t)
  for (w in c("inicio", "proyecto")) {
    st <- tour_steps(w)
    expect_gt(length(st), 3)
    expect_true(all(vapply(st, function(x) nzchar(x$sel) && nzchar(x$title) && nzchar(x$text), logical(1))))
  }
})

test_that("«Sobre tus datos» explica cada resultado de Explorar con sus valores", {
  d <- read_any(demo_sav())
  d$pw <- runif(nrow(d), 0.5, 2)
  s <- list(op = "mrset", name = "medios", type = "dicotomias", vars = c("internet", "prensa", "tv"), value = "Sí")
  d <- apply_step(d, s)
  casos <- list(
    list(spec = list(mode = "one", v1 = "educacion"), clave = "% válido"),
    list(spec = list(mode = "one", v1 = "edad", chart = "caja"), clave = "percentil 25"),
    list(spec = list(mode = "two", v1 = "internet", v2 = "educacion", pct = "row"), clave = "horizontales"),
    list(spec = list(mode = "two", v1 = "internet", v2 = "educacion", weight = "pw"), clave = "Rao-Scott"),
    list(spec = list(mode = "two", v1 = "edad", v2 = "genero"), clave = "η²"),
    list(spec = list(mode = "two", v1 = "edad", v2 = "ingresos"), clave = "Spearman"),
    list(spec = list(mode = "one", v1 = "mr:medios"), clave = "% de respuestas"),
    list(spec = list(mode = "two", v1 = "mr:medios", v2 = "genero"), clave = "asteriscos"),
    list(spec = list(mode = "three", v1 = "internet", v2 = "educacion", v3 = "genero"), clave = "variable de control"))
  for (k in casos) {
    r <- explore_from_spec(d, k$spec)
    h <- as.character(explain_explore(d, k$spec, r))
    expect_match(h, k$clave, fixed = TRUE, info = paste(unlist(k$spec), collapse = " "))
    expect_match(h, "Qué se analiza", info = paste(unlist(k$spec), collapse = " "))
  }
  # los valores son los del resultado
  r <- explore_from_spec(d, list(mode = "two", v1 = "internet", v2 = "educacion"))
  expect_match(as.character(explain_explore(d, list(mode = "two", v1 = "internet", v2 = "educacion"), r)), fmt_num(r$test$v), fixed = TRUE)
})

test_that("«Sobre tus datos» explica cada tipo de red: papeles de las variables, nodos y enlaces", {
  d <- read_any(demo_sav())
  redes <- list(
    list(spec = list(type = "coincidencias", vars = c("genero", "educacion", "internet"), community = "louvain"), clave = c("tamaño", "más de lo esperado", "comunidades")),
    list(spec = list(type = "correlaciones", vars = c("edad", "ingresos", "ideologia")), clave = c("correlacionadas", "grosor")),
    list(spec = list(type = "factorial", ftype = "mca", vars = c("genero", "educacion", "internet"), passive = "edad", nclusters = "3"), clave = c("activas", "pasivas", "conglomerado")),
    list(spec = list(type = "loglineal", vars = c("genero", "educacion", "internet")), clave = c("log-lineal", "estimación")),
    list(spec = list(type = "regresion", dep = "internet", vars = c("genero", "edad")), clave = c("dependiente", "independientes")),
    list(spec = list(type = "trayectorias", model = "conf =~ confianza_ciencia + satisfaccion + ideologia\nconf ~ edad"), clave = c("latentes", "CFI", "dependientes")))
  for (k in redes) {
    net <- suppressWarnings(suppressMessages(net_build(d, k$spec)))
    h <- as.character(explain_network(d, k$spec, net))
    for (cl in k$clave) expect_match(h, cl, fixed = TRUE, info = paste(k$spec$type, cl))
  }
  e <- new.env(); utils::data("sociologists", package = "netCoin", envir = e)
  sp <- list(type = "evolucion", name = "name", start = "birth", end = "death", group = "school")
  expect_match(as.character(explain_network(e$sociologists, sp, net_build(e$sociologists, sp))), "periodo")
})

test_that("«Sobre tus datos» explica la tabla conjunta y la tabla amplia de dos variables", {
  d <- read_any(demo_sav())
  d$pw <- runif(nrow(d), 0.5, 2)
  d <- apply_step(d, list(op = "mrset", name = "medios", type = "dicotomias", vars = c("internet", "prensa", "tv"), value = "Sí"))
  explica <- function(sp) as.character(explain_explore(d, sp, explore_from_spec(d, sp)))
  # conjunta: nombra todas las variables y solo cuenta lo que la tabla lleva
  conj <- list(mode = "one", v1 = "educacion", vars = c("educacion", "edad", "mr:medios"), totales = TRUE)
  h <- explica(conj)
  for (x in c("educacion", "edad", "medios", "cada una por separado", "categóricas", "numérica", "respuesta múltiple",
              "La fila <strong>Total</strong>", "no lleva pruebas de relación")) expect_match(h, x, fixed = TRUE, info = x)
  h <- explica(list(mode = "one", v1 = "educacion", vars = c("educacion", "internet")))
  expect_no_match(h, "numérica|respuesta múltiple|La fila <strong>Total")
  # amplia: las variables de cada lado y las pruebas que están en la tabla
  amplia <- list(mode = "two", v1 = "internet", v2 = "genero", filas = c("internet", "edad"), columnas = c("genero", "educacion"))
  h <- explica(amplia)
  for (x in c("En las filas", "En las columnas", "educacion", "verticales", "Chi-cuadrado (χ²)", "F (ANOVA)",
              "V de Cramér", "Eta", "asteriscos")) expect_match(h, x, fixed = TRUE, info = x)
  h <- explica(c(amplia, list(estadistico = "pct_row", simbolos = character())))
  expect_match(h, "horizontales"); expect_match(h, "cursiva")
  expect_match(h, "se ven en los porcentajes verticales")
  expect_no_match(h, "Chi-cuadrado (χ²)", fixed = TRUE)
  h <- explica(c(amplia, list(mostrar = character(), asteriscos = "no")))
  expect_match(h, "la tabla no lleva pruebas")
  # ponderación: la tabla amplia se puede ver sin ponderar
  expect_match(explica(c(amplia, list(weight = "pw"))), "Rao-Scott")
  h <- explica(c(amplia, list(weight = "pw", ponderado = FALSE)))
  expect_match(h, "sin ponderar"); expect_no_match(h, "Rao-Scott|están ponderados")
})

test_that("«Sobre tus datos» está también en las tablas sin gráfico", {
  d <- read_any(demo_sav())
  visto <- NULL
  testthat::local_mocked_bindings(about_modal = function(contenido) visto <<- as.character(contenido))
  expect_match(as.character(mod_explorar_ui("x")), 'id="x-about_tabla"', fixed = TRUE)
  ctx <- list(data = shiny::reactive(d), can_edit = shiny::reactive(TRUE), proj = NULL, results_changed = function() NULL)
  shiny::testServer(mod_explorar_server, args = list(ctx = ctx), {
    session$setInputs(mode = "one", vs = c("educacion", "edad"), weight = "", nombres = "etiqueta")
    expect_equal(output$sin_grafico, "si")
    session$setInputs(about_tabla = 1)
    expect_match(visto, "cada una por separado")
  })
})

test_that("«Sobre tus datos» de tres variables explica cada estadístico y lo que sale en cada categoría", {
  d <- read_any(demo_sav())
  explica <- function(sp) as.character(explain_explore(d, sp, explore_from_spec(d, sp)))
  sp <- list(mode = "three", filas = "internet", columnas = "educacion", v3 = "genero")
  r <- explore_from_spec(d, sp)
  h <- explica(sp)
  for (x in c("solo con los casos de una categoría", "Chi-cuadrado (χ²)", "<strong>Sig.</strong>", "V de Cramér", "asteriscos",
              "dentro de su bloque", "En tus datos", "no basta", "muestra el bloque")) expect_match(h, x, fixed = TRUE, info = x)
  # los valores son los de cada categoría, y sin el bloque «Todos» no hay prueba de interacción
  for (g in r$cubo$grupos) expect_match(h, fmt_num(g$filas[[1]]$cruces[[1]]$prueba_sp$v), fixed = TRUE)
  expect_no_match(h, "Chi-cuadrado de interacción|Resultado: ")
  # con «Todos»: las filas de interacción y su valor
  h <- explica(c(sp, list(todos = "der")))
  inter <- r$cubo$inter$pruebas$internet$educacion$sp$global
  for (x in c("Chi-cuadrado de interacción", "Sig. de la interacción", fmt_num(inter$statistic))) expect_match(h, x, fixed = TRUE, info = x)
  expect_no_match(h, "no basta")
  # numérica en filas: F y Eta
  h <- explica(list(mode = "three", filas = "edad", columnas = "genero", v3 = "internet", todos = "der"))
  for (x in c("F (ANOVA)", "Eta", "F de interacción")) expect_match(h, x, fixed = TRUE, info = x)
  expect_no_match(h, "Chi-cuadrado|V de Cramér")
  # varias variables: se explica cada prueba, sin desglosar valores; en % horizontales no hay filas de prueba
  varias <- list(mode = "three", filas = c("internet", "edad"), columnas = c("genero", "educacion"), v3 = "habitat")
  h <- explica(varias)
  expect_match(h, "Chi-cuadrado (χ²)", fixed = TRUE); expect_no_match(h, "En tus datos")
  h <- explica(c(varias, list(pct = "row")))
  expect_match(h, "se ven en los porcentajes verticales"); expect_no_match(h, "Chi-cuadrado (χ²)", fixed = TRUE)
})
