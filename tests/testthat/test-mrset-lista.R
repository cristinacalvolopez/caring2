# Los conjuntos de respuesta múltiple en la lista de variables de Datos (filas «m.»)

ml_datos <- function() {
  si_no <- function(n_si, n = 20) factor(rep(c("Sí", "No"), c(n_si, n - n_si)), levels = c("Sí", "No"))
  d <- data.frame(sexo = factor(rep(c("H", "M"), 10)), tv = si_no(12), radio = si_no(5), prensa = si_no(9),
                  edad = seq(20, 58, length.out = 20))
  d$prensa[1:4] <- NA; d$tv[1:4] <- NA; d$radio[1:4] <- NA            # 4 casos sin respuesta a ningún medio
  attr(d$tv, "label") <- "Televisión"; attr(d$radio, "label") <- "Radio"; attr(d$prensa, "label") <- "Prensa"
  apply_recipe(d, list(list(op = "mrset", name = "medios", label = "Medios que usa", type = "dicotomias",
                            vars = c("tv", "radio", "prensa"), value = "Sí")))
}

test_that("vars_rows intercala los conjuntos con el prefijo m. antes de su primera variable", {
  d <- ml_datos()
  vi <- vars_rows(d)
  expect_equal(vi$nombre, c("sexo", "m.medios", "tv", "radio", "prensa", "edad"))
  expect_equal(vi$clave, c("sexo", "mr:medios", "tv", "radio", "prensa", "edad"))
  expect_equal(vi$es_mr, c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE))
  f <- vi[vi$es_mr, ]
  expect_equal(f$etiqueta, "Medios que usa")
  expect_equal(f$tipo, "múltiple")
  expect_equal(f$valores, "3 opciones")
  expect_equal(f$perdidos, 4 / 20)                          # casos sin respuesta a ninguna opción
  # las variables no cambian respecto de antes
  expect_equal(vi[!vi$es_mr, c("nombre", "etiqueta", "tipo", "valores", "perdidos")], var_info(d), ignore_attr = TRUE)
  # sin conjuntos, la lista es la de siempre
  d0 <- apply_recipe(d, list(list(op = "mrset_drop", name = "medios")))
  expect_equal(vars_rows(d0)$nombre, names(d0))
  expect_false(any(vars_rows(d0)$es_mr))
})

test_that("la posición sigue el orden de los datos y se respeta al reordenar", {
  d <- ml_datos()
  d2 <- apply_recipe(d, list(list(op = "order", vars = c("edad", "prensa", "radio", "tv", "sexo"))))
  expect_equal(vars_rows(d2)$nombre, c("edad", "m.medios", "prensa", "radio", "tv", "sexo"))
  # dos conjuntos, uno en medio de las variables del otro
  d3 <- apply_recipe(d, list(list(op = "mrset", name = "otro", type = "dicotomias", vars = c("radio", "prensa"), value = "Sí")))
  nm <- vars_rows(d3)$nombre
  expect_equal(nm, c("sexo", "m.medios", "tv", "m.otro", "radio", "prensa", "edad"))
})

test_that("grupos y variables ocultas también cuentan para el conjunto", {
  d <- ml_datos()
  d <- apply_recipe(d, list(list(op = "vgroups", groups = list(list(name = "Medios", vars = c("tv", "radio", "prensa")),
                                                                list(name = "Parcial", vars = c("tv", "radio"))))))
  vi <- vars_rows(d)
  expect_equal(vi$grupos[vi$es_mr], "Medios")               # solo está en el grupo que contiene todas sus variables
  expect_equal(vi$grupos[vi$nombre == "tv"], "Medios, Parcial")
  expect_false(any(vi$oculta))
  d <- apply_recipe(d, list(list(op = "hidden", vars = c("tv", "radio", "prensa"))))
  expect_false(vars_rows(d)$oculta[vars_rows(d)$es_mr])     # ocultar sus variables no oculta el conjunto
  d <- apply_recipe(d, list(list(op = "mrset_hide", name = "medios", hidden = TRUE)))
  expect_true(vars_rows(d)$oculta[vars_rows(d)$es_mr])      # el conjunto se oculta por sí mismo (ver test-mrset-ocultar.R)
})

test_that("una variable llamada como un conjunto no se confunde con él", {
  d <- ml_datos()
  d$m.medios <- d$edad                                       # variable real con el mismo texto que la fila del conjunto
  vi <- vars_rows(d)
  expect_equal(sum(vi$nombre == "m.medios"), 2)
  expect_equal(sort(vi$clave[vi$nombre == "m.medios"]), c("m.medios", "mr:medios"))     # claves distintas
  expect_equal(vi$es_mr[vi$clave == "mr:medios"], TRUE); expect_equal(vi$es_mr[vi$clave == "m.medios"], FALSE)
})

test_that("pulsar un conjunto abre su edición; pulsar una variable, no", {
  d0 <- ml_datos()
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE),
              add_step = function(step) { proj$recipe <- c(proj$recipe, list(step)); TRUE },
              upsert_step = function(step, same = NULL) { proj$recipe <- c(proj$recipe, list(step)); TRUE },
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    session$setInputs(pick = "tv")
    expect_null(ed$name)                                     # una variable no abre la edición del conjunto
    expect_equal(sel(), "tv")                                # y sí el editor de variables
    session$setInputs(pick = "mr:medios")
    expect_equal(ed$name, "medios")
    expect_equal(ed$order, c("Televisión", "Radio", "Prensa"))
    expect_equal(sel(), "tv")                                # el editor de variables sigue como estaba
    # la tabla se dibuja con la fila del conjunto
    expect_match(paste(as.character(output$vars), collapse = ""), "m.medios", fixed = TRUE)
  })
})
