# El botón «Analizar»: solo se activa cuando están los argumentos obligatorios del análisis.

test_that("cada análisis dice lo que le falta y calla cuando está todo", {
  d <- read_any(demo_sav())
  cats <- categorical_vars(d)[1:3]; nums <- numeric_vars(d)[1:2]
  falta <- function(tipo, ...) falta_para_analizar(d, tipo, list(...))

  for (tipo in c("factorial", "coincidencias", "loglineal")) {
    expect_match(falta(tipo, vars = cats[1]), "al menos 2")
    expect_null(falta(tipo, vars = cats[1:2]))
  }
  expect_null(falta("factorial", vars = nums))
  expect_null(falta("factorial", vars = c(cats[1], nums[1])))       # de los dos tipos (datos mixtos)
  # las que quedan elegidas de otro análisis no cuentan
  expect_match(falta("correlaciones", vars = cats), "al menos 2")
  expect_null(falta("correlaciones", vars = nums))

  expect_match(falta("arbol"), "con qué variables")
  expect_match(falta("arbol", a_dep = "", vars = cats), "quieres explicar\\.")
  expect_match(falta("arbol", a_dep = cats[1], vars = cats[1]), "explicativa")
  expect_null(falta("arbol", a_dep = cats[1], vars = cats[2]))
  expect_match(falta("regresion", vars = nums), "quieres explicar\\.")
  expect_match(falta("regresion", dep = nums[1], vars = nums[1]), "explicativa")
  expect_null(falta("regresion", dep = nums[1], vars = nums[2]))

  expect_match(falta("trayectorias"), "modelo")
  expect_match(falta("trayectorias", model = "\n  # solo un comentario\n"), "modelo")
  expect_null(falta("trayectorias", model = "y ~ x"))

  expect_match(falta("evolucion", t_name = "a", t_start = "b"), "fin")
  expect_null(falta("evolucion", t_name = "a", t_start = "b", t_end = "c"))

  expect_match(falta("multiple"), "respuesta múltiple")
})

test_that("el botón sale apagado, con lo que falta, y se enciende al completarlo", {
  d <- read_any(demo_sav())
  ctx <- list(data = shiny::reactive(d), proj = shiny::reactiveValues(recipe = list(), original = d, dir = tempdir()),
              state = shiny::reactiveValues(redes_preset = NULL), can_edit = shiny::reactive(TRUE),
              results_changed = function() NULL)
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    session$setInputs(type = "coincidencias")
    html <- as.character(output$go_ui$html)
    expect_match(html, "disabled")
    expect_match(html, "Falta: elegir al menos 2 variables.", fixed = TRUE)
    session$setInputs(vars = categorical_vars(d)[1:2])
    html <- as.character(output$go_ui$html)
    expect_no_match(html, "disabled")
    expect_no_match(html, "Falta")
    expect_match(html, "Analizar")
  })
})
