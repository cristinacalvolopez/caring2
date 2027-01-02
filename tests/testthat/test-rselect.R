# rselect() en las fórmulas de «Nueva variable»: selección al azar

test_that("rselect marca la proporción o el número de casos pedidos, siempre igual con la misma semilla", {
  cuenta <- function(x) as.vector(table(x))
  expect_equal(levels(rselect(0.5, casos = 10)), c("Seleccionados", "Omitidos"))
  expect_equal(cuenta(rselect(0.5, casos = 200)), c(100L, 100L))
  expect_equal(cuenta(rselect(0.1, casos = 200)), c(20L, 180L))
  expect_equal(cuenta(rselect(30, casos = 200)), c(30L, 170L))
  expect_equal(cuenta(rselect(1, casos = 5)), c(1L, 4L))
  expect_equal(cuenta(rselect(5, casos = 5)), c(5L, 0L))
  expect_identical(rselect(0.5, casos = 100), rselect(0.5, casos = 100))
  expect_false(identical(rselect(0.5, casos = 100), rselect(0.5, 7, casos = 100)))
  for (x in list(0, -1, 2.5, NA, c(1, 2), "a")) expect_error(rselect(x, casos = 10), "En rselect")
  expect_error(rselect(11, casos = 10), "más casos")
})

test_that("rselect no altera el azar de la sesión", {
  set.seed(1); a <- runif(3)
  set.seed(1); rselect(0.5, casos = 50); b <- runif(3)
  expect_identical(a, b)
})

test_that("rselect en una variable nueva: categorías fijadas en el paso y el mismo resultado en el script de R", {
  d <- data.frame(edad = 18:77)
  paso <- list(op = "compute", to = "sel", expr = "rselect(20)", label = "Submuestra", niveles = c("Selected", "Omitted"))
  r <- apply_step(d, paso)
  expect_equal(levels(r$sel), c("Selected", "Omitted"))        # las del paso, no las del idioma de ahora
  expect_equal(sum(r$sel == "Selected"), 20L)
  expect_identical(attr(r$sel, "label"), "Submuestra")
  env <- new.env(parent = baseenv()); env$datos <- d
  eval(parse(text = paste(step_code(paso), collapse = "\n"), encoding = "UTF-8"), env)
  expect_identical(as.character(env$datos$sel), as.character(r$sel))
  expect_identical(levels(env$datos$sel), levels(r$sel))
  # sin categorías guardadas (p. ej., una fórmula cambiada desde el historial), las del idioma de la sesión
  expect_equal(levels(eval_safe("rselect(0.5)", d)), c("Seleccionados", "Omitidos"))
  withr::local_options(caring2.idioma = "en")
  expect_equal(levels(eval_safe("rselect(0.5)", d)), c("Selected", "Omitted"))
})

test_that("la ayuda de «Nueva variable» pone el ejemplo de rselect; la de los filtros, no", {
  expect_match(as.character(formula_help(nueva = TRUE)), "rselect(0.5)", fixed = TRUE)
  expect_false(grepl("rselect", as.character(formula_help()), fixed = TRUE))
})
