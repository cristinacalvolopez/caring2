# ntiles() en las fórmulas de «Nueva variable»

test_that("ntiles reparte los casos en grupos iguales, con el recorrido en el nombre", {
  g <- ntiles(1:100, 4)
  expect_true(is.ordered(g))
  expect_identical(levels(g), c("1 (1–25)", "2 (26–50)", "3 (51–75)", "4 (76–100)"))
  expect_equal(as.vector(table(g)), rep(25L, 4))
  expect_equal(as.integer(ntiles(c(3, NA, 1, 2), 3)), c(3L, NA, 1L, 2L))
  # los empates no se separan: con muchos, salen menos grupos
  e <- ntiles(c(rep(1, 8), 2, 3), 4)
  expect_identical(levels(e), c("1 (1)", "2 (2–3)"))
  # con pesos, cada grupo reúne la misma suma de pesos
  w <- c(3, 1, 1, 1)
  expect_equal(as.integer(ntiles(1:4, 2, w)), c(1L, 2L, 2L, 2L))
  # por percentiles: los cortes son acumulados, en cualquier orden
  expect_equal(as.vector(table(ntiles(1:100, c(0.2, 0.8)))), c(20L, 60L, 20L))
  expect_identical(ntiles(1:100, c(0.8, 0.2)), ntiles(1:100, c(0.2, 0.8)))
  expect_equal(as.vector(table(ntiles(1:100, 0.9))), c(90L, 10L))
  expect_identical(ntiles(1:100, c(0.25, 0.5, 0.75)), ntiles(1:100, 4))
  expect_equal(as.vector(table(eval_safe("ntiles(x, c(.2, .8))", data.frame(x = 1:10)))), c(2L, 6L, 2L))
  expect_error(ntiles(1:10, c(20, 80)), "entre 0 y 1")
  expect_error(ntiles(1:10, c(0.2, 1)), "entre 0 y 1")
  expect_error(ntiles(letters, 4), "numéricas")
  expect_error(ntiles(1:10, 1), "entre 2 y 100")
  expect_error(ntiles(c(NA_real_, NA_real_), 2), "casos con dato")
})

test_that("ntiles se puede usar en una variable nueva, y el script de R la reproduce solo con base", {
  d <- data.frame(edad = c(18:77, NA))
  paso <- list(op = "compute", to = "edad_c", expr = "ntiles(edad, 3)", label = "Edad en terciles")
  r <- apply_step(d, paso)
  expect_true(is.ordered(r$edad_c))
  expect_equal(as.vector(table(r$edad_c)), rep(20L, 3))
  expect_identical(attr(r$edad_c, "label"), "Edad en terciles")
  expect_equal(sum(eval_safe("as.numeric(ntiles(edad, 3)) == 3", d), na.rm = TRUE), 20L)
  env <- new.env(parent = baseenv()); env$datos <- d
  eval(parse(text = paste(step_code(paso), collapse = "\n"), encoding = "UTF-8"), env)
  expect_identical(as.integer(env$datos$edad_c), as.integer(r$edad_c))
  expect_identical(levels(env$datos$edad_c), levels(r$edad_c))
  # sin ntiles, el código es el de siempre
  expect_length(step_code(list(op = "compute", to = "x", expr = "edad + 1")), 1)
})
