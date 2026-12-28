# Índices (escalas): no respuesta, inversión, métodos, script reproducible y diagnóstico

likert <- c("Muy insatisfecho", "Insatisfecho", "Neutral", "Satisfecho", "Muy satisfecho")

test_that("no_respuesta reconoce las categorías habituales y no las sustantivas", {
  expect_true(all(no_respuesta(c("NS/NC", "N.S.", "NC", "No sabe", "No contesta", "No procede",
                                 "Sin respuesta", "No sé", "N.P.", "Filtrado", "No aplica"))))
  expect_false(any(no_respuesta(c(likert, "Nada", "Ninguno", "No", "Nunca", "Neutral", "Nada de acuerdo"))))
})

test_that("el índice no cuenta NS/NC como un valor más de la escala", {
  d <- data.frame(a = factor(c("Muy satisfecho", "NS/NC", "Neutral"), levels = c(likert, "NS/NC")),
                  b = factor(c("Muy satisfecho", "NS/NC", "NS/NC"), levels = c(likert, "NS/NC")))
  expect_equal(build_index(d, c("a", "b"), min_valid = 1), c(5, NA, 3))
})

test_that("invertir un factor deja la no respuesta al final", {
  x <- factor(c("Neutral", "NS/NC"), levels = c(likert, "NS/NC"))
  expect_equal(levels(reverse_var(x)), c(rev(likert), "NS/NC"))
})

test_that("ítems invertidos, escalas igualadas y métodos", {
  d <- data.frame(a = c(1, 2, 3, 4, 5), b = c(5, 4, 3, 2, 1), c = c(0, 2.5, 5, 7.5, 10))
  expect_equal(build_index(d, c("a", "b"), reversed = "b"), c(1, 2, 3, 4, 5))
  expect_equal(build_index(d, c("a", "c"), rescale = TRUE), c(0, 0.25, 0.5, 0.75, 1))
  expect_equal(build_index(d, c("a", "c"), "pomp"), c(0, 25, 50, 75, 100))
  z <- build_index(d, c("a", "b"), "z", reversed = "b")
  expect_equal(c(mean(z), stats::sd(z)), c(0, 1))
  expect_equal(build_index(d, c("a", "b"), "otro"), build_index(d, c("a", "b")))   # método desconocido: media
  expect_error(build_index(data.frame(a = 1:2, t = c("x", "y")), c("a", "t")))
})

test_that("el script reproduce el índice y la inversión de la aplicación", {
  d <- read_any(demo_sav())
  d$s2 <- d$satisfaccion
  pasos <- list(
    list(op = "reverse", vars = "s2", replace = TRUE),
    list(op = "index", to = "ind", vars = c("satisfaccion", "confianza_ciencia", "s2"),
         method = "pomp", reversed = list("s2"), min_valid = 2))
  app <- apply_recipe(d, pasos)
  env <- new.env(); env$datos <- d
  for (p in pasos) eval(parse(text = paste(step_code(p), collapse = "\n"), encoding = "UTF-8"), env)
  expect_equal(levels(env$datos$s2), levels(app$s2))
  expect_equal(as.numeric(env$datos$ind), as.numeric(app$ind))
  expect_true(any(!is.na(app$ind)))
  expect_match(step_label(pasos[[2]]), "de 0 a 100.*invertidos: s2")
})

test_that("el diagnóstico distingue una dimensión de dos", {
  set.seed(1); n <- 400
  f1 <- rnorm(n); f2 <- rnorm(n)
  cut5 <- function(x) as.numeric(cut(x, c(-Inf, -1.2, -0.4, 0.4, 1.2, Inf)))
  uno <- sapply(1:4, function(i) cut5(f1 + rnorm(n, sd = 0.7)))
  dos <- cbind(uno[, 1:3], sapply(1:3, function(i) cut5(f2 + rnorm(n, sd = 0.7))))
  colnames(uno) <- paste0("u", 1:4); colnames(dos) <- c("a", "b", "c", "x", "y", "z")
  d1 <- escala_diagnostico(uno, ordinal = TRUE)
  expect_equal(d1$dims, 1)
  expect_gt(d1$omega, 0.7); expect_gt(d1$alpha_ord, d1$alpha)
  expect_true(all(d1$cargas > 0.5))
  d2 <- escala_diagnostico(dos)
  expect_equal(d2$dims, 2)
  expect_null(d2$omega)
  expect_setequal(lapply(d2$grupos, sort), list(c("a", "b", "c"), c("x", "y", "z")))
  expect_true(any(grepl("2 cosas distintas", escala_lectura(d2))))
})
