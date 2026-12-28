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

test_that("invertir una numérica respeta su escala: 98/99 no se invierten y las etiquetas se dan la vuelta", {
  x <- structure(c(1, 4, 10, 98, NA), codes = c(Izquierda = "1", Derecha = "10", `No sabe` = "98"))
  expect_equal(rango_escala(x), c(1, 10))
  expect_equal(rango_escala(structure(c(3, 4, 98), codes = c(Nada = "0", Mucho = "10", `No sabe` = "98"))), c(0, 10))
  r <- reverse_var(x, 1, 10)
  expect_equal(as.numeric(r), c(10, 7, 1, 98, NA))
  expect_equal(attr(r, "codes"), c(Izquierda = "10", Derecha = "1", `No sabe` = "98"))
  expect_equal(as.numeric(reverse_var(x)), c(10, 7, 1, 98, NA))          # sin límites: la escala propuesta
  d <- data.frame(a = c(1, 4, 10, 98, NA))
  paso <- list(op = "reverse", vars = "a", limits = list(a = list(min = 1, max = 10)))
  env <- new.env(); env$datos <- d
  eval(parse(text = paste(step_code(paso), collapse = "\n"), encoding = "UTF-8"), env)
  expect_equal(env$datos$a_inv, as.numeric(apply_step(d, paso)$a_inv))
})

test_that("índice que cuenta una respuesta (cuántos «Sí»), con invertidos, NS/NC y script", {
  sn <- function(x) factor(x, levels = c("Sí", "No", "NS/NC"))
  d <- data.frame(a = sn(c("Sí", "No", "Sí", "NS/NC")), b = sn(c("Sí", "No", "No", "NS/NC")),
                  c = sn(c("No", "No", "Sí", "Sí")))
  expect_equal(build_index(d, c("a", "b", "c"), "count", count = "Sí"), c(2, 0, 2, NA))
  expect_equal(build_index(d, c("a", "b", "c"), "count", count = "Sí", min_valid = 1), c(2, 0, 2, 1))
  expect_equal(build_index(d, c("a", "b", "c"), "count", count = "Sí", reversed = "c"), c(3, 1, 1, NA))
  expect_error(build_index(d, c("a", "b"), "count"), "respuesta se cuenta")
  paso <- list(op = "index", to = "usos", vars = c("a", "b", "c"), method = "count", count = list("Sí"), reversed = list("c"))
  env <- new.env(); env$datos <- d
  eval(parse(text = paste(step_code(paso), collapse = "\n"), encoding = "UTF-8"), env)
  expect_equal(as.numeric(env$datos$usos), as.numeric(apply_step(d, paso)$usos))
  expect_match(step_label(paso), "cuenta de «Sí»")
  dem <- read_any(demo_sav())
  i <- build_index(dem, c("internet", "redes_sociales", "prensa", "tv"), "count", count = "Sí")
  expect_true(all(i %in% 0:4 | is.na(i)))
})

test_that("recodificar: el script da lo mismo que la aplicación (orden de categorías y ordinal)", {
  lv <- c("Muy insatisfecho", "Insatisfecho", "Neutral", "Satisfecho", "Muy satisfecho")
  d <- data.frame(s = factor(c("Neutral", "Muy satisfecho", "Insatisfecho", "Satisfecho", NA), levels = lv, ordered = TRUE))
  for (otras in c("na", "keep")) {
    paso <- list(op = "recode", var = "s", to = "s_r", others = otras,
                 groups = list(list(name = "Satisfecho", from = c("Satisfecho", "Muy satisfecho")),
                               list(name = "Insatisfecho", from = c("Muy insatisfecho", "Insatisfecho"))))
    app <- apply_step(d, paso)$s_r
    env <- new.env(); env$datos <- d
    eval(parse(text = paste(step_code(paso), collapse = "\n"), encoding = "UTF-8"), env)
    expect_equal(env$datos$s_r, app, ignore_attr = "label")
  }
})

test_that("nombres de grupo propuestos y atajos para escalas", {
  expect_equal(nombre_grupo(c("Muy satisfecho", "Satisfecho")), "Satisfecho")
  expect_equal(nombre_grupo(c("Muy de acuerdo", "De acuerdo")), "De acuerdo")
  expect_equal(nombre_grupo(c("Nada", "Poco")), "Nada / Poco")
  lv <- c("Muy insatisfecho", "Insatisfecho", "Neutral", "Satisfecho", "Muy satisfecho", "NS/NC")
  expect_equal(grupos_atajo(lv, "tres"), list(lv[1:2], lv[3], lv[4:5]))
  expect_equal(grupos_atajo(lv, "dos"), list(lv[1:2], lv[4:5]))
  expect_null(grupos_atajo(c("Sí", "No"), "dos"))
})
