# Conjuntos de respuesta múltiple: ocultar un conjunto (marca propia, no la de sus variables)

mo_datos <- function() {
  si_no <- function(n_si, n = 20) factor(rep(c("Sí", "No"), c(n_si, n - n_si)), levels = c("Sí", "No"))
  d <- data.frame(tv = si_no(12), radio = si_no(5), prensa = si_no(9), sexo = factor(rep(c("H", "M"), 10)))
  apply_recipe(d, list(
    list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias", vars = c("tv", "radio", "prensa"), value = "Sí"),
    list(op = "mrset", name = "otros", label = "", type = "dicotomias", vars = c("tv", "prensa"), value = "Sí")))
}

test_that("ocultar un conjunto lo quita de los que se ofrecen, sin tocar los datos", {
  d <- mo_datos()
  expect_equal(names(mr_shown_sets(d)), c("medios", "otros"))
  r <- apply_step(d, list(op = "mrset_hide", name = "medios", hidden = TRUE))
  expect_true(mr_is_hidden(mrsets(r)$medios))
  expect_false(mr_is_hidden(mrsets(r)$otros))
  expect_equal(names(mr_shown_sets(r)), "otros")
  expect_equal(names(mrsets(r)), c("medios", "otros"))                    # sigue en los datos
  expect_equal(mr_incidences(r, mrsets(r)$medios), mr_incidences(d, mrsets(d)$medios))
  expect_equal(hidden_vars(r), character())                               # no oculta sus variables
  # y se puede volver a mostrar
  m <- apply_step(r, list(op = "mrset_hide", name = "medios", hidden = FALSE))
  expect_false(mr_is_hidden(mrsets(m)$medios))
  expect_equal(names(mr_shown_sets(m)), c("medios", "otros"))
  expect_null(mrsets(m)$medios$hidden)
  expect_error(apply_step(d, list(op = "mrset_hide", name = "nada", hidden = TRUE)), "No existe el conjunto")
  expect_false(mr_is_hidden(mrsets(d)$medios))                            # los datos de entrada no cambian
})

test_that("ocultar las variables de un conjunto no lo oculta, y al revés", {
  d <- apply_step(mo_datos(), list(op = "hidden", vars = c("tv", "radio", "prensa")))
  expect_equal(names(mr_shown_sets(d)), c("medios", "otros"))
  f <- vars_rows(d)
  expect_false(any(f$oculta[f$es_mr]))
  expect_true(all(f$oculta[f$nombre %in% c("tv", "radio", "prensa")]))
  d2 <- apply_step(mo_datos(), list(op = "mrset_hide", name = "medios", hidden = TRUE))
  f2 <- vars_rows(d2)
  expect_equal(f2$oculta[f2$nombre == "m.medios"], TRUE)
  expect_equal(f2$oculta[f2$nombre == "m.otros"], FALSE)
  expect_false(any(f2$oculta[!f2$es_mr]))
})

test_that("el conjunto oculto sigue oculto tras editarlo, juntar opciones y otros pasos", {
  rec <- list(
    list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias", vars = c("tv", "radio", "prensa"), value = "Sí"),
    list(op = "mrset_hide", name = "medios", hidden = TRUE),
    list(op = "mrset_edit", name = "medios", label = "Medios usados", relabel = list(), order = list()),
    list(op = "mrset_merge", name = "medios", merge = list(list(name = "Resto", from = c("Radio", "Prensa")))),
    list(op = "order", vars = c("sexo", "tv")),
    list(op = "hidden", vars = "sexo"),
    list(op = "compute", to = "x", expr = "1"))
  si_no <- function(n_si, n = 20) factor(rep(c("Sí", "No"), c(n_si, n - n_si)), levels = c("Sí", "No"))
  base <- data.frame(tv = si_no(12), radio = si_no(5), prensa = si_no(9), sexo = factor(rep(c("H", "M"), 10)))
  for (v in c("tv", "radio", "prensa")) attr(base[[v]], "label") <- c(tv = "TV", radio = "Radio", prensa = "Prensa")[[v]]
  r <- apply_recipe(base, rec)
  expect_true(mr_is_hidden(mrsets(r)$medios))
  expect_equal(mr_label(mrsets(r)$medios), "Medios usados")
  expect_equal(length(mr_shown_sets(r)), 0)
  # volver a mostrarlo
  r2 <- apply_recipe(base, c(rec, list(list(op = "mrset_hide", name = "medios", hidden = FALSE))))
  expect_equal(names(mr_shown_sets(r2)), "medios")
  # definirlo de nuevo lo deja a la vista (como el resto de lo que se había editado)
  r3 <- apply_recipe(base, c(rec, list(rec[[1]])))
  expect_false(mr_is_hidden(mrsets(r3)$medios))
})

test_that("el paso se describe en el historial y en el script de R", {
  expect_match(step_label(list(op = "mrset_hide", name = "medios", hidden = TRUE)), "Ocultar el conjunto «medios»")
  expect_match(step_label(list(op = "mrset_hide", name = "medios", hidden = FALSE)), "Mostrar el conjunto «medios»")
  rec <- list(
    list(op = "mrset", name = "medios", label = "", type = "dicotomias", vars = c("tv", "radio"), value = "Sí"),
    list(op = "mrset_hide", name = "medios", hidden = TRUE))
  code <- recipe_to_code(rec)
  expect_match(code, "Ocultar el conjunto «medios»", fixed = TRUE)
  expect_match(code, "queda oculto", fixed = TRUE)
  expect_no_error(parse(text = code))                                      # el script sigue siendo R válido
})

test_that("el conjunto oculto se puede explorar si ya estaba elegido, pero no se ofrece", {
  d <- apply_step(mo_datos(), list(op = "mrset_hide", name = "medios", hidden = TRUE))
  # los análisis ya guardados con ese conjunto siguen funcionando
  f <- explore_from_spec(d, list(mode = "one", v1 = "mr:medios"))
  expect_equal(f$title, "Medios")
})
