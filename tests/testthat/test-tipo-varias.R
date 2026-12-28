# Cambiar el tipo de varias variables a la vez (las marcadas en la lista de variables)

tv_datos <- function() {
  d <- data.frame(
    a = factor(c("1", "2", "3", "1", "2", "3")),                # categórica con números
    b = factor(c("4", "5", "4", "5", "4", "5")),
    c = factor(c("sí", "no", "sí", "no", "sí", "no")),          # categórica con texto
    e = c(1, 2, 3, 4, 5, 6),                                    # numérica
    f = c("x", "y", "x", "y", "x", "y"))
  attr(d$a, "label") <- "Pregunta A"
  d
}

test_that("el paso type_many cambia el tipo de varias variables y conserva las etiquetas", {
  d <- tv_datos()
  r <- apply_step(d, list(op = "type_many", vars = c("a", "b"), type = "numérica"))
  expect_equal(var_type(r$a), "numérica"); expect_equal(var_type(r$b), "numérica")
  expect_equal(r$a, c(1, 2, 3, 1, 2, 3), ignore_attr = TRUE)
  expect_equal(attr(r$a, "label"), "Pregunta A")
  expect_equal(var_type(r$c), var_type(d$c))                                # las demás no se tocan
  # a ordinal y a texto
  expect_equal(var_type(apply_step(d, list(op = "type_many", vars = c("a", "c"), type = "ordinal"))$c), "ordinal")
  expect_equal(var_type(apply_step(d, list(op = "type_many", vars = c("e", "a"), type = "texto"))$e), "texto")
  # es lo mismo que cambiarlas una a una
  uno <- apply_recipe(d, list(list(op = "type", var = "a", type = "ordinal"), list(op = "type", var = "b", type = "ordinal")))
  expect_equal(apply_step(d, list(op = "type_many", vars = c("a", "b"), type = "ordinal")), uno)
  expect_error(apply_step(d, list(op = "type_many", vars = c("a", "zzz"), type = "numérica")), "no existe")
  expect_error(apply_step(d, list(op = "type_many", vars = character(), type = "numérica")), "al menos una")
  expect_error(apply_step(d, list(op = "type_many", vars = "a", type = "rara")), "Tipo desconocido")
})

test_that("se avisa de las variables que perderían valores al pasar a numérica", {
  d <- tv_datos()
  expect_equal(type_losses(d, c("a", "b", "c", "f"), "numérica"), "f")      # el texto «x», «y» no son números
  expect_equal(type_losses(d, c("a", "b"), "numérica"), character())
  expect_equal(type_losses(d, c("a", "c", "e"), "texto"), character())      # a texto no se pierde nada
})

test_that("el paso se describe y el script de R lo reproduce", {
  s <- list(op = "type_many", vars = c("a", "b", "c", "e", "f"), type = "numérica")
  expect_match(step_label(s), "Cambiar 5 variables a numérica (a, b, c, e, …)", fixed = TRUE)
  expect_match(step_label(list(op = "type_many", vars = "a", type = "texto")), "Cambiar 1 variable a texto")
  d <- tv_datos()
  for (tipo in c("categórica", "ordinal", "numérica", "texto")) {
    rec <- list(list(op = "type_many", vars = c("a", "b"), type = tipo))
    code <- recipe_to_code(rec)
    expect_no_error(parse(text = code))
    env <- new.env(); env$datos <- d
    # el script lee los datos con read_any(): aquí se salta esa línea y se parte de `d`
    codigo <- sub("^datos <- caring2::read_any.*$", "", strsplit(code, "\n")[[1]])
    eval(parse(text = codigo), env)
    esperado <- apply_recipe(d, rec)
    expect_equal(var_type(env$datos$a), var_type(esperado$a), info = tipo)
    expect_equal(as.character(env$datos$b), as.character(esperado$b), info = tipo)
  }
})

test_that("Herramientas → Cambiar el tipo se abre con las seleccionadas y las cambia", {
  d0 <- tv_datos()
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE),
              add_step = function(step) { proj$recipe <- c(proj$recipe, list(step)); TRUE },
              upsert_step = function(step, same = NULL) { proj$recipe <- c(proj$recipe, list(step)); TRUE },
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    vista <- function() paste(as.character(output$ct_preview$html), collapse = "")
    session$setInputs(vars__reactable__selected = c(1, 2, 4))              # a, b y e
    expect_no_match(paste(as.character(output$bulk$html), collapse = ""), "Cambiar tipo|Renombrar|Mover")
    session$setInputs(t_type_many = 1, ct_vars = c("a", "b", "e"))
    expect_match(vista(), "Ahora son: a (categórica)", fixed = TRUE)
    session$setInputs(ct_type = "numérica")
    expect_match(vista(), "2 variables pasan a numérica (1 ya lo era).", fixed = TRUE)
    session$setInputs(ct_ok = 1)
    expect_equal(length(proj$recipe), 1)
    expect_equal(proj$recipe[[1]]$op, "type_many")
    expect_equal(proj$recipe[[1]]$vars, c("a", "b"))                       # «e» ya era numérica: no se toca
    expect_equal(var_type(data()$a), "numérica")
    # si ya lo son todas, no se añade nada al historial
    session$setInputs(ct_ok = 2)
    expect_equal(length(proj$recipe), 1)
    # el texto pasado a número avisa de lo que se pierde
    session$setInputs(ct_vars = "f")
    expect_match(vista(), "En f hay valores que no son números", fixed = TRUE)
    # un tipo que no existe no hace nada
    session$setInputs(ct_type = "rara"); session$setInputs(ct_ok = 3)
    expect_equal(length(proj$recipe), 1)
  })
})

test_that("el script del cambio de tipo de una variable da lo mismo que la app", {
  d <- tv_datos()
  d$g <- factor(c("9", "9", "7", "7", "9", "7"))                       # etiquetas numéricas: pasa a esos números
  for (v in c("a", "b", "c", "e", "f", "g")) for (tipo in c("categórica", "ordinal", "numérica", "texto")) {
    rec <- list(list(op = "type", var = v, type = tipo))
    codigo <- sub("^datos <- caring2::read_any.*$", "", strsplit(recipe_to_code(rec), "\n")[[1]])
    env <- new.env(); env$datos <- d
    eval(parse(text = codigo), env)
    esperado <- apply_recipe(d, rec)[[v]]
    expect_equal(as.character(env$datos[[v]]), as.character(esperado), info = paste(v, tipo))
    expect_equal(var_type(env$datos[[v]]), var_type(esperado), info = paste(v, tipo))
  }
  # el 9 sigue siendo 9
  expect_equal(apply_step(d, list(op = "type", var = "g", type = "numérica"))$g, c(9, 9, 7, 7, 9, 7), ignore_attr = TRUE)
  # y si las etiquetas no son números, pasa a los códigos 1, 2…
  expect_equal(apply_step(d, list(op = "type", var = "c", type = "numérica"))$c, c(2, 1, 2, 1, 2, 1), ignore_attr = TRUE)
})

test_that("categórica → numérica usa los códigos del archivo; numérica → categórica, las etiquetas de valor", {
  f <- factor(c("Sí", "No", "NS/NC", NA), levels = c("Sí", "No", "NS/NC"))
  attr(f, "codes") <- c(`Sí` = "1", No = "2", `NS/NC` = "99")
  expect_equal(as.numeric(convert_type(f, "numérica")), c(1, 2, 99, NA))
  expect_equal(as.numeric(convert_type(factor(c("b", "a")), "numérica")), c(2, 1))          # sin códigos: la posición
  expect_equal(as.numeric(convert_type(factor(c("10", "5")), "numérica")), c(10, 5))        # etiquetas numéricas
  x <- structure(c(1, 5, 10, NA), codes = c(Izquierda = "1", Derecha = "10"))
  cx <- convert_type(x, "categórica")
  expect_equal(levels(cx), c("Izquierda", "5", "Derecha"))
  expect_equal(as.numeric(convert_type(cx, "numérica")), c(1, 5, 10, NA))                   # ida y vuelta
  d <- data.frame(f = I(f)); d$f <- f; d$x <- x
  for (tipo in c("numérica", "categórica")) {
    paso <- list(op = "type_many", vars = c("f", "x"), type = tipo)
    env <- new.env(); env$datos <- d
    eval(parse(text = paste(step_code(paso), collapse = "\n"), encoding = "UTF-8"), env)
    app <- apply_step(d, paso)
    expect_equal(as.character(env$datos$f), as.character(app$f), info = tipo)
    expect_equal(as.character(env$datos$x), as.character(app$x), info = tipo)
  }
})
