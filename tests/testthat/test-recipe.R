test_that("operaciones de la receta", {
  d <- read_any(demo_sav())
  r <- list(
    list(op = "rename", var = "genero", to = "sexo"),
    list(op = "label", var = "sexo", label = "Sexo"),
    list(op = "recode", var = "educacion", to = "educ3", others = "na",
         groups = list(list(name = "Básicos", from = c("Sin estudios", "Secundaria")),
                       list(name = "Medios", from = "Bachillerato o FP"),
                       list(name = "Superiores", from = c("Universitarios", "Postgrado")))),
    list(op = "cut", var = "edad", to = "edad3", breaks = c(35, 55)),
    list(op = "missing", var = "satisfaccion", values = "Neutral"),
    list(op = "compute", to = "ingresos_log", expr = "log(ingresos)", label = "Log ingresos"),
    list(op = "compute", to = "joven", expr = "edad < 35"),
    list(op = "type", var = "region", type = "texto"),
    list(op = "filter", expr = "edad >= 18 & !is.na(ingresos)"),
    list(op = "drop", vars = "id")
  )
  out <- apply_recipe(d, r)
  expect_true("sexo" %in% names(out))
  expect_equal(attr(out$sexo, "label"), "Sexo")
  expect_equal(levels(out$educ3), c("Básicos", "Medios", "Superiores"))
  expect_equal(nlevels(out$edad3), 3)
  expect_true(is.ordered(out$edad3))
  expect_false("Neutral" %in% levels(out$satisfaccion))
  expect_true(is.numeric(out$ingresos_log))
  expect_equal(levels(out$joven), c("No", "Sí"))
  expect_true(is.character(out$region))
  expect_false(any(is.na(out$ingresos)))
  expect_false("id" %in% names(out))

  code <- recipe_to_code(r, "demo.sav")
  expect_match(code, "read_any")
  expect_match(code, "educ3")
})

test_that("el código generado reproduce el resultado", {
  d <- read_any(demo_sav())
  r <- list(
    list(op = "recode", var = "educacion", to = "educ2", others = "na",
         groups = list(list(name = "Sin título", from = c("Sin estudios", "Secundaria", "Bachillerato o FP")),
                       list(name = "Con título", from = c("Universitarios", "Postgrado")))),
    list(op = "compute", to = "x2", expr = "edad * 2"),
    list(op = "rename", var = "x2", to = "doble_edad")
  )
  esperado <- apply_recipe(d, r)
  code <- recipe_to_code(r)
  code <- sub("datos <- caring2::read_any\\([^)]*\\)", "", code)
  env <- new.env()
  env$datos <- d
  eval(parse(text = code), env)
  expect_equal(as.character(env$datos$educ2), as.character(esperado$educ2))
  expect_equal(env$datos$doble_edad, esperado$doble_edad, ignore_attr = TRUE)
})

test_that("las fórmulas no permiten código arbitrario", {
  d <- data.frame(a = 1:3)
  expect_error(eval_safe("system('ls')", d), "no permitida")
  expect_error(eval_safe("a + b", d), "No existe")
  expect_error(eval_safe("get('a')", d), "no permitida")
  expect_equal(eval_safe("a * 2", d), c(2, 4, 6))
  expect_equal(eval_safe("mean(a)", d), 2)
})

test_that("errores claros", {
  d <- data.frame(a = 1:3, b = 4:6)
  expect_error(apply_step(d, list(op = "rename", var = "a", to = "b")), "Ya existe")
  expect_error(apply_step(d, list(op = "rename", var = "a", to = "1x")), "no es válido")
  expect_error(apply_step(d, list(op = "rename", var = "z", to = "y")), "no existe")
})

test_that("marcar categorías como perdidas no deja una categoría «NA»", {
  d <- data.frame(p = factor(c("Sí", "No", "NS/NC", "Sí", "No", "NS/NC", "Sí")))
  attr(d$p, "label") <- "Pregunta"; attr(d$p, "codes") <- c("Sí" = 1, "No" = 2, "NS/NC" = 9)
  d2 <- apply_step(d, list(op = "missing", var = "p", values = "NS/NC"))
  expect_equal(levels(d2$p), c("No", "Sí"))
  expect_equal(sum(is.na(d2$p)), 2)
  expect_equal(attr(d2$p, "label"), "Pregunta")
  expect_equal(attr(d2$p, "codes"), c("Sí" = 1, "No" = 2))
  # Explorar los cuenta como perdidos, no como una categoría más
  t <- explore_one(d2, "p")$table
  expect_equal(t$Categoría, c("No", "Sí", "Perdidos", "Total"))
  expect_equal(t$n, c(2, 3, 2, 7))
  # y no rompe el cruce con otra variable
  d2$q <- factor(c("a", "b", "a", "b", "a", "b", "a"))
  expect_no_error(explore_two(d2, "p", "q"))
})

test_that("caja y violín interactivos de una variable se dibujan en horizontal con altura", {
  set.seed(1)
  d <- data.frame(x = c(rnorm(100, 50, 10), 150), w = runif(101, 0.5, 2))
  for (ch in c("caja", "violin")) for (w in list(NULL, "w")) {
    r <- explore_one(d, "x", weight = w, chart = ch)
    b <- plotly::plotly_build(to_plotly(r))
    tipos <- vapply(b$x$data, function(tr) tr$type, "")
    expect_true(if (ch == "caja") "box" %in% tipos else "violin" %in% tipos)
    principal <- b$x$data[[1]]
    expect_equal(principal$orientation, "h")
    expect_equal(length(unique(unlist(principal$y))), 1)    # una sola categoría en el eje y
    if (ch == "caja") {
      expect_true(is.numeric(unlist(principal$q1)) && unlist(principal$q1) < unlist(principal$q3))
      expect_true(any(vapply(b$x$data, function(tr) any(grepl("atípico", tr$text)), NA)))   # el 150 es atípico
    }
  }
})


mm_datos <- function() {
  d <- data.frame(
    p1 = factor(c("Sí", "No", "NS/NC", "Sí", "No", "NS/NC")),
    p2 = factor(c("Sí", "NS/NC", "NS/NC", "Sí", "Sí", "No")),
    n1 = c(1, 2, 99, 4, 99, 3), n2 = c(5, 99, 1, 2, 3, 4), n3 = c(1, 2, 3, 4, 5, 6))
  attr(d$p1, "label") <- "Pregunta 1"
  d
}

test_that("marcar los mismos perdidos en varias variables", {
  d <- mm_datos()
  s <- list(op = "missing_many", vars = c("p1", "p2", "n1", "n2", "n3"), levels = "NS/NC", codes = 99)
  r <- apply_step(d, s)
  expect_equal(levels(r$p1), c("No", "Sí")); expect_equal(sum(is.na(r$p1)), 2)
  expect_equal(levels(r$p2), c("No", "Sí")); expect_equal(sum(is.na(r$p2)), 2)
  expect_equal(sum(is.na(r$n1)), 2); expect_equal(sum(is.na(r$n2)), 1); expect_equal(sum(is.na(r$n3)), 0)
  expect_equal(attr(r$p1, "label"), "Pregunta 1")
  expect_match(step_label(s), "5 variables")
  # solo categorías: las numéricas no cambian
  r2 <- apply_step(d, list(op = "missing_many", vars = c("p1", "n1"), levels = "NS/NC", codes = numeric()))
  expect_equal(sum(is.na(r2$n1)), 0); expect_equal(sum(is.na(r2$p1)), 2)
  expect_error(apply_step(d, list(op = "missing_many", vars = "no_existe", levels = "x", codes = 1)), "no existe")
  # el script de R genera lo mismo
  code <- recipe_to_code(list(s)); code <- sub("datos <- caring2::read_any\\([^)]*\\)", "", code)
  env <- new.env(); env$datos <- d; eval(parse(text = code), env)
  for (v in names(r)) expect_equal(as.character(env$datos[[v]]), as.character(r[[v]]))
})

test_that("recuperar valores marcados como perdidos", {
  d <- mm_datos()
  rec <- list(list(op = "missing_many", vars = c("p1", "p2", "n1"), levels = "NS/NC", codes = 99),
              list(op = "missing", var = "n2", values = 99))
  expect_equal(missing_marked(rec, "p1", TRUE), "NS/NC")
  expect_equal(missing_marked(rec, "n1", FALSE), "99")
  expect_equal(missing_marked(rec, "n2", FALSE), "99")
  expect_length(missing_marked(rec, "n3", FALSE), 0)

  # una variable de un paso común: sale del paso y las demás siguen igual
  nr <- missing_restore(rec, "p1", "NS/NC", TRUE)
  r <- apply_recipe(d, nr)
  expect_equal(sum(is.na(r$p1)), 0); expect_true("NS/NC" %in% levels(r$p1))
  expect_equal(sum(is.na(r$p2)), 2); expect_equal(sum(is.na(r$n1)), 2)
  expect_equal(length(missing_marked(nr, "p1", TRUE)), 0)
  # un paso individual desaparece cuando no queda ningún valor
  nr <- missing_restore(rec, "n2", "99", FALSE)
  expect_length(nr, 1)
  expect_equal(sum(is.na(apply_recipe(d, nr)$n2)), 0)
  # recuperar solo algunos de varios valores
  rec2 <- list(list(op = "missing", var = "n1", values = c(2, 99)))
  nr <- missing_restore(rec2, "n1", "2", FALSE)
  expect_equal(nr[[1]]$values, 99)
  expect_equal(sum(is.na(apply_recipe(d, nr)$n1)), 2)
  # con la variable renombrada después de marcar los perdidos
  rec3 <- list(list(op = "missing", var = "n1", values = 99), list(op = "rename", var = "n1", to = "nuevo"))
  expect_equal(missing_marked(rec3, "nuevo", FALSE), "99")
  nr <- missing_restore(rec3, "nuevo", "99", FALSE)
  expect_length(nr, 1); expect_equal(nr[[1]]$op, "rename")
  expect_equal(sum(is.na(apply_recipe(d, nr)$nuevo)), 0)
  # lo que no se pide recuperar no se toca
  expect_identical(missing_restore(rec, "p1", "otro", TRUE), rec)
})

test_that("dar nombre a los perdidos los convierte en una categoría", {
  d <- data.frame(f = factor(c("a", "b", NA, "a", NA), levels = c("a", "b")), n = c(1, NA, 3, 4, 5))
  attr(d$f, "label") <- "Pregunta"
  r <- apply_step(d, list(op = "na_label", var = "f", label = " NS/NC "))
  expect_equal(levels(r$f), c("a", "b", "NS/NC"))
  expect_equal(as.character(r$f), c("a", "b", "NS/NC", "a", "NS/NC"))
  expect_equal(sum(is.na(r$f)), 0)
  expect_equal(attr(r$f, "label"), "Pregunta")
  expect_equal(as.integer(table(r$f)), c(2L, 1L, 2L))
  expect_match(step_label(list(op = "na_label", var = "f", label = "NS/NC")), "NS/NC")
  # si la categoría ya existe, se unen; una ordinal deja de serlo
  d2 <- data.frame(f = factor(c("a", "NS/NC", NA), levels = c("a", "NS/NC"), ordered = TRUE))
  r2 <- apply_step(d2, list(op = "na_label", var = "f", label = "NS/NC"))
  expect_equal(levels(r2$f), c("a", "NS/NC")); expect_equal(as.integer(table(r2$f)), c(1L, 2L))
  expect_false(is.ordered(r2$f))
  # perdidos marcados antes con «missing» también pasan a la categoría
  d3 <- data.frame(f = factor(c("a", "No sabe", "b")))
  r3 <- apply_recipe(d3, list(list(op = "missing", var = "f", values = "No sabe"),
                              list(op = "na_label", var = "f", label = "NS/NC")))
  expect_equal(as.character(r3$f), c("a", "NS/NC", "b"))
  # errores: variable numérica, nombre vacío, variable que no existe
  expect_error(apply_step(d, list(op = "na_label", var = "n", label = "NS/NC")), "categóricas")
  expect_error(apply_step(d, list(op = "na_label", var = "f", label = "  ")), "Falta el nombre")
  expect_error(apply_step(d, list(op = "na_label", var = "x", label = "NS/NC")), "no existe")
  # el script de R genera lo mismo
  code <- recipe_to_code(list(list(op = "na_label", var = "f", label = "NS/NC")))
  code <- sub("datos <- caring2::read_any\\([^)]*\\)", "", code)
  env <- new.env(); env$datos <- d; eval(parse(text = code), env)
  expect_equal(as.character(env$datos$f), as.character(apply_step(d, list(op = "na_label", var = "f", label = "NS/NC"))$f))
})

test_that("dar nombre a los perdidos en varias variables", {
  d <- data.frame(a = factor(c("x", NA, "y")), b = factor(c("x", "y", "x")), c = factor(c(NA, NA, "z"), ordered = TRUE),
                  n = c(1, NA, 3))
  s <- list(op = "na_label_many", vars = c("a", "b", "c", "n"), label = "NS/NC")
  r <- apply_step(d, s)
  expect_equal(as.character(r$a), c("x", "NS/NC", "y"))
  expect_equal(levels(r$b), c("x", "y"))                     # sin perdidos: no se crea una categoría vacía
  expect_equal(sum(r$c == "NS/NC"), 2); expect_false(is.ordered(r$c))
  expect_equal(sum(is.na(r$n)), 1)                           # las numéricas no cambian
  expect_match(step_label(s), "4 variables")
  expect_error(apply_step(d, list(op = "na_label_many", vars = "no_existe", label = "NS/NC")), "no existe")
  # el script de R genera lo mismo
  code <- sub("datos <- caring2::read_any\\([^)]*\\)", "", recipe_to_code(list(s)))
  env <- new.env(); env$datos <- d; eval(parse(text = code), env)
  for (v in names(r)) expect_equal(as.character(env$datos[[v]]), as.character(r[[v]]))
  expect_equal(levels(env$datos$b), c("x", "y"))
  m <- as.character(datos_tools_menu(function(x) x))
  expect_match(m, "Convertir perdidos en categoría")
})

test_that("el menú de herramientas tiene el grupo Fusionar y marcar perdidos en varias", {
  m <- as.character(datos_tools_menu(function(x) x))
  expect_match(m, "Convertir valores en perdidos")
  pos <- function(t) regexpr(t, m, fixed = TRUE)[1]
  expect_true(pos("Transformar") < pos("Convertir valores en perdidos") && pos("Convertir valores en perdidos") < pos("Fusionar"))
  expect_true(pos("Fusionar") < pos("Unir otro archivo") && pos("Unir otro archivo") < pos("Libro de códigos"))
})

test_that("la herramienta de perdidos en varias variables y la pestaña Perdidos", {
  d0 <- mm_datos()
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL)
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE),
              add_step = function(step) {
                if (inherits(tryCatch(apply_step(data(), step), error = function(e) e), "error")) return(FALSE)
                proj$recipe <- c(proj$recipe, list(step)); TRUE
              })
  mod <- function(id) shiny::moduleServer(id, function(input, output, session)
    datos_tools_server(input, output, session, ctx, shiny::reactiveVal(NULL)))
  shiny::testServer(mod, {
    session$setInputs(t_missing_many = 1, pv_vars = c("p1", "p2", "n1", "n3"))
    expect_match(as.character(output$pv_body$html), "NS/NC (4)", fixed = TRUE)
    session$setInputs(pv_values = "zzz")                            # valores que no están
    expect_match(as.character(output$pv_preview$html), "Ninguno de esos valores")
    session$setInputs(pv_ok = 1)
    expect_length(proj$recipe, 0)
    session$setInputs(pv_values = "NS/NC, 99")                      # escritos a mano, sin casillas
    expect_match(as.character(output$pv_preview$html), "6 valores")
    session$setInputs(pv_ok = 2)
    expect_equal(vapply(proj$recipe, function(s) s$op, ""), "missing_many")
    expect_equal(vapply(data()[c("p1", "p2", "n1", "n3")], function(x) sum(is.na(x)), 1), c(p1 = 2, p2 = 2, n1 = 2, n3 = 0))
  })
  h <- as.character(missing_ui(function(i) i, factor(c("Sí", "No")), "NS/NC"))
  expect_match(h, "do_restore"); expect_match(h, "NS/NC")
  expect_no_match(as.character(missing_ui(function(i) i, factor(c("Sí", "No")))), "do_restore")
})

test_that("la herramienta para dar nombre a los perdidos y la pestaña Perdidos", {
  d0 <- mm_datos()
  # p1 y p2 con 2 perdidos cada una, p3 sin perdidos
  d0$p3 <- factor(c("a", "b", "a", "b", "a", "b"))
  proj <- shiny::reactiveValues(recipe = list(list(op = "missing_many", vars = c("p1", "p2", "n1"), levels = "NS/NC", codes = 99)),
                                original = d0, dir = NULL)
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE),
              add_step = function(step) {
                if (inherits(tryCatch(apply_step(data(), step), error = function(e) e), "error")) return(FALSE)
                proj$recipe <- c(proj$recipe, list(step)); TRUE
              })
  mod <- function(id) shiny::moduleServer(id, function(input, output, session)
    datos_tools_server(input, output, session, ctx, shiny::reactiveVal(NULL)))
  shiny::testServer(mod, {
    session$setInputs(t_nalabel_many = 1, nl_vars = character(), nl_name = "NS/NC")
    session$setInputs(nl_ok = 1)                                    # sin variables
    expect_length(proj$recipe, 1)
    session$setInputs(nl_vars = "p3")                               # una sin perdidos
    expect_match(as.character(output$nl_preview$html), "no tienen casos perdidos")
    session$setInputs(nl_ok = 2)
    expect_length(proj$recipe, 1)
    session$setInputs(nl_vars = c("p1", "p2", "p3"))
    expect_match(as.character(output$nl_preview$html), "4 casos perdidos pasarán a la categoría en 2 de 3")
    session$setInputs(nl_name = "  ")
    session$setInputs(nl_ok = 3)                                    # sin nombre
    expect_length(proj$recipe, 1)
    session$setInputs(nl_name = "NS/NC", nl_ok = 4)
    expect_equal(vapply(proj$recipe, function(s) s$op, ""), c("missing_many", "na_label_many"))
    r <- data()
    expect_equal(sum(is.na(r$p1)), 0); expect_equal(sum(is.na(r$p2)), 0); expect_equal(levels(r$p3), c("a", "b"))
    expect_equal(sum(r$p1 == "NS/NC"), 2)
  })
  # la pestaña Perdidos de una variable: aparece el botón solo con perdidos y en categóricas
  x <- apply_recipe(d0, list(list(op = "missing_many", vars = "p1", levels = "NS/NC", codes = numeric())))$p1
  expect_match(as.character(missing_ui(function(i) i, x)), "do_na_label")
  expect_no_match(as.character(missing_ui(function(i) i, d0$p1)), "do_na_label")
})
