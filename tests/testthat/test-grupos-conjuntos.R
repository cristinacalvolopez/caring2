# Conjuntos de respuesta múltiple («m.») como miembros de los grupos de variables

gc_datos <- function() {
  si_no <- function(n_si, n = 20) factor(rep(c("Sí", "No"), c(n_si, n - n_si)), levels = c("Sí", "No"))
  d <- data.frame(sexo = factor(rep(c("H", "M"), 10)), tv = si_no(12), radio = si_no(5), prensa = si_no(9),
                  edad = seq(20, 58, length.out = 20))
  apply_recipe(d, list(list(op = "mrset", name = "medios", label = "Medios que usa", type = "dicotomias",
                            vars = c("tv", "radio", "prensa"), value = "Sí")))
}
gc_grupos <- function(d, ...) {
  g <- list(...)
  apply_recipe(d, list(list(op = "vgroups", groups = unname(Map(function(n, v) list(name = n, vars = v), names(g), g)))))
}

test_that("un grupo puede llevar un conjunto sin sus variables, y entra así en Explorar", {
  d <- gc_grupos(gc_datos(), G = c("edad", "mr:medios", "sexo"), H = c("radio", "tv", "prensa"))
  expect_equal(vgroup_vars(d, "G"), c("edad", "mr:medios", "sexo"))
  ch <- c("sexo", "mr:medios", "tv", "radio", "prensa", "edad")
  expect_equal(explorar_grupo_claves(d, "G", ch), c("edad", "mr:medios", "sexo"))         # en su sitio y sin sus variables
  expect_equal(explorar_grupo_claves(d, "G", ch, solo_cat = TRUE), c("mr:medios", "sexo"))
  expect_equal(explorar_grupo_claves(d, "H", ch), c("mr:medios", "radio", "tv", "prensa"))  # con todas, como siempre
  vi <- vars_rows(d)
  expect_equal(vi$grupos[vi$es_mr], "G, H")
  expect_equal(vi$grupos[vi$nombre == "tv"], "H")
  expect_equal(unname(grupo_opciones(d)), ch)                                               # lo que ofrece el diálogo
  expect_equal(names(grupo_opciones(d))[2], "Medios que usa (m.medios)")
  # ordenar por grupos: el conjunto trae sus variables
  expect_equal(order_by(d, "groups"), c("edad", "tv", "radio", "prensa", "sexo"))
})

test_that("si el conjunto deja de existir, sale de los grupos sin error", {
  d <- gc_grupos(gc_datos(), G = c("edad", "mr:medios"))
  sin <- apply_recipe(d, list(list(op = "mrset_drop", name = "medios")))
  expect_equal(vgroups(sin)$G$vars, "edad")
  sin2 <- apply_recipe(d, list(list(op = "drop", vars = c("tv", "radio"))))                  # el conjunto se queda sin variables
  expect_equal(vgroups(sin2)$G$vars, "edad")
  # al eliminar o renombrar variables, el conjunto sigue en el grupo
  d2 <- apply_recipe(d, list(list(op = "drop", vars = "sexo"), list(op = "rename", var = "edad", to = "anos")))
  expect_equal(vgroups(d2)$G$vars, c("anos", "mr:medios"))
  # un paso de grupos con un conjunto que no está (se quitó su paso del historial) no falla; una variable que falta, sí
  expect_equal(vgroups(gc_grupos(gc_datos(), G = c("edad", "mr:nada")))$G$vars, "edad")
  expect_error(gc_grupos(gc_datos(), G = "nada"), "no existe")
})

test_that("en la lista de Datos, la casilla de un conjunto sirve para agruparlo y ocultarlo", {
  d0 <- gc_datos()
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  anadir <- function(step, ...) { proj$recipe <- c(proj$recipe, list(step)); TRUE }
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE), add_step = anadir, upsert_step = anadir,
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    marcar <- function(claves) session$setInputs(vars__reactable__selected = match(claves, vars_rows(data())$clave))
    n <- 0
    barra <- function(accion, id = "") { n <<- n + 1; session$setInputs(bulk = list(id = id, action = accion, n = n)) }
    html <- function(x) as.character(x$html)

    marcar(c("mr:medios", "edad"))
    h <- html(output$bulk)
    expect_match(h, "1 conjunto"); expect_match(h, "Nuevo grupo con estas variables"); expect_match(h, "Eliminar")
    session$setInputs(vg_name = "G", vg_vars = c("edad", "mr:medios")); session$setInputs(vg_save = 1)
    expect_equal(vgroups(data())$G$vars, c("edad", "mr:medios"))
    expect_match(html(output$vgroups_ui), "1 variable y 1 conjunto")
    expect_match(html(output$vgroups_ui), "m.medios")

    # solo el conjunto: grupos, ocultar y eliminar; nada de renombrar ni cambiar de tipo
    marcar("mr:medios")
    h <- html(output$bulk)
    expect_match(h, "Eliminar"); expect_no_match(h, "Renombrar"); expect_no_match(h, "Cambiar tipo")
    expect_match(h, "Quitar de un grupo")
    barra("remove", "G")
    expect_equal(vgroups(data())$G$vars, "edad")
    barra("add", "G")
    expect_equal(vgroups(data())$G$vars, c("edad", "mr:medios"))
    barra("hide")
    expect_true(mr_is_hidden(mrsets(data())$medios))
    expect_length(hidden_vars(data()), 0)                                       # sus variables no se ocultan
    barra("show")
    expect_false(mr_is_hidden(mrsets(data())$medios))

    # si está en un grupo porque lo están todas sus variables, al quitarlo salen ellas
    session$setInputs(vg_name = "H", vg_vars = c("tv", "radio", "prensa", "sexo")); session$setInputs(vg_save = 2)
    marcar("mr:medios"); barra("remove", "H")
    expect_equal(vgroups(data())$H$vars, "sexo")
  })
})

test_that("en la lista de Datos, «Eliminar» quita los conjuntos marcados (y las variables marcadas con ellos)", {
  d0 <- gc_datos()
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  anadir <- function(step, ...) { proj$recipe <- c(proj$recipe, list(step)); TRUE }
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE), add_step = anadir, upsert_step = anadir,
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    marcar <- function(claves) session$setInputs(vars__reactable__selected = match(claves, vars_rows(data())$clave))
    pasos <- function() vapply(proj$recipe, `[[`, "", "op")

    # solo el conjunto: se quita su definición y sus variables se quedan
    marcar("mr:medios")
    session$setInputs(bulk = list(id = "", action = "drop", n = 1))
    session$setInputs(drop_many_ok = 1)
    expect_length(mrsets(data()), 0)
    expect_true(all(c("tv", "radio", "prensa") %in% names(data())))
    expect_equal(pasos(), "mrset_drop")

    # un conjunto y una de sus variables a la vez: primero el conjunto, después la variable
    proj$recipe <- list()
    session$flushReact()
    marcar(c("mr:medios", "tv"))
    session$setInputs(bulk = list(id = "", action = "drop", n = 2))
    session$setInputs(drop_many_ok = 2)
    expect_length(mrsets(data()), 0)
    expect_false("tv" %in% names(data()))
    expect_true(all(c("radio", "prensa") %in% names(data())))
    expect_equal(pasos(), c("mrset_drop", "drop"))
  })
})

test_that("en el navegador: se marca un conjunto, se hace un grupo con él y el grupo lo lleva a Explorar", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-gconj-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  srv <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
    env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "gconj.sqlite"),
            CARING_HTML_DIR = file.path(storage, "caring")),
    stdout = "|", stderr = "2>&1")
  withr::defer(srv$kill())
  url <- sprintf("http://127.0.0.1:%d", port)
  for (i in 1:60) {
    ok <- tryCatch({ suppressWarnings(readLines(url, warn = FALSE)); TRUE }, error = function(e) FALSE)
    if (ok) break
    Sys.sleep(1)
  }
  expect_true(ok, info = "la aplicación no ha arrancado")
  app <- shinytest2::AppDriver$new(url, name = "gconj", width = 1400, height = 1100, load_timeout = 60000, timeout = 60000)
  withr::defer(app$stop(), priority = "first")
  idle <- function(ms = 1200) app$wait_for_idle(ms)
  js <- function(x) app$get_js(x)
  pulsar <- function(sel, ms = 2500) { js(sprintf("document.querySelector('%s').click()", sel)); idle(ms) }
  poner <- function(id, v) { js(sprintf("document.querySelector('#%s').selectize.addItem('%s')", id, v)); idle(800) }
  recibido <- function(id) unlist(js(sprintf("Shiny.shinyapp.$inputValues['%s']", id)))
  idle()
  app$click("login-guest"); idle(2500)
  app$click("projects-demo"); idle(5000)

  # un conjunto con tres dicotomías del ejemplo
  pulsar("#project-datos-new_mr")
  js("$('#project-datos-mr_name').val('medios').trigger('change')")
  for (v in c("prensa", "tv", "redes_sociales")) poner("project-datos-mr_vars", v)
  idle(1500)
  pulsar("#project-datos-mr_create", 4000)

  # su fila tiene casilla, a la vista
  casilla <- "document.querySelector('#project-datos-vars [data-var=\"mr:medios\"]').closest('.rt-tr').querySelector('input.rt-select-input')"
  expect_true(js(sprintf("(function(){var c=%s; return !!c && getComputedStyle(c).visibility !== 'hidden'})()", casilla)))
  js(paste0(casilla, ".click()")); idle(2000)
  expect_match(js("document.querySelector('.c-bulk').textContent"), "1 conjunto")
  # «Nuevo grupo» lo trae ya puesto
  pulsar("#project-datos-vg_new")
  expect_equal(recibido("project-datos-vg_vars"), "mr:medios")
  js("$('#project-datos-vg_name').val('Medios').trigger('change')")
  poner("project-datos-vg_vars", "edad")
  pulsar("#project-datos-vg_save", 3500)
  expect_match(js("document.querySelector('.c-vgroups-card').textContent"), "m.medios")

  # en Explorar, el grupo trae el conjunto y la variable, sin las tres dicotomías
  app$run_js("Shiny.setInputValue('project-step', 'explorar', {priority: 'event'})"); idle(3000)
  app$set_inputs(`project-explorar-mode` = "two"); idle()
  app$set_inputs(`project-explorar-fs` = "internet", `project-explorar-cs` = "genero"); idle(2000)
  poner("project-explorar-fs_grp", "Medios"); idle(2500)
  expect_equal(recibido("project-explorar-fs"), c("internet", "mr:medios", "edad"))
})
