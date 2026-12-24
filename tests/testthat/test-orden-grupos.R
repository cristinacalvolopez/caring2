# El orden de las variables de un grupo: el que se le da al definirlo es el que tienen al añadirlo a una caja

og_datos <- function() {
  d <- data.frame(a = factor(c("x", "y")), b = c(1, 2), c = factor(c("u", "v")), d = c(3, 4))
  apply_recipe(d, list(
    list(op = "mrset", name = "conj", label = "Conjunto", type = "dicotomias", vars = c("a", "c"), value = "x"),
    list(op = "vgroups", groups = list(list(name = "G", vars = c("d", "c", "b", "a")),
                                       list(name = "H", vars = c("b", "d"))))))
}

test_that("las variables de un grupo salen en el orden del grupo, no en el de los datos", {
  d <- og_datos()
  expect_equal(vgroup_vars(d, "G"), c("d", "c", "b", "a"))
  expect_equal(vgroup_vars(d, c("H", "G")), c("b", "d", "c", "a"))          # varios: uno tras otro, sin repetir
  expect_equal(vgroup_vars(d, "nada"), character())
})

test_that("en Explorar, un grupo añade en su orden, con cada conjunto antes de la primera de sus variables", {
  d <- og_datos()
  opciones <- c("mr:conj", "a", "b", "c", "d")                               # orden de la lista: el de los datos
  expect_equal(explorar_grupo_claves(d, "G", opciones), c("d", "mr:conj", "c", "b", "a"))
  expect_equal(explorar_grupo_claves(d, "G", opciones, solo_cat = TRUE), c("mr:conj", "c", "a"))
  expect_equal(explorar_grupo_claves(d, "H", opciones), c("b", "d"))
})

test_that("al abrir una caja, las elegidas van delante en su orden", {
  ch <- c(Uno = "a", Dos = "b", Tres = "c", Cuatro = "d")
  expect_equal(elegidas_primero(ch, c("c", "a")), c(Tres = "c", Uno = "a", Dos = "b", Cuatro = "d"))
  expect_equal(elegidas_primero(ch, character()), ch)
  expect_equal(elegidas_primero(ch, NULL), ch)
  expect_equal(elegidas_primero(ch, c("z", "b")), c(Dos = "b", Uno = "a", Tres = "c", Cuatro = "d"))
})

test_that("en el navegador: el orden del grupo se guarda, se ve al editarlo y llega a las cajas", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-orden-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  srv <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
    env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "orden.sqlite"),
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
  app <- shinytest2::AppDriver$new(url, name = "orden", width = 1400, height = 1100, load_timeout = 60000, timeout = 60000)
  withr::defer(app$stop(), priority = "first")
  idle <- function(ms = 1200) app$wait_for_idle(ms)
  js <- function(x) app$get_js(x)
  idle()
  app$click("login-guest"); idle(2500)
  app$click("projects-demo"); idle(5000)

  poner <- function(id, v) { js(sprintf("document.querySelector('#%s').selectize.addItem('%s')", id, v)); idle(800) }
  recibido <- function(id) unlist(js(sprintf("Shiny.shinyapp.$inputValues['%s']", id)))   # lo que recibe la aplicación
  rectangulos <- function(id) unlist(js(sprintf(
    "Array.from(document.querySelectorAll('#%s + .selectize-control .item')).map(function(e){return e.getAttribute('data-value')})", id)))
  grupo <- c("region", "ingresos", "genero", "edad")                         # al revés que en los datos

  # definir el grupo
  js("document.querySelector('#project-datos-vg_new').click()"); idle(2000)
  js("$('#project-datos-vg_name').val('G').trigger('change')")
  for (v in grupo) poner("project-datos-vg_vars", v)
  expect_equal(recibido("project-datos-vg_vars"), grupo)
  js("document.querySelector('#project-datos-vg_save').click()"); idle(3000)
  # al volver a editarlo se ve en su orden
  js("Shiny.setInputValue('project-datos-vg_action', {id: 'G', action: 'edit'}, {priority: 'event'})"); idle(2500)
  expect_equal(rectangulos("project-datos-vg_vars"), grupo)
  expect_equal(recibido("project-datos-vg_vars"), grupo)
  js("document.querySelector('.modal-footer [data-bs-dismiss], .modal-footer [data-dismiss]').click()"); idle(1500)

  # una herramienta de Datos, con la caja vacía
  js("document.querySelector('#project-datos-t_index').click()"); idle(2500)
  poner("project-datos-ix_vars_grp", "G"); idle(1500)
  expect_equal(rectangulos("project-datos-ix_vars"), grupo)
  expect_equal(recibido("project-datos-ix_vars"), grupo)
  js("document.querySelector('.modal-footer [data-bs-dismiss], .modal-footer [data-dismiss]').click()"); idle(1500)

  # Explorar: detrás de lo que ya había, en el orden del grupo
  app$run_js("Shiny.setInputValue('project-step', 'explorar', {priority: 'event'})"); idle(3000)
  app$set_inputs(`project-explorar-mode` = "two"); idle()
  app$set_inputs(`project-explorar-fs` = "internet", `project-explorar-cs` = "internet"); idle(2000)
  poner("project-explorar-fs_grp", "G"); idle(2000)
  expect_equal(recibido("project-explorar-fs"), c("internet", grupo))
  poner("project-explorar-cs_grp", "G"); idle(2000)                          # en columnas, solo las categóricas
  expect_equal(recibido("project-explorar-cs"), c("internet", "region", "genero"))

  # una variable del grupo que ya estaba en la caja no se queda delante: el grupo entra junto y en su orden
  caja <- function(k, v) app$run_js(sprintf("document.querySelector('#project-explorar-%s').selectize.setValue([%s])", k,
                                            paste0("'", v, "'", collapse = ",")))
  caja("cs", c("genero", "internet")); idle(2500)
  poner("project-explorar-cs_grp", "G"); idle(2500)
  expect_equal(recibido("project-explorar-cs"), c("internet", "region", "genero"))

  # dos cambios seguidos, sin esperar la respuesta: la aplicación no reescribe lo elegido
  for (espera in c(0, 80)) {
    caja("cs", "genero"); idle(2500)
    app$run_js(sprintf("var s=document.querySelector('#project-explorar-cs').selectize; s.setValue(['habitat','genero']); setTimeout(function(){ s.setValue(['region','educacion']); }, %d)", espera))
    Sys.sleep(1); idle(3000)
    expect_equal(recibido("project-explorar-cs"), c("region", "educacion"), info = paste(espera, "ms"))
    expect_equal(rectangulos("project-explorar-cs"), c("region", "educacion"), info = paste(espera, "ms"))
  }

  # el aspa de arriba a la derecha quita todas, y solo se ve cuando hay alguna
  aspa <- "#project-explorar-cs + .selectize-control .c-vaciar"
  visible <- function() js(sprintf("(function(){var e=document.querySelector('%s'); return !!e && e.offsetParent !== null})()", aspa))
  expect_true(visible())
  js(sprintf("document.querySelector('%s').click()", aspa)); idle(2500)
  expect_length(recibido("project-explorar-cs"), 0)
  expect_length(rectangulos("project-explorar-cs"), 0)
  expect_false(visible())
  # y con la caja recién vaciada, el grupo entra en su orden a la primera
  poner("project-explorar-cs_grp", "G"); idle(2500)
  expect_equal(recibido("project-explorar-cs"), c("region", "genero"))
  expect_true(visible())

  # «Tres variables» usa las mismas cajas, y al volver se conservan
  antes <- recibido("project-explorar-cs")
  app$set_inputs(`project-explorar-mode` = "three"); idle(2500)
  expect_equal(recibido("project-explorar-cs"), antes)
  app$set_inputs(`project-explorar-mode` = "two"); idle(2500)
  expect_equal(recibido("project-explorar-cs"), antes)

  salida <- srv$read_output()
  expect_false(grepl("(Warning|Aviso): Error|Execution halted|Ejecución interrumpida", salida), info = salida)
})
