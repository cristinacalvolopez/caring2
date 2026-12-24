# Pasar a la variable anterior o siguiente desde el editor de variables

test_that("el editor de variables lleva los botones de anterior y siguiente", {
  d0 <- data.frame(a = factor(c("x", "y")), b = c(1, 2), c = c("u", "v"))
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE),
              add_step = function(step) { proj$recipe <- c(proj$recipe, list(step)); TRUE },
              upsert_step = function(step, same = NULL) { proj$recipe <- c(proj$recipe, list(step)); TRUE },
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    expect_no_match(paste(as.character(output$editor$html), collapse = ""), "c-vnav")     # sin variable abierta, no hay botones
    session$setInputs(pick = "b")
    html <- paste(as.character(output$editor$html), collapse = "")
    expect_match(html, "c-vnav", fixed = TRUE)
    expect_match(html, 'data-var="b"', fixed = TRUE)
    expect_match(html, 'data-table="', fixed = TRUE)
    expect_match(html, 'aria-label="Variable anterior"', fixed = TRUE)
    expect_match(html, 'aria-label="Variable siguiente"', fixed = TRUE)
  })
})

test_that("recorrer las variables en el navegador: orden de la tabla, marcadas y páginas", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-nav-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  srv <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
    env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "nav.sqlite"),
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
  app <- shinytest2::AppDriver$new(url, name = "nav", width = 1400, height = 1000, load_timeout = 60000, timeout = 60000)
  withr::defer(app$stop(), priority = "first")
  idle <- function(ms = 1200) app$wait_for_idle(ms)
  js <- function(x) app$get_js(x)
  tabla <- "Reactable.getInstance('project-datos-vars')"
  idle()
  app$click("login-guest"); idle(2500)
  app$click("projects-demo"); idle(5000)

  abrir <- function(i) { js(sprintf("document.querySelectorAll('#project-datos-vars .rt-tbody .rt-tr-group')[%d].querySelector('.rt-td:not(.rt-td-select)').click()", i)); idle() }
  pulsar <- function(dir) { js(sprintf("document.querySelector('.c-vnav [data-dir=\"%d\"]').click()", dir)); idle() }
  abierta <- function() js("document.querySelector('.c-vnav').getAttribute('data-var')")
  posicion <- function() js("document.querySelector('.c-vnav-pos').textContent")
  desactivado <- function(dir) js(sprintf("document.querySelector('.c-vnav [data-dir=\"%d\"]').disabled", dir))
  orden <- function() strsplit(js("Array.from(document.querySelectorAll('#project-datos-vars .rt-tbody [data-var]')).map(function(s){return s.getAttribute('data-var')}).join(',')"), ",")[[1]]

  # Sin marcar nada: las variables de la lista, una a una; en los extremos el botón se desactiva
  nombres <- orden()
  abrir(0)
  expect_equal(abierta(), nombres[1]); expect_true(desactivado(-1)); expect_false(desactivado(1))
  expect_equal(posicion(), paste0("1 de ", length(nombres)))
  pulsar(1); expect_equal(abierta(), nombres[2]); expect_false(desactivado(-1))
  pulsar(-1); expect_equal(abierta(), nombres[1])

  # Al pasar de una variable a otra se queda en la pestaña del editor en que estaba
  pestana <- function() js("document.querySelector('#project-datos-etab .nav-link.active').getAttribute('data-value')")
  elegir <- function(p) { js(sprintf("document.querySelector('#project-datos-etab a[data-value=\"%s\"]').click()", p)); idle(600) }
  expect_equal(pestana(), "nombre")
  elegir("type"); pulsar(1); expect_equal(pestana(), "type")
  elegir("missing"); pulsar(1); expect_equal(pestana(), "missing")
  pulsar(-1); expect_equal(pestana(), "missing")
  abrir(5); elegir("cats"); pulsar(1)                       # internet -> redes_sociales: las dos son categóricas
  expect_equal(abierta(), nombres[7]); expect_equal(pestana(), "cats")
  pulsar(-1); pulsar(-1)                                    # internet -> ingresos (numérica): no tiene «Categorías»
  expect_equal(abierta(), nombres[5]); expect_equal(pestana(), "nombre")

  # El recorrido sigue el orden en que se ve la tabla (aquí, ordenada por nombre de la Z a la A)
  cab <- "document.querySelector('#project-datos-vars .rt-th[role=columnheader]:nth-child(2)').click()"
  js(cab); idle(800); js(cab); idle(800)
  z_a <- orden()
  expect_equal(z_a, sort(nombres, decreasing = TRUE))
  abrir(2); pulsar(1); expect_equal(abierta(), z_a[4])
  js(paste0(tabla, ".setSortBy([])")); idle(500)

  # La búsqueda también cuenta
  js("Reactable.setSearch('project-datos-vars', 'ed')"); idle(800)
  buscadas <- orden()
  expect_lt(length(buscadas), length(nombres))
  abrir(0); expect_equal(posicion(), paste0("1 de ", length(buscadas)))
  js("Reactable.setSearch('project-datos-vars', '')"); idle(500)

  # Con dos o más marcadas con la casilla, solo se recorren las marcadas
  js(sprintf("%s.toggleRowSelected(1, true); %s.toggleRowSelected(4, true); %s.toggleRowSelected(8, true)", tabla, tabla, tabla)); idle(800)
  marcadas <- nombres[c(2, 5, 9)]
  abrir(4); expect_equal(abierta(), marcadas[2]); expect_equal(posicion(), "2 de 3 marcadas")
  pulsar(1); expect_equal(abierta(), marcadas[3]); expect_true(desactivado(1))
  pulsar(-1); pulsar(-1); expect_equal(abierta(), marcadas[1]); expect_true(desactivado(-1))
  abrir(2)                                                  # una abierta que no está entre las marcadas
  expect_equal(posicion(), "– de 3 marcadas")
  pulsar(1); expect_equal(abierta(), marcadas[2])           # salta a la primera marcada posterior
  # con una sola marcada vuelve a recorrer toda la lista
  js(sprintf("%s.toggleRowSelected(1, false); %s.toggleRowSelected(4, false)", tabla, tabla)); idle(800)
  abrir(2); expect_equal(posicion(), paste0("3 de ", length(nombres)))
  js(sprintf("%s.toggleAllRowsSelected(false)", tabla)); idle(500)

  # Con más de 40 variables, la tabla cambia de página para mostrar la fila abierta
  for (i in 1:25) {
    js(sprintf("Shiny.setInputValue('project-datos-nv_name', 'nv%02d'); Shiny.setInputValue('project-datos-nv_expr', 'edad'); Shiny.setInputValue('project-datos-nv_label', '')", i))
    js("Shiny.setInputValue('project-datos-nv_create', Math.random(), {priority: 'event'})"); idle(600)
  }
  idle(2000)
  pagina <- function() js("Reactable.getState('project-datos-vars').page")
  expect_equal(js("Reactable.getState('project-datos-vars').pages"), 2)
  abrir(39); expect_equal(pagina(), 0)
  pulsar(1); expect_equal(pagina(), 1); expect_equal(posicion(), paste0("41 de ", length(nombres) + 25))
  expect_equal(js("document.querySelectorAll('#project-datos-vars .c-row-current').length"), 1)   # la fila abierta se ve marcada
  pulsar(-1); expect_equal(pagina(), 0)

  salida <- srv$read_output()
  expect_false(grepl("(Warning|Aviso): Error|Execution halted|Ejecución interrumpida", salida), info = salida)
})
