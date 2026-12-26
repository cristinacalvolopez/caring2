# Datos: ver solo las variables marcadas, y llevarlas puestas a un conjunto de respuesta múltiple

test_that("las claves a la vista siguen a los cambios de los datos", {
  expect_equal(seguir_claves(c("b", "c"), c("a", "b", "c"), c("a", "x", "c")), c("x", "c"))       # cambia de nombre
  expect_equal(seguir_claves("a", c("a", "b"), c("a", "b", "d")), c("a", "d"))                      # una nueva se ve
  expect_equal(seguir_claves(c("a", "b"), c("a", "b", "c"), c("a", "c")), "a")                      # una eliminada se va
  expect_equal(seguir_claves(c("a", "b"), c("a", "b", "c"), c("c", "a", "b")), c("a", "b"))         # reordenar no toca nada
  expect_equal(seguir_claves("mr:m", c("a", "mr:m"), c("a", "mr:n")), "mr:n")                       # un conjunto renombrado
  expect_equal(seguir_claves("a", c("a", "b"), c("a", "b", "d"), nuevas = FALSE), "a")              # las marcadas no crecen
})

test_that("«Ver solo estas» reduce la lista a las marcadas, también en solo lectura", {
  d0 <- data.frame(a = factor(c("x", "y")), b = c(1, 2), c = c("u", "v"), d = c(3, 4))
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  anadir <- function(step, ...) { proj$recipe <- c(proj$recipe, list(step)); TRUE }
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(FALSE), add_step = anadir, upsert_step = anadir,
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    n <- 0
    barra <- function(accion) { n <<- n + 1; session$setInputs(bulk = list(id = "", action = accion, n = n)) }
    html <- function() paste(as.character(output$bulk$html), collapse = "")
    claves <- function() unlist(jsonlite::fromJSON(output$vars, simplifyVector = FALSE)$x$tag$attribs$data$clave)

    session$setInputs(vars__reactable__selected = 2)
    expect_no_match(html(), "Ver solo estas")                     # con una sola no hace falta
    session$setInputs(vars__reactable__selected = c(2, 4))
    expect_match(html(), "Ver solo estas")
    expect_equal(claves(), c("a", "b", "c", "d"))
    barra("solo")
    expect_equal(claves(), c("b", "d"))
    session$setInputs(vars__reactable__selected = c(1, 2))        # la tabla nueva, con las dos marcadas
    expect_match(html(), "se muestran 2 de 4")
    expect_match(html(), "Ver todas")
    # los datos cambian: la renombrada sigue a la vista y la nueva se añade
    proj$recipe <- list(list(op = "rename", var = "d", to = "dd"), list(op = "compute", to = "e", expr = "b * 2"))
    session$flushReact()
    expect_equal(claves(), c("b", "dd", "e"))
    barra("todas")
    expect_equal(claves(), c("a", "b", "c", "dd", "e"))
  })
})

# módulo de Datos sobre cuatro variables, para probar las ventanas de Herramientas
vm_ctx <- function() {
  d0 <- data.frame(a = factor(c("x", "y")), b = c(1, 2), c = c("u", "v"), d = c(3, 4))
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  anadir <- function(step, ...) { proj$recipe <- c(proj$recipe, list(step)); TRUE }
  list(data = data, proj = proj, can_edit = shiny::reactive(TRUE), add_step = anadir, upsert_step = anadir,
       set_recipe = function(r) { proj$recipe <- r; TRUE })
}

test_that("«Renombrar» se aplica a las seleccionadas de ahora, no a las de la vez anterior", {
  ctx <- vm_ctx()
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    html <- function() paste(as.character(output$rx_preview$html), collapse = "")
    session$setInputs(vars__reactable__selected = c(1, 2), t_regex = 1)
    session$setInputs(rx_scope = "sel", rx_pat = "", rx_rep = "_r", rx_all = TRUE, rx_case = FALSE)
    expect_match(html(), "Se aplicará a: a, b.", fixed = TRUE)
    session$setInputs(rx_pat = "$")
    expect_match(html(), "a_r")
    session$setInputs(rx_pat = "")                                        # se cancela y se marcan otras
    session$setInputs(vars__reactable__selected = c(3, 4), t_regex = 2)
    expect_match(html(), "Se aplicará a: c, d.", fixed = TRUE)
    session$setInputs(rx_pat = "$")
    expect_match(html(), "d_r")
    expect_no_match(html(), "a_r")
  })
})

test_that("«Ordenar» las seleccionadas entre sí: las demás no se mueven", {
  ctx <- vm_ctx()
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    session$setInputs(vars__reactable__selected = c(2, 4), t_order = 1)
    session$setInputs(ord_za = 1)
    session$setInputs(ord_save = 1)
    paso <- proj$recipe[[1]]
    expect_equal(paso$vars, c("a", "d", "c", "b"))
    expect_equal(paso$how, "Z → A, entre 2 seleccionadas")
    expect_equal(names(data()), c("a", "d", "c", "b"))
  })
})

test_that("«Ordenar» lleva las seleccionadas al principio o al final", {
  ctx <- vm_ctx()
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    session$setInputs(vars__reactable__selected = c(2, 4), t_order = 1, ord_rx = "")
    session$setInputs(ord_rx_top = 1); session$setInputs(ord_save = 1)
    expect_equal(proj$recipe[[1]]$vars, c("b", "d", "a", "c"))
    expect_equal(proj$recipe[[1]]$how, "seleccionadas al principio")
    session$setInputs(vars__reactable__selected = 1, t_order = 2)               # con una sola también; aquí, «b»
    session$setInputs(ord_rx_bottom = 1); session$setInputs(ord_save = 2)
    expect_equal(proj$recipe[[2]]$vars, c("d", "a", "c", "b"))
    session$setInputs(t_order = 3, ord_rx = "^a")                              # con expresiones, mandan ellas
    session$setInputs(ord_rx_top = 2); session$setInputs(ord_save = 3)
    expect_equal(proj$recipe[[3]]$vars, c("a", "d", "c", "b"))
    expect_equal(proj$recipe[[3]]$how, "por expresiones")
  })
})

test_that("en el navegador: solo las marcadas, y el conjunto se abre con ellas puestas", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-vermar-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  srv <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
    env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "vermar.sqlite"),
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
  app <- shinytest2::AppDriver$new(url, name = "vermar", width = 1400, height = 1000, load_timeout = 60000, timeout = 60000)
  withr::defer(app$stop(), priority = "first")
  idle <- function(ms = 1200) app$wait_for_idle(ms)
  js <- function(x) app$get_js(x)
  tabla <- "Reactable.getInstance('project-datos-vars')"
  idle()
  app$click("login-guest"); idle(2500)
  app$click("projects-demo"); idle(5000)

  a_la_vista <- function() strsplit(js("Array.from(document.querySelectorAll('#project-datos-vars .rt-tbody [data-var]')).map(function(s){return s.getAttribute('data-var')}).join(',')"), ",")[[1]]
  con_casilla <- function() js("Array.from(document.querySelectorAll('#project-datos-vars .rt-tbody .rt-tr')).filter(function(r){var c=r.querySelector('input.rt-select-input'); return c && c.checked}).map(function(r){return r.querySelector('[data-var]').getAttribute('data-var')}).join(',')")
  marcar <- function(i, si = TRUE) { js(sprintf("%s.toggleRowSelected(%d, %s)", tabla, i, tolower(si))); idle(600) }
  barra <- function() js("(document.querySelector('.c-bulk') || {textContent: ''}).textContent.replace(/[ \\n]+/g, ' ').trim()")
  pulsar <- function(texto) { js(sprintf("Array.from(document.querySelectorAll('.c-bulk button')).find(function(b){return b.textContent.trim()==='%s'}).click()", texto)); idle(1500) }

  todas <- a_la_vista()
  elegidas <- todas[c(2, 5, 9)]
  for (i in c(1, 4, 8)) marcar(i)
  pulsar("Ver solo estas")
  expect_equal(a_la_vista(), elegidas)
  expect_equal(con_casilla(), paste(elegidas, collapse = ","))                   # siguen marcadas
  expect_match(barra(), paste0("3 seleccionadas · se muestran 3 de ", length(todas)), fixed = TRUE)

  marcar(0, FALSE)                                                              # desmarcar una no la quita de la vista
  expect_equal(a_la_vista(), elegidas)
  expect_match(barra(), "2 seleccionadas · se muestran 3", fixed = TRUE)
  pulsar("Ver todas")
  expect_equal(a_la_vista(), todas)
  expect_equal(con_casilla(), paste(elegidas[-1], collapse = ","))

  pulsar("Ver solo estas")
  expect_equal(a_la_vista(), elegidas[-1])
  marcar(0, FALSE); marcar(1, FALSE)                                            # sin nada marcado, se puede volver
  expect_match(barra(), "Ver todas", fixed = TRUE)
  pulsar("Ver todas")
  expect_equal(a_la_vista(), todas)
  expect_equal(barra(), "")

  # las casillas siguen tras un cambio en los datos, con la lista entera y con la reducida
  etiquetar <- function(t) {
    js("document.querySelectorAll('#project-datos-vars .rt-tbody .rt-tr-group')[0].querySelector('.rt-td:not(.rt-td-select)').click()"); idle()
    js(sprintf("$('#project-datos-new_label').val('%s').trigger('change'); 1", t)); idle(800)
    js("document.querySelector('#project-datos-save_name').click()"); idle(2500)
  }
  for (i in c(1, 4, 8)) marcar(i)
  etiquetar("Una etiqueta")
  expect_equal(con_casilla(), paste(elegidas, collapse = ","))
  pulsar("Ver solo estas")
  etiquetar("Otra etiqueta")
  expect_equal(a_la_vista(), elegidas)
  expect_equal(con_casilla(), paste(elegidas, collapse = ","))
  expect_match(barra(), "3 seleccionadas · se muestran 3", fixed = TRUE)
  pulsar("✕")
  expect_equal(a_la_vista(), todas)
  expect_equal(barra(), "")

  # el conjunto de respuesta múltiple se abre con las marcadas, en el orden de los datos
  marcar(8); marcar(4)
  js("document.querySelector('#project-datos-new_mr').click()"); idle(2500)
  expect_equal(unlist(js("Shiny.shinyapp.$inputValues['project-datos-mr_vars']")), todas[c(5, 9)])
  expect_match(js("document.querySelector('.modal .selectize-input').textContent"), todas[5], fixed = TRUE)

  # las herramientas para organizar y transformar también
  js("document.querySelector('.modal-footer [data-bs-dismiss]').click()"); idle(1500)
  js(sprintf("%s.toggleAllRowsSelected(false)", tabla)); idle(600)
  for (i in c(1, 4, 8)) marcar(i)                                               # genero (cat.), ingresos (num.), tv (cat.)
  abrir <- function(id) { js(sprintf("document.querySelector('#project-datos-%s').click()", id)); idle(2500) }
  cerrar <- function() { js("document.querySelector('.modal-footer [data-bs-dismiss]').click()"); idle(1500) }
  puestas <- function(id) unlist(js(sprintf("Shiny.shinyapp.$inputValues['project-datos-%s']", id)))
  nota <- function() js("(document.querySelector('.modal .c-fuera') || {textContent: ''}).textContent")
  categoricas <- elegidas[c(1, 3)]
  for (x in list(list("t_type_many", "ct_vars", elegidas), list("t_recode_many", "rm_vars", categoricas), list("t_missing_many", "pv_vars", elegidas),
                 list("t_nalabel_many", "nl_vars", categoricas), list("t_reverse", "rev_vars", elegidas),
                 list("t_index", "ix_vars", elegidas))) {
    abrir(x[[1]])
    expect_equal(puestas(x[[2]]), x[[3]], info = x[[1]])
    if (length(x[[3]]) < 3) expect_match(nota(), elegidas[2], fixed = TRUE, info = x[[1]]) else expect_equal(nota(), "", info = x[[1]])
    cerrar()
  }
  # el cambio de tipo, de principio a fin (con otra variable, para no tocar las de las demás comprobaciones)
  abrir("t_type_many")
  js("var s = document.querySelector('#project-datos-ct_vars').selectize; s.clear(); s.addItem('edad'); 1"); idle(800)
  js("document.querySelectorAll('.modal input[name=\\'project-datos-ct_type\\']')[1].click(); 1"); idle(1200)     # ordinal
  expect_match(js("document.querySelector('.modal').textContent"), "1 variable pasa a ordinal", fixed = TRUE)
  js("document.querySelector('#project-datos-ct_ok').click(); 1"); idle(2500)
  expect_equal(js("document.querySelectorAll('.modal.show').length"), 0)
  expect_match(js("document.querySelector('#project-datos-vars [data-var=edad]').closest('.rt-tr').textContent"), "ordinal", fixed = TRUE)
  # «Renombrar» dice a cuáles se aplica
  abrir("t_regex")
  expect_match(js("document.querySelector('.modal').textContent"), paste("Se aplicará a:", paste(elegidas, collapse = ", ")), fixed = TRUE)
  cerrar()
  # «Ordenar» trae las seleccionadas; con «Todas», la lista entera
  en_lista <- function() js("document.querySelectorAll('.modal .c-ord-list .rank-list-item').length")
  abrir("t_order")
  expect_equal(en_lista(), 3)
  js("document.querySelector('.modal input[value=all]').click()"); idle(1500)
  expect_equal(en_lista(), length(todas))
  js("document.querySelector('.modal input[value=sel]').click()"); idle(1500)
  js("document.querySelector('#project-datos-ord_za').click()"); idle(1500)
  js("document.querySelector('#project-datos-ord_save').click()"); idle(2500)
  esperado <- todas
  esperado[c(2, 5, 9)] <- sort(elegidas, decreasing = TRUE)
  expect_equal(a_la_vista(), esperado)

  # en la barra quedan los grupos, ocultar y eliminar
  js(sprintf("%s.toggleAllRowsSelected(false)", tabla)); idle(600)
  marcar(4); marcar(8)
  expect_no_match(barra(), "Renombrar|Cambiar tipo|Mover")
  expect_match(barra(), "Eliminar", fixed = TRUE)
  # llevarlas al principio desde «Ordenar»: la ventana pasa a enseñar todas y, al guardar, quedan las primeras
  llevar <- esperado[c(5, 9)]
  abrir("t_order")
  js("document.querySelector('#project-datos-ord_rx_top').click()"); idle(2000)
  expect_equal(en_lista(), length(todas))
  expect_equal(js("document.querySelector('.modal input[name=project-datos-ord_scope]:checked').value"), "all")
  js("document.querySelector('#project-datos-ord_save').click()"); idle(2500)
  expect_equal(a_la_vista(), c(llevar, setdiff(esperado, llevar)))

  salida <- srv$read_output()
  expect_false(grepl("(Warning|Aviso): Error|Execution halted|Ejecución interrumpida", salida), info = salida)
})
