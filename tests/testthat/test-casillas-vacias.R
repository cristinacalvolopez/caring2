# Una casilla numérica vacía llega como NA (no como NULL): no puede dar errores ni guardarse

test_that("al recodificar con «Número de grupos» vacío no hay error y se guardan los grupos que se ven", {
  d0 <- data.frame(e = factor(c("a", "b", "c", "d")), f = factor(c("a", "b", "c", "d")))
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  anadir <- function(step, ...) { proj$recipe <- c(proj$recipe, list(step)); TRUE }
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE), add_step = anadir, upsert_step = anadir,
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  # el error que daba: seq_len(NA)
  sin_error <- function(x) { r <- tryCatch({ x; "" }, error = function(e) conditionMessage(e)); expect_no_match(r, "seq_len") }
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    ultimo <- function() proj$recipe[[length(proj$recipe)]]
    session$setInputs(pick = "e", ngroups = 3)
    sin_error(output$recode_groups)
    session$setInputs(ngroups = NA_integer_)
    sin_error(output$recode_groups)
    session$setInputs(grp_1 = c("a", "b"), grp_3 = "c", gname_1 = "AB", gname_3 = "C", others = "na", recode_name = "e_r")
    session$setInputs(do_recode = 1)
    expect_equal(ultimo()$op, "recode")
    expect_equal(vapply(ultimo()$groups, `[[`, "", "name"), c("AB", "C"))       # el tercer grupo, que se veía, cuenta

    session$setInputs(rm_vars = c("e", "f"), rm_ngroups = 3)
    sin_error(output$rm_body)
    session$setInputs(rm_ngroups = NA_integer_)
    sin_error(output$rm_body)
    session$setInputs(rm_grp_3 = "d", rm_gname_3 = "D", rm_suffix = "_x", rm_others = "na")
    session$setInputs(rm_ok = 1)
    expect_equal(ultimo()$op, "recode_many")
    expect_equal(vapply(ultimo()$groups, `[[`, "", "name"), "D")
  })
})

test_that("en Ajustes, una casilla vacía no borra el valor que había", {
  con <- local_storage()
  set_setting(con, "max_mb", 300); set_setting(con, "cuota_mb", 500); set_setting(con, "inactivas_anios", 3)
  state <- shiny::reactiveValues(user = list(id = "u1", rol = "admin"), page = "admin")
  shiny::testServer(mod_admin_server, args = list(con = con, state = state, base_url = function() "http://x"), {
    session$setInputs(s_registro = TRUE, s_verificar = FALSE, s_max = NA_integer_, s_cuota = NA_integer_,
                      s_invitados = 12, s_inactivas = NA_integer_)
    session$setInputs(save_settings = 1)
  })
  expect_equal(get_setting(con, "max_mb"), 300)
  expect_equal(get_setting(con, "cuota_mb"), 500)                   # antes quedaba "NA" y fallaban las subidas
  expect_equal(get_setting(con, "invitados_horas"), 12)
  expect_equal(get_setting(con, "inactivas_anios"), 3)
})

test_that("en el navegador: borrar «Número de grupos» no da errores en la consola ni cierra la sesión", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-vacias-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  srv <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
    env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "vacias.sqlite"),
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
  app <- shinytest2::AppDriver$new(url, name = "vacias", width = 1400, height = 1100, load_timeout = 60000, timeout = 60000)
  withr::defer(app$stop(), priority = "first")
  idle <- function(ms = 1200) app$wait_for_idle(ms)
  js <- function(x) app$get_js(x)
  pulsar <- function(sel) { js(sprintf("document.querySelector('%s').click()", sel)); idle(2500) }
  escribir <- function(id, v) { js(sprintf("$('#project-datos-%s').val('%s').trigger('change')", id, v)); idle(1500) }
  grupos <- function(id) js(sprintf("document.querySelectorAll('input[id^=\"project-datos-%s\"]').length", id))
  conectada <- function() js("!document.querySelector('#shiny-disconnected-overlay')")
  idle()
  app$click("login-guest"); idle(2500)
  app$click("projects-demo"); idle(5000)

  # el editor de una variable categórica
  app$run_js("Shiny.setInputValue('project-datos-pick', 'educacion', {priority: 'event'})"); idle(2500)
  pulsar("#project-datos-etab a[data-value=\"recode\"]")
  escribir("ngroups", "3"); expect_equal(grupos("gname_"), 3)
  escribir("ngroups", ""); expect_equal(grupos("gname_"), 3)                  # se deja lo que había
  escribir("ngroups", "4"); expect_equal(grupos("gname_"), 4)
  escribir("ngroups", "")
  app$run_js("Shiny.setInputValue('project-datos-grp_1', ['Sin estudios', 'Secundaria'])")
  js("$('#project-datos-recode_name').val('educa_r').trigger('change')"); idle(800)
  pulsar("#project-datos-do_recode")                                           # guardar con la casilla vacía
  expect_true(conectada())
  expect_true(js("!!document.querySelector('#project-datos-vars [data-var=\"educa_r\"]')"))

  # «Recodificar varias variables»
  js("document.querySelector('#project-datos-t_recode_many').click()"); idle(2500)
  for (v in c("internet", "redes_sociales")) { js(sprintf("document.querySelector('#project-datos-rm_vars').selectize.addItem('%s')", v)); idle(800) }
  idle(1500)
  escribir("rm_ngroups", "3"); expect_equal(grupos("rm_gname_"), 3)
  escribir("rm_ngroups", ""); expect_equal(grupos("rm_gname_"), 3)
  app$run_js("Shiny.setInputValue('project-datos-rm_grp_1', ['Sí'])"); idle(500)
  pulsar("#project-datos-rm_ok")
  expect_true(conectada())

  salida <- srv$read_output()
  expect_false(grepl("(Warning|Aviso): Error|Execution halted|Ejecución interrumpida", salida), info = salida)
})
