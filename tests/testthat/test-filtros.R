# Filtros por líneas: la condición que generan, las alternativas y el panel

f_datos <- function() data.frame(
  edad = c(15, 30, 45, 60, NA), genero = factor(c("Mujer", "Hombre", "Mujer", "Hombre", "Mujer")),
  estudios = factor(c("Primarios", "Secundarios", "Superiores", "Primarios", NA),
                    levels = c("Primarios", "Secundarios", "Superiores"), ordered = TRUE),
  ciudad = c("Salamanca", "Ávila", "Zamora", "salas", NA), ingresos = c(10, 50, 20, 90, 30), gastos = c(8, 10, 15, 20, 5))

casos <- function(lineas, d = f_datos()) which(eval_safe(filtro_expr(lineas, d), d))
l <- function(var, rel, valor = NULL, nexo = "Y", fx = FALSE) list(nexo = nexo, var = var, rel = rel, valor = valor, fx = fx)

test_that("cada relación deja los casos que dice, y los vacíos quedan fuera de las negaciones", {
  expect_equal(casos(list(l("edad", ">=", "30"))), 2:4)
  expect_equal(casos(list(l("edad", "==", "45"))), 3)
  expect_equal(casos(list(l("genero", "==", "Mujer"))), c(1, 3, 5))
  expect_equal(casos(list(l("estudios", "!=", "Primarios"))), 2:3)
  expect_equal(casos(list(l("estudios", "notin", c("Primarios")))), 2:3)
  expect_equal(casos(list(l("estudios", "in", c("Primarios", "Superiores")))), c(1, 3, 4))
  expect_equal(casos(list(l("estudios", ">", "Primarios"))), 2:3)        # orden de las categorías, no alfabético
  expect_equal(casos(list(l("estudios", "<=", "Secundarios"))), c(1, 2, 4))
  expect_equal(casos(list(l("ciudad", "contiene", "SAL"))), c(1, 4))
  expect_equal(casos(list(l("ciudad", "empieza", "za"))), 3)
  expect_equal(casos(list(l("edad", "vacia"))), 5)
  expect_equal(casos(list(l("edad", "novacia"))), 1:4)
  expect_equal(casos(list(l("ingresos", ">", "2 * gastos", fx = TRUE))), c(2, 4, 5))
  expect_error(filtro_expr(list(l("edad", ">", "muchos")), f_datos()), "no es un número")
  expect_error(filtro_expr(list(l("edad", ">", "1) | (2", fx = TRUE)), f_datos()), "no se entiende")
})

test_that("la Y se resuelve antes que la O, y la frase lo dice con paréntesis", {
  ls <- list(l("edad", "<", "20"), l("genero", "==", "Mujer"), l("ingresos", ">", "40", nexo = "O"), l("genero", "==", "Hombre"),
             l("", ""))                                                   # la línea vacía del final no cuenta
  expect_equal(casos(ls), c(1, 2, 4))
  expect_equal(filtro_frase(ls, f_datos()), "(edad < 20 Y genero es «Mujer») O (ingresos > 40 Y genero es «Hombre»)")
})

test_that("en las ordinales, también escrito a mano, mayor y menor siguen el orden de las categorías", {
  d <- f_datos()
  expect_equal(which(eval_safe("estudios > \"Primarios\"", d)), 2:3)
  expect_equal(which(eval_safe("\"Superiores\" > estudios", d)), c(1, 2, 4))
  expect_error(eval_safe("estudios > \"Ninguno\"", d), "no es una categoría")
  expect_equal(which(eval_safe("ciudad < \"T\"", d)), which(d$ciudad < "T"))   # el texto, como siempre
  expect_null(attributes(eval_safe("estudios", d)))
})

test_that("la cabecera sabe cuántos casos hay en total y qué filtros están activos", {
  r <- list(list(op = "filter", expr = "edad > 20", name = "a"), list(op = "filter", expr = "edad < 50", off = TRUE))
  expect_equal(filtro_resumen(f_datos(), r), list(total = 5L, nombre = "a"))
  r[[2]]$off <- NULL
  expect_equal(filtro_resumen(f_datos(), r)$nombre, "a Y edad < 50")
  expect_null(filtro_resumen(f_datos(), list()))
})

test_that("cada resultado de un informe conserva su filtro y dice que es una submuestra", {
  d0 <- read_any(demo_sav()); dir <- withr::local_tempdir()
  joven <- list(op = "filter", expr = "edad < 30", name = "Jóvenes")
  sp <- list(mode = "one", v1 = "genero")
  x <- explore_from_spec(apply_recipe(d0, list(joven)), sp)
  foto <- filtro_foto(d0, list(joven))
  expect_match(foto$nota, "Submuestra «Jóvenes»: [0-9]+ de 1200 casos")
  con <- save_result(dir, "tabla", x$title, list(table = x$table, spec = sp), filtro = foto$filtro, nota = foto$nota)
  sin <- save_result(dir, "tabla", x$title, list(table = x$table, spec = sp), filtro = list(), nota = "")
  total <- function(id) sum(load_result(dir, id)$object$table$n[1:2])
  # ahora está activo otro filtro, y el de «Jóvenes» sin activar: cada uno se rehace con lo suyo
  r <- filtro_anadir(list(joven), list(op = "filter", expr = "genero == \"Mujer\"", name = "Mujeres"))
  refresh_results(dir, apply_recipe(d0, r), recipe_hash(r), original = d0, recipe = r)
  expect_equal(total(con), sum(d0$edad < 30, na.rm = TRUE))
  expect_equal(total(sin), 1200)
  expect_match(load_result(dir, con)$nota, "Jóvenes")
  expect_equal(load_result(dir, sin)$nota, "")
  # borrado el filtro, el resultado sigue siendo de aquella submuestra
  refresh_results(dir, d0, recipe_hash(list()), original = d0, recipe = list())
  expect_equal(total(con), sum(d0$edad < 30, na.rm = TRUE))
  # y el pie sale en lo que se descarga
  doc <- new_document("p", "slides")
  doc$pages[[1]]$elements <- c(doc$pages[[1]]$elements, list(el("result", 10, 10, 400, 300, ref = con)))
  f <- withr::local_tempfile(fileext = ".html"); export_html(dir, doc, f)
  expect_match(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = ""), "Submuestra «Jóvenes»", fixed = TRUE)
  for (ext in c("pptx", "docx")) {
    f <- withr::local_tempfile(fileext = paste0(".", ext))
    get(paste0("export_", ext))(dir, doc, f)
    s <- if (ext == "pptx") officer::pptx_summary(officer::read_pptx(f))$text else officer::docx_summary(officer::read_docx(f))$text
    expect_true(any(grepl("Submuestra «Jóvenes»", s, fixed = TRUE)), info = ext)
  }
})

test_that("un filtro nuevo desactiva los demás; dos activos equivalen a Y", {
  r <- filtro_anadir(list(), list(op = "filter", expr = "edad > 20", name = "a"))
  r <- filtro_anadir(r, list(op = "filter", expr = "genero == \"Mujer\"", name = "b"))
  expect_true(r[[1]]$off)
  expect_equal(nrow(apply_recipe(f_datos(), r)), 3)
  r[[1]]$off <- NULL
  expect_equal(apply_recipe(f_datos(), r)$edad, 45)
  expect_match(step_label(r[[1]]), "a")
  expect_match(recipe_to_code(r), "subset(datos, edad > 20)", fixed = TRUE)
})

test_that("en el navegador: se construyen líneas, se guarda con nombre, se desactiva y se vuelve a editar", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-filtros-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  srv <- processx::process$new(file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
    env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "f.sqlite"),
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
  app <- shinytest2::AppDriver$new(url, name = "filtros", width = 1400, height = 1000, load_timeout = 60000, timeout = 60000)
  withr::defer(app$stop(), priority = "first")
  idle <- function(ms = 1200) app$wait_for_idle(ms)
  js <- function(x) app$get_js(x)
  foto <- function(n) if (nzchar(Sys.getenv("CARING_FOTOS"))) app$get_screenshot(file.path(Sys.getenv("CARING_FOTOS"), n), delay = 1)
  idle()
  app$click("login-guest"); idle(2500)
  app$click("projects-demo"); idle(5000)
  app$set_inputs(`project-datos-view` = "filtro"); idle(2500)

  elegir <- function(id, v) { app$run_js(sprintf("document.querySelector('#project-datos-%s').selectize.addItem('%s')", id, v)); idle(1500) }
  opcion <- function(id, v) { app$run_js(sprintf("$('#project-datos-%s').val('%s').trigger('change')", id, v)); idle(1500) }
  n_lineas <- function() js("document.querySelectorAll('.c-filtro-linea').length")
  texto <- function(id) js(sprintf("(document.querySelector('#project-datos-%s')||{}).textContent || ''", id))
  errores <- function() js("document.querySelectorAll('.shiny-output-error:not(.shiny-output-error-shiny\\.silent\\.error)').length")

  expect_equal(n_lineas(), 1)
  elegir("fl_var_1", "edad")
  opcion("fl_rel_1", ">=")
  elegir("fl_val_1", "40")
  expect_equal(n_lineas(), 2)                                       # al completarla aparece otra
  elegir("fl_var_2", "genero")
  elegir("fl_val_2", "Mujer")
  expect_equal(n_lineas(), 3)
  expect_match(texto("fl_vista"), "edad \u2265 40 Y genero es «Mujer»")
  opcion("fl_nx_2", "O")
  expect_match(texto("fl_vista"), "edad \u2265 40 O genero")
  app$set_inputs(`project-datos-fl_nombre` = "Mayores o mujeres"); idle()
  foto("1-lineas.png")
  app$click("project-datos-fl_guardar"); idle(3500)
  expect_match(texto("fl_lista"), "Mayores o mujeres")
  expect_equal(n_lineas(), 1)                                       # el formulario queda limpio

  # un segundo filtro, escrito a mano: el primero queda sin activar
  app$set_inputs(`project-datos-fl_modo` = "texto"); idle()
  app$set_inputs(`project-datos-fl_texto` = "edad < 30", `project-datos-fl_nombre` = "Jóvenes"); idle()
  app$click("project-datos-fl_guardar"); idle(3500)
  marcas <- function() unlist(js("Array.from(document.querySelectorAll('#project-datos-fl_lista input[type=checkbox]')).map(function(e){return e.checked})"))
  expect_equal(marcas(), c(FALSE, TRUE))

  # la cabecera: total y filtro activo; sin «Compartir», y «Código R» y «Descargar datos» solo en Datos
  cabecera <- function() js("document.querySelector('#project-status').textContent")
  visible <- function() js("(function(){var e=document.querySelector('#project-code'); return !!e && e.offsetParent !== null})()")
  expect_match(cabecera(), "^1200 casos \\(Jóvenes: [0-9]+\\) · 16 variables")
  expect_true(visible())
  expect_null(js("document.querySelector('#project-share')"))
  foto("3-cabecera.png")
  app$run_js("Shiny.setInputValue('project-step', 'explorar', {priority: 'event'})"); idle(3000)
  expect_false(visible())
  foto("4-tablas.png")
  app$run_js("Shiny.setInputValue('project-step', 'datos', {priority: 'event'})"); idle(3000)
  expect_true(visible())

  app$run_js("document.querySelector('#project-datos-fl_lista input[type=checkbox]').click()"); idle(3500)
  expect_equal(marcas(), c(TRUE, TRUE))
  app$run_js("document.querySelector('#project-datos-fl_lista input[type=checkbox]').click()"); idle(3500)
  expect_equal(marcas(), c(FALSE, TRUE))

  # volver a editar el primero: salen sus líneas como se dejaron
  app$run_js("document.querySelectorAll('#project-datos-fl_lista a')[0].click()"); idle(4000)
  expect_equal(n_lineas(), 3)
  expect_match(texto("fl_vista"), "edad \u2265 40 O genero es «Mujer»")
  foto("2-editar.png")
  app$click("project-datos-fl_cancelar"); idle(2500)
  expect_equal(n_lineas(), 1)
  expect_equal(errores(), 0)
})
