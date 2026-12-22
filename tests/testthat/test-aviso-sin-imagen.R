# Si Chrome no puede crear la imagen de un resultado (red o tabla), se avisa en pantalla y queda el motivo

test_that("la captura de una red que falla deja el motivo y devuelve NULL", {
  testthat::local_mocked_bindings(webshot = function(...) stop("Chrome crashed"), .package = "webshot2")
  png <- tempfile(fileext = ".png")
  res <- suppressMessages(net_render_png(file.path(tempdir(), "red.html"), png))
  expect_null(res)
  expect_false(file.exists(png))
  expect_type(png_ultimo_error(), "character")
  expect_match(png_ultimo_error(), "detalle técnico")
})

test_that("una tabla cuya imagen no se puede crear deja el motivo", {
  testthat::local_mocked_bindings(save_as_image = function(...) stop("Could not find chrome"), .package = "flextable")
  png <- tempfile(fileext = ".png")
  res <- suppressMessages(save_table_png(data.frame(a = 1), "Tabla", png))
  expect_null(res)
  expect_false(file.exists(png))
  expect_match(png_ultimo_error(), "Chrome o Chromium")              # explicado en español
  expect_match(png_ultimo_error(), "Could not find chrome")          # y con el detalle técnico
})

test_that("avisar_sin_imagen avisa solo si falta la imagen", {
  .caring$png_error <- "No se ha encontrado Chrome o Chromium (detalle técnico: x)."
  ok <- tempfile(fileext = ".png"); writeLines("x", ok)
  shiny::testServer(function(input, output, session) {}, {
    expect_true(avisar_sin_imagen(NULL, "La red"))
    expect_true(avisar_sin_imagen(file.path(tempdir(), "no-hay.png"), "La tabla"))
    expect_false(avisar_sin_imagen(ok, "La red"))
  })
  .caring$png_error <- NULL
})

test_that("el editor de informes explica el recuadro gris de un resultado sin imagen", {
  js <- paste(readLines(app_file("www", "editor.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(js, "sin imagen: no se pudo crear al añadirlo", fixed = TRUE)
})

test_that("al añadir una red cuya imagen sí se crea no se avisa de que falta (el aviso mira la imagen antes de borrarla)", {
  d <- read_any(demo_sav())
  dir <- withr::local_tempdir()
  proj <- shiny::reactiveValues(recipe = list(), original = d, dir = dir)
  ctx <- list(data = shiny::reactive(d), proj = proj, state = shiny::reactiveValues(redes_preset = NULL),
              can_edit = shiny::reactive(TRUE), results_changed = function() NULL)
  # Chrome «funciona»: la red deja su imagen donde se le pide
  testthat::local_mocked_bindings(net_render = function(net, html_file, png_file = NULL) {
    writeLines("<html></html>", html_file); writeBin(as.raw(1:10), png_file)
    list(html = html_file, png = png_file)
  })
  visto <- list()
  testthat::local_mocked_bindings(avisar_sin_imagen = function(png, que = "") {
    visto[[length(visto) + 1]] <<- list(que = que, hay = !is.null(png) && file.exists(png))
    invisible(!(!is.null(png) && file.exists(png)))
  })
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    session$setInputs(type = "coincidencias", vars = c("genero", "internet", "prensa"), pmax = 0.5, go = 1)
    session$setInputs(add = 1)
  })
  expect_equal(length(visto), 1)
  expect_equal(visto[[1]]$que, "La red")
  expect_true(visto[[1]]$hay)                                       # la imagen existe cuando se comprueba
  expect_equal(length(list_results(dir)), 1)
})

test_that("al añadir una tabla de Analizar con su imagen creada no se avisa de que falta", {
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")
  visto <- list()
  testthat::local_mocked_bindings(avisar_sin_imagen = function(png, que = "") {
    hay <- !is.null(png) && file.exists(png)
    visto[[length(visto) + 1]] <<- hay
    invisible(!hay)
  })
  dir <- withr::local_tempdir()
  r <- probar_tabla_modulo(list(type = "coincidencias", vars = c("genero", "educacion", "internet", "prensa"), pmax = 0.5, otros = c("Jaccard", "odds")),
                           list(frecuencias = NULL), dir)
  expect_length(r$res, 1)
  expect_equal(unlist(visto), TRUE)
})
