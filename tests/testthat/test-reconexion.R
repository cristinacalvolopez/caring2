# Tras un corte de conexión o una recarga se vuelve al mismo sitio (Chrome sin ventana).

test_that("al volver a conectar se sigue en el mismo proyecto, paso y opción", {
  skip_on_cran()
  skip_if_not_installed("chromote")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-recon-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  url <- sprintf("http://127.0.0.1:%d", port)
  registro <- file.path(storage, "servidor.log")
  srv <- NULL
  arrancar <- function() {
    srv <<- processx::process$new(
      file.path(R.home("bin"), "Rscript"),
      c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
      env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "e2e.sqlite"),
              CARING_HTML_DIR = file.path(storage, "caring")),
      stdout = registro, stderr = "2>&1")
    for (i in 1:60) {
      if (tryCatch({ suppressWarnings(readLines(url, warn = FALSE)); TRUE }, error = function(e) FALSE)) return()
      Sys.sleep(1)
    }
    stop("la aplicación no ha arrancado")
  }
  arrancar()
  withr::defer(srv$kill())

  b <- chromote::ChromoteSession$new(width = 1400, height = 900)
  withr::defer(b$close())
  js <- function(x) b$Runtime$evaluate(x, returnByValue = TRUE)$result$value
  espera <- function(condicion, segundos = 30) {
    for (i in seq_len(segundos * 4)) {
      if (isTRUE(tryCatch(js(condicion), error = function(e) FALSE))) return(TRUE)   # falla mientras recarga
      Sys.sleep(.25)
    }
    FALSE
  }
  pulsa <- function(sel) {
    expect_true(espera(sprintf("!!document.querySelector(\"%s\")", sel)), info = sel)
    js(sprintf("document.querySelector(\"%s\").click()", sel))
  }
  menu <- function(paso, valor) {
    pulsa(sprintf(".c-step[data-step='%s']", paso))
    pulsa(sprintf(".c-step[data-step='%s'] + .dropdown-menu [data-value='%s']", paso, valor))
  }
  guardado <- function(campo, valor) espera(sprintf(
    "(JSON.parse(sessionStorage.getItem('caring_lugar')) || {}).%s === '%s'", campo, valor))
  en_paso <- function(paso, condicion) espera(sprintf(
    "!document.getElementById('c-offline') && !!document.querySelector(\".c-step.active[data-step='%s']\") && %s",
    paso, condicion))
  marcado <- function(id, valor) sprintf("(document.querySelector('input[name=%s]:checked') || {}).value === '%s'", id, valor)
  cortar <- function() {
    js("Shiny.shinyapp.$socket.close()")
    expect_true(espera("!!document.getElementById('c-offline')"), info = "no sale el aviso de conexión perdida")
  }

  b$Page$navigate(url)
  pulsa("#login-guest.shiny-bound-input")
  pulsa("#projects-demo.shiny-bound-input")
  expect_true(espera("!!document.querySelector('#project-datos-vars .rt-tbody')"))
  pulsa(".c-tour-pop .btn-link-c")                      # «Saltar la visita»

  # Corte en Tablas, con «Dos variables»: el aviso y, al reconectar, el mismo sitio
  menu("explorar", "two")
  expect_true(guardado("opcion", "two"))
  nombre <- js("document.getElementById('project-name').textContent")
  cortar()
  expect_match(js("document.getElementById('c-offline').textContent"), "Se ha perdido la conexión")
  pulsa("#c-offline button")
  expect_true(en_paso("explorar", marcado("project-explorar-mode", "two")))
  expect_true(espera(sprintf("document.getElementById('project-name').textContent === '%s'", nombre)))

  # Recargar la página hace lo mismo: Análisis, con el tipo elegido
  menu("redes", "coincidencias")
  expect_true(guardado("opcion", "coincidencias"))
  js("location.reload()"); Sys.sleep(1)
  expect_true(en_paso("redes", "(document.getElementById('project-redes-type') || {}).value === 'coincidencias'"))

  # Datos, en la tabla de casos
  menu("datos", "casos")
  expect_true(guardado("opcion", "casos"))
  js("location.reload()"); Sys.sleep(1)
  expect_true(en_paso("datos", marcado("project-datos-view", "casos")))

  # Informes: el documento abierto, aunque no sea el primero de la lista
  menu("informes", "slides")
  expect_true(espera("!!document.querySelector('.ed-active')"))
  menu("informes", "report")
  expect_true(espera("Object.keys(document.getElementById('project-informes-doc').selectize.options).length === 2"))
  Sys.sleep(2)
  otro <- js("(function(){ var s = document.getElementById('project-informes-doc').selectize;
    var ids = Array.from(s.$dropdown_content[0].querySelectorAll('[data-value]')).map(function(o){return o.dataset.value});
    var id = Object.keys(s.options).filter(function(k){return k !== s.getValue()})[0]; s.setValue(id); return id; })()")
  expect_true(guardado("opcion", otro))
  js("location.reload()"); Sys.sleep(1)
  expect_true(en_paso("informes", sprintf(
    "(document.getElementById('project-informes-doc') || {}).value === '%s' && !!document.querySelector('.ed-active')", otro)))

  # Con el servidor parado, el aviso lo dice y no se recarga; cuando vuelve, se reconecta donde estaba
  menu("explorar", "three")
  expect_true(guardado("opcion", "three"))
  srv$kill()
  expect_true(espera("!!document.getElementById('c-offline')"))
  pulsa("#c-offline button")
  expect_true(espera("document.querySelector('.c-offline-estado').textContent.indexOf('no responde') >= 0"))
  arrancar()
  pulsa("#c-offline button")
  expect_true(en_paso("explorar", marcado("project-explorar-mode", "three")))

  # Cerrado el navegador (sin lo de la pestaña) se vuelve con la copia, si no han pasado muchas horas
  js("sessionStorage.clear(); location.reload()"); Sys.sleep(1)
  expect_true(en_paso("explorar", marcado("project-explorar-mode", "three")))
  js("window.addEventListener('pagehide', function () {
        var c = JSON.parse(localStorage.getItem('caring_lugar')); c.cuando -= 13 * 3600 * 1000;
        localStorage.setItem('caring_lugar', JSON.stringify(c)); sessionStorage.clear(); });
      location.reload()"); Sys.sleep(2)
  expect_true(espera("!!document.querySelector('#projects-new.shiny-bound-input') && !document.querySelector('.c-steps')"))

  # En «Mis proyectos» se sigue en «Mis proyectos»
  pulsa("#nav_projects")
  expect_true(guardado("pagina", "projects"))
  js("location.reload()"); Sys.sleep(1)
  expect_true(espera("!!document.querySelector('#projects-new.shiny-bound-input') && !document.querySelector('.c-steps')"))

  # Un proyecto al que no se tiene acceso no se abre
  js("var l = JSON.parse(sessionStorage.getItem('caring_lugar')); l.pagina = 'project'; l.proyecto = 'no-es-mio';
      l.paso = 'redes'; sessionStorage.setItem('caring_lugar', JSON.stringify(l)); location.reload()"); Sys.sleep(2)
  expect_true(espera("!!document.querySelector('#projects-new.shiny-bound-input') && !document.querySelector('.c-steps')"))

  # Al salir de la cuenta se olvida el sitio
  pulsa("#nav_logout")
  pulsa("#logout_ok.shiny-bound-input")
  expect_true(espera("sessionStorage.getItem('caring_lugar') === null && localStorage.getItem('caring_lugar') === null"))

  expect_false(any(grepl("(Warning|Aviso): Error|Execution halted|Ejecución interrumpida",
                         readLines(registro, warn = FALSE))))
})
