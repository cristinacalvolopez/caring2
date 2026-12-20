# El HTML de redes y documentos lleva código y texto de los datos del proyecto: nunca debe ejecutarse
# con el origen de la aplicación ni leer archivos del equipo (hallazgo 2 del informe de revisión).

raiz <- function(...) testthat::test_path("..", "..", ...)

test_that("todo iframe con srcdoc lleva sandbox, y sin allow-same-origin", {
  skip_if_not(dir.exists(raiz("R")), "Sin el código fuente (p. ej. R CMD check)")
  for (f in list.files(raiz("R"), pattern = "\\.R$", full.names = TRUE)) {
    lineas <- readLines(f, warn = FALSE, encoding = "UTF-8")
    # una llamada tags$iframe(...) puede ocupar varias líneas: se juntan hasta cerrar el paréntesis
    for (i in grep("tags\\$iframe\\(", lineas)) {
      llamada <- paste(lineas[i:min(i + 3, length(lineas))], collapse = " ")
      if (!grepl("srcdoc", llamada)) next
      info <- paste0(basename(f), ":", i)
      expect_match(llamada, "sandbox\\s*=\\s*\"allow-scripts", info = info)
      expect_false(grepl("allow-same-origin", llamada, fixed = TRUE), info = info)
    }
  }
})

test_that("«Presentar» y las redes a pantalla completa no se abren como blob: de la aplicación", {
  skip_if_not(file.exists(raiz("inst", "app", "www", "caring.js")), "Sin el código fuente")
  js <- paste(readLines(raiz("inst", "app", "www", "caring.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  i <- regexpr("addCustomMessageHandler(\"caring-open-html\"", js, fixed = TRUE)
  expect_gt(i, 0)
  manejador <- substr(js, i, i + regexpr("\n  });", substr(js, i, nchar(js)), fixed = TRUE))
  expect_false(grepl("createObjectURL", manejador, fixed = TRUE))
  expect_match(manejador, "setAttribute\\(\"sandbox\", \"allow-scripts")
  expect_false(grepl("allow-same-origin", manejador, fixed = TRUE))
})

# Un HTML que intenta leer un archivo local (iframe file://) y ejecutar código.
html_hostil <- function(secreto) {
  sprintf('<!DOCTYPE html><html><body><h1>Titulo visible</h1><iframe src="file:///%s" width="600" height="100"></iframe>
<div id="x">sin js</div><script>document.getElementById("x").textContent="JS-EJECUTADO"</script></body></html>',
          sub("^/", "", normalizePath(secreto, winslash = "/")))
}

test_that("html_to_pdf no incrusta archivos locales ni ejecuta scripts", {
  skip_if_not(nzchar(chromote::find_chrome() %||% ""), "Sin Chrome")
  skip_if_not(nzchar(Sys.which("pdftotext")), "Sin pdftotext")
  secreto <- withr::local_tempfile(fileext = ".txt"); writeLines("SECRETO-LOCAL-123", secreto)
  pdf <- withr::local_tempfile(fileext = ".pdf"); txt <- withr::local_tempfile(fileext = ".txt")
  html_to_pdf(html_hostil(secreto), pdf, 595, 842)
  system2("pdftotext", c("-enc", "UTF-8", "-layout", shQuote(pdf), shQuote(txt)))
  salida <- paste(readLines(txt, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(salida, "Titulo visible")                     # el HTML sí se imprime
  expect_match(salida, "sin js")
  expect_false(grepl("SECRETO-LOCAL-123", salida, fixed = TRUE))
  expect_false(grepl("JS-EJECUTADO", salida, fixed = TRUE))
})

test_that("export_pdf sigue generando el PDF de un documento (acentos y fondo incluidos)", {
  skip_if_not(nzchar(chromote::find_chrome() %||% ""), "Sin Chrome")
  skip_if_not(nzchar(Sys.which("pdftotext")), "Sin pdftotext")
  dir <- withr::local_tempdir()
  doc <- new_document("Informe de prueba — señales", "report"); save_document(dir, doc)
  pdf <- withr::local_tempfile(fileext = ".pdf"); txt <- withr::local_tempfile(fileext = ".txt")
  export_pdf(dir, load_document(dir, doc$id), pdf)
  expect_gt(file.size(pdf), 1000)
  system2("pdftotext", c("-enc", "UTF-8", "-layout", shQuote(pdf), shQuote(txt)))
  expect_match(paste(readLines(txt, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), "señales")
})
