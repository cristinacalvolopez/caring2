# Las copias HTML que guarda la app (save_html_copy) van a una carpeta temporal en todos los tests:
# sin esto se crearía `caring/` dentro de tests/testthat y ensuciaría el repositorio.
local({
  dir <- tempfile("caring-html-")
  Sys.setenv(CARING_HTML_DIR = dir)
  e <- new.env()
  reg.finalizer(e, function(x) unlink(dir, recursive = TRUE), onexit = TRUE)
  assign(".caring_html_guard", e, envir = globalenv())   # vive lo que la sesión de tests
})

# Los gráficos que dibujen los tests sin ventana abierta van a temp/ (en .gitignore), no a un
# Rplots.pdf en la carpeta de trabajo. Si temp/ no se puede crear (p. ej. en R CMD check),
# van a la carpeta temporal de la sesión.
local({
  dir <- testthat::test_path("..", "..", "temp")
  if (!dir.exists(dir) && !dir.create(dir, showWarnings = FALSE)) dir <- tempdir()
  dir <- normalizePath(dir)
  options(device = function(file = file.path(dir, "Rplots%03d.pdf"), ...) grDevices::pdf(file = file, ...))
})

# Cada test usa una carpeta de almacenamiento y una base de datos temporales.
local_storage <- function(env = parent.frame()) {
  dir <- withr::local_tempdir("caring-test-", .local_envir = env)
  withr::local_envvar(CARING_STORAGE = dir, CARING_DB = file.path(dir, "test.sqlite"),
                      .local_envir = env)
  con <- db_connect()
  withr::defer(DBI::dbDisconnect(con), envir = env)
  con
}

demo_sav <- function() {
  f <- system.file("extdata", "demo_encuesta.sav", package = "caring2")
  if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "extdata", "demo_encuesta.sav")
  f
}

# Texto de un archivo dentro de un .zip (.xlsx, .docx, .pptx). Se descomprime con unzip() y no se lee con unz(): en
# R 4.3 unz() devuelve vacío con los .xlsx que escribe openxlsx, aunque el archivo esté bien.
zip_texto <- function(f, entrada) {
  dir <- tempfile("zip-"); on.exit(unlink(dir, recursive = TRUE))
  utils::unzip(f, files = entrada, exdir = dir)
  paste(readLines(file.path(dir, entrada), warn = FALSE, encoding = "UTF-8"), collapse = "")
}
