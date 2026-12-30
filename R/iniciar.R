# Arranque en el ordenador de cada persona -------------------------------------------------

#' Inicia caring2 y lo abre en el navegador del sistema.
#'
#' Hace con el paquete instalado lo mismo que `source("iniciar.R")` en la carpeta del
#' código. Para pararlo: tecla Esc en la consola de R.
#'
#' @param carpeta carpeta donde están (o se crean) `storage/` y `caring/`. Por defecto,
#'   la actual si ya tiene datos de caring2 y, si no, la carpeta de datos del usuario
#'   (`tools::R_user_dir("caring2", "data")`). Las variables de entorno
#'   `CARING_STORAGE` y `CARING_HTML_DIR`, si están puestas, mandan.
#' @param actualizar actualizar antes rD3plot y netCoin si hay versión nueva en GitHub
#' @param puerto puerto preferido; si está ocupado, se usa otro libre
#' @export
iniciar <- function(carpeta = NULL, actualizar = TRUE, puerto = getOption("shiny.port", 3838)) {
  if (is.null(carpeta)) {
    carpeta <- if (file.exists(file.path("storage", "caring.sqlite"))) "." else tools::R_user_dir("caring2", "data")
  }
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
  carpeta <- normalizePath(carpeta)

  dirs <- c(CARING_STORAGE = file.path(carpeta, "storage"), CARING_HTML_DIR = file.path(carpeta, "caring"))
  dirs <- dirs[is.na(Sys.getenv(names(dirs), unset = NA))]
  if (length(dirs)) {
    do.call(Sys.setenv, as.list(dirs))
    on.exit(Sys.unsetenv(names(dirs)))
  }

  if (actualizar) actualizar_github()

  if (!puerto_libre(puerto)) puerto <- httpuv::randomPort()
  url <- paste0("http://127.0.0.1:", puerto)
  message("\n==============================================================")
  message("  caring2 está arrancando en:  ", url)
  message("  Tus datos están en:  ", caring_config()$storage)
  message("  Si no se abre solo, copia esa dirección en Chrome o Safari.")
  message("  Para pararlo: tecla Esc en esta consola.")
  message("==============================================================\n")
  run_app(port = puerto, launch.browser = abrir_navegador)
}

puerto_libre <- function(puerto) {
  tryCatch({
    srv <- httpuv::startServer("127.0.0.1", puerto, list())
    httpuv::stopServer(srv)
    TRUE
  }, error = function(e) FALSE)
}

# No se usa el panel interno de VS Code/RStudio: algunos bloquean partes de la app.
abrir_navegador <- function(u) {
  if (isTRUE(getOption("caring.no_browser"))) return(invisible())
  sys <- Sys.info()[["sysname"]]
  ok <- tryCatch({
    if (sys == "Darwin") system2("open", u, wait = FALSE)
    else if (sys == "Windows") shell.exec(u)
    else system2("xdg-open", u, wait = FALSE, stdout = FALSE, stderr = FALSE)
    TRUE
  }, error = function(e) FALSE)
  if (!isTRUE(ok)) utils::browseURL(u)
}

# Como en instalar.R, pero sin instalar nada que falte: eso ya lo hizo la instalación.
# Sin conexión, o si algo falla, se sigue con la versión instalada.
actualizar_github <- function(repos = c("Modesto-Escobar/rD3plot", "Modesto-Escobar/netCoin", "Modesto-Escobar/mchaid")) {
  for (repo in repos) {
    pkg <- basename(repo)
    tryCatch({
      url <- paste0("https://raw.githubusercontent.com/", repo, "/main/DESCRIPTION")
      r <- curl::curl_fetch_memory(url, handle = curl::new_handle(timeout = 15, connecttimeout = 10))
      if (r$status_code != 200) stop("GitHub responde ", r$status_code)
      v <- grep("^Version:", strsplit(rawToChar(r$content), "\n")[[1]], value = TRUE)
      gh <- package_version(trimws(sub("^Version:", "", v[1])))
      actual <- utils::packageVersion(pkg)
      if (actual >= gh) next
      # en Windows no se puede sustituir un paquete que está cargado
      if (isNamespaceLoaded(pkg)) {
        message("Hay ", pkg, " ", gh, " en GitHub. Reinicia R y ejecuta caring2::iniciar() para actualizarlo.")
        next
      }
      message("Instalando ", pkg, " ", gh, " desde GitHub (había la ", actual, ")…")
      remotes::install_github(repo, upgrade = "never", quiet = TRUE)
    }, error = function(e) message("No se ha podido comprobar o actualizar ", pkg, ": se sigue con la versión instalada."))
  }
}
