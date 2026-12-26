# Configuración ---------------------------------------------------------------
# Todo se controla con variables de entorno para que el mismo código funcione en
# local y en el servidor de la USAL.
#
#   CARING_STORAGE   carpeta de datos (por defecto ./storage)
#   CARING_DB        ruta del archivo SQLite (por defecto <storage>/caring.sqlite)
#   CARING_MAIL      "console" (por defecto: los correos se escriben en
#                    <storage>/correo/) o "smtp" (ver send_mail() en auth.R)
#   CARING_MAX_MB    tamaño máximo de subida en MB mientras no se cambie desde
#                    Administración (por defecto 200)
#   CARING_SECURE    "true" si la app se sirve por https (cookies Secure)
#   CARING_BASE_URL  dirección pública de la app (p. ej. https://caring.usal.es/). Con ella se
#                    escriben los enlaces de los correos y los enlaces públicos; sin ella se usa la
#                    que dice el navegador, que un cliente malintencionado puede falsificar. En un
#                    servidor con correo (CARING_MAIL=smtp) hay que ponerla.
#   CARING_HTML_DIR  carpeta donde se guarda una copia de cada red y de cada informe en HTML.
#                    Sin ella, en local (run_app()/iniciar()) se guardan en ./caring y en el servidor
#                    no se guardan: las copias llevan datos de los usuarios y nunca se borran.

caring_config <- function() {
  storage <- Sys.getenv("CARING_STORAGE", file.path(getwd(), "storage"))
  list(
    storage = normalizePath(storage, mustWork = FALSE),
    db = Sys.getenv("CARING_DB", file.path(storage, "caring.sqlite")),
    mail = Sys.getenv("CARING_MAIL", "console"),
    max_mb = as.numeric(Sys.getenv("CARING_MAX_MB", "200")),
    secure_cookies = identical(tolower(Sys.getenv("CARING_SECURE", "false")), "true"),
    base_url = clean_base_url(Sys.getenv("CARING_BASE_URL", "")) %||% "",
    html_dir = Sys.getenv("CARING_HTML_DIR", if (isTRUE(getOption("caring2.local"))) file.path(getwd(), "caring") else "")
  )
}

# Normaliza CARING_BASE_URL: http(s)://servidor[:puerto][/ruta], sin parámetros, y con «/» final.
# Devuelve NULL si no es una dirección válida (una URL vacía también).
clean_base_url <- function(x) {
  x <- trimws(x %||% "")
  if (!grepl("^https?://[A-Za-z0-9]([A-Za-z0-9.-]*[A-Za-z0-9])?(:[0-9]{1,5})?(/[A-Za-z0-9._~/%-]*)?$", x)) return(NULL)
  paste0(sub("/+$", "", x), "/")
}

# Ajustes que el administrador puede cambiar desde la app (tabla settings).
default_settings <- list(
  registro_abierto = TRUE,
  verificar_correo = FALSE,   # en local no hay servidor de correo
  cuota_mb = 2048,
  invitados_horas = 24,
  inactivas_anios = 2,
  max_mb = NULL               # tamaño máximo por archivo; si no se ha fijado, CARING_MAX_MB
)

app_file <- function(...) {
  p <- system.file("app", ..., package = "caring2")
  if (!nzchar(p)) p <- file.path(pkg_root(), "inst", "app", ...)
  p
}

ext_file <- function(...) {
  p <- system.file("extdata", ..., package = "caring2")
  if (!nzchar(p)) p <- file.path(pkg_root(), "inst", "extdata", ...)
  p
}

pkg_root <- function() {
  r <- getOption("caring2.root")
  if (is.null(r)) r <- getwd()
  r
}
