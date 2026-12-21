# Límite de frecuencia (registro, recuperación, invitado, invitaciones, fallos de login) ----------
# Cada intento deja una fila en `rate_limits` con una clave del tipo «registro|ip|1.2.3.4» o
# «recuperar|correo|<hash>». Se bloquea cuando una clave ya tiene `max` intentos dentro de la ventana.

# Límites: c(máximo de intentos, ventana en segundos). `ip`, `correo`, `admin` y `global` son claves
# distintas de la misma acción; basta que una esté agotada para bloquear.
#   - `ip` solo se aplica si se conoce la IP real del cliente (ver client_ip()). Detrás de Shiny Server
#     la app NO la recibe (comprobado en el servidor de la USAL: Shiny Server descarta las cabeceras del
#     cliente), así que allí el único tope contra el abuso desde muchas direcciones es `global`.
#   - `global` cuenta a todos los usuarios juntos: acota el daño total (correos enviados, invitados
#     creados), a costa de que quien abuse pueda agotarlo y bloquear esa acción a los demás durante una
#     hora. No se usa en `login`: bloquearía a todos los usuarios; ahí protege el bloqueo por cuenta.
rate_limit_spec <- list(
  registro  = list(ip = c(5, 3600),  correo = c(3, 3600), global = c(30, 3600)),
  recuperar = list(ip = c(10, 3600), correo = c(3, 3600), global = c(60, 3600)),
  invitado  = list(ip = c(20, 3600), global = c(200, 3600)),
  invitar   = list(admin = c(20, 3600)),
  login     = list(ip = c(20, 3600))   # solo cuentan los fallos
)

rate_limit_msg <- "Demasiados intentos. Prueba de nuevo dentro de un rato."

# IP del cliente. Shiny Server solo escucha en 127.0.0.1 detrás de Apache: si la conexión viene de
# la propia máquina es el proxy, y la IP real es la última de X-Forwarded-For que no sea local (la
# añade Apache; las anteriores las puede escribir el cliente y no se miran). Si la conexión no viene
# de la máquina local, X-Forwarded-For se ignora.
client_ip <- function(request) {
  remote <- as.character(request$REMOTE_ADDR %||% "")
  ip <- remote
  if (is_loopback(remote)) {
    xff <- trimws(strsplit(as.character(request$HTTP_X_FORWARDED_FOR %||% ""), ",", fixed = TRUE)[[1]])
    xff <- rev(xff[nzchar(xff)])
    xff <- xff[!vapply(xff, is_loopback, logical(1)) & grepl("^[0-9A-Fa-f:.]{2,45}$", xff)]
    if (length(xff)) ip <- xff[1]
  }
  if (!grepl("^[0-9A-Fa-f:.]{2,45}$", ip)) return("desconocida")
  tolower(ip)
}

is_loopback <- function(ip) ip %in% c("127.0.0.1", "::1", "::ffff:127.0.0.1", "localhost")

# ¿Es una IP de cliente utilizable como clave del límite?
ip_identificada <- function(ip) {
  !is.null(ip) && length(ip) == 1 && !is.na(ip) && nzchar(ip) && !is_loopback(ip) && !identical(ip, "desconocida")
}

# Diagnóstico (solo con CARING_DEBUG_HEADERS definida): escribe en el registro de Shiny Server los
# nombres de las cabeceras que llegan a la app y el valor de las que sirven para saber la IP real.
# No escribe cookies ni otras cabeceras con datos. Sirve para averiguar dónde se pierde la IP detrás
# de Apache y Shiny Server; quitar la variable cuando ya no haga falta.
log_cabeceras <- function(request) {
  nombres <- sort(tryCatch(ls(request, all.names = TRUE), error = function(e) names(request)))
  valores <- c("REMOTE_ADDR", "HTTP_X_FORWARDED_FOR", "HTTP_X_FORWARDED_HOST", "HTTP_X_FORWARDED_PROTO",
               "HTTP_X_REAL_IP", "HTTP_FORWARDED", "HTTP_X_CARING_CLIENT_IP")
  v <- vapply(valores, function(n) {
    x <- tryCatch(get0(n, envir = as.environment(request), inherits = FALSE), error = function(e) NULL)
    if (is.null(x)) "(no llega)" else substr(paste(as.character(x), collapse = ","), 1, 100)
  }, character(1))
  message("[cabeceras] ", paste0(valores, "=", v, collapse = " | "))
  message("[cabeceras] nombres: ", paste(nombres, collapse = " "))
  invisible(TRUE)
}

client_ip_session <- function(session) {
  tryCatch(client_ip(session$request), error = function(e) "desconocida")
}

rate_keys <- function(accion, ip = NULL, correo = NULL, admin = NULL) {
  spec <- rate_limit_spec[[accion]]
  k <- list()
  add <- function(tipo, valor) {
    if (!is.null(valor) && !is.null(spec[[tipo]]) && nzchar(valor %||% "")) {
      k[[length(k) + 1]] <<- list(clave = paste(accion, tipo, valor, sep = "|"),
                                  max = spec[[tipo]][1], ventana = spec[[tipo]][2])
    }
  }
  # Si no se ha podido saber la IP real (todo llega con la del proxy, 127.0.0.1) no se limita por IP:
  # agruparía a todos los usuarios en una sola clave y bloquearía a todos a la vez.
  add("ip", if (ip_identificada(ip)) ip)
  if (!is.null(correo)) add("correo", substr(hash_token(normalize_email(correo)), 1, 24))
  add("admin", admin)
  add("global", "todos")
  k
}

rate_count <- function(con, clave, ventana) {
  db_get(con, "SELECT COUNT(*) AS n FROM rate_limits WHERE clave = ? AND fecha > ?",
         list(clave, now_utc(-ventana)))$n
}

# ¿Alguna de las claves ya ha agotado su límite? No registra nada.
rate_blocked <- function(con, accion, ip = NULL, correo = NULL, admin = NULL) {
  for (k in rate_keys(accion, ip, correo, admin)) {
    if (rate_count(con, k$clave, k$ventana) >= k$max) return(TRUE)
  }
  FALSE
}

rate_record <- function(con, accion, ip = NULL, correo = NULL, admin = NULL) {
  for (k in rate_keys(accion, ip, correo, admin)) {
    db_run(con, "INSERT INTO rate_limits (clave, fecha) VALUES (?, ?)", list(k$clave, now_utc()))
  }
  invisible(TRUE)
}

# Comprueba y, si se puede continuar, apunta el intento. Devuelve TRUE si se puede continuar.
# Un intento bloqueado no se apunta, para que la ventana siga corriendo.
rate_try <- function(con, accion, ip = NULL, correo = NULL, admin = NULL) {
  if (rate_blocked(con, accion, ip, correo, admin)) return(FALSE)
  rate_record(con, accion, ip, correo, admin)
  TRUE
}

purge_rate_limits <- function(con, segundos = 86400) {
  db_run(con, "DELETE FROM rate_limits WHERE fecha < ?", list(now_utc(-segundos)))
}
