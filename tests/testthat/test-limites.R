# Fase 1: límite de frecuencia por IP y por correo, y registro desde invitado con verificación.

test_that("client_ip: detrás del proxy local usa la última IP no local de X-Forwarded-For", {
  # Apache añade la IP real al final: lo que escriba antes el cliente no cuenta.
  expect_equal(client_ip(list(REMOTE_ADDR = "127.0.0.1", HTTP_X_FORWARDED_FOR = "6.6.6.6, 150.214.1.2")), "150.214.1.2")
  expect_equal(client_ip(list(REMOTE_ADDR = "127.0.0.1", HTTP_X_FORWARDED_FOR = "150.214.1.2, 127.0.0.1")), "150.214.1.2")
  expect_equal(client_ip(list(REMOTE_ADDR = "::1", HTTP_X_FORWARDED_FOR = "2001:DB8::1")), "2001:db8::1")
  # sin proxy (local o conexión directa): REMOTE_ADDR
  expect_equal(client_ip(list(REMOTE_ADDR = "127.0.0.1")), "127.0.0.1")
  # una conexión que no es local no puede falsificar la IP con la cabecera
  expect_equal(client_ip(list(REMOTE_ADDR = "8.8.8.8", HTTP_X_FORWARDED_FOR = "1.2.3.4")), "8.8.8.8")
  # basura
  expect_equal(client_ip(list(REMOTE_ADDR = "127.0.0.1", HTTP_X_FORWARDED_FOR = "<script>")), "127.0.0.1")
  expect_equal(client_ip(list()), "desconocida")
  expect_equal(client_ip(list(REMOTE_ADDR = "no es una ip")), "desconocida")
})

test_that("topes globales: acotan el total aunque cambien la IP y el correo", {
  con <- local_storage()
  # registro: 30 por hora entre todos
  for (i in 1:30) expect_true(rate_try(con, "registro", ip = paste0("10.0.0.", i), correo = paste0("u", i, "@ejemplo.com")))
  expect_false(rate_try(con, "registro", ip = "10.9.9.9", correo = "nuevo@ejemplo.com"))
  # el bloqueo no apunta el intento: cuando pasa la hora vuelve a funcionar
  db_run(con, "UPDATE rate_limits SET fecha = ?", list(now_utc(-7200)))
  expect_true(rate_try(con, "registro", ip = "10.9.9.9", correo = "nuevo@ejemplo.com"))
  # otras acciones tienen su propio contador
  expect_true(rate_try(con, "recuperar", ip = "10.0.0.1", correo = "u1@ejemplo.com"))
})

test_that("topes globales de invitados y de recuperación", {
  con <- local_storage()
  for (i in 1:200) expect_true(rate_try(con, "invitado", ip = "127.0.0.1"))
  expect_false(rate_try(con, "invitado", ip = "127.0.0.1"))
  for (i in 1:60) expect_true(rate_try(con, "recuperar", correo = paste0("u", i, "@ejemplo.com")))
  expect_false(rate_try(con, "recuperar", correo = "otro@ejemplo.com"))
})

test_that("recuperar contraseña no envía correos al agotarse el tope global", {
  con <- local_storage()
  withr::local_envvar(CARING_MAIL = "console")
  create_user(con, "a@ejemplo.com", "A", "contraseña-segura")
  for (i in 1:60) rate_record(con, "recuperar", correo = paste0("u", i, "@ejemplo.com"))
  expect_false(suppressMessages(request_password_reset(con, "a@ejemplo.com", "http://x/")))
  expect_false(dir.exists(file.path(caring_config()$storage, "correo")) &&
                 length(list.files(file.path(caring_config()$storage, "correo"))) > 0)
})

test_that("el login y las invitaciones no tienen tope global", {
  con <- local_storage()
  expect_null(rate_limit_spec$login$global)
  expect_null(rate_limit_spec$invitar$global)
  keys <- vapply(rate_keys("login", ip = "1.2.3.4"), `[[`, "", "clave")
  expect_equal(keys, "login|ip|1.2.3.4")
})

test_that("log_cabeceras escribe la IP y los nombres, pero no el valor de las cookies", {
  req <- list2env(list(REMOTE_ADDR = "127.0.0.1", HTTP_X_FORWARDED_FOR = "150.214.1.2",
                       HTTP_COOKIE = "caring_token=SECRETO", HTTP_HOST = "caring.usal.es"))
  msgs <- testthat::capture_messages(log_cabeceras(req))
  txt <- paste(msgs, collapse = "")
  expect_match(txt, "REMOTE_ADDR=127.0.0.1", fixed = TRUE)
  expect_match(txt, "HTTP_X_FORWARDED_FOR=150.214.1.2", fixed = TRUE)
  expect_match(txt, "HTTP_X_REAL_IP=(no llega)", fixed = TRUE)
  expect_match(txt, "HTTP_COOKIE", fixed = TRUE)      # el nombre sí
  expect_false(grepl("SECRETO", txt, fixed = TRUE))   # el valor no
})

test_that("rate_try bloquea al agotar el límite por IP y por correo, y cuenta cada clave aparte", {
  con <- local_storage()
  for (i in 1:5) expect_true(rate_try(con, "registro", ip = "1.1.1.1", correo = paste0("a", i, "@ejemplo.com")))
  expect_false(rate_try(con, "registro", ip = "1.1.1.1", correo = "otro@ejemplo.com"))   # IP agotada
  expect_true(rate_try(con, "registro", ip = "2.2.2.2", correo = "otro@ejemplo.com"))    # otra IP
  # el correo (3/hora) se agota aunque cambie la IP; mayúsculas y espacios no engañan
  expect_true(rate_try(con, "registro", ip = "3.3.3.3", correo = "x@ejemplo.com"))
  expect_true(rate_try(con, "registro", ip = "4.4.4.4", correo = " X@ejemplo.com "))
  expect_true(rate_try(con, "registro", ip = "5.5.5.5", correo = "x@EJEMPLO.com"))
  expect_false(rate_try(con, "registro", ip = "6.6.6.6", correo = "x@ejemplo.com"))
  # las acciones no se mezclan
  expect_true(rate_try(con, "recuperar", ip = "1.1.1.1", correo = "x@ejemplo.com"))
})

test_that("sin IP real (proxy local o desconocida) no se limita por IP, pero sí por correo", {
  con <- local_storage()
  for (ip in c("127.0.0.1", "::1", "desconocida", NA_character_, "")) {
    for (i in 1:30) expect_true(rate_try(con, "invitado", ip = ip))
  }
  # solo queda el contador global: ninguna clave lleva IP
  claves <- db_get(con, "SELECT DISTINCT clave FROM rate_limits")$clave
  expect_equal(claves, "invitado|global|todos")
  for (i in 1:3) expect_true(rate_try(con, "registro", ip = "127.0.0.1", correo = "a@ejemplo.com"))
  expect_false(rate_try(con, "registro", ip = "127.0.0.1", correo = "a@ejemplo.com"))
  # los fallos de login tampoco bloquean a todos a la vez
  create_user(con, "b@ejemplo.com", "B", "contraseña-segura")
  for (i in 1:25) login_user(con, paste0("n", i, "@ejemplo.com"), "mal", ip = "127.0.0.1")
  expect_true(login_user(con, "b@ejemplo.com", "contraseña-segura", ip = "127.0.0.1")$ok)
})

test_that("los intentos fuera de la ventana no cuentan y se purgan", {
  con <- local_storage()
  for (i in 1:3) rate_record(con, "invitado", ip = "1.1.1.1")
  db_run(con, "UPDATE rate_limits SET fecha = ?", list(now_utc(-2 * 86400)))
  expect_true(rate_try(con, "invitado", ip = "1.1.1.1"))
  # cada intento deja dos filas: la de la IP y la del tope global
  expect_equal(db_get(con, "SELECT COUNT(*) AS n FROM rate_limits")$n, 8)
  purge_rate_limits(con)
  expect_equal(db_get(con, "SELECT COUNT(*) AS n FROM rate_limits")$n, 2)
})

test_that("el correo no se guarda en claro en la tabla de límites", {
  con <- local_storage()
  rate_try(con, "recuperar", ip = "1.1.1.1", correo = "secreto@ejemplo.com")
  expect_false(any(grepl("secreto", db_get(con, "SELECT clave FROM rate_limits")$clave)))
})

test_that("login: 20 fallos desde una IP la bloquean, aunque pruebe cuentas distintas o inexistentes", {
  con <- local_storage()
  create_user(con, "a@ejemplo.com", "A", "contraseña-segura")
  for (i in 1:20) expect_false(login_user(con, paste0("n", i, "@ejemplo.com"), "mal", ip = "1.1.1.1")$ok)
  r <- login_user(con, "a@ejemplo.com", "contraseña-segura", ip = "1.1.1.1")
  expect_false(r$ok)
  expect_equal(r$error, rate_limit_msg)
  expect_true(login_user(con, "a@ejemplo.com", "contraseña-segura", ip = "2.2.2.2")$ok)
  # sin IP (usos internos y pruebas) no hay límite por conexión
  expect_true(login_user(con, "a@ejemplo.com", "contraseña-segura")$ok)
})

test_that("login: los aciertos no gastan el límite de la IP", {
  con <- local_storage()
  create_user(con, "a@ejemplo.com", "A", "contraseña-segura")
  for (i in 1:30) expect_true(login_user(con, "a@ejemplo.com", "contraseña-segura", ip = "1.1.1.1")$ok)
})

test_that("recuperar contraseña: límite por correo e IP, y no se envía el correo al pasarse", {
  con <- local_storage()
  withr::local_envvar(CARING_MAIL = "console")
  create_user(con, "a@ejemplo.com", "A", "contraseña-segura")
  for (i in 1:3) expect_true(suppressMessages(request_password_reset(con, "a@ejemplo.com", "http://x/", ip = paste0("9.9.9.", i))))
  n_antes <- length(list.files(file.path(caring_config()$storage, "correo")))
  expect_false(suppressMessages(request_password_reset(con, "a@ejemplo.com", "http://x/", ip = "9.9.9.9")))
  expect_equal(length(list.files(file.path(caring_config()$storage, "correo"))), n_antes)
  # el correo inexistente se cuenta igual: el límite no delata si la cuenta existe
  for (i in 1:3) suppressMessages(request_password_reset(con, "nadie@ejemplo.com", "http://x/", ip = paste0("8.8.8.", i)))
  expect_false(suppressMessages(request_password_reset(con, "nadie@ejemplo.com", "http://x/", ip = "8.8.8.9")))
})

test_that("invitaciones: 20 por hora y administrador", {
  con <- local_storage()
  for (i in 1:20) expect_true(rate_try(con, "invitar", admin = "admin1"))
  expect_false(rate_try(con, "invitar", admin = "admin1"))
  expect_true(rate_try(con, "invitar", admin = "admin2"))
})

test_that("revert_guest devuelve al invitado a su estado y conserva su cuenta y proyectos", {
  con <- local_storage()
  g <- create_guest(con)
  r <- convert_guest(con, g, "a@ejemplo.com", "Ana", "contraseña-segura", estado = "pendiente")
  expect_true(r$ok)
  create_token(con, g, "verificar")
  # pendiente: no puede entrar hasta confirmar
  expect_match(login_user(con, "a@ejemplo.com", "contraseña-segura")$error, "verificar")
  revert_guest(con, g)
  u <- get_user(con, g)
  expect_equal(u$rol, "invitado")
  expect_true(is.na(u$email))
  expect_equal(db_get(con, "SELECT COUNT(*) AS n FROM tokens WHERE user_id = ?", list(g))$n, 0)
  # el correo queda libre
  expect_true(convert_guest(con, create_guest(con), "a@ejemplo.com", "Ana", "contraseña-segura")$ok)
})

test_that("revert_guest no toca una cuenta ya confirmada", {
  con <- local_storage()
  g <- create_guest(con)
  convert_guest(con, g, "a@ejemplo.com", "Ana", "contraseña-segura")   # activa
  revert_guest(con, g)
  expect_equal(get_user(con, g)$rol, "usuario")
})

test_that("un invitado convertido con verificación activa se confirma con el enlace del correo", {
  con <- local_storage()
  withr::local_envvar(CARING_MAIL = "console")
  g <- create_guest(con)
  convert_guest(con, g, "a@ejemplo.com", "Ana", "contraseña-segura", estado = "pendiente")
  expect_true(suppressMessages(send_verification(con, g, "http://x/")))
  tk <- db_get(con, "SELECT token_hash FROM tokens WHERE user_id = ?", list(g))
  expect_equal(nrow(tk), 1)
  texto <- paste(readLines(list.files(file.path(caring_config()$storage, "correo"), full.names = TRUE)[1]), collapse = "\n")
  token <- sub(".*\\?verificar=([0-9a-f]+).*", "\\1", texto)
  expect_true(verify_email(con, token))
  expect_true(login_user(con, "a@ejemplo.com", "contraseña-segura")$ok)
})
