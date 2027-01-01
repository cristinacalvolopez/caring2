# Fase 1: el fallo al enviar un correo no puede pasar inadvertido.

smtp_roto <- function(env = parent.frame()) {
  withr::local_envvar(CARING_MAIL = "smtp", CARING_SMTP_SERVER = "smtp://127.0.0.1:1",
                      CARING_MAIL_FROM = "caring@usal.es", .local_envir = env)
}

test_that("send_mail devuelve FALSE (sin error) si falta la configuración SMTP", {
  withr::local_envvar(CARING_MAIL = "smtp", CARING_SMTP_SERVER = "", CARING_MAIL_FROM = "")
  expect_message(ok <- send_mail("a@ejemplo.com", "Prueba", "Texto"), "Faltan")
  expect_false(ok)
})

test_that("send_verification indica si el correo salió", {
  con <- local_storage()
  r <- create_user(con, "a@ejemplo.com", "A", "contraseña-segura", estado = "pendiente")
  withr::local_envvar(CARING_MAIL = "console")
  expect_true(suppressMessages(send_verification(con, r$id, "http://x/")))
  smtp_roto()
  expect_false(suppressMessages(send_verification(con, r$id, "http://x/")))
})

test_that("recuperar contraseña: la respuesta no cambia si falla el envío, pero queda registrado", {
  con <- local_storage()
  r <- create_user(con, "a@ejemplo.com", "A", "contraseña-segura")
  smtp_roto()
  expect_true(suppressMessages(request_password_reset(con, "a@ejemplo.com", "http://x/")))
  expect_true(suppressMessages(request_password_reset(con, "nadie@ejemplo.com", "http://x/")))
  acc <- db_get(con, "SELECT accion FROM audit_log WHERE user_id = ?", list(r$id))$accion
  expect_true("recuperar_correo_fallido" %in% acc)
  expect_false("recuperar_solicitado" %in% acc)

  withr::local_envvar(CARING_MAIL = "console")
  suppressMessages(request_password_reset(con, "a@ejemplo.com", "http://x/"))
  acc <- db_get(con, "SELECT accion FROM audit_log WHERE user_id = ?", list(r$id))$accion
  expect_true("recuperar_solicitado" %in% acc)
})

test_that("los correos guardados en disco se borran a los dos días", {
  storage <- withr::local_tempdir()
  expect_equal(purge_mail_files(storage), 0)                            # sin carpeta no pasa nada
  dir.create(file.path(storage, "correo"))
  f <- file.path(storage, "correo", c("viejo.txt", "reciente.txt"))
  file.create(f)
  Sys.setFileTime(f[1], Sys.time() - 49 * 3600)
  Sys.setFileTime(f[2], Sys.time() - 47 * 3600)
  expect_equal(purge_mail_files(storage), 1)
  expect_equal(file.exists(f), c(FALSE, TRUE))
})
