# Fase 1: cambiar la contraseña cierra las demás sesiones.

test_that("change_password conserva solo la sesión actual", {
  con <- local_storage()
  r <- create_user(con, "a@ejemplo.com", "A", "contraseña-segura")
  actual <- create_session(con, r$id)
  otra <- create_session(con, r$id)
  ajena <- create_session(con, create_user(con, "b@ejemplo.com", "B", "contraseña-segura")$id)

  res <- change_password(con, r$id, "contraseña-segura", "otra-contraseña-larga", keep_token = actual)
  expect_true(res$ok)
  expect_false(is.null(session_user(con, actual)))
  expect_null(session_user(con, otra))
  expect_false(is.null(session_user(con, ajena)))
  expect_true(check_password(get_user(con, r$id)$password_hash, "otra-contraseña-larga"))
})

test_that("change_password rechaza la contraseña actual errónea y no toca las sesiones", {
  con <- local_storage()
  r <- create_user(con, "a@ejemplo.com", "A", "contraseña-segura")
  otra <- create_session(con, r$id)
  res <- change_password(con, r$id, "equivocada", "otra-contraseña-larga")
  expect_false(res$ok)
  expect_match(res$error, "actual")
  expect_false(is.null(session_user(con, otra)))
  expect_true(check_password(get_user(con, r$id)$password_hash, "contraseña-segura"))
  expect_true("cambio_contraseña_fallido" %in% db_get(con, "SELECT accion FROM audit_log")$accion)
})

test_that("change_password valida la nueva contraseña", {
  con <- local_storage()
  r <- create_user(con, "a@ejemplo.com", "A", "contraseña-segura")
  expect_false(change_password(con, r$id, "contraseña-segura", "corta")$ok)
  expect_false(change_password(con, r$id, "contraseña-segura", "otra-contraseña-larga", "distinta-contraseña")$ok)
})

test_that("delete_other_sessions sin sesión que conservar las cierra todas", {
  con <- local_storage()
  r <- create_user(con, "a@ejemplo.com", "A", "contraseña-segura")
  s <- create_session(con, r$id)
  delete_other_sessions(con, r$id)
  expect_null(session_user(con, s))
})
