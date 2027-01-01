# El registro interno se conserva cuando se borra una cuenta: no puede tener correos

con_correo <- function(con) db_get(con, "SELECT accion FROM audit_log WHERE detalle LIKE '%@%'")$accion

test_that("ni el alta, ni la invitación, ni los cambios de administración apuntan correos", {
  con <- local_storage()
  admin <- create_user(con, "jefa@x.es", "Jefa", "contraseña-larga", rol = "admin")$id
  ana <- create_user(con, "ana@x.es", "Ana", "contraseña-larga")$id
  convert_guest(con, create_guest(con), "leo@x.es", "Leo", "contraseña-larga")
  state <- shiny::reactiveValues(user = list(id = admin, rol = "admin"), page = "admin")
  shiny::testServer(mod_admin_server, args = list(con = con, state = state, base_url = function() "http://x"), {
    session$setInputs(pick = which(list_users(con)$id == ana), rol = "usuario", estado = "activo", cuota = 100)
    session$setInputs(save_user = 1)
    session$setInputs(inv_email = "eva@x.es", inv_name = "Eva", inv_rol = "usuario")
    session$setInputs(inv_ok = 1)
  })
  hechas <- db_get(con, "SELECT accion FROM audit_log")$accion
  expect_true(all(c("registro", "registro_desde_invitado", "admin_usuario_modificado", "admin_invitacion") %in% hechas))
  delete_user(con, ana)
  expect_length(con_correo(con), 0)
})

test_that("los correos apuntados por versiones anteriores se quitan al abrir la base de datos", {
  con <- local_storage()
  ana <- create_user(con, "ana@x.es", "Ana", "contraseña-larga")$id
  audit(con, "jefa", "proyecto_compartido", " Ana@X.es ")             # la cuenta sigue
  audit(con, "jefa", "admin_invitacion", "borrada@x.es")              # la cuenta ya no está
  audit(con, "jefa", "enlace_publico", "proyecto doc")
  db_migrate(con)
  r <- db_get(con, "SELECT accion, detalle FROM audit_log WHERE user_id = 'jefa' ORDER BY id")
  expect_equal(r$detalle, c(ana, NA, "proyecto doc"))
  expect_length(con_correo(con), 0)
})
