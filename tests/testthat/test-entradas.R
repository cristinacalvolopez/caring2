# Recuento de entradas que ve la administración

apuntadas <- function(con) db_get(con, "SELECT user_id, detalle FROM audit_log WHERE accion = 'entrada' ORDER BY id")

test_that("cada entrada se apunta una vez: las de los 30 minutos siguientes no cuentan", {
  con <- local_storage()
  id <- create_user(con, "ana@x.es", "Ana", "contraseña-larga")$id
  u <- get_user(con, id)
  expect_true(record_visit(con, u, "contraseña"))
  expect_false(record_visit(con, u, "sesion"))                         # una recarga
  expect_equal(apuntadas(con)$detalle, "contraseña")

  db_run(con, "UPDATE audit_log SET fecha = ? WHERE accion = 'entrada'", list(now_utc(-31 * 60)))
  expect_true(record_visit(con, u, "sesion"))
  expect_equal(apuntadas(con)$detalle, c("contraseña", "sesion"))
  expect_equal(list_users(con)$entradas, 2)
})

test_that("las entradas sin cuenta se siguen contando cuando el invitado ya se ha borrado", {
  con <- local_storage()
  g <- get_user(con, create_guest(con))
  record_visit(con, g, "contraseña")                                   # «Probar sin cuenta»
  expect_equal(apuntadas(con)$detalle, "sin_cuenta")
  delete_user(con, g$id)
  expect_equal(guest_visits(con), 1)
})

test_that("solo cuentan las de los últimos 30 días", {
  con <- local_storage()
  id <- create_user(con, "ana@x.es", "Ana", "contraseña-larga")$id
  record_visit(con, get_user(con, id), "contraseña")
  record_visit(con, get_user(con, create_guest(con)))
  db_run(con, "UPDATE audit_log SET fecha = ? WHERE accion = 'entrada'", list(now_utc(-31 * 86400)))
  expect_equal(list_users(con)$entradas, 0)
  expect_equal(list_users(con)$entradas_total, 1)                      # el total sí las cuenta
  expect_equal(guest_visits(con), 0)
})

test_that("Administración enseña las entradas", {
  con <- local_storage()
  id <- create_user(con, "ana@x.es", "Ana", "contraseña-larga", rol = "admin")$id
  record_visit(con, get_user(con, id), "contraseña")
  record_visit(con, get_user(con, create_guest(con)))
  state <- shiny::reactiveValues(user = list(id = id, rol = "admin"), page = "admin")
  shiny::testServer(mod_admin_server, args = list(con = con, state = state, base_url = function() "http://x"), {
    expect_match(output$kpis$html, "Entradas sin cuenta")
    expect_match(as.character(output$users), "Entradas (30 d", fixed = TRUE)
    expect_match(as.character(output$users), "Entradas (total)", fixed = TRUE)
  })
})
