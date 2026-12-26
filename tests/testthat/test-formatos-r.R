# Archivos de R (.rds, .RData, .rda): en el servidor la aplicación no los abre; en local (run_app/iniciar), sí.

test_that("en el servidor no se admiten archivos de R; en local y con CARING_FORMATOS_R, sí", {
  f <- withr::local_tempfile(fileext = ".rds")
  saveRDS(data.frame(a = factor(c("x", "y"))), f)
  withr::local_options(caring2.local = NULL)
  withr::local_envvar(CARING_FORMATOS_R = "")
  expect_false(formatos_r_permitidos())
  expect_error(read_any_app(f), "no se admiten archivos de R", fixed = TRUE)
  expect_match(error_formato_app("RData"), "haven::write_sav", fixed = TRUE)
  expect_false(any(c("rds", "rdata", "rda") %in% names(formatos_app())))
  expect_null(error_formato_app("sav"))
  expect_match(error_formato_app("exe"), "Formato no admitido")
  expect_equal(nrow(read_any(f)), 2)                       # fuera de la aplicación (scripts de R), se siguen leyendo

  withr::with_options(list(caring2.local = TRUE), {
    expect_true(formatos_r_permitidos())
    expect_equal(nrow(read_any_app(f)), 2)
    expect_null(error_formato_app("rds"))
    expect_true("rds" %in% names(formatos_app()))
  })
  withr::with_envvar(c(CARING_FORMATOS_R = "true"), expect_equal(nrow(read_any_app(f)), 2))
})

test_that("crear un proyecto con un .rds en el servidor da el aviso y no crea nada", {
  con <- local_storage()
  withr::local_options(caring2.local = NULL)
  withr::local_envvar(CARING_FORMATOS_R = "")
  u <- get_user(con, create_user(con, "r@ejemplo.com", "R", "contraseña-segura")$id)
  f <- withr::local_tempfile(fileext = ".rds")
  saveRDS(data.frame(a = 1:3), f)
  r <- create_project(con, u, f, "datos.rds", "Con R")
  expect_false(r$ok)
  expect_match(r$error, "no se admiten archivos de R", fixed = TRUE)
  expect_equal(nrow(DBI::dbGetQuery(con, "SELECT * FROM projects")), 0)
})

test_that("run_app() marca la sesión como local mientras dura", {
  withr::local_options(caring2.local = NULL)
  local_mocked_bindings(runApp = function(...) getOption("caring2.local"), .package = "shiny")
  expect_true(run_app(launch.browser = FALSE))
  expect_null(getOption("caring2.local"))                  # al terminar, se quita
})

test_that("las copias HTML de redes e informes solo se guardan en local, salvo que se indique una carpeta", {
  withr::local_envvar(CARING_HTML_DIR = NA)
  withr::local_options(caring2.local = NULL)
  expect_equal(caring_config()$html_dir, "")                              # servidor: no se guardan
  f <- withr::local_tempfile(fileext = ".html"); writeLines("<p>red</p>", f)
  expect_null(save_html_copy(f, "Red"))
  withr::with_options(list(caring2.local = TRUE),
    expect_equal(caring_config()$html_dir, file.path(getwd(), "caring")))  # local: ./caring
  d <- withr::local_tempdir()
  withr::with_envvar(c(CARING_HTML_DIR = d), {
    expect_equal(caring_config()$html_dir, d)                              # con la variable, donde diga
    expect_true(file.exists(save_html_copy(f, "Red")))
  })
})
