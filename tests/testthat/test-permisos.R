# Permisos: lo que un lector (o un propietario ajeno) no debe poder cambiar aunque el cliente
# mande las acciones a mano. Fase 0 del informe de revisión (hallazgos 3 y 4, y delete_comment).

dos_usuarios <- function(con) {
  list(a = get_user(con, create_user(con, "a@ejemplo.com", "Ana", "contraseña-segura")$id),
       b = get_user(con, create_user(con, "b@ejemplo.com", "Berta", "contraseña-segura")$id))
}

test_that("Informes: un lector no puede renombrar, borrar resultados ni subir imágenes", {
  for (edita in c(FALSE, TRUE)) {
    dir <- withr::local_tempdir()
    doc <- new_document("Original", "report"); save_document(dir, doc)
    rid <- save_result(dir, "tabla", "Una tabla", list(), data_hash = recipe_hash(list()))
    res <- file.path(dir, "resultados", paste0(rid, ".rds"))
    img <- withr::local_tempfile(fileext = ".png"); writeBin(as.raw(1:10), img)

    probar_informes(dir, doc, edita, function(session) {
      session$setInputs(rename_doc = 1, doc_title = "Cambiado", rename_ok = 1)
      session$userData$del_result <- rid
      session$setInputs(del_result_ok = 1)
      session$setInputs(img_upload = data.frame(name = "x.png", size = 10, type = "image/png", datapath = img))
    })

    titulo <- load_document(dir, doc$id)$title
    n_img <- length(list.files(image_dir(dir)))
    if (edita) {
      expect_equal(titulo, "Cambiado")
      expect_false(file.exists(res))
      expect_equal(n_img, 1)
    } else {
      expect_equal(titulo, "Original")
      expect_true(file.exists(res))
      expect_equal(n_img, 0)
    }
  }
})

test_that("Proyectos: solo el propietario renombra, aunque se manden las acciones a mano", {
  con <- local_storage(); u <- dos_usuarios(con)
  r <- create_project(con, u$a, demo_sav(), "demo.sav")
  share_project(con, r$id, "b@ejemplo.com", "lector")
  nombre <- function() get_project(con, r$id)$nombre
  original <- nombre()

  # Cada escenario va en su propio testServer: si un observador falla, el resto no se ejecutaría
  # y la prueba pasaría sin comprobar nada.
  args_de <- function(u) list(con = con, on_open = function(pid) NULL,
                              state = shiny::reactiveValues(user = u, projects_version = 0, share_project = NULL))
  # 1. La lectora pide renombrar: se rechaza y no queda `target`
  shiny::testServer(mod_projects_server, args = args_de(u$b), {
    session$setInputs(card = list(id = r$id, action = "rename", t = 1))
    expect_null(session$userData$target)
  })
  # 2. «Compartir» no deja un `target` aprovechable por rename_ok (así se renombraba el proyecto ajeno)
  shiny::testServer(mod_projects_server, args = args_de(u$b), {
    session$setInputs(card = list(id = r$id, action = "share", t = 2))
    expect_null(session$userData$target)
    session$setInputs(rename_value = "Hackeado", rename_ok = 1)
  })
  expect_equal(nombre(), original)
  # 3. Aunque `target` apunte a un proyecto ajeno, rename_ok lo vuelve a comprobar
  shiny::testServer(mod_projects_server, args = args_de(u$b), {
    session$userData$target <- r$id
    session$setInputs(rename_value = "Hackeado", rename_ok = 1)
  })
  expect_equal(nombre(), original)

  # La propietaria sí puede
  shiny::testServer(mod_projects_server, args = args_de(u$a), {
    session$setInputs(card = list(id = r$id, action = "rename", t = 1))
    session$setInputs(rename_value = "Nuevo nombre", rename_ok = 1)
  })
  expect_equal(nombre(), "Nuevo nombre")
})

test_that("compartir solo admite permisos de lector o editor", {
  con <- local_storage(); u <- dos_usuarios(con)
  r <- create_project(con, u$a, demo_sav(), "demo.sav")
  expect_false(share_project(con, r$id, "b@ejemplo.com", "propietario")$ok)
  expect_false(share_project(con, r$id, "b@ejemplo.com", NULL)$ok)
  expect_null(project_access(con, u$b$id, r$id))
  expect_true(share_project(con, r$id, "b@ejemplo.com", "editor")$ok)
  expect_equal(project_access(con, u$b$id, r$id), "editor")
})

test_that("delete_comment no borra comentarios de otro proyecto", {
  con <- local_storage(); u <- dos_usuarios(con)
  p1 <- create_project(con, u$a, demo_sav(), "demo.sav")
  p2 <- create_project(con, u$b, demo_sav(), "demo.sav")
  c2 <- add_comment(con, p2$id, u$b$id, "Comentario de Berta en su proyecto.")
  # Ana es propietaria de p1, pero el comentario es de p2
  delete_comment(con, p1$id, c2$id, u$a$id, is_owner = TRUE)
  expect_equal(nrow(list_comments(con, p2$id)), 1)
  delete_comment(con, p2$id, c2$id, u$b$id, is_owner = FALSE)
  expect_equal(nrow(list_comments(con, p2$id)), 0)
})
