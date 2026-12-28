# Unir otro archivo: claves que se emparejan aunque se escriban distinto y script igual que la aplicación

sin_lectura <- function(paso) {                         # el script lee el otro archivo: aquí ya lo tenemos
  cod <- step_code(paso)
  paste(cod[!grepl("read_any", cod)], collapse = "\n")
}

test_that("clave_union empareja 001, « 1 » y 1, y deja los códigos de texto como están", {
  expect_equal(clave_union(c("001", " 1 ", "2", "")), c("1", "1", "2", NA))
  expect_equal(clave_union(c(1, 2.5, NA)), c("1", "2.5", NA))
  expect_equal(clave_union(c("A01", " B2", "3")), c("A01", "B2", "3"))
})

test_that("añadir variables: emparejan por la clave, conservan el orden y el script da lo mismo", {
  a <- data.frame(id = c(3, 1, 2, 9), x = c("c", "a", "b", "z"))
  b <- data.frame(codigo = c("001", "002", "003"), x = c(10, 20, 30), y = factor(c("u", "v", "w")))
  paso <- list(op = "join", file = "f", source = "otro.csv", by = "id", by_other = "codigo", vars = c("x", "y"))
  r <- join_vars(a, b, "id", "codigo", c("x", "y"))
  expect_equal(names(r), c("id", "x", "x_2", "y"))
  expect_equal(r$x_2, c(30, 10, 20, NA))
  expect_equal(as.character(r$y), c("w", "u", "v", NA))
  env <- new.env(); env$datos <- a; env$otro <- b
  eval(parse(text = sin_lectura(paso), encoding = "UTF-8"), env)
  expect_equal(env$datos, r, ignore_attr = TRUE)
  expect_error(join_vars(a, data.frame(codigo = c("1", "01"), z = 1:2), "id", "codigo"), "se repite")
})

test_that("añadir casos: el script crea también la variable de origen", {
  skip_if_not_installed("data.table")
  a <- data.frame(p = c(1, 2)); b <- data.frame(p = 3)
  paso <- list(op = "append", file = "f", source = "ola2.sav", origin = "origen", labels = c("ola1.sav", "ola2.sav"))
  env <- new.env(); env$datos <- a; env$otro <- b
  eval(parse(text = sin_lectura(paso), encoding = "UTF-8"), env)
  app <- bind_cases(a, b, origin = "origen", origin_labels = c("ola1.sav", "ola2.sav"))
  expect_equal(env$datos$p, app$p)
  expect_equal(as.character(env$datos$origen), as.character(app$origen))
})
