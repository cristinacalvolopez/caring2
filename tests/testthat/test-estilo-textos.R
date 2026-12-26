# Normas de estilo de los textos de caring2, comprobadas en el código fuente.

raiz_paquete <- function() normalizePath(testthat::test_path("..", ".."))

lineas_fuente <- function() {
  r <- raiz_paquete()
  fs <- c(list.files(file.path(r, "R"), "\\.R$", full.names = TRUE),
          list.files(file.path(r, "inst", "app", "www"), "\\.(js|html)$", full.names = TRUE))
  do.call(rbind, lapply(fs, function(f) {
    l <- readLines(f, warn = FALSE, encoding = "UTF-8")
    data.frame(archivo = basename(f), n = seq_along(l), texto = l)
  }))
}

test_that("el símbolo % va pegado al número, sin espacio delante («51,2%»)", {
  skip_if_not(dir.exists(file.path(raiz_paquete(), "R")))
  l <- lineas_fuente()
  # un número seguido de espacio y % (que no sea un operador de R como %in%, %% o %*%), o un texto que empieza por " %"
  mal <- l[grepl("[0-9] %(?![[:alnum:]_%|*/>])", l$texto, perl = TRUE) | grepl("\" %\"", l$texto, fixed = TRUE), ]
  expect_equal(nrow(mal), 0, info = paste(mal$archivo, mal$n, trimws(mal$texto), sep = ":", collapse = "\n"))
  expect_equal(fmt_pct(0.512), "51,2%")
})

test_that("la prueba se llama χ² en las tablas y explicaciones, no «chi-cuadrado»", {
  skip_if_not(dir.exists(file.path(raiz_paquete(), "R")))
  l <- lineas_fuente()
  mal <- l[grepl("chi-cuadrado|chi cuadrado|ji cuadrado", l$texto, ignore.case = TRUE), ]
  expect_equal(nrow(mal), 0, info = paste(mal$archivo, mal$n, trimws(mal$texto), sep = ":", collapse = "\n"))
})
