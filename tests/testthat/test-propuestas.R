# Nombre y etiqueta propuestos a partir de lo que comparten las variables (índices, conjuntos, grupos)

test_that("el nombre propuesto es lo que comparten los nombres", {
  expect_equal(nombre_comun(c("p12_1", "p12_2", "p12_3")), "p12")
  expect_equal(nombre_comun(c("confianza_gobierno", "confianza_jueces")), "confianza")
  expect_equal(nombre_comun(c("p12a", "p12b")), "p12")
  expect_equal(nombre_comun(c("gob_conf", "jue_conf")), "conf")
  expect_equal(nombre_comun(c("v10", "v11")), "")                 # no parte un número
  expect_equal(nombre_comun(c("edad", "sexo")), "")
  expect_equal(nombre_libre("p12", c("p12", "p12_2")), "p12_3")
})

test_that("la etiqueta propuesta es lo que comparten las etiquetas, sin numeración ni palabras sueltas al final", {
  expect_equal(etiqueta_comun(c("Confianza en: el Gobierno", "Confianza en: los jueces")), "Confianza")
  expect_equal(etiqueta_comun(c("P12. Grado de satisfacción con la sanidad", "P12. Grado de satisfacción con la educación")),
               "Grado de satisfacción")
  expect_equal(etiqueta_comun(c("Gobierno: confianza", "Jueces: confianza")), "Confianza")
  expect_equal(etiqueta_comun(c("Edad", "Sexo")), "")
})

test_that("la propuesta usa las etiquetas de los datos y evita nombres ocupados", {
  d <- data.frame(conf_gob = 1:3, conf_jue = 3:1, conf = 1:3)
  attr(d$conf_gob, "label") <- "Confianza en el Gobierno"; attr(d$conf_jue, "label") <- "Confianza en los jueces"
  expect_equal(propuesta_nombre_etiqueta(d, c("conf_gob", "conf_jue")), list(name = "conf_2", label = "Confianza"))
})

test_that("los paréntesis se conservan cerrados o se quitan si quedan abiertos", {
  expect_equal(etiqueta_comun(c("Autoubicación ideológica (1-10)", "Autoubicación ideológica (1-10) (invertida)")),
               "Autoubicación ideológica (1-10)")
  expect_equal(etiqueta_comun(c("Confianza (en el Gobierno)", "Confianza (en los jueces)")), "Confianza")
})
