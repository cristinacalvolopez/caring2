# Pesos, variables por grupos, categorías poco frecuentes, copiar categorías, tramos y aplicar pasos de otro proyecto

script_igual <- function(d, paso, vars) {
  env <- new.env(); env$datos <- d
  eval(parse(text = paste(step_code(paso), collapse = "\n"), encoding = "UTF-8"), env)
  app <- apply_step(d, paso)
  for (v in vars) expect_equal(env$datos[[v]], app[[v]], ignore_attr = TRUE, info = v)
  app
}

d0 <- data.frame(sexo = factor(c("M", "M", "M", "H", "H", NA)), edad = factor(c("j", "v", "v", "j", "v", "v")),
                 ingresos = c(10, 20, 30, 40, 50, 60), region = factor(c("N", "N", "S", "S", "S", "N")))

test_that("post-estratificación y raking reproducen los porcentajes de la población", {
  w <- calcular_pesos(d0, list(list(vars = "sexo", p = c(M = 0.5, H = 0.5))))
  ok <- !is.na(d0$sexo)
  expect_equal(as.numeric(tapply(w[ok], d0$sexo[ok], sum) / sum(w[ok])), c(0.5, 0.5))
  expect_equal(mean(w), 1)
  w2 <- calcular_pesos(d0, list(list(vars = "sexo", p = c(M = 50, H = 50)), list(vars = "edad", p = c(j = 40, v = 60))), total = 1000)
  expect_equal(sum(w2), 1000)
  expect_equal(as.numeric(tapply(w2, d0$edad, sum) / sum(w2)), c(0.4, 0.6), tolerance = 1e-6)
  w3 <- calcular_pesos(d0, list(list(vars = c("sexo", "edad"), p = c(`M × j` = .25, `M × v` = .25, `H × j` = .25, `H × v` = .25))))
  expect_equal(length(w3), 6)
  wt <- calcular_pesos(d0, list(list(vars = "sexo", p = c(M = 0.1, H = 0.9))), recorte = c(0.5, 2))
  expect_lte(max(wt) / mean(wt), 2 + 1e-9)
})

test_that("el paso de pesos comprueba las categorías y el script da lo mismo", {
  paso <- list(op = "weights", to = "peso", objetivos = list(list(vars = "sexo", p = c(M = .5, H = .5)),
                                                             list(vars = "edad", p = c(j = .4, v = .6))), total = 100)
  r <- script_igual(d0, paso, "peso")
  expect_equal(sum(r$peso), 100)
  expect_match(step_label(paso), "Calcular pesos peso \\(sexo, edad\\)")
  expect_error(apply_step(d0, list(op = "weights", to = "p", objetivos = list(list(vars = "sexo", p = c(M = .5, X = .5))))), "no hay casos")
  expect_error(apply_step(d0, list(op = "weights", to = "p", objetivos = list())), "al menos una")
})

test_that("variables por grupos: media, número de casos y % de una categoría", {
  expect_equal(por_grupos(d0, "ingresos", "region"), c(30, 30, 40, 40, 40, 30))
  expect_equal(por_grupos(d0, "ingresos", "region", "n"), c(3, 3, 3, 3, 3, 3))
  expect_equal(por_grupos(d0, "sexo", "region", "pct", "M"), c(100, 100, 100 / 3, 100 / 3, 100 / 3, 100))   # N: M, M y un perdido
  script_igual(d0, list(op = "aggregate", to = "ing_media", var = "ingresos", by = "region", stat = "media"), "ing_media")
  script_igual(d0, list(op = "aggregate", to = "pct_m", var = "sexo", by = c("region", "edad"), stat = "pct", categoria = "M"), "pct_m")
  expect_error(apply_step(d0, list(op = "aggregate", to = "x", var = "sexo", by = "region", stat = "media")), "no es numérica")
})

test_that("agrupar categorías poco frecuentes deja NS/NC aparte y el script da lo mismo", {
  d <- data.frame(p = factor(c("A", "A", "A", "B", "C", "D", "NS/NC"), levels = c("A", "B", "C", "D", "NS/NC")))
  r <- script_igual(d, list(op = "lump", raras = list(p = c("C", "D")), otras = "Otras"), "p_otras")
  expect_equal(levels(r$p_otras), c("A", "B", "Otras", "NS/NC"))
  expect_equal(sum(r$p_otras == "Otras"), 2)
  expect_error(apply_step(d, list(op = "lump", raras = list(p = c("Z", "D")))), "no tiene las categorías")
})

test_that("copiar categorías: por nombres (orden) o por códigos (etiquetas)", {
  m <- structure(factor(c("Sí", "No"), levels = c("Sí", "No")), codes = c(`Sí` = "1", No = "2"))
  a <- factor(c("No", "Sí"), levels = c("No", "Sí"))
  b <- structure(factor(c("si", "no", "si"), levels = c("no", "si")), codes = c(si = "1", no = "2"))
  expect_equal(levels(copiar_categorias(a, m)), c("Sí", "No"))
  expect_equal(as.character(copiar_categorias(b, m)), c("Sí", "No", "Sí"))
  expect_null(copiar_categorias(factor("x"), m))
  d <- data.frame(id = 1:3); d$m <- structure(factor(c("Sí", "No", "Sí"), levels = c("Sí", "No")), codes = attr(m, "codes")); d$b <- b
  r <- script_igual(d, list(op = "levels_copy", from = "m", vars = "b"), "b")
  expect_equal(levels(r$b), c("Sí", "No"))
})

test_that("tramos propuestos: igual amplitud, mismos casos y cortes redondos, sin los códigos 999", {
  x <- c(18:80, 999, 999)
  expect_equal(cortes_auto(x, 4, "iguales"), c(33.5, 49, 64.5))
  expect_equal(cortes_auto(x, 4, "redondos"), c(20, 40, 60))        # 4 tramos: <20, 20-40, 40-60, 60 o más
  expect_equal(cortes_auto(c(0, 10), 5, "redondos"), c(2, 4, 6, 8))
  q <- cortes_auto(x, 4, "cuantiles"); expect_length(q, 3); expect_true(all(q < 999))
})

test_that("aplicar los pasos de otro proyecto: solo los que encajan, con el motivo de los demás", {
  origen <- data.frame(sexo = factor(c("M", "H")), edad = c(20, 30), p1 = factor(c("a", "b")))
  destino <- data.frame(sexo = factor(c("H", "M", "M")), edad = c(40, 50, 60), p1 = factor(c("a", "b", "c")))
  receta <- list(
    list(op = "compute", to = "edad2", expr = "edad * 2"),
    list(op = "recode", var = "p1", to = "p1_r", groups = list(list(name = "A", from = "a"))),
    list(op = "label", var = "sexo", label = "Sexo"),
    list(op = "compute", to = "x", expr = "renta + 1"),
    list(op = "join", file = "f", by = "sexo", vars = "z"))
  r <- pasos_compatibles(destino, receta, requisitos_receta(origen, receta))
  expect_equal(vapply(r$pasos, `[[`, logical(1), "ok"), c(TRUE, FALSE, TRUE, FALSE, FALSE))
  expect_match(r$pasos[[2]]$motivo, "mismas categorías")
  expect_match(r$pasos[[5]]$motivo, "otro proyecto")
  expect_length(r$aplicables, 2)
  expect_equal(r$datos$edad2, c(80, 100, 120))
  expect_equal(attr(r$datos$sexo, "label"), "Sexo")
})

test_that("un paso desactivado no se aplica, no cuenta para los nombres y el script lo cita en un comentario", {
  d <- data.frame(edad = c(20, 30, 40))
  receta <- list(list(op = "compute", to = "e2", expr = "edad * 2", off = TRUE),
                 list(op = "compute", to = "e3", expr = "edad * 3"))
  out <- apply_recipe(d, receta)
  expect_false("e2" %in% names(out))
  expect_equal(out$e3, c(60, 90, 120))
  code <- recipe_to_code(receta, "datos.csv")
  expect_match(paste(code, collapse = "\n"), "Pasos desactivados")
  expect_false(any(grepl("edad \\* 2", code[!grepl("^#", code)])))
  # si se activa otra vez, vuelve
  receta[[1]]$off <- NULL
  expect_equal(apply_recipe(d, receta)$e2, c(40, 60, 80))
})

test_that("que_hace_paso cuenta variables nuevas, cambiadas y los casos que cambian", {
  a <- data.frame(x = c(1, 2, 3), s = factor(c("a", "b", "a")))
  b <- a; b$x[2] <- 20; b$y <- 1:3; attr(b$s, "label") <- "Sexo"
  q <- que_hace_paso(a, b)
  expect_equal(q$nuevas, "y")
  expect_equal(unname(q$cambiadas[["x"]]), 1)
  expect_equal(unname(q$cambiadas[["s"]]), -1)          # solo cambia la etiqueta
  expect_length(q$quitadas, 0)
})

test_that("los pasos se guardan en un archivo y se comprueban al leerlo", {
  origen <- data.frame(sexo = factor(c("H", "M", "H")), edad = c(20, 50, 30))
  receta <- list(list(op = "compute", to = "e2", expr = "edad * 2"),
                 list(op = "label", var = "sexo", label = "Sexo"))
  f <- tempfile(fileext = ".json")
  writeLines(to_json_data(paquete_pasos(origen, receta, NULL, "Oleada 1")), f)
  x <- leer_paquete_pasos(f)
  expect_equal(x$proyecto, "Oleada 1")
  expect_length(x$pasos, 2)
  destino <- data.frame(sexo = factor(c("M", "H")), edad = c(10, 70))
  r <- pasos_compatibles(destino, x$pasos, x$requisitos)
  expect_true(all(vapply(r$pasos, `[[`, logical(1), "ok")))
  expect_equal(r$datos$e2, c(20, 140))
  # sin la variable que usa el paso, no se aplica
  r2 <- pasos_compatibles(destino[, "sexo", drop = FALSE], x$pasos, x$requisitos)
  expect_false(r2$pasos[[1]]$ok)
  # un archivo que no es de pasos se rechaza
  g <- tempfile(fileext = ".json"); writeLines(to_json_data(list(a = 1)), g)
  expect_error(leer_paquete_pasos(g))
  h <- tempfile(fileext = ".json")
  writeLines(to_json_data(list(caring2 = "pasos", version = 1L, pasos = list(list(op = "system", cmd = "ls")))), h)
  expect_error(leer_paquete_pasos(h))
})

test_that("se detectan las baterías de preguntas y se igualan sus categorías", {
  lv <- c("Mucha", "Bastante", "Poca", "Ninguna", "NS/NC")
  f <- function(l) factor(l[c(1, 2, 3, 4, 5, 1)], levels = l)
  d <- data.frame(id = 1:6, conf_gob = f(lv), conf_jue = f(lv), conf_pre = f(rev(lv)), edad = 20:25,
                  p12a = factor(rep(c("Sí", "No"), 3)), x = 1:6, p12b = factor(rep(c("Sí", "No"), 3), levels = c("Sí", "No")),
                  p12c = factor(rep(c("No", "Sí"), 3)), sexo = factor(rep(c("H", "M"), 3)))
  attr(d$conf_gob, "label") <- "Confianza en: el Gobierno"; attr(d$conf_jue, "label") <- "Confianza en: los jueces"
  attr(d$conf_pre, "label") <- "Confianza en: la prensa"
  b <- detectar_baterias(d)
  expect_length(b, 2)
  expect_equal(b[[1]]$vars, c("conf_gob", "conf_jue", "conf_pre"))
  expect_false(b[[1]]$mismo_orden)
  expect_equal(b[[1]]$nombre, "conf")
  expect_equal(b[[1]]$etiqueta, "Confianza")
  expect_equal(b[[2]]$vars, c("p12a", "p12b", "p12c"))
  out <- apply_recipe(d, list(list(op = "levels_copy", from = "conf_gob", vars = c("conf_jue", "conf_pre"))))
  expect_equal(levels(out$conf_pre), lv)
  expect_equal(as.character(out$conf_pre), as.character(d$conf_pre))
  expect_length(detectar_baterias(d[, c("id", "edad", "sexo")]), 0)
})
