guardar <- function(ftype, ...) {
  d <- read_any(demo_sav())
  spec <- c(list(type = "factorial", ftype = ftype, nclusters = "3", clusters = c("pam", "hclust"),
                 vars = if (ftype == "pca") c("edad", "ingresos", "ideologia", "confianza_ciencia") else c("genero", "internet", "educacion", "tv"),
                 passive = "region"), list(...))
  net <- suppressWarnings(net_build(d, spec))
  list(d = d, spec = spec, net = net, o = puntuaciones_opciones(d, net, spec))
}

test_that("guardar: las puntuaciones y los grupos son los de la nube, en sus grupos de variables", {
  x <- guardar("mca", maxn = 300)                                        # se dibuja una muestra
  expect_equal(x$o$nombre, c("F1", "F2", "grupos_3", "grupos_pam_3", "grupos_hclust_3"))
  paso <- paso_puntuaciones(x$d, x$net, x$spec, x$o)
  d <- apply_recipe(x$d, list(paso))
  i <- match(x$net$nodes[[x$net$options$nodeName]], rownames(x$d))       # los casos dibujados
  expect_equal(as.numeric(d$F1[i]), x$net$nodes$fx)
  expect_equal(as.numeric(d$F2[i]), x$net$nodes$fy)
  for (p in list(c("grupos_3", "Grupos(3)"), c("grupos_pam_3", "pam(3)"), c("grupos_hclust_3", "hclust(3)")))
    expect_equal(as.integer(d[[p[1]]][i]), numero_grupo(x$net$nodes[[p[2]]]), info = p[1])
  expect_equal(levels(d$grupos_3), paste("Grupo", 1:3))
  completos <- stats::complete.cases(x$d[c(x$spec$vars, "region")])
  expect_equal(!is.na(d$F1), completos)                                   # todos los analizados, no solo la muestra
  expect_equal(vgroup_vars(d, "Puntuaciones"), c("F1", "F2"))
  expect_equal(vgroup_vars(d, "Conglomerados"), c("grupos_3", "grupos_pam_3", "grupos_hclust_3"))
  expect_match(step_label(paso), "F1")
  # no depende del orden de las filas
  r <- rev(seq_len(nrow(x$d)))
  expect_equal(apply_recipe(subset_rows(x$d, r), list(paso))$F1, d$F1[r], ignore_attr = TRUE)
  # viaja en un archivo y el script de R da lo mismo
  vuelta <- apply_recipe(x$d, from_json_data(to_json_data(list(paso))))
  expect_equal(vuelta$F2, d$F2)
  expect_equal(vuelta$grupos_pam_3, d$grupos_pam_3)
  env <- new.env(); env$datos <- x$d
  eval(parse(text = paste(step_code(paso), collapse = "\n")), env)
  expect_equal(env$datos$F1, d$F1)
  expect_equal(env$datos$grupos_3, d$grupos_3)
  expect_setequal(vars_paso(paso, x$d), c(x$spec$vars, "region"))
  # un segundo guardado no pisa nada y se suma a los grupos
  o2 <- puntuaciones_opciones(d, x$net, x$spec)
  expect_equal(o2$nombre[1], "F1_2")
  d2 <- apply_recipe(d, list(paso_puntuaciones(d, x$net, x$spec, o2[1, ])))
  expect_equal(vgroup_vars(d2, "Puntuaciones"), c("F1", "F2", "F1_2"))
})

test_that("guardar: un tercer componente y los rotados, con pesos", {
  x <- guardar("pca", nfactors = 3, axes = "varimax", weight = "peso")
  expect_true(all(c("CP3", "RC1_varimax", "RC3_varimax") %in% x$o$nombre))
  e <- x$o[x$o$nombre %in% c("CP1", "CP3", "RC1_varimax", "RC3_varimax"), ]
  d <- apply_recipe(x$d, list(paso_puntuaciones(x$d, x$net, x$spec, e)))
  ok <- !is.na(d$CP1)
  expect_gt(sum(ok), 500)
  expect_lt(abs(stats::cor(d$CP1[ok], d$CP3[ok])), 0.2)                  # son componentes distintos
  i <- match(x$net$nodes[[x$net$options$nodeName]], rownames(x$d))
  expect_equal(as.numeric(d$RC1_varimax[i]), as.numeric(x$net$layouts[["varimax 1-2"]][, 1]))
})

test_that("guardar: avisos claros", {
  x <- guardar("mca")
  expect_error(paso_puntuaciones(x$d, x$net, x$spec, x$o[0, ]), "Marca al menos")
  o <- x$o[1, ]; o$nombre <- "genero"
  expect_error(paso_puntuaciones(x$d, x$net, x$spec, o), "Ya existe")
})

test_that("guardar desde el módulo de Análisis añade el paso", {
  d <- read_any(demo_sav())
  pasos <- list()
  ctx <- list(data = shiny::reactive(d), proj = shiny::reactiveValues(recipe = list(), original = d, dir = tempdir()),
              state = shiny::reactiveValues(redes_preset = NULL), can_edit = shiny::reactive(TRUE),
              results_changed = function() NULL, add_step = function(s) { pasos <<- c(pasos, list(s)); TRUE })
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    session$setInputs(type = "factorial", f_type = "mca", vars = c("genero", "internet", "prensa", "tv"), nclusters = "3", go = 1)
    session$setInputs(guardar = 1)
    session$setInputs(gu_si_1 = TRUE, gu_si_2 = FALSE, gu_si_3 = TRUE, gu_nom_1 = "eje1", gu_nom_3 = "tipos", guardar_ok = 1)
  })
  expect_length(pasos, 1)
  expect_equal(vapply(pasos[[1]]$vars, function(v) v$to, ""), c("eje1", "tipos"))
})
