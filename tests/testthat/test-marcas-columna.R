# Asteriscos en las tablas de una variable por otra y su columna aparte al dibujarlas

mc_d <- read_any(ext_file("demo_encuesta.sav"))

mc_mr <- local({
  set.seed(6)
  d <- mc_d
  for (k in 1:6) d[[paste0("m_", k)]] <- factor(sample(c("Sí", "No"), nrow(d), TRUE, c(0.4, 0.6)))
  d$m_1[d$genero == levels(d$genero)[1]] <- "Sí"                   # alguna diferencia segura
  d$m_4[d$m_1 == "Sí"] <- "Sí"
  d <- apply_step(d, list(op = "mrset", name = "a", type = "dicotomias", vars = paste0("m_", 1:3), value = "Sí"))
  apply_step(d, list(op = "mrset", name = "b", type = "dicotomias", vars = paste0("m_", 4:6), value = "Sí"))
})

estrellas <- function(t) unname(attr(t, "sig_celdas") %||% matrix(0L, nrow(t), ncol(t)))

test_that("una variable por otra lleva las mismas marcas que la tabla amplia, en todos los porcentajes", {
  d <- mc_d
  set.seed(2); d$pw <- runif(nrow(d), 0.5, 2)
  cats <- seq_len(nlevels(d$internet))
  for (w in list(NULL, "pw")) for (pct in c("col", "row", "total")) for (ast in c("resto", "total")) {
    dos <- explore_two(d, "internet", "educacion", weight = w, pct = pct, asteriscos = ast)$table
    amplia <- cruces_tabla(cruces_calcular(d, "internet", "educacion", weight = w),
                           switch(pct, col = "pct_col", row = "pct_row", "pct_tot"), asteriscos = ast)
    i <- match(levels(d$internet), amplia[[1]])
    cv <- match(levels(d$educacion), names(amplia))
    expect_equal(estrellas(dos)[cats, 1 + seq_along(cv)], estrellas(amplia)[i, cv], info = paste(pct, ast, w %||% "sin peso"))
  }
  r <- explore_two(d, "internet", "educacion")
  expect_true(any(estrellas(r$table) != 0))
  expect_true(any(grepl("%[*]+$", unlist(r$table))))
  expect_match(r$stats, "en naranja")
  # los Total y la fila de casos no se marcan
  expect_true(all(estrellas(r$table)[r$table[[1]] %in% c("Total", "n"), ] == 0))
  expect_true(all(estrellas(r$table)[, names(r$table) == "Total"] == 0))
  # sin marcar, o en cursiva
  no <- explore_two(d, "internet", "educacion", asteriscos = "no")
  expect_null(attr(no$table, "sig_celdas")); expect_false(any(grepl("*", unlist(no$table), fixed = TRUE)))
  cur <- explore_two(d, "internet", "educacion", simbolos = character())
  expect_false(isTRUE(attr(cur$table, "sig_ast"))); expect_false(any(grepl("*", unlist(cur$table), fixed = TRUE)))
  expect_match(cur$stats, "En cursiva")
  expect_length(columnas_marcadas(cur$table), 0)
  # y la receta guardada manda
  spec <- list(mode = "two", v1 = "internet", v2 = "educacion", pct = "col", asteriscos = "no")
  expect_null(attr(explore_from_spec(d, spec)$table, "sig_celdas"))
})

test_that("las medias de una numérica y las casillas de dos conjuntos se marcan como en la tabla amplia", {
  d <- mc_d
  dos <- explore_two(d, "edad", "educacion")$table
  amplia <- cruces_tabla(cruces_calcular(d, "edad", "educacion"), "pct_col")
  expect_equal(estrellas(dos)[, 3], estrellas(amplia)[amplia[[1]] == "Media", match(levels(d$educacion), names(amplia))])
  expect_equal(columnas_marcadas(dos), 3L)                      # solo la de las medias

  r <- explore_from_spec(mc_mr, list(mode = "two", v1 = "mr:a", v2 = "mr:b"))
  amplia <- cruces_tabla(cruces_calcular(mc_mr, "mr:a", "mr:b"), "pct_row")
  i <- match(r$table[[1]][1:3], amplia[[1]])
  cv <- match(names(r$table)[2:4], names(amplia))
  expect_equal(estrellas(r$table)[1:3, 2:4], estrellas(amplia)[i, cv])
  expect_true(any(estrellas(r$table) != 0))
})

test_that("al dibujarla, cada columna con marcas son dos y el título abarca las dos", {
  d <- mc_d
  t <- explore_two(d, "internet", "educacion")$table
  k <- nlevels(d$educacion)
  expect_equal(columnas_marcadas(t), 1L + seq_len(k))           # ni las etiquetas ni el Total

  h <- as.character(html_table(t))
  cuenta <- function(que) lengths(regmatches(h, gregexpr(que, h)))
  expect_equal(cuenta('<th colspan="2" class="num par">'), k)
  expect_equal(cuenta('class="col-ast"'), k * nrow(t))
  expect_equal(cuenta('class="num con-ast"'), k * nrow(t))
  expect_no_match(h, "%[*]")                                     # el número, sin asteriscos; van en su casilla
  expect_match(h, '<span class="ast"')

  x <- tabla_desdoblada(t)
  expect_equal(ncol(x), ncol(t) + k)
  expect_true(all(grepl("%$|^[0-9]+$", x[[2]])))
  expect_true(all(grepl("^[*]*$", x[[3]])))
  expect_equal(paste0(x[[2]], x[[3]]), t[[2]])

  ft <- flextable_caring(t)
  expect_equal(flextable::ncol_keys(ft), ncol(x))
  ancho <- unname(dim(ft)$widths)
  entero <- unname(dim(flextable_caring(explore_two(d, "internet", "educacion", asteriscos = "no")$table))$widths)
  expect_true(all(ancho[c(2, 4)] + ancho[c(3, 5)] >= entero[2:3] - 0.01))   # la pareja no es más estrecha que la columna sola
  # las cifras a la derecha y las marcas a la izquierda
  al <- ft$body$styles$pars$text.align$data
  expect_true(all(al[, 2] == "right")); expect_true(all(al[, 3] == "left"))
})

test_that("la tabla amplia desdoblada conserva sus cabeceras, y sus trozos y exportaciones funcionan", {
  d <- mc_d
  r <- explore_cruces(d, c("internet", "edad"), c("educacion", "genero"))
  t <- r$table
  x <- tabla_desdoblada(t)
  marc <- columnas_marcadas(t)
  expect_equal(marc, 3:9)                                        # todas las categorías, con o sin marcas
  expect_equal(ncol(x), ncol(t) + length(marc))
  sup <- attr(x, "cab_superior")
  expect_equal(sup$desde[sup$texto == "Género"], 3 + 2 * nlevels(d$educacion))
  expect_equal(max(sup$hasta), ncol(x))
  h <- as.character(html_table(t))
  expect_match(h, paste0('colspan="', 2 * nlevels(d$educacion), '"'))
  # un trozo de la tabla sigue partiendo las mismas columnas, tengan marcas o no
  p <- tabla_parte(t, filas = 1:2, columnas = c(1, 2, 8, 9))
  expect_equal(columnas_marcadas(p), 3:4)
  # repartida (letra y anchos fijados): la flextable tiene una columna más por cada una partida
  plan <- plan_tabla(t, "pptx", 300, 200, 300, 500)
  parte <- plan$partes[[1]]
  trozo <- tabla_de_parte(t, parte)
  ft <- ajustar_flextable(flextable_caring(trozo), parte, trozo)
  expect_equal(flextable::ncol_keys(ft), ncol(trozo) + length(columnas_marcadas(trozo)))
  expect_equal(sum(dim(ft)$widths) * 72, sum(parte$anchos), tolerance = 0.01)

  # Informes: las posiciones de cada variable de columna cuentan las casillas del HTML
  dir <- withr::local_tempdir()
  id <- save_result(dir, "tabla", r$title, list(table = t, spec = list(cols = c("educacion", "genero"))))
  a <- editor_assets(dir, list_results(dir))$results[[id]]
  i <- lapply(a$columnas, function(c) unlist(c$i))
  expect_equal(lengths(i), 2L * c(nlevels(d$educacion), nlevels(d$genero)))
  expect_equal(unlist(i), seq(2, ncol(x) - 1))

  # y el Excel de Informes también lleva los asteriscos en su columna
  doc <- list(title = "d", type = "report", pages = list(list(id = "p1", elements = list(
    list(id = "e1", kind = "result", ref = id, x = 0, y = 0, w = 500, h = 300)))))
  f <- withr::local_tempfile(fileext = ".xlsx")
  export_tables_xlsx(dir, doc, f)
  v <- openxlsx::read.xlsx(f, sheet = 1, colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE)
  expect_true("***" %in% unlist(v))
  expect_false(any(grepl("%[*]", unlist(v))))
})

test_that("con una variable a cada lado, el panel ofrece marcar las casillas y el resultado lo sigue", {
  ctx <- list(data = shiny::reactive(mc_d), can_edit = shiny::reactive(TRUE), results_changed = function() NULL)
  shiny::testServer(mod_explorar_server, args = list(ctx = ctx), {
    session$setInputs(mode = "two", vs = "internet", fs = "internet", cs = "educacion", weight = "", nombres = "etiqueta")
    h <- as.character(output$options$html)
    expect_match(h, "Marcar las casillas que difieren"); expect_match(h, "Significación (***)", fixed = TRUE)
    expect_false(is.null(attr(result()$table, "sig_celdas")))
    session$setInputs(cr_est_ast = FALSE)
    expect_false(isTRUE(attr(result()$table, "sig_ast")))
    session$setInputs(cr_ast = "no")
    expect_null(attr(result()$table, "sig_celdas"))
    session$setInputs(cs = "edad", cr_ast = "resto", cr_est_ast = TRUE)
    expect_match(as.character(output$options$html), "Con el resto de los grupos")
  })
})

test_that("un conjunto con una categórica o una numérica marca las casillas como la tabla amplia", {
  d <- mc_mr
  # mismas casillas y con los mismos asteriscos que al cruzarlo, con dos variables de columnas, en la tabla amplia
  r <- explore_mr_cat(d, "mr:a", "educacion")
  amplia <- explore_cruces(d, "mr:a", c("educacion", "genero"), cols = c("educacion", "genero"))$table
  grupos <- levels(droplevels(d$educacion))
  for (op in r$table[[1]][r$table[[1]] != "Casos (n)"]) {
    fila <- which(amplia[[1]] == op)
    expect_equal(unname(unlist(r$table[r$table[[1]] == op, grupos])), unname(unlist(amplia[fila, grupos])), info = op)
  }
  expect_false(any(grepl("[*]", r$table[[1]])))                   # ya no van junto al nombre de la opción
  expect_no_match(r$stats, "opciones difieren")
  expect_true(any(estrellas(r$table) != 0))
  expect_false(any(grepl("%[*]", unlist(explore_mr_cat(d, "mr:a", "educacion", asteriscos = "no")$table))))

  n <- explore_mr_num(d, "mr:a", "edad")
  expect_false(any(grepl("[*]", n$table[[1]])))
  expect_true(all(grepl("^[0-9]+,[0-9]+[*]*$", n$table$Media[n$table[[1]] != "Total"])))
  expect_match(n$stats, "quienes no la marcan")
  expect_false(any(grepl("[*]", explore_mr_num(d, "mr:a", "edad", asteriscos = "no")$table$Media)))
})
