# Conjuntos de dicotomías: opciones «Ninguno» y «NS/NC», y el % de cada opción sobre quienes contestan su pregunta

# tres dicotomías con casos de cada clase. Filas 1-6 a mano; el resto, contestadas del todo
nn_datos <- function(n = 120) {
  set.seed(7)
  f <- function(p) factor(ifelse(runif(n) < p, "Sí", "No"), levels = c("Sí", "No"))
  d <- data.frame(a = f(.6), b = f(.3), c = f(.2))
  d$a[1:6] <- c("No", "No", NA, NA, "Sí", "No")
  d$b[1:6] <- c("No", "No", NA, NA, NA, NA)
  d$c[1:6] <- c("No", NA, NA, NA, NA, "No")
  d$a[7:30][runif(24) < .5] <- NA                                        # sin contestar, repartidos
  d$b[31:45] <- NA
  d$sexo <- factor(sample(c("H", "M"), n, TRUE))
  d$edad <- round(runif(n, 18, 80))
  d$peso <- round(runif(n, .5, 2), 2)
  for (v in c("a", "b", "c")) attr(d[[v]], "label") <- v                 # la opción se llama como la variable
  d
}
nn_set <- function(...) c(list(op = "mrset", name = "s", label = "Cosas", type = "dicotomias", vars = c("a", "b", "c"),
                               value = "Sí"), list(...))
nn_con <- function(d, ...) apply_recipe(d, list(nn_set(...)))
nn_inc <- function(x) mr_incidences(x, mrsets(x)$s)

test_that("«Ninguno», NS/NC y los no preguntados se distinguen", {
  d <- nn_datos()
  x <- nn_con(d, ninguno = TRUE, fila_nsnc = TRUE)
  m <- nn_inc(x)
  expect_equal(names(m), c("a", "b", "c", "Ninguno", "NS/NC"))
  expect_equal(attr(m, "extras"), c("Ninguno", "NS/NC"))
  expect_equal(m$Ninguno[1:6], c(1L, 0L, NA, NA, 0L, 0L))                # 3 y 4: sin ningún dato, fuera
  expect_equal(m$`NS/NC`[1:6], c(0L, 1L, NA, NA, 0L, 1L))                # 2 y 6: nada marcado y algo en blanco
  r <- mr_reparto(x, mrsets(x)$s)
  expect_equal(sum(r), nrow(d))
  expect_equal(r[["fuera"]], sum(is.na(d$a) & is.na(d$b) & is.na(d$c)))
  todo <- !is.na(d$a) & !is.na(d$b) & !is.na(d$c)
  expect_equal(r[["ninguno"]], sum(todo & d$a == "No" & d$b == "No" & d$c == "No", na.rm = TRUE))
  f <- mr_freq(x, mrsets(x)$s)
  expect_true(all(is.na(f$pct_resp[4:5])))                               # no son respuestas
  expect_equal(sum(f$pct_resp[1:3]), 1)
  # sin pedir nada, el conjunto es el de siempre
  sin <- nn_con(d)
  expect_equal(names(nn_inc(sin)), c("a", "b", "c"))
  expect_null(attr(nn_inc(sin), "extras"))
  expect_false(any(mr_opciones_campos %in% names(mrsets(sin)$s)))
})

test_that("los valores de NS/NC y de «No procede» se leen como tales", {
  d <- data.frame(a = c("Sí", "No", "NS/NC", "No procede", "No", "No procede"),
                  b = c("No", "No", "NS/NC", "No procede", "NS/NC", "No"), stringsAsFactors = TRUE)
  x <- apply_recipe(d, list(list(op = "mrset", name = "s", type = "dicotomias", vars = c("a", "b"), value = "Sí",
                                 ninguno = TRUE, fila_nsnc = TRUE, nsnc = "NS/NC", np = "No procede")))
  m <- nn_inc(x)
  expect_equal(m$Ninguno, c(0L, 1L, 0L, NA, 0L, 1L))                    # 6: preguntada solo por b y dice que no
  expect_equal(m$`NS/NC`, c(0L, 0L, 1L, NA, 1L, 0L))
  expect_equal(mr_reparto(x, mrsets(x)$s), c(alguna = 1L, ninguno = 2L, sin_contestar = 2L, fuera = 1L))
  # un valor no puede ser dos cosas, y «Ninguno» solo en dicotomías
  paso <- function(...) apply_step(x, list(op = "mrset_opciones", name = "s", ninguno = TRUE, ...))
  expect_error(paso(nsnc = "Sí"), "marcado")
  expect_error(paso(nsnc = "NS/NC", np = "NS/NC"), "a la vez")
  expect_error(apply_step(x, list(op = "mrset_opciones", name = "nada")), "No existe")
  cats <- apply_step(d, list(op = "mrset", name = "k", type = "categorias", vars = c("a", "b")))
  expect_error(apply_step(cats, list(op = "mrset_opciones", name = "k", ninguno = TRUE)), "dicotomías")
})

test_that("cómo se proponen los valores de NS/NC y «No procede»", {
  nsnc <- c("NS/NC", "Ns/Nc (NO LEER)", "N.S.", "N.C.", "N.S./N.C.", "No sabe", "No contesta", "No sé", "No sé / No contesto")
  no <- c("Sí", "No", "No apoyaria", "Nunca", "Ninguno", "No se ha planteado votar", "No")
  np <- c("No procede", "N.P.", "No procede (filtro)", "No se aplica")
  expect_true(all(mr_parece_nsnc(nsnc)))
  expect_false(any(mr_parece_nsnc(c(no, np))))
  expect_true(all(mr_parece_np(np)))
  expect_false(any(mr_parece_np(c(no, nsnc))))
})

test_that("con la base por pregunta, cada opción coincide con su variable suelta", {
  d <- nn_datos()
  x <- nn_con(d, base = "opcion")
  f <- mr_freq(x, mrsets(x)$s)
  solas <- vapply(c("a", "b", "c"), function(v) mean(d[[v]] == "Sí", na.rm = TRUE), 1)
  expect_equal(f$pct_casos, unname(solas))
  expect_equal(f$base, unname(vapply(c("a", "b", "c"), function(v) sum(!is.na(d[[v]])), 1)))
  fp <- mr_freq(x, mrsets(x)$s, d$peso)
  expect_equal(fp$pct_casos[1], weighted.mean(d$a[!is.na(d$a)] == "Sí", d$peso[!is.na(d$a)]))
  # y en la tabla de varias variables, el % válido
  t1 <- explore_super(x, c("mr:s", "a"))$table
  expect_equal(t1[["% válido / Desv. típica"]][2], fmt_pct(solas[["a"]]))
  expect_match(explore_super(x, c("mr:s", "a"))$stats, "base cambia")
  # juntar opciones: sin ninguna marcada y con alguna sin contestar, no se sabe
  j <- apply_recipe(x, list(list(op = "mrset_merge", name = "s", merge = list(list(name = "a o b", from = c("a", "b"))))))
  ab <- nn_inc(j)[["a o b"]]
  esperado <- ifelse(d$a %in% "Sí" | d$b %in% "Sí", 1, ifelse(is.na(d$a) | is.na(d$b), NA, 0))
  expect_equal(ab, esperado)
})

test_that("en las tablas amplias, cada opción da los mismos % y las mismas marcas que su variable", {
  d <- nn_datos(300)
  x <- nn_con(d, base = "opcion", ninguno = TRUE)
  x$peso <- d$peso
  for (peso in list(NULL, "peso")) {
    cubo <- cruces_calcular(x, c("mr:s", "a", "b", "c"), "sexo", peso)
    expect_true(cubo$por_opcion)
    for (e in c("pct_col", "pct_row", "pct_tot", "n")) for (ast in c("resto", "total")) {
      t <- cruces_tabla(cubo, e, asteriscos = ast)
      roles <- attr(t, "roles"); cab <- which(roles == "cab")
      marcas <- attr(t, "sig_celdas") %||% matrix(0L, nrow(t), ncol(t))
      opciones <- cab[1] + which(t[[1]][-seq_len(cab[1])] %in% c("a", "b", "c"))[1:3]
      for (i in 1:3) {
        si <- cab[i + 1] + which(t[[1]][-seq_len(cab[i + 1])] == "Sí")[1]
        cols <- if (e == "pct_tot") 3:4 else 2:4             # el Total del «sobre el total» es el % de la fila
        expect_equal(unlist(t[opciones[i], cols], use.names = FALSE), unlist(t[si, cols], use.names = FALSE),
                     info = paste(peso, e, ast, i))
        expect_equal(marcas[opciones[i], ], marcas[si, ], info = paste("marcas", peso, e, ast, i))
      }
    }
  }
  expect_match(cruces_notas(cubo), "base cambia")
  # sin la base por pregunta, todo como antes: sin matrices por casilla
  y <- nn_con(d)
  cubo <- cruces_calcular(y, "mr:s", "sexo")
  expect_false(cubo$por_opcion)
  expect_null(cubo$filas[[1]]$cruces$sexo$m_col_w)
})

test_that("conjuntos en columnas y numéricas en filas, con la base por pregunta", {
  d <- nn_datos(300)
  x <- nn_con(d, base = "opcion")
  cubo <- cruces_calcular(x, c("sexo", "edad"), "mr:s")
  t <- cruces_tabla(cubo, "pct_col")
  h <- which(t[[1]] == "H")
  expect_equal(t[h, "b"], cruces_tabla(cruces_calcular(x, "sexo", "b"), "pct_col")[h, "Sí"], ignore_attr = TRUE)
  # la media de «resto» deja fuera a quien no contesta esa pregunta
  r <- cubo$filas[[2]]$cruces[["mr:s"]]$resto
  expect_equal(unname(r$n_sp["b"]), sum(d$b %in% "No"))
  # % horizontales: cada columna, sobre quienes cuentan en ella
  th <- cruces_tabla(cubo, "pct_row")
  expect_equal(th[1, "b"], fmt_pct(sum(d$b %in% "Sí") / sum(!is.na(d$b))))
})

test_that("el resto de resultados de Explorar admite las opciones nuevas", {
  d <- nn_datos()
  x <- apply_recipe(d, list(nn_set(base = "opcion", ninguno = TRUE, fila_nsnc = TRUE),
                            list(op = "mrset", name = "t", type = "dicotomias", vars = c("a", "b"), value = "Sí")))
  u <- explore_mr(x, "mr:s", orden = "asc")
  expect_setequal(utils::tail(u$table$Opción, 3)[1:2], c("Ninguno", "NS/NC"))       # al ordenar, al final
  expect_equal(u$table$`% de respuestas`[u$table$Opción == "Ninguno"], "–")
  expect_equal(u$table$`% de casos`[u$table$Opción == "Total"], "–")
  cat <- explore_mr_cat(x, "mr:s", "sexo")$table
  expect_equal(cat$H[cat[[1]] == "a" | startsWith(cat[[1]], "a *")], fmt_pct(mean(d$a[d$sexo == "H"] == "Sí", na.rm = TRUE)))
  num <- explore_mr_num(x, "mr:s", "edad")$table
  expect_equal(num$`Media de quienes no la marcan`[1], fmt_num(mean(d$edad[d$a %in% "No"])))
  expect_s3_class(explore_mr_mr(x, "mr:s", "mr:t")$table, "data.frame")
  expect_true(all(c("Ninguno", "NS/NC") %in% explore_mr_mr(x, "mr:t", "mr:s")$table |> names()))
  # en la red no hay nodo «Ninguno» ni «NS/NC»
  expect_equal(names(mr_network_incidences(x, list(vars = "mr:s"))$m), c("a", "b", "c"))
  # las opciones añadidas se pueden renombrar y ordenar
  y <- apply_step(x, list(op = "mrset_edit", name = "s", label = "Cosas", relabel = list(Ninguno = "Ninguna cosa"),
                          order = list("Ninguna cosa", "a")))
  m <- nn_inc(y)
  expect_equal(names(m), c("Ninguna cosa", "a", "b", "c", "NS/NC"))
  expect_equal(attr(m, "extras"), c("Ninguna cosa", "NS/NC"))
})

test_that("el historial y el script de R llevan las opciones", {
  d <- nn_datos()
  ruta <- withr::local_tempfile(fileext = ".rds"); saveRDS(d, ruta)
  receta <- list(nn_set(),
                 list(op = "mrset_merge", name = "s", merge = list(list(name = "a o b", from = c("a", "b")))),
                 list(op = "rename", var = "c", to = "cine"),
                 list(op = "mrset_opciones", name = "s", ninguno = TRUE, fila_nsnc = TRUE, base = "opcion"))
  x <- apply_recipe(read_any(ruta), receta)
  expect_match(step_label(receta[[4]]), "Ninguno.*NS/NC.*cada pregunta")
  codigo <- recipe_to_code(receta, gsub("\\\\", "/", ruta))
  env <- new.env()
  eval(parse(text = codigo), env)
  expect_equal(as.matrix(env$conjuntos$s), as.matrix(nn_inc(x)), ignore_attr = TRUE)
  expect_equal(names(env$conjuntos$s), names(nn_inc(x)))
  # quitar las opciones
  z <- apply_recipe(x, list(list(op = "mrset_opciones", name = "s")))
  expect_equal(names(nn_inc(z)), c("a o b", "c"))                        # la variable conserva su etiqueta
})

test_that("en Datos se piden al crear el conjunto y se cambian al editarlo", {
  d0 <- nn_datos()
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  anadir <- function(step, ...) { proj$recipe <- c(proj$recipe, list(step)); TRUE }
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE), add_step = anadir, upsert_step = anadir,
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    session$setInputs(mr_name = "s", mr_label = "Cosas", mr_type = "dicotomias", mr_vars = c("a", "b", "c"), mr_value = "Sí",
                      mr_ninguno = TRUE, mr_fila_nsnc = FALSE, mr_por_opcion = FALSE)
    expect_match(as.character(output$mr_preview$html), "no marcan ninguna")
    session$setInputs(mr_create = 1)
    expect_true(mrsets(data())$s$ninguno)
    expect_null(mrsets(data())$s$base)

    session$setInputs(pick = "mr:s")
    session$setInputs(ed_label = "Cosas", ed1_ninguno = TRUE, ed1_fila_nsnc = TRUE, ed1_por_opcion = TRUE)
    session$setInputs(ed_save = 1)
    expect_equal(proj$recipe[[length(proj$recipe)]]$op, "mrset_opciones")
    expect_equal(names(nn_inc(data())), c("a", "b", "c", "Ninguno", "NS/NC"))
    expect_equal(mrsets(data())$s$base, "opcion")

    n <- length(proj$recipe)
    session$setInputs(pick = "mr:otro")                                  # no existe: nada
    session$setInputs(pick = "mr:s")
    session$setInputs(ed_label = "Cosas", ed2_ninguno = TRUE, ed2_fila_nsnc = TRUE, ed2_por_opcion = TRUE)
    session$setInputs(ed_save = 2)                                       # sin cambios no añade pasos
    expect_length(proj$recipe, n)
  })
})

test_that("en el navegador: las casillas están en las ventanas de crear y editar", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-ninguno-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  log <- file.path(storage, "app.log")
  srv <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
    env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "n.sqlite"),
            CARING_HTML_DIR = file.path(storage, "caring")),
    stdout = log, stderr = "2>&1")
  withr::defer(srv$kill())
  url <- sprintf("http://127.0.0.1:%d", port)
  for (i in 1:60) {
    ok <- tryCatch({ suppressWarnings(readLines(url, warn = FALSE)); TRUE }, error = function(e) FALSE)
    if (ok) break
    Sys.sleep(1)
  }
  expect_true(ok, info = "la aplicación no ha arrancado")
  app <- shinytest2::AppDriver$new(url, name = "ninguno", width = 1400, height = 1100, load_timeout = 60000, timeout = 60000)
  withr::defer(app$stop(), priority = "first")
  idle <- function(ms = 1200) app$wait_for_idle(ms)
  js <- function(x) app$get_js(x)
  pulsar <- function(sel, ms = 2500) { js(sprintf("document.querySelector('%s').click()", sel)); idle(ms) }
  poner <- function(id, v) { js(sprintf("document.querySelector('#%s').selectize.addItem('%s')", id, v)); idle(800) }
  visible <- function(sel) js(sprintf("(function(){var e=document.querySelector('%s'); return !!e && e.offsetParent !== null})()", sel))
  texto <- function(sel) js(sprintf("(document.querySelector('%s') || {textContent: ''}).textContent", sel))
  idle()
  app$click("login-guest"); idle(2500)
  app$click("projects-demo"); idle(5000)

  pulsar("#project-datos-new_mr")
  js("$('#project-datos-mr_name').val('medios').trigger('change')")
  for (v in c("prensa", "tv", "redes_sociales")) poner("project-datos-mr_vars", v)
  idle(1500)
  expect_true(visible("#project-datos-mr_ninguno"))
  expect_false(visible("#project-datos-mr_nsnc"))                        # los valores, solo si se marca alguna
  pulsar("#project-datos-mr_ninguno", 2500)
  expect_match(texto("#project-datos-mr_preview"), "no marcan ninguna")
  expect_match(texto("#project-datos-mr_preview"), "Ninguno")
  pulsar("#project-datos-mr_create", 4000)
  expect_match(texto("#project-datos-mrsets_ui"), "con «Ninguno»")

  # al editar llega marcada; se le añade la base por pregunta
  js("Shiny.setInputValue('project-datos-pick', 'mr:medios', {priority: 'event'})"); idle(3000)
  expect_true(js("document.querySelector('#project-datos-ed1_ninguno').checked"))
  pulsar("#project-datos-ed1_por_opcion", 2500)
  expect_match(texto("#project-datos-ed_opc_info"), "quedan fuera")
  pulsar("#project-datos-ed_save", 4000)
  expect_match(texto("#project-datos-mrsets_ui"), "sobre quienes contestan cada pregunta")
  expect_false(any(grepl("(Warning|Aviso): Error|Execution halted|Ejecución interrumpida", readLines(log, warn = FALSE))))
})

test_that("la categoría que cuenta se elige: solo se propone si se reconoce, y se puede cambiar después", {
  expect_equal(mr_valor_marcado(c("No", "Sí")), "Sí")
  expect_equal(mr_valor_marcado(c("0", "1")), "1")
  expect_null(mr_valor_marcado(c("No apoyaria", "Apoyaria")))              # no se toma la primera
  d <- as.data.frame(lapply(c(a = 1, b = 2, c = 3), function(i) {
    factor(rep(c("No apoyaria", "Apoyaria"), c(10 * i, 100 - 10 * i)), levels = c("No apoyaria", "Apoyaria"))
  }))
  s <- mr_suggest(stats::setNames(d, c("p_1", "p_2", "p_3")))[[1]]
  expect_null(s$value)

  receta <- list(list(op = "mrset", name = "s", type = "dicotomias", vars = c("a", "b", "c"), value = "No apoyaria"),
                 list(op = "mrset_edit", name = "s", label = "Medidas", order = list("C", "A")),
                 list(op = "mrset_opciones", name = "s", value = "Apoyaria", ninguno = TRUE))
  x <- apply_recipe(d, receta)
  expect_equal(mr_freq(x, mrsets(x)$s)$n, c(70, 90, 80, 10))              # con el orden y la etiqueta puestos antes
  expect_equal(mrsets(x)$s$label, "Medidas")
  expect_match(step_label(receta[[1]]), "cuenta «No apoyaria»")
  expect_match(step_label(receta[[3]]), "cuenta «Apoyaria»")
  expect_error(apply_step(x, list(op = "mrset_opciones", name = "s", value = "Quizá")), "Ninguna")
  # sin value, se queda la que había
  y <- apply_step(x, list(op = "mrset_opciones", name = "s"))
  expect_equal(mrsets(y)$s$value, "Apoyaria")
  # y el script la usa
  ruta <- withr::local_tempfile(fileext = ".rds"); saveRDS(d, ruta)
  env <- new.env()
  eval(parse(text = recipe_to_code(receta, gsub("\\\\", "/", ruta))), env)
  expect_equal(as.matrix(env$conjuntos$s), as.matrix(mr_incidences(x, mrsets(x)$s)), ignore_attr = TRUE)
})

test_that("en Datos, la categoría se cambia al editar y no se pierde en el cambio siguiente", {
  d0 <- data.frame(a = factor(c("No", "Sí", "Sí")), b = factor(c("No", "No", "Sí")))
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  anadir <- function(step, ...) { proj$recipe <- c(proj$recipe, list(step)); TRUE }
  # como en la app: si el último paso cuenta como el mismo, se sustituye
  poner <- function(step, same = function(prev) identical(prev$op, step$op)) {
    n <- length(proj$recipe)
    if (n && same(proj$recipe[[n]])) proj$recipe[[n]] <- step else anadir(step)
    TRUE
  }
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE), add_step = anadir, upsert_step = poner,
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    session$setInputs(mr_name = "s", mr_label = "", mr_type = "dicotomias", mr_vars = c("a", "b"), mr_value = "Sí")
    session$setInputs(mr_create = 1)
    session$setInputs(pick = "mr:s")
    session$setInputs(ed_label = "", ed1_valor = "No")
    session$setInputs(ed_save = 1)
    expect_equal(mrsets(data())$s$value, "No")
    session$setInputs(pick = "mr:s")                                   # otro cambio: el paso se sustituye
    session$setInputs(ed_label = "", ed2_valor = "No", ed2_ninguno = TRUE)
    session$setInputs(ed_save = 2)
    expect_length(proj$recipe, 2)
    expect_equal(mrsets(data())$s$value, "No")
    expect_true(mrsets(data())$s$ninguno)
  })
})

test_that("en el navegador: la categoría elegida no vuelve a la primera al cambiar las variables", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "Sin Chrome")

  storage <- withr::local_tempdir("caring-valor-")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
  port <- httpuv::randomPort()
  srv <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("shiny::runApp('%s', port = %d, launch.browser = FALSE)", root, port)),
    env = c("current", CARING_STORAGE = storage, CARING_DB = file.path(storage, "v.sqlite"),
            CARING_HTML_DIR = file.path(storage, "caring")),
    stdout = "|", stderr = "2>&1")
  withr::defer(srv$kill())
  url <- sprintf("http://127.0.0.1:%d", port)
  for (i in 1:60) {
    ok <- tryCatch({ suppressWarnings(readLines(url, warn = FALSE)); TRUE }, error = function(e) FALSE)
    if (ok) break
    Sys.sleep(1)
  }
  expect_true(ok, info = "la aplicación no ha arrancado")
  app <- shinytest2::AppDriver$new(url, name = "valor", width = 1400, height = 1100, load_timeout = 60000, timeout = 60000)
  withr::defer(app$stop(), priority = "first")
  idle <- function(ms = 1200) app$wait_for_idle(ms)
  js <- function(x) app$get_js(x)
  poner <- function(v) { js(sprintf("document.querySelector('#project-datos-mr_vars').selectize.addItem('%s')", v)); idle(1200) }
  marcada <- function() js("Array.from(document.querySelectorAll('input[name=\"project-datos-mr_value\"]:checked'), function(e) {return e.value}).join('+')")
  pinchar <- function(v) { js(sprintf("document.querySelector('input[name=\"project-datos-mr_value\"][value=\"%s\"]').click()", v)); idle(1500) }
  idle()
  app$click("login-guest"); idle(2500)
  app$click("projects-demo"); idle(5000)

  js("document.querySelector('#project-datos-new_mr').click()"); idle(2500)
  poner("prensa"); poner("tv")
  expect_equal(marcada(), "Sí")                                          # se reconoce: propuesta
  pinchar("No")
  expect_equal(marcada(), "Sí+No")                                       # se pueden marcar varias
  pinchar("Sí")
  poner("redes_sociales")
  expect_equal(marcada(), "No")                                          # sigue la elegida
  expect_match(js("document.querySelector('#project-datos-mr_preview').textContent"), "cuenta «No»")
  pinchar("No")                                                          # sin ninguna, no hay vista previa
  expect_match(js("document.querySelector('#project-datos-mr_preview').textContent"), "Elige las categorías")
})

# escalas de acuerdo: cuentan «Muy de acuerdo» y «De acuerdo»
ac_datos <- function(n = 200) {
  set.seed(11)
  lv <- c("Muy de acuerdo", "De acuerdo", "En desacuerdo", "Muy en desacuerdo")
  d <- as.data.frame(lapply(c(q1 = 1, q2 = 2, q3 = 3), function(i) factor(sample(lv, n, TRUE), levels = lv)))
  d$q1[1:9] <- NA
  d$sexo <- factor(sample(c("H", "M"), n, TRUE))
  d
}
ac_si <- c("Muy de acuerdo", "De acuerdo")

test_that("pueden contar varias categorías como marcadas", {
  d <- ac_datos()
  receta <- list(list(op = "mrset", name = "s", type = "dicotomias", vars = c("q1", "q2", "q3"), value = ac_si,
                      base = "opcion", ninguno = TRUE))
  x <- apply_recipe(d, receta)
  f <- mr_freq(x, mrsets(x)$s)
  solas <- vapply(c("q1", "q2", "q3"), function(v) mean(d[[v]][!is.na(d[[v]])] %in% ac_si), 1)
  expect_equal(f$pct_casos[1:3], unname(solas))
  expect_equal(f$n[4], sum(!is.na(d$q1) & !d$q1 %in% ac_si & !d$q2 %in% ac_si & !d$q3 %in% ac_si))     # Ninguno
  expect_match(step_label(receta[[1]]), "cuenta «Muy de acuerdo» o «De acuerdo»")
  expect_match(mr_cuenta_txt("Sí"), "^cuenta «Sí»$")
  expect_error(apply_step(d, list(op = "mrset", name = "k", type = "dicotomias", vars = c("q1", "q2"),
                                  value = c("De acuerdo", "Quizá"))), "Quizá")
  expect_error(apply_step(d, list(op = "mrset", name = "k", type = "dicotomias", vars = c("q1", "q2"), value = character())),
               "Indica")
  # y se cambian después
  y <- apply_step(x, list(op = "mrset_opciones", name = "s", value = c("En desacuerdo", "Muy en desacuerdo")))
  # las contrarias: en cada variable, los demás casos con dato
  expect_equal(mr_freq(y, mrsets(y)$s)$n, unname(vapply(c("q1", "q2", "q3"),
               function(v) sum(!d[[v]] %in% ac_si & !is.na(d[[v]])), 1)))
  # el script, con las dos
  ruta <- withr::local_tempfile(fileext = ".rds"); saveRDS(d, ruta)
  otra <- c(receta, list(list(op = "mrset_opciones", name = "s", value = c("De acuerdo", "En desacuerdo"))))
  for (r in list(receta, otra)) {
    env <- new.env()
    codigo <- recipe_to_code(r, gsub("\\\\", "/", ruta))
    eval(parse(text = codigo), env)
    z <- apply_recipe(d, r)
    expect_equal(as.matrix(env$conjuntos$s), as.matrix(mr_incidences(z, mrsets(z)$s)), ignore_attr = TRUE)
  }
})

test_that("con códigos, cada categoría elegida arrastra el suyo", {
  uno <- factor(c("Sí", "No", "Mucho"), levels = c("Sí", "Mucho", "No")); attr(uno, "codes") <- c("Sí" = "1", "Mucho" = "2", "No" = "3")
  d <- data.frame(a = uno, b = c(1, 3, 2))
  expect_setequal(mr_equivalent_values(d, c("a", "b"), c("Sí", "Mucho")), c("Sí", "Mucho", "1", "2"))
  x <- apply_step(d, list(op = "mrset", name = "s", type = "dicotomias", vars = c("a", "b"), value = c("Sí", "Mucho")))
  expect_equal(mr_freq(x, mrsets(x)$s)$n, c(2, 2))
  # propuesta: todas las reconocidas, pero nunca todas las que hay
  expect_equal(mr_valor_marcado(c("No", "Sí", "1")), c("Sí", "1"))
  expect_equal(mr_valor_marcado(c("Sí", "1")), "Sí")
  expect_equal(mr_valor_marcado("Sí"), "Sí")
})

test_that("en Datos se marcan varias categorías al crear y al editar, y no se pueden quitar todas", {
  d0 <- ac_datos()
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  anadir <- function(step, ...) { proj$recipe <- c(proj$recipe, list(step)); TRUE }
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE), add_step = anadir, upsert_step = anadir,
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    session$setInputs(mr_name = "s", mr_label = "", mr_type = "dicotomias", mr_vars = c("q1", "q2"), mr_value = ac_si)
    expect_match(as.character(output$mr_preview$html), "cuenta «Muy de acuerdo» o «De acuerdo»")
    session$setInputs(mr_create = 1)
    expect_equal(mrsets(data())$s$value, ac_si)
    expect_match(as.character(output$mrsets_ui$html), "o «De acuerdo»")
    session$setInputs(pick = "mr:s")
    session$setInputs(ed_label = "", ed1_valor = c(ac_si, "En desacuerdo"))
    session$setInputs(ed_save = 1)
    expect_equal(mrsets(data())$s$value, c(ac_si, "En desacuerdo"))
    n <- length(proj$recipe)
    session$setInputs(pick = "mr:s")
    session$setInputs(ed_label = "", ed2_valor = "De acuerdo")
    session$setInputs(ed2_valor = character(0))
    session$setInputs(ed_save = 2)                                      # sin ninguna: no se guarda
    expect_length(proj$recipe, n)
  })
})
