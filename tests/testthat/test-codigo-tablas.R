# Tablas: el botón «Código R» da un script que, tras el de preparación, rehace la tabla que se ve sin usar caring2

receta_codigo <- list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias",
                           vars = c("internet", "prensa", "tv"), value = "Sí"),
                      list(op = "mrset", name = "redes", label = "Redes", type = "dicotomias",
                           vars = c("prensa", "tv", "redes_sociales"), value = "Sí", ninguno = TRUE))

# Ejecuta el script en un entorno sin el paquete: solo lo que deja el de preparación
ejecutar_codigo <- function(codigo, env) {
  e <- new.env(parent = as.environment("package:stats"))
  e$datos <- env$datos; e$conjuntos <- env$conjuntos
  eval(parse(text = codigo, encoding = "UTF-8"), e)
  e
}
celdas <- function(t) unname(as.matrix(as.data.frame(lapply(t, as.character), check.names = FALSE)))

casos_codigo <- function() {
  amplia <- list(mode = "two", v1 = "educacion", v2 = "genero", filas = c("educacion", "mr:medios", "edad"),
                 columnas = c("genero", "region", "mr:redes"), cols = c("genero", "mr:redes"))
  tres <- list(mode = "three", v1 = "educacion", v2 = "genero", v3 = "region", filas = c("educacion", "edad"),
               columnas = c("genero", "internet"))
  l <- list(
    frecuencias = list(mode = "one", v1 = "educacion", weight = "peso", orden = "desc"),
    numerica = list(mode = "one", v1 = "edad", weight = "peso"),
    conjunto = list(mode = "one", v1 = "mr:redes", weight = "peso", orden = "desc"),
    conjunta = list(mode = "one", v1 = "genero", vars = c("genero", "edad", "mr:medios"), totales = TRUE, weight = "peso"),
    conjunta_listwise = list(mode = "one", v1 = "genero", vars = c("genero", "edad", "mr:medios"), listwise = TRUE),
    cruce = list(mode = "two", v1 = "educacion", v2 = "genero", weight = "peso", pct = "row", counts = TRUE, asteriscos = "total"),
    cruce_col = list(mode = "two", v1 = "educacion", v2 = "region", orden = "desc"),
    cruce_tot = list(mode = "two", v1 = "educacion", v2 = "region", pct = "total"),
    grupos = list(mode = "two", v1 = "edad", v2 = "educacion", weight = "peso"),
    correlacion = list(mode = "two", v1 = "edad", v2 = "ingresos"),
    conjunto_por = list(mode = "two", v1 = "mr:medios", v2 = "region", weight = "peso"),
    conjunto_por_total = list(mode = "two", v1 = "mr:medios", v2 = "region", asteriscos = "total", counts = TRUE),
    conjunto_num = list(mode = "two", v1 = "mr:medios", v2 = "edad", weight = "peso"),
    conjunto_num_total = list(mode = "two", v1 = "mr:medios", v2 = "edad", asteriscos = "total"),
    dos_conjuntos = list(mode = "two", v1 = "mr:medios", v2 = "mr:redes", weight = "peso"))
  for (est in c("pct_col", "pct_row", "pct_tot", "n")) for (ast in c("resto", "total")) {
    l[[paste("amplia", est, ast)]] <- c(amplia, list(estadistico = est, asteriscos = ast, weight = "peso"))
    l[[paste("tres", est, ast)]] <- c(tres, list(estadistico = est, asteriscos = ast, todos = "izq"))
  }
  l$amplia_sin_pesos <- c(amplia, list(estadistico = "pct_col"))
  l$amplia_no_ponderada <- c(amplia, list(estadistico = "pct_col", weight = "peso", ponderado = FALSE))
  l$tres_pesos <- c(tres, list(weight = "peso", todos = "der"))
  l$tres_sin_todos <- c(tres, list(weight = "peso"))
  l$tres_pestana <- c(tres, list(pestana = "Norte", todos = "izq"))
  l$tres_pestana_todos <- c(tres, list(pestana = "__todos__", todos = "izq"))
  l
}

test_that("el código de cada tabla la reproduce sin caring2, a partir del script de preparación", {
  d <- apply_recipe(read_any(demo_sav()), receta_codigo)
  env <- new.env()
  eval(parse(text = recipe_to_code(receta_codigo, demo_sav()), encoding = "UTF-8"), env)
  casos <- casos_codigo()
  for (k in names(casos)) {
    sp <- c(casos[[k]], list(nombres = "etiqueta", ic = FALSE))
    codigo <- codigo_tabla(d, sp)
    expect_false(grepl("caring2:::|library\\(caring2\\)", codigo), info = k)
    e <- ejecutar_codigo(codigo, env)
    visto <- suppressWarnings(explore_from_spec(d, sp))
    expect_equal(celdas(e$tabla), celdas(visto$table), info = k)
  }
})

test_that("el botón «Código R» de Tablas funciona en una, dos y tres dimensiones", {
  d <- read_any(demo_sav())
  proj <- shiny::reactiveValues(recipe = list(), original = d, dir = withr::local_tempdir())
  ctx <- list(data = shiny::reactive(d), proj = proj, state = shiny::reactiveValues(),
              can_edit = shiny::reactive(TRUE), results_changed = function() NULL)
  shiny::testServer(mod_explorar_server, args = list(ctx = ctx), {
    session$setInputs(mode = "one", vs = "educacion", nombres = "etiqueta", weight = "")
    expect_silent(session$setInputs(show_code = 1))
    expect_silent(session$setInputs(show_code_plot = 1))
    session$setInputs(mode = "two", fs = "educacion", cs = "genero")
    expect_silent(session$setInputs(show_code = 2))
    expect_silent(session$setInputs(show_code_plot = 2))
    session$setInputs(mode = "three", v3 = "region")
    expect_silent(session$setInputs(show_code = 3))
    expect_silent(session$setInputs(show_code_plot = 3))
    session$setInputs(mode = "one", vs = c("educacion", "genero"))
    expect_silent(session$setInputs(show_code = 4, show_code_plot = 4))
  })
})

# Los porcentajes (o los valores) con los que dibujan la aplicación y el script
valores_grafico <- function(pd) sort(round(as.numeric(if (!is.null(pd$pct)) pd$pct else pd$x), 8))

test_that("el código de cada gráfico lo dibuja con ggplot2, sin caring2", {
  d <- apply_recipe(read_any(demo_sav()), receta_codigo)
  env <- new.env()
  eval(parse(text = recipe_to_code(receta_codigo, demo_sav()), encoding = "UTF-8"), env)
  base <- list(
    cat = list(mode = "one", v1 = "educacion", weight = "peso", orden = "desc"),
    num = list(mode = "one", v1 = "edad", weight = "peso"),
    mr = list(mode = "one", v1 = "mr:redes", weight = "peso"),
    catcat = list(mode = "two", v1 = "educacion", v2 = "region", weight = "peso"),
    numcat = list(mode = "two", v1 = "edad", v2 = "educacion", weight = "peso"),
    numnum = list(mode = "two", v1 = "edad", v2 = "ingresos"),
    mrcat = list(mode = "two", v1 = "mr:medios", v2 = "region", weight = "peso"),
    mrnum = list(mode = "two", v1 = "mr:medios", v2 = "edad"),
    mrmr = list(mode = "two", v1 = "mr:medios", v2 = "mr:redes"),
    catcat3 = list(mode = "three", v1 = "educacion", v2 = "genero", v3 = "region", filas = "educacion", columnas = "genero", weight = "peso"),
    numcat3 = list(mode = "three", v1 = "edad", v2 = "genero", v3 = "region", filas = "edad", columnas = "genero"))
  # lo que ve el script: R y ggplot2 (caring2 no)
  exportadas <- getNamespaceExports("ggplot2")
  solo_ggplot <- list2env(setNames(lapply(exportadas, getExportedValue, ns = "ggplot2"), exportadas),
                          parent = as.environment("package:stats"))
  for (k in names(base)) for (ch in unname(chart_choices(k))) {
    for (ic in c(FALSE, if (ch %in% graficos_con_ic(k)) TRUE)) {
      info <- paste(k, ch, ic)
      sp <- c(base[[k]], list(chart = ch, ic = ic, nombres = "etiqueta", pct = if (k == "catcat" && ch == "apiladas") "row" else "col"))
      codigo <- codigo_grafico(d, sp)
      expect_false(grepl("caring2::|@[A-Z]", codigo), info = info)
      e <- new.env(parent = solo_ggplot)
      e$datos <- env$datos; e$conjuntos <- env$conjuntos
      expect_match(codigo, "library(ggplot2)", fixed = TRUE, info = info)
      # sin cargar ggplot2 de verdad: taparía funciones de caring2 (theme_get) en las pruebas que vienen detrás
      sin_cargar <- sub("library(ggplot2)", "", codigo, fixed = TRUE)
      p <- tryCatch({ eval(parse(text = sin_cargar, encoding = "UTF-8"), e); suppressWarnings(ggplot2::ggplot_build(e$p)); NULL },
                    error = function(err) conditionMessage(err))
      expect_null(p, info = info)
      visto <- suppressWarnings(explore_from_spec(d, sp))
      suyos <- visto$pd %||% (if (ch != "medias") visto$plot$data)
      if (k != "numnum" && !is.null(suyos) && is.null(p)) expect_equal(valores_grafico(e$pd), valores_grafico(suyos), info = info)
      if (ic && is.null(p)) expect_equal(sort(e$pd$hi), sort(visto$pd$hi), info = info)
    }
  }
})
