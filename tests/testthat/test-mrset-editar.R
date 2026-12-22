# Conjuntos de respuesta múltiple: editar la etiqueta general, los nombres de las opciones y el orden

me_datos <- function() {
  si_no <- function(n_si, n = 20) factor(rep(c("Sí", "No"), c(n_si, n - n_si)), levels = c("Sí", "No"))
  d <- data.frame(tv = si_no(12), radio = si_no(5), prensa = si_no(9), otros = si_no(3), nsnc = si_no(7), sexo = factor(rep(c("H", "M"), 10)))
  for (v in c("tv", "radio", "prensa", "otros", "nsnc")) attr(d[[v]], "label") <- c(
    tv = "Televisión", radio = "Radio", prensa = "Prensa", otros = "Otros", nsnc = "NS/NC")[[v]]
  apply_recipe(d, list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias",
                            vars = c("tv", "radio", "prensa", "otros", "nsnc"), value = "Sí")))
}
opciones <- function(d) names(mr_incidences(d, mrsets(d)$medios))

test_that("editar la etiqueta general del conjunto", {
  d <- me_datos()
  expect_equal(mr_label(mrsets(d)$medios), "Medios")
  r <- apply_step(d, list(op = "mrset_edit", name = "medios", label = "  Medios que usa para informarse "))
  expect_equal(mr_label(mrsets(r)$medios), "Medios que usa para informarse")
  expect_equal(opciones(r), opciones(d))                                       # las opciones no cambian
  sin <- apply_step(r, list(op = "mrset_edit", name = "medios", label = ""))
  expect_equal(mr_label(mrsets(sin)$medios), "medios")                         # sin etiqueta: el nombre
  expect_equal(explore_from_spec(r, list(mode = "one", v1 = "mr:medios"))$title, "Medios que usa para informarse")
  expect_match(step_label(list(op = "mrset_edit", name = "medios", label = "X")), "etiqueta «X»")
})

test_that("cambiar el nombre de las opciones", {
  d <- me_datos()
  s <- list(op = "mrset_edit", name = "medios", label = "Medios", relabel = list(Televisión = "TV", Radio = "Emisoras"))
  r <- apply_step(d, s)
  expect_equal(opciones(r), c("TV", "Emisoras", "Prensa", "Otros", "NS/NC"))
  f <- explore_from_spec(r, list(mode = "one", v1 = "mr:medios"))
  expect_equal(f$table[[1]][1:2], c("TV", "Emisoras"))
  # una etiqueta vacía o igual a la actual no cambia nada; se recortan los espacios
  r2 <- apply_step(d, list(op = "mrset_edit", name = "medios", relabel = list(Radio = " ", Prensa = "Prensa", Otros = " Resto ")))
  expect_equal(opciones(r2), c("Televisión", "Radio", "Prensa", "Resto", "NS/NC"))
  # errores claros
  expect_error(apply_step(d, list(op = "mrset_edit", name = "medios", relabel = list(Radio = "Prensa"))), "se llamarían igual")
  expect_error(apply_step(d, list(op = "mrset_edit", name = "medios", relabel = list(Radio = "X", Prensa = "X"))), "se llamarían igual")
  expect_equal(opciones(apply_step(d, list(op = "mrset_edit", name = "medios", relabel = list(Inventada = "X")))), opciones(d))   # lo que no existe se ignora
  expect_error(apply_step(d, list(op = "mrset_edit", name = "nada", label = "x")), "No existe el conjunto")
  # los datos originales no se tocan
  expect_equal(attr(r$radio, "label"), "Radio")
})

test_that("ordenar las opciones", {
  d <- me_datos()
  s <- list(op = "mrset_edit", name = "medios", order = list("Prensa", "Radio", "Televisión"))
  r <- apply_step(d, s)
  expect_equal(opciones(r), c("Prensa", "Radio", "Televisión", "Otros", "NS/NC"))        # las no citadas, detrás
  # el orden se ve en Explorar (tabla y gráfico) y en el cruce
  f <- explore_from_spec(r, list(mode = "one", v1 = "mr:medios"))
  expect_equal(f$table[[1]][1:5], c("Prensa", "Radio", "Televisión", "Otros", "NS/NC"))
  expect_equal(levels(f$pd$cat)[1:3], c("Prensa", "Radio", "Televisión"))
  x <- explore_from_spec(r, list(mode = "two", v1 = "mr:medios", v2 = "sexo"))
  expect_equal(sub(" \\*+$", "", x$table[[1]][1:3]), c("Prensa", "Radio", "Televisión"))
  # el orden por frecuencia de Explorar sigue funcionando por encima del orden guardado
  g <- explore_from_spec(r, list(mode = "one", v1 = "mr:medios", orden = "desc"))
  expect_equal(g$table[[1]][1:5], c("Televisión", "Prensa", "Radio", "NS/NC", "Otros"))   # NS/NC y Otros, al final
  # un orden que es el de siempre no se guarda
  r0 <- apply_step(d, list(op = "mrset_edit", name = "medios", order = as.list(opciones(d))))
  expect_null(mrsets(r0)$medios$order)
})

test_that("renombrar y ordenar a la vez, y volver atrás", {
  d <- me_datos()
  s <- list(op = "mrset_edit", name = "medios", label = "Fuentes", relabel = list(Televisión = "TV"),
            order = list("Radio", "TV"))                                # el orden usa los nombres nuevos
  r <- apply_step(d, s)
  expect_equal(opciones(r), c("Radio", "TV", "Prensa", "Otros", "NS/NC"))
  # un paso posterior que vuelve a editar sustituye al anterior: se parte de los nombres de antes
  r2 <- apply_recipe(d, list(s, list(op = "mrset_edit", name = "medios", label = "Fuentes")))
  expect_equal(opciones(r2), opciones(d))
  # quitar el paso del historial devuelve el estado inicial
  expect_equal(opciones(apply_recipe(d, list())), c("Televisión", "Radio", "Prensa", "Otros", "NS/NC"))
})

test_that("junto con juntar opciones", {
  d <- me_datos()
  j <- list(op = "mrset_merge", name = "medios", merge = list(list(name = "Prensa y radio", from = c("Radio", "Prensa"))))
  e <- list(op = "mrset_edit", name = "medios", relabel = list(`Prensa y radio` = "Escritos y radio"), order = list("NS/NC"))
  # primero juntar y luego editar
  r <- apply_recipe(d, list(j, e))
  expect_equal(opciones(r), c("NS/NC", "Televisión", "Escritos y radio", "Otros"))
  # primero editar y luego juntar: el nombre de una opción que aún no existía al editar no se puede aplicar
  r2 <- apply_recipe(d, list(e, j))
  expect_equal(opciones(r2), c("NS/NC", "Televisión", "Prensa y radio", "Otros"))
  r3 <- apply_recipe(d, list(list(op = "mrset_edit", name = "medios", relabel = list(Radio = "Emisoras"), order = list("Emisoras")), j))
  expect_equal(opciones(r3), c("Televisión", "Prensa y radio", "Otros", "NS/NC"))           # «Radio» ya no existe: no pasa nada
  # la lista de opciones para volver a juntar sigue siendo la original
  expect_equal(mr_raw_options(r, mrsets(r)$medios), opciones(d))
  expect_equal(mr_edit_options(r, mrsets(r)$medios), c("Televisión", "Prensa y radio", "Otros", "NS/NC"))
  # una etiqueta que chocaría con otra opción por un cambio posterior se ignora en vez de romper el análisis
  r4 <- apply_recipe(d, list(list(op = "mrset_edit", name = "medios", relabel = list(Radio = "Mixto")),
                             list(op = "mrset_merge", name = "medios", merge = list(list(name = "Mixto", from = c("Prensa", "Otros"))))))
  expect_equal(sum(opciones(r4) == "Mixto"), 1)
  expect_no_error(explore_from_spec(r4, list(mode = "one", v1 = "mr:medios")))
})

test_that("el script de R reproduce nombres y orden", {
  si_no <- function(n_si, n = 20) factor(rep(c("Sí", "No"), c(n_si, n - n_si)), levels = c("Sí", "No"))
  d <- data.frame(tv = si_no(12), radio = si_no(5), prensa = si_no(9))
  attr(d$tv, "label") <- "Televisión"; attr(d$radio, "label") <- "Radio"; attr(d$prensa, "label") <- "Prensa"
  base <- list(list(op = "mrset", name = "m", type = "dicotomias", vars = c("tv", "radio", "prensa"), value = "Sí"))
  ed1 <- list(op = "mrset_edit", name = "m", label = "Primera", relabel = list(Radio = "Emisoras"))
  ed2 <- list(op = "mrset_edit", name = "m", label = "Final", relabel = list(Televisión = "TV"), order = list("Prensa", "TV"))
  jn <- list(op = "mrset_merge", name = "m", merge = list(list(name = "Medios clásicos", from = c("Televisión", "Radio"))))
  chequear <- function(rec) {
    code <- sub("datos <- caring2::read_any\\([^)]*\\)", "", recipe_to_code(rec))
    env <- new.env(); env$datos <- d
    eval(parse(text = code, encoding = "UTF-8"), env)
    x <- apply_recipe(d, rec)
    expect_equal(env$conjuntos$m, mr_incidences(x, mrsets(x)$m))
    names(env$conjuntos$m)
  }
  expect_equal(chequear(c(base, list(ed2))), c("Prensa", "TV", "Radio"))
  # dos ediciones seguidas: vale la última, partiendo de los nombres de antes
  expect_equal(chequear(c(base, list(ed1, ed2))), c("Prensa", "TV", "Radio"))
  # editar y luego juntar (el script vuelve a aplicar la edición), y juntar y luego editar
  expect_equal(chequear(c(base, list(ed2, jn))), chequear(c(base, list(jn, ed2))))
  expect_match(recipe_to_code(c(base, list(ed1, ed2))), "sustituida por una edición posterior")
})

# Diálogo de edición (módulo de Datos) -------------------------------------------------------
test_that("el diálogo de edición: nombres, orden, atajos y guardado", {
  d0 <- data.frame(tv = factor(rep(c("Sí", "No"), c(12, 8))), radio = factor(rep(c("Sí", "No"), c(5, 15))),
                   prensa = factor(rep(c("Sí", "No"), c(9, 11))), nsnc = factor(rep(c("Sí", "No"), c(15, 5))))
  for (v in names(d0)) attr(d0[[v]], "label") <- c(tv = "Televisión", radio = "Radio", prensa = "Prensa", nsnc = "NS/NC")[[v]]
  d0 <- apply_recipe(d0, list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias",
                                   vars = names(d0), value = "Sí")))
  proj <- shiny::reactiveValues(recipe = list(), original = d0, dir = NULL, info = list(archivo = "x.sav"))
  data <- shiny::reactive(apply_recipe(proj$original, proj$recipe))
  paso <- function(step, upsert = FALSE) {
    n <- length(proj$recipe)
    if (upsert && n && identical(proj$recipe[[n]]$op, step$op) && identical(proj$recipe[[n]]$name, step$name)) {
      r <- proj$recipe; r[[n]] <- step; proj$recipe <- r
    } else proj$recipe <- c(proj$recipe, list(step))
    TRUE
  }
  ctx <- list(data = data, proj = proj, can_edit = shiny::reactive(TRUE),
              add_step = function(step) paso(step), upsert_step = function(step, same = NULL) paso(step, upsert = TRUE),
              set_recipe = function(r) { proj$recipe <- r; TRUE })
  opc <- function() names(mr_incidences(data(), mrsets(data())$medios))
  shiny::testServer(mod_datos_server, args = list(ctx = ctx), {
    session$setInputs(mr_action = list(id = "medios", action = "edit", t = 1))
    expect_equal(ed$order, c("Televisión", "Radio", "Prensa", "NS/NC"))
    expect_match(as.character(output$ed_body$html), "Nombre de la opción Radio")
    # renombrar dos opciones y la etiqueta general, sin mover nada
    session$setInputs(ed_name_1_2 = "Emisoras", ed_name_1_1 = "TV", ed_label = "Medios de información")
    session$setInputs(ed_save = 1)
    s <- proj$recipe[[1]]
    expect_equal(s$op, "mrset_edit"); expect_equal(s$label, "Medios de información")
    expect_equal(unlist(s$relabel), c(Televisión = "TV", Radio = "Emisoras"))
    expect_equal(opc(), c("TV", "Emisoras", "Prensa", "NS/NC"))
    expect_equal(mr_label(mrsets(data())$medios), "Medios de información")
    # abrir otra vez: se parte de lo guardado; subir una opción mueve también lo escrito y no pierde los nombres
    session$setInputs(mr_action = list(id = "medios", action = "edit", t = 2))
    expect_equal(ed$names$Radio, "Emisoras")
    g <- ed$gen
    session$setInputs(ed_move = list(id = 3, action = "up", t = 1))             # Prensa sube un puesto
    expect_equal(ed$order, c("Televisión", "Prensa", "Radio", "NS/NC"))
    # atajo: por frecuencia, con NS/NC al final aunque sea la más frecuente
    session$setInputs(ed_freq = 1)
    expect_equal(ed$order, c("Televisión", "Prensa", "Radio", "NS/NC"))
    session$setInputs(ed_az = 1)                       # A-Z con los nombres nuevos: Emisoras, NS/NC, Prensa, TV
    expect_equal(ed$order, c("Radio", "NS/NC", "Prensa", "Televisión"))
    session$setInputs(ed_orig = 1)
    expect_equal(ed$order, c("Televisión", "Radio", "Prensa", "NS/NC"))
    session$setInputs(ed_freq = 2)
    expect_equal(ed$order, c("Televisión", "Prensa", "Radio", "NS/NC"))
    # guardar: sustituye el paso anterior (no se acumulan) y el orden usa los nombres nuevos
    session$setInputs(ed_save = 2)
    expect_length(proj$recipe, 1)
    expect_equal(opc(), c("TV", "Prensa", "Emisoras", "NS/NC"))
    expect_match(as.character(output$mrsets_ui$html), "2 opciones renombradas")
    expect_match(as.character(output$mrsets_ui$html), "orden propio")
    # sin cambios: no se añade nada
    session$setInputs(mr_action = list(id = "medios", action = "edit", t = 3))
    session$setInputs(ed_save = 3)
    expect_length(proj$recipe, 1)
    # quitar los nombres nuevos conserva el orden; el estado inicial se recupera quitando el paso
    session$setInputs(mr_action = list(id = "medios", action = "edit", t = 4))
    session$setInputs(ed_reset = 1)
    expect_equal(unlist(ed$names), c(Televisión = "Televisión", Radio = "Radio", Prensa = "Prensa", `NS/NC` = "NS/NC"))
    session$setInputs(ed_save = 4)
    expect_equal(opc(), c("Televisión", "Prensa", "Radio", "NS/NC"))
    expect_length(proj$recipe[[1]]$relabel, 0)
    proj$recipe <- list()
    expect_equal(opc(), c("Televisión", "Radio", "Prensa", "NS/NC"))
    # un nombre repetido da un aviso y no guarda nada
    session$setInputs(mr_action = list(id = "medios", action = "edit", t = 5))
    do.call(session$setInputs, stats::setNames(list("Prensa"), paste0("ed_name_", ed$gen, "_2")))   # Radio → Prensa
    session$setInputs(ed_label = "Medios", ed_save = 5)
    expect_length(proj$recipe, 0)
  })
})
