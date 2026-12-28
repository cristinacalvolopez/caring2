# Agrupar categorías arrastrándolas (Recodificar una variable y Recodificar varias) --------------------------
# Las cajas se dibujan de nuevo solo cuando hace falta (otro número de grupos, un atajo, otras categorías) y
# siempre con lo que ya se había arrastrado: cambiar el número de grupos no deshace el trabajo.
# Atajos para las escalas (bajo · centro · alto, dos mitades) y nombre de cada grupo propuesto a partir de sus
# categorías («Muy satisfecho» + «Satisfecho» → «Satisfecho»), que no pisa lo que se haya escrito.

# Nombre propuesto para un grupo de categorías
nombre_grupo <- function(cats) {
  cats <- as.character(unlist(cats))
  if (!length(cats)) return("")
  if (length(cats) == 1) return(cats)
  comun <- etiqueta_comun(cats)
  if (nzchar(comun)) comun else paste(cats, collapse = " / ")
}

# Atajos para una escala de n categorías de respuesta (sin NS/NC, que se quedan sin agrupar)
grupos_atajo <- function(lv, tipo) {
  v <- lv[!no_respuesta(lv)]; n <- length(v)
  h <- n %/% 2
  switch(tipo,
    tres = if (n %% 2 == 1 && n >= 5) list(v[seq_len(h)], v[h + 1], v[(h + 2):n]),
    dos = if (n >= 4) list(v[seq_len(h)], v[(n - h + 1):n]),
    NULL)
}

grupos_categorias_server <- function(input, output, session, pre, niveles, out_id) {
  ns <- session$ns
  id <- function(x, i = NULL) paste0(pre, x, if (!is.null(i)) paste0("_", i))
  def_k <- function(lv) max(2, min(3, length(lv) - 1))
  vacia <- function(k) list(grupos = rep(list(character()), k), nombres = list())
  semilla <- reactiveVal(vacia(2))
  version <- reactiveVal(0)
  estado <- new.env(); estado$saltar <- FALSE; estado$ultima <- character(10)
  redibujar <- function(s) {
    n <- isolate(input[[id("ngroups")]])                       # la casilla del número cambiará sola al dibujar:
    if (!is.null(n) && !is.na(n) && n != length(s$grupos)) estado$saltar <- TRUE   # ese cambio no es de la persona
    semilla(s); version(isolate(version()) + 1)
  }
  captura <- function(k) list(
    grupos = lapply(seq_len(k), function(i) as.character(unlist(isolate(input[[id("grp", i)]])))),
    nombres = lapply(seq_len(k), function(i) isolate(input[[id("gname", i)]])))

  # otras categorías (otra variable): si nada de lo agrupado sigue valiendo, se empieza de cero
  observeEvent(niveles(), {
    lv <- niveles(); k <- length(isolate(semilla())$grupos)
    s <- captura(k)
    if (!length(intersect(unlist(s$grupos), lv))) s <- vacia(def_k(lv))
    estado$saltar <- FALSE
    semilla(s)
  }, priority = 10)
  observeEvent(input[[id("ngroups")]], {
    n <- input[[id("ngroups")]]
    if (is.null(n) || is.na(n)) return()                  # casilla vacía (se está escribiendo): se deja como está
    if (estado$saltar) { estado$saltar <- FALSE; return() }
    k <- max(2, min(10, n))
    if (k != length(isolate(semilla())$grupos)) redibujar(captura(k))
  })
  for (tipo in c("tres", "dos", "vaciar")) local({
    t <- tipo
    observeEvent(input[[id(paste0("atajo_", t))]], {
      lv <- niveles(); req(length(lv))
      g <- if (t == "vaciar") rep(list(character()), length(isolate(semilla())$grupos)) else grupos_atajo(lv, t)
      req(length(g))
      redibujar(list(grupos = g, nombres = lapply(g, nombre_grupo)))
    })
  })
  # nombre de cada grupo: el propuesto mientras no se escriba otro
  for (i in 1:10) local({
    j <- i
    observeEvent(input[[id("grp", j)]], {
      actual <- trimws(input[[id("gname", j)]] %||% "")
      if (!actual %in% c("", paste(t_("Grupo"), j), estado$ultima[j])) return()
      p <- nombre_grupo(input[[id("grp", j)]])
      if (!nzchar(p)) p <- paste(t_("Grupo"), j)
      estado$ultima[j] <- p
      if (!identical(actual, p)) updateTextInput(session, id("gname", j), value = p)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
  })

  output[[out_id]] <- renderUI({
    version(); lv <- niveles()
    req(length(lv))
    s <- isolate(semilla()); k <- length(s$grupos)
    grupos <- lapply(s$grupos, function(g) intersect(g, lv))
    sin <- setdiff(lv, unlist(grupos))
    nombres <- lapply(seq_len(k), function(i) {
      n <- if (i <= length(s$nombres)) s$nombres[[i]] %||% "" else ""
      if (nzchar(n)) n else if (length(grupos[[i]])) nombre_grupo(grupos[[i]]) else paste(t_("Grupo"), i)
    })
    for (i in seq_len(k)) estado$ultima[i] <- nombres[[i]]
    atajos <- Filter(Negate(is.null), list(
      if (length(grupos_atajo(lv, "tres"))) actionLink(ns(id("atajo_tres")), t_("bajo · centro · alto")),
      if (length(grupos_atajo(lv, "dos"))) actionLink(ns(id("atajo_dos")), t_("dos mitades")),
      if (length(unlist(grupos))) actionLink(ns(id("atajo_vaciar")), t_("vaciar los grupos"))))
    tagList(
      div(class = "d-flex align-items-end flex-wrap gap-3 mb-2",
        div(style = "width:160px", numericInput(ns(id("ngroups")), t_("Número de grupos"), value = k, min = 2, max = 10)),
        if (length(atajos)) div(class = "c-hint mb-3", t_("Atajos: "), Reduce(function(a, b) tagList(a, " · ", b), atajos))),
      div(class = "c-bucket",
        do.call(sortable::bucket_list, c(
          list(header = NULL, group_name = ns(id("bucket")), orientation = "vertical",
               sortable::add_rank_list(t_("Sin agrupar"), labels = sin, input_id = ns(id("grp", 0)))),
          lapply(seq_len(k), function(i) sortable::add_rank_list(paste(t_("Grupo"), i), labels = grupos[[i]],
                                                                 input_id = ns(id("grp", i))))))),
      div(class = "row g-2",
        lapply(seq_len(k), function(i) div(class = "col-6 col-md-4",
          textInput(ns(id("gname", i)), paste(t_("Nombre del grupo"), i), value = nombres[[i]])))))
  })

  # Los grupos con alguna categoría, tal como están en pantalla
  function() {
    k <- length(semilla()$grupos)
    out <- list()
    for (i in seq_len(k)) {
      items <- unlist(input[[id("grp", i)]])
      if (length(items)) out <- c(out, list(list(name = trimws(input[[id("gname", i)]] %||% paste(t_("Grupo"), i)), from = items)))
    }
    out
  }
}
