# Filtros de casos por líneas --------------------------------------------------------------------
# Un filtro es un paso de la receta: list(op = "filter", expr, name, lineas, off). `expr` es la condición en R, que es
# lo que se aplica; `lineas` guarda cómo se construyó, para poder volver a editarlo (no la tienen los escritos a mano).
# `off = TRUE`: guardado pero sin activar. Dos filtros activos se aplican uno tras otro, es decir, unidos con Y.
# Cada línea: list(nexo = "Y"/"O", var, rel, valor (texto, uno o varios), fx = TRUE si el valor es una expresión).

# Relaciones que se pueden elegir según la variable
filtro_clase <- function(x) {
  if (is.ordered(x)) "ordinal" else if (is.factor(x) || is.logical(x)) "nominal" else
    if (is.numeric(x)) "numérica" else if (inherits(x, c("Date", "POSIXt"))) "fecha" else "texto"
}

filtro_relaciones <- function(clase) {
  iguales <- stats::setNames(c("==", "!=", "in", "notin"), c(t_("es"), t_("no es"), t_("es uno de"), t_("no es ninguno de")))
  orden <- stats::setNames(c(">", ">=", "<", "<="), c(">", "\u2265", "<", "\u2264"))
  textos <- stats::setNames(c("contiene", "empieza"), c(t_("contiene"), t_("empieza por")))
  vacio <- stats::setNames(c("vacia", "novacia"), c(t_("está vacía"), t_("no está vacía")))
  switch(clase,
    "numérica" = , "fecha" = c(stats::setNames(c("==", "!="), c("=", "\u2260")), orden, iguales[3:4], vacio),
    ordinal = c(iguales, orden, vacio),
    nominal = c(iguales, vacio),
    c(iguales[1:2], textos, vacio))
}

filtro_sin_valor <- function(rel) rel %in% c("vacia", "novacia")
filtro_varios <- function(rel) rel %in% c("in", "notin")
filtro_escrito <- function(rel) rel %in% c("contiene", "empieza")

# Los valores que se ofrecen para una variable
filtro_valores <- function(x, maximo = 1000) {
  if (is.factor(x)) return(levels(x))
  v <- sort(unique(x[!is.na(x)]))
  v <- utils::head(v, maximo)
  if (is.numeric(v)) vapply(as.numeric(v), function(n) format(n, digits = 15, scientific = FALSE, trim = TRUE), "") else as.character(v)
}

# ¿Tiene la línea todo lo que necesita?
filtro_completa <- function(l) {
  if (!nzchar(l$var %||% "") || !nzchar(l$rel %||% "")) return(FALSE)
  filtro_sin_valor(l$rel) || any(nzchar(trimws(unlist(l$valor) %||% "")))
}

filtro_nombre_r <- function(v) if (make.names(v) == v) v else paste0("`", v, "`")

# La condición en R de una línea. `x`: la variable
filtro_termino <- function(l, x) {
  v <- filtro_nombre_r(l$var)
  rel <- l$rel
  clase <- filtro_clase(x)
  if (rel == "vacia") return(paste0("is.na(", v, ")"))
  if (rel == "novacia") return(paste0("!is.na(", v, ")"))
  valor <- as.character(unlist(l$valor))
  valor <- valor[nzchar(trimws(valor))]
  if (isTRUE(l$fx)) {
    if (clase == "ordinal" && rel %in% c(">", ">=", "<", "<="))
      stop(t_("En una variable ordinal, «mayor» y «menor» se comparan con una de sus categorías, no con una expresión."))
    txt <- trimws(valor[1])
    e <- tryCatch(str2lang(txt), error = function(err) stop(t_("La expresión «%s» no se entiende: revisa paréntesis y comillas.", txt)))
    if (is.call(e)) txt <- paste0("(", txt, ")")
  } else if (filtro_escrito(rel)) {
    q <- encodeString(tolower(valor[1]), quote = "\"")
    return(if (rel == "contiene") paste0("grepl(", q, ", tolower(", v, "), fixed = TRUE)")
           else paste0("substr(tolower(", v, "), 1, ", nchar(valor[1]), ") == ", q))
  } else {
    if (clase == "numérica") {
      n <- suppressWarnings(as.numeric(sub("^\\s*(-?[0-9]+),([0-9]+)\\s*$", "\\1.\\2", valor)))
      if (anyNA(n)) stop(t_("«%s» no es un número. Para usar una fórmula, marca fx.", valor[is.na(n)][1]))
      txt <- vapply(n, function(z) format(z, digits = 15, scientific = FALSE, trim = TRUE), "")
    } else txt <- encodeString(valor, quote = "\"")
    # en las ordinales el orden es el de las categorías, no el alfabético
    if (clase == "ordinal" && rel %in% c(">", ">=", "<", "<=")) {
      niv <- levels(x); k <- match(valor[1], niv)
      if (is.na(k)) stop(t_("«%s» no es una categoría de %s.", valor[1], l$var))
      cuales <- niv[switch(rel, ">" = seq_along(niv) > k, ">=" = seq_along(niv) >= k, "<" = seq_along(niv) < k, "<=" = seq_along(niv) <= k)]
      return(paste0(v, " %in% c(", paste(encodeString(cuales, quote = "\""), collapse = ", "), ")"))
    }
    if (!filtro_varios(rel)) txt <- txt[1]
  }
  switch(rel,
    "in" = paste0(v, " %in% c(", paste(txt, collapse = ", "), ")"),
    # los casos sin dato quedan fuera, como en las demás negaciones
    notin = paste0("!is.na(", v, ") & !(", v, " %in% c(", paste(txt, collapse = ", "), "))"),
    paste(v, rel, txt))
}

# Las líneas partidas en bloques: cada O empieza uno nuevo (la Y se resuelve antes que la O)
filtro_bloques <- function(lineas) {
  nuevo <- vapply(seq_along(lineas), function(i) i == 1 || identical(lineas[[i]]$nexo, "O"), logical(1))
  unname(split(seq_along(lineas), cumsum(nuevo)))
}

filtro_unir <- function(lineas, partes, y, o) {
  b <- filtro_bloques(lineas)
  x <- vapply(b, function(i) {
    s <- paste(partes[i], collapse = y)
    if (length(b) > 1 && length(i) > 1) paste0("(", s, ")") else s
  }, "")
  paste(x, collapse = o)
}

# La condición en R de un filtro por líneas (solo las completas)
filtro_expr <- function(lineas, d) {
  lineas <- Filter(filtro_completa, lineas)
  if (!length(lineas)) return("")
  partes <- vapply(lineas, function(l) {
    if (!l$var %in% names(d)) stop(t_("La variable '%s' no existe.", l$var))
    filtro_termino(l, d[[l$var]])
  }, "")
  filtro_unir(lineas, partes, " & ", " | ")
}

# El filtro dicho en palabras
filtro_frase <- function(lineas, d) {
  lineas <- Filter(filtro_completa, lineas)
  if (!length(lineas)) return("")
  partes <- vapply(lineas, function(l) {
    clase <- if (l$var %in% names(d)) filtro_clase(d[[l$var]]) else "texto"
    rels <- filtro_relaciones(clase)
    rel <- names(rels)[match(l$rel, rels)]
    if (is.na(rel)) rel <- l$rel
    if (filtro_sin_valor(l$rel)) return(paste(l$var, rel))
    valor <- as.character(unlist(l$valor))
    if (!isTRUE(l$fx) && !clase %in% c("numérica", "fecha")) valor <- paste0("«", valor, "»")
    paste(l$var, rel, paste(valor, collapse = ", "))
  }, "")
  filtro_unir(lineas, partes, paste0(" ", t_("Y"), " "), paste0(" ", t_("O"), " "))
}

# Posiciones de los filtros en la receta
filtro_pasos <- function(recipe) which(vapply(recipe, function(s) identical(s$op, "filter"), logical(1)))

# La receta con un filtro nuevo. Los filtros son alternativas: el nuevo queda activo y los demás, sin activar
filtro_anadir <- function(recipe, paso) {
  for (i in filtro_pasos(recipe)) recipe[[i]]$off <- TRUE
  c(recipe, list(paso))
}

# Lo que la cabecera del proyecto dice de los filtros activos: list(total = casos sin filtrar, nombre), o NULL
filtro_resumen <- function(original, recipe, dir = NULL) {
  activos <- Filter(function(s) identical(s$op, "filter") && !isTRUE(s$off), recipe)
  if (!length(activos)) return(NULL)
  sin <- Filter(function(s) !identical(s$op, "filter"), recipe)
  d <- tryCatch(apply_recipe(original, sin, dir), error = function(e) original)
  corto <- function(x) if (nchar(x) > 40) paste0(substr(x, 1, 39), "\u2026") else x
  list(total = nrow(d), nombre = paste(vapply(activos, function(s) s$name %||% corto(s$expr), ""),
                                       collapse = paste0(" ", t_("Y"), " ")))
}

# Cada resultado guardado para los informes recuerda el filtro con el que se creó (`filtro`: sus pasos) y lleva un
# pie (`nota`) que dice que se hizo con una submuestra
filtro_foto <- function(original, recipe, dir = NULL) {
  activos <- Filter(function(s) identical(s$op, "filter") && !isTRUE(s$off), recipe)
  list(filtro = lapply(activos, function(s) s[intersect(c("op", "expr", "name"), names(s))]),
       nota = filtro_nota(original, recipe, dir))
}

filtro_nota <- function(original, recipe, dir = NULL) {
  r <- filtro_resumen(original, recipe, dir)
  if (is.null(r)) return("")
  t_("Submuestra «%s»: %s de %s casos", r$nombre, fmt_int(nrow(apply_recipe(original, recipe, dir))), fmt_int(r$total))
}

# La receta de ahora, pero con los filtros `pasos` (los del resultado) en vez de los que estén activos. Si alguno se
# ha borrado o cambiado desde entonces, se aplica al final tal como era.
filtro_receta <- function(recipe, pasos) {
  faltan <- vapply(pasos, function(s) s$expr, "")
  for (i in filtro_pasos(recipe)) {
    usar <- recipe[[i]]$expr %in% faltan
    recipe[[i]]$off <- if (usar) NULL else TRUE
    if (usar) faltan <- faltan[-match(recipe[[i]]$expr, faltan)]
  }
  c(recipe, Filter(function(s) s$expr %in% faltan, pasos))
}

# Panel «Filtrar casos» --------------------------------------------------------------------------

# Rótulo que no se ve, pero que leen los lectores de pantalla
oculta <- function(x) span(class = "visually-hidden", x)

filtros_ui <- function(ns) {
  div(class = "row g-4",
    div(class = "col-lg-8",
      div(class = "c-card c-card-pad",
        uiOutput(ns("fl_titulo")),
        p(class = "c-hint", t_("Los casos que no cumplan la condición no se usarán en los análisis (el archivo original no se modifica).")),
        textInput(ns("fl_nombre"), t_("Nombre del filtro (opcional)"), width = "100%"),
        seg_radio(ns("fl_modo"), label = t_("Cómo escribir la condición"), t_n(c("Por líneas" = "lineas", "Modo avanzado" = "texto"))),
        conditionalPanel("input.fl_modo == 'lineas'", ns = ns, div(id = ns("fl_lineas"), class = "mb-3")),
        conditionalPanel("input.fl_modo == 'texto'", ns = ns,
          textAreaInput(ns("fl_texto"), t_("Condición"), rows = 2, width = "100%", placeholder = "edad >= 18 & genero == \"Mujer\""),
          formula_help()),
        uiOutput(ns("fl_vista")),
        uiOutput(ns("fl_botones")))),
    div(class = "col-lg-4",
      div(class = "c-card c-card-pad",
        tags$h2(t_("Mis filtros")),
        uiOutput(ns("fl_lista"))))
  )
}

# Se llama desde mod_datos_server(), con su mismo espacio de nombres
filtros_server <- function(input, output, session, ctx) {
  ns <- session$ns
  proj <- ctx$proj
  filas <- reactiveVal(integer())      # las líneas que hay en pantalla
  editando <- reactiveVal(NULL)        # posición en la receta del filtro que se está editando
  borrando <- reactiveVal(NULL)
  ultima <- 0L
  previas <- new.env()                 # con qué se abre cada línea, y la variable para la que se pintó su valor
  pintada <- new.env()
  k_ <- function(que, k) paste0("fl_", que, "_", k)

  # Los datos sobre los que se escribe la condición: sin ningún filtro, y si se edita uno, como estaban en su sitio
  base <- reactive({
    req(proj$original)
    r <- proj$recipe
    i <- editando()
    if (!is.null(i)) r <- r[seq_len(min(i - 1, length(r)))]
    r <- Filter(function(s) !identical(s$op, "filter"), r)
    tryCatch(apply_recipe(proj$original, r, proj$dir), error = function(e) proj$original)
  })

  leer <- function(k) {
    rel <- input[[k_("rel", k)]] %||% ""
    fx <- isTRUE(input[[k_("fx", k)]]) && !filtro_escrito(rel)
    list(nexo = input[[k_("nx", k)]] %||% previas[[as.character(k)]]$nexo %||% "Y",
         var = input[[k_("var", k)]] %||% "", rel = rel, fx = fx,
         valor = if (filtro_sin_valor(rel)) NULL else if (fx || filtro_escrito(rel)) input[[k_("txt", k)]] else input[[k_("val", k)]])
  }
  lineas <- reactive(lapply(filas(), leer))

  # Una línea en pantalla. `l`: con qué se abre (NULL: vacía)
  poner <- function(l = NULL) {
    ultima <<- ultima + 1L
    k <- ultima
    previas[[as.character(k)]] <- l
    d <- isolate(base())
    etiquetas <- vapply(d, function(x) as.character(attr(x, "label") %||% "")[1], "")
    vars <- stats::setNames(names(d), ifelse(nzchar(etiquetas), paste0(names(d), " · ", etiquetas), names(d)))
    insertUI(paste0("#", ns("fl_lineas")), "beforeEnd", immediate = TRUE, session = session,
      ui = div(id = ns(k_("fila", k)), class = "d-flex gap-2 align-items-start c-filtro-linea",
        div(style = "flex:0 0 72px", uiOutput(ns(k_("nxui", k)))),
        div(style = "flex:1 1 0; min-width:0", selectizeInput(ns(k_("var", k)), oculta(t_("Variable")), width = "100%",
          choices = c(stats::setNames("", t_("Variable…")), vars), selected = l$var %||% "")),
        div(style = "flex:0 0 150px", uiOutput(ns(k_("relui", k)))),
        div(style = "flex:1 1 0; min-width:0", uiOutput(ns(k_("valui", k)))),
        div(style = "flex:0 0 46px", title = t_("Escribir una expresión con variables o valores"),
            checkboxInput(ns(k_("fx", k)), "fx", isTRUE(l$fx))),
        tags$a(href = "#", class = "undo", style = "flex:0 0 14px", `aria-label` = t_("Quitar la línea"), title = t_("Quitar la línea"),
               onclick = sprintf("caringAction('%s', %d, 'quitar', event)", ns("fl_linea"), k), "\u00d7")))
    filas(c(isolate(filas()), k))
    local({
      output[[k_("nxui", k)]] <- renderUI({
        if (identical(filas()[1], k)) return(NULL)
        selectInput(ns(k_("nx", k)), oculta(t_("Nexo")), stats::setNames(c("Y", "O"), c(t_("Y"), t_("O"))), selectize = FALSE, width = "100%",
                    selected = isolate(input[[k_("nx", k)]]) %||% l$nexo %||% "Y")
      })
      output[[k_("relui", k)]] <- renderUI({
        v <- input[[k_("var", k)]] %||% ""
        d <- base()
        if (!v %in% names(d)) return(NULL)
        rels <- filtro_relaciones(filtro_clase(d[[v]]))
        antes <- isolate(input[[k_("rel", k)]]) %||% l$rel
        selectInput(ns(k_("rel", k)), oculta(t_("Relación")), rels, selectize = FALSE, width = "100%",
                    selected = if (isTRUE(antes %in% rels)) antes else rels[[1]])
      })
      output[[k_("valui", k)]] <- renderUI({
        v <- input[[k_("var", k)]] %||% ""
        rel <- input[[k_("rel", k)]] %||% ""
        fx <- isTRUE(input[[k_("fx", k)]])
        d <- base()
        if (!v %in% names(d) || !nzchar(rel) || filtro_sin_valor(rel)) return(NULL)
        # al cambiar de variable no se arrastra el valor de la anterior
        misma <- identical(pintada[[as.character(k)]] %||% l$var, v)
        pintada[[as.character(k)]] <- v
        previo <- function(id) if (misma) isolate(input[[id]]) %||% if (identical(l$var, v)) unlist(l$valor)
        if (fx || filtro_escrito(rel))
          return(textInput(ns(k_("txt", k)), oculta(t_("Valor")), value = paste(previo(k_("txt", k)) %||% "", collapse = ""), width = "100%",
                           placeholder = if (fx) t_("Por ejemplo: 2 * gastos") else t_("Texto")))
        ya <- as.character(previo(k_("val", k)))
        ya <- ya[nzchar(ya)]
        ofrecidos <- unique(c(ya, filtro_valores(d[[v]])))
        varios <- filtro_varios(rel)
        selectizeInput(ns(k_("val", k)), oculta(t_("Valor")), multiple = varios, width = "100%",
          choices = if (varios) ofrecidos else c(stats::setNames("", t_("Valor…")), ofrecidos),
          selected = if (varios) ya else if (length(ya)) ya[1] else "",
          options = list(create = TRUE))
      })
    })
  }

  quitar <- function(k) {
    removeUI(paste0("#", ns(k_("fila", k))), immediate = TRUE, session = session)
    filas(setdiff(isolate(filas()), k))
  }

  # Deja en pantalla estas líneas y una vacía detrás. La página del proyecto no existe hasta que se abre: si la
  # vista de filtros no está a la vista, se guardan y se pintan al entrar.
  pendientes <- list()
  cargar <- function(ls = list()) {
    for (k in isolate(filas())) quitar(k)
    pendientes <<- ls
    if (!identical(isolate(input$view), "filtro")) return(invisible())
    for (l in ls) poner(l)
    poner()
  }
  escritas <- function() if (length(isolate(filas()))) Filter(function(l) nzchar(l$var), isolate(lineas())) else pendientes
  observeEvent(input$view, if (identical(input$view, "filtro")) cargar(escritas()))

  # Cuando se completa la última línea aparece otra vacía
  observe({
    ks <- filas()
    req(length(ks) > 0, proj$original)
    if (filtro_completa(leer(ks[length(ks)]))) isolate(poner())
  })

  observeEvent(input$fl_linea, {
    quitar(as.integer(input$fl_linea$id))
    if (!length(filas())) poner()
  })

  limpiar <- function() {
    editando(NULL)
    updateTextInput(session, "fl_nombre", value = "")
    updateTextAreaInput(session, "fl_texto", value = "")
    updateRadioButtons(session, "fl_modo", selected = "lineas")
    cargar()
  }
  observeEvent(proj$id, limpiar())
  # si cambian los datos (otro paso, un recodificado…), las líneas se vuelven a pintar con lo que tenían
  observeEvent(proj$version, cargar(escritas()), ignoreInit = TRUE)
  observeEvent(input$fl_cancelar, limpiar())

  # Al pasar al modo avanzado se ve la condición que llevaban las líneas
  observeEvent(input$fl_modo, {
    if (identical(input$fl_modo, "texto")) {
      e <- tryCatch(filtro_expr(lineas(), base()), error = function(err) "")
      if (nzchar(e)) updateTextAreaInput(session, "fl_texto", value = e)
    }
  }, ignoreInit = TRUE)

  # La condición tal como está ahora: list(expr, frase, lineas), o un error
  actual <- reactive({
    if (identical(input$fl_modo, "texto")) return(list(expr = trimws(input$fl_texto %||% "")))
    ls <- Filter(function(l) nzchar(l$var), lineas())
    d <- base()
    for (l in ls) if (!filtro_completa(l)) stop(t_("Falta el valor en la línea de «%s».", l$var))
    list(expr = filtro_expr(ls, d), frase = filtro_frase(ls, d), lineas = ls)
  })

  output$fl_titulo <- renderUI({
    i <- editando()
    tags$h2(if (is.null(i)) t_("Nuevo filtro") else t_("Editar el filtro"))
  })

  output$fl_vista <- renderUI({
    a <- tryCatch(actual(), error = function(e) e)
    if (inherits(a, "error")) return(div(class = "c-msg-error mb-2", error_es(a)))
    if (!nzchar(a$expr)) return(NULL)
    d <- base()
    r <- tryCatch(eval_safe(a$expr, d), error = function(e) e)
    if (inherits(r, "error")) return(div(class = "c-msg-error mb-2", error_es(r)))
    if (!is.logical(r) || length(r) != nrow(d)) return(div(class = "c-msg-error mb-2", t_("La condición debe dar verdadero o falso.")))
    tagList(
      if (length(a$frase)) div(class = "mb-1", t_("Se leerá: "), tags$strong(a$frase)),
      div(class = "c-stats mb-3", t_("Se quedarían "), tags$strong(fmt_int(sum(r, na.rm = TRUE))), t_(" de "),
          fmt_int(nrow(d)), t_(" casos.")))
  })

  output$fl_botones <- renderUI({
    if (!ctx$can_edit()) return(p(class = "c-hint", t_("Este proyecto es de solo lectura.")))
    editar <- !is.null(editando())
    div(class = "d-flex gap-2",
      actionButton(ns("fl_guardar"), if (editar) t_("Guardar los cambios") else t_("Guardar y activar"), class = "btn-primary"),
      actionButton(ns("fl_cancelar"), if (editar) t_("Cancelar") else t_("Limpiar"), class = "btn-light-c"))
  })

  guardar <- function(nr, aviso) {
    prueba <- tryCatch(apply_recipe(proj$original, nr, proj$dir), error = function(e) e)
    if (inherits(prueba, "error")) {
      showNotification(paste(aviso, error_es(prueba)), type = "error", duration = 10)
      return(FALSE)
    }
    isTRUE(ctx$set_recipe(nr))
  }

  observeEvent(input$fl_guardar, {
    a <- tryCatch(actual(), error = function(e) e)
    if (inherits(a, "error")) return(notify_error(a))
    if (!nzchar(a$expr)) return(showNotification(t_("Todavía no hay ninguna condición."), type = "warning"))
    r <- proj$recipe
    i <- editando()
    nombre <- trimws(input$fl_nombre %||% "")
    otros <- setdiff(filtro_pasos(r), i)
    if (nzchar(nombre) && nombre %in% unlist(lapply(r[otros], function(s) s$name)))
      return(showNotification(t_("Ya hay un filtro llamado «%s».", nombre), type = "error"))
    paso <- c(list(op = "filter", expr = a$expr), if (nzchar(nombre)) list(name = nombre),
              if (length(a$lineas)) list(lineas = a$lineas))
    if (is.null(i)) nr <- filtro_anadir(r, paso) else {
      if (isTRUE(r[[i]]$off)) paso$off <- TRUE
      nr <- r; nr[[i]] <- paso
    }
    if (guardar(nr, t_("No se puede guardar el filtro así:"))) limpiar()
  })

  output$fl_lista <- renderUI({
    r <- proj$recipe
    idx <- filtro_pasos(r)
    if (!length(idx)) return(p(class = "c-hint", t_("No hay filtros: se usan todos los casos.")))
    edita <- ctx$can_edit()
    accion <- function(i, a) sprintf("caringAction('%s', %d, '%s', event)", ns("fl_accion"), i, a)
    tagList(
      p(class = "c-hint", t_("Marca los que quieras usar. Si marcas varios, se quedan los casos que cumplen todos.")),
      tags$ul(class = "list-unstyled", lapply(idx, function(i) {
        s <- r[[i]]
        texto <- if (length(s$lineas)) filtro_frase(s$lineas, base()) else s$expr
        tags$li(class = "d-flex gap-2 align-items-start mb-3",
          tags$input(type = "checkbox", class = "form-check-input mt-1", id = ns(paste0("fl_usar_", i)),
                     checked = if (!isTRUE(s$off)) "checked", disabled = if (!edita) "disabled",
                     onclick = accion(i, "activar")),
          div(style = "flex:1; min-width:0",
            tags$label(`for` = ns(paste0("fl_usar_", i)), tags$strong(s$name %||% t_("Sin nombre"))),
            div(class = "small-2 text-2", style = "overflow-wrap:anywhere", texto),
            if (edita) div(class = "small-2",
              tags$a(href = "#", class = "undo", onclick = accion(i, "editar"), t_("editar")), " · ",
              tags$a(href = "#", class = "undo", onclick = accion(i, "borrar"), t_("borrar")))))
      })))
  })

  observeEvent(input$fl_accion, {
    i <- as.integer(input$fl_accion$id); a <- input$fl_accion$action
    r <- proj$recipe
    req(ctx$can_edit(), i %in% filtro_pasos(r))
    s <- r[[i]]
    if (a == "activar") {
      r[[i]]$off <- if (isTRUE(s$off)) NULL else TRUE
      guardar(r, t_("No se puede activar o desactivar este filtro:"))
    } else if (a == "editar") {
      editando(i)
      updateTextInput(session, "fl_nombre", value = s$name %||% "")
      por_lineas <- length(s$lineas) > 0
      updateTextAreaInput(session, "fl_texto", value = if (por_lineas) "" else s$expr)
      updateRadioButtons(session, "fl_modo", selected = if (por_lineas) "lineas" else "texto")
      cargar(s$lineas %||% list())
    } else {
      borrando(i)
      showModal(modalDialog(title = t_("Borrar el filtro"), easyClose = TRUE,
        p(t_("Se borrará «%s». Para dejar de usarlo sin perderlo, basta con desmarcarlo.", s$name %||% s$expr)),
        footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("fl_borrar_si"), t_("Borrar"), class = "btn-primary"))))
    }
  })

  observeEvent(input$fl_borrar_si, {
    i <- borrando(); r <- proj$recipe
    req(i %in% filtro_pasos(r))
    removeModal()
    limpiar()
    guardar(r[-i], t_("No se puede borrar este filtro porque otros pasos dependen de él:"))
  })
}
