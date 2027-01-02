# Historial de cambios ------------------------------------------------------------------------------------------
# Cada paso se puede ver (qué variables crea o cambia y a cuántos casos afecta, y su código R), editar (sus
# opciones, en su sitio), desactivar sin borrarlo y quitar. Los pasos se guardan también en un archivo para
# aplicarlos en otro proyecto (ver sintaxis.R). Se llama desde mod_datos_server().

# Qué cambia un paso: comparando los datos de antes y de después
que_hace_paso <- function(antes, despues) {
  comunes <- intersect(names(antes), names(despues))
  mismas_filas <- nrow(antes) == nrow(despues)
  cambios <- vapply(comunes, function(v) {
    a <- antes[[v]]; b <- despues[[v]]
    if (identical(a, b)) return(NA_real_)
    if (!mismas_filas) return(-1)
    sa <- as.character(a); sb <- as.character(b)
    n <- sum(xor(is.na(sa), is.na(sb)) | (!is.na(sa) & !is.na(sb) & sa != sb))
    if (n == 0) -1 else n                          # -1: cambian la etiqueta, las categorías o el tipo, no los valores
  }, numeric(1))
  meta <- c(conjuntos = "mrsets", grupos = "vgroups", ocultas = "hidden")
  list(nuevas = setdiff(names(despues), names(antes)), quitadas = setdiff(names(antes), names(despues)),
       cambiadas = cambios[!is.na(cambios)], filas = c(nrow(antes), nrow(despues)),
       meta = names(meta)[vapply(meta, function(a) !identical(attr(antes, a, exact = TRUE), attr(despues, a, exact = TRUE)), logical(1))])
}

# Pasos cuyas opciones se pueden editar desde el historial (los demás tienen su propia ventana o se rehacen)
pasos_editables <- c("rename", "label", "labels", "catlabels", "levels", "recode", "recode_many", "cut", "missing",
                     "missing_many", "na_label", "na_label_many", "type", "type_many", "compute", "filter", "drop",
                     "dedupe", "reverse", "index", "lump", "levels_copy", "aggregate", "weights", "mrset")

campos_nombre <- c(to = "Nombre de la variable nueva", name = "Nombre", label = "Etiqueta", expr = "Fórmula o condición",
  var = "Variable", from = "Variable modelo", inicial = "Peso de partida", peso = "Ponderar por", vars = "Variables",
  by = "Grupos o clave", reversed = "Ítems invertidos", method = "Cálculo", stat = "Dato del grupo", type = "Tipo",
  others = "Las categorías sin agrupar…", min_valid = "Ítems respondidos como mínimo", total = "Que sumen",
  breaks = "Puntos de corte", codes = "Códigos numéricos", recorte = "Recorte de los pesos (mínimo y máximo × media)",
  levels = "Categorías", values = "Valores", count = "Respuesta que se cuenta", categoria = "Categoría",
  replace = "Sustituir las originales", rescale = "Igualar las escalas de los ítems", suffix = "Terminación del nombre nuevo",
  otras = "Nombre de la categoría nueva", value = "Valor que cuenta", groups = "Grupos", objetivos = "Porcentajes de la población",
  limits = "Escala de cada variable (mínimo y máximo)", raras = "Categorías que se juntan", map = "Etiquetas")

historial_server <- function(input, output, session, ctx, data) {
  ns <- session$ns
  proj <- ctx$proj
  activo <- function(s) !isTRUE(s$off)
  datos_antes <- function(i) apply_recipe(proj$original, proj$recipe[seq_len(i - 1)], proj$dir)

  output$history <- renderUI({
    r <- proj$recipe
    if (!length(r)) return(tagList(session$userData$cis_offer(),
      p(class = "c-hint", t_("Todavía no has hecho cambios. Los datos originales nunca se modifican: cada cambio queda aquí y se puede quitar."))))
    accion <- function(i, a, txt, etiqueta) tags$a(href = "#", class = "undo small-2", `aria-label` = paste(txt, etiqueta),
                                                   onclick = sprintf("caringAction('%s', %d, '%s', event)", ns("hist"), i, a), txt)
    tagList(
      session$userData$cis_offer(),
      tags$ol(class = "c-hist", lapply(seq_along(r), function(i) {
        s <- r[[i]]; et <- step_label(s)
        tags$li(class = if (!activo(s)) "c-hist-off",
          span(class = "c-hist-txt", et), if (!activo(s)) span(class = "c-chip warn ms-1", t_("desactivado")), " ",
          span(class = "c-hist-acc",
            accion(i, "info", t_("ver"), et),
            if (ctx$can_edit()) tagList(
              if (s$op %in% pasos_editables) tagList(" · ", accion(i, "edit", t_("editar"), et)),
              " · ", accion(i, "toggle", if (activo(s)) t_("desactivar") else t_("activar"), et),
              " · ", accion(i, "remove", t_("quitar"), et))))
      })),
      if (ctx$can_edit()) actionButton(ns("undo"), t_("Deshacer el último cambio"), class = "btn-light-c mt-2"))
  })

  observeEvent(input$undo, {
    r <- proj$recipe
    if (length(r)) ctx$set_recipe(r[-length(r)])
  })

  # Una receta nueva solo se guarda si se puede aplicar entera
  guardar <- function(nr, aviso) {
    test <- tryCatch(apply_recipe(proj$original, nr, proj$dir), error = function(e) e)
    if (inherits(test, "error")) {
      showNotification(paste(aviso, error_es(test)), type = "error", duration = 10)
      return(FALSE)
    }
    ctx$set_recipe(nr)
  }

  observeEvent(input$hist, {
    i <- as.integer(input$hist$id); a <- input$hist$action
    r <- proj$recipe
    req(i >= 1, i <= length(r))
    if (a != "info" && !ctx$can_edit()) return(showNotification(t_("Este proyecto es de solo lectura."), type = "error"))
    # al quitar o desactivar el paso del CIS, sus grupos salen de los pasos de grupos posteriores
    ajustar <- function(poner) if (identical(r[[i]]$op, "cis")) cis_en_grupos(r, i, proj$original, proj$dir, poner) else r
    switch(a,
      remove = guardar(ajustar(FALSE)[-i], t_("No se puede quitar este paso porque otros dependen de él:")),
      toggle = {
        nr <- ajustar(!activo(r[[i]])); nr[[i]]$off <- if (activo(r[[i]])) TRUE else NULL
        guardar(nr, t_("No se puede desactivar este paso porque otros dependen de él:"))
      },
      info = ver_paso(i),
      edit = editar_paso(i))
  })

  # Ver qué hace un paso -------------------------------------------------------------------------------------
  ver_paso <- function(i) {
    s <- proj$recipe[[i]]
    antes <- tryCatch(datos_antes(i), error = function(e) NULL)
    despues <- if (!is.null(antes)) tryCatch(apply_step(antes, s, proj$dir), error = function(e) e)
    cuerpo <- if (is.null(antes) || inherits(despues, "error")) div(class = "c-msg-error", t_("No se puede calcular qué hace este paso."))
    else {
      q <- que_hace_paso(antes, despues)
      lista <- function(v) paste(utils::head(v, 12), collapse = ", ")
      cambios <- names(q$cambiadas)
      tagList(
        if (!activo(s)) div(class = "c-msg-warn mb-2", t_("Está desactivado: esto es lo que haría si lo activas.")),
        tags$ul(
          if (length(q$nuevas)) tags$li(t_("Crea: %s.", lista(q$nuevas))),
          if (length(q$quitadas)) tags$li(t_("Quita: %s.", lista(q$quitadas))),
          lapply(utils::head(cambios, 12), function(v) tags$li(
            if (q$cambiadas[[v]] < 0) t_("Cambia %s: su etiqueta, sus categorías o su tipo (los valores siguen igual).", v)
            else t_("Cambia %s: %s valores (%s de los casos).", v, fmt_int(q$cambiadas[[v]]), fmt_pct(q$cambiadas[[v]] / max(1, q$filas[2]), 1)))),
          if (q$filas[1] != q$filas[2]) tags$li(t_("Los casos pasan de %s a %s.", fmt_int(q$filas[1]), fmt_int(q$filas[2]))),
          if (length(q$meta)) tags$li(t_("Cambia los %s del proyecto.", paste(t_(q$meta), collapse = ", "))),
          if (!length(q$nuevas) && !length(q$quitadas) && !length(cambios) && q$filas[1] == q$filas[2] && !length(q$meta))
            tags$li(t_("No cambia nada en los datos de ahora."))),
        tags$details(tags$summary(class = "text-primary", style = "cursor:pointer", t_("Su código R")),
          tags$pre(class = "small-2 mt-2", style = "white-space:pre-wrap; max-height:300px; overflow:auto",
                   paste(tryCatch(step_code(s), error = function(e) ""), collapse = "\n"))))
    }
    showModal(modalDialog(title = t_("Paso %s: %s", i, step_label(s)), size = "l", easyClose = TRUE, cuerpo,
                          footer = modalButton(t_("Cerrar"))))
  }

  # Editar las opciones de un paso ---------------------------------------------------------------------------
  editando <- reactiveVal(NULL)
  id <- function(...) paste0("pe_", paste(..., sep = "_"))
  sel_vars <- function(d, valor) unique(c(unlist(valor), names(d)))
  niveles_de <- function(d, vs) unique(unlist(lapply(intersect(unlist(vs), names(d)), function(v) if (is.factor(d[[v]])) levels(d[[v]]))))
  texto_num <- function(x) paste(format(unlist(x), trim = TRUE, drop0trailing = TRUE, scientific = FALSE), collapse = "; ")
  etiqueta <- function(campo) if (campo %in% names(campos_nombre)) t_(campos_nombre[[campo]]) else campo

  campo_ui <- function(campo, valor, s, d) {
    lab <- etiqueta(campo)
    multiple_sel <- function(choices, crear = FALSE) selectizeInput(ns(id(campo)), lab, choices = choices, selected = unlist(valor),
      multiple = TRUE, width = "100%", options = c(opciones_ordenadas(), if (crear) list(create = TRUE)))
    if (campo %in% c("op", "off", "file", "source", "labels") && !(campo == "labels" && s$op == "labels")) return(NULL)
    if (campo == "labels") return(tagList(tags$label(class = "form-label", t_("Etiquetas")), lapply(seq_along(valor), function(k)
      textInput(ns(id("labels", k)), names(valor)[k], value = as.character(valor[[k]]), width = "100%"))))
    if (campo == "expr") return(textAreaInput(ns(id(campo)), lab, value = valor, width = "100%", rows = 2))
    if (campo %in% c("to", "name", "label", "suffix", "otras", "origin", "value") && length(valor) <= 1 && !is.list(valor))
      return(textInput(ns(id(campo)), lab, value = as.character(valor %||% ""), width = "100%"))
    if (campo %in% c("var", "from", "inicial", "peso"))
      return(selectizeInput(ns(id(campo)), lab, choices = c(if (campo %in% c("inicial", "peso")) stats::setNames("", t_("Ninguno")), sel_vars(d, valor)),
                            selected = valor %||% "", width = "100%"))
    if (campo %in% c("vars", "by", "reversed")) return(multiple_sel(sel_vars(d, valor)))
    if (campo %in% c("levels", "values", "count", "categoria"))
      return(multiple_sel(unique(c(unlist(valor), niveles_de(d, c(s$var, s$vars, s$from)))), crear = TRUE))
    opciones <- switch(campo,
      method = c("Media de los ítems" = "mean", "Suma de los ítems" = "sum", "Contar una respuesta (cuántos «Sí»…)" = "count",
                 "De 0 a 100" = "pomp", "Tipificado (media 0, desviación 1)" = "z"),
      stat = c("Media" = "media", "Mediana" = "mediana", "Suma" = "suma", "Mínimo" = "minimo", "Máximo" = "maximo",
               "Número de casos del grupo" = "n", "% de una categoría" = "pct"),
      type = if (s$op == "mrset") mr_types else tipos_var,
      others = c("pasan a ser perdidos" = "na", "se mantienen como están" = "keep"))
    if (!is.null(opciones)) return(radioButtons(ns(id(campo)), lab, t_n(opciones), selected = valor, inline = TRUE))
    if (campo %in% c("min_valid", "total")) return(numericInput(ns(id(campo)), lab, value = valor %||% NA))
    if (campo %in% c("breaks", "codes", "recorte")) return(textInput(ns(id(campo)), lab, value = texto_num(valor), width = "100%"))
    if (is.logical(valor) && length(valor) == 1) return(checkboxInput(ns(id(campo)), lab, isTRUE(valor)))
    if (campo == "groups") {
      niv <- niveles_de(d, c(s$var, s$vars))
      return(tagList(tags$label(class = "form-label", lab), lapply(seq_along(valor), function(k) div(class = "row g-2",
        div(class = "col-md-4", textInput(ns(id("groups", "name", k)), NULL, value = valor[[k]]$name)),
        div(class = "col-md-8", selectizeInput(ns(id("groups", "from", k)), NULL, choices = unique(c(unlist(valor[[k]]$from), niv)),
                                               selected = unlist(valor[[k]]$from), multiple = TRUE, width = "100%"))))))
    }
    if (campo == "objetivos") return(tagList(tags$label(class = "form-label", lab), lapply(seq_along(valor), function(j) {
      p <- unlist(valor[[j]]$p); p <- 100 * p / sum(p)
      div(class = "c-card c-card-pad mb-2", tags$strong(paste(unlist(valor[[j]]$vars), collapse = " × ")),
        div(class = "row g-2", lapply(seq_along(p), function(k) div(class = "col-6 col-md-3",
          numericInput(ns(id("obj", j, k)), names(p)[k], value = round(p[[k]], 2), min = 0, step = 0.1)))))
    })))
    if (campo == "limits") return(tagList(tags$label(class = "form-label", lab), lapply(seq_along(valor), function(k) div(class = "row g-2",
      div(class = "col-4 pt-2", tags$code(names(valor)[k])),
      div(class = "col-4", numericInput(ns(id("lim", "min", k)), NULL, value = valor[[k]]$min)),
      div(class = "col-4", numericInput(ns(id("lim", "max", k)), NULL, value = valor[[k]]$max))))))
    if (campo == "raras") return(tagList(tags$label(class = "form-label", lab), lapply(seq_along(valor), function(k)
      selectizeInput(ns(id("raras", k)), names(valor)[k], choices = unique(c(unlist(valor[[k]]), niveles_de(d, names(valor)[k]))),
                     selected = unlist(valor[[k]]), multiple = TRUE, width = "100%"))))
    if (campo == "map" && length(names(valor))) return(tagList(tags$label(class = "form-label", lab), lapply(seq_along(valor), function(k)
      textInput(ns(id("map", k)), names(valor)[k], value = as.character(unlist(valor)[k]), width = "100%"))))
    NULL
  }

  leer_campo <- function(campo, valor, s) {
    v <- function(...) input[[id(...)]]
    if (campo %in% c("op", "off", "file", "source") || (campo == "labels" && s$op != "labels")) return(valor)
    if (campo == "labels") return(stats::setNames(lapply(seq_along(valor), function(k) v("labels", k) %||% valor[[k]]), names(valor)))
    if (campo %in% c("to", "name", "label", "suffix", "otras", "origin", "value", "expr") && length(valor) <= 1 && !is.list(valor)) {
      x <- trimws(v(campo) %||% valor %||% "")
      return(if (is.numeric(valor)) suppressWarnings(as.numeric(x)) else x)
    }
    if (campo %in% c("var", "from")) return(v(campo) %||% valor)
    if (campo %in% c("inicial", "peso")) { x <- v(campo); return(if (nzchar(x %||% "")) x else NULL) }
    if (campo %in% c("vars", "by", "reversed", "levels", "values", "count", "categoria")) {
      x <- v(campo)
      if (!length(x)) return(if (campo %in% c("reversed", "count", "categoria")) NULL else character())
      return(if (is.numeric(unlist(valor))) suppressWarnings(as.numeric(x)) else as.character(x))   # 98, 99 siguen siendo números
    }
    if (campo %in% c("method", "stat", "type", "others")) return(v(campo) %||% valor)
    if (campo %in% c("min_valid", "total")) { x <- v(campo); return(if (is.null(x) || is.na(x)) NULL else x) }
    if (campo %in% c("breaks", "codes", "recorte")) { x <- parse_numbers(v(campo)); return(if (length(x)) x else NULL) }
    if (is.logical(valor) && length(valor) == 1) return(isTRUE(v(campo)))
    if (campo == "groups") return(lapply(seq_along(valor), function(k)
      list(name = trimws(v("groups", "name", k) %||% valor[[k]]$name), from = as.character(v("groups", "from", k) %||% character()))))
    if (campo == "objetivos") return(lapply(seq_along(valor), function(j) {
      p <- unlist(valor[[j]]$p)
      x <- vapply(seq_along(p), function(k) v("obj", j, k) %||% NA_real_, numeric(1))
      list(vars = valor[[j]]$vars, p = stats::setNames(x / 100, names(p)))
    }))
    if (campo == "limits") return(stats::setNames(lapply(seq_along(valor), function(k)
      list(min = v("lim", "min", k) %||% valor[[k]]$min, max = v("lim", "max", k) %||% valor[[k]]$max)), names(valor)))
    if (campo == "raras") return(stats::setNames(lapply(seq_along(valor), function(k) as.character(v("raras", k) %||% character())), names(valor)))
    if (campo == "map" && length(names(valor))) {
      x <- vapply(seq_along(valor), function(k) trimws(v("map", k) %||% as.character(unlist(valor)[k])), "")
      return(if (is.list(valor)) stats::setNames(as.list(x), names(valor)) else stats::setNames(x, names(valor)))
    }
    valor
  }

  editar_paso <- function(i) {
    s <- proj$recipe[[i]]
    d <- tryCatch(datos_antes(i), error = function(e) data())
    campos <- Filter(Negate(is.null), lapply(names(s), function(k) campo_ui(k, s[[k]], s, d)))
    editando(i)
    showModal(modalDialog(title = t_("Editar el paso %s: %s", i, step_label(s)), size = "l", easyClose = FALSE,
      p(class = "c-hint", t_("Cambia sus opciones: el paso se queda en su sitio del historial y los que vienen detrás se vuelven a aplicar.")),
      if (length(campos)) campos else p(t_("Este paso no tiene opciones que se puedan cambiar aquí.")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("pe_ok"), t_("Guardar los cambios"), class = "btn-primary"))))
  }
  observeEvent(input$pe_ok, {
    i <- editando(); r <- proj$recipe
    req(i, i <= length(r))
    s <- r[[i]]
    nuevo <- stats::setNames(lapply(names(s), function(k) leer_campo(k, s[[k]], s)), names(s))
    nuevo <- nuevo[!vapply(nuevo, is.null, logical(1))]
    if (s$op == "filter") {                       # si se cambia la condición a mano, las líneas ya no la describen
      if (!identical(nuevo$expr, s$expr)) nuevo$lineas <- NULL
      if (identical(nuevo$name, "")) nuevo$name <- NULL
    }
    nr <- r; nr[[i]] <- nuevo
    if (guardar(nr, t_("No se puede guardar el paso así:"))) { editando(NULL); removeModal() }
  })

  # Guardar los pasos en un archivo, para aplicarlos en otro proyecto ----------------------------------------
  output$dl_pasos <- downloadHandler(
    filename = function() paste0(safe_filename(proj$info$nombre), "_pasos.json"),
    content = function(file) writeLines(to_json_data(paquete_pasos(proj$original, proj$recipe, proj$dir, proj$info$nombre)), file, useBytes = TRUE))
}
