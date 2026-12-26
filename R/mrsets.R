# Conjuntos de respuesta múltiple ----------------------------------------------------------
# Un conjunto agrupa varias variables que juntas responden a una pregunta de respuesta
# múltiple. Se define como un paso más del historial (op = "mrset") y se guarda en
# attr(datos, "mrsets"). Tres tipos:
#   dicotomias: una variable por opción; cuenta como marcada si vale `value` (Sí, 1...)
#   categorias: una variable por mención (1.ª, 2.ª...); las opciones son sus categorías
#   texto:      una variable de texto con las opciones separadas por `sep`
# Las dicotomías admiten además (ver «Ninguno, NS/NC y base de cada opción»):
#   set$ninguno, set$fila_nsnc, set$base, set$nsnc y set$np

mr_types <- c("Dicotomías (una variable por opción)" = "dicotomias",
              "Categorías (una variable por mención)" = "categorias",
              "Texto con separador (una sola variable)" = "texto")

mrsets <- function(d) attr(d, "mrsets", exact = TRUE) %||% list()

# Categorías que se reconocen como la que cuenta en una dicotomía. Si ninguna lo es, no se propone: la elige quien crea
# el conjunto (antes se tomaba la primera, que puede ser la contraria a la que se busca).
mr_marcados <- c("Sí", "Si", "sí", "si", "1", "Mencionado", "Mencionada", "Marcado", "Seleccionado", "Yes", "TRUE")
# (todas las reconocidas; pero nunca todas las que hay, que dejaría a todo el mundo marcado)
mr_valor_marcado <- function(valores) {
  v <- valores[valores %in% mr_marcados]
  if (length(v) > 1 && length(v) == length(valores)) v <- v[1]
  if (length(v)) v
}
# Pueden contar varias categorías (p. ej., «Muy de acuerdo» y «De acuerdo»): el valor de un conjunto es un vector
mr_lista_valores <- function(x) { x <- unique(as.character(unlist(x))); x[!is.na(x) & nzchar(x)] }
mr_cuenta_txt <- function(valor) t_("cuenta «%s»", paste(mr_lista_valores(valor), collapse = t_("» o «")))

# Valores que significan lo mismo que el elegido: "Sí" y su código original (1), en
# cualquiera de las variables. Así cuenta igual una variable leída como categórica
# (Sí/No) y otra que quedó numérica (1/2) por tener algún valor sin etiqueta.
mr_equivalent_values <- function(d, vars, value) {
  value <- as.character(unlist(value))
  out <- value
  for (v in vars) {
    codes <- attr(d[[v]], "codes", exact = TRUE)
    if (length(codes)) {
      out <- c(out, codes[names(codes) %in% value], names(codes)[codes %in% value])
    }
  }
  num <- suppressWarnings(as.numeric(out))
  out <- c(out, as.character(num[!is.na(num)]))      # "1" y "1.0" son lo mismo
  unique(out[!is.na(out) & nzchar(out)])
}

# Nombres de las opciones de un conjunto de dicotomías: la etiqueta de cada variable;
# si varias comparten etiqueta (suele ser el texto de la pregunta), el nombre de la variable.
mr_option_names <- function(d, vars) {
  labs <- vapply(vars, function(v) var_label(d, v), "")
  dup <- duplicated(labs) | duplicated(labs, fromLast = TRUE)
  if (all(dup)) return(unname(vars))
  labs[dup] <- paste0(labs[dup], " (", vars[dup], ")")
  unname(labs)
}

# Variables de un conjunto que no tienen ninguna respuesta marcada (para avisar).
mr_empty_options <- function(d, set) {
  set <- mr_raw_set(set)                  # se avisa por cada variable, antes de juntar opciones
  m <- mr_incidences(d, set)
  vacias <- names(m)[colSums(m, na.rm = TRUE) == 0]
  if (!length(vacias) || set$type != "dicotomias") return(list(opciones = vacias, detalle = character()))
  idx <- match(vacias, names(m))
  detalle <- vapply(set$vars[idx], function(v) {
    vals <- if (is.factor(d[[v]])) levels(droplevels(d[[v]])) else as.character(sort(unique(stats::na.omit(d[[v]]))))
    paste0(v, t_(" (valores: "), paste(utils::head(vals, 6), collapse = ", "), ")")
  }, "")
  list(opciones = vacias, detalle = unname(detalle))
}

# Nombre de un conjunto en pantalla; dentro de Explorar sigue la opción «Nombres de las variables» (ver var_label)
# y el conjunto se llama m.nombre, como en las listas.
mr_label <- function(set) {
  modo <- getOption("caring.nombres")
  if (!is.null(modo)) return(nombre_mostrado(paste0("m.", set$name), set$label, modo))
  if (nzchar(set$label %||% "")) set$label else set$name
}

# Conjuntos ocultos --------------------------------------------------------------------------------
# Un conjunto se oculta por sí mismo (set$hidden), no por sus variables: lo normal es ocultar las
# dicotomías sueltas y dejar visible el conjunto. Oculto sigue en los datos, pero no se ofrece en
# Explorar ni en Redes (como las variables ocultas).
mr_is_hidden <- function(set) isTRUE(set$hidden)

# Los conjuntos que se ofrecen en los análisis: todos menos los ocultos.
mr_shown_sets <- function(d) Filter(Negate(mr_is_hidden), mrsets(d))

# Paso mrset_hide: s$name es el conjunto y s$hidden si queda oculto (TRUE) o a la vista (FALSE).
mr_set_hide <- function(d, s) {
  sets <- mrsets(d)
  if (is.null(sets[[s$name]])) stop(t_("No existe el conjunto «%s».", s$name))
  sets[[s$name]]$hidden <- if (isTRUE(s$hidden)) TRUE
  attr(d, "mrsets") <- sets
  d
}

# Valida y guarda un conjunto en los datos (lo usa apply_step).
mr_add <- function(d, s) {
  if (is.null(s$name) || !grepl("^[[:alpha:]][[:alnum:]_.]*$", s$name)) {
    stop(t_("El nombre del conjunto no es válido: usa letras, números, _ o . y empieza por una letra."))
  }
  if (!s$type %in% mr_types) stop(t_("Tipo de conjunto desconocido."))
  vars <- unlist(s$vars)
  if (!length(vars)) stop(t_("Elige las variables del conjunto."))
  for (v in vars) need_var(d, v)
  if (s$type %in% c("dicotomias", "categorias") && length(vars) < 2) stop(t_("Un conjunto necesita al menos dos variables."))
  if (s$type == "texto" && length(vars) != 1) stop(t_("En un conjunto de texto se elige una sola variable."))
  values <- NULL
  value <- NULL
  if (s$type == "dicotomias") {
    value <- mr_lista_valores(s$value)
    if (!length(value)) stop(t_("Indica qué valor cuenta como «marcado» (por ejemplo, Sí o 1)."))
    values <- mr_marcado_check(d, vars, value)
  }
  set <- list(name = s$name, label = s$label %||% "", type = s$type, vars = vars,
              value = value, values = values,
              sep = if (s$type == "texto") (s$sep %||% ";"))
  if (s$type == "dicotomias") set <- c(set, mr_opciones_check(d, vars, s, value))
  sets <- mrsets(d)
  sets[[s$name]] <- set
  attr(d, "mrsets") <- sets
  d
}

# Las categorías que cuentan como marcadas: a la vista y sin ninguna elegida si no se reconoce cuál es
mr_valor_ui <- function(id, valores, elegido = NULL) {
  titulo <- t_("Categorías que cuentan como «marcado» (puedes elegir varias)")
  if (length(valores) > 8) {
    return(selectizeInput(id, titulo, valores, selected = elegido %||% character(0), multiple = TRUE, width = "100%",
                          options = list(placeholder = t_("Elige una o varias"))))
  }
  checkboxGroupInput(id, titulo, valores, selected = elegido %||% character(0), inline = TRUE, width = "100%")
}

# Los controles de «Ninguno», «NS/NC» y la base, en las ventanas de crear y de editar un conjunto de dicotomías.
# `pref` distingue los de cada ventana; `set`, lo que tiene guardado el conjunto.
mr_casillas <- function(ns, pref, set = list()) {
  casilla <- function(campo, texto, valor) checkboxInput(ns(paste0(pref, "_", campo)), texto, valor, width = "100%")
  div(class = "mt-1",
    casilla("ninguno", t_("Añadir la opción «Ninguno» (contestan todo y no marcan ninguna)"), isTRUE(set$ninguno)),
    casilla("fila_nsnc", t_("Añadir la opción «NS/NC» (no marcan ninguna y dejan algo sin contestar)"), isTRUE(set$fila_nsnc)),
    casilla("por_opcion", t_("Calcular el % de cada opción sobre quienes contestan su pregunta"), identical(set$base, "opcion")))
}

# Qué valores significan NS/NC y cuáles «No procede» (solo si se ha marcado alguna casilla)
mr_valores_ui <- function(ns, pref, d, vars, marcado, actual = list()) {
  valores <- setdiff(mr_valores(d, vars), mr_equivalent_values(d, vars, marcado))
  elegidos <- function(campo, parece) intersect(actual[[campo]] %||% valores[parece(valores)], valores)
  lista <- function(campo, texto, parece) selectizeInput(ns(paste0(pref, "_", campo)), texto, valores, selected = elegidos(campo, parece),
                                                         multiple = TRUE, options = list(placeholder = t_("Ningún valor")), width = "100%")
  alguna <- paste0("input['", pref, "_ninguno'] || input['", pref, "_fila_nsnc'] || input['", pref, "_por_opcion']")
  conditionalPanel(alguna, ns = ns,
    div(class = "row",
      div(class = "col-md-6", lista("nsnc", t_("Valores que significan NS/NC"), mr_parece_nsnc)),
      div(class = "col-md-6", lista("np", t_("Valores que significan «No procede»"), mr_parece_np))),
    p(class = "c-hint", t_("Las casillas vacías cuentan como sin contestar. Quien no tiene dato en ninguna variable (o solo "),
      t_("«No procede») no fue preguntado: queda fuera del conjunto.")))
}

# Lo elegido en esos controles, con la forma que lleva el paso (nada, si no se ha marcado ninguna casilla)
mr_leer_opciones <- function(input, pref) {
  toma <- function(campo) input[[paste0(pref, "_", campo)]]
  o <- compact(list(ninguno = if (isTRUE(toma("ninguno"))) TRUE, fila_nsnc = if (isTRUE(toma("fila_nsnc"))) TRUE,
                    base = if (isTRUE(toma("por_opcion"))) "opcion"))
  if (!length(o)) return(o)
  nsnc <- toma("nsnc"); np <- toma("np")
  c(o, compact(list(nsnc = if (length(nsnc)) nsnc, np = if (length(np)) np)))
}

# Qué pasa con todos los casos del fichero, para comprobar quién queda fuera
mr_reparto_ui <- function(d, set) {
  if (set$type != "dicotomias" || !any(c("ninguno", "fila_nsnc", "base") %in% names(set))) return(NULL)
  r <- mr_reparto(d, set)
  z <- mr_celdas(d, set)
  tagList(
    # sin ningún valor de «no marcada», quien no marca nada queda en blanco, como quien no fue preguntado
    if (all(z$marca | z$vacio | z$nsnc | z$np)) div(class = "alert alert-warning py-2",
      t_("Estas variables solo tienen el valor «marcado»: quien no marca ninguna queda en blanco, igual que quien no fue preguntado, "),
      t_("así que no se puede contar «Ninguno».")),
    p(class = "c-hint", t_("De los %s casos: %s marcan alguna opción; %s no marcan ninguna; %s no marcan ninguna y dejan algo sin contestar (NS/NC), y %s no tienen ningún dato o son «No procede» (quedan fuera).",
      fmt_int(sum(r)), fmt_int(r[["alguna"]]), fmt_int(r[["ninguno"]]), fmt_int(r[["sin_contestar"]]), fmt_int(r[["fuera"]]))))
}

# Ninguno, NS/NC y base de cada opción (solo dicotomías) ------------------------------------------
#   set$ninguno    TRUE: se añade la opción «Ninguno» (contestan todo y no marcan ninguna)
#   set$fila_nsnc  TRUE: se añade la opción «NS/NC» (no marcan ninguna y dejan alguna sin contestar)
#   set$base       "opcion": el % de cada opción es sobre quienes contestan su pregunta (las demás celdas quedan NA)
#   set$nsnc       valores que significan NS/NC (además de las celdas vacías)
#   set$np         valores que significan «No procede»: a esa persona no se le hizo la pregunta
# Quien no tiene dato en ninguna variable (o solo «No procede») queda fuera del conjunto: no es «Ninguno» ni NS/NC.
mr_opciones_campos <- c("ninguno", "fila_nsnc", "base", "nsnc", "np")

mr_opciones_check <- function(d, vars, s, value) {
  nsnc <- unique(as.character(unlist(s$nsnc))); nsnc <- nsnc[!is.na(nsnc) & nzchar(nsnc)]
  np <- unique(as.character(unlist(s$np))); np <- np[!is.na(np) & nzchar(np)]
  marcado <- mr_equivalent_values(d, vars, as.character(value))
  choca <- intersect(mr_equivalentes(d, vars, c(nsnc, np)), marcado)
  if (length(choca)) stop(t_("El valor «%s» cuenta como «marcado»: no puede ser a la vez NS/NC o «No procede».", choca[1]))
  dos <- intersect(nsnc, np)
  if (length(dos)) stop(t_("El valor «%s» no puede ser a la vez NS/NC y «No procede».", dos[1]))
  compact(list(ninguno = if (isTRUE(s$ninguno)) TRUE, fila_nsnc = if (isTRUE(s$fila_nsnc)) TRUE,
               base = if (identical(s$base, "opcion")) "opcion", nsnc = if (length(nsnc)) nsnc, np = if (length(np)) np))
}

# Todos los valores que cuentan como los elegidos; falla si alguno de los elegidos no está en ninguna variable
mr_marcado_check <- function(d, vars, value) {
  for (x in value) {
    iguales <- mr_equivalent_values(d, vars, x)
    if (!any(vapply(vars, function(v) any(as.character(d[[v]]) %in% iguales, na.rm = TRUE), logical(1)))) {
      stop(t_("Ninguna de las variables tiene el valor «%s».", x))
    }
  }
  mr_equivalent_values(d, vars, value)
}

# Paso mrset_opciones: cambia esas opciones en un conjunto que ya existe (lleva todas, no solo las que cambian) y,
# con s$value, las categorías que cuentan como marcadas.
mr_set_opciones <- function(d, s) {
  sets <- mrsets(d)
  set <- sets[[s$name]]
  if (is.null(set)) stop(t_("No existe el conjunto «%s».", s$name))
  if (set$type != "dicotomias") stop(t_("«Ninguno», «NS/NC» y la base por pregunta solo se aplican a los conjuntos de dicotomías."))
  value <- mr_lista_valores(s$value %||% set$value)
  values <- mr_marcado_check(d, set$vars, value)
  nuevas <- mr_opciones_check(d, set$vars, s, value)
  set[mr_opciones_campos] <- NULL
  set$value <- value; set$values <- values
  sets[[s$name]] <- c(set, nuevas)
  attr(d, "mrsets") <- sets
  d
}

# Los valores que aparecen en las variables de un conjunto
mr_valores <- function(d, vars) {
  unique(unlist(lapply(vars, function(v) if (is.factor(d[[v]])) levels(d[[v]]) else as.character(sort(unique(stats::na.omit(d[[v]])))))))
}
mr_equivalentes <- function(d, vars, valores) unique(unlist(lapply(valores, function(v) mr_equivalent_values(d, vars, v))))

# Para proponer qué valores son NS/NC y cuáles «No procede» por cómo se llaman
mr_normal <- function(x) chartr("áéíóúüñ", "aeiouun", tolower(trimws(as.character(x))))
mr_parece_nsnc <- function(x) {
  grepl("^(n\\.? ?[sc]\\.?|n\\.?s\\.? ?/ ?n\\.?c\\.?)($|[^a-z])|^no (sabe|contesta|responde)|^no (lo )?se($| ?[/(,])|^sin respuesta|^rechaza",
        mr_normal(x))
}
mr_parece_np <- function(x) grepl("^no[ _]procede|^n\\.? ?p\\.?($|[^a-z])|^no (se )?aplica|filtrad", mr_normal(x))

# Qué tiene cada caso en las variables de un conjunto de dicotomías
mr_celdas <- function(d, set) {
  vars <- set$vars
  n <- nrow(d)
  txt <- matrix(unlist(lapply(vars, function(v) as.character(d[[v]])), use.names = FALSE), nrow = n, ncol = length(vars))
  en <- function(valores) matrix(txt %in% valores, nrow = n, ncol = length(vars))
  marca <- en(set$values %||% mr_equivalent_values(d, vars, set$value))
  vacio <- is.na(txt)
  nsnc <- en(mr_equivalentes(d, vars, set$nsnc))
  np <- en(mr_equivalentes(d, vars, set$np))
  alguna <- rowSums(marca) > 0
  fuera <- rowSums(!(vacio | np)) == 0                        # sin ningún dato: no se le preguntó (o no consta nada)
  dudoso <- rowSums(vacio | nsnc) > 0                         # algo se quedó sin contestar
  list(marca = marca, vacio = vacio, nsnc = nsnc, np = np, alguna = alguna, fuera = fuera,
       ninguno = !alguna & !fuera & !dudoso, sin_contestar = !alguna & !fuera & dudoso)
}

# Cuántos casos hay de cada clase (para la vista previa): suman todos los del fichero
mr_reparto <- function(d, set) {
  z <- mr_celdas(d, set)
  c(alguna = sum(z$alguna), ninguno = sum(z$ninguno), sin_contestar = sum(z$sin_contestar), fuera = sum(z$fuera))
}

# Casos que cuentan en un conjunto (los que tienen dato en alguna de sus opciones)
mr_validos <- function(m) rowSums(!is.na(as.matrix(m))) > 0

# Para ordenar: las opciones añadidas («Ninguno», «NS/NC») van con las residuales, al final
mr_nombres_orden <- function(nombres, extras) ifelse(nombres %in% extras, "Otros", nombres)

# La explicación que acompaña a un resultado con un conjunto que lleva estas opciones
mr_nota <- function(set) {
  paste0("",
    if (identical(set$base, "opcion")) t_(" Cada % es sobre quienes contestan esa pregunta, así que la base cambia de una opción a otra."),
    if (isTRUE(set$ninguno)) t_(" «Ninguno»: contestan todo y no marcan ninguna opción."),
    if (isTRUE(set$fila_nsnc)) t_(" «NS/NC»: no marcan ninguna y dejan algo sin contestar."))
}

# Mantiene los conjuntos al cambiar nombres o eliminar variables.
mr_rename_var <- function(d, from, to) {
  sets <- mrsets(d)
  for (k in names(sets)) sets[[k]]$vars[sets[[k]]$vars == from] <- to
  attr(d, "mrsets") <- if (length(sets)) sets
  d
}

mr_drop_vars <- function(d, vars) {
  sets <- mrsets(d)
  for (k in names(sets)) {
    sets[[k]]$vars <- setdiff(sets[[k]]$vars, vars)
    min_v <- if (sets[[k]]$type == "texto") 1 else 2
    if (length(sets[[k]]$vars) < min_v) sets[[k]] <- NULL
  }
  attr(d, "mrsets") <- if (length(sets)) sets
  d
}

# Tabla de incidencias (0/1): una columna por opción, una fila por caso.
# Los casos sin ninguna respuesta válida en el conjunto quedan como NA en todas. Con set$base = "opcion"
# también quedan como NA las celdas de quien no contesta esa pregunta: no cuentan en la base de esa opción.
# attr(, "extras"): los nombres de las opciones añadidas («Ninguno», «NS/NC»).
mr_incidences <- function(d, set) {
  vars <- set$vars
  z <- NULL
  if (set$type == "dicotomias") {
    z <- mr_celdas(d, set)
    m <- matrix(as.integer(z$marca), nrow = nrow(d))
    colnames(m) <- mr_option_names(d, vars)
    if (identical(set$base, "opcion")) m[z$vacio | z$nsnc | z$np] <- NA
    m[z$fuera, ] <- NA
  } else if (set$type == "categorias") {
    vals <- lapply(vars, function(v) as.character(d[[v]]))
    opts <- unique(unlist(lapply(vars, function(v) if (is.factor(d[[v]])) levels(d[[v]]) else sort(unique(stats::na.omit(as.character(d[[v]])))))))
    m <- vapply(opts, function(o) as.integer(Reduce(`|`, lapply(vals, function(x) !is.na(x) & x == o))), integer(nrow(d)))
    m <- matrix(m, nrow = nrow(d)); colnames(m) <- opts
    all_na <- Reduce(`&`, lapply(vals, is.na))
    m[all_na, ] <- NA
  } else {
    x <- as.character(d[[vars[1]]])
    parts <- lapply(strsplit(ifelse(is.na(x), "", x), set$sep %||% ";", fixed = TRUE), function(p) unique(trimws(p[nzchar(trimws(p))])))
    opts <- sort(unique(unlist(parts)))
    m <- t(vapply(parts, function(p) as.integer(opts %in% p), integer(length(opts))))
    if (length(opts) == 1) m <- t(m)
    colnames(m) <- opts
    m[is.na(x), ] <- NA
  }
  m <- mr_apply_merge(as.data.frame(m, check.names = FALSE), set$merge)
  extras <- character()
  if (!is.null(z)) {
    anadir <- function(m, nombre, alternativa, valor) {
      if (nombre %in% names(m)) nombre <- alternativa
      valor[z$fuera] <- NA
      m[[nombre]] <- valor
      extras <<- c(extras, nombre)
      m
    }
    if (isTRUE(set$ninguno)) {
      v <- as.integer(z$ninguno)
      if (identical(set$base, "opcion")) v[z$sin_contestar] <- NA      # no se sabe si es «ninguno»
      m <- anadir(m, t_("Ninguno"), t_("Ninguna de las anteriores"), v)
    }
    if (isTRUE(set$fila_nsnc)) m <- anadir(m, t_("NS/NC"), t_("NS/NC (sin contestar)"), as.integer(z$sin_contestar))
  }
  mr_apply_edit(m, set, extras)
}

#' Tabla 0/1 de un conjunto de respuesta múltiple, como la calcula caring2.
#'
#' Una columna por opción y una fila por caso (NA si el caso no contestó a ninguna).
#' La usa el script de R que genera caring2.
#' @param datos data.frame leído con read_any()
#' @param tipo "dicotomias", "categorias" o "texto"
#' @param variables variables del conjunto
#' @param valor en las dicotomías, el valor o los valores que cuentan como marcado
#' @param sep en las de texto, el separador de las opciones
#' @param ninguno en las dicotomías, añadir la opción «Ninguno»
#' @param fila_nsnc en las dicotomías, añadir la opción «NS/NC»
#' @param base "conjunto" o "opcion" (cada opción sobre quienes contestan su pregunta)
#' @param nsnc valores que significan NS/NC
#' @param np valores que significan «No procede»
#' @export
conjunto_respuesta_multiple <- function(datos, tipo, variables, valor = NULL, sep = ";", ninguno = FALSE,
                                        fila_nsnc = FALSE, base = "conjunto", nsnc = NULL, np = NULL) {
  mr_incidences(datos, list(type = tipo, vars = variables, value = valor, sep = sep, ninguno = ninguno,
                            fila_nsnc = fila_nsnc, base = base, nsnc = nsnc, np = np))
}

# Opciones juntadas ------------------------------------------------------------------------------
# set$merge: lista de list(name, from). Cada grupo sustituye a las opciones de `from` por
# una sola, `name`, que vale 1 si el caso marcó cualquiera de ellas. Va en el sitio de
# la primera que junta. `name` puede ser el de una de ellas o uno nuevo, y con una sola
# opción en `from` sirve para cambiarle el nombre. Las que ya no existen se ignoran.
mr_apply_merge <- function(m, merge) {
  for (g in merge %||% list()) {
    src <- intersect(unlist(g$from), names(m))
    if (!length(src)) next
    nueva <- do.call(pmax, c(unname(as.list(m[src])), na.rm = TRUE))
    # ninguna marcada y alguna sin contestar: no se sabe (solo pasa con la base por pregunta)
    nueva[which(nueva == 0 & rowSums(is.na(m[src])) > 0)] <- NA
    pos <- min(match(src, names(m)))
    resto <- m[setdiff(names(m), src)]
    antes <- seq_len(pos - 1)
    m <- cbind(resto[antes], stats::setNames(data.frame(nueva), g$name), resto[setdiff(seq_along(resto), antes)])
  }
  m
}

# El conjunto tal como sale de las variables: sin juntar opciones, ni cambiar nombres ni orden.
mr_raw_set <- function(set) { set[c("merge", "relabel", "order", "ninguno", "fila_nsnc")] <- NULL; set }

# Opciones de un conjunto antes de juntar nada
mr_raw_options <- function(d, set) names(mr_incidences(d, mr_raw_set(set)))

# Comprueba y normaliza las uniones de un conjunto (lo usa el paso mrset_merge).
mr_merge_check <- function(d, set, merge) {
  opts <- mr_raw_options(d, set)
  out <- list()
  usadas <- character()
  for (g in merge %||% list()) {
    from <- unique(as.character(unlist(g$from)))
    if (!length(from)) next
    nm <- trimws(g$name %||% "")
    if (!nzchar(nm)) nm <- from[1]
    falta <- setdiff(from, opts)
    if (length(falta)) stop(t_("El conjunto «%s» no tiene la opción «%s».", set$name, falta[1]))
    rep <- intersect(from, usadas)
    if (length(rep)) stop(t_("La opción «%s» está en dos grupos.", rep[1]))
    usadas <- c(usadas, from)
    out[[length(out) + 1]] <- list(name = nm, from = from)
  }
  nombres <- vapply(out, `[[`, "", "name")
  if (anyDuplicated(nombres)) stop(t_("Dos opciones nuevas se llaman igual: «%s».", nombres[duplicated(nombres)][1]))
  # Un grupo no puede llamarse como una opción que junta otro grupo: al aplicarlos en
  # orden, el segundo cogería la opción nueva del primero en vez de la original.
  for (g in out) {
    if (g$name %in% usadas && !g$name %in% g$from) {
      stop(t_("La opción nueva «%s» se llama como una de las que junta otro grupo: ponle otro nombre.", g$name))
    }
  }
  choca <- intersect(nombres, setdiff(opts, usadas))
  if (length(choca)) stop(t_("Ya hay una opción «%s» que no estás juntando: ponle otro nombre o júntala también.", choca[1]))
  out
}

mr_set_merge <- function(d, s) {
  sets <- mrsets(d)
  if (is.null(sets[[s$name]])) stop(t_("No existe el conjunto «%s».", s$name))
  m <- mr_merge_check(d, sets[[s$name]], s$merge)
  sets[[s$name]]$merge <- if (length(m)) m
  attr(d, "mrsets") <- sets
  d
}

# Sugerencias: grupos de variables con el mismo prefijo y las mismas categorías.
mr_suggest <- function(d) {
  usadas <- unlist(lapply(mrsets(d), `[[`, "vars"))
  cand <- setdiff(names(d)[vapply(d, function(x) is.factor(x) || is.numeric(x), logical(1))], usadas)
  pref <- sub("([_.]?[0-9]+|_[[:alpha:]][[:alnum:]]*)$", "", cand)
  pref[pref == cand] <- NA
  out <- list()
  for (p in unique(stats::na.omit(pref))) {
    vs <- cand[!is.na(pref) & pref == p]
    if (length(vs) < 2) next
    niveles <- lapply(vs, function(v) {
      x <- d[[v]]
      if (is.factor(x)) levels(x) else sort(unique(stats::na.omit(x)))
    })
    if (!all(vapply(niveles, identical, logical(1), niveles[[1]]))) next
    lv <- as.character(niveles[[1]])
    if (length(lv) == 2) {
      out[[length(out) + 1]] <- compact(list(name = make.names(p), type = "dicotomias", vars = vs, value = mr_valor_marcado(lv)))
    } else if (length(lv) > 2 && length(lv) <= 60 && all(vapply(vs, function(v) is.factor(d[[v]]), logical(1)))) {
      out[[length(out) + 1]] <- list(name = make.names(p), type = "categorias", vars = vs)
    }
  }
  out
}

# Editar etiquetas y orden ------------------------------------------------------------------------
# Se aplica después de juntar opciones. En el conjunto (attr "mrsets") queda:
#   set$label    etiqueta general del conjunto (la pregunta)
#   set$relabel  lista nombrada: opción (tal como queda tras juntar) → etiqueta nueva
#   set$order    las opciones, con sus etiquetas nuevas, en el orden en que se quieren ver
# Lo que ya no existe (porque se cambió lo juntado) se ignora, y una etiqueta que chocaría con
# la de otra opción no se aplica, para que un cambio posterior no rompa el análisis.

# Opciones del conjunto una vez juntadas, antes de cambiarles el nombre y el orden.
mr_edit_options <- function(d, set) {
  set$relabel <- NULL; set$order <- NULL
  names(mr_incidences(d, set))
}

mr_apply_edit <- function(m, set, extras = character()) {
  es_extra <- names(m) %in% extras
  rl <- unlist(set$relabel)
  if (length(rl)) {
    for (k in names(rl)) {
      i <- match(k, names(m)); nuevo <- trimws(as.character(rl[[k]]))
      if (is.na(i) || !nzchar(nuevo) || identical(nuevo, k)) next
      if (nuevo %in% names(m)) next                    # chocaría con otra opción: no se aplica
      names(m)[i] <- nuevo
    }
  }
  extras <- names(m)[es_extra]                              # con su nombre nuevo, si lo tienen
  ord <- intersect(as.character(unlist(set$order)), names(m))
  if (length(ord)) m <- m[c(ord, setdiff(names(m), ord))]
  if (length(extras)) attr(m, "extras") <- extras
  m
}

# Comprueba y normaliza una edición (la usa el paso mrset_edit). Devuelve label, relabel y order.
mr_edit_check <- function(d, set, s) {
  opts <- mr_edit_options(d, set)
  rl <- unlist(s$relabel)
  nuevo <- character()
  for (k in names(rl)) {
    if (!k %in% opts) next                    # ya no existe (se cambió lo juntado): se ignora
    n <- trimws(as.character(rl[[k]]))
    if (nzchar(n) && !identical(n, k)) nuevo[k] <- n
  }
  final <- opts; final[match(names(nuevo), opts)] <- unname(nuevo)
  if (anyDuplicated(final)) stop(t_("Dos opciones se llamarían igual: «%s». Ponles nombres distintos.", final[duplicated(final)][1]))
  ord <- unique(intersect(as.character(unlist(s$order)), final))
  if (identical(c(ord, setdiff(final, ord)), final)) ord <- character()       # el orden de siempre
  list(label = if (!is.null(s$label)) trimws(as.character(s$label)), relabel = as.list(nuevo), order = as.list(ord))
}

# Aplica una edición a un conjunto de los datos (lo usa apply_step).
mr_set_edit <- function(d, s) {
  sets <- mrsets(d)
  set <- sets[[s$name]]
  if (is.null(set)) stop(t_("No existe el conjunto «%s».", s$name))
  e <- mr_edit_check(d, set, s)
  if (!is.null(e$label)) set$label <- e$label
  set$relabel <- if (length(e$relabel)) e$relabel
  set$order <- if (length(e$order)) e$order
  sets[[s$name]] <- set
  attr(d, "mrsets") <- sets
  d
}

# Frecuencias de un conjunto: % de casos y % de respuestas. `base`: los casos sobre los que se calcula cada
# opción. «Ninguno» y «NS/NC» no son respuestas: no entran en el % de respuestas.
mr_freq <-function(d, set, w = rep(1, nrow(d))) {
  m <- mr_incidences(d, set)
  extras <- attr(m, "extras")
  ok <- mr_validos(m)
  opciones <- names(m)
  x <- as.matrix(m)[ok, , drop = FALSE]; ww <- w[ok]
  n <- colSums(x * ww, na.rm = TRUE)
  base <- colSums((!is.na(x)) * ww)
  es_resp <- !opciones %in% extras
  resp <- sum(n[es_resp])
  data.frame(opcion = opciones, n = n, pct_casos = n / base, pct_resp = ifelse(es_resp, n / resp, NA_real_), base = base,
             stringsAsFactors = FALSE, check.names = FALSE) |>
    structure(casos = sum(ww), respuestas = resp, sin_respuesta = sum(w[!ok]), extras = extras)
}
