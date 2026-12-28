# Propuesta de nombre y etiqueta a partir de lo que comparten las variables elegidas -------------------------
# Las variables de una batería suelen compartir el principio del nombre (p12_1, p12_2… → p12;
# confianza_gobierno, confianza_jueces… → confianza) y de la etiqueta («Confianza en: el Gobierno»,
# «Confianza en: los jueces»… → «Confianza»). Se usa en índices, conjuntos de respuesta múltiple y grupos.

# Las primeras piezas que comparten todos (lista de vectores de piezas); con al_final, las últimas
piezas_comunes <- function(trozos, al_final = FALSE) {
  if (al_final) trozos <- lapply(trozos, rev)
  n <- min(lengths(trozos)); k <- 0
  while (k < n && length(unique(tolower(vapply(trozos, `[`, "", k + 1)))) == 1) k <- k + 1   # «Satisfecho» = «satisfecho»
  out <- trozos[[1]][seq_len(k)]
  if (al_final) rev(out) else out
}

prefijo_letras <- function(x) {
  n <- min(nchar(x)); k <- 0
  while (k < n && length(unique(substr(x, 1, k + 1))) == 1) k <- k + 1
  substr(x[1], 1, k)
}

nombre_comun <- function(vars) {
  vars <- unique(vars[nzchar(vars)])
  if (length(vars) < 2) return(if (length(vars)) vars else "")
  tr <- strsplit(vars, "[_.]+")
  base <- paste(piezas_comunes(tr), collapse = "_")
  if (!nzchar(base)) {                            # p12a, p12b → p12; v10, v11 → no (v1 partiría un número)
    base <- prefijo_letras(vars); k <- nchar(base)
    if (grepl("[0-9]$", base) && any(grepl("^[0-9]", substring(vars, k + 1)))) base <- sub("[0-9]+$", "", base)
    base <- sub("[_.]+$", "", base)
  }
  if (nchar(base) < 3) base <- paste(piezas_comunes(tr, al_final = TRUE), collapse = "_")
  base <- gsub("[^[:alnum:]_.]", "", base)
  if (nchar(base) < 2 || !grepl("^[[:alpha:]]", base)) "" else base
}

etiqueta_comun <- function(etiquetas) {
  et <- unique(trimws(etiquetas[nzchar(trimws(etiquetas))]))
  if (length(et) < 2) return(if (length(et)) et else "")
  palabras <- lapply(et, function(x) strsplit(x, "\\s+")[[1]])
  limpiar <- function(p) {
    vacias <- c("en", "el", "la", "los", "las", "de", "del", "al", "a", "y", "o", "e", "u", "con", "por", "para", "sobre", "un", "una",
                "in", "the", "of", "and", "or", "to", "on", "for", "with", "about", "a", "an")
    x <- paste(p, collapse = " ")
    repeat {
      y <- sub("[[:space:]:;,.¿?¡!«“—–/(\\[-]+$", "", x)                 # signos del final (:, -, «(», …), no los de cierre
      if (lengths(regmatches(y, gregexpr("(", y, fixed = TRUE))) > lengths(regmatches(y, gregexpr(")", y, fixed = TRUE))))
        y <- sub("\\s*\\([^()]*$", "", y)                                  # paréntesis que se queda abierto
      y <- sub(paste0("\\s+(", paste(vacias, collapse = "|"), ")$"), "", y, ignore.case = TRUE)
      if (identical(y, x)) break
      x <- y
    }
    x <- sub("^[[:space:][:punct:]¿¡«»“”—–]+", "", x)
    x <- sub("^[[:alnum:]]{1,4}[.)]\\s+", "", x)                      # numeración de la pregunta: «P12. »
    if (nchar(x) < 3) "" else paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
  }
  x <- limpiar(piezas_comunes(palabras))
  if (!nzchar(x)) x <- limpiar(piezas_comunes(palabras, al_final = TRUE))
  x
}

# Nombre que no choque con los que ya hay (añade _2, _3…)
nombre_libre <- function(base, usados) {
  if (!nzchar(base) || !base %in% usados) return(base)
  i <- 2
  while (paste0(base, "_", i) %in% usados) i <- i + 1
  paste0(base, "_", i)
}

propuesta_nombre_etiqueta <- function(d, vars, usados = names(d)) {
  vars <- unique(vars)
  sets <- mrsets(d)
  et <- vapply(vars, function(v) if (v %in% names(d)) var_label(d, v) else sets[[v]]$label %||% v, "", USE.NAMES = FALSE)
  et <- et[et != vars]                            # sin etiqueta, var_label devuelve el nombre: no aporta
  list(name = nombre_libre(nombre_comun(vars), usados), label = etiqueta_comun(et))
}

# En el servidor: al cambiar las variables elegidas, rellena el nombre y la etiqueta con la propuesta, salvo que la
# persona ya haya escrito otra cosa (solo se sustituye un campo vacío o con la propuesta anterior).
# Devuelve una función para la ventana que se abre con variables ya puestas: da la propuesta inicial y la recuerda.
proponer_al_elegir <- function(input, session, vars_id, name_id = NULL, label_id = NULL, propuesta) {
  ultima <- new.env(); ultima$name <- ""; ultima$label <- ""
  calcula <- function(vs) if (length(vs) >= 2) propuesta(vs) else list(name = "", label = "")
  libre <- function(id, k) { v <- trimws(input[[id]] %||% ""); !nzchar(v) || identical(v, ultima[[k]]) }
  observeEvent(input[[vars_id]], {
    p <- calcula(input[[vars_id]])
    if (!is.null(name_id) && libre(name_id, "name")) { updateTextInput(session, name_id, value = p$name); ultima$name <- p$name }
    if (!is.null(label_id) && libre(label_id, "label")) { updateTextInput(session, label_id, value = p$label); ultima$label <- p$label }
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  function(vs) { p <- calcula(vs); ultima$name <- p$name; ultima$label <- p$label; p }
}
