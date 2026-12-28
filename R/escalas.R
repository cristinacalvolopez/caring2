# Escalas e índices ---------------------------------------------------------------------------------
# Funciones solo de base: su definición se copia tal cual en el script de R del proyecto (ver step_code()),
# así que no usan t_() ni otras funciones de caring2.

# TRUE en las categorías que no son una respuesta de la escala (NS/NC, No sabe, No contesta, No procede…):
# en un índice cuentan como perdidas y, al invertir una escala, se quedan al final.
no_respuesta <- function(l) {
  l <- chartr("áéíóúüñ", "aeiouun", tolower(trimws(as.character(l))))
  grepl(paste0("^(n\\.? ?[sc]\\.?|n\\.?s\\.? ?/ ?n\\.?c\\.?|n\\.? ?p\\.?)($|[^a-z])",
               "|^no (sabe|contesta|responde|recuerda)|^no (lo )?se($| ?[/(,])|^sin respuesta|^rechaza",
               "|^no[ _]procede|^no (se )?aplica|filtrad"), l)
}

# Una variable como ítem de una escala: las categóricas, por su posición entre las categorías que son
# respuesta (1, 2, 3…; las de no respuesta quedan como NA); las numéricas, su valor. `rango`: el de la escala
# (de 1 al número de categorías, o el mínimo y el máximo observados).
puntuar_item <- function(x) {
  if (is.factor(x)) {
    niv <- levels(x)[!no_respuesta(levels(x))]
    return(list(valor = match(as.character(x), niv), rango = c(1, length(niv))))
  }
  p <- as.numeric(x)
  list(valor = p, rango = if (any(is.finite(p))) range(p, na.rm = TRUE) else c(NA_real_, NA_real_))
}

# Matriz de los ítems de un índice. `invertidos`: ítems a los que se da la vuelta (mín + máx − valor);
# `igualar`: lleva cada ítem a la escala de 0 a 1 antes de combinarlos (para ítems con rangos distintos).
escala_items <- function(datos, vars, invertidos = character(), igualar = FALSE) {
  m <- vapply(vars, function(v) {
    it <- puntuar_item(datos[[v]])
    p <- it$valor; r <- it$rango
    if (v %in% invertidos && all(is.finite(r))) p <- sum(r) - p
    if (igualar && all(is.finite(r)) && r[2] > r[1]) p <- (p - r[1]) / (r[2] - r[1])
    as.numeric(p)
  }, numeric(nrow(datos)))
  matrix(m, nrow = nrow(datos), dimnames = list(NULL, vars))
}

# Matriz de ítems para contar respuestas: 1 si el caso dio una de las respuestas de `marcar` («Sí»), 0 si dio otra,
# NA si no contestó (o NS/NC). En los `invertidos` cuenta lo contrario: 1 si NO dio esa respuesta.
contar_items <- function(datos, vars, marcar, invertidos = character()) {
  m <- vapply(vars, function(v) {
    s <- as.character(datos[[v]])
    if (is.factor(datos[[v]])) s[no_respuesta(s)] <- NA
    r <- as.numeric(s %in% as.character(marcar)); r[is.na(s)] <- NA
    if (v %in% invertidos) r <- 1 - r
    r
  }, numeric(nrow(datos)))
  matrix(m, nrow = nrow(datos), dimnames = list(NULL, vars))
}

# El índice a partir de la matriz de ítems: media, suma (prorrateada si falta algún ítem), cuenta (la suma de
# lo contestado, con la matriz de contar_items), de 0 a 100 (la media de los ítems llevados de 0 a 1, por 100)
# o tipificado (media 0 y desviación 1). Sin al menos `minimo` ítems respondidos, NA.
indice_escala <- function(items, metodo = "mean", minimo = ceiling(ncol(items) / 2)) {
  validos <- rowSums(!is.na(items))
  if (metodo == "count") {
    cuenta <- rowSums(items, na.rm = TRUE)
    cuenta[validos < minimo | validos == 0] <- NA
    return(cuenta)
  }
  media <- rowMeans(items, na.rm = TRUE)
  media[validos < minimo | validos == 0] <- NA
  if (metodo == "sum") return(media * ncol(items))
  if (metodo == "pomp") return(100 * media)
  if (metodo == "z") return((media - mean(media, na.rm = TRUE)) / stats::sd(media, na.rm = TRUE))
  media
}

# Cambiar el tipo -------------------------------------------------------------------------------------------
# Categórica → numérica: si las etiquetas son números, esos números; si no, los códigos originales del archivo
# (SPSS, Stata: «NS/NC» = 99 sigue siendo 99); y si no hay códigos, la posición (1, 2, 3…).
a_numero <- function(x) {
  if (!is.factor(x)) return(suppressWarnings(as.numeric(x)))
  n <- suppressWarnings(as.numeric(as.character(x)))
  if (all(is.na(n) == is.na(x))) return(n)
  codigos <- attr(x, "codes", exact = TRUE)
  if (length(codigos)) {
    n <- suppressWarnings(as.numeric(codigos[as.character(x)]))
    if (all(is.na(n) == is.na(x))) { attr(n, "codes") <- codigos; return(n) }
  }
  as.numeric(x)
}

# Numérica (o texto) → categórica: una categoría por valor, con la etiqueta de valor si la tiene (1 → «Izquierda»)
a_categoria <- function(x, ordenada = FALSE) {
  codigos <- attr(x, "codes", exact = TRUE)
  if (is.factor(x)) {
    out <- factor(as.character(x), levels = levels(x), ordered = ordenada)
  } else {
    niveles <- sort(unique(x[!is.na(x)]))
    etiquetas <- as.character(niveles)
    if (length(codigos) && is.numeric(x)) {
      m <- match(niveles, suppressWarnings(as.numeric(codigos)))
      etiquetas[!is.na(m)] <- names(codigos)[m[!is.na(m)]]
      codigos <- stats::setNames(as.character(niveles), etiquetas)
    }
    out <- factor(x, levels = niveles, labels = etiquetas, ordered = ordenada)
  }
  if (length(codigos)) attr(out, "codes") <- codigos
  out
}
