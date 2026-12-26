# ------------------------------------------------------------------------------
# Copiado de sortCIS 0.5.1 (Modesto Escobar), R/groupGenerations.R, sin cambios. En caring2 se distribuye con licencia
# CC BY-SA 4.0, con permiso de su autor.
# Va dentro de caring2 para no depender de tener instalado el paquete.
# Si se cambia en sortCIS, hay que volver a copiarlo.
# ------------------------------------------------------------------------------

#' Group the small older generations
#'
#' @description
#' Merges the oldest generations that do not reach a minimum share of the
#' sample into the first one that does, which keeps its code and is renamed,
#' for example, "Postguerra y anteriores". Later generations are not touched,
#' even if they are small.
#'
#' To stack several studies, stack them first and group afterwards: this way
#' the resulting category means the same in all of them.
#'
#' @param data `data.frame` returned by [cisConvert()], with the column
#'   `generacion` (or its label, with `labels = TRUE`), as a factor or
#'   labelled.
#' @param min Minimum share, between 0 and 1. Unweighted, without missing
#'   values.
#'
#' @return The same `data.frame` with the old generations grouped. If there are
#'   no cases before the first one that reaches the minimum, only those empty
#'   categories are dropped. If the oldest one already reaches it, or none
#'   does, it does not change.
#'
#' @examples
#' \dontrun{
#' a <- cisConvert("datos/sav/3528.sav", write = FALSE)
#' b <- cisConvert("datos/sav/3557.sav", write = FALSE)
#' both <- groupGenerations(rbind(a, b))
#' }
#'
#' @export
groupGenerations <- function(data, min = 0.03) {
  if (!is.numeric(min) || length(min) != 1 || is.na(min) ||
      min < 0 || min > 1)
    stop("'min' must be a number between 0 and 1.")
  v <- intersect(c("generacion", .CIS_SCHEMA$generacion$lab), names(data))
  if (!length(v)) stop("Column 'generacion' not found.")
  v <- v[1]
  x <- data[[v]]
  gen <- names(.CIS_SCHEMA$generacion$val)
  if (is.factor(x)) {
    i <- match(as.character(x), gen)
  } else {
    i <- match(as.numeric(x), .CIS_SCHEMA$generacion$val)
  }
  n <- tabulate(i, length(gen))
  if (!sum(n)) return(data)
  k <- which(n / sum(n) >= min & n > 0)[1]
  if (is.na(k) || k == 1) return(data)
  before <- seq_len(k - 1)
  # Without older cases there is nothing to merge: only the empty levels are
  # dropped, and the first generation keeps its name
  older <- sum(n[before]) > 0
  new <- if (older) paste(gen[k], "y anteriores") else gen[k]
  if (is.factor(x)) {
    y <- if (older) x else
         factor(x, levels = setdiff(levels(x), gen[before]), ordered = is.ordered(x))
    if (older) levels(y)[levels(y) %in% gen[c(before, k)]] <- new
  } else {
    val <- .CIS_SCHEMA$generacion$val
    y <- as.numeric(x)
    y[i %in% before] <- val[[k]]
    et <- val[-before]
    names(et)[1] <- new
    y <- labelled(y, labels = et)
  }
  attr(y, "label") <- attr(x, "label", exact = TRUE)
  attr(y, "missingLevels") <- attr(x, "missingLevels", exact = TRUE)
  data[[v]] <- y
  data
}
