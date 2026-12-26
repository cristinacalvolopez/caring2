# ------------------------------------------------------------------------------
# Copiado de sortCIS 0.5.1 (Modesto Escobar), R/cisConvertSociodem.R, sin cambios. En caring2 se distribuye con licencia
# CC BY-SA 4.0, con permiso de su autor.
# Va dentro de caring2 para no depender de tener instalado el paquete.
# Si se cambia en sortCIS, hay que volver a copiarlo.
# ------------------------------------------------------------------------------

# ---------------------------------------------------------------------
# cisConvert(): marital status, occupation and household income.
# ---------------------------------------------------------------------

# Widowed, separated and divorced go together; the original variable has
# them apart.
.CIS_RULES_MARITAL <- c("^casad" = 1, "^solter" = 2,
                    "^viud|^separad|^divorciad" = 3)
.cis_rec_marital <- function(x) .cis_by_label(x, .CIS_RULES_MARITAL)

# The occupation sometimes comes at three digits and grouped. The grouped
# one is preferred.
.cis_detect_job <- function(d, patron) {
  hit <- names(d)[grepl(patron, .cis_norm(vapply(d, .cis_label, character(1))))]
  if (!length(hit)) return(NA_character_)
  k <- vapply(hit, function(v) length(attr(d[[v]], "labels")), integer(1))
  hit[order(k == 0, k > 20, nchar(hit))][1]
}

# 'ingresos' and 'ocupacion' keep the categories of the study: returns the
# value labels that are an answer.
.cis_categories <- function(x) {
  lv <- attr(x, "labels")
  if (is.null(lv)) return(setNames(numeric(0), character(0)))
  et <- .cis_norm(names(lv))
  quita <- grepl(.CIS_MISSING, et) | grepl(.CIS_NOT_APPLICABLE, et) |
    grepl("inclasificable|no clasificable", et)
  val <- setNames(as.numeric(lv), trimws(names(lv)))[!quita]
  names(val) <- gsub("&euro;|\u00e2.\u00ac|\u00e2\u201a\u00ac", "\u20ac",
                     names(val))
  val[order(val)]
}

.cis_rec_income <- function(x) {
  val <- .cis_categories(x)
  v <- as.numeric(zap_missing(x))
  v[!v %in% val] <- NA
  list(x = v, val = val)
}

# The categories of the study plus "No trabajan": whoever does not work
# and has no occupation because it was not asked. Where the study records
# the last job, it is kept. N.S. and N.C. are missing.
.CIS_NOT_WORKING <- 9999

.cis_rec_job <- function(x, laboral = NULL) {
  val <- .cis_categories(x)
  v <- as.numeric(zap_missing(x))
  et <- .cis_values(x)
  txt <- if (is.null(et)) rep(NA_character_, length(v)) else
         unname(et[as.character(v)])
  out <- ifelse(v %in% val, v, NA_real_)
  el <- if (is.null(laboral)) NULL else .cis_values(laboral)
  if (!is.null(el)) {
    t <- unname(el[as.character(as.numeric(zap_missing(laboral)))])
    no_trabaja <- !is.na(t) & !grepl("^trabaja", t) & !grepl(.CIS_MISSING, t)
    sin_preguntar <- is.na(v) | grepl(.CIS_NOT_APPLICABLE, txt)
    out[no_trabaja & sin_preguntar] <- .CIS_NOT_WORKING
  }
  list(x = out, val = c(val, `No trabajan` = .CIS_NOT_WORKING))
}
