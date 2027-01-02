# ------------------------------------------------------------------------------
# Copiado de sortCIS 0.6.0 (Modesto Escobar), R/recodeParties.R, sin cambios. En caring2 se distribuye con licencia
# CC BY-SA 4.0, con permiso de su autor. La tabla de partidos, inst/extdata/partidos.tsv, también es la de sortCIS.
# Va dentro de caring2 para no depender de tener instalado el paquete.
# Si se cambia en sortCIS, hay que volver a copiarlo.
# ------------------------------------------------------------------------------

# ---------------------------------------------------------------------
# recodeParties(): variables whose categories are political parties. The
# English counterpart of recodifica_partidos(), self-contained like the
# rest of the cisConvert() code so that it can be moved to netCoin. It
# needs the equivalence table inst/extdata/partidos.tsv, whose column
# names and contents are not translated.
# ---------------------------------------------------------------------

# Family codes. Fixed here, and not taken from what each study has, so that
# two converted files stack. What is not a party carries its name between
# parentheses in the table and the CIS codes, which do not clash with those
# of the parties; "(No procede)" has no code: it goes to NA.
.CIS_FAMILIES <- c(
  "PSOE" = 1, "AP-PP" = 2, "VOX" = 3, "Podemos" = 4, "IU-PCE" = 5,
  "Sumar/Frente Amplio" = 6, "Ciudadanos" = 7, "UCD-CDS" = 8,
  "Nacionalistas derecha" = 9, "Nacionalistas izquierda" = 10,
  "Regionalistas derecha" = 11, "Regionalistas izquierda" = 12,
  "Provinciales" = 13, "Otros derecha" = 14, "Otros izquierda" = 15,
  "Inclasificables" = 16,
  "(En blanco)" = 8996, "(Voto nulo)" = 9977,
  "(No vota / abstenci\u00f3n)" = 9997, "(NS/NC)" = 9998)

# A value label, ready to be compared. Unlike .cis_norm(), it keeps what is
# between parentheses, which here tells parties apart.
.cis_party_key <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- chartr(paste0("\u00e1\u00e0\u00e4\u00e2\u00e9\u00e8\u00eb\u00ea",
                     "\u00ed\u00ec\u00ef\u00ee\u00f3\u00f2\u00f6\u00f4",
                     "\u00fa\u00f9\u00fc\u00fb\u00f1\u00e7",
                     "\u00c1\u00c0\u00c4\u00c2\u00c9\u00c8\u00cb\u00ca",
                     "\u00cd\u00cc\u00cf\u00ce\u00d3\u00d2\u00d6\u00d4",
                     "\u00da\u00d9\u00dc\u00db\u00d1\u00c7"),
              paste0("aaaaeeeeiiiioooouuuunc", "AAAAEEEEIIIIOOOOUUUUNC"), x)
  x <- tolower(x)
  x <- gsub("[^a-z0-9+()]+", " ", x)
  x <- gsub("[()]", " ", x)
  trimws(gsub(" +", " ", x))
}

.cis_read_parties <- function(table = NULL) {
  if (is.null(table))
    table <- system.file("extdata", "partidos.tsv",
                         package = utils::packageName())
  if (!nzchar(table) || !file.exists(table))
    stop("Table of parties not found: ", table)
  t <- utils::read.delim(table, quote = "", colClasses = "character",
                         na.strings = character(0), check.names = FALSE,
                         fileEncoding = "UTF-8-BOM")
  absent <- setdiff(c("categoria", "familia", "id", "partido"), names(t))
  if (length(absent))
    stop("Columns missing in the table of parties: ",
         paste(absent, collapse = ", "))
  num <- function(cc, otherwise) {
    v <- if (cc %in% names(t)) suppressWarnings(as.numeric(t[[cc]])) else NA
    v <- rep_len(v, nrow(t))
    v[is.na(v)] <- otherwise
    v
  }
  t$codigo_min <- num("codigo_min", -Inf)
  t$codigo_max <- num("codigo_max", Inf)
  t$key <- .cis_party_key(t$categoria)
  t
}

# Row of the table for each label, or NA. 'codes' only counts for the labels
# with two meanings ("NC": Nueva Canarias with a low code, No contesta from
# 90 on). If a whole label is not found, it is tried without the remarks in
# parentheses.
.cis_match_parties <- function(labels, codes, tab) {
  find <- function(key, code) {
    i <- which(tab$key == key)
    if (!length(i)) return(NA_integer_)
    # without a numeric code (the .a, .b of Stata) the first row is taken
    j <- if (is.na(code)) i else
      i[code >= tab$codigo_min[i] & code <= tab$codigo_max[i]]
    if (length(j)) j[1] else i[1]
  }
  vapply(seq_along(labels), function(k) {
    f <- find(.cis_party_key(labels[k]), codes[k])
    if (is.na(f)) {
      short <- .cis_party_key(gsub("\\([^)]*\\)", " ", labels[k]))
      if (nzchar(short)) f <- find(short, codes[k])
    }
    f
  }, integer(1))
}

# Codes and value labels of a variable, labelled (haven) or factor. A factor
# keeps no original code: "NC" is taken as Nueva Canarias except in the
# studies before 2000.
.cis_party_variable <- function(x, year) {
  if (is.factor(x)) {
    lab <- levels(x)
    original <- rep(0, length(lab))
    if (!is.na(year) && year < 2000) original[lab == "NC"] <- 99
    return(list(value = as.integer(x), code = seq_along(lab), label = lab,
                original = original))
  }
  lv <- attr(x, "labels")
  if (is.null(lv) || !is.numeric(x)) return(NULL)
  # In a .dta the missing values may come as .a, .b...: they are told apart
  # by the letter, which as.numeric() loses
  key <- function(z) {
    z <- unclass(z)
    ifelse(is.na(z), paste0("NA_", haven::na_tag(as.numeric(z))),
           as.character(as.numeric(z)))
  }
  list(value = key(x), code = key(lv), label = names(lv),
       original = as.numeric(lv))
}

# Is it a variable of parties? At least three labels naming a party, and
# half of the labels in the table: this leaves out "Gan\u00e1ra el PP con
# mayor\u00eda absoluta" and pairs such as "PSOE/PP".
.cis_is_party <- function(x, tab) {
  l <- .cis_party_variable(x, NA_real_)
  if (is.null(l) || !length(l$label)) return(FALSE)
  f <- .cis_match_parties(l$label, l$original, tab)
  party <- !is.na(f) & !startsWith(tab$familia[f], "(") & nzchar(tab$id[f])
  sum(party) >= 3 && mean(!is.na(f)) >= 0.5
}

# "AP" up to the elections of 1986 and "PP" from 1989 on. In the recall of
# vote the year of the recalled election rules; otherwise, that of the
# study. Without a year, the study number is enough for the old ones.
.cis_ap_pp <- function(varlabel, year, study) {
  ref <- NA_real_
  if (grepl("recuerd", .cis_norm(varlabel))) {
    a <- regmatches(varlabel,
                    regexpr("(19[7-9][0-9]|20[0-9]{2})", varlabel))
    if (length(a)) ref <- as.numeric(a)
  }
  if (is.na(ref)) ref <- year
  if (is.na(ref) && !is.na(study)) {
    if (study <= 1850) ref <- 1988
    else if (study >= 1870) ref <- 1989
  }
  if (is.na(ref)) return("AP-PP")
  if (ref <= 1988) "AP" else "PP"
}

# Recodes one variable. Returns the family and the party, both labelled, and
# the labels with cases that are not in the table.
.cis_rec_party <- function(x, tab, year, study) {
  l <- .cis_party_variable(x, year)
  if (is.null(l)) return(NULL)
  f <- .cis_match_parties(l$label, l$original, tab)
  k <- match(l$value, l$code)
  n <- tabulate(k, length(l$code))

  # family codes: the fixed ones and, after them, those added by hand to the
  # table
  added <- setdiff(sort(unique(tab$familia)),
                   c(names(.CIS_FAMILIES), "(No procede)", ""))
  fams <- c(.CIS_FAMILIES, stats::setNames(16 + seq_along(added), added))

  family <- tab$familia[f]
  unmatched <- is.na(f) & n > 0
  family[is.na(f)] <- "Inclasificables"
  code_fam <- unname(fams[family])          # "(No procede)" stays NA

  # party: the id of the table. What is not a party carries the code of its
  # family; what is one but has no id, "Otro partido" (31).
  no_party <- startsWith(family, "(")
  code_par <- suppressWarnings(as.numeric(tab$id[f]))
  code_par[no_party] <- code_fam[no_party]
  code_par[!no_party & !is.na(f) & is.na(code_par)] <- 31

  ids <- suppressWarnings(as.numeric(tab$id))
  is_party <- !startsWith(tab$familia, "(") & !is.na(ids)
  first <- is_party & !duplicated(ifelse(is_party, ids, NA))
  val_par <- stats::setNames(ids[first], tab$partido[first])
  others <- fams[startsWith(names(fams), "(") & fams %in% code_par]
  names(others) <- gsub("[()]", "", names(others))
  val_par <- c(val_par[val_par %in% code_par], others)
  val_par <- val_par[order(val_par)]
  names(val_par) <- make.unique(names(val_par))

  val_fam <- fams[fams %in% c(.CIS_FAMILIES[.CIS_FAMILIES <= 16], fams[added])]
  val_fam <- c(val_fam, fams[fams > 1000 & fams %in% code_fam])
  val_fam <- val_fam[order(val_fam)]
  names(val_fam) <- gsub("[()]", "", names(val_fam))
  names(val_fam)[val_fam == 2] <- .cis_ap_pp(.cis_label(x), year, study)

  # the data are not translated: same labels as recodifica_partidos()
  lab <- .cis_label(x)
  list(
    family = labelled(code_fam[k], labels = val_fam,
                      label = trimws(paste(lab, "(agrupaci\u00f3n)"))),
    party = labelled(code_par[k], labels = val_par,
                     label = trimws(paste(lab, "(partido)"))),
    unmatched = stats::setNames(n[unmatched], l$label[unmatched]))
}

# From labelled to factor. Without 'empty', only the levels with cases stay.
.cis_party_factor <- function(y, empty = FALSE) {
  val <- attr(y, "labels")
  if (!empty) val <- val[val %in% unclass(y)]
  f <- factor(as.numeric(unclass(y)), levels = unname(val), labels = names(val))
  attr(f, "label") <- attr(y, "label", exact = TRUE)
  f
}

#' Recode the political party variables of a CIS study
#'
#' @description
#' Adds, next to each variable whose categories are political parties (voting
#' intention and recall, sympathy, closeness...), the political family of each
#' answer and its party in a code common to all studies. The original
#' variables are not touched.
#'
#' The equivalences are in the table `partidos.tsv` of the package, which
#' gives a family and a party to each value label. Matching goes by the
#' **label**, not by the numeric code, which changes from one study to
#' another.
#'
#' Only the function, its arguments and its messages are in English. The data
#' are not translated: the new columns (suffixes `_fam` and `_par`), their
#' labels and their categories are those of [recodifica_partidos()].
#'
#' @param data Path of a CIS `.sav` or `.dta`, or a `data.frame` with labelled
#'   variables (as read by **haven**) or factors.
#' @param variables Names of the variables to recode. By default they are
#'   detected: those with at least three parties among their value labels.
#' @param level What is added: `"family"` (the default), with the suffix
#'   `_fam`; `"party"`, with the suffix `_par`; or `"both"`.
#' @param factors If `TRUE` (the default), the new columns are returned as
#'   factors. If `FALSE`, labelled (`haven_labelled`), with the common codes.
#'   In the written file they are always labelled.
#' @param emptyFamilies,emptyParties The factors drop the categories without
#'   cases. With `emptyFamilies = TRUE`, the `_fam` factors keep families 1 to
#'   16, with cases or not, in the same order in every study. With
#'   `emptyParties = TRUE`, the `_par` factors keep the parties offered by the
#'   question that nobody chose. Neither affects labelled columns
#'   (`factors = FALSE`) nor the written file.
#' @param dest Path of a `.sav` or `.dta` to write the result to. By default
#'   nothing is written.
#' @param study,year Study number and year of the fieldwork, which decide
#'   whether the Partido Popular is labelled "AP" or "PP". By default they are
#'   looked for as in [cisConvert()].
#' @param table Path of another table of equivalences, with the same columns.
#' @param verbose If `FALSE`, silences the report on screen.
#'
#' @return Invisibly, the `data.frame` with the new columns after each
#'   original one, in lower case. The `"recoded"` attribute is a `data.frame`
#'   that says which variable each one comes from; the `"unmatched"`
#'   attribute, the labels with cases that were not in the table and went to
#'   "Inclasificables".
#'
#' @section Families:
#' 1 PSOE, 2 AP-PP, 3 VOX, 4 Podemos, 5 IU-PCE, 6 Sumar/Frente Amplio,
#' 7 Ciudadanos, 8 UCD-CDS, 9 Nacionalistas derecha, 10 Nacionalistas
#' izquierda, 11 Regionalistas derecha, 12 Regionalistas izquierda,
#' 13 Provinciales, 14 Otros derecha, 15 Otros izquierda,
#' 16 Inclasificables, 8996 En blanco, 9977 Voto nulo, 9997 No vota
#' (abstention) and 9998 NS/NC (the codes used by the CIS, so that they do not
#' clash with those of the parties). "No procede" stays `NA`.
#'
#' Category 2 is labelled "AP" for elections up to 1986 (in the recall of vote
#' the year of the recalled election rules; otherwise, that of the study) and
#' "PP" from 1989 on. The code is the same in both cases, so to stack studies
#' of both periods `factors = FALSE` is advisable.
#'
#' @examples
#' \dontrun{
#' d <- recodeParties("datos/sav/3557.sav")
#' attr(d, "recoded")
#' table(d$intenciong_fam)
#'
#' # Family and party, written to a Stata file
#' recodeParties("datos/sav/3557.sav", level = "both", dest = "3557_par.dta")
#'
#' # On a file already read
#' x <- haven::read_sav("datos/sav/3557.sav", user_na = TRUE)
#' x <- recodeParties(x, variables = "RECUERDO", factors = FALSE)
#' }
#'
#' @export
recodeParties <- function(data,
                          variables = NULL,
                          level     = c("family", "party", "both"),
                          factors   = TRUE,
                          emptyFamilies = FALSE,
                          emptyParties  = FALSE,
                          dest      = NULL,
                          study     = NULL,
                          year      = NULL,
                          table     = NULL,
                          verbose   = TRUE) {
  level <- match.arg(level)
  if (!isTRUE(factors) && !isFALSE(factors))
    stop("'factors' must be TRUE or FALSE.")
  if (!isTRUE(emptyFamilies) && !isFALSE(emptyFamilies))
    stop("'emptyFamilies' must be TRUE or FALSE.")
  if (!isTRUE(emptyParties) && !isFALSE(emptyParties))
    stop("'emptyParties' must be TRUE or FALSE.")
  if (!is.null(dest) && !grepl("[.](sav|dta)$", dest, ignore.case = TRUE))
    stop("'dest' must end in .sav or .dta.")

  file <- ""
  if (is.character(data)) {
    if (length(data) != 1 || !file.exists(data))
      stop("File not found: ", paste(data, collapse = ", "))
    file <- data
    # user_na = TRUE: the N.S. and N.C. declared as missing are one more
    # category here
    d <- suppressWarnings(
      if (grepl("[.]sav$", file, ignore.case = TRUE))
        .cis_read_sav(file, user_na = TRUE) else read_dta(file))
  } else if (is.data.frame(data)) {
    d <- data
  } else {
    stop("'data' must be the path of a file or a data.frame.")
  }

  if (is.null(study)) study <- .cis_get_study(d, file)
  if (is.null(year)) year <- .cis_get_year(d, study)
  tab <- .cis_read_parties(table)

  if (is.null(variables)) {
    variables <- names(d)[vapply(names(d), function(v)
      !grepl("^IA_", v, ignore.case = TRUE) && .cis_is_party(d[[v]], tab),
      logical(1))]
  } else {
    absent <- setdiff(variables, names(d))
    if (length(absent))
      stop("Not in the data: ", paste(absent, collapse = ", "))
  }

  suffixes <- switch(level, family = c(family = "_fam"),
                     party = c(party = "_par"),
                     both = c(family = "_fam", party = "_par"))
  out <- d
  columns <- names(d)
  recoded <- data.frame(variable = character(0), new = character(0))
  kind <- character(0)    # "family" or "party", for each row of 'recoded'
  unmatched <- list()
  for (v in variables) {
    r <- .cis_rec_party(d[[v]], tab, year, study)
    if (is.null(r)) {
      warning("'", v, "' has no value labels: not recoded.", call. = FALSE)
      next
    }
    after <- v
    for (what in names(suffixes)) {
      nm <- paste0(tolower(v), suffixes[[what]])
      while (tolower(nm) %in% tolower(names(out))) nm <- paste0(nm, "_r")
      out[[nm]] <- r[[what]]
      columns <- append(columns, nm, after = match(after, columns))
      after <- nm
      recoded[nrow(recoded) + 1, ] <- c(v, nm)
      kind <- c(kind, what)
    }
    if (length(r$unmatched)) unmatched[[v]] <- r$unmatched
  }
  out <- out[columns]

  if (verbose) {
    if (!length(variables)) {
      cat("No party variables.\n")
    } else {
      cat(length(variables), " party variable(s): ",
          paste(variables, collapse = ", "), "\n", sep = "")
    }
    if (length(unmatched)) {
      all <- unique(unlist(lapply(unmatched, names), use.names = FALSE))
      cat("  WARNING: not in the table of parties, sent to",
          " Inclasificables: ", paste(all, collapse = "; "), "\n", sep = "")
    }
  }

  # The file, before the factors: always labelled
  if (!is.null(dest)) {
    save <- .cis_drop_decimal_labels(out)
    attr(save, "unlabelled") <- NULL
    if (grepl("[.]dta$", dest, ignore.case = TRUE))
      .cis_write_dta(save, dest) else write_sav(save, dest)
    if (verbose) cat("  -> ", dest, "\n", sep = "")
  }

  if (factors) {
    for (i in seq_len(nrow(recoded))) {
      nm <- recoded$new[i]
      empty <- if (kind[i] == "family") emptyFamilies else emptyParties
      out[[nm]] <- .cis_party_factor(out[[nm]], empty)
    }
  }
  attr(out, "recoded") <- recoded
  attr(out, "unmatched") <- unmatched
  invisible(out)
}
