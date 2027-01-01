# Tablas de las ecuaciones estructurales ------------------------------------------------------
# Estimaciones, ajuste, variables y efectos directos, indirectos y totales. sem_resumen() saca de lavaan
# los números al construir la red (quedan en attr(net, "sem")); los proveedores del final les dan forma.

# Las relaciones que se dibujan y se tabulan: regresiones, cargas y las correlaciones que pide el modelo
sem_relaciones <- function(pe, ps) {
  pedidas <- unlist(lapply(Filter(function(p) p$op == "~~", ps), function(p) paste(p$lhs, p$rhs)))
  pe <- pe[pe$op %in% c("~", "=~") | (pe$op == "~~" & pe$lhs != pe$rhs &
             (paste(pe$lhs, pe$rhs) %in% pedidas | paste(pe$rhs, pe$lhs) %in% pedidas)), , drop = FALSE]
  data.frame(
    Source = ifelse(pe$op == "~", pe$rhs, pe$lhs),
    Target = ifelse(pe$op == "~", pe$lhs, pe$rhs),
    relacion = unname(c("~" = "Regresión", "=~" = "Carga factorial", "~~" = "Correlación")[pe$op]),
    b = pe$est, se = pe$se, z = pe$z, p = pe$pvalue, lo = pe$ci.lower, hi = pe$ci.upper, beta = pe$std.all,
    stringsAsFactors = FALSE)
}

# Medidas de ajuste. Con pesos el estimador es robusto (MLR): valen las corregidas, no las corrientes.
sem_ajuste <- function(fit, total, ponderado) {
  f <- lavaan::fitMeasures(fit)
  m <- function(...) {                       # la primera de las medidas que lavaan haya podido calcular
    for (k in c(...)) if (k %in% names(f) && !is.na(f[[k]])) return(as.numeric(f[[k]]))
    NA_real_
  }
  v <- function(k, sufijos = c(".robust", ".scaled")) if (ponderado) m(paste0(k, sufijos)) else m(k)
  n <- lavaan::lavInspect(fit, "nobs")
  list(chisq = v("chisq", ".scaled"), df = v("df", ".scaled"), pvalue = v("pvalue", ".scaled"),
       cfi = v("cfi"), tli = v("tli"), rmsea = v("rmsea"),
       rmsea_lo = v("rmsea.ci.lower"), rmsea_hi = v("rmsea.ci.upper"),
       srmr = m("srmr"), aic = m("aic"), bic = m("bic"), n = n, perdidos = total - n, ponderado = ponderado)
}

sem_saturado <- function(a) isTRUE(a$df == 0)

sem_fit_text <- function(a) {
  paste0(if (sem_saturado(a)) t_("ajuste no evaluable (sin grados de libertad)")
         else paste0("χ²(", fmt_int(a$df), ") = ", fmt_num(a$chisq), " · ", p_txt(a$pvalue),
                     " · CFI = ", fmt_num(a$cfi, 3), " · RMSEA = ", fmt_num(a$rmsea, 3)),
         " · n = ", fmt_int(a$n))
}

# Avisos que acompañan al gráfico, a las tablas y a «Sobre tus datos»
sem_aviso_nominales <- function(nominales) {
  if (length(nominales)) t_("Entran como números, según el orden de sus categorías: %s. Solo tiene sentido si las categorías están ordenadas.",
                            paste(nominales, collapse = "; "))
}

# Los que valen para todas las tablas
sem_avisos <- function(a) {
  c(if (a$perdidos > 0) t_("%s casos quedan fuera por valores perdidos en variables explicativas o por no tener peso: se usan %s.",
                           fmt_int(a$perdidos), fmt_int(a$n)),
    if (sem_saturado(a)) t_("El modelo no tiene grados de libertad: reproduce los datos por construcción y su ajuste no se puede evaluar."))
}

# Categóricas de tres o más categorías sin orden declarado: «región (1 = Norte, …, 4 = Oeste)»
sem_nominales <- function(d, variables) {
  es <- vapply(variables, function(v) is.factor(d[[v]]) && !is.ordered(d[[v]]) && nlevels(d[[v]]) > 2, logical(1))
  vapply(variables[es], function(v) {
    l <- levels(d[[v]])
    paste0(v, " (", paste(paste(seq_along(l), "=", l), collapse = ", "), ")")
  }, "", USE.NAMES = FALSE)
}

# Una fila por variable: qué es, qué papel tiene, cuánto explica el modelo de ella y sus descriptivos
sem_variables <- function(fit, rel) {
  reg <- rel[rel$relacion == "Regresión", , drop = FALSE]
  carga <- rel[rel$relacion == "Carga factorial", , drop = FALSE]
  latentes <- unique(carga$Source)
  nombres <- unique(c(rel$Source, rel$Target))
  r2 <- sem_r2(fit)
  dd <- attr(fit, "datos")
  alias <- attr(fit, "alias")
  idx <- lavaan::lavInspect(fit, "case.idx")
  w <- if (".peso" %in% names(dd)) dd$.peso[idx] else rep(1, length(idx))
  filas <- lapply(nombres, function(v) {
    col <- if (v %in% alias) names(alias)[match(v, alias)] else v
    x <- if (!v %in% latentes) dd[[col]][idx]
    ok <- !is.na(x)
    media <- if (any(ok)) sum(w[ok] * x[ok]) / sum(w[ok]) else NA_real_
    # varianza ponderada con el mismo criterio que var(): n - 1 cuando no hay pesos
    dt <- if (sum(ok) > 1) sqrt(sum(w[ok] * (x[ok] - media)^2) / sum(w[ok]) * sum(ok) / (sum(ok) - 1)) else NA_real_
    papel <- c(if (v %in% reg$Target) "Dependiente" else if (v %in% reg$Source) "Independiente",
               if (v %in% carga$Target) "Indicador")
    data.frame(variable = v, tipo = if (v %in% latentes) "Latente" else "Observada",
               papel = paste(t_(papel), collapse = ", "), r2 = if (v %in% names(r2)) r2[[v]] else NA_real_,
               media = media, dt = dt, n = if (v %in% latentes) NA_real_ else sum(ok), stringsAsFactors = FALSE)
  })
  do.call(rbind, filas)
}

# Efectos directos, indirectos y totales entre las variables de las regresiones. Con B la matriz de
# coeficientes, los totales son (I − B)⁻¹ − I y los indirectos, totales menos directos. Los errores típicos
# salen del método delta: d total[y,x] / d B[i,j] = M[y,i] · M[j,x], con M = (I − B)⁻¹.
sem_efectos <- function(fit, pe) {
  reg <- pe[pe$op == "~", , drop = FALSE]
  if (!nrow(reg)) return(NULL)
  vars <- unique(c(reg$rhs, reg$lhs))
  k <- length(vars)
  matriz <- function(x) { B <- matrix(0, k, k, dimnames = list(vars, vars)); B[cbind(reg$lhs, reg$rhs)] <- x; B }
  B <- matriz(reg$est); Bs <- matriz(reg$std.all); A <- matriz(1) != 0
  I <- diag(k)
  M <- tryCatch(solve(I - B), error = function(e) NULL)
  Ms <- tryCatch(solve(I - Bs), error = function(e) NULL)
  if (is.null(M) || is.null(Ms)) return(NULL)
  dimnames(M) <- dimnames(Ms) <- dimnames(B)
  camino <- A                                          # ¿hay algún camino de x a y?
  for (i in seq_len(k)) camino <- camino | (camino %*% A > 0)
  indirecto <- (camino %*% A > 0) | (A %*% camino > 0)   # ¿y alguno que pase por otra variable?
  dimnames(camino) <- dimnames(indirecto) <- dimnames(B)

  pt <- sem_partable(fit)
  pt <- pt[pt$op == "~" & pt$free > 0, , drop = FALSE]
  V <- unclass(lavaan::lavInspect(fit, "vcov"))
  V <- if (nrow(pt) && max(pt$free) <= nrow(V)) V[pt$free, pt$free, drop = FALSE]
  error <- function(g) if (is.null(V)) NA_real_ else sqrt(max(0, drop(g %*% V %*% g)))

  pares <- which(camino & !diag(TRUE, k), arr.ind = TRUE)
  filas <- lapply(seq_len(nrow(pares)), function(f) {
    y <- vars[pares[f, 1]]; x <- vars[pares[f, 2]]
    g <- if (nrow(pt)) M[y, pt$lhs] * M[pt$rhs, x] else numeric()
    gi <- g - as.numeric(pt$lhs == y & pt$rhs == x)
    hay <- indirecto[y, x]
    total <- M[y, x]                                   # y != x: (I − B)⁻¹ − I es M fuera de la diagonal
    data.frame(de = x, a = y, directo = B[y, x], indirecto = if (hay) total - B[y, x] else NA_real_, total = total,
               beta_d = Bs[y, x], beta_i = if (hay) Ms[y, x] - Bs[y, x] else NA_real_, beta_t = Ms[y, x],
               ee_i = if (hay) error(gi) else NA_real_, ee_t = error(g), stringsAsFactors = FALSE)
  })
  df <- do.call(rbind, filas)
  if (is.null(df)) return(NULL)
  p <- function(est, ee) ifelse(!is.na(ee) & ee > 0, 2 * stats::pnorm(-abs(est / ee)), NA_real_)
  df$p_i <- p(df$indirecto, df$ee_i); df$p_t <- p(df$total, df$ee_t)
  df[order(match(df$a, vars), match(df$de, vars)), , drop = FALSE]
}

sem_resumen <- function(fit, ps, d, ponderado) {
  pe <- sem_pe(fit)
  rel <- sem_relaciones(pe, ps)
  fijo <- !is.na(rel$se) & rel$se == 0                  # la carga que fija la escala de una latente
  rel$fijo <- fijo
  for (v in c("se", "z", "p", "lo", "hi")) rel[[v]][fijo] <- NA_real_
  a <- sem_ajuste(fit, nrow(d), ponderado)
  latentes <- unique(rel$Source[rel$relacion == "Carga factorial"])
  observadas <- intersect(setdiff(unique(c(rel$Source, rel$Target)), latentes), names(d))
  list(relaciones = rel, ajuste = a, variables = sem_variables(fit, rel), efectos = sem_efectos(fit, pe),
       avisos = sem_avisos(a), nominales = sem_aviso_nominales(sem_nominales(d, observadas)))
}

# Tres decimales, o los que hagan falta para dos cifras significativas: un coeficiente por año o por euro
# puede ser muy pequeño y no debe salir como «0,000»
sem_num <- function(x) {
  vapply(x, function(z) {
    if (is.na(z)) return("")
    fmt_num(z, if (z == 0 || abs(z) >= 0.01) 3 else min(8, 1 - floor(log10(abs(z)))))
  }, "", USE.NAMES = FALSE)
}

# Tabla de estimaciones ------------------------------------------------------------------------
sem_est_tipos <- c("b" = "b", "beta" = "β (estandarizado)", "EE" = "Error estándar", "z" = "z", "p" = "p",
                   "S" = "Valor S (−log₂ p)", "IC" = "Intervalo de confianza (95%)", "Sig." = "Significación")

sem_nota <- function(net, ...) {
  s <- attr(net, "sem")
  paste(c(paste0("n = ", fmt_int(s$ajuste$n), "."), ..., s$avisos), collapse = " ")
}

sem_est_nota <- function(net) {
  s <- attr(net, "sem")
  sem_nota(net, s$nominales,
    if (any(s$relaciones$fijo)) t_("«Fijo»: la primera carga de cada variable latente vale 1 para darle escala, y no se contrasta."),
    if (any(s$relaciones$relacion == "Correlación")) t_("En las correlaciones, b es la covarianza y β, la correlación."))
}

sem_est_df <- function(d, net, spec, tipos = NULL) {
  r <- attr(net, "sem")$relaciones
  if (is.null(r) || !nrow(r)) return(NULL)
  if (is.null(tipos)) tipos <- names(sem_est_tipos)
  nombres <- spec$tabla_nombres %||% "nombre"
  df <- data.frame(check.names = FALSE, stringsAsFactors = FALSE, a = t_(r$relacion),
                   b = cor_nombre_var(d, r$Source, nombres), c = cor_nombre_var(d, r$Target, nombres))
  names(df) <- c(t_("Relación"), t_("Desde"), t_("Hacia"))
  num <- function(x, dig = 3) ifelse(is.na(x), "", fmt_num(x, dig))
  if ("b" %in% tipos) df$b <- sem_num(r$b)
  if ("beta" %in% tipos) df$`β` <- num(r$beta)
  if ("EE" %in% tipos) df[[t_("Error estándar")]] <- sem_num(r$se)
  if ("z" %in% tipos) df$z <- num(r$z, 2)
  if ("p" %in% tipos) df$p <- ifelse(r$fijo, t_("fijo"), fmt_p_tabla(r$p))
  if ("S" %in% tipos) df$S <- num(s_valor(r$p), 1)
  if ("IC" %in% tipos) df[[t_("IC 95%")]] <- ifelse(is.na(r$lo), "", paste0("[", sem_num(r$lo), "; ", sem_num(r$hi), "]"))
  if ("Sig." %in% tipos) df$`Sig.` <- stars_p(r$p)
  df
}

sem_est_reactable <- function(d, net, spec, nombres = "nombre", ocultas = character()) {
  r <- attr(net, "sem")$relaciones
  if (is.null(r) || !nrow(r)) return(NULL)
  tab <- data.frame(c0 = t_(r$relacion), c1 = cor_nombre_var(d, r$Source, nombres), c2 = cor_nombre_var(d, r$Target, nombres),
                    cb = r$b, cbt = r$beta, ce = r$se, cz = r$z, cp = r$p, cs = s_valor(r$p), lo = r$lo, hi = r$hi,
                    cg = nchar(stars_p(r$p)), stringsAsFactors = FALSE)
  num <- function(dig) function(v) if (is.na(v)) "" else fmt_num(v, dig)
  fijo <- t_("fijo")
  defs <- list(
    list(id = "c0", name = t_("Relación"), align = "left", minWidth = 120),
    list(id = "c1", name = t_("Desde"), align = "left", minWidth = 150),
    list(id = "c2", name = t_("Hacia"), align = "left", minWidth = 150),
    list(id = "cb", name = "b", tipo = "b", minWidth = 70, cell = sem_num),
    list(id = "cbt", name = "β", tipo = "beta", minWidth = 70, cell = num(3)),
    list(id = "ce", name = t_("Error estándar"), tipo = "EE", minWidth = 100, cell = sem_num),
    list(id = "cz", name = "z", tipo = "z", minWidth = 60, cell = num(2)),
    list(id = "cp", name = "p", tipo = "p", minWidth = 70,
         cell = function(v, i) if (r$fijo[i]) fijo else fmt_p_tabla(v)),
    list(id = "cs", name = "S", tipo = "S", minWidth = 60, cell = num(1)),
    list(id = "lo", name = t_("IC 95% inf."), tipo = "IC", minWidth = 90, cell = sem_num),
    list(id = "hi", name = t_("IC 95% sup."), tipo = "IC", minWidth = 90, cell = sem_num),
    list(id = "cg", name = "Sig.", tipo = "Sig.", minWidth = 60, cell = function(v) strrep("*", v)))
  tabla_medidas(tab, defs, sem_est_tipos, ocultas)
}

# Tabla de ajuste ------------------------------------------------------------------------------
sem_aj_tipos <- c("ref" = "Valores de referencia")

sem_aj_filas <- function(net) {
  a <- attr(net, "sem")$ajuste
  v <- function(x, dig = 3) if (is.na(x)) "—" else fmt_num(x, dig)
  f <- function(medida, valor, ref = "") data.frame(medida = medida, valor = valor, ref = ref, stringsAsFactors = FALSE)
  global <- if (!sem_saturado(a)) rbind(
    f("p", if (is.na(a$pvalue)) "—" else fmt_p_tabla(a$pvalue), t_("0,05 o más")),
    f("CFI", v(a$cfi), t_("0,90 o más (mejor 0,95)")),
    f("TLI", v(a$tli), t_("0,90 o más (mejor 0,95)")),
    f("RMSEA", v(a$rmsea), t_("0,08 o menos (mejor 0,05)")),
    f(t_("RMSEA, IC 90%"), paste0("[", v(a$rmsea_lo), "; ", v(a$rmsea_hi), "]")),
    f("SRMR", v(a$srmr), t_("0,08 o menos")))
  rbind(f("χ²", v(a$chisq, 2)), f(t_("Grados de libertad"), fmt_int(a$df)), global,
        f("AIC", v(a$aic, 1), t_("menor es mejor, al comparar modelos")),
        f("BIC", v(a$bic, 1), t_("menor es mejor, al comparar modelos")),
        f(t_("Casos usados"), fmt_int(a$n)), f(t_("Casos descartados"), fmt_int(a$perdidos)))
}

sem_aj_nota <- function(net) {
  s <- attr(net, "sem")
  sem_nota(net, if (s$ajuste$ponderado) t_("Con pesos, χ², p, CFI, TLI y RMSEA llevan la corrección del estimador robusto (MLR)."))
}

sem_aj_df <- function(d, net, spec, tipos = NULL) {
  if (is.null(attr(net, "sem"))) return(NULL)
  r <- sem_aj_filas(net)
  df <- data.frame(check.names = FALSE, stringsAsFactors = FALSE, a = r$medida, b = r$valor)
  names(df) <- c(t_("Medida"), t_("Valor"))
  if (is.null(tipos) || "ref" %in% tipos) df[[t_("Referencia")]] <- r$ref
  df
}

sem_aj_reactable <- function(d, net, spec, ocultas = character()) {
  if (is.null(attr(net, "sem"))) return(NULL)
  r <- sem_aj_filas(net)
  defs <- list(
    list(id = "medida", name = t_("Medida"), align = "left", minWidth = 180),
    list(id = "valor", name = t_("Valor"), minWidth = 110),
    list(id = "ref", name = t_("Referencia"), tipo = "ref", align = "left", minWidth = 250))
  tabla_medidas(r, defs, sem_aj_tipos, ocultas)
}

# Tabla de variables ---------------------------------------------------------------------------
sem_var_tipos <- c("tipo" = "Tipo y papel", "r2" = "R²", "media" = "Media", "dt" = "Desviación típica", "n" = "Casos")

sem_var_nota <- function(net)
  sem_nota(net, t_("R²: parte de la variable que explica el modelo. La media y la desviación típica son las de los casos usados (ponderadas, si hay pesos)."))

sem_var_df <- function(d, net, spec, tipos = NULL) {
  r <- attr(net, "sem")$variables
  if (is.null(r) || !nrow(r)) return(NULL)
  if (is.null(tipos)) tipos <- names(sem_var_tipos)
  df <- data.frame(check.names = FALSE, stringsAsFactors = FALSE,
                   Variable = cor_nombre_var(d, r$variable, spec$tabla_nombres %||% "etiqueta"))
  num <- function(x, dig) ifelse(is.na(x), "", fmt_num(x, dig))
  if ("tipo" %in% tipos) { df[[t_("Tipo")]] <- t_(r$tipo); df[[t_("Papel")]] <- r$papel }
  if ("r2" %in% tipos) df$`R²` <- num(r$r2, 3)
  if ("media" %in% tipos) df[[t_("Media")]] <- num(r$media, 2)
  if ("dt" %in% tipos) df[[t_("Desviación típica")]] <- num(r$dt, 2)
  if ("n" %in% tipos) df[[t_("Casos")]] <- ifelse(is.na(r$n), "", fmt_int(r$n))
  df
}

sem_var_reactable <- function(d, net, spec, nombres = "etiqueta", ocultas = character()) {
  r <- attr(net, "sem")$variables
  if (is.null(r) || !nrow(r)) return(NULL)
  tab <- data.frame(c1 = cor_nombre_var(d, r$variable, nombres), ct = t_(r$tipo), cp = r$papel, r2 = r$r2,
                    me = r$media, dt = r$dt, n = r$n, stringsAsFactors = FALSE)
  num <- function(dig) function(v) if (is.na(v)) "" else fmt_num(v, dig)
  defs <- list(
    list(id = "c1", name = "Variable", align = "left", minWidth = 200),
    list(id = "ct", name = t_("Tipo"), tipo = "tipo", align = "left", minWidth = 100),
    list(id = "cp", name = t_("Papel"), tipo = "tipo", align = "left", minWidth = 160),
    list(id = "r2", name = "R²", tipo = "r2", minWidth = 70, cell = num(3)),
    list(id = "me", name = t_("Media"), tipo = "media", minWidth = 80, cell = num(2)),
    list(id = "dt", name = t_("Desviación típica"), tipo = "dt", minWidth = 120, cell = num(2)),
    list(id = "n", name = t_("Casos"), tipo = "n", minWidth = 70, cell = function(v) if (is.na(v)) "" else fmt_int(v)))
  tabla_medidas(tab, defs, sem_var_tipos, ocultas)
}

# Tabla de efectos -----------------------------------------------------------------------------
sem_ef_tipos <- c("b" = "Sin estandarizar (b)", "beta" = "Estandarizados (β)", "EE" = "Error estándar",
                  "p" = "p", "Sig." = "Significación")

sem_ef_nota <- function(net) {
  e <- attr(net, "sem")$efectos
  sem_nota(net,
    t_("El efecto total es el directo más el indirecto, que pasa por otras variables del modelo. Errores y p, por el método delta."),
    if (!is.null(e) && all(is.na(e$indirecto))) t_("En este modelo no hay ningún efecto indirecto: ninguna variable actúa sobre otra a través de una tercera."))
}

sem_ef_df <- function(d, net, spec, tipos = NULL) {
  e <- attr(net, "sem")$efectos
  if (is.null(e) || !nrow(e)) return(NULL)
  if (is.null(tipos)) tipos <- names(sem_ef_tipos)
  nombres <- spec$tabla_nombres %||% "nombre"
  df <- data.frame(check.names = FALSE, stringsAsFactors = FALSE,
                   a = cor_nombre_var(d, e$de, nombres), b = cor_nombre_var(d, e$a, nombres))
  names(df) <- c(t_("Desde"), t_("Hacia"))
  num <- function(x) ifelse(is.na(x), "", fmt_num(x, 3))
  clases <- t_(c("directo", "indirecto", "total"))
  if ("b" %in% tipos) df[paste("b", clases)] <- list(sem_num(e$directo), sem_num(e$indirecto), sem_num(e$total))
  if ("beta" %in% tipos) df[paste("β", clases)] <- list(num(e$beta_d), num(e$beta_i), num(e$beta_t))
  if ("EE" %in% tipos) df[paste(t_("EE"), clases[-1])] <- list(sem_num(e$ee_i), sem_num(e$ee_t))
  if ("p" %in% tipos) df[paste("p", clases[-1])] <- list(fmt_p_tabla(e$p_i), fmt_p_tabla(e$p_t))
  if ("Sig." %in% tipos) df[paste("Sig.", clases[-1])] <- list(stars_p(e$p_i), stars_p(e$p_t))
  df
}

sem_ef_reactable <- function(d, net, spec, nombres = "nombre", ocultas = character()) {
  e <- attr(net, "sem")$efectos
  if (is.null(e) || !nrow(e)) return(NULL)
  tab <- data.frame(c1 = cor_nombre_var(d, e$de, nombres), c2 = cor_nombre_var(d, e$a, nombres),
                    bd = e$directo, bi = e$indirecto, bt = e$total, sd = e$beta_d, si = e$beta_i, st = e$beta_t,
                    ei = e$ee_i, et = e$ee_t, pi = e$p_i, pt = e$p_t,
                    gi = nchar(stars_p(e$p_i)), gt = nchar(stars_p(e$p_t)), stringsAsFactors = FALSE)
  num <- function(v) if (is.na(v)) "" else fmt_num(v, 3)
  clases <- t_(c("Directo", "Indirecto", "Total"))
  col <- function(id, k, tipo, grupo, cell) list(id = id, name = clases[k], tipo = tipo, grupo = grupo, minWidth = 68, cell = cell)
  estrellas <- function(v) strrep("*", v)
  defs <- list(
    list(id = "c1", name = t_("Desde"), align = "left", minWidth = 110),
    list(id = "c2", name = t_("Hacia"), align = "left", minWidth = 110),
    col("bd", 1, "b", "b", sem_num), col("bi", 2, "b", "b", sem_num), col("bt", 3, "b", "b", sem_num),
    col("sd", 1, "beta", "β", num), col("si", 2, "beta", "β", num), col("st", 3, "beta", "β", num),
    col("ei", 2, "EE", t_("Error estándar"), sem_num), col("et", 3, "EE", t_("Error estándar"), sem_num),
    col("pi", 2, "p", "p", fmt_p_tabla), col("pt", 3, "p", "p", fmt_p_tabla),
    col("gi", 2, "Sig.", "Sig.", estrellas), col("gt", 3, "Sig.", "Sig.", estrellas))
  tabla_medidas(tab, defs, sem_ef_tipos, ocultas)
}

# Proveedores ----------------------------------------------------------------------------------
# `nombres`: si la tabla deja elegir entre nombres y etiquetas, la opción por defecto
sem_proveedor <- function(clave, titulo, resultado, tipos, df, reactable, nota, hint, nombres = NULL) {
  control <- paste0("tabla_nombres_", clave)
  list(
    type = "trayectorias", titulo = titulo, resultado = resultado, tipos = tipos,
    opts = function(input) if (is.null(nombres)) list() else list(nombres = input[[control]] %||% nombres),
    ui_extra = function(ns, op) if (!is.null(nombres)) nombres_ui(control, ns, op, t_("Nombres de las variables")),
    hint = function(op) hint,
    build = function(d, net, spec, op, ocultas) {
      if (is.null(attr(net, "sem"))) return(NULL)
      r <- if (is.null(nombres)) reactable(d, net, spec, ocultas = ocultas)
           else reactable(d, net, spec, nombres = op$nombres, ocultas = ocultas)
      if (!is.null(r)) r$note <- nota(net)
      r
    },
    df = df,
    nota = function(d, net, spec) nota(net),
    spec_extra = function(op, tipos) c(list(tabla = clave, tabla_cols = tipos),
                                       if (!is.null(nombres)) list(tabla_nombres = op$nombres)),
    tipos_spec = function(spec) spec$tabla_cols,
    vacio = t_("No hay nada que mostrar en esta tabla."))
}

proveedores_sem <- function() list(
  estimaciones = sem_proveedor("estimaciones", t_("Estimaciones del modelo"), t_("Estimaciones"), sem_est_tipos,
    sem_est_df, sem_est_reactable, sem_est_nota, nombres = "nombre",
    hint = paste0(t_("Cada fila es una flecha de la red. b es el coeficiente en las unidades de las variables y β, el estandarizado. "),
                  t_("Pulsa el título de una columna para ordenar. * p < 0,05, ** p < 0,01, *** p < 0,001."))),
  ajuste = sem_proveedor("ajuste", t_("Ajuste del modelo"), t_("Ajuste"), sem_aj_tipos,
    sem_aj_df, sem_aj_reactable, sem_aj_nota,
    hint = t_("Indica si el modelo reproduce bien los datos. Los valores de referencia son orientativos.")),
  variables = sem_proveedor("variables", t_("Variables del modelo"), t_("Variables"), sem_var_tipos,
    sem_var_df, sem_var_reactable, sem_var_nota, nombres = "etiqueta",
    hint = t_("Qué papel tiene cada variable y cuánto de ella explica el modelo.")),
  efectos = sem_proveedor("efectos", t_("Efectos directos, indirectos y totales"), t_("Efectos"), sem_ef_tipos,
    sem_ef_df, sem_ef_reactable, sem_ef_nota, nombres = "nombre",
    hint = paste0(t_("Cuánto influye cada variable en otra, directamente y a través de las demás, según las regresiones del modelo. "),
                  t_("Pulsa el título de una columna para ordenar. * p < 0,05, ** p < 0,01, *** p < 0,001."))))
