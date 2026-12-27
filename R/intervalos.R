# Intervalos de confianza de las barras ------------------------------------------------------------
# Las funciones de Tablas añaden a los datos del gráfico (pd) las columnas lo y hi, el intervalo del 95%
# de cada porcentaje, solo si se pide; las de dibujo (charts.R e interactive.R) los pintan si están.

# Intervalo de Wilson de una proporción: no se sale de 0-1 y aguanta las bases pequeñas. `n` es la base del
# porcentaje; con datos ponderados, el tamaño efectivo de Kish, (Σw)² / Σw², como en las pruebas de las tablas.
ic_proporcion <- function(p, n, confianza = 0.95) {
  p <- as.vector(p); n <- as.vector(n)
  z <- stats::qnorm(1 - (1 - confianza) / 2)
  den <- 1 + z^2 / n
  centro <- (p + z^2 / (2 * n)) / den
  medio <- z * sqrt(pmax(p * (1 - p), 0) / n + z^2 / (4 * n^2)) / den
  mal <- !is.finite(p) | !is.finite(n) | n <= 0
  data.frame(lo = ifelse(mal, NA_real_, pmax(0, centro - medio)), hi = ifelse(mal, NA_real_, pmin(1, centro + medio)))
}

n_efectivo <- function(suma_w, suma_w2) suma_w^2 / suma_w2

# Añade lo y hi a pd (columna pct): `suma_w` y `suma_w2` son Σw y Σw² de la base de cada fila de pd.
con_intervalos <- function(pd, suma_w, suma_w2) cbind(pd, ic_proporcion(pd$pct, n_efectivo(as.vector(suma_w), as.vector(suma_w2))))

# ¿Este gráfico admite intervalos? Las barras sueltas, las agrupadas y los puntos con su línea; en las
# apiladas los de unos trozos caerían sobre los otros.
graficos_con_ic <- function(kind) {
  switch(kind, cat = , mr = c("barras_h", "barras_v", "puntos"), catcat = , mrcat = , mrmr = , catcat3 = "agrupadas", character())
}

# Color de la parte del intervalo que queda DENTRO de la barra: blanco sobre los colores oscuros y gris muy
# oscuro sobre los claros. Fuera de la barra, sobre el fondo blanco, siempre gris oscuro.
ic_color_fuera <- "#333333"
ic_color_dentro <- function(relleno) {
  rgb <- grDevices::col2rgb(relleno) / 255
  luz <- as.vector(c(0.2126, 0.7152, 0.0722) %*% rgb)          # luminancia aproximada
  ifelse(luz < 0.62, "#FFFFFF", "#222222")
}

ic_texto <- function(pd) paste0("<br>", t_("IC 95%: "), fmt_pct(pd$lo), " – ", fmt_pct(pd$hi))
ic_nota <- function() ggplot2::labs(caption = t_("Líneas: intervalo de confianza del 95%"))
ic_subtitulo <- function(ic) if (isTRUE(ic)) t_(" · intervalos de confianza del 95%") else ""
# hasta dónde llega cada barra con su intervalo: de ahí para arriba van las cifras
ic_tope <- function(pd) if (is.null(pd$lo)) pd$pct else ifelse(is.finite(pd$hi), pd$hi, pd$pct)

# Los trazos de los intervalos. Por cada barra, el tramo de dentro (de lo al porcentaje, con su tope) y el de
# fuera (del porcentaje a hi, con el suyo). `pos`: posición de cada barra en el eje de las categorías; `medio`:
# lo que sobresale el tope a cada lado. a-b van por el eje de las categorías y de-hasta por el de los %.
segmentos_ic <- function(pd, pos, medio, relleno) {
  dentro <- rep(ic_color_dentro(relleno), length.out = nrow(pd))
  trazo <- function(a, b, de, hasta, color) {
    s <- data.frame(a = a, b = b, de = de, hasta = hasta, color = color, stringsAsFactors = FALSE)
    s$hover <- pd$hover
    s$capa <- pd$capa                                           # con variable de control, el panel de cada barra
    s
  }
  s <- rbind(trazo(pos, pos, pd$lo, pd$pct, dentro), trazo(pos - medio, pos + medio, pd$lo, pd$lo, dentro),
             trazo(pos, pos, pd$pct, pd$hi, ic_color_fuera), trazo(pos - medio, pos + medio, pd$hi, pd$hi, ic_color_fuera))
  s[is.finite(s$de) & is.finite(s$hasta), , drop = FALSE]
}

# Las capas de ggplot con esos trazos, una por color. `h`: barras horizontales.
capas_ic <- function(pd, pos, medio, relleno, h = FALSE) {
  s <- segmentos_ic(pd, pos, medio, relleno)
  unname(lapply(split(s, s$color), function(z) {
    m <- if (h) ggplot2::aes(x = .data$de, xend = .data$hasta, y = .data$a, yend = .data$b, text = .data$hover)
         else ggplot2::aes(x = .data$a, xend = .data$b, y = .data$de, yend = .data$hasta, text = .data$hover)
    ggplot2::geom_segment(m, data = z, colour = z$color[1], linewidth = 0.6, inherit.aes = FALSE)
  }))
}

# Barras agrupadas (dos y tres variables): la posición de cada barra se calcula como la de position_dodge(0.8)
# y las cifras van aquí, encima de su intervalo, porque así salen igual en el gráfico fijo y en el interactivo.
# `pal`: el color de cada nivel de pd$serie.
capas_ic_agrupadas <- function(pd, pal, cifras = TRUE) {
  z <- pd[is.finite(pd$pct), , drop = FALSE]
  celda <- paste(z$grupo, z$capa %||% "", sep = "\r")           # las barras que se reparten un mismo sitio
  j <- stats::ave(as.integer(z$serie), celda, FUN = rank)
  m <- stats::ave(as.integer(z$serie), celda, FUN = length)
  z$pos <- as.integer(droplevels(z$grupo)) + ((j - 0.5) / m - 0.5) * 0.8
  capas <- capas_ic(z, z$pos, 0.13 / m, pal[as.integer(z$serie)])
  if (!cifras) return(capas)
  z$tope <- ic_tope(z)                                          # apoyada en la punta, sea cual sea el alto del panel
  texto <- ggplot2::geom_text(ggplot2::aes(x = .data$pos, y = .data$tope, label = fmt_pct(.data$pct, 0)),
                              data = z[z$pct >= 0.04, , drop = FALSE], vjust = -0.45, size = 3.3, colour = "#333333",
                              inherit.aes = FALSE)
  texto$es_ic <- TRUE                                           # to_plotly() la conserva (las demás cifras las rehace)
  c(capas, list(texto))
}
