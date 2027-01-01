# Piezas de interfaz comunes ----------------------------------------------------------

logo_img <- function(height = 40) {
  tags$img(src = "caring/img/caring-logo-blanco.png", alt = "caring", class = "logo",
           style = paste0("height:", height, "px;width:auto"))
}

initials <- function(name) {
  if (is.null(name) || is.na(name) || !nzchar(name)) return("?")
  p <- strsplit(trimws(name), "\\s+")[[1]]
  toupper(paste0(substr(p[1], 1, 1), if (length(p) > 1) substr(p[length(p)], 1, 1) else ""))
}

# Barra azul, fija arriba en todas las páginas: el logo y los menús están siempre a mano, sin volver arriba. Con un
# proyecto abierto lleva además los pasos (`steps`) y, cuando la franja del proyecto se pierde de vista al bajar, su
# nombre junto al logo, con un menú con las acciones del proyecto (lo pone caring.js). Como no debe pasar de una
# línea, en pantallas estrechas «Mis proyectos», «Administración» y «Ayuda» pasan al menú del usuario.
topbar <- function(user, active = "projects", steps = NULL) {
  guest <- identical(user$rol, "invitado")
  en_menu <- function(id, texto) tags$li(class = "c-solo-estrecho",
    tags$button(type = "button", class = "dropdown-item", onclick = sprintf("document.getElementById('%s').click()", id), texto))
  tags$header(class = "c-topbar c-topbar-fixed",
    div(class = "c-brand",
      actionLink("nav_home", logo_img(), `aria-label` = t_("caring, mis proyectos")),
      # nombre del proyecto y sus acciones (las de la franja del proyecto; caring.js rellena el menú al abrirlo)
      if (!is.null(steps)) div(class = "dropdown c-bar-proj-wrap", hidden = NA,
        tags$button(type = "button", class = "c-bar-proj dropdown-toggle", `data-bs-toggle` = "dropdown",
                    `aria-expanded` = "false", title = t_("Acciones del proyecto"), span(class = "c-bar-proj-name")),
        tags$ul(class = "dropdown-menu c-menu-proj"))),
    steps,
    div(class = "c-nav",
      if (guest) span(class = "c-guest-badge", t_("Modo invitado · "),
                      actionLink("nav_register", tagList(t_("crea una cuenta"), span(class = "c-largo", t_("para guardar"))))),
      actionLink("nav_projects", t_("Mis proyectos"), class = paste("c-navlink", if (active == "projects") "active")),
      if (identical(user$rol, "admin"))
        actionLink("nav_admin", t_("Administración"), class = paste("c-navlink", if (active == "admin") "active")),
      tags$a(href = "#", id = "nav_help", class = "c-navlink", onclick = "Shiny.setInputValue('show_help', Date.now()); return false;", t_("Ayuda")),
      div(class = "dropdown",
        tags$button(class = "c-avatar", type = "button", `data-bs-toggle` = "dropdown",
                    `aria-expanded` = "false", `aria-label` = t_("Mi cuenta"),
                    if (guest) "?" else initials(user$nombre)),
        tags$ul(class = "dropdown-menu dropdown-menu-end",
          tags$li(tags$span(class = "dropdown-item-text fw-bold", user$nombre %||% "")),
          if (!guest) tags$li(tags$span(class = "dropdown-item-text small-2", user$email)),
          tags$li(tags$hr(class = "dropdown-divider")),
          # en el móvil, las acciones del proyecto también están aquí
          if (!is.null(steps)) tags$li(class = "c-solo-estrecho", tags$ul(class = "list-unstyled m-0 c-menu-proj")),
          en_menu("nav_projects", t_("Mis proyectos")),
          if (identical(user$rol, "admin")) en_menu("nav_admin", t_("Administración")),
          en_menu("nav_help", t_("Ayuda")),
          tags$li(actionLink("nav_account", if (guest) t_("Crear cuenta") else t_("Mi cuenta"), class = "dropdown-item")),
          tags$li(actionLink("nav_logout", t_("Cerrar sesión"), class = "dropdown-item"))
        )
      )
    )
  )
}

# Enlace para saltar la barra superior e ir directo al contenido (aparece al pulsar Tab).
skip_link <- function() tags$a(class = "c-skip", href = "#main", t_("Saltar al contenido"))

footer_bar <- function() {
  tags$footer(class = "c-footer",
    span(t_("© 2026 proyecto netCoin · Universidad de Salamanca")),
    span(tags$a(href = "https://sociocav.usal.es/me/Galerias/", target = "_blank", rel = "noopener", t_("El proyecto")),
         " · ", tags$a(href = "mailto:gas@usal.es", t_("Contacto: %s", "gas@usal.es")),
         " · ", tags$a(href = "#", onclick = "Shiny.setInputValue('show_privacy', Date.now()); return false;",
                       t_("Privacidad")),
         " · ", selector_idioma())
  )
}

step_defs <- c(datos = "Datos", explorar = "Tablas", redes = "Análisis", informes = "Informes")

# Opciones de cada paso: las mismas que ofrece su pantalla, para elegirlas también desde la barra
datos_vistas <- c("Variables" = "variables", "Tabla de casos" = "casos", "Filtrar casos" = "filtro", "Revisar" = "revisar")
explorar_modos <- c("Una dimensión" = "one", "Dos dimensiones" = "two", "Tres dimensiones" = "three")
step_options <- function(paso) {
  t_n(switch(paso,
    datos = datos_vistas,
    explorar = explorar_modos,
    redes = stats::setNames(names(net_types), vapply(net_types, function(x) x$titulo, "")),
    informes = c("Nuevas diapositivas" = "slides", "Nuevo informe" = "report")))
}

# Pasos del proyecto en la barra azul. Al pulsar uno se va a él y se despliegan sus opciones (entrada
# `<input_id>_opt`). Se dibujan una sola vez, para que el menú no se cierre al cambiar de paso: el que queda
# marcado lo pone caring.js según el panel que se ve. En pantallas estrechas, cada paso es su inicial.
steps_nav <- function(active = "datos", input_id = "project-step", docs_output = "project-informes-menu_docs") {
  items <- list()
  for (i in seq_along(step_defs)) {
    key <- names(step_defs)[i]
    nombre <- t_(step_defs[[i]])
    opciones <- step_options(key)
    if (i > 1) items <- c(items, list(span(class = "sep", `aria-hidden` = "true")))
    items <- c(items, list(div(class = "dropdown",
      tags$button(
        type = "button", class = paste("c-step dropdown-toggle", if (key == active) "active"),
        `data-step` = key, `data-bs-toggle` = "dropdown", `aria-expanded` = "false",
        `aria-current` = if (key == active) "step", `aria-label` = nombre, title = nombre,
        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", input_id, key),
        span(class = "num", span(class = "n", i), span(class = "l", substr(nombre, 1, 1))),
        span(class = "lbl", nombre)),
      tags$ul(class = "dropdown-menu",
        tags$li(class = "c-step-name", tags$h6(class = "dropdown-header", nombre)),
        lapply(seq_along(opciones), function(j) tags$li(tags$button(
          type = "button", class = "dropdown-item", `data-value` = opciones[[j]],
          onclick = sprintf("Shiny.setInputValue('%s_opt', {step: '%s', value: '%s'}, {priority: 'event'})",
                            input_id, key, opciones[[j]]),
          names(opciones)[j]))),
        # en Informes, además, los documentos del proyecto (los pone mod_informes sin redibujar la barra)
        if (key == "informes") uiOutput(docs_output, container = tags$li)))))
  }
  tags$nav(class = "c-steps", `aria-label` = t_("Pasos del proyecto"), items)
}

# Texto con el nombre de la aplicación en cursiva: «caring2» → <em>caring2</em>.
# Escapa el resto del texto, así que sirve para cualquier cadena.
c2 <- function(s) htmltools::HTML(gsub("caring2", "<em>caring2</em>", htmltools::htmlEscape(s), fixed = TRUE))

# Opciones de los selectores de varias variables: se quitan una a una (×) o todas (aspa de arriba a la derecha,
# caringAspa en www/caring.js) y se cambian de sitio arrastrando sus rectángulos; se reciben en ese orden.
opciones_ordenadas <- function(placeholder = NULL) {
  c(list(plugins = list("remove_button", "drag_drop"), onInitialize = I("function() { caringAspa(this); }")),
    if (!is.null(placeholder)) list(placeholder = placeholder))
}

# Las opciones de un selector con las ya elegidas delante, en su orden: una caja que se abre con variables elegidas las
# muestra en el orden de sus opciones, no en el de `selected`.
elegidas_primero <- function(choices, selected) {
  i <- match(selected, choices)
  i <- i[!is.na(i)]
  choices[c(i, setdiff(seq_along(choices), i))]
}

# En otro idioma, las cabeceras y los rótulos de la primera columna (Total, Perdidos, Media…) se traducen al dibujar la tabla;
# sus datos siguen en español. Es lo que hace html_table, para lo que no pasa por ella (Word, PowerPoint, Excel y CSV).
tabla_traducida <- function(tab) {
  if (idioma() == "es" || !ncol(tab)) return(tab)
  names(tab) <- t_(names(tab))
  if (is.character(tab[[1]])) tab[[1]] <- t_(tab[[1]])
  tab
}

# Tabla HTML con el estilo de caring2.
# Si la tabla lleva attr(, "cabeceras") (filas que encabezan un bloque, como cada variable en la tabla conjunta de
# Explorar), esas filas se muestran con el texto de la primera columna combinado a todo el ancho.
html_table <- function(df, num_cols = NULL, total_last = FALSE) {
  if (is.null(df) || !nrow(df)) return(div(class = "c-hint", t_("Sin datos.")))
  cabeceras <- attr(df, "cabeceras", exact = TRUE)
  # nombres de columna vacíos o NA (categorías sin etiqueta): se muestran y no rompen la tabla
  nm <- names(df); nm[is.na(nm) | !nzchar(nm)] <- t_("(sin etiqueta)"); names(df) <- make.unique(nm, sep = " ")
  # en otro idioma se traducen las cabeceras y los rótulos de la primera columna (Total, Perdidos, Media…)
  if (idioma() != "es") {
    nm <- t_(nm)
    names(df) <- make.unique(nm, sep = " ")
    if (is.character(df[[1]])) df[[1]] <- t_(df[[1]])
  }
  # las columnas se señalan por su posición: en la tabla con variable de control los nombres se repiten
  es_num <- if (is.null(num_cols)) seq_along(nm) > 1 else nm %in% num_cols
  es_total <- nm == "Total"
  sup <- attr(df, "cab_superior", exact = TRUE)
  ctl <- attr(df, "cab_control", exact = TRUE)             # categorías de la variable de control, sobre sus columnas
  inicio <- seq_along(nm) %in% ctl$desde                   # dónde empieza cada bloque: lleva una raya a la izquierda
  clase <- function(...) { x <- c(...); if (length(x)) paste(x, collapse = " ") }
  # casillas que difieren de la referencia (de -3 a 3, con el signo de la diferencia): asteriscos en color, o en cursiva
  sig <- attr(df, "sig_celdas", exact = TRUE)
  sig_txt <- attr(df, "sig_texto", exact = TRUE)
  sig_ast <- isTRUE(attr(df, "sig_ast", exact = TRUE))
  inter <- attr(df, "inter_celdas", exact = TRUE)           # interacción (bloque «Todos»): cruces, o cursiva
  # las columnas con asteriscos se dibujan en dos (el número y, pegadas, sus marcas): el título abarca las dos
  doble <- seq_along(nm) %in% columnas_marcadas(df)
  ancho <- 1L + doble
  abarca <- function(desde, hasta) sum(ancho[desde:hasta])
  # cabecera de dos filas (tabla amplia de cruces): arriba la variable de columna, combinada sobre sus categorías.
  # Con variable de control, una fila más encima con sus categorías
  thead <- if (!is.null(sup) && nrow(sup)) {
    filas <- if (is.null(ctl)) 2 else 3
    cubierta <- rep(FALSE, ncol(df))                       # columnas que tienen su nombre en la fila de arriba (combinadas hacia abajo)
    medio <- lapply(seq_len(nrow(sup)), function(k) {
      j <- sup$desde[k]
      if (!nzchar(sup$texto[k])) {
        cubierta[j:sup$hasta[k]] <<- TRUE
        tags$th(rowspan = 2, class = clase("num", "tot", if (inicio[j]) "bloque"), nm[j])
      } else tags$th(colspan = abarca(j, sup$hasta[k]), class = clase("gh", if (inicio[j]) "bloque"), sup$texto[k])
    })
    primera <- tags$th(rowspan = filas, nm[1])
    abajo <- tags$tr(lapply(seq_len(ncol(df))[-1][!cubierta[-1]], function(j)
      tags$th(colspan = if (doble[j]) 2, class = clase("num", if (doble[j]) "par", if (inicio[j]) "bloque"), nm[j])))
    if (is.null(ctl)) tags$thead(tags$tr(primera, medio), abajo)
    else tags$thead(
      tags$tr(primera, lapply(seq_len(nrow(ctl)), function(k) tags$th(colspan = abarca(ctl$desde[k], ctl$hasta[k]), class = "gh bloque",
                                                                      ctl$texto[k]))),
      tags$tr(medio), abajo)
  } else {
    tags$thead(tags$tr(lapply(seq_along(df), function(j) tags$th(colspan = if (doble[j]) 2, class = clase(if (es_num[j]) "num", if (doble[j]) "par"),
      # las cabeceras de varias líneas (grupos de la nube de puntos) llevan saltos también en los informes
      utils::head(unlist(lapply(strsplit(names(df)[j], "\n", fixed = TRUE)[[1]], function(x) list(x, tags$br())), recursive = FALSE), -1)))))
  }
  tags$table(class = paste("c-table", if (!is.null(sup)) "c-wide"),
    thead,
    tags$tbody(lapply(seq_len(nrow(df)), function(i) {
      if (i %in% cabeceras) {
        v <- as.character(df[i, 1])
        return(tags$tr(class = "grp", tags$td(colspan = sum(ancho), if (is.na(v)) "" else v)))
      }
      tags$tr(class = if ((total_last && i == nrow(df)) || isTRUE(as.character(df[i, 1]) %in% c("Total", "n", "Casos (n)", t_("Casos (n)")))) "total",
              lapply(seq_along(df), function(j) {
                v <- as.character(df[i, j])
                k <- if (!is.null(sig) && j > 1) sig[i, j] else 0L
                h <- if (!is.null(inter) && j > 1) inter[i, j] else 0L
                niveles <- c("0,05", "0,01", "0,001")
                clases <- clase(if (es_num[j]) "num", if (es_total[j]) "tot", if ((k != 0 || h != 0) && !sig_ast) "sig",
                                if (doble[j]) "con-ast", if (inicio[j]) "bloque")
                titulo <- if (k != 0) t_(if (k > 0) "Por encima %s (p < %s)" else "Por debajo %s (p < %s)",
                                         sig_txt %||% t_("de la referencia"), fmt_p_nivel(niveles[abs(k)]))
                          else if (h != 0) t_("El exceso o defecto de esta casilla no es igual en todas las categorías de «%s» (p < %s)",
                                              attr(df, "inter_texto", exact = TRUE), fmt_p_nivel(niveles[h]))
                marca <- if (is.na(v) || !sig_ast) NULL
                  else if (k != 0) tags$span(class = "ast", style = paste0("font-weight:700;color:", cruces_colores[[if (k > 0) "arriba" else "abajo"]]),
                                             strrep("*", abs(k)))
                  else if (h != 0) tags$span(class = "daga", style = paste0("font-weight:700;color:", cruces_color_inter), strrep("†", h))
                txt <- if (is.na(v)) "" else if (is.null(marca)) v else sin_marcas(v)
                if (!doble[j]) return(tags$td(class = clases, title = titulo, if (is.null(marca)) txt else tagList(txt, marca)))
                tagList(tags$td(class = clases, title = titulo, txt), tags$td(class = "col-ast", title = titulo, marca))
              }))
    }))
  )
}

type_chip <- function(tipo) {
  cls <- switch(tipo, "categórica" = "cat", "ordinal" = "cat", "numérica" = "num", "múltiple" = "mr", "txt")
  span(class = paste("c-chip", cls), t_(tipo))
}

# «0,05» en español, «0.05» en inglés (los niveles de significación escritos como texto)
fmt_p_nivel <- function(x) if (identical(idioma(), "en")) chartr(",", ".", x) else x

time_ago <- function(x) {
  t <- parse_utc(x)
  if (is.na(t)) return("")
  s <- as.numeric(difftime(Sys.time(), t, units = "secs"))
  if (s < 60) t_("hace un momento")
  else if (s < 3600) t_("hace %s min", floor(s / 60))
  else if (s < 86400) t_("hace %s h", floor(s / 3600))
  else if (s < 2 * 86400) t_("ayer")
  else if (s < 30 * 86400) t_("hace %s días", floor(s / 86400))
  else format(as.Date(t), if (identical(idioma(), "en")) "%m/%d/%Y" else "%d/%m/%Y")
}

fmt_bytes <- function(b) {
  if (is.na(b) || b < 1024^2) paste(fmt_num(b / 1024, 0), "KB")
  else if (b < 1024^3) paste(fmt_num(b / 1024^2, 1), "MB")
  else paste(fmt_num(b / 1024^3, 1), "GB")
}

# Notificación de error a partir de una condición.
notify_error <- function(e) {
  msg <- error_es(e)
  showNotification(msg, type = "error", duration = 8)
}

# Ejecuta código mostrando el error al usuario en vez de romper la sesión.
safely <- function(expr) {
  tryCatch(expr, error = function(e) { notify_error(e); NULL })
}

seg_radio <- function(id, choices, selected = NULL, label = NULL) {
  div(class = "c-seg", radioButtons(id, label, choices = choices, selected = selected, inline = TRUE))
}

net_placeholder_svg <- function() {
  HTML(paste0('<svg role="img" aria-label="', htmltools::htmlEscape(t_("Sin vista previa"), attribute = TRUE), '" width="200" height="100" viewBox="0 0 200 100">
  <g stroke="#C6C6C6" stroke-width="1.5"><line x1="40" y1="30" x2="95" y2="55"/><line x1="95" y1="55" x2="150" y2="25"/>
  <line x1="95" y1="55" x2="70" y2="85"/><line x1="150" y1="25" x2="170" y2="75"/><line x1="40" y1="30" x2="70" y2="85"/></g>
  <circle cx="40" cy="30" r="9" fill="#1F77B4"/><circle cx="95" cy="55" r="13" fill="#FF7F0E"/>
  <circle cx="150" cy="25" r="8" fill="#2CA02C"/><circle cx="70" cy="85" r="7" fill="#1F77B4"/>
  <circle cx="170" cy="75" r="9" fill="#9467BD"/></svg>'))
}

privacy_text <- function() {
  tagList(
    p(c2(t_("caring2 guarda los archivos que subes y los resultados que generas solo para que puedas trabajar con ellos."))),
    tags$ul(
      tags$li(t_("Tus proyectos solo los ves tú y las personas con las que los compartas.")),
      tags$li(t_("El equipo de administración ve tu nombre, correo, el espacio que usas y cuántas veces entras, pero no el contenido de tus datos.")),
      tags$li(t_("Los proyectos de invitado se borran automáticamente pasadas 24 horas.")),
      tags$li(t_("Puedes descargar o borrar tus proyectos y tu cuenta en cualquier momento desde «Mi cuenta».")),
      tags$li(t_("Los proyectos y documentos que borras pasan a la papelera y se eliminan del todo a los 30 días.")),
      tags$li(t_("Si creas un enlace público de un informe o presentación, quien tenga el enlace verá ese documento (no los datos). Puedes anularlo cuando quieras.")),
      tags$li(t_("No usamos analítica de terceros ni compartimos datos con nadie.")),
      tags$li(tags$strong(t_("Cookies: ")), t_("solo usamos cookies técnicas, imprescindibles para mantener tu sesión iniciada y recordar tu idioma. "),
              t_("No usamos cookies de análisis ni de publicidad, ni cargamos contenido de otras webs; por eso no hace falta pedirte permiso."))
    ),
    p(class = "small-2", t_("Si tus datos contienen información personal, eres responsable de tener la base legal para tratarlos (RGPD).")),
    p(class = "small-2", c2(t_("Responsable: equipo de caring2, proyecto netCoin (Universidad de Salamanca). Contacto: ")),
      tags$a(href = "mailto:gas@usal.es", "gas@usal.es"), ".")
  )
}
