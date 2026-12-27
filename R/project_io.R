# Exportar e importar un proyecto completo ---------------------------------------------------
# Archivo .caring (un zip) con: datos originales, archivos unidos, historial de cambios,
# resultados, informes e imágenes. Al importar se trata como un archivo de fuera:
#   - solo se aceptan nombres de archivo esperados, sin rutas, y con tamaño limitado;
#   - nunca se usa readRDS() ni load() con lo que llega: el historial y los resultados van en JSON y
#     solo se aceptan si contienen datos (texto, números, listas), nunca código; y los datos
#     (originales y anexos) no pueden estar en formato R (.rds, .RData, .rda), porque leerlos
#     ejecuta lo que lleven. Al exportar, los datos en formato R se pasan a .sav;
#   - las páginas HTML de las redes no se importan: se vuelven a generar con netCoin;
#   - las imágenes solo pueden ser PNG, JPG, GIF o WebP (no SVG);
#   - los informes se reconstruyen con clean_document() (report.R): solo valores válidos. El texto
#     se conserva como texto y se escapa al exportar; no se «limpia» con expresiones regulares.

project_format <- "caring2-proyecto"

# Datos en formato R: readRDS()/load() deserializan objetos de R arbitrarios (y R ha tenido CVE
# por ello). No entran en un .caring; los demás formatos de datos sí.
formatos_r <- c("rds", "rdata", "rda")
formatos_proyecto <- setdiff(names(formatos_admitidos), formatos_r)

# Datos de un proyecto en formato R → .sav, para que el .caring se pueda importar. Conserva nombres
# (aunque lleven ñ o acentos), etiquetas y tipos; los pasos del historial siguen valiendo.
datos_r_a_sav <- function(path, destino) {
  d <- read_any_app(path)                       # en el servidor no se abren archivos de R
  tryCatch(haven::write_sav(datos_a_haven(d, ascii = FALSE), destino),
           error = function(e) stop(t_("No se pueden exportar los datos de este proyecto, que están en formato R: %s Conviértelos a .sav o .csv.", conditionMessage(e)), call. = FALSE))
  invisible(destino)
}

# JSON con tipos de R exactos (jsonlite::serializeJSON) y comprobación de que solo hay datos.
to_json_data <- function(x) jsonlite::serializeJSON(x, digits = NA)

from_json_data <- function(txt) {
  tipos_ok <- c("list", "character", "double", "integer", "logical", "NULL", "complex")
  check <- function(node) {
    if (is.list(node)) {
      if (!is.null(node$type) && is.character(node$type) && !node$type %in% tipos_ok) {
        stop(t_("El archivo contiene un tipo de dato no permitido (%s).", node$type))
      }
      for (k in node) check(k)
    }
  }
  raw <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  check(raw)
  jsonlite::unserializeJSON(txt)
}

export_project <- function(con, project_id, file) {
  dir <- project_path(con, project_id)
  p <- get_project(con, project_id)
  tmp <- tempfile("exp-"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  writeLines(jsonlite::toJSON(list(formato = project_format, version = 1, nombre = p$nombre, archivo = p$archivo,
                                   exportado = now_utc()), auto_unbox = TRUE, pretty = TRUE),
             file.path(tmp, "proyecto.json"), useBytes = TRUE)
  orig <- project_original(dir)
  if (file_ext(orig) %in% formatos_r) datos_r_a_sav(orig, file.path(tmp, "original.sav"))
  else file.copy(orig, file.path(tmp, basename(orig)))
  recipe <- read_recipe(dir)
  if (dir.exists(annex_dir(dir))) {
    dir.create(file.path(tmp, "anexos"))
    renombrados <- list()                    # anexo en formato R → el mismo con .sav (y los pasos que lo usan)
    for (a in list.files(annex_dir(dir), full.names = TRUE)) {
      if (file_ext(a) %in% formatos_r) {
        nuevo <- paste0(tools::file_path_sans_ext(basename(a)), ".sav")
        datos_r_a_sav(a, file.path(tmp, "anexos", nuevo))
        renombrados[[basename(a)]] <- nuevo
      } else file.copy(a, file.path(tmp, "anexos"))
    }
    recipe <- lapply(recipe, function(s) {
      if (is.character(s$file) && !is.null(renombrados[[s$file]])) s$file <- renombrados[[s$file]]
      s
    })
  }
  writeLines(to_json_data(recipe), file.path(tmp, "receta.json"), useBytes = TRUE)
  dir.create(file.path(tmp, "resultados"))
  for (f in list.files(file.path(dir, "resultados"), pattern = "\\.rds$", full.names = TRUE)) {
    r <- readRDS(f)                              # archivo propio del servidor: es de confianza
    r$object$plot <- NULL
    id <- tools::file_path_sans_ext(basename(f))
    writeLines(to_json_data(r), file.path(tmp, "resultados", paste0(id, ".json")), useBytes = TRUE)
    png <- file.path(dir, "resultados", paste0(id, ".png"))
    if (file.exists(png)) file.copy(png, file.path(tmp, "resultados", basename(png)))
  }
  inf <- file.path(dir, "informes")
  if (dir.exists(inf)) {
    dir.create(file.path(tmp, "informes", "img"), recursive = TRUE)
    file.copy(list.files(inf, pattern = "\\.json$", full.names = TRUE), file.path(tmp, "informes"))
    imgs <- list.files(file.path(inf, "img"), full.names = TRUE)
    if (length(imgs)) file.copy(imgs, file.path(tmp, "informes", "img"))
  }
  if (file.exists(file)) unlink(file)
  zip::zip(file, files = list.files(tmp, recursive = TRUE), root = tmp, mode = "mirror")
  invisible(file)
}

# Nombres de archivo que se aceptan dentro de un .caring
import_patterns <- c(
  "^proyecto\\.json$",
  paste0("^original\\.(", paste(formatos_proyecto, collapse = "|"), ")$"),
  "^receta\\.json$",
  paste0("^anexos/[a-f0-9]{8,40}\\.(", paste(formatos_proyecto, collapse = "|"), ")$"),
  "^resultados/[a-f0-9]{6,40}\\.(json|png)$",
  "^informes/[a-f0-9]{1,64}\\.json$",
  "^informes/img/[A-Za-z0-9_.-]{1,100}\\.(png|jpe?g|gif|webp)$"
)

# Los .caring anteriores a «actividad» pueden tener pasos que usan laboral o profesional,
# que la armonización del CIS ya no crea. Quita esos pasos y los que dependen de ellos.
# Devuelve list(recipe, datos, quitados), o NULL si el historial falla por otra cosa.
recipe_sin_antiguas <- function(d, recipe, dir) {
  perdidas <- c("laboral", "profesional")
  usa <- function(s) {
    refs <- c(unlist(s, use.names = FALSE), names(s$labels))
    any(vapply(perdidas, function(v) any(grepl(paste0("(^|[^[:alnum:]_.])", v, "($|[^[:alnum:]_.])"), refs)), logical(1)))
  }
  hay_cis <- FALSE
  buenos <- quitados <- list()
  for (s in recipe) {
    r <- tryCatch(apply_recipe(d, list(s), dir), error = function(e) e)
    if (!inherits(r, "error")) {
      d <- r
      buenos <- c(buenos, list(s))
      hay_cis <- hay_cis || identical(s$op, "cis")
    } else if (hay_cis && usa(s)) {
      quitados <- c(quitados, list(s))
      perdidas <- union(perdidas, setdiff(c(s$to, s$name), names(d)))   # lo que ese paso creaba
    } else return(NULL)
  }
  if (!length(quitados)) return(NULL)
  list(recipe = buenos, datos = d, quitados = vapply(quitados, step_label, ""))
}

import_project <- function(con, user, zip_path, nombre = NULL, storage = caring_config()$storage) {
  fail <- function(msg) list(ok = FALSE, error = msg)
  lst <- tryCatch(zip::zip_list(zip_path), error = function(e) NULL)
  if (is.null(lst) || !nrow(lst)) return(fail(t_("El archivo no es un proyecto de caring2 (.caring).")))
  lst <- data.frame(Name = lst$filename, Length = lst$uncompressed_size, stringsAsFactors = FALSE)
  lst <- lst[!grepl("/$", lst$Name), , drop = FALSE]                   # carpetas
  en_r <- lst$Name[grepl("^(original|anexos/[^/]+)\\.(rds|rdata|rda)$", lst$Name, ignore.case = TRUE)]
  if (length(en_r)) return(fail(paste0(t_("Este proyecto lleva datos en formato R (%s). ", paste(utils::head(en_r, 3), collapse = ", ")),
    t_("Por seguridad no se importan los archivos .rds, .RData ni .rda. Vuelve a exportar el proyecto con una versión actualizada "),
    t_("de caring2, o convierte esos datos a .sav o .csv."))))
  bad <- lst$Name[!vapply(lst$Name, function(n) any(vapply(import_patterns, grepl, logical(1), n, perl = TRUE)), logical(1))]
  if (length(bad)) return(fail(t_("El proyecto contiene archivos no admitidos: %s.", paste(utils::head(bad, 3), collapse = ", "))))
  if (!"proyecto.json" %in% lst$Name || !any(grepl("^original\\.", lst$Name))) return(fail(t_("Al proyecto le faltan los datos originales.")))
  total <- sum(lst$Length)
  max_total <- as.numeric(get_setting(con, "max_mb")) * 1024^2 * 4
  if (total > max_total) return(fail(t_("El proyecto ocupa %s descomprimido: es demasiado grande.", fmt_bytes(total))))
  if (user_bytes(con, user$id) + total > user_quota_mb(con, user) * 1024^2) {
    return(fail(t_("No queda espacio en tu cuenta. Borra algún proyecto o pide más cuota.")))
  }
  tmp <- tempfile("imp-"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  zip::unzip(zip_path, files = lst$Name, exdir = tmp)
  meta <- tryCatch(jsonlite::fromJSON(file.path(tmp, "proyecto.json")), error = function(e) NULL)
  if (!identical(meta$formato, project_format)) return(fail(t_("El archivo no es un proyecto de caring2.")))
  orig <- list.files(tmp, pattern = "^original\\.", full.names = TRUE)[1]
  d <- tryCatch(read_any(orig), error = function(e) e)
  if (inherits(d, "error")) return(fail(t_("No se han podido leer los datos del proyecto: %s", error_es(d))))
  recipe <- list()
  if (file.exists(file.path(tmp, "receta.json"))) {
    recipe <- tryCatch(from_json_data(paste(readLines(file.path(tmp, "receta.json"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")),
                       error = function(e) e)
    if (inherits(recipe, "error") || !is.list(recipe)) return(fail(t_("El historial de cambios del proyecto no es válido.")))
  }

  id <- new_id()
  dir <- file.path(user_dir(user$id, storage), "projects", id)
  for (sub in c("resultados", "redes", "informes/img")) dir.create(file.path(dir, sub), recursive = TRUE)
  ok <- FALSE
  on.exit(if (!ok) unlink(dir, recursive = TRUE), add = TRUE)
  file.copy(orig, file.path(dir, basename(orig)))
  if (dir.exists(file.path(tmp, "anexos"))) {
    dir.create(annex_dir(dir))
    file.copy(list.files(file.path(tmp, "anexos"), full.names = TRUE), annex_dir(dir))
  }
  # La receta tiene que poder aplicarse a los datos
  chk <- tryCatch(apply_recipe(d, recipe, dir), error = function(e) e)
  nota <- NULL
  if (inherits(chk, "error")) {
    arreglo <- recipe_sin_antiguas(d, recipe, dir)
    if (is.null(arreglo)) return(fail(t_("El historial de cambios no se puede aplicar a los datos: %s", error_es(chk))))
    recipe <- arreglo$recipe
    chk <- arreglo$datos
    nota <- paste0(t_("El proyecto usaba las variables «laboral» o «profesional», que ahora se reúnen en «actividad». "),
                   t_("No se han aplicado estos cambios: "), paste(arreglo$quitados, collapse = "; "), ". ",
                   t_("Vuelve a hacerlos con «actividad» y revisa los análisis e informes que dependieran de ellos."))
  }
  write_recipe(dir, recipe)

  # Resultados (las redes se vuelven a dibujar)
  for (f in list.files(file.path(tmp, "resultados"), pattern = "\\.json$", full.names = TRUE)) {
    r <- tryCatch(from_json_data(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")), error = function(e) NULL)
    rid <- tools::file_path_sans_ext(basename(f))
    if (!is.list(r) || !identical(r$id, rid)) next
    r$title <- clean_title(r$title)
    r$html <- NULL
    png <- file.path(tmp, "resultados", paste0(rid, ".png"))
    if (identical(r$kind, "red") && !is.null(r$object$spec)) {
      h <- file.path(dir, "resultados", paste0(rid, ".html"))
      net <- tryCatch(suppressWarnings(suppressMessages(net_build(chk, r$object$spec))), error = function(e) NULL)
      if (!is.null(net) && isTRUE(tryCatch({ net_render_html(net, h); TRUE }, error = function(e) FALSE))) r$html <- basename(h)
    }
    if (file.exists(png)) file.copy(png, file.path(dir, "resultados", basename(png)))
    saveRDS(r, file.path(dir, "resultados", paste0(rid, ".rds")))
  }
  # Informes e imágenes
  for (f in list.files(file.path(tmp, "informes"), pattern = "\\.json$", full.names = TRUE)) {
    # clean_document() reconstruye el documento solo con valores válidos (colores, números, listas cerradas…)
    doc <- tryCatch(clean_document(jsonlite::fromJSON(f, simplifyVector = FALSE)), error = function(e) NULL)
    if (is.null(doc) || !identical(doc$id, tools::file_path_sans_ext(basename(f)))) next
    writeLines(jsonlite::toJSON(doc, auto_unbox = TRUE, null = "null", digits = NA),
               file.path(dir, "informes", basename(f)), useBytes = TRUE)
  }
  imgs <- list.files(file.path(tmp, "informes", "img"), full.names = TRUE)
  if (length(imgs)) file.copy(imgs, file.path(dir, "informes", "img"))

  nombre <- trimws(nombre %||% meta$nombre %||% tools::file_path_sans_ext(basename(zip_path)))
  if (!nzchar(nombre)) nombre <- t_("Proyecto importado")
  db_run(con, "INSERT INTO projects (id, owner_id, nombre, archivo, n_casos, n_vars, bytes, creado, modificado)
               VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)",
         list(id, user$id, nombre, as.character(meta$archivo %||% basename(orig)), nrow(chk), ncol(chk),
              dir_bytes(dir), now_utc(), now_utc()))
  audit(con, user$id, "proyecto_importado", id)
  ok <- TRUE
  list(ok = TRUE, id = id, nota = nota)
}
