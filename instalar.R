# Instala los paquetes que necesita caring2.
#
# En tu ordenador (desde la carpeta del proyecto):
#     Rscript instalar.R
# En el servidor (solo lo necesario para la aplicación, sin los paquetes de pruebas):
#     Rscript instalar.R --servidor
#
# Se usa el repositorio configurado en R (options("repos")) y, si no hay ninguno,
# CRAN. En Linux conviene usar Posit Package Manager, que da paquetes ya compilados:
#     Rscript -e 'options(repos = c(CRAN = "https://packagemanager.posit.co/cran/__linux__/noble/latest"))' ...
# (ver LEEME_ADMINISTRADOR.md en la carpeta de entrega).
#
# rD3plot, netCoin y mchaid se instalan desde GitHub (github.com/Modesto-Escobar), que va por
# delante de CRAN, y se actualizan cada vez que se ejecuta este script (también al
# arrancar con iniciar.R) si allí hay una versión más nueva. Sin conexión se sigue
# con la instalada.

servidor <- "--servidor" %in% commandArgs(trailingOnly = TRUE)

paquetes <- c(
  "shiny", "bslib", "DBI", "RSQLite", "sodium", "jsonlite", "uuid", "digest",
  "haven", "readxl", "data.table", "ggplot2", "sortable", "reactable",
  "officer", "flextable", "survey", "magick", "openxlsx", "zip", "plotly", "htmlwidgets", "lavaan", "base64enc", "webshot2", "chromote", "htmltools", "pkgload", "curl",
  "remotes"
)
# Los usa netCoin en la nube de puntos: otros planos (t-SNE, UMAP, NMF) y conglomerados
# PAM y jerárquico. Si no se instalan, caring2 funciona igual, sin esas opciones.
opcionales <- c("Rtsne", "uwot", "NMF", "cluster", "fpc", "dendextend", "mclust", "poLCA")
if (!servidor) {
  # solo para las pruebas automáticas
  paquetes <- c(paquetes, "testthat", "withr", "shinytest2", "writexl", "tibble")
}

repos <- getOption("repos")
if (is.null(repos) || !length(repos) || identical(unname(repos["CRAN"]), "@CRAN@")) {
  repos <- c(CRAN = Sys.getenv("CARING_REPOS", "https://cloud.r-project.org"))
}
instalado <- function(p) vapply(p, requireNamespace, logical(1), quietly = TRUE)

faltan <- paquetes[!instalado(paquetes)]
# versiones mínimas: si hay una más antigua instalada, se actualiza
minimas <- c(plotly = "4.11.0")
for (p in names(minimas)) {
  if (p %in% paquetes && !p %in% faltan && utils::packageVersion(p) < minimas[[p]]) faltan <- c(faltan, p)
}
if (length(faltan)) {
  message("Instalando: ", paste(faltan, collapse = ", "))
  # Con versiones de R que CRAN ya no compila (en Mac y Windows), el paquete ya compilado
  # puede ser mucho más antiguo que el último e incluso que el instalado. Los que tienen
  # versión mínima y no la alcanzan así se instalan desde el código fuente.
  fuente <- character()
  if (!identical(getOption("pkgType"), "source")) {
    bin <- tryCatch(utils::available.packages(repos = repos), error = function(e) NULL)
    for (p in intersect(names(minimas), faltan)) {
      v <- if (!is.null(bin) && p %in% rownames(bin)) bin[p, "Version"] else NA
      if (is.na(v) || package_version(v) < minimas[[p]]) fuente <- c(fuente, p)
    }
  }
  if (length(setdiff(faltan, fuente))) install.packages(setdiff(faltan, fuente), repos = repos)
  if (length(fuente)) install.packages(fuente, repos = repos, type = "source")
  aun <- faltan[!instalado(faltan)]
  for (p in intersect(names(minimas), setdiff(faltan, aun))) {
    if (utils::packageVersion(p) < minimas[[p]]) aun <- c(aun, paste0(p, " (>= ", minimas[[p]], ")"))
  }
  if (length(aun)) stop("No se han podido instalar: ", paste(aun, collapse = ", "),
                        ". Revisa los mensajes anteriores (suelen faltar librerías del sistema).")
} else {
  message("Todos los paquetes ya están instalados.")
}

# Opcionales: si alguno falla, se avisa y se sigue
faltan_op <- opcionales[!instalado(opcionales)]
if (length(faltan_op)) {
  message("Instalando (opcionales): ", paste(faltan_op, collapse = ", "))
  repos_op <- repos
  if ("NMF" %in% faltan_op) {
    # NMF necesita Biobase, que está en Bioconductor y no en CRAN
    if (!instalado("BiocManager")) try(install.packages("BiocManager", repos = repos))
    if (instalado("BiocManager")) {
      bioc <- BiocManager::repositories()
      repos_op <- c(repos, bioc[names(bioc) != "CRAN"])
    }
  }
  try(install.packages(faltan_op, repos = repos_op))
  aun <- faltan_op[!instalado(faltan_op)]
  if (length(aun)) message("Aviso: no se han podido instalar ", paste(aun, collapse = ", "),
                           ". caring2 funciona igual, pero la nube de puntos no ofrecerá los planos o ",
                           "conglomerados que dependen de ellos.")
}

# rD3plot y netCoin desde GitHub -----------------------------------------------------------
# Primero rD3plot, porque netCoin lo necesita.
github_version <- function(repo) {
  url <- paste0("https://raw.githubusercontent.com/", repo, "/main/DESCRIPTION")
  r <- tryCatch(curl::curl_fetch_memory(url, handle = curl::new_handle(timeout = 15, connecttimeout = 10)),
                error = function(e) NULL)
  if (is.null(r) || r$status_code != 200) return(NULL)
  v <- grep("^Version:", strsplit(rawToChar(r$content), "\n")[[1]], value = TRUE)
  if (!length(v)) return(NULL)
  tryCatch(package_version(trimws(sub("^Version:", "", v[1]))), error = function(e) NULL)
}
# Si no hay ninguna versión instalada y GitHub falla, se usa la de CRAN (desde el código
# fuente: los dos son solo R y así no se coge un compilado antiguo).
desde_cran <- function(pkg) {
  if (pkg == "mchaid") stop("No se ha podido instalar mchaid desde GitHub: comprueba la conexión.")
  message("Se instala ", pkg, " desde CRAN.")
  try(install.packages(pkg, repos = repos, type = "source"))
  if (!instalado(pkg)) stop("No se ha podido instalar ", pkg, ".")
}
desde_github <- function(repo) {
  pkg <- basename(repo)
  gh <- github_version(repo)
  actual <- if (instalado(pkg)) utils::packageVersion(pkg)
  if (is.null(gh)) {
    if (is.null(actual)) desde_cran(pkg)
    else message("No se puede consultar GitHub: se sigue con ", pkg, " ", actual, ".")
  } else if (is.null(actual) || actual < gh) {
    message("Instalando ", pkg, " ", gh, " desde GitHub", if (!is.null(actual)) paste0(" (había la ", actual, ")"), "…")
    tryCatch(remotes::install_github(repo, upgrade = "never", repos = repos, quiet = TRUE),
             error = function(e) message("Error al instalar ", pkg, " desde GitHub: ", conditionMessage(e)))
    # install_github() solo avisa si la instalación falla: se comprueba la versión que ha quedado
    nueva <- if (instalado(pkg)) utils::packageVersion(pkg)
    if (is.null(nueva)) desde_cran(pkg)
    else if (nueva < gh) message("Aviso: no se ha podido actualizar ", pkg, " desde GitHub (sigue la ", nueva, "). ",
                                 "Revisa los mensajes anteriores; caring2 arranca con la versión instalada.")
    else message(pkg, " ", nueva, " instalado.")
  } else {
    message(pkg, " ", actual, " está al día con GitHub.")
  }
}
desde_github("Modesto-Escobar/rD3plot")
desde_github("Modesto-Escobar/netCoin")
desde_github("Modesto-Escobar/mchaid")          # árbol de segmentación (CHAID/AID); no está en CRAN

if (is.null(chromote::find_chrome())) {
  message("Aviso: no se ha encontrado Google Chrome ni Chromium. caring2 funciona igual, ",
          "pero sin exportar a PDF ni generar las imágenes de las redes para PowerPoint/Word.")
}
