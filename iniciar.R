# ------------------------------------------------------------------------------
# Arranca caring2 en tu ordenador.
#
# Uso: abre este archivo y ejecútalo entero (en RStudio, botón "Source";
# en VS Code, Ctrl/Cmd + Mayús + S), o en la consola de R:
#     setwd("ruta/donde/esta/caring2")
#     source("iniciar.R")
#
# La primera vez instala los paquetes que falten (tarda unos minutos).
# Para parar la aplicación: tecla Esc en la consola de R.
# ------------------------------------------------------------------------------

# 1. Carpeta del programa: la carpeta actual (".").
#    Antes de ejecutar este script, sitúate en la carpeta de caring2 con setwd().
carpeta <- normalizePath(".")
if (!file.exists(file.path(carpeta, "DESCRIPTION")) || !file.exists(file.path(carpeta, "app.R"))) {
  stop("No encuentro la carpeta de caring2. Sitúate en ella con setwd(\"ruta/donde/esta/caring2\") ",
       "y vuelve a ejecutar source(\"iniciar.R\").")
}
setwd(carpeta)
message("Carpeta de caring2: ", carpeta)

# 2. Paquetes que falten
source(file.path(carpeta, "instalar.R"), local = TRUE)

# 3. Cargar el código de la aplicación
pkgload::load_all(carpeta, quiet = TRUE)

# 4. Arrancar y abrir en el navegador del sistema (ver R/iniciar.R).
#    Los paquetes ya se han actualizado en el paso 2.
iniciar(carpeta, actualizar = FALSE)
