# =============================================================================
# publicar.R — Publica el tablero en shinyapps.io
# Proyecto MTIC410 · Grupo 4
#
# Antes, una sola vez por equipo:
#   1. Crear una cuenta en https://www.shinyapps.io
#   2. En shinyapps.io: Account → Tokens → Show → Copy to clipboard
#   3. Pegar en la consola de R el comando copiado: rsconnect::setAccountInfo(...)
#      (el token es personal: no lo guarde en este archivo ni en el repositorio)
#
# Uso, desde la raíz del repositorio:
#   source("app/publicar.R")
# =============================================================================

if (!requireNamespace("rsconnect", quietly = TRUE)) install.packages("rsconnect")

NOMBRE_APP <- "mtic410-grupo4-clientes"   # forma parte del enlace público
dir_app <- if (dir.exists("app")) "app" else "."

# 1. Hay una cuenta configurada en este equipo
cuentas <- rsconnect::accounts()
if (is.null(cuentas) || nrow(cuentas) == 0)
  stop("No hay una cuenta de shinyapps.io configurada. Ejecute primero rsconnect::setAccountInfo(...) ",
       "con el comando que copia desde shinyapps.io (Account → Tokens).")

# 2. Están los cinco archivos del contrato
necesarios <- file.path(dir_app, "datos", c("clientes_scored.rds", "perfil_segmentos.csv",
                                            "metricas_modelos.csv", "alternativas_agrupacion.csv",
                                            "metadatos.json"))
faltan <- necesarios[!file.exists(necesarios)]
if (length(faltan) > 0)
  stop("Faltan archivos del tablero: ", paste(basename(faltan), collapse = ", "),
       ". Ejecute antes 06_modelos_provisional.R (o los scripts finales).")

meta <- jsonlite::fromJSON(file.path(dir_app, "datos", "metadatos.json"))
if (isTRUE(meta$provisional))
  message("Aviso: los archivos de app/datos/ son PROVISIONALES; el tablero mostrará la franja amarilla.")

# 3. Publicar solo lo que necesita el tablero
rsconnect::deployApp(
  appDir = dir_app,
  appName = NOMBRE_APP,
  appTitle = "MTIC410 Grupo 4 · Segmentos y pronóstico de gasto",
  appFiles = c("app.R", file.path("datos", basename(necesarios))),
  forceUpdate = TRUE,
  launch.browser = TRUE
)

message("Publicado. Enlace: https://", cuentas$name[1], ".shinyapps.io/", NOMBRE_APP, "/")
