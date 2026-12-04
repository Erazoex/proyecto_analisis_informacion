# Tablero de segmentación y pronóstico de gasto

Tablero interactivo en R Shiny con los resultados del proyecto MTIC410 (Grupo 4).

## Requisitos

- R 4.1 o más reciente.
- Paquetes del tablero (una sola vez):

  ```r
  install.packages(c("shiny", "bslib", "DT", "dplyr", "ggplot2", "jsonlite"))
  ```

## Ejecutar el tablero

Los datos del tablero ya están en `app/datos/`; no hace falta ejecutar otros scripts.

Cualquiera de estas dos opciones:

- Abrir RStudio en la raíz del repositorio y ejecutar:

  ```r
  shiny::runApp("app")
  ```

- Abrir `app/app.R` en RStudio y presionar **Run App**.

No usar `source("app/app.R")` desde la raíz: el tablero busca sus archivos en `datos/`, relativo a la carpeta `app/`.

El tablero lee estos cinco archivos de `app/datos/`: `clientes_scored.rds`, `perfil_segmentos.csv`, `metricas_modelos.csv`, `alternativas_agrupacion.csv` y `metadatos.json`.

## Regenerar los datos del tablero (opcional)

Solo si cambian los datos o los modelos. Desde la raíz del repositorio, en este orden:

```r
install.packages(c("readxl", "stringr", "readr", "tidyr", "scales", "rpart", "cluster",
                   "glmnet", "ranger", "xgboost", "patchwork"))

source("06_modelos_provisional.R")  # segmentos y archivos base del tablero
                                    # (si falta datos_clientes.rds, ejecuta antes limpieza_datos.R)
source("08_modelo_prediccion.R")    # modelos de predicción; actualiza pronósticos y métricas
source("07_relaciones_hito4.R")     # tablas y figuras de relaciones para el informe
```

`08_modelo_prediccion.R` debe ejecutarse siempre después de `06_modelos_provisional.R`: si solo se ejecuta `06`, el tablero vuelve a los modelos provisionales.
