
# ==========================================
# 5. AGRUPACION DE CLIENTES - K-MEANS
# ==========================================

# Cargar librerias
library(tidyverse)

# Cargar datos preparados
datos <- readRDS("datos_clientes.rds")

# Revisar dimensiones
cat("Numero de clientes:", nrow(datos), "\n")
cat("Numero de variables:", ncol(datos), "\n")

# Revisar estructura
str(datos)

# Revisar valores faltantes
cat("\nValores faltantes por variable:\n")
print(colSums(is.na(datos)))

# Revisar variables numericas
variables_numericas <- datos %>%
  select(where(is.numeric))

cat("\nResumen de variables numericas:\n")
summary(variables_numericas)

# ==========================================
# FIN DE LA REVISION INICIAL
# ==========================================


# ==========================================
# PASO 2. REVISION DE VARIABLES PARA K-MEANS
# ==========================================

# Variables candidatas para la agrupacion
variables <- datos %>%
  select(
    recencia_dias,
    frecuencia,
    valor_monetario_gbp,
    ticket_promedio_gbp,
    unidades,
    productos_distintos,
    antiguedad_dias,
    meses_activos,
    tasa_cancelacion
  )

# Estadisticas de las variables
estadisticas <- data.frame(
  Variable = names(variables),
  Minimo = sapply(variables, min),
  Q1 = sapply(variables, quantile, probs = 0.25),
  Mediana = sapply(variables, median),
  Media = sapply(variables, mean),
  Q3 = sapply(variables, quantile, probs = 0.75),
  Maximo = sapply(variables, max),
  Desviacion = sapply(variables, sd),
  Asimetria = sapply(variables, function(x) {
    mean((x - mean(x))^3) / sd(x)^3
  })
)

# Redondear solamente columnas numericas
estadisticas_redondeadas <- estadisticas %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

cat("\nESTADISTICAS DE VARIABLES:\n")
print(estadisticas_redondeadas)

# Revisar valores negativos
cat("\nVALORES NEGATIVOS POR VARIABLE:\n")
print(sapply(variables, function(x) sum(x < 0)))

# Revisar correlaciones entre variables
cat("\nCORRELACIONES DE SPEARMAN:\n")
print(round(cor(variables, method = "spearman"), 2))

# ==========================================
# FIN DEL PASO 2
# ==========================================

# ==========================================
# PASO 3. TRANSFORMACION Y ESTANDARIZACION
# ==========================================

# Seleccionar las siete variables definitivas
datos_agrupacion <- datos %>%
  select(
    customer_id,
    gasto_futuro_gbp,
    recencia_dias,
    frecuencia,
    valor_monetario_gbp,
    ticket_promedio_gbp,
    productos_distintos,
    antiguedad_dias,
    tasa_cancelacion
  )

# Aplicar transformaciones
variables_transformadas <- datos_agrupacion %>%
  transmute(
    recencia_dias = recencia_dias,
    frecuencia = log1p(frecuencia),
    
    valor_monetario_gbp =
      sign(valor_monetario_gbp) *
      log1p(abs(valor_monetario_gbp)),
    
    ticket_promedio_gbp =
      sign(ticket_promedio_gbp) *
      log1p(abs(ticket_promedio_gbp)),
    
    productos_distintos = log1p(productos_distintos),
    antiguedad_dias = antiguedad_dias,
    tasa_cancelacion = tasa_cancelacion
  )

# Estandarizar las variables
datos_kmeans <- as.data.frame(scale(variables_transformadas))

# Verificar resultados
cat("\nRESUMEN DE VARIABLES ESTANDARIZADAS:\n")
print(summary(datos_kmeans))

cat("\nMEDIAS DE LAS VARIABLES:\n")
print(round(sapply(datos_kmeans, mean), 4))

cat("\nDESVIACIONES ESTANDAR:\n")
print(round(sapply(datos_kmeans, sd), 4))

cat("\nVALORES FALTANTES:\n")
print(colSums(is.na(datos_kmeans)))

# Conservar identificador y gasto futuro para
# caracterizar los grupos posteriormente
datos_agrupacion_preparados <- bind_cols(
  datos_agrupacion %>%
    select(customer_id, gasto_futuro_gbp),
  as_tibble(datos_kmeans)
)

# Guardar conjunto preparado
saveRDS(
  datos_agrupacion_preparados,
  "datos_agrupacion_preparados.rds"
)

cat("\nPreparacion de variables completada.\n")
cat("Clientes:", nrow(datos_kmeans), "\n")
cat("Variables para K-means:", ncol(datos_kmeans), "\n")

# ==========================================
# FIN DEL PASO 3
# ==========================================

# ==========================================
# PASO 4. EVALUACION DEL NUMERO DE GRUPOS
# ==========================================

# Instalar cluster si no esta disponible
if (!requireNamespace("cluster", quietly = TRUE)) {
  install.packages("cluster")
}

library(cluster)
library(ggplot2)

# Definir valores de K que se evaluaran
set.seed(2026)

valores_k <- 2:8

# Calcular matriz de distancias
distancias <- dist(datos_kmeans, method = "euclidean")

# Crear tabla para almacenar resultados
resultados_k <- data.frame(
  K = valores_k,
  WSS = NA_real_,
  Silueta = NA_real_
)

# Evaluar cada cantidad de grupos
for (i in seq_along(valores_k)) {
  
  k <- valores_k[i]
  
  modelo <- kmeans(
    datos_kmeans,
    centers = k,
    nstart = 50,
    iter.max = 100
  )
  
  # Metodo del codo
  resultados_k$WSS[i] <- modelo$tot.withinss
  
  # Coeficiente de silueta
  sil <- silhouette(
    modelo$cluster,
    distancias
  )
  
  resultados_k$Silueta[i] <- mean(sil[, 3])
  
  cat("Evaluado K =", k, "\n")
}

# Mostrar resultados
cat("\nRESULTADOS DE EVALUACION:\n")
print(resultados_k)

# ==========================================
# GRAFICA DEL METODO DEL CODO
# ==========================================

grafica_codo <- ggplot(
  resultados_k,
  aes(x = K, y = WSS)
) +
  geom_line() +
  geom_point(size = 3) +
  scale_x_continuous(breaks = valores_k) +
  labs(
    title = "Metodo del codo",
    x = "Numero de grupos (K)",
    y = "Suma de cuadrados dentro de los grupos"
  ) +
  theme_minimal()

print(grafica_codo)

ggsave(
  "metodo_codo.png",
  grafica_codo,
  width = 8,
  height = 5,
  dpi = 300
)

# ==========================================
# GRAFICA DEL COEFICIENTE DE SILUETA
# ==========================================

grafica_silueta <- ggplot(
  resultados_k,
  aes(x = K, y = Silueta)
) +
  geom_line() +
  geom_point(size = 3) +
  scale_x_continuous(breaks = valores_k) +
  labs(
    title = "Coeficiente de silueta",
    x = "Numero de grupos (K)",
    y = "Silueta promedio"
  ) +
  theme_minimal()

print(grafica_silueta)

ggsave(
  "metodo_silueta.png",
  grafica_silueta,
  width = 8,
  height = 5,
  dpi = 300
)

# Guardar resultados
write.csv(
  resultados_k,
  "resultados_evaluacion_k.csv",
  row.names = FALSE
)

cat("\nEvaluacion de K completada.\n")
cat("Archivos generados:\n")
cat("- metodo_codo.png\n")
cat("- metodo_silueta.png\n")
cat("- resultados_evaluacion_k.csv\n")

# ==========================================
# FIN DEL PASO 4
# ==========================================


# ==========================================
# PASO 5. COMPARACION DE AGRUPACIONES
# ==========================================

set.seed(2026)

# Valores de K candidatos
k_candidatos <- c(2, 4, 5)

# Crear lista para guardar los modelos
modelos_candidatos <- list()

# Variables originales para interpretar los grupos
datos_perfil <- datos %>%
  select(
    customer_id,
    recencia_dias,
    frecuencia,
    valor_monetario_gbp,
    ticket_promedio_gbp,
    productos_distintos,
    antiguedad_dias,
    tasa_cancelacion,
    gasto_futuro_gbp
  )

# Evaluar cada modelo candidato
for (k in k_candidatos) {
  
  cat("\n====================================\n")
  cat("EVALUACION DEL MODELO K =", k, "\n")
  cat("====================================\n")
  
  modelo <- kmeans(
    datos_kmeans,
    centers = k,
    nstart = 100,
    iter.max = 200
  )
  
  modelos_candidatos[[as.character(k)]] <- modelo
  
  # Incorporar los grupos a los datos originales
  datos_perfil$grupo <- factor(modelo$cluster)
  
  # Tamaño de los grupos
  tamanos <- datos_perfil %>%
    count(grupo, name = "clientes") %>%
    mutate(
      porcentaje = round(clientes / sum(clientes) * 100, 2)
    )
  
  cat("\nTAMANO DE LOS GRUPOS:\n")
  print(tamanos)
  
  # Perfil de cada grupo mediante medianas
  perfil <- datos_perfil %>%
    group_by(grupo) %>%
    summarise(
      clientes = n(),
      recencia_mediana = median(recencia_dias),
      frecuencia_mediana = median(frecuencia),
      valor_monetario_mediana = median(valor_monetario_gbp),
      ticket_mediano = median(ticket_promedio_gbp),
      productos_mediana = median(productos_distintos),
      antiguedad_mediana = median(antiguedad_dias),
      cancelacion_mediana = median(tasa_cancelacion),
      gasto_futuro_mediano = median(gasto_futuro_gbp),
      porcentaje_compra_futura =
        mean(gasto_futuro_gbp > 0) * 100,
      .groups = "drop"
    )
  
  cat("\nPERFIL DE LOS GRUPOS:\n")

  # Redondear solamente las columnas numericas
  perfil_redondeado <- perfil %>%
    mutate(
      across(where(is.numeric), ~ round(.x, 2))
    )
  
  print(
    as.data.frame(perfil_redondeado),
    row.names = FALSE
  )
  
  # Guardar perfil de cada alternativa
  write.csv(
    perfil,
    paste0("perfil_k", k, ".csv"),
    row.names = FALSE
  )
}

# ==========================================
# FIN DEL PASO 5
# ==========================================


# ==========================================
# PASO 6. REVISION DEL GRUPO PEQUENO
# ==========================================

set.seed(2026)

modelo_k4 <- kmeans(
  datos_kmeans,
  centers = 4,
  nstart = 100,
  iter.max = 200
)

revision_k4 <- datos %>%
  mutate(grupo = factor(modelo_k4$cluster)) %>%
  filter(grupo == names(which.min(table(modelo_k4$cluster)))) %>%
  select(
    customer_id,
    valor_monetario_gbp,
    ticket_promedio_gbp,
    frecuencia,
    tasa_cancelacion,
    gasto_futuro_gbp
  )

cat("\nREVISION DEL GRUPO MAS PEQUENO EN K = 4:\n")
cat("Cantidad de clientes:", nrow(revision_k4), "\n")

print(summary(revision_k4))

cat("\nPrimeros registros del grupo:\n")
print(head(revision_k4, 15))

# Guardar resultados
write.csv(
  revision_k4,
  "revision_grupo_pequeno_k4.csv",
  row.names = FALSE
)

# ==========================================
# FIN DEL PASO 6
# ==========================================


# ==========================================
# PASO 7. MODELO FINAL DE AGRUPACION K = 5
# ==========================================

set.seed(2026)

# Construir modelo final
modelo_final <- kmeans(
  datos_kmeans,
  centers = 5,
  nstart = 100,
  iter.max = 200
)

# Agregar grupo a cada cliente
datos_agrupados <- datos %>%
  mutate(
    grupo = factor(modelo_final$cluster)
  )

# ------------------------------------------
# 7.1. Tamaño de los grupos
# ------------------------------------------

tamano_grupos_final <- datos_agrupados %>%
  count(grupo, name = "clientes") %>%
  mutate(
    porcentaje = round(clientes / sum(clientes) * 100, 2)
  )

cat("\nTAMANO DE LOS GRUPOS FINALES:\n")
print(tamano_grupos_final)

# ------------------------------------------
# 7.2. Perfil de los grupos
# ------------------------------------------

perfil_final <- datos_agrupados %>%
  group_by(grupo) %>%
  summarise(
    clientes = n(),
    recencia_mediana = median(recencia_dias),
    frecuencia_mediana = median(frecuencia),
    valor_monetario_mediano = median(valor_monetario_gbp),
    ticket_mediano = median(ticket_promedio_gbp),
    productos_mediana = median(productos_distintos),
    antiguedad_mediana = median(antiguedad_dias),
    cancelacion_mediana = median(tasa_cancelacion),
    gasto_futuro_mediano = median(gasto_futuro_gbp),
    porcentaje_compra_futura = mean(gasto_futuro_gbp > 0) * 100,
    .groups = "drop"
  ) %>%
  mutate(
    across(where(is.numeric), ~ round(.x, 2))
  )

cat("\nPERFIL FINAL DE LOS GRUPOS:\n")
print(as.data.frame(perfil_final), row.names = FALSE)

# ------------------------------------------
# 7.3. Guardar resultados
# ------------------------------------------

write.csv(
  datos_agrupados,
  "clientes_agrupados_k5.csv",
  row.names = FALSE
)

write.csv(
  tamano_grupos_final,
  "tamano_grupos_k5.csv",
  row.names = FALSE
)

write.csv(
  perfil_final,
  "perfil_final_k5.csv",
  row.names = FALSE
)

# ------------------------------------------
# 7.4. Visualizacion mediante PCA
# ------------------------------------------

pca <- prcomp(
  datos_kmeans,
  center = FALSE,
  scale. = FALSE
)

datos_pca <- as.data.frame(pca$x[, 1:2]) %>%
  mutate(
    grupo = factor(modelo_final$cluster)
  )

porcentaje_varianza <- round(
  summary(pca)$importance[2, 1:2] * 100,
  2
)

grafico_pca <- ggplot(
  datos_pca,
  aes(x = PC1, y = PC2, color = grupo)
) +
  geom_point(alpha = 0.5, size = 1.5) +
  labs(
    title = "Segmentacion de clientes mediante K-means",
    subtitle = "Visualizacion de los cinco grupos mediante PCA",
    x = paste0("Componente principal 1 (", porcentaje_varianza[1], "%)"),
    y = paste0("Componente principal 2 (", porcentaje_varianza[2], "%)"),
    color = "Grupo"
  ) +
  theme_minimal()

print(grafico_pca)

ggsave(
  "visualizacion_grupos_k5.png",
  plot = grafico_pca,
  width = 9,
  height = 6,
  dpi = 300
)

cat("\nMODELO FINAL K = 5 COMPLETADO.\n")
cat("Archivos generados:\n")
cat("- clientes_agrupados_k5.csv\n")
cat("- tamano_grupos_k5.csv\n")
cat("- perfil_final_k5.csv\n")
cat("- visualizacion_grupos_k5.png\n")

