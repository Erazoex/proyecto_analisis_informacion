# =============================================================================
# PROPÓSITO
#   Genera, los 5 archivos que lee la app Shiny
#   (app/datos/). Sirve para construir y probar el tablero 
#
# EJECUCIÓN (desde la raíz del repositorio):
#   Rscript 06_modelos_provisional.R
#   Si falta datos_clientes.rds, ejecuta antes limpieza_datos.R automáticamente.
#
# ENTRADAS : datos_clientes.rds
#            online_retail_ii.rds
# SALIDAS  : app/datos/clientes_scored.rds
#            app/datos/perfil_segmentos.csv
#            app/datos/metricas_modelos.csv
#            app/datos/alternativas_agrupacion.csv
#            app/datos/metadatos.json
# =============================================================================

paquetes <- c("dplyr", "readr", "jsonlite", "rpart", "cluster", "stringr")
faltantes <- paquetes[!sapply(paquetes, requireNamespace, quietly = TRUE)]
if (length(faltantes) > 0) install.packages(faltantes, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(jsonlite)
  library(rpart); library(cluster); library(stringr)
})

SEMILLA <- 2026

RESULTADOS_PROVISIONALES <- FALSE
dir_salida <- file.path("app", "datos")
dir.create(dir_salida, recursive = TRUE, showWarnings = FALSE)


if (!file.exists("datos_clientes.rds")) {
  message("No se encontró datos_clientes.rds: ejecutando limpieza_datos.R (puede tardar ~30 s)...")
  source("limpieza_datos.R", local = new.env())
  if (!file.exists("datos_clientes.rds")) stop("limpieza_datos.R no generó datos_clientes.rds")
}
d <- readRDS("datos_clientes.rds")

# -----------------------------------------------------------------------------
# 1. Línea base definida en el Hito 2:
#    gasto neto del cliente en los últimos 6 meses de la ventana de observación
#    (01/12/2010 – 31/05/2011), con las mismas reglas de limpieza del proyecto.
# -----------------------------------------------------------------------------
if (file.exists("online_retail_ii.rds")) {
  tx <- readRDS("online_retail_ii.rds") |>
    distinct() |>
    filter(!is.na(customer_id), str_trim(customer_id) != "") |>
    mutate(invoice = str_trim(as.character(invoice)),
           es_cancelacion = str_starts(invoice, "C"),
           fecha = as.Date(invoice_date),
           importe_linea = quantity * price) |>
    filter(price > 0, (quantity > 0 | es_cancelacion))
  base6m <- tx |>
    filter(fecha >= as.Date("2010-12-01"), fecha <= as.Date("2011-05-31")) |>
    group_by(customer_id) |>
    summarise(gasto_ult6m_gbp = sum(importe_linea), .groups = "drop")
  d <- d |>
    left_join(base6m, by = "customer_id") |>
    mutate(gasto_ult6m_gbp = pmax(coalesce(gasto_ult6m_gbp, 0), 0))
  fuente_linea_base <- "Gasto neto dic-2010 a may-2011 (definición del Hito 2)"
  rm(tx)
} else {
  warning("No se encontró online_retail_ii.rds: la línea base se aproxima como valor_monetario / 3")
  d <- d |> mutate(gasto_ult6m_gbp = pmax(valor_monetario_gbp / 3, 0))
  fuente_linea_base <- "Aproximación: valor monetario / 3 (falta online_retail_ii.rds)"
}

NIVELES_REGION <- c("Reino Unido", "Resto Europa", "Fuera Europa")
# Regla corregida: Czech Republic es "Resto Europa" (en limpieza_datos.R quedó como "Fuera Europa")
d <- d |> mutate(region = ifelse(pais == "Czech Republic", "Resto Europa", as.character(region)),
                 region = factor(region, levels = NIVELES_REGION))

# -----------------------------------------------------------------------------
# 2. Partición 80/20 idéntica a validacion_modelado.R (semilla 2026)
# -----------------------------------------------------------------------------
set.seed(SEMILLA)
idx <- sample.int(nrow(d), size = floor(0.8 * nrow(d)))
d$particion <- "prueba"
d$particion[idx] <- "entrenamiento"

# -----------------------------------------------------------------------------
# 3. Agrupación provisional: k-medias sobre R, log F, log M, log ticket
#    - Valores negativos se acotan en 0 antes del log (34 clientes con gasto
#      histórico neto <= 0). Se ajusta SIN ellos y luego se asignan al
#      centroide más cercano, para no crear un grupo diminuto.
# -----------------------------------------------------------------------------
VARS_SEG <- c("recencia_dias", "frecuencia", "valor_monetario_gbp", "ticket_promedio_gbp")
transformar_seg <- function(df) {
  data.frame(
    recencia  = df$recencia_dias,
    log_frec  = log1p(pmax(df$frecuencia, 0)),
    log_valor = log1p(pmax(df$valor_monetario_gbp, 0)),
    log_ticket = log1p(pmax(df$ticket_promedio_gbp, 0))
  )
}
Xseg <- transformar_seg(d)
ajuste_seg <- d$valor_monetario_gbp > 0
centro_seg <- colMeans(Xseg[ajuste_seg, ])
escala_seg <- apply(Xseg[ajuste_seg, ], 2, sd)
Z <- scale(Xseg, center = centro_seg, scale = escala_seg)

asignar <- function(Z, centros) {
  apply(Z, 1, function(z) which.min(colSums((t(centros) - z)^2)))
}

alternativas <- list()
set.seed(SEMILLA)
muestra_sil <- sample(which(ajuste_seg), min(3000, sum(ajuste_seg)))  # silueta sobre muestra
for (k in 3:6) {
  set.seed(SEMILLA)
  km <- kmeans(Z[ajuste_seg, ], centers = k, nstart = 25, iter.max = 100)
  cl <- asignar(Z[muestra_sil, , drop = FALSE], km$centers)
  sil <- mean(silhouette(cl, dist(Z[muestra_sil, ]))[, 3])
  tam <- table(asignar(Z, km$centers)) / nrow(d)
  alternativas[[length(alternativas) + 1]] <- data.frame(
    tecnica = "k-medias", k = k, silueta = round(sil, 3), min_segmento_pct = round(100 * min(tam), 1))
}
# Alternativa jerárquica de Ward (sobre la misma muestra)
hc <- hclust(dist(Z[muestra_sil, ]), method = "ward.D2")
for (k in 3:6) {
  cl <- cutree(hc, k)
  alternativas[[length(alternativas) + 1]] <- data.frame(
    tecnica = "Ward jerárquico", k = k,
    silueta = round(mean(silhouette(cl, dist(Z[muestra_sil, ]))[, 3]), 3),
    min_segmento_pct = round(100 * min(table(cl)) / length(cl), 1))
}
alternativas <- bind_rows(alternativas)
print(alternativas)

K_ELEGIDO <- 4  
set.seed(SEMILLA)
km <- kmeans(Z[ajuste_seg, ], centers = K_ELEGIDO, nstart = 25, iter.max = 100)
d$seg_id <- asignar(Z, km$centers)

# Nombres de negocio automáticos según recencia y frecuencia medianas
perfil_tmp <- d |> group_by(seg_id) |>
  summarise(rec = median(recencia_dias), frec = median(frecuencia), .groups = "drop")
orden <- perfil_tmp |> arrange(rec, desc(frec)) |> pull(seg_id)
NOMBRES <- c("Recientes y frecuentes", "Ocasionales activos", "En enfriamiento", "Perdidos")
ACCIONES <- c(
  "Fidelizar: programa VIP, acceso anticipado y prioridad de inventario",
  "Desarrollar: venta cruzada y recordatorios para aumentar la frecuencia",
  "Retener: campaña de reactivación con incentivo antes de que se pierdan",
  "Reactivar con bajo costo: correo automático; no invertir presupuesto alto")
mapa <- setNames(seq_along(orden), orden)
d$segmento <- factor(NOMBRES[mapa[as.character(d$seg_id)]], levels = NOMBRES)

sil_elegida <- alternativas |> filter(tecnica == "k-medias", k == K_ELEGIDO) |> pull(silueta)

# -----------------------------------------------------------------------------
# 4. Predicción provisional del gasto a 6 meses
#    Predictores sin los pares colineales del Hito 3 (se omiten meses_activos
#    y unidades).
# -----------------------------------------------------------------------------
PRED <- c("recencia_dias", "frecuencia", "valor_monetario_gbp", "ticket_promedio_gbp",
          "productos_distintos", "antiguedad_dias", "tasa_cancelacion", "region")
form <- as.formula(paste("gasto_futuro_gbp ~", paste(PRED, collapse = " + ")))
tr <- d[d$particion == "entrenamiento", ]
te <- d[d$particion == "prueba", ]

m_lm <- lm(form, data = tr)
set.seed(SEMILLA)
m_tree_full <- rpart(form, data = tr, method = "anova",
                     control = rpart.control(cp = 0.001, minbucket = 20, xval = 5))
cp_opt <- m_tree_full$cptable[which.min(m_tree_full$cptable[, "xerror"]), "CP"]
m_tree <- prune(m_tree_full, cp = cp_opt)

# Clasificación auxiliar: probabilidad de volver a comprar (para "en riesgo")
form_log <- as.formula(paste("compra ~", paste(PRED, collapse = " + ")))
m_log <- glm(form_log, data = transform(tr, compra = as.integer(gasto_futuro_gbp > 0)),
             family = binomial())

pred_mod <- function(m, nd) pmax(as.numeric(predict(m, newdata = nd)), 0)


r2_log <- function(real, pred) {
  y <- log1p(real); p <- log1p(pmax(pred, 0))
  1 - sum((y - p)^2) / sum((y - mean(y))^2)
}
captura_top10 <- function(real, pred) {
  k <- ceiling(0.10 * length(real))
  sum(real[order(-pred)][seq_len(k)]) / sum(real)
}
metricas <- function(nombre, tipo, real, pred, seg) {
  sp <- if (sd(pred) > 0) suppressWarnings(cor(pred, real, method = "spearman")) else NA_real_
  base <- data.frame(modelo = nombre, tipo = tipo, segmento = "Todos",
                     mae = mean(abs(pred - real)), rmse = sqrt(mean((pred - real)^2)),
                     r2 = 1 - sum((real - pred)^2) / sum((real - mean(real))^2),
                     r2_log = r2_log(real, pred), spearman = sp,
                     captura_top10 = captura_top10(real, pred),
                     sesgo = mean(pred - real), n = length(real))
  por_seg <- data.frame(real, pred, seg) |> group_by(segmento = as.character(seg)) |>
    summarise(mae = mean(abs(pred - real)), rmse = sqrt(mean((pred - real)^2)),
              sesgo = mean(pred - real), n = n(), .groups = "drop") |>
    mutate(modelo = nombre, tipo = tipo)
  bind_rows(base, por_seg)
}

mediana_tr <- median(tr$gasto_futuro_gbp)
met <- bind_rows(
  metricas("Mediana (ingenuo)", "referencia_ingenua", te$gasto_futuro_gbp, rep(mediana_tr, nrow(te)), te$segmento),
  metricas("Línea base: gasto de los últimos 6 meses", "referencia_hito2", te$gasto_futuro_gbp, te$gasto_ult6m_gbp, te$segmento),
  metricas("Regresión lineal múltiple", "modelo", te$gasto_futuro_gbp, pred_mod(m_lm, te), te$segmento),
  metricas("Árbol de regresión", "modelo", te$gasto_futuro_gbp, pred_mod(m_tree, te), te$segmento)
) |> mutate(across(c(mae, rmse, r2, r2_log, spearman, captura_top10, sesgo), ~ round(.x, 4)))

glob <- met |> filter(segmento == "Todos")
print(glob)
mejor <- glob |> filter(tipo == "modelo") |> slice_min(mae, n = 1) |> pull(modelo)
modelo_final <- if (mejor == "Regresión lineal múltiple") m_lm else m_tree
mae_base <- glob$mae[glob$tipo == "referencia_hito2"]
mae_mejor <- glob$mae[glob$modelo == mejor]
mejora_pct <- round(100 * (mae_base - mae_mejor) / mae_base, 1)

# Discriminación de quienes vuelven a comprar (Fase 4): AUC de la regresión logística
p_te <- as.numeric(predict(m_log, newdata = te, type = "response"))
y_te <- as.integer(te$gasto_futuro_gbp > 0)
rk <- rank(p_te); n1 <- sum(y_te); n0 <- sum(1 - y_te)
auc_recompra <- (sum(rk[y_te == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)

# -----------------------------------------------------------------------------
# 5. Puntaje de todos los clientes
# -----------------------------------------------------------------------------
d$gasto_predicho <- pred_mod(modelo_final, d)
d$prob_compra <- as.numeric(predict(m_log, newdata = d, type = "response"))
UMBRAL_RIESGO <- 0.5
P75_VALOR <- unname(quantile(d$valor_monetario_gbp, 0.75))
d$en_riesgo <- d$prob_compra < UMBRAL_RIESGO
d$alto_valor_en_riesgo <- d$en_riesgo & d$valor_monetario_gbp >= P75_VALOR

clientes_scored <- d |> select(-seg_id)
saveRDS(clientes_scored, file.path(dir_salida, "clientes_scored.rds"))

perfil <- d |> group_by(segmento) |>
  summarise(n = n(), pct_clientes = round(100 * n() / nrow(d), 1),
            recencia_mediana = median(recencia_dias), frecuencia_mediana = median(frecuencia),
            valor_mediano_gbp = round(median(valor_monetario_gbp), 2),
            ticket_mediano_gbp = round(median(ticket_promedio_gbp), 2),
            gasto_hist_total_gbp = round(sum(valor_monetario_gbp), 2),
            gasto_predicho_total_gbp = round(sum(gasto_predicho), 2),
            pct_en_riesgo = round(100 * mean(en_riesgo), 1), .groups = "drop") |>
  mutate(accion = ACCIONES[match(segmento, NOMBRES)])
write_csv(perfil, file.path(dir_salida, "perfil_segmentos.csv"))
write_csv(met, file.path(dir_salida, "metricas_modelos.csv"))

write_csv(alternativas, file.path(dir_salida, "alternativas_agrupacion.csv"))

write_json(list(
  provisional = RESULTADOS_PROVISIONALES,
  generado = format(Sys.time(), "%Y-%m-%d %H:%M"),
  generado_por = "06_modelos_provisional.R",
  ventana_observacion = "2009-12-01 a 2011-05-31",
  ventana_prediccion = "2011-06-01 a 2011-11-30",
  semilla = SEMILLA,
  n_clientes = nrow(d), n_entrenamiento = nrow(tr), n_prueba = nrow(te),
  linea_base = fuente_linea_base,
  segmentacion = list(tecnica = "k-medias", k = K_ELEGIDO, silueta = sil_elegida,
                      min_segmento_pct = min(perfil$pct_clientes),
                      alternativas_comparadas = nrow(alternativas)),
  n_variables = 13,
  clientes_compartidos_train_test = length(intersect(tr$customer_id, te$customer_id)),
  modelo_elegido = mejor, mejora_mae_vs_base_pct = mejora_pct,
  clasificador_recompra = "Regresión logística",
  auc_recompra = round(auc_recompra, 3),
  umbral_riesgo = UMBRAL_RIESGO
), file.path(dir_salida, "metadatos.json"), auto_unbox = TRUE, pretty = TRUE)

cat("\nModelo elegido:", mejor, "| Mejora de MAE frente a la línea base:", mejora_pct, "%\n")
cat("Archivos escritos en", dir_salida, "\n")
