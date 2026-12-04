# =============================================================================
# 08_modelo_prediccion.R — Modelo de predicción del gasto a 6 meses 
# Script construido a partir del diseño de la
# sección "Modelo de predicción"
#
# Implementa:
#   - Partición 80/20 idéntica a validacion_modelado.R (semilla 2026).
#   - Preprocesamiento ajustado solo con entrenamiento (desplazamiento de
#     negativos, log(1 + x), estandarización, one-hot de región).
#   - Respuesta transformada z = log(1 + gasto_futuro_gbp); retransformación
#     exp(z) − 1 con piso en 0.
#   - Alternativas: Elastic Net (modelo base lineal regularizado), Random Forest,
#     XGBoost sobre log(1 + y), modelo en dos etapas (hurdle) y XGBoost con el
#     gasto de los últimos 6 meses (variable adicional prevista en las
#     contingencias del Hito 2: "tendencia de gasto").
#   - Hiperparámetros por validación cruzada estratificada de 5 pliegues, solo
#     con entrenamiento. Selección del modelo por MAE (GBP) fuera de pliegue.
#   - Evaluación única en el conjunto de prueba frente a la mediana (predictor
#     ingenuo) y a la línea base del Hito 2 (gasto de los últimos 6 meses).
#   - Residuos del modelo lineal, importancia de variables, error y sesgo por
#     segmento, AUC y F1 de la etapa de clasificación, y criterios de éxito.
#   - Exporta los resultados al tablero (app/datos/).
#
# EJECUCIÓN (desde la raíz del repositorio; orden: 06 -> 08 -> 07):
#   Rscript 08_modelo_prediccion.R
# Tarda unos minutos (validación cruzada de XGBoost).
#
# ENTRADAS : datos_clientes.rds, online_retail_ii.rds (línea base),
#            app/datos/clientes_scored.rds (segmentos, para el error por segmento)
# SALIDAS  : resultados_hito4/prediccion/tabla_7_*.csv, figura_7_*.png
#            app/datos/ (clientes_scored.rds, metricas_modelos.csv,
#            perfil_segmentos.csv, metadatos.json) si EXPORTAR_TABLERO = TRUE
# =============================================================================

EXPORTAR_TABLERO <- TRUE
SEMILLA <- 2026

paquetes <- c("dplyr", "tidyr", "readr", "ggplot2", "scales", "jsonlite", "stringr", "glmnet", "ranger", "xgboost")
faltantes <- paquetes[!sapply(paquetes, requireNamespace, quietly = TRUE)]
if (length(faltantes) > 0) {
  message("Instalando paquetes faltantes: ", paste(faltantes, collapse = ", "))
  try(install.packages(faltantes, repos = "https://cloud.r-project.org"), silent = TRUE)
}
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(ggplot2); library(scales)
  library(jsonlite); library(stringr); library(glmnet); library(ranger)
})
USAR_XGB <- requireNamespace("xgboost", quietly = TRUE)
if (!USAR_XGB) stop("Falta el paquete xgboost: instálelo con install.packages('xgboost'). ",
                    "Sin él, los resultados no coincidirían con los del tablero ni con los del informe.")

salida <- file.path("resultados_hito4", "prediccion")
dir.create(salida, recursive = TRUE, showWarnings = FALSE)

# ---- 1. Datos -------------------------------------------------------------------
if (!file.exists("datos_clientes.rds")) {
  message("No se encontró datos_clientes.rds: ejecutando limpieza_datos.R...")
  source("limpieza_datos.R", local = new.env())
}
d <- readRDS("datos_clientes.rds")

# Línea base del Hito 2: gasto neto dic-2010 a may-2011 (mismas reglas de limpieza)
if (file.exists("online_retail_ii.rds")) {
  tx <- readRDS("online_retail_ii.rds") |> distinct() |>
    filter(!is.na(customer_id), str_trim(customer_id) != "") |>
    mutate(invoice = str_trim(as.character(invoice)), es_cancelacion = str_starts(invoice, "C"),
           fecha = as.Date(invoice_date), importe = quantity * price) |>
    filter(price > 0, (quantity > 0 | es_cancelacion))
  base6m <- tx |> filter(fecha >= as.Date("2010-12-01"), fecha <= as.Date("2011-05-31")) |>
    group_by(customer_id) |> summarise(gasto_ult6m_gbp = sum(importe), .groups = "drop")
  d <- d |> left_join(base6m, by = "customer_id") |>
    mutate(gasto_ult6m_gbp = pmax(coalesce(gasto_ult6m_gbp, 0), 0))
  rm(tx)
} else stop("Falta online_retail_ii.rds (lo crea importacion.R); se necesita para la línea base del Hito 2.")

# Regla corregida de región y factor con niveles fijos
NIVELES_REGION <- c("Reino Unido", "Resto Europa", "Fuera Europa")
d <- d |> mutate(region = ifelse(pais == "Czech Republic", "Resto Europa", as.character(region)),
                 region = factor(region, levels = NIVELES_REGION))

# Partición idéntica a validacion_modelado.R
set.seed(SEMILLA)
idx <- sample.int(nrow(d), size = floor(0.8 * nrow(d)))
d$particion <- "prueba"; d$particion[idx] <- "entrenamiento"
tr <- d[d$particion == "entrenamiento", ]
te <- d[d$particion == "prueba", ]
stopifnot(length(intersect(tr$customer_id, te$customer_id)) == 0)

# Segmentos (de la agrupación) para el error por segmento
seg_tab <- NULL
if (file.exists("app/datos/clientes_scored.rds")) {
  cs <- readRDS("app/datos/clientes_scored.rds")
  if ("segmento" %in% names(cs)) seg_tab <- cs |> select(customer_id, segmento)
}
if (!is.null(seg_tab)) {
  d  <- d  |> left_join(seg_tab, by = "customer_id")
  tr <- tr |> left_join(seg_tab, by = "customer_id")
  te <- te |> left_join(seg_tab, by = "customer_id")
} else message("No hay segmentos en app/datos/: se omite el error por segmento.")

# Pliegues estratificados por compra futura (solo entrenamiento)
set.seed(SEMILLA)
compra_tr <- as.integer(tr$gasto_futuro_gbp > 0)
foldid <- integer(nrow(tr))
for (g in 0:1) { i <- which(compra_tr == g); foldid[i] <- sample(rep(1:5, length.out = length(i))) }

# ---- 2. Preprocesamiento ajustado con entrenamiento ------------------------------
prep_ajustar <- function(df) {
  list(min_valor = min(df$valor_monetario_gbp), min_ticket = min(df$ticket_promedio_gbp))
}
prep_aplicar <- function(df, p, con_gasto_reciente = FALSE) {
  x <- data.frame(
    recencia = df$recencia_dias,
    log_frecuencia = log1p(df$frecuencia),
    log_valor = log(pmax(df$valor_monetario_gbp - p$min_valor + 1, 1)),
    log_ticket = log(pmax(df$ticket_promedio_gbp - p$min_ticket + 1, 1)),
    log_unidades = log1p(df$unidades),
    meses_activos = df$meses_activos,
    log_productos = log1p(df$productos_distintos),
    tasa_cancelacion = df$tasa_cancelacion,
    antiguedad = df$antiguedad_dias,
    region_resto_europa = as.integer(df$region == "Resto Europa"),
    region_fuera_europa = as.integer(df$region == "Fuera Europa"))
  if (con_gasto_reciente) x$log_gasto_ult6m <- log1p(df$gasto_ult6m_gbp)
  as.matrix(x)
}
estandarizar_ajustar <- function(X) list(media = colMeans(X), de = apply(X, 2, sd))
estandarizar <- function(X, e) sweep(sweep(X, 2, e$media, "-"), 2, ifelse(e$de > 0, e$de, 1), "/")

p_tr <- prep_ajustar(tr)
X_tr <- prep_aplicar(tr, p_tr); X_te <- prep_aplicar(te, p_tr); X_all <- prep_aplicar(d, p_tr)
X_tr6 <- prep_aplicar(tr, p_tr, TRUE); X_te6 <- prep_aplicar(te, p_tr, TRUE); X_all6 <- prep_aplicar(d, p_tr, TRUE)
e_tr <- estandarizar_ajustar(X_tr)
z_tr <- log1p(tr$gasto_futuro_gbp)
y_tr <- tr$gasto_futuro_gbp; y_te <- te$gasto_futuro_gbp
retro <- function(z) pmax(expm1(z), 0)

hiper <- list()   # hiperparámetros elegidos (tabla 7.1)

# ---- 3. Modelos -------------------------------------------------------------------
# Cada modelo se define con una función ajustar(X, y_gbp, filas) -> función predecir(Xnuevo)
# para poder calcular predicciones fuera de pliegue con los mismos hiperparámetros.

# 3.1 Elastic Net (modelo base lineal regularizado), sobre z = log(1 + y)
cat("\n[1/5] Elastic Net...\n")
mejor_en <- NULL
for (a in c(0, 0.25, 0.5, 0.75, 1)) {
  cv <- cv.glmnet(estandarizar(X_tr, e_tr), z_tr, alpha = a, foldid = foldid)
  if (is.null(mejor_en) || min(cv$cvm) < mejor_en$cvm)
    mejor_en <- list(alpha = a, lambda = cv$lambda.min, cvm = min(cv$cvm))
}
hiper[["Elastic Net"]] <- sprintf("alpha = %.2f; lambda = %.5f", mejor_en$alpha, mejor_en$lambda)
ajustar_en <- function(X, y) {
  e <- estandarizar_ajustar(X)
  m <- glmnet(estandarizar(X, e), log1p(y), alpha = mejor_en$alpha, lambda = mejor_en$lambda)
  function(Xn) retro(as.numeric(predict(m, estandarizar(Xn, e))))
}

# 3.2 Random Forest (ranger), sobre z
cat("[2/5] Random Forest...\n")
mejor_rf <- NULL
for (mtry in c(2, 3, 4, 6)) for (mns in c(5, 20)) {
  set.seed(SEMILLA)
  rf <- ranger(x = X_tr, y = z_tr, num.trees = 500, mtry = mtry, min.node.size = mns, seed = SEMILLA)
  if (is.null(mejor_rf) || rf$prediction.error < mejor_rf$err)
    mejor_rf <- list(mtry = mtry, mns = mns, err = rf$prediction.error)
}
hiper[["Random Forest"]] <- sprintf("500 árboles; mtry = %d; min.node.size = %d", mejor_rf$mtry, mejor_rf$mns)
ajustar_rf <- function(X, y) {
  m <- ranger(x = X, y = log1p(y), num.trees = 500, mtry = mejor_rf$mtry,
              min.node.size = mejor_rf$mns, seed = SEMILLA)
  function(Xn) retro(predict(m, data = Xn)$predictions)
}

# 3.3 XGBoost (validación cruzada manual sobre una rejilla pequeña)
xgb_rejilla <- expand.grid(max_depth = c(3, 5), eta = c(0.05, 0.1), nrounds = c(150, 300, 600))
xgb_ajustar_base <- function(X, z, pr, objetivo = "reg:squarederror") {
  xgboost::xgb.train(params = list(objective = objetivo, max_depth = pr$max_depth, eta = pr$eta,
                                   subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 5,
                                   nthread = 2),
                     data = xgboost::xgb.DMatrix(X, label = z), nrounds = pr$nrounds, verbose = 0)
}
xgb_predecir <- function(m, X) as.numeric(predict(m, xgboost::xgb.DMatrix(X)))
xgb_cv <- function(X, z, folds, objetivo = "reg:squarederror", perdida) {
  res <- sapply(seq_len(nrow(xgb_rejilla)), function(j) {
    pr <- xgb_rejilla[j, ]
    mean(sapply(1:5, function(k) {
      set.seed(SEMILLA)
      m <- xgb_ajustar_base(X[folds != k, , drop = FALSE], z[folds != k], pr, objetivo)
      perdida(z[folds == k], xgb_predecir(m, X[folds == k, , drop = FALSE]))
    }))
  })
  xgb_rejilla[which.min(res), ]
}
rmse <- function(a, b) sqrt(mean((a - b)^2))
logloss <- function(a, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(a * log(p) + (1 - a) * log(1 - p)) }
txt_xgb <- function(pr) sprintf("max_depth = %d; eta = %.2f; nrounds = %d", pr$max_depth, pr$eta, pr$nrounds)

if (USAR_XGB) {
  cat("[3/5] XGBoost sobre log(1 + y)...\n")
  pr_xgb <- xgb_cv(X_tr, z_tr, foldid, perdida = rmse)
  hiper[["XGBoost"]] <- txt_xgb(pr_xgb)
  ajustar_xgb <- function(X, y) { set.seed(SEMILLA); m <- xgb_ajustar_base(X, log1p(y), pr_xgb)
                                  function(Xn) retro(xgb_predecir(m, Xn)) }

  cat("[4/5] Modelo en dos etapas (hurdle)...\n")
  pr_cla <- xgb_cv(X_tr, compra_tr, foldid, "binary:logistic", perdida = logloss)
  pos <- y_tr > 0
  folds_pos <- foldid[pos]
  pr_reg <- xgb_cv(X_tr[pos, ], log(y_tr[pos]), folds_pos, perdida = rmse)
  hiper[["Dos etapas: clasificación"]] <- txt_xgb(pr_cla)
  hiper[["Dos etapas: regresión"]] <- txt_xgb(pr_reg)
  ajustar_hurdle <- function(X, y) {
    set.seed(SEMILLA)
    mc <- xgb_ajustar_base(X, as.integer(y > 0), pr_cla, "binary:logistic")
    mr <- xgb_ajustar_base(X[y > 0, , drop = FALSE], log(y[y > 0]), pr_reg)
    f <- function(Xn) xgb_predecir(mc, Xn) * exp(xgb_predecir(mr, Xn))
    attr(f, "prob") <- function(Xn) xgb_predecir(mc, Xn)
    f
  }

  cat("[5/5] XGBoost con gasto de los últimos 6 meses...\n")
  pr_xgb6 <- xgb_cv(X_tr6, z_tr, foldid, perdida = rmse)
  hiper[["XGBoost + gasto reciente"]] <- txt_xgb(pr_xgb6)
  ajustar_xgb6 <- function(X, y) { set.seed(SEMILLA); m <- xgb_ajustar_base(X, log1p(y), pr_xgb6)
                                   function(Xn) retro(xgb_predecir(m, Xn)) }
} else {
  # Sin xgboost: la etapa de clasificación (probabilidad de recompra) usa regresión logística
  ajustar_hurdle <- NULL
}

# Catálogo de modelos: nombre, función de ajuste y si usa el gasto reciente
modelos <- list(
  list(nombre = "Elastic Net", ajustar = ajustar_en, reciente = FALSE),
  list(nombre = "Random Forest", ajustar = ajustar_rf, reciente = FALSE))
if (USAR_XGB) modelos <- c(modelos, list(
  list(nombre = "XGBoost", ajustar = ajustar_xgb, reciente = FALSE),
  list(nombre = "Dos etapas (XGBoost)", ajustar = ajustar_hurdle, reciente = FALSE),
  list(nombre = "XGBoost + gasto reciente", ajustar = ajustar_xgb6, reciente = TRUE)))

# ---- 4. Selección por MAE fuera de pliegue (sin mirar el conjunto de prueba) ------
cat("\nValidación cruzada para seleccionar el modelo...\n")
cv_tabla <- bind_rows(lapply(modelos, function(m) {
  X <- if (m$reciente) X_tr6 else X_tr
  oof <- numeric(nrow(X))
  for (k in 1:5) {
    f <- m$ajustar(X[foldid != k, , drop = FALSE], y_tr[foldid != k])
    oof[foldid == k] <- f(X[foldid == k, , drop = FALSE])
  }
  data.frame(Modelo = m$nombre, MAE_cv = mean(abs(oof - y_tr)), RMSE_cv = rmse(oof, y_tr),
             Spearman_cv = suppressWarnings(cor(oof, y_tr, method = "spearman")))
}))
cv_tabla <- cv_tabla |> arrange(MAE_cv)
print(cv_tabla, row.names = FALSE)
MODELO <- cv_tabla$Modelo[1]
write_csv(cv_tabla |> mutate(across(where(is.numeric), ~ round(.x, 3))),
          file.path(salida, "tabla_7_2_validacion_cruzada.csv"))
write_csv(data.frame(Modelo = names(hiper), Hiperparametros = unlist(hiper)),
          file.path(salida, "tabla_7_1_hiperparametros.csv"))

# ---- 5. Ajuste final y evaluación única en prueba ---------------------------------
r2_log <- function(real, pred) { y <- log1p(real); p <- log1p(pmax(pred, 0)); 1 - sum((y - p)^2) / sum((y - mean(y))^2) }
captura_top10 <- function(real, pred) { k <- ceiling(0.10 * length(real)); sum(real[order(-pred)][seq_len(k)]) / sum(real) }
metricas <- function(nombre, tipo, real, pred, seg = NULL) {
  sp <- if (sd(pred) > 0) suppressWarnings(cor(pred, real, method = "spearman")) else NA_real_
  base <- data.frame(modelo = nombre, tipo = tipo, segmento = "Todos",
                     mae = mean(abs(pred - real)), rmse = rmse(pred, real),
                     r2 = 1 - sum((real - pred)^2) / sum((real - mean(real))^2),
                     r2_log = r2_log(real, pred), spearman = sp, captura_top10 = captura_top10(real, pred),
                     sesgo = mean(pred - real), n = length(real))
  if (is.null(seg)) return(base)
  por_seg <- data.frame(real, pred, seg) |> group_by(segmento = as.character(seg)) |>
    summarise(mae = mean(abs(pred - real)), rmse = sqrt(mean((pred - real)^2)),
              sesgo = mean(pred - real), n = n(), .groups = "drop") |>
    mutate(modelo = nombre, tipo = tipo)
  bind_rows(base, por_seg)
}
seg_te <- if (!is.null(seg_tab)) te$segmento else NULL

finales <- list(); pred_te <- list()
for (m in modelos) {
  f <- m$ajustar(if (m$reciente) X_tr6 else X_tr, y_tr)
  finales[[m$nombre]] <- f
  pred_te[[m$nombre]] <- f(if (m$reciente) X_te6 else X_te)
}
met <- bind_rows(
  metricas("Mediana (ingenuo)", "referencia_ingenua", y_te, rep(median(y_tr), length(y_te)), seg_te),
  metricas("Línea base: gasto de los últimos 6 meses", "referencia_hito2", y_te, te$gasto_ult6m_gbp, seg_te),
  bind_rows(lapply(names(pred_te), function(n) metricas(n, "modelo", y_te, pred_te[[n]], seg_te)))
) |> mutate(across(c(mae, rmse, r2, r2_log, spearman, captura_top10, sesgo), ~ round(.x, 4)))
glob <- met |> filter(segmento == "Todos")
cat("\nMétricas en el conjunto de prueba (n =", length(y_te), "):\n")
print(glob |> select(modelo, mae, rmse, r2_log, spearman, captura_top10, sesgo), row.names = FALSE)
write_csv(glob |> select(-segmento, -tipo), file.path(salida, "tabla_7_3_metricas_prueba.csv"))
if (!is.null(seg_te))
  write_csv(met |> filter(segmento != "Todos") |> select(modelo, segmento, mae, rmse, sesgo, n),
            file.path(salida, "tabla_7_4_error_por_segmento.csv"))

# Etapa de clasificación: probabilidad de volver a comprar (AUC y F1 en prueba)
if (USAR_XGB) {
  prob_fun <- attr(finales[["Dos etapas (XGBoost)"]], "prob")
  CLASIFICADOR <- "XGBoost (etapa 1 del modelo en dos etapas)"
} else {
  lg <- glm(compra ~ ., family = binomial(),
            data = data.frame(compra = compra_tr, estandarizar(X_tr, e_tr)))
  prob_fun <- function(Xn) as.numeric(predict(lg, newdata = data.frame(estandarizar(Xn, e_tr)), type = "response"))
  CLASIFICADOR <- "Regresión logística"
}
p_te <- prob_fun(X_te); c_te <- as.integer(y_te > 0)
rk <- rank(p_te); n1 <- sum(c_te); n0 <- sum(1 - c_te)
AUC <- (sum(rk[c_te == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
pred_c <- as.integer(p_te >= 0.5)
precision <- sum(pred_c & c_te) / max(sum(pred_c), 1); sensibilidad <- sum(pred_c & c_te) / n1
F1 <- 2 * precision * sensibilidad / (precision + sensibilidad)
especificidad <- sum(!pred_c & !c_te) / n0
clasif <- data.frame(Clasificador = CLASIFICADOR, AUC = round(AUC, 3), F1 = round(F1, 3),
                     Exactitud = round(mean(pred_c == c_te), 3), Sensibilidad = round(sensibilidad, 3),
                     Especificidad = round(especificidad, 3), Umbral = 0.5)
print(clasif, row.names = FALSE)
write_csv(clasif, file.path(salida, "tabla_7_5_clasificacion_recompra.csv"))

# ---- 6. Criterios de éxito (Hito 2 + Fase 4) para el modelo elegido ----------------
g_mod <- glob |> filter(modelo == MODELO)
g_h2 <- glob |> filter(tipo == "referencia_hito2"); g_ing <- glob |> filter(tipo == "referencia_ingenua")
mej <- function(ref, v) 100 * (ref - v) / ref
dif <- function(x) ifelse(x >= 0, sprintf("%.1f %% menor", x), sprintf("%.1f %% mayor", -x))
criterios <- data.frame(
  Origen = c("Hito 2", "Hito 2", "Fase 4", "Fase 4", "Fase 4", "Fase 4", "Fase 4"),
  Criterio = c("Comparación de modelos", "Mejora frente a la línea base del Hito 2",
               "Superación del predictor ingenuo (MAE y RMSE)", "R² en escala logarítmica",
               "Correlación de Spearman", "Captura del decil superior", "Reproducibilidad"),
  Meta = c("≥ 2 modelos con MAE y RMSE en prueba", "MAE ≥ 10 % menor", "≥ 20 % menores", "≥ 0.45",
           "≥ 0.65", "≥ 50 %", "0 clientes compartidos; semilla 2026"),
  Resultado = c(sprintf("%d modelos", length(modelos)),
                sprintf("MAE %s", dif(mej(g_h2$mae, g_mod$mae))),
                sprintf("MAE %s; RMSE %s", dif(mej(g_ing$mae, g_mod$mae)), dif(mej(g_ing$rmse, g_mod$rmse))),
                sprintf("%.3f", g_mod$r2_log), sprintf("%.3f", g_mod$spearman),
                sprintf("%.1f %%", 100 * g_mod$captura_top10), "0 compartidos; semilla 2026"),
  Cumple = c(length(modelos) >= 2, mej(g_h2$mae, g_mod$mae) >= 10,
             mej(g_ing$mae, g_mod$mae) >= 20 && mej(g_ing$rmse, g_mod$rmse) >= 20,
             g_mod$r2_log >= 0.45, g_mod$spearman >= 0.65, g_mod$captura_top10 >= 0.50, TRUE))
criterios$Cumple <- ifelse(criterios$Cumple, "Sí", "No")
cat("\nModelo elegido por validación cruzada:", MODELO, "\n"); print(criterios, row.names = FALSE)
write_csv(criterios, file.path(salida, "tabla_7_6_criterios_exito.csv"))

# ---- 7. Figuras -------------------------------------------------------------------
TINTA <- "#0b0b0b"; TINTA2 <- "#52514e"; GRID <- "#e1e0d9"; AZUL <- "#2a78d6"
tema <- theme_minimal(base_size = 10) +
  theme(axis.text = element_text(colour = TINTA2), axis.title = element_text(colour = TINTA2, size = 9),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = GRID),
        strip.text = element_text(face = "bold", colour = TINTA, size = 9), legend.position = "top",
        legend.title = element_blank())
guardar <- function(g, nombre, alto = 9) ggsave(file.path(salida, nombre), g, width = 16, height = alto,
                                                units = "cm", dpi = 300, bg = "white")

# 7.1 Residuos del modelo lineal (Elastic Net) en escala log: supuestos del Hito 2
e_full <- estandarizar_ajustar(X_tr)
m_en <- glmnet(estandarizar(X_tr, e_full), z_tr, alpha = mejor_en$alpha, lambda = mejor_en$lambda)
ajus <- as.numeric(predict(m_en, estandarizar(X_tr, e_full))); res <- z_tr - ajus
sw <- shapiro.test(res)
hetero <- suppressWarnings(cor.test(abs(res), ajus, method = "spearman", exact = FALSE))
residuos <- data.frame(Prueba = c("Shapiro-Wilk (normalidad de residuos)", "Spearman |residuo| vs ajustado (homocedasticidad)"),
                       Estadistico = c(round(unname(sw$statistic), 3), round(unname(hetero$estimate), 3)),
                       p = c(ifelse(sw$p.value < 0.001, "< 0.001", sprintf("%.3f", sw$p.value)),
                             ifelse(hetero$p.value < 0.001, "< 0.001", sprintf("%.3f", hetero$p.value))))
write_csv(residuos, file.path(salida, "tabla_7_7_residuos_elastic_net.csv"))
g1 <- ggplot(data.frame(ajus, res), aes(ajus, res)) +
  geom_hline(yintercept = 0, colour = TINTA2) + geom_point(alpha = .25, size = .7, colour = AZUL) +
  geom_smooth(method = "loess", se = FALSE, colour = TINTA, linewidth = .6, formula = y ~ x) +
  labs(x = "Valor ajustado, log(1 + gasto)", y = "Residuo") + tema
g2 <- ggplot(data.frame(res), aes(sample = res)) + stat_qq(alpha = .3, size = .7, colour = AZUL) +
  stat_qq_line(colour = TINTA) + labs(x = "Cuantil teórico normal", y = "Cuantil del residuo") + tema
if (requireNamespace("patchwork", quietly = TRUE)) {
  guardar(patchwork::wrap_plots(g1, g2, ncol = 2), "figura_7_1_residuos_elastic_net.png", 8)
} else {
  guardar(g1, "figura_7_1a_residuos_vs_ajustados.png", 8); guardar(g2, "figura_7_1b_qq_residuos.png", 8)
}

# 7.2 Importancia de variables del modelo elegido
imp <- NULL
if (USAR_XGB && MODELO %in% c("XGBoost", "XGBoost + gasto reciente", "Dos etapas (XGBoost)")) {
  X_imp <- if (MODELO == "XGBoost + gasto reciente") X_tr6 else X_tr
  pr_imp <- switch(MODELO, "XGBoost" = pr_xgb, "XGBoost + gasto reciente" = pr_xgb6, "Dos etapas (XGBoost)" = pr_reg)
  set.seed(SEMILLA)
  m_imp <- if (MODELO == "Dos etapas (XGBoost)") xgb_ajustar_base(X_imp[y_tr > 0, ], log(y_tr[y_tr > 0]), pr_imp)
           else xgb_ajustar_base(X_imp, z_tr, pr_imp)
  ii <- xgboost::xgb.importance(model = m_imp)
  imp <- data.frame(Variable = ii$Feature, Importancia = ii$Gain, Medida = "Ganancia (XGBoost)")
} else {
  rf_imp <- ranger(x = X_tr, y = z_tr, num.trees = 500, mtry = mejor_rf$mtry, min.node.size = mejor_rf$mns,
                   importance = "permutation", seed = SEMILLA)
  imp <- data.frame(Variable = names(rf_imp$variable.importance), Importancia = unname(rf_imp$variable.importance),
                    Medida = "Permutación (Random Forest)")
}
imp <- imp |> arrange(desc(Importancia)) |> mutate(Importancia = Importancia / sum(Importancia))
write_csv(imp |> mutate(Importancia = round(Importancia, 4)), file.path(salida, "tabla_7_8_importancia_variables.csv"))
g3 <- ggplot(head(imp, 10), aes(Importancia, reorder(Variable, Importancia))) +
  geom_col(fill = AZUL, width = .65) + scale_x_continuous(labels = percent) +
  labs(x = paste0("Importancia relativa (", imp$Medida[1], ")"), y = NULL) + tema
guardar(g3, "figura_7_2_importancia_variables.png", 8)

# 7.3 Comparación de modelos en prueba (MAE frente a las referencias)
comp <- glob |> mutate(modelo = factor(modelo, levels = rev(modelo)),
                       grupo = ifelse(tipo == "modelo", ifelse(modelo == MODELO, "Modelo elegido", "Modelo"), "Referencia"))
g4 <- ggplot(comp, aes(mae, modelo, fill = grupo)) + geom_col(width = .65) +
  geom_text(aes(label = paste0("£", comma(round(mae)))), hjust = -0.15, colour = TINTA2, size = 3) +
  scale_fill_manual(values = c("Modelo elegido" = AZUL, "Modelo" = "#9cc3ef", "Referencia" = "#b9b8b2")) +
  scale_x_continuous(labels = function(v) paste0("£", comma(v)), expand = expansion(c(0, .15))) +
  labs(x = "MAE en el conjunto de prueba (£)", y = NULL) + tema
guardar(g4, "figura_7_3_comparacion_modelos.png", 8)

# ---- 8. Exportar al tablero ---------------------------------------------------------
if (EXPORTAR_TABLERO && file.exists("app/datos/clientes_scored.rds")) {
  m_fin <- modelos[[which(sapply(modelos, `[[`, "nombre") == MODELO)]]
  cs <- readRDS("app/datos/clientes_scored.rds")
  todos <- d[match(cs$customer_id, d$customer_id), ]
  cs$gasto_ult6m_gbp <- todos$gasto_ult6m_gbp
  cs$particion <- todos$particion
  cs$gasto_predicho <- finales[[MODELO]](if (m_fin$reciente) X_all6[match(cs$customer_id, d$customer_id), ]
                                         else X_all[match(cs$customer_id, d$customer_id), ])
  cs$prob_compra <- prob_fun(X_all[match(cs$customer_id, d$customer_id), ])
  meta <- fromJSON("app/datos/metadatos.json")
  umbral <- if (!is.null(meta$umbral_riesgo)) meta$umbral_riesgo else 0.5
  p75 <- unname(quantile(cs$valor_monetario_gbp, 0.75))
  cs$en_riesgo <- cs$prob_compra < umbral
  cs$alto_valor_en_riesgo <- cs$en_riesgo & cs$valor_monetario_gbp >= p75
  saveRDS(cs, "app/datos/clientes_scored.rds")
  write_csv(met, "app/datos/metricas_modelos.csv")
  perfil <- read_csv("app/datos/perfil_segmentos.csv", show_col_types = FALSE)
  act <- cs |> group_by(segmento = as.character(segmento)) |>
    summarise(gasto_predicho_total_gbp = round(sum(gasto_predicho), 2),
              pct_en_riesgo = round(100 * mean(en_riesgo), 1), .groups = "drop")
  perfil <- perfil |> select(-gasto_predicho_total_gbp, -pct_en_riesgo) |>
    left_join(act, by = "segmento") |> relocate(accion, .after = last_col())
  write_csv(perfil, "app/datos/perfil_segmentos.csv")
  meta$modelo_elegido <- MODELO
  meta$clasificador_recompra <- CLASIFICADOR
  meta$auc_recompra <- round(AUC, 3)
  meta$mejora_mae_vs_base_pct <- round(mej(g_h2$mae, g_mod$mae), 1)
  meta$prediccion <- "08_modelo_prediccion.R"
  meta$generado <- format(Sys.time(), "%Y-%m-%d %H:%M")
  write_json(meta, "app/datos/metadatos.json", auto_unbox = TRUE, pretty = TRUE)
  cat("\nTablero actualizado con", MODELO, "(app/datos/).\n")
}

cat("\nResultados en", salida, "\n")
