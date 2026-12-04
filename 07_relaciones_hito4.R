# =============================================================================
# 07_relaciones_hito4.R 
# Actualiza el análisis de relaciones del Hito 3 
#   - Corrige la regla de región: Czech Republic pasa a "Resto Europa".
#
# EJECUCIÓN (desde la raíz del repositorio):
#   Rscript 07_relaciones_hito4.R
# ENTRADAS : app/datos/clientes_scored.rds 
# SALIDAS  : resultados_hito4/relaciones/tabla_5_*.csv
#            resultados_hito4/relaciones/figura_5_*.png
# =============================================================================

paquetes <- c("dplyr", "tidyr", "readr", "ggplot2", "scales", "jsonlite")
faltantes <- paquetes[!sapply(paquetes, requireNamespace, quietly = TRUE)]
if (length(faltantes) > 0) install.packages(faltantes, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(ggplot2); library(scales)
})

# ---- 1. Datos -----------------------------------------------------------------
if (file.exists("app/datos/clientes_scored.rds")) {
  d <- readRDS("app/datos/clientes_scored.rds")
  hay_segmentos <- "segmento" %in% names(d)
  meta <- jsonlite::fromJSON("app/datos/metadatos.json")
  segmentos_provisionales <- isTRUE(meta$provisional)
} else if (file.exists("datos_clientes.rds")) {
  d <- readRDS("datos_clientes.rds"); hay_segmentos <- FALSE; segmentos_provisionales <- NA
} else stop("Ejecute antes limpieza_datos.R (y 06_modelos_provisional.R para los segmentos).")

salida <- file.path("resultados_hito4", "relaciones")
dir.create(salida, recursive = TRUE, showWarnings = FALSE)

# Regla de región corregida (idempotente: no cambia nada si limpieza_datos.R ya la corrige)
NIVELES_REGION <- c("Reino Unido", "Resto Europa", "Fuera Europa")
n_czech <- sum(d$pais == "Czech Republic")
d <- d |>
  mutate(region = as.character(region),
         region = ifelse(pais == "Czech Republic", "Resto Europa", region),
         region = factor(region, levels = NIVELES_REGION),
         compra_futura = factor(ifelse(gasto_futuro_gbp > 0, "Sí", "No"), levels = c("No", "Sí")))

PRED <- c("recencia_dias", "frecuencia", "valor_monetario_gbp", "ticket_promedio_gbp",
          "unidades", "productos_distintos", "antiguedad_dias", "meses_activos", "tasa_cancelacion")
ETIQ <- c(recencia_dias = "Recencia (días)", frecuencia = "Frecuencia (facturas)",
          valor_monetario_gbp = "Valor monetario (£)", ticket_promedio_gbp = "Ticket promedio (£)",
          unidades = "Unidades", productos_distintos = "Productos distintos",
          antiguedad_dias = "Antigüedad (días)", meses_activos = "Meses activos",
          tasa_cancelacion = "Tasa de cancelación", gasto_futuro_gbp = "Gasto futuro (£)")

fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p))
fuerza <- function(r) as.character(cut(abs(r), c(-Inf, .1, .3, .5, .7, Inf), right = FALSE,
                                       labels = c("Nula", "Débil", "Moderada", "Fuerte", "Muy fuerte")))
asimetria <- function(x) mean((x - mean(x))^3) / sd(x)^3

eps2_kw <- function(H, n) H / (n - 1)
v_cramer <- function(chi, n, tabla) sqrt(unname(chi$statistic) / (n * (min(dim(tabla)) - 1)))
r_biserial <- function(x, g) {                 # correlación biserial por rangos (Sí vs No)
  a <- x[g == "Sí"]; b <- x[g == "No"]
  U <- suppressWarnings(wilcox.test(a, b, exact = FALSE)$statistic)
  unname(2 * U / (length(a) * length(b)) - 1)
}

AZUL <- "#2a78d6"; TINTA <- "#0b0b0b"; TINTA2 <- "#52514e"; GRID <- "#e1e0d9"
COL_REGION <- c("Reino Unido" = "#2a78d6", "Resto Europa" = "#eb6834", "Fuera Europa" = "#1baf7a")
FUENTE <- sprintf("Fuente: elaboración propia con datos de Online Retail II (Chen, 2019); n = %s clientes.",
                  format(nrow(d), big.mark = ","))
# Ejes log con +1 (para incluir el gasto cero): cortes y etiquetas legibles
CORTES_Y <- c(1, 11, 101, 1001, 10001, 100001)
ETIQ_Y <- c("£0", "£10", "£100", "£1,000", "£10,000", "£100,000")
CORTES_X <- c(1, 2, 4, 11, 31, 101, 1001, 10001, 100001)
eje_y_log <- scale_y_log10(breaks = CORTES_Y, labels = ETIQ_Y)
tema <- theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold", colour = TINTA, size = 11),
        plot.subtitle = element_text(colour = TINTA2, size = 9),
        plot.caption = element_text(colour = TINTA2, size = 7.5, hjust = 0),
        axis.text = element_text(colour = TINTA2), axis.title = element_text(colour = TINTA2, size = 9),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = GRID),
        strip.text = element_text(face = "bold", colour = TINTA, size = 9),
        legend.position = "none")
guardar <- function(g, nombre, alto = 9) ggsave(file.path(salida, nombre), g, width = 16, height = alto,
                                                units = "cm", dpi = 300, bg = "white")

# ---- 5.1 Elección de pruebas --------------------------------------------------
t51 <- bind_rows(lapply(c(PRED, "gasto_futuro_gbp"), function(v) {
  sw <- shapiro.test(d[[v]])
  data.frame(Variable = ETIQ[[v]], W = round(unname(sw$statistic), 3), p = fmt_p(sw$p.value),
             Asimetria = round(asimetria(d[[v]]), 2))
}))
bart <- bartlett.test(gasto_futuro_gbp ~ region, data = d)
write_csv(t51, file.path(salida, "tabla_5_1_normalidad.csv"))

# ---- 5.2 Predictores y gasto futuro (Spearman) --------------------------------
t52 <- bind_rows(lapply(PRED, function(v) {
  s <- suppressWarnings(cor.test(d[[v]], d$gasto_futuro_gbp, method = "spearman", exact = FALSE))
  data.frame(Predictor = ETIQ[[v]], rho = round(unname(s$estimate), 3),
             r_Pearson = round(cor(d[[v]], d$gasto_futuro_gbp), 3), p = fmt_p(s$p.value),
             Direccion = ifelse(s$estimate > 0, "Positiva", "Negativa"), Fuerza = fuerza(s$estimate))
})) |> arrange(desc(abs(rho)))
write_csv(t52, file.path(salida, "tabla_5_2_spearman_gasto_futuro.csv"))

# Figura 5.1: dispersión de los 4 predictores más asociados (escala log)
top4 <- PRED[match(t52$Predictor[1:4], ETIQ[PRED])]
disp <- d |> select(all_of(top4), gasto_futuro_gbp) |>
  pivot_longer(-gasto_futuro_gbp, names_to = "var", values_to = "x") |>
  mutate(var = factor(ETIQ[var], levels = ETIQ[top4]),
         rho = t52$rho[match(as.character(var), t52$Predictor)],
         var_rho = factor(sprintf("%s  ·  rho = %.2f", var, rho),
                          levels = sprintf("%s  ·  rho = %.2f", ETIQ[top4], t52$rho[1:4])))
g51 <- ggplot(disp, aes(pmax(x, 0) + 1, gasto_futuro_gbp + 1)) +
  geom_point(alpha = .18, size = .6, colour = AZUL) +
  geom_smooth(method = "loess", se = FALSE, colour = TINTA, linewidth = .6, formula = y ~ x) +
  scale_x_log10(breaks = CORTES_X, labels = comma(CORTES_X - 1)) + eje_y_log +
  facet_wrap(~ var_rho, scales = "free_x", ncol = 2) +
  labs(x = "Valor del predictor (escala log)", y = "Gasto futuro a 6 meses (escala log)") + tema
guardar(g51, "figura_5_1_dispersion_predictores.png", 11)

# ---- 5.3 Multicolinealidad ----------------------------------------------------
m <- cor(d[PRED], method = "spearman")
t53 <- as.data.frame(as.table(m)) |>
  filter(as.integer(Var1) < as.integer(Var2), abs(Freq) >= 0.7) |>
  transmute(Variable_1 = ETIQ[as.character(Var1)], Variable_2 = ETIQ[as.character(Var2)], rho = round(Freq, 3)) |>
  arrange(desc(rho))
write_csv(t53, file.path(salida, "tabla_5_3_pares_colineales.csv"))
mat <- as.data.frame(as.table(m)) |>
  mutate(Var1 = factor(ETIQ[as.character(Var1)], levels = ETIQ[PRED]),
         Var2 = factor(ETIQ[as.character(Var2)], levels = rev(ETIQ[PRED])))
g52 <- ggplot(mat, aes(Var1, Var2, fill = Freq)) + geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", Freq), colour = abs(Freq) > .6), size = 2.6) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = TINTA)) +
  scale_fill_gradient2(low = "#eb6834", mid = "white", high = AZUL, limits = c(-1, 1)) +
  labs(x = NULL, y = NULL) + tema +
  theme(axis.text.x = element_text(angle = 35, hjust = 1), panel.grid = element_blank())
guardar(g52, "figura_5_2_matriz_spearman.png", 12)

# ---- 5.4 Región -----------------------------------------------------------------
t54 <- d |> group_by(Region = region) |>
  summarise(n = n(), Media = round(mean(gasto_futuro_gbp), 2), Mediana = round(median(gasto_futuro_gbp), 2),
            Pct_compra_futura = round(100 * mean(compra_futura == "Sí"), 2), .groups = "drop")
kw_r <- kruskal.test(gasto_futuro_gbp ~ region, data = d)
ph_r <- pairwise.wilcox.test(d$gasto_futuro_gbp, d$region, p.adjust.method = "holm", exact = FALSE)
tab_r <- table(d$region, d$compra_futura); chi_r <- chisq.test(tab_r)
pruebas_region <- data.frame(
  Prueba = c("Kruskal-Wallis (gasto futuro)", "Chi-cuadrado (compra futura)", "Bartlett (varianzas)"),
  Estadistico = c(round(unname(kw_r$statistic), 2), round(unname(chi_r$statistic), 2), round(unname(bart$statistic), 2)),
  gl = c(unname(kw_r$parameter), unname(chi_r$parameter), unname(bart$parameter)),
  p = fmt_p(c(kw_r$p.value, chi_r$p.value, bart$p.value)),
  Efecto = c(sprintf("épsilon² = %.3f", eps2_kw(kw_r$statistic, nrow(d))),
             sprintf("V de Cramér = %.3f", v_cramer(chi_r, nrow(d), tab_r)), "—"))
write_csv(t54, file.path(salida, "tabla_5_4_gasto_por_region.csv"))
write_csv(pruebas_region, file.path(salida, "tabla_5_5_pruebas_region.csv"))
write_csv(as.data.frame(ph_r$p.value) |> mutate(Region = rownames(ph_r$p.value), .before = 1),
          file.path(salida, "tabla_5_5b_posthoc_region_holm.csv"))
g53 <- ggplot(d, aes(region, gasto_futuro_gbp + 1, fill = region)) +
  geom_boxplot(alpha = .25, outlier.alpha = .25, outlier.size = .6, width = .55, colour = TINTA2) +
  stat_summary(fun = median, geom = "point", size = 2, colour = TINTA) +
  scale_fill_manual(values = COL_REGION) +
  eje_y_log +
  scale_x_discrete(labels = function(l) paste0(l, "\n(n = ", comma(as.numeric(table(d$region)[l])), ")")) +
  labs(x = NULL, y = "Gasto futuro a 6 meses (escala log)") + tema
guardar(g53, "figura_5_3_gasto_por_region.png", 9)

# ---- 5.5 Quienes vuelven frente a quienes no (Mann-Whitney) ---------------------
t56 <- bind_rows(lapply(PRED, function(v) {
  x <- d[[v]]; g <- d$compra_futura
  mw <- suppressWarnings(wilcox.test(x[g == "Sí"], x[g == "No"], exact = FALSE))
  r <- r_biserial(x, g)
  data.frame(Predictor = ETIQ[[v]], Mediana_vuelve = round(median(x[g == "Sí"]), 2), Mediana_no_vuelve = round(median(x[g == "No"]), 2),
             r_biserial = round(r, 3), p = fmt_p(mw$p.value), Efecto = fuerza(r))
})) |> arrange(desc(abs(r_biserial)))
write_csv(t56, file.path(salida, "tabla_5_6_compradores_vs_no.csv"))

# ---- 5.6 Relaciones con los segmentos ---------------------------------------------
if (hay_segmentos) {
  segs <- levels(d$segmento)
  COL_SEG <- setNames(c("#2a78d6", "#1baf7a", "#eb6834", "#8a8984", "#8f5bd6", "#d6b52a")[seq_along(segs)], segs)
  t57 <- d |> group_by(Segmento = segmento) |>
    summarise(n = n(), Pct_clientes = round(100 * n() / nrow(d), 1),
              Mediana_gasto_futuro = round(median(gasto_futuro_gbp), 2),
              Media_gasto_futuro = round(mean(gasto_futuro_gbp), 2),
              Pct_compra_futura = round(100 * mean(compra_futura == "Sí"), 1),
              Pct_gasto_futuro_total = round(100 * sum(gasto_futuro_gbp) / sum(d$gasto_futuro_gbp), 1),
              .groups = "drop")
  kw_s <- kruskal.test(gasto_futuro_gbp ~ segmento, data = d)
  ph_s <- pairwise.wilcox.test(d$gasto_futuro_gbp, d$segmento, p.adjust.method = "holm", exact = FALSE)
  tab_sc <- table(d$segmento, d$compra_futura); chi_sc <- chisq.test(tab_sc)
  tab_sr <- table(d$segmento, d$region)
  esp_min <- min(suppressWarnings(chisq.test(tab_sr))$expected)
  chi_sr <- if (esp_min < 5) chisq.test(tab_sr, simulate.p.value = TRUE, B = 10000) else chisq.test(tab_sr)
  pruebas_seg <- data.frame(
    Prueba = c("Kruskal-Wallis (gasto futuro por segmento)", "Chi-cuadrado (segmento × compra futura)",
               "Chi-cuadrado (segmento × región)"),
    Estadistico = round(c(unname(kw_s$statistic), unname(chi_sc$statistic), unname(chi_sr$statistic)), 2),
    gl = c(unname(kw_s$parameter), unname(chi_sc$parameter),
           ifelse(is.null(chi_sr$parameter) || is.na(chi_sr$parameter), (nrow(tab_sr) - 1) * (ncol(tab_sr) - 1),
                  unname(chi_sr$parameter))),
    p = fmt_p(c(kw_s$p.value, chi_sc$p.value, chi_sr$p.value)),
    Efecto = c(sprintf("épsilon² = %.3f", eps2_kw(kw_s$statistic, nrow(d))),
               sprintf("V de Cramér = %.3f", v_cramer(chi_sc, nrow(d), tab_sc)),
               sprintf("V de Cramér = %.3f", v_cramer(chi_sr, nrow(d), tab_sr))),
    Nota = c("", "", ifelse(esp_min < 5, sprintf("Esperada mínima %.1f < 5: p por simulación de Monte Carlo (10,000)", esp_min),
                            sprintf("Esperada mínima %.1f", esp_min))))
  write_csv(t57, file.path(salida, "tabla_5_7_gasto_por_segmento.csv"))
  write_csv(pruebas_seg, file.path(salida, "tabla_5_8_pruebas_segmento.csv"))
  write_csv(as.data.frame(ph_s$p.value) |> mutate(Segmento = rownames(ph_s$p.value), .before = 1),
            file.path(salida, "tabla_5_8b_posthoc_segmento_holm.csv"))
  write_csv(as.data.frame.matrix(tab_sr) |> mutate(Segmento = rownames(tab_sr), .before = 1),
            file.path(salida, "tabla_5_8c_segmento_region.csv"))
  g54 <- ggplot(d, aes(segmento, gasto_futuro_gbp + 1, fill = segmento)) +
    geom_boxplot(alpha = .25, outlier.alpha = .25, outlier.size = .6, width = .55, colour = TINTA2) +
    stat_summary(fun = median, geom = "point", size = 2, colour = TINTA) +
    scale_fill_manual(values = COL_SEG) +
    eje_y_log +
    scale_x_discrete(labels = function(l) paste0(gsub(" y ", " y\n", l), "\n(n = ",
                                                 comma(as.numeric(table(d$segmento)[l])), ")")) +
    labs(x = NULL, y = "Gasto futuro a 6 meses (escala log)") + tema
  guardar(g54, "figura_5_4_gasto_por_segmento.png", 9)
}

# ---- Resumen en consola ----------------------------------------------------------
cat("\nClientes:", nrow(d), "| Czech Republic reclasificados:", n_czech, "\n")
cat("Bartlett región: K2 =", round(bart$statistic, 2), "p", fmt_p(bart$p.value), "\n")
print(t52, row.names = FALSE); print(t54, row.names = FALSE); print(pruebas_region, row.names = FALSE)
print(t56, row.names = FALSE)
if (hay_segmentos) { print(t57, row.names = FALSE); print(pruebas_seg, row.names = FALSE) }
cat("\nResultados en", salida, "\n")
