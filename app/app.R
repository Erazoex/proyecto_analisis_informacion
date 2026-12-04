# =============================================================================
# app.R — Tablero de segmentación y pronóstico de gasto (Hito 4, despliegue)
# Proyecto MTIC410 · Grupo 4
#
# Usuario final: ventas, mercadeo y planificación comercial.
# Lee únicamente los archivos de app/datos/ (contrato con el analista de
# modelos). Ejecutar localmente:  shiny::runApp("app")
# Publicar:                       rsconnect::deployApp("app")
# =============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(DT)
library(jsonlite)

# ---- 1. Datos del contrato ---------------------------------------------------
ruta <- function(f) file.path("datos", f)
clientes <- readRDS(ruta("clientes_scored.rds"))
perfil   <- read.csv(ruta("perfil_segmentos.csv"), fileEncoding = "UTF-8", check.names = FALSE)
metricas <- read.csv(ruta("metricas_modelos.csv"), fileEncoding = "UTF-8", check.names = FALSE)
alternativas <- read.csv(ruta("alternativas_agrupacion.csv"), fileEncoding = "UTF-8", check.names = FALSE)
meta     <- fromJSON(ruta("metadatos.json"))
NIVELES_REGION <- levels(clientes$region)
MODELO   <- meta$modelo_elegido

NOMBRES_SEG <- levels(clientes$segmento)
COL_SEG <- setNames(c("#2a78d6", "#1baf7a", "#eb6834", "#8a8984", "#8f5bd6", "#d6b52a")[seq_along(NOMBRES_SEG)],
                    NOMBRES_SEG)
TINTA <- "#0b0b0b"; TINTA2 <- "#52514e"; GRID <- "#e1e0d9"

libras <- function(x, dec = 0) paste0("£", formatC(x, format = "f", digits = dec, big.mark = ","))
entero <- function(x) formatC(x, format = "d", big.mark = ",")

tema <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", colour = TINTA),
        plot.subtitle = element_text(colour = TINTA2),
        axis.text = element_text(colour = TINTA2), axis.title = element_text(colour = TINTA2),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = GRID),
        legend.position = "top", legend.title = element_blank(),
        legend.text = element_text(size = 10))

IDIOMA_DT <- list(info = "Mostrando _START_ a _END_ de _TOTAL_ clientes", infoEmpty = "Sin clientes",
                  zeroRecords = "Sin resultados", paginate = list(previous = "Anterior", `next` = "Siguiente"))

# ---- Relaciones entre variables ----
PRED_REL <- c("recencia_dias", "frecuencia", "valor_monetario_gbp", "ticket_promedio_gbp", "unidades",
              "productos_distintos", "antiguedad_dias", "meses_activos", "tasa_cancelacion")
ETIQ_REL <- c(recencia_dias = "Recencia (días)", frecuencia = "Frecuencia (facturas)",
              valor_monetario_gbp = "Valor monetario (£)", ticket_promedio_gbp = "Ticket promedio (£)",
              unidades = "Unidades", productos_distintos = "Productos distintos",
              antiguedad_dias = "Antigüedad (días)", meses_activos = "Meses activos",
              tasa_cancelacion = "Tasa de cancelación")
COL_REGION <- c("Reino Unido" = "#2a78d6", "Resto Europa" = "#eb6834", "Fuera Europa" = "#1baf7a")
CORTES_X <- c(1, 2, 4, 11, 31, 101, 1001, 10001, 100001)
eje_gasto_log <- scale_y_log10(breaks = c(1, 11, 101, 1001, 10001, 100001),
                               labels = c("£0", "£10", "£100", "£1,000", "£10,000", "£100,000"))
fuerza <- function(r) as.character(cut(abs(r), c(-Inf, .1, .3, .5, .7, Inf), right = FALSE,
                                       labels = c("Nula", "Débil", "Moderada", "Fuerte", "Muy fuerte")))
texto_kw <- function(x, g) {
  g <- droplevels(factor(g))
  if (nlevels(g) < 2) return(p(class = "small text-muted", "Se necesitan al menos dos grupos."))
  kw <- kruskal.test(x, g)
  p(class = "small text-muted mb-0",
    sprintf("Kruskal-Wallis: H = %.1f, gl = %d, p %s; épsilon² = %.3f (%s).",
            kw$statistic, kw$parameter, if (kw$p.value < 0.001) "< 0.001" else sprintf("= %.3f", kw$p.value),
            kw$statistic / (length(x) - 1),
            ifelse(kw$statistic / (length(x) - 1) < 0.01, "efecto muy pequeño",
                   ifelse(kw$statistic / (length(x) - 1) < 0.08, "efecto pequeño",
                          ifelse(kw$statistic / (length(x) - 1) < 0.26, "efecto moderado", "efecto grande")))))
}

# ---- 2. Criterios de éxito (Hito 2 + Fase 4) ----------------------------------
glob <- metricas |> filter(segmento == "Todos")
g_mod <- glob |> filter(modelo == MODELO)
g_h2  <- glob |> filter(tipo == "referencia_hito2")
g_ing <- glob |> filter(tipo == "referencia_ingenua")
mae_final <- g_mod$mae
mejora <- function(ref, val) 100 * (ref - val) / ref
mej_h2_mae  <- mejora(g_h2$mae, g_mod$mae)
mej_ing_mae <- mejora(g_ing$mae, g_mod$mae)
mej_ing_rmse <- mejora(g_ing$rmse, g_mod$rmse)
sil     <- meta$segmentacion$silueta
min_seg <- meta$segmentacion$min_segmento_pct
cumple_seg <- sil >= 0.30 && min_seg >= 5
N_KPI <- 6   # indicadores de la pestaña Resumen
si_no <- function(x) ifelse(is.na(x), "Ver informe", ifelse(x, "Sí", "No"))
dif <- function(x) ifelse(x >= 0, sprintf("%.1f %% menor", x), sprintf("%.1f %% mayor", -x))

criterios <- data.frame(
  Origen = c(rep("Hito 2", 8), rep("Fase 4", 6)),
  Criterio = c("Conjunto analítico", "Agrupación: alternativas comparadas", "Agrupación: coeficiente de silueta",
               "Agrupación: tamaño de los segmentos", "Comparación de modelos",
               "Mejora frente a la línea base del Hito 2", "Supuestos de la regresión", "Tablero",
               "Reproducibilidad", "Superación del predictor ingenuo", "R² en escala logarítmica",
               "Correlación de Spearman (predicho y real)", "Captura del decil superior",
               "Discriminación de recompra (AUC)"),
  Meta = c("≥ 1,000 clientes y ≥ 10 variables", "≥ 2 alternativas", "≥ 0.30", "Ningún segmento < 5 %",
           "≥ 2 modelos con MAE y RMSE en prueba", "MAE ≥ 10 % menor que el gasto de los últimos 6 meses",
           "Análisis de residuos documentado", "≥ 5 indicadores",
           "0 clientes compartidos entre entrenamiento y prueba; semilla 2026",
           "MAE y RMSE ≥ 20 % menores que la mediana", "≥ 0.45", "≥ 0.65",
           "El 10 % con mayor pronóstico concentra ≥ 50 % del gasto real", "Informativo, sin umbral"),
  Resultado = c(sprintf("%s clientes, %s variables", entero(meta$n_clientes), meta$n_variables),
                sprintf("%s alternativas", meta$segmentacion$alternativas_comparadas),
                sprintf("%.3f", sil), sprintf("Mínimo %.1f %%", min_seg),
                sprintf("%s modelos", sum(glob$tipo == "modelo")),
                sprintf("MAE %s (%s frente a %s)", dif(mej_h2_mae), libras(g_mod$mae), libras(g_h2$mae)),
                "Sección 7 del informe", sprintf("%s indicadores", N_KPI),
                sprintf("%s compartidos; semilla %s", meta$clientes_compartidos_train_test, meta$semilla),
                sprintf("MAE %s; RMSE %s", dif(mej_ing_mae), dif(mej_ing_rmse)),
                sprintf("%.3f", g_mod$r2_log), sprintf("%.3f", g_mod$spearman),
                sprintf("%.1f %%", 100 * g_mod$captura_top10), sprintf("%.3f", meta$auc_recompra)),
  Cumple = c(si_no(meta$n_clientes >= 1000 && meta$n_variables >= 10),
             si_no(meta$segmentacion$alternativas_comparadas >= 2), si_no(sil >= 0.30), si_no(min_seg >= 5),
             si_no(sum(glob$tipo == "modelo") >= 2), si_no(mej_h2_mae >= 10), "Ver informe",
             si_no(N_KPI >= 5), si_no(meta$clientes_compartidos_train_test == 0),
             si_no(mej_ing_mae >= 20 && mej_ing_rmse >= 20), si_no(g_mod$r2_log >= 0.45),
             si_no(g_mod$spearman >= 0.65), si_no(g_mod$captura_top10 >= 0.50), "—"),
  check.names = FALSE)

# ---- 3. Interfaz -----------------------------------------------------------
tarjeta_kpi <- function(titulo, salida) {
  value_box(title = titulo, value = textOutput(salida), theme = "light")
}

aviso_provisional <- if (isTRUE(meta$provisional)) {
  div(class = "alert alert-warning py-2 mb-0",
      strong("Resultados provisionales. "),
      "Las cifras se actualizarán con los resultados finales de agrupación y predicción.")
}

ui <- page_navbar(
  fillable = FALSE,
  title = "Clientes Online Retail · Segmentos y pronóstico",
  theme = bs_theme(version = 5, primary = "#2a78d6", base_font = font_google("Inter", local = FALSE),
                   "navbar-bg" = "#ffffff"),
  sidebar = sidebar(
    width = 260,
    selectInput("region", "Región", c("Todas", NIVELES_REGION)),
    checkboxGroupInput("segs", "Segmentos", NOMBRES_SEG, selected = NOMBRES_SEG),
    hr(),
    p(class = "small text-muted",
      "Historial: ", meta$ventana_observacion, br(),
      "Pronóstico: ", meta$ventana_prediccion, br(),
      "Modelo: ", MODELO)
  ),
  header = aviso_provisional,

  nav_panel("Resumen",
    layout_column_wrap(width = 1/3, fill = FALSE,
      tarjeta_kpi("Clientes activos", "k_clientes"),
      tarjeta_kpi("Gasto histórico (18 meses)", "k_gasto"),
      tarjeta_kpi("Ticket promedio (mediana)", "k_ticket"),
      tarjeta_kpi("Gasto pronosticado próximo semestre", "k_pron"),
      tarjeta_kpi("Clientes en riesgo de no volver", "k_riesgo"),
      tarjeta_kpi("Error del modelo (MAE en prueba)", "k_mae")
    ),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Clientes por segmento"), plotOutput("g_tam", height = 300)),
      card(card_header("Gasto pronosticado por segmento"), plotOutput("g_pron_seg", height = 300))
    )
  ),

  nav_panel("Relaciones",
    layout_columns(col_widths = c(7, 5),
      card(card_header("Predictor frente a gasto futuro"),
           selectInput("r_var", NULL, choices = setNames(PRED_REL, ETIQ_REL[PRED_REL]),
                       selected = "valor_monetario_gbp", width = "320px"),
           uiOutput("r_rho"),
           plotOutput("g_rel_disp", height = 340)),
      card(card_header("Correlación de Spearman con el gasto futuro"),
           tableOutput("t_rel_spearman"),
           p(class = "small text-muted",
             "Spearman, porque ninguna variable es normal (Shapiro-Wilk, p < 0.001). ",
             "Asociación, no causalidad. Se recalcula con los filtros."))
    ),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Gasto futuro por región"), uiOutput("r_kw_region"),
           plotOutput("g_rel_region", height = 320)),
      card(card_header("Gasto futuro por segmento"), uiOutput("r_kw_seg"),
           plotOutput("g_rel_seg", height = 320))
    )
  ),

  nav_panel("Segmentos",
    layout_columns(col_widths = c(7, 5),
      card(card_header("Frecuencia frente a valor monetario (escala log)"),
           plotOutput("g_disp", height = 380)),
      card(card_header("Calidad de la agrupación"),
           uiOutput("v_seg"),
           tableOutput("t_alternativas"))
    ),
    card(card_header("Perfil y acción recomendada por segmento"), DTOutput("t_perfil", fill = FALSE))
  ),

  nav_panel("Pronóstico",
      card(card_header("Clientes de alto valor en riesgo"),
           p(class = "small text-muted",
             "Valor histórico en el 25 % superior y probabilidad de volver a comprar menor a ",
             meta$umbral_riesgo * 100, " %. Lista para la campaña de retención."),
           DTOutput("t_riesgo", fill = FALSE),
           div(downloadButton("dl_riesgo", "Descargar lista (CSV)", class = "btn-sm mt-2"))),
      card(card_header("Top 20 clientes por gasto esperado"), DTOutput("t_top", fill = FALSE))
  ),

  nav_panel("Criterios y desempeño",
    card(card_header("Criterios de éxito: Hito 2 y Fase 4"),
         DTOutput("t_criterios", fill = FALSE),
         p(class = "small text-muted mt-2",
           "Se verifican sobre el conjunto de prueba (", entero(meta$n_prueba), " clientes). ",
           "Modelo evaluado: ", MODELO, ".")),
    card(card_header("Métricas por modelo (conjunto de prueba)"), uiOutput("v_mae"),
         tableOutput("t_metricas")),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Error absoluto medio por segmento (£)"), plotOutput("g_mae_seg", height = 330)),
      card(card_header("Sesgo por segmento: predicho − real (£)"), plotOutput("g_sesgo", height = 330))
    ),
    card(card_header("Predicho frente a real (prueba, escala log)"), plotOutput("g_pvr", height = 340))
  ),

  nav_panel("Seguimiento",
    card(card_header("Plan de seguimiento"),
      tableOutput("t_plan"),
      p(class = "small text-muted", "Umbrales propuestos; validar con el experto del dominio.")),
    card(card_header("Versión de los datos y del modelo"), tableOutput("t_meta"))
  ),
  nav_spacer(),
  nav_item(tags$a("Repositorio", href = "https://github.com/Erazoex/proyecto_analisis_informacion",
                  target = "_blank"))
)

# ---- 4. Servidor ------------------------------------------------------------
server <- function(input, output, session) {

  filtrados <- reactive({
    x <- clientes |> filter(segmento %in% input$segs)
    if (input$region != "Todas") x <- x |> filter(region == input$region)
    shiny::validate(need(nrow(x) > 0, "No hay clientes con esos filtros."))
    x
  })

  # KPIs
  output$k_clientes <- renderText(entero(nrow(filtrados())))
  output$k_gasto    <- renderText(libras(sum(filtrados()$valor_monetario_gbp)))
  output$k_ticket   <- renderText(libras(median(filtrados()$ticket_promedio_gbp)))
  output$k_pron     <- renderText(libras(sum(filtrados()$gasto_predicho)))
  output$k_riesgo   <- renderText(sprintf("%s (%.0f %%)", entero(sum(filtrados()$en_riesgo)),
                                          100 * mean(filtrados()$en_riesgo)))
  output$k_mae      <- renderText(libras(mae_final))

  output$g_tam <- renderPlot(res = 110, {
    filtrados() |> count(segmento) |>
      ggplot(aes(n, reorder(segmento, n), fill = segmento)) + geom_col(width = .65, show.legend = FALSE) +
      geom_text(aes(label = entero(n)), hjust = -0.15, colour = TINTA2) +
      scale_fill_manual(values = COL_SEG) + scale_x_continuous(expand = expansion(c(0, .15))) +
      labs(x = "Clientes", y = NULL) + tema
  })
  output$g_pron_seg <- renderPlot(res = 110, {
    filtrados() |> group_by(segmento) |> summarise(g = sum(gasto_predicho)) |>
      mutate(p = g / sum(g)) |>
      ggplot(aes(g, reorder(segmento, g), fill = segmento)) + geom_col(width = .65, show.legend = FALSE) +
      geom_text(aes(label = sprintf("%s · %.0f %%", libras(g), 100 * p)), hjust = -0.08, colour = TINTA2) +
      scale_fill_manual(values = COL_SEG) +
      scale_x_continuous(labels = function(v) libras(v), expand = expansion(c(0, .35))) +
      labs(x = "Gasto pronosticado (£)", y = NULL) + tema
  })

  # Relaciones
  output$r_rho <- renderUI({
    x <- filtrados(); r <- suppressWarnings(cor(x[[input$r_var]], x$gasto_futuro_gbp, method = "spearman"))
    p(class = "mb-1", sprintf("rho de Spearman = %.2f (%s, %s), n = %s", r, fuerza(r),
                              ifelse(r >= 0, "positiva", "negativa"), entero(nrow(x))))
  })
  output$g_rel_disp <- renderPlot(res = 110, {
    x <- filtrados()
    ggplot(x, aes(pmax(.data[[input$r_var]], 0) + 1, gasto_futuro_gbp + 1)) +
      geom_point(alpha = .25, size = 1.1, colour = "#2a78d6") +
      geom_smooth(method = "loess", se = FALSE, colour = TINTA, linewidth = .7, formula = y ~ x) +
      scale_x_log10(breaks = CORTES_X, labels = formatC(CORTES_X - 1, format = "d", big.mark = ",")) +
      eje_gasto_log +
      labs(x = paste(ETIQ_REL[[input$r_var]], "(escala log)"), y = "Gasto futuro a 6 meses") + tema
  })
  output$t_rel_spearman <- renderTable({
    x <- filtrados()
    r <- sapply(PRED_REL, function(v) suppressWarnings(cor(x[[v]], x$gasto_futuro_gbp, method = "spearman")))
    data.frame(Predictor = ETIQ_REL[PRED_REL], rho = r, Fuerza = fuerza(r), check.names = FALSE) |>
      arrange(desc(abs(rho)))
  }, digits = 3, striped = TRUE, spacing = "xs")
  output$r_kw_region <- renderUI(texto_kw(filtrados()$gasto_futuro_gbp, filtrados()$region))
  output$r_kw_seg <- renderUI(texto_kw(filtrados()$gasto_futuro_gbp, filtrados()$segmento))
  caja <- function(x, var, colores) {
    ggplot(x, aes(.data[[var]], gasto_futuro_gbp + 1, fill = .data[[var]])) +
      geom_boxplot(alpha = .3, outlier.alpha = .25, outlier.size = .7, width = .55, colour = TINTA2,
                   show.legend = FALSE) +
      stat_summary(fun = median, geom = "point", size = 2.2, colour = TINTA) +
      scale_fill_manual(values = colores) + eje_gasto_log +
      scale_x_discrete(labels = function(l) gsub(" y ", " y\n", l)) +
      labs(x = NULL, y = "Gasto futuro a 6 meses") + tema + theme(legend.position = "none")
  }
  output$g_rel_region <- renderPlot(res = 110, caja(filtrados(), "region", COL_REGION))
  output$g_rel_seg <- renderPlot(res = 110, caja(filtrados(), "segmento", COL_SEG))

  # Segmentos
  output$g_disp <- renderPlot(res = 110, {
    filtrados() |> filter(valor_monetario_gbp > 0) |>
      ggplot(aes(frecuencia, valor_monetario_gbp, colour = segmento)) +
      geom_jitter(alpha = .45, size = 1.4, width = .08, height = 0) +
      scale_x_log10() + scale_y_log10(labels = function(v) libras(v)) +
      scale_colour_manual(values = COL_SEG) +
      labs(x = "Facturas (log)", y = "Gasto neto 18 meses (log)") + tema +
      guides(colour = guide_legend(override.aes = list(size = 3, alpha = 1)))
  })
  output$v_seg <- renderUI({
    div(class = if (cumple_seg) "alert alert-success" else "alert alert-danger",
        strong(if (cumple_seg) "Cumple el criterio. " else "No cumple el criterio. "),
        sprintf("Silueta %.2f (meta ≥ 0.30); segmento más pequeño %.1f %% (meta ≥ 5 %%).", sil, min_seg))
  })
  output$t_alternativas <- renderTable({
    alternativas |>
      transmute(`Técnica` = tecnica, k = as.integer(k), Silueta = sprintf("%.3f", silueta),
                `Segmento mínimo (%)` = sprintf("%.1f", min_segmento_pct))
  }, striped = TRUE, spacing = "xs")
  output$t_perfil <- renderDT({
    perfil |> transmute(Segmento = segmento, Clientes = n, `% clientes` = pct_clientes,
                        `Recencia (días)` = recencia_mediana, Facturas = frecuencia_mediana,
                        `Valor mediano (£)` = valor_mediano_gbp, `Ticket mediano (£)` = ticket_mediano_gbp,
                        `Gasto pronosticado (£)` = gasto_predicho_total_gbp, `% en riesgo` = pct_en_riesgo,
                        `Acción recomendada` = accion) |>
      datatable(rownames = FALSE, options = list(dom = "t", ordering = FALSE)) |>
      formatCurrency(c("Valor mediano (£)", "Ticket mediano (£)", "Gasto pronosticado (£)"), "£", digits = 0)
  })

  # Pronóstico
  tabla_clientes <- function(x) {
    x |> transmute(Cliente = customer_id, Segmento = segmento, `Región` = region,
                   `Gasto pronosticado (£)` = round(gasto_predicho),
                   `Prob. de volver` = round(prob_compra, 2),
                   `Valor histórico (£)` = round(valor_monetario_gbp), `Recencia (días)` = recencia_dias)
  }
  output$t_top <- renderDT({
    filtrados() |> arrange(desc(gasto_predicho)) |> head(20) |> tabla_clientes() |>
      datatable(rownames = FALSE, class = "compact stripe", options = list(pageLength = 10, dom = "tp", language = IDIOMA_DT)) |>
      formatCurrency(c("Gasto pronosticado (£)", "Valor histórico (£)"), "£", digits = 0)
  })
  riesgo <- reactive(filtrados() |> filter(alto_valor_en_riesgo) |> arrange(desc(valor_monetario_gbp)))
  output$t_riesgo <- renderDT({
    riesgo() |> tabla_clientes() |>
      datatable(rownames = FALSE, class = "compact stripe", options = list(pageLength = 10, dom = "tip", language = IDIOMA_DT)) |>
      formatCurrency(c("Gasto pronosticado (£)", "Valor histórico (£)"), "£", digits = 0)
  })
  output$dl_riesgo <- downloadHandler(
    filename = function() paste0("clientes_alto_valor_en_riesgo_", Sys.Date(), ".csv"),
    content = function(f) write.csv(tabla_clientes(riesgo()), f, row.names = FALSE, fileEncoding = "UTF-8"))

  # Criterios y desempeño
  output$t_criterios <- renderDT({
    datatable(criterios, rownames = FALSE, class = "compact",
              options = list(dom = "t", ordering = FALSE, pageLength = 50)) |>
      formatStyle("Cumple", fontWeight = "bold",
                  color = styleEqual(c("Sí", "No"), c("#1a7f4b", "#b42318")))
  })
  output$v_mae <- renderUI({
    ok <- mej_h2_mae >= 10
    div(class = if (ok) "alert alert-success py-2" else "alert alert-warning py-2",
        sprintf("%s. Frente a la línea base del Hito 2: MAE %s (meta: al menos 10 %% menor). Frente a la mediana: MAE %s y RMSE %s (meta: al menos 20 %% menores).",
                MODELO, dif(mej_h2_mae), dif(mej_ing_mae), dif(mej_ing_rmse)))
  })
  output$t_metricas <- renderTable({
    glob |> transmute(Modelo = modelo, `MAE (£)` = sprintf("%.0f", mae), `RMSE (£)` = sprintf("%.0f", rmse),
                      `R² log` = sprintf("%.2f", r2_log),
                      Spearman = ifelse(is.na(spearman), "—", sprintf("%.2f", spearman)),
                      `Top 10 %` = sprintf("%.0f %%", 100 * captura_top10), `Sesgo (£)` = sprintf("%.0f", sesgo))
  }, striped = TRUE, spacing = "xs")
  por_seg <- metricas |> filter(segmento != "Todos", tipo != "referencia_ingenua") |>
    mutate(segmento = factor(segmento, levels = rev(NOMBRES_SEG)))
  ref_h2 <- unique(por_seg$modelo[por_seg$tipo == "referencia_hito2"])
  mods <- unique(por_seg$modelo[por_seg$tipo == "modelo"])
  col_mod <- setNames(c("#8a8984", c("#2a78d6", "#eb6834", "#1baf7a", "#8f5bd6", "#d6b52a", "#c2185b")[seq_along(mods)]), c(ref_h2, mods))
  por_seg$modelo <- factor(por_seg$modelo, levels = c(ref_h2, mods))
  etiqueta_modelo <- function(l) sub("Línea base: gasto de los últimos 6 meses", "Línea base (Hito 2)", l, fixed = TRUE)
  output$g_mae_seg <- renderPlot(res = 110, {
    ggplot(por_seg, aes(mae, segmento, fill = modelo)) +
      geom_col(position = position_dodge(.75), width = .7) +
      scale_fill_manual(values = col_mod, labels = etiqueta_modelo) + scale_x_continuous(labels = function(v) libras(v)) +
      guides(fill = guide_legend(ncol = 2)) +
      labs(x = "MAE (£)", y = NULL) + tema
  })
  output$g_sesgo <- renderPlot(res = 110, {
    ggplot(por_seg, aes(sesgo, segmento, fill = modelo)) +
      geom_col(position = position_dodge(.75), width = .7) + geom_vline(xintercept = 0, colour = TINTA2) +
      scale_fill_manual(values = col_mod, labels = etiqueta_modelo) + scale_x_continuous(labels = function(v) libras(v)) +
      guides(fill = guide_legend(ncol = 2)) +
      labs(x = "Negativo = subestima (lo más grave)", y = NULL) + tema
  })
  output$g_pvr <- renderPlot(res = 110, {
    clientes |> filter(particion == "prueba") |>
      ggplot(aes(gasto_futuro_gbp + 1, gasto_predicho + 1, colour = segmento)) +
      geom_abline(linetype = 2, colour = TINTA2) + geom_point(alpha = .5, size = 1.4) +
      scale_x_log10(breaks = 10^(0:5), labels = libras(c(0, 10^(1:5)))) +
      scale_y_log10(breaks = 10^(0:5), labels = libras(c(0, 10^(1:5)))) +
      scale_colour_manual(values = COL_SEG) + labs(x = "Real", y = "Predicho") + tema +
      guides(colour = guide_legend(override.aes = list(size = 3, alpha = 1)))
  })

  # Seguimiento
  output$t_plan <- renderTable(data.frame(
    `Qué` = c("Beneficio de campañas", "Precisión del pronóstico", "Estabilidad de segmentos",
              "Actualización de datos", "Reentrenamiento"),
    `Cómo se mide` = c("Gasto de clientes contactados frente a un grupo de control del mismo segmento (10 % sin contacto)",
                       "MAE real del semestre frente al MAE de prueba",
                       "% de clientes que cambian de segmento; silueta",
                       "Nuevas transacciones al pipeline de scripts R",
                       "Ventanas móviles de 18 + 6 meses"),
    Frecuencia = c("Al cierre de cada campaña", "Semestral", "Trimestral", "Mensual", "Semestral o por disparador"),
    `Disparador` = c("Sin diferencia en 2 campañas seguidas: revisar acciones",
                     "MAE real > 20 % sobre el de prueba: reentrenar",
                     "Silueta < 0.25 o cambios > 30 %: reagrupar", "—", "—"),
    check.names = FALSE), striped = TRUE)
  output$t_meta <- renderTable(data.frame(
    Campo = c("Resultados", "Generado", "Generado por", "Clientes (entrenamiento / prueba)",
              "Línea base", "Segmentación", "Modelo elegido", "Clasificador de recompra"),
    Valor = c(if (isTRUE(meta$provisional)) "Provisionales" else "Finales", meta$generado, meta$generado_por,
              sprintf("%s (%s / %s)", entero(meta$n_clientes), entero(meta$n_entrenamiento), entero(meta$n_prueba)),
              meta$linea_base, sprintf("%s, k = %s", meta$segmentacion$tecnica, meta$segmentacion$k),
              meta$modelo_elegido, meta$clasificador_recompra)), striped = TRUE)
}

shinyApp(ui, server)
