# ============================================================
# 05_evaluacion.R
# ¿QUÉ TAN SEGURA ES LA GANANCIA DE LA BÚSQUEDA EN MALLA?
#
#  A. Regla de 1 error estándar: ¿cuántas celdas empatan con la mejor?
#  B. Pliegue por pliegue: SVM por defecto vs SVM con malla
#  C. Intervalos de confianza del AUC en 2025 (bootstrap por segmento)
#  D. Uso práctico: ¿cuántas pérdidas se detectan revisando el 20 % de mayor riesgo?
#  E. Control de fuga: ¿cuánto cambia el AUC si se incluye sup_sembrada?
#
# Entrada: resultados de 04_grid_search.R
# Salida : resultados/eval_*.csv, figuras/G10...G12
# ============================================================

suppressPackageStartupMessages({
  library(tidymodels); library(readr)
})
tidymodels_prefer()

SEMILLA <- 2026
B       <- 1000      # réplicas bootstrap

VERDE <- "#3f8f2f"; VERDE_OSC <- "#1d3a1b"; HIELO <- "#5aa9d6"; NARANJA <- "#e5a648"; GRIS <- "#9a9a9a"
tema <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", color = VERDE_OSC),
        plot.subtitle = element_text(color = "grey35"),
        panel.grid.minor = element_blank(),
        plot.caption = element_text(color = "grey50", size = 9))
fuente <- "Fuente: INEI, ENA 2023-2025. Elaboración propia."
guardar <- function(g, nombre, w = 9, h = 5.5) {
  ggsave(file.path("figuras", nombre), g, width = w, height = h, dpi = 150, bg = "white")
  cat("  figura:", nombre, "\n")
}
fmt <- function(x) format(signif(x, 2), scientific = FALSE, drop0trailing = TRUE, trim = TRUE)

# ==== A. Regla de 1 error estándar =============================================
malla <- read_csv("resultados/grid_malla_5x5.csv", show_col_types = FALSE)
mejor <- malla |> slice_max(mean, n = 1, with_ties = FALSE)
malla <- malla |> mutate(empata = mean >= mejor$mean - mejor$std_err)
cat(sprintf("\nA. Mejor AUC = %.3f (error estándar %.3f). Empatan %d de %d celdas.\n",
            mejor$mean, mejor$std_err, sum(malla$empata), nrow(malla)))
write_csv(malla, "resultados/eval_regla_1se.csv")

g <- malla |>
  mutate(C = factor(fmt(cost), levels = fmt(sort(unique(cost)))),
         gamma = factor(fmt(rbf_sigma), levels = fmt(sort(unique(rbf_sigma))))) |>
  ggplot(aes(gamma, C, fill = empata)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = sprintf("%.3f", mean), color = empata), size = 4.2, show.legend = FALSE) +
  scale_fill_manual(values = c(`TRUE` = VERDE, `FALSE` = "#e6e6e6"),
                    labels = c(`TRUE` = "Empata con la mejor", `FALSE` = "Más de 1 error estándar por debajo"), name = NULL) +
  scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "grey30")) +
  labs(title = "No hay un punto ganador, hay una meseta",
       subtitle = sprintf("%d de %d celdas están a menos de 1 error estándar (%.3f) de la mejor",
                          sum(malla$empata), nrow(malla), mejor$std_err),
       x = "γ (rbf_sigma)", y = "C (cost)", caption = fuente) +
  tema + theme(legend.position = "top")
guardar(g, "G10_regla_1se.png", 9, 6.5)

# ==== B. Pliegue por pliegue ====================================================
pares <- read_csv("resultados/grid_pliegues_defecto_vs_malla.csv", show_col_types = FALSE) |>
  pivot_wider(names_from = modelo, values_from = auc) |>
  mutate(ganancia = `Con malla` - `Por defecto`)
write_csv(pares, "resultados/eval_pliegues_pareados.csv")
cat("\nB. Ganancia de la malla en cada pliegue:\n"); print(pares)

# ==== C. Bootstrap por segmento en 2025 =========================================
# Los cultivos de un mismo segmento se parecen (misma helada), así que se
# remuestrean segmentos completos y no filas sueltas.
pred <- read_csv("resultados/predicciones_2025.csv", show_col_types = FALSE) |>
  mutate(id = row_number(), .by = modelo)
ancho <- pred |> pivot_wider(id_cols = c(id, NSEGM, y), names_from = modelo, values_from = prob_si)
modelos <- setdiff(names(ancho), c("id", "NSEGM", "y"))
es_si <- ancho$y == "Si"

auc_rapido <- function(p, si) {           # AUC = estadístico de Mann-Whitney
  r <- rank(p); n1 <- as.numeric(sum(si)); n0 <- as.numeric(sum(!si))
  (sum(r[si]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
filas <- split(seq_len(nrow(ancho)), ancho$NSEGM)
set.seed(SEMILLA)
boot <- map_dfr(seq_len(B), function(b) {
  i <- unlist(filas[sample(length(filas), replace = TRUE)], use.names = FALSE)
  as_tibble(setNames(lapply(modelos, function(m) auc_rapido(ancho[[m]][i], es_si[i])), modelos))
})
ic <- tibble(modelo = modelos,
             auc  = map_dbl(modelos, ~ auc_rapido(ancho[[.x]], es_si)),
             ic_inf = map_dbl(modelos, ~ quantile(boot[[.x]], .025)),
             ic_sup = map_dbl(modelos, ~ quantile(boot[[.x]], .975)))
write_csv(ic, "resultados/eval_ic_auc_2025.csv")

dif <- function(a, b) {
  d <- boot[[a]] - boot[[b]]
  tibble(comparacion = paste(a, "menos", b),
         diferencia = auc_rapido(ancho[[a]], es_si) - auc_rapido(ancho[[b]], es_si),
         ic_inf = quantile(d, .025), ic_sup = quantile(d, .975))
}
difs <- bind_rows(dif("SVM con búsqueda en malla", "SVM por defecto"),
                  dif("Logística con malla", "SVM con búsqueda en malla"),
                  dif("Logística con malla", "Random forest con malla"))
write_csv(difs, "resultados/eval_diferencias_auc.csv")
cat("\nC. AUC en 2025 con IC 95 %:\n"); print(ic); print(difs, width = Inf)

g <- ic |> mutate(modelo = reorder(modelo, auc)) |>
  ggplot(aes(auc, modelo)) +
  geom_vline(xintercept = .5, linetype = 3, color = GRIS) +
  geom_linerange(aes(xmin = ic_inf, xmax = ic_sup), linewidth = 1.6, color = HIELO) +
  geom_point(size = 4.5, color = VERDE_OSC) +
  geom_text(aes(label = sprintf("%.3f  [%.3f ; %.3f]", auc, ic_inf, ic_sup)), vjust = -1.2, size = 3.8) +
  scale_x_continuous(limits = c(.5, .9)) +
  labs(title = "Cambiar de modelo importó más que afinar la malla",
       subtitle = sprintf("ROC AUC en 2025 con IC 95 %% (bootstrap de %s segmentos, %s réplicas)",
                          length(filas), format(B, big.mark = " ")),
       x = "ROC AUC (0.5 = azar)", y = NULL, caption = fuente) + tema
guardar(g, "G11_ic_auc_2025.png", 10, 5.5)

# ==== D. Uso práctico: priorizar cultivos =======================================
captura <- map_dfr(modelos, function(m) {
  o <- order(-ancho[[m]]); s <- cumsum(es_si[o]) / sum(es_si)
  q <- seq(.01, 1, .01)
  tibble(modelo = m, revisado = q, detectado = s[ceiling(q * length(s))])
})
write_csv(captura, "resultados/eval_captura.csv")
cat("\nD. Pérdidas detectadas revisando el 20 % de mayor riesgo:\n")
print(captura |> filter(abs(revisado - .2) < 1e-9))

g <- ggplot(captura, aes(revisado, detectado, color = modelo)) +
  geom_abline(linetype = 3, color = GRIS) +
  geom_vline(xintercept = .2, linetype = 2, color = "grey60") +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("Logística con malla" = VERDE, "Random forest con malla" = HIELO,
                                "SVM con búsqueda en malla" = NARANJA, "SVM por defecto" = GRIS), name = NULL) +
  scale_x_continuous(labels = scales::percent) + scale_y_continuous(labels = scales::percent) +
  labs(title = "Si solo se pudiera proteger al 20 % de los cultivos",
       subtitle = "Porcentaje de pérdidas por helada de 2025 que cada modelo habría señalado",
       x = "Cultivos revisados, de mayor a menor riesgo", y = "Pérdidas detectadas", caption = fuente) +
  tema + theme(legend.position = "right")
guardar(g, "G12_captura_2025.png", 10, 5.5)

# ==== E. Control de fuga: sup_sembrada ==========================================
base <- read_csv("datos_procesados/base_modelo_helada.csv", show_col_types = FALSE)
fuga <- base |>
  mutate(grupo = if_else(tipo_cultivo == "Transitorio", "Transitorio", "Permanente")) |>
  group_by(grupo, y_helada) |>
  summarise(n = n(), pct_superficie_cero = round(100 * mean(coalesce(sup_sembrada == 0, FALSE)), 1),
            .groups = "drop")
write_csv(fuga, "resultados/eval_fuga_superficie.csv")
cat("\nE. % de cultivos con superficie sembrada igual a 0:\n"); print(fuga)

# La misma logística (penalización fija), con y sin la variable sospechosa
base_vars <- c("cultivo_grupo", "tipo_cultivo", "n_cultivos_parcela", "provincia", "latitud",
               "longitud", "anios_experiencia", "n_parcelas", "sup_total_ha", "ua_con_riego",
               "capacitacion", "asistencia_tecnica", "tam_familia", "sexo", "edad", "educacion", "lengua")
datos <- base |> mutate(y = factor(y_helada, levels = c("Si", "No")),
                        sup_total_ha = log10(sup_total_ha + .01),
                        sup_sembrada = log10(sup_sembrada + .01))
auc_con <- function(vars) {
  tr <- datos |> filter(anio < 2025) |> select(y, all_of(vars))
  te <- datos |> filter(anio == 2025)
  rec <- recipe(y ~ ., data = tr) |> step_impute_median(all_numeric_predictors()) |>
    step_other(all_nominal_predictors(), threshold = .01) |>
    step_dummy(all_nominal_predictors()) |> step_zv(all_predictors()) |>
    step_normalize(all_numeric_predictors())
  f <- workflow(rec, logistic_reg(penalty = .001, mixture = .5) |> set_engine("glmnet")) |> fit(tr)
  roc_auc_vec(te$y, predict(f, te, type = "prob")$.pred_Si)
}
efecto <- tibble(variables = c("Sin sup_sembrada (usado)", "Con sup_sembrada (fuga)"),
                 auc_2025 = c(auc_con(base_vars), auc_con(c(base_vars, "sup_sembrada"))))
write_csv(efecto, "resultados/eval_efecto_fuga.csv")
print(efecto)

cat("\nListo. Figuras G10-G12 y tablas resultados/eval_*.csv\n")
