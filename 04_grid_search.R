# ============================================================
# 04_grid_search.R
# BÚSQUEDA EN MALLA (GRID SEARCH) aplicada a:
#   ¿Qué cultivos de Puno se pierden por helada?  (ENA 2023-2025)
#
#  Paso 1. Malla 5 x 5 de un SVM radial: C (cost) y gamma (rbf_sigma)
#  Paso 2. Resolución de la malla: 3 x 3 vs 5 x 5 vs 9 x 9 (costo vs ganancia)
#  Paso 3. De grueso a fino: una segunda malla alrededor del mejor punto
#  Paso 4. Ruido: el mismo punto en cada pliegue
#  Paso 5. Maldición de la dimensionalidad: 5^k combinaciones
#  Paso 6. La misma idea en otros modelos (random forest, logística)
#  Paso 7. Modelo por defecto vs ajustado, evaluados en 2025 (datos nuevos)
#
# Entrada: datos_procesados/base_modelo_helada.csv (script 02)
# Salida : resultados/grid_*.csv, resultados/*.rds, figuras/G01...G09
# ============================================================

suppressPackageStartupMessages({
  library(tidymodels); library(readr); library(scales)
})
tidymodels_prefer()

SEMILLA    <- 2026
N_AJUSTE   <- 3000   # filas usadas para la búsqueda (el SVM crece con n^2)
N_FINAL    <- 8000   # filas para reentrenar el modelo final
V_PLIEGUES <- 5
NUCLEOS    <- max(1, parallel::detectCores() - 1)

dir.create("figuras", showWarnings = FALSE)
dir.create("resultados", showWarnings = FALSE)

# Paralelo (opcional): reparte los ajustes entre los núcleos del procesador
if (requireNamespace("future", quietly = TRUE)) {
  future::plan(future::multisession, workers = NUCLEOS)
  if (packageVersion("tune") < "1.2.0" && requireNamespace("doFuture", quietly = TRUE))
    doFuture::registerDoFuture()
  cat("Usando", NUCLEOS, "núcleos\n")
}

# ---- Estilo de figuras --------------------------------------------------------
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
tr10 <- if (exists("transform_log10", asNamespace("scales"))) scales::transform_log10() else scales::log10_trans()
fmt  <- function(x) format(signif(x, 2), scientific = FALSE, drop0trailing = TRUE, trim = TRUE)

# ---- Datos ----------------------------------------------------------------------
# sup_sembrada NO entra al modelo: en los cultivos permanentes la ENA la registra como 0
# si hubo cosecha y con su valor real solo si hubo pérdida, así que delata la respuesta
# (fuga de datos). El efecto de quitarla se mide en 05_evaluacion.R.
predictoras <- c("cultivo_grupo", "tipo_cultivo", "n_cultivos_parcela",
                 "provincia", "latitud", "longitud", "anios_experiencia", "n_parcelas",
                 "sup_total_ha", "ua_con_riego", "capacitacion", "asistencia_tecnica",
                 "tam_familia", "sexo", "edad", "educacion", "lengua")

base <- read_csv("datos_procesados/base_modelo_helada.csv", show_col_types = FALSE) |>
  mutate(y = factor(y_helada, levels = c("Si", "No")),       # "Si" = evento de interés
         across(c(cultivo_grupo, tipo_cultivo, provincia, sexo, educacion, lengua), as.factor)) |>
  select(anio, NSEGM, y, all_of(predictoras))

entrenamiento <- base |> filter(anio <  2025)   # 2023-2024
prueba        <- base |> filter(anio == 2025)   # datos nuevos

set.seed(SEMILLA)
muestra_ajuste <- entrenamiento |>
  group_by(anio, y) |> slice_sample(prop = N_AJUSTE / nrow(entrenamiento)) |> ungroup() |>
  select(-anio)
set.seed(SEMILLA)
muestra_final <- entrenamiento |>
  group_by(anio, y) |> slice_sample(prop = N_FINAL / nrow(entrenamiento)) |> ungroup() |>
  select(-anio)

# Validación cruzada agrupada por segmento: el mismo lugar no cae en entrenamiento y validación
set.seed(SEMILLA)
pliegues <- group_vfold_cv(muestra_ajuste, group = NSEGM, v = V_PLIEGUES)

cat("Entrenamiento:", nrow(entrenamiento), "| muestra de búsqueda:", nrow(muestra_ajuste),
    "| prueba 2025:", nrow(prueba), "\n")

# ---- Receta: todo el preprocesamiento dentro del flujo (sin fuga) --------------
receta <- recipe(y ~ ., data = muestra_ajuste) |>
  update_role(NSEGM, new_role = "id") |>
  step_mutate(sup_total_ha = log10(sup_total_ha + 0.01)) |>
  step_other(cultivo_grupo, provincia, threshold = 0.01) |>
  step_dummy(all_nominal_predictors()) |>
  step_zv(all_predictors()) |>
  step_normalize(all_numeric_predictors())   # el SVM necesita variables en la misma escala

metrica <- metric_set(roc_auc)

# ---- SVM radial: las dos perillas -----------------------------------------------
svm_spec <- svm_rbf(cost = tune(), rbf_sigma = tune()) |>
  set_engine("kernlab") |> set_mode("classification")
flujo_svm <- workflow(receta, svm_spec)

malla_svm <- function(k, rango_C = c(-2, 2), rango_gamma = c(-4, 0)) {
  grid_regular(cost(range = rango_C, trans = tr10),
               rbf_sigma(range = rango_gamma),
               levels = k)
}

buscar <- function(flujo, malla, nombre) {
  cat(sprintf("\n>> %s: %d combinaciones x %d pliegues = %d ajustes\n",
              nombre, nrow(malla), V_PLIEGUES, nrow(malla) * V_PLIEGUES))
  set.seed(SEMILLA)
  t <- system.time(
    res <- tune_grid(flujo, resamples = pliegues, grid = malla, metrics = metrica,
                     control = control_grid(save_pred = FALSE))
  )[["elapsed"]]
  mejor <- show_best(res, metric = "roc_auc", n = 1)
  cat(sprintf("   mejor ROC AUC = %.3f  | tiempo = %.0f s\n", mejor$mean, t))
  list(res = res, tiempo = t, malla = malla, nombre = nombre,
       ajustes = nrow(malla) * V_PLIEGUES)
}

# ==== PASO 1 y 2: mallas 3x3, 5x5 y 9x9 =========================================
m3 <- buscar(flujo_svm, malla_svm(3), "Malla 3 x 3")
m5 <- buscar(flujo_svm, malla_svm(5), "Malla 5 x 5")
m9 <- buscar(flujo_svm, malla_svm(9), "Malla 9 x 9")

resumen_mallas <- map_dfr(list(m3, m5, m9), function(m) {
  b <- show_best(m$res, metric = "roc_auc", n = 1)
  tibble(malla = m$nombre, combinaciones = nrow(m$malla), ajustes = m$ajustes,
         tiempo_s = round(m$tiempo, 1), mejor_auc = round(b$mean, 4),
         mejor_C = b$cost, mejor_gamma = b$rbf_sigma)
})
write_csv(resumen_mallas, "resultados/grid_resumen_mallas.csv")
print(resumen_mallas)

# G01: mapa de calor de la malla 5x5 (la figura central)
met5 <- collect_metrics(m5$res) |>
  mutate(C = factor(fmt(cost), levels = fmt(sort(unique(cost)))),
         gamma = factor(fmt(rbf_sigma), levels = fmt(sort(unique(rbf_sigma)))))
mejor5 <- met5 |> slice_max(mean, n = 1, with_ties = FALSE)
peor5  <- met5 |> slice_min(mean, n = 1, with_ties = FALSE)
write_csv(met5 |> select(cost, rbf_sigma, mean, std_err), "resultados/grid_malla_5x5.csv")

g <- ggplot(met5, aes(gamma, C, fill = mean)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = sprintf("%.3f", mean)), size = 4.2,
            color = ifelse(met5$mean > mean(range(met5$mean)) - 0.01, "white", "grey20")) +
  geom_tile(data = mejor5, fill = NA, color = NARANJA, linewidth = 2) +
  scale_fill_gradient(low = "#eef4ec", high = VERDE_OSC, name = "ROC AUC") +
  labs(title = "Búsqueda en malla 5 x 5 del SVM radial",
       subtitle = sprintf("25 combinaciones x %d pliegues = %d ajustes. Mejor: C = %s, γ = %s (AUC %.3f); peor: AUC %.3f",
                          V_PLIEGUES, m5$ajustes, fmt(mejor5$cost), fmt(mejor5$rbf_sigma),
                          mejor5$mean, peor5$mean),
       x = "γ (rbf_sigma, escala log)", y = "C (cost, escala log)", caption = fuente) + tema
guardar(g, "G01_malla_5x5.png", 9, 6.5)

# G02: la misma región vista con tres resoluciones
met_res <- map_dfr(list(m3, m5, m9), ~ collect_metrics(.x$res) |> mutate(malla = .x$nombre)) |>
  mutate(malla = factor(malla, levels = c("Malla 3 x 3", "Malla 5 x 5", "Malla 9 x 9")))
mejores_res <- met_res |> group_by(malla) |> slice_max(mean, n = 1, with_ties = FALSE)
g <- ggplot(met_res, aes(rbf_sigma, cost, color = mean)) +
  geom_point(size = 5) +
  geom_point(data = mejores_res, shape = 21, size = 9, stroke = 1.6, color = NARANJA, fill = NA) +
  scale_x_log10(labels = fmt) + scale_y_log10(labels = fmt) +
  scale_color_gradient(low = "#dfe9dc", high = VERDE_OSC, name = "ROC AUC") +
  facet_wrap(~malla) +
  labs(title = "Más puntos = más resolución, pero también más ajustes",
       x = "γ (rbf_sigma)", y = "C (cost)", caption = fuente) + tema
guardar(g, "G02_resolucion_mallas.png", 12, 5)

# G03: costo vs ganancia
g <- resumen_mallas |>
  mutate(malla = factor(malla, levels = malla)) |>
  pivot_longer(c(mejor_auc, tiempo_s)) |>
  mutate(name = recode(name, mejor_auc = "Mejor ROC AUC", tiempo_s = "Tiempo (segundos)")) |>
  ggplot(aes(malla, value, fill = name)) +
  geom_col(width = .6, show.legend = FALSE) +
  geom_text(aes(label = ifelse(name == "Mejor ROC AUC", sprintf("%.3f", value), round(value))),
            vjust = -.3, size = 4) +
  facet_wrap(~name, scales = "free_y") +
  scale_fill_manual(values = c("Mejor ROC AUC" = VERDE, "Tiempo (segundos)" = NARANJA)) +
  scale_y_continuous(expand = expansion(mult = c(0, .15))) +
  labs(title = "Afinar la malla cuesta mucho más de lo que mejora",
       x = NULL, y = NULL, caption = fuente) + tema
guardar(g, "G03_costo_vs_ganancia.png", 10, 5)

# ==== PASO 3: de grueso a fino ===================================================
lC <- log10(mejor5$cost); lg <- log10(mejor5$rbf_sigma)
fino <- buscar(flujo_svm, malla_svm(5, rango_C = lC + c(-.5, .5), rango_gamma = lg + c(-.5, .5)),
               "Malla fina 5 x 5")
met_fino <- collect_metrics(fino$res)
mejor_fino <- met_fino |> slice_max(mean, n = 1, with_ties = FALSE)
grueso_fino <- tibble(etapa = c("Grueso (5 x 5)", "Fino (5 x 5)"),
                      mejor_auc = c(mejor5$mean, mejor_fino$mean),
                      C = c(mejor5$cost, mejor_fino$cost),
                      gamma = c(mejor5$rbf_sigma, mejor_fino$rbf_sigma),
                      ajustes = c(m5$ajustes, fino$ajustes))
write_csv(grueso_fino, "resultados/grid_grueso_a_fino.csv")

g <- ggplot() +
  geom_point(data = met5, aes(rbf_sigma, cost, color = mean), size = 7) +
  annotate("rect", xmin = 10^(lg - .5), xmax = 10^(lg + .5), ymin = 10^(lC - .5), ymax = 10^(lC + .5),
           fill = NA, color = NARANJA, linewidth = 1.2, linetype = 2) +
  geom_point(data = met_fino, aes(rbf_sigma, cost, color = mean), size = 2.5) +
  geom_point(data = mejor_fino, aes(rbf_sigma, cost), shape = 21, size = 6, stroke = 1.5,
             color = NARANJA, fill = NA) +
  scale_x_log10(labels = fmt) + scale_y_log10(labels = fmt) +
  scale_color_gradient(low = "#dfe9dc", high = VERDE_OSC, name = "ROC AUC") +
  labs(title = "De grueso a fino: una segunda malla alrededor del mejor punto",
       subtitle = sprintf("Grueso: AUC %.3f  ->  Fino: AUC %.3f (C = %s, γ = %s)",
                          mejor5$mean, mejor_fino$mean, fmt(mejor_fino$cost), fmt(mejor_fino$rbf_sigma)),
       x = "γ (rbf_sigma)", y = "C (cost)", caption = fuente) + tema
guardar(g, "G04_grueso_a_fino.png", 9, 6)

# ==== PASO 4: ruido entre pliegues ===============================================
pl <- collect_metrics(m5$res, summarize = FALSE) |>
  filter(.config == mejor5$.config)
write_csv(pl, "resultados/grid_pliegues_mejor.csv")
g <- ggplot(pl, aes(id, .estimate)) +
  geom_col(fill = HIELO, width = .6) +
  geom_hline(yintercept = mean(pl$.estimate), linetype = 2, color = VERDE_OSC) +
  geom_text(aes(label = sprintf("%.3f", .estimate)), vjust = -.3) +
  coord_cartesian(ylim = c(min(pl$.estimate) - .05, max(pl$.estimate) + .03)) +
  labs(title = "La misma combinación da un AUC distinto en cada pliegue",
       subtitle = "Por eso se promedia: cada punto de la malla es una validación cruzada",
       x = NULL, y = "ROC AUC", caption = fuente) + tema
guardar(g, "G05_ruido_pliegues.png", 8, 5)

# ==== PASO 5: maldición de la dimensionalidad ===================================
seg_por_ajuste <- m5$tiempo / m5$ajustes
maldicion <- tibble(hiperparametros = 1:6, valores = 5) |>
  mutate(combinaciones = valores^hiperparametros,
         ajustes = combinaciones * V_PLIEGUES,
         horas_estimadas = ajustes * seg_por_ajuste / 3600)
write_csv(maldicion, "resultados/grid_maldicion.csv")
g <- ggplot(maldicion, aes(factor(hiperparametros), combinaciones)) +
  geom_col(fill = ifelse(maldicion$hiperparametros <= 3, VERDE, NARANJA), width = .6) +
  geom_text(aes(label = paste0(comma(combinaciones), " comb.\n≈ ",
                               ifelse(horas_estimadas < 1, paste0(round(horas_estimadas * 60), " min"),
                                      paste0(round(horas_estimadas, 1), " h")))),
            vjust = -.2, size = 3.6) +
  scale_y_log10(labels = comma, expand = expansion(mult = c(0, .3))) +
  labs(title = "Maldición de la dimensionalidad: 5 valores por hiperparámetro",
       subtitle = sprintf("Tiempo estimado con lo medido en este equipo (%.1f s por ajuste)", seg_por_ajuste),
       x = "Número de hiperparámetros", y = "Combinaciones (escala log)", caption = fuente) + tema
guardar(g, "G06_maldicion_dimensionalidad.png", 9, 5.5)

# ==== PASO 6: la misma malla en otros modelos ===================================
rf_spec <- rand_forest(mtry = tune(), min_n = tune(), trees = 300) |>
  set_engine("ranger") |> set_mode("classification")
flujo_rf <- workflow(receta, rf_spec)
m_rf <- buscar(flujo_rf, grid_regular(mtry(range = c(2, 20)), min_n(range = c(2, 40)), levels = 5),
               "Random forest 5 x 5")

log_spec <- logistic_reg(penalty = tune(), mixture = tune()) |> set_engine("glmnet")
flujo_log <- workflow(receta, log_spec)
m_log <- buscar(flujo_log, grid_regular(penalty(range = c(-4, 0)), mixture(), levels = 5),
                "Logística penalizada 5 x 5")

met_rf <- collect_metrics(m_rf$res)
mejor_rf <- met_rf |> slice_max(mean, n = 1, with_ties = FALSE)
g <- ggplot(met_rf, aes(factor(mtry), factor(min_n), fill = mean)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = sprintf("%.3f", mean)), size = 4,
            color = ifelse(met_rf$mean > mean(range(met_rf$mean)), "white", "grey20")) +
  geom_tile(data = mejor_rf, fill = NA, color = NARANJA, linewidth = 2) +
  scale_fill_gradient(low = "#eef4ec", high = VERDE_OSC, name = "ROC AUC") +
  labs(title = "La misma búsqueda en malla en un random forest",
       subtitle = "mtry = variables por división; min_n = tamaño mínimo de hoja",
       x = "mtry", y = "min_n", caption = fuente) + tema
guardar(g, "G07_malla_random_forest.png", 9, 6.5)

# ==== PASO 7: por defecto vs ajustado, en datos nuevos (2025) ===================
svm_defecto <- workflow(receta, svm_rbf() |> set_engine("kernlab") |> set_mode("classification"))
set.seed(SEMILLA)
cv_defecto <- fit_resamples(svm_defecto, pliegues, metrics = metrica)

# El mismo pliegue con y sin ajuste: comparación pareada (la usa 05_evaluacion.R)
bind_rows(
  collect_metrics(cv_defecto, summarize = FALSE) |> transmute(pliegue = id, modelo = "Por defecto", auc = .estimate),
  collect_metrics(fino$res, summarize = FALSE) |> filter(.config == mejor_fino$.config) |>
    transmute(pliegue = id, modelo = "Con malla", auc = .estimate)
) |> write_csv("resultados/grid_pliegues_defecto_vs_malla.csv")
write_csv(met_rf |> select(mtry, min_n, mean, std_err), "resultados/grid_malla_random_forest.csv")
write_csv(met_res |> select(malla, cost, rbf_sigma, mean, std_err), "resultados/grid_todas_las_mallas.csv")

modelos <- list(
  "SVM por defecto"            = list(flujo = svm_defecto, cv = collect_metrics(cv_defecto)$mean),
  "SVM con búsqueda en malla"  = list(flujo = finalize_workflow(flujo_svm, select_best(fino$res, metric = "roc_auc")),
                                      cv = mejor_fino$mean),
  "Random forest con malla"    = list(flujo = finalize_workflow(flujo_rf, select_best(m_rf$res, metric = "roc_auc")),
                                      cv = mejor_rf$mean),
  "Logística con malla"        = list(flujo = finalize_workflow(flujo_log, select_best(m_log$res, metric = "roc_auc")),
                                      cv = show_best(m_log$res, metric = "roc_auc", n = 1)$mean)
)

preds <- list(); comparacion <- list()
for (nm in names(modelos)) {
  cat("\nReentrenando:", nm, "\n")
  set.seed(SEMILLA)
  ajuste <- fit(modelos[[nm]]$flujo, data = muestra_final)
  p <- predict(ajuste, prueba, type = "prob") |> bind_cols(prueba |> select(NSEGM, y)) |> mutate(modelo = nm)
  preds[[nm]] <- p
  comparacion[[nm]] <- tibble(modelo = nm,
                              auc_validacion = modelos[[nm]]$cv,
                              auc_prueba_2025 = roc_auc(p, y, .pred_Si)$.estimate,
                              pr_auc_prueba_2025 = pr_auc(p, y, .pred_Si)$.estimate)
  if (nm == "SVM con búsqueda en malla") write_rds(ajuste, "resultados/modelo_final_svm.rds")
}
write_csv(bind_rows(preds) |> transmute(modelo, NSEGM, y, prob_si = round(.pred_Si, 5)),
          "resultados/predicciones_2025.csv")
comparacion <- bind_rows(comparacion) |> mutate(across(where(is.numeric), ~ round(.x, 4)))
write_csv(comparacion, "resultados/grid_comparacion_modelos.csv")
print(comparacion)

g <- comparacion |>
  pivot_longer(c(auc_validacion, auc_prueba_2025)) |>
  mutate(name = recode(name, auc_validacion = "Validación cruzada (2023-2024)",
                       auc_prueba_2025 = "Prueba (2025)"),
         modelo = factor(modelo, levels = names(modelos))) |>
  ggplot(aes(value, modelo, fill = name)) +
  geom_col(position = position_dodge(.75), width = .7) +
  geom_text(aes(label = sprintf("%.3f", value)), position = position_dodge(.75), hjust = -.1, size = 3.6) +
  scale_fill_manual(values = c("Validación cruzada (2023-2024)" = GRIS, "Prueba (2025)" = VERDE), name = NULL) +
  scale_x_continuous(limits = c(0, 1.05)) +
  labs(title = "¿Vale la pena la búsqueda en malla?",
       subtitle = "ROC AUC de cada modelo; la prueba usa 2025, un año que el modelo nunca vio",
       x = "ROC AUC", y = NULL, caption = fuente) + tema + theme(legend.position = "top")
guardar(g, "G08_comparacion_modelos.png", 10, 5.5)

curvas <- bind_rows(preds) |> group_by(modelo) |> roc_curve(y, .pred_Si)
g <- ggplot(curvas, aes(1 - specificity, sensitivity, color = modelo)) +
  geom_path(linewidth = 1) +
  geom_abline(linetype = 3, color = GRIS) +
  coord_equal() +
  scale_color_manual(values = c(GRIS, VERDE_OSC, HIELO, NARANJA), name = NULL) +
  labs(title = "Curvas ROC en la prueba 2025",
       x = "1 - especificidad (falsas alarmas)", y = "Sensibilidad (pérdidas detectadas)",
       caption = fuente) + tema + theme(legend.position = "right")
guardar(g, "G09_curvas_roc_2025.png", 9, 6)

# Guardar resultados de la búsqueda para el informe en Quarto
write_rds(list(m3 = m3$res, m5 = m5$res, m9 = m9$res, fino = fino$res,
               rf = m_rf$res, log = m_log$res,
               tiempos = c(m3 = m3$tiempo, m5 = m5$tiempo, m9 = m9$tiempo, fino = fino$tiempo,
                           rf = m_rf$tiempo, log = m_log$tiempo)),
          "resultados/busquedas_malla.rds")

if (requireNamespace("future", quietly = TRUE)) future::plan(future::sequential)
cat("\nListo. Figuras G01-G09 en 'figuras/' y tablas en 'resultados/'.\n")
