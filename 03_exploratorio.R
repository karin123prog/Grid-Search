# ============================================================
# 03_exploratorio.R
# Análisis exploratorio: ¿qué cultivos de Puno se pierden por helada?
# Entrada : datos_procesados/base_modelo_helada.csv  (script 02)
# Salida  : figuras/E01...E08.png  y  resultados/eda_*.csv
# ============================================================

suppressPackageStartupMessages({
  library(dplyr); library(readr); library(ggplot2); library(forcats)
  library(tidyr); library(scales)
})

dir.create("figuras", showWarnings = FALSE)
dir.create("resultados", showWarnings = FALSE)

base <- read_csv("datos_procesados/base_modelo_helada.csv", show_col_types = FALSE) |>
  mutate(helada = as.integer(y_helada == "Si"))

# Paleta del proyecto
VERDE <- "#3f8f2f"; VERDE_OSC <- "#1d3a1b"; HIELO <- "#5aa9d6"; GRIS <- "#9a9a9a"
tema <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", color = VERDE_OSC),
        plot.subtitle = element_text(color = "grey35"),
        panel.grid.minor = element_blank(),
        plot.caption = element_text(color = "grey50", size = 9))
fuente <- "Fuente: INEI, Encuesta Nacional Agropecuaria 2023-2025. Elaboración propia."
guardar <- function(g, nombre, w = 9, h = 5.5) {
  ggsave(file.path("figuras", nombre), g, width = w, height = h, dpi = 150, bg = "white")
  cat("  figura:", nombre, "\n")
}

# ---- E01: tasa de pérdida por helada según año --------------------------------
t_anio <- base |> group_by(anio) |>
  summarise(cultivos = n(), perdidos = sum(helada), tasa = mean(helada))
write_csv(t_anio, "resultados/eda_tasa_anio.csv")
g <- ggplot(t_anio, aes(factor(anio), tasa)) +
  geom_col(fill = HIELO, width = .6) +
  geom_text(aes(label = paste0(percent(tasa, .1), "\n(", comma(perdidos), " de ", comma(cultivos), ")")),
            vjust = -.2, size = 4) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .25))) +
  labs(title = "Cultivos perdidos por helada en Puno",
       subtitle = "2023 y 2025 fueron años de heladas fuertes; 2024 fue un año tranquilo",
       x = NULL, y = "% de cultivos perdidos", caption = fuente) + tema
guardar(g, "E01_tasa_por_anio.png", 8, 5)

# ---- E02: tasa por grupo de cultivo -------------------------------------------
t_cult <- base |> group_by(cultivo_grupo) |>
  summarise(n = n(), tasa = mean(helada)) |> filter(n >= 50)
write_csv(t_cult, "resultados/eda_tasa_cultivo.csv")
g <- ggplot(t_cult, aes(tasa, fct_reorder(cultivo_grupo, tasa))) +
  geom_col(aes(fill = tasa > .2), width = .7, show.legend = FALSE) +
  geom_text(aes(label = paste0(percent(tasa, 1), "  (n = ", comma(n), ")")), hjust = -.05, size = 3.6) +
  scale_fill_manual(values = c(`TRUE` = HIELO, `FALSE` = GRIS)) +
  scale_x_continuous(labels = percent, expand = expansion(mult = c(0, .35))) +
  labs(title = "Los granos andinos son los más sensibles",
       subtitle = "Porcentaje de cultivos perdidos por helada, 2023-2025",
       x = NULL, y = NULL, caption = fuente) + tema
guardar(g, "E02_tasa_por_cultivo.png", 9, 6)

# ---- E03: mapa de segmentos --------------------------------------------------
t_seg <- base |> group_by(NSEGM, anio, latitud, longitud) |>
  summarise(n = n(), tasa = mean(helada), .groups = "drop")
g <- ggplot(t_seg, aes(longitud, latitud)) +
  geom_point(aes(color = tasa, size = n), alpha = .8) +
  scale_color_gradient(low = "#e8e2c9", high = "#1f5f99", labels = percent, name = "% perdido") +
  scale_size_area(max_size = 5, guide = "none") +
  facet_wrap(~anio) + coord_quickmap() +
  labs(title = "¿Dónde se pierden los cultivos por helada?",
       subtitle = "Cada punto es un segmento de la encuesta", x = NULL, y = NULL, caption = fuente) +
  tema + theme(axis.text = element_blank())
guardar(g, "E03_mapa_segmentos.png", 11, 5)

# ---- E04: tasa por provincia ------------------------------------------------
t_prov <- base |> group_by(provincia) |> summarise(n = n(), tasa = mean(helada))
write_csv(t_prov, "resultados/eda_tasa_provincia.csv")
g <- ggplot(t_prov, aes(tasa, fct_reorder(provincia, tasa))) +
  geom_col(fill = VERDE, width = .7) +
  geom_text(aes(label = percent(tasa, .1)), hjust = -.1, size = 3.6) +
  scale_x_continuous(labels = percent, expand = expansion(mult = c(0, .2))) +
  labs(title = "Pérdida por helada según provincia", x = NULL, y = NULL, caption = fuente) + tema
guardar(g, "E04_tasa_por_provincia.png", 8, 6)

# ---- E05: factores del productor y la unidad agropecuaria --------------------
fact <- base |>
  transmute(helada,
            `Tiene riego` = if_else(ua_con_riego == 1, "Sí", "No"),
            `Asistencia técnica` = if_else(asistencia_tecnica == 1, "Sí", "No"),
            `Capacitación` = if_else(capacitacion == 1, "Sí", "No"),
            `Sexo` = sexo, `Lengua materna` = lengua, `Educación` = educacion) |>
  pivot_longer(-helada, names_to = "factor", values_to = "nivel") |>
  group_by(factor, nivel) |> summarise(n = n(), tasa = mean(helada), .groups = "drop") |>
  filter(n >= 50)
write_csv(fact, "resultados/eda_factores.csv")
g <- ggplot(fact, aes(tasa, nivel)) +
  geom_col(fill = VERDE, width = .65) +
  geom_text(aes(label = percent(tasa, .1)), hjust = -.1, size = 3.4) +
  facet_wrap(~factor, scales = "free_y", ncol = 3) +
  scale_x_continuous(labels = percent, expand = expansion(mult = c(0, .3))) +
  labs(title = "Pérdida por helada según características del productor",
       x = "% de cultivos perdidos", y = NULL, caption = fuente) + tema
guardar(g, "E05_factores.png", 11, 6.5)

# ---- E06: variables numéricas según resultado --------------------------------
num <- base |>
  transmute(y_helada,
            `Edad del productor` = edad,
            `Superficie total (ha, log10)` = log10(sup_total_ha + 0.01),
            `Cultivos en la parcela` = n_cultivos_parcela,
            `Años de experiencia` = anios_experiencia) |>
  pivot_longer(-y_helada)
g <- ggplot(num, aes(value, fill = y_helada)) +
  geom_density(alpha = .55, color = NA) +
  facet_wrap(~name, scales = "free") +
  scale_fill_manual(values = c(No = GRIS, Si = HIELO), name = "¿Perdido por helada?") +
  labs(title = "Distribución de variables numéricas", x = NULL, y = NULL, caption = fuente) +
  tema + theme(legend.position = "top")
guardar(g, "E06_numericas.png", 10, 6.5)

# ---- E07: ¿los nulos de superficie dependen del resultado? (control de fuga) --
t_nulos <- base |> group_by(y_helada) |>
  summarise(n = n(), pct_sup_nula = mean(is.na(sup_sembrada)))
write_csv(t_nulos, "resultados/eda_nulos_superficie.csv")
cat("\nNulos de superficie sembrada según resultado:\n"); print(t_nulos)

# ---- E08: balance de clases (entrenamiento vs prueba) ------------------------
t_bal <- base |> mutate(conjunto = if_else(anio == 2025, "Prueba (2025)", "Entrenamiento (2023-2024)")) |>
  count(conjunto, y_helada) |> group_by(conjunto) |> mutate(p = n / sum(n))
g <- ggplot(t_bal, aes(conjunto, p, fill = y_helada)) +
  geom_col(width = .55) +
  geom_text(aes(label = paste0(percent(p, .1), "\n", comma(n))), position = position_stack(vjust = .5),
            color = "white", size = 3.8) +
  scale_fill_manual(values = c(No = GRIS, Si = HIELO), name = "¿Perdido por helada?") +
  scale_y_continuous(labels = percent) +
  labs(title = "Clases desbalanceadas: por eso usamos ROC AUC",
       x = NULL, y = NULL, caption = fuente) + tema
guardar(g, "E08_balance_clases.png", 8, 5)

cat("\nListo: figuras en 'figuras/' y tablas en 'resultados/'.\n")
