# ============================================================
# 02_limpieza_union.R
# Construye la base de cultivos de Puno (ENA 2023-2025):
# una fila = un cultivo sembrado en una parcela en los últimos 12 meses.
#   - Cultivos cosechados  (Cap. 200AB)  -> no se perdió
#   - Cultivos con pérdida total (Cap. 200B_1) -> motivo: helada, granizada, ...
# Variable objetivo: y_helada = "Si" si el cultivo se perdió por helada,
#                               "No" si se cosechó.
# (Los cultivos perdidos por otras causas quedan fuera.)
# ============================================================

suppressPackageStartupMessages({
  library(haven); library(dplyr); library(purrr)
  library(stringr); library(readr); library(tidyr)
})

anios  <- 2023:2025          # 2022 tiene otro diseño muestral y no trae coordenadas
claves <- c("NSEGM", "ID_PROD", "UA")
dir.create("datos_procesados", showWarnings = FALSE)
dir.create("resultados", showWarnings = FALSE)

# ---- Utilidades -------------------------------------------------------------
buscar <- function(anio, patron) {
  f <- list.files(file.path("datos", anio), pattern = patron, recursive = TRUE,
                  full.names = TRUE, ignore.case = TRUE)
  if (length(f) == 0) stop("No encontré '", patron, "' en datos/", anio)
  f[1]
}

leer <- function(anio, patron, vars) {
  ruta <- buscar(anio, patron)
  cat(sprintf("  %s  <- %s\n", anio, basename(ruta)))
  read_sav(ruta, col_select = any_of(c("CCDD", claves, vars))) |>
    zap_labels() |>
    mutate(across(any_of(c("CCDD", claves)), ~ str_trim(as.character(.x)))) |>
    filter(suppressWarnings(as.integer(CCDD)) == 21) |>   # Puno
    select(-CCDD) |>
    mutate(anio = anio)
}

# superficie: parte entera + parte decimal guardada como entero (25 -> 0.25)
sup_ha <- function(ent, dec) {
  d <- as.character(suppressWarnings(as.integer(dec)))
  d[is.na(d)] <- "0"
  as.numeric(ent) + as.numeric(d) / 10^nchar(d)
}

uno_por_ua <- function(df) distinct(df, across(all_of(c(claves, "anio"))), .keep_all = TRUE)

# ---- Construcción por año ---------------------------------------------------
construir <- function(anio) {
  cat("\nAño", anio, "\n")

  ubic <- leer(anio, "CARATULA\\.sav$",
               c("NOMBREPV", "NOMBREDI", "LATITUD", "LONGITUD")) |>
    uno_por_ua() |>
    transmute(across(all_of(c(claves, "anio"))),
              provincia = str_to_title(NOMBREPV), distrito = str_to_title(NOMBREDI),
              latitud = as.numeric(LATITUD), longitud = as.numeric(LONGITUD))

  ua <- leer(anio, "CAP100A_01\\.sav$", c("P101", "P102", "P104_SUP_ha")) |>
    uno_por_ua() |>
    transmute(across(all_of(c(claves, "anio"))),
              anios_experiencia = P101, n_parcelas = P102,
              sup_total_ha = as.numeric(P104_SUP_ha))

  riego <- leer(anio, "CAP100A_04\\.sav$", "P119") |>
    group_by(across(all_of(c(claves, "anio")))) |>
    summarise(ua_con_riego = as.integer(any(P119 == 1, na.rm = TRUE)), .groups = "drop")

  ext <- leer(anio, "CAP700\\.sav$", c("P701", "P704")) |>
    uno_por_ua() |>
    transmute(across(all_of(c(claves, "anio"))),
              capacitacion = as.integer(P701 == 1),
              asistencia_tecnica = as.integer(P704 == 1))

  pers <- leer(anio, "CAP1100\\.sav$", c("P1102", "P1103", "P1104_A", "P1105", "P1106"))
  familia <- pers |> count(across(all_of(c(claves, "anio"))), name = "tam_familia")
  productor <- pers |>
    filter(P1102 == 1) |>
    uno_por_ua() |>
    transmute(across(all_of(c(claves, "anio"))),
              sexo = if_else(P1103 == 2, "Mujer", "Hombre"),
              edad = P1104_A,
              educacion = case_when(P1105 <= 2 ~ "Sin nivel",
                                    P1105 <= 4 ~ "Primaria",
                                    P1105 <= 6 ~ "Secundaria",
                                    P1105 >= 7 ~ "Superior"),
              lengua = case_when(P1106 == 1 ~ "Quechua", P1106 == 2 ~ "Aymara",
                                 P1106 == 4 ~ "Castellano", TRUE ~ "Otra"))

  cosechados <- leer(anio, "CAP200AB\\.sav$",
                     c("P147", "P204_COD", "P204_NOM", "P204_TIPO", "P210_SUP_1", "P210_SUP_2")) |>
    transmute(across(all_of(c(claves, "anio"))),
              parcela = as.character(P147),
              cultivo_cod = as.character(P204_COD),
              cultivo = str_squish(toupper(P204_NOM)),
              tipo_cultivo = P204_TIPO,
              sup_sembrada = sup_ha(P210_SUP_1, P210_SUP_2),
              perdida = 0L, helada = 0L, granizada = 0L)

  perdidos <- leer(anio, "CAP200B_1\\.sav$",
                   c("P147", "P224B_COD", "P224B_NOM", "P224B_TIPO",
                     "P224D_SUP_1", "P224D_SUP_2", "P224E_4", "P224E_5")) |>
    transmute(across(all_of(c(claves, "anio"))),
              parcela = as.character(P147),
              cultivo_cod = as.character(P224B_COD),
              cultivo = str_squish(toupper(P224B_NOM)),
              tipo_cultivo = P224B_TIPO,
              sup_sembrada = sup_ha(P224D_SUP_1, P224D_SUP_2),
              perdida = 1L,
              helada = as.integer(coalesce(P224E_4 == 1, FALSE)),
              granizada = as.integer(coalesce(P224E_5 == 1, FALSE)))

  bind_rows(cosechados, perdidos) |>
    group_by(across(all_of(c(claves, "anio", "parcela")))) |>
    mutate(n_cultivos_parcela = n()) |>
    ungroup() |>
    left_join(ubic,      by = c(claves, "anio")) |>
    left_join(ua,        by = c(claves, "anio")) |>
    left_join(riego,     by = c(claves, "anio")) |>
    left_join(ext,       by = c(claves, "anio")) |>
    left_join(familia,   by = c(claves, "anio")) |>
    left_join(productor, by = c(claves, "anio"))
}

base <- map_dfr(anios, construir) |>
  mutate(
    tipo_cultivo = case_when(tipo_cultivo == 1 ~ "Transitorio",
                             tipo_cultivo == 2 ~ "Permanente estacional",
                             tipo_cultivo == 3 ~ "Permanente continuo"),
    y_helada = case_when(perdida == 1 & helada == 1 ~ "Si",
                         perdida == 0 ~ "No"),
    y_frio   = case_when(perdida == 1 & (helada == 1 | granizada == 1) ~ "Si",
                         perdida == 0 ~ "No"),
    # Los nombres de cultivo no son iguales en los dos capítulos
    # (p. ej. "HABA" en pérdidas y "HABA GRANO SECO" en cosechados):
    # se agrupan por especie para que el nombre no delate la respuesta.
    cultivo_grupo = case_when(
      str_detect(cultivo, "PAPA")                  ~ "Papa",
      str_detect(cultivo, "QUINUA")                ~ "Quinua",
      str_detect(cultivo, "CA[ÑN]IHUA|CA[ÑN]AHUA") ~ "Cañihua",
      str_detect(cultivo, "CEBADA")                ~ "Cebada",
      str_detect(cultivo, "AVENA")                 ~ "Avena",
      str_detect(cultivo, "HABA")                  ~ "Haba",
      str_detect(cultivo, "^OCA")                  ~ "Oca",
      str_detect(cultivo, "OLLUCO|ULLUCO")         ~ "Olluco",
      str_detect(cultivo, "ISA[ÑN]O|MASHUA")       ~ "Isaño",
      str_detect(cultivo, "TRIGO")                 ~ "Trigo",
      str_detect(cultivo, "MA[IÍ]Z")               ~ "Maíz",
      str_detect(cultivo, "ARVEJA")                ~ "Arveja",
      str_detect(cultivo, "ALFALFA")               ~ "Alfalfa",
      str_detect(cultivo, "PASTO|RYE|GRASS|TR[EÉ]BOL|DACTYLIS|FESTUCA") ~ "Pastos cultivados",
      TRUE ~ "Otros"),
    # Superficies mayores a 50 ha por cultivo son registros en otra unidad: se dejan como NA
    sup_sembrada = if_else(sup_sembrada > 50, NA_real_, sup_sembrada)
  )

base_modelo <- base |> filter(!is.na(y_helada))

write_rds(base,        "datos_procesados/base_cultivos_puno_2023_2025.rds")
write_csv(base_modelo, "datos_procesados/base_modelo_helada.csv")

# ---- Reportes ---------------------------------------------------------------
cat("\n========== CULTIVOS POR AÑO Y RESULTADO ==========\n")
base |>
  mutate(resultado = case_when(perdida == 0 ~ "Cosechado",
                               helada == 1 ~ "Perdido por helada",
                               granizada == 1 ~ "Perdido por granizada",
                               TRUE ~ "Perdido por otra causa")) |>
  count(anio, resultado) |>
  pivot_wider(names_from = resultado, values_from = n, values_fill = 0) |>
  print(width = Inf)

cat("\n========== BASE PARA EL MODELO (y_helada) ==========\n")
base_modelo |> count(anio, y_helada) |>
  group_by(anio) |> mutate(pct = round(100 * n / sum(n), 1)) |> print()

cat("\n========== GRUPOS DE CULTIVO (tasa de pérdida por helada) ==========\n")
base_modelo |>
  group_by(cultivo_grupo) |>
  summarise(n = n(), pct_helada = round(100 * mean(y_helada == "Si"), 1)) |>
  arrange(desc(n)) |> print(n = 15)

nombres <- base_modelo |> count(cultivo_grupo, cultivo, y_helada) |>
  pivot_wider(names_from = y_helada, values_from = n, values_fill = 0) |>
  arrange(cultivo_grupo, desc(No))
write_csv(nombres, "resultados/control_nombres_cultivo.csv")

cat("\n========== SUPERFICIE SEMBRADA (revisar unidades) ==========\n")
print(quantile(base_modelo$sup_sembrada, c(0, .1, .25, .5, .75, .9, .99, 1), na.rm = TRUE))

nulos <- base_modelo |>
  summarise(across(everything(), ~ round(100 * mean(is.na(.x)), 1))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "pct_nulos") |>
  arrange(desc(pct_nulos))
write_csv(nulos, "resultados/reporte_nulos.csv")
cat("\n========== % DE NULOS ==========\n"); print(nulos, n = Inf)

cat("\nFilas en la base del modelo:", nrow(base_modelo), "\n")
cat("Listo: datos_procesados/base_modelo_helada.csv\n")
