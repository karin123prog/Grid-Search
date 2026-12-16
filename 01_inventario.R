# ============================================================
# 01_inventario.R
# Inventario de variables de la ENA 2022-2025 (solo Puno)
# y conteo de parcelas con pérdida total (P224) por año.
# Proyecto: Grid Search - pérdida de cosecha por heladas en Puno
# ============================================================

suppressPackageStartupMessages({
  library(haven); library(dplyr); library(purrr)
  library(stringr); library(readr); library(tibble)
})

cat("Carpeta de trabajo:", getwd(), "\n")
archivos <- list.files("datos", pattern = "\\.sav$", recursive = TRUE,
                       full.names = TRUE, ignore.case = TRUE)
if (length(archivos) == 0) {
  stop("No encontré archivos .sav dentro de 'datos/'. ",
       "Abre la carpeta del proyecto en Positron o usa setwd().")
}
cat("Archivos .sav encontrados:", length(archivos), "\n\n")
dir.create("resultados", showWarnings = FALSE)

# ---- ¿La fila es de Puno? (departamento 21) ----
es_puno <- function(df) {
  nm <- names(df); up <- toupper(nm)
  if ("CCDD" %in% up) {
    v <- zap_labels(df[[nm[up == "CCDD"][1]]])
    return(suppressWarnings(as.integer(as.character(v))) == 21)
  }
  if ("NOMBREDD" %in% up) {
    v <- as.character(as_factor(df[[nm[up == "NOMBREDD"][1]]]))
    return(str_detect(toupper(v), "PUNO"))
  }
  if ("UBIGEO" %in% up) {
    v <- as.character(zap_labels(df[[nm[up == "UBIGEO"][1]]]))
    return(substr(str_pad(v, 6, pad = "0"), 1, 2) == "21")
  }
  rep(NA, nrow(df))
}

etiqueta <- function(x) { l <- attr(x, "label"); if (is.null(l)) "" else as.character(l) }
nulos <- function(x) {
  if (is.character(x)) mean(is.na(x) | trimws(x) == "") else mean(is.na(x))
}
categorias <- function(x) {
  lab <- attr(x, "labels")
  if (is.null(lab)) return("")
  str_trunc(paste(paste0(lab, "=", names(lab)), collapse = "; "), 250)
}

resumen <- list(); inventario <- list(); frec224 <- list()

for (ruta in archivos) {
  anio    <- str_extract(ruta, "(?<=datos/)\\d{4}")
  modulo  <- basename(dirname(ruta))
  archivo <- basename(ruta)
  cat(sprintf("Leyendo %s / %s / %s ...\n", anio, modulo, archivo))

  df <- read_sav(ruta)
  n_total <- nrow(df)
  p <- es_puno(df)
  filtro <- !all(is.na(p))
  if (filtro) df <- df[which(p), ]

  resumen[[ruta]] <- tibble(anio, modulo, archivo, filas_total = n_total,
                            filas_puno = if (filtro) nrow(df) else NA_integer_,
                            variables = ncol(df), filtro_puno = filtro)

  inventario[[ruta]] <- tibble(
    anio, modulo, archivo,
    variable    = names(df),
    etiqueta    = map_chr(df, etiqueta),
    pct_nulos   = round(100 * map_dbl(df, nulos), 1),
    n_distintos = map_int(df, n_distinct),
    categorias  = map_chr(df, categorias)
  )

  # ---- Frecuencias de las preguntas de pérdida (P224...) en Puno ----
  v224 <- names(df)[str_detect(toupper(names(df)), "^P224")]
  v224 <- v224[map_int(df[v224], n_distinct) <= 30]
  if (length(v224) > 0 && filtro) {
    frec224[[ruta]] <- map_dfr(v224, function(v) {
      tibble(anio, archivo, variable = v, etiqueta = etiqueta(df[[v]]),
             valor = as.character(as_factor(df[[v]]))) |>
        count(anio, archivo, variable, etiqueta, valor, name = "n")
    })
  }
  rm(df); gc(verbose = FALSE)
}

resumen    <- bind_rows(resumen)
inventario <- bind_rows(inventario)
frec224    <- bind_rows(frec224)

write_csv(resumen,    "resultados/resumen_archivos.csv")
write_csv(inventario, "resultados/inventario_variables.csv")
write_csv(frec224,    "resultados/frecuencias_P224_puno.csv")

cat("\n================ RESUMEN DE ARCHIVOS ================\n")
print(resumen, n = Inf, width = Inf)

cat("\n======= PREGUNTAS DE PÉRDIDA (P224) EN PUNO =======\n")
if (nrow(frec224) == 0) {
  cat("No se encontraron variables P224 con filtro de Puno.\n")
} else {
  frec224 |>
    group_by(anio, archivo, variable, etiqueta) |>
    summarise(valores = paste0(valor, ": ", n, collapse = " | "), .groups = "drop") |>
    print(n = Inf, width = Inf)
}
cat("\nListo. Revisa la carpeta 'resultados/'.\n")
