# Grid Search: ¿qué cultivos de Puno se pierden por helada?

Ejemplo aplicado de **búsqueda en malla (Grid Search)** con datos reales de la Encuesta Nacional Agropecuaria (ENA) 2023-2025 del INEI, en R con `tidymodels`.

**Autora:** Tania Karin Butron Maquera · **Curso:** Ciencia de Datos · **Docente:** Fred Torres Cruz

## Pregunta

¿Se puede anticipar qué cultivos se perderán por una helada? Cada fila es un cultivo sembrado en una parcela de Puno. La respuesta es `Si` cuando se perdió por helada y `No` cuando se cosechó.

| | Años | Cultivos | Perdidos por helada |
|---|---|---|---|
| Entrenamiento | 2023-2024 | 27 618 | 3 024 (10,9 %) |
| Prueba | 2025 | 13 810 | 2 018 (14,6 %) |

## Resultados

| Modelo | AUC en validación (2023-2024) | AUC en prueba (2025) | IC 95 % en prueba |
|---|---|---|---|
| Logística con malla | 0,821 | **0,793** | 0,770 a 0,814 |
| Random forest con malla | 0,810 | 0,777 | 0,752 a 0,799 |
| SVM con búsqueda en malla | 0,774 | 0,680 | 0,653 a 0,706 |
| SVM por defecto | 0,758 | 0,673 | 0,647 a 0,698 |

- En la malla 5 × 5 del SVM, el AUC va de 0,637 a 0,774 según la combinación de C y γ.
- 7 de las 25 celdas empatan dentro de 1 error estándar: hay una meseta, no un punto ganador.
- Ajustar el SVM sumó 0,007 de AUC en 2025 (IC 95 %: −0,005 a 0,019), una ganancia que no se distingue de cero.
- Cambiar de modelo importó más que afinar la malla.

![Malla 5 x 5](figuras/G01_malla_5x5.png)

## Cómo reproducirlo

Requisitos: R 4.3 o superior, Quarto 1.4 o superior y Positron (o RStudio).

1. Clona el repositorio y abre la carpeta en Positron.

   ```bash
   git clone https://github.com/karin123prog/Grid-Search.git
   ```

2. Instala los paquetes que falten.

   ```r
   source("instalar_paquetes.R")
   ```

3. Ejecuta el análisis. La base procesada ya está incluida, así que **no necesitas descargar los microdatos**.

   ```r
   source("03_exploratorio.R")
   source("04_grid_search.R")   # unos 10 minutos con un solo núcleo
   source("05_evaluacion.R")
   ```

4. Genera el dashboard.

   ```bash
   quarto render dashboard.qmd
   ```

### Desde los microdatos originales (opcional)

Descarga la ENA 2022-2025 en <https://proyectos.inei.gob.pe/microdatos/>, coloca los archivos `.sav` en `datos/<año>/modulo_<n>/` y ejecuta antes `01_inventario.R` y `02_limpieza_union.R`.

## Archivos

| Archivo | Qué hace |
|---|---|
| `01_inventario.R` | Lista las variables de la ENA y cuenta las pérdidas en Puno |
| `02_limpieza_union.R` | Une los capítulos y construye la base de cultivos |
| `03_exploratorio.R` | Gráficos exploratorios (E01 a E08) |
| `04_grid_search.R` | Mallas 3 × 3, 5 × 5 y 9 × 9, malla fina y otros modelos (G01 a G09) |
| `05_evaluacion.R` | Regla de 1 error estándar, intervalos de confianza y control de fuga (G10 a G12) |
| `dashboard.qmd` | Dashboard en Quarto para la exposición |

## Decisiones y límites

- **Validación agrupada:** los cultivos de un mismo segmento quedan en el mismo pliegue.
- **Prueba en otro año:** 2025 no participa en la búsqueda.
- **Variable excluida:** `sup_sembrada` no entra al modelo. En los cultivos permanentes vale 0 si hubo cosecha y tiene su valor real solo si hubo pérdida, así que delata la respuesta.
- **Superficie con error:** el decimal de `sup_sembrada` pierde los ceros a la izquierda (no hay ningún valor entre 0 y 0,1 ha). No afecta al modelo, porque la variable no se usa.
- **Muestra:** la búsqueda usa 3 000 cultivos y el ajuste final 8 000, porque el SVM es lento con muchos datos.
- **Sin clima ni altitud:** la ENA no trae temperatura, que es la causa directa de la helada.
- **Sin factores de expansión:** los porcentajes describen la muestra, no a todo Puno.

## Datos

INEI, Encuesta Nacional Agropecuaria 2023-2025. Los microdatos son de acceso público y pertenecen al INEI; aquí solo se incluye la base procesada de Puno.
