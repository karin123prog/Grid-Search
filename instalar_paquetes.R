# Instala solo los paquetes que falten para reproducir el proyecto
paquetes <- c("tidymodels", "haven", "dplyr", "purrr", "stringr", "readr", "tidyr", "tibble",
              "ggplot2", "forcats", "scales", "kernlab", "ranger", "glmnet", "future",
              "plotly", "knitr", "rmarkdown")
faltan <- setdiff(paquetes, rownames(installed.packages()))
if (length(faltan) > 0) install.packages(faltan) else cat("Todo instalado.\n")
