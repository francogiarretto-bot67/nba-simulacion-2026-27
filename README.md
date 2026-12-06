# Predicción y Simulación de la Temporada NBA 2026-27

Trabajo Grupal Final de **Estadística Deportiva** (Licenciatura en Estadística — FCEA, UdelaR).  
**Autores:** Alex Brion y Franco Giarretto.

## Descripción

Proyección de las tablas de posiciones finales y probabilidades de clasificación (*Playoffs* y *Play-In*) de la temporada regular 2026-27 de la NBA a partir del rendimiento inicial (corte al 19 de noviembre de 2026), combinando un modelo estructural basado en los *Four Factors* con una actualización bayesiana (`rstanarm::stan_glm`) ajustada por dificultad de calendario ($\text{SoS}_{\text{arranque}}$) y 2.000 simulaciones de Monte Carlo.

## Contenido del repositorio

- `INFORME-NBA.qmd` y `INFORME-NBA.pdf`: Código fuente en Quarto y versión final del informe.
- `scripts/`: Scripts de extracción (*web scraping* en Basketball Reference), limpieza y validación histórica 2025-26.
- `datos/`: Bases `.rds` procesadas y congeladas al corte del 19/11/2026 para garantizar reproducibilidad exacta.
- `resultados/`: Salidas intermedias y simulaciones guardadas.

## Cómo reproducir

1. Abrir `Carpeta Final porfa.Rproj` en RStudio o Positron.
2. Instalar los paquetes necesarios:

install.packages(c("tidyverse", "rvest", "httr", "rstanarm", "ggplot2", "ggrepel", "knitr"))

3. Compilar el archivo `.qmd` con el botón **Render**.
