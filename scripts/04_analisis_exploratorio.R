library(tidyverse)

# Cargar bases preparadas en 01_preparacion_datos.R
datos_nba <- readRDS("datos/datos_nba.rds")
ff_nba    <- readRDS("datos/four_factors_nba.rds")
sos_nba   <- readRDS("datos/sos_arranque_nba.rds")

# ------------------------------------------------------------------------------
# 1) RESUMEN DE LOCALÍA Y ANOTACIÓN EN EL ARRANQUE 2026-27 (CORTE 19/11/2026)
# ------------------------------------------------------------------------------
resumen_localia_2027 <- datos_nba %>%
  filter(periods == 2027, date <= as.Date("2026-11-19"), !is.na(pts_home)) %>%
  summarise(
    total_partidos      = n(),
    pct_victorias_local = round(mean(pts_home > pts_away) * 100, 1),
    pts_promedio        = round(mean(c(pts_home, pts_away)), 1),
    ventaja_local_pts   = round(mean(pts_home - pts_away), 2)
  )

print(resumen_localia_2027)

# ------------------------------------------------------------------------------
# 2) CORRELACIÓN ENTRE FOUR FACTORS Y PROPORCIÓN DE VICTORIAS (ARRANQUE 2026-27)
# ------------------------------------------------------------------------------
correlaciones_ff_2027 <- sos_nba %>%
  filter(periods == 2027) %>%
  mutate(prop_w = W_arranque / PJ_arranque) %>%
  left_join(ff_nba %>% filter(periods == 2027), by = "team") %>%
  summarise(across(
    c(efg_off, tov_off, orb_off, ftr_off, efg_def, tov_def, drb_def, ftr_def),
    ~ round(cor(prop_w, .x), 2)
  ))

print(correlaciones_ff_2027)