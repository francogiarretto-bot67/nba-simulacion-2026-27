library(tidyverse)
library(rstanarm)

set.seed(2026)

datos_nba    <- readRDS("datos/datos_nba.rds") %>% arrange(periods, as.Date(date))
conferencias <- readRDS("datos/nba_conferencias.rds")
ff_nba        <- readRDS("datos/four_factors_nba.rds")
ff_2026_corte <- readRDS("datos/four_factors_2026_corte.rds")
sos_nba       <- readRDS("datos/sos_arranque_nba.rds")

equipos     <- sort(conferencias$team)
fecha_corte <- as.Date("2025-11-19")

ff_std <- bind_rows(
  ff_nba %>% filter(periods %in% 2023:2025),
  ff_2026_corte
) %>%
  group_by(periods) %>%
  mutate(across(c(efg_off, tov_off, orb_off, ftr_off, efg_def, tov_def, drb_def, ftr_def),
                ~ as.numeric(scale(.x)), .names = "z_{.col}")) %>%
  ungroup() %>%
  select(periods, team, starts_with("z_"))

sos_2026 <- sos_nba %>%
  filter(periods == 2026) %>%
  mutate(z_sos = as.numeric(scale(SoS_arranque))) %>%
  select(team, SoS_arranque, z_sos)

pasar_a_largo_ff <- function(df) {
  bind_rows(
    df %>% transmute(periods, date = as.Date(date), es_local = 1, ataque = home_team, defensa = away_team, pts = pts_home),
    df %>% transmute(periods, date = as.Date(date), es_local = 0, ataque = away_team, defensa = home_team, pts = pts_away)
  ) %>%
    left_join(ff_std %>% select(periods, ataque = team, z_efg_off:z_ftr_off), by = c("periods", "ataque")) %>%
    left_join(ff_std %>% select(periods, defensa = team, z_efg_def:z_ftr_def), by = c("periods", "defensa"))
}

# Etapa 1: Modelo estructural de Four Factors (2022-23 a 2024-25)
df_hist_ff <- datos_nba %>%
  filter(periods %in% 2023:2025, !is.na(pts_home), !is.na(pts_away)) %>%
  pasar_a_largo_ff()

mod_ff_2026 <- lm(
  pts ~ es_local + z_efg_off + z_tov_off + z_orb_off + z_ftr_off +
    z_efg_def + z_tov_def + z_drb_def + z_ftr_def,
  data = df_hist_ff
)

# Etapa 2: Actualización Bayesiana al 19/11/2025
df_arranque_26 <- datos_nba %>%
  filter(periods == 2026, as.Date(date) <= fecha_corte, !is.na(pts_home), !is.na(pts_away))

df_arranque_largo <- pasar_a_largo_ff(df_arranque_26) %>%
  mutate(pts_ff = predict(mod_ff_2026, newdata = .)) %>%
  left_join(sos_2026 %>% select(ataque = team, z_sos_ataque = z_sos), by = "ataque") %>%
  left_join(sos_2026 %>% select(defensa = team, z_sos_defensa = z_sos), by = "defensa") %>%
  mutate(ataque = factor(ataque, levels = equipos), defensa = factor(defensa, levels = equipos))

options(contrasts = c("contr.sum", "contr.poly"))
n_eq_coefs <- ncol(model.matrix(pts ~ 1 + z_sos_ataque + z_sos_defensa + ataque + defensa, data = df_arranque_largo)) - 3

fit_val_2026 <- stan_glm(
  pts ~ 1 + z_sos_ataque + z_sos_defensa + ataque + defensa,
  offset = pts_ff,
  data = df_arranque_largo,
  family = gaussian(),
  prior_intercept = normal(0, 1.5, autoscale = FALSE),
  prior = normal(0, c(1.5, 1.5, rep(1.0, n_eq_coefs)), autoscale = FALSE),
  prior_aux = exponential(0.1, autoscale = FALSE),
  chains = 4, iter = 1000, cores = 2, seed = 2026
)

# Simulación del resto de la temporada 2025-26
df_restante_26 <- datos_nba %>%
  filter(periods == 2026, as.Date(date) > fecha_corte)

df_restante_largo <- pasar_a_largo_ff(df_restante_26) %>%
  mutate(
    pts_ff        = predict(mod_ff_2026, newdata = .),
    z_sos_ataque  = 0,
    z_sos_defensa = 0,
    ataque        = factor(ataque, levels = equipos),
    defensa       = factor(defensa, levels = equipos),
    pts           = 0
  )

pred_pts_26 <- posterior_predict(fit_val_2026, newdata = df_restante_largo, offset = df_restante_largo$pts_ff)

n_juegos <- nrow(df_restante_26)
pts_sim_home <- round(pred_pts_26[, 1:n_juegos])
pts_sim_away <- round(pred_pts_26[, (n_juegos + 1):(2 * n_juegos)])

empates <- which(pts_sim_home == pts_sim_away)
if (length(empates) > 0) {
  extra_h <- rbinom(length(empates), 1, 0.52)
  pts_sim_home[empates] <- pts_sim_home[empates] + extra_h
  pts_sim_away[empates] <- pts_sim_away[empates] + (1 - extra_h)
}

gana_local <- pts_sim_home > pts_sim_away
dif_local  <- pts_sim_home - pts_sim_away

res_sims_26 <- map_dfr(equipos, function(eq) {
  idx_loc <- which(df_restante_26$home_team == eq)
  idx_vis <- which(df_restante_26$away_team == eq)
  tibble(
    sim     = seq_len(nrow(pred_pts_26)),
    team    = eq,
    win_sim = rowSums(gana_local[, idx_loc, drop = FALSE]) + rowSums(!gana_local[, idx_vis, drop = FALSE]),
    dif_sim = rowSums(dif_local[, idx_loc, drop = FALSE]) + rowSums(-dif_local[, idx_vis, drop = FALSE])
  )
})

corte_26 <- bind_rows(
  df_arranque_26 %>% transmute(team = home_team, win = as.integer(pts_home > pts_away), dif = pts_home - pts_away),
  df_arranque_26 %>% transmute(team = away_team, win = as.integer(pts_away > pts_home), dif = pts_away - pts_home)
) %>%
  group_by(team) %>%
  summarise(W_corte = sum(win), dif_corte = sum(dif), .groups = "drop")

partidos_reales_26 <- datos_nba %>%
  filter(periods == 2026, !is.na(pts_home), !is.na(pts_away))

reales_2026 <- bind_rows(
  partidos_reales_26 %>% transmute(team = home_team, win = as.integer(pts_home > pts_away)),
  partidos_reales_26 %>% transmute(team = away_team, win = as.integer(pts_away > pts_home))
) %>%
  group_by(team) %>%
  summarise(W_real = sum(win), .groups = "drop")

sim_posiciones_26 <- res_sims_26 %>%
  left_join(corte_26, by = "team") %>%
  left_join(conferencias, by = "team") %>%
  mutate(
    W_total   = win_sim + replace_na(W_corte, 0),
    dif_total = dif_sim + replace_na(dif_corte, 0)
  ) %>%
  group_by(sim, conf) %>%
  arrange(desc(W_total), desc(dif_total)) %>%
  mutate(pos = row_number()) %>%
  ungroup()

val_modelo2_2026 <- sim_posiciones_26 %>%
  group_by(conf, team) %>%
  summarise(
    W_corte = first(W_corte),
    W_proy  = round(mean(W_total), 1),
    IC_05   = round(quantile(W_total, 0.05), 1),
    IC_95   = round(quantile(W_total, 0.95), 1),
    .groups = "drop"
  ) %>%
  left_join(reales_2026, by = "team") %>%
  left_join(sos_2026 %>% select(team, SoS_arranque), by = "team") %>%
  mutate(Error = round(W_proy - W_real, 1)) %>%
  arrange(conf, desc(W_proy))

saveRDS(
  list(
    tabla          = val_modelo2_2026,
    sim_posiciones = sim_posiciones_26,
    modelo_ff      = mod_ff_2026,
    fit_stan       = fit_val_2026,
    mae            = round(mean(abs(val_modelo2_2026$Error)), 2),
    cobertura_90   = round(mean(val_modelo2_2026$W_real >= val_modelo2_2026$IC_05 &
                                  val_modelo2_2026$W_real <= val_modelo2_2026$IC_95) * 100, 1)
  ),
  "resultados/val_2025_26.rds"
)