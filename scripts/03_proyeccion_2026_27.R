library(tidyverse)
library(rstanarm)

set.seed(2026)

datos_nba    <- readRDS("datos/datos_nba.rds") %>% arrange(periods, as.Date(date))
conferencias <- readRDS("datos/nba_conferencias.rds")
ff_nba       <- readRDS("datos/four_factors_nba.rds")
sos_nba      <- readRDS("datos/sos_arranque_nba.rds")

equipos     <- sort(conferencias$team)
fecha_corte <- as.Date("2026-11-19")

ff_std <- ff_nba %>%
  filter(periods %in% 2023:2027) %>%
  group_by(periods) %>%
  mutate(across(c(efg_off, tov_off, orb_off, ftr_off, efg_def, tov_def, drb_def, ftr_def),
                ~ as.numeric(scale(.x)), .names = "z_{.col}")) %>%
  ungroup() %>%
  select(periods, team, starts_with("z_"))

sos_2027 <- sos_nba %>%
  filter(periods == 2027) %>%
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

# Etapa 1: Modelo estructural de Four Factors (2022-23 a 2025-26)
df_hist_ff_27 <- datos_nba %>%
  filter(periods %in% 2023:2026, !is.na(pts_home), !is.na(pts_away)) %>%
  pasar_a_largo_ff()

mod_ff_2027 <- lm(
  pts ~ es_local + z_efg_off + z_tov_off + z_orb_off + z_ftr_off +
    z_efg_def + z_tov_def + z_drb_def + z_ftr_def,
  data = df_hist_ff_27
)

# Etapa 2: Actualización Bayesiana al 19/11/2026
df_arranque_27 <- datos_nba %>%
  filter(periods == 2027, as.Date(date) <= fecha_corte, !is.na(pts_home), !is.na(pts_away))

df_arranque_largo_27 <- pasar_a_largo_ff(df_arranque_27) %>%
  mutate(pts_ff = predict(mod_ff_2027, newdata = .)) %>%
  left_join(sos_2027 %>% select(ataque = team, z_sos_ataque = z_sos), by = "ataque") %>%
  left_join(sos_2027 %>% select(defensa = team, z_sos_defensa = z_sos), by = "defensa") %>%
  mutate(ataque = factor(ataque, levels = equipos), defensa = factor(defensa, levels = equipos))

options(contrasts = c("contr.sum", "contr.poly"))
n_eq_coefs <- ncol(model.matrix(pts ~ 1 + z_sos_ataque + z_sos_defensa + ataque + defensa, data = df_arranque_largo_27)) - 3

fit_proy_2027 <- stan_glm(
  pts ~ 1 + z_sos_ataque + z_sos_defensa + ataque + defensa,
  offset = pts_ff,
  data = df_arranque_largo_27,
  family = gaussian(),
  prior_intercept = normal(0, 1.5, autoscale = FALSE),
  prior = normal(0, c(1.5, 1.5, rep(1.0, n_eq_coefs)), autoscale = FALSE),
  prior_aux = exponential(0.1, autoscale = FALSE),
  chains = 4, iter = 1000, cores = 2, seed = 2026
)

# Simulación del resto de la temporada 2026-27
df_restante_27 <- datos_nba %>%
  filter(periods == 2027, as.Date(date) > fecha_corte)

df_restante_largo_27 <- pasar_a_largo_ff(df_restante_27) %>%
  mutate(
    pts_ff        = predict(mod_ff_2027, newdata = .),
    z_sos_ataque  = 0,
    z_sos_defensa = 0,
    ataque        = factor(ataque, levels = equipos),
    defensa       = factor(defensa, levels = equipos),
    pts           = 0
  )

pred_pts_27 <- posterior_predict(fit_proy_2027, newdata = df_restante_largo_27, offset = df_restante_largo_27$pts_ff)

n_juegos_27 <- nrow(df_restante_27)
pts_sim_home_27 <- round(pred_pts_27[, 1:n_juegos_27])
pts_sim_away_27 <- round(pred_pts_27[, (n_juegos_27 + 1):(2 * n_juegos_27)])

empates_27 <- which(pts_sim_home_27 == pts_sim_away_27)
if (length(empates_27) > 0) {
  extra_h <- rbinom(length(empates_27), 1, 0.52)
  pts_sim_home_27[empates_27] <- pts_sim_home_27[empates_27] + extra_h
  pts_sim_away_27[empates_27] <- pts_sim_away_27[empates_27] + (1 - extra_h)
}

gana_local_27 <- pts_sim_home_27 > pts_sim_away_27
dif_local_27  <- pts_sim_home_27 - pts_sim_away_27

res_sims_27 <- map_dfr(equipos, function(eq) {
  idx_loc <- which(df_restante_27$home_team == eq)
  idx_vis <- which(df_restante_27$away_team == eq)
  tibble(
    sim     = seq_len(nrow(pred_pts_27)),
    team    = eq,
    win_sim = rowSums(gana_local_27[, idx_loc, drop = FALSE]) + rowSums(!gana_local_27[, idx_vis, drop = FALSE]),
    dif_sim = rowSums(dif_local_27[, idx_loc, drop = FALSE]) + rowSums(-dif_local_27[, idx_vis, drop = FALSE])
  )
})

corte_27 <- bind_rows(
  df_arranque_27 %>% transmute(team = home_team, win = as.integer(pts_home > pts_away), dif = pts_home - pts_away),
  df_arranque_27 %>% transmute(team = away_team, win = as.integer(pts_away > pts_home), dif = pts_away - pts_home)
) %>%
  group_by(team) %>%
  summarise(W_corte = sum(win), dif_corte = sum(dif), .groups = "drop")

sim_posiciones_27 <- res_sims_27 %>%
  left_join(corte_27, by = "team") %>%
  left_join(conferencias, by = "team") %>%
  mutate(
    W_total   = win_sim + replace_na(W_corte, 0),
    dif_total = dif_sim + replace_na(dif_corte, 0)
  ) %>%
  group_by(sim, conf) %>%
  arrange(desc(W_total), desc(dif_total)) %>%
  mutate(pos = row_number()) %>%
  ungroup()

proy_modelo2_2027 <- sim_posiciones_27 %>%
  group_by(conf, team) %>%
  summarise(
    W_corte     = first(W_corte),
    W_proy      = round(mean(W_total), 1),
    IC_05       = round(quantile(W_total, 0.05), 1),
    IC_95       = round(quantile(W_total, 0.95), 1),
    Pos_Media   = round(mean(pos), 1),
    Prob_Top6   = round(mean(pos <= 6) * 100, 1),
    Prob_PlayIn = round(mean(pos >= 7 & pos <= 10) * 100, 1),
    .groups     = "drop"
  ) %>%
  left_join(sos_2027 %>% select(team, SoS_arranque), by = "team") %>%
  arrange(conf, desc(W_proy))

saveRDS(
  list(
    tabla          = proy_modelo2_2027,
    sim_posiciones = sim_posiciones_27,
    modelo_ff      = mod_ff_2027,
    fit_stan       = fit_proy_2027
  ),
  "resultados/proy_2026_27.rds"
)