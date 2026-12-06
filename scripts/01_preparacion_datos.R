library(tidyverse)
library(rvest)
library(httr)

if (!dir.exists("datos")) dir.create("datos")

# ------------------------------------------------------------------------------
# 1) CALENDARIO Y RESULTADOS DE PARTIDOS (2022-23 a 2026-27)
# ------------------------------------------------------------------------------
if (!file.exists("datos/datos_nba.rds")) {
  locale_original <- Sys.getlocale("LC_TIME")
  Sys.setlocale("LC_TIME", "C")
  
  descargar_mes_nba <- function(anio_fin, mes) {
    url <- paste0("https://www.basketball-reference.com/leagues/NBA_", anio_fin, "_games-", mes, ".html")
    message("Descargando: ", anio_fin, " - ", mes)
    Sys.sleep(4)
    
    pagina <- tryCatch(read_html(url), error = function(e) return(NULL))
    if (is.null(pagina)) return(NULL)
    
    tabla <- pagina %>%
      html_element("#schedule") %>%
      html_table()
    
    tabla <- tabla[, 1:6]
    colnames(tabla) <- c("date_raw", "start_et", "away_team", "pts_away", "home_team", "pts_home")
    
    idx_playoffs <- which(tabla$date_raw == "Playoffs")
    if (length(idx_playoffs) > 0) {
      tabla <- tabla[1:(idx_playoffs[1] - 1), ]
    }
    
    tabla %>%
      filter(date_raw != "Date", !is.na(away_team), away_team != "") %>%
      transmute(
        periods   = anio_fin,
        date      = as.Date(date_raw, format = "%a, %b %d, %Y"),
        home_team = home_team,
        away_team = away_team,
        pts_home  = as.numeric(pts_home),
        pts_away  = as.numeric(pts_away)
      )
  }
  
  grilla <- expand_grid(
    anio_fin = 2023:2027,
    mes      = c("october", "november", "december", "january", "february", "march", "april")
  )
  datos_nba <- pmap_dfr(grilla, descargar_mes_nba)
  
  Sys.setlocale("LC_TIME", locale_original)
  saveRDS(datos_nba, "datos/datos_nba.rds")
}

datos_nba <- readRDS("datos/datos_nba.rds")

# ------------------------------------------------------------------------------
# 2) ASIGNACIÓN DE CONFERENCIAS (ESTE / OESTE) DESDE BASKETBALL REFERENCE
# ------------------------------------------------------------------------------
descargar_conferencias <- function(anio_fin = 2027) {
  url <- paste0("https://www.basketball-reference.com/leagues/NBA_", anio_fin, ".html")
  Sys.sleep(4)
  resp <- GET(url, user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)"))
  if (status_code(resp) != 200) stop("Error HTTP ", status_code(resp), " en ", url)
  
  html_limpio <- gsub("<!--|-->", "", content(resp, as = "text", encoding = "UTF-8"))
  pag <- read_html(html_limpio)
  
  extraer_conf <- function(css_id, nombre_conf) {
    tb <- pag %>% html_element(css_id) %>% html_table()
    colnames(tb)[1] <- "team_raw"
    tb %>%
      filter(!is.na(suppressWarnings(as.numeric(W)))) %>%
      transmute(
        team = str_trim(gsub("\\*|\\(\\d+\\)", "", team_raw)),
        conf = nombre_conf
      )
  }
  
  bind_rows(
    extraer_conf("#confs_standings_E", "Este"),
    extraer_conf("#confs_standings_W", "Oeste")
  )
}

if (!file.exists("datos/nba_conferencias.rds")) {
  conferencias <- descargar_conferencias(2027)
  saveRDS(conferencias, "datos/nba_conferencias.rds")
}

conferencias <- readRDS("datos/nba_conferencias.rds")

# ------------------------------------------------------------------------------
# 3) FOUR FACTORS DE TEMPORADA (2022-23 a 2026-27)
# ------------------------------------------------------------------------------
descargar_ff_temporada <- function(anio_fin) {
  url <- paste0("https://www.basketball-reference.com/leagues/NBA_", anio_fin, ".html")
  Sys.sleep(5)
  resp <- GET(url, user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)"))
  if (status_code(resp) != 200) stop("Error HTTP ", status_code(resp), " en ", url)
  
  html_limpio <- gsub("<!--|-->", "", content(resp, as = "text", encoding = "UTF-8"))
  tablas <- read_html(html_limpio) %>%
    html_elements("table") %>%
    html_table(header = FALSE, fill = TRUE)
  
  idx <- which(map_lgl(tablas, ~ nrow(.x) >= 3 &&
                         all(c("Team", "eFG%", "TOV%", "ORB%", "FT/FGA", "DRB%") %in% as.character(.x[2, ]))))[1]
  tb <- tablas[[idx]]
  headers <- as.character(tb[2, ])
  
  tb[-c(1, 2), ] %>%
    transmute(
      periods = anio_fin,
      team    = str_trim(gsub("\\*", "", .data[[names(tb)[which(headers == "Team")[1]]]])),
      efg_off = as.numeric(.data[[names(tb)[which(headers == "eFG%")[1]]]]),
      tov_off = as.numeric(.data[[names(tb)[which(headers == "TOV%")[1]]]]),
      orb_off = as.numeric(.data[[names(tb)[which(headers == "ORB%")[1]]]]),
      ftr_off = as.numeric(.data[[names(tb)[which(headers == "FT/FGA")[1]]]]),
      efg_def = as.numeric(.data[[names(tb)[which(headers == "eFG%")[2]]]]),
      tov_def = as.numeric(.data[[names(tb)[which(headers == "TOV%")[2]]]]),
      drb_def = as.numeric(.data[[names(tb)[which(headers == "DRB%")[1]]]]),
      ftr_def = as.numeric(.data[[names(tb)[which(headers == "FT/FGA")[2]]]])
    ) %>%
    filter(!is.na(team), team != "", team != "Team", team != "League Average")
}

if (!file.exists("datos/four_factors_nba.rds")) {
  ff_limpio <- map_dfr(2023:2027, descargar_ff_temporada)
  saveRDS(ff_limpio, "datos/four_factors_nba.rds")
}

# ------------------------------------------------------------------------------
# 3B) FOUR FACTORS 2025-26 RECORTADOS AL 19/11/2025 (VALIDACIÓN SIN LEAKAGE)
# ------------------------------------------------------------------------------
siglas_bbr <- tribble(
  ~team,                    ~abbr,
  "Atlanta Hawks",          "ATL",
  "Boston Celtics",         "BOS",
  "Brooklyn Nets",          "BRK",
  "Charlotte Hornets",      "CHO",
  "Chicago Bulls",          "CHI",
  "Cleveland Cavaliers",    "CLE",
  "Dallas Mavericks",       "DAL",
  "Denver Nuggets",         "DEN",
  "Detroit Pistons",        "DET",
  "Golden State Warriors",  "GSW",
  "Houston Rockets",        "HOU",
  "Indiana Pacers",         "IND",
  "Los Angeles Clippers",   "LAC",
  "Los Angeles Lakers",     "LAL",
  "Memphis Grizzlies",      "MEM",
  "Miami Heat",             "MIA",
  "Milwaukee Bucks",        "MIL",
  "Minnesota Timberwolves", "MIN",
  "New Orleans Pelicans",   "NOP",
  "New York Knicks",        "NYK",
  "Oklahoma City Thunder",  "OKC",
  "Orlando Magic",          "ORL",
  "Philadelphia 76ers",     "PHI",
  "Phoenix Suns",           "PHO",
  "Portland Trail Blazers", "POR",
  "Sacramento Kings",       "SAC",
  "San Antonio Spurs",      "SAS",
  "Toronto Raptors",        "TOR",
  "Utah Jazz",              "UTA",
  "Washington Wizards",     "WAS"
)

descargar_ff_corte_2026 <- function(team, abbr, fecha_corte = "2025-11-19") {
  abbr_limpio <- str_trim(as.character(abbr))
  url <- paste0("https://www.basketball-reference.com/teams/", abbr_limpio, "/2026/gamelog/")
  message("Descargando gamelog 2025-26 (", abbr_limpio, "): ", team)
  Sys.sleep(4)
  
  resp <- GET(url, user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)"))
  if (status_code(resp) != 200) stop("Error HTTP ", status_code(resp), " en ", url)
  
  html_limpio <- gsub("<!--|-->", "", content(resp, as = "text", encoding = "UTF-8"))
  tablas <- read_html(html_limpio) %>%
    html_elements("table") %>%
    html_table(header = FALSE, fill = TRUE)
  
  idx <- which(map_lgl(tablas, ~ nrow(.x) >= 3 &&
                         all(c("Date", "FG", "FGA", "3P", "FTA", "ORB", "TRB", "TOV") %in% as.character(.x[2, ]))))[1]
  
  tb <- tablas[[idx]]
  headers <- as.character(tb[2, ])
  
  c_date <- names(tb)[which(headers == "Date")[1]]
  c_fg   <- names(tb)[which(headers == "FG")[1]]
  c_fga  <- names(tb)[which(headers == "FGA")[1]]
  c_3p   <- names(tb)[which(headers == "3P")[1]]
  c_fta  <- names(tb)[which(headers == "FTA")[1]]
  c_orb  <- names(tb)[which(headers == "ORB")[1]]
  c_trb  <- names(tb)[which(headers == "TRB")[1]]
  c_tov  <- names(tb)[which(headers == "TOV")[1]]
  
  o_fg   <- names(tb)[which(headers == "FG")[2]]
  o_fga  <- names(tb)[which(headers == "FGA")[2]]
  o_3p   <- names(tb)[which(headers == "3P")[2]]
  o_fta  <- names(tb)[which(headers == "FTA")[2]]
  o_orb  <- names(tb)[which(headers == "ORB")[2]]
  o_trb  <- names(tb)[which(headers == "TRB")[2]]
  o_tov  <- names(tb)[which(headers == "TOV")[2]]
  
  tot <- tb[-c(1, 2), ] %>%
    mutate(date = suppressWarnings(as.Date(.data[[c_date]]))) %>%
    filter(!is.na(date), date <= as.Date(fecha_corte)) %>%
    summarise(
      fg      = sum(as.numeric(.data[[c_fg]])),
      fga     = sum(as.numeric(.data[[c_fga]])),
      p3      = sum(as.numeric(.data[[c_3p]])),
      fta     = sum(as.numeric(.data[[c_fta]])),
      orb     = sum(as.numeric(.data[[c_orb]])),
      drb     = sum(as.numeric(.data[[c_trb]]) - as.numeric(.data[[c_orb]])),
      tov     = sum(as.numeric(.data[[c_tov]])),
      opp_fg  = sum(as.numeric(.data[[o_fg]])),
      opp_fga = sum(as.numeric(.data[[o_fga]])),
      opp_3p  = sum(as.numeric(.data[[o_3p]])),
      opp_fta = sum(as.numeric(.data[[o_fta]])),
      opp_orb = sum(as.numeric(.data[[o_orb]])),
      opp_drb = sum(as.numeric(.data[[o_trb]]) - as.numeric(.data[[o_orb]])),
      opp_tov = sum(as.numeric(.data[[o_tov]]))
    )
  
  tibble(
    periods = 2026,
    team    = team,
    efg_off = round((tot$fg + 0.5 * tot$p3) / tot$fga, 3),
    tov_off = round(100 * tot$tov / (tot$fga + 0.44 * tot$fta + tot$tov), 1),
    orb_off = round(100 * tot$orb / (tot$orb + tot$opp_drb), 1),
    ftr_off = round(tot$fta / tot$fga, 3),
    efg_def = round((tot$opp_fg + 0.5 * tot$opp_3p) / tot$opp_fga, 3),
    tov_def = round(100 * tot$opp_tov / (tot$opp_fga + 0.44 * tot$opp_fta + tot$opp_tov), 1),
    drb_def = round(100 * tot$drb / (tot$drb + tot$opp_orb), 1),
    ftr_def = round(tot$opp_fta / tot$opp_fga, 3)
  )
}

if (!file.exists("datos/four_factors_2026_corte.rds")) {
  ff_2026_corte <- map2_dfr(siglas_bbr$team, siglas_bbr$abbr, descargar_ff_corte_2026)
  saveRDS(ff_2026_corte, "datos/four_factors_2026_corte.rds")
}
# ------------------------------------------------------------------------------
# 4) STRENGTH OF SCHEDULE DE ARRANQUE (CORTE AL 19 DE NOVIEMBRE)
# ------------------------------------------------------------------------------
calcular_sos_arranque <- function(df_partidos, temporada, fecha_corte) {
  partidos <- df_partidos %>%
    filter(periods == temporada, as.Date(date) <= as.Date(fecha_corte), !is.na(pts_home), !is.na(pts_away))
  
  juegos_equipo <- bind_rows(
    partidos %>% transmute(team = home_team, rival = away_team, dif = pts_home - pts_away),
    partidos %>% transmute(team = away_team, rival = home_team, dif = pts_away - pts_home)
  )
  
  rendimiento_propio <- juegos_equipo %>%
    group_by(team) %>%
    summarise(PJ_arranque = n(), W_arranque = sum(dif > 0), MOV_arranque = round(mean(dif), 2), .groups = "drop")
  
  juegos_equipo %>%
    left_join(rendimiento_propio %>% select(rival = team, mov_rival = MOV_arranque), by = "rival") %>%
    group_by(team) %>%
    summarise(SoS_arranque = round(mean(mov_rival), 2), .groups = "drop") %>%
    left_join(rendimiento_propio, by = "team") %>%
    mutate(periods = temporada) %>%
    select(periods, team, PJ_arranque, W_arranque, MOV_arranque, SoS_arranque)
}

sos_arranque_nba <- bind_rows(
  calcular_sos_arranque(datos_nba, 2026, "2025-11-19"),
  calcular_sos_arranque(datos_nba, 2027, "2026-11-19")
)

saveRDS(sos_arranque_nba, "datos/sos_arranque_nba.rds")