# ==============================================================================
# 04c_exposicao_coortes.R — exposições ponderadas pelas coortes em risco
#   Rodar depois de 04_cobertura.R. Gera as novas colunas em cobertura_mun.rds,
#   para refazer Figuras 4, 4S, 5S, 6S, 7S, 10S e Tabela 4S (raça/cor).
#   * gap_coorte: média de (100 − DTP) das coortes 2019–2024, ponderada pelos
#     nascidos vivos × fração do tempo-pessoa de 6–59 meses em jul/2024–dez/2025
#     (coorte 2025 recebe a cobertura de 2024)
#   * delta_coorte: cobertura ponderada das coortes − média DTP 2010–2014
#   * dtpa_coorte: dTpa de 2024 (gestações dos menores de 6 meses em risco)
#   * Coberturas < 1% = ausentes; > 100% truncadas em 100%
# ==============================================================================
if (dir.exists("C:/caminho/para/artigo_coqueluche_2024")) setwd("C:/caminho/para/artigo_coqueluche_2024")  # ajuste para a pasta do projeto
source("00_config.R")
library(dplyr)

# fração do tempo-pessoa por ano de nascimento (idades 6–59 meses, jul/2024–dez/2025)
meses <- seq(as.Date("2024-07-01"), as.Date("2025-12-01"), by = "month")
pt <- expand.grid(t = seq_along(meses), idade = 6:59)
pt$ano_nasc <- as.integer(format(meses[pt$t], "%Y")) +
  ((as.integer(format(meses[pt$t], "%m")) - 1 - pt$idade) %/% 12)
w_dtp <- prop.table(table(pt$ano_nasc))   # 2019 .015 2020 .142 2021–23 .222 2024 .154 2025 .022

cob_ano <- readRDS(file.path(PROC, "cobertura_mun_ano.rds")) |>
  mutate(dtp = if_else(dtp < 1, NA_real_, pmin(dtp, 100)),
         dtpa = if_else(dtpa < 1, NA_real_, pmin(dtpa, 100)))

coorte <- cob_ano |> filter(ano %in% 2019:2024) |>
  select(code_muni, ano, dtp, nv)
# coorte 2025 = cobertura e nascidos de 2024
coorte <- bind_rows(coorte, coorte |> filter(ano == 2024) |> mutate(ano = 2025L)) |>
  mutate(w = as.numeric(w_dtp[as.character(ano)]) * nv / 12)

exp_coorte <- coorte |> group_by(code_muni) |>
  summarise(peso_ok = sum(w[!is.na(dtp)], na.rm = TRUE), peso_tot = sum(w, na.rm = TRUE),
            dtp_coorte = sum(w * dtp, na.rm = TRUE) / peso_ok, .groups = "drop") |>
  mutate(dtp_coorte = if_else(peso_ok / peso_tot < 0.5, NA_real_, dtp_coorte),
         gap_coorte = 100 - dtp_coorte)

cob_mun <- readRDS(file.path(PROC, "cobertura_mun.rds")) |>
  select(-any_of(c("dtp_coorte", "gap_coorte", "dtpa_coorte", "dtp_pre100", "delta_coorte"))) |>   # permite rodar de novo
  left_join(exp_coorte |> select(code_muni, dtp_coorte, gap_coorte), by = "code_muni") |>
  left_join(cob_ano |> filter(ano == 2024) |> select(code_muni, dtpa_coorte = dtpa), by = "code_muni") |>
  left_join(cob_ano |> filter(ano %in% 2010:2014) |> group_by(code_muni) |>
              summarise(dtp_pre100 = mean(dtp, na.rm = TRUE), .groups = "drop"), by = "code_muni") |>
  mutate(delta_coorte = dtp_coorte - dtp_pre100)

# Tercis ponderados (usar nas figuras 5S–7S): gap 13,4% e 22,1%; dTpa 82,8% e 98,1%
saveRDS(cob_mun, file.path(PROC, "cobertura_mun.rds"))
