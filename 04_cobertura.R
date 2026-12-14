# ==============================================================================
# 04_cobertura.R — exposições de cobertura vacinal (SI-PNI, dados_brutos/pni_completo.xlsx)
#   * DTP do esquema primário (crianças) e dTpa em gestantes, por município e ano
#   * Valores < 1% = ausentes; valores > 120% truncados em 120%
#   * Variação da DTP: média 2019–2023 (coortes em risco em 2024) − média 2010–2014
#     (antes da queda das coberturas), em pontos percentuais
#   * Não vacinados acumulados: proporção estimada de crianças das coortes 2019–2023
#     sem o esquema primário = soma NV_ano × (1 − min(DTP_ano, 100)/100) / soma NV_ano
#   * dTpa 2023–2024: média das coberturas de 2023 e 2024 (proteção de < 6 m em 2024)
# ==============================================================================
source("00_config.R")

le_cob <- function(aba, nome) {
  read_excel(file.path(BRUTOS, "pni_completo.xlsx"), sheet = aba) |>
    rename(code_muni = Municipio) |>
    pivot_longer(-code_muni, names_to = "ano", values_to = "v", names_pattern = "^dtp_(\\d{4})$") |>
    mutate(code_muni = sprintf("%06d", as.integer(code_muni)), ano = as.integer(ano),
           v = as.numeric(v), v = if_else(v < 1, NA_real_, pmin(v, 120))) |>
    rename(!!nome := v)
}
dtp  <- le_cob("DTP", "dtp")
dtpa <- le_cob("DTPA", "dtpa") |> mutate(dtpa = if_else(ano < 2015, NA_real_, dtpa))
nv_ano <- readRDS(file.path(PROC, "nascidos_mun_mes.rds")) |>
  group_by(code_muni, ano) |> summarise(nv = sum(nv), .groups = "drop")

cob_ano <- dtp |> full_join(dtpa, by = c("code_muni", "ano")) |>
  left_join(nv_ano, by = c("code_muni", "ano"))
saveRDS(cob_ano, file.path(PROC, "cobertura_mun_ano.rds"))

m_ <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
# Tercis ponderados: pontos de corte em que cada grupo reúne ~1/3 dos pesos (nascidos vivos)
tercil_pond <- function(x, w, rotulos) {
  k <- !is.na(x) & !is.na(w) & w > 0
  o <- order(x[k]); cw <- cumsum(w[k][o]) / sum(w[k])
  cortes <- x[k][o][c(which(cw >= 1/3)[1], which(cw >= 2/3)[1])]
  factor(cut(x, c(-Inf, cortes, Inf), right = TRUE, labels = FALSE), levels = 1:3, labels = rotulos)
}

cob_mun <- cob_ano |> group_by(code_muni) |>
  summarise(
    dtp_pre  = m_(dtp[ano %in% 2010:2014]),
    dtp_pan  = m_(dtp[ano %in% 2019:2023]),
    dtp_2024 = m_(dtp[ano == 2024]),
    dtpa_pre = m_(dtpa[ano %in% 2015:2019]),
    dtpa_pan = m_(dtpa[ano %in% 2020:2023]),
    dtpa_2324 = m_(dtpa[ano %in% 2023:2024]),
    nao_vac = {
      k <- ano %in% 2019:2023 & !is.na(dtp) & !is.na(nv) & nv > 0
      if (sum(k) < 3) NA_real_ else 100 * sum(nv[k] * (1 - pmin(dtp[k], 100) / 100)) / sum(nv[k])
    },
    nv_1923 = sum(nv[ano %in% 2019:2023], na.rm = TRUE),
    .groups = "drop") |>
  mutate(delta_dtp = dtp_pan - dtp_pre,
         delta_dtpa = dtpa_pan - dtpa_pre,
         cat_delta = cut(delta_dtp, c(-Inf, -10, 0, Inf), right = FALSE,
                         labels = c("Queda ≥ 10 p.p.", "Queda < 10 p.p.", "Estável ou aumento")),
         cat_delta = relevel(cat_delta, ref = "Estável ou aumento"),
         # tercis ponderados pelos nascidos vivos de 2019–2023: cada tercil reúne cerca de
         # um terço das crianças (e não um terço dos municípios), o que equilibra a precisão
         ter_naovac = tercil_pond(nao_vac, nv_1923, c("T1 (menor)", "T2", "T3 (maior)")),
         ter_dtpa = tercil_pond(dtpa_2324, nv_1923,
                                c("Menor cobertura (T1)", "Intermediária (T2)", "Maior cobertura (T3)")),
         ter_dtpa = relevel(ter_dtpa, ref = "Maior cobertura (T3)"),
         cat_dtpa = cut(dtpa_2324, c(-Inf, 50, 80, Inf), right = FALSE,
                        labels = c("< 50%", "50–79,9%", "≥ 80%")),
         cat_dtpa = relevel(cat_dtpa, ref = "≥ 80%"),
         regiao = regiao_de(code_muni), uf = substr(code_muni, 1, 2))
saveRDS(cob_mun, file.path(PROC, "cobertura_mun.rds"))

# Coberturas nacionais e por UF ponderadas pelos nascidos vivos
pond <- function(d, ...) d |> filter(!is.na(nv), nv > 0) |> group_by(...) |>
  summarise(dtp = weighted.mean(pmin(dtp, 120), nv, na.rm = TRUE),
            dtpa = weighted.mean(pmin(dtpa, 120), nv, na.rm = TRUE), .groups = "drop")
cob_nac <- pond(cob_ano, ano)
cob_uf  <- pond(cob_ano |> mutate(uf = substr(code_muni, 1, 2)), uf, ano)
write.csv(cob_nac, file.path(SAI, "cobertura_nacional_ponderada.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cob_uf, file.path(SAI, "cobertura_uf_ponderada.csv"), row.names = FALSE, fileEncoding = "UTF-8")

resumo <- cob_mun |> summarise(
  n = n(), n_delta = sum(!is.na(delta_dtp)),
  mediana_delta = median(delta_dtp, na.rm = TRUE),
  q1 = quantile(delta_dtp, .25, na.rm = TRUE), q3 = quantile(delta_dtp, .75, na.rm = TRUE),
  pct_queda10 = 100 * mean(delta_dtp <= -10, na.rm = TRUE),
  mediana_naovac = median(nao_vac, na.rm = TRUE))
write.csv(resumo, file.path(SAI, "cobertura_resumo_municipal.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cob_mun |> count(cat_delta), file.path(SAI, "cobertura_categorias.csv"), row.names = FALSE, fileEncoding = "UTF-8")
msg("Cobertura: variação mediana da DTP", round(resumo$mediana_delta, 1), "p.p.")
