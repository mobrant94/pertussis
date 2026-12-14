# ==============================================================================
# 05_descritivo.R — taxas, excesso de 2024 e sua decomposição, análise por UF
# Denominador: população em risco estimada por nascidos vivos − óbitos (03_denominadores.R)
# ==============================================================================
source("00_config.R")
library(MASS, exclude = "select")

pop   <- readRDS(file.path(PROC, "pop_mensal_nv.rds"))
casos <- readRDS(file.path(PROC, "casos_mun_mes.rds"))
s3    <- readRDS(file.path(PROC, "sinan_lt5.rds"))
fluxo <- readRDS(file.path(PROC, "fluxo_parcial.rds"))
cob_uf <- read.csv(file.path(SAI, "cobertura_uf_ponderada.csv"), encoding = "UTF-8", colClasses = c(uf = "character"))

munis <- unique(pop$code_muni)
painel <- pop |>
  left_join(casos, by = c("code_muni", "faixa", "data")) |>
  mutate(across(c(casos, casos_lab, casos_nlab, notif, obitos), ~ coalesce(.x, 0L)),
         ano = year(data), mes = month(data), regiao = regiao_de(code_muni),
         uf = substr(code_muni, 1, 2), faixa = factor(faixa, levels = FAIXAS))
saveRDS(painel, file.path(PROC, "painel_mensal.rds"))

# ---------------------------------------------------------------- fluxograma
s4 <- s3 |> filter(code_muni %in% munis)
fluxo <- fluxo |>
  add_row(etapa = "Município de residência ignorado ou sem denominador", n = nrow(s3) - nrow(s4)) |>
  add_row(etapa = "Notificações elegíveis", n = nrow(s4)) |>
  add_row(etapa = "Confirmados", n = sum(s4$CLASSI_FIN %in% "1")) |>
  add_row(etapa = "Descartados", n = sum(s4$CLASSI_FIN %in% "2")) |>
  add_row(etapa = "Inconclusivos", n = sum(s4$CLASSI_FIN %in% "8")) |>
  add_row(etapa = "Sem classificação final", n = sum(!s4$CLASSI_FIN %in% c("1", "2", "8"))) |>
  bind_rows(s4 |> filter(CLASSI_FIN %in% "1") |> count(faixa) |>
              transmute(etapa = paste("Confirmados", faixa), n))
write.csv(fluxo, file.path(SAI, "fluxograma.csv"), row.names = FALSE, fileEncoding = "UTF-8")
stopifnot(sum(painel$casos) == sum(s4$CLASSI_FIN %in% "1"))

# ---------------------------------------------------------------- taxas anuais
anual <- function(d, ...) d |> group_by(ano, ...) |>
  summarise(casos = sum(casos), casos_lab = sum(casos_lab), notif = sum(notif), obitos = sum(obitos),
            pa = sum(pop) / 12, .groups = "drop") |>
  mutate(taxa = 1e5 * casos / pa, taxa_lab = 1e5 * casos_lab / pa, taxa_notif = 1e5 * notif / pa)
tx_total <- anual(painel); tx_faixa <- anual(painel, faixa); tx_reg <- anual(painel, regiao)
write.csv(tx_total, file.path(SAI, "taxa_anual_total.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tx_faixa, file.path(SAI, "taxa_anual_faixa.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tx_reg, file.path(SAI, "taxa_anual_regiao.csv"), row.names = FALSE, fileEncoding = "UTF-8")

conf_ano <- s4 |> mutate(ano = year(dt_sin)) |> group_by(ano) |>
  summarise(notif = n(), conf = sum(CLASSI_FIN %in% "1"),
            lab = sum(CLASSI_FIN %in% "1" & CRITERIO %in% "1"), .groups = "drop") |>
  mutate(pct_conf = 100 * conf / notif, pct_lab = 100 * lab / conf)
write.csv(conf_ano, file.path(SAI, "confirmacao_por_ano.csv"), row.names = FALSE, fileEncoding = "UTF-8")

mensal_nac <- painel |> group_by(data, faixa) |>
  summarise(casos = sum(casos), pop = sum(pop), .groups = "drop") |>
  group_by(faixa) |> arrange(data, .by_group = TRUE) |>
  mutate(taxa = 1e5 * casos / pop,
         taxa_mm3 = 1e5 * zoo::rollsum(casos, 3, fill = NA, align = "center") /
           zoo::rollsum(pop, 3, fill = NA, align = "center")) |> ungroup()
write.csv(mensal_nac, file.path(SAI, "taxa_mensal_nacional_faixa.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------------------------------------------------------------- RR e excesso de cada ano-alvo vs 2016–2019
# A variável p2024 indica o ano-alvo (2024 na análise principal; 2025, preliminar, em seguida)
ref_vs <- function(d, a) d |> filter(ano %in% c(ANOS_REF, a)) |>
  mutate(p2024 = as.integer(ano == a), mes = factor(mes, levels = 1:12))
nb_rr <- function(d, y = "casos", interacao = FALSE) {
  d <- d |> group_by(ano, mes, p2024) |> summarise(y = sum(.data[[y]]), pop = sum(pop), .groups = "drop")
  fml <- if (interacao) y ~ factor(p2024) * mes + offset(log(pop)) else y ~ p2024 + mes + offset(log(pop))
  m <- tryCatch(glm.nb(fml, data = d), error = function(e) glm(fml, family = quasipoisson, data = d))
  list(m = m, d = d)
}
rr_anual <- function(d, y = "casos") {
  r <- nb_rr(d, y); b <- coef(r$m)["p2024"]; se <- sqrt(vcov(r$m)["p2024", "p2024"])
  tibble(rr = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se),
         casos_ref_ano = sum(r$d$y[r$d$p2024 == 0]) / length(ANOS_REF), casos_2024 = sum(r$d$y[r$d$p2024 == 1]))
}
rr_mensal <- function(d) {
  r <- nb_rr(d, interacao = TRUE); b <- coef(r$m); V <- vcov(r$m)
  map_dfr(1:12, function(k) {
    L <- setNames(rep(0, length(b)), names(b)); L["factor(p2024)1"] <- 1
    if (k > 1) L[paste0("factor(p2024)1:mes", k)] <- 1
    e <- sum(L * b); se <- sqrt(drop(t(L) %*% V %*% L))
    tibble(mes = k, rr = exp(e), lo = exp(e - 1.96 * se), hi = exp(e + 1.96 * se))
  })
}
# esperado = taxa 2016–2019 do estrato (faixa x região x mês) x população do estrato no ano-alvo
decompoe <- function(a) {
  esp <- painel |> filter(ano %in% c(ANOS_REF, a)) |>
    mutate(per = if_else(ano == a, "p24", "ref")) |>
    group_by(faixa, regiao, mes, per) |>
    summarise(casos = sum(casos), lab = sum(casos_lab), nlab = sum(casos_nlab), pop = sum(pop), .groups = "drop") |>
    pivot_wider(names_from = per, values_from = c(casos, lab, nlab, pop)) |>
    mutate(esperado = casos_ref / pop_ref * pop_p24,
           esp_lab = lab_ref / pop_ref * pop_p24, esp_nlab = nlab_ref / pop_ref * pop_p24,
           excesso = casos_p24 - esperado)
  bind_rows(
    esp |> group_by(nivel = as.character(faixa)) |> summarise(obs = sum(casos_p24), esp = sum(esperado), .groups = "drop") |> mutate(estrato = "Faixa"),
    esp |> group_by(nivel = regiao) |> summarise(obs = sum(casos_p24), esp = sum(esperado), .groups = "drop") |> mutate(estrato = "Regiao"),
    esp |> group_by(nivel = if_else(mes <= 6, "s1", "s2")) |>
      summarise(obs = sum(casos_p24), esp = sum(esperado), .groups = "drop") |> mutate(estrato = "Semestre"),
    tibble(estrato = "Criterio", nivel = c("lab", "nlab"),
           obs = c(sum(esp$lab_p24), sum(esp$nlab_p24)), esp = c(sum(esp$esp_lab), sum(esp$esp_nlab)))) |>
    mutate(excesso = obs - esp) |>
    group_by(estrato) |> mutate(pct_excesso = 100 * excesso / sum(excesso)) |> ungroup()
}
rr_tab_all <- list()
for (a in intersect(ANOS_ALVO, unique(painel$ano))) {
  base <- ref_vs(painel, a)
  if (sum(base$casos[base$p2024 == 1]) == 0) { msg("Sem casos em", a, "- ano-alvo ignorado"); next }
  rr_tab <- bind_rows(
    rr_anual(base) |> mutate(estrato = "Total", nivel = "< 5 anos"),
    map_dfr(FAIXAS, ~ rr_anual(filter(base, faixa == .x)) |> mutate(estrato = "Faixa", nivel = .x)),
    map_dfr(sort(unique(base$regiao)), ~ rr_anual(filter(base, regiao == .x)) |> mutate(estrato = "Regiao", nivel = .x)),
    rr_anual(base, "casos_lab") |> mutate(estrato = "Criterio", nivel = "lab"),
    rr_anual(base, "casos_nlab") |> mutate(estrato = "Criterio", nivel = "nlab"))
  write.csv(rr_tab, file.path(SAI, sprintf("rr_%d_vs_ref.csv", a)), row.names = FALSE, fileEncoding = "UTF-8")
  rr_m <- bind_rows(rr_mensal(base) |> mutate(faixa = "total"),
                    map_dfr(FAIXAS, ~ rr_mensal(filter(base, faixa == .x)) |> mutate(faixa = .x)))
  write.csv(rr_m, file.path(SAI, sprintf("rr_mensal_%d.csv", a)), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(decompoe(a), file.path(SAI, sprintf("decomposicao_excesso_%d.csv", a)), row.names = FALSE, fileEncoding = "UTF-8")
  rr_tab_all[[as.character(a)]] <- rr_tab
  msg("RR", a, "vs 2016–2019 (< 5 anos):", round(rr_tab$rr[1], 2))
}
rr_tab <- rr_tab_all[["2024"]]

# ---------------------------------------------------------------- análise por UF
uf_rr <- painel |> filter(ano %in% c(ANOS_REF, 2024)) |>
  mutate(grupo = if_else(faixa == "lt_6m", "lt_6m", "6m_4a"), per = if_else(ano == 2024, "p24", "ref")) |>
  group_by(uf, grupo, per) |> summarise(casos = sum(casos), pa = sum(pop) / 12, .groups = "drop") |>
  pivot_wider(names_from = per, values_from = c(casos, pa)) |>
  mutate(taxa_ref = 1e5 * casos_ref / pa_ref, taxa_24 = 1e5 * casos_p24 / pa_p24,
         rr = (casos_p24 + 0.5) / pa_p24 / ((casos_ref + 0.5) / pa_ref))
deficit <- painel |> filter(ano %in% c(ANOS_REF, 2020:2023)) |>
  mutate(per = if_else(ano >= 2020, "pan", "ref")) |>
  group_by(uf, per) |> summarise(casos = sum(casos), pa = sum(pop) / 12, .groups = "drop") |>
  pivot_wider(names_from = per, values_from = c(casos, pa)) |>
  mutate(deficit_pct = 100 * (1 - (casos_pan / pa_pan) / (casos_ref / pa_ref))) |> select(uf, deficit_pct)
cob_uf_d <- cob_uf |> group_by(uf) |>
  summarise(dtp_pre = mean(dtp[ano %in% 2010:2014]), dtp_pan = mean(dtp[ano %in% 2019:2023]),
            dtpa_2324 = mean(dtpa[ano %in% 2023:2024]), .groups = "drop") |>
  mutate(delta_dtp = dtp_pan - dtp_pre)
uf_tab <- uf_rr |> left_join(cob_uf_d, by = "uf") |> left_join(deficit, by = "uf") |>
  mutate(sigla = SIGLA_UF[uf], regiao = regiao_de(paste0(uf, "0000")))
write.csv(uf_tab, file.path(SAI, "uf_rr_cobertura.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cor_uf <- uf_tab |> group_by(grupo) |>
  summarise(rho_delta = cor(log(rr), delta_dtp, method = "spearman"),
            p_delta = cor.test(log(rr), delta_dtp, method = "spearman", exact = FALSE)$p.value,
            rho_dtpa = cor(log(rr), dtpa_2324, method = "spearman"),
            p_dtpa = cor.test(log(rr), dtpa_2324, method = "spearman", exact = FALSE)$p.value,
            rho_deficit = cor(log(rr), deficit_pct, method = "spearman"),
            p_deficit = cor.test(log(rr), deficit_pct, method = "spearman", exact = FALSE)$p.value, .groups = "drop")
write.csv(cor_uf, file.path(SAI, "uf_correlacoes.csv"), row.names = FALSE, fileEncoding = "UTF-8")
msg("Descritivo pronto.")
