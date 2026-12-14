# ==============================================================================
# 06c_analises_complementares.R — mecanismos e atenção primária
#   A  sensibilidade restrita aos casos confirmados por laboratório (2024)
#   C  detecção: notificação, confirmação e confirmação laboratorial por região
#   D  momento da onda por região (2024–2025)
#   F  ESF e cobertura vacinal (regressão ponderada pelos nascidos vivos, ajuste por região)
#   G  mediação ESF -> não vacinados -> excesso (bootstrap por município)
#   H  casos atribuíveis: dTpa < 80% (lactentes) e aumento de não vacinados (6 m–4 a)
# Todos os modelos de excesso usam efeitos fixos de município e de região x ano, como em 06_modelos.R.
# ==============================================================================
source("00_config.R")
library(fixest)
set.seed(20241)
B_BOOT <- as.integer(Sys.getenv("B_BOOT", "200"))

painel <- readRDS(file.path(PROC, "painel_mensal.rds"))
cob    <- readRDS(file.path(PROC, "cobertura_mun.rds"))
s3     <- readRDS(file.path(PROC, "sinan_lt5.rds"))
f_aps  <- file.path(PROC, "aps_mun.rds")
aps    <- if (file.exists(f_aps)) readRDS(f_aps) else NULL

cob_tab <- cob |> transmute(code_muni, nv_1923, nao_vac, delta_dtp, dtpa_2324, dtp_pre, dtp_pan, dtp_2024)
anos_alvo <- intersect(ANOS_ALVO, unique(painel$ano))

pa_ano <- painel |> filter(ano %in% c(ANOS_REF, anos_alvo)) |>
  mutate(grupo = if_else(faixa == "lt_6m", "lt_6m", "6m_4a")) |>
  group_by(code_muni, regiao, grupo, ano) |>
  summarise(casos = sum(casos), casos_lab = sum(casos_lab), pa = sum(pop) / 12, .groups = "drop") |>
  filter(pa > 0) |>
  left_join(cob_tab, by = "code_muni")
if (!is.null(aps)) pa_ano <- pa_ano |> left_join(aps |> select(code_muni, aps), by = "code_muni")

monta <- function(alvo, grp, var, sinal) {
  pa_ano |> filter(grupo == grp, ano %in% c(ANOS_REF, alvo), !is.na(.data[[var]])) |>
    mutate(p24 = as.integer(ano %in% alvo), cont = sinal * .data[[var]] / 10 * p24)
}
coef_irr <- function(m, termo) {
  ct <- coeftable(m); k <- which(rownames(ct) == termo)
  if (!length(k)) return(tibble(irr = NA_real_, lo = NA_real_, hi = NA_real_, p = NA_real_))
  b <- ct[k, 1]; se <- ct[k, 2]
  tibble(b = b, se = se, irr = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), p = ct[k, 4])
}
ajusta <- function(fml, d) tryCatch(fepois(fml, offset = ~ log(pa), data = d, cluster = ~ code_muni),
                                    error = function(e) { msg("  modelo não ajustado:", conditionMessage(e)); NULL })

EXPO <- list(list(grp = "6m_4a", var = "nao_vac", sinal = 1, rot = "Não vacinados 2019–2023"),
             list(grp = "6m_4a", var = "delta_dtp", sinal = -1, rot = "Variação da DTP"),
             list(grp = "lt_6m", var = "dtpa_2324", sinal = -1, rot = "dTpa 2023–2024"))
# ------------------------------------------------------------------ A estimativas de 2024 e sensibilidade laboratorial
FE <- "code_muni + regiao^ano"
est24 <- map_dfr(EXPO, function(e) map_dfr(c("casos", "casos_lab"), function(y) {
  d <- monta(2024, e$grp, e$var, e$sinal); d$casos <- d[[y]]
  m <- ajusta(as.formula(paste("casos ~ cont |", FE)), d)
  if (is.null(m)) NULL else coef_irr(m, "cont") |>
    mutate(grupo = e$grp, exposicao = e$rot, desfecho = if (y == "casos") "Todos os confirmados" else "Confirmados por laboratório",
           n_muni = length(unique(d$code_muni[obs(m)])))
}))
write.csv(est24, file.path(SAI, "sensibilidade_laboratorio.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ------------------------------------------------------------------ C detecção por região
pop_reg <- painel |> filter(ano %in% c(ANOS_REF, anos_alvo)) |> group_by(regiao, ano) |>
  summarise(pa = sum(pop) / 12, .groups = "drop")
det <- s3 |> filter(code_muni %in% unique(painel$code_muni)) |>
  mutate(ano = year(dt_sin), regiao = regiao_de(code_muni), conf = CLASSI_FIN %in% "1",
         lab = conf & CRITERIO %in% "1") |>
  filter(ano %in% c(ANOS_REF, anos_alvo)) |>
  group_by(regiao, ano) |> summarise(notif = n(), conf = sum(conf), lab = sum(lab), .groups = "drop") |>
  left_join(pop_reg, by = c("regiao", "ano")) |>
  mutate(periodo = if_else(ano %in% ANOS_REF, "2016–2019", as.character(ano))) |>
  group_by(regiao, periodo) |>
  summarise(across(c(notif, conf, lab, pa), sum), .groups = "drop") |>
  mutate(tx_notif = 1e5 * notif / pa, tx_conf = 1e5 * conf / pa, tx_lab = 1e5 * lab / pa,
         tx_clin = 1e5 * (conf - lab) / pa, pct_conf = 100 * conf / notif, pct_lab = 100 * lab / conf)
write.csv(det, file.path(SAI, "deteccao_por_regiao.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ------------------------------------------------------------------ D momento da onda
tx_ref_m <- painel |> filter(ano %in% ANOS_REF) |> group_by(regiao, mes) |>
  summarise(tx = sum(casos) / sum(pop), .groups = "drop")
onda <- painel |> filter(ano %in% anos_alvo) |> group_by(regiao, data, ano, mes) |>
  summarise(casos = sum(casos), pop = sum(pop), .groups = "drop") |>
  left_join(tx_ref_m, by = c("regiao", "mes")) |> mutate(esp = tx * pop) |> arrange(regiao, data) |>
  group_by(regiao) |>
  summarise(pico = data[which.max(casos)], casos_pico = max(casos),
            inicio = if (any(casos > 2 * esp & casos >= 5)) min(data[casos > 2 * esp & casos >= 5]) else as.Date(NA),
            casos_2024 = sum(casos[ano == 2024]), casos_2025 = sum(casos[ano == 2025]), .groups = "drop")
write.csv(onda, file.path(SAI, "momento_onda_regiao.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ------------------------------------------------------------------ F, G atenção primária
if (!is.null(aps)) {
  mm <- cob_tab |> inner_join(aps |> select(code_muni, aps, cat_aps), by = "code_muni") |>
    mutate(regiao = regiao_de(code_muni), aps10 = aps / 10, w = nv_1923) |>
    filter(w > 0)
  lm_aps <- function(y, adj) {
    m <- lm(as.formula(paste(y, "~ aps10 +", adj)), data = mm, weights = w)
    ci <- confint(m)["aps10", ]
    tibble(desfecho = y, ajuste = adj, b = coef(m)[["aps10"]], lo = ci[[1]], hi = ci[[2]],
           p = summary(m)$coefficients["aps10", 4], n = nobs(m))
  }
  esf_cob <- map_dfr(c("dtp_pre", "dtp_pan", "dtp_2024", "nao_vac", "delta_dtp", "dtpa_2324"),
                     function(y) lm_aps(y, "regiao"))
  write.csv(esf_cob, file.path(SAI, "esf_cobertura_vacinal.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  esf_cat <- mm |> group_by(regiao, cat_aps) |>
    summarise(municipios = n(), dtp_pre = weighted.mean(pmin(dtp_pre, 100), w, na.rm = TRUE),
              dtp_pan = weighted.mean(pmin(dtp_pan, 100), w, na.rm = TRUE),
              nao_vac = weighted.mean(nao_vac, w, na.rm = TRUE),
              dtpa = weighted.mean(pmin(dtpa_2324, 100), w, na.rm = TRUE), .groups = "drop")
  esf_cat <- bind_rows(esf_cat, mm |> group_by(cat_aps) |>
    summarise(municipios = n(), dtp_pre = weighted.mean(pmin(dtp_pre, 100), w, na.rm = TRUE),
              dtp_pan = weighted.mean(pmin(dtp_pan, 100), w, na.rm = TRUE),
              nao_vac = weighted.mean(nao_vac, w, na.rm = TRUE),
              dtpa = weighted.mean(pmin(dtpa_2324, 100), w, na.rm = TRUE), .groups = "drop") |> mutate(regiao = "Brasil"))
  write.csv(esf_cat, file.path(SAI, "esf_cobertura_por_categoria.csv"), row.names = FALSE, fileEncoding = "UTF-8")

  # mediação (produto de coeficientes): a = ESF -> não vacinados; b = não vacinados -> excesso 2024
  d_med <- monta(2024, "6m_4a", "nao_vac", 1) |> filter(!is.na(aps)) |> mutate(e10 = aps / 10 * p24)
  med_uma <- function(dm, dd) {
    a <- coef(lm(nao_vac ~ aps10 + regiao, data = dm, weights = w))[["aps10"]]
    mt <- ajusta(casos ~ e10 | code_muni + regiao^ano, dd)
    mb <- ajusta(casos ~ e10 + cont | code_muni + regiao^ano, dd)
    if (is.null(mt) || is.null(mb)) return(NULL)
    b <- coef(mb)[["cont"]]
    tibble(a = a, b = b, total = 5 * coef(mt)[["e10"]], direto = 5 * coef(mb)[["e10"]], indireto = 5 * a * b / 10)
  }
  est_m <- med_uma(mm, d_med)
  munis <- unique(d_med$code_muni)
  boot <- map_dfr(seq_len(B_BOOT), function(k) {
    s <- tibble(code_muni = sample(munis, replace = TRUE)) |> mutate(id_b = paste0(code_muni, "_", row_number()))
    dm <- s |> inner_join(mm, by = "code_muni", relationship = "many-to-many")
    dd <- s |> inner_join(d_med, by = "code_muni", relationship = "many-to-many") |> mutate(code_muni = id_b)
    tryCatch(suppressMessages(med_uma(dm, dd)), error = function(e) NULL)
  })
  ic <- function(v) quantile(v, c(.025, .975), na.rm = TRUE)
  med <- tibble(efeito = c("total", "direto", "indireto"),
                est = c(est_m$total, est_m$direto, est_m$indireto)) |>
    mutate(lo = c(ic(boot$total)[1], ic(boot$direto)[1], ic(boot$indireto)[1]),
           hi = c(ic(boot$total)[2], ic(boot$direto)[2], ic(boot$indireto)[2]),
           irr = exp(est), irr_lo = exp(lo), irr_hi = exp(hi),
           a = est_m$a, b_irr10 = exp(est_m$b), n_boot = nrow(boot))
  write.csv(med, file.path(SAI, "mediacao_esf.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}

# ------------------------------------------------------------------ H casos atribuíveis (2024)
b_de <- function(exp_rot) est24 |> filter(exposicao == exp_rot, desfecho == "Todos os confirmados")
atrib <- function(d, delta10, bb) {      # casos de 2024 que não teriam ocorrido no cenário contrafactual
  obs <- d |> filter(p24 == 1) |> group_by(code_muni) |> summarise(casos = sum(casos), .groups = "drop") |>
    left_join(delta10, by = "code_muni") |> mutate(dlt = coalesce(dlt, 0))
  map_dbl(c(bb$b, log(bb$lo), log(bb$hi)), ~ sum(obs$casos * (1 - exp(-.x * obs$dlt))))
}
# lactentes: municípios com dTpa < 80% elevados a 80%
d_tpa <- monta(2024, "lt_6m", "dtpa_2324", -1)
dl_tpa <- cob_tab |> transmute(code_muni, dlt = pmax(0, 80 - dtpa_2324) / 10)
a_tpa <- atrib(d_tpa, dl_tpa, b_de("dTpa 2023–2024"))
# 6 m–4 anos: não vacinados reduzidos ao nível anterior à queda (100 − DTP de 2010–2014)
d_nv <- monta(2024, "6m_4a", "nao_vac", 1)
dl_nv <- cob_tab |> transmute(code_muni, dlt = pmax(0, nao_vac - (100 - pmin(dtp_pre, 100))) / 10)
a_nv <- atrib(d_nv, dl_nv, b_de("Não vacinados 2019–2023"))
exc <- read.csv(file.path(SAI, "decomposicao_excesso_2024.csv"), encoding = "UTF-8")
exc_f <- function(n) sum(exc$excesso[exc$estrato == "Faixa" & exc$nivel %in% n])
atr <- tibble(cenario = c("dTpa ≥ 80% em todos os municípios (< 6 meses)", "Não vacinados no nível de 2010–2014 (6 m–4 anos)"),
              grupo = c("lt_6m", "6m_4a"),
              casos_2024 = c(sum(d_tpa$casos[d_tpa$p24 == 1]), sum(d_nv$casos[d_nv$p24 == 1])),
              excesso_2024 = c(exc_f("lt_6m"), exc_f(c("6_11m", "1_4a"))),
              evitaveis = c(a_tpa[1], a_nv[1]), evit_lo = c(min(a_tpa[2:3]), min(a_nv[2:3])),
              evit_hi = c(max(a_tpa[2:3]), max(a_nv[2:3]))) |>
  mutate(pct_casos = 100 * evitaveis / casos_2024)
write.csv(atr, file.path(SAI, "casos_atribuiveis_2024.csv"), row.names = FALSE, fileEncoding = "UTF-8")
msg("Análises complementares prontas")
print(est24 |> select(exposicao, desfecho, irr, lo, hi))
print(atr)
