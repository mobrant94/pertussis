# ==============================================================================
# 06_modelos.R — o excesso de 2024 foi maior onde a cobertura vacinal caiu?
# Painel município-ano (2016–2019 e 2024), Poisson com efeitos fixos (fixest),
# offset log(pessoas-ano), erros-padrão agrupados por município.
#   Crianças de 6 meses a 4 anos: variação da DTP (2019–2023 vs 2010–2014) e
#     proporção de não vacinados nas coortes 2019–2023
#   Menores de 6 meses: cobertura de dTpa em gestantes em 2023–2024
# Para cada exposição:
#   (a) RR 2024 vs 2016–2019 em cada categoria:   casos ~ i(cat, p24) | município
#   (b) razão entre os excessos (vs referência):  casos ~ i(cat, p24, ref) | município + ano
#   (c) idem, com efeitos fixos de região x ano:  casos ~ i(cat, p24, ref) | município + região^ano
#   (d) contínua: por 10 p.p. de queda da cobertura
# ==============================================================================
source("00_config.R")
library(fixest)

painel <- readRDS(file.path(PROC, "painel_mensal.rds"))
cob    <- readRDS(file.path(PROC, "cobertura_mun.rds"))

monta_pa <- function(a) painel |> filter(ano %in% c(ANOS_REF, a)) |>
  mutate(grupo = if_else(faixa == "lt_6m", "lt_6m", "6m_4a")) |>
  group_by(code_muni, regiao, grupo, ano) |>
  summarise(casos = sum(casos), pa = sum(pop) / 12, .groups = "drop") |>
  filter(pa > 0) |>
  mutate(p24 = as.integer(ano == a)) |>       # p24 = ano-alvo (2024 ou 2025)
  left_join(cob |> select(code_muni, cat_delta, delta_dtp, ter_naovac, nao_vac, cat_dtpa, ter_dtpa, dtpa_2324),
            by = "code_muni")

extrai <- function(m, modelo, grupo, exposicao, d) {
  ct <- coeftable(m)
  tibble(grupo = grupo, exposicao = exposicao, modelo = modelo, termo = rownames(ct),
         b = ct[, 1], se = ct[, 2], p = ct[, 4],
         n_obs = nobs(m), n_muni = length(unique(d$code_muni[obs(m)])),
         casos = sum(d$casos[obs(m)]))
}

roda <- function(g, var_cat, ref, var_cont, sinal = -1, rotulo) {
  d <- pa |> filter(grupo == g, !is.na(.data[[var_cat]]))
  d$cat <- d[[var_cat]]; d$cont <- sinal * d[[var_cont]] / 10
  ma <- fepois(casos ~ i(cat, p24) | code_muni, offset = ~ log(pa), data = d, cluster = ~ code_muni)
  # a categoria de referência entra como texto na fórmula ("ref" é também uma função do fixest)
  fm <- function(fe) as.formula(sprintf('casos ~ i(cat, p24, ref = "%s") | %s', ref, fe))
  mb <- fepois(fm("code_muni + ano"), offset = ~ log(pa), data = d, cluster = ~ code_muni)
  mc <- fepois(fm("code_muni + regiao^ano"), offset = ~ log(pa), data = d, cluster = ~ code_muni)
  md <- fepois(casos ~ cont:p24 | code_muni + ano, offset = ~ log(pa), data = d, cluster = ~ code_muni)
  me <- fepois(casos ~ cont:p24 | code_muni + regiao^ano, offset = ~ log(pa), data = d, cluster = ~ code_muni)
  w  <- wald(mb, keep = "cat::", print = FALSE)
  bind_rows(extrai(ma, "a_rr_categoria", g, rotulo, d),
            extrai(mb, "b_razao_excessos", g, rotulo, d) |> mutate(wald_p = w$p),
            extrai(mc, "c_razao_excessos_regiao_ano", g, rotulo, d),
            extrai(md, "d_continua", g, rotulo, d),
            extrai(me, "e_continua_regiao_ano", g, rotulo, d))
}

res <- map_dfr(intersect(ANOS_ALVO, unique(painel$ano)), function(a) {
  pa <<- monta_pa(a)
  bind_rows(
    roda("6m_4a", "cat_delta", "Estável ou aumento", "delta_dtp", -1, "Variação da DTP"),
    roda("6m_4a", "ter_naovac", "T1 (menor)", "nao_vac", 1, "Não vacinados 2019–2023"),
    roda("lt_6m", "ter_dtpa", "Maior cobertura (T3)", "dtpa_2324", -1, "dTpa 2023–2024")) |>
    mutate(ano_alvo = a)
}) |>
  mutate(irr = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se),
         termo = str_remove_all(termo, "^cat::|:p24$"))
write.csv(res, file.path(SAI, "modelos_cobertura_excesso.csv"), row.names = FALSE, fileEncoding = "UTF-8")
msg("Modelos prontos:", nrow(res), "coeficientes")
print(res |> select(ano_alvo, grupo, exposicao, modelo, termo, irr, lo, hi) |> mutate(across(where(is.numeric), ~ round(.x, 2))), n = 60)
