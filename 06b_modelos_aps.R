# ==============================================================================
# 06b_modelos_aps.R — a cobertura da APS modificou a relação entre a queda da
# cobertura vacinal e o excesso de coqueluche em 2024?
# Mesmo painel município-ano de 06_modelos.R (2016–2019 e 2024), Poisson com
# efeitos fixos de município e de região x ano, offset log(pessoas-ano), erros-padrão
# agrupados por município. A APS entra como modificadora de efeito:
#   (f) estratificado: excesso por 10 p.p. de queda da cobertura em cada categoria de APS
#   (g) interação contínua: cont:p24 + cont:p24:aps10 + p24:aps10
#       (aps10 = cobertura da APS em dezenas de p.p., centrada em 80%); dela se obtém o
#       efeito da queda da cobertura vacinal com APS de 40%, 60%, 80% e 100%
#   (h) grade: excesso de cada combinação (categoria de exposição x APS) em relação a
#       municípios sem queda da cobertura e com APS ≥ 80%
#   (i) APS isolada: excesso por categoria de APS
#   (g_lab) sensibilidade de (g) restrita aos casos confirmados por laboratório
# ==============================================================================
source("00_config.R")
library(fixest)

painel <- readRDS(file.path(PROC, "painel_mensal.rds"))
cob    <- readRDS(file.path(PROC, "cobertura_mun.rds"))
aps    <- readRDS(file.path(PROC, "aps_mun.rds"))

monta_pa <- function(a) painel |> filter(ano %in% c(ANOS_REF, a)) |>
  mutate(grupo = if_else(faixa == "lt_6m", "lt_6m", "6m_4a")) |>
  group_by(code_muni, regiao, grupo, ano) |>
  summarise(casos = sum(casos), casos_lab = sum(casos_lab), pa = sum(pop) / 12, .groups = "drop") |>
  filter(pa > 0) |>
  mutate(p24 = as.integer(ano == a)) |>       # p24 = ano-alvo (2024 ou 2025)
  left_join(cob |> select(code_muni, cat_delta, delta_dtp, ter_naovac, nao_vac, cat_dtpa, ter_dtpa, dtpa_2324), by = "code_muni") |>
  left_join(aps |> select(code_muni, aps, cat_aps), by = "code_muni") |>
  mutate(aps10 = (aps - 80) / 10)

linha <- function(m, modelo, g, rot, d, termo, b, se) {
  tibble(grupo = g, exposicao = rot, modelo = modelo, termo = termo, b = b, se = se,
         p = 2 * pnorm(-abs(b / se)), n_obs = nobs(m), n_muni = length(unique(d$code_muni[obs(m)])),
         casos = sum(d$casos[obs(m)]))
}
tabela <- function(m, modelo, g, rot, d) {
  ct <- coeftable(m)
  linha(m, modelo, g, rot, d, rownames(ct), ct[, 1], ct[, 2])
}
ajusta <- function(f, d) tryCatch(fepois(f, offset = ~ log(pa), data = d, cluster = ~ code_muni),
                                  error = function(e) { msg("  modelo não ajustado:", conditionMessage(e)); NULL })

roda_aps <- function(g, var_cat, ref, var_cont, sinal, rot) {
  d <- pa |> filter(grupo == g, !is.na(.data[[var_cont]]), !is.na(aps))
  d$cont <- sinal * d[[var_cont]] / 10
  d$cat  <- d[[var_cat]]
  out <- list()

  # (f) estratificado por categoria de APS
  for (k in levels(d$cat_aps)) {
    dk <- d |> filter(cat_aps == k)
    m <- ajusta(casos ~ cont:p24 | code_muni + regiao^ano, dk)
    if (!is.null(m)) out[[length(out) + 1]] <- tabela(m, "f_estrato_aps", g, rot, dk) |> mutate(termo = k)
  }
  # (g) interação contínua e efeitos condicionais
  for (y in c("casos", "casos_lab")) {
    dd <- d; dd$casos <- dd[[y]]
    m <- ajusta(casos ~ cont:p24 + cont:p24:aps10 + p24:aps10 | code_muni + regiao^ano, dd)
    if (is.null(m)) next
    nome <- if (y == "casos") "g_interacao" else "g_interacao_lab"
    out[[length(out) + 1]] <- tabela(m, nome, g, rot, dd) |>
      mutate(termo = case_when(grepl("aps10", termo) & grepl("cont", termo) ~ "interacao",
                               grepl("aps10", termo) ~ "aps_p24", TRUE ~ "exposicao_aps80"))
    if (y == "casos") {
      cf <- coef(m); V <- vcov(m)
      i1 <- grep("^cont:p24$|^p24:cont$", names(cf)); i2 <- grep("cont", names(cf)); i2 <- setdiff(i2, i1)
      for (a in c(40, 60, 80, 100)) {
        w <- setNames(rep(0, length(cf)), names(cf)); w[i1] <- 1; w[i2] <- (a - 80) / 10
        out[[length(out) + 1]] <- linha(m, "g_efeito_condicional", g, rot, dd, paste0("APS ", a, "%"),
                                        sum(w * cf), sqrt(drop(t(w) %*% V %*% w)))
      }
    }
  }
  # (h) grade exposição x APS
  d$grade <- paste(d$cat, d$cat_aps, sep = " | ")
  ref_grade <- paste(ref, "≥ 80%", sep = " | ")
  dh <- d |> filter(!is.na(cat))
  m <- ajusta(as.formula(sprintf('casos ~ i(grade, p24, ref = "%s") | code_muni + regiao^ano', ref_grade)), dh)
  if (!is.null(m)) out[[length(out) + 1]] <- tabela(m, "h_grade", g, rot, dh) |>
    mutate(termo = str_remove_all(termo, "^grade::|:p24$"))
  # (i) APS isolada
  m <- ajusta(casos ~ i(cat_aps, p24, ref = "≥ 80%") | code_muni + regiao^ano, d)
  if (!is.null(m)) out[[length(out) + 1]] <- tabela(m, "i_aps", g, rot, d) |>
    mutate(termo = str_remove_all(termo, "^cat_aps::|:p24$"))
  bind_rows(out)
}

anos_alvo <- intersect(ANOS_ALVO, unique(painel$ano))
res <- map_dfr(anos_alvo, function(a) {
  pa <<- monta_pa(a)
  bind_rows(
    roda_aps("6m_4a", "cat_delta", "Estável ou aumento", "delta_dtp", -1, "Variação da DTP"),
    roda_aps("6m_4a", "ter_naovac", "T1 (menor)", "nao_vac", 1, "Não vacinados 2019–2023"),
    roda_aps("lt_6m", "ter_dtpa", "Maior cobertura (T3)", "dtpa_2324", -1, "dTpa 2023–2024")) |>
    mutate(ano_alvo = a)
}) |>
  mutate(irr = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se))
write.csv(res, file.path(SAI, "modelos_aps.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# distribuição dos municípios e dos casos por categoria de APS
desc <- map_dfr(anos_alvo, function(a) monta_pa(a) |> filter(!is.na(cat_aps)) |>
  group_by(grupo, cat_aps, periodo = if_else(p24 == 1, as.character(a), "2016–2019")) |>
  summarise(municipios = n_distinct(code_muni), casos = sum(casos), pa = sum(pa), .groups = "drop") |>
  mutate(taxa = 1e5 * casos / pa, ano_alvo = a))
write.csv(desc, file.path(SAI, "aps_casos_por_categoria.csv"), row.names = FALSE, fileEncoding = "UTF-8")
msg("Modelos APS prontos:", nrow(res), "coeficientes")
print(res |> filter(modelo %in% c("f_estrato_aps", "g_interacao", "g_efeito_condicional")) |>
        select(ano_alvo, grupo, exposicao, modelo, termo, irr, lo, hi, p) |> mutate(across(where(is.numeric), ~ round(.x, 3))), n = 80)
