# ==============================================================================
# 06d_subdeteccao.R — análise de sensibilidade para a menor detecção no Norte e no Nordeste
#
# Em 2024, a taxa de notificação de suspeitos caiu no Norte e no Nordeste e subiu no
# Sul e no Sudeste (deteccao_por_regiao.csv, etapa 06c). Se parte dessa diferença for
# menor investigação, e não menos doença, os casos do Norte e do Nordeste no ano-alvo
# estão subestimados. A análise multiplica esses casos por um fator de correção k
# (análise quantitativa de viés) e refaz a magnitude e os modelos de associação.
#
# Cenários (k aplicado somente aos casos do Norte e do Nordeste no ano-alvo):
#   sem correção                    k = 1
#   fixos                           k = 1,5; 2; 3
#   investigação de 2016–2019       k = taxa de notificação 2016–2019 / taxa do ano-alvo (mínimo 1),
#                                   isto é, como se a região tivesse investigado o mesmo número de
#                                   suspeitos por criança que antes da pandemia
#   variação do Sul/Sudeste         k = (variação da notificação no Sul+Sudeste) / (variação na região)
#                                   (mínimo 1): limite superior, pois parte do aumento das notificações
#                                   no Sul e no Sudeste reflete a própria epidemia
#
# Uma subdetecção constante no tempo não altera razões de taxas (cancela-se na comparação
# com 2016–2019); por isso o fator é aplicado apenas ao ano-alvo.
# Nos modelos, multiplicar os casos por k equivale a usar offset log(pa) − log(k), o que
# mantém as contagens inteiras. Um fator comum a todos os municípios de uma região no
# mesmo ano é absorvido pelos efeitos fixos de região × ano: a estimativa principal
# (mesma região) não muda por construção; a comparação nacional e a magnitude mudam.
# ==============================================================================
source("00_config.R")
library(fixest)

painel <- readRDS(file.path(PROC, "painel_mensal.rds"))
cob    <- readRDS(file.path(PROC, "cobertura_mun.rds"))
f_det  <- file.path(SAI, "deteccao_por_regiao.csv")
if (!file.exists(f_det)) stop("Rode antes a etapa 06c (deteccao_por_regiao.csv).", call. = FALSE)
det <- read.csv(f_det, encoding = "UTF-8")
anos_alvo <- intersect(ANOS_ALVO, unique(painel$ano))
NNE <- c("Norte", "Nordeste")

# ------------------------------------------------------------------ fatores de correção
tx_reg <- det |> transmute(regiao, periodo, tx = tx_notif)
tx_sse <- det |> filter(regiao %in% c("Sul", "Sudeste")) |> group_by(periodo) |>
  summarise(tx = 1e5 * sum(notif) / sum(pa), .groups = "drop") |> mutate(regiao = "Sul+Sudeste")
var_n <- function(tab) tab |> group_by(regiao) |>
  mutate(var = tx / tx[periodo == "2016–2019"]) |> ungroup() |> filter(periodo != "2016–2019")
v_reg <- var_n(tx_reg); v_sse <- var_n(tx_sse) |> select(periodo, var_sse = var)

k_emp <- v_reg |> filter(regiao %in% NNE) |> left_join(v_sse, by = "periodo") |>
  transmute(regiao, ano = as.integer(periodo),
            `Investigação no nível de 2016–2019` = pmax(1, 1 / var),
            `Mesma variação do Sul e do Sudeste` = pmax(1, var_sse / var)) |>
  pivot_longer(-c(regiao, ano), names_to = "cenario", values_to = "k")
k_fix <- expand_grid(regiao = NNE, ano = anos_alvo, k = c(1, 1.5, 2, 3)) |>
  mutate(cenario = if_else(k == 1, "Sem correção", paste0("Fator fixo ", format(k, decimal.mark = ","), "×")))
fatores <- bind_rows(k_fix, k_emp) |> filter(ano %in% anos_alvo)
CEN <- unique(fatores$cenario)
write.csv(fatores, file.path(SAI, "subdeteccao_fatores.csv"), row.names = FALSE, fileEncoding = "UTF-8")
msg("Fatores de correção (Norte/Nordeste):")
print(fatores |> filter(!grepl("^Fator", cenario)) |> mutate(k = round(k, 2)))

k_de <- function(cen, a) fatores |> filter(cenario == cen, ano == a) |> select(regiao, k)

# ------------------------------------------------------------------ magnitude: observados/esperados
# esperados = taxas de 2016–2019 por faixa, região e mês aplicadas à população do ano-alvo
tx_ref <- painel |> filter(ano %in% ANOS_REF) |> group_by(faixa, regiao, mes) |>
  summarise(tx = sum(casos) / sum(pop), .groups = "drop")
oe_base <- map_dfr(anos_alvo, function(a) painel |> filter(ano == a) |>
  left_join(tx_ref, by = c("faixa", "regiao", "mes")) |>
  group_by(ano, regiao) |> summarise(obs = sum(casos), esp = sum(tx * pop, na.rm = TRUE), .groups = "drop"))

magn <- map_dfr(CEN, function(cen) map_dfr(anos_alvo, function(a) {
  d <- oe_base |> filter(ano == a) |> left_join(k_de(cen, a), by = "regiao") |>
    mutate(k = coalesce(k, 1), obs_c = k * obs)
  br <- d |> summarise(regiao = "Brasil", ano = a, obs = sum(obs), esp = sum(esp), obs_c = sum(obs_c),
                       v = sum(k^2 * obs), k = NA_real_)
  bind_rows(d |> mutate(v = k^2 * obs), br) |>
    mutate(cenario = cen, excesso = obs_c - esp, oe = obs_c / esp,
           se = sqrt(v) / obs_c, lo = oe * exp(-1.96 * se), hi = oe * exp(1.96 * se))
}))
write.csv(magn |> select(cenario, ano, regiao, k, obs, obs_c, esp, excesso, oe, lo, hi),
          file.path(SAI, "subdeteccao_magnitude.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ------------------------------------------------------------------ associações
pa_ano <- painel |> filter(ano %in% c(ANOS_REF, anos_alvo)) |>
  mutate(grupo = if_else(faixa == "lt_6m", "lt_6m", "6m_4a")) |>
  group_by(code_muni, regiao, grupo, ano) |>
  summarise(casos = sum(casos), pa = sum(pop) / 12, .groups = "drop") |>
  filter(pa > 0) |>
  left_join(cob |> select(code_muni, nao_vac, delta_dtp, dtpa_2324), by = "code_muni")
EXPO <- list(list(grp = "6m_4a", var = "nao_vac", sinal = 1, rot = "Não vacinados 2019–2023"),
             list(grp = "6m_4a", var = "delta_dtp", sinal = -1, rot = "Variação da DTP"),
             list(grp = "lt_6m", var = "dtpa_2324", sinal = -1, rot = "dTpa 2023–2024"))
FES <- c("Todos os municípios" = "code_muni + ano", "Mesma região" = "code_muni + regiao^ano")

coef_cont <- function(m) {
  ct <- coeftable(m); k <- which(rownames(ct) == "cont")
  if (!length(k)) return(tibble(irr = NA_real_, lo = NA_real_, hi = NA_real_, p = NA_real_))
  b <- ct[k, 1]; se <- ct[k, 2]
  tibble(irr = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), p = ct[k, 4])
}
assoc <- map_dfr(CEN, function(cen) map_dfr(anos_alvo, function(a) map_dfr(EXPO, function(e) {
  d <- pa_ano |> filter(grupo == e$grp, ano %in% c(ANOS_REF, a), !is.na(.data[[e$var]])) |>
    left_join(k_de(cen, a), by = "regiao") |>
    mutate(p24 = as.integer(ano == a), k = if_else(p24 == 1, coalesce(k, 1), 1),
           cont = e$sinal * .data[[e$var]] / 10 * p24)
  map_dfr(names(FES), function(esc) {
    m <- tryCatch(fepois(as.formula(paste("casos ~ cont |", FES[[esc]])), offset = ~ log(pa) - log(k),
                         data = d, cluster = ~ code_muni),
                  error = function(err) { msg("  modelo não ajustado:", conditionMessage(err)); NULL })
    if (is.null(m)) return(NULL)
    coef_cont(m) |> mutate(cenario = cen, ano_alvo = a, grupo = e$grp, exposicao = e$rot, comparacao = esc)
  })
})))
write.csv(assoc, file.path(SAI, "subdeteccao_modelos.csv"), row.names = FALSE, fileEncoding = "UTF-8")

msg("Subdetecção — Brasil, observado/esperado:")
print(magn |> filter(regiao == "Brasil") |> select(cenario, ano, obs_c, esp, excesso, oe, lo, hi) |>
        mutate(across(where(is.numeric), ~ round(.x, 2))))
msg("Subdetecção — associações (2024):")
if (nrow(assoc)) print(assoc |> filter(ano_alvo == 2024) |> select(cenario, exposicao, comparacao, irr, lo, hi) |>
        mutate(across(where(is.numeric), ~ round(.x, 2))), n = 60)
