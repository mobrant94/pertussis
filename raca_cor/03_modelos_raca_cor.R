# ------------------------------------------------------------------------------
# 03_modelos_raca_cor.R
# A associação entre as coberturas (vacinal e da APS) e o aumento de casos na onda
# foi diferente entre crianças brancas, negras (pretas + pardas) e indígenas?
#
# Mesmo desenho dos modelos do artigo (09_modelos_vacinacao.R e 10_modelos_esf.R):
# painel município-ano (cada ano de 2016–2019 e a janela jul/2024–dez/2025), Poisson
# com efeitos fixos de município e de região x ano, offset log(pessoas-ano) e erros-padrão
# agrupados por município, agora com casos e pessoas-ano específicos de cada grupo de
# raça/cor.
#
# Denominador: nascidos vivos do município e mês (os do artigo) divididos por raça/cor
# segundo os microdados do SINASC (como em 02_analise_raca_cor.R) e levados à população
# de 0–59 meses pelo método de componentes de coorte, agora no nível do município.
# Casos: confirmados em menores de 5 anos (SINAN); os de raça/cor ignorada são
# redistribuídos na proporção dos casos informados da mesma UF, período e faixa etária
# (principal) ou excluídos (sensibilidade).
#
# Exposições (por 10 p.p., no sentido de menor proteção):
#   6 meses a 4 anos: lacuna de cobertura de DTP nas coortes em risco (gap_coorte); queda da DTP
#                     (delta_coorte); menor cobertura da APS
#   < 6 meses:        menor cobertura de dTpa em gestantes em 2024 (dtpa_coorte); menor cobertura da APS
#   As exposições de coorte vêm de 04c_exposicao_coortes.R (rodar antes).
# Para cada exposição: um modelo por grupo e um modelo conjunto (brancas e negras) com
# interação, que testa se a associação difere entre os grupos.
# Entradas: dados/processados/{pop_mensal_nv, nascidos_mun_mes, nascidos_mun_mes_raca,
#           obitos_uf_ano, painel_mensal, cobertura_mun, aps_mun}.rds e dados_brutos/COQUBR*.dbc
# Saídas:   saidas/raca_cor/modelos_cobertura_raca.csv, modelos_aps_categorias_raca.csv,
#           conferencia_pop_municipal.csv
# Pacotes: dplyr, tidyr, lubridate, data.table, fixest, read.dbc
# ------------------------------------------------------------------------------
if (dir.exists("C:/caminho/para/artigo_coqueluche_2024")) setwd("C:/caminho/para/artigo_coqueluche_2024")  # ajuste para a pasta do projeto

suppressMessages({library(dplyr); library(tidyr); library(lubridate); library(data.table); library(fixest)})
SAI <- "saidas/raca_cor"; dir.create(SAI, showWarnings = FALSE, recursive = TRUE)
RACAS <- c("Branca", "Preta", "Parda", "Indígena", "Amarela")
INI_ON <- as.Date("2024-07-01"); FIM_ON <- as.Date("2025-12-01")
ANOS_REF <- 2016:2019

# 1. Nascidos por município, mês e raça/cor -------------------------------------------
painel <- readRDS("dados/processados/painel_mensal.rds")
municipios <- unique(painel$code_muni)
nascidos <- readRDS("dados/processados/nascidos_mun_mes.rds") |>
  filter(!grepl("0000$", code_muni)) |> mutate(uf = substr(code_muni, 1, 2))
nr <- readRDS("dados/processados/nascidos_mun_mes_raca.rds")
anos_raca <- sort(unique(nr$ano))
conh <- nr |> filter(raca %in% RACAS) |> group_by(code_muni, ano, raca) |> summarise(nv = sum(nv), .groups = "drop")
p_mun <- conh |> group_by(code_muni, ano) |> mutate(total = sum(nv), p = nv / total) |> ungroup() |>
  filter(total >= 20) |> select(code_muni, ano, raca, p)
p_uf <- conh |> mutate(uf = substr(code_muni, 1, 2)) |> group_by(uf, ano, raca) |> summarise(nv = sum(nv), .groups = "drop") |>
  group_by(uf, ano) |> mutate(p = nv / sum(nv)) |> ungroup() |> select(uf, ano, raca, p_uf = p)
mapa_anos <- tibble(ano = 2011:2025) |> mutate(ano_r = sapply(ano, function(x) anos_raca[which.min(abs(anos_raca - x))]))
base <- nascidos |> filter(ano >= 2011, code_muni %in% municipios) |> left_join(mapa_anos, by = "ano") |>
  crossing(raca = RACAS) |>
  left_join(p_mun |> rename(ano_r = ano), by = c("code_muni", "ano_r", "raca")) |>
  left_join(p_uf |> rename(ano_r = ano), by = c("uf", "ano_r", "raca")) |>
  group_by(code_muni, ano, mes) |>
  mutate(usa_uf = all(is.na(p)), p = ifelse(usa_uf, coalesce(p_uf, 0), coalesce(p, 0))) |>
  ungroup() |> transmute(code_muni, uf, ano, mes, raca, nv = nv * p)

# 2. População em risco por município, mês, faixa e raça/cor (componentes de coorte) ---
obitos <- readRDS("dados/processados/obitos_uf_ano.rds")
razoes <- nascidos |> group_by(uf, ano) |> summarise(nv = sum(nv), .groups = "drop") |>
  left_join(obitos, by = c("uf", "ano")) |>
  transmute(uf, ano, q_neo = d_neo / nv, q_pn = d_pn / nv, q_14 = coalesce(d_14, 0) / nv)
meses <- seq(as.Date("2011-01-01"), as.Date("2025-12-01"), by = "month")
g <- as.data.table(base)[, .(nv = sum(nv)), by = .(code_muni, uf, raca, dt = make_date(ano, mes, 1))]
g <- g[CJ(code_muni = unique(g$code_muni), raca = RACAS, dt = meses), on = .(code_muni, raca, dt)]
g[, uf := substr(code_muni, 1, 2)][is.na(nv), nv := 0][, ano := year(dt)]
g <- merge(g, as.data.table(razoes), by = c("uf", "ano"), all.x = TRUE)
setorder(g, code_muni, raca, dt)
g[, `:=`(lt_6m = 0, `6m_4a` = 0)]
for (a in 0:59) {
  f_neo <- ifelse(a == 0, 0.5, 1); f_pn <- ifelse(a == 0, 0, ifelse(a <= 11, (a - 0.5) / 11, 1)); f_14 <- ifelse(a <= 11, 0, (a - 11.5) / 48)
  g[, s := nv * (1 - f_neo * q_neo - f_pn * q_pn - f_14 * q_14)]
  g[, s := shift(s, a, fill = 0), by = .(code_muni, raca)]
  if (a <= 5) g[, lt_6m := lt_6m + s] else g[, `6m_4a` := `6m_4a` + s]
}
g[, alvo := as.integer(dt >= INI_ON & dt <= FIM_ON)]
g <- g[ano %in% ANOS_REF | alvo == 1][, ano_p := ifelse(alvo == 1, 9999L, ano)]
pop <- melt(g, id.vars = c("code_muni", "raca", "ano_p"), measure.vars = c("lt_6m", "6m_4a"),
            variable.name = "grupo", value.name = "pop")[, .(pa = sum(pmax(pop, 0)) / 12), by = .(code_muni, raca, ano_p, grupo)]
pop <- as_tibble(pop) |> mutate(grupo = as.character(grupo))
rm(g); invisible(gc())

# conferência com o denominador municipal do artigo
pa_art <- painel |> mutate(alvo = as.integer(data >= INI_ON & data <= FIM_ON)) |> filter(ano %in% ANOS_REF | alvo == 1) |>
  mutate(ano_p = ifelse(alvo == 1, 9999L, ano), grupo = ifelse(faixa == "lt_6m", "lt_6m", "6m_4a")) |>
  group_by(code_muni, regiao, ano_p, grupo) |> summarise(pa_art = sum(pop) / 12, .groups = "drop")
conf <- pop |> group_by(code_muni, ano_p, grupo) |> summarise(pa = sum(pa), .groups = "drop") |>
  inner_join(pa_art, by = c("code_muni", "ano_p", "grupo")) |>
  group_by(grupo, periodo = ifelse(ano_p == 9999, "jul/2024–dez/2025", "2016–2019")) |>
  summarise(pa_raca = sum(pa), pa_artigo = sum(pa_art), razao = pa_raca / pa_artigo,
            p99_razao_mun = quantile(pa / pa_art, .99, na.rm = TRUE), .groups = "drop")
write.csv(conf, file.path(SAI, "conferencia_pop_municipal.csv"), row.names = FALSE); print(conf)

# 3. Casos por município, ano, faixa e raça/cor -----------------------------------------
le <- function(a) read.dbc::read.dbc(sprintf("dados_brutos/COQUBR%02d.dbc", a %% 100)) |>
  mutate(across(everything(), as.character)) |>
  select(any_of(c("DT_NOTIFIC", "ID_MUNICIP", "ID_UNIDADE", "DT_SIN_PRI", "ANO_NASC", "NU_IDADE_N", "CS_SEXO",
                  "ID_MN_RESI", "CLASSI_FIN", "CRITERIO", "CS_RACA")))
casos <- bind_rows(lapply(2010:2025, le)) |>
  distinct(DT_NOTIFIC, ID_MUNICIP, ID_UNIDADE, DT_SIN_PRI, ANO_NASC, NU_IDADE_N, CS_SEXO, ID_MN_RESI, .keep_all = TRUE) |>
  mutate(idade = sprintf("%04d", as.integer(NU_IDADE_N)), un = as.integer(substr(idade, 1, 1)), v = as.integer(substr(idade, 2, 4)),
         meses = case_when(un %in% 1:2 ~ 0, un == 3 ~ v, un == 4 ~ v * 12),
         data = floor_date(as.Date(DT_SIN_PRI), "month"), code_muni = substr(ID_MN_RESI, 1, 6)) |>
  filter(CLASSI_FIN == "1", meses < 60, code_muni %in% municipios) |>
  mutate(alvo = as.integer(data >= INI_ON & data <= FIM_ON), ano = year(data)) |>
  filter(ano %in% ANOS_REF | alvo == 1) |>
  mutate(ano_p = ifelse(alvo == 1, 9999L, ano), periodo = ifelse(alvo == 1, "onda", "ref"), uf = substr(code_muni, 1, 2),
         grupo = ifelse(meses < 6, "lt_6m", "6m_4a"), lab = as.integer(CRITERIO %in% "1"),
         raca = recode(CS_RACA, `1` = "Branca", `2` = "Preta", `3` = "Amarela", `4` = "Parda", `5` = "Indígena",
                       .default = "Ignorada", .missing = "Ignorada")) |>
  count(code_muni, uf, ano_p, periodo, grupo, raca, name = "casos")

# proporção de cada raça/cor entre os casos informados (UF x período x faixa; na falta, UF x período)
sh1 <- casos |> filter(raca != "Ignorada") |> group_by(uf, periodo, grupo, raca) |> summarise(n = sum(casos), .groups = "drop") |>
  group_by(uf, periodo, grupo) |> mutate(p1 = n / sum(n)) |> ungroup() |> select(-n)
sh2 <- casos |> filter(raca != "Ignorada") |> group_by(uf, periodo, raca) |> summarise(n = sum(casos), .groups = "drop") |>
  group_by(uf, periodo) |> mutate(p2 = n / sum(n)) |> ungroup() |> select(-n)
ign <- casos |> filter(raca == "Ignorada") |> select(-raca) |> crossing(raca = RACAS) |>
  left_join(sh1, by = c("uf", "periodo", "grupo", "raca")) |> left_join(sh2, by = c("uf", "periodo", "raca")) |>
  group_by(code_muni, ano_p, grupo) |> mutate(tem1 = any(!is.na(p1))) |> ungroup() |>
  mutate(casos = casos * ifelse(tem1, coalesce(p1, 0), coalesce(p2, 0))) |> select(code_muni, ano_p, grupo, raca, casos)
cenarios <- list(
  Principal = bind_rows(casos |> filter(raca != "Ignorada") |> select(code_muni, ano_p, grupo, raca, casos), ign),
  `Excluindo ignorados` = casos |> filter(raca != "Ignorada") |> select(code_muni, ano_p, grupo, raca, casos))
cat("Casos (principal):", round(sum(cenarios$Principal$casos)), " | painel do artigo:",
    sum(painel$casos[(painel$ano %in% ANOS_REF) | (painel$data >= INI_ON & painel$data <= FIM_ON)]), "\n")

# 4. Modelos --------------------------------------------------------------------------
cob <- readRDS("dados/processados/cobertura_mun.rds") |> select(code_muni, gap_coorte, delta_coorte, dtpa_coorte)
aps <- readRDS("dados/processados/aps_mun.rds") |> select(code_muni, aps, cat_aps)
regiao <- painel |> distinct(code_muni, regiao)
EXPO <- tibble(grupo = c("6m_4a", "6m_4a", "6m_4a", "lt_6m", "lt_6m"),
               var = c("delta_coorte", "gap_coorte", "aps", "dtpa_coorte", "aps"), sinal = c(-1, 1, -1, -1, -1),
               rotulo = c("Queda da DTP (coortes)", "Lacuna de cobertura de DTP (coortes)", "Menor cobertura da APS",
                          "Menor cobertura de dTpa 2024", "Menor cobertura da APS"))
GRUPOS_R <- list(Branca = "Branca", Negra = c("Preta", "Parda"), Preta = "Preta", Parda = "Parda", Indígena = "Indígena")
ajusta <- function(f, d) tryCatch(fepois(f, offset = ~ log(pa), data = d, cluster = ~ code_muni, notes = FALSE),
                                  error = function(e) NULL)
saida <- list(); saida_cat <- list()
for (cen in names(cenarios)) {
  cs <- cenarios[[cen]]
  for (gr in names(GRUPOS_R)) {
    d0 <- pop |> filter(raca %in% GRUPOS_R[[gr]]) |> group_by(code_muni, ano_p, grupo) |> summarise(pa = sum(pa), .groups = "drop") |>
      left_join(cs |> filter(raca %in% GRUPOS_R[[gr]]) |> group_by(code_muni, ano_p, grupo) |> summarise(casos = sum(casos), .groups = "drop"),
                by = c("code_muni", "ano_p", "grupo")) |>
      mutate(casos = coalesce(casos, 0), alvo = as.integer(ano_p == 9999), raca_g = gr) |> filter(pa > 0) |>
      left_join(regiao, by = "code_muni") |> left_join(cob, by = "code_muni") |> left_join(aps, by = "code_muni")
    for (i in seq_len(nrow(EXPO))) {
      d <- d0 |> filter(grupo == EXPO$grupo[i])
      d$cont <- EXPO$sinal[i] * d[[EXPO$var[i]]] / 10
      d <- d |> filter(!is.na(cont))
      m <- ajusta(casos ~ cont:alvo | code_muni + regiao^ano_p, d)
      if (is.null(m)) next
      ct <- coeftable(m)
      saida[[length(saida) + 1]] <- tibble(cenario = cen, grupo_etario = EXPO$grupo[i], exposicao = EXPO$rotulo[i], raca = gr,
        b = ct[1, 1], se = ct[1, 2], casos_onda = sum(d$casos[obs(m)][d$alvo[obs(m)] == 1]),
        casos_ref = sum(d$casos[obs(m)][d$alvo[obs(m)] == 0]), n_muni = length(unique(d$code_muni[obs(m)])))
      if (EXPO$var[i] == "aps") {
        mc <- ajusta(casos ~ i(cat_aps, alvo, ref = "≥ 80%") | code_muni + regiao^ano_p, d)
        if (!is.null(mc)) { ct <- coeftable(mc)
          saida_cat[[length(saida_cat) + 1]] <- tibble(cenario = cen, grupo_etario = EXPO$grupo[i], raca = gr,
            categoria = sub("^cat_aps::|:alvo$", "", rownames(ct)) |> sub(pattern = ":alvo$", replacement = ""),
            b = ct[, 1], se = ct[, 2]) }
      }
    }
  }
  # teste de heterogeneidade: brancas vs negras no mesmo modelo
  dj <- bind_rows(lapply(c("Branca", "Negra"), function(gr)
    pop |> filter(raca %in% GRUPOS_R[[gr]]) |> group_by(code_muni, ano_p, grupo) |> summarise(pa = sum(pa), .groups = "drop") |>
      left_join(cs |> filter(raca %in% GRUPOS_R[[gr]]) |> group_by(code_muni, ano_p, grupo) |> summarise(casos = sum(casos), .groups = "drop"),
                by = c("code_muni", "ano_p", "grupo")) |> mutate(casos = coalesce(casos, 0), raca_g = gr))) |>
    mutate(alvo = as.integer(ano_p == 9999), negra = as.integer(raca_g == "Negra")) |> filter(pa > 0) |>
    left_join(regiao, by = "code_muni") |> left_join(cob, by = "code_muni") |> left_join(aps, by = "code_muni")
  for (i in seq_len(nrow(EXPO))) {
    d <- dj |> filter(grupo == EXPO$grupo[i]); d$cont <- EXPO$sinal[i] * d[[EXPO$var[i]]] / 10; d <- d |> filter(!is.na(cont))
    m <- ajusta(casos ~ cont:alvo + cont:alvo:negra | code_muni^raca_g + regiao^ano_p^raca_g, d)
    if (is.null(m)) next
    ct <- coeftable(m); k <- grep("negra", rownames(ct))
    saida[[length(saida) + 1]] <- tibble(cenario = cen, grupo_etario = EXPO$grupo[i], exposicao = EXPO$rotulo[i],
      raca = "Razão negras/brancas (interação)", b = ct[k, 1], se = ct[k, 2])
  }
}
res <- bind_rows(saida) |> mutate(irr = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), p = 2 * pnorm(-abs(b / se))) |>
  mutate(across(c(irr, lo, hi), ~ round(.x, 3)), p = signif(p, 2))
rescat <- bind_rows(saida_cat) |> mutate(irr = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se)) |>
  mutate(across(c(irr, lo, hi), ~ round(.x, 3)))
write.csv(res, file.path(SAI, "modelos_cobertura_raca.csv"), row.names = FALSE)
write.csv(rescat, file.path(SAI, "modelos_aps_categorias_raca.csv"), row.names = FALSE)
print(as.data.frame(res |> filter(cenario == "Principal") |> select(grupo_etario, exposicao, raca, irr, lo, hi, p, casos_onda)))
message("Pronto: resultados em ", SAI)
