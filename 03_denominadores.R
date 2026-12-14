# ==============================================================================
# 03_denominadores.R — população mensal em risco por município e faixa etária
# Método (componente demográfico por coorte, sem migração):
#   pop_G(t) = soma, nas idades a (em meses) da faixa G, de NV(t − a) × [1 − F(a)]
#   NV(b): nascidos vivos residentes no município no mês b (SINASC)
#   F(a):  proporção acumulada de óbitos da coorte até a idade a, a partir das razões
#          óbitos/nascidos vivos da UF no ano de nascimento (SIM/SINASC):
#            a = 0:      0,5 × q_neo
#            a = 1–11:   q_neo + q_pn × (a − 0,5)/11
#            a = 12–59:  q_neo + q_pn + q_14 × (a − 11,5)/48
#   q_neo = óbitos 0–27 dias / NV; q_pn = óbitos 28–364 dias / NV; q_14 = óbitos 1–4 anos / NV
# Faixas: < 6 meses (a = 0–5), 6–11 meses (a = 6–11), 1–4 anos (a = 12–59).
# ==============================================================================
source("00_config.R")

nv  <- readRDS(file.path(PROC, "nascidos_mun_mes.rds"))
obi <- readRDS(file.path(PROC, "obitos_uf_ano.rds"))

meses <- seq(as.Date(paste0(min(ANOS_NASC), "-01-01")), as.Date(paste0(max(ANOS_NASC), "-12-01")), by = "month")
nv <- nv |> filter(!grepl("0000$", code_muni)) |>            # município ignorado
  mutate(data = make_date(ano, mes, 1), uf = substr(code_muni, 1, 2))

# municípios instalados após 2005 (sem nascimentos no início da série) são excluídos
inicio_muni <- nv |> group_by(code_muni) |> summarise(ini = min(ano[nv > 0]), .groups = "drop")
munis <- inicio_muni$code_muni[inicio_muni$ini <= min(ANOS_NASC)]
excluidos <- setdiff(inicio_muni$code_muni, munis)
write.csv(tibble(code_muni = excluidos), file.path(SAI, "municipios_excluidos_denominador.csv"), row.names = FALSE, fileEncoding = "UTF-8")

q <- nv |> group_by(uf, ano) |> summarise(nv = sum(nv), .groups = "drop") |>
  left_join(obi, by = c("uf", "ano")) |>
  mutate(q_neo = d_neo / nv, q_pn = d_pn / nv, q_14 = coalesce(d_14, 0) / nv)
write.csv(q, file.path(SAI, "razoes_obitos_nascidos_uf_ano.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# matrizes município x mês
grade <- expand_grid(code_muni = munis, data = meses) |>
  left_join(nv |> select(code_muni, data, nv), by = c("code_muni", "data")) |>
  mutate(nv = coalesce(nv, 0), uf = substr(code_muni, 1, 2), ano = year(data)) |>
  left_join(q |> select(uf, ano, q_neo, q_pn, q_14), by = c("uf", "ano")) |>
  arrange(code_muni, data)
to_mat <- function(v) matrix(v, nrow = length(munis), byrow = TRUE, dimnames = list(munis, NULL))
B   <- to_mat(grade$nv)
Xn  <- to_mat(grade$nv * grade$q_neo)
Xp  <- to_mat(grade$nv * grade$q_pn)
X14 <- to_mat(grade$nv * grade$q_14)

idades <- 0:59
c_neo <- ifelse(idades == 0, 0.5, 1)
c_pn  <- ifelse(idades == 0, 0, ifelse(idades <= 11, (idades - 0.5) / 11, 1))
c_14  <- ifelse(idades <= 11, 0, (idades - 11.5) / 48)

conv <- function(M, k) {   # y[t] = soma_a k[a+1] * M[, t - a]
  out <- matrix(0, nrow(M), ncol(M))
  for (a in seq_along(k) - 1) {
    if (k[a + 1] == 0) next
    out[, (a + 1):ncol(M)] <- out[, (a + 1):ncol(M)] + k[a + 1] * M[, 1:(ncol(M) - a), drop = FALSE]
  }
  out
}
grupos <- list(lt_6m = 0:5, `6_11m` = 6:11, `1_4a` = 12:59)
alvo <- which(year(meses) %in% ANOS_CASOS)
pop <- map_dfr(names(grupos), function(g) {
  ind <- as.numeric(idades %in% grupos[[g]])
  P <- conv(B, ind) - conv(Xn, ind * c_neo) - conv(Xp, ind * c_pn) - conv(X14, ind * c_14)
  P <- P[, alvo, drop = FALSE]
  tibble(code_muni = rep(munis, times = length(alvo)),
         data = rep(meses[alvo], each = length(munis)),
         faixa = g, pop = pmax(as.vector(P), 0))
})
saveRDS(pop, file.path(PROC, "pop_mensal_nv.rds"))

# comparação com os Censos (quando os arquivos estão disponíveis)
cmp <- pop |> filter(year(data) %in% c(2010, 2022), month(data) == 7) |>
  group_by(ano = year(data), faixa) |> summarise(pop_nv = sum(pop), .groups = "drop")
if (all(file.exists(file.path(BRUTOS, c("pop10.xlsx", "pop22.xlsx"))))) {
  map_faixa <- function(x) {
    x <- str_squish(str_replace_all(x, "_", " "))
    case_when(str_detect(x, "^Menos de 1") ~ "lt_6m", str_detect(x, "^[1-5] m") ~ "lt_6m",
              str_detect(x, "^([6-9]|1[01]) m") ~ "6_11m", str_detect(x, "^[1-4] ano") ~ "1_4a")
  }
  c10 <- read_excel(file.path(BRUTOS, "pop10.xlsx")) |> fill(code_muni) |>
    filter(faixa_etaria != "Total") |> mutate(faixa = map_faixa(faixa_etaria), ano = 2010)
  c22 <- read_excel(file.path(BRUTOS, "pop22.xlsx")) |>
    pivot_longer(-code_muni, names_to = "faixa_etaria", values_to = "valor") |>
    mutate(faixa = map_faixa(faixa_etaria), ano = 2022)
  censo <- bind_rows(c10, c22) |> filter(!is.na(faixa)) |>
    group_by(ano, faixa) |> summarise(pop_censo = sum(as.numeric(valor), na.rm = TRUE), .groups = "drop")
  cmp <- cmp |> left_join(censo, by = c("ano", "faixa")) |> mutate(razao_nv_censo = pop_nv / pop_censo)
}
write.csv(cmp, file.path(SAI, "denominador_vs_censo.csv"), row.names = FALSE, fileEncoding = "UTF-8")
msg("Denominadores prontos:", length(munis), "municípios;", length(excluidos), "excluídos (instalados após 2005)")
print(cmp)
