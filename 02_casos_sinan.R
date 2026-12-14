# ==============================================================================
# 02_casos_sinan.R — casos de coqueluche em < 5 anos (SINAN, dados_brutos/COQUBRxx.dbc)
# Desfecho: casos confirmados (CLASSI_FIN = 1) por município de residência, mês de
# início dos sintomas e faixa etária; separa confirmação laboratorial (CRITERIO = 1).
# ==============================================================================
source("00_config.R")

le_sinan <- function(f) {
  d <- if (grepl("\\.dbc$", f)) read.dbc::read.dbc(f) else foreign::read.dbf(f, as.is = TRUE)
  vars <- c("DT_NOTIFIC", "ID_MUNICIP", "ID_UNIDADE", "DT_SIN_PRI", "ANO_NASC", "NU_IDADE_N",
            "CS_SEXO", "ID_MN_RESI", "CLASSI_FIN", "CRITERIO", "EVOLUCAO")
  d <- d[, intersect(vars, names(d)), drop = FALSE]
  d[] <- lapply(d, as.character)
  d
}
# anos que faltarem em dados_brutos (ex.: 2025, preliminar) são baixados do FTP do DATASUS
for (a in ANOS_CASOS) {
  f <- file.path(BRUTOS, sprintf("COQUBR%02d.dbc", a %% 100))
  if (file.exists(f)) next
  for (dir in c("FINAIS", "PRELIM")) {
    url <- sprintf("ftp://ftp.datasus.gov.br/dissemin/publicos/SINAN/DADOS/%s/COQUBR%02d.dbc", dir, a %% 100)
    ok <- tryCatch(download.file(url, f, mode = "wb", quiet = TRUE) == 0, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok && file.size(f) > 1000) { msg("SINAN", a, "baixado de", dir); break }
    if (file.exists(f)) unlink(f)
  }
  if (!file.exists(f)) stop("Não consegui baixar o SINAN de ", a, " (COQUBR", sprintf("%02d", a %% 100),
                            ".dbc). Baixe em https://datasus.saude.gov.br/transferencia-de-arquivos/ e salve em ", BRUTOS, call. = FALSE)
}
arqs <- list.files(BRUTOS, "^COQUBR\\d{2}\\.(dbc|dbf)$", full.names = TRUE)
arqs <- arqs[!duplicated(sub("\\.(dbc|dbf)$", "", arqs))]
stopifnot(length(arqs) >= 15)
sinan <- map_dfr(arqs, le_sinan)

fluxo <- tibble(etapa = paste0("Registros nos arquivos SINAN (2007–", max(ANOS_CASOS), ")"), n = nrow(sinan))
s <- sinan |>
  mutate(dt_sin = as.Date(DT_SIN_PRI),
         id = str_pad(NU_IDADE_N, 4, pad = "0"),
         un = suppressWarnings(as.integer(substr(id, 1, 1))),
         vl = suppressWarnings(as.integer(substr(id, 2, 4))),
         idade_m = case_when(un == 1 ~ 0, un == 2 ~ vl / 30.4375, un == 3 ~ vl, un == 4 ~ vl * 12),
         faixa = case_when(idade_m < 6 ~ "lt_6m", idade_m < 12 ~ "6_11m", idade_m < 60 ~ "1_4a"),
         code_muni = substr(str_pad(ID_MN_RESI, 6, pad = "0"), 1, 6))

s1 <- s |> filter(!is.na(dt_sin), year(dt_sin) %in% ANOS_CASOS)
fluxo <- add_row(fluxo, etapa = paste0("Início dos sintomas ausente ou fora de ", min(ANOS_CASOS), "–", max(ANOS_CASOS)), n = nrow(s) - nrow(s1))
s2 <- s1 |> filter(!is.na(faixa))
fluxo <- add_row(fluxo, etapa = "Idade ≥ 5 anos ou ignorada", n = nrow(s1) - nrow(s2))
chave <- c("DT_NOTIFIC", "ID_MUNICIP", "ID_UNIDADE", "DT_SIN_PRI", "ANO_NASC", "NU_IDADE_N", "CS_SEXO", "ID_MN_RESI")
s3 <- s2 |> distinct(across(all_of(chave)), .keep_all = TRUE)
fluxo <- add_row(fluxo, etapa = "Duplicidades", n = nrow(s2) - nrow(s3))
saveRDS(s3, file.path(PROC, "sinan_lt5.rds"))
saveRDS(fluxo, file.path(PROC, "fluxo_parcial.rds"))

casos_m <- s3 |>
  mutate(data = floor_date(dt_sin, "month"),
         conf = CLASSI_FIN %in% "1", lab = conf & CRITERIO %in% "1") |>
  group_by(code_muni, faixa, data) |>
  summarise(casos = sum(conf), casos_lab = sum(lab), casos_nlab = sum(conf & !lab),
            notif = n(), obitos = sum(conf & EVOLUCAO %in% "2"), .groups = "drop")
saveRDS(casos_m, file.path(PROC, "casos_mun_mes.rds"))
msg("SINAN: elegíveis", nrow(s3), "| confirmados", sum(casos_m$casos))
