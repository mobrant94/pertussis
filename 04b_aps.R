# ==============================================================================
# 04b_aps.R — cobertura da Atenção Primária à Saúde (APS/ESF) por município
# Entrada: um ou mais arquivos .csv/.xlsx/.xls em dados_brutos/aps/ (e-Gestor AB:
#   "Histórico de cobertura" até 2020 e/ou cobertura APS a partir de 2021), ou um
#   .rds/.csv já harmonizado com colunas code_muni, ano, cobertura.
# As colunas são reconhecidas pelo nome:
#   município: IBGE / CO_MUNICIPIO / code_muni ...      (6 ou 7 dígitos)
#   período:   NU_COMPETENCIA / competência / ano ...     (AAAAMM, MM/AAAA ou AAAA)
#   cobertura: preferência pela ESF (PC_COBERTURA_SF, "Cobertura ESF"...);
#              na falta, cobertura de APS/AB (PC_COBERTURA_AB, "Cobertura APS"...)
# Saída: dados/processados/aps_mun.rds com a média anual e a exposição do estudo:
#   aps     = cobertura média nos anos APS_ANOS (anteriores à ressurgência)
#   cat_aps = < 50%, 50–79,9%, ≥ 80%   (referência: ≥ 80%)
# ==============================================================================
source("00_config.R")

DIR_APS <- file.path(BRUTOS, "aps")
arqs <- list.files(DIR_APS, pattern = "\\.(csv|xlsx|xls|rds)$", full.names = TRUE, ignore.case = TRUE)
if (!length(arqs)) stop("Nenhum arquivo de cobertura da APS em ", DIR_APS, call. = FALSE)

norm <- function(x) tolower(iconv(x, to = "ASCII//TRANSLIT"))
num  <- function(x) suppressWarnings(as.numeric(gsub(",", ".", gsub("[%\\s]", "", as.character(x), perl = TRUE))))

le_um <- function(f) {
  ext <- tolower(tools::file_ext(f))
  if (ext == "rds") return(readRDS(f))
  if (ext == "csv") {
    l1 <- readLines(f, n = 1, warn = FALSE, encoding = "latin1")
    sep <- if (lengths(regmatches(l1, gregexpr(";", l1))) > lengths(regmatches(l1, gregexpr(",", l1)))) ";" else ","
    return(read.csv(f, sep = sep, check.names = FALSE, colClasses = "character", fileEncoding = "latin1"))
  }
  # planilhas do e-Gestor trazem linhas de título antes do cabeçalho: procura a linha com "IBGE"
  bruto <- read_excel(f, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  lin <- which(apply(bruto, 1, function(r) any(grepl("ibge|co_munic|cod.*munic", norm(r)))))[1]
  if (is.na(lin)) lin <- 1
  d <- bruto[-seq_len(lin), , drop = FALSE]
  names(d) <- make.unique(as.character(unlist(bruto[lin, ])))
  as.data.frame(d, check.names = FALSE)
}

harmoniza <- function(d, f) {
  nm <- norm(names(d))
  pega <- function(pads) { for (p in pads) { k <- which(grepl(p, nm, perl = TRUE)); if (length(k)) return(k[1]) }; NA }
  c_mun <- pega(c("^code_muni$", "^code$", "^cod_?mun", "ibge", "co_munic", "cod.*munic"))
  c_per <- pega(c("^ano$", "compet", "nu_comp", "periodo", "^mes"))
  c_cob <- pega(c("^cobertura$", "cobertura_esf_harmonizada", "pc_cobertura_sf", "cobertura.*(esf|sf\\b|saude da familia)", "(esf|saude da familia).*cobertura",
                  "pc_cobertura_ab", "cobertura.*(aps|ab\\b|atencao (primaria|basica))", "cobertura"))
  if (anyNA(c(c_mun, c_per, c_cob)))
    stop("Não reconheci as colunas de ", basename(f), ": ", paste(names(d), collapse = " | "), call. = FALSE)
  msg("APS:", basename(f), "| município =", names(d)[c_mun], "| período =", names(d)[c_per],
      "| cobertura =", names(d)[c_cob])
  per <- as.character(d[[c_per]])
  ano <- suppressWarnings(as.integer(str_extract(per, "(19|20)\\d{2}")))
  tibble(code_muni = substr(str_extract(as.character(d[[c_mun]]), "\\d{6,7}"), 1, 6),
         ano = ano, cobertura = num(d[[c_cob]]), fonte = basename(f),
         tipo = if (grepl("sf|esf|familia", nm[c_cob])) "ESF" else "APS")
}

aps_long <- map_dfr(arqs, function(f) harmoniza(le_um(f), f)) |>
  filter(!is.na(code_muni), !is.na(ano), !is.na(cobertura)) |>
  mutate(cobertura = if (max(cobertura) <= 1.5) 100 * cobertura else cobertura,   # proporção -> %
         cobertura = pmin(cobertura, 100))

aps_ano <- aps_long |> group_by(code_muni, ano, tipo) |>
  summarise(cobertura = mean(cobertura), .groups = "drop")
# ESF (método histórico, até 2020) e APS (a partir de 2021) não são comparáveis: usa um só indicador,
# com preferência pela ESF quando ela cobre algum dos anos APS_ANOS
TIPO_APS <- if (any(aps_ano$tipo == "ESF" & aps_ano$ano %in% APS_ANOS)) "ESF" else "APS"
aps_ano <- aps_ano |> filter(tipo == TIPO_APS)
anos_ok <- intersect(APS_ANOS, unique(aps_ano$ano))
saveRDS(aps_ano, file.path(PROC, "aps_mun_ano.rds"))
if (!length(anos_ok)) stop("Os arquivos da APS não cobrem os anos ", paste(range(APS_ANOS), collapse = "–"), call. = FALSE)
aps_mun <- aps_ano |> filter(ano %in% anos_ok) |>
  group_by(code_muni) |> summarise(aps = mean(cobertura), n_anos_aps = n(), .groups = "drop") |>
  mutate(cat_aps = cut(aps, c(-Inf, 50, 80, Inf), right = FALSE, labels = c("< 50%", "50–79,9%", "≥ 80%")),
         cat_aps = relevel(cat_aps, ref = "≥ 80%"))
saveRDS(aps_mun, file.path(PROC, "aps_mun.rds"))

resumo <- aps_mun |> summarise(n = n(), anos = paste(range(anos_ok), collapse = "–"),
                               tipo = TIPO_APS,
                               mediana = median(aps), q1 = quantile(aps, .25), q3 = quantile(aps, .75),
                               pct_lt50 = 100 * mean(cat_aps == "< 50%"),
                               pct_50_79 = 100 * mean(cat_aps == "50–79,9%"),
                               pct_ge80 = 100 * mean(cat_aps == "≥ 80%"))
write.csv(resumo, file.path(SAI, "aps_resumo.csv"), row.names = FALSE, fileEncoding = "UTF-8")
msg("APS:", resumo$n, "municípios; cobertura mediana", round(resumo$mediana, 1), "% em", resumo$anos)
