# ==============================================================================
# 00_config.R — configuração comum
# Projeto: Coqueluche em menores de 5 anos no Brasil, 2010–2024 (artigo)
# Todos os scripts assumem que o diretório de trabalho é esta pasta
# (artigo_coqueluche_2024). Rode tudo com: source("rodar_tudo.R")
# ==============================================================================

options(stringsAsFactors = FALSE, timeout = 600, scipen = 999)

pacotes <- c("datasus", "dplyr", "tidyr", "stringr", "lubridate", "readxl", "purrr",
             "read.dbc", "MASS", "fixest", "ggplot2", "patchwork", "scales", "zoo",
             "rmarkdown", "knitr", "flextable", "officer")
faltam <- setdiff(pacotes, rownames(installed.packages()))
if (length(faltam)) tryCatch(install.packages(faltam, repos = "https://cloud.r-project.org"),
                              error = function(e) message("Não consegui instalar: ", paste(faltam, collapse = ", ")))

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(lubridate)
  library(readxl); library(purrr); library(ggplot2); library(patchwork); library(scales)
})
select <- dplyr::select; filter <- dplyr::filter

RAIZ   <- normalizePath(".", winslash = "/")
BRUTOS <- file.path(RAIZ, "dados_brutos")          # COQUBRxx.dbc, pni_completo.xlsx, pop10/22.xlsx
TAB    <- file.path(RAIZ, "dados", "tabnet")         # cache das consultas ao TabNet
PROC   <- file.path(RAIZ, "dados", "processados")
SAI    <- file.path(RAIZ, "saidas")
FIG    <- file.path(RAIZ, "figuras")
for (d in c(TAB, PROC, SAI, FIG)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

ANOS_CASOS <- 2010:2025        # 2025: dados preliminares (SINAN, SINASC, SIM)
ANOS_NASC  <- 2005:2025        # 1–4 anos em jan/2010 nasceram a partir de fev/2005
ANOS_REF   <- 2016:2019        # período de referência pré-pandemia
ANOS_ALVO  <- c(2024, 2025)    # anos comparados com a referência (2024: principal; 2025: preliminar)
APS_ANOS   <- 2017:2020        # cobertura média da ESF (método clássico do e-Gestor, antes da mudança de 2021)
FAIXAS     <- c("lt_6m", "6_11m", "1_4a")
ROT_FAIXA  <- c(lt_6m = "< 6 meses", `6_11m` = "6–11 meses", `1_4a` = "1–4 anos")

regiao_de <- function(code) {
  uf <- as.integer(substr(code, 1, 2))
  dplyr::case_when(uf %/% 10 == 1 ~ "Norte", uf %/% 10 == 2 ~ "Nordeste",
                   uf %/% 10 == 3 ~ "Sudeste", uf %/% 10 == 4 ~ "Sul",
                   uf %/% 10 == 5 ~ "Centro-Oeste")
}
SIGLA_UF <- c(`11`="RO",`12`="AC",`13`="AM",`14`="RR",`15`="PA",`16`="AP",`17`="TO",
              `21`="MA",`22`="PI",`23`="CE",`24`="RN",`25`="PB",`26`="PE",`27`="AL",`28`="SE",`29`="BA",
              `31`="MG",`32`="ES",`33`="RJ",`35`="SP",`41`="PR",`42`="SC",`43`="RS",
              `50`="MS",`51`="MT",`52`="GO",`53`="DF")

tema <- theme_classic(base_size = 10) +
  theme(strip.background = element_blank(), strip.text = element_text(face = "bold"),
        legend.position = "bottom", plot.title = element_text(face = "bold", size = 10))
salva_fig <- function(p, nome, w, h) {
  ggsave(file.path(FIG, paste0(nome, ".png")), p, width = w, height = h, dpi = 400, bg = "white")
  ggsave(file.path(FIG, paste0(nome, ".tiff")), p, width = w, height = h, dpi = 400,
         compression = "lzw", bg = "white")
}
msg <- function(...) cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")
