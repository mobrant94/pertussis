# ==============================================================================
# rodar_tudo.R — executa o pipeline completo e gera o artigo em Word
# Uso: source("rodar_tudo.R") no RStudio ou Rscript rodar_tudo.R no terminal.
# O diretório de trabalho é definido abaixo; em outro computador, altere DIR_PROJETO.
# ==============================================================================
DIR_PROJETO <- "C:/caminho/para/artigo_coqueluche_2024"
if (dir.exists(DIR_PROJETO)) {
  setwd(DIR_PROJETO)
} else if (!file.exists("00_config.R")) {
  stop("Pasta do projeto não encontrada: ", DIR_PROJETO,
       "\nAjuste DIR_PROJETO no início de rodar_tudo.R.", call. = FALSE)
}
cat("Diretório de trabalho:", getwd(), "\n")
etapas <- c("01_baixar_tabnet.R", "02_casos_sinan.R", "03_denominadores.R", "04_cobertura.R", "04c_exposicao_coortes.R",
            "04b_aps.R", "05_descritivo.R", "06_modelos.R", "06b_modelos_aps.R", "06c_analises_complementares.R", "06d_subdeteccao.R",
            "07_figuras.R", "07b_figuras_clinicas.R")
# APS: etapas 04b e 06b só rodam se houver arquivo de cobertura da APS em dados_brutos/aps/
TEM_APS <- length(list.files(file.path("dados_brutos", "aps"), pattern = "\\.(csv|xlsx|xls|rds)$", ignore.case = TRUE)) > 0
if (!TEM_APS) { cat("-- sem dados de APS em dados_brutos/aps/: análise de modificação pela APS será omitida\n")
  etapas <- setdiff(etapas, c("04b_aps.R", "06b_modelos_aps.R"))
  unlink(file.path("saidas", "modelos_aps.csv")) }
pular <- strsplit(Sys.getenv("PULAR_ETAPAS", ""), ",")[[1]]   # ex.: PULAR_ETAPAS=01
RODADAS_DOWNLOAD <- 6     # rodadas do download; entre elas, pausa para o TabNet liberar
for (e in etapas) {
  if (sub("_.*", "", e) %in% pular | substr(e, 1, 2) %in% pular) { cat("-- pulando", e, "\n"); next }
  cat("\n=====", e, "=====\n")
  if (e != "01_baixar_tabnet.R") { local(source(e, encoding = "UTF-8", local = TRUE)); next }
  for (k in seq_len(RODADAS_DOWNLOAD)) {
    ok <- tryCatch({ local(source(e, encoding = "UTF-8", local = TRUE)); TRUE },
                   error = function(err) { cat("\n", conditionMessage(err), "\n"); FALSE })
    if (ok) break
    if (!file.exists(file.path("dados", "tabnet", "pendentes.txt")))   # erro que não é de download:
      stop("Etapa 01 interrompida por erro de processamento (não de conexão); ver mensagem acima.", call. = FALSE)
    if (k == RODADAS_DOWNLOAD) stop("Download incompleto após ", k, " rodadas; rode de novo mais tarde ",
                                     "(o que já foi baixado continua salvo).", call. = FALSE)
    cat(format(Sys.time(), "%H:%M:%S"), "| rodada", k, "incompleta; nova rodada em 15 min\n")
    Sys.sleep(15 * 60)
  }
}

# Etapas em Python (rodar a partir da pasta do projeto; ver README.md):
#   python analises_sinan/scripts/09a_preparar_sinan.py  ...  09d_relatorio.py
#   python python/01_coberturas_municipais.py  ...  21_figuras_suplementares.py
cat("\nEtapas em R concluídas. Rode em seguida os scripts Python (README.md).\n")
