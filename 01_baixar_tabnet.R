# ==============================================================================
# 01_baixar_tabnet.R — nascidos vivos (SINASC) e óbitos (SIM) via pacote datasus
#   * Nascidos vivos por município de residência e mês de nascimento, 2005–2024
#   * Óbitos infantis por UF de residência, ano e faixa etária (neonatal, pós-neonatal)
#   * Óbitos de 1 a 4 anos por UF de residência e ano
# Consultas ficam em cache (dados/tabnet); rodar de novo só baixa o que falta.
# As opções publicadas pelo TabNet são gravadas em dados/tabnet/opcoes_*.txt.
# ==============================================================================
source("00_config.R")
library(datasus)

# espera o TabNet responder (até ~15 min) antes de cada consulta
tabnet_no_ar <- function() {
  ok <- tryCatch({
    h <- curl::new_handle(nobody = TRUE, connecttimeout = 15, timeout = 30)
    curl::curl_fetch_memory("https://tabnet.datasus.gov.br/", handle = h)$status_code < 500
  }, error = function(e) FALSE)
  isTRUE(ok)
}
espera_tabnet <- function(max_min = 30) {
  t0 <- Sys.time()
  while (!tabnet_no_ar()) {
    if (difftime(Sys.time(), t0, units = "mins") > max_min)
      stop("O TabNet (tabnet.datasus.gov.br) não respondeu por ", max_min, " minutos. ",
           "Rode source('rodar_tudo.R') de novo mais tarde: o que já foi baixado está salvo em ",
           TAB, " e não será baixado outra vez.", call. = FALSE)
    msg("  TabNet fora do ar; nova verificação em 60 s"); Sys.sleep(60)
  }
}

# ritmo das consultas: o TabNet passa a recusar conexões após muitas consultas seguidas
PAUSA_ENTRE <- 20      # segundos de pausa após cada consulta bem-sucedida
tenta <- function(f, n = 6) {
  for (k in seq_len(n)) {
    espera_tabnet()
    r <- tryCatch(f(), error = function(e) e)
    if (!inherits(r, "error")) { Sys.sleep(PAUSA_ENTRE); return(r) }
    espera <- min(60 * 2^(k - 1), 600)          # 1, 2, 4, 8, 10, 10 min
    msg("  tentativa", k, "falhou:", conditionMessage(r), "| nova tentativa em", espera / 60, "min")
    Sys.sleep(espera)
  }
  stop(r)
}

# baixa uma peça e salva em cache; se falhar, registra como pendente e segue
PENDENTES <- character(0)
peca <- function(arquivo, rotulo, f, n = 6) {
  if (file.exists(arquivo)) return(readRDS(arquivo))
  msg("Baixando", rotulo)
  y <- tryCatch(as.data.frame(tenta(f, n = n), check.names = FALSE), error = function(e) NULL)
  if (is.null(y)) { msg("  NÃO baixado (fica pendente):", rotulo); PENDENTES <<- c(PENDENTES, rotulo); return(NULL) }
  saveRDS(y, arquivo); y
}

opcoes <- function(sistema, conjunto = NULL, abrangencia = NULL) {
  f <- file.path(TAB, paste0("opcoes_", sistema, "_", conjunto %||% "padrao", "_", abrangencia %||% "mun", ".rds"))
  if (file.exists(f)) return(readRDS(f))
  o <- tenta(function() datasus::datasus_opcoes(sistema, conjunto = conjunto, abrangencia = abrangencia))
  saveRDS(o, f)
  sink(sub("\\.rds$", ".txt", f)); print(o); for (nm in names(o)) { cat("\n==", nm, "==\n"); print(o[[nm]]) }; sink()
  o
}
`%||%` <- function(a, b) if (is.null(a)) b else a

# procura um rótulo de opção (linha/coluna) por expressão regular, em qualquer coluna texto
acha <- function(df, padrao) {          # padrao: um ou mais regex, em ordem de prioridade
  df <- as.data.frame(df)
  for (pd in padrao) for (cl in names(df)) {
    v <- as.character(df[[cl]])
    h <- v[grepl(pd, v, ignore.case = TRUE, perl = TRUE)]
    if (length(h)) return(h[1])
  }
  stop("Opção não encontrada para '", paste(padrao, collapse = "' / '"), "'. Opções:\n",
       paste(utils::capture.output(print(df)), collapse = "\n"))
}

# converte a tabela do TabNet em formato longo: rotulo | coluna | valor
tabnet_longo <- function(x) {
  x <- as.data.frame(x, check.names = FALSE)
  names(x)[1] <- "rotulo"
  x$rotulo <- as.character(x$rotulo)
  x <- x[!grepl("^\\s*total\\s*$", x$rotulo, ignore.case = TRUE), , drop = FALSE]
  vals <- setdiff(names(x), "rotulo")
  vals <- vals[!grepl("^\\s*total\\s*$", vals, ignore.case = TRUE)]
  x |> select(rotulo, all_of(vals)) |>
    mutate(across(all_of(vals), ~ suppressWarnings(as.numeric(gsub("[^0-9]", "", as.character(.x)))))) |>
    pivot_longer(all_of(vals), names_to = "coluna", values_to = "valor") |>
    mutate(valor = coalesce(valor, 0))
}

MESES <- c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez")
mes_num <- function(x) {
  x0 <- tolower(iconv(trimws(x), to = "ASCII//TRANSLIT"))
  m <- match(substr(x0, 1, 3), MESES)
  ifelse(is.na(m), suppressWarnings(as.integer(str_extract(x0, "\\d{1,2}"))), m)
}

NOME_UF <- c("Rondonia"="11","Acre"="12","Amazonas"="13","Roraima"="14","Para"="15","Amapa"="16",
             "Tocantins"="17","Maranhao"="21","Piaui"="22","Ceara"="23","Rio Grande do Norte"="24",
             "Paraiba"="25","Pernambuco"="26","Alagoas"="27","Sergipe"="28","Bahia"="29",
             "Minas Gerais"="31","Espirito Santo"="32","Rio de Janeiro"="33","Sao Paulo"="35",
             "Parana"="41","Santa Catarina"="42","Rio Grande do Sul"="43","Mato Grosso do Sul"="50",
             "Mato Grosso"="51","Goias"="52","Distrito Federal"="53")
uf_cod <- function(rotulo) {
  cod <- str_extract(rotulo, "^\\s*\\d{2}(?!\\d)")
  nm  <- trimws(gsub("^[\\s.]*\\d*\\s*", "", iconv(enc2utf8(rotulo), "UTF-8", "ASCII//TRANSLIT"), perl = TRUE))   # ".. Rondônia"
  ifelse(!is.na(cod), trimws(cod), unname(NOME_UF[nm]))
}

# ------------------------------------------------------------------------------
# 1) Nascidos vivos por município e mês
#    Tenta o ano inteiro; se não vier, baixa UF por UF. Cada peça baixada fica
#    salva em dados/tabnet e nunca é pedida de novo; o que falhar fica pendente.
# ------------------------------------------------------------------------------
op_nv  <- opcoes("sinasc", abrangencia = "municipio")
lin_mun <- acha(op_nv$linha, "^Munic[ií]pio$|^Munic")
col_mes <- acha(op_nv$coluna, "^M[eê]s")
msg("SINASC: linha =", lin_mun, "| coluna =", col_mes)

baixa_nv <- function(a) {
  f <- file.path(TAB, sprintf("nv_mun_mes_%d.rds", a))
  if (file.exists(f)) return(readRDS(f))
  arq_uf <- file.path(TAB, sprintf("nv_mun_mes_%d_%s.rds", a, unlist(SIGLA_UF)))
  if (!any(file.exists(arq_uf))) {                  # nada por UF ainda: tenta o ano inteiro
    x <- peca(f, paste("nascidos vivos", a, "(Brasil)"),
              function() datasus::sinasc(linha = lin_mun, coluna = col_mes, periodo = a), n = 3)
    if (!is.null(x) && nrow(x) >= 5000) return(x)
    if (!is.null(x)) unlink(f)
    PENDENTES <<- setdiff(PENDENTES, paste("nascidos vivos", a, "(Brasil)"))
  }
  partes <- map(names(SIGLA_UF), function(u) {
    peca(file.path(TAB, sprintf("nv_mun_mes_%d_%s.rds", a, SIGLA_UF[[u]])),
         paste("nascidos vivos", a, SIGLA_UF[[u]]),
         function() datasus::sinasc(uf = SIGLA_UF[[u]], linha = lin_mun, coluna = col_mes, periodo = a))
  })
  if (any(map_lgl(partes, is.null))) return(NULL)   # ano incompleto: fica para a próxima rodada
  x <- bind_rows(partes); saveRDS(x, f); x
}
nv_bruto <- map(ANOS_NASC, baixa_nv); names(nv_bruto) <- ANOS_NASC

# ------------------------------------------------------------------------------
# 2) Óbitos infantis por UF, ano e faixa etária
# ------------------------------------------------------------------------------
op_inf <- opcoes("sim", "mortalidade_infantil", "uf")
lin_uf <- acha(op_inf$linha, "Unidade da Federa")
col_fx <- acha(op_inf$coluna, "Faixa Et[aá]ria 1|Faixa Et[aá]ria$|Faixa Et")
msg("SIM infantil: linha =", lin_uf, "| coluna =", col_fx)
inf_bruto <- map(ANOS_NASC, function(a)
  peca(file.path(TAB, sprintf("obitos_inf_uf_%d.rds", a)), paste("óbitos infantis", a),
       function() datasus::sim("mortalidade_infantil", abrangencia = "uf",
                               linha = lin_uf, coluna = col_fx, periodo = a)))
names(inf_bruto) <- ANOS_NASC

# ------------------------------------------------------------------------------
# 3) Óbitos de 1 a 4 anos por UF e ano
# ------------------------------------------------------------------------------
op_ob  <- opcoes("sim", "obitos", "uf")
lin_uf2 <- acha(op_ob$linha, "Unidade da Federa")
col_fx2 <- acha(op_ob$coluna, c("^\\s*Faixa Et[aá]ria\\s*$", "^\\s*Faixa Et[aá]ria 1\\s*$", "Faixa Et[aá]ria OPS", "Faixa Et"))
msg("SIM óbitos: linha =", lin_uf2, "| coluna =", col_fx2)
d14_bruto <- map(ANOS_NASC, function(a)
  peca(file.path(TAB, sprintf("obitos_uf_fx_%d.rds", a)), paste("óbitos 1-4 anos", a),
       function() datasus::sim("obitos", abrangencia = "uf",
                               linha = lin_uf2, coluna = col_fx2, periodo = a)))
names(d14_bruto) <- ANOS_NASC

# ------------------------------------------------------------------------------
# 4) Pendências: se faltou algo, salva a lista e para aqui (o resto depende disso)
# ------------------------------------------------------------------------------
arq_pend <- file.path(TAB, "pendentes.txt")
if (length(PENDENTES)) {
  writeLines(PENDENTES, arq_pend)
  stop("\n", length(PENDENTES), " consulta(s) não baixada(s) nesta rodada (lista em ", arq_pend, "):\n  ",
       paste(PENDENTES, collapse = "\n  "),
       "\nTudo o que foi baixado está salvo. Rode source('rodar_tudo.R') de novo para buscar só o que falta.",
       call. = FALSE)
}
if (file.exists(arq_pend)) unlink(arq_pend)

# ------------------------------------------------------------------------------
# 5) Montagem dos arquivos processados
# ------------------------------------------------------------------------------
nv <- imap_dfr(nv_bruto, function(x, a) {
  tabnet_longo(x) |>
    mutate(code_muni = str_extract(rotulo, "^\\d{6}"), ano = as.integer(a), mes = mes_num(coluna)) |>
    filter(!is.na(code_muni), !is.na(mes)) |>
    group_by(code_muni, ano, mes) |> summarise(nv = sum(valor), .groups = "drop")
})
stopifnot(all(table(nv$ano) > 50000))   # ~5.570 municípios x 12 meses
saveRDS(nv, file.path(PROC, "nascidos_mun_mes.rds"))
msg("Nascidos vivos:", format(sum(nv$nv), big.mark = ".", decimal.mark = ","), "em", length(ANOS_NASC), "anos")

inf <- imap_dfr(inf_bruto, function(x, a)
  tabnet_longo(x) |> mutate(uf = uf_cod(rotulo), ano = as.integer(a)) |> filter(!is.na(uf)))
inf_uf <- inf |>
  mutate(grupo = case_when(
    grepl("0 a 6|7 a 27|neonat|^0 a 27", coluna, ignore.case = TRUE) &
      !grepl("p[oó]s", coluna, ignore.case = TRUE) ~ "neo",
    grepl("28|p[oó]s", coluna, ignore.case = TRUE) ~ "pn",
    TRUE ~ "outro")) |>
  group_by(uf, ano) |>
  summarise(d_neo = sum(valor[grupo == "neo"]), d_pn = sum(valor[grupo == "pn"]),
            d_inf = sum(valor), .groups = "drop")
if (nrow(inf_uf) != 27 * length(ANOS_NASC))
  stop("Óbitos infantis: esperadas 27 UFs x ", length(ANOS_NASC), " anos, encontradas ", nrow(inf_uf), " linhas", call. = FALSE)
if (any(inf_uf$d_neo == 0)) stop("Não identifiquei as colunas neonatais: veja ", TAB, "/opcoes_sim_mortalidade_infantil_uf.txt")

# 1 a 4 anos: coluna agregada ("1 a 4 anos") ou soma das idades simples ("1 ano" ... "4 anos")
d14_longo <- imap_dfr(d14_bruto, function(x, a)
  tabnet_longo(x) |> mutate(uf = uf_cod(rotulo), ano = as.integer(a)) |> filter(!is.na(uf)))
rot_fx <- unique(d14_longo$coluna)
sel_14 <- rot_fx[grepl("^\\s*0?1\\s*a\\s*0?4\\b", rot_fx, perl = TRUE)]
if (!length(sel_14)) sel_14 <- rot_fx[grepl("^\\s*0?[1-4]\\s*anos?\\s*$", rot_fx, perl = TRUE)]
if (!length(sel_14) || (length(sel_14) > 1 && length(sel_14) != 4))
  stop("Não identifiquei as idades de 1 a 4 anos na coluna '", col_fx2, "'. Categorias recebidas:\n  ",
       paste(rot_fx, collapse = " | "), call. = FALSE)
msg("Óbitos 1–4 anos a partir de:", paste(sel_14, collapse = " + "))
d14 <- d14_longo |> filter(coluna %in% sel_14) |>
  group_by(uf, ano) |> summarise(d_14 = sum(valor), .groups = "drop")

obitos <- inf_uf |> left_join(d14, by = c("uf", "ano"))
saveRDS(obitos, file.path(PROC, "obitos_uf_ano.rds"))
msg("Óbitos infantis:", format(sum(obitos$d_inf), big.mark = ".", decimal.mark = ","),
    "| 1–4 anos:", format(sum(obitos$d_14, na.rm = TRUE), big.mark = ".", decimal.mark = ","))
