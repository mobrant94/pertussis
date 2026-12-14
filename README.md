# Pertussis resurgence in children under five years in Brazil, 2024–2025

Código para reproduzir as análises, tabelas e figuras do estudo ecológico sobre a
ressurgência da coqueluche em menores de 5 anos no Brasil (julho de 2024 a dezembro de 2025),
sua associação com as coberturas vacinais municipais (DTP nas coortes em risco e dTpa em
gestantes) e o papel da Estratégia Saúde da Família (ESF). Série analisada: 2010–2025.

Todos os dados são públicos e sem identificação. Os arquivos de dados não fazem parte do
repositório (ver `dados_brutos/LEIA-ME.md`).

## Como reproduzir

Todos os scripts rodam a partir da pasta principal do projeto.

**1. Etapas em R (≥ 4.2).** Abra `rodar_tudo.R`, ajuste `DIR_PROJETO` para a pasta do projeto e
rode o script. Ele instala os pacotes que faltarem (`datasus`, `dplyr`, `tidyr`, `fixest`,
`read.dbc`, `MASS`, `ggplot2`, entre outros) e executa as etapas abaixo, na ordem.
O download do TabNet (etapa 01) pode levar horas; o que já foi baixado fica salvo em
`dados/tabnet/`. Para pular etapas já feitas: `Sys.setenv(PULAR_ETAPAS = "01,02,03")`.

**2. Raça/cor (R).** Rode `raca_cor/01_baixar_sinasc_raca.R`, `02_analise_raca_cor.R` e
`03_modelos_raca_cor.R`, nessa ordem (detalhes em `raca_cor/LEIA-ME.md`).

**3. Etapas em Python (≥ 3.10).** Instale os pacotes:

    pip install pandas numpy scipy statsmodels pyfixest pyreadr matplotlib pillow openpyxl datasus-dbc dbfread

e rode, a partir da pasta do projeto, os scripts de `analises_sinan/scripts/` (09a a 09d) e
depois os de `python/` (01 a 21), em ordem numérica.

## Estrutura

| Script | O que faz |
|---|---|
| `00_config.R` | Pacotes, pastas e funções comuns |
| `01_baixar_tabnet.R` | Nascidos vivos por município e mês (SINASC) e óbitos por UF, ano e faixa etária (SIM), via TabNet |
| `02_casos_sinan.R` | Notificações de coqueluche em menores de 5 anos (SINAN), confirmação e critério |
| `03_denominadores.R` | População mensal em risco por município e faixa etária (componentes de coorte); comparação com os Censos |
| `04_cobertura.R` | Coberturas municipais de DTP e dTpa (SI-PNI) |
| `04b_aps.R` | Cobertura municipal da ESF, 2017–2020 |
| `04c_exposicao_coortes.R` | Lacuna de cobertura de DTP nas coortes em risco, ponderada por nascidos vivos e pessoa-tempo; dTpa 2024 |
| `05_descritivo.R` | Taxas, razões de taxas e casos esperados por faixa, região, critério e mês |
| `06_modelos.R` | Poisson com efeitos fixos de município e região × período (fixest) |
| `06b_modelos_aps.R` | ESF como modificadora de efeito |
| `06c_analises_complementares.R` | ESF e coberturas vacinais; casos evitáveis |
| `06d_subdeteccao.R` | Cenários de menor detecção no Norte e no Nordeste |
| `07_figuras.R`, `07b_figuras_clinicas.R` | Figuras (fluxograma, curva epidêmica, decomposição do excesso e outras) |
| `raca_cor/` | Denominadores por raça/cor (microdados do SINASC), taxas e modelos por raça/cor |
| `analises_sinan/scripts/09a`–`09d` | Registros individuais: hospitalização, pneumonia e óbito segundo situação vacinal |
| `python/base.py` | Painel, períodos e funções dos modelos usados pelos scripts Python |
| `python/01`–`04` | Coberturas por município e ano, exposição por coortes, descrição das exposições e validação da população com os Censos |
| `python/05`–`06` | Incidência, razões de taxas (binomial negativa) vs 2016–2019 e vs 2014, por critério de confirmação |
| `python/07`–`11` | Modelos de vacinação (análise principal e secundárias), efeitos fixos estado × período, casos evitáveis, subdetecção e modificação de efeito pela ESF |
| `python/12`–`14` | Análises complementares do material suplementar: heterogeneidade regional, casos hospitalizados, diferença entre períodos e ESF |
| `python/15`–`16` | Modelos com registros individuais e gravidade |
| `python/17`–`18` | População e modelos por raça/cor |
| `python/19`–`21` | Dados e figuras do artigo (Figuras 1–4) e do material suplementar (1S–10S), em tons de cinza, JPEG 300 dpi |

Pastas criadas pelos scripts (fora do repositório): `dados/` (bases intermediárias),
`saidas/` (tabelas) e `figuras/`.

## Fontes de dados

SINAN, SINASC e SIM (DATASUS), SI-PNI, e-Gestor Atenção Básica e Censos Demográficos de 2010
e 2022 (IBGE). Os dados de 2025 são preliminares.
