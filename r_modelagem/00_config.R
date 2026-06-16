# ============================================================
# Sistema de Projeções Demográficas e Pressão Assistencial
# SES/MT — Arquitetura híbrida R + Python/Streamlit
# Script 00 — Configurações gerais
# ============================================================

options(stringsAsFactors = FALSE)

PACOTES <- c(
  "readxl", "dplyr", "tidyr", "stringr", "janitor",
  "lubridate", "readr", "purrr", "tibble", "stringi"
)

instalar_e_carregar <- function(pacotes) {
  faltantes <- pacotes[!pacotes %in% rownames(installed.packages())]
  if (length(faltantes) > 0) {
    install.packages(faltantes, repos = "https://cloud.r-project.org")
  }
  invisible(lapply(pacotes, library, character.only = TRUE))
}

instalar_e_carregar(PACOTES)

# Detecta a raiz do projeto considerando execução via:
# Rscript r_modelagem/99_pipeline_completo.R
arquivo_atual <- tryCatch(normalizePath(sys.frame(1)$ofile), error = function(e) NA_character_)
if (!is.na(arquivo_atual) && file.exists(arquivo_atual)) {
  PROJECT_ROOT <- normalizePath(file.path(dirname(arquivo_atual), ".."), winslash = "/", mustWork = FALSE)
} else {
  PROJECT_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
}

PATH_DATA <- file.path(PROJECT_ROOT, "data")
PATH_RAW <- file.path(PATH_DATA, "raw")
PATH_PROCESSED <- file.path(PATH_DATA, "processed")

DIRS_RAW <- list(
  ibge_projecao_uf = file.path(PATH_RAW, "ibge_projecao_uf"),
  ibge_estimativas_municipais = file.path(PATH_RAW, "ibge_estimativas_municipais"),
  censo_2010_2022 = file.path(PATH_RAW, "censo_2010_2022"),
  regionalizacao = file.path(PATH_RAW, "regionalizacao"),
  hospitalar = file.path(PATH_RAW, "hospitalar"),
  atendimentos = file.path(PATH_RAW, "atendimentos")
)

ANOS_PROJECAO <- 2026:2041
ANOS_SERIE_MUNICIPAL <- 2019:2026
ANOS_CHAVE <- c(2026, 2028, 2035, 2041)
CENARIOS <- c("conservador", "provavel", "acelerado")
FATOR_CENARIO <- c(conservador = 0.75, provavel = 1.00, acelerado = 1.35)
UF_ANALISE <- "Mato Grosso"
SIGLA_UF_ANALISE <- "MT"

criar_pastas <- function() {
  dir.create(PATH_DATA, showWarnings = FALSE, recursive = TRUE)
  dir.create(PATH_RAW, showWarnings = FALSE, recursive = TRUE)
  dir.create(PATH_PROCESSED, showWarnings = FALSE, recursive = TRUE)
  purrr::walk(DIRS_RAW, ~dir.create(.x, showWarnings = FALSE, recursive = TRUE))
}

criar_pastas()

normalizar_texto <- function(x) {
  x |>
    as.character() |>
    stringr::str_squish() |>
    stringr::str_to_upper(locale = "pt_BR") |>
    stringi::stri_trans_general("Latin-ASCII")
}

minmax <- function(x) {
  x <- as.numeric(x)
  if (all(is.na(x)) || diff(range(x, na.rm = TRUE)) == 0) {
    return(rep(50, length(x)))
  }
  100 * (x - min(x, na.rm = TRUE)) / diff(range(x, na.rm = TRUE))
}

classificar_crescimento <- function(x) {
  dplyr::case_when(
    is.na(x) ~ "Sem informação",
    x >= 45 ~ "Acelerado",
    x >= 25 ~ "Alto",
    x >= 10 ~ "Moderado",
    TRUE ~ "Baixo"
  )
}

classificar_pressao <- function(x) {
  dplyr::case_when(
    is.na(x) ~ "Sem informação",
    x >= 75 ~ "Crítico",
    x >= 55 ~ "Alto",
    x >= 35 ~ "Moderado",
    TRUE ~ "Baixo"
  )
}

salvar_csv <- function(df, nome_arquivo) {
  caminho <- file.path(PATH_PROCESSED, nome_arquivo)
  readr::write_csv(df, caminho, na = "")
  message("Arquivo gerado: ", caminho)
  invisible(caminho)
}

ler_csv_processado <- function(nome_arquivo) {
  readr::read_csv(file.path(PATH_PROCESSED, nome_arquivo), show_col_types = FALSE)
}

# Municípios de demonstração. Substituir por base oficial completa com 142 municípios.
municipios_demo <- tibble::tribble(
  ~codigo_ibge, ~municipio, ~regiao_saude, ~macrorregiao, ~polo_regional, ~fator_economico, ~pop_2026_base, ~taxa_anual_demo,
  5103403, "Cuiabá", "Baixada Cuiabana", "Centro-Norte", "Cuiabá", "capital/região metropolitana", 682000, 0.013,
  5108402, "Várzea Grande", "Baixada Cuiabana", "Centro-Norte", "Cuiabá", "capital/região metropolitana", 320000, 0.016,
  5107602, "Rondonópolis", "Sul Mato-Grossense", "Sul", "Rondonópolis", "logística", 260000, 0.020,
  5107909, "Sinop", "Teles Pires", "Norte", "Sinop", "agro", 230000, 0.034,
  5107925, "Sorriso", "Teles Pires", "Norte", "Sinop", "agro", 125000, 0.040,
  5105259, "Lucas do Rio Verde", "Teles Pires", "Norte", "Sinop", "agro", 90000, 0.045,
  5107040, "Primavera do Leste", "Sul Mato-Grossense", "Sul", "Rondonópolis", "agro", 98000, 0.035,
  5107958, "Tangará da Serra", "Médio Norte", "Centro-Norte", "Tangará da Serra", "serviços regionais", 112000, 0.017,
  5102504, "Cáceres", "Oeste Mato-Grossense", "Oeste", "Cáceres", "fronteira/serviços", 96000, 0.006,
  5101803, "Barra do Garças", "Garças Araguaia", "Leste", "Barra do Garças", "serviços regionais", 73000, 0.011,
  5100250, "Alta Floresta", "Norte Mato-Grossense", "Norte", "Alta Floresta", "mineração/agro", 59000, 0.012,
  5106224, "Nova Mutum", "Médio Norte", "Centro-Norte", "Tangará da Serra", "agro", 65000, 0.043,
  5102637, "Campo Novo do Parecis", "Médio Norte", "Centro-Norte", "Tangará da Serra", "agro", 43000, 0.031,
  5107065, "Querência", "Araguaia Xingu", "Leste", "Água Boa", "fronteira agrícola", 28000, 0.049,
  5103353, "Confresa", "Araguaia Xingu", "Leste", "Confresa", "fronteira agrícola", 36000, 0.028,
  5106752, "Pontes e Lacerda", "Oeste Mato-Grossense", "Oeste", "Cáceres", "mineração/fronteira", 48000, 0.010,
  5105150, "Juína", "Noroeste Mato-Grossense", "Noroeste", "Juína", "serviços regionais", 41000, 0.008,
  5100201, "Água Boa", "Araguaia Xingu", "Leste", "Água Boa", "agro", 34000, 0.027,
  5106422, "Peixoto de Azevedo", "Norte Mato-Grossense", "Norte", "Alta Floresta", "mineração", 35000, 0.012,
  5102678, "Campo Verde", "Sul Mato-Grossense", "Sul", "Rondonópolis", "agro", 52000, 0.033
)

message("Configuração carregada. Raiz do projeto: ", PROJECT_ROOT)
