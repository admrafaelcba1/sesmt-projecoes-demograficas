# ============================================================
# Script 09 — Tratamento das bases do Estudo de Vazios Assistenciais
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
# Patch v34
#
# Correção v34:
# - Impede que linhas/colunas internas das planilhas sejam interpretadas
#   como regiões de saúde.
# - Usa como lista válida apenas os 142 municípios e as 16 regiões da
#   regionalização oficial carregada no sistema.
# - Separa corretamente linhas municipais e linhas regionais.
# - Descarta linhas de totais, capítulos CID, procedimentos e textos que
#   não correspondam a município ou região oficial.
# ============================================================

source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")
if (file.exists(file.path("r_modelagem", "01_padronizar_territorio.R"))) {
  source(file.path("r_modelagem", "01_padronizar_territorio.R"), encoding = "UTF-8")
}

DIR_ESTUDO_VAZIOS <- file.path(PATH_RAW, "estudo_vazios")
dir.create(DIR_ESTUDO_VAZIOS, showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------
# Funções auxiliares
# ------------------------------------------------------------
if (!exists("normalizar_texto")) {
  normalizar_texto <- function(x) {
    x |>
      as.character() |>
      stringr::str_squish() |>
      stringr::str_to_upper(locale = "pt_BR") |>
      stringi::stri_trans_general("Latin-ASCII")
  }
}

para_numero_vazio <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "\\u00a0", " ")
  x <- stringr::str_squish(x)
  x <- stringr::str_replace_all(x, "^-+$", "")
  x <- stringr::str_replace_all(x, "[^0-9,.-]", "")
  tem_virgula <- grepl(",", x, fixed = TRUE)
  x[tem_virgula] <- gsub(",", ".", gsub("\\.", "", x[tem_virgula]))
  x[x == ""] <- NA_character_
  suppressWarnings(as.numeric(x))
}

limpar_nome_territorio <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "\\u00a0", " ")
  x <- stringr::str_replace_all(x, "^[[:space:]]*\\.+", "")
  x <- stringr::str_replace(x, "^[[:space:]]*[0-9]{4,7}[[:space:]]+", "")
  x <- stringr::str_replace(x, "_[A-ZÁÉÍÓÚÂÊÔÃÕÇ\\- ]+$", "")
  x <- stringr::str_squish(x)
  stringr::str_to_title(x, locale = "pt_BR")
}

nome_seguro <- function(x) {
  x <- as.character(x)
  x[is.na(x) | x == ""] <- "campo"
  x <- paste(x, collapse = "_")
  x <- stringr::str_replace_all(x, "\\u00a0", " ")
  x <- stringr::str_squish(x)
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- stringr::str_to_lower(x)
  x <- stringr::str_replace_all(x, "[^a-z0-9]+", "_")
  x <- stringr::str_replace_all(x, "^_|_$", "")
  ifelse(x == "", "campo", x)
}

minmax_vazio <- function(x) {
  x <- as.numeric(x)
  if (length(x) == 0 || all(is.na(x))) return(rep(NA_real_, length(x)))
  r <- range(x, na.rm = TRUE)
  if (!is.finite(r[1]) || !is.finite(r[2]) || r[1] == r[2]) return(rep(50, length(x)))
  100 * (x - r[1]) / (r[2] - r[1])
}

carregar_regionalizacao_estudo <- function() {
  caminhos <- c(
    file.path(PATH_RAW, "regionalizacao", "regionalizacao_mt.csv"),
    file.path(PATH_RAW, "regionalizacao", "regionalizacao_mt_template.csv")
  )
  caminho <- caminhos[file.exists(caminhos)][1]

  if (is.na(caminho) || !file.exists(caminho)) {
    serie <- file.path(PATH_PROCESSED, "serie_municipal_populacao_2019_2026.csv")
    if (file.exists(serie)) {
      out <- readr::read_csv(serie, show_col_types = FALSE) |>
        dplyr::select(dplyr::any_of(c("codigo_ibge", "municipio", "regiao_saude", "macrorregiao", "polo_regional", "fator_economico"))) |>
        dplyr::distinct()
      out$municipio_norm <- normalizar_texto(out$municipio)
      out$regiao_saude_norm <- normalizar_texto(out$regiao_saude)
      return(out)
    }
    return(tibble::tibble())
  }

  reg <- readr::read_csv(caminho, show_col_types = FALSE)
  names(reg) <- janitor::make_clean_names(names(reg))
  if (!"codigo_ibge" %in% names(reg) && "cod_ibge" %in% names(reg)) reg$codigo_ibge <- reg$cod_ibge
  if (!"municipio" %in% names(reg) && "nome_municipio" %in% names(reg)) reg$municipio <- reg$nome_municipio
  if (!"regiao_saude" %in% names(reg)) reg$regiao_saude <- NA_character_
  if (!"macrorregiao" %in% names(reg)) reg$macrorregiao <- NA_character_
  if (!"polo_regional" %in% names(reg)) reg$polo_regional <- NA_character_
  if (!"fator_economico" %in% names(reg)) reg$fator_economico <- NA_character_

  reg |>
    dplyr::mutate(
      codigo_ibge = as.character(codigo_ibge),
      codigo_ibge = dplyr::if_else(codigo_ibge == "5100025", "5101837", codigo_ibge),
      municipio = dplyr::if_else(codigo_ibge == "5101837", "Boa Esperança do Norte", as.character(municipio)),
      municipio_norm = normalizar_texto(municipio),
      regiao_saude = as.character(regiao_saude),
      macrorregiao = as.character(macrorregiao),
      regiao_saude_norm = normalizar_texto(regiao_saude)
    ) |>
    dplyr::distinct(codigo_ibge, .keep_all = TRUE)
}

montar_regioes_referencia <- function(regionalizacao) {
  if (nrow(regionalizacao) == 0) return(tibble::tibble())
  regionalizacao |>
    dplyr::filter(!is.na(regiao_saude), regiao_saude != "", !is.na(regiao_saude_norm), regiao_saude_norm != "") |>
    dplyr::group_by(regiao_saude_norm) |>
    dplyr::summarise(
      regiao_saude_oficial = dplyr::first(regiao_saude),
      macrorregiao_oficial = dplyr::first(stats::na.omit(macrorregiao)),
      municipios_regiao = dplyr::n_distinct(codigo_ibge),
      .groups = "drop"
    ) |>
    dplyr::filter(!is.na(regiao_saude_oficial), regiao_saude_oficial != "")
}

classificar_linha_estudo <- function(territorio_raw, territorio_norm, municipios_norm, regioes_norm) {
  raw <- as.character(territorio_raw)
  dot <- grepl("^[[:space:]]*\\.+", raw)
  eh_municipio_por_nome <- territorio_norm %in% municipios_norm
  eh_regiao_por_nome <- territorio_norm %in% regioes_norm
  dplyr::case_when(
    dot | eh_municipio_por_nome ~ "municipal",
    eh_regiao_por_nome ~ "regional",
    TRUE ~ "ignorar"
  )
}

identificar_dimensao <- function(arquivo) {
  arq <- normalizar_texto(basename(arquivo))
  dplyr::case_when(
    stringr::str_detect(arq, "EPIDEMIO") ~ "epidemiologica",
    stringr::str_detect(arq, "ESTRUTURA") ~ "estrutural",
    stringr::str_detect(arq, "OPERACIONAL|0PERACIONAL|PRODUCAO|PRODUCAO") ~ "operacional",
    TRUE ~ "nao_classificada"
  )
}

identificar_nivel_arquivo <- function(arquivo) {
  arq <- normalizar_texto(basename(arquivo))
  dplyr::case_when(
    stringr::str_detect(arq, "MATRIZ") ~ "regional_sintetico",
    TRUE ~ "municipal_regional"
  )
}

detectar_linha_cabecalho <- function(raw) {
  if (nrow(raw) == 0) return(NA_integer_)
  candidatos <- integer(0)
  limite <- min(nrow(raw), 12)
  for (i in seq_len(limite)) {
    linha <- normalizar_texto(unlist(raw[i, , drop = TRUE]))
    tem_macro <- any(stringr::str_detect(linha, "MACRO"), na.rm = TRUE)
    tem_reg_mun <- any(stringr::str_detect(linha, "REGIAO|MUNICIPIO|CIR"), na.rm = TRUE)
    if (tem_macro && tem_reg_mun) candidatos <- c(candidatos, i)
  }
  if (length(candidatos) > 0) return(candidatos[1])
  if (nrow(raw) >= 4) return(4L)
  if (nrow(raw) >= 3) return(3L)
  return(1L)
}

montar_nomes_colunas <- function(raw, linha_cab) {
  atual <- as.character(unlist(raw[linha_cab, , drop = TRUE]))
  anterior <- if (linha_cab > 1) as.character(unlist(raw[linha_cab - 1, , drop = TRUE])) else rep("", length(atual))
  nomes <- purrr::map2_chr(anterior, atual, ~nome_seguro(c(.x, .y)))
  nomes[1] <- "macrorregiao_raw"
  nomes[2] <- "territorio_raw"
  nomes <- make.unique(nomes, sep = "_")
  nomes
}

ler_aba_estudo <- function(caminho, aba, regionalizacao, regioes_ref) {
  raw <- tryCatch(
    readxl::read_excel(caminho, sheet = aba, col_names = FALSE, .name_repair = "minimal"),
    error = function(e) NULL
  )
  if (is.null(raw) || nrow(raw) == 0 || ncol(raw) < 2) return(tibble::tibble())
  raw <- as.data.frame(raw, stringsAsFactors = FALSE)
  raw[] <- lapply(raw, as.character)
  raw <- raw[rowSums(!is.na(raw) & raw != "") > 0, , drop = FALSE]
  if (nrow(raw) == 0 || ncol(raw) < 2) return(tibble::tibble())

  linha_cab <- detectar_linha_cabecalho(raw)
  if (is.na(linha_cab) || linha_cab >= nrow(raw)) return(tibble::tibble())
  nomes <- montar_nomes_colunas(raw, linha_cab)
  dados <- raw[(linha_cab + 1):nrow(raw), , drop = FALSE]
  names(dados) <- nomes

  municipios_norm <- unique(stats::na.omit(regionalizacao$municipio_norm))
  regioes_norm <- unique(stats::na.omit(regioes_ref$regiao_saude_norm))

  dados_base <- tibble::as_tibble(dados) |>
    dplyr::filter(!is.na(territorio_raw), stringr::str_squish(territorio_raw) != "") |>
    dplyr::mutate(
      arquivo = basename(caminho),
      aba = aba,
      dimensao = identificar_dimensao(caminho),
      nivel_arquivo = identificar_nivel_arquivo(caminho),
      macrorregiao_raw = as.character(macrorregiao_raw),
      territorio_raw = as.character(territorio_raw),
      territorio_limpo = limpar_nome_territorio(territorio_raw),
      territorio_norm = normalizar_texto(territorio_limpo),
      linha_tipo = classificar_linha_estudo(territorio_raw, territorio_norm, municipios_norm, regioes_norm)
    ) |>
    dplyr::filter(linha_tipo %in% c("municipal", "regional"))

  if (nrow(dados_base) == 0) return(tibble::tibble())

  dados_base <- dados_base |>
    dplyr::left_join(
      regionalizacao |>
        dplyr::select(
          codigo_ibge_mun = codigo_ibge,
          municipio_mun = municipio,
          municipio_norm,
          regiao_saude_mun = regiao_saude,
          macrorregiao_mun = macrorregiao,
          polo_regional_mun = polo_regional,
          fator_economico_mun = fator_economico
        ),
      by = c("territorio_norm" = "municipio_norm")
    ) |>
    dplyr::left_join(
      regioes_ref |>
        dplyr::select(
          regiao_saude_norm,
          regiao_saude_oficial,
          macrorregiao_oficial,
          municipios_regiao
        ),
      by = c("territorio_norm" = "regiao_saude_norm")
    ) |>
    dplyr::mutate(
      codigo_ibge = dplyr::if_else(linha_tipo == "municipal", as.character(codigo_ibge_mun), NA_character_),
      municipio = dplyr::if_else(linha_tipo == "municipal", as.character(municipio_mun), NA_character_),
      codigo_ibge = dplyr::if_else(codigo_ibge == "5100025", "5101837", codigo_ibge),
      municipio = dplyr::if_else(codigo_ibge == "5101837", "Boa Esperança do Norte", municipio),
      regiao_saude = dplyr::case_when(
        linha_tipo == "municipal" ~ as.character(regiao_saude_mun),
        linha_tipo == "regional" ~ as.character(regiao_saude_oficial),
        TRUE ~ NA_character_
      ),
      macrorregiao = dplyr::case_when(
        linha_tipo == "municipal" ~ as.character(macrorregiao_mun),
        linha_tipo == "regional" ~ as.character(macrorregiao_oficial),
        TRUE ~ NA_character_
      ),
      polo_regional = dplyr::if_else(linha_tipo == "municipal", as.character(polo_regional_mun), NA_character_),
      fator_economico = dplyr::if_else(linha_tipo == "municipal", as.character(fator_economico_mun), NA_character_)
    ) |>
    dplyr::filter(
      (linha_tipo == "municipal" & !is.na(codigo_ibge) & codigo_ibge != "") |
        (linha_tipo == "regional" & !is.na(regiao_saude) & regiao_saude != "")
    )

  cols_fixas <- c(
    "arquivo", "aba", "dimensao", "nivel_arquivo", "linha_tipo", "macrorregiao_raw", "territorio_raw", "territorio_limpo",
    "codigo_ibge", "municipio", "regiao_saude", "macrorregiao", "polo_regional", "fator_economico"
  )
  cols_excluir <- c(
    cols_fixas, "territorio_norm", "codigo_ibge_mun", "municipio_mun", "regiao_saude_mun", "macrorregiao_mun",
    "polo_regional_mun", "fator_economico_mun", "regiao_saude_oficial", "macrorregiao_oficial", "municipios_regiao"
  )
  cols_medidas <- setdiff(names(dados_base), cols_excluir)
  cols_medidas <- cols_medidas[!cols_medidas %in% c("macrorregiao_raw", "territorio_raw")]
  if (length(cols_medidas) == 0) return(tibble::tibble())

  dados_base |>
    dplyr::select(dplyr::any_of(cols_fixas), dplyr::all_of(cols_medidas)) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(cols_medidas),
      names_to = "indicador",
      values_to = "valor_raw"
    ) |>
    dplyr::mutate(
      valor = para_numero_vazio(valor_raw),
      indicador_norm = normalizar_texto(indicador),
      fonte = "Estudo técnico de vazios assistenciais SES/MT — bases fornecidas"
    ) |>
    dplyr::filter(!(is.na(valor) & (is.na(valor_raw) | stringr::str_squish(valor_raw) == "")))
}

ler_arquivo_estudo <- function(caminho, regionalizacao, regioes_ref) {
  abas <- tryCatch(readxl::excel_sheets(caminho), error = function(e) character(0))
  if (length(abas) == 0) return(tibble::tibble())
  purrr::map_dfr(abas, ~ler_aba_estudo(caminho, .x, regionalizacao, regioes_ref))
}

# ------------------------------------------------------------
# Arquivos esperados e leitura
# ------------------------------------------------------------
arquivos_esperados <- tibble::tribble(
  ~arquivo_sugerido, ~dimensao_esperada, ~tipo_base,
  "matriz_dados_epidemiologica.xlsx", "epidemiologica", "matriz_e_dados",
  "dados_estrutura_instalada.xlsx", "estrutural", "dados_municipais",
  "matriz_estrutura_oferta.xlsx", "estrutural", "matriz_regional",
  "dados_operacional_producao.xlsx", "operacional", "dados_municipais",
  "matriz_operacional_producao.xlsx", "operacional", "matriz_regional"
)

arquivos_encontrados <- list.files(
  DIR_ESTUDO_VAZIOS,
  pattern = "\\.(xlsx|xls|xlsm)$",
  full.names = TRUE,
  ignore.case = TRUE
)

regionalizacao <- carregar_regionalizacao_estudo()
regioes_ref <- montar_regioes_referencia(regionalizacao)

base_vazia <- tibble::tibble(
  arquivo = character(), aba = character(), dimensao = character(), nivel_arquivo = character(), linha_tipo = character(),
  macrorregiao_raw = character(), territorio_raw = character(), territorio_limpo = character(), codigo_ibge = character(),
  municipio = character(), regiao_saude = character(), macrorregiao = character(), polo_regional = character(), fator_economico = character(),
  indicador = character(), valor_raw = character(), valor = numeric(), indicador_norm = character(), fonte = character()
)

if (length(arquivos_encontrados) == 0 || nrow(regionalizacao) == 0 || nrow(regioes_ref) == 0) {
  validacao <- tibble::tibble(
    indicador = c("arquivos_encontrados", "regionalizacao_carregada", "regioes_validas", "status", "observacao"),
    valor = c(length(arquivos_encontrados), nrow(regionalizacao) > 0, nrow(regioes_ref), "Atenção", "Colocar as planilhas do estudo em data/raw/estudo_vazios/ e garantir regionalizacao_mt.csv com 142 municípios e 16 regiões.")
  )
  salvar_csv(base_vazia, "base_estudo_vazios_long.csv")
  salvar_csv(base_vazia, "base_estudo_vazios_municipal_long.csv")
  salvar_csv(base_vazia, "base_estudo_vazios_regional_long.csv")
  salvar_csv(validacao, "validacao_bases_estudo_vazios.csv")
  message("Bases do estudo de vazios não encontradas ou regionalização ausente. Arquivos vazios de validação foram gerados.")
} else {
  base_long <- purrr::map_dfr(arquivos_encontrados, ~ler_arquivo_estudo(.x, regionalizacao, regioes_ref)) |>
    dplyr::mutate(
      codigo_ibge = as.character(codigo_ibge),
      codigo_ibge = dplyr::if_else(codigo_ibge == "5100025", "5101837", codigo_ibge),
      municipio = dplyr::if_else(codigo_ibge == "5101837", "Boa Esperança do Norte", municipio),
      regiao_norm_check = normalizar_texto(regiao_saude)
    ) |>
    dplyr::filter(is.na(regiao_norm_check) | regiao_norm_check == "" | regiao_norm_check %in% regioes_ref$regiao_saude_norm) |>
    dplyr::select(-regiao_norm_check)

  base_municipal <- base_long |>
    dplyr::filter(linha_tipo == "municipal", !is.na(codigo_ibge), codigo_ibge != "") |>
    dplyr::distinct()

  base_regional <- base_long |>
    dplyr::filter(linha_tipo == "regional", !is.na(regiao_saude), regiao_saude != "") |>
    dplyr::distinct()

  validacao_arquivos <- tibble::tibble(
    arquivo_sugerido = arquivos_esperados$arquivo_sugerido,
    arquivo_encontrado = purrr::map_lgl(arquivos_esperados$arquivo_sugerido, function(a) {
      any(normalizar_texto(basename(arquivos_encontrados)) == normalizar_texto(a))
    })
  )

  regioes_com_dados <- dplyr::n_distinct(stats::na.omit(base_long$regiao_saude))
  municipios_com_dados <- dplyr::n_distinct(stats::na.omit(base_municipal$codigo_ibge))
  status_final <- ifelse(regioes_com_dados <= 16 && municipios_com_dados <= 142 && !any(base_long$codigo_ibge == "5100025", na.rm = TRUE), "OK", "Atenção")

  validacao <- tibble::tibble(
    indicador = c(
      "arquivos_xlsx_encontrados",
      "arquivos_esperados_encontrados",
      "abas_processadas",
      "linhas_longas_processadas",
      "indicadores_distintos",
      "municipios_com_algum_dado",
      "regioes_com_algum_dado",
      "regioes_validas_referencia",
      "dimensoes_carregadas",
      "codigo_5100025_presente",
      "boa_esperanca_5101837_presente",
      "status",
      "observacao"
    ),
    valor = c(
      as.character(length(arquivos_encontrados)),
      as.character(sum(validacao_arquivos$arquivo_encontrado)),
      as.character(dplyr::n_distinct(paste(base_long$arquivo, base_long$aba))),
      as.character(nrow(base_long)),
      as.character(dplyr::n_distinct(base_long$indicador)),
      as.character(municipios_com_dados),
      as.character(regioes_com_dados),
      as.character(nrow(regioes_ref)),
      paste(sort(unique(base_long$dimensao)), collapse = ", "),
      as.character(any(base_long$codigo_ibge == "5100025", na.rm = TRUE)),
      as.character(any(base_long$codigo_ibge == "5101837", na.rm = TRUE)),
      status_final,
      "Bases do estudo tratadas como camada de vazios atuais. Patch v34 valida municípios e regiões contra a regionalização oficial, evitando que capítulos CID, códigos de procedimento ou textos internos sejam interpretados como regiões de saúde. Conferir indicadores antes de uso decisório."
    )
  )

  salvar_csv(base_long, "base_estudo_vazios_long.csv")
  salvar_csv(base_municipal, "base_estudo_vazios_municipal_long.csv")
  salvar_csv(base_regional, "base_estudo_vazios_regional_long.csv")
  salvar_csv(validacao, "validacao_bases_estudo_vazios.csv")
  salvar_csv(validacao_arquivos, "validacao_arquivos_estudo_vazios.csv")

  message("Bases do estudo de vazios carregadas. Linhas longas: ", nrow(base_long))
  message("Municípios com dados do estudo: ", municipios_com_dados)
  message("Regiões com dados do estudo: ", regioes_com_dados)
}
