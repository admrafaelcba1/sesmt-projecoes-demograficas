# ============================================================
# Script 03 — Tratar série municipal histórica real
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
#
# Versão v28:
# - Usa prioritariamente a API SIDRA/IBGE Tabela 6579 para estimativas municipais.
# - Integra 2022 pela API SIDRA/IBGE Tabela 4709/Censo 2022.
# - Mantém arquivo local XLS/XLSX/CSV apenas como fallback.
# - Não replica 2025 como série histórica.
# - Gera validacao_serie_historica.csv sempre que a série for gerada.
# - Mantém Boa Esperança do Norte como 5101837 e exclui 5100025 da base analítica.
# - Usa regionalizacao_mt.csv como lista territorial principal de 142 municípios.
# ============================================================

source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")
source(file.path("r_modelagem", "01_padronizar_territorio.R"), encoding = "UTF-8")

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  install.packages("jsonlite", repos = "https://cloud.r-project.org")
}

# ------------------------------------------------------------
# Auxiliares
# ------------------------------------------------------------
parse_num_v28 <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "\\u00a0", " ")
  x <- stringr::str_squish(x)
  x <- stringr::str_replace_all(x, "\\.\\.\\.", "")
  x <- stringr::str_replace_all(x, "[^0-9,.-]", "")
  tem_virgula <- grepl(",", x, fixed = TRUE)
  x[tem_virgula] <- gsub(",", ".", gsub("\\.", "", x[tem_virgula]))
  x[x == ""] <- NA_character_
  suppressWarnings(as.numeric(x))
}

codigo_chr_v28 <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "[^0-9]", "")
  x[x == ""] <- NA_character_
  x
}

limpar_nome_v28 <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "\\s*\\([A-Z]{2}\\)\\s*$", "")
  x <- stringr::str_replace_all(x, "\\s*[-–]\\s*[A-Z]{2}\\s*$", "")
  x <- stringr::str_squish(x)
  formatar_nome_municipio_mt(x)
}

aplicar_ben_v28 <- function(codigo, municipio) {
  codigo <- suppressWarnings(as.integer(codigo_chr_v28(codigo)))
  municipio <- limpar_nome_v28(municipio)
  mun_norm <- normalizar_texto(municipio)
  ben_norm <- normalizar_texto(MUN_BEN_OFICIAL)
  ajustar <- (!is.na(codigo) & codigo == COD_BEN_ALIAS) | (!is.na(mun_norm) & mun_norm == ben_norm)
  codigo[ajustar] <- COD_BEN_OFICIAL
  municipio[ajustar] <- MUN_BEN_OFICIAL
  list(codigo = codigo, municipio = municipio, ajustado = ajustar)
}

# ------------------------------------------------------------
# Regionalização = lista principal de planejamento
# ------------------------------------------------------------
carregar_regionalizacao_v28 <- function() {
  caminho <- file.path(DIRS_RAW$regionalizacao, "regionalizacao_mt.csv")
  if (!file.exists(caminho)) {
    stop("regionalizacao_mt.csv não encontrada em data/raw/regionalizacao/.", call. = FALSE)
  }

  reg <- readr::read_csv(caminho, show_col_types = FALSE, col_types = readr::cols(.default = readr::col_character())) |>
    janitor::clean_names()

  if (!"codigo_ibge" %in% names(reg) && "cod_ibge" %in% names(reg)) reg$codigo_ibge <- reg$cod_ibge
  if (!"codigo_ibge" %in% names(reg)) stop("regionalizacao_mt.csv sem codigo_ibge/cod_ibge.", call. = FALSE)
  if (!"municipio" %in% names(reg)) reg$municipio <- NA_character_
  if (!"regiao_saude" %in% names(reg)) reg$regiao_saude <- "Não informado"
  if (!"macrorregiao" %in% names(reg)) reg$macrorregiao <- "Não informado"
  if (!"polo_regional" %in% names(reg)) reg$polo_regional <- ""
  if (!"fator_economico" %in% names(reg)) reg$fator_economico <- "outro"

  pad <- aplicar_ben_v28(reg$codigo_ibge, reg$municipio)
  reg$codigo_ibge <- pad$codigo
  reg$municipio <- pad$municipio

  reg$regiao_saude <- ifelse(is.na(reg$regiao_saude) | stringr::str_squish(reg$regiao_saude) == "", "Não informado", stringr::str_squish(reg$regiao_saude))
  reg$macrorregiao <- ifelse(is.na(reg$macrorregiao) | stringr::str_squish(reg$macrorregiao) == "", "Não informado", stringr::str_squish(reg$macrorregiao))
  reg$polo_regional <- ifelse(is.na(reg$polo_regional), "", stringr::str_squish(reg$polo_regional))
  reg$fator_economico <- ifelse(is.na(reg$fator_economico) | stringr::str_squish(reg$fator_economico) == "", "outro", stringr::str_squish(reg$fator_economico))

  reg <- reg[!is.na(reg$codigo_ibge), , drop = FALSE]
  reg <- reg[order(reg$codigo_ibge), , drop = FALSE]
  reg <- reg[!duplicated(reg$codigo_ibge), , drop = FALSE]

  out <- tibble::tibble(
    codigo_ibge = as.integer(reg$codigo_ibge),
    cod_ibge = as.integer(reg$codigo_ibge),
    municipio = as.character(reg$municipio),
    municipio_norm = normalizar_texto(reg$municipio),
    regiao_saude = as.character(reg$regiao_saude),
    macrorregiao = as.character(reg$macrorregiao),
    polo_regional = as.character(reg$polo_regional),
    fator_economico = as.character(reg$fator_economico)
  )

  n <- dplyr::n_distinct(out$codigo_ibge)
  if (n != 142) {
    stop("regionalizacao_mt.csv possui ", n, " municípios únicos; esperado = 142. Verifique Boa Esperança do Norte/Nova Brasilândia.", call. = FALSE)
  }
  out
}

regionalizacao <- carregar_regionalizacao_v28()

# ------------------------------------------------------------
# Parser genérico do retorno da API SIDRA
# ------------------------------------------------------------
identificar_geo_sidra_v28 <- function(df) {
  col_c <- names(df)[stringr::str_detect(names(df), "^D[0-9]+C$")]
  col_n <- names(df)[stringr::str_detect(names(df), "^D[0-9]+N$")]
  if (length(col_c) == 0) return(list(codigo = NA_character_, nome = NA_character_))

  pontos <- purrr::map_int(col_c, function(cc) {
    vals <- codigo_chr_v28(df[[cc]])
    sum(!is.na(vals) & stringr::str_detect(vals, "^51[0-9]{5}$"), na.rm = TRUE)
  })
  if (length(pontos) == 0 || max(pontos, na.rm = TRUE) == 0) return(list(codigo = NA_character_, nome = NA_character_))
  cc <- col_c[which.max(pontos)]
  idx <- stringr::str_extract(cc, "[0-9]+")
  nn <- paste0("D", idx, "N")
  list(codigo = cc, nome = ifelse(nn %in% col_n, nn, NA_character_))
}

identificar_variavel_sidra_v28 <- function(df) {
  col_n <- names(df)[stringr::str_detect(names(df), "^D[0-9]+N$")]
  if (length(col_n) == 0) return(NA_character_)
  pontos <- purrr::map_int(col_n, function(nn) {
    vals <- normalizar_texto(df[[nn]])
    sum(stringr::str_detect(vals, "POPULACAO RESIDENTE|VARIACAO ABSOLUTA|TAXA DE CRESCIMENTO|ESTIMADA"), na.rm = TRUE)
  })
  if (length(pontos) == 0 || max(pontos, na.rm = TRUE) == 0) return(NA_character_)
  col_n[which.max(pontos)]
}

consultar_sidra_v28 <- function(url) {
  resposta <- tryCatch(
    jsonlite::fromJSON(url, flatten = TRUE),
    error = function(e) {
      message("Falha SIDRA: ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(resposta) || !is.data.frame(resposta) || nrow(resposta) == 0) return(tibble::tibble())
  df <- tibble::as_tibble(resposta)
  if (!"V" %in% names(df)) return(tibble::tibble())
  df <- df |> dplyr::filter(!is.na(V), V != "Valor")
  df
}

# ------------------------------------------------------------
# API SIDRA 6579 — estimativas municipais anuais
# ------------------------------------------------------------
baixar_sidra_6579_v28 <- function() {
  anos_consulta <- c(2019, 2020, 2021, 2023, 2024, 2025)
  partes <- list()
  k <- 0L

  for (ano in anos_consulta) {
    url <- paste0("https://apisidra.ibge.gov.br/values/t/6579/n6/all/v/9324/p/", ano)
    message("Consultando SIDRA 6579 — estimativas municipais: ", ano)
    df <- consultar_sidra_v28(url)
    if (nrow(df) == 0) next

    geo <- identificar_geo_sidra_v28(df)
    if (is.na(geo$codigo) || is.na(geo$nome)) {
      message("  Não foi possível identificar município no retorno da Tabela 6579 para ", ano)
      next
    }

    tmp <- df |>
      dplyr::transmute(
        codigo_original = suppressWarnings(as.integer(codigo_chr_v28(.data[[geo$codigo]]))),
        municipio_original = limpar_nome_v28(.data[[geo$nome]]),
        ano = as.integer(ano),
        populacao = round(parse_num_v28(V))
      ) |>
      dplyr::filter(!is.na(codigo_original), stringr::str_starts(as.character(codigo_original), "51"), !is.na(populacao), populacao > 0)

    if (nrow(tmp) == 0) next

    pad <- aplicar_ben_v28(tmp$codigo_original, tmp$municipio_original)
    tmp$codigo_ibge <- pad$codigo
    tmp$municipio <- pad$municipio
    tmp$ajustado_ben <- pad$ajustado

    tmp <- tmp |>
      dplyr::filter(codigo_ibge %in% regionalizacao$codigo_ibge) |>
      dplyr::group_by(codigo_ibge, municipio, ano) |>
      dplyr::summarise(
        populacao = max(populacao, na.rm = TRUE),
        houve_ajuste_ben = any(ajustado_ben, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        fonte = paste0("IBGE/SIDRA API - Tabela 6579, população residente estimada, ano ", ano),
        observacao = "Estimativa municipal anual obtida automaticamente pela API SIDRA 6579.",
        origem = "API_SIDRA_6579"
      )

    if (nrow(tmp) > 0) {
      k <- k + 1L
      partes[[k]] <- tmp
      message("  Municípios MT extraídos: ", dplyr::n_distinct(tmp$codigo_ibge))
    }
  }

  if (k == 0L) return(tibble::tibble())
  dplyr::bind_rows(partes)
}

# ------------------------------------------------------------
# API SIDRA 4709 — população 2022/Censo
# ------------------------------------------------------------
baixar_sidra_4709_2022_v28 <- function() {
  urls <- c(
    "https://apisidra.ibge.gov.br/values/t/4709/n6/in%20n3%2051/v/all/p/2022",
    "https://apisidra.ibge.gov.br/values/t/4709/n6/all/v/all/p/2022"
  )

  for (url in urls) {
    message("Consultando SIDRA 4709 — Censo 2022: ", url)
    df <- consultar_sidra_v28(url)
    if (nrow(df) == 0) next

    geo <- identificar_geo_sidra_v28(df)
    var_nome <- identificar_variavel_sidra_v28(df)
    if (is.na(geo$codigo) || is.na(geo$nome) || is.na(var_nome)) next

    tmp <- df |>
      dplyr::transmute(
        codigo_original = suppressWarnings(as.integer(codigo_chr_v28(.data[[geo$codigo]]))),
        municipio_original = limpar_nome_v28(.data[[geo$nome]]),
        indicador_norm = normalizar_texto(.data[[var_nome]]),
        valor = parse_num_v28(V)
      ) |>
      dplyr::filter(
        !is.na(codigo_original),
        stringr::str_starts(as.character(codigo_original), "51"),
        stringr::str_detect(indicador_norm, "POPULACAO RESIDENTE"),
        !stringr::str_detect(indicador_norm, "VARIACAO"),
        !is.na(valor), valor > 0
      )

    if (nrow(tmp) == 0) next

    pad <- aplicar_ben_v28(tmp$codigo_original, tmp$municipio_original)
    tmp$codigo_ibge <- pad$codigo
    tmp$municipio <- pad$municipio
    tmp$ajustado_ben <- pad$ajustado

    saida <- tmp |>
      dplyr::filter(codigo_ibge %in% regionalizacao$codigo_ibge) |>
      dplyr::group_by(codigo_ibge, municipio) |>
      dplyr::summarise(
        ano = 2022L,
        populacao = max(round(valor), na.rm = TRUE),
        houve_ajuste_ben = any(ajustado_ben, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        fonte = "IBGE/SIDRA API - Tabela 4709, Censo Demográfico 2022, população residente",
        observacao = "População municipal 2022 obtida pela API SIDRA 4709/Censo 2022.",
        origem = "API_SIDRA_4709_CENSO_2022"
      )

    if (nrow(saida) > 0) {
      message("  Municípios MT extraídos no Censo 2022: ", dplyr::n_distinct(saida$codigo_ibge))
      return(saida)
    }
  }

  tibble::tibble()
}

# ------------------------------------------------------------
# Fallback simples: tenta ler arquivo local tabela6579.xlsx se API 6579 falhar.
# Mantido apenas para segurança; o caminho principal é a API.
# ------------------------------------------------------------
extrair_arquivo_local_6579_v28 <- function() {
  arquivos <- list.files(DIRS_RAW$ibge_estimativas_municipais, pattern = "\\.(xls|xlsx|csv)$", full.names = TRUE, ignore.case = TRUE)
  arquivos <- arquivos[!grepl("leia|readme|~\\$|POP2025", basename(arquivos), ignore.case = TRUE)]
  if (length(arquivos) == 0) return(tibble::tibble())

  partes <- list(); k <- 0L
  for (arq in arquivos) {
    message("Fallback local — tentando ler: ", basename(arq))
    ext <- tolower(tools::file_ext(arq))
    abas <- if (ext %in% c("xls", "xlsx")) readxl::excel_sheets(arq) else "csv"

    for (aba in abas) {
      raw <- tryCatch({
        if (ext %in% c("xls", "xlsx")) readxl::read_excel(arq, sheet = aba, col_names = FALSE, .name_repair = "minimal")
        else readr::read_csv(arq, show_col_types = FALSE, col_types = readr::cols(.default = readr::col_character()))
      }, error = function(e) NULL)
      if (is.null(raw) || nrow(raw) == 0) next

      raw <- as.data.frame(raw, stringsAsFactors = FALSE)
      raw[] <- lapply(raw, function(z) stringr::str_squish(as.character(z)))

      # coluna de código municipal
      score_cod <- sapply(seq_len(ncol(raw)), function(j) {
        vals <- codigo_chr_v28(raw[[j]])
        sum(!is.na(vals) & stringr::str_detect(vals, "^51[0-9]{5}$"), na.rm = TRUE)
      })
      if (max(score_cod, na.rm = TRUE) == 0) next
      col_cod <- which.max(score_cod)
      col_nome <- min(col_cod + 1, ncol(raw))

      # anos nas primeiras linhas
      ano_col <- rep(NA_integer_, ncol(raw))
      for (j in seq_len(ncol(raw))) {
        vals <- codigo_chr_v28(raw[[j]][seq_len(min(20, nrow(raw)))])
        anos <- suppressWarnings(as.integer(vals))
        anos <- anos[!is.na(anos) & anos %in% ANOS_SERIE_MUNICIPAL]
        if (length(anos) > 0) ano_col[j] <- anos[1]
      }
      cols_ano <- which(!is.na(ano_col))
      if (length(cols_ano) == 0) next

      codigos <- codigo_chr_v28(raw[[col_cod]])
      linhas <- which(!is.na(codigos) & stringr::str_detect(codigos, "^51[0-9]{5}$"))
      if (length(linhas) == 0) next

      for (j in cols_ano) {
        pad <- aplicar_ben_v28(codigos[linhas], raw[[col_nome]][linhas])
        tmp <- tibble::tibble(
          codigo_ibge = pad$codigo,
          municipio = pad$municipio,
          ano = as.integer(ano_col[j]),
          populacao = round(parse_num_v28(raw[[j]][linhas])),
          houve_ajuste_ben = pad$ajustado,
          fonte = paste0("Arquivo local SIDRA/IBGE: ", basename(arq)),
          observacao = "Estimativa municipal extraída de arquivo local em formato largo.",
          origem = "ARQUIVO_LOCAL"
        ) |>
          dplyr::filter(codigo_ibge %in% regionalizacao$codigo_ibge, !is.na(populacao), populacao > 0)
        if (nrow(tmp) > 0) {
          k <- k + 1L
          partes[[k]] <- tmp
        }
      }
    }
  }

  if (k == 0L) return(tibble::tibble())
  dplyr::bind_rows(partes)
}

# ------------------------------------------------------------
# Construção da série histórica
# ------------------------------------------------------------
serie_6579 <- baixar_sidra_6579_v28()

if (nrow(serie_6579) == 0) {
  message("API SIDRA 6579 não retornou dados. Tentando fallback por arquivo local.")
  serie_6579 <- extrair_arquivo_local_6579_v28()
}

serie_2022 <- baixar_sidra_4709_2022_v28()

serie_bruta <- dplyr::bind_rows(serie_6579, serie_2022)

if (nrow(serie_bruta) == 0) {
  stop("Não foi possível montar série histórica municipal. Falharam API SIDRA 6579, API SIDRA 4709 e arquivos locais.", call. = FALSE)
}

# Garante padronização e deduplicação município/ano.
serie_bruta <- serie_bruta |>
  dplyr::mutate(
    codigo_ibge = suppressWarnings(as.integer(codigo_ibge)),
    ano = suppressWarnings(as.integer(ano)),
    populacao = suppressWarnings(as.numeric(populacao)),
    municipio = limpar_nome_v28(municipio)
  ) |>
  dplyr::filter(!is.na(codigo_ibge), !is.na(ano), !is.na(populacao), populacao > 0, codigo_ibge %in% regionalizacao$codigo_ibge) |>
  dplyr::arrange(codigo_ibge, ano, dplyr::desc(origem == "API_SIDRA_4709_CENSO_2022"), dplyr::desc(origem == "API_SIDRA_6579"), dplyr::desc(populacao)) |>
  dplyr::group_by(codigo_ibge, ano) |>
  dplyr::summarise(
    municipio = dplyr::first(municipio),
    populacao = dplyr::first(populacao),
    fonte = dplyr::first(fonte),
    observacao = dplyr::first(observacao),
    origem = dplyr::first(origem),
    houve_ajuste_ben = any(houve_ajuste_ben, na.rm = TRUE),
    .groups = "drop"
  )

# Completa atributos regionais pela regionalização oficial do sistema.
serie_final <- serie_bruta |>
  dplyr::left_join(
    regionalizacao |>
      dplyr::select(codigo_ibge, municipio_reg = municipio, regiao_saude, macrorregiao, polo_regional, fator_economico),
    by = "codigo_ibge"
  ) |>
  dplyr::mutate(
    municipio = dplyr::coalesce(municipio_reg, municipio),
    cod_ibge = codigo_ibge,
    dado_simulado = FALSE
  ) |>
  dplyr::select(
    cod_ibge, codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico,
    ano, populacao, fonte, observacao, dado_simulado
  ) |>
  dplyr::arrange(codigo_ibge, ano)

n_mun <- dplyr::n_distinct(serie_final$codigo_ibge)
if (n_mun != 142) {
  stop("Validação territorial interrompida: série municipal final possui ", n_mun, " municípios; esperado = 142.", call. = FALSE)
}
if (any(serie_final$codigo_ibge == COD_BEN_ALIAS, na.rm = TRUE)) {
  stop("Código 5100025 ainda aparece na série final. A padronização territorial falhou.", call. = FALSE)
}
if (any(duplicated(paste(serie_final$codigo_ibge, serie_final$ano, sep = "_")))) {
  stop("Há duplicidade município/ano na série municipal final.", call. = FALSE)
}

# ------------------------------------------------------------
# Validações e de/para
# ------------------------------------------------------------
anos_disponiveis <- sort(unique(serie_final$ano))
anos_esperados <- ANOS_SERIE_MUNICIPAL

validacao_serie <- dplyr::bind_rows(lapply(anos_esperados, function(a) {
  base_ano <- serie_final |> dplyr::filter(ano == a)
  tibble::tibble(
    ano = as.integer(a),
    arquivo_encontrado = nrow(base_ano) > 0,
    quantidade_municipios = dplyr::n_distinct(base_ano$codigo_ibge),
    total_populacional = sum(base_ano$populacao, na.rm = TRUE),
    observacao = dplyr::case_when(
      nrow(base_ano) == 0 ~ "Ano ausente na série municipal carregada. Não será tratado como dado histórico real.",
      dplyr::n_distinct(base_ano$codigo_ibge) == 142 ~ "Ano carregado com 142 municípios da base de planejamento.",
      TRUE ~ "Ano carregado, mas com quantidade municipal diferente de 142. Validar."
    )
  )
}))

validacao_territorial <- tibble::tibble(
  total_municipios_entrada = dplyr::n_distinct(serie_bruta$codigo_ibge),
  total_municipios_saida = dplyr::n_distinct(serie_final$codigo_ibge),
  duplicidades_encontradas = sum(duplicated(paste(serie_final$codigo_ibge, serie_final$ano, sep = "_"))),
  codigos_corrigidos = sum(serie_bruta$houve_ajuste_ben, na.rm = TRUE),
  municipios_sem_regionalizacao = sum(is.na(serie_final$regiao_saude) | serie_final$regiao_saude == "Não informado"),
  municipios_com_regionalizacao = sum(!(is.na(serie_final$regiao_saude) | serie_final$regiao_saude == "Não informado")),
  observacao = paste0(
    "Série municipal histórica carregada com anos disponíveis: ", paste(anos_disponiveis, collapse = ", "),
    ". Boa Esperança do Norte padronizada como 5101837; 5100025 não entra como município analítico principal. ",
    "A série usa SIDRA 6579 para estimativas e SIDRA 4709 para Censo 2022, quando disponível."
  )
)

# De/para municipal: mantém ou cria registro de BEN se ajuste ocorreu.
depara_path <- file.path(PATH_PROCESSED, "de_para_municipios.csv")
depara_existente <- tryCatch(readr::read_csv(depara_path, show_col_types = FALSE, col_types = readr::cols(.default = readr::col_character())), error = function(e) tibble::tibble())
depara_estimativas <- tibble::tibble()
if (sum(serie_bruta$houve_ajuste_ben, na.rm = TRUE) > 0) {
  depara_estimativas <- tibble::tibble(
    cod_ibge_original = as.character(COD_BEN_ALIAS),
    municipio_original = MUN_BEN_OFICIAL,
    cod_ibge_padronizado = as.character(COD_BEN_OFICIAL),
    municipio_padronizado = MUN_BEN_OFICIAL,
    tipo_ajuste = "Código 5100025 convertido para 5101837 — Boa Esperança do Norte",
    observacao = "Padronização territorial automática aplicada antes da modelagem.",
    contexto = "serie_municipal_historica"
  )
}

# Evita erro de tipagem: tudo como character no de/para.
if (nrow(depara_existente) == 0) {
  depara_final <- depara_estimativas
} else if (nrow(depara_estimativas) == 0) {
  depara_final <- depara_existente
} else {
  cols <- union(names(depara_existente), names(depara_estimativas))
  for (cc in setdiff(cols, names(depara_existente))) depara_existente[[cc]] <- NA_character_
  for (cc in setdiff(cols, names(depara_estimativas))) depara_estimativas[[cc]] <- NA_character_
  depara_final <- rbind(as.data.frame(depara_existente[, cols]), as.data.frame(depara_estimativas[, cols])) |>
    dplyr::distinct()
}
readr::write_csv(depara_final, depara_path, na = "")

salvar_csv(serie_final, "serie_municipal_populacao_2019_2026.csv")
salvar_csv(validacao_serie, "validacao_serie_historica.csv")
salvar_csv(validacao_territorial, "validacao_territorial.csv")

message("Série municipal histórica concluída.")
message("Municípios na série final: ", n_mun)
message("Anos disponíveis: ", paste(anos_disponiveis, collapse = ", "))
message("Anos ausentes: ", paste(setdiff(anos_esperados, anos_disponiveis), collapse = ", "))
