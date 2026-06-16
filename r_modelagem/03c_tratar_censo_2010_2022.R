# ============================================================
# Script 03c — Censo 2010/2022 via API SIDRA + arquivos locais
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
#
# Objetivo:
# - Priorizar conexão automática com a API SIDRA/IBGE, Tabela 4709.
# - Obter população residente 2022 e variação absoluta 2010/2022 compatibilizada.
# - Calcular pop_2010 compatibilizada = pop_2022 - variação absoluta.
# - Filtrar Mato Grosso e integrar com regionalização já validada.
# - Se a API falhar, tentar arquivos locais em data/raw/censo_2010_2022/.
# - Se nada for encontrado/reconhecido, gerar base analítica provisória marcada como simulada.
#
# Observação metodológica:
# - A Tabela 4709 usa população 2010 reconstituída/compatibilizada com a base territorial de 2022.
# - Isso é mais adequado para comparação intercensitária do que copiar manualmente a Sinopse 2010.
# ============================================================
source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  install.packages("jsonlite", repos = "https://cloud.r-project.org")
}

serie_path <- file.path(PATH_PROCESSED, "serie_municipal_populacao_2019_2026.csv")
if (!file.exists(serie_path)) {
  stop("Arquivo serie_municipal_populacao_2019_2026.csv não encontrado. Execute os scripts 03 e 03b antes do 03c.")
}

serie <- readr::read_csv(serie_path, show_col_types = FALSE) |> janitor::clean_names()

for (nm in c("codigo_ibge", "municipio", "regiao_saude", "macrorregiao", "polo_regional", "fator_economico", "ano", "populacao")) {
  if (!nm %in% names(serie)) serie[[nm]] <- NA
}

serie_base <- serie |>
  dplyr::mutate(
    codigo_ibge = suppressWarnings(as.integer(codigo_ibge)),
    municipio = stringr::str_squish(as.character(municipio)),
    municipio_norm = normalizar_texto(municipio),
    regiao_saude = dplyr::coalesce(stringr::str_squish(as.character(regiao_saude)), "Não informado"),
    macrorregiao = dplyr::coalesce(stringr::str_squish(as.character(macrorregiao)), "Não informado"),
    polo_regional = dplyr::coalesce(stringr::str_squish(as.character(polo_regional)), ""),
    fator_economico = dplyr::coalesce(stringr::str_squish(as.character(fator_economico)), "outro"),
    ano = suppressWarnings(as.integer(ano)),
    populacao = suppressWarnings(as.numeric(populacao))
  ) |>
  dplyr::filter(!is.na(codigo_ibge), !is.na(ano), !is.na(populacao), populacao > 0) |>
  dplyr::group_by(codigo_ibge) |>
  dplyr::arrange(ano, .by_group = TRUE) |>
  dplyr::mutate(pop_ultima = populacao[which.max(ano)][1], ano_ultima = max(ano, na.rm = TRUE)) |>
  dplyr::ungroup()

# Junta com nomes/regionalização validados da série municipal.
dim_municipio <- serie_base |>
  dplyr::group_by(codigo_ibge) |>
  dplyr::summarise(
    municipio = dplyr::first(municipio[!is.na(municipio) & municipio != ""]),
    municipio_norm = dplyr::first(municipio_norm[!is.na(municipio_norm)]),
    regiao_saude = dplyr::first(regiao_saude[!is.na(regiao_saude) & regiao_saude != ""]),
    macrorregiao = dplyr::first(macrorregiao[!is.na(macrorregiao) & macrorregiao != ""]),
    polo_regional = dplyr::first(polo_regional[!is.na(polo_regional)]),
    fator_economico = dplyr::first(fator_economico[!is.na(fator_economico)]),
    pop_ultima = dplyr::first(pop_ultima),
    ano_ultima = dplyr::first(ano_ultima),
    .groups = "drop"
  )

# ------------------------------------------------------------
# Funções auxiliares
# ------------------------------------------------------------
extrair_ano_do_nome <- function(nome) {
  anos <- stringr::str_extract_all(basename(nome), "20[0-9]{2}|19[0-9]{2}")[[1]]
  anos <- suppressWarnings(as.integer(anos))
  anos <- anos[anos %in% c(2010, 2022)]
  if (length(anos) == 0) return(NA_integer_)
  anos[1]
}

parse_numero <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "\\u00a0", " ")
  x <- stringr::str_replace_all(x, "[^0-9,.-]", "")
  x <- dplyr::case_when(
    stringr::str_detect(x, ",") ~ stringr::str_replace_all(stringr::str_replace_all(x, "\\.", ""), ",", "."),
    TRUE ~ x
  )
  suppressWarnings(as.numeric(x))
}

limpar_nome_municipio <- function(x) {
  x |>
    as.character() |>
    stringr::str_replace_all("\\s*\\([A-Z]{2}\\)\\s*$", "") |>
    stringr::str_squish()
}

# ------------------------------------------------------------
# API SIDRA/IBGE — Tabela 4709
# ------------------------------------------------------------
identificar_coluna_dimensao <- function(df, tipo = c("geo", "variavel")) {
  tipo <- match.arg(tipo)
  col_c <- names(df)[stringr::str_detect(names(df), "^D[0-9]+C$")]
  col_n <- names(df)[stringr::str_detect(names(df), "^D[0-9]+N$")]

  if (tipo == "geo") {
    pontos <- purrr::map_int(col_c, function(cc) {
      vals <- as.character(df[[cc]])
      sum(stringr::str_detect(vals, "^51[0-9]{5}$"), na.rm = TRUE)
    })
    if (length(pontos) == 0 || max(pontos, na.rm = TRUE) == 0) return(list(codigo = NA_character_, nome = NA_character_))
    cc <- col_c[which.max(pontos)]
    idx <- stringr::str_extract(cc, "[0-9]+")
    nn <- paste0("D", idx, "N")
    return(list(codigo = cc, nome = ifelse(nn %in% col_n, nn, NA_character_)))
  }

  if (tipo == "variavel") {
    pontos <- purrr::map_int(col_n, function(nn) {
      vals <- normalizar_texto(df[[nn]])
      sum(stringr::str_detect(vals, "POPULACAO RESIDENTE|VARIACAO ABSOLUTA|TAXA DE CRESCIMENTO"), na.rm = TRUE)
    })
    if (length(pontos) == 0 || max(pontos, na.rm = TRUE) == 0) return(list(codigo = NA_character_, nome = NA_character_))
    nn <- col_n[which.max(pontos)]
    idx <- stringr::str_extract(nn, "[0-9]+")
    cc <- paste0("D", idx, "C")
    return(list(codigo = ifelse(cc %in% col_c, cc, NA_character_), nome = nn))
  }
}

baixar_sidra_4709 <- function() {
  # Primeiro tenta trazer diretamente municípios em Mato Grosso. Se a sintaxe falhar, usa todos os municípios do Brasil e filtra 51xxxxx.
  urls <- c(
    "https://apisidra.ibge.gov.br/values/t/4709/n6/in%20n3%2051/v/all/p/2022",
    "https://apisidra.ibge.gov.br/values/t/4709/n6/all/v/all/p/2022"
  )

  for (url in urls) {
    message("Tentando consultar SIDRA/IBGE Tabela 4709: ", url)
    resposta <- tryCatch(jsonlite::fromJSON(url, flatten = TRUE), error = function(e) {
      message("Falha na consulta SIDRA: ", conditionMessage(e))
      NULL
    })

    if (is.null(resposta) || !is.data.frame(resposta) || nrow(resposta) == 0) next

    df <- tibble::as_tibble(resposta)
    if (!"V" %in% names(df)) next

    # Remove a linha de cabeçalho que a API costuma retornar como primeira linha.
    df <- df |>
      dplyr::filter(!is.na(V), V != "Valor")

    if (nrow(df) == 0) next

    geo <- identificar_coluna_dimensao(df, "geo")
    var <- identificar_coluna_dimensao(df, "variavel")

    if (is.na(geo$codigo) || is.na(geo$nome) || is.na(var$nome)) {
      message("Não foi possível identificar dimensões de município/variável no retorno SIDRA.")
      next
    }

    long <- df |>
      dplyr::transmute(
        codigo_ibge = suppressWarnings(as.integer(.data[[geo$codigo]])),
        municipio_censo = limpar_nome_municipio(.data[[geo$nome]]),
        indicador = as.character(.data[[var$nome]]),
        indicador_norm = normalizar_texto(indicador),
        valor = parse_numero(V)
      ) |>
      dplyr::filter(
        !is.na(codigo_ibge),
        stringr::str_starts(as.character(codigo_ibge), "51"),
        !is.na(valor)
      )

    if (nrow(long) == 0) next

    resumo <- long |>
      dplyr::mutate(
        tipo = dplyr::case_when(
          stringr::str_detect(indicador_norm, "VARIACAO ABSOLUTA") ~ "variacao_abs_2010_2022",
          stringr::str_detect(indicador_norm, "POPULACAO RESIDENTE") & !stringr::str_detect(indicador_norm, "VARIACAO") ~ "pop_2022",
          TRUE ~ "outro"
        )
      ) |>
      dplyr::filter(tipo %in% c("pop_2022", "variacao_abs_2010_2022")) |>
      dplyr::group_by(codigo_ibge, municipio_censo, tipo) |>
      dplyr::summarise(valor = dplyr::first(valor[!is.na(valor)]), .groups = "drop") |>
      tidyr::pivot_wider(names_from = tipo, values_from = valor)

    if (!"pop_2022" %in% names(resumo)) resumo$pop_2022 <- NA_real_
    if (!"variacao_abs_2010_2022" %in% names(resumo)) resumo$variacao_abs_2010_2022 <- NA_real_

    saida <- resumo |>
      dplyr::mutate(
        pop_2010 = dplyr::if_else(!is.na(pop_2022) & !is.na(variacao_abs_2010_2022), pop_2022 - variacao_abs_2010_2022, NA_real_)
      ) |>
      dplyr::filter(!is.na(pop_2022), !is.na(pop_2010), pop_2022 > 0, pop_2010 > 0) |>
      dplyr::select(codigo_ibge, municipio_censo, pop_2010, pop_2022, variacao_abs_2010_2022)

    if (nrow(saida) > 0) {
      message("SIDRA 4709 processada com sucesso. Municípios MT identificados: ", dplyr::n_distinct(saida$codigo_ibge))
      return(saida)
    }
  }

  tibble::tibble()
}

# ------------------------------------------------------------
# Leitura defensiva de arquivos locais — fallback
# ------------------------------------------------------------
padronizar_censo <- function(df, arquivo = "", aba = "") {
  if (is.null(df) || nrow(df) == 0) return(tibble::tibble())
  df <- df |> janitor::clean_names()
  nomes <- names(df)

  col_codigo <- nomes[stringr::str_detect(nomes, "codigo.*ibge|cod.*ibge|cod.*municipio|geocod|id_municipio|municipio_codigo|cod")]
  col_municipio <- nomes[stringr::str_detect(nomes, "^municipio$|nome.*municipio|municipio_nome|localidade|nome")]
  col_ano <- nomes[stringr::str_detect(nomes, "^ano$|periodo|year")]
  col_pop <- nomes[stringr::str_detect(nomes, "populacao|pop_residente|residentes|valor|total")]
  col_anos <- nomes[nomes %in% c("x2010", "x2022", "2010", "2022", "ano_2010", "ano_2022") |
                      stringr::str_detect(nomes, "(^|x|ano_)2010$|(^|x|ano_)2022$")]

  saida <- tibble::tibble()

  if (length(col_codigo) > 0 && length(col_municipio) > 0 && length(col_anos) > 0) {
    codigo <- col_codigo[1]
    municipio <- col_municipio[1]
    saida <- df |>
      dplyr::select(dplyr::all_of(c(codigo, municipio, col_anos))) |>
      tidyr::pivot_longer(cols = dplyr::all_of(col_anos), names_to = "ano", values_to = "populacao") |>
      dplyr::mutate(
        ano = suppressWarnings(as.integer(stringr::str_extract(ano, "2010|2022"))),
        codigo_ibge = suppressWarnings(as.integer(.data[[codigo]])),
        municipio = stringr::str_squish(as.character(.data[[municipio]])),
        populacao = parse_numero(populacao)
      ) |>
      dplyr::select(codigo_ibge, municipio, ano, populacao)
  } else if (length(col_codigo) > 0 && length(col_municipio) > 0 && length(col_pop) > 0) {
    ano_arquivo <- extrair_ano_do_nome(arquivo)
    codigo <- col_codigo[1]
    municipio <- col_municipio[1]
    pop <- col_pop[1]
    ano_col <- if (length(col_ano) > 0) col_ano[1] else NA_character_

    saida <- df |>
      dplyr::mutate(
        codigo_ibge = suppressWarnings(as.integer(.data[[codigo]])),
        municipio = stringr::str_squish(as.character(.data[[municipio]])),
        populacao = parse_numero(.data[[pop]]),
        ano = if (!is.na(ano_col)) suppressWarnings(as.integer(parse_numero(.data[[ano_col]]))) else ano_arquivo
      ) |>
      dplyr::select(codigo_ibge, municipio, ano, populacao)
  }

  if (nrow(saida) == 0) return(tibble::tibble())

  saida |>
    dplyr::mutate(
      codigo_ibge = suppressWarnings(as.integer(codigo_ibge)),
      municipio = stringr::str_squish(as.character(municipio)),
      ano = suppressWarnings(as.integer(ano)),
      populacao = suppressWarnings(as.numeric(populacao)),
      fonte_arquivo = basename(arquivo),
      fonte_aba = aba
    ) |>
    dplyr::filter(!is.na(codigo_ibge), stringr::str_starts(as.character(codigo_ibge), "51"),
                  ano %in% c(2010, 2022), !is.na(populacao), populacao > 0) |>
    dplyr::distinct(codigo_ibge, ano, .keep_all = TRUE)
}

ler_arquivo_censo <- function(arquivo) {
  ext <- tolower(tools::file_ext(arquivo))
  message("Lendo arquivo de Censo/intercensitário: ", basename(arquivo))

  if (ext %in% c("csv", "txt")) {
    tentativa <- tryCatch(readr::read_csv(arquivo, show_col_types = FALSE, locale = readr::locale(encoding = "UTF-8")), error = function(e) NULL)
    if (is.null(tentativa)) {
      tentativa <- tryCatch(readr::read_delim(arquivo, delim = ";", show_col_types = FALSE, locale = readr::locale(encoding = "Latin1")), error = function(e) NULL)
    }
    return(padronizar_censo(tentativa, arquivo = arquivo, aba = "arquivo_texto"))
  }

  if (ext %in% c("xls", "xlsx")) {
    abas <- tryCatch(readxl::excel_sheets(arquivo), error = function(e) character())
    if (length(abas) == 0) return(tibble::tibble())
    return(purrr::map_dfr(abas, function(aba) {
      df1 <- tryCatch(readxl::read_excel(arquivo, sheet = aba, col_names = TRUE), error = function(e) NULL)
      saida <- padronizar_censo(df1, arquivo = arquivo, aba = aba)
      if (nrow(saida) > 0) return(saida)
      df2 <- tryCatch(readxl::read_excel(arquivo, sheet = aba, col_names = FALSE), error = function(e) NULL)
      padronizar_censo(df2, arquivo = arquivo, aba = aba)
    }))
  }

  tibble::tibble()
}

# ------------------------------------------------------------
# 1) Tenta API SIDRA. 2) Se falhar, tenta arquivos locais. 3) Se falhar, simula.
# ------------------------------------------------------------
censo_api_wide <- baixar_sidra_4709()

if (nrow(censo_api_wide) > 0) {
  censo_real <- censo_api_wide |>
    dplyr::left_join(dim_municipio, by = "codigo_ibge") |>
    dplyr::mutate(
      municipio = dplyr::coalesce(municipio, municipio_censo),
      regiao_saude = dplyr::coalesce(regiao_saude, "Não informado"),
      macrorregiao = dplyr::coalesce(macrorregiao, "Não informado"),
      polo_regional = dplyr::coalesce(polo_regional, ""),
      fator_economico = dplyr::coalesce(fator_economico, "outro")
    ) |>
    dplyr::select(codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico,
                  pop_2010, pop_2022, variacao_abs_2010_2022)

  censo_real_long <- censo_real |>
    tidyr::pivot_longer(cols = c(pop_2010, pop_2022), names_to = "ano", values_to = "populacao") |>
    dplyr::mutate(
      ano = suppressWarnings(as.integer(stringr::str_extract(ano, "2010|2022"))),
      dado_simulado = FALSE,
      fonte = "IBGE/SIDRA API - Censo Demográfico 2022, Tabela 4709; 2010 compatibilizado pela variação absoluta",
      fonte_arquivo = "API SIDRA 4709",
      fonte_aba = "API"
    ) |>
    dplyr::select(codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico,
                  ano, populacao, dado_simulado, fonte, fonte_arquivo, fonte_aba)

  faltantes <- dim_municipio |>
    dplyr::anti_join(censo_real |> dplyr::distinct(codigo_ibge), by = "codigo_ibge")

  if (nrow(faltantes) > 0) {
    message("Municípios da base municipal sem correspondência na Tabela 4709: ", nrow(faltantes), ". Criando complemento analítico sinalizado.")
    complemento <- faltantes |>
      dplyr::mutate(taxa_backcast = 0.012) |>
      tidyr::crossing(ano = c(2010L, 2022L)) |>
      dplyr::mutate(
        anos_retro = ano_ultima - ano,
        populacao = round(pop_ultima / ((1 + taxa_backcast) ^ anos_retro)),
        dado_simulado = TRUE,
        fonte = "Complemento analítico para município ausente na Tabela 4709/SIDRA; validar territorialmente",
        fonte_arquivo = "API SIDRA 4709 + complemento",
        fonte_aba = "complemento"
      ) |>
      dplyr::select(codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico,
                    ano, populacao, dado_simulado, fonte, fonte_arquivo, fonte_aba)
    censo <- dplyr::bind_rows(censo_real_long, complemento)
  } else {
    censo <- censo_real_long
  }

  origem_censo <- "API_SIDRA_4709"
} else {
  arquivos_censo <- list.files(
    DIRS_RAW$censo_2010_2022,
    pattern = "\\.(csv|txt|xls|xlsx)$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  message("Arquivos de Censo encontrados localmente: ", length(arquivos_censo))

  censo_arquivo <- if (length(arquivos_censo) > 0) {
    purrr::map_dfr(arquivos_censo, ler_arquivo_censo)
  } else {
    tibble::tibble()
  }

  if (nrow(censo_arquivo) > 0) {
    censo <- censo_arquivo |>
      dplyr::left_join(dim_municipio, by = "codigo_ibge", suffix = c("_censo", "_base")) |>
      dplyr::mutate(
        municipio = dplyr::coalesce(municipio_base, municipio_censo),
        regiao_saude = dplyr::coalesce(regiao_saude, "Não informado"),
        macrorregiao = dplyr::coalesce(macrorregiao, "Não informado"),
        polo_regional = dplyr::coalesce(polo_regional, ""),
        fator_economico = dplyr::coalesce(fator_economico, "outro"),
        dado_simulado = FALSE,
        fonte = "Censo Demográfico/arquivo informado em data/raw/censo_2010_2022"
      ) |>
      dplyr::select(codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico,
                    ano, populacao, dado_simulado, fonte, fonte_arquivo, fonte_aba)
    origem_censo <- "ARQUIVO_LOCAL"
  } else {
    message("Censo 2010/2022 não encontrado via API nem arquivos locais. Gerando base intercensitária analítica provisória.")

    perfil_taxa <- function(fator, pop) {
      fator_norm <- normalizar_texto(fator)
      dplyr::case_when(
        stringr::str_detect(fator_norm, "AGRO|FRONTEIRA|LOGISTICA") ~ 0.030,
        stringr::str_detect(fator_norm, "CAPITAL|METROPOL") ~ 0.017,
        stringr::str_detect(fator_norm, "MINER") ~ 0.018,
        pop >= 150000 ~ 0.015,
        pop >= 70000 ~ 0.012,
        TRUE ~ 0.008
      )
    }

    censo <- dim_municipio |>
      dplyr::mutate(taxa_backcast = perfil_taxa(fator_economico, pop_ultima)) |>
      tidyr::crossing(ano = c(2010L, 2022L)) |>
      dplyr::mutate(
        anos_retro = ano_ultima - ano,
        populacao = round(pop_ultima / ((1 + taxa_backcast) ^ anos_retro)),
        dado_simulado = TRUE,
        fonte = "SIMULADO ANALÍTICO - substituir por Censo Demográfico 2010/2022 por município",
        fonte_arquivo = "",
        fonte_aba = ""
      ) |>
      dplyr::select(codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico,
                    ano, populacao, dado_simulado, fonte, fonte_arquivo, fonte_aba)
    origem_censo <- "SIMULADO"
  }
}

# ------------------------------------------------------------
# Indicadores intercensitários 2010–2022
# ------------------------------------------------------------
censo_2010_2022 <- censo |>
  dplyr::filter(ano %in% c(2010, 2022)) |>
  dplyr::group_by(codigo_ibge, ano) |>
  dplyr::slice_max(populacao, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::arrange(codigo_ibge, ano)

crescimento_municipal <- censo_2010_2022 |>
  dplyr::select(codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico, ano, populacao, dado_simulado, fonte) |>
  tidyr::pivot_wider(names_from = ano, values_from = populacao, names_prefix = "pop_") |>
  dplyr::mutate(
    pop_2010 = suppressWarnings(as.numeric(pop_2010)),
    pop_2022 = suppressWarnings(as.numeric(pop_2022)),
    crescimento_abs_2010_2022 = pop_2022 - pop_2010,
    crescimento_pct_2010_2022 = dplyr::if_else(pop_2010 > 0, 100 * (pop_2022 / pop_2010 - 1), NA_real_),
    taxa_media_anual_2010_2022 = dplyr::if_else(pop_2010 > 0 & pop_2022 > 0, ((pop_2022 / pop_2010)^(1/12) - 1) * 100, NA_real_),
    classificacao_intercensitaria = dplyr::case_when(
      is.na(crescimento_pct_2010_2022) ~ "Sem informação",
      crescimento_pct_2010_2022 >= 60 ~ "Crescimento muito acelerado",
      crescimento_pct_2010_2022 >= 35 ~ "Crescimento acelerado",
      crescimento_pct_2010_2022 >= 15 ~ "Crescimento moderado",
      crescimento_pct_2010_2022 >= 0 ~ "Crescimento baixo",
      TRUE ~ "Redução populacional"
    ),
    risco_validacao_projecao = dplyr::case_when(
      crescimento_pct_2010_2022 >= 60 ~ "Alta prioridade para validação da projeção municipal",
      crescimento_pct_2010_2022 >= 35 ~ "Atenção: crescimento intercensitário elevado",
      crescimento_pct_2010_2022 < 0 ~ "Atenção: redução populacional intercensitária",
      TRUE ~ "Sem alerta intercensitário relevante"
    ),
    dado_simulado = dplyr::coalesce(dado_simulado, TRUE),
    fonte = dplyr::coalesce(fonte, "Fonte não informada")
  ) |>
  dplyr::arrange(dplyr::desc(crescimento_pct_2010_2022))

crescimento_regional <- crescimento_municipal |>
  dplyr::group_by(regiao_saude, macrorregiao) |>
  dplyr::summarise(
    municipios = dplyr::n_distinct(codigo_ibge),
    pop_2010 = sum(pop_2010, na.rm = TRUE),
    pop_2022 = sum(pop_2022, na.rm = TRUE),
    crescimento_abs_2010_2022 = pop_2022 - pop_2010,
    crescimento_pct_2010_2022 = dplyr::if_else(pop_2010 > 0, 100 * (pop_2022 / pop_2010 - 1), NA_real_),
    taxa_media_anual_2010_2022 = dplyr::if_else(pop_2010 > 0 & pop_2022 > 0, ((pop_2022 / pop_2010)^(1/12) - 1) * 100, NA_real_),
    dado_simulado = any(dado_simulado, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    classificacao_intercensitaria = dplyr::case_when(
      is.na(crescimento_pct_2010_2022) ~ "Sem informação",
      crescimento_pct_2010_2022 >= 50 ~ "Crescimento regional muito acelerado",
      crescimento_pct_2010_2022 >= 30 ~ "Crescimento regional acelerado",
      crescimento_pct_2010_2022 >= 10 ~ "Crescimento regional moderado",
      crescimento_pct_2010_2022 >= 0 ~ "Crescimento regional baixo",
      TRUE ~ "Redução populacional regional"
    )
  ) |>
  dplyr::arrange(dplyr::desc(crescimento_pct_2010_2022))

qualidade_censo <- tibble::tibble(
  indicador = c(
    "origem_censo_2010_2022",
    "api_sidra_4709_utilizada",
    "arquivos_censo_encontrados",
    "municipios_censo_2010_2022",
    "municipios_com_2010",
    "municipios_com_2022",
    "municipios_com_ambos_os_anos",
    "municipios_com_dado_oficial_api_ou_arquivo",
    "municipios_com_complemento_analitico",
    "dado_censo_totalmente_simulado",
    "fonte_principal"
  ),
  valor = c(
    origem_censo,
    origem_censo == "API_SIDRA_4709",
    if (exists("arquivos_censo")) length(arquivos_censo) else 0,
    dplyr::n_distinct(censo_2010_2022$codigo_ibge),
    dplyr::n_distinct(censo_2010_2022$codigo_ibge[censo_2010_2022$ano == 2010]),
    dplyr::n_distinct(censo_2010_2022$codigo_ibge[censo_2010_2022$ano == 2022]),
    sum(censo_2010_2022 |> dplyr::distinct(codigo_ibge, ano) |> dplyr::count(codigo_ibge) |> dplyr::pull(n) >= 2),
    dplyr::n_distinct(censo_2010_2022$codigo_ibge[censo_2010_2022$dado_simulado == FALSE]),
    dplyr::n_distinct(censo_2010_2022$codigo_ibge[censo_2010_2022$dado_simulado == TRUE]),
    all(censo_2010_2022$dado_simulado, na.rm = TRUE),
    dplyr::first(censo_2010_2022$fonte)
  )
)

salvar_csv(censo_2010_2022, "censo_municipal_2010_2022.csv")
salvar_csv(crescimento_municipal, "crescimento_intercensitario_municipal.csv")
salvar_csv(crescimento_regional, "crescimento_intercensitario_regional.csv")
salvar_csv(qualidade_censo, "qualidade_censo_2010_2022.csv")

message("Tratamento/diagnóstico intercensitário concluído. Origem: ", origem_censo)
