# ============================================================
# Script 01 — Padronização territorial municipal
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
#
# Objetivo principal:
# - Resolver de forma explícita a compatibilidade territorial de Boa Esperança do Norte.
# - Usar 5101837 como código oficial analítico do sistema.
# - Converter 5100025 para 5101837 quando aparecer em bases brutas.
# - Gerar de/para e validação territorial.
# ============================================================
source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

COD_BEN_OFICIAL <- 5101837L
COD_BEN_ALIAS <- 5100025L
MUN_BEN_OFICIAL <- "Boa Esperança do Norte"

normalizar_codigo_municipio <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "[^0-9]", "")
  x[x == ""] <- NA_character_
  suppressWarnings(as.integer(x))
}

formatar_nome_municipio_mt <- function(x) {
  x <- stringr::str_squish(as.character(x))
  x <- stringr::str_replace_all(x, "\\s*[-–]\\s*MT$", "")
  x <- stringr::str_replace_all(x, "\\s*\\(MT\\)\\s*$", "")
  x <- stringr::str_squish(x)
  stringr::str_to_title(stringr::str_to_lower(x, locale = "pt_BR"), locale = "pt_BR")
}

padronizar_territorio_df <- function(df, col_codigo = "codigo_ibge", col_municipio = "municipio", contexto = "base") {
  if (is.null(df) || nrow(df) == 0) return(df)

  if (!col_codigo %in% names(df)) {
    if ("cod_ibge" %in% names(df)) col_codigo <- "cod_ibge" else df[[col_codigo]] <- NA_integer_
  }
  if (!col_municipio %in% names(df)) df[[col_municipio]] <- NA_character_

  df |>
    dplyr::mutate(
      .codigo_original_tmp = normalizar_codigo_municipio(.data[[col_codigo]]),
      .municipio_original_tmp = stringr::str_squish(as.character(.data[[col_municipio]])),
      .municipio_norm_tmp = normalizar_texto(.municipio_original_tmp),
      .ajuste_territorial_tmp = dplyr::case_when(
        .codigo_original_tmp == COD_BEN_ALIAS ~ "Código 5100025 convertido para 5101837 — Boa Esperança do Norte",
        .municipio_norm_tmp == normalizar_texto(MUN_BEN_OFICIAL) & .codigo_original_tmp != COD_BEN_OFICIAL ~ "Nome Boa Esperança do Norte padronizado para 5101837",
        TRUE ~ "Sem ajuste"
      ),
      .codigo_padronizado_tmp = dplyr::case_when(
        .codigo_original_tmp == COD_BEN_ALIAS ~ COD_BEN_OFICIAL,
        .municipio_norm_tmp == normalizar_texto(MUN_BEN_OFICIAL) & .codigo_original_tmp != COD_BEN_OFICIAL ~ COD_BEN_OFICIAL,
        TRUE ~ .codigo_original_tmp
      ),
      .municipio_padronizado_tmp = dplyr::case_when(
        .codigo_padronizado_tmp == COD_BEN_OFICIAL ~ MUN_BEN_OFICIAL,
        TRUE ~ formatar_nome_municipio_mt(.municipio_original_tmp)
      )
    ) |>
    dplyr::mutate(
      !!col_codigo := .codigo_padronizado_tmp,
      !!col_municipio := .municipio_padronizado_tmp,
      ajuste_territorial = .ajuste_territorial_tmp,
      codigo_ibge_original = .codigo_original_tmp,
      municipio_original = .municipio_original_tmp
    ) |>
    dplyr::select(-.codigo_original_tmp, -.municipio_original_tmp, -.municipio_norm_tmp, -.codigo_padronizado_tmp, -.municipio_padronizado_tmp, -.ajuste_territorial_tmp)
}

gerar_de_para_municipios <- function(df, contexto = "base") {
  if (is.null(df) || nrow(df) == 0 || !"ajuste_territorial" %in% names(df)) {
    return(tibble::tibble(
      cod_ibge_original = integer(), municipio_original = character(),
      cod_ibge_padronizado = integer(), municipio_padronizado = character(),
      tipo_ajuste = character(), observacao = character(), contexto = character()
    ))
  }

  df |>
    dplyr::filter(!is.na(codigo_ibge_original), ajuste_territorial != "Sem ajuste") |>
    dplyr::transmute(
      cod_ibge_original = as.integer(codigo_ibge_original),
      municipio_original = as.character(municipio_original),
      cod_ibge_padronizado = as.integer(codigo_ibge),
      municipio_padronizado = as.character(municipio),
      tipo_ajuste = ajuste_territorial,
      observacao = "Padronização territorial automática aplicada antes da modelagem.",
      contexto = contexto
    ) |>
    dplyr::distinct()
}

deduplicar_municipios_ano <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)
  chaves <- c("codigo_ibge", "municipio", "ano")
  if (!all(chaves %in% names(df))) return(df)

  extras <- setdiff(names(df), c(chaves, "populacao"))

  df |>
    dplyr::arrange(codigo_ibge, ano, dplyr::desc(populacao)) |>
    dplyr::group_by(codigo_ibge, municipio, ano) |>
    dplyr::summarise(
      populacao = suppressWarnings(max(as.numeric(populacao), na.rm = TRUE)),
      dplyr::across(dplyr::all_of(extras), ~dplyr::first(.x[!is.na(.x)])),
      .groups = "drop"
    ) |>
    dplyr::mutate(populacao = dplyr::if_else(is.infinite(populacao), NA_real_, populacao))
}

# Validação inicial com a regionalização, quando existente.
regionalizacao_path <- file.path(DIRS_RAW$regionalizacao, "regionalizacao_mt.csv")
if (file.exists(regionalizacao_path)) {
  reg <- readr::read_csv(regionalizacao_path, show_col_types = FALSE) |>
    janitor::clean_names()
  if (!"codigo_ibge" %in% names(reg) && "cod_ibge" %in% names(reg)) reg$codigo_ibge <- reg$cod_ibge
  if (!"municipio" %in% names(reg)) reg$municipio <- NA_character_
  reg_pad <- padronizar_territorio_df(reg, "codigo_ibge", "municipio", "regionalizacao")
  depara <- gerar_de_para_municipios(reg_pad, "regionalizacao")
  readr::write_csv(depara, file.path(PATH_PROCESSED, "de_para_municipios.csv"), na = "")

  validacao <- tibble::tibble(
    total_municipios_entrada = dplyr::n_distinct(reg$codigo_ibge),
    total_municipios_saida = dplyr::n_distinct(reg_pad$codigo_ibge),
    duplicidades_encontradas = sum(duplicated(reg_pad$codigo_ibge)),
    codigos_corrigidos = nrow(depara),
    municipios_sem_regionalizacao = sum(is.na(reg_pad$regiao_saude) | stringr::str_squish(as.character(reg_pad$regiao_saude)) == ""),
    municipios_com_regionalizacao = sum(!(is.na(reg_pad$regiao_saude) | stringr::str_squish(as.character(reg_pad$regiao_saude)) == "")),
    observacao = "Validação inicial da regionalização. A validação final é atualizada após a série municipal."
  )
  readr::write_csv(validacao, file.path(PATH_PROCESSED, "validacao_territorial.csv"), na = "")
} else {
  readr::write_csv(
    tibble::tibble(
      total_municipios_entrada = 0,
      total_municipios_saida = 0,
      duplicidades_encontradas = 0,
      codigos_corrigidos = 0,
      municipios_sem_regionalizacao = NA_integer_,
      municipios_com_regionalizacao = NA_integer_,
      observacao = "regionalizacao_mt.csv não encontrada em data/raw/regionalizacao/."
    ),
    file.path(PATH_PROCESSED, "validacao_territorial.csv"), na = ""
  )
  readr::write_csv(
    tibble::tibble(
      cod_ibge_original = integer(), municipio_original = character(),
      cod_ibge_padronizado = integer(), municipio_padronizado = character(),
      tipo_ajuste = character(), observacao = character(), contexto = character()
    ),
    file.path(PATH_PROCESSED, "de_para_municipios.csv"), na = ""
  )
}

message("Padronização territorial carregada. Boa Esperança do Norte = 5101837; alias 5100025 será convertido.")
