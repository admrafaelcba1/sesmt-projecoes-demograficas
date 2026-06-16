# ============================================================
# Sistema de Projeções Demográficas e Pressão Assistencial
# SES/MT — Arquitetura híbrida R + Python/Streamlit
# Script 02b — Tratar IBGE Revisão 2024 — Tabela 3 grupos etários específicos
# ============================================================

if (!exists("PATH_PROCESSED")) {
  source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")
}

arquivo_tab3 <- file.path(
  DIRS_RAW$ibge_projecao_uf,
  "projecoes_2024_tab3_grupos_etarios_especificos.xlsx"
)

arquivo_saida <- "projecao_mt_ibge_grupos_etarios_2026_2041.csv"
arquivo_saida_indicadores <- "indicadores_ciclos_vida_mt_2026_2041.csv"

normalizar_nome_coluna <- function(x) {
  x |>
    as.character() |>
    stringr::str_squish() |>
    stringi::stri_trans_general("Latin-ASCII") |>
    stringr::str_to_upper()
}

pegar_coluna <- function(nomes, candidatos) {
  nomes_norm <- normalizar_nome_coluna(nomes)
  cand_norm <- normalizar_nome_coluna(candidatos)
  idx <- which(nomes_norm %in% cand_norm)
  if (length(idx) == 0) return(NA_character_)
  nomes[idx[1]]
}

num <- function(x) {
  suppressWarnings(as.numeric(gsub(",", ".", as.character(x))))
}

perc <- function(x) {
  v <- num(x)
  dplyr::if_else(!is.na(v) & v <= 1.5, v * 100, v)
}

safe_div <- function(a, b) {
  dplyr::if_else(is.na(b) | b == 0, NA_real_, a / b)
}

gerar_fallback <- function(motivo) {
  message(motivo)
  message("Gerando base derivada da Tabela 1 já processada, quando disponível.")

  caminho_tab1 <- file.path(PATH_PROCESSED, "projecao_mt_ibge_2026_2041.csv")
  if (file.exists(caminho_tab1)) {
    base <- readr::read_csv(caminho_tab1, show_col_types = FALSE)

    grupos <- base |>
      dplyr::mutate(
        ano = as.integer(.data$ano),
        codigo_uf = 51L,
        sigla = "MT",
        local = "Mato Grosso",
        populacao_total = as.numeric(.data$populacao_total),
        pop_0_1 = NA_real_,
        pop_0_4 = NA_real_,
        pop_0_14 = dplyr::coalesce(as.numeric(.data$pop_0_14), round(.data$populacao_total * 0.21)),
        pop_15_17 = NA_real_,
        pop_18_21 = NA_real_,
        pop_15_59 = dplyr::coalesce(as.numeric(.data$pop_15_59), round(.data$populacao_total * 0.62)),
        pop_15_64 = NA_real_,
        pop_60mais = as.numeric(.data$pop_60mais),
        pop_65mais = NA_real_,
        pop_80mais = as.numeric(.data$pop_80mais),
        perc_0_14 = safe_div(.data$pop_0_14, .data$populacao_total) * 100,
        perc_15_59 = safe_div(.data$pop_15_59, .data$populacao_total) * 100,
        perc_60mais = safe_div(.data$pop_60mais, .data$populacao_total) * 100,
        perc_80mais = safe_div(.data$pop_80mais, .data$populacao_total) * 100,
        razao_dependencia_total = safe_div(.data$pop_0_14 + .data$pop_60mais, .data$pop_15_59) * 100,
        razao_dependencia_idosos = safe_div(.data$pop_60mais, .data$pop_15_59) * 100,
        indice_envelhecimento_60 = safe_div(.data$pop_60mais, .data$pop_0_14) * 100,
        dado_simulado = TRUE,
        fonte = "DERIVADO - Tabela 1 IBGE processada; substituir/validar com Tabela 3 grupos etários específicos"
      ) |>
      dplyr::filter(.data$ano %in% ANOS_PROJECAO) |>
      dplyr::select(
        ano, codigo_uf, sigla, local, populacao_total,
        pop_0_1, pop_0_4, pop_0_14, pop_15_17, pop_18_21, pop_15_59,
        pop_15_64, pop_60mais, pop_65mais, pop_80mais,
        perc_0_14, perc_15_59, perc_60mais, perc_80mais,
        razao_dependencia_total, razao_dependencia_idosos, indice_envelhecimento_60,
        dado_simulado, fonte
      )
  } else {
    grupos <- tibble::tibble(
      ano = ANOS_PROJECAO,
      codigo_uf = 51L,
      sigla = "MT",
      local = "Mato Grosso",
      populacao_total = NA_real_,
      pop_0_1 = NA_real_, pop_0_4 = NA_real_, pop_0_14 = NA_real_,
      pop_15_17 = NA_real_, pop_18_21 = NA_real_, pop_15_59 = NA_real_, pop_15_64 = NA_real_,
      pop_60mais = NA_real_, pop_65mais = NA_real_, pop_80mais = NA_real_,
      perc_0_14 = NA_real_, perc_15_59 = NA_real_, perc_60mais = NA_real_, perc_80mais = NA_real_,
      razao_dependencia_total = NA_real_, razao_dependencia_idosos = NA_real_, indice_envelhecimento_60 = NA_real_,
      dado_simulado = TRUE,
      fonte = "SIMULADO - Tabela 3 do IBGE não encontrada"
    )
  }

  indicadores <- grupos |>
    dplyr::transmute(
      ano,
      populacao_total,
      participacao_criancas_adolescentes_0_14 = perc_0_14,
      participacao_adultos_15_59 = perc_15_59,
      participacao_idosos_60mais = perc_60mais,
      participacao_longevos_80mais = perc_80mais,
      razao_dependencia_total,
      razao_dependencia_idosos,
      indice_envelhecimento_60,
      alerta_ciclo_vida = dplyr::case_when(
        !is.na(indice_envelhecimento_60) & indice_envelhecimento_60 >= 100 ~ "Transição demográfica avançada: idosos 60+ superam ou se aproximam da população 0-14.",
        !is.na(perc_60mais) & perc_60mais >= 18 ~ "Envelhecimento relevante: ampliar atenção a crônicos, reabilitação e linha da pessoa idosa.",
        TRUE ~ "Monitorar mudanças na estrutura etária."
      ),
      dado_simulado,
      fonte
    )

  salvar_csv(grupos, arquivo_saida)
  salvar_csv(indicadores, arquivo_saida_indicadores)
  invisible(grupos)
}

if (!file.exists(arquivo_tab3)) {
  gerar_fallback(
    paste0(
      "Tabela 3 do IBGE não encontrada em ", arquivo_tab3,
      ". Salve o arquivo como projecoes_2024_tab3_grupos_etarios_especificos.xlsx para usar a base oficial."
    )
  )
} else {
  message("Lendo Tabela 3 oficial do IBGE: ", arquivo_tab3)

  abas <- readxl::excel_sheets(arquivo_tab3)
  aba <- abas[stringr::str_detect(normalizar_nome_coluna(abas), "GRUPO")][1]
  if (is.na(aba)) aba <- abas[1]
  message("Aba selecionada: ", aba)

  raw <- readxl::read_excel(
    arquivo_tab3,
    sheet = aba,
    skip = 6,
    col_names = TRUE,
    .name_repair = "unique"
  )

  nomes <- names(raw)
  col_ano <- pegar_coluna(nomes, c("ANO"))
  col_cod <- pegar_coluna(nomes, c("CÓD.", "COD.", "COD", "CÓD"))
  col_sigla <- pegar_coluna(nomes, c("SIGLA"))
  col_local <- pegar_coluna(nomes, c("LOCAL", "LUGAR", "UF"))

  obrigatorias <- c(col_ano, col_cod, col_sigla, col_local)
  if (any(is.na(obrigatorias))) {
    gerar_fallback("Não foi possível identificar as colunas básicas da Tabela 3. Verifique o formato da planilha.")
  } else {
    # Colunas populacionais oficiais da Tabela 3.
    col_pop_total <- pegar_coluna(nomes, c("POP_T"))
    col_pop_0_1 <- pegar_coluna(nomes, c("0-1_T"))
    col_pop_0_4 <- pegar_coluna(nomes, c("0-4_T"))
    col_pop_0_14 <- pegar_coluna(nomes, c("0-14_T"))
    col_pop_15_17 <- pegar_coluna(nomes, c("15-17_T"))
    col_pop_18_21 <- pegar_coluna(nomes, c("18-21_T"))
    col_pop_15_59 <- pegar_coluna(nomes, c("15-59_T"))
    col_pop_15_64 <- pegar_coluna(nomes, c("15-64_T"))
    col_pop_60 <- pegar_coluna(nomes, c("60+_T", "60+ T"))
    col_pop_65 <- pegar_coluna(nomes, c("65+_T", "65+ T"))
    col_pop_80 <- pegar_coluna(nomes, c("80+_T", "80+ T"))

    col_p_0_14 <- pegar_coluna(nomes, c("P_0-14_T"))
    col_p_15_59 <- pegar_coluna(nomes, c("P_15-59_T"))
    col_p_60 <- pegar_coluna(nomes, c("P_60+_T"))
    col_p_80 <- pegar_coluna(nomes, c("P_80+_T"))

    if (any(is.na(c(col_pop_total, col_pop_0_14, col_pop_15_59, col_pop_60, col_pop_80)))) {
      gerar_fallback("A Tabela 3 foi encontrada, mas faltam colunas centrais de grupos etários. Gerando base derivada.")
    } else {
      grupos <- raw |>
        dplyr::mutate(
          ano = as.integer(num(.data[[col_ano]])),
          codigo_uf = as.integer(num(.data[[col_cod]])),
          sigla = as.character(.data[[col_sigla]]),
          local = as.character(.data[[col_local]])
        ) |>
        dplyr::filter(
          .data$ano %in% ANOS_PROJECAO,
          normalizar_texto(.data$local) == normalizar_texto(UF_ANALISE) |
            normalizar_texto(.data$sigla) == normalizar_texto(SIGLA_UF_ANALISE) |
            .data$codigo_uf == 51L
        ) |>
        dplyr::transmute(
          ano,
          codigo_uf = 51L,
          sigla = "MT",
          local = "Mato Grosso",
          populacao_total = round(num(.data[[col_pop_total]])),
          pop_0_1 = if (!is.na(col_pop_0_1)) round(num(.data[[col_pop_0_1]])) else NA_real_,
          pop_0_4 = if (!is.na(col_pop_0_4)) round(num(.data[[col_pop_0_4]])) else NA_real_,
          pop_0_14 = round(num(.data[[col_pop_0_14]])),
          pop_15_17 = if (!is.na(col_pop_15_17)) round(num(.data[[col_pop_15_17]])) else NA_real_,
          pop_18_21 = if (!is.na(col_pop_18_21)) round(num(.data[[col_pop_18_21]])) else NA_real_,
          pop_15_59 = round(num(.data[[col_pop_15_59]])),
          pop_15_64 = if (!is.na(col_pop_15_64)) round(num(.data[[col_pop_15_64]])) else NA_real_,
          pop_60mais = round(num(.data[[col_pop_60]])),
          pop_65mais = if (!is.na(col_pop_65)) round(num(.data[[col_pop_65]])) else NA_real_,
          pop_80mais = round(num(.data[[col_pop_80]])),
          perc_0_14 = if (!is.na(col_p_0_14)) perc(.data[[col_p_0_14]]) else safe_div(pop_0_14, populacao_total) * 100,
          perc_15_59 = if (!is.na(col_p_15_59)) perc(.data[[col_p_15_59]]) else safe_div(pop_15_59, populacao_total) * 100,
          perc_60mais = if (!is.na(col_p_60)) perc(.data[[col_p_60]]) else safe_div(pop_60mais, populacao_total) * 100,
          perc_80mais = if (!is.na(col_p_80)) perc(.data[[col_p_80]]) else safe_div(pop_80mais, populacao_total) * 100,
          razao_dependencia_total = safe_div(pop_0_14 + dplyr::coalesce(pop_65mais, pop_60mais), dplyr::coalesce(pop_15_64, pop_15_59)) * 100,
          razao_dependencia_idosos = safe_div(dplyr::coalesce(pop_65mais, pop_60mais), dplyr::coalesce(pop_15_64, pop_15_59)) * 100,
          indice_envelhecimento_60 = safe_div(pop_60mais, pop_0_14) * 100,
          dado_simulado = FALSE,
          fonte = "IBGE - Projeções da População Revisão 2024 - Tabela 3 grupos etários específicos"
        ) |>
        dplyr::arrange(.data$ano)

      if (nrow(grupos) == 0) {
        gerar_fallback("Nenhuma linha de Mato Grosso foi identificada na Tabela 3. Gerando base derivada.")
      } else {
        indicadores <- grupos |>
          dplyr::transmute(
            ano,
            populacao_total,
            participacao_criancas_adolescentes_0_14 = perc_0_14,
            participacao_adultos_15_59 = perc_15_59,
            participacao_idosos_60mais = perc_60mais,
            participacao_longevos_80mais = perc_80mais,
            razao_dependencia_total,
            razao_dependencia_idosos,
            indice_envelhecimento_60,
            alerta_ciclo_vida = dplyr::case_when(
              indice_envelhecimento_60 >= 100 ~ "Transição demográfica avançada: idosos 60+ superam ou se aproximam da população 0-14.",
              perc_60mais >= 18 ~ "Envelhecimento relevante: ampliar atenção a crônicos, reabilitação e linha da pessoa idosa.",
              TRUE ~ "Monitorar mudanças na estrutura etária."
            ),
            dado_simulado,
            fonte
          )

        salvar_csv(grupos, arquivo_saida)
        salvar_csv(indicadores, arquivo_saida_indicadores)
        message("Tratamento concluído com base oficial da Tabela 3 do IBGE.")
      }
    }
  }
}
