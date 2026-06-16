# ============================================================
# Script 02d — Tratar IBGE Projeções 2024: Tabela 5
# Tábuas de Mortalidade por sexo e idade quinquenal
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
# ============================================================

if (!exists("PATH_PROCESSED")) {
  source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")
}

arquivo_tab5 <- file.path(DIRS_RAW$ibge_projecao_uf, "projecoes_2024_tab5_tabuas_mortalidade.xlsx")

# ------------------------------------------------------------
# Utilitários locais
# ------------------------------------------------------------
limpar_numero <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "\\.", "")
  x <- stringr::str_replace_all(x, ",", ".")
  suppressWarnings(as.numeric(x))
}

primeiro_valor <- function(df, sexo_alvo, idade_alvo, coluna) {
  if (!coluna %in% names(df)) return(NA_real_)
  valor <- df |>
    dplyr::filter(.data$sexo == sexo_alvo, .data$idade == idade_alvo) |>
    dplyr::pull(dplyr::all_of(coluna))
  if (length(valor) == 0) return(NA_real_)
  as.numeric(valor[1])
}

criar_tabua_simulada <- function() {
  message("Tabela 5 oficial não encontrada ou não interpretada. Gerando base derivada/simulada demonstrativa.")

  anos <- ANOS_PROJECAO
  sexos <- c("Mulheres", "Homens", "Ambos")
  idades <- c(0, 1, seq(5, 90, by = 5))

  base <- tidyr::expand_grid(ano = anos, sexo = sexos, idade = idades) |>
    dplyr::mutate(
      intervalo_idade = dplyr::case_when(
        idade == 0 ~ "1",
        idade == 1 ~ "4",
        idade == 90 ~ "+",
        TRUE ~ "5"
      ),
      ajuste_sexo = dplyr::case_when(
        sexo == "Mulheres" ~ 4.2,
        sexo == "Homens" ~ -3.5,
        TRUE ~ 0
      ),
      esperanca_vida_ex = pmax(2, 77.8 + ajuste_sexo + 0.11 * (ano - 2026) - 0.92 * idade),
      sobreviventes_lx = pmax(0, 100000 * exp(-0.00017 * idade^2.05) * (1 + 0.0015 * (ano - 2026))),
      prob_morte_nqx = pmin(1, pmax(0.0001, 0.0002 + (idade / 105)^3.2 + ifelse(sexo == "Homens", 0.002, 0))),
      taxa_mortalidade_nmx = pmax(0.00005, prob_morte_nqx / 5),
      obitos_ndx = sobreviventes_lx * prob_morte_nqx,
      anos_pessoa_nlx = sobreviventes_lx * pmax(1, ifelse(idade == 1, 4, ifelse(idade == 0, 1, 5))),
      prob_sobrevivencia_sx = pmax(0, 1 - prob_morte_nqx),
      total_anos_tx = sobreviventes_lx * esperanca_vida_ex,
      dado_simulado = TRUE,
      fonte = "DERIVADO/SIMULADO - substituir pela Tabela 5 oficial do IBGE"
    ) |>
    dplyr::select(
      ano, sexo, idade, intervalo_idade,
      taxa_mortalidade_nmx, prob_morte_nqx, sobreviventes_lx,
      obitos_ndx, anos_pessoa_nlx, prob_sobrevivencia_sx,
      total_anos_tx, esperanca_vida_ex, dado_simulado, fonte
    )

  resumo <- base |>
    dplyr::group_by(ano, sexo) |>
    dplyr::summarise(
      e0 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 0, "esperanca_vida_ex"),
      e60 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 60, "esperanca_vida_ex"),
      e65 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 65, "esperanca_vida_ex"),
      e70 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 70, "esperanca_vida_ex"),
      e75 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 75, "esperanca_vida_ex"),
      e80 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 80, "esperanca_vida_ex"),
      e85 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 85, "esperanca_vida_ex"),
      e90 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 90, "esperanca_vida_ex"),
      lx60 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 60, "sobreviventes_lx"),
      lx80 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 80, "sobreviventes_lx"),
      lx90 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 90, "sobreviventes_lx"),
      q60 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 60, "prob_morte_nqx"),
      q80 = primeiro_valor(dplyr::cur_data_all(), sexo[1], 80, "prob_morte_nqx"),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      prob_sobrevivencia_60_80 = dplyr::if_else(lx60 > 0, 100 * lx80 / lx60, NA_real_),
      prob_sobrevivencia_60_90 = dplyr::if_else(lx60 > 0, 100 * lx90 / lx60, NA_real_),
      dado_simulado = TRUE,
      fonte = "DERIVADO/SIMULADO - substituir pela Tabela 5 oficial do IBGE"
    )

  salvar_csv(base, "tabuas_mortalidade_mt_2026_2041.csv")
  salvar_csv(resumo, "indicadores_longevidade_mt_2026_2041.csv")
  invisible(list(tabua = base, resumo = resumo))
}

# ------------------------------------------------------------
# Leitura da Tabela 5 oficial
# ------------------------------------------------------------
if (!file.exists(arquivo_tab5)) {
  criar_tabua_simulada()
} else {
  message("Lendo Tabela 5 oficial do IBGE: ", arquivo_tab5)

  bruto <- tryCatch(
    readxl::read_excel(arquivo_tab5, sheet = 1, skip = 5, .name_repair = "unique"),
    error = function(e) {
      message("Falha ao ler a Tabela 5: ", conditionMessage(e))
      NULL
    }
  )

  if (is.null(bruto) || nrow(bruto) == 0) {
    criar_tabua_simulada()
  } else {
    names(bruto) <- janitor::make_clean_names(names(bruto))

    # Nomes esperados após make_clean_names:
    # idade, intervalo_de_idade, sexo, ano, cod, sigla, local, n_mx, n_ax, nqx, lx, ndx, n_lx, sx, tx, ex
    possiveis <- names(bruto)
    coluna_cod <- dplyr::case_when(
      "cod" %in% possiveis ~ "cod",
      "cod_" %in% possiveis ~ "cod_",
      "cod_2" %in% possiveis ~ "cod_2",
      TRUE ~ "cod"
    )

    if (!all(c("idade", "sexo", "ano", "sigla", "local") %in% names(bruto))) {
      message("Estrutura inesperada na Tabela 5. Colunas lidas: ", paste(names(bruto), collapse = ", "))
      criar_tabua_simulada()
    } else {
      tabua <- bruto |>
        dplyr::mutate(
          idade = limpar_numero(.data$idade),
          intervalo_idade = as.character(.data$intervalo_de_idade),
          sexo = stringr::str_squish(as.character(.data$sexo)),
          ano = as.integer(limpar_numero(.data$ano)),
          codigo = if (coluna_cod %in% names(bruto)) limpar_numero(.data[[coluna_cod]]) else NA_real_,
          sigla = stringr::str_squish(as.character(.data$sigla)),
          local = stringr::str_squish(as.character(.data$local)),
          taxa_mortalidade_nmx = if ("n_mx" %in% names(bruto)) limpar_numero(.data$n_mx) else if ("nmx" %in% names(bruto)) limpar_numero(.data$nmx) else NA_real_,
          prob_morte_nqx = if ("nqx" %in% names(bruto)) limpar_numero(.data$nqx) else NA_real_,
          sobreviventes_lx = if ("lx" %in% names(bruto)) limpar_numero(.data$lx) else NA_real_,
          obitos_ndx = if ("ndx" %in% names(bruto)) limpar_numero(.data$ndx) else NA_real_,
          anos_pessoa_nlx = if ("n_lx" %in% names(bruto)) limpar_numero(.data$n_lx) else if ("nlx" %in% names(bruto)) limpar_numero(.data$nlx) else NA_real_,
          prob_sobrevivencia_sx = if ("sx" %in% names(bruto)) limpar_numero(.data$sx) else NA_real_,
          total_anos_tx = if ("tx" %in% names(bruto)) limpar_numero(.data$tx) else NA_real_,
          esperanca_vida_ex = if ("ex" %in% names(bruto)) limpar_numero(.data$ex) else NA_real_
        ) |>
        dplyr::filter(
          .data$sigla == SIGLA_UF_ANALISE,
          .data$ano %in% ANOS_PROJECAO,
          !is.na(.data$idade),
          !is.na(.data$esperanca_vida_ex)
        ) |>
        dplyr::select(
          ano, sexo, idade, intervalo_idade,
          taxa_mortalidade_nmx, prob_morte_nqx, sobreviventes_lx,
          obitos_ndx, anos_pessoa_nlx, prob_sobrevivencia_sx,
          total_anos_tx, esperanca_vida_ex
        ) |>
        dplyr::mutate(
          dado_simulado = FALSE,
          fonte = "IBGE - Projeções da População Revisão 2024 - Tabela 5 tábuas de mortalidade"
        ) |>
        dplyr::arrange(ano, sexo, idade)

      if (nrow(tabua) == 0) {
        message("Nenhuma linha de Mato Grosso foi identificada na Tabela 5. Gerando derivação/simulação.")
        criar_tabua_simulada()
      } else {
        resumo <- tabua |>
          dplyr::group_by(ano, sexo) |>
          dplyr::summarise(
            e0 = esperanca_vida_ex[idade == 0][1],
            e60 = esperanca_vida_ex[idade == 60][1],
            e65 = esperanca_vida_ex[idade == 65][1],
            e70 = esperanca_vida_ex[idade == 70][1],
            e75 = esperanca_vida_ex[idade == 75][1],
            e80 = esperanca_vida_ex[idade == 80][1],
            e85 = esperanca_vida_ex[idade == 85][1],
            e90 = esperanca_vida_ex[idade == 90][1],
            lx60 = sobreviventes_lx[idade == 60][1],
            lx80 = sobreviventes_lx[idade == 80][1],
            lx90 = sobreviventes_lx[idade == 90][1],
            q60 = prob_morte_nqx[idade == 60][1],
            q80 = prob_morte_nqx[idade == 80][1],
            nmx60 = taxa_mortalidade_nmx[idade == 60][1],
            nmx80 = taxa_mortalidade_nmx[idade == 80][1],
            .groups = "drop"
          ) |>
          dplyr::mutate(
            prob_sobrevivencia_60_80 = dplyr::if_else(!is.na(lx60) & lx60 > 0, 100 * lx80 / lx60, NA_real_),
            prob_sobrevivencia_60_90 = dplyr::if_else(!is.na(lx60) & lx60 > 0, 100 * lx90 / lx60, NA_real_),
            q60_percentual = 100 * q60,
            q80_percentual = 100 * q80,
            dado_simulado = FALSE,
            fonte = "IBGE - Projeções da População Revisão 2024 - Tabela 5 tábuas de mortalidade"
          ) |>
          dplyr::arrange(ano, sexo)

        # Acrescenta diferencial feminino-masculino por ano para leitura executiva.
        diferencial <- resumo |>
          dplyr::select(ano, sexo, e0, e60, e80) |>
          tidyr::pivot_wider(names_from = sexo, values_from = c(e0, e60, e80), names_sep = "_") |>
          dplyr::transmute(
            ano,
            diferencial_e0_mulheres_homens = .data$e0_Mulheres - .data$e0_Homens,
            diferencial_e60_mulheres_homens = .data$e60_Mulheres - .data$e60_Homens,
            diferencial_e80_mulheres_homens = .data$e80_Mulheres - .data$e80_Homens
          )

        resumo <- resumo |>
          dplyr::left_join(diferencial, by = "ano")

        salvar_csv(tabua, "tabuas_mortalidade_mt_2026_2041.csv")
        salvar_csv(resumo, "indicadores_longevidade_mt_2026_2041.csv")
        message("Tabela 5 tratada com sucesso. Linhas MT geradas: ", nrow(tabua))
      }
    }
  }
}
