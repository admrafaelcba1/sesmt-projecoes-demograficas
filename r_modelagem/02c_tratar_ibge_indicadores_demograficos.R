# ============================================================
# Script 02c — Tratar IBGE Tabela 4: Indicadores Demográficos
# Sistema de Projeções Demográficas e Pressão Assistencial SES/MT
# ============================================================

# Este script lê a planilha oficial:
# data/raw/ibge_projecao_uf/projecoes_2024_tab4_indicadores.xlsx
# e gera indicadores demográficos estaduais de Mato Grosso para 2026–2041.

if (!exists("PATH_PROCESSED")) {
  source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")
}

arquivo_tab4 <- file.path(DIRS_RAW$ibge_projecao_uf, "projecoes_2024_tab4_indicadores.xlsx")
saida_indicadores <- "indicadores_demograficos_mt_2026_2041.csv"
saida_chaves <- "indicadores_demograficos_chave_mt_2026_2041.csv"

normalizar_nome_coluna <- function(x) {
  x |>
    as.character() |>
    stringi::stri_trans_general("Latin-ASCII") |>
    stringr::str_replace_all("\\n", "_") |>
    stringr::str_replace_all("[^A-Za-z0-9_]+", "_") |>
    stringr::str_replace_all("_+", "_") |>
    stringr::str_replace_all("^_|_$", "") |>
    stringr::str_to_lower()
}

numero_seguro <- function(x) {
  suppressWarnings(as.numeric(x))
}

coluna_ou_na <- function(df, nome) {
  if (nome %in% names(df)) df[[nome]] else NA_real_
}

gerar_indicadores_derivados <- function() {
  message("Tabela 4 do IBGE não encontrada ou não lida. Gerando indicadores derivados da Tabela 1 como apoio metodológico.")

  proj <- tryCatch(
    ler_csv_processado("projecao_mt_ibge_2026_2041.csv"),
    error = function(e) tibble::tibble()
  )

  if (nrow(proj) == 0) {
    anos <- ANOS_PROJECAO
    base <- tibble::tibble(
      ano = anos,
      codigo_uf = 51,
      sigla = SIGLA_UF_ANALISE,
      local = UF_ANALISE,
      populacao_total = round(seq(3900000, 4680000, length.out = length(anos))),
      taxa_crescimento_total = NA_real_,
      razao_sexo = NA_real_,
      nascimentos_totais = NA_real_,
      obitos_totais = NA_real_,
      taxa_bruta_natalidade = NA_real_,
      taxa_bruta_mortalidade = NA_real_,
      taxa_crescimento_vegetativo = NA_real_,
      esperanca_vida_nascer = NA_real_,
      esperanca_vida_60 = NA_real_,
      taxa_mortalidade_infantil = NA_real_,
      taxa_fecundidade_total = NA_real_,
      razao_dependencia_total_60 = NA_real_,
      indice_envelhecimento_60 = NA_real_,
      idade_mediana = NA_real_,
      dado_simulado = TRUE,
      fonte = "DERIVADO/SIMULADO - substituir pela Tabela 4 de indicadores demográficos do IBGE"
    )
  } else {
    base <- proj |>
      dplyr::mutate(
        populacao_total = as.numeric(populacao_total),
        taxa_crescimento_total = 100 * (populacao_total / dplyr::lag(populacao_total) - 1),
        codigo_uf = 51,
        sigla = SIGLA_UF_ANALISE,
        local = UF_ANALISE,
        razao_sexo = NA_real_,
        nascimentos_totais = NA_real_,
        obitos_totais = NA_real_,
        taxa_bruta_natalidade = NA_real_,
        taxa_bruta_mortalidade = NA_real_,
        taxa_crescimento_vegetativo = NA_real_,
        esperanca_vida_nascer = NA_real_,
        esperanca_vida_60 = NA_real_,
        taxa_mortalidade_infantil = NA_real_,
        taxa_fecundidade_total = NA_real_,
        razao_dependencia_total_60 = dplyr::if_else(
          "pop_0_14" %in% names(proj) & "pop_60mais" %in% names(proj) & "pop_15_59" %in% names(proj),
          100 * ((as.numeric(pop_0_14) + as.numeric(pop_60mais)) / pmax(1, as.numeric(pop_15_59))),
          NA_real_
        ),
        indice_envelhecimento_60 = dplyr::if_else(
          "pop_0_14" %in% names(proj) & "pop_60mais" %in% names(proj),
          100 * (as.numeric(pop_60mais) / pmax(1, as.numeric(pop_0_14))),
          NA_real_
        ),
        idade_mediana = NA_real_,
        dado_simulado = TRUE,
        fonte = "DERIVADO - indicadores parciais gerados a partir da Tabela 1; substituir pela Tabela 4 IBGE"
      ) |>
      dplyr::select(
        ano, codigo_uf, sigla, local, populacao_total,
        taxa_crescimento_total, razao_sexo, nascimentos_totais, obitos_totais,
        taxa_bruta_natalidade, taxa_bruta_mortalidade, taxa_crescimento_vegetativo,
        esperanca_vida_nascer, esperanca_vida_60, taxa_mortalidade_infantil,
        taxa_fecundidade_total, razao_dependencia_total_60, indice_envelhecimento_60,
        idade_mediana, dado_simulado, fonte
      )
  }

  base <- base |>
    dplyr::filter(ano %in% ANOS_PROJECAO)

  salvar_csv(base, saida_indicadores)
  salvar_csv(base |> dplyr::filter(ano %in% ANOS_CHAVE), saida_chaves)
}

if (!file.exists(arquivo_tab4)) {
  gerar_indicadores_derivados()
} else {
  message("Lendo Tabela 4 do IBGE: ", arquivo_tab4)

  abas <- readxl::excel_sheets(arquivo_tab4)
  aba <- abas[stringr::str_detect(normalizar_texto(abas), "INDICADORES")][1]
  if (is.na(aba) || length(aba) == 0) aba <- abas[1]
  message("Aba selecionada: ", aba)

  raw <- tryCatch(
    readxl::read_excel(arquivo_tab4, sheet = aba, skip = 6, .name_repair = "unique"),
    error = function(e) {
      message("Falha ao ler Tabela 4: ", e$message)
      tibble::tibble()
    }
  )

  if (nrow(raw) == 0) {
    gerar_indicadores_derivados()
  } else {
    names(raw) <- normalizar_nome_coluna(names(raw))

    # A planilha oficial possui CÓD., SIGLA e LOCAL. Após normalização, os nomes esperados são:
    # ano, cod, sigla, local, pop_t, pop_h, pop_m, tcg_t, rs, nasc_t, obt_t, tbn, tbm, tcv, e0_t, e60_t, tmi_t, tft, rdt60, ie60, id_med etc.
    if (!("ano" %in% names(raw))) {
      message("Coluna ano não identificada na Tabela 4. Gerando indicadores derivados.")
      gerar_indicadores_derivados()
    } else {
      df <- raw |>
        dplyr::mutate(
          ano = numero_seguro(.data$ano),
          sigla = as.character(.data$sigla),
          local = as.character(.data$local)
        ) |>
        dplyr::filter(.data$ano %in% ANOS_PROJECAO) |>
        dplyr::filter(.data$sigla == SIGLA_UF_ANALISE | normalizar_texto(.data$local) == normalizar_texto(UF_ANALISE))

      if (nrow(df) == 0) {
        message("Nenhuma linha de Mato Grosso encontrada na Tabela 4. Gerando indicadores derivados.")
        gerar_indicadores_derivados()
      } else {
        indicadores <- df |>
          dplyr::transmute(
            ano = as.integer(.data$ano),
            codigo_uf = as.integer(numero_seguro(coluna_ou_na(df, "cod"))),
            sigla = as.character(.data$sigla),
            local = as.character(.data$local),
            populacao_total = round(numero_seguro(coluna_ou_na(df, "pop_t"))),
            populacao_homens = round(numero_seguro(coluna_ou_na(df, "pop_h"))),
            populacao_mulheres = round(numero_seguro(coluna_ou_na(df, "pop_m"))),
            taxa_crescimento_total = numero_seguro(coluna_ou_na(df, "tcg_t")),
            taxa_crescimento_homens = numero_seguro(coluna_ou_na(df, "tcg_h")),
            taxa_crescimento_mulheres = numero_seguro(coluna_ou_na(df, "tcg_m")),
            razao_sexo = numero_seguro(coluna_ou_na(df, "rs")),
            nascimentos_totais = round(numero_seguro(coluna_ou_na(df, "nasc_t"))),
            nascimentos_homens = round(numero_seguro(coluna_ou_na(df, "nasc_h"))),
            nascimentos_mulheres = round(numero_seguro(coluna_ou_na(df, "nasc_m"))),
            obitos_totais = round(numero_seguro(coluna_ou_na(df, "obt_t"))),
            obitos_homens = round(numero_seguro(coluna_ou_na(df, "obt_h"))),
            obitos_mulheres = round(numero_seguro(coluna_ou_na(df, "obt_m"))),
            taxa_bruta_natalidade = numero_seguro(coluna_ou_na(df, "tbn")),
            taxa_bruta_mortalidade = numero_seguro(coluna_ou_na(df, "tbm")),
            taxa_crescimento_vegetativo = numero_seguro(coluna_ou_na(df, "tcv")),
            esperanca_vida_nascer = numero_seguro(coluna_ou_na(df, "e0_t")),
            esperanca_vida_nascer_homens = numero_seguro(coluna_ou_na(df, "e0_h")),
            esperanca_vida_nascer_mulheres = numero_seguro(coluna_ou_na(df, "e0_m")),
            esperanca_vida_60 = numero_seguro(coluna_ou_na(df, "e60_t")),
            esperanca_vida_60_homens = numero_seguro(coluna_ou_na(df, "e60_h")),
            esperanca_vida_60_mulheres = numero_seguro(coluna_ou_na(df, "e60_m")),
            taxa_mortalidade_infantil = numero_seguro(coluna_ou_na(df, "tmi_t")),
            taxa_mortalidade_infantil_homens = numero_seguro(coluna_ou_na(df, "tmi_h")),
            taxa_mortalidade_infantil_mulheres = numero_seguro(coluna_ou_na(df, "tmi_m")),
            prob_morte_0_5 = numero_seguro(coluna_ou_na(df, "5q0_t")),
            prob_morte_15_60 = numero_seguro(coluna_ou_na(df, "45q15_t")),
            prob_morte_60_80 = numero_seguro(coluna_ou_na(df, "20q60_t")),
            taxa_fecundidade_total = numero_seguro(coluna_ou_na(df, "tft")),
            fecundidade_10_14 = numero_seguro(coluna_ou_na(df, "tef_10_14")),
            fecundidade_15_19 = numero_seguro(coluna_ou_na(df, "tef_15_19")),
            fecundidade_20_24 = numero_seguro(coluna_ou_na(df, "tef_20_24")),
            fecundidade_25_29 = numero_seguro(coluna_ou_na(df, "tef_25_29")),
            fecundidade_30_34 = numero_seguro(coluna_ou_na(df, "tef_30_34")),
            fecundidade_35_39 = numero_seguro(coluna_ou_na(df, "tef_35_39")),
            fecundidade_40_44 = numero_seguro(coluna_ou_na(df, "tef_40_44")),
            fecundidade_45_49 = numero_seguro(coluna_ou_na(df, "tef_45_49")),
            razao_dependencia_jovem_60 = numero_seguro(coluna_ou_na(df, "rdj60")),
            razao_dependencia_idosos_60 = numero_seguro(coluna_ou_na(df, "rdi60")),
            razao_dependencia_total_60 = numero_seguro(coluna_ou_na(df, "rdt60")),
            razao_dependencia_jovem_65 = numero_seguro(coluna_ou_na(df, "rdj65")),
            razao_dependencia_idosos_65 = numero_seguro(coluna_ou_na(df, "rdi65")),
            razao_dependencia_total_65 = numero_seguro(coluna_ou_na(df, "rdt65")),
            indice_envelhecimento_60 = numero_seguro(coluna_ou_na(df, "ie60")),
            indice_envelhecimento_65 = numero_seguro(coluna_ou_na(df, "ie65")),
            indice_envelhecimento_80 = numero_seguro(coluna_ou_na(df, "ie80")),
            idade_media = numero_seguro(coluna_ou_na(df, "id_m")),
            idade_mediana = numero_seguro(coluna_ou_na(df, "id_med")),
            dado_simulado = FALSE,
            fonte = "IBGE - Projeções da População Revisão 2024 - Tabela 4 indicadores demográficos"
          ) |>
          dplyr::arrange(.data$ano)

        salvar_csv(indicadores, saida_indicadores)

        indicadores_chave <- indicadores |>
          dplyr::filter(.data$ano %in% ANOS_CHAVE) |>
          dplyr::select(
            ano, populacao_total, taxa_crescimento_total, razao_sexo,
            taxa_bruta_natalidade, taxa_bruta_mortalidade,
            taxa_crescimento_vegetativo, taxa_fecundidade_total,
            esperanca_vida_nascer, esperanca_vida_60,
            taxa_mortalidade_infantil, razao_dependencia_total_60,
            indice_envelhecimento_60, idade_mediana,
            dado_simulado, fonte
          )

        salvar_csv(indicadores_chave, saida_chaves)
        message("Tratamento da Tabela 4 concluído com base oficial do IBGE.")
      }
    }
  }
}
