# ============================================================
# Script 07 — Consolidar cenários 2026-2041
# ============================================================
source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

pressao_mun <- ler_csv_processado("pressao_assistencial_municipal_2026_2041.csv")
pressao_reg <- ler_csv_processado("pressao_assistencial_regional_2026_2041.csv")

cenarios_municipais <- pressao_mun |>
  dplyr::mutate(
    ano_chave = ano %in% ANOS_CHAVE,
    horizonte = dplyr::case_when(
      ano <= 2028 ~ "curto prazo",
      ano <= 2035 ~ "médio prazo",
      TRUE ~ "longo prazo"
    )
  ) |>
  dplyr::select(
    codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional,
    cenario, ano, ano_chave, horizonte, populacao_projetada,
    crescimento_pct_2026, pop_60mais, pop_80mais,
    pressao_aps, pressao_hospitalar, pressao_especializada,
    demanda_equipes_aps, deficit_equipes_aps, necessidade_novas_ubs,
    demanda_leitos, deficit_leitos, demanda_uti, deficit_uti,
    demanda_exames_ano, demanda_consultas_especializadas_ano,
    indice_pressao_assistencial, classificacao_pressao
  )

cenarios_regionais <- pressao_reg |>
  dplyr::mutate(
    ano_chave = ano %in% ANOS_CHAVE,
    horizonte = dplyr::case_when(
      ano <= 2028 ~ "curto prazo",
      ano <= 2035 ~ "médio prazo",
      TRUE ~ "longo prazo"
    )
  ) |>
  dplyr::select(
    regiao_saude, macrorregiao, cenario, ano, ano_chave, horizonte,
    populacao_projetada, pop_60mais, pop_80mais,
    pressao_aps, pressao_hospitalar, pressao_especializada,
    demanda_equipes_aps, deficit_equipes_aps, necessidade_novas_ubs,
    demanda_leitos, deficit_leitos, demanda_uti, deficit_uti,
    demanda_exames_ano, demanda_consultas_especializadas_ano,
    indice_pressao_assistencial, classificacao_pressao, municipios
  )

demanda_hospitalar <- pressao_mun |>
  dplyr::transmute(
    codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional,
    cenario, ano, populacao_projetada, pop_60mais, pop_80mais,
    leitos_2026, uti_2026, demanda_leitos, deficit_leitos,
    demanda_uti, deficit_uti, demanda_exames_ano,
    demanda_consultas_especializadas_ano,
    pressao_hospitalar, pressao_especializada,
    classificacao_pressao,
    observacao = "Demanda estimada para planejamento. Substituir parâmetros por produção SIH/SIA, regulação e base hospitalar validada."
  )

salvar_csv(cenarios_municipais, "cenarios_municipais_2026_2041.csv")
salvar_csv(cenarios_regionais, "cenarios_regionais_2026_2041.csv")
salvar_csv(demanda_hospitalar, "demanda_hospitalar_2026_2041.csv")
