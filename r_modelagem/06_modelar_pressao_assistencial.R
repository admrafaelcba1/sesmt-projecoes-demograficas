# ============================================================
# Script 06 — Modelagem de pressão assistencial municipal/regional
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
#
# Ajuste v12:
# - Mantém a projeção municipal calibrada com a projeção oficial estadual do IBGE.
# - Recalibra a régua executiva por distribuição relativa dentro de cada ano/cenário.
# - Evita concentração excessiva em Prioridade 1/2 enquanto a capacidade instalada é simulada.
# - Mantém gatilhos técnicos apenas para déficits extremos.
# ============================================================
source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

q_seguro <- function(x, p, default = NA_real_) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 0 || all(is.na(x))) return(default)
  as.numeric(stats::quantile(x, probs = p, na.rm = TRUE, names = FALSE, type = 7))
}

classificar_prioridade <- function(prioridade) {
  dplyr::case_when(
    prioridade == "Prioridade 1 — Crítica" ~ "Crítico",
    prioridade == "Prioridade 2 — Alta" ~ "Alto",
    prioridade == "Prioridade 3 — Moderada" ~ "Moderado",
    prioridade == "Prioridade 4 — Monitoramento" ~ "Baixo",
    TRUE ~ "Sem informação"
  )
}

projecao <- ler_csv_processado("projecao_municipal_2026_2041.csv")
envelhecimento <- ler_csv_processado("envelhecimento_municipal_2026_2041.csv") |>
  dplyr::select(
    codigo_ibge, municipio, cenario, ano, pop_60mais, pop_80mais,
    indice_envelhecimento, crescimento_60mais_pct, crescimento_80mais_pct,
    pressao_doencas_cronicas, pressao_reabilitacao, pressao_cuidados_paliativos
  )

# ------------------------------------------------------------
# Capacidade instalada simulada para todos os municípios carregados
# ------------------------------------------------------------
base_capacidade <- projecao |>
  dplyr::filter(cenario == "provavel", ano == 2026) |>
  dplyr::distinct(
    codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional,
    fator_economico, pop_2026, taxa_media_anual_2019_2026,
    base_municipal_simulada, base_municipal_completa
  ) |>
  dplyr::mutate(
    municipio_norm = normalizar_texto(municipio),
    polo_norm = normalizar_texto(polo_regional),
    fator_economico = tidyr::replace_na(as.character(fator_economico), "outro"),
    polo_regional = tidyr::replace_na(as.character(polo_regional), ""),
    taxa_media_anual_2019_2026 = tidyr::replace_na(as.numeric(taxa_media_anual_2019_2026), 0),
    eh_polo = municipio_norm == polo_norm | municipio_norm %in% normalizar_texto(c(
      "Cuiabá", "Rondonópolis", "Sinop", "Cáceres", "Barra do Garças",
      "Alta Floresta", "Tangará da Serra", "Várzea Grande", "Sorriso", "Lucas do Rio Verde"
    )),
    cobertura_aps_atual = dplyr::case_when(
      stringr::str_detect(normalizar_texto(fator_economico), "AGRO|FRONTEIRA") ~ 68,
      stringr::str_detect(normalizar_texto(fator_economico), "CAPITAL|METROPOLITANA|LOGIST") ~ 74,
      pop_2026 >= 150000 ~ 74,
      pop_2026 >= 70000 ~ 78,
      TRUE ~ 84
    ),
    equipes_aps_2026 = pmax(1, round(pop_2026 / 3500 * (cobertura_aps_atual / 100))),
    ubs_2026 = pmax(1, round(equipes_aps_2026 / 3.1)),
    leitos_2026 = dplyr::case_when(
      municipio_norm == normalizar_texto("Cuiabá") ~ 1800,
      municipio_norm == normalizar_texto("Rondonópolis") ~ 620,
      municipio_norm == normalizar_texto("Sinop") ~ 430,
      municipio_norm == normalizar_texto("Várzea Grande") ~ 380,
      eh_polo & pop_2026 >= 90000 ~ round(pop_2026 / 1000 * 2.0),
      eh_polo ~ round(pop_2026 / 1000 * 1.7),
      pop_2026 < 20000 ~ round(pop_2026 / 1000 * 0.45),
      pop_2026 < 50000 ~ round(pop_2026 / 1000 * 0.75),
      TRUE ~ round(pop_2026 / 1000 * 1.05)
    ),
    leitos_2026 = pmax(0, leitos_2026),
    uti_2026 = dplyr::case_when(
      municipio_norm == normalizar_texto("Cuiabá") ~ 260,
      municipio_norm == normalizar_texto("Rondonópolis") ~ 70,
      municipio_norm == normalizar_texto("Sinop") ~ 55,
      municipio_norm == normalizar_texto("Várzea Grande") ~ 35,
      eh_polo & pop_2026 >= 80000 ~ pmax(8, round(pop_2026 / 10000 * 2.0)),
      pop_2026 >= 120000 ~ pmax(10, round(pop_2026 / 10000 * 1.2)),
      TRUE ~ 0
    ),
    hpp = dplyr::case_when(
      pop_2026 < 30000 ~ "Simulado: HPP/pequeno porte provável ou dependência regional",
      pop_2026 < 60000 ~ "Simulado: hospital local/retaguarda regional",
      TRUE ~ "Simulado: hospital regional/polo ou rede ampliada"
    ),
    especialidades_estrategicas = dplyr::case_when(
      municipio_norm %in% normalizar_texto(c("Cuiabá", "Rondonópolis", "Sinop")) ~ 5,
      eh_polo ~ 3,
      pop_2026 >= 100000 ~ 3,
      pop_2026 >= 50000 ~ 2,
      TRUE ~ 1
    ),
    distancia_polo_km = dplyr::case_when(
      eh_polo ~ 0,
      stringr::str_detect(normalizar_texto(fator_economico), "FRONTEIRA|MINERACAO") ~ 180,
      pop_2026 < 25000 ~ 150,
      pop_2026 < 60000 ~ 100,
      TRUE ~ 65
    ),
    indice_atracao_migratoria = dplyr::case_when(
      stringr::str_detect(normalizar_texto(fator_economico), "AGRO|FRONTEIRA") ~ 82,
      stringr::str_detect(normalizar_texto(fator_economico), "LOGIST|CAPITAL|METROPOLITANA") ~ 75,
      stringr::str_detect(normalizar_texto(fator_economico), "MINERACAO") ~ 66,
      taxa_media_anual_2019_2026 >= 0.03 ~ 80,
      taxa_media_anual_2019_2026 >= 0.015 ~ 65,
      TRUE ~ 52
    ),
    vulnerabilidade_simulada = dplyr::case_when(
      stringr::str_detect(normalizar_texto(fator_economico), "FRONTEIRA|MINERACAO") ~ 72,
      pop_2026 < 25000 ~ 68,
      pop_2026 >= 250000 ~ 64,
      TRUE ~ 50
    ),
    fonte_capacidade = "SIMULADA - substituir por CNES, SIH/SIA, regulação, base hospitalar SES/MT e produção assistencial"
  ) |>
  dplyr::select(
    codigo_ibge, fator_economico, cobertura_aps_atual, equipes_aps_2026, ubs_2026,
    leitos_2026, uti_2026, hpp, especialidades_estrategicas, distancia_polo_km,
    indice_atracao_migratoria, vulnerabilidade_simulada, fonte_capacidade
  )

pressao <- projecao |>
  dplyr::left_join(envelhecimento, by = c("codigo_ibge", "municipio", "cenario", "ano")) |>
  dplyr::left_join(base_capacidade, by = c("codigo_ibge", "fator_economico")) |>
  dplyr::mutate(
    cobertura_aps_atual = dplyr::coalesce(as.numeric(cobertura_aps_atual), 78),
    equipes_aps_2026 = dplyr::coalesce(
      as.numeric(equipes_aps_2026),
      as.numeric(pmax(1, round(pop_2026 / 3500 * 0.78)))
    ),
    ubs_2026 = dplyr::coalesce(
      as.numeric(ubs_2026),
      as.numeric(pmax(1, round(equipes_aps_2026 / 3.1)))
    ),
    leitos_2026 = dplyr::coalesce(
      as.numeric(leitos_2026),
      as.numeric(pmax(0, round(pop_2026 / 1000 * 0.9)))
    ),
    uti_2026 = dplyr::coalesce(as.numeric(uti_2026), 0),
    especialidades_estrategicas = dplyr::coalesce(as.numeric(especialidades_estrategicas), 1),
    distancia_polo_km = dplyr::coalesce(as.numeric(distancia_polo_km), 100),
    indice_atracao_migratoria = dplyr::coalesce(as.numeric(indice_atracao_migratoria), 52),
    vulnerabilidade_simulada = dplyr::coalesce(as.numeric(vulnerabilidade_simulada), 50),
    hpp = dplyr::if_else(
      is.na(hpp) | stringr::str_trim(as.character(hpp)) == "",
      "Simulado: informação hospitalar não informada",
      as.character(hpp)
    ),
    fonte_capacidade = dplyr::if_else(
      is.na(fonte_capacidade) | stringr::str_trim(as.character(fonte_capacidade)) == "",
      "SIMULADA - substituir por base hospitalar real",
      as.character(fonte_capacidade)
    ),
    pop_60mais = dplyr::coalesce(
      as.numeric(pop_60mais),
      as.numeric(round(populacao_projetada * 0.14))
    ),
    pop_80mais = dplyr::coalesce(
      as.numeric(pop_80mais),
      as.numeric(round(populacao_projetada * 0.03))
    ),
    indice_envelhecimento = dplyr::coalesce(as.numeric(indice_envelhecimento), 55),
    crescimento_60mais_pct = dplyr::coalesce(as.numeric(crescimento_60mais_pct), as.numeric(crescimento_pct_2026)),
    crescimento_80mais_pct = dplyr::coalesce(as.numeric(crescimento_80mais_pct), as.numeric(crescimento_pct_2026)),
    pop_por_equipe = round(populacao_projetada / pmax(equipes_aps_2026, 1)),
    demanda_equipes_aps = ceiling(populacao_projetada / 3000),
    deficit_equipes_aps = pmax(0, demanda_equipes_aps - equipes_aps_2026),
    necessidade_novas_ubs = pmax(0, ceiling(deficit_equipes_aps / 3)),
    demanda_leitos = ceiling(populacao_projetada / 1000 * 1.7 + pop_60mais / 1000 * 1.1),
    deficit_leitos = pmax(0, demanda_leitos - leitos_2026),
    demanda_uti = ceiling(populacao_projetada / 10000 * 1.1 + pop_80mais / 10000 * 3.0),
    deficit_uti = pmax(0, demanda_uti - uti_2026),
    demanda_exames_ano = ceiling(populacao_projetada * 1.85 + pop_60mais * 1.25),
    demanda_consultas_especializadas_ano = ceiling(populacao_projetada * 0.52 + pop_60mais * 0.85),
    pressao_aps = round(pmin(100, minmax(pop_por_equipe) * 0.30 + minmax(deficit_equipes_aps) * 0.35 + (100 - cobertura_aps_atual) * 0.35), 1),
    pressao_hospitalar = round(pmin(100, minmax(deficit_leitos) * 0.35 + minmax(deficit_uti) * 0.30 + minmax(distancia_polo_km) * 0.20 + minmax(pop_80mais) * 0.15), 1),
    pressao_especializada = round(pmin(100, (100 - especialidades_estrategicas * 14) * 0.35 + minmax(demanda_consultas_especializadas_ano) * 0.35 + minmax(distancia_polo_km) * 0.30), 1),
    fragilidade_hpp = dplyr::if_else(stringr::str_detect(hpp, "HPP|pequeno porte"), 65, 35),
    indice_pressao_assistencial = round(pmin(100,
      minmax(crescimento_pct_2026) * 0.18 +
        indice_atracao_migratoria * 0.12 +
        minmax(indice_envelhecimento) * 0.14 +
        vulnerabilidade_simulada * 0.12 +
        pressao_aps * 0.16 +
        pressao_hospitalar * 0.16 +
        pressao_especializada * 0.08 +
        minmax(distancia_polo_km) * 0.04
    ), 1),
    confiabilidade_dados = dplyr::case_when(
      base_municipal_simulada ~ "Parcial: projeção municipal simulada e capacidade instalada simulada.",
      !base_municipal_completa ~ "Intermediária: estimativas municipais reais carregadas parcialmente; capacidade instalada simulada.",
      TRUE ~ "Intermediária: estimativas municipais reais carregadas; capacidade instalada ainda simulada até substituição por bases assistenciais oficiais."
    )
  ) |>
  dplyr::group_by(cenario, ano) |>
  dplyr::mutate(
    pontuacao_prioridade = round(pmin(100,
      indice_pressao_assistencial * 0.40 +
        minmax(deficit_leitos) * 0.16 +
        minmax(deficit_uti) * 0.16 +
        minmax(deficit_equipes_aps) * 0.12 +
        minmax(populacao_projetada) * 0.09 +
        minmax(crescimento_60mais_pct) * 0.07
    ), 1),
    ranking_prioridade = dplyr::row_number(dplyr::desc(pontuacao_prioridade)),
    n_municipios_grupo = dplyr::n(),
    teto_prioridade_1 = pmax(1L, ceiling(n_municipios_grupo * 0.10)),
    teto_prioridade_2 = pmax(teto_prioridade_1 + 1L, ceiling(n_municipios_grupo * 0.30)),
    teto_prioridade_3 = pmax(teto_prioridade_2 + 1L, ceiling(n_municipios_grupo * 0.65)),
    limiar_uti_p1 = max(q_seguro(deficit_uti, 0.90, default = 999999), 8, na.rm = TRUE),
    limiar_leitos_p1 = max(q_seguro(deficit_leitos, 0.90, default = 999999), 80, na.rm = TRUE),
    limiar_aps_p1 = max(q_seguro(deficit_equipes_aps, 0.90, default = 999999), 18, na.rm = TRUE),
    limiar_uti_p2 = max(q_seguro(deficit_uti, 0.75, default = 999999), 4, na.rm = TRUE),
    limiar_leitos_p2 = max(q_seguro(deficit_leitos, 0.75, default = 999999), 40, na.rm = TRUE),
    limiar_aps_p2 = max(q_seguro(deficit_equipes_aps, 0.75, default = 999999), 10, na.rm = TRUE),
    gatilho_prioridade_1 = pontuacao_prioridade >= 70 & (
      deficit_uti >= limiar_uti_p1 |
        deficit_leitos >= limiar_leitos_p1 |
        deficit_equipes_aps >= limiar_aps_p1
    ),
    gatilho_prioridade_2 = pontuacao_prioridade >= 55 & (
      deficit_uti >= limiar_uti_p2 |
        deficit_leitos >= limiar_leitos_p2 |
        deficit_equipes_aps >= limiar_aps_p2 |
        pressao_hospitalar >= 70
    ),
    prioridade_estrategica = dplyr::case_when(
      ranking_prioridade <= teto_prioridade_1 | gatilho_prioridade_1 ~ "Prioridade 1 — Crítica",
      ranking_prioridade <= teto_prioridade_2 | gatilho_prioridade_2 ~ "Prioridade 2 — Alta",
      ranking_prioridade <= teto_prioridade_3 | pontuacao_prioridade >= 35 ~ "Prioridade 3 — Moderada",
      TRUE ~ "Prioridade 4 — Monitoramento"
    ),
    criterio_priorizacao = dplyr::case_when(
      ranking_prioridade <= teto_prioridade_1 ~ "Top 10% da pontuação municipal no ano/cenário",
      gatilho_prioridade_1 ~ "Gatilho técnico extremo de déficit assistencial",
      ranking_prioridade <= teto_prioridade_2 ~ "Faixa seguinte até 30% da pontuação municipal",
      gatilho_prioridade_2 ~ "Gatilho técnico elevado de déficit assistencial",
      ranking_prioridade <= teto_prioridade_3 ~ "Faixa intermediária até 65% da pontuação municipal",
      pontuacao_prioridade >= 35 ~ "Pressão moderada por pontuação mínima",
      TRUE ~ "Monitoramento comparativo anual"
    ),
    prioridade_numero = dplyr::case_when(
      prioridade_estrategica == "Prioridade 1 — Crítica" ~ 1L,
      prioridade_estrategica == "Prioridade 2 — Alta" ~ 2L,
      prioridade_estrategica == "Prioridade 3 — Moderada" ~ 3L,
      prioridade_estrategica == "Prioridade 4 — Monitoramento" ~ 4L,
      TRUE ~ 9L
    ),
    classificacao_pressao = classificar_prioridade(prioridade_estrategica)
  ) |>
  dplyr::ungroup() |>
  dplyr::select(-dplyr::any_of(c(
    "n_municipios_grupo", "teto_prioridade_1", "teto_prioridade_2", "teto_prioridade_3",
    "limiar_uti_p1", "limiar_leitos_p1", "limiar_aps_p1",
    "limiar_uti_p2", "limiar_leitos_p2", "limiar_aps_p2",
    "gatilho_prioridade_1", "gatilho_prioridade_2"
  )))

pressao_regional <- pressao |>
  dplyr::group_by(regiao_saude, macrorregiao, cenario, ano) |>
  dplyr::summarise(
    populacao_projetada = sum(populacao_projetada, na.rm = TRUE),
    pop_60mais = sum(pop_60mais, na.rm = TRUE),
    pop_80mais = sum(pop_80mais, na.rm = TRUE),
    demanda_equipes_aps = sum(demanda_equipes_aps, na.rm = TRUE),
    deficit_equipes_aps = sum(deficit_equipes_aps, na.rm = TRUE),
    necessidade_novas_ubs = sum(necessidade_novas_ubs, na.rm = TRUE),
    leitos_2026 = sum(leitos_2026, na.rm = TRUE),
    uti_2026 = sum(uti_2026, na.rm = TRUE),
    demanda_leitos = sum(demanda_leitos, na.rm = TRUE),
    deficit_leitos = sum(deficit_leitos, na.rm = TRUE),
    demanda_uti = sum(demanda_uti, na.rm = TRUE),
    deficit_uti = sum(deficit_uti, na.rm = TRUE),
    demanda_exames_ano = sum(demanda_exames_ano, na.rm = TRUE),
    demanda_consultas_especializadas_ano = sum(demanda_consultas_especializadas_ano, na.rm = TRUE),
    pressao_aps = round(mean(pressao_aps, na.rm = TRUE), 1),
    pressao_hospitalar = round(mean(pressao_hospitalar, na.rm = TRUE), 1),
    pressao_especializada = round(mean(pressao_especializada, na.rm = TRUE), 1),
    indice_pressao_assistencial = round(mean(indice_pressao_assistencial, na.rm = TRUE), 1),
    pontuacao_prioridade = round(mean(pontuacao_prioridade, na.rm = TRUE), 1),
    municipios_prioridade_1 = sum(prioridade_estrategica == "Prioridade 1 — Crítica", na.rm = TRUE),
    municipios_prioridade_2 = sum(prioridade_estrategica == "Prioridade 2 — Alta", na.rm = TRUE),
    municipios = dplyr::n_distinct(codigo_ibge),
    base_municipal_completa = all(base_municipal_completa),
    base_municipal_simulada = any(base_municipal_simulada),
    .groups = "drop"
  ) |>
  dplyr::group_by(cenario, ano) |>
  dplyr::mutate(
    ranking_prioridade_regional = dplyr::row_number(dplyr::desc(pontuacao_prioridade)),
    n_regioes_grupo = dplyr::n(),
    teto_regional_1 = pmax(1L, ceiling(n_regioes_grupo * 0.12)),
    teto_regional_2 = pmax(teto_regional_1 + 1L, ceiling(n_regioes_grupo * 0.35)),
    teto_regional_3 = pmax(teto_regional_2 + 1L, ceiling(n_regioes_grupo * 0.70)),
    prioridade_estrategica = dplyr::case_when(
      ranking_prioridade_regional <= teto_regional_1 | municipios_prioridade_1 >= 3 ~ "Prioridade 1 — Crítica",
      ranking_prioridade_regional <= teto_regional_2 | municipios_prioridade_1 >= 1 ~ "Prioridade 2 — Alta",
      ranking_prioridade_regional <= teto_regional_3 | municipios_prioridade_2 >= 2 ~ "Prioridade 3 — Moderada",
      TRUE ~ "Prioridade 4 — Monitoramento"
    ),
    prioridade_numero = dplyr::case_when(
      prioridade_estrategica == "Prioridade 1 — Crítica" ~ 1L,
      prioridade_estrategica == "Prioridade 2 — Alta" ~ 2L,
      prioridade_estrategica == "Prioridade 3 — Moderada" ~ 3L,
      TRUE ~ 4L
    ),
    classificacao_pressao = classificar_prioridade(prioridade_estrategica)
  ) |>
  dplyr::ungroup() |>
  dplyr::select(-dplyr::any_of(c("n_regioes_grupo", "teto_regional_1", "teto_regional_2", "teto_regional_3")))

salvar_csv(pressao, "pressao_assistencial_municipal_2026_2041.csv")
salvar_csv(pressao_regional, "pressao_assistencial_regional_2026_2041.csv")

message("Pressão assistencial recalibrada com prioridade executiva balanceada por percentis.")
message("Municípios no arquivo municipal: ", dplyr::n_distinct(pressao$codigo_ibge))
