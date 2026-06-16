# ============================================================
# Script 05 — Envelhecimento municipal 2026-2041
# ============================================================
source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

projecao_municipal <- ler_csv_processado("projecao_municipal_2026_2041.csv")
projecao_uf <- ler_csv_processado("projecao_mt_ibge_2026_2041.csv") |>
  dplyr::mutate(
    share_60mais_uf = pop_60mais / populacao_total,
    share_80mais_uf = pop_80mais / populacao_total,
    share_0_14_uf = pop_0_14 / populacao_total
  ) |>
  dplyr::select(ano, share_60mais_uf, share_80mais_uf, share_0_14_uf)

perfil_envelhecimento <- municipios_demo |>
  dplyr::transmute(
    codigo_ibge,
    fator_envelhecimento_municipal = dplyr::case_when(
      municipio %in% c("Cáceres", "Juína", "Pontes e Lacerda", "Barra do Garças") ~ 1.12,
      fator_economico %in% c("agro", "fronteira agrícola") ~ 0.86,
      stringr::str_detect(fator_economico, "capital") ~ 1.02,
      TRUE ~ 1.00
    )
  )

envelhecimento <- projecao_municipal |>
  dplyr::left_join(projecao_uf, by = "ano") |>
  dplyr::left_join(perfil_envelhecimento, by = "codigo_ibge") |>
  dplyr::mutate(
    fator_envelhecimento_municipal = tidyr::replace_na(fator_envelhecimento_municipal, 1),
    pop_60mais = round(populacao_projetada * pmin(0.32, share_60mais_uf * fator_envelhecimento_municipal)),
    pop_80mais = round(populacao_projetada * pmin(0.08, share_80mais_uf * fator_envelhecimento_municipal * 1.05)),
    pop_0_14 = round(populacao_projetada * pmax(0.13, share_0_14_uf / fator_envelhecimento_municipal)),
    indice_envelhecimento = round((pop_60mais / pmax(pop_0_14, 1)) * 100, 1)
  ) |>
  dplyr::group_by(codigo_ibge, municipio, cenario) |>
  dplyr::mutate(
    pop_60mais_2026 = pop_60mais[ano == 2026][1],
    pop_80mais_2026 = pop_80mais[ano == 2026][1],
    crescimento_60mais_abs = pop_60mais - pop_60mais_2026,
    crescimento_60mais_pct = round((pop_60mais / pop_60mais_2026 - 1) * 100, 2),
    crescimento_80mais_abs = pop_80mais - pop_80mais_2026,
    crescimento_80mais_pct = round((pop_80mais / pop_80mais_2026 - 1) * 100, 2)
  ) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    pressao_doencas_cronicas = round(pmin(100, minmax(indice_envelhecimento) * 0.45 + minmax(pop_60mais) * 0.35 + minmax(crescimento_60mais_pct) * 0.20), 1),
    pressao_reabilitacao = round(pmin(100, minmax(pop_80mais) * 0.45 + minmax(crescimento_80mais_pct) * 0.35 + minmax(indice_envelhecimento) * 0.20), 1),
    pressao_cuidados_paliativos = round(pmin(100, minmax(pop_80mais) * 0.55 + minmax(indice_envelhecimento) * 0.30 + minmax(crescimento_80mais_pct) * 0.15), 1)
  ) |>
  dplyr::select(
    codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional,
    cenario, ano, populacao_projetada, pop_60mais, pop_80mais, pop_0_14,
    indice_envelhecimento, crescimento_60mais_abs, crescimento_60mais_pct,
    crescimento_80mais_abs, crescimento_80mais_pct,
    pressao_doencas_cronicas, pressao_reabilitacao, pressao_cuidados_paliativos
  )

salvar_csv(envelhecimento, "envelhecimento_municipal_2026_2041.csv")
