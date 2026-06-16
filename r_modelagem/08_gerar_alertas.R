# ============================================================
# Script 08 — Alertas automáticos de pressão assistencial
# Ajuste v12:
# - Gera alertas com severidade executiva balanceada.
# - Reduz alertas críticos/altos automáticos enquanto capacidade instalada for simulada.
# - Prioriza alertas de maior materialidade em APS, leitos, UTI, crescimento e envelhecimento.
# ============================================================
source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

pressao_mun <- ler_csv_processado("pressao_assistencial_municipal_2026_2041.csv")
pressao_reg <- ler_csv_processado("pressao_assistencial_regional_2026_2041.csv")

nivel_por_prioridade <- function(prioridade) {
  dplyr::case_when(
    prioridade == "Prioridade 1 — Crítica" ~ "Crítico",
    prioridade == "Prioridade 2 — Alta" ~ "Alto",
    prioridade == "Prioridade 3 — Moderada" ~ "Atenção",
    prioridade == "Prioridade 4 — Monitoramento" ~ "Informativo",
    TRUE ~ "Atenção"
  )
}

peso_nivel <- function(nivel) {
  dplyr::case_when(
    nivel == "Crítico" ~ 4,
    nivel == "Alto" ~ 3,
    nivel == "Atenção" ~ 2,
    nivel == "Informativo" ~ 1,
    TRUE ~ 0
  )
}

gerar_alertas_municipais <- function(df) {
  base <- df |>
    dplyr::filter(cenario == "provavel", ano %in% c(2030, 2035, 2041))

  dplyr::bind_rows(
    base |>
      dplyr::filter(prioridade_estrategica %in% c("Prioridade 1 — Crítica", "Prioridade 2 — Alta"), ano %in% c(2035, 2041)) |>
      dplyr::transmute(
        nivel = nivel_por_prioridade(prioridade_estrategica),
        prioridade_estrategica,
        tipo_alerta = "Município prioritário para o Plano Diretor",
        escopo = "Município", ano, cenario, municipio, regiao_saude, macrorregiao,
        indice = pontuacao_prioridade,
        mensagem = paste0(municipio, " está classificado como ", prioridade_estrategica, " em ", ano, "."),
        recomendacao = "Submeter à análise integrada de APS, rede hospitalar, regulação, leitos, UTI, exames e especialidades."
      ),
    base |>
      dplyr::filter(classificacao_crescimento %in% c("Alto", "Acelerado"), crescimento_pct_2026 >= 20) |>
      dplyr::transmute(
        nivel = dplyr::case_when(
          classificacao_crescimento == "Acelerado" & prioridade_estrategica == "Prioridade 1 — Crítica" ~ "Crítico",
          classificacao_crescimento == "Acelerado" ~ "Alto",
          TRUE ~ "Atenção"
        ),
        prioridade_estrategica,
        tipo_alerta = "Crescimento populacional acelerado",
        escopo = "Município", ano, cenario, municipio, regiao_saude, macrorregiao,
        indice = crescimento_pct_2026,
        mensagem = paste0(municipio, " apresenta crescimento projetado de ", crescimento_pct_2026, "% até ", ano, "."),
        recomendacao = "Revisar expansão da APS, urgência, regulação e retaguarda hospitalar conforme trajetória populacional."
      ),
    base |>
      dplyr::filter(crescimento_60mais_pct >= 55 | indice_envelhecimento >= 95) |>
      dplyr::transmute(
        nivel = dplyr::case_when(
          prioridade_estrategica == "Prioridade 1 — Crítica" & (crescimento_60mais_pct >= 65 | indice_envelhecimento >= 110) ~ "Crítico",
          prioridade_estrategica %in% c("Prioridade 1 — Crítica", "Prioridade 2 — Alta") ~ "Alto",
          TRUE ~ "Atenção"
        ),
        prioridade_estrategica,
        tipo_alerta = "Envelhecimento acelerado",
        escopo = "Município", ano, cenario, municipio, regiao_saude, macrorregiao,
        indice = indice_envelhecimento,
        mensagem = paste0(municipio, " deve ampliar fortemente a população idosa, elevando pressão sobre crônicos, reabilitação e cuidados prolongados."),
        recomendacao = "Estruturar linha de cuidado da pessoa idosa, reabilitação e gestão de doenças crônicas."
      ),
    base |>
      dplyr::filter(deficit_equipes_aps >= 8 | necessidade_novas_ubs >= 3 | prioridade_estrategica == "Prioridade 1 — Crítica") |>
      dplyr::transmute(
        nivel = dplyr::case_when(
          prioridade_estrategica == "Prioridade 1 — Crítica" & (deficit_equipes_aps >= 15 | necessidade_novas_ubs >= 5) ~ "Crítico",
          deficit_equipes_aps >= 10 | necessidade_novas_ubs >= 4 ~ "Alto",
          TRUE ~ "Atenção"
        ),
        prioridade_estrategica,
        tipo_alerta = "Necessidade de expansão APS",
        escopo = "Município", ano, cenario, municipio, regiao_saude, macrorregiao,
        indice = deficit_equipes_aps,
        mensagem = paste0(municipio, " pode demandar ", deficit_equipes_aps, " novas equipes APS e ", necessidade_novas_ubs, " UBS adicionais até ", ano, "."),
        recomendacao = "Planejar expansão territorial da APS, cobertura de ESF/eAP e reavaliar carteira de serviços da rede básica."
      ),
    base |>
      dplyr::filter(deficit_leitos >= 20 | deficit_uti >= 3 | prioridade_estrategica == "Prioridade 1 — Crítica") |>
      dplyr::transmute(
        nivel = dplyr::case_when(
          prioridade_estrategica == "Prioridade 1 — Crítica" & (deficit_uti >= 8 | deficit_leitos >= 80) ~ "Crítico",
          deficit_uti >= 4 | deficit_leitos >= 40 ~ "Alto",
          TRUE ~ "Atenção"
        ),
        prioridade_estrategica,
        tipo_alerta = "Pressão futura sobre hospital de referência",
        escopo = "Município", ano, cenario, municipio, regiao_saude, macrorregiao,
        indice = deficit_leitos + deficit_uti * 5,
        mensagem = paste0(municipio, " apresenta déficit potencial de ", deficit_leitos, " leitos e ", deficit_uti, " UTI."),
        recomendacao = "Cruzar com rede hospitalar real, HPP, distância, regulação e produção antes da decisão de investimento."
      )
  ) |>
    dplyr::mutate(peso_nivel = peso_nivel(nivel)) |>
    dplyr::arrange(dplyr::desc(peso_nivel), dplyr::desc(indice))
}

gerar_alertas_regionais <- function(df) {
  df |>
    dplyr::filter(cenario == "provavel", ano %in% c(2035, 2041), prioridade_estrategica %in% c("Prioridade 1 — Crítica", "Prioridade 2 — Alta")) |>
    dplyr::transmute(
      nivel = nivel_por_prioridade(prioridade_estrategica),
      prioridade_estrategica,
      tipo_alerta = "Região com pressão assistencial futura elevada",
      escopo = "Região de Saúde", ano, cenario,
      municipio = NA_character_, regiao_saude, macrorregiao,
      indice = pontuacao_prioridade,
      mensagem = paste0("A região ", regiao_saude, " apresenta ", prioridade_estrategica, " em ", ano, "."),
      recomendacao = "Avaliar capacidade regional, hospital de referência, exames, especialidades, HPP e fluxos assistenciais."
    ) |>
    dplyr::mutate(peso_nivel = peso_nivel(nivel))
}

alertas <- dplyr::bind_rows(
  gerar_alertas_municipais(pressao_mun),
  gerar_alertas_regionais(pressao_reg)
) |>
  dplyr::distinct(tipo_alerta, escopo, ano, cenario, municipio, regiao_saude, mensagem, .keep_all = TRUE) |>
  dplyr::arrange(dplyr::desc(peso_nivel), dplyr::desc(indice))

salvar_csv(alertas, "alertas_pressao_assistencial.csv")
message("Alertas executivos gerados com severidade balanceada: Crítico, Alto, Atenção e Informativo.")
