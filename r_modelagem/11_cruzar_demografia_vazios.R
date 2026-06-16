# ============================================================
# Script 11 — Cruzamento Pressão Demográfica Futura x Vazios Atuais
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
# Patch v33
#
# Cruza o sistema demográfico prospectivo com a camada de vazios
# assistenciais atuais derivada do estudo técnico.
# ============================================================

source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

minmax_vazio <- function(x) {
  x <- as.numeric(x)
  if (length(x) == 0 || all(is.na(x))) return(rep(NA_real_, length(x)))
  r <- range(x, na.rm = TRUE)
  if (!is.finite(r[1]) || !is.finite(r[2]) || r[1] == r[2]) return(rep(50, length(x)))
  100 * (x - r[1]) / (r[2] - r[1])
}

classificar_risco_integrado <- function(x) {
  dplyr::case_when(
    is.na(x) ~ "Sem informação",
    x >= 75 ~ "Crítico",
    x >= 55 ~ "Alto",
    x >= 35 ~ "Moderado",
    TRUE ~ "Baixo"
  )
}

arq_pressao <- file.path(PATH_PROCESSED, "pressao_assistencial_municipal_2026_2041.csv")
arq_vazio_mun <- file.path(PATH_PROCESSED, "indice_vazio_assistencial_atual_municipal.csv")
arq_vazio_reg <- file.path(PATH_PROCESSED, "indice_vazio_assistencial_atual_regional.csv")

if (!file.exists(arq_pressao)) {
  salvar_csv(tibble::tibble(), "pressao_demografica_x_vazio_municipal_2026_2041.csv")
  salvar_csv(tibble::tibble(), "pressao_demografica_x_vazio_regional_2026_2041.csv")
  salvar_csv(tibble::tibble(), "alertas_vazios_assistenciais.csv")
  message("Base de pressão assistencial municipal não encontrada. Cruzamento não calculado.")
} else {
  pressao <- readr::read_csv(arq_pressao, show_col_types = FALSE) |>
    dplyr::mutate(codigo_ibge = as.character(codigo_ibge))

  vazio_mun <- if (file.exists(arq_vazio_mun)) {
    readr::read_csv(arq_vazio_mun, show_col_types = FALSE) |>
      dplyr::mutate(codigo_ibge = as.character(codigo_ibge))
  } else {
    tibble::tibble()
  }

  vazio_reg <- if (file.exists(arq_vazio_reg)) {
    readr::read_csv(arq_vazio_reg, show_col_types = FALSE)
  } else {
    tibble::tibble()
  }

  if (nrow(vazio_mun) > 0) {
    cruzado <- pressao |>
      dplyr::left_join(
        vazio_mun |>
          dplyr::select(
            codigo_ibge,
            indice_vazio_atual,
            classificacao_vazio_atual,
            dimensao_critica,
            risco_epidemiologico_atual,
            vazio_estrutural_atual,
            vazio_operacional_atual
          ),
        by = "codigo_ibge"
      )
  } else if (nrow(vazio_reg) > 0) {
    cruzado <- pressao |>
      dplyr::left_join(
        vazio_reg |>
          dplyr::select(
            regiao_saude,
            indice_vazio_atual,
            classificacao_vazio_atual,
            dimensao_critica,
            risco_epidemiologico_atual,
            vazio_estrutural_atual,
            vazio_operacional_atual
          ),
        by = "regiao_saude"
      )
  } else {
    cruzado <- pressao |>
      dplyr::mutate(
        indice_vazio_atual = NA_real_,
        classificacao_vazio_atual = "Sem base do estudo",
        dimensao_critica = "Sem base do estudo",
        risco_epidemiologico_atual = NA_real_,
        vazio_estrutural_atual = NA_real_,
        vazio_operacional_atual = NA_real_
      )
  }

  cruzado <- cruzado |>
    dplyr::group_by(cenario, ano) |>
    dplyr::mutate(
      pressao_demografica_norm = minmax_vazio(indice_pressao_assistencial),
      envelhecimento_norm = minmax_vazio(indice_envelhecimento),
      indice_vazio_atual = dplyr::coalesce(as.numeric(indice_vazio_atual), 50),
      risco_agravamento_vazio = round(
        0.45 * pressao_demografica_norm +
          0.35 * indice_vazio_atual +
          0.20 * envelhecimento_norm,
        2
      ),
      classificacao_risco_integrado = classificar_risco_integrado(risco_agravamento_vazio),
      leitura_executiva = dplyr::case_when(
        classificacao_risco_integrado == "Crítico" ~ "Pressão futura crítica somada a vazio assistencial atual relevante. Priorizar análise técnica e plano de intervenção.",
        classificacao_risco_integrado == "Alto" ~ "Pressão futura alta com necessidade de validação da rede atual e definição de resposta regional.",
        classificacao_risco_integrado == "Moderado" ~ "Monitorar evolução demográfica e sinais de insuficiência assistencial.",
        TRUE ~ "Monitoramento de rotina."
      )
    ) |>
    dplyr::ungroup()

  regional <- cruzado |>
    dplyr::group_by(regiao_saude, macrorregiao, cenario, ano) |>
    dplyr::summarise(
      populacao_projetada = sum(populacao_projetada, na.rm = TRUE),
      indice_pressao_assistencial = mean(indice_pressao_assistencial, na.rm = TRUE),
      indice_vazio_atual = mean(indice_vazio_atual, na.rm = TRUE),
      risco_agravamento_vazio = mean(risco_agravamento_vazio, na.rm = TRUE),
      municipios = dplyr::n_distinct(codigo_ibge),
      dimensao_critica = names(sort(table(dimensao_critica), decreasing = TRUE))[1],
      .groups = "drop"
    ) |>
    dplyr::mutate(
      classificacao_risco_integrado = classificar_risco_integrado(risco_agravamento_vazio)
    ) |>
    dplyr::arrange(dplyr::desc(risco_agravamento_vazio))

  alertas <- cruzado |>
    dplyr::filter(cenario == "provavel", ano %in% c(2030, 2035, 2041)) |>
    dplyr::filter(classificacao_risco_integrado %in% c("Alto", "Crítico")) |>
    dplyr::arrange(dplyr::desc(risco_agravamento_vazio)) |>
    dplyr::mutate(
      severidade = classificacao_risco_integrado,
      alerta = paste0(
        severidade, " — ", municipio, " apresenta pressão futura combinada com vazio atual. Dimensão crítica: ", dimensao_critica, "."
      ),
      recomendacao = "Validar a rede atual, regulação, produção e carteira regional antes de decisão de investimento."
    ) |>
    dplyr::select(
      ano, cenario, codigo_ibge, municipio, regiao_saude, macrorregiao,
      risco_agravamento_vazio, classificacao_risco_integrado,
      indice_pressao_assistencial, indice_vazio_atual, dimensao_critica,
      alerta, recomendacao
    ) |>
    dplyr::slice_head(n = 300)

  salvar_csv(cruzado, "pressao_demografica_x_vazio_municipal_2026_2041.csv")
  salvar_csv(regional, "pressao_demografica_x_vazio_regional_2026_2041.csv")
  salvar_csv(alertas, "alertas_vazios_assistenciais.csv")

  validacao <- tibble::tibble(
    indicador = c(
      "cruzamento_realizado",
      "municipios_cruzados",
      "regioes_cruzadas",
      "alertas_gerados",
      "usa_indice_municipal",
      "usa_indice_regional_fallback",
      "observacao"
    ),
    valor = c(
      "TRUE",
      as.character(dplyr::n_distinct(cruzado$codigo_ibge)),
      as.character(dplyr::n_distinct(cruzado$regiao_saude)),
      as.character(nrow(alertas)),
      as.character(nrow(vazio_mun) > 0),
      as.character(nrow(vazio_mun) == 0 && nrow(vazio_reg) > 0),
      "Cruzamento inicial entre pressão demográfica futura e vazios atuais do estudo técnico. Índice e pesos devem ser validados tecnicamente."
    )
  )
  salvar_csv(validacao, "validacao_cruzamento_vazios.csv")

  message("Cruzamento demografia x vazios concluído. Municípios: ", dplyr::n_distinct(cruzado$codigo_ibge))
}
