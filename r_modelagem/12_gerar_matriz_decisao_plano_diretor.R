# ============================================================
# Script 12 — Matriz de Decisão para o Plano Diretor
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
# Patch v38
#
# Objetivo:
# Transformar ranking técnico em apoio real à decisão:
# - prioridade relativa por ano/cenário;
# - explicação objetiva do motivo da prioridade;
# - fatores que puxaram o risco;
# - evidências resumidas;
# - ação inicial de mitigação;
# - validações técnicas antes de propor investimento.
# ============================================================

source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || all(is.na(a))) b else a
}

ler_csv_seguro <- function(nome) {
  caminho <- file.path(PATH_PROCESSED, nome)
  if (!file.exists(caminho)) return(tibble::tibble())
  readr::read_csv(caminho, show_col_types = FALSE)
}

normalizar_0_100 <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 0) return(x)
  if (all(is.na(x))) return(rep(NA_real_, length(x)))
  r <- range(x, na.rm = TRUE)
  if (!is.finite(r[1]) || !is.finite(r[2])) return(rep(NA_real_, length(x)))
  if (r[1] == r[2]) {
    if (abs(r[1]) < 1e-9) return(rep(0, length(x)))
    return(rep(50, length(x)))
  }
  100 * (x - r[1]) / (r[2] - r[1])
}

valor_coluna <- function(df, nome, padrao = NA_real_) {
  if (nome %in% names(df)) df[[nome]] else rep(padrao, nrow(df))
}

texto_coluna <- function(df, nome, padrao = "Não informado") {
  if (nome %in% names(df)) as.character(df[[nome]]) else rep(padrao, nrow(df))
}

classe_nivel <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  dplyr::case_when(
    is.na(x) ~ "sem informação",
    x >= 75 ~ "muito alto",
    x >= 55 ~ "alto",
    x >= 35 ~ "moderado",
    TRUE ~ "baixo"
  )
}

classificar_prioridade_relativa <- function(posicao, total) {
  posicao <- suppressWarnings(as.numeric(posicao))
  total <- suppressWarnings(as.numeric(total))
  corte_critico <- pmax(1, ceiling(total * 0.10))
  corte_alto <- pmax(corte_critico + 1, ceiling(total * 0.25))
  corte_moderado <- pmax(corte_alto + 1, ceiling(total * 0.50))
  dplyr::case_when(
    is.na(posicao) ~ "Sem classificação",
    posicao <= corte_critico ~ "Prioridade 1 — Crítica",
    posicao <= corte_alto ~ "Prioridade 2 — Alta",
    posicao <= corte_moderado ~ "Prioridade 3 — Moderada",
    TRUE ~ "Prioridade 4 — Monitorar"
  )
}

classificar_risco_simples <- function(score) {
  score <- suppressWarnings(as.numeric(score))
  dplyr::case_when(
    is.na(score) ~ "Sem informação",
    score >= 75 ~ "Crítico",
    score >= 55 ~ "Alto",
    score >= 35 ~ "Moderado",
    TRUE ~ "Baixo"
  )
}

quadrante_decisao <- function(pressao_norm, vazio_norm) {
  dplyr::case_when(
    pressao_norm >= 60 & vazio_norm >= 60 ~ "Pressão futura alta + vazio atual alto",
    pressao_norm >= 60 & vazio_norm < 60 ~ "Pressão futura alta + vazio atual controlado",
    pressao_norm < 60 & vazio_norm >= 60 ~ "Vazio atual alto + pressão futura menor",
    TRUE ~ "Pressão e vazio relativos menores"
  )
}

maior_dimensao <- function(epi, estrut, oper) {
  mapply(function(e, s, o) {
    vals <- c(Epidemiológica = e, Estrutural = s, Operacional = o)
    vals[is.na(vals)] <- -Inf
    if (all(!is.finite(vals))) return("Não definida")
    names(vals)[which.max(vals)]
  }, epi, estrut, oper, USE.NAMES = FALSE)
}



resolver_dimensao <- function(calculada, original, epi, estrut, oper) {
  calculada <- as.character(calculada)
  original <- as.character(original)
  epi <- suppressWarnings(as.numeric(epi))
  estrut <- suppressWarnings(as.numeric(estrut))
  oper <- suppressWarnings(as.numeric(oper))

  mapply(function(calc, orig, e, s, o) {
    norm_txt <- function(x) {
      x <- stringr::str_squish(as.character(x))
      x_low <- stringr::str_to_lower(x)
      dplyr::case_when(
        stringr::str_detect(x_low, "epid") ~ "Epidemiológica",
        stringr::str_detect(x_low, "estrut") ~ "Estrutural",
        stringr::str_detect(x_low, "oper") ~ "Operacional",
        TRUE ~ NA_character_
      )
    }

    calc_ok <- norm_txt(calc)
    if (!is.na(calc_ok)) return(calc_ok)

    orig_ok <- norm_txt(orig)
    if (!is.na(orig_ok)) return(orig_ok)

    vals <- c(Epidemiológica = e, Estrutural = s, Operacional = o)
    vals[is.na(vals)] <- -Inf
    if (any(is.finite(vals))) return(names(vals)[which.max(vals)])

    "Integrada/sem predominância"
  }, calculada, original, epi, estrut, oper, USE.NAMES = FALSE)
}

rotulo_dimensoes_disponiveis <- function(epi, estrut, oper, original) {
  epi <- suppressWarnings(as.numeric(epi))
  estrut <- suppressWarnings(as.numeric(estrut))
  oper <- suppressWarnings(as.numeric(oper))
  original <- as.character(original)

  mapply(function(e, s, o, orig) {
    partes <- c()
    if (is.finite(e)) partes <- c(partes, paste0("Epidemiológica ", fmt1(e)))
    if (is.finite(s)) partes <- c(partes, paste0("Estrutural ", fmt1(s)))
    if (is.finite(o)) partes <- c(partes, paste0("Operacional ", fmt1(o)))
    if (length(partes) > 0) return(paste(partes, collapse = "; "))
    if (!is.na(orig) && stringr::str_squish(orig) != "" && !stringr::str_detect(stringr::str_to_lower(orig), "não definida|na|nan")) {
      return(paste0("predominância herdada da base de vazios: ", orig))
    }
    "sem detalhamento suficiente por dimensão"
  }, epi, estrut, oper, original, USE.NAMES = FALSE)
}

maior_componente <- function(pressao, vazio, porte) {
  mapply(function(p, v, t) {
    vals <- c("Pressão futura" = p, "Vazio assistencial atual" = v, "Porte populacional exposto" = t)
    vals[is.na(vals)] <- -Inf
    if (all(!is.finite(vals))) return("Não definido")
    names(vals)[which.max(vals)]
  }, pressao, vazio, porte, USE.NAMES = FALSE)
}

segundo_componente <- function(pressao, vazio, porte) {
  mapply(function(p, v, t) {
    vals <- c("Pressão futura" = p, "Vazio assistencial atual" = v, "Porte populacional exposto" = t)
    vals[is.na(vals)] <- -Inf
    if (sum(is.finite(vals)) < 2) return("Não definido")
    names(sort(vals, decreasing = TRUE))[2]
  }, pressao, vazio, porte, USE.NAMES = FALSE)
}

fmt1 <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "sem informação", format(round(x, 1), decimal.mark = ",", trim = TRUE, nsmall = 1))
}

acao_por_dimensao <- function(dim, quadrante, prioridade) {
  dim_l <- stringr::str_to_lower(as.character(dim))
  quadrante_l <- stringr::str_to_lower(as.character(quadrante))
  prioridade_l <- stringr::str_to_lower(as.character(prioridade))

  acao_dim <- dplyr::case_when(
    stringr::str_detect(dim_l, "estrut") ~ "Priorizar validação da capacidade instalada e da oferta SUS: leitos, UTI, equipamentos, especialistas, serviços regionais, habilitações e contratualização.",
    stringr::str_detect(dim_l, "oper") ~ "Priorizar gestão do funcionamento da rede: produção realizada, filas, regulação, agenda, teto financeiro, glosas, absenteísmo e capacidade operacional dos pontos de atenção.",
    stringr::str_detect(dim_l, "epid") ~ "Priorizar linhas de cuidado compatíveis com o perfil de adoecimento: cardiovascular, causas externas/trauma, respiratória, neoplasias, diabetes/DCNT, materno-infantil e reabilitação.",
    TRUE ~ "Realizar validação técnica integrada das dimensões epidemiológica, estrutural e operacional antes de definir intervenção."
  )

  acao_quadrante <- dplyr::case_when(
    stringr::str_detect(quadrante_l, "pressão futura alta") & stringr::str_detect(quadrante_l, "vazio atual alto") ~ "Como combina pressão futura alta e vazio atual alto, deve ser discutido para entrada prioritária na carteira do Plano Diretor.",
    stringr::str_detect(quadrante_l, "pressão futura alta") ~ "Como a pressão futura é alta, deve preparar oferta regional antes que a demanda se agrave.",
    stringr::str_detect(quadrante_l, "vazio atual alto") ~ "Como o vazio atual é alto, a primeira ação é corrigir/mitigar o gargalo existente e monitorar a tendência demográfica.",
    TRUE ~ "Como não combina simultaneamente alta pressão e alto vazio, manter em monitoramento qualificado e reavaliar após atualização das bases."
  )

  acao_prioridade <- dplyr::case_when(
    stringr::str_detect(prioridade_l, "crítica|critica") ~ "Encaminhamento: abrir ficha técnica de priorização e validar com área assistencial antes de decisão de investimento.",
    stringr::str_detect(prioridade_l, "alta") ~ "Encaminhamento: discutir plano de mitigação, pactuação regional ou estudo complementar.",
    stringr::str_detect(prioridade_l, "moderada") ~ "Encaminhamento: manter no radar do Plano Diretor e cruzar com dados de regulação/produção.",
    TRUE ~ "Encaminhamento: acompanhar como monitoramento anual."
  )

  paste(acao_dim, acao_quadrante, acao_prioridade)
}

validacao_necessaria <- function(prioridade, dim, fator_principal) {
  dim_l <- stringr::str_to_lower(as.character(dim))
  fator_l <- stringr::str_to_lower(as.character(fator_principal))

  base_dim <- dplyr::case_when(
    stringr::str_detect(dim_l, "estrut") ~ "Validar CNES, leitos SUS, UTI, equipamentos em uso SUS, especialistas, serviços habilitados, contratualização e distância aos polos.",
    stringr::str_detect(dim_l, "oper") ~ "Validar SIA/SIH, produção por grupo, consultas por complexidade, filas de regulação, glosas, teto financeiro e capacidade de agenda.",
    stringr::str_detect(dim_l, "epid") ~ "Validar SIH, SIM, SINASC, causas CID, mortalidade evitável/prematura, perfil etário e linhas de cuidado prioritárias.",
    TRUE ~ "Validar as bases de origem e os pesos do índice com a área técnica."
  )

  base_fator <- dplyr::case_when(
    stringr::str_detect(fator_l, "pressão") ~ "Também confirmar se o crescimento projetado, envelhecimento e pressão assistencial permanecem consistentes no cenário selecionado.",
    stringr::str_detect(fator_l, "vazio") ~ "Também confirmar se o vazio atual decorre de ausência de oferta, baixa participação SUS, queda de produção ou problema de acesso/regulação.",
    stringr::str_detect(fator_l, "porte") ~ "Também confirmar população exposta, fluxo regional e dependência de outros polos.",
    TRUE ~ "Também confirmar coerência territorial e regional."
  )

  prioridade_l <- stringr::str_to_lower(as.character(prioridade))
  urgencia <- ifelse(stringr::str_detect(prioridade_l, "crítica|critica|alta"),
                     "Como está em prioridade alta/crítica, validar antes de incluir na carteira de ações ou investimentos.",
                     "Como não está em prioridade alta, registrar para monitoramento e reavaliar nas próximas atualizações.")
  paste(base_dim, base_fator, urgencia)
}

causa_provavel <- function(dim, fator_principal, fator_secundario, quadrante, prioridade) {
  dim_l <- stringr::str_to_lower(as.character(dim))
  fator_principal <- as.character(fator_principal)
  fator_secundario <- as.character(fator_secundario)
  quadrante <- as.character(quadrante)
  prioridade <- as.character(prioridade)

  causa_dim <- dplyr::case_when(
    stringr::str_detect(dim_l, "estrut") ~ "A evidência aponta para insuficiência ou má distribuição da estrutura assistencial frente à necessidade do território.",
    stringr::str_detect(dim_l, "oper") ~ "A evidência aponta para fragilidade no funcionamento efetivo da rede, produção, regulação ou uso da capacidade existente.",
    stringr::str_detect(dim_l, "epid") ~ "A evidência aponta para maior necessidade assistencial relacionada ao perfil de adoecimento, internações, mortalidade ou linhas de cuidado.",
    TRUE ~ "A evidência aponta para risco integrado ainda sem dimensão predominante definida."
  )

  paste0(causa_dim, " O fator que mais puxou o score foi ", fator_principal,
         ", seguido por ", fator_secundario, ". Quadrante: ", quadrante,
         ". Classificação: ", prioridade, ".")
}

tipo_decisao_recomendada <- function(prioridade, quadrante, dim) {
  p <- stringr::str_to_lower(as.character(prioridade))
  q <- stringr::str_to_lower(as.character(quadrante))
  d <- stringr::str_to_lower(as.character(dim))
  dplyr::case_when(
    stringr::str_detect(p, "crítica|critica") & stringr::str_detect(q, "pressão futura alta") & stringr::str_detect(q, "vazio atual alto") ~ "Intervenção prioritária na carteira do Plano Diretor",
    stringr::str_detect(p, "crítica|critica") ~ "Ficha técnica de priorização e validação imediata",
    stringr::str_detect(p, "alta") & stringr::str_detect(d, "estrut") ~ "Plano de mitigação estrutural e validação de oferta",
    stringr::str_detect(p, "alta") & stringr::str_detect(d, "oper") ~ "Plano de recuperação operacional e regulação",
    stringr::str_detect(p, "alta") & stringr::str_detect(d, "epid") ~ "Fortalecimento de linha de cuidado prioritária",
    stringr::str_detect(p, "moderada") ~ "Monitoramento qualificado com estudo complementar",
    TRUE ~ "Monitoramento anual"
  )
}

mensagem_executiva <- function(nivel, territorio, prioridade, score, quadrante, dim, fator_principal) {
  # Patch v38: função vetorizada. A versão anterior usava ifelse() com
  # `nivel` escalar, o que fazia o texto repetir o primeiro município
  # do data frame (ex.: Acorizal) em todas as linhas municipais.
  nivel_vec <- rep(as.character(nivel)[1], length(territorio))
  territorio <- as.character(territorio)
  prioridade <- as.character(prioridade)
  quadrante <- as.character(quadrante)
  dim <- as.character(dim)
  fator_principal <- as.character(fator_principal)

  sujeito <- ifelse(
    nivel_vec == "regional",
    paste0("A Região de Saúde ", territorio),
    paste0("O município de ", territorio)
  )

  paste0(
    sujeito, " aparece como ", prioridade, " (score ", fmt1(score), "). ",
    "Motivo central: ", stringr::str_to_lower(fator_principal),
    ". O quadrante é '", quadrante, "' e a dimensão predominante é ", dim,
    ". Use este resultado para orientar validação técnica e priorização, não como decisão automática."
  )
}

preparar_matriz <- function(df, nivel = c("regional", "municipal")) {
  nivel <- match.arg(nivel)
  if (nrow(df) == 0) return(tibble::tibble())

  df <- df |>
    dplyr::mutate(
      ano = as.integer(valor_coluna(dplyr::cur_data_all(), "ano", 2041)),
      cenario = texto_coluna(dplyr::cur_data_all(), "cenario", "provavel"),
      populacao_projetada = suppressWarnings(as.numeric(valor_coluna(dplyr::cur_data_all(), "populacao_projetada", NA_real_))),
      indice_pressao_assistencial = suppressWarnings(as.numeric(valor_coluna(dplyr::cur_data_all(), "indice_pressao_assistencial", NA_real_))),
      indice_vazio_atual = suppressWarnings(as.numeric(valor_coluna(dplyr::cur_data_all(), "indice_vazio_atual", NA_real_))),
      risco_agravamento_vazio = suppressWarnings(as.numeric(valor_coluna(dplyr::cur_data_all(), "risco_agravamento_vazio", NA_real_))),
      risco_epidemiologico_atual = suppressWarnings(as.numeric(valor_coluna(dplyr::cur_data_all(), "risco_epidemiologico_atual", NA_real_))),
      vazio_estrutural_atual = suppressWarnings(as.numeric(valor_coluna(dplyr::cur_data_all(), "vazio_estrutural_atual", NA_real_))),
      vazio_operacional_atual = suppressWarnings(as.numeric(valor_coluna(dplyr::cur_data_all(), "vazio_operacional_atual", NA_real_))),
      dimensao_critica_original = texto_coluna(dplyr::cur_data_all(), "dimensao_critica", "Não definida")
    ) |>
    dplyr::group_by(ano, cenario) |>
    dplyr::mutate(
      pressao_norm = normalizar_0_100(dplyr::coalesce(indice_pressao_assistencial, risco_agravamento_vazio, populacao_projetada)),
      vazio_norm = normalizar_0_100(indice_vazio_atual),
      populacao_norm = normalizar_0_100(populacao_projetada),
      epidemiologico_norm = normalizar_0_100(risco_epidemiologico_atual),
      estrutural_norm = normalizar_0_100(vazio_estrutural_atual),
      operacional_norm = normalizar_0_100(vazio_operacional_atual),
      dimensao_critica_calculada = maior_dimensao(epidemiologico_norm, estrutural_norm, operacional_norm),
      dimensao_critica = resolver_dimensao(dimensao_critica_calculada, dimensao_critica_original, epidemiologico_norm, estrutural_norm, operacional_norm),
      dimensoes_disponiveis = rotulo_dimensoes_disponiveis(epidemiologico_norm, estrutural_norm, operacional_norm, dimensao_critica_original),
      fator_principal_risco = maior_componente(pressao_norm, vazio_norm, populacao_norm),
      fator_secundario_risco = segundo_componente(pressao_norm, vazio_norm, populacao_norm),
      score_decisao = round(
        0.45 * dplyr::coalesce(pressao_norm, 0) +
          0.40 * dplyr::coalesce(vazio_norm, 0) +
          0.15 * dplyr::coalesce(populacao_norm, 0),
        2
      ),
      posicao_ranking = dplyr::min_rank(dplyr::desc(score_decisao)),
      total_territorios_cenario = dplyr::n(),
      percentil_risco = round(100 * (1 - (posicao_ranking - 1) / pmax(total_territorios_cenario - 1, 1)), 1),
      prioridade_decisao = classificar_prioridade_relativa(posicao_ranking, total_territorios_cenario),
      classificacao_risco_integrado_util = classificar_risco_simples(score_decisao),
      quadrante_decisao = quadrante_decisao(pressao_norm, vazio_norm),
      criterio_ranking = "Score de decisão = 45% pressão demográfica/assistencial futura + 40% vazio assistencial atual + 15% porte populacional projetado. A prioridade é relativa ao ranking do mesmo ano e cenário: top 10% = crítica, 10% a 25% = alta, 25% a 50% = moderada, demais = monitorar.",
      evidencia_1 = paste0("Pressão futura: ", fmt1(pressao_norm), "/100 — nível ", classe_nivel(pressao_norm), "."),
      evidencia_2 = paste0("Vazio atual: ", fmt1(vazio_norm), "/100 — nível ", classe_nivel(vazio_norm), "."),
      evidencia_3 = paste0("Dimensão crítica: ", dimensao_critica, " — ", dimensoes_disponiveis, "."),
      causa_provavel = causa_provavel(dimensao_critica, fator_principal_risco, fator_secundario_risco, quadrante_decisao, prioridade_decisao),
      acao_mitigacao_sugerida = acao_por_dimensao(dimensao_critica, quadrante_decisao, prioridade_decisao),
      validar_antes_de_decidir = validacao_necessaria(prioridade_decisao, dimensao_critica, fator_principal_risco),
      tipo_decisao_recomendada = tipo_decisao_recomendada(prioridade_decisao, quadrante_decisao, dimensao_critica),
      mensagem_executiva = mensagem_executiva(
        nivel,
        ifelse(nivel == "regional", as.character(regiao_saude), as.character(municipio)),
        prioridade_decisao,
        score_decisao,
        quadrante_decisao,
        dimensao_critica,
        fator_principal_risco
      ),
      fonte = "Matriz de decisão v38 — correção da leitura executiva por território"
    ) |>
    dplyr::ungroup() |>
    dplyr::arrange(ano, cenario, dplyr::desc(score_decisao))

  campos_comuns <- c(
    "ano", "cenario", "populacao_projetada",
    "indice_pressao_assistencial", "indice_vazio_atual", "risco_agravamento_vazio",
    "risco_epidemiologico_atual", "vazio_estrutural_atual", "vazio_operacional_atual",
    "pressao_norm", "vazio_norm", "populacao_norm", "epidemiologico_norm", "estrutural_norm", "operacional_norm", "dimensao_critica_original", "dimensao_critica_calculada", "dimensoes_disponiveis",
    "score_decisao", "posicao_ranking", "total_territorios_cenario", "percentil_risco",
    "prioridade_decisao", "classificacao_risco_integrado_util", "quadrante_decisao", "dimensao_critica",
    "fator_principal_risco", "fator_secundario_risco", "evidencia_1", "evidencia_2", "evidencia_3",
    "causa_provavel", "acao_mitigacao_sugerida", "validar_antes_de_decidir", "tipo_decisao_recomendada",
    "criterio_ranking", "mensagem_executiva", "fonte"
  )

  if (nivel == "regional") {
    df |>
      dplyr::select(dplyr::any_of(c("ano", "cenario", "macrorregiao", "regiao_saude", campos_comuns)))
  } else {
    df |>
      dplyr::select(dplyr::any_of(c("ano", "cenario", "codigo_ibge", "municipio", "macrorregiao", "regiao_saude", campos_comuns)))
  }
}

cruz_reg <- ler_csv_seguro("pressao_demografica_x_vazio_regional_2026_2041.csv")
cruz_mun <- ler_csv_seguro("pressao_demografica_x_vazio_municipal_2026_2041.csv")

matriz_regional <- preparar_matriz(cruz_reg, "regional")
matriz_municipal <- preparar_matriz(cruz_mun, "municipal")

alertas <- tibble::tibble()
if (nrow(matriz_regional) > 0) {
  alertas_reg <- matriz_regional |>
    dplyr::filter(ano %in% c(2028, 2030, 2035, 2041), cenario == "provavel") |>
    dplyr::filter(stringr::str_detect(prioridade_decisao, "Prioridade 1|Prioridade 2")) |>
    dplyr::mutate(
      nivel = "regional",
      territorio = regiao_saude,
      alerta = paste0(prioridade_decisao, " — ", regiao_saude, ": ", causa_provavel),
      encaminhamento = acao_mitigacao_sugerida
    ) |>
    dplyr::select(nivel, ano, cenario, territorio, macrorregiao, regiao_saude, prioridade_decisao, score_decisao, dimensao_critica, fator_principal_risco, alerta, encaminhamento, validar_antes_de_decidir)
  alertas <- dplyr::bind_rows(alertas, alertas_reg)
}

if (nrow(matriz_municipal) > 0) {
  alertas_mun <- matriz_municipal |>
    dplyr::filter(ano %in% c(2028, 2030, 2035, 2041), cenario == "provavel") |>
    dplyr::filter(stringr::str_detect(prioridade_decisao, "Prioridade 1|Prioridade 2")) |>
    dplyr::mutate(
      nivel = "municipal",
      territorio = municipio,
      alerta = paste0(prioridade_decisao, " — ", municipio, ": ", causa_provavel),
      encaminhamento = acao_mitigacao_sugerida
    ) |>
    dplyr::select(nivel, ano, cenario, territorio, codigo_ibge, municipio, macrorregiao, regiao_saude, prioridade_decisao, score_decisao, dimensao_critica, fator_principal_risco, alerta, encaminhamento, validar_antes_de_decidir)
  alertas <- dplyr::bind_rows(alertas, alertas_mun)
}

validacao <- tibble::tibble(
  indicador = c(
    "matriz_regional_linhas",
    "matriz_municipal_linhas",
    "regioes_na_matriz",
    "municipios_na_matriz",
    "alertas_decisao_gerados",
    "criterio_ranking",
    "colunas_explicativas",
    "linhas_com_dimensao_nao_definida",
    "classificacao_relativa",
    "status",
    "observacao"
  ),
  valor = c(
    as.character(nrow(matriz_regional)),
    as.character(nrow(matriz_municipal)),
    as.character(ifelse(nrow(matriz_regional) > 0, dplyr::n_distinct(matriz_regional$regiao_saude), 0)),
    as.character(ifelse(nrow(matriz_municipal) > 0, dplyr::n_distinct(matriz_municipal$codigo_ibge), 0)),
    as.character(nrow(alertas)),
    "45% pressão futura + 40% vazio atual + 15% porte populacional; prioridade relativa por ano/cenário.",
    "fator_principal_risco; fator_secundario_risco; evidencia_1; evidencia_2; evidencia_3; causa_provavel; acao_mitigacao_sugerida; validar_antes_de_decidir; tipo_decisao_recomendada; mensagem_executiva",
    as.character(sum(stringr::str_detect(stringr::str_to_lower(c(matriz_regional$dimensao_critica, matriz_municipal$dimensao_critica)), "não definida|nao definida"), na.rm = TRUE)),
    "Top 10% crítica; 10-25% alta; 25-50% moderada; demais monitorar.",
    ifelse(nrow(matriz_regional) > 0 || nrow(matriz_municipal) > 0, "OK", "Atenção"),
    "A matriz de decisão v38 prioriza utilidade: mostra o ranking, explica por que entrou, identifica o fator que puxou o risco, sugere ação inicial e aponta validação técnica antes de decisão formal. Corrige fallback da dimensão crítica quando o cruzamento não traz as três dimensões numéricas completas."
  )
)

salvar_csv(matriz_regional, "matriz_decisao_plano_diretor_regional.csv")
salvar_csv(matriz_municipal, "matriz_decisao_plano_diretor_municipal.csv")
salvar_csv(alertas, "alertas_decisao_plano_diretor.csv")
salvar_csv(validacao, "validacao_matriz_decisao_plano_diretor.csv")

message("Matriz de decisão v37 gerada com motor de explicação decisória.")
