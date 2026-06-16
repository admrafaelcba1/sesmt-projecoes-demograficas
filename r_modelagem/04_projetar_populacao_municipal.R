# ============================================================
# Script 04 — Projeção municipal analítica 2026-2041
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
#
# Versão v32:
# - Mantém série histórica municipal real gerada pelo Script 03.
# - Aplica regra especial para municípios novos ou com série histórica insuficiente.
# - Aplica trava monotônica para município novo, evitando queda artificial após calibração estadual.
# - Boa Esperança do Norte permanece como 5101837, sem usar 5100025 como município analítico.
# - Municípios com menos de 3 anos válidos não usam tendência própria.
# - Para série insuficiente, usa taxa média regional, depois macrorregional, depois estadual.
# - Mantém 142 municípios únicos e calibra a soma municipal ao total estadual oficial IBGE/UF.
# ============================================================

source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")
source(file.path("r_modelagem", "01_padronizar_territorio.R"), encoding = "UTF-8")

# ------------------------------------------------------------
# Funções auxiliares robustas
# ------------------------------------------------------------
coluna_ou_padrao <- function(df, nome, padrao = NA) {
  if (nome %in% names(df)) df[[nome]] else rep(padrao, nrow(df))
}

para_numero <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "\\u00a0", " ")
  x <- stringr::str_squish(x)
  x <- stringr::str_replace_all(x, "[^0-9,.-]", "")
  tem_virgula <- grepl(",", x, fixed = TRUE)
  x[tem_virgula] <- gsub(",", ".", gsub("\\.", "", x[tem_virgula]))
  x[x == ""] <- NA_character_
  suppressWarnings(as.numeric(x))
}

normalizar_booleano <- function(x) {
  x <- as.character(x)
  dplyr::case_when(
    x %in% c("FALSE", "False", "false", "0", "Não", "NAO", "não") ~ FALSE,
    x %in% c("TRUE", "True", "true", "1", "Sim", "SIM", "sim") ~ TRUE,
    TRUE ~ FALSE
  )
}

classificar_tendencia_hist <- function(taxa) {
  dplyr::case_when(
    is.na(taxa) ~ "Série insuficiente",
    taxa >= 0.035 ~ "Tendência muito acelerada",
    taxa >= 0.020 ~ "Tendência acelerada",
    taxa >= 0.008 ~ "Tendência moderada",
    taxa >= 0.000 ~ "Tendência baixa",
    TRUE ~ "Tendência de redução"
  )
}

# ------------------------------------------------------------
# Leitura das bases obrigatórias
# ------------------------------------------------------------
serie <- ler_csv_processado("serie_municipal_populacao_2019_2026.csv") |> janitor::clean_names()
projecao_uf <- ler_csv_processado("projecao_mt_ibge_2026_2041.csv") |> janitor::clean_names()

if (nrow(serie) == 0) stop("serie_municipal_populacao_2019_2026.csv está vazia. Rode o script 03.", call. = FALSE)
if (nrow(projecao_uf) == 0 || !"populacao_total" %in% names(projecao_uf)) {
  stop("projecao_mt_ibge_2026_2041.csv não encontrada ou sem populacao_total. A projeção estadual do IBGE é obrigatória.", call. = FALSE)
}

# Garante codigo_ibge mesmo se a série vier com cod_ibge.
if (!"codigo_ibge" %in% names(serie) && "cod_ibge" %in% names(serie)) serie$codigo_ibge <- serie$cod_ibge
if (!"codigo_ibge" %in% names(serie)) stop("Série municipal sem codigo_ibge/cod_ibge.", call. = FALSE)
if (!"municipio" %in% names(serie)) stop("Série municipal sem coluna municipio.", call. = FALSE)
if (!"ano" %in% names(serie)) stop("Série municipal sem coluna ano.", call. = FALSE)
if (!"populacao" %in% names(serie)) stop("Série municipal sem coluna populacao.", call. = FALSE)

serie$regiao_saude <- coluna_ou_padrao(serie, "regiao_saude", "Não informado")
serie$macrorregiao <- coluna_ou_padrao(serie, "macrorregiao", "Não informado")
serie$polo_regional <- coluna_ou_padrao(serie, "polo_regional", "")
serie$fator_economico <- coluna_ou_padrao(serie, "fator_economico", "outro")
serie$fonte <- coluna_ou_padrao(serie, "fonte", "Série municipal")
serie$dado_simulado <- coluna_ou_padrao(serie, "dado_simulado", FALSE)

serie <- serie |>
  dplyr::mutate(
    codigo_ibge = suppressWarnings(as.integer(para_numero(codigo_ibge))),
    municipio = stringr::str_squish(as.character(municipio)),
    ano = suppressWarnings(as.integer(para_numero(ano))),
    populacao = suppressWarnings(as.numeric(para_numero(populacao))),
    regiao_saude = dplyr::if_else(is.na(regiao_saude) | stringr::str_squish(as.character(regiao_saude)) == "", "Não informado", stringr::str_squish(as.character(regiao_saude))),
    macrorregiao = dplyr::if_else(is.na(macrorregiao) | stringr::str_squish(as.character(macrorregiao)) == "", "Não informado", stringr::str_squish(as.character(macrorregiao))),
    polo_regional = dplyr::if_else(is.na(polo_regional), "", stringr::str_squish(as.character(polo_regional))),
    fator_economico = dplyr::if_else(is.na(fator_economico) | stringr::str_squish(as.character(fator_economico)) == "", "outro", stringr::str_squish(as.character(fator_economico))),
    dado_simulado = normalizar_booleano(dado_simulado)
  ) |>
  padronizar_territorio_df("codigo_ibge", "municipio", "projecao_municipal_v29") |>
  dplyr::filter(!is.na(codigo_ibge), !is.na(ano), !is.na(populacao), populacao > 0)

# Deduplica com prioridade para população válida maior, sem interromper por duplicidade residual.
serie <- serie |>
  dplyr::arrange(codigo_ibge, ano, dplyr::desc(!dado_simulado), dplyr::desc(populacao)) |>
  dplyr::group_by(codigo_ibge, ano) |>
  dplyr::summarise(
    municipio = dplyr::first(municipio),
    regiao_saude = dplyr::first(regiao_saude),
    macrorregiao = dplyr::first(macrorregiao),
    polo_regional = dplyr::first(polo_regional),
    fator_economico = dplyr::first(fator_economico),
    populacao = dplyr::first(populacao),
    fonte = paste(unique(fonte), collapse = "; "),
    dado_simulado = any(dado_simulado, na.rm = TRUE),
    .groups = "drop"
  )

municipios_serie <- dplyr::n_distinct(serie$codigo_ibge)
if (municipios_serie != 142) {
  stop("A série municipal possui ", municipios_serie, " municípios únicos no conjunto total. O esperado é 142. Verifique a padronização territorial.", call. = FALSE)
}
if (any(serie$codigo_ibge == COD_BEN_ALIAS, na.rm = TRUE)) {
  stop("Código 5100025 ainda aparece na série municipal. Boa Esperança do Norte deve ficar apenas como 5101837.", call. = FALSE)
}

# ------------------------------------------------------------
# Tendência histórica municipal
# ------------------------------------------------------------
base_taxas <- serie |>
  dplyr::arrange(codigo_ibge, ano) |>
  dplyr::group_by(codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico) |>
  dplyr::summarise(
    ano_inicial_serie = min(ano, na.rm = TRUE),
    ano_final_serie = max(ano, na.rm = TRUE),
    pop_inicial_serie = populacao[which.min(ano)][1],
    pop_ultima_serie = populacao[which.max(ano)][1],
    anos_observados = dplyr::n_distinct(ano),
    anos_disponiveis = paste(sort(unique(ano)), collapse = ", "),
    dado_simulado_municipal = any(dado_simulado, na.rm = TRUE),
    fonte_serie_municipal = paste(unique(fonte), collapse = "; "),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    anos_intervalo = pmax(ano_final_serie - ano_inicial_serie, 0),
    taxa_crescimento_historica = dplyr::case_when(
      anos_intervalo > 0 & pop_inicial_serie > 0 & pop_ultima_serie > 0 ~
        (pop_ultima_serie / pop_inicial_serie)^(1 / anos_intervalo) - 1,
      TRUE ~ 0
    ),
    taxa_crescimento_historica = dplyr::if_else(is.finite(taxa_crescimento_historica), taxa_crescimento_historica, 0),
    # Suavização para evitar distorções territoriais, outliers e saltos administrativos.
    taxa_crescimento_suavizada = pmax(pmin(taxa_crescimento_historica, 0.075), -0.025),
    # Regra v31: menos de 3 anos válidos não é série suficiente para tendência própria.
    serie_suficiente = anos_observados >= 3 & anos_intervalo >= 2,
    anos_historicos_validos = anos_observados,
    crescimento_absoluto_historico = pop_ultima_serie - pop_inicial_serie,
    crescimento_percentual_historico = dplyr::if_else(pop_inicial_serie > 0, (pop_ultima_serie / pop_inicial_serie - 1) * 100, NA_real_),
    status_serie_historica = dplyr::case_when(
      codigo_ibge == COD_BEN_OFICIAL & !serie_suficiente ~ "serie_insuficiente_municipio_novo",
      !serie_suficiente ~ "serie_insuficiente",
      TRUE ~ "serie_suficiente"
    ),
    tendencia_crescimento = classificar_tendencia_hist(dplyr::if_else(serie_suficiente, taxa_crescimento_suavizada, NA_real_))
  )

# Taxas de referência para municípios sem série suficiente.
# Ordem: média da região de saúde -> média da macrorregião -> média estadual.
taxa_estadual_referencia <- base_taxas |>
  dplyr::filter(serie_suficiente, is.finite(taxa_crescimento_suavizada)) |>
  dplyr::summarise(taxa = mean(taxa_crescimento_suavizada, na.rm = TRUE)) |>
  dplyr::pull(taxa)
if (length(taxa_estadual_referencia) == 0 || is.na(taxa_estadual_referencia) || !is.finite(taxa_estadual_referencia)) {
  taxa_estadual_referencia <- 0.010
}

taxas_regionais_referencia <- base_taxas |>
  dplyr::filter(serie_suficiente, is.finite(taxa_crescimento_suavizada)) |>
  dplyr::group_by(regiao_saude) |>
  dplyr::summarise(taxa_regional_referencia = mean(taxa_crescimento_suavizada, na.rm = TRUE), .groups = "drop")

taxas_macrorregionais_referencia <- base_taxas |>
  dplyr::filter(serie_suficiente, is.finite(taxa_crescimento_suavizada)) |>
  dplyr::group_by(macrorregiao) |>
  dplyr::summarise(taxa_macrorregional_referencia = mean(taxa_crescimento_suavizada, na.rm = TRUE), .groups = "drop")

base_taxas <- base_taxas |>
  dplyr::left_join(taxas_regionais_referencia, by = "regiao_saude") |>
  dplyr::left_join(taxas_macrorregionais_referencia, by = "macrorregiao") |>
  dplyr::mutate(
    taxa_estadual_referencia = taxa_estadual_referencia,
    metodo_projecao = dplyr::case_when(
      serie_suficiente ~ "tendencia_municipal",
      !is.na(taxa_regional_referencia) & is.finite(taxa_regional_referencia) ~ "media_regional",
      !is.na(taxa_macrorregional_referencia) & is.finite(taxa_macrorregional_referencia) ~ "media_macrorregional",
      TRUE ~ "media_estadual"
    ),
    taxa_crescimento_referencia = dplyr::case_when(
      serie_suficiente ~ taxa_crescimento_suavizada,
      metodo_projecao == "media_regional" ~ taxa_regional_referencia,
      metodo_projecao == "media_macrorregional" ~ taxa_macrorregional_referencia,
      TRUE ~ taxa_estadual_referencia
    ),
    # Para municípios novos/insuficientes, evita queda artificial por ausência de histórico próprio.
    taxa_crescimento_referencia = dplyr::if_else(
      !serie_suficiente,
      pmax(taxa_crescimento_referencia, 0),
      taxa_crescimento_referencia
    ),
    taxa_crescimento_referencia = pmax(pmin(taxa_crescimento_referencia, 0.075), -0.025),
    pop_2026_bruta = round(pop_ultima_serie * ((1 + taxa_crescimento_referencia) ^ pmax(0, 2026 - ano_final_serie))),
    pop_2026_bruta = pmax(pop_2026_bruta, 1)
  )

anos_reais_disponiveis <- sort(unique(serie$ano))
serie_global_suficiente <- length(anos_reais_disponiveis) >= 2 && any(base_taxas$serie_suficiente, na.rm = TRUE)

projecao_uf <- projecao_uf |>
  dplyr::mutate(
    ano = suppressWarnings(as.integer(ano)),
    populacao_total = suppressWarnings(as.numeric(populacao_total))
  )

uf_2026 <- projecao_uf$populacao_total[projecao_uf$ano == 2026][1]
if (is.na(uf_2026) || uf_2026 <= 0) stop("Projeção estadual 2026 não encontrada na base IBGE/UF.", call. = FALSE)

projecao_uf_alvo <- projecao_uf |>
  dplyr::select(ano, populacao_total_uf = populacao_total) |>
  dplyr::filter(ano %in% ANOS_PROJECAO) |>
  dplyr::mutate(total_alvo_conjunto = as.numeric(populacao_total_uf))

if (nrow(projecao_uf_alvo) != length(ANOS_PROJECAO)) {
  stop("A projeção estadual IBGE/UF não contém todos os anos de 2026 a 2041.", call. = FALSE)
}

# ------------------------------------------------------------
# Cenários conservador, provável e acelerado
# ------------------------------------------------------------
projecao_municipal <- tidyr::crossing(base_taxas, cenario = CENARIOS, ano = ANOS_PROJECAO) |>
  dplyr::mutate(
    anos_desde_2026 = ano - 2026,
    fator_economico_norm = normalizar_texto(fator_economico),
    fator_expansao = dplyr::case_when(
      stringr::str_detect(fator_economico_norm, "AGRO|LOGIST|FRONTEIRA|MINERACAO|MINERACAO|POLO") ~ 1.15,
      taxa_crescimento_suavizada >= 0.025 ~ 1.12,
      TRUE ~ 1.00
    ),
    taxa_crescimento_aplicada = dplyr::case_when(
      !serie_suficiente & cenario == "conservador" ~ taxa_crescimento_referencia * 0.75,
      !serie_suficiente & cenario == "provavel" ~ taxa_crescimento_referencia,
      !serie_suficiente & cenario == "acelerado" ~ taxa_crescimento_referencia * 1.15,
      cenario == "conservador" ~ taxa_crescimento_suavizada * 0.60,
      cenario == "provavel" ~ taxa_crescimento_suavizada,
      cenario == "acelerado" & taxa_crescimento_suavizada > 0 ~ taxa_crescimento_suavizada * 1.35 * fator_expansao,
      cenario == "acelerado" ~ taxa_crescimento_suavizada * 0.50,
      TRUE ~ taxa_crescimento_suavizada
    ),
    taxa_crescimento_aplicada = dplyr::if_else(!serie_suficiente, pmax(taxa_crescimento_aplicada, 0), taxa_crescimento_aplicada),
    taxa_crescimento_aplicada = pmax(pmin(taxa_crescimento_aplicada, 0.105), -0.025),
    populacao_bruta = pop_2026_bruta * ((1 + taxa_crescimento_aplicada) ^ anos_desde_2026)
  ) |>
  dplyr::left_join(projecao_uf_alvo, by = "ano") |>
  dplyr::group_by(cenario, ano) |>
  dplyr::mutate(
    total_bruto_ano = sum(populacao_bruta, na.rm = TRUE),
    total_alvo_ano = round(dplyr::first(total_alvo_conjunto)),
    populacao_calibrada = dplyr::if_else(total_bruto_ano > 0, populacao_bruta * total_alvo_ano / total_bruto_ano, populacao_bruta),
    populacao_base_arred = floor(populacao_calibrada),
    residuo_arredondamento = total_alvo_ano - sum(populacao_base_arred, na.rm = TRUE),
    fracao_arred = populacao_calibrada - populacao_base_arred,
    ordem_arredondamento = dplyr::row_number(dplyr::desc(fracao_arred)),
    populacao_projetada = populacao_base_arred + dplyr::if_else(ordem_arredondamento <= pmax(residuo_arredondamento, 0), 1, 0)
  ) |>
  dplyr::ungroup()

# ------------------------------------------------------------
# Trava metodológica v32 para município novo/série insuficiente
# ------------------------------------------------------------
# Após a calibração estadual, municípios classificados como
# serie_insuficiente_municipio_novo não devem apresentar queda artificial
# decorrente da ausência de série histórica própria.
# A trajetória desses municípios é travada para ser não decrescente dentro
# de cada cenário. Para preservar a soma estadual oficial do IBGE, o saldo
# é redistribuído proporcionalmente entre os demais municípios no mesmo
# ano/cenário.
projecao_municipal <- projecao_municipal |>
  dplyr::arrange(codigo_ibge, cenario, ano) |>
  dplyr::group_by(codigo_ibge, cenario) |>
  dplyr::mutate(
    populacao_projetada_pre_trava = as.numeric(populacao_projetada),
    populacao_projetada_travada_mun_novo = dplyr::if_else(
      status_serie_historica == "serie_insuficiente_municipio_novo",
      cummax(as.numeric(populacao_projetada)),
      as.numeric(populacao_projetada)
    ),
    trava_municipio_novo_aplicada = status_serie_historica == "serie_insuficiente_municipio_novo" &
      populacao_projetada_travada_mun_novo > populacao_projetada_pre_trava
  ) |>
  dplyr::ungroup() |>
  dplyr::group_by(cenario, ano) |>
  dplyr::mutate(
    total_alvo_ano_pos_trava = round(dplyr::first(total_alvo_conjunto)),
    total_municipios_novos_travados = sum(
      dplyr::if_else(
        status_serie_historica == "serie_insuficiente_municipio_novo",
        populacao_projetada_travada_mun_novo,
        0.0
      ),
      na.rm = TRUE
    ),
    total_nao_novos_original = sum(
      dplyr::if_else(
        status_serie_historica != "serie_insuficiente_municipio_novo",
        populacao_projetada_pre_trava,
        0.0
      ),
      na.rm = TRUE
    ),
    total_restante_nao_novos = pmax(total_alvo_ano_pos_trava - total_municipios_novos_travados, 0),
    populacao_calibrada_pos_trava = dplyr::case_when(
      status_serie_historica == "serie_insuficiente_municipio_novo" ~ populacao_projetada_travada_mun_novo,
      total_nao_novos_original > 0 ~ populacao_projetada_pre_trava * total_restante_nao_novos / total_nao_novos_original,
      TRUE ~ populacao_projetada_pre_trava
    ),
    populacao_base_arred_pos_trava = floor(populacao_calibrada_pos_trava),
    residuo_arredondamento_pos_trava = total_alvo_ano_pos_trava - sum(populacao_base_arred_pos_trava, na.rm = TRUE),
    fracao_arred_pos_trava = populacao_calibrada_pos_trava - populacao_base_arred_pos_trava,
    ordem_arredondamento_pos_trava = dplyr::row_number(dplyr::desc(fracao_arred_pos_trava)),
    populacao_projetada = populacao_base_arred_pos_trava + dplyr::if_else(
      ordem_arredondamento_pos_trava <= pmax(residuo_arredondamento_pos_trava, 0),
      1,
      0
    ),
    ajuste_trava_municipio_novo = populacao_projetada - populacao_projetada_pre_trava
  ) |>
  dplyr::ungroup()

projecao_municipal <- projecao_municipal |>
  dplyr::group_by(codigo_ibge, municipio, cenario) |>
  dplyr::mutate(
    pop_2026 = populacao_projetada[ano == 2026][1],
    pop_2041 = populacao_projetada[ano == 2041][1],
    crescimento_absoluto_2026_2041 = pop_2041 - pop_2026,
    crescimento_percentual_2026_2041 = round((pop_2041 / pmax(pop_2026, 1) - 1) * 100, 2)
  ) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    crescimento_abs_2026 = populacao_projetada - pop_2026,
    crescimento_pct_2026 = round((populacao_projetada / pmax(pop_2026, 1) - 1) * 100, 2),
    classificacao_crescimento = classificar_crescimento(crescimento_percentual_2026_2041),
    municipios_na_base = municipios_serie,
    base_municipal_completa = municipios_serie == 142,
    base_municipal_simulada = any(dado_simulado_municipal, na.rm = TRUE),
    metodo = dplyr::case_when(
      serie_suficiente ~ "Tendência histórica municipal observada, suavizada e calibrada à projeção estadual IBGE/UF.",
      metodo_projecao == "media_regional" ~ "Série municipal insuficiente; projeção calculada pela taxa média da região de saúde e calibrada à projeção estadual IBGE/UF.",
      metodo_projecao == "media_macrorregional" ~ "Série municipal insuficiente; projeção calculada pela taxa média da macrorregião e calibrada à projeção estadual IBGE/UF.",
      TRUE ~ "Série municipal insuficiente; projeção calculada pela taxa média estadual e calibrada à projeção estadual IBGE/UF."
    ),
    observacao_metodologica = dplyr::case_when(
      !serie_global_suficiente ~ "Os cenários não foram diferenciados porque a série histórica municipal disponível é insuficiente. Inserir estimativas anuais do IBGE/TCU para 2019–2025.",
      codigo_ibge == COD_BEN_OFICIAL & status_serie_historica == "serie_insuficiente_municipio_novo" ~ "Município com série histórica insuficiente por alteração territorial/criação recente. Projeção estimada com base na taxa média da região de saúde, macrorregião ou Estado, nesta ordem, calibrada pela projeção estadual do IBGE. Aplicada trava metodológica para evitar queda artificial por ausência de histórico próprio.",
      !serie_suficiente ~ "Município com série histórica insuficiente. Não foi usada tendência própria; projeção estimada por média regional, macrorregional ou estadual, calibrada pela projeção estadual do IBGE.",
      TRUE ~ "Estimativa analítica para planejamento; não é projeção oficial municipal do IBGE."
    ),
    cod_ibge = codigo_ibge,
    taxa_media_anual_2019_2026 = taxa_crescimento_historica,
    metodologia = metodo
  ) |>
  dplyr::select(
    cod_ibge, codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico,
    cenario, ano, populacao_projetada, pop_2026,
    taxa_crescimento_historica, taxa_crescimento_aplicada, taxa_media_anual_2019_2026,
    crescimento_abs_2026, crescimento_pct_2026,
    crescimento_absoluto_2026_2041, crescimento_percentual_2026_2041,
    ano_inicial_serie, ano_final_serie, anos_observados, anos_historicos_validos, anos_disponiveis,
    status_serie_historica, metodo_projecao, tendencia_crescimento, classificacao_crescimento, municipios_na_base,
    populacao_projetada_pre_trava, trava_municipio_novo_aplicada, ajuste_trava_municipio_novo,
    taxa_crescimento_referencia, taxa_regional_referencia, taxa_macrorregional_referencia, taxa_estadual_referencia,
    base_municipal_completa, base_municipal_simulada, fonte_serie_municipal,
    metodo, metodologia, observacao_metodologica
  )

# ------------------------------------------------------------
# Projeção regional
# ------------------------------------------------------------
base_2041 <- projecao_municipal |>
  dplyr::filter(ano == 2041) |>
  dplyr::select(codigo_ibge, cenario, crescimento_absoluto_2026_2041)

projecao_regional <- projecao_municipal |>
  dplyr::group_by(regiao_saude, macrorregiao, cenario, ano) |>
  dplyr::summarise(
    populacao_projetada = sum(populacao_projetada, na.rm = TRUE),
    pop_2026 = sum(pop_2026, na.rm = TRUE),
    municipios = dplyr::n_distinct(codigo_ibge),
    taxa_crescimento_historica_media = mean(taxa_crescimento_historica, na.rm = TRUE),
    taxa_crescimento_aplicada_media = mean(taxa_crescimento_aplicada, na.rm = TRUE),
    base_municipal_completa = all(base_municipal_completa),
    base_municipal_simulada = any(base_municipal_simulada),
    .groups = "drop"
  ) |>
  dplyr::left_join(
    base_2041 |>
      dplyr::left_join(projecao_municipal |> dplyr::filter(ano == 2041) |> dplyr::select(codigo_ibge, regiao_saude, macrorregiao, cenario), by = c("codigo_ibge", "cenario")) |>
      dplyr::group_by(regiao_saude, macrorregiao, cenario) |>
      dplyr::summarise(crescimento_absoluto_2026_2041 = sum(crescimento_absoluto_2026_2041, na.rm = TRUE), .groups = "drop"),
    by = c("regiao_saude", "macrorregiao", "cenario")
  ) |>
  dplyr::mutate(
    crescimento_abs_2026 = populacao_projetada - pop_2026,
    crescimento_pct_2026 = round((populacao_projetada / pmax(pop_2026, 1) - 1) * 100, 2),
    classificacao_crescimento = classificar_crescimento(crescimento_pct_2026)
  )

# ------------------------------------------------------------
# Validação dos cenários
# ------------------------------------------------------------
divergencia_2041 <- projecao_municipal |>
  dplyr::filter(ano == 2041) |>
  dplyr::select(codigo_ibge, municipio, cenario, populacao_projetada) |>
  tidyr::pivot_wider(names_from = cenario, values_from = populacao_projetada)

# Garante colunas mesmo em situação anômala.
for (cc in CENARIOS) {
  if (!cc %in% names(divergencia_2041)) divergencia_2041[[cc]] <- NA_real_
}

divergencia_2041 <- divergencia_2041 |>
  dplyr::mutate(
    diferenca_acelerado_conservador = acelerado - conservador,
    diferenca_pct_acelerado_conservador = round((acelerado / pmax(conservador, 1) - 1) * 100, 2)
  )

maior_dif_abs <- suppressWarnings(max(abs(divergencia_2041$diferenca_acelerado_conservador), na.rm = TRUE))
maior_dif_pct <- suppressWarnings(max(abs(divergencia_2041$diferenca_pct_acelerado_conservador), na.rm = TRUE))
if (!is.finite(maior_dif_abs)) maior_dif_abs <- 0
if (!is.finite(maior_dif_pct)) maior_dif_pct <- 0

ben_probavel_validacao <- projecao_municipal |>
  dplyr::filter(codigo_ibge == COD_BEN_OFICIAL, cenario == "provavel") |>
  dplyr::arrange(ano)

boa_esperanca_queda_pos_trava <- FALSE
if (nrow(ben_probavel_validacao) >= 2) {
  boa_esperanca_queda_pos_trava <- any(diff(ben_probavel_validacao$populacao_projetada) < 0, na.rm = TRUE)
}

travas_municipio_novo_aplicadas <- sum(projecao_municipal$trava_municipio_novo_aplicada, na.rm = TRUE)

validacao_cenarios <- tibble::tibble(
  indicador = c(
    "anos_reais_disponiveis",
    "quantidade_anos_reais",
    "municipios_unicos_na_serie",
    "municipios_com_serie_suficiente",
    "municipios_sem_serie_suficiente",
    "municipios_novos_serie_insuficiente",
    "boa_esperanca_status_serie",
    "boa_esperanca_metodo_projecao",
    "cenarios_diferenciados",
    "maior_diferenca_municipal_2041",
    "maior_diferenca_pct_municipal_2041",
    "total_mt_2041_conservador",
    "total_mt_2041_provavel",
    "total_mt_2041_acelerado",
    "trava_municipio_novo_aplicada",
    "boa_esperanca_queda_pos_trava",
    "observacao"
  ),
  valor = c(
    paste(anos_reais_disponiveis, collapse = ", "),
    as.character(length(anos_reais_disponiveis)),
    as.character(municipios_serie),
    as.character(sum(base_taxas$serie_suficiente, na.rm = TRUE)),
    as.character(sum(!base_taxas$serie_suficiente, na.rm = TRUE)),
    as.character(sum(base_taxas$status_serie_historica == "serie_insuficiente_municipio_novo", na.rm = TRUE)),
    as.character(base_taxas$status_serie_historica[base_taxas$codigo_ibge == COD_BEN_OFICIAL][1]),
    as.character(base_taxas$metodo_projecao[base_taxas$codigo_ibge == COD_BEN_OFICIAL][1]),
    as.character(serie_global_suficiente && maior_dif_abs > 0),
    as.character(maior_dif_abs),
    as.character(maior_dif_pct),
    as.character(sum(projecao_municipal$populacao_projetada[projecao_municipal$ano == 2041 & projecao_municipal$cenario == "conservador"], na.rm = TRUE)),
    as.character(sum(projecao_municipal$populacao_projetada[projecao_municipal$ano == 2041 & projecao_municipal$cenario == "provavel"], na.rm = TRUE)),
    as.character(sum(projecao_municipal$populacao_projetada[projecao_municipal$ano == 2041 & projecao_municipal$cenario == "acelerado"], na.rm = TRUE)),
    as.character(travas_municipio_novo_aplicadas > 0),
    as.character(boa_esperanca_queda_pos_trava),
    ifelse(
      serie_global_suficiente,
      "Cenários calculados com tendência histórica municipal e calibrados ao total estadual IBGE. A soma estadual é igual nos cenários; a distribuição municipal é que se diferencia.",
      "Os cenários não foram diferenciados porque a série histórica municipal disponível é insuficiente. Inserir estimativas anuais do IBGE/TCU para 2019–2025."
    )
  )
)

# ------------------------------------------------------------
# Salvamento
# ------------------------------------------------------------
salvar_csv(projecao_municipal, "projecao_municipal_2026_2041.csv")
salvar_csv(projecao_regional, "projecao_regional_2026_2041.csv")
salvar_csv(validacao_cenarios, "validacao_cenarios.csv")

message("Projeção municipal concluída. Municípios projetados: ", municipios_serie)
message("Anos reais disponíveis na série municipal: ", paste(anos_reais_disponiveis, collapse = ", "))
message("Municípios com série suficiente: ", sum(base_taxas$serie_suficiente, na.rm = TRUE))
message("Soma municipal 2041/provável: ", sum(projecao_municipal$populacao_projetada[projecao_municipal$ano == 2041 & projecao_municipal$cenario == "provavel"], na.rm = TRUE))
message("Cenários diferenciados? ", ifelse(serie_global_suficiente && maior_dif_abs > 0, "sim", "não — série insuficiente ou sem variação municipal relevante"))
message("Boa Esperança do Norte — status: ", base_taxas$status_serie_historica[base_taxas$codigo_ibge == COD_BEN_OFICIAL][1], " | método: ", base_taxas$metodo_projecao[base_taxas$codigo_ibge == COD_BEN_OFICIAL][1])
