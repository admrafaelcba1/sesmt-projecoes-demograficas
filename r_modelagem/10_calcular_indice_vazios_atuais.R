# ============================================================
# Script 10 — Índice preliminar de Vazios Assistenciais Atuais
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
# Patch v34
#
# Este índice é uma camada analítica inicial para apoiar o Plano Diretor.
# Deve ser validado tecnicamente antes de ser usado como critério formal.
# ============================================================

source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

if (!exists("normalizar_texto")) {
  normalizar_texto <- function(x) {
    x |>
      as.character() |>
      stringr::str_squish() |>
      stringr::str_to_upper(locale = "pt_BR") |>
      stringi::stri_trans_general("Latin-ASCII")
  }
}

minmax_vazio <- function(x) {
  x <- as.numeric(x)
  if (length(x) == 0 || all(is.na(x))) return(rep(NA_real_, length(x)))
  r <- range(x, na.rm = TRUE)
  if (!is.finite(r[1]) || !is.finite(r[2]) || r[1] == r[2]) return(rep(50, length(x)))
  100 * (x - r[1]) / (r[2] - r[1])
}

classificar_vazio <- function(x) {
  dplyr::case_when(
    is.na(x) ~ "Sem informação",
    x >= 75 ~ "Crítico",
    x >= 55 ~ "Alto",
    x >= 35 ~ "Moderado",
    TRUE ~ "Baixo"
  )
}

carregar_regioes_validas_indice <- function() {
  caminhos <- c(
    file.path(PATH_RAW, "regionalizacao", "regionalizacao_mt.csv"),
    file.path(PATH_RAW, "regionalizacao", "regionalizacao_mt_template.csv")
  )
  caminho <- caminhos[file.exists(caminhos)][1]
  if (is.na(caminho) || !file.exists(caminho)) return(character(0))
  reg <- readr::read_csv(caminho, show_col_types = FALSE)
  names(reg) <- janitor::make_clean_names(names(reg))
  if (!"regiao_saude" %in% names(reg)) return(character(0))
  unique(stats::na.omit(normalizar_texto(reg$regiao_saude)))
}

score_por_indicador <- function(indicador_norm, valor, dimensao) {
  indicador_norm <- as.character(indicador_norm)
  valor <- as.numeric(valor)
  eh_var <- stringr::str_detect(indicador_norm, "VAR|VARIACAO|VAR_%|CRESCIMENTO")
  eh_sem <- stringr::str_detect(indicador_norm, "SEM|AUSENCIA|AUSENTE|VAZIO")
  eh_deficit <- stringr::str_detect(indicador_norm, "DEFICIT|RESULTADO|INSUFICIENCIA")
  eh_taxa <- stringr::str_detect(indicador_norm, "TAXA|TX_|MORTALIDADE|INTERNACAO")

  bruto <- dplyr::case_when(
    eh_var ~ pmax(0, -valor),
    eh_sem ~ pmax(0, valor),
    eh_deficit ~ pmax(0, valor),
    eh_taxa & dimensao == "epidemiologica" ~ pmax(0, valor),
    TRUE ~ pmax(0, valor)
  )
  bruto
}

arquivo_base <- file.path(PATH_PROCESSED, "base_estudo_vazios_long.csv")
regioes_validas <- carregar_regioes_validas_indice()

if (!file.exists(arquivo_base)) {
  vazio_mun <- tibble::tibble()
  vazio_reg <- tibble::tibble()
  validacao <- tibble::tibble(
    indicador = c("base_estudo_vazios_encontrada", "status", "observacao"),
    valor = c("FALSE", "Atenção", "Execute primeiro o script 09_tratar_estudo_vazios.R ou o pipeline completo.")
  )
  salvar_csv(vazio_mun, "indice_vazio_assistencial_atual_municipal.csv")
  salvar_csv(vazio_reg, "indice_vazio_assistencial_atual_regional.csv")
  salvar_csv(validacao, "validacao_indice_vazios_atuais.csv")
  message("base_estudo_vazios_long.csv não encontrada. Índice não calculado.")
} else {
  base <- readr::read_csv(arquivo_base, show_col_types = FALSE) |>
    dplyr::mutate(
      codigo_ibge = as.character(codigo_ibge),
      valor = suppressWarnings(as.numeric(valor)),
      indicador_norm = normalizar_texto(indicador),
      dimensao = as.character(dimensao),
      regiao_norm_check = normalizar_texto(regiao_saude)
    ) |>
    dplyr::filter(!is.na(valor)) |>
    dplyr::filter(length(regioes_validas) == 0 | is.na(regiao_norm_check) | regiao_norm_check == "" | regiao_norm_check %in% regioes_validas) |>
    dplyr::select(-regiao_norm_check)

  if (nrow(base) == 0) {
    vazio_mun <- tibble::tibble()
    vazio_reg <- tibble::tibble()
  } else {
    base_score <- base |>
      dplyr::mutate(
        valor_vazio_bruto = score_por_indicador(indicador_norm, valor, dimensao)
      ) |>
      dplyr::group_by(dimensao, indicador) |>
      dplyr::mutate(score_indicador = minmax_vazio(valor_vazio_bruto)) |>
      dplyr::ungroup()

    # Municipal
    mun_dim <- base_score |>
      dplyr::filter(linha_tipo == "municipal", !is.na(codigo_ibge), codigo_ibge != "") |>
      dplyr::group_by(codigo_ibge, municipio, regiao_saude, macrorregiao, dimensao) |>
      dplyr::summarise(
        score_dimensao = mean(score_indicador, na.rm = TRUE),
        indicadores_utilizados = dplyr::n_distinct(indicador),
        .groups = "drop"
      )

    if (nrow(mun_dim) > 0) {
      vazio_mun <- mun_dim |>
        tidyr::pivot_wider(
          names_from = dimensao,
          values_from = c(score_dimensao, indicadores_utilizados),
          values_fill = 0
        )
      for (cc in c("score_dimensao_epidemiologica", "score_dimensao_estrutural", "score_dimensao_operacional")) {
        if (!cc %in% names(vazio_mun)) vazio_mun[[cc]] <- 0
      }
      vazio_mun <- vazio_mun |>
        dplyr::mutate(
          risco_epidemiologico_atual = score_dimensao_epidemiologica,
          vazio_estrutural_atual = score_dimensao_estrutural,
          vazio_operacional_atual = score_dimensao_operacional,
          indice_vazio_atual = round(
            0.35 * risco_epidemiologico_atual +
              0.40 * vazio_estrutural_atual +
              0.25 * vazio_operacional_atual,
            2
          ),
          classificacao_vazio_atual = classificar_vazio(indice_vazio_atual),
          dimensao_critica = dplyr::case_when(
            vazio_estrutural_atual >= risco_epidemiologico_atual & vazio_estrutural_atual >= vazio_operacional_atual ~ "Estrutural",
            risco_epidemiologico_atual >= vazio_estrutural_atual & risco_epidemiologico_atual >= vazio_operacional_atual ~ "Epidemiológica",
            TRUE ~ "Operacional"
          ),
          fonte = "Estudo técnico de vazios assistenciais SES/MT — índice preliminar v34"
        ) |>
        dplyr::arrange(dplyr::desc(indice_vazio_atual))
    } else {
      vazio_mun <- tibble::tibble()
    }

    # Regional
    reg_dim <- base_score |>
      dplyr::filter(!is.na(regiao_saude), regiao_saude != "") |>
      dplyr::group_by(regiao_saude, macrorregiao, dimensao) |>
      dplyr::summarise(
        score_dimensao = mean(score_indicador, na.rm = TRUE),
        indicadores_utilizados = dplyr::n_distinct(indicador),
        .groups = "drop"
      )

    if (nrow(reg_dim) > 0) {
      vazio_reg <- reg_dim |>
        tidyr::pivot_wider(
          names_from = dimensao,
          values_from = c(score_dimensao, indicadores_utilizados),
          values_fill = 0
        )
      for (cc in c("score_dimensao_epidemiologica", "score_dimensao_estrutural", "score_dimensao_operacional")) {
        if (!cc %in% names(vazio_reg)) vazio_reg[[cc]] <- 0
      }
      vazio_reg <- vazio_reg |>
        dplyr::mutate(
          risco_epidemiologico_atual = score_dimensao_epidemiologica,
          vazio_estrutural_atual = score_dimensao_estrutural,
          vazio_operacional_atual = score_dimensao_operacional,
          indice_vazio_atual = round(
            0.35 * risco_epidemiologico_atual +
              0.40 * vazio_estrutural_atual +
              0.25 * vazio_operacional_atual,
            2
          ),
          classificacao_vazio_atual = classificar_vazio(indice_vazio_atual),
          dimensao_critica = dplyr::case_when(
            vazio_estrutural_atual >= risco_epidemiologico_atual & vazio_estrutural_atual >= vazio_operacional_atual ~ "Estrutural",
            risco_epidemiologico_atual >= vazio_estrutural_atual & risco_epidemiologico_atual >= vazio_operacional_atual ~ "Epidemiológica",
            TRUE ~ "Operacional"
          ),
          fonte = "Estudo técnico de vazios assistenciais SES/MT — índice preliminar v34"
        ) |>
        dplyr::arrange(dplyr::desc(indice_vazio_atual))
    } else {
      vazio_reg <- tibble::tibble()
    }
  }

  validacao <- tibble::tibble(
    indicador = c(
      "base_estudo_vazios_encontrada",
      "municipios_no_indice",
      "regioes_no_indice",
      "indice_preliminar",
      "status",
      "observacao"
    ),
    valor = c(
      "TRUE",
      as.character(ifelse(nrow(vazio_mun) > 0, dplyr::n_distinct(vazio_mun$codigo_ibge), 0)),
      as.character(ifelse(nrow(vazio_reg) > 0, dplyr::n_distinct(vazio_reg$regiao_saude), 0)),
      "TRUE",
      ifelse((nrow(vazio_reg) > 0 || nrow(vazio_mun) > 0) && (nrow(vazio_reg) == 0 || dplyr::n_distinct(vazio_reg$regiao_saude) <= 16), "OK", "Atenção"),
      "Índice preliminar v34 calculado por normalização interna dos indicadores disponíveis nas dimensões epidemiológica, estrutural e operacional. As regiões são filtradas pela regionalização oficial para evitar linhas não territoriais. Validar pesos e interpretação com área técnica/estatístico antes de uso formal."
    )
  )

  salvar_csv(vazio_mun, "indice_vazio_assistencial_atual_municipal.csv")
  salvar_csv(vazio_reg, "indice_vazio_assistencial_atual_regional.csv")
  salvar_csv(validacao, "validacao_indice_vazios_atuais.csv")

  message("Índice de vazios atuais calculado. Municípios: ", ifelse(nrow(vazio_mun) > 0, dplyr::n_distinct(vazio_mun$codigo_ibge), 0))
  message("Regiões: ", ifelse(nrow(vazio_reg) > 0, dplyr::n_distinct(vazio_reg$regiao_saude), 0))
}
