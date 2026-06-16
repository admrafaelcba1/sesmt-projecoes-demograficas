# ============================================================
# Script 02 — Tratar projeção oficial IBGE para Mato Grosso
# Tabela 1 — População por sexo e idade simples — Revisão 2024
# ============================================================
# Entrada esperada:
# data/raw/ibge_projecao_uf/projecoes_2024_tab1_idade_simples.xlsx
#
# Saída gerada:
# data/processed/projecao_mt_ibge_2026_2041.csv
# ============================================================

source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

arquivo_ibge_padrao <- file.path(DIRS_RAW$ibge_projecao_uf, "projecoes_2024_tab1_idade_simples.xlsx")

# Procura também variações com sufixo, como "(1)", para evitar falha por nome do download.
encontrar_arquivo_tab1 <- function() {
  if (file.exists(arquivo_ibge_padrao)) return(arquivo_ibge_padrao)

  candidatos <- list.files(
    DIRS_RAW$ibge_projecao_uf,
    pattern = "projecoes_2024_tab1_idade_simples.*\\.xlsx$",
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(candidatos) > 0) {
    warning(
      "Arquivo padrão não encontrado com o nome exato, mas encontrei: ",
      basename(candidatos[1]),
      ". Recomenda-se renomear para projecoes_2024_tab1_idade_simples.xlsx."
    )
    return(candidatos[1])
  }

  return(NA_character_)
}

gerar_projecao_mt_simulada <- function() {
  tibble::tibble(
    ano = ANOS_PROJECAO,
    populacao_total = round(seq(3900000, 4650000, length.out = length(ANOS_PROJECAO))),
    share_0_14 = seq(0.215, 0.180, length.out = length(ANOS_PROJECAO)),
    share_60mais = seq(0.132, 0.205, length.out = length(ANOS_PROJECAO)),
    share_80mais = seq(0.018, 0.036, length.out = length(ANOS_PROJECAO))
  ) |>
    dplyr::mutate(
      pop_0_14 = round(populacao_total * share_0_14),
      pop_60mais = round(populacao_total * share_60mais),
      pop_80mais = round(populacao_total * share_80mais),
      pop_15_59 = populacao_total - pop_0_14 - pop_60mais,
      mulheres_15_49 = round(populacao_total * seq(0.255, 0.235, length.out = dplyr::n())),
      share_15_59 = round(pop_15_59 / populacao_total, 6),
      share_mulheres_15_49 = round(mulheres_15_49 / populacao_total, 6),
      fonte = "SIMULADO - substituir pela Projeção da População IBGE Revisão 2024",
      dado_simulado = TRUE,
      observacao = "Base demonstrativa gerada automaticamente porque a planilha oficial não foi localizada ou não pôde ser interpretada."
    ) |>
    dplyr::select(
      ano, populacao_total, pop_0_14, pop_15_59, pop_60mais, pop_80mais,
      mulheres_15_49, share_0_14, share_15_59, share_60mais, share_80mais,
      share_mulheres_15_49, fonte, dado_simulado, observacao
    )
}

tratar_tab1_idade_simples_ibge <- function(caminho) {
  message("Lendo planilha oficial do IBGE: ", caminho)

  abas <- readxl::excel_sheets(caminho)
  aba <- abas[stringr::str_detect(normalizar_texto(abas), "IDADE|POP_IDADE|SIMPLES")][1]
  if (is.na(aba)) aba <- abas[1]
  message("Aba selecionada: ", aba)

  # A planilha oficial da Tabela 1 possui cabeçalho institucional nas primeiras linhas.
  # A linha 6 contém: IDADE, SEXO, CÓD., SIGLA, LOCAL, 2000, 2001, ..., 2070.
  bruto <- suppressMessages(
    readxl::read_excel(
      caminho,
      sheet = aba,
      skip = 5,
      col_names = FALSE,
      .name_repair = "minimal"
    )
  )

  if (nrow(bruto) < 10 || ncol(bruto) < 10) {
    stop("A planilha foi lida, mas o formato não parece ser o da Tabela 1 do IBGE.")
  }

  cabecalho <- as.character(unlist(bruto[1, ]))
  dados <- bruto[-1, ]

  nomes_anos <- suppressWarnings(as.integer(cabecalho[6:length(cabecalho)]))
  if (all(is.na(nomes_anos))) {
    stop("Não foi possível identificar as colunas de anos da planilha oficial.")
  }

  names(dados)[1:5] <- c("idade", "sexo", "codigo", "sigla", "local")
  names(dados)[6:ncol(dados)] <- as.character(nomes_anos)

  anos_disponiveis <- intersect(as.character(ANOS_PROJECAO), names(dados))
  if (length(anos_disponiveis) != length(ANOS_PROJECAO)) {
    stop("A planilha não contém todos os anos esperados de 2026 a 2041.")
  }

  dados_mt <- dados |>
    dplyr::mutate(
      idade = suppressWarnings(as.integer(idade)),
      sexo = as.character(sexo),
      codigo = suppressWarnings(as.integer(codigo)),
      sigla = as.character(sigla),
      local = as.character(local)
    ) |>
    dplyr::filter(
      !is.na(idade),
      normalizar_texto(sigla) == normalizar_texto(SIGLA_UF_ANALISE)
    )

  if (nrow(dados_mt) == 0) {
    stop("A planilha foi lida, mas Mato Grosso/MT não foi encontrado.")
  }

  dados_longos <- dados_mt |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(anos_disponiveis),
      names_to = "ano",
      values_to = "populacao"
    ) |>
    dplyr::mutate(
      ano = as.integer(ano),
      populacao = suppressWarnings(as.numeric(populacao)),
      sexo_norm = normalizar_texto(sexo)
    ) |>
    dplyr::filter(
      ano %in% ANOS_PROJECAO,
      !is.na(populacao)
    )

  dados_ambos <- dados_longos |>
    dplyr::filter(sexo_norm == "AMBOS")

  dados_mulheres <- dados_longos |>
    dplyr::filter(stringr::str_detect(sexo_norm, "MULHER"))

  if (nrow(dados_ambos) == 0) {
    stop("A planilha foi lida, mas não encontrei as linhas com sexo = 'Ambos' para Mato Grosso.")
  }

  resumo_ambos <- dados_ambos |>
    dplyr::group_by(ano) |>
    dplyr::summarise(
      populacao_total = round(sum(populacao, na.rm = TRUE)),
      pop_0_14 = round(sum(populacao[idade >= 0 & idade <= 14], na.rm = TRUE)),
      pop_15_59 = round(sum(populacao[idade >= 15 & idade <= 59], na.rm = TRUE)),
      pop_60mais = round(sum(populacao[idade >= 60], na.rm = TRUE)),
      pop_80mais = round(sum(populacao[idade >= 80], na.rm = TRUE)),
      .groups = "drop"
    )

  resumo_mulheres <- dados_mulheres |>
    dplyr::group_by(ano) |>
    dplyr::summarise(
      mulheres_15_49 = round(sum(populacao[idade >= 15 & idade <= 49], na.rm = TRUE)),
      .groups = "drop"
    )

  resumo <- resumo_ambos |>
    dplyr::left_join(resumo_mulheres, by = "ano") |>
    dplyr::mutate(
      mulheres_15_49 = dplyr::if_else(is.na(mulheres_15_49), NA_real_, as.numeric(mulheres_15_49)),
      share_0_14 = round(pop_0_14 / populacao_total, 6),
      share_15_59 = round(pop_15_59 / populacao_total, 6),
      share_60mais = round(pop_60mais / populacao_total, 6),
      share_80mais = round(pop_80mais / populacao_total, 6),
      share_mulheres_15_49 = round(mulheres_15_49 / populacao_total, 6),
      fonte = "IBGE - Projeções da População Revisão 2024 - Tabela 1 idade simples",
      dado_simulado = FALSE,
      observacao = "Projeção oficial para Unidade da Federação. As projeções municipais derivadas são estimativas analíticas para planejamento, não projeções oficiais municipais do IBGE."
    ) |>
    dplyr::arrange(ano) |>
    dplyr::select(
      ano, populacao_total, pop_0_14, pop_15_59, pop_60mais, pop_80mais,
      mulheres_15_49, share_0_14, share_15_59, share_60mais, share_80mais,
      share_mulheres_15_49, fonte, dado_simulado, observacao
    )

  if (nrow(resumo) != length(ANOS_PROJECAO)) {
    warning("Foram gerados ", nrow(resumo), " anos, mas eram esperados ", length(ANOS_PROJECAO), ".")
  }

  resumo
}

arquivo_ibge <- encontrar_arquivo_tab1()

if (!is.na(arquivo_ibge) && file.exists(arquivo_ibge)) {
  projecao_mt <- tryCatch(
    tratar_tab1_idade_simples_ibge(arquivo_ibge),
    error = function(e) {
      warning("Falha ao tratar a planilha oficial: ", e$message, " | Gerando base simulada demonstrativa.")
      gerar_projecao_mt_simulada()
    }
  )
} else {
  warning("Planilha oficial não encontrada em ", arquivo_ibge_padrao, ". Gerando base simulada demonstrativa.")
  projecao_mt <- gerar_projecao_mt_simulada()
}

salvar_csv(projecao_mt, "projecao_mt_ibge_2026_2041.csv")

if (isFALSE(all(projecao_mt$dado_simulado))) {
  message("Tratamento concluído com base oficial do IBGE. Anos gerados: ", min(projecao_mt$ano), "-", max(projecao_mt$ano))
} else {
  message("Tratamento concluído com base simulada demonstrativa.")
}
