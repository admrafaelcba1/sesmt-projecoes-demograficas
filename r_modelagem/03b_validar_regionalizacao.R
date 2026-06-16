# ============================================================
# Script 03b — Regionalização e validação da base municipal
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
#
# Objetivo:
# - Corrigir nomes municipais capturados de forma imperfeita no XLS do IBGE.
# - Aplicar regionalização oficial, quando informada em data/raw/regionalizacao/regionalizacao_mt.csv.
# - Gerar template de regionalização quando a base oficial ainda não existir.
# - Gerar arquivos de qualidade/validação para o Streamlit.
# ============================================================
source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

serie_path <- file.path(PATH_PROCESSED, "serie_municipal_populacao_2019_2026.csv")
if (!file.exists(serie_path)) {
  stop("Arquivo serie_municipal_populacao_2019_2026.csv não encontrado. Execute o script 03 antes do 03b.")
}

serie <- readr::read_csv(serie_path, show_col_types = FALSE) |> janitor::clean_names()

# ------------------------------------------------------------
# Colunas mínimas defensivas
# ------------------------------------------------------------
colunas_padrao <- list(
  codigo_ibge = NA_integer_,
  municipio = NA_character_,
  regiao_saude = "Não informado",
  macrorregiao = "Não informado",
  polo_regional = "",
  fator_economico = "outro",
  ano = NA_integer_,
  populacao = NA_real_,
  fonte = "Fonte não informada",
  fonte_arquivo = "",
  dado_simulado = TRUE
)

for (nm in names(colunas_padrao)) {
  if (!nm %in% names(serie)) {
    serie[[nm]] <- colunas_padrao[[nm]]
  }
}

serie <- serie |>
  dplyr::mutate(
    codigo_ibge = suppressWarnings(as.integer(codigo_ibge)),
    municipio = stringr::str_squish(as.character(municipio)),
    ano = suppressWarnings(as.integer(ano)),
    populacao = suppressWarnings(as.numeric(populacao)),
    regiao_saude = dplyr::coalesce(stringr::str_squish(as.character(regiao_saude)), "Não informado"),
    macrorregiao = dplyr::coalesce(stringr::str_squish(as.character(macrorregiao)), "Não informado"),
    polo_regional = dplyr::coalesce(stringr::str_squish(as.character(polo_regional)), ""),
    fator_economico = dplyr::coalesce(stringr::str_squish(as.character(fator_economico)), "outro"),
    fonte = dplyr::coalesce(as.character(fonte), "Fonte não informada"),
    fonte_arquivo = dplyr::coalesce(as.character(fonte_arquivo), ""),
    dado_simulado = dplyr::case_when(
      as.character(dado_simulado) %in% c("FALSE", "False", "false", "0", "Não", "NAO") ~ FALSE,
      as.character(dado_simulado) %in% c("TRUE", "True", "true", "1", "Sim", "SIM") ~ TRUE,
      is.logical(dado_simulado) ~ as.logical(dado_simulado),
      TRUE ~ FALSE
    )
  ) |>
  dplyr::filter(!is.na(codigo_ibge), !is.na(ano), !is.na(populacao), populacao > 0)

# ------------------------------------------------------------
# Correções pontuais de nomes a partir do código IBGE
# ------------------------------------------------------------
correcoes_codigo <- tibble::tribble(
  ~codigo_ibge, ~municipio_corrigido,
  5100025L, "Boa Esperança do Norte"
)

serie <- serie |>
  dplyr::left_join(correcoes_codigo, by = "codigo_ibge") |>
  dplyr::mutate(
    municipio_original = municipio,
    municipio = dplyr::case_when(
      !is.na(municipio_corrigido) ~ municipio_corrigido,
      normalizar_texto(municipio) %in% c("PB", "MT", "UF", "COD", "CODIGO") ~ NA_character_,
      TRUE ~ municipio
    )
  ) |>
  dplyr::select(-municipio_corrigido) |>
  dplyr::mutate(
    municipio = stringr::str_squish(as.character(municipio)),
    municipio_norm = normalizar_texto(municipio)
  )

# ------------------------------------------------------------
# Leitura opcional da regionalização oficial/validada pela SES-MT
# ------------------------------------------------------------
regionalizacao_path <- file.path(DIRS_RAW$regionalizacao, "regionalizacao_mt.csv")
regionalizacao_existe <- file.exists(regionalizacao_path)

ler_regionalizacao <- function(caminho) {
  reg <- readr::read_csv(caminho, show_col_types = FALSE) |> janitor::clean_names()
  nomes <- names(reg)

  renomear_se_existir <- function(df, origem_padrao, destino) {
    possiveis <- nomes[stringr::str_detect(nomes, origem_padrao)]
    if (length(possiveis) > 0 && !destino %in% names(df)) {
      names(df)[names(df) == possiveis[1]] <- destino
    }
    df
  }

  reg <- renomear_se_existir(reg, "codigo_ibge|cod_ibge|cod_municipio|geocod|ibge", "codigo_ibge")
  reg <- renomear_se_existir(reg, "^municipio$|nome_municipio|municipio_nome", "municipio")
  reg <- renomear_se_existir(reg, "regiao.*saude|regional.*saude|regiao", "regiao_saude")
  reg <- renomear_se_existir(reg, "macro", "macrorregiao")
  reg <- renomear_se_existir(reg, "polo", "polo_regional")
  reg <- renomear_se_existir(reg, "fator|economico|perfil", "fator_economico")

  for (nm in c("codigo_ibge", "municipio", "regiao_saude", "macrorregiao", "polo_regional", "fator_economico")) {
    if (!nm %in% names(reg)) reg[[nm]] <- NA_character_
  }

  reg |>
    dplyr::mutate(
      codigo_ibge = suppressWarnings(as.integer(codigo_ibge)),
      municipio = stringr::str_squish(as.character(municipio)),
      municipio_norm = normalizar_texto(municipio),
      regiao_saude = dplyr::coalesce(stringr::str_squish(as.character(regiao_saude)), "Não informado"),
      macrorregiao = dplyr::coalesce(stringr::str_squish(as.character(macrorregiao)), "Não informado"),
      polo_regional = dplyr::coalesce(stringr::str_squish(as.character(polo_regional)), ""),
      fator_economico = dplyr::coalesce(stringr::str_squish(as.character(fator_economico)), "outro")
    ) |>
    dplyr::filter(!is.na(codigo_ibge) | !is.na(municipio_norm)) |>
    dplyr::distinct(codigo_ibge, municipio_norm, .keep_all = TRUE)
}

regionalizacao <- if (regionalizacao_existe) {
  message("Regionalização encontrada: ", regionalizacao_path)
  ler_regionalizacao(regionalizacao_path)
} else {
  message("Regionalização oficial ainda não encontrada. Gerando template para preenchimento em data/raw/regionalizacao/.")
  tibble::tibble(
    codigo_ibge = integer(), municipio = character(), municipio_norm = character(),
    regiao_saude = character(), macrorregiao = character(), polo_regional = character(), fator_economico = character()
  )
}

# ------------------------------------------------------------
# Template para a regionalização oficial/validada
# ------------------------------------------------------------
template_regionalizacao <- serie |>
  dplyr::group_by(codigo_ibge) |>
  dplyr::summarise(
    municipio = dplyr::first(municipio[!is.na(municipio) & municipio != ""]),
    regiao_saude = "PREENCHER",
    macrorregiao = "PREENCHER",
    polo_regional = "",
    fator_economico = "outro",
    observacao = "Preencher com base oficial SES/MT ou planilha validada do Plano Diretor.",
    .groups = "drop"
  ) |>
  dplyr::arrange(municipio)

readr::write_csv(
  template_regionalizacao,
  file.path(DIRS_RAW$regionalizacao, "regionalizacao_mt_template.csv"),
  na = ""
)

# ------------------------------------------------------------
# Aplicação da regionalização, quando existir
# ------------------------------------------------------------
serie_regionalizada <- serie |>
  dplyr::left_join(
    regionalizacao |>
      dplyr::select(codigo_ibge, regiao_saude_reg = regiao_saude, macrorregiao_reg = macrorregiao,
                    polo_regional_reg = polo_regional, fator_economico_reg = fator_economico) |>
      dplyr::filter(!is.na(codigo_ibge)) |>
      dplyr::distinct(codigo_ibge, .keep_all = TRUE),
    by = "codigo_ibge"
  ) |>
  dplyr::left_join(
    regionalizacao |>
      dplyr::select(municipio_norm, regiao_saude_nome = regiao_saude, macrorregiao_nome = macrorregiao,
                    polo_regional_nome = polo_regional, fator_economico_nome = fator_economico) |>
      dplyr::filter(!is.na(municipio_norm)) |>
      dplyr::distinct(municipio_norm, .keep_all = TRUE),
    by = "municipio_norm"
  ) |>
  dplyr::mutate(
    regiao_saude = dplyr::coalesce(
      dplyr::na_if(regiao_saude_reg, ""),
      dplyr::na_if(regiao_saude_nome, ""),
      dplyr::na_if(regiao_saude, ""),
      "Não informado"
    ),
    macrorregiao = dplyr::coalesce(
      dplyr::na_if(macrorregiao_reg, ""),
      dplyr::na_if(macrorregiao_nome, ""),
      dplyr::na_if(macrorregiao, ""),
      "Não informado"
    ),
    polo_regional = dplyr::coalesce(
      dplyr::na_if(polo_regional_reg, ""),
      dplyr::na_if(polo_regional_nome, ""),
      dplyr::na_if(polo_regional, ""),
      ""
    ),
    fator_economico = dplyr::coalesce(
      dplyr::na_if(fator_economico_reg, ""),
      dplyr::na_if(fator_economico_nome, ""),
      dplyr::na_if(fator_economico, ""),
      "outro"
    ),
    regiao_saude = dplyr::if_else(regiao_saude %in% c("PREENCHER", "Preencher"), "Não informado", regiao_saude),
    macrorregiao = dplyr::if_else(macrorregiao %in% c("PREENCHER", "Preencher"), "Não informado", macrorregiao),
    regionalizacao_informada = !regiao_saude %in% c("Não informado", "", NA_character_),
    nome_corrigido = municipio != municipio_original
  ) |>
  dplyr::select(-dplyr::ends_with("_reg"), -dplyr::ends_with("_nome")) |>
  dplyr::arrange(municipio, ano)

# ------------------------------------------------------------
# Validação municipal linha a linha
# ------------------------------------------------------------
validacao_municipal <- serie_regionalizada |>
  dplyr::group_by(codigo_ibge, municipio) |>
  dplyr::summarise(
    anos_disponiveis = paste(sort(unique(ano)), collapse = ", "),
    menor_ano = min(ano, na.rm = TRUE),
    maior_ano = max(ano, na.rm = TRUE),
    populacao_ultima = populacao[which.max(ano)][1],
    regiao_saude = dplyr::first(regiao_saude),
    macrorregiao = dplyr::first(macrorregiao),
    polo_regional = dplyr::first(polo_regional),
    fator_economico = dplyr::first(fator_economico),
    dado_simulado = any(dado_simulado, na.rm = TRUE),
    nome_corrigido = any(nome_corrigido, na.rm = TRUE),
    regionalizacao_informada = any(regionalizacao_informada, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    nome_suspeito = is.na(municipio) | municipio == "" | nchar(municipio) <= 2 | normalizar_texto(municipio) %in% c("PB", "MT", "UF"),
    problema = dplyr::case_when(
      nome_suspeito ~ "Nome municipal suspeito",
      !regionalizacao_informada ~ "Sem regionalização",
      dado_simulado ~ "Dado municipal simulado",
      TRUE ~ "OK"
    ),
    severidade = dplyr::case_when(
      nome_suspeito ~ "Crítico",
      !regionalizacao_informada ~ "Atenção",
      dado_simulado ~ "Atenção",
      TRUE ~ "OK"
    )
  ) |>
  dplyr::arrange(dplyr::desc(severidade != "OK"), problema, municipio)

# ------------------------------------------------------------
# Resumo de qualidade
# ------------------------------------------------------------
municipios_unicos <- dplyr::n_distinct(validacao_municipal$codigo_ibge)
sem_regionalizacao <- sum(!validacao_municipal$regionalizacao_informada, na.rm = TRUE)
nomes_suspeitos <- sum(validacao_municipal$nome_suspeito, na.rm = TRUE)
nomes_corrigidos <- sum(validacao_municipal$nome_corrigido, na.rm = TRUE)
dados_simulados <- sum(validacao_municipal$dado_simulado, na.rm = TRUE)

qualidade_base_municipal <- tibble::tibble(
  indicador = c(
    "municípios_unicos",
    "municípios_sem_regionalizacao",
    "nomes_municipais_suspeitos",
    "nomes_corrigidos_automaticamente",
    "municípios_com_dado_simulado",
    "regionalizacao_csv_encontrada"
  ),
  valor = c(
    municipios_unicos,
    sem_regionalizacao,
    nomes_suspeitos,
    nomes_corrigidos,
    dados_simulados,
    ifelse(regionalizacao_existe, 1, 0)
  ),
  status = c(
    ifelse(municipios_unicos >= 142, "OK", "Atenção"),
    ifelse(sem_regionalizacao == 0, "OK", "Atenção"),
    ifelse(nomes_suspeitos == 0, "OK", "Crítico"),
    ifelse(nomes_corrigidos == 0, "OK", "Informativo"),
    ifelse(dados_simulados == 0, "OK", "Atenção"),
    ifelse(regionalizacao_existe, "OK", "Pendente")
  ),
  observacao = c(
    "Contagem esperada para MT na configuração atual do sistema: 142 municípios.",
    "Enquanto houver municípios sem região, os painéis regionais devem ser interpretados com cautela.",
    "Nomes suspeitos podem indicar leitura imperfeita do XLS/CSV bruto.",
    "Correções automáticas aplicadas por código IBGE, quando possível.",
    "A base municipal deve ficar sem simulação após carregar estimativas oficiais IBGE.",
    "Arquivo esperado: data/raw/regionalizacao/regionalizacao_mt.csv. O sistema gerou um template para preenchimento."
  )
)

# Salva a série municipal já corrigida/regionalizada, para que os scripts seguintes usem a versão validada.
salvar_csv(
  serie_regionalizada |>
    dplyr::select(
      codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico,
      ano, populacao, fonte, fonte_arquivo, dado_simulado,
      regionalizacao_informada, nome_corrigido
    ),
  "serie_municipal_populacao_2019_2026.csv"
)

salvar_csv(validacao_municipal, "validacao_municipal.csv")
salvar_csv(qualidade_base_municipal, "qualidade_base_municipal.csv")

message("Validação municipal concluída.")
message("Municípios únicos: ", municipios_unicos)
message("Municípios sem regionalização: ", sem_regionalizacao)
message("Nomes suspeitos: ", nomes_suspeitos)
message("Nomes corrigidos automaticamente: ", nomes_corrigidos)
message("Template de regionalização: ", file.path(DIRS_RAW$regionalizacao, "regionalizacao_mt_template.csv"))
