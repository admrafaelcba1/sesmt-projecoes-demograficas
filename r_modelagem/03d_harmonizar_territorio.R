# ============================================================
# Script 03d — Harmonização territorial Censo / Estimativas / Regionalização
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
#
# Objetivo:
# - Conciliar a lista municipal usada no planejamento SES/MT com a lista retornada pelo Censo/SIDRA.
# - Identificar municípios comuns, apenas na base de planejamento e apenas no Censo/SIDRA.
# - Preservar a base oficial/analítica, mas explicitar diferenças territoriais em nota técnica.
# - Acrescentar flags de harmonização aos arquivos intercensitários já gerados.
# ============================================================
source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

ler_csv_seguro <- function(nome) {
  caminho <- file.path(PATH_PROCESSED, nome)
  if (!file.exists(caminho)) return(tibble::tibble())
  readr::read_csv(caminho, show_col_types = FALSE) |> janitor::clean_names()
}

coalesce_txt <- function(x, padrao = "") {
  x <- as.character(x)
  x[is.na(x) | stringr::str_squish(x) == ""] <- padrao
  stringr::str_squish(x)
}

normalizar_nome <- function(x) {
  normalizar_texto(coalesce_txt(x))
}

serie <- ler_csv_seguro("serie_municipal_populacao_2019_2026.csv")
validacao <- ler_csv_seguro("validacao_municipal.csv")
censo <- ler_csv_seguro("censo_municipal_2010_2022.csv")
crescimento <- ler_csv_seguro("crescimento_intercensitario_municipal.csv")
qualidade_censo <- ler_csv_seguro("qualidade_censo_2010_2022.csv")

if (nrow(serie) == 0) {
  stop("Arquivo serie_municipal_populacao_2019_2026.csv não encontrado. Execute o script 03 antes do 03d.")
}

# ------------------------------------------------------------
# Base de planejamento: série municipal + regionalização validada
# ------------------------------------------------------------
for (nm in c("codigo_ibge", "municipio", "regiao_saude", "macrorregiao", "polo_regional", "fator_economico", "ano", "populacao")) {
  if (!nm %in% names(serie)) serie[[nm]] <- NA
}

base_planejamento <- serie |>
  dplyr::mutate(
    codigo_ibge = suppressWarnings(as.integer(codigo_ibge)),
    municipio = coalesce_txt(municipio),
    municipio_norm = normalizar_nome(municipio),
    regiao_saude = dplyr::coalesce(coalesce_txt(regiao_saude, NA_character_), "Não informado"),
    macrorregiao = dplyr::coalesce(coalesce_txt(macrorregiao, NA_character_), "Não informado"),
    polo_regional = coalesce_txt(polo_regional),
    fator_economico = dplyr::coalesce(coalesce_txt(fator_economico, NA_character_), "outro"),
    ano = suppressWarnings(as.integer(ano)),
    populacao = suppressWarnings(as.numeric(populacao))
  ) |>
  dplyr::filter(!is.na(codigo_ibge), codigo_ibge > 0) |>
  dplyr::arrange(codigo_ibge, dplyr::desc(ano)) |>
  dplyr::group_by(codigo_ibge) |>
  dplyr::summarise(
    municipio_base = dplyr::first(municipio[municipio != ""]),
    municipio_norm_base = dplyr::first(municipio_norm[municipio_norm != ""]),
    regiao_saude = dplyr::first(regiao_saude[!is.na(regiao_saude) & regiao_saude != ""]),
    macrorregiao = dplyr::first(macrorregiao[!is.na(macrorregiao) & macrorregiao != ""]),
    polo_regional = dplyr::first(polo_regional[!is.na(polo_regional)]),
    fator_economico = dplyr::first(fator_economico[!is.na(fator_economico)]),
    ano_base = suppressWarnings(max(ano, na.rm = TRUE)),
    populacao_base = dplyr::first(populacao[which.max(ano)]),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    municipio_base = dplyr::coalesce(municipio_base, ""),
    municipio_norm_base = dplyr::coalesce(municipio_norm_base, normalizar_nome(municipio_base)),
    regiao_saude = dplyr::coalesce(regiao_saude, "Não informado"),
    macrorregiao = dplyr::coalesce(macrorregiao, "Não informado"),
    polo_regional = dplyr::coalesce(polo_regional, ""),
    fator_economico = dplyr::coalesce(fator_economico, "outro")
  )

# ------------------------------------------------------------
# Base Censo/SIDRA: usa crescimento intercensitário quando disponível
# ------------------------------------------------------------
if (nrow(crescimento) > 0) {
  for (nm in c("codigo_ibge", "municipio", "pop_2010", "pop_2022", "dado_simulado")) {
    if (!nm %in% names(crescimento)) crescimento[[nm]] <- NA
  }
  base_censo <- crescimento |>
    dplyr::mutate(
      codigo_ibge = suppressWarnings(as.integer(codigo_ibge)),
      municipio_censo = coalesce_txt(municipio),
      municipio_norm_censo = normalizar_nome(municipio_censo),
      pop_2010_censo = suppressWarnings(as.numeric(pop_2010)),
      pop_2022_censo = suppressWarnings(as.numeric(pop_2022)),
      dado_censo_simulado = as.character(dado_simulado)
    ) |>
    dplyr::filter(!is.na(codigo_ibge), codigo_ibge > 0) |>
    dplyr::group_by(codigo_ibge) |>
    dplyr::summarise(
      municipio_censo = dplyr::first(municipio_censo[municipio_censo != ""]),
      municipio_norm_censo = dplyr::first(municipio_norm_censo[municipio_norm_censo != ""]),
      pop_2010_censo = dplyr::first(pop_2010_censo[!is.na(pop_2010_censo)]),
      pop_2022_censo = dplyr::first(pop_2022_censo[!is.na(pop_2022_censo)]),
      dado_censo_simulado = dplyr::first(dado_censo_simulado[!is.na(dado_censo_simulado)]),
      .groups = "drop"
    )
} else if (nrow(censo) > 0) {
  for (nm in c("codigo_ibge", "municipio", "ano", "populacao", "dado_simulado")) {
    if (!nm %in% names(censo)) censo[[nm]] <- NA
  }
  base_censo <- censo |>
    dplyr::mutate(
      codigo_ibge = suppressWarnings(as.integer(codigo_ibge)),
      municipio = coalesce_txt(municipio),
      municipio_norm = normalizar_nome(municipio),
      ano = suppressWarnings(as.integer(ano)),
      populacao = suppressWarnings(as.numeric(populacao))
    ) |>
    dplyr::filter(!is.na(codigo_ibge), codigo_ibge > 0, ano %in% c(2010, 2022)) |>
    dplyr::select(codigo_ibge, municipio, municipio_norm, ano, populacao) |>
    tidyr::pivot_wider(names_from = ano, values_from = populacao, names_prefix = "pop_") |>
    dplyr::rename(municipio_censo = municipio, municipio_norm_censo = municipio_norm, pop_2010_censo = pop_2010, pop_2022_censo = pop_2022) |>
    dplyr::mutate(dado_censo_simulado = NA_character_)
} else {
  base_censo <- tibble::tibble(
    codigo_ibge = integer(), municipio_censo = character(), municipio_norm_censo = character(),
    pop_2010_censo = numeric(), pop_2022_censo = numeric(), dado_censo_simulado = character()
  )
}

# ------------------------------------------------------------
# Conciliação por código IBGE
# ------------------------------------------------------------
harmonizacao <- dplyr::full_join(base_planejamento, base_censo, by = "codigo_ibge") |>
  dplyr::mutate(
    existe_base_planejamento = !is.na(municipio_base) & municipio_base != "",
    existe_censo_sidra = !is.na(municipio_censo) & municipio_censo != "",
    municipio_consolidado = dplyr::case_when(
      existe_base_planejamento ~ municipio_base,
      existe_censo_sidra ~ municipio_censo,
      TRUE ~ as.character(codigo_ibge)
    ),
    municipio_norm_consolidado = normalizar_nome(municipio_consolidado),
    divergencia_nome = dplyr::case_when(
      existe_base_planejamento & existe_censo_sidra & municipio_norm_base != municipio_norm_censo ~ TRUE,
      TRUE ~ FALSE
    ),
    status_territorial = dplyr::case_when(
      existe_base_planejamento & existe_censo_sidra & !divergencia_nome ~ "Harmonizado",
      existe_base_planejamento & existe_censo_sidra & divergencia_nome ~ "Harmonizado com diferença de nomenclatura",
      existe_base_planejamento & !existe_censo_sidra ~ "Apenas na base municipal/estimativas",
      !existe_base_planejamento & existe_censo_sidra ~ "Apenas no Censo/SIDRA",
      TRUE ~ "Indefinido"
    ),
    severidade_territorial = dplyr::case_when(
      status_territorial == "Harmonizado" ~ "OK",
      status_territorial == "Harmonizado com diferença de nomenclatura" ~ "Atenção",
      status_territorial == "Apenas na base municipal/estimativas" ~ "Atenção",
      status_territorial == "Apenas no Censo/SIDRA" ~ "Validar",
      TRUE ~ "Validar"
    ),
    base_planejamento_sesmt = existe_base_planejamento,
    usar_em_rankings_municipais = existe_base_planejamento,
    usar_em_validacao_censo = existe_censo_sidra,
    recomendacao = dplyr::case_when(
      status_territorial == "Harmonizado" ~ "Sem ação necessária.",
      status_territorial == "Harmonizado com diferença de nomenclatura" ~ "Validar grafia/nome oficial; manter código IBGE como chave principal.",
      status_territorial == "Apenas na base municipal/estimativas" ~ "Manter no planejamento atual; complementar histórico censitário com nota técnica ou fonte territorial correspondente.",
      status_territorial == "Apenas no Censo/SIDRA" ~ "Não usar automaticamente em rankings de planejamento antes de validar se é recorte antigo, duplicidade, erro de leitura ou alteração territorial.",
      TRUE ~ "Validar manualmente."
    ),
    regiao_saude = dplyr::coalesce(regiao_saude, "Não informado"),
    macrorregiao = dplyr::coalesce(macrorregiao, "Não informado"),
    polo_regional = dplyr::coalesce(polo_regional, ""),
    fator_economico = dplyr::coalesce(fator_economico, "outro")
  ) |>
  dplyr::arrange(dplyr::desc(severidade_territorial != "OK"), status_territorial, municipio_consolidado)

# ------------------------------------------------------------
# Qualidade territorial resumida
# ------------------------------------------------------------
valor_qualidade_censo <- function(indicador, default = NA_character_) {
  if (nrow(qualidade_censo) == 0 || !"indicador" %in% names(qualidade_censo) || !"valor" %in% names(qualidade_censo)) return(default)
  linha <- qualidade_censo |> dplyr::filter(as.character(indicador) == !!indicador)
  if (nrow(linha) == 0) return(default)
  as.character(linha$valor[1])
}

qualidade_territorial <- tibble::tibble(
  indicador = c(
    "municipios_base_planejamento",
    "municipios_censo_sidra",
    "municipios_comuns",
    "municipios_apenas_base_planejamento",
    "municipios_apenas_censo_sidra",
    "divergencias_nome",
    "municipios_para_validacao_territorial",
    "usar_base_planejamento_como_lista_principal",
    "origem_censo_2010_2022",
    "nota_tecnica_necessaria"
  ),
  valor = c(
    dplyr::n_distinct(harmonizacao$codigo_ibge[harmonizacao$existe_base_planejamento]),
    dplyr::n_distinct(harmonizacao$codigo_ibge[harmonizacao$existe_censo_sidra]),
    dplyr::n_distinct(harmonizacao$codigo_ibge[harmonizacao$existe_base_planejamento & harmonizacao$existe_censo_sidra]),
    sum(harmonizacao$existe_base_planejamento & !harmonizacao$existe_censo_sidra, na.rm = TRUE),
    sum(!harmonizacao$existe_base_planejamento & harmonizacao$existe_censo_sidra, na.rm = TRUE),
    sum(harmonizacao$divergencia_nome, na.rm = TRUE),
    sum(harmonizacao$severidade_territorial %in% c("Atenção", "Validar"), na.rm = TRUE),
    "TRUE",
    valor_qualidade_censo("origem_censo_2010_2022", "Não informado"),
    ifelse(sum(harmonizacao$severidade_territorial %in% c("Atenção", "Validar"), na.rm = TRUE) > 0, "TRUE", "FALSE")
  ),
  status = c(
    ifelse(dplyr::n_distinct(harmonizacao$codigo_ibge[harmonizacao$existe_base_planejamento]) >= 142, "OK", "Atenção"),
    ifelse(dplyr::n_distinct(harmonizacao$codigo_ibge[harmonizacao$existe_censo_sidra]) >= 141, "OK", "Atenção"),
    ifelse(dplyr::n_distinct(harmonizacao$codigo_ibge[harmonizacao$existe_base_planejamento & harmonizacao$existe_censo_sidra]) >= 140, "OK", "Atenção"),
    ifelse(sum(harmonizacao$existe_base_planejamento & !harmonizacao$existe_censo_sidra, na.rm = TRUE) == 0, "OK", "Atenção"),
    ifelse(sum(!harmonizacao$existe_base_planejamento & harmonizacao$existe_censo_sidra, na.rm = TRUE) == 0, "OK", "Validar"),
    ifelse(sum(harmonizacao$divergencia_nome, na.rm = TRUE) == 0, "OK", "Atenção"),
    ifelse(sum(harmonizacao$severidade_territorial %in% c("Atenção", "Validar"), na.rm = TRUE) == 0, "OK", "Atenção"),
    "OK",
    "Informativo",
    ifelse(sum(harmonizacao$severidade_territorial %in% c("Atenção", "Validar"), na.rm = TRUE) > 0, "Atenção", "OK")
  ),
  observacao = c(
    "Lista municipal principal do planejamento SES/MT, baseada na série municipal/estimativas e regionalização validada.",
    "Lista retornada pela camada intercensitária Censo/SIDRA ou arquivos locais.",
    "Municípios/códigos presentes simultaneamente na base de planejamento e no Censo/SIDRA.",
    "Códigos usados no planejamento atual, mas ausentes na camada censitária carregada.",
    "Códigos presentes no Censo/SIDRA, mas ausentes na lista principal do planejamento. Validar antes de usar em rankings.",
    "Diferenças de nome/grafia para o mesmo código IBGE.",
    "Total de registros que exigem algum tipo de validação territorial ou nota técnica.",
    "A lista principal do sistema permanece a base de planejamento/regionalização para não alterar rankings por ruído territorial.",
    "Origem informada pela qualidade do Censo 2010/2022.",
    "Indica se há necessidade de nota técnica sobre diferenças territoriais entre Censo/SIDRA e base atual."
  )
)

nota_tecnica <- tibble::tibble(
  titulo = c(
    "Base territorial principal do sistema",
    "Censo/SIDRA e compatibilização territorial",
    "Municípios presentes apenas em uma das bases",
    "Uso nos rankings executivos"
  ),
  texto = c(
    "Para fins de planejamento da SES/MT, a lista principal de municípios do sistema é a base municipal validada com estimativas populacionais, regionalização de saúde e códigos IBGE.",
    "A camada intercensitária usa a Tabela 4709/SIDRA, que trabalha com população 2010 compatibilizada à base territorial de 2022. Podem existir diferenças em relação à lista municipal atual usada para planejamento.",
    "Registros presentes apenas no Censo/SIDRA ou apenas na base municipal devem ser avaliados como diferença territorial, criação/alteração municipal, recorte antigo, duplicidade ou erro de nomenclatura antes de orientar decisão de investimento.",
    "Os rankings de pressão assistencial continuam usando a base de planejamento SES/MT; a camada censitária é usada para validação histórica e deve trazer nota técnica quando houver divergência territorial."
  )
)

# ------------------------------------------------------------
# Acrescenta flags aos arquivos intercensitários existentes
# ------------------------------------------------------------
campos_harmonizacao <- harmonizacao |>
  dplyr::select(
    codigo_ibge,
    status_territorial,
    severidade_territorial,
    base_planejamento_sesmt,
    usar_em_rankings_municipais,
    usar_em_validacao_censo,
    municipio_base,
    municipio_censo,
    municipio_consolidado,
    recomendacao
  )

if (nrow(crescimento) > 0 && "codigo_ibge" %in% names(crescimento)) {
  crescimento_atualizado <- crescimento |>
    dplyr::mutate(codigo_ibge = suppressWarnings(as.integer(codigo_ibge))) |>
    dplyr::left_join(campos_harmonizacao, by = "codigo_ibge")
  readr::write_csv(crescimento_atualizado, file.path(PATH_PROCESSED, "crescimento_intercensitario_municipal.csv"))
  readr::write_csv(crescimento_atualizado, file.path(PATH_PROCESSED, "crescimento_intercensitario_municipal_harmonizado.csv"))
}

if (nrow(censo) > 0 && "codigo_ibge" %in% names(censo)) {
  censo_atualizado <- censo |>
    dplyr::mutate(codigo_ibge = suppressWarnings(as.integer(codigo_ibge))) |>
    dplyr::left_join(campos_harmonizacao, by = "codigo_ibge")
  readr::write_csv(censo_atualizado, file.path(PATH_PROCESSED, "censo_municipal_2010_2022.csv"))
}

readr::write_csv(harmonizacao, file.path(PATH_PROCESSED, "harmonizacao_territorial.csv"))
readr::write_csv(qualidade_territorial, file.path(PATH_PROCESSED, "qualidade_territorial.csv"))
readr::write_csv(nota_tecnica, file.path(PATH_PROCESSED, "nota_tecnica_territorial.csv"))

message("Arquivo gerado: ", file.path(PATH_PROCESSED, "harmonizacao_territorial.csv"))
message("Arquivo gerado: ", file.path(PATH_PROCESSED, "qualidade_territorial.csv"))
message("Arquivo gerado: ", file.path(PATH_PROCESSED, "nota_tecnica_territorial.csv"))
message("Harmonização territorial concluída. Registros a validar: ", sum(harmonizacao$severidade_territorial %in% c("Atenção", "Validar"), na.rm = TRUE))
