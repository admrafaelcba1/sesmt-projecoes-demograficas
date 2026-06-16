# ============================================================
# Script 01 — Preparação das pastas e bases de apoio
# SES/MT — Sistema de Projeções Demográficas e Pressão Assistencial
# ============================================================
source(file.path("r_modelagem", "00_config.R"), encoding = "UTF-8")

criar_pastas()

# Base mínima de regionalização demonstrativa.
# Substituir por base oficial da SES/MT quando disponível.
regionalizacao_path <- file.path(DIRS_RAW$regionalizacao, "regionalizacao_mt.csv")

if (!file.exists(regionalizacao_path)) {
  regionalizacao_demo <- municipios_demo |>
    dplyr::select(codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico)
  readr::write_csv(regionalizacao_demo, regionalizacao_path)
  message("Base demonstrativa de regionalização criada em: ", regionalizacao_path)
} else {
  message("Base de regionalização já encontrada em: ", regionalizacao_path)
}

README_RAW <- file.path(PATH_RAW, "LEIA-ME_colocar_bases_brutas.txt")
cat(
  paste0(
    "Coloque aqui as bases brutas para o pipeline em R.\n\n",
    "1) Projeção oficial UF/MT — IBGE Revisão 2024\n",
    "   Caminho esperado:\n",
    "   data/raw/ibge_projecao_uf/projecoes_2024_tab1_idade_simples.xlsx\n\n",
    "2) Estimativas populacionais municipais do IBGE\n",
    "   Caminho esperado:\n",
    "   data/raw/ibge_estimativas_municipais/\n\n",
    "   Podem ser inseridos arquivos .xlsx, .xls ou .csv.\n",
    "   Preferencialmente, use um arquivo por ano e mantenha o ano no nome do arquivo, por exemplo:\n",
    "   estimativa_municipal_2019.xlsx\n",
    "   estimativa_municipal_2020.xlsx\n",
    "   estimativa_municipal_2021.xlsx\n",
    "   estimativa_municipal_2023.xlsx\n",
    "   estimativa_municipal_2024.xlsx\n",
    "   estimativa_municipal_2025.xlsx\n\n",
    "   O script tenta identificar automaticamente colunas como COD.UF, COD.MUNIC, município e população estimada.\n",
    "   O ano pode estar em uma coluna chamada ano/referência ou no nome do arquivo.\n\n",
    "3) Regionalização oficial da SES/MT\n",
    "   Caminho esperado:\n",
    "   data/raw/regionalizacao/regionalizacao_mt.csv\n",
    "   Colunas recomendadas: codigo_ibge, municipio, regiao_saude, macrorregiao, polo_regional, fator_economico.\n\n",
    "4) Censo 2010 e 2022\n",
    "   data/raw/censo_2010_2022/\n\n",
    "5) Base hospitalar, CNES, HPP, leitos e UTI\n",
    "   data/raw/hospitalar/\n\n",
    "6) Produção hospitalar, ambulatorial ou regulação\n",
    "   data/raw/atendimentos/\n\n",
    "Enquanto as bases oficiais não forem inseridas, o pipeline gera dados simulados para demonstração.\n"
  ),
  file = README_RAW
)

README_EST <- file.path(DIRS_RAW$ibge_estimativas_municipais, "LEIA-ME_estimativas_municipais.txt")
cat(
  paste0(
    "ESTIMATIVAS POPULACIONAIS MUNICIPAIS — IBGE\n\n",
    "Salve nesta pasta os arquivos de estimativas municipais do IBGE.\n\n",
    "Formatos aceitos: .xlsx, .xls e .csv.\n\n",
    "Recomendação de nomes:\n",
    "estimativa_municipal_2019.xlsx\n",
    "estimativa_municipal_2020.xlsx\n",
    "estimativa_municipal_2021.xlsx\n",
    "estimativa_municipal_2023.xlsx\n",
    "estimativa_municipal_2024.xlsx\n",
    "estimativa_municipal_2025.xlsx\n\n",
    "O ano de 2022 será fortalecido posteriormente pelo Censo 2022.\n",
    "Caso não exista estimativa municipal de 2026, o script estima a base de 2026 pela tendência observada até o último ano disponível.\n"
  ),
  file = README_EST
)

message("Preparação das pastas concluída.")
