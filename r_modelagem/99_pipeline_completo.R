# ============================================================
# Pipeline completo — Sistema de Projeções Demográficas SES/MT
# v35 — inclui matriz de decisão do Plano Diretor
# ============================================================

scripts <- c(
  "00_config.R",
  "01_importar_bases.R",
  "02_tratar_ibge_projecao_uf.R",
  "02b_tratar_ibge_grupos_etarios_especificos.R",
  "02c_tratar_ibge_indicadores_demograficos.R",
  "02d_tratar_ibge_tabuas_mortalidade.R",
  "03_tratar_serie_municipal.R",
  "03b_validar_regionalizacao.R",
  "03c_tratar_censo_2010_2022.R",
  "03d_harmonizar_territorio.R",
  "04_projetar_populacao_municipal.R",
  "05_calcular_envelhecimento.R",
  "06_modelar_pressao_assistencial.R",
  "07_gerar_cenarios_2026_2041.R",
  "08_gerar_alertas.R",
  "09_tratar_estudo_vazios.R",
  "10_calcular_indice_vazios_atuais.R",
  "11_cruzar_demografia_vazios.R",
  "12_gerar_matriz_decisao_plano_diretor.R"
)

for (script in scripts) {
  caminho <- file.path("r_modelagem", script)
  if (!file.exists(caminho)) {
    warning("Script não encontrado e será ignorado: ", caminho)
    next
  }
  message("\n==============================")
  message("Executando: ", caminho)
  message("==============================")
  source(caminho, encoding = "UTF-8")
}

message("\nPipeline concluído. Arquivos gerados em data/processed/.")
