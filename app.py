import streamlit as st
from ui.layout import configurar_pagina
from services.storage import carregar_bases_processadas
from services.validacoes import painel_status_bases

from modules import (
    visao_geral,
    populacao,
    municipios,
    regioes,
    envelhecimento,
    indicadores_demograficos,
    mortalidade_longevidade,
    censo_intercensitario,
    pressao_assistencial,
    cenarios,
    alertas,
    vazios_assistenciais,
    decisao_plano_diretor,
    relatorio_executivo,
    validacao_bases,
    metodologia,
)

PAGINAS = {
    "🏠 Visão Geral Executiva": visao_geral.render,
    "📈 Projeção Populacional": populacao.render,
    "🏙️ Municípios Prioritários": municipios.render,
    "🗺️ Regiões de Saúde": regioes.render,
    "👵 Envelhecimento e Ciclos de Vida": envelhecimento.render,
    "📊 Indicadores Demográficos": indicadores_demograficos.render,
    "🧓 Longevidade e Mortalidade": mortalidade_longevidade.render,
    "📜 Censo 2010/2022": censo_intercensitario.render,
    "🏥 Pressão Assistencial Potencial": pressao_assistencial.render,
    "🔮 Cenários 2026–2041": cenarios.render,
    "🧩 Vazios Assistenciais": vazios_assistenciais.render,
    "🎯 Decisão e Priorização": decisao_plano_diretor.render,
    "🚨 Alertas": alertas.render,
    "📄 Relatório Executivo": relatorio_executivo.render,
    "🧪 Validação das Bases": validacao_bases.render,
    "📚 Metodologia": metodologia.render,
}


def main():
    configurar_pagina()

    st.sidebar.markdown("## SES/MT")
    st.sidebar.markdown("### Plataforma Estadual de Inteligência e Planejamento em Saúde")
    st.sidebar.caption(
        "Sistema 3 — Projeções Demográficas e Pressão Assistencial Potencial | v1.6 matriz de decisão"
    )

    pagina = st.sidebar.radio("Navegação", list(PAGINAS.keys()))
    st.sidebar.divider()
    st.sidebar.success(
        "Versão com série histórica real, vazios assistenciais e matriz de decisão orientada ao Plano Diretor."
    )
    st.sidebar.info(
        "O sistema estima pressão futura e qualifica o risco com bases do estudo de vazios. Ele não substitui o sistema MAC/CNES/capacidade instalada."
    )

    bases = carregar_bases_processadas()
    painel_status_bases(bases)

    PAGINAS[pagina](bases)


if __name__ == "__main__":
    main()
