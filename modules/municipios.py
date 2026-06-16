import pandas as pd
import plotly.express as px
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from services.indicadores import base_ano_cenario, lista_cenarios
from services.validacoes import exigir_base


def _prioridade_col(df: pd.DataFrame) -> str:
    return "prioridade_estrategica" if "prioridade_estrategica" in df.columns else "classificacao_pressao"


def render(bases: dict):
    cabecalho(
        "Ranking de Municípios Prioritários",
        "Identificação dos municípios com maior pressão futura sobre APS, hospital, exames, especialidades e rede regional.",
    )
    df = bases.get("pressao_municipal", pd.DataFrame())
    if not exigir_base(df, "pressao_assistencial_municipal_2026_2041.csv"):
        return

    c1, c2, c3 = st.columns(3)
    cenarios = lista_cenarios(df)
    cenario = c1.selectbox("Cenário", cenarios, index=cenarios.index("provavel") if "provavel" in cenarios else 0)
    anos = sorted(df["ano"].dropna().astype(int).unique())
    ano = c2.selectbox("Ano", anos, index=len(anos) - 1)

    prioridade_col = _prioridade_col(df)
    prioridades = sorted(df[prioridade_col].dropna().astype(str).unique()) if prioridade_col in df.columns else []
    prioridade_sel = c3.multiselect("Prioridade", prioridades, default=prioridades)

    dados = base_ano_cenario(df, ano, cenario)
    if prioridade_sel and prioridade_col in dados.columns:
        dados = dados[dados[prioridade_col].astype(str).isin(prioridade_sel)]

    ordem = "pontuacao_prioridade" if "pontuacao_prioridade" in dados.columns else "indice_pressao_assistencial"
    dados = dados.sort_values(ordem, ascending=False)

    titulo_secao("Top 20 municípios por prioridade estratégica")
    fig = px.bar(
        dados.head(20).sort_values(ordem),
        x=ordem,
        y="municipio",
        color=prioridade_col,
        orientation="h",
        text=ordem,
        labels={ordem: "Pontuação/índice", "municipio": "Município", prioridade_col: "Prioridade"},
    )
    fig.update_layout(height=650, legend_title_text="Prioridade")
    st.plotly_chart(fig, use_container_width=True)

    titulo_secao("Leitura por componente de pressão")
    c1, c2, c3 = st.columns(3)
    with c1:
        st.dataframe(
            dados[[c for c in ["municipio", "regiao_saude", "pressao_aps", "deficit_equipes_aps", "necessidade_novas_ubs", prioridade_col] if c in dados.columns]]
            .sort_values("pressao_aps", ascending=False)
            .head(15),
            use_container_width=True,
            hide_index=True,
        )
    with c2:
        st.dataframe(
            dados[[c for c in ["municipio", "regiao_saude", "pressao_hospitalar", "deficit_leitos", "deficit_uti", prioridade_col] if c in dados.columns]]
            .sort_values("pressao_hospitalar", ascending=False)
            .head(15),
            use_container_width=True,
            hide_index=True,
        )
    with c3:
        st.dataframe(
            dados[[c for c in ["municipio", "regiao_saude", "pressao_especializada", "demanda_exames_ano", "demanda_consultas_especializadas_ano", prioridade_col] if c in dados.columns]]
            .sort_values("pressao_especializada", ascending=False)
            .head(15),
            use_container_width=True,
            hide_index=True,
        )

    titulo_secao("Tabela analítica municipal")
    colunas = [
        "ranking_prioridade", "municipio", "regiao_saude", "macrorregiao", "populacao_projetada",
        "crescimento_pct_2026", "pop_60mais", "pop_80mais", "pressao_aps",
        "pressao_hospitalar", "pressao_especializada", "indice_pressao_assistencial",
        "pontuacao_prioridade", "prioridade_estrategica", "classificacao_pressao",
        "deficit_equipes_aps", "necessidade_novas_ubs", "deficit_leitos", "deficit_uti", "confiabilidade_dados"
    ]
    st.dataframe(
        dados[[c for c in colunas if c in dados.columns]],
        use_container_width=True,
        hide_index=True,
    )
