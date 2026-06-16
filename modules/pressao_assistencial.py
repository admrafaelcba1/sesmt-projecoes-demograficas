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
        "Pressão Assistencial Potencial",
        "Leitura prospectiva da pressão futura gerada por crescimento populacional, envelhecimento, dinâmica territorial e necessidades assistenciais estimadas. Não é diagnóstico de capacidade instalada real.",
    )
    df = bases.get("pressao_municipal", pd.DataFrame())
    if not exigir_base(df, "pressao_assistencial_municipal_2026_2041.csv"):
        return

    st.info(
        "Esta tela estima pressão potencial para planejamento demográfico. Para decisão de investimento, cruzar com CNES, rede hospitalar, regulação, produção, distâncias e pactuações regionais nos sistemas próprios."
    )

    prioridade_col = _prioridade_col(df)
    c1, c2, c3 = st.columns(3)
    cenarios = lista_cenarios(df)
    cenario = c1.selectbox("Cenário", cenarios, index=cenarios.index("provavel") if "provavel" in cenarios else 0)
    anos = sorted(df["ano"].dropna().astype(int).unique())
    ano = c2.selectbox("Ano", anos, index=len(anos) - 1)
    classes = sorted(df[prioridade_col].dropna().astype(str).unique())
    classe = c3.multiselect("Prioridade/Classificação", classes, default=classes)

    dados = base_ano_cenario(df, ano, cenario)
    if classe and prioridade_col in dados.columns:
        dados = dados[dados[prioridade_col].astype(str).isin(classe)]

    y = "pontuacao_prioridade" if "pontuacao_prioridade" in dados.columns else "indice_pressao_assistencial"

    titulo_secao("Dispersão — crescimento x prioridade")
    fig = px.scatter(
        dados,
        x="crescimento_pct_2026",
        y=y,
        size="populacao_projetada",
        color=prioridade_col,
        hover_name="municipio",
        labels={"crescimento_pct_2026": "Crescimento % desde 2026", y: "Pontuação de prioridade"},
    )
    fig.update_layout(height=520)
    st.plotly_chart(fig, use_container_width=True)

    c1, c2, c3 = st.columns(3)
    with c1:
        titulo_secao("Pressão potencial sobre APS")
        cols = ["municipio", "regiao_saude", "pressao_aps", "deficit_equipes_aps", "necessidade_novas_ubs", prioridade_col]
        st.dataframe(dados[[c for c in cols if c in dados.columns]].sort_values("pressao_aps", ascending=False), use_container_width=True, hide_index=True)
    with c2:
        titulo_secao("Pressão hospitalar potencial")
        cols = ["municipio", "regiao_saude", "pressao_hospitalar", "deficit_leitos", "deficit_uti", prioridade_col]
        st.dataframe(dados[[c for c in cols if c in dados.columns]].sort_values("pressao_hospitalar", ascending=False), use_container_width=True, hide_index=True)
    with c3:
        titulo_secao("Pressão especializada potencial")
        cols = ["municipio", "regiao_saude", "pressao_especializada", "demanda_exames_ano", "demanda_consultas_especializadas_ano", prioridade_col]
        st.dataframe(dados[[c for c in cols if c in dados.columns]].sort_values("pressao_especializada", ascending=False), use_container_width=True, hide_index=True)
