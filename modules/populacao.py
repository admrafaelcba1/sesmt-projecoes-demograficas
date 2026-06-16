import pandas as pd
import plotly.express as px
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from services.indicadores import lista_cenarios
from services.validacoes import exigir_base


def render(bases: dict):
    cabecalho(
        "Projeção Populacional Municipal 2026–2041",
        "Trajetória anual por município, região de saúde e cenário, produzida pelo pipeline estatístico em R.",
    )
    df = bases.get("projecao_municipal", pd.DataFrame())
    if not exigir_base(df, "projecao_municipal_2026_2041.csv"):
        return

    c1, c2, c3 = st.columns(3)
    cenario = c1.selectbox("Cenário", lista_cenarios(df), index=lista_cenarios(df).index("provavel") if "provavel" in lista_cenarios(df) else 0)
    regioes = ["Todas"] + sorted(df["regiao_saude"].dropna().unique().tolist())
    regiao = c2.selectbox("Região de saúde", regioes)
    municipios = sorted(df.loc[df["regiao_saude"].eq(regiao) if regiao != "Todas" else df.index == df.index, "municipio"].dropna().unique().tolist())
    municipio = c3.selectbox("Município em destaque", municipios)

    dados = df[df["cenario"] == cenario].copy()
    if regiao != "Todas":
        dados = dados[dados["regiao_saude"] == regiao]

    titulo_secao("Trajetória populacional")
    fig = px.line(
        dados[dados["municipio"].isin(municipios[:20])],
        x="ano",
        y="populacao_projetada",
        color="municipio",
        markers=True,
        labels={"ano": "Ano", "populacao_projetada": "População projetada"},
    )
    fig.update_layout(height=520)
    st.plotly_chart(fig, use_container_width=True)

    titulo_secao(f"Detalhe — {municipio}")
    detalhe = df[(df["municipio"] == municipio) & (df["cenario"] == cenario)]
    fig = px.area(detalhe, x="ano", y="populacao_projetada", markers=True)
    fig.update_layout(height=360)
    st.plotly_chart(fig, use_container_width=True)

    titulo_secao("Ranking de crescimento até 2041")
    ranking = dados[dados["ano"] == 2041].sort_values("crescimento_pct_2026", ascending=False)
    st.dataframe(
        ranking[[
            "municipio", "regiao_saude", "macrorregiao", "pop_2026", "populacao_projetada",
            "crescimento_abs_2026", "crescimento_pct_2026", "classificacao_crescimento"
        ]],
        use_container_width=True,
        hide_index=True,
    )
