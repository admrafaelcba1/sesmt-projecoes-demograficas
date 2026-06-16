import pandas as pd
import plotly.express as px
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from services.indicadores import lista_cenarios
from services.validacoes import exigir_base


def render(bases: dict):
    cabecalho(
        "Envelhecimento e Perfil Etário Futuro",
        "Estimativas anuais de população 60+, 80+ e pressões sobre doenças crônicas, reabilitação e cuidados paliativos.",
    )
    df = bases.get("envelhecimento_municipal", pd.DataFrame())
    if not exigir_base(df, "envelhecimento_municipal_2026_2041.csv"):
        return

    c1, c2, c3 = st.columns(3)
    cenario = c1.selectbox("Cenário", lista_cenarios(df), index=lista_cenarios(df).index("provavel") if "provavel" in lista_cenarios(df) else 0)
    ano = c2.selectbox("Ano", sorted(df["ano"].unique()), index=len(sorted(df["ano"].unique())) - 1)
    regioes = ["Todas"] + sorted(df["regiao_saude"].dropna().unique())
    regiao = c3.selectbox("Região", regioes)

    dados = df[(df["cenario"] == cenario) & (df["ano"] == ano)].copy()
    if regiao != "Todas":
        dados = dados[dados["regiao_saude"] == regiao]

    cols = st.columns(4)
    cols[0].metric("População 60+", f"{dados['pop_60mais'].sum():,.0f}".replace(",", "."))
    cols[1].metric("População 80+", f"{dados['pop_80mais'].sum():,.0f}".replace(",", "."))
    cols[2].metric("Índice envelhecimento médio", f"{dados['indice_envelhecimento'].mean():.1f}".replace(".", ","))
    cols[3].metric("Crescimento 60+ médio", f"{dados['crescimento_60mais_pct'].mean():.1f}%".replace(".", ","))

    titulo_secao("Municípios com maior crescimento da população idosa")
    fig = px.bar(
        dados.sort_values("crescimento_60mais_pct", ascending=True).tail(20),
        x="crescimento_60mais_pct",
        y="municipio",
        color="pressao_doencas_cronicas",
        orientation="h",
        text="crescimento_60mais_pct",
    )
    fig.update_layout(height=620)
    st.plotly_chart(fig, use_container_width=True)

    titulo_secao("Pressões associadas ao envelhecimento")
    fig = px.scatter(
        dados,
        x="pop_80mais",
        y="pressao_reabilitacao",
        size="pop_60mais",
        color="pressao_cuidados_paliativos",
        hover_name="municipio",
    )
    fig.update_layout(height=460)
    st.plotly_chart(fig, use_container_width=True)

    st.dataframe(
        dados[[
            "municipio", "regiao_saude", "populacao_projetada", "pop_60mais", "pop_80mais",
            "indice_envelhecimento", "crescimento_60mais_pct", "crescimento_80mais_pct",
            "pressao_doencas_cronicas", "pressao_reabilitacao", "pressao_cuidados_paliativos"
        ]].sort_values("indice_envelhecimento", ascending=False),
        use_container_width=True,
        hide_index=True,
    )
