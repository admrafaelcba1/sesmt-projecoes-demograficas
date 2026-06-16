import pandas as pd
import plotly.express as px
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from services.indicadores import base_ano_cenario, lista_cenarios
from services.validacoes import exigir_base


def _tem_regionalizacao(dados: pd.DataFrame) -> bool:
    if dados is None or dados.empty or "regiao_saude" not in dados.columns:
        return False
    valores = dados["regiao_saude"].dropna().astype(str).str.strip()
    if valores.empty:
        return False
    return not valores.isin(["Não informado", "Nao informado", "", "PREENCHER"]).all()


def render(bases: dict):
    cabecalho(
        "Análise por Região de Saúde",
        "Agregação regional das projeções, déficits e pressão assistencial para apoiar a regionalização do Plano Diretor.",
    )
    df = bases.get("pressao_regional", pd.DataFrame())
    if not exigir_base(df, "pressao_assistencial_regional_2026_2041.csv"):
        return

    c1, c2 = st.columns(2)
    cenarios = lista_cenarios(df)
    cenario = c1.selectbox("Cenário", cenarios, index=cenarios.index("provavel") if "provavel" in cenarios else 0)
    anos = sorted(df["ano"].dropna().astype(int).unique()) if "ano" in df.columns else [2041]
    ano = c2.selectbox("Ano", anos, index=len(anos) - 1)

    dados = base_ano_cenario(df, ano, cenario).sort_values("indice_pressao_assistencial", ascending=False)

    if not _tem_regionalizacao(dados):
        st.warning(
            "A regionalização ainda não está carregada/validada. Preencha "
            "data/raw/regionalizacao/regionalizacao_mt.csv e rode o pipeline R novamente. "
            "Enquanto isso, os gráficos regionais podem aparecer como 'Não informado'."
        )

    if "prioridade_estrategica" in dados.columns:
        c1, c2, c3, c4 = st.columns(4)
        c1.metric("Regiões prioridade 1", int((dados["prioridade_estrategica"] == "Prioridade 1 — Crítica").sum()))
        c2.metric("Regiões prioridade 2", int((dados["prioridade_estrategica"] == "Prioridade 2 — Alta").sum()))
        c3.metric("Municípios prioridade 1", int(dados.get("municipios_prioridade_1", pd.Series(dtype=float)).sum()))
        c4.metric("Municípios prioridade 2", int(dados.get("municipios_prioridade_2", pd.Series(dtype=float)).sum()))

    titulo_secao("Pressão regional comparada")
    coluna_cor = "prioridade_estrategica" if "prioridade_estrategica" in dados.columns else "classificacao_pressao"
    coluna_x = "pontuacao_prioridade" if "pontuacao_prioridade" in dados.columns else "indice_pressao_assistencial"
    fig = px.bar(
        dados.sort_values(coluna_x),
        x=coluna_x,
        y="regiao_saude",
        color=coluna_cor,
        orientation="h",
        text=coluna_x,
    )
    fig.update_layout(height=520, xaxis_title="Pontuação/índice", yaxis_title="Região de saúde")
    st.plotly_chart(fig, use_container_width=True)

    c1, c2 = st.columns(2)
    with c1:
        titulo_secao("População e envelhecimento")
        fig = px.scatter(
            dados,
            x="populacao_projetada",
            y="pop_60mais",
            size="pop_80mais",
            color=coluna_cor,
            hover_name="regiao_saude",
        )
        fig.update_layout(height=420)
        st.plotly_chart(fig, use_container_width=True)
    with c2:
        titulo_secao("Déficit hospitalar regional")
        fig = px.scatter(
            dados,
            x="deficit_leitos",
            y="deficit_uti",
            size="demanda_exames_ano",
            color=coluna_cor,
            hover_name="regiao_saude",
        )
        fig.update_layout(height=420)
        st.plotly_chart(fig, use_container_width=True)

    titulo_secao("Base regional")
    st.dataframe(dados, use_container_width=True, hide_index=True)
