import pandas as pd
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from ui.cards import alerta
from services.validacoes import exigir_base


def _nivel_css(nivel: str) -> str:
    return "critical" if str(nivel) == "Crítico" else "high"


def render(bases: dict):
    cabecalho(
        "Alertas de Pressão Assistencial",
        "Lista automática de sinais críticos gerados pelo pipeline em R para priorização técnica e executiva.",
    )
    df = bases.get("alertas", pd.DataFrame())
    if not exigir_base(df, "alertas_pressao_assistencial.csv"):
        return

    c1, c2, c3, c4 = st.columns(4)
    ordem_niveis = ["Crítico", "Alto", "Atenção", "Informativo"]
    niveis_disponiveis = [n for n in ordem_niveis if n in df["nivel"].dropna().astype(str).unique().tolist()]
    if not niveis_disponiveis:
        niveis_disponiveis = sorted(df["nivel"].dropna().astype(str).unique())
    tipos = sorted(df["tipo_alerta"].dropna().astype(str).unique())
    escopos = sorted(df["escopo"].dropna().astype(str).unique()) if "escopo" in df.columns else []

    nivel = c1.multiselect("Nível", niveis_disponiveis, default=niveis_disponiveis)
    tipo = c2.multiselect("Tipo de alerta", tipos, default=tipos)
    ano = c3.multiselect("Ano", sorted(df["ano"].dropna().unique()), default=sorted(df["ano"].dropna().unique()))
    escopo = c4.multiselect("Escopo", escopos, default=escopos) if escopos else []

    dados = df[df["nivel"].astype(str).isin(nivel) & df["tipo_alerta"].astype(str).isin(tipo) & df["ano"].isin(ano)].copy()
    if escopo and "escopo" in dados.columns:
        dados = dados[dados["escopo"].astype(str).isin(escopo)]

    ordem = "peso_nivel" if "peso_nivel" in dados.columns else "indice"
    dados = dados.sort_values([ordem, "indice"], ascending=[False, False]) if "indice" in dados.columns else dados.sort_values(ordem, ascending=False)

    m1, m2, m3, m4 = st.columns(4)
    m1.metric("Alertas críticos", int((df["nivel"].astype(str) == "Crítico").sum()))
    m2.metric("Alertas altos", int((df["nivel"].astype(str) == "Alto").sum()))
    m3.metric("Alertas atenção", int((df["nivel"].astype(str) == "Atenção").sum()))
    m4.metric("Total filtrado", len(dados))

    titulo_secao("Alertas filtrados")
    for _, row in dados.head(12).iterrows():
        alvo = row.get("municipio") if pd.notna(row.get("municipio")) else row.get("regiao_saude")
        prioridade = row.get("prioridade_estrategica", "")
        alerta(
            f"<b>{row.get('nivel')} — {row.get('tipo_alerta')}</b><br>"
            f"<b>{alvo}</b> | {row.get('ano')} | {row.get('regiao_saude')}<br>"
            f"{prioridade}<br>"
            f"{row.get('mensagem')}<br><span class='small-muted'>{row.get('recomendacao')}</span>",
            _nivel_css(row.get("nivel")),
        )

    st.dataframe(dados, use_container_width=True, hide_index=True)
