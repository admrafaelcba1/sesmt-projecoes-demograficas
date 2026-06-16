from pathlib import Path

import pandas as pd
import plotly.express as px
import streamlit as st

from ui.layout import cabecalho, titulo_secao

ROOT = Path(__file__).resolve().parents[1]
PROCESSED = ROOT / "data" / "processed"


def _csv(nome: str) -> pd.DataFrame:
    caminho = PROCESSED / nome
    if not caminho.exists():
        return pd.DataFrame()
    try:
        return pd.read_csv(caminho)
    except Exception:
        return pd.DataFrame()


def _fmt_num(x, casas=1):
    try:
        return f"{float(x):,.{casas}f}".replace(",", "X").replace(".", ",").replace("X", ".")
    except Exception:
        return "-"


def _valor_validacao(df: pd.DataFrame, indicador: str, default="-"):
    if df is None or df.empty or "indicador" not in df.columns or "valor" not in df.columns:
        return default
    linha = df[df["indicador"].astype(str) == indicador]
    if linha.empty:
        return default
    return linha.iloc[0]["valor"]


def _class_color(classe: str) -> str:
    classe = str(classe).lower()
    if "cr" in classe:
        return "Crítico"
    if "alto" in classe:
        return "Alto"
    if "moder" in classe:
        return "Moderado"
    if "baixo" in classe:
        return "Baixo"
    return str(classe).title()


def _alerta_sem_base():
    st.warning(
        "As bases processadas de vazios assistenciais ainda não foram geradas. "
        "Rode o pipeline R após substituir o patch: `Rscript r_modelagem/99_pipeline_completo.R`."
    )


def render(bases: dict | None = None):
    cabecalho(
        "Vazios Assistenciais — Estudo Técnico",
        "Camada de vazios atuais para qualificar a pressão demográfica futura, sem transformar o Sistema 3 em sistema de capacidade instalada.",
    )

    ind_reg = _csv("indice_vazio_assistencial_atual_regional.csv")
    ind_mun = _csv("indice_vazio_assistencial_atual_municipal.csv")
    cruz_reg = _csv("pressao_demografica_x_vazio_regional_2026_2041.csv")
    cruz_mun = _csv("pressao_demografica_x_vazio_municipal_2026_2041.csv")
    alertas = _csv("alertas_vazios_assistenciais.csv")
    validacao = _csv("validacao_bases_estudo_vazios.csv")
    validacao_indice = _csv("validacao_indice_vazios_atuais.csv")
    validacao_cruzamento = _csv("validacao_cruzamento_vazios.csv")

    if validacao.empty and ind_reg.empty and ind_mun.empty:
        _alerta_sem_base()
        st.info(
            "O patch cria a pasta `data/raw/estudo_vazios/`. As planilhas do estudo devem ficar lá. "
            "O pipeline R vai gerar os CSVs em `data/processed/`."
        )
        return

    st.info(
        "Esta tela usa o diagnóstico dos vazios assistenciais como **camada de qualificação do risco futuro**. "
        "Os indicadores de estrutura, epidemiologia e operação devem ser validados pela área técnica antes de virar critério formal de investimento."
    )

    col1, col2, col3, col4 = st.columns(4)
    col1.metric("Arquivos do estudo", _valor_validacao(validacao, "arquivos_xlsx_encontrados", "0"))
    col2.metric("Municípios com dados", _valor_validacao(validacao, "municipios_com_algum_dado", "0"))
    col3.metric("Regiões com dados", _valor_validacao(validacao, "regioes_com_algum_dado", "0"))
    col4.metric("Alertas integrados", f"{len(alertas):,}".replace(",", ".") if not alertas.empty else "0")

    tabs = st.tabs([
        "Visão geral",
        "Ranking regional",
        "Ranking municipal",
        "Pressão futura x vazio",
        "Alertas",
        "Validação e metodologia",
    ])

    with tabs[0]:
        titulo_secao("Leitura executiva")
        if not ind_reg.empty and "indice_vazio_atual" in ind_reg.columns:
            top_reg = ind_reg.sort_values("indice_vazio_atual", ascending=False).head(1)
            if not top_reg.empty:
                r = top_reg.iloc[0]
                st.success(
                    f"Região com maior vazio atual preliminar: **{r.get('regiao_saude', '-')}** "
                    f"({ _fmt_num(r.get('indice_vazio_atual', 0)) } pontos; dimensão crítica: {r.get('dimensao_critica', '-')})."
                )

            fig = px.bar(
                ind_reg.sort_values("indice_vazio_atual", ascending=True),
                x="indice_vazio_atual",
                y="regiao_saude",
                color="classificacao_vazio_atual" if "classificacao_vazio_atual" in ind_reg.columns else None,
                orientation="h",
                text="indice_vazio_atual",
                title="Índice preliminar de vazio assistencial atual por Região de Saúde",
            )
            fig.update_traces(texttemplate="%{text:.1f}", textposition="outside")
            fig.update_layout(height=650, margin=dict(l=10, r=10, t=60, b=10))
            st.plotly_chart(fig, use_container_width=True)
        else:
            st.warning("Índice regional ainda não disponível.")

        st.markdown(
            """
**Como interpretar:** o índice integra, de forma preliminar, sinais das dimensões epidemiológica, estrutural e operacional do estudo.  
Ele não substitui análise técnica de CNES, SIA/SIH, regulação ou rede hospitalar. A função aqui é indicar onde o vazio atual pode agravar a pressão futura.
"""
        )

    with tabs[1]:
        titulo_secao("Ranking regional dos vazios atuais")
        if ind_reg.empty:
            st.warning("Ranking regional não gerado.")
        else:
            colunas = [c for c in [
                "macrorregiao",
                "regiao_saude",
                "risco_epidemiologico_atual",
                "vazio_estrutural_atual",
                "vazio_operacional_atual",
                "indice_vazio_atual",
                "classificacao_vazio_atual",
                "dimensao_critica",
            ] if c in ind_reg.columns]
            st.dataframe(
                ind_reg.sort_values("indice_vazio_atual", ascending=False)[colunas],
                use_container_width=True,
                hide_index=True,
            )

    with tabs[2]:
        titulo_secao("Ranking municipal dos vazios atuais")
        if ind_mun.empty:
            st.warning("Ranking municipal não gerado ou sem identificação municipal suficiente nas planilhas.")
        else:
            regiao = "Todas"
            if "regiao_saude" in ind_mun.columns:
                regioes = ["Todas"] + sorted(ind_mun["regiao_saude"].dropna().astype(str).unique().tolist())
                regiao = st.selectbox("Filtrar Região de Saúde", regioes)
            df = ind_mun.copy()
            if regiao != "Todas" and "regiao_saude" in df.columns:
                df = df[df["regiao_saude"].astype(str) == regiao]
            colunas = [c for c in [
                "codigo_ibge",
                "municipio",
                "regiao_saude",
                "macrorregiao",
                "risco_epidemiologico_atual",
                "vazio_estrutural_atual",
                "vazio_operacional_atual",
                "indice_vazio_atual",
                "classificacao_vazio_atual",
                "dimensao_critica",
            ] if c in df.columns]
            st.dataframe(
                df.sort_values("indice_vazio_atual", ascending=False)[colunas].head(100),
                use_container_width=True,
                hide_index=True,
            )

    with tabs[3]:
        titulo_secao("Cruzamento: pressão demográfica futura x vazio assistencial atual")
        if cruz_reg.empty and cruz_mun.empty:
            st.warning("Cruzamento ainda não gerado. Rode o pipeline R.")
        else:
            base = cruz_reg if not cruz_reg.empty else cruz_mun
            anos = sorted(base["ano"].dropna().unique().tolist()) if "ano" in base.columns else []
            cenarios = sorted(base["cenario"].dropna().astype(str).unique().tolist()) if "cenario" in base.columns else []
            c1, c2 = st.columns(2)
            ano = c1.selectbox("Ano", anos, index=len(anos)-1 if anos else 0)
            cenario = c2.selectbox("Cenário", cenarios, index=cenarios.index("provavel") if "provavel" in cenarios else 0)
            df = base.copy()
            if "ano" in df.columns:
                df = df[df["ano"] == ano]
            if "cenario" in df.columns:
                df = df[df["cenario"].astype(str) == cenario]
            if not df.empty and "risco_agravamento_vazio" in df.columns:
                ycol = "regiao_saude" if "regiao_saude" in df.columns else "municipio"
                fig = px.bar(
                    df.sort_values("risco_agravamento_vazio", ascending=True).tail(20),
                    x="risco_agravamento_vazio",
                    y=ycol,
                    color="classificacao_risco_integrado" if "classificacao_risco_integrado" in df.columns else None,
                    orientation="h",
                    text="risco_agravamento_vazio",
                    title=f"Risco de agravamento do vazio assistencial — {cenario} / {ano}",
                )
                fig.update_traces(texttemplate="%{text:.1f}", textposition="outside")
                fig.update_layout(height=650, margin=dict(l=10, r=10, t=60, b=10))
                st.plotly_chart(fig, use_container_width=True)

                cols = [c for c in [
                    "regiao_saude",
                    "macrorregiao",
                    "municipio",
                    "populacao_projetada",
                    "indice_pressao_assistencial",
                    "indice_vazio_atual",
                    "risco_agravamento_vazio",
                    "classificacao_risco_integrado",
                    "dimensao_critica",
                    "leitura_executiva",
                ] if c in df.columns]
                st.dataframe(df.sort_values("risco_agravamento_vazio", ascending=False)[cols].head(50), use_container_width=True, hide_index=True)

    with tabs[4]:
        titulo_secao("Alertas integrados")
        if alertas.empty:
            st.warning("Nenhum alerta integrado gerado ainda.")
        else:
            cols = [c for c in [
                "ano",
                "cenario",
                "municipio",
                "regiao_saude",
                "macrorregiao",
                "risco_agravamento_vazio",
                "classificacao_risco_integrado",
                "dimensao_critica",
                "alerta",
                "recomendacao",
            ] if c in alertas.columns]
            st.dataframe(alertas[cols].head(100), use_container_width=True, hide_index=True)

    with tabs[5]:
        titulo_secao("Validação das bases do estudo")
        if not validacao.empty:
            st.dataframe(validacao, use_container_width=True, hide_index=True)
        if not validacao_indice.empty:
            st.markdown("**Validação do índice preliminar**")
            st.dataframe(validacao_indice, use_container_width=True, hide_index=True)
        if not validacao_cruzamento.empty:
            st.markdown("**Validação do cruzamento demografia x vazios**")
            st.dataframe(validacao_cruzamento, use_container_width=True, hide_index=True)

        st.markdown(
            """
### Regra metodológica desta tela

O estudo técnico de vazios assistenciais trabalha com três dimensões: **epidemiológica**, **estrutural** e **operacional**.  
Nesta versão, as planilhas são transformadas em uma camada analítica de **vazio assistencial atual** e cruzadas com a **pressão demográfica futura** já calculada pelo Sistema 3.

### Limitação

O índice é preliminar. Ele deve ser validado pela área técnica e, se possível, por estatístico/demógrafo antes de virar critério formal de priorização.
"""
        )
