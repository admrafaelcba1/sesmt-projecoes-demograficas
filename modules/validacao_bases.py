import pandas as pd
import plotly.express as px
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from services.validacoes import exigir_base
from services.indicadores import fmt_numero


def _valor(df: pd.DataFrame, indicador: str, default=0):
    if df is None or df.empty or "indicador" not in df.columns or "valor" not in df.columns:
        return default
    linha = df[df["indicador"].astype(str) == indicador]
    if linha.empty:
        return default
    return linha.iloc[0]["valor"]


def _int_valor(df: pd.DataFrame, indicador: str, default=0) -> int:
    try:
        return int(float(_valor(df, indicador, default)))
    except Exception:
        return default


def _status_simulado(df: pd.DataFrame, coluna="dado_simulado") -> str:
    if df is None or df.empty or coluna not in df.columns:
        return "Não informado"
    vals = df[coluna].astype(str).str.upper().str.strip()
    return "Sim" if vals.isin(["TRUE", "1", "SIM", "VERDADEIRO"]).any() else "Não"


def render(bases: dict):
    cabecalho(
        "Validação das Bases",
        "Controle executivo da qualidade das bases demográficas, municipais, regionais, censitárias e territoriais usadas no sistema.",
    )

    qualidade = bases.get("qualidade_base_municipal", pd.DataFrame())
    validacao = bases.get("validacao_municipal", pd.DataFrame())
    qualidade_censo = bases.get("qualidade_censo", pd.DataFrame())
    qualidade_territorial = bases.get("qualidade_territorial", pd.DataFrame())
    harmonizacao = bases.get("harmonizacao_territorial", pd.DataFrame())
    nota = bases.get("nota_tecnica_territorial", pd.DataFrame())
    serie = bases.get("serie_municipal", pd.DataFrame())
    validacao_serie = bases.get("validacao_serie_historica", pd.DataFrame())
    validacao_territorial_final = bases.get("validacao_territorial", pd.DataFrame())
    depara = bases.get("de_para_municipios", pd.DataFrame())

    if not exigir_base(qualidade, "qualidade_base_municipal.csv"):
        st.info("Rode o pipeline R para gerar os arquivos de validação.")
        return

    municipios = _int_valor(qualidade, "municípios_unicos")
    sem_reg = _int_valor(qualidade, "municípios_sem_regionalizacao")
    nomes_suspeitos = _int_valor(qualidade, "nomes_municipais_suspeitos")
    dados_simulados = _int_valor(qualidade, "municípios_com_dado_simulado")
    apenas_censo = _int_valor(qualidade_territorial, "municipios_apenas_censo_sidra")
    apenas_base = _int_valor(qualidade_territorial, "municipios_apenas_base_planejamento")

    c1, c2, c3, c4, c5 = st.columns(5)
    c1.metric("Municípios validados", fmt_numero(municipios))
    c2.metric("Sem regionalização", fmt_numero(sem_reg))
    c3.metric("Nomes suspeitos", fmt_numero(nomes_suspeitos))
    c4.metric("Dados simulados", fmt_numero(dados_simulados))
    c5.metric("Pendência territorial", fmt_numero(apenas_censo + apenas_base))

    if municipios >= 142 and sem_reg == 0 and nomes_suspeitos == 0 and dados_simulados == 0:
        st.success("Base municipal pronta para apresentação: 142 municípios, regionalização preenchida, sem simulação municipal e sem nomes suspeitos.")
    else:
        st.warning("Há pendências metodológicas. Verifique os detalhes abaixo antes de apresentação externa ou decisão final.")

    if apenas_censo > 0 or apenas_base > 0:
        st.info(
            "A harmonização territorial identificou diferença entre a camada Censo/SIDRA e a base de planejamento. "
            "Isso não impede a apresentação, mas exige nota técnica e uso da base de planejamento como lista principal."
        )

    abas = st.tabs(["Resumo", "Série histórica", "Municipal", "Censo/SIDRA", "Território", "Nota técnica"])

    with abas[0]:
        titulo_secao("Resumo de qualidade")
        st.dataframe(qualidade, use_container_width=True, hide_index=True)

        if qualidade_censo is not None and not qualidade_censo.empty:
            titulo_secao("Resumo Censo 2010/2022")
            st.dataframe(qualidade_censo, use_container_width=True, hide_index=True)

        if serie is not None and not serie.empty:
            st.caption(f"Série municipal simulada? {_status_simulado(serie)}")

    with abas[1]:
        titulo_secao("Validação da série histórica municipal")
        if validacao_serie is None or validacao_serie.empty:
            st.info("Arquivo validacao_serie_historica.csv não carregado.")
        else:
            st.dataframe(validacao_serie, use_container_width=True, hide_index=True)
            if "arquivo_encontrado" in validacao_serie.columns:
                graf = validacao_serie.copy()
                graf["arquivo_encontrado"] = graf["arquivo_encontrado"].astype(str)
                fig = px.bar(graf, x="ano", y="quantidade_municipios", color="arquivo_encontrado", text="quantidade_municipios")
                fig.update_layout(height=360, xaxis_title="Ano", yaxis_title="Municípios")
                st.plotly_chart(fig, use_container_width=True)

        titulo_secao("Padronização territorial 5100025 → 5101837")
        if validacao_territorial_final is not None and not validacao_territorial_final.empty:
            st.dataframe(validacao_territorial_final, use_container_width=True, hide_index=True)
        if depara is not None and not depara.empty:
            st.markdown("**De/para aplicado**")
            st.dataframe(depara, use_container_width=True, hide_index=True)

    with abas[2]:
        titulo_secao("Validação município a município")
        if validacao is None or validacao.empty:
            st.info("Arquivo validacao_municipal.csv não carregado.")
        else:
            if "problema" in validacao.columns:
                graf = validacao.groupby("problema", as_index=False).size().rename(columns={"size": "municipios"})
                fig = px.bar(graf, x="problema", y="municipios", text="municipios")
                fig.update_layout(height=360, xaxis_title="Situação", yaxis_title="Municípios")
                st.plotly_chart(fig, use_container_width=True)

                problemas = ["Todos"] + sorted(validacao["problema"].dropna().astype(str).unique().tolist())
                problema = st.selectbox("Filtrar situação municipal", problemas)
                dados = validacao.copy()
                if problema != "Todos":
                    dados = dados[dados["problema"].astype(str) == problema]
            else:
                dados = validacao.copy()

            colunas = [
                "codigo_ibge", "municipio", "problema", "severidade", "regiao_saude", "macrorregiao",
                "polo_regional", "populacao_ultima", "anos_disponiveis", "dado_simulado", "nome_corrigido"
            ]
            colunas = [c for c in colunas if c in dados.columns]
            st.dataframe(dados[colunas], use_container_width=True, hide_index=True)

    with abas[3]:
        titulo_secao("Qualidade da camada Censo/SIDRA")
        if qualidade_censo is None or qualidade_censo.empty:
            st.info("Arquivo qualidade_censo_2010_2022.csv não carregado.")
        else:
            st.dataframe(qualidade_censo, use_container_width=True, hide_index=True)
            origem = str(_valor(qualidade_censo, "origem_censo_2010_2022", "Não informado"))
            sim = str(_valor(qualidade_censo, "dado_censo_totalmente_simulado", "FALSE"))
            st.caption(f"Origem censitária: {origem}. Censo totalmente simulado? {sim}.")

    with abas[4]:
        titulo_secao("Harmonização territorial")
        if qualidade_territorial is not None and not qualidade_territorial.empty:
            st.dataframe(qualidade_territorial, use_container_width=True, hide_index=True)

        if harmonizacao is None or harmonizacao.empty:
            st.info("Arquivo harmonizacao_territorial.csv não carregado.")
        else:
            if "status_territorial" in harmonizacao.columns:
                graf = harmonizacao.groupby("status_territorial", as_index=False).size().rename(columns={"size": "registros"})
                fig = px.bar(graf, x="status_territorial", y="registros", text="registros")
                fig.update_layout(height=360, xaxis_title="Status territorial", yaxis_title="Registros")
                st.plotly_chart(fig, use_container_width=True)

            pend = harmonizacao.copy()
            if "severidade_territorial" in pend.columns:
                pend = pend[pend["severidade_territorial"].astype(str).isin(["Atenção", "Validar"])]
            if pend.empty:
                st.success("Nenhuma pendência territorial relevante para validação imediata.")
            else:
                cols = [
                    "codigo_ibge", "municipio_consolidado", "municipio_base", "municipio_censo",
                    "status_territorial", "severidade_territorial", "regiao_saude", "macrorregiao", "recomendacao"
                ]
                cols = [c for c in cols if c in pend.columns]
                st.dataframe(pend[cols], use_container_width=True, hide_index=True)

    with abas[5]:
        titulo_secao("Nota técnica territorial")
        if nota is None or nota.empty:
            st.info("Nenhuma nota técnica territorial foi gerada.")
        else:
            for _, row in nota.iterrows():
                st.markdown(f"**{row.get('titulo', '')}**")
                st.write(row.get("texto", ""))

        st.markdown(
            """
**Interpretação para apresentação:** a base principal do sistema é a lista municipal de planejamento e regionalização da SES/MT. A camada Censo/SIDRA é usada para validação histórica e não deve alterar automaticamente rankings municipais sem validação territorial.
"""
        )
