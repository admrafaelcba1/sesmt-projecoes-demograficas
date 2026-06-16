import pandas as pd
import plotly.express as px
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from services.validacoes import exigir_base


def _fmt_int(valor):
    try:
        return f"{float(valor):,.0f}".replace(",", ".")
    except Exception:
        return "-"


def _fmt_pct(valor):
    try:
        return f"{float(valor):.1f}%".replace(".", ",")
    except Exception:
        return "-"


def _qualidade_dict(bases: dict) -> dict:
    q = bases.get("qualidade_censo", pd.DataFrame())
    if q is None or q.empty or "indicador" not in q.columns:
        return {}
    return dict(zip(q["indicador"].astype(str), q["valor"].astype(str)))


def render(bases: dict):
    cabecalho(
        "Censo 2010/2022 e Validação Intercensitária",
        "Camada histórica para validar crescimento municipal, trajetória regional e coerência das projeções até 2041.",
    )

    df = bases.get("crescimento_intercensitario_municipal", pd.DataFrame())
    reg = bases.get("crescimento_intercensitario_regional", pd.DataFrame())
    censo = bases.get("censo_municipal", pd.DataFrame())
    qualidade = _qualidade_dict(bases)

    if not exigir_base(df, "crescimento_intercensitario_municipal.csv"):
        return

    simulado = str(qualidade.get("dado_censo_simulado", "TRUE")).strip().upper() in ["TRUE", "1", "SIM", "VERDADEIRO"]
    arquivos = qualidade.get("arquivos_censo_encontrados", "0")
    municipios = qualidade.get("municipios_censo_2010_2022", "-")
    com_ambos = qualidade.get("municipios_com_ambos_os_anos", "-")

    col1, col2, col3, col4 = st.columns(4)
    col1.metric("Arquivos Censo encontrados", arquivos)
    col2.metric("Municípios na base", municipios)
    col3.metric("Municípios com 2010 e 2022", com_ambos)
    col4.metric("Base simulada?", "Sim" if simulado else "Não")

    origem = qualidade.get("origem_censo_2010_2022", qualidade.get("fonte_principal", "Não informado"))
    api_usada = qualidade.get("api_sidra_4709_utilizada", "FALSE")

    if simulado:
        st.warning(
            "A camada intercensitária ainda está usando base analítica provisória. "
            "A API SIDRA e/ou arquivos locais não foram reconhecidos."
        )
    else:
        if str(api_usada).strip().upper() in ["TRUE", "1", "SIM", "VERDADEIRO"] or "API" in str(origem).upper():
            st.success(f"Censo 2010/2022 carregado pela API SIDRA/IBGE. Origem: {origem}.")
        else:
            st.success(f"Censo 2010/2022 carregado a partir de arquivos locais. Origem: {origem}.")

    harm = bases.get("harmonizacao_territorial", pd.DataFrame())
    if harm is not None and not harm.empty and "severidade_territorial" in harm.columns:
        pend = harm[harm["severidade_territorial"].astype(str).isin(["Atenção", "Validar"])]
        if not pend.empty:
            st.warning(
                f"Harmonização territorial: {len(pend)} registro(s) exigem nota técnica ou validação. "
                "Consulte a tela Harmonização Territorial."
            )

    filtros = st.columns(3)
    regioes = ["Todas"] + sorted(df.get("regiao_saude", pd.Series(dtype=str)).dropna().astype(str).unique().tolist())
    macros = ["Todas"] + sorted(df.get("macrorregiao", pd.Series(dtype=str)).dropna().astype(str).unique().tolist())
    regiao = filtros[0].selectbox("Região de Saúde", regioes)
    macro = filtros[1].selectbox("Macrorregião", macros)
    ordem = filtros[2].selectbox(
        "Ranking",
        ["Maior crescimento percentual", "Maior crescimento absoluto", "Maior população 2022", "Redução populacional"],
    )

    dados = df.copy()
    if regiao != "Todas" and "regiao_saude" in dados.columns:
        dados = dados[dados["regiao_saude"] == regiao]
    if macro != "Todas" and "macrorregiao" in dados.columns:
        dados = dados[dados["macrorregiao"] == macro]

    titulo_secao("Resumo intercensitário municipal")
    if not dados.empty:
        total_2010 = dados["pop_2010"].sum() if "pop_2010" in dados.columns else 0
        total_2022 = dados["pop_2022"].sum() if "pop_2022" in dados.columns else 0
        crescimento_abs = total_2022 - total_2010
        crescimento_pct = (total_2022 / total_2010 - 1) * 100 if total_2010 else 0
        c1, c2, c3, c4 = st.columns(4)
        c1.metric("População 2010", _fmt_int(total_2010))
        c2.metric("População 2022", _fmt_int(total_2022))
        c3.metric("Crescimento absoluto", _fmt_int(crescimento_abs))
        c4.metric("Crescimento 2010–2022", _fmt_pct(crescimento_pct))

    titulo_secao("Municípios com maior crescimento intercensitário")
    if ordem == "Maior crescimento percentual":
        ranking = dados.sort_values("crescimento_pct_2010_2022", ascending=False)
    elif ordem == "Maior crescimento absoluto":
        ranking = dados.sort_values("crescimento_abs_2010_2022", ascending=False)
    elif ordem == "Maior população 2022":
        ranking = dados.sort_values("pop_2022", ascending=False)
    else:
        ranking = dados.sort_values("crescimento_pct_2010_2022", ascending=True)

    colunas = [
        "municipio", "regiao_saude", "macrorregiao", "pop_2010", "pop_2022",
        "crescimento_abs_2010_2022", "crescimento_pct_2010_2022",
        "taxa_media_anual_2010_2022", "classificacao_intercensitaria", "risco_validacao_projecao",
    ]
    colunas = [c for c in colunas if c in ranking.columns]
    st.dataframe(ranking[colunas].head(30), use_container_width=True, hide_index=True)

    graf = ranking.head(25).copy()
    if not graf.empty and "municipio" in graf.columns:
        fig = px.bar(
            graf.sort_values("crescimento_pct_2010_2022"),
            x="crescimento_pct_2010_2022",
            y="municipio",
            orientation="h",
            hover_data=[c for c in ["regiao_saude", "pop_2010", "pop_2022"] if c in graf.columns],
            labels={"crescimento_pct_2010_2022": "Crescimento 2010–2022 (%)", "municipio": "Município"},
        )
        fig.update_layout(height=650)
        st.plotly_chart(fig, use_container_width=True)

    titulo_secao("Análise regional intercensitária")
    if reg is not None and not reg.empty:
        reg_cols = [
            "regiao_saude", "macrorregiao", "municipios", "pop_2010", "pop_2022",
            "crescimento_abs_2010_2022", "crescimento_pct_2010_2022",
            "taxa_media_anual_2010_2022", "classificacao_intercensitaria",
        ]
        reg_cols = [c for c in reg_cols if c in reg.columns]
        st.dataframe(reg[reg_cols], use_container_width=True, hide_index=True)
        fig_reg = px.scatter(
            reg,
            x="crescimento_pct_2010_2022",
            y="pop_2022",
            size="municipios" if "municipios" in reg.columns else None,
            color="macrorregiao" if "macrorregiao" in reg.columns else None,
            hover_name="regiao_saude" if "regiao_saude" in reg.columns else None,
            labels={"crescimento_pct_2010_2022": "Crescimento 2010–2022 (%)", "pop_2022": "População 2022"},
        )
        fig_reg.update_layout(height=480)
        st.plotly_chart(fig_reg, use_container_width=True)
    else:
        st.info("Base regional intercensitária ainda não carregada.")

    titulo_secao("Trajetória 2010 x 2022")
    if censo is not None and not censo.empty:
        municipios_lista = sorted(censo.get("municipio", pd.Series(dtype=str)).dropna().astype(str).unique().tolist())
        selecionados = st.multiselect("Selecione municípios", municipios_lista, default=municipios_lista[:5])
        if selecionados:
            linha = censo[censo["municipio"].isin(selecionados)].copy()
            fig_line = px.line(
                linha,
                x="ano",
                y="populacao",
                color="municipio",
                markers=True,
                labels={"ano": "Ano", "populacao": "População"},
            )
            fig_line.update_layout(height=420)
            st.plotly_chart(fig_line, use_container_width=True)
    else:
        st.info("Arquivo censo_municipal_2010_2022.csv ainda não carregado.")

    titulo_secao("Como usar esta tela no Plano Diretor")
    st.markdown(
        """
Esta tela serve para validar a trajetória histórica dos municípios antes de usar as projeções 2026–2041 como base de decisão.

- Municípios com crescimento intercensitário muito acelerado devem ser analisados junto com APS, urgência, leitos, UTI e logística regional.
- Municípios com redução populacional podem exigir reorganização de rede, telessaúde, transporte sanitário e papel regional mais seletivo.
- Regiões com crescimento regional acelerado devem ser tratadas como prioridade na agenda do Plano Diretor.
- Enquanto a base estiver simulada, use os resultados apenas como demonstração metodológica.
"""
    )
