import pandas as pd
import plotly.express as px
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from services.validacoes import exigir_base


def _fmt_float(valor, casas=1):
    try:
        return f"{float(valor):.{casas}f}".replace(".", ",")
    except Exception:
        return "—"


def _fmt_pct(valor, casas=1):
    try:
        return f"{float(valor):.{casas}f}%".replace(".", ",")
    except Exception:
        return "—"


def _ano_padrao(df: pd.DataFrame) -> int:
    anos = sorted(pd.to_numeric(df.get("ano", pd.Series(dtype=int)), errors="coerce").dropna().astype(int).unique())
    return 2041 if 2041 in anos else (anos[-1] if anos else 2041)


def _linha(df: pd.DataFrame, ano: int, sexo: str) -> pd.Series:
    filtro = df[(df["ano"] == ano) & (df["sexo"] == sexo)]
    if filtro.empty and sexo != "Ambos":
        filtro = df[(df["ano"] == ano) & (df["sexo"] == "Ambos")]
    if filtro.empty:
        return pd.Series(dtype=object)
    return filtro.iloc[0]


def render(bases: dict):
    cabecalho(
        "Longevidade, Mortalidade e Sobrevida — IBGE Tabela 5",
        "Tábuas de mortalidade de Mato Grosso por sexo e idade quinquenal, com foco na pressão futura sobre envelhecimento, cuidados prolongados, reabilitação e cuidados paliativos.",
    )

    resumo = bases.get("indicadores_longevidade_mt", pd.DataFrame())
    tabua = bases.get("tabuas_mortalidade_mt", pd.DataFrame())

    if not exigir_base(resumo, "indicadores_longevidade_mt_2026_2041.csv"):
        st.info(
            "Coloque o arquivo `projecoes_2024_tab5_tabuas_mortalidade.xlsx` em "
            "`data/raw/ibge_projecao_uf/` e rode novamente o pipeline R."
        )
        return

    resumo = resumo.copy()
    resumo["ano"] = pd.to_numeric(resumo["ano"], errors="coerce").astype("Int64")
    resumo = resumo.dropna(subset=["ano"])
    resumo["ano"] = resumo["ano"].astype(int)

    anos = sorted(resumo["ano"].unique().tolist())
    ano_default = _ano_padrao(resumo)
    colf1, colf2 = st.columns(2)
    ano = colf1.selectbox("Ano de referência", anos, index=anos.index(ano_default) if ano_default in anos else len(anos) - 1)
    sexos = [s for s in ["Ambos", "Mulheres", "Homens"] if s in resumo["sexo"].astype(str).unique().tolist()]
    sexo = colf2.selectbox("Sexo", sexos, index=0 if "Ambos" in sexos else 0)

    linha = _linha(resumo, ano, sexo)
    if linha.empty:
        st.warning("Não há dados disponíveis para a combinação selecionada.")
        return

    fonte = str(linha.get("fonte", ""))
    dado_simulado = str(linha.get("dado_simulado", "FALSE")).upper() in ["TRUE", "1", "SIM", "VERDADEIRO"]
    if dado_simulado:
        st.warning("A base de mortalidade/longevidade está derivada/simulada. Para validação oficial, carregue a Tabela 5 do IBGE.")
    else:
        st.success(f"Base oficial carregada: {fonte}")

    c1, c2, c3, c4 = st.columns(4)
    c1.metric("Esperança de vida ao nascer", _fmt_float(linha.get("e0")), "anos")
    c2.metric("Esperança de vida aos 60", _fmt_float(linha.get("e60")), "anos adicionais")
    c3.metric("Esperança de vida aos 80", _fmt_float(linha.get("e80")), "anos adicionais")
    c4.metric("Sobrevivência 60→80", _fmt_pct(linha.get("prob_sobrevivencia_60_80")))

    c5, c6, c7, c8 = st.columns(4)
    c5.metric("Sobrevivência 60→90", _fmt_pct(linha.get("prob_sobrevivencia_60_90")))
    c6.metric("Probabilidade de morte aos 60", _fmt_pct(linha.get("q60_percentual")))
    c7.metric("Probabilidade de morte aos 80", _fmt_pct(linha.get("q80_percentual")))
    if sexo == "Ambos":
        c8.metric("Diferença e0 M-H", _fmt_float(linha.get("diferencial_e0_mulheres_homens")), "anos")
    else:
        c8.metric("Sexo selecionado", sexo)

    titulo_secao("Trajetória de longevidade")
    resumo_plot = resumo[resumo["sexo"].isin(["Ambos", "Mulheres", "Homens"])].copy()
    indicadores = {
        "Esperança de vida ao nascer": "e0",
        "Esperança de vida aos 60": "e60",
        "Esperança de vida aos 80": "e80",
        "Sobrevivência 60→80 (%)": "prob_sobrevivencia_60_80",
        "Sobrevivência 60→90 (%)": "prob_sobrevivencia_60_90",
    }
    escolha = st.multiselect(
        "Indicadores para comparar",
        list(indicadores.keys()),
        default=["Esperança de vida ao nascer", "Esperança de vida aos 60", "Sobrevivência 60→80 (%)"],
    )
    if escolha:
        cols = [indicadores[x] for x in escolha if indicadores[x] in resumo_plot.columns]
        long = resumo_plot[["ano", "sexo"] + cols].copy()
        for col in cols:
            long[col] = pd.to_numeric(long[col], errors="coerce")
        long = long.rename(columns={v: k for k, v in indicadores.items()})
        long = long.melt(id_vars=["ano", "sexo"], var_name="indicador", value_name="valor")
        fig = px.line(
            long,
            x="ano",
            y="valor",
            color="indicador",
            line_dash="sexo",
            markers=True,
            labels={"ano": "Ano", "valor": "Valor", "indicador": "Indicador", "sexo": "Sexo"},
        )
        fig.update_layout(height=500)
        st.plotly_chart(fig, use_container_width=True)

    titulo_secao("Mortalidade por idade quinquenal")
    if tabua is not None and not tabua.empty:
        tab = tabua.copy()
        tab["ano"] = pd.to_numeric(tab["ano"], errors="coerce").astype("Int64")
        tab["idade"] = pd.to_numeric(tab["idade"], errors="coerce")
        tab = tab.dropna(subset=["ano", "idade"])
        tab["ano"] = tab["ano"].astype(int)
        tab_ano = tab[(tab["ano"] == ano) & (tab["sexo"].isin(["Ambos", "Mulheres", "Homens"]))].copy()

        if "prob_morte_nqx" in tab_ano.columns:
            tab_ano["prob_morte_percentual"] = pd.to_numeric(tab_ano["prob_morte_nqx"], errors="coerce") * 100
            fig2 = px.line(
                tab_ano,
                x="idade",
                y="prob_morte_percentual",
                color="sexo",
                markers=True,
                labels={"idade": "Idade inicial do intervalo", "prob_morte_percentual": "Probabilidade de morte no intervalo (%)", "sexo": "Sexo"},
            )
            fig2.update_layout(height=430)
            st.plotly_chart(fig2, use_container_width=True)

        if "esperanca_vida_ex" in tab_ano.columns:
            fig3 = px.line(
                tab_ano,
                x="idade",
                y="esperanca_vida_ex",
                color="sexo",
                markers=True,
                labels={"idade": "Idade", "esperanca_vida_ex": "Esperança de vida adicional", "sexo": "Sexo"},
            )
            fig3.update_layout(height=430)
            st.plotly_chart(fig3, use_container_width=True)

    titulo_secao("Leitura para o Plano Diretor")
    st.markdown(
        f"""
No cenário demográfico oficial do IBGE para Mato Grosso, a Tabela 5 permite qualificar a leitura do envelhecimento para além da contagem de idosos. Em **{ano}**, para **{sexo}**, a esperança de vida ao nascer é de **{_fmt_float(linha.get('e0'))} anos**, com expectativa adicional de **{_fmt_float(linha.get('e60'))} anos aos 60** e **{_fmt_float(linha.get('e80'))} anos aos 80**.

Essa informação reforça a necessidade de planejar linhas de cuidado para pessoa idosa, doenças crônicas, reabilitação, atenção domiciliar, cuidados prolongados e cuidados paliativos. A base é estadual/UF e deve ser usada como referência metodológica; a municipalização da mortalidade exige modelagem específica e bases adicionais.
"""
    )

    titulo_secao("Tabela resumida")
    colunas = [
        "ano", "sexo", "e0", "e60", "e65", "e70", "e75", "e80", "e85", "e90",
        "prob_sobrevivencia_60_80", "prob_sobrevivencia_60_90", "q60_percentual", "q80_percentual",
        "diferencial_e0_mulheres_homens", "fonte"
    ]
    colunas = [c for c in colunas if c in resumo.columns]
    st.dataframe(resumo[colunas], use_container_width=True, hide_index=True)
