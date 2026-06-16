import pandas as pd
import plotly.express as px
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from services.validacoes import exigir_base


def _fmt_int(valor):
    try:
        return f"{int(round(float(valor))):,}".replace(",", ".")
    except Exception:
        return "—"


def _fmt_float(valor, casas=2):
    try:
        return f"{float(valor):.{casas}f}".replace(".", ",")
    except Exception:
        return "—"


def _ano_padrao(df: pd.DataFrame) -> int:
    anos = sorted(pd.to_numeric(df.get("ano", pd.Series(dtype=int)), errors="coerce").dropna().astype(int).unique())
    return 2041 if 2041 in anos else (anos[-1] if anos else 2041)


def render(bases: dict):
    cabecalho(
        "Indicadores Demográficos — IBGE Tabela 4",
        "Indicadores implícitos da projeção populacional de Mato Grosso: crescimento, natalidade, mortalidade, fecundidade, esperança de vida e dependência demográfica.",
    )

    df = bases.get("indicadores_demograficos_mt", pd.DataFrame())
    if not exigir_base(df, "indicadores_demograficos_mt_2026_2041.csv"):
        st.info(
            "Coloque o arquivo `projecoes_2024_tab4_indicadores.xlsx` em "
            "`data/raw/ibge_projecao_uf/` e rode novamente o pipeline R."
        )
        return

    df = df.copy()
    df["ano"] = pd.to_numeric(df["ano"], errors="coerce").astype("Int64")
    df = df.dropna(subset=["ano"])
    df["ano"] = df["ano"].astype(int)

    anos = sorted(df["ano"].unique().tolist())
    ano_default = _ano_padrao(df)
    ano = st.selectbox("Ano de referência", anos, index=anos.index(ano_default) if ano_default in anos else len(anos) - 1)
    linha = df[df["ano"] == ano].iloc[0]

    fonte = str(linha.get("fonte", ""))
    dado_simulado = str(linha.get("dado_simulado", "FALSE")).upper() in ["TRUE", "1", "SIM", "VERDADEIRO"]
    if dado_simulado:
        st.warning("A base de indicadores demográficos está derivada/simulada. Para validação oficial, carregue a Tabela 4 do IBGE.")
    else:
        st.success(f"Base oficial carregada: {fonte}")

    c1, c2, c3, c4 = st.columns(4)
    c1.metric(f"População total {ano}", _fmt_int(linha.get("populacao_total")))
    c2.metric("Taxa de crescimento", f"{_fmt_float(linha.get('taxa_crescimento_total'), 2)}%")
    c3.metric("Razão de sexo", _fmt_float(linha.get("razao_sexo"), 1))
    c4.metric("Idade mediana", _fmt_float(linha.get("idade_mediana"), 1))

    c5, c6, c7, c8 = st.columns(4)
    c5.metric("Taxa bruta de natalidade", _fmt_float(linha.get("taxa_bruta_natalidade"), 2), "por mil hab.")
    c6.metric("Taxa bruta de mortalidade", _fmt_float(linha.get("taxa_bruta_mortalidade"), 2), "por mil hab.")
    c7.metric("Fecundidade total", _fmt_float(linha.get("taxa_fecundidade_total"), 2), "filhos por mulher")
    c8.metric("Mortalidade infantil", _fmt_float(linha.get("taxa_mortalidade_infantil"), 2), "por mil nascidos vivos")

    c9, c10, c11 = st.columns(3)
    c9.metric("Esperança de vida ao nascer", _fmt_float(linha.get("esperanca_vida_nascer"), 1), "anos")
    c10.metric("Esperança de vida aos 60", _fmt_float(linha.get("esperanca_vida_60"), 1), "anos adicionais")
    c11.metric("Índice de envelhecimento 60", _fmt_float(linha.get("indice_envelhecimento_60"), 1))

    titulo_secao("Trajetória dos principais indicadores")
    indicadores = {
        "Taxa de crescimento (%)": "taxa_crescimento_total",
        "Taxa bruta de natalidade": "taxa_bruta_natalidade",
        "Taxa bruta de mortalidade": "taxa_bruta_mortalidade",
        "Taxa de fecundidade total": "taxa_fecundidade_total",
        "Esperança de vida ao nascer": "esperanca_vida_nascer",
        "Esperança de vida aos 60": "esperanca_vida_60",
        "Mortalidade infantil": "taxa_mortalidade_infantil",
        "Idade mediana": "idade_mediana",
    }
    escolha = st.multiselect(
        "Indicadores para comparar",
        options=list(indicadores.keys()),
        default=["Taxa de crescimento (%)", "Taxa de fecundidade total", "Esperança de vida ao nascer", "Idade mediana"],
    )

    if escolha:
        colunas = [indicadores[x] for x in escolha if indicadores[x] in df.columns]
        long = df[["ano"] + colunas].copy()
        for col in colunas:
            long[col] = pd.to_numeric(long[col], errors="coerce")
        long = long.rename(columns={v: k for k, v in indicadores.items()})
        long = long.melt(id_vars="ano", var_name="indicador", value_name="valor")
        fig = px.line(long, x="ano", y="valor", color="indicador", markers=True, labels={"ano": "Ano", "valor": "Valor", "indicador": "Indicador"})
        fig.update_layout(height=460)
        st.plotly_chart(fig, use_container_width=True)

    titulo_secao("Nascimentos, óbitos e crescimento vegetativo")
    colunas_eventos = [c for c in ["nascimentos_totais", "obitos_totais"] if c in df.columns]
    if colunas_eventos:
        eventos = df[["ano"] + colunas_eventos].copy()
        eventos = eventos.rename(columns={"nascimentos_totais": "Nascimentos", "obitos_totais": "Óbitos"})
        eventos = eventos.melt(id_vars="ano", var_name="evento", value_name="quantidade")
        fig2 = px.bar(eventos, x="ano", y="quantidade", color="evento", barmode="group", labels={"ano": "Ano", "quantidade": "Quantidade", "evento": "Evento"})
        fig2.update_layout(height=420)
        st.plotly_chart(fig2, use_container_width=True)

    titulo_secao("Dependência demográfica e envelhecimento")
    colunas_dep = [c for c in ["razao_dependencia_jovem_60", "razao_dependencia_idosos_60", "razao_dependencia_total_60", "indice_envelhecimento_60"] if c in df.columns]
    if colunas_dep:
        dep = df[["ano"] + colunas_dep].copy()
        dep = dep.rename(columns={
            "razao_dependencia_jovem_60": "Dependência jovem",
            "razao_dependencia_idosos_60": "Dependência idosa",
            "razao_dependencia_total_60": "Dependência total",
            "indice_envelhecimento_60": "Índice de envelhecimento",
        })
        dep = dep.melt(id_vars="ano", var_name="indicador", value_name="valor")
        fig3 = px.line(dep, x="ano", y="valor", color="indicador", markers=True, labels={"ano": "Ano", "valor": "Valor", "indicador": "Indicador"})
        fig3.update_layout(height=430)
        st.plotly_chart(fig3, use_container_width=True)

    titulo_secao("Tabela de indicadores")
    colunas_tabela = [
        "ano", "populacao_total", "taxa_crescimento_total", "razao_sexo",
        "taxa_bruta_natalidade", "taxa_bruta_mortalidade", "taxa_crescimento_vegetativo",
        "taxa_fecundidade_total", "esperanca_vida_nascer", "esperanca_vida_60",
        "taxa_mortalidade_infantil", "razao_dependencia_total_60",
        "indice_envelhecimento_60", "idade_mediana", "fonte"
    ]
    colunas_tabela = [c for c in colunas_tabela if c in df.columns]
    st.dataframe(df[colunas_tabela], use_container_width=True, hide_index=True)

    st.caption(
        "Nota: a Tabela 4 é estadual/UF. Ela fortalece a metodologia do Plano Diretor com indicadores demográficos oficiais. "
        "A aplicação municipal desses indicadores deve ser interpretada como referência estadual até que haja modelagem demográfica municipal específica."
    )
