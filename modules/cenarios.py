import pandas as pd
import plotly.express as px
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from services.validacoes import exigir_base


def _as_bool(valor) -> bool:
    return str(valor).strip().upper() in {"TRUE", "1", "SIM", "VERDADEIRO"}


def _validacao_item(df: pd.DataFrame, indicador: str, default=""):
    if df is None or df.empty or "indicador" not in df.columns or "valor" not in df.columns:
        return default
    linha = df[df["indicador"].astype(str) == indicador]
    if linha.empty:
        return default
    return linha.iloc[0]["valor"]


def _fmt_int(x):
    try:
        return f"{int(round(float(x))):,}".replace(",", ".")
    except Exception:
        return "-"


def _fmt_pct(x):
    try:
        return f"{float(x):.1f}%".replace(".", ",")
    except Exception:
        return "-"


def _normalizar_colunas(df: pd.DataFrame) -> pd.DataFrame:
    """Padroniza diferenças de nomes geradas ao longo dos patches."""
    if df is None or df.empty:
        return pd.DataFrame()
    df = df.copy()

    if "codigo_ibge" not in df.columns and "cod_ibge" in df.columns:
        df["codigo_ibge"] = df["cod_ibge"]
    if "cod_ibge" not in df.columns and "codigo_ibge" in df.columns:
        df["cod_ibge"] = df["codigo_ibge"]

    if "ano" in df.columns:
        df["ano"] = pd.to_numeric(df["ano"], errors="coerce")
    if "populacao_projetada" in df.columns:
        df["populacao_projetada"] = pd.to_numeric(df["populacao_projetada"], errors="coerce")

    return df


def _garantir_crescimento(df: pd.DataFrame) -> pd.DataFrame:
    """
    Garante os campos de crescimento usados na tela.

    Algumas versões do R geraram nomes diferentes ou não gravaram
    crescimento_absoluto_2026_2041/crescimento_percentual_2026_2041.
    Para evitar quebra visual, a tela recalcula com base no primeiro ano
    disponível de cada município/cenário e na população projetada do ano da linha.
    """
    df = _normalizar_colunas(df)
    if df.empty or not {"municipio", "cenario", "ano", "populacao_projetada"}.issubset(df.columns):
        return df

    chaves = []
    if "codigo_ibge" in df.columns:
        chaves.append("codigo_ibge")
    chaves += ["municipio", "cenario"]

    base = (
        df.dropna(subset=["ano", "populacao_projetada"])
        .sort_values("ano")
        .groupby(chaves, dropna=False)
        .first()
        .reset_index()[chaves + ["ano", "populacao_projetada"]]
        .rename(columns={"ano": "ano_base_cenario", "populacao_projetada": "populacao_base_cenario"})
    )

    df = df.merge(base, on=chaves, how="left")

    if "crescimento_absoluto_2026_2041" not in df.columns:
        if "crescimento_abs_2026" in df.columns:
            df["crescimento_absoluto_2026_2041"] = pd.to_numeric(df["crescimento_abs_2026"], errors="coerce")
        else:
            df["crescimento_absoluto_2026_2041"] = df["populacao_projetada"] - df["populacao_base_cenario"]

    if "crescimento_percentual_2026_2041" not in df.columns:
        if "crescimento_pct_2026" in df.columns:
            df["crescimento_percentual_2026_2041"] = pd.to_numeric(df["crescimento_pct_2026"], errors="coerce")
        else:
            base_pop = df["populacao_base_cenario"].replace(0, pd.NA)
            df["crescimento_percentual_2026_2041"] = ((df["populacao_projetada"] / base_pop) - 1) * 100

    if "classificacao_crescimento" not in df.columns:
        pct = pd.to_numeric(df["crescimento_percentual_2026_2041"], errors="coerce").fillna(0)
        df["classificacao_crescimento"] = pd.cut(
            pct,
            bins=[-999999, 0, 10, 25, 50, 999999],
            labels=["Redução/estável", "Baixo", "Moderado", "Alto", "Acelerado"],
        ).astype(str)

    if "ano_chave" not in df.columns:
        df["ano_chave"] = df["ano"].isin([2026, 2030, 2035, 2041])
    else:
        df["ano_chave"] = df["ano_chave"].astype(str).str.upper().isin(["TRUE", "1", "SIM", "VERDADEIRO"])

    return df


def _colunas_existentes(df: pd.DataFrame, cols: list[str]) -> list[str]:
    return [c for c in cols if c in df.columns]


def render(bases: dict):
    cabecalho(
        "Cenários 2026–2041",
        "Comparação entre cenários conservador, provável e acelerado com base na tendência histórica municipal e calibração pela projeção estadual IBGE.",
    )

    mun = _garantir_crescimento(bases.get("cenarios_municipais", pd.DataFrame()))
    reg = _normalizar_colunas(bases.get("cenarios_regionais", pd.DataFrame()))
    validacao_serie = bases.get("validacao_serie_historica", pd.DataFrame())
    validacao_cenarios = bases.get("validacao_cenarios", pd.DataFrame())

    if not exigir_base(mun, "cenarios_municipais_2026_2041.csv"):
        return

    anos_disp = _validacao_item(validacao_cenarios, "anos_reais_disponiveis", "Não informado")
    cenarios_diferenciados = _as_bool(_validacao_item(validacao_cenarios, "cenarios_diferenciados", "FALSE"))
    observacao = _validacao_item(validacao_cenarios, "observacao", "")

    if not cenarios_diferenciados:
        st.warning(
            "Os cenários não foram diferenciados porque a série histórica municipal disponível é insuficiente. "
            "Inserir estimativas anuais do IBGE/TCU para 2019–2025."
        )
    else:
        st.success(f"Cenários diferenciados com base nos anos reais disponíveis: {anos_disp}.")

    if observacao:
        st.caption(str(observacao))

    if validacao_cenarios is not None and not validacao_cenarios.empty:
        with st.expander("Validação dos cenários", expanded=False):
            st.dataframe(validacao_cenarios, use_container_width=True, hide_index=True)

    if validacao_serie is not None and not validacao_serie.empty:
        with st.expander("Validação da série histórica municipal", expanded=False):
            st.dataframe(validacao_serie, use_container_width=True, hide_index=True)

    tipo = st.radio("Tipo de análise", ["Município", "Região de Saúde"], horizontal=True)
    if tipo == "Município":
        alvo = st.selectbox("Selecionar município", sorted(mun["municipio"].dropna().unique()))
        dados = mun[mun["municipio"] == alvo].copy()
        nome_col = "municipio"
    else:
        if not exigir_base(reg, "cenarios_regionais_2026_2041.csv"):
            return
        if "regiao_saude" not in reg.columns:
            st.warning("A base regional não contém a coluna regiao_saude.")
            return
        alvo = st.selectbox("Selecionar região", sorted(reg["regiao_saude"].dropna().unique()))
        dados = reg[reg["regiao_saude"] == alvo].copy()
        nome_col = "regiao_saude"

    titulo_secao(f"Comparação populacional — {alvo}")
    if dados.empty:
        st.warning("Não há dados para a seleção atual.")
    else:
        fig = px.line(
            dados.sort_values("ano"),
            x="ano",
            y="populacao_projetada",
            color="cenario",
            markers=True,
            labels={"populacao_projetada": "População projetada", "cenario": "Cenário"},
        )
        fig.update_layout(height=460)
        st.plotly_chart(fig, use_container_width=True)
        st.caption(
            "A soma estadual de cada cenário é calibrada pela projeção oficial IBGE/UF. "
            "A diferença principal entre cenários ocorre na distribuição municipal e regional da população projetada."
        )

    titulo_secao("Diferença entre cenários no ano selecionado")
    anos = sorted([int(a) for a in mun["ano"].dropna().unique()])
    ano_sel = st.selectbox("Ano para comparar cenários", anos, index=len(anos) - 1)
    comp_base = mun[mun["ano"] == ano_sel].copy()

    idx_cols = _colunas_existentes(comp_base, ["codigo_ibge", "municipio", "regiao_saude"])
    pivot = comp_base.pivot_table(index=idx_cols, columns="cenario", values="populacao_projetada", aggfunc="first").reset_index()
    for col in ["conservador", "provavel", "acelerado"]:
        if col not in pivot.columns:
            pivot[col] = pd.NA

    pivot["dif_acelerado_conservador"] = pd.to_numeric(pivot["acelerado"], errors="coerce") - pd.to_numeric(pivot["conservador"], errors="coerce")
    pivot["dif_pct_acelerado_conservador"] = (
        pd.to_numeric(pivot["acelerado"], errors="coerce") /
        pd.to_numeric(pivot["conservador"], errors="coerce").replace(0, pd.NA) - 1
    ) * 100
    top_div = pivot.sort_values("dif_acelerado_conservador", ascending=False).head(15)

    c1, c2, c3 = st.columns(3)
    c1.metric("Maior diferença absoluta", _fmt_int(top_div["dif_acelerado_conservador"].max() if not top_div.empty else 0))
    c2.metric("Municípios comparados", len(pivot))
    c3.metric("Cenários diferenciados", "Sim" if cenarios_diferenciados else "Não")

    if not top_div.empty:
        fig = px.bar(
            top_div.sort_values("dif_acelerado_conservador"),
            x="dif_acelerado_conservador",
            y="municipio",
            orientation="h",
            text="dif_acelerado_conservador",
            labels={"dif_acelerado_conservador": "Diferença acelerado - conservador"},
        )
        fig.update_traces(texttemplate="%{text:.0f}")
        fig.update_layout(height=520)
        st.plotly_chart(fig, use_container_width=True)

    titulo_secao("Pressões por cenário")
    metricas = ["pressao_aps", "pressao_hospitalar", "pressao_especializada", "indice_pressao_assistencial"]
    metricas = [m for m in metricas if m in dados.columns]
    if metricas:
        dados_long = dados.melt(id_vars=[nome_col, "cenario", "ano"], value_vars=metricas, var_name="indicador", value_name="valor")
        fig = px.line(dados_long, x="ano", y="valor", color="cenario", line_dash="indicador", markers=True)
        fig.update_layout(height=520)
        st.plotly_chart(fig, use_container_width=True)
    else:
        st.info("Indicadores de pressão por cenário não estão disponíveis nesta base.")

    titulo_secao("Rankings estaduais por crescimento projetado")
    dados_2041 = mun[(mun["ano"] == 2041) & (mun["cenario"] == "provavel")].copy()
    dados_2041 = _garantir_crescimento(dados_2041)

    col1, col2 = st.columns(2)
    with col1:
        st.markdown("**Maior crescimento absoluto — cenário provável**")
        cols = _colunas_existentes(dados_2041, [
            "municipio", "regiao_saude", "populacao_projetada", "crescimento_absoluto_2026_2041", "classificacao_crescimento"
        ])
        if "crescimento_absoluto_2026_2041" in dados_2041.columns and cols:
            st.dataframe(
                dados_2041.sort_values("crescimento_absoluto_2026_2041", ascending=False)[cols].head(15),
                use_container_width=True,
                hide_index=True,
            )
        else:
            st.info("Coluna de crescimento absoluto indisponível para este ranking.")

    with col2:
        st.markdown("**Maior crescimento proporcional — cenário provável**")
        cols = _colunas_existentes(dados_2041, [
            "municipio", "regiao_saude", "crescimento_percentual_2026_2041", "taxa_crescimento_historica", "classificacao_crescimento"
        ])
        if "crescimento_percentual_2026_2041" in dados_2041.columns and cols:
            st.dataframe(
                dados_2041.sort_values("crescimento_percentual_2026_2041", ascending=False)[cols].head(15),
                use_container_width=True,
                hide_index=True,
            )
        else:
            st.info("Coluna de crescimento percentual indisponível para este ranking.")

    titulo_secao("Anos-chave do Plano Diretor")
    anos_chave = dados[dados["ano_chave"] == True].copy() if "ano_chave" in dados.columns else dados[dados["ano"].isin([2026, 2030, 2035, 2041])].copy()
    if anos_chave.empty:
        st.info("Não há anos-chave disponíveis para a seleção atual.")
    else:
        st.dataframe(
            anos_chave.sort_values(["cenario", "ano"]),
            use_container_width=True,
            hide_index=True,
        )
