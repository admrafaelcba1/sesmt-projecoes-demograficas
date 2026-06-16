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


def _num(x, default=0.0):
    try:
        if pd.isna(x):
            return default
        return float(x)
    except Exception:
        return default


def _fmt_num(x, casas=1):
    try:
        return f"{float(x):,.{casas}f}".replace(",", "X").replace(".", ",").replace("X", ".")
    except Exception:
        return "-"


def _fmt_int(x):
    try:
        return f"{int(round(float(x))):,}".replace(",", ".")
    except Exception:
        return "-"


def _valor_validacao(df: pd.DataFrame, indicador: str, default="-"):
    if df is None or df.empty or "indicador" not in df.columns or "valor" not in df.columns:
        return default
    linha = df[df["indicador"].astype(str) == indicador]
    if linha.empty:
        return default
    return linha.iloc[0]["valor"]


def _cor_prioridade(prioridade: str) -> str:
    p = str(prioridade).lower()
    if "crítica" in p or "critica" in p:
        return "🔴"
    if "alta" in p:
        return "🟠"
    if "moderada" in p:
        return "🟡"
    return "🟢"


def _badge_prioridade(prioridade: str) -> str:
    return f"{_cor_prioridade(prioridade)} {prioridade}"


def _pick(row, *cols, default="Não informado"):
    for c in cols:
        if c in row.index and pd.notna(row.get(c)) and str(row.get(c)).strip() != "":
            return row.get(c)
    return default

def _territorio_da_linha(row, nivel: str) -> str:
    """Retorna o território correto da linha, sem depender de texto já gravado no CSV."""
    if nivel == "regional":
        return str(_pick(row, "regiao_saude", default="Região não informada"))
    return str(_pick(row, "municipio", default="Município não informado"))


def _mensagem_executiva_dinamica(row, nivel: str) -> str:
    """Monta a leitura executiva no Streamlit usando o território da própria linha.

    Patch v38: evita repetir o primeiro município da base, como Acorizal,
    quando a coluna `mensagem_executiva` tiver sido gerada por versão anterior.
    """
    territorio = _territorio_da_linha(row, nivel)
    sujeito = f"A Região de Saúde {territorio}" if nivel == "regional" else f"O município de {territorio}"
    prioridade = str(_pick(row, "prioridade_decisao", default="sem classificação"))
    score = _fmt_num(_pick(row, "score_decisao", default=0), 1)
    fator = str(_pick(row, "fator_principal_risco", default="fator não informado")).lower()
    quadrante = str(_pick(row, "quadrante_decisao", default="quadrante não informado"))
    dim = str(_pick(row, "dimensao_critica", default="dimensão não informada"))
    return (
        f"{sujeito} aparece como {prioridade} (score {score}). "
        f"Motivo central: {fator}. O quadrante é '{quadrante}' e a dimensão predominante é {dim}. "
        "Use este resultado para orientar validação técnica e priorização, não como decisão automática."
    )


def _explica_criterio_curto():
    with st.expander("Como ler esta matriz de decisão", expanded=False):
        st.markdown(
            """
Esta tela não é um relatório extenso. Ela serve para responder rapidamente:

**1. O que priorizar?** pelo score de decisão.  
**2. Por que priorizar?** pelos fatores que puxaram o risco.  
**3. O que fazer primeiro?** pela ação inicial sugerida.  
**4. O que validar antes de investir?** pelas bases técnicas que precisam ser checadas.

O score combina **45% pressão futura**, **40% vazio assistencial atual** e **15% porte populacional projetado**.  
A prioridade é relativa ao mesmo ano/cenário: top 10% crítica, 10% a 25% alta, 25% a 50% moderada, demais monitoramento.
"""
        )


def _filtrar(df: pd.DataFrame):
    if df.empty:
        return df, None, None
    anos = sorted(pd.to_numeric(df.get("ano", pd.Series(dtype=int)), errors="coerce").dropna().astype(int).unique().tolist())
    cenarios = sorted(df.get("cenario", pd.Series(dtype=str)).dropna().astype(str).unique().tolist())
    if not anos:
        anos = [2041]
    if not cenarios:
        cenarios = ["provavel"]
    default_ano_idx = anos.index(2041) if 2041 in anos else len(anos) - 1
    default_cenario_idx = cenarios.index("provavel") if "provavel" in cenarios else 0
    c1, c2 = st.columns(2)
    ano = c1.selectbox("Ano de decisão", anos, index=default_ano_idx)
    cenario = c2.selectbox("Cenário", cenarios, index=default_cenario_idx)
    out = df.copy()
    if "ano" in out.columns:
        out = out[pd.to_numeric(out["ano"], errors="coerce") == int(ano)]
    if "cenario" in out.columns:
        out = out[out["cenario"].astype(str) == str(cenario)]
    if "score_decisao" in out.columns:
        out["score_decisao"] = pd.to_numeric(out["score_decisao"], errors="coerce")
        out = out.sort_values("score_decisao", ascending=False)
    return out, ano, cenario


def _cards_resumo(df: pd.DataFrame):
    if df.empty:
        return
    prioridade = df.get("prioridade_decisao", pd.Series(dtype=str)).astype(str)
    c1, c2, c3, c4 = st.columns(4)
    c1.metric("Críticos", int(prioridade.str.contains("Prioridade 1", na=False).sum()))
    c2.metric("Alta prioridade", int(prioridade.str.contains("Prioridade 2", na=False).sum()))
    c3.metric("Moderados", int(prioridade.str.contains("Prioridade 3", na=False).sum()))
    if "score_decisao" in df.columns and len(df) > 0:
        top = df.sort_values("score_decisao", ascending=False).iloc[0]
        c4.metric("Maior score", _fmt_num(top.get("score_decisao", 0), 1))
    else:
        c4.metric("Maior score", "-")


def _tabela_prioridades(df: pd.DataFrame, nivel: str):
    if df.empty:
        st.warning("A matriz de decisão ainda não tem dados para o filtro selecionado.")
        return

    cols_id = ["regiao_saude", "macrorregiao"] if nivel == "regional" else ["codigo_ibge", "municipio", "regiao_saude", "macrorregiao"]
    cols = cols_id + [
        "prioridade_decisao",
        "posicao_ranking",
        "score_decisao",
        "quadrante_decisao",
        "fator_principal_risco",
        "dimensao_critica",
        "tipo_decisao_recomendada",
        "dimensoes_disponiveis",
        "evidencia_1",
        "evidencia_2",
    ]
    cols = [c for c in cols if c in df.columns]
    st.dataframe(df.sort_values("score_decisao", ascending=False)[cols].head(25), use_container_width=True, hide_index=True)


def _lista_top_decisao(df: pd.DataFrame, nivel: str, limite: int = 8):
    if df.empty:
        return
    id_col = "regiao_saude" if nivel == "regional" else "municipio"
    if id_col not in df.columns:
        return
    st.markdown("#### Top prioridades com leitura executiva")
    top = df.sort_values("score_decisao", ascending=False).head(limite)
    for _, row in top.iterrows():
        territorio = str(row.get(id_col, "Território"))
        prioridade = str(row.get("prioridade_decisao", "Sem prioridade"))
        score = _fmt_num(row.get("score_decisao", 0), 1)
        tipo = str(_pick(row, "tipo_decisao_recomendada", default="Validar tecnicamente"))
        mensagem = _mensagem_executiva_dinamica(row, nivel)
        evid1 = str(_pick(row, "evidencia_1", default="Sem evidência de pressão futura."))
        evid2 = str(_pick(row, "evidencia_2", default="Sem evidência de vazio atual."))
        evid3 = str(_pick(row, "evidencia_3", default="Sem evidência de dimensão crítica."))
        with st.container(border=True):
            st.markdown(f"**{_badge_prioridade(prioridade)} — {territorio}**  ")
            st.caption(f"Score: {score} | Decisão sugerida: {tipo}")
            st.write(mensagem)
            st.markdown(f"- {evid1}\n- {evid2}\n- {evid3}")


def _detalhe_decisao(df: pd.DataFrame, nivel: str):
    if df.empty:
        return
    id_col = "regiao_saude" if nivel == "regional" else "municipio"
    if id_col not in df.columns:
        return
    opcoes = df.sort_values("score_decisao", ascending=False)[id_col].dropna().astype(str).unique().tolist()
    if not opcoes:
        return
    escolhido = st.selectbox("Selecionar território para entender a decisão", opcoes)
    row = df[df[id_col].astype(str) == escolhido].sort_values("score_decisao", ascending=False).iloc[0]

    st.markdown(f"### {_badge_prioridade(row.get('prioridade_decisao', ''))}: {escolhido}")
    c1, c2, c3, c4 = st.columns(4)
    c1.metric("Ranking", _fmt_int(row.get("posicao_ranking", 0)))
    c2.metric("Score", _fmt_num(row.get("score_decisao", 0), 1))
    c3.metric("Pressão futura", _fmt_num(row.get("pressao_norm", row.get("indice_pressao_assistencial", 0)), 1))
    c4.metric("Vazio atual", _fmt_num(row.get("vazio_norm", row.get("indice_vazio_atual", 0)), 1))

    st.markdown("#### Leitura executiva")
    st.info(_mensagem_executiva_dinamica(row, nivel))

    c1, c2 = st.columns(2)
    with c1:
        st.markdown("#### O que puxou o risco")
        st.write(f"**Fator principal:** {row.get('fator_principal_risco', 'Não informado')}")
        st.write(f"**Fator secundário:** {row.get('fator_secundario_risco', 'Não informado')}")
        st.write(f"**Dimensão crítica:** {row.get('dimensao_critica', 'Não definida')}")
        if 'dimensoes_disponiveis' in row.index:
            st.caption(f"Dimensões disponíveis: {row.get('dimensoes_disponiveis', 'Não informado')}")
        st.write(f"**Quadrante:** {row.get('quadrante_decisao', 'Não informado')}")
    with c2:
        st.markdown("#### Evidências resumidas")
        st.markdown(f"- {str(_pick(row, 'evidencia_1', default='Sem evidência 1.'))}")
        st.markdown(f"- {str(_pick(row, 'evidencia_2', default='Sem evidência 2.'))}")
        st.markdown(f"- {str(_pick(row, 'evidencia_3', default='Sem evidência 3.'))}")

    st.markdown("#### Causa provável")
    st.warning(str(_pick(row, "causa_provavel", "causa_principal", default="Sem causa provável registrada.")))

    st.markdown("#### Ação inicial sugerida")
    st.success(str(_pick(row, "acao_mitigacao_sugerida", default="Validar com a área técnica.")))

    st.markdown("#### Validar antes de decidir")
    st.error(str(_pick(row, "validar_antes_de_decidir", "validacao_tecnica_necessaria", default="Validar bases e metodologia com a área técnica.")))

    with st.expander("Critério usado neste caso"):
        st.write(str(_pick(row, "criterio_ranking", default="Critério não informado.")))
        campos = [
            "risco_epidemiologico_atual",
            "vazio_estrutural_atual",
            "vazio_operacional_atual",
            "dimensao_critica_original",
            "dimensao_critica_calculada",
            "dimensoes_disponiveis",
            "epidemiologico_norm",
            "estrutural_norm",
            "operacional_norm",
            "indice_pressao_assistencial",
            "indice_vazio_atual",
            "populacao_projetada",
        ]
        dados = {c: row.get(c) for c in campos if c in row.index}
        st.json(dados)


def _grafico_quadrante(df: pd.DataFrame, nivel: str):
    if df.empty or "pressao_norm" not in df.columns or "vazio_norm" not in df.columns:
        st.warning("Sem colunas normalizadas suficientes para o quadrante.")
        return
    hover_cols = [
        c
        for c in [
            "regiao_saude",
            "municipio",
            "macrorregiao",
            "prioridade_decisao",
            "fator_principal_risco",
            "dimensao_critica",
            "tipo_decisao_recomendada",
        ]
        if c in df.columns
    ]
    label = "regiao_saude" if nivel == "regional" else "municipio"
    fig = px.scatter(
        df,
        x="pressao_norm",
        y="vazio_norm",
        size="populacao_projetada" if "populacao_projetada" in df.columns else None,
        color="prioridade_decisao" if "prioridade_decisao" in df.columns else None,
        hover_data=hover_cols,
        text=label if label in df.columns and len(df) <= 20 else None,
        title="Quadrante decisório — pressão futura x vazio atual",
        labels={"pressao_norm": "Pressão futura", "vazio_norm": "Vazio atual"},
    )
    fig.add_vline(x=60, line_dash="dash")
    fig.add_hline(y=60, line_dash="dash")
    fig.update_layout(height=620, margin=dict(l=10, r=10, t=60, b=10))
    st.plotly_chart(fig, use_container_width=True)
    st.caption("O quadrante superior direito exige maior atenção: combina pressão futura elevada e vazio assistencial atual elevado.")


def _alertas(alertas: pd.DataFrame):
    if alertas.empty:
        st.warning("Nenhum alerta de decisão gerado.")
        return
    cols = [
        c
        for c in [
            "nivel",
            "ano",
            "cenario",
            "territorio",
            "regiao_saude",
            "macrorregiao",
            "prioridade_decisao",
            "score_decisao",
            "dimensao_critica",
            "fator_principal_risco",
            "alerta",
            "encaminhamento",
            "validar_antes_de_decidir",
        ]
        if c in alertas.columns
    ]
    st.dataframe(alertas[cols].head(200), use_container_width=True, hide_index=True)


def render(bases: dict | None = None):
    cabecalho(
        "Decisão e Priorização do Plano Diretor",
        "Mostra o que priorizar, por que priorizar, qual causa provável, que ação inicial discutir e o que validar antes de decidir.",
    )

    regional = _csv("matriz_decisao_plano_diretor_regional.csv")
    municipal = _csv("matriz_decisao_plano_diretor_municipal.csv")
    alertas = _csv("alertas_decisao_plano_diretor.csv")
    validacao = _csv("validacao_matriz_decisao_plano_diretor.csv")

    if regional.empty and municipal.empty:
        st.warning("A matriz de decisão ainda não foi gerada. Rode o pipeline R após aplicar o patch v38.")
        return

    st.info(
        "Esta tela foi reorganizada para utilidade: menos tabela solta, mais explicação do ranking, causa provável, ação de mitigação e validação técnica."
    )

    col1, col2, col3, col4 = st.columns(4)
    col1.metric("Regiões na matriz", _valor_validacao(validacao, "regioes_na_matriz", len(regional["regiao_saude"].unique()) if not regional.empty and "regiao_saude" in regional.columns else 0))
    col2.metric("Municípios na matriz", _valor_validacao(validacao, "municipios_na_matriz", len(municipal["codigo_ibge"].unique()) if not municipal.empty and "codigo_ibge" in municipal.columns else 0))
    col3.metric("Alertas de decisão", _valor_validacao(validacao, "alertas_decisao_gerados", len(alertas)))
    col4.metric("Status", _valor_validacao(validacao, "status", "OK"))

    _explica_criterio_curto()

    nivel = st.radio("Nível de análise", ["Regional", "Municipal"], horizontal=True)
    df_base = regional if nivel == "Regional" else municipal
    df, ano, cenario = _filtrar(df_base)
    nivel_lower = "regional" if nivel == "Regional" else "municipal"

    tabs = st.tabs(["Painel de decisão", "Raio-X do território", "Quadrante", "Alertas", "Base técnica"])

    with tabs[0]:
        titulo_secao("Prioridades úteis para decisão")
        _cards_resumo(df)
        _lista_top_decisao(df, nivel_lower)
        with st.expander("Ver tabela resumida do ranking"):
            _tabela_prioridades(df, nivel_lower)

    with tabs[1]:
        titulo_secao("Por que entrou e o que fazer")
        _detalhe_decisao(df, nivel_lower)

    with tabs[2]:
        titulo_secao("Pressão futura x vazio atual")
        _grafico_quadrante(df, nivel_lower)

    with tabs[3]:
        titulo_secao("Alertas executivos")
        _alertas(alertas)

    with tabs[4]:
        titulo_secao("Base técnica da matriz")
        if df.empty:
            st.warning("Sem dados para o filtro selecionado.")
        else:
            st.dataframe(df.sort_values("score_decisao", ascending=False), use_container_width=True, hide_index=True)
        with st.expander("Validação da matriz"):
            st.dataframe(validacao, use_container_width=True, hide_index=True)
