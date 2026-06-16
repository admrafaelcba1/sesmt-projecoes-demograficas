import pandas as pd
import plotly.express as px
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from ui.cards import card, alerta
from services.indicadores import base_ano_cenario, resumo_hibrido, fmt_numero, fmt_pct
from services.validacoes import exigir_base


def _col_prioridade(df: pd.DataFrame) -> str:
    return "prioridade_estrategica" if "prioridade_estrategica" in df.columns else "classificacao_pressao"


def render(bases: dict):
    cabecalho(
        "Visão Geral Executiva",
        "Síntese das projeções demográficas, envelhecimento, cenários municipais e pressão assistencial potencial para o Plano Diretor.",
    )

    pressao = bases.get("pressao_municipal", pd.DataFrame())
    proj_mt = bases.get("projecao_mt", pd.DataFrame())

    if not exigir_base(pressao, "pressao_assistencial_municipal_2026_2041.csv"):
        st.info("Depois de rodar o pipeline R, esta tela exibirá cards, rankings e alertas executivos.")
        return

    cenario = st.selectbox("Cenário", ["provavel", "conservador", "acelerado"], index=0)
    ano = st.selectbox("Ano de referência", [2026, 2028, 2030, 2035, 2041], index=4)

    r = resumo_hibrido(bases, ano=ano, cenario=cenario)

    if not proj_mt.empty:
        st.success(
            f"População estadual, envelhecimento e crescimento usando projeções oficiais do IBGE/UF para Mato Grosso. Ano selecionado: {ano}."
        )

    if r.get("base_municipal_simulada") or r.get("municipios_na_base", 0) < 142:
        st.warning(
            "A base municipal ainda não está totalmente carregada/validada. Resultados municipais devem ser lidos como demonstrativos."
        )
    else:
        st.info(
            "Base municipal completa carregada: rankings e cenários usam 142 municípios. A camada assistencial é prospectiva e demográfica; não é diagnóstico de capacidade instalada real."
        )

    cols = st.columns(4)
    with cols[0]:
        card(f"População MT projetada {ano}", r["populacao"], r.get("fonte_populacao", "IBGE/UF"))
    with cols[1]:
        card("Crescimento MT", fmt_pct(r["crescimento"]), "Em relação a 2026")
    with cols[2]:
        card(f"População 60+ {ano}", r.get("pop_60mais", 0), "IBGE/UF — envelhecimento")
    with cols[3]:
        card(f"População 80+ {ano}", r.get("pop_80mais", 0), "IBGE/UF — longevidade")

    cols = st.columns(4)
    with cols[0]:
        card("Municípios na base", r.get("municipios_na_base", 0), "Base de planejamento")
    with cols[1]:
        card("Municípios prioridade 1", r.get("prioridade1", 0), "Prioridade crítica")
    with cols[2]:
        card("Municípios prioridade 2", r.get("prioridade2", 0), "Alta prioridade")
    with cols[3]:
        card("Região mais pressionada", r["regiao_critica"], "Maior pontuação regional")

    cols = st.columns(4)
    with cols[0]:
        card("Necessidade APS estimada", r["deficit_equipes"], f"Pressão potencial — {ano}")
    with cols[1]:
        card("Pressão potencial sobre leitos", r["deficit_leitos"], "Modelagem demográfica")
    with cols[2]:
        card("Pressão potencial sobre UTI", r["deficit_uti"], "Modelagem demográfica")
    with cols[3]:
        card("Alertas críticos/altos", r.get("alertas_criticos", 0) + r.get("alertas_altos", 0), f"Total geral: {r['alertas']}")

    st.caption(
        "Nota de apresentação: indicadores assistenciais são estimativas prospectivas de pressão futura. A validação final de investimentos deve cruzar CNES, rede hospitalar, regulação, produção e bases SES/MT em sistemas específicos."
    )

    if r.get("soma_municipal", 0) and r.get("soma_municipal", 0) != r.get("populacao", 0):
        st.caption(
            f"Nota técnica: a soma municipal para {ano} é {fmt_numero(r.get('soma_municipal'))}. "
            f"O total estadual oficial exibido nos cards é {fmt_numero(r.get('populacao'))}."
        )

    titulo_secao("Alertas executivos prioritários")
    alertas_df = bases.get("alertas", pd.DataFrame())
    if not alertas_df.empty:
        ordem = "peso_nivel" if "peso_nivel" in alertas_df.columns else "indice"
        amostra = alertas_df.sort_values(ordem, ascending=False).head(5)
        for _, row in amostra.iterrows():
            nivel_css = "critical" if row.get("nivel") == "Crítico" else "high"
            alerta(
                f"<b>{row.get('nivel')} — {row.get('tipo_alerta')}</b> — {row.get('mensagem')} "
                f"<br><span class='small-muted'>{row.get('recomendacao')}</span>",
                nivel_css,
            )
    else:
        st.info("Nenhum alerta foi carregado ainda.")

    dados = base_ano_cenario(pressao, ano, cenario)
    reg = base_ano_cenario(bases.get("pressao_regional", pd.DataFrame()), ano, cenario)

    c1, c2 = st.columns([1.2, 1])
    with c1:
        titulo_secao("Ranking municipal — prioridade estratégica")
        if not dados.empty and "pontuacao_prioridade" in dados.columns:
            cor = _col_prioridade(dados)
            fig = px.bar(
                dados.sort_values("pontuacao_prioridade", ascending=True).tail(20),
                x="pontuacao_prioridade",
                y="municipio",
                color=cor,
                orientation="h",
                text="pontuacao_prioridade",
                labels={"pontuacao_prioridade": "Pontuação de prioridade", "municipio": "Município"},
            )
            fig.update_layout(height=650, legend_title_text="Prioridade")
            st.plotly_chart(fig, use_container_width=True)
        else:
            st.info("Ranking municipal ainda não disponível.")

    with c2:
        titulo_secao("Leitura regional")
        if not reg.empty:
            y = "pontuacao_prioridade" if "pontuacao_prioridade" in reg.columns else "indice_pressao_assistencial"
            cor = _col_prioridade(reg)
            fig = px.scatter(
                reg,
                x="populacao_projetada",
                y=y,
                size="deficit_leitos" if "deficit_leitos" in reg.columns else None,
                color=cor,
                hover_name="regiao_saude",
                labels={"populacao_projetada": "População projetada", y: "Prioridade/pressão"},
            )
            fig.update_layout(height=430)
            st.plotly_chart(fig, use_container_width=True)
            cols_reg = ["regiao_saude", "populacao_projetada", y, cor, "deficit_leitos", "deficit_uti"]
            st.dataframe(
                reg[[c for c in cols_reg if c in reg.columns]].sort_values(y, ascending=False),
                use_container_width=True,
                hide_index=True,
            )
        else:
            st.info("Base regional ainda não disponível.")
