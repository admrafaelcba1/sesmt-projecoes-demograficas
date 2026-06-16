import pandas as pd
import streamlit as st
from ui.layout import cabecalho, titulo_secao
from services.indicadores import base_ano_cenario, lista_cenarios, recomendacoes_por_linha, fmt_numero, fmt_pct
from services.validacoes import exigir_base


ANOS_CHAVE = [2026, 2028, 2030, 2035, 2041]


def _as_float(valor, default=0.0):
    try:
        if pd.isna(valor):
            return default
        return float(valor)
    except Exception:
        return default


def _as_int(valor, default=0):
    try:
        if pd.isna(valor):
            return default
        return int(round(float(valor)))
    except Exception:
        return default


def _fmt_decimal(valor, casas=1):
    try:
        if pd.isna(valor):
            return "-"
        return f"{float(valor):,.{casas}f}".replace(",", "X").replace(".", ",").replace("X", ".")
    except Exception:
        return str(valor)


def _fmt_tx(valor, casas=1):
    return f"{_fmt_decimal(valor, casas)}%"


def _texto(valor, padrao="Não informado"):
    if valor is None:
        return padrao
    try:
        if pd.isna(valor):
            return padrao
    except Exception:
        pass
    s = str(valor).strip()
    return s if s else padrao


def _colunas_existentes(df: pd.DataFrame, colunas: list[str]) -> list[str]:
    return [c for c in colunas if c in df.columns]


def _linha_ano(df: pd.DataFrame, ano: int) -> pd.Series:
    if df is None or df.empty or "ano" not in df.columns:
        return pd.Series(dtype=object)
    base = df.copy()
    base["ano"] = pd.to_numeric(base["ano"], errors="coerce")
    base = base[base["ano"] == int(ano)]
    if base.empty:
        return pd.Series(dtype=object)
    return base.iloc[0]


def _linha_longevidade(bases: dict, ano: int, sexo="Ambos") -> pd.Series:
    df = bases.get("indicadores_longevidade_mt", pd.DataFrame())
    if df is None or df.empty or "ano" not in df.columns:
        return pd.Series(dtype=object)
    base = df.copy()
    base["ano"] = pd.to_numeric(base["ano"], errors="coerce")
    if "sexo" in base.columns:
        filtro = base[(base["ano"] == int(ano)) & (base["sexo"].astype(str) == sexo)]
        if filtro.empty:
            filtro = base[base["ano"] == int(ano)]
    else:
        filtro = base[base["ano"] == int(ano)]
    if filtro.empty:
        return pd.Series(dtype=object)
    return filtro.iloc[0]


def _linha_indicadores_demo(bases: dict, ano: int) -> pd.Series:
    return _linha_ano(bases.get("indicadores_demograficos_mt", pd.DataFrame()), ano)


def _linha_grupos(bases: dict, ano: int) -> pd.Series:
    return _linha_ano(bases.get("grupos_etarios_mt", pd.DataFrame()), ano)


def _linha_proj_mt(bases: dict, ano: int) -> pd.Series:
    return _linha_ano(bases.get("projecao_mt", pd.DataFrame()), ano)


def _fonte_ibge(bases: dict, ano: int) -> str:
    fontes = []
    for linha in [_linha_proj_mt(bases, ano), _linha_grupos(bases, ano), _linha_indicadores_demo(bases, ano), _linha_longevidade(bases, ano)]:
        fonte = _texto(linha.get("fonte", ""), "") if not linha.empty else ""
        if fonte and fonte not in fontes:
            fontes.append(fonte)
    if fontes:
        return "; ".join(fontes)
    return "Bases IBGE tratadas pelo pipeline R em data/processed/."


def _metricas_estaduais(bases: dict, ano: int) -> dict:
    proj = _linha_proj_mt(bases, ano)
    grupos = _linha_grupos(bases, ano)
    demo = _linha_indicadores_demo(bases, ano)
    long = _linha_longevidade(bases, ano)

    return {
        "pop_total": _as_int(proj.get("populacao_total", grupos.get("populacao_total", 0))),
        "pop_60": _as_int(proj.get("pop_60mais", grupos.get("pop_60mais", 0))),
        "pop_80": _as_int(proj.get("pop_80mais", grupos.get("pop_80mais", 0))),
        "perc_60": _as_float(grupos.get("perc_60mais", 0)),
        "perc_80": _as_float(grupos.get("perc_80mais", 0)),
        "indice_envelhecimento": _as_float(demo.get("indice_envelhecimento_60", grupos.get("indice_envelhecimento_60", 0))),
        "idade_mediana": _as_float(demo.get("idade_mediana", 0)),
        "fecundidade": _as_float(demo.get("taxa_fecundidade_total", 0)),
        "mortalidade_infantil": _as_float(demo.get("taxa_mortalidade_infantil", 0)),
        "esperanca_vida": _as_float(demo.get("esperanca_vida_nascer", long.get("e0", 0))),
        "esperanca_vida_60": _as_float(demo.get("esperanca_vida_60", long.get("e60", 0))),
        "esperanca_vida_80": _as_float(long.get("e80", 0)),
        "sobrevivencia_60_80": _as_float(long.get("prob_sobrevivencia_60_80", 0)),
        "sobrevivencia_60_90": _as_float(long.get("prob_sobrevivencia_60_90", 0)),
        "taxa_crescimento": _as_float(demo.get("taxa_crescimento_total", 0)),
        "taxa_natalidade": _as_float(demo.get("taxa_bruta_natalidade", 0)),
        "taxa_mortalidade": _as_float(demo.get("taxa_bruta_mortalidade", 0)),
        "fonte": _fonte_ibge(bases, ano),
    }


def _bloco_demografico_estadual(bases: dict, ano: int) -> str:
    m = _metricas_estaduais(bases, ano)
    return f"""
### Leitura demográfica estadual — Mato Grosso

Para o ano de **{ano}**, a projeção oficial estadual indica população de **{fmt_numero(m['pop_total'])} habitantes** em Mato Grosso. A população de **60 anos ou mais** é estimada em **{fmt_numero(m['pop_60'])} pessoas** e a população de **80 anos ou mais** em **{fmt_numero(m['pop_80'])} pessoas**, sinalizando aumento da pressão sobre atenção à pessoa idosa, doenças crônicas, reabilitação, atenção domiciliar, cuidados prolongados e cuidados paliativos.

Os indicadores demográficos reforçam a mudança estrutural: idade mediana de **{_fmt_decimal(m['idade_mediana'], 1)} anos**, índice de envelhecimento de **{_fmt_decimal(m['indice_envelhecimento'], 1)}**, taxa de fecundidade total de **{_fmt_decimal(m['fecundidade'], 2)} filhos por mulher** e esperança de vida ao nascer de **{_fmt_decimal(m['esperanca_vida'], 1)} anos**. A esperança de vida adicional aos 60 anos é de **{_fmt_decimal(m['esperanca_vida_60'], 1)} anos** e, aos 80 anos, de **{_fmt_decimal(m['esperanca_vida_80'], 1)} anos**, compondo uma agenda de longevidade relevante para o Plano Diretor da Rede de Atenção à Saúde.
"""


def _cards_demograficos(bases: dict, ano: int):
    m = _metricas_estaduais(bases, ano)
    c1, c2, c3, c4 = st.columns(4)
    c1.metric(f"MT {ano}", fmt_numero(m["pop_total"]), "população total")
    c2.metric("60+", fmt_numero(m["pop_60"]), f"{_fmt_tx(m['perc_60'])} da população")
    c3.metric("80+", fmt_numero(m["pop_80"]), f"{_fmt_tx(m['perc_80'])} da população")
    c4.metric("Idade mediana", _fmt_decimal(m["idade_mediana"], 1), "anos")

    c5, c6, c7, c8 = st.columns(4)
    c5.metric("Fecundidade", _fmt_decimal(m["fecundidade"], 2), "filhos por mulher")
    c6.metric("Esperança de vida", _fmt_decimal(m["esperanca_vida"], 1), "anos ao nascer")
    c7.metric("Esperança aos 60", _fmt_decimal(m["esperanca_vida_60"], 1), "anos adicionais")
    c8.metric("Sobrevida 60→80", _fmt_tx(m["sobrevivencia_60_80"]), "Tabela 5")


def _quadro_assistencial_linha(linha: pd.Series) -> str:
    return f"""
### Pressão assistencial estimada

A régua executiva do sistema classifica o território como **{_texto(linha.get('prioridade_estrategica', linha.get('classificacao_pressao', 'Sem classificação')))}**, com pontuação de prioridade **{fmt_numero(linha.get('pontuacao_prioridade', linha.get('indice_pressao_assistencial', 0)), 1)}**. O índice sintético de pressão assistencial futura é **{fmt_numero(linha.get('indice_pressao_assistencial', 0), 1)}**, classificado como **{_texto(linha.get('classificacao_pressao', 'Sem classificação'))}**.

Na Atenção Primária, a necessidade estimada é de **{fmt_numero(linha.get('deficit_equipes_aps', 0))} equipes adicionais** e **{fmt_numero(linha.get('necessidade_novas_ubs', 0))} novas UBS ou pontos de atenção equivalentes**. Na média e alta complexidade, o modelo aponta demanda estimada de **{fmt_numero(linha.get('demanda_leitos', linha.get('deficit_leitos', 0)))} leitos**, **{fmt_numero(linha.get('demanda_uti', linha.get('deficit_uti', 0)))} leitos de UTI**, **{fmt_numero(linha.get('demanda_exames_ano', 0))} exames estratégicos/ano** e **{fmt_numero(linha.get('demanda_consultas_especializadas_ano', 0))} consultas especializadas/ano**.
"""


def _texto_municipio(bases: dict, linha: pd.Series, ano: int, cenario: str) -> str:
    recs = recomendacoes_por_linha(linha)
    corpo = f"""
## Relatório Executivo — {linha['municipio']}

**Cenário analisado:** {cenario}  
**Ano de referência:** {ano}  
**Região de saúde:** {_texto(linha.get('regiao_saude'))}  
**Macrorregião:** {_texto(linha.get('macrorregiao'))}

### Perfil de crescimento municipal

O município de **{linha['municipio']}** apresenta população projetada de **{fmt_numero(linha.get('populacao_projetada', 0))} habitantes** em {ano}. Em relação a 2026, o crescimento estimado é de **{fmt_pct(linha.get('crescimento_pct_2026', 0))}**, classificado como **{_texto(linha.get('classificacao_crescimento'))}**.

A população idosa municipal projetada é de **{fmt_numero(linha.get('pop_60mais', 0))} pessoas com 60 anos ou mais** e **{fmt_numero(linha.get('pop_80mais', 0))} pessoas com 80 anos ou mais**. Essa mudança tende a ampliar a pressão sobre acompanhamento longitudinal, doenças crônicas, reabilitação, cuidado farmacoterapêutico, transporte sanitário, retaguarda hospitalar e atenção domiciliar.

{_quadro_assistencial_linha(linha)}

{_bloco_demografico_estadual(bases, ano)}

### Recomendações estratégicas
"""
    for rec in recs:
        corpo += f"\n- {rec}."
    corpo += f"""

### Observações metodológicas

A população estadual e os indicadores de envelhecimento, fecundidade, mortalidade e longevidade utilizam as Projeções da População do IBGE — Revisão 2024, com integração das Tabelas 1, 3, 4 e 5. A projeção municipal é uma **estimativa analítica para planejamento**, calibrada com o total estadual oficial. A capacidade instalada ainda deve ser substituída/validada com CNES, rede hospitalar, HPP, SIH/SIA, regulação e bases internas da SES/MT.

**Fontes demográficas carregadas:** {_fonte_ibge(bases, ano)}
"""
    return corpo


def _texto_regiao(bases: dict, linha: pd.Series, ano: int, cenario: str) -> str:
    corpo = f"""
## Relatório Executivo — Região de Saúde {_texto(linha.get('regiao_saude'))}

**Cenário analisado:** {cenario}  
**Ano de referência:** {ano}  
**Macrorregião:** {_texto(linha.get('macrorregiao'))}

### Perfil regional

A região de saúde **{_texto(linha.get('regiao_saude'))}** apresenta população projetada de **{fmt_numero(linha.get('populacao_projetada', 0))} habitantes** em {ano}, distribuída em **{fmt_numero(linha.get('municipios', 0))} municípios** na base analisada.

A população regional estimada de **60 anos ou mais** é de **{fmt_numero(linha.get('pop_60mais', 0))} pessoas** e a população de **80 anos ou mais** é de **{fmt_numero(linha.get('pop_80mais', 0))} pessoas**, o que pressiona a organização regional da linha de cuidado da pessoa idosa, reabilitação, cardiologia, neurologia/AVC, nefrologia, oncologia, atenção domiciliar e cuidados prolongados.

{_quadro_assistencial_linha(linha)}

{_bloco_demografico_estadual(bases, ano)}

### Encaminhamentos sugeridos

- Avaliar a suficiência da rede regional frente ao crescimento populacional, envelhecimento e longevidade.
- Cruzar a projeção com a base hospitalar real, HPP, CNES, produção SIH/SIA e regulação.
- Definir prioridade regional para APS, retaguarda hospitalar, exames, especialidades e transporte sanitário.
- Priorizar pactuação regional para serviços de maior dependência de polo.
- Validar os resultados com a área técnica, rede hospitalar, planejamento regional e, se possível, apoio estatístico/demográfico.

### Observações metodológicas

Os indicadores demográficos estaduais utilizam as Projeções da População do IBGE — Revisão 2024, com integração das Tabelas 1, 3, 4 e 5. A leitura regional decorre da agregação municipal analítica e deve ser validada com as bases reais de capacidade instalada e produção assistencial.

**Fontes demográficas carregadas:** {_fonte_ibge(bases, ano)}
"""
    return corpo


def _texto_estadual(bases: dict, ano: int, cenario: str) -> str:
    pressao = base_ano_cenario(bases.get("pressao_municipal"), ano, cenario)
    reg = base_ano_cenario(bases.get("pressao_regional"), ano, cenario)
    m = _metricas_estaduais(bases, ano)

    municipios = int(pressao["municipio"].nunique()) if pressao is not None and not pressao.empty and "municipio" in pressao.columns else 0
    pri1 = int((pressao.get("prioridade_estrategica", pd.Series(dtype=str)).astype(str) == "Prioridade 1 — Crítica").sum()) if not pressao.empty else 0
    pri2 = int((pressao.get("prioridade_estrategica", pd.Series(dtype=str)).astype(str) == "Prioridade 2 — Alta").sum()) if not pressao.empty else 0
    deficit_aps = _as_int(pressao.get("deficit_equipes_aps", pd.Series(dtype=float)).sum()) if not pressao.empty else 0
    deficit_leitos = _as_int(pressao.get("deficit_leitos", pd.Series(dtype=float)).sum()) if not pressao.empty else 0
    deficit_uti = _as_int(pressao.get("deficit_uti", pd.Series(dtype=float)).sum()) if not pressao.empty else 0
    reg_top = "Não informado"
    if not reg.empty:
        col = "pontuacao_prioridade" if "pontuacao_prioridade" in reg.columns else "indice_pressao_assistencial"
        if col in reg.columns:
            reg_top = str(reg.sort_values(col, ascending=False).iloc[0].get("regiao_saude", "Não informado"))

    corpo = f"""
## Relatório Executivo — Mato Grosso

**Cenário analisado:** {cenario}  
**Ano de referência:** {ano}

{_bloco_demografico_estadual(bases, ano)}

### Síntese de pressão assistencial

A base municipal consolidada contém **{fmt_numero(municipios)} municípios**. No cenário analisado, o sistema identifica **{fmt_numero(pri1)} municípios em Prioridade 1 — Crítica** e **{fmt_numero(pri2)} municípios em Prioridade 2 — Alta**. A região com maior pontuação regional de pressão assistencial é **{reg_top}**.

O modelo estima déficit agregado de **{fmt_numero(deficit_aps)} equipes APS**, **{fmt_numero(deficit_leitos)} leitos** e **{fmt_numero(deficit_uti)} leitos de UTI** até {ano}, considerando parâmetros analíticos de capacidade instalada ainda pendentes de substituição por bases reais.

### Implicações para o Plano Diretor

- A projeção populacional aponta expansão relevante da demanda assistencial até 2041.
- O crescimento da população 60+ e 80+ reforça a necessidade de redesenhar linhas de cuidado para pessoa idosa, crônicos, reabilitação, atenção domiciliar e cuidados prolongados.
- A redução da fecundidade e o aumento da idade mediana indicam transição demográfica progressiva, com mudança do perfil de demanda da rede.
- A longevidade estimada pela Tabela 5 reforça a necessidade de planejamento de serviços de média e alta complexidade sensíveis ao envelhecimento.
- A priorização municipal deve ser cruzada com CNES, leitos, UTI, HPP, produção hospitalar, regulação e acessibilidade territorial antes da tomada de decisão final.

### Dados demográficos-chave

- População total projetada: **{fmt_numero(m['pop_total'])}**.
- População 60+: **{fmt_numero(m['pop_60'])}**.
- População 80+: **{fmt_numero(m['pop_80'])}**.
- Idade mediana: **{_fmt_decimal(m['idade_mediana'], 1)} anos**.
- Fecundidade total: **{_fmt_decimal(m['fecundidade'], 2)} filhos por mulher**.
- Esperança de vida ao nascer: **{_fmt_decimal(m['esperanca_vida'], 1)} anos**.
- Esperança de vida aos 60: **{_fmt_decimal(m['esperanca_vida_60'], 1)} anos adicionais**.
- Sobrevivência estimada dos 60 aos 80 anos: **{_fmt_tx(m['sobrevivencia_60_80'])}**.

### Observações metodológicas

O bloco demográfico estadual utiliza as Projeções da População do IBGE — Revisão 2024, com Tabelas 1, 3, 4 e 5. As estimativas municipais são analíticas, calibradas com o total estadual oficial. A capacidade instalada segue como modelagem provisória até incorporação das bases reais da rede.

**Fontes demográficas carregadas:** {_fonte_ibge(bases, ano)}
"""
    return corpo


def _tabela_prioridades(df: pd.DataFrame):
    if df is None or df.empty:
        return
    colunas = _colunas_existentes(
        df,
        [
            "municipio", "regiao_saude", "macrorregiao", "populacao_projetada", "pop_60mais", "pop_80mais",
            "prioridade_estrategica", "pontuacao_prioridade", "indice_pressao_assistencial",
            "deficit_equipes_aps", "deficit_leitos", "deficit_uti"
        ],
    )
    if not colunas:
        return
    ordenar = "pontuacao_prioridade" if "pontuacao_prioridade" in df.columns else "indice_pressao_assistencial"
    tabela = df.sort_values(ordenar, ascending=False)[colunas].head(15)
    st.dataframe(tabela, use_container_width=True, hide_index=True)


def render(bases: dict):
    cabecalho(
        "Relatório Executivo Demográfico-Assistencial",
        "Síntese automática com população, envelhecimento, fecundidade, longevidade, pressão assistencial e recomendações para o Plano Diretor.",
    )

    df = bases.get("pressao_municipal", pd.DataFrame())
    reg = bases.get("pressao_regional", pd.DataFrame())
    if not exigir_base(df, "pressao_assistencial_municipal_2026_2041.csv"):
        return

    tipo = st.radio("Relatório por", ["Panorama Estadual", "Município", "Região de Saúde"], horizontal=True)
    cenarios = lista_cenarios(df)
    cenario = st.selectbox("Cenário", cenarios, index=cenarios.index("provavel") if "provavel" in cenarios else 0)
    anos_base = sorted(pd.to_numeric(df.get("ano", pd.Series(ANOS_CHAVE)), errors="coerce").dropna().astype(int).unique().tolist())
    anos = [a for a in ANOS_CHAVE if a in anos_base] or anos_base or ANOS_CHAVE
    ano = st.selectbox("Ano", anos, index=anos.index(2041) if 2041 in anos else len(anos) - 1)

    _cards_demograficos(bases, ano)

    base = base_ano_cenario(df, ano, cenario)
    reg_base = base_ano_cenario(reg, ano, cenario)

    if tipo == "Município":
        alvo = st.selectbox("Selecionar município", sorted(base["municipio"].dropna().astype(str).unique()))
        linha = base[base["municipio"].astype(str) == alvo].iloc[0]
        corpo = _texto_municipio(bases, linha, ano, cenario)
        nome_arquivo = f"relatorio_municipio_{alvo.lower().replace(' ', '_')}_{ano}.md"

    elif tipo == "Região de Saúde":
        if not exigir_base(reg_base, "pressao_assistencial_regional_2026_2041.csv"):
            return
        alvo = st.selectbox("Selecionar região", sorted(reg_base["regiao_saude"].dropna().astype(str).unique()))
        linha = reg_base[reg_base["regiao_saude"].astype(str) == alvo].iloc[0]
        corpo = _texto_regiao(bases, linha, ano, cenario)
        nome_arquivo = f"relatorio_regiao_{alvo.lower().replace(' ', '_')}_{ano}.md"

    else:
        corpo = _texto_estadual(bases, ano, cenario)
        nome_arquivo = f"relatorio_estadual_mt_{ano}.md"

    titulo_secao("Texto executivo gerado")
    st.markdown(corpo)

    titulo_secao("Municípios prioritários no cenário selecionado")
    _tabela_prioridades(base)

    st.download_button(
        "Baixar texto em Markdown",
        data=corpo.encode("utf-8"),
        file_name=nome_arquivo,
        mime="text/markdown",
    )

    with st.expander("Fontes e cautelas metodológicas"):
        st.markdown(
            """
- A projeção estadual de Mato Grosso usa as Projeções da População do IBGE — Revisão 2024.
- A Tabela 1 alimenta população total e estrutura por idade simples.
- A Tabela 3 reforça a leitura por ciclos de vida.
- A Tabela 4 adiciona indicadores demográficos como fecundidade, mortalidade, esperança de vida e idade mediana.
- A Tabela 5 adiciona longevidade, sobrevida e tábuas de mortalidade.
- A projeção municipal é analítica e calibrada com a projeção estadual oficial.
- A capacidade instalada ainda deve ser substituída por CNES, rede hospitalar, HPP, SIH/SIA, regulação e bases SES/MT.
"""
        )
