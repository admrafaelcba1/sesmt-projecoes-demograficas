import pandas as pd


def fmt_numero(valor, casas: int = 0) -> str:
    try:
        if pd.isna(valor):
            return "-"
        if casas == 0:
            return f"{float(valor):,.0f}".replace(",", ".")
        return f"{float(valor):,.{casas}f}".replace(",", "X").replace(".", ",").replace("X", ".")
    except Exception:
        return str(valor)


def fmt_pct(valor, casas: int = 1) -> str:
    return f"{fmt_numero(valor, casas)}%"


def base_ano_cenario(df: pd.DataFrame, ano: int = 2041, cenario: str = "provavel") -> pd.DataFrame:
    if df is None or df.empty:
        return pd.DataFrame()
    dados = df.copy()
    if "ano" in dados.columns:
        dados = dados[dados["ano"].astype(int) == int(ano)]
    if "cenario" in dados.columns:
        dados = dados[dados["cenario"].astype(str).str.lower() == str(cenario).lower()]
    return dados


def lista_cenarios(df: pd.DataFrame) -> list[str]:
    if df is None or df.empty or "cenario" not in df.columns:
        return ["provavel"]
    return sorted(df["cenario"].dropna().astype(str).unique().tolist())


def lista_anos(df: pd.DataFrame) -> list[int]:
    if df is None or df.empty or "ano" not in df.columns:
        return [2026, 2030, 2035, 2041]
    return sorted(df["ano"].dropna().astype(int).unique().tolist())


def _valor_mt_oficial(projecao_mt: pd.DataFrame, ano: int, coluna: str, default=0):
    if projecao_mt is None or projecao_mt.empty or coluna not in projecao_mt.columns:
        return default
    dados = projecao_mt.copy()
    if "ano" in dados.columns:
        dados = dados[dados["ano"].astype(int) == int(ano)]
    if dados.empty:
        return default
    try:
        return float(dados.iloc[0][coluna])
    except Exception:
        return default


def _crescimento_mt_oficial(projecao_mt: pd.DataFrame, ano: int, ano_base: int = 2026) -> float:
    if projecao_mt is None or projecao_mt.empty or "populacao_total" not in projecao_mt.columns:
        return 0.0
    pop_base = _valor_mt_oficial(projecao_mt, ano_base, "populacao_total", default=0)
    pop_ano = _valor_mt_oficial(projecao_mt, ano, "populacao_total", default=0)
    if pop_base <= 0:
        return 0.0
    return ((pop_ano / pop_base) - 1) * 100


def base_municipal_eh_simulada(bases: dict) -> bool:
    """Identifica se a série municipal ainda é demonstrativa/simulada."""
    serie = bases.get("serie_municipal", pd.DataFrame())
    if serie is None or serie.empty:
        return True

    for coluna in ["dado_simulado", "simulado"]:
        if coluna in serie.columns:
            valores = serie[coluna].astype(str).str.upper().str.strip()
            if valores.isin(["TRUE", "VERDADEIRO", "1", "SIM"]).any():
                return True

    if "fonte" in serie.columns:
        texto = " ".join(serie["fonte"].dropna().astype(str).unique()).lower()
        if "simulad" in texto or "demonstra" in texto:
            return True

    return False


def _contar_prioridade(df: pd.DataFrame, prioridade: str) -> int:
    if df is None or df.empty:
        return 0
    if "prioridade_estrategica" in df.columns:
        return int((df["prioridade_estrategica"].astype(str) == prioridade).sum())
    if prioridade == "Prioridade 1 — Crítica" and "classificacao_pressao" in df.columns:
        return int((df["classificacao_pressao"].astype(str) == "Crítico").sum())
    if prioridade == "Prioridade 2 — Alta" and "classificacao_pressao" in df.columns:
        return int((df["classificacao_pressao"].astype(str) == "Alto").sum())
    return 0


def _contar_alertas_nivel(alertas: pd.DataFrame, niveis: list[str]) -> int:
    if alertas is None or alertas.empty or "nivel" not in alertas.columns:
        return 0
    return int(alertas["nivel"].astype(str).isin(niveis).sum())


def _regiao_top(reg: pd.DataFrame) -> str:
    if reg is None or reg.empty:
        return "-"
    coluna_ordem = "pontuacao_prioridade" if "pontuacao_prioridade" in reg.columns else "indice_pressao_assistencial"
    if coluna_ordem not in reg.columns:
        return "-"
    return str(reg.sort_values(coluna_ordem, ascending=False).iloc[0].get("regiao_saude", "-"))


def resumo_hibrido(bases: dict, ano: int = 2041, cenario: str = "provavel") -> dict:
    """Resumo executivo para a Visão Geral.

    Regra metodológica:
    - Cards estaduais de população e crescimento usam a projeção oficial da UF/MT.
    - Déficits, rankings, prioridades e região mais pressionada usam as bases municipais/regionais.
    - A régua executiva usa prioridade estratégica em quatro níveis.
    """
    proj_mt = bases.get("projecao_mt", pd.DataFrame())
    pressao = base_ano_cenario(bases.get("pressao_municipal"), ano, cenario)
    proj = base_ano_cenario(bases.get("projecao_municipal"), ano, cenario)
    reg = base_ano_cenario(bases.get("pressao_regional"), ano, cenario)
    alertas = bases.get("alertas", pd.DataFrame())

    pop_mt_oficial = _valor_mt_oficial(proj_mt, ano, "populacao_total", default=None)
    crescimento_mt = _crescimento_mt_oficial(proj_mt, ano, ano_base=2026)
    pop_60mais = _valor_mt_oficial(proj_mt, ano, "pop_60mais", default=0)
    pop_80mais = _valor_mt_oficial(proj_mt, ano, "pop_80mais", default=0)

    if pop_mt_oficial is None:
        pop_mt_oficial = float(pressao.get("populacao_projetada", pd.Series(dtype=float)).sum()) if not pressao.empty else 0
        crescimento_mt = float(proj.get("crescimento_pct_2026", pd.Series(dtype=float)).mean()) if not proj.empty else 0
        fonte_populacao = "Soma municipal disponível"
    else:
        fonte_populacao = "IBGE/UF - Mato Grosso"

    base_simulada = base_municipal_eh_simulada(bases)

    if pressao.empty:
        return {
            "populacao": int(pop_mt_oficial or 0),
            "crescimento": float(crescimento_mt or 0),
            "criticos": 0,
            "prioridade1": 0,
            "prioridade2": 0,
            "prioridade3": 0,
            "alta_ou_critica": 0,
            "regiao_critica": "-",
            "deficit_equipes": 0,
            "deficit_leitos": 0,
            "deficit_uti": 0,
            "alertas": len(alertas) if isinstance(alertas, pd.DataFrame) else 0,
            "alertas_criticos": _contar_alertas_nivel(alertas, ["Crítico"]),
            "alertas_altos": _contar_alertas_nivel(alertas, ["Alto"]),
            "pop_60mais": int(pop_60mais or 0),
            "pop_80mais": int(pop_80mais or 0),
            "fonte_populacao": fonte_populacao,
            "municipios_na_base": 0,
            "base_municipal_simulada": base_simulada,
            "soma_municipal": 0,
        }

    municipios_na_base = int(pressao["municipio"].nunique()) if "municipio" in pressao.columns else len(pressao)
    soma_municipal = float(pressao.get("populacao_projetada", pd.Series(dtype=float)).sum())
    prioridade1 = _contar_prioridade(pressao, "Prioridade 1 — Crítica")
    prioridade2 = _contar_prioridade(pressao, "Prioridade 2 — Alta")
    prioridade3 = _contar_prioridade(pressao, "Prioridade 3 — Moderada")

    return {
        "populacao": int(pop_mt_oficial or 0),
        "crescimento": float(crescimento_mt or 0),
        "criticos": prioridade1,
        "prioridade1": prioridade1,
        "prioridade2": prioridade2,
        "prioridade3": prioridade3,
        "alta_ou_critica": prioridade1 + prioridade2,
        "regiao_critica": _regiao_top(reg),
        "deficit_equipes": int(pressao.get("deficit_equipes_aps", pd.Series(dtype=float)).sum()),
        "deficit_leitos": int(pressao.get("deficit_leitos", pd.Series(dtype=float)).sum()),
        "deficit_uti": int(pressao.get("deficit_uti", pd.Series(dtype=float)).sum()),
        "alertas": len(alertas) if isinstance(alertas, pd.DataFrame) else 0,
        "alertas_criticos": _contar_alertas_nivel(alertas, ["Crítico"]),
        "alertas_altos": _contar_alertas_nivel(alertas, ["Alto"]),
        "pop_60mais": int(pop_60mais or 0),
        "pop_80mais": int(pop_80mais or 0),
        "fonte_populacao": fonte_populacao,
        "municipios_na_base": municipios_na_base,
        "base_municipal_simulada": base_simulada,
        "soma_municipal": int(soma_municipal),
    }


def recomendacoes_por_linha(row: pd.Series) -> list[str]:
    recs = []
    prioridade = str(row.get("prioridade_estrategica", ""))
    if prioridade == "Prioridade 1 — Crítica":
        recs.append("tratar como prioridade 1 do Plano Diretor, com análise integrada de APS, rede hospitalar, regulação e investimento")
    elif prioridade == "Prioridade 2 — Alta":
        recs.append("priorizar estudo técnico regional e plano de expansão assistencial faseado")
    if row.get("deficit_equipes_aps", 0) > 0:
        recs.append("ampliar equipes de APS e revisar territorialização")
    if row.get("necessidade_novas_ubs", 0) > 0:
        recs.append("planejar nova UBS ou requalificar ponto de atenção existente")
    if row.get("deficit_leitos", 0) > 0:
        recs.append("avaliar ampliação de leitos e retaguarda hospitalar regional")
    if row.get("deficit_uti", 0) > 0:
        recs.append("avaliar implantação ou expansão de UTI na referência regional")
    if row.get("pressao_especializada", 0) >= 55:
        recs.append("fortalecer consultas especializadas, exames estratégicos e telessaúde")
    if row.get("indice_envelhecimento", 0) >= 75 or row.get("pop_80mais", 0) > 1000:
        recs.append("estruturar linha de cuidado da pessoa idosa, crônicos e reabilitação")
    if not recs:
        recs.append("manter monitoramento anual e qualificar a programação regional")
    return recs
