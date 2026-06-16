import numpy as np
import pandas as pd


def classificar_crescimento(percentual: float) -> str:
    if percentual >= 55:
        return "Acelerado"
    if percentual >= 30:
        return "Alto"
    if percentual >= 12:
        return "Moderado"
    return "Baixo"


def classificar_pressao(valor: float) -> str:
    if valor >= 55:
        return "Crítico"
    if valor >= 45:
        return "Alto"
    if valor >= 30:
        return "Moderado"
    return "Baixo"

def normalizar_serie(s: pd.Series) -> pd.Series:
    s = pd.to_numeric(s, errors="coerce").fillna(0)
    mn, mx = s.min(), s.max()
    if mx == mn:
        return pd.Series([50] * len(s), index=s.index)
    return ((s - mn) / (mx - mn) * 100).clip(0, 100)


def calcular_indice_pressao(df: pd.DataFrame) -> pd.DataFrame:
    dados = df.copy()
    componentes = {
        "score_crescimento": normalizar_serie(dados["crescimento_percentual_2022_2041"]),
        "score_migracao": normalizar_serie(dados["saldo_migratorio_estimado"]),
        "score_envelhecimento": normalizar_serie(dados["indice_envelhecimento"]),
        "score_vulnerabilidade": normalizar_serie(dados["vulnerabilidade"]),
        "score_baixa_aps": 100 - normalizar_serie(dados["cobertura_aps_atual"]),
        "score_baixa_hospitalar": 100 - normalizar_serie(dados["leitos_atuais"] / dados["populacao_atual_estimada"] * 10000),
        "score_dependencia_polo": normalizar_serie(dados["dependencia_polo"]),
    }
    pesos = {
        "score_crescimento": 0.20,
        "score_migracao": 0.14,
        "score_envelhecimento": 0.14,
        "score_vulnerabilidade": 0.14,
        "score_baixa_aps": 0.16,
        "score_baixa_hospitalar": 0.14,
        "score_dependencia_polo": 0.08,
    }
    for coluna, serie in componentes.items():
        dados[coluna] = serie
    dados["indice_pressao_futura"] = sum(dados[c] * p for c, p in pesos.items()).round(1)
    dados["classificacao_pressao"] = dados["indice_pressao_futura"].apply(classificar_pressao)
    return dados


def calcular_deficits_aps(df: pd.DataFrame) -> pd.DataFrame:
    dados = df.copy()
    parametro_pop_por_equipe = 3000
    parametro_pop_por_ubs = 12000
    for ano in [2030, 2035, 2041]:
        pop = dados[f"projecao_{ano}"]
        equipes_necessarias = np.ceil(pop / parametro_pop_por_equipe)
        dados[f"deficit_equipes_{ano}"] = (equipes_necessarias - dados["equipes_existentes"]).clip(lower=0).astype(int)
    dados["populacao_por_equipe"] = (dados["populacao_atual_estimada"] / dados["equipes_existentes"].replace(0, np.nan)).round(0).fillna(0)
    ubs_necessarias = np.ceil(dados["projecao_2041"] / parametro_pop_por_ubs)
    dados["necessidade_novas_ubs"] = (ubs_necessarias - dados["ubs_existentes"]).clip(lower=0).astype(int)
    dados["pressao_aps"] = (
        normalizar_serie(dados["deficit_equipes_2041"]) * 0.45
        + (100 - normalizar_serie(dados["cobertura_aps_atual"])) * 0.35
        + normalizar_serie(dados["crescimento_percentual_2022_2041"]) * 0.20
    ).round(1)
    return dados


def calcular_pressao_mac(df: pd.DataFrame) -> pd.DataFrame:
    dados = df.copy()
    leitos_por_10k = dados["leitos_atuais"] / dados["populacao_atual_estimada"] * 10000
    uti_por_100k = dados["uti_atual"] / dados["populacao_atual_estimada"] * 100000
    dados["pressao_consultas_especializadas"] = (
        normalizar_serie(dados["projecao_2041"] - dados["populacao_atual_estimada"]) * .45
        + normalizar_serie(dados["indice_envelhecimento"]) * .35
        + (100 - normalizar_serie(dados["especialidades_disponiveis"])) * .20
    ).round(1)
    dados["pressao_exames"] = (dados["pressao_consultas_especializadas"] * .65 + (100 - normalizar_serie(dados["exames_estrategicos_disponiveis"])) * .35).round(1)
    dados["pressao_leitos"] = (normalizar_serie(dados["crescimento_absoluto_2022_2041"]) * .35 + normalizar_serie(dados["indice_envelhecimento"]) * .30 + (100 - normalizar_serie(leitos_por_10k)) * .35).round(1)
    dados["pressao_uti"] = (dados["pressao_leitos"] * .55 + (100 - normalizar_serie(uti_por_100k)) * .45).round(1)
    dados["pressao_oncologia"] = (normalizar_serie(dados["pop_60_projetada_2041"]) * .55 + (100 - normalizar_serie(dados["especialidades_disponiveis"])) * .45).round(1)
    dados["pressao_cardiologia"] = (normalizar_serie(dados["pop_60_projetada_2041"]) * .50 + normalizar_serie(dados["vulnerabilidade"]) * .20 + (100 - normalizar_serie(dados["especialidades_disponiveis"])) * .30).round(1)
    dados["pressao_neuro_avc"] = (normalizar_serie(dados["pop_80_projetada_2041"]) * .60 + dados["pressao_uti"] * .40).round(1)
    dados["pressao_nefrologia"] = (normalizar_serie(dados["pop_60_projetada_2041"]) * .45 + normalizar_serie(dados["vulnerabilidade"]) * .30 + (100 - normalizar_serie(dados["especialidades_disponiveis"])) * .25).round(1)
    dados["pressao_reabilitacao"] = (normalizar_serie(dados["pop_80_projetada_2041"]) * .55 + (100 - normalizar_serie(dados["oferta_reabilitacao"]))* .45).round(1)
    dados["pressao_mac"] = dados[["pressao_consultas_especializadas", "pressao_exames", "pressao_leitos", "pressao_uti"]].mean(axis=1).round(1)
    dados["classificacao_mac"] = dados["pressao_mac"].apply(classificar_pressao)
    return dados


def aplicar_cenario(df: pd.DataFrame, cenario: str) -> pd.DataFrame:
    fator = {"Conservador": 0.88, "Provável": 1.00, "Acelerado": 1.18}.get(cenario, 1.0)
    dados = df.copy()
    base = dados["populacao_2022"]
    for ano in [2030, 2035, 2041]:
        incremento = dados[f"projecao_{ano}"] - base
        dados[f"pop_{ano}_{cenario.lower()}"] = (base + incremento * fator).round(0).astype(int)
    dados["demanda_equipes_2041"] = np.ceil(dados[f"pop_2041_{cenario.lower()}"] / 3000).astype(int)
    dados["demanda_leitos_2041"] = np.ceil(dados[f"pop_2041_{cenario.lower()}"] * 2.2 / 1000).astype(int)
    dados["demanda_exames_ano_2041"] = np.ceil(dados[f"pop_2041_{cenario.lower()}"] * 1.8).astype(int)
    return dados
