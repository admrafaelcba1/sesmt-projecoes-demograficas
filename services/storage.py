from pathlib import Path
import pandas as pd
import streamlit as st

ROOT = Path(__file__).resolve().parents[1]
DATA_DIR = ROOT / "data"
PROCESSED_DIR = DATA_DIR / "processed"
LEGACY_DATA_PATH = DATA_DIR / "municipios_mt_simulados.csv"

ARQUIVOS_PROCESSADOS = {
    "projecao_mt": "projecao_mt_ibge_2026_2041.csv",
    "serie_municipal": "serie_municipal_populacao_2019_2026.csv",
    "projecao_municipal": "projecao_municipal_2026_2041.csv",
    "projecao_regional": "projecao_regional_2026_2041.csv",
    "envelhecimento_municipal": "envelhecimento_municipal_2026_2041.csv",
    "pressao_municipal": "pressao_assistencial_municipal_2026_2041.csv",
    "pressao_regional": "pressao_assistencial_regional_2026_2041.csv",
    "demanda_hospitalar": "demanda_hospitalar_2026_2041.csv",
    "alertas": "alertas_pressao_assistencial.csv",
    "cenarios_municipais": "cenarios_municipais_2026_2041.csv",
    "cenarios_regionais": "cenarios_regionais_2026_2041.csv",
    "validacao_municipal": "validacao_municipal.csv",
    "qualidade_base_municipal": "qualidade_base_municipal.csv",
    "validacao_serie_historica": "validacao_serie_historica.csv",
    "validacao_cenarios": "validacao_cenarios.csv",
    "validacao_territorial": "validacao_territorial.csv",
    "de_para_municipios": "de_para_municipios.csv",
    "grupos_etarios_mt": "projecao_mt_ibge_grupos_etarios_2026_2041.csv",
    "indicadores_ciclos_vida_mt": "indicadores_ciclos_vida_mt_2026_2041.csv",
    "indicadores_demograficos_mt": "indicadores_demograficos_mt_2026_2041.csv",
    "indicadores_demograficos_chave_mt": "indicadores_demograficos_chave_mt_2026_2041.csv",
    "tabuas_mortalidade_mt": "tabuas_mortalidade_mt_2026_2041.csv",
    "indicadores_longevidade_mt": "indicadores_longevidade_mt_2026_2041.csv",
    "censo_municipal": "censo_municipal_2010_2022.csv",
    "crescimento_intercensitario_municipal": "crescimento_intercensitario_municipal.csv",
    "crescimento_intercensitario_regional": "crescimento_intercensitario_regional.csv",
    "qualidade_censo": "qualidade_censo_2010_2022.csv",
    "harmonizacao_territorial": "harmonizacao_territorial.csv",
    "qualidade_territorial": "qualidade_territorial.csv",
    "nota_tecnica_territorial": "nota_tecnica_territorial.csv",
    "crescimento_intercensitario_municipal_harmonizado": "crescimento_intercensitario_municipal_harmonizado.csv",
}


@st.cache_data(show_spinner=False)
def _ler_csv(caminho: str) -> pd.DataFrame:
    return pd.read_csv(caminho)


def carregar_bases_processadas() -> dict:
    """Carrega os CSVs gerados pelo pipeline em R na pasta data/processed/.

    Retorna um dicionário com uma chave por base e uma chave especial `_status`.
    A interface usa `_status` para alertar quando o pipeline em R ainda não foi executado.
    """
    PROCESSED_DIR.mkdir(parents=True, exist_ok=True)
    bases: dict[str, pd.DataFrame | dict] = {}
    status = {"faltantes": [], "carregados": [], "pasta_processed": str(PROCESSED_DIR)}

    for chave, nome_arquivo in ARQUIVOS_PROCESSADOS.items():
        caminho = PROCESSED_DIR / nome_arquivo
        if caminho.exists():
            try:
                bases[chave] = _ler_csv(str(caminho))
                status["carregados"].append(nome_arquivo)
            except Exception as exc:
                bases[chave] = pd.DataFrame()
                status["faltantes"].append(f"{nome_arquivo} (erro de leitura: {exc})")
        else:
            bases[chave] = pd.DataFrame()
            status["faltantes"].append(nome_arquivo)

    bases["_status"] = status
    return bases


def carregar_dados() -> pd.DataFrame:
    """Compatibilidade com a versão 0.2.

    Mantida para não quebrar módulos antigos que ainda importem carregar_dados().
    A versão híbrida usa carregar_bases_processadas().
    """
    if LEGACY_DATA_PATH.exists():
        return pd.read_csv(LEGACY_DATA_PATH)
    return pd.DataFrame()
