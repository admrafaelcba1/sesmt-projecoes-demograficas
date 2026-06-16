import pandas as pd
import streamlit as st
from ui.layout import cabecalho, titulo_secao


def _status_base_municipal(bases: dict) -> tuple[int, bool, str]:
    serie = bases.get("serie_municipal", pd.DataFrame())
    if serie is None or serie.empty:
        return 0, True, "Série municipal não carregada."

    municipios = serie["codigo_ibge"].nunique() if "codigo_ibge" in serie.columns else serie["municipio"].nunique()
    simulado = True
    if "dado_simulado" in serie.columns:
        valores = serie["dado_simulado"].astype(str).str.upper().str.strip()
        simulado = valores.isin(["TRUE", "VERDADEIRO", "1", "SIM"]).any()

    anos = sorted(serie["ano"].dropna().unique().tolist()) if "ano" in serie.columns else []
    if simulado:
        texto = "Base municipal demonstrativa/simulada."
    elif municipios >= 142:
        texto = f"Série municipal real carregada para {municipios} municípios. Anos disponíveis: {', '.join(map(str, anos))}."
    else:
        texto = f"Série municipal real carregada parcialmente. Anos disponíveis: {', '.join(map(str, anos))}."
    return int(municipios), bool(simulado), texto


def _simulado(df: pd.DataFrame) -> bool:
    if df is None or df.empty or "dado_simulado" not in df.columns:
        return False
    return df["dado_simulado"].astype(str).str.upper().isin(["TRUE", "1", "SIM", "VERDADEIRO"]).any()


def _valor(df: pd.DataFrame, indicador: str, default=""):
    if df is None or df.empty or "indicador" not in df.columns or "valor" not in df.columns:
        return default
    linha = df[df["indicador"].astype(str) == indicador]
    if linha.empty:
        return default
    return linha.iloc[0]["valor"]


def render(bases: dict):
    cabecalho(
        "Metodologia e Limitações",
        "Base técnica da arquitetura híbrida R + Python/Streamlit, fontes oficiais, série histórica municipal, cenários e cuidados de interpretação.",
    )

    municipios, simulado, texto_status = _status_base_municipal(bases)
    qualidade = bases.get("qualidade_base_municipal", pd.DataFrame())
    grupos_etarios = bases.get("grupos_etarios_mt", pd.DataFrame())
    indicadores_demo = bases.get("indicadores_demograficos_mt", pd.DataFrame())
    longevidade = bases.get("indicadores_longevidade_mt", pd.DataFrame())
    qualidade_censo = bases.get("qualidade_censo", pd.DataFrame())
    qualidade_territorial = bases.get("qualidade_territorial", pd.DataFrame())
    validacao_serie = bases.get("validacao_serie_historica", pd.DataFrame())
    validacao_cenarios = bases.get("validacao_cenarios", pd.DataFrame())
    validacao_territorial = bases.get("validacao_territorial", pd.DataFrame())

    titulo_secao("Status executivo das bases")
    col1, col2, col3, col4, col5, col6 = st.columns(6)
    col1.metric("Municípios", municipios)
    col2.metric("Base municipal simulada?", "Sim" if simulado else "Não")
    col3.metric("Cobertura municipal", "Completa" if municipios >= 142 else "Parcial")
    col4.metric("IBGE Tab. 3", "Oficial" if grupos_etarios is not None and not grupos_etarios.empty and not _simulado(grupos_etarios) else "Derivada/ausente")
    col5.metric("IBGE Tab. 4", "Oficial" if indicadores_demo is not None and not indicadores_demo.empty and not _simulado(indicadores_demo) else "Derivada/ausente")
    col6.metric("IBGE Tab. 5", "Oficial" if longevidade is not None and not longevidade.empty and not _simulado(longevidade) else "Derivada/ausente")

    if simulado or municipios < 142:
        st.warning(texto_status)
    else:
        st.success(texto_status)

    if validacao_serie is not None and not validacao_serie.empty:
        anos_ok = validacao_serie[validacao_serie.get("arquivo_encontrado", False).astype(str).str.upper().isin(["TRUE", "1", "SIM"])]
        if len(anos_ok) < 2:
            st.warning("A série histórica municipal possui menos de dois anos reais disponíveis. Os cenários podem ficar pouco diferenciados até inserir estimativas anuais IBGE/TCU de 2019–2025.")
        else:
            st.success(f"Série histórica municipal validada com {len(anos_ok)} ano(s) real(is) disponível(is).")
        with st.expander("Ver validação da série histórica municipal", expanded=False):
            st.dataframe(validacao_serie, use_container_width=True, hide_index=True)

    cenarios_dif = str(_valor(validacao_cenarios, "cenarios_diferenciados", "FALSE")).upper() in ["TRUE", "1", "SIM"]
    if validacao_cenarios is not None and not validacao_cenarios.empty:
        if cenarios_dif:
            st.success("Cenários conservador, provável e acelerado diferenciados por tendência histórica municipal.")
        else:
            st.warning("Cenários ainda não diferenciados de forma robusta por insuficiência de série histórica municipal.")

    if validacao_territorial is not None and not validacao_territorial.empty:
        with st.expander("Ver validação territorial Boa Esperança do Norte", expanded=False):
            st.dataframe(validacao_territorial, use_container_width=True, hide_index=True)

    titulo_secao("O que este sistema é")
    st.markdown(
        """
Este é o **Sistema de Projeções Demográficas e Pressão Assistencial Potencial da SES/MT**. Ele organiza a base demográfica do Plano Diretor, estima cenários de população até 2041 e transforma a leitura populacional em priorização executiva por município e região de saúde.

A arquitetura é híbrida:

- **R** executa tratamento, padronização territorial, série histórica, modelagem, projeções, cenários, validações e exportação dos CSVs para `data/processed/`;
- **Python/Streamlit** apresenta painéis, rankings, gráficos, alertas e relatório executivo.
"""
    )

    titulo_secao("O que este sistema não é")
    st.warning(
        "Este sistema não é o sistema de capacidade instalada. Ele não substitui diagnóstico de CNES, leitos reais, UTI, HPP, regulação, produção hospitalar, SIA/SIH, filas ou rede hospitalar. A camada assistencial aqui é uma leitura prospectiva e demográfica de pressão futura."
    )

    titulo_secao("Fontes consolidadas e papel de cada uma")
    st.markdown(
        """
- **IBGE Projeções 2024 — Tabela 1:** referência estadual oficial para Mato Grosso, população total, 60+, 80+ e estrutura etária.
- **IBGE Projeções 2024 — Tabela 3:** grupos etários específicos e ciclos de vida.
- **IBGE Projeções 2024 — Tabela 4:** indicadores demográficos, fecundidade, mortalidade, esperança de vida, natalidade, óbitos, idade mediana e dependência.
- **IBGE Projeções 2024 — Tabela 5:** tábuas de mortalidade, longevidade e sobrevivência.
- **IBGE/TCU Estimativas Municipais Anuais:** série histórica municipal real usada para calcular tendência municipal.
- **SIDRA/Censo 2010/2022:** validação intercensitária via API, com nota técnica territorial quando necessário.
- **Regionalização SES/MT:** agregação por Região de Saúde e Macrorregião.
"""
    )

    titulo_secao("Série histórica municipal e cenários")
    st.info(
        "A projeção municipal passou a usar a série histórica municipal anual disponível em data/raw/ibge_estimativas_municipais/. "
        "O sistema calcula taxa média anual por município, suaviza extremos, cria cenários conservador, provável e acelerado e calibra a soma estadual pela projeção oficial do IBGE para Mato Grosso. "
        "Quando houver apenas um ano disponível, o sistema não finge série completa: ele gera alerta metodológico e os cenários podem ficar pouco diferenciados."
    )

    titulo_secao("Municípios novos e série histórica insuficiente")
    st.info(
        "Municípios com menos de 3 anos históricos válidos não recebem tendência própria. "
        "Nesses casos, o sistema aplica uma regra especial: usa primeiro a taxa média da Região de Saúde; se ela não estiver disponível, usa a taxa média da Macrorregião; se ainda não houver referência, usa a média estadual. "
        "A regra evita quedas populacionais artificiais causadas apenas pela ausência de histórico municipal."
    )
    st.markdown(
        """
Para **Boa Esperança do Norte**, a regra metodológica é explícita:

```text
Código oficial: 5101837
Status: serie_insuficiente_municipio_novo
Método preferencial: media_regional
Código 5100025: tratado apenas como alias/compatibilidade, não como município analítico principal
```

A projeção de Boa Esperança do Norte deve ser lida como **estimativa analítica para planejamento**, baseada em referência regional/macrorregional/estadual e calibrada ao total oficial de Mato Grosso projetado pelo IBGE.
"""
    )

    titulo_secao("Boa Esperança do Norte e padronização territorial")
    st.markdown(
        """
A base territorial adota como código oficial de **Boa Esperança do Norte**:

```text
5101837 — Boa Esperança do Norte
```

O código `5100025`, quando aparecer em bases brutas, é tratado como alias/compatibilidade e convertido para `5101837`. O sistema não deve contar Boa Esperança do Norte duas vezes e a lista principal deve permanecer com **142 municípios**. Como Boa Esperança do Norte aparece apenas na série recente, ela é classificada como `serie_insuficiente_municipio_novo` e projetada por média regional/macrorregional/estadual, sem tendência própria.
"""
    )

    titulo_secao("Projeção oficial x projeção municipal analítica")
    st.info(
        "A projeção oficial do IBGE utilizada como referência é estadual, para Mato Grosso. As projeções municipais são estimativas analíticas de planejamento, calibradas pela trajetória estadual oficial. Elas não devem ser descritas como projeções oficiais municipais do IBGE."
    )

    titulo_secao("Uso recomendado em apresentação")
    st.markdown(
        """
1. Começar pela **Visão Geral Executiva**.
2. Mostrar **Projeção Populacional**, **Envelhecimento** e **Indicadores Demográficos** para consolidar a narrativa demográfica.
3. Usar **Municípios Prioritários** e **Regiões de Saúde** para priorização territorial.
4. Abrir **Cenários 2026–2041** para demonstrar diferença entre conservador, provável e acelerado.
5. Usar **Censo 2010/2022** como validação da trajetória histórica.
6. Usar **Relatório Executivo** para gerar síntese por Estado, município ou região.
7. Usar **Validação das Bases** e esta metodologia como apoio técnico, não como abertura da apresentação.
"""
    )



    titulo_secao("Camada de Vazios Assistenciais Atuais")
    st.markdown(
        """
O patch v33 acrescenta uma camada de leitura dos **vazios assistenciais atuais** com base no estudo técnico regional e nas planilhas de suporte epidemiológico, estrutural e operacional.

Essa camada não transforma o Sistema 3 em sistema de capacidade instalada. Ela serve para qualificar a pergunta central do módulo demográfico:

```text
Onde a pressão demográfica futura tende a agravar vazios assistenciais já observados?
```

A lógica passa a ser:

1. O sistema demográfico estima a pressão futura por município, região e cenário.
2. O estudo técnico informa sinais atuais de vazio assistencial nas dimensões epidemiológica, estrutural e operacional.
3. O cruzamento gera um risco integrado de agravamento do vazio assistencial.

Os arquivos tratados são colocados em `data/raw/estudo_vazios/` e processados pelos scripts:

```text
r_modelagem/09_tratar_estudo_vazios.R
r_modelagem/10_calcular_indice_vazios_atuais.R
r_modelagem/11_cruzar_demografia_vazios.R
```

Os principais CSVs gerados são:

```text
data/processed/indice_vazio_assistencial_atual_municipal.csv
data/processed/indice_vazio_assistencial_atual_regional.csv
data/processed/pressao_demografica_x_vazio_municipal_2026_2041.csv
data/processed/pressao_demografica_x_vazio_regional_2026_2041.csv
data/processed/alertas_vazios_assistenciais.csv
```

**Limitação:** os pesos do índice preliminar devem ser validados pela área técnica e, idealmente, por estatístico/demógrafo. O resultado é adequado para triagem, priorização e discussão técnica, mas não deve ser tratado como decisão automática de investimento.
"""
    )

    titulo_secao("Limitações e próximos passos")
    st.markdown(
        """
A versão atual está pronta para apresentação como **módulo demográfico prospectivo**, desde que a validação da série histórica indique anos reais suficientes. Próximos sistemas ou integrações devem cruzar esses resultados com capacidade instalada real, produção, regulação e rede hospitalar, mas sem descaracterizar este sistema como demográfico.
"""
    )
