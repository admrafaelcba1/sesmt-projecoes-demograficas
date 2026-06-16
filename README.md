# Sistema de Projeções Demográficas e Pressão Assistencial — SES/MT

## Versão 1.6 — Matriz de decisão do Plano Diretor

Esta versão mantém o foco do Sistema 3: projeções demográficas, pressão assistencial potencial e apoio ao Plano Diretor da Rede de Atenção à Saúde.

A principal melhoria da v1.6 é transformar os dados em **informação útil para decisão**, reduzindo a leitura de rankings soltos. O sistema passa a gerar uma matriz executiva que mostra:

- o que priorizar;
- por que o município ou região aparece como prioridade;
- qual dimensão explica o problema: epidemiológica, estrutural ou operacional;
- qual ação inicial pode mitigar o risco;
- o que precisa ser validado antes de decisão formal.

## Lógica da matriz de decisão

A matriz combina:

| Componente | Peso | Interpretação |
|---|---:|---|
| Pressão futura | 45% | Crescimento, envelhecimento e pressão assistencial projetada. |
| Vazio assistencial atual | 40% | Indicadores do estudo de vazios: epidemiológico, estrutural e operacional. |
| Porte populacional projetado | 15% | População exposta ao risco no ano/cenário selecionado. |

O resultado é classificado em:

- Prioridade 1 — Crítica;
- Prioridade 2 — Alta;
- Prioridade 3 — Moderada;
- Prioridade 4 — Monitorar.

A classificação é analítica e deve apoiar o debate técnico. Ela não substitui validação da área responsável, CNES, SIA/SIH, regulação, distância, contratualização, disponibilidade orçamentária e governança regional.

## Arquivos gerados pela v1.6

Após rodar o pipeline R, serão gerados:

```text
 data/processed/matriz_decisao_plano_diretor_regional.csv
 data/processed/matriz_decisao_plano_diretor_municipal.csv
 data/processed/alertas_decisao_plano_diretor.csv
 data/processed/validacao_matriz_decisao_plano_diretor.csv
```

## Como rodar

Pipeline R:

```powershell
Rscript r_modelagem/99_pipeline_completo.R
```

Ou com caminho completo do R:

```powershell
& "C:\Users\rafaeloliveira\AppData\Local\Programs\R\R-4.5.1\bin\x64\Rscript.exe" "r_modelagem\99_pipeline_completo.R"
```

Streamlit:

```powershell
streamlit run app.py
```

## Tela nova

A v1.6 adiciona a aba:

```text
🎯 Decisão e Priorização
```

Ela deve ser usada para apresentação executiva e discussão com a equipe técnica, porque explica os critérios e transforma indicadores em encaminhamentos práticos.
