# Atenção primária e internações evitáveis no Rio Grande do Sul

**Relatório completo, com mapa interativo:** em breve em https://CaetanooLisboaa.github.io/icsap-rs

Este projeto pergunta se os municípios gaúchos com mais atenção primária à saúde (APS) têm menos **Internações por Condições Sensíveis à Atenção Primária (ICSAP)**, que são internações que uma APS efetiva deveria evitar.

![Mapa da taxa de ICSAP por município, RS, 2024](figuras/03_mapa_icsap_2024.png)

## Principais achados (2024)

- **16,4% das internações do SUS** de residentes do RS foram ICSAP, cerca de 136 mil internações.
- As principais causas são **crônicas**: doenças cerebrovasculares, pulmonares, insuficiência cardíaca e infecção urinária.
- **Mais cobertura potencial da APS não se associa a menos ICSAP.** Controlando renda, leitos e porte, a associação estimada é pequena, positiva e não significativa. A cobertura potencial mede capacidade instalada, não efetividade do cuidado.
- Municípios **pequenos e de menor renda** têm as maiores taxas.

## Dados e método

- **Fontes:** SIH/SUS e CNES (DATASUS), e-Gestor APS e IBGE, todas públicas.
- **Unidade de análise:** os 497 municípios do RS em 2023 e 2024.
- **Indicador:** taxa de ICSAP por 10 mil habitantes, contada pelo município de residência do paciente e classificada pela Lista Brasileira (Portaria SAS/MS 221/2008).
- **Modelo:** regressão binomial negativa, com a população como offset e erros-padrão agrupados por município. Os resultados aparecem como razões de taxas.

## Como reproduzir

Requisitos: R (4.3 ou mais recente) e Quarto.

```r
source("R/01_download.R")   # baixa e classifica os dados (demora na primeira vez)
source("R/02_limpeza.R")    # monta a base município-ano
source("R/03_analise.R")    # figuras, regressão e municípios prioritários
```

A cobertura da APS precisa ser baixada à mão em [egestorab.saude.gov.br](https://egestorab.saude.gov.br): entre em *Cobertura Potencial da APS*, escolha município, RS e dezembro de 2023 e de 2024, e salve os arquivos em `data/`.

Para gerar o relatório, rode `quarto render` no terminal, na pasta do projeto.

## Estrutura

```
R/            scripts de coleta, limpeza e análise
data/         bases intermediárias e base final
figuras/      gráficos e mapa
resultados/   tabelas (visão geral, causas, regressão, prioritários)
index.qmd     relatório (publicado em docs/ pelo GitHub Pages)
```

## Autor

**Caetano Lisboa Garcia**, sociólogo e mestrando em Sociologia (UFRGS). [LinkedIn](https://linkedin.com/in/SEU-PERFIL) · [Lattes](https://lattes.cnpq.br/9772315887232752)
