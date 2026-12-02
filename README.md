# Cenários Futuros de Mudanças Climáticas em Regiões de Cafés Especiais no Brasil

Pesquisa desenvolvida no **CEPAGRI/UNICAMP** voltada à caracterização climática histórica e à avaliação de modelos climáticos globais do **CMIP6** frente aos dados observados em grade do **BR-DWGD** nas regiões produtoras de cafés especiais do Brasil (**BSCA**).

> **Contexto:** Projeto concluído e consolidado. O código e a organização dos artefatos foram posteriormente reestruturados para registrar de forma clara o trabalho realizado e servir de base técnica para projetos derivados de engenharia e análise de dados climáticos.

---

## Recorte Geográfico e Dados Utilizados

- **Regiões de Estudo (BSCA):** **34 regiões** de origem de cafés especiais distribuídas por **13 unidades federativas** (`AC`, `BA`, `CE`, `DF`, `ES`, `GO`, `MG`, `MT`, `PE`, `PR`, `RJ`, `RO`, `SP`), somando **1.421 municípios** integrados à malha municipal oficial do IBGE (2024). Entre elas estão *Sul de Minas*, *Cerrado Mineiro*, *Mantiqueira de Minas*, *Matas de Minas*, *Alta* e *Média Mogiana*, *Caparaó*, *Montanhas do Espírito Santo*, *Chapada Diamantina*, *Norte Pioneiro do Paraná* e *Matas de Rondônia*.
- **Dados Observados — BR-DWGD (1961–2024):** *Brazilian Daily Weather Gridded Data* (`0,1° × 0,1°`), abrangendo 64 anos de séries diárias para sete variáveis meteorológicas: temperatura mínima (`TMIN`), temperatura máxima (`TMAX`), precipitação (`PREC`), evapotranspiração de referência (`ETO`), umidade relativa (`RH`), radiação solar (`RS`) e velocidade do vento a 2 m (`U2`).
- **Simulações Climáticas — CMIP6 Histórico (1961–2014):** **10 modelos climáticos globais** remapeados (*1st-order conservative* e *bilinear*) e uma **média multi-modelo (`MM-ENSEMBLE`)** gerada via CDO:
  `BCC-ESM1`, `CMCC-CM2-SR5` *(apenas precipitação)*, `CMCC-ESM2`, `GFDL-ESM4`, `HadGEM3-GC31-MM`, `INM-CM4-8`, `IPSL-CM6A-LR`, `MIROC6`, `MPI-ESM1-2-HR`, `MRI-ESM2-0` e `MM-ENSEMBLE`.

---

## O Que Foi Desenvolvido

1. **Preparação Geoespacial (`scripts/01_geodata_prep.R`):**
   Compatibilização nominal dos 1.421 municípios das regiões cafeeiras com os limites oficiais do IBGE (`geobr`), produzindo geometrias espaciais (`sf`) tanto no nível municipal quanto agregadas por região de origem BSCA (incluindo o tratamento da região do *Caparaó*, que abrange municípios de MG e ES).

2. **Extração Espacial em Grade e Armazenamento Colunar (`scripts/02_extract_br_dwgd.R`, `scripts/03_extract_cmip6.R`):**
   Extração diária ponderada pela fração de cobertura de cada célula de grade (`exactextractr`) sobre os arquivos NetCDF anuais do BR-DWGD (1961–2024) e dos modelos CMIP6 (1961–2014), com execução paralela, tratamento de particularidades de calendário (como o calendário de 360 dias do `HadGEM3-GC31-MM`), conversão de unidades (Kelvin para °C e $\text{kg m}^{-2}\text{s}^{-1}$ para mm/dia) e persistência em **Apache Parquet** nos níveis regional e municipal.

3. **Índices de Extremos Climáticos — ETCCDI/Climdex (`scripts/04_climdex_analysis.R`):**
   Cálculo anual de **26 índices padronizados de extremos climáticos** de temperatura e precipitação (`TXX`, `TNN`, `DTR`, `TX10P`, `TX90P`, `TN10P`, `TN90P`, `WSDI`, `CSDI`, `PRCPTOT`, `RX1DAY`, `RX5DAY`, `R95P`, `R99P`, `SDII`, `R10MM`, `R20MM`, `CDD`, `CWD`, entre outros) para o BR-DWGD e para cada modelo do CMIP6, respeitando o calendário nativo de cada simulação (`360_day`, `365_day`, `gregorian` e `proleptic_gregorian`).

4. **Avaliação de Desempenho dos Modelos (`scripts/05_gof_analysis.R`):**
   Avaliação quantitativa das simulações históricas do CMIP6 em comparação ao BR-DWGD por meio de métricas de qualidade de ajuste (*Goodness-of-Fit*: `ME`, `MAE`, `RMSE`, `PBIAS`, `NSE`, `R²`, `KGE`, entre outras), agregadas por região e no conjunto global de cada modelo. Também foi calculado o índice **KGE** (*Kling-Gupta Efficiency*) sobre os índices anuais Climdex para avaliar a destreza dos modelos na representação de extremos.

5. **Tendências Históricas e Pontos de Mudança (`scripts/06_trend_analysis.R`):**
   Aplicação dos testes não paramétricos de **Mann-Kendall** (detecção e direção de tendências significativas) e **Pettitt** (identificação de ano de quebra estrutural e médias pré/pós-quebra) sobre as séries anuais observadas de temperatura mínima, temperatura máxima e precipitação acumulada.

6. **Visualizações Analíticas (`scripts/07_visualizations.R`):**
   Produção de **18 figuras vetoriais (`.eps`)** em alta resolução para análise e publicação:
   - **Diagramas de Taylor** para `TMIN`, `TMAX` e `PREC` comparando todos os modelos CMIP6 frente ao BR-DWGD;
   - **Gráficos de retrato (*portrait plots*)** de Viés Médio (`ME`) e Erro Absoluto Médio (`MAE`) ordenados por macrorregião brasileira;
   - **Gráficos de retrato de KGE** para extremos de temperatura e precipitação, incluindo comparações dedicadas entre `HadGEM3-GC31-MM` e o conjunto multi-modelo (`MM-ENSEMBLE`), nos métodos de remapeamento conservativo e bilinear.

---

## Organização do Repositório

```text
special-coffee-climate-change/
├── README.md
├── config.R                           # Configuração centralizada (caminhos, modelos, calendários, macrorregiões e paralelismo)
├── .env.example                       # Referência de variáveis de ambiente para diretórios NetCDF externos
├── R/                                 # Biblioteca interna de funções modulares
│   ├── extract_br_dwgd.R              # Extração espacial anual do BR-DWGD
│   ├── extract_cmip6.R                # Extração espacial anual do CMIP6 e conversão de unidades
│   ├── climdex.R                      # Cálculo dos 26 índices anuais ETCCDI/Climdex
│   ├── gof.R                          # Métricas Goodness-of-Fit, KGE e formatação de tabelas LaTeX
│   ├── trends.R                       # Testes de Mann-Kendall e Pettitt
│   └── plotting.R                     # Diagramas de Taylor e gráficos de retrato
├── scripts/                           # Fluxo analítico organizado em etapas sequenciais
│   ├── 01_geodata_prep.R
│   ├── 02_extract_br_dwgd.R
│   ├── 03_extract_cmip6.R
│   ├── 04_climdex_analysis.R
│   ├── 05_gof_analysis.R
│   ├── 06_trend_analysis.R
│   └── 07_visualizations.R
├── data/
│   ├── raw/                           # Tabelas de referência das regiões BSCA e municípios IBGE
│   └── processed/                     # Resultados analíticos (geodata, Climdex, GoF, tendências) e Parquets locais
└── output/
    └── plots/                         # 18 figuras finais em formato vetorial EPS
```

> **Nota sobre dados volumosos:** As séries diárias em grade (NetCDF) e os arquivos intermediários em Apache Parquet (~6 GB) permanecem apenas em armazenamento local e são ignorados pelo versionamento; no repositório estão preservados o código completo, os dados tabulares de entrada, as tabelas-resumo de resultados (Climdex, GoF e tendências) e as figuras finais.

---

## Stack Técnica

- **Linguagem e manipulação de dados:** R (`tidyverse`, `arrow` / Apache Parquet)
- **Geoprocessamento e dados climáticos em grade:** `terra`, `sf`, `exactextractr`, `geobr`, CDO (*Climate Data Operators*)
- **Estatística climática e extremos:** `climdex.pcic`, `PCICt`, `hydroGOF`, `trend`
- **Visualização e relatórios:** `ggplot2`, `plotrix`, `ggsci`, `RColorBrewer`, `kableExtra`
