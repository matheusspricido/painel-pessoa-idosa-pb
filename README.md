# Paraíba Amiga da Pessoa Idosa – Painel de indicadores

![Paraíba Amiga da Pessoa Idosa](identidade/marca_horizontal.svg)

Idealização, levantamento de dados e desenvolvimento: **Matheus Spricido**.

Painel com validação técnica da SES-PB, para acompanhar a situação da pessoa idosa nos 223 municípios, 16 regiões de saúde e 3 macrorregiões da Paraíba.

Situação: **versão de teste** do painel 1 (8 indicadores). Números do Censo definitivos; números da APS preliminares.

## Como funciona

```
fontes oficiais ──► data-raw/ (extração e cálculo em R) ──► app/dados/ ──► app/ (Shiny) ──► site/ (Shinylive, estático)
```

- **Extração e cálculo** (`data-raw/`): um script por etapa, numerados. Cada script confere chaves e totais e para com erro se algo não bater.
- **Fichas** (`fichas/`): uma ficha YAML por indicador. A mesma ficha aparece na tela, ao lado do indicador.
- **App** (`app/`): Shiny + bslib; gráficos com Apache ECharts (licença Apache 2.0) e tabela com reactable (MIT).
- **Publicação**: `shinylive::export()` gera um site estático em `site/`. O R roda no navegador do usuário (WebAssembly); não há servidor.

## Esteira de produção (v2)

1. **Catálogo** (`fichas/*.yml`): uma ficha por indicador, com bloco, recortes permitidos e tipo de comparação.
2. **Extração** (`data-raw/0*.R`): uma rotina por fonte; brutos datados em `data-raw/brutos/`.
3. **Base longa** (`data-raw/04_base_longa.R`): indicador × nível × território × recorte, com numerador e denominador; agrega região, macro e PB somando numeradores e denominadores.
4. **Validação**: recortes somam o total; totais de controle; denominador zero; serviço acima de 100%; instabilidade. Se falhar, nada é publicado.
5. **App gerado do catálogo** (`app/`): cada indicador é lido de `app/dados/ind/<id>.csv`.

Para incluir um indicador: escrever a ficha, acrescentar o cálculo em `04_base_longa.R`, rodar. Nenhuma linha de tela.

## Indicadores do painel 1

| Indicador | Fonte | Tipo |
|---|---|---|
| Proporção de pessoas com 60 anos ou mais | Censo 2022, SIDRA 9514 | censo |
| Proporção de 80 anos ou mais entre os idosos | Censo 2022, SIDRA 9514 | censo |
| Índice de envelhecimento (60+ por 100 de 0 a 14 anos) | Censo 2022, SIDRA 9514 | censo |
| Proporção de idosos não alfabetizados | Censo 2022, SIDRA 9542 | censo |
| Domicílios unipessoais entre os chefiados por idoso | Censo 2022, SIDRA 9879 | censo |
| Proporção de pretos e pardos entre os idosos | Censo 2022, SIDRA 9606 | censo |
| Idosos que vivem na zona rural | Censo 2022, SIDRA 10089 | censo |
| Pessoas idosas com registro de avaliação multidimensional | SIAPS (SIGTAP 03.01.09.003-3) | serviço |
| Equipes com conceito Ótimo ou Bom no C6 | SIAPS, cofinanciamento da APS | serviço |

Indicadores do Censo são contagem completa: o painel mostra a posição de cada município em relação à Paraíba, sem limites de confiança. Indicadores de serviço usam gráfico de funil.

## Estrutura

| Pasta | Conteúdo |
|---|---|
| `data-raw/entrada/` | Arquivos recebidos à mão (SIAPS, C6), com data no nome |
| `data-raw/referencia/` | Tabela-mestra de municípios, malha do IBGE, respostas da API do IBGE |
| `data-raw/*.R` | Scripts de extração e cálculo, em ordem |
| `fichas/` | Fichas dos indicadores |
| `app/` | Aplicativo Shiny (`app.R`), dados prontos (`dados/`) e arquivos web (`www/`) |
| `.github/workflows/` | Atualização e publicação automáticas |
| `decisoes.md` | Registro de decisões técnicas |

## Rodar localmente

```r
install.packages(c("shiny", "bslib", "reactable", "jsonlite", "yaml", "dplyr", "tidyr", "shinylive"))
source("data-raw/01_tabela_mestra.R")                    # municípios, regiões e macros
source("data-raw/02_indicador_aval_multidimensional.R")  # SIAPS (arquivo de entrada)
source("data-raw/03_censo2022_sidra.R")                  # Censo 2022 pela API do SIDRA, com recortes
source("data-raw/04_base_longa.R")                       # catálogo + base longa + validação
shiny::runApp("app")                       # versão com servidor, para desenvolver
source("data-raw/05_exporta_site.R")       # versão estática, com marca e tela de carregamento
httpuv::runStaticServer("site")            # conferir a versão estática
```

## Publicar no site da ESP-PB

A pasta `site/` pode ser copiada para uma subpasta do site da Escola (por exemplo, `/painel-idoso/`). Requisitos do servidor:
- HTTPS (o Shinylive usa *service worker*);
- arquivos `.wasm` servidos com o tipo `application/wasm`;
- compressão gzip ou brotli ligada (reduz o download inicial de ~48 MB para bem menos).

Alternativa: publicar no GitHub Pages pelo workflow deste repositório e incorporar no site da Escola por `iframe` ou por um subdomínio.

## Regras de indicador

Ver o documento "Referência – Painel Público da Pessoa Idosa PB" (seção 5). Resumo: só mostrar recorte com numerador e denominador; taxa agregada = soma dos numeradores ÷ soma dos denominadores; pessoas únicas não se somam entre recortes; "bom/ruim" só com meta ou classificação oficial.
