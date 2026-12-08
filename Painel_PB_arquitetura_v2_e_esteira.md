# Arquitetura e esteira do painel

O Paraíba Amiga da Pessoa Idosa reúne dados de 223 municípios, 16 regiões de saúde e 3 macrorregiões. O aplicativo usa R/Shiny com Shinylive, Apache ECharts e reactable. O GitHub Actions monta e publica o site estático no GitHub Pages. O processamento da interface ocorre no navegador.

| Painel | Conteúdo | Implementação |
| --- | --- | --- |
| 1. Envelhecimento, equidade e cuidado na APS | Censo 2022, registro de avaliação multidimensional e C6 | `01` tabela-mestra, `02` avaliação, `03` SIDRA, `06` projeções IBGE, `04` base longa. SIAPS transcrito de arquivos de entrada com competência explícita. |
| 2. Internações e mortalidade | SIM 2022–2024 e SIH 2023–2025 por residência, causas, fratura de fêmur, óbito hospitalar e fluxo regional | `07_sim_sih_tabnet.R` extrai SIM, SIH, fluxo e estimativas populacionais por ano. `08_painel2_indicadores.R` calcula taxas, padroniza por idade com população 60+ da PB em 2022, produz séries e quadros de causas e fluxo. |
| 3. Rede de cuidados e proteção | Violência notificada, EMAD, vínculos de geriatria e residentes em ILPI | `09_painel3_rede_protecao.R` extrai SINAN, CNES e SIDRA. Violência usa residência. CNES usa sede do estabelecimento. O quadro de residentes em ILPI tem Censo 2022 e comparação estadual, regional e nacional. |

O workflow `publicar.yml` roda em mudanças de `main`, por acionamento manual e no dia 5 às 06h17 em Fortaleza. Ele instala dependências de R, executa `01 → 02 → 03 → 07 → 08 → 09 → 04 → 06 → 05` e publica `site/`. Em caso de falha das consultas, as rotinas aplicáveis usam os CSVs de referência versionados e registram esse uso no log. As checagens de cobertura e consistência continuam obrigatórias. Extração direta e uso de fotografia de referência são estados distintos para a leitura da atualização.

As fichas em `fichas/` alimentam `app/dados/catalogo.json`. A base longa tem indicador, janela, território, recorte, numerador, denominador, valor e indicação de instabilidade. Séries ficam em `app/dados/series/`. Causas, fluxo, perfil das notificações, comparações Brasil/Nordeste e rede são exportados em tabelas específicas. O script `05_exporta_site.R` gera os arquivos estáticos.

O índice de envelhecimento usa a população 60+ por 100 pessoas de 0–14 anos. O índice da aba 1A da Planilha Mãe v10 usa 65+ no numerador. Em indicadores de serviço e eventos, o funil incorpora ajuste para sobredispersão. Censo e rede usam comparação de posição. Diferenças nas contagens de pessoas por equipe, município ou mês exigem extração sem quebra para obter o total deduplicado.

## Auditoria do SIH

O workflow `extrair-sih.yml` (dia 2 de cada mês e sob demanda) executa `10_auditoria_sih_rd.R` para 2023, 2024 e 2025 em paralelo, com os arquivos RD das 27 UFs (residentes na PB internados em qualquer estado). Confere com o TabNet por faixa etária e aceita diferença de até 0,1% (decisão de 08/12/2026), que é publicada na ficha. Grava `data-raw/referencia/sih_rd_<ano>.csv` (município × sexo × faixa: internações, ICSAP, fêmur) e `sih_rd_conferencia_<ano>.csv`, faz commit e dispara `publicar.yml`. O script 08 calcula `icsap_60` só quando os três anos existem. O fluxo por município (artefato `fluxo_candidato_por_municipio_hospital.csv`) ainda não é publicado. Tempo até a cirurgia exige data do procedimento vinculável à internação (SIH-SP).
