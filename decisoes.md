# Registro de decisões técnicas

| Data | Decisão | Motivo |
|---|---|---|
| 02/12/2026 | Responsável institucional: ESP-PB; validação técnica: SES-PB | Validação da SES obtida; site hospedado pela Escola |
| 02/12/2026 | Tecnologia: R/Shiny publicado como site estático com Shinylive | Sem servidor; reaproveita padrões do Observatório Obstétrico |
| 02/12/2026 | Gráficos com Apache ECharts (licença Apache 2.0), não Highcharts | A licença gratuita do Highcharts exclui uso por entidade de governo; o highcharter também triplicava o download inicial |
| 02/12/2026 | Dados do app em CSV, não Parquet | O pacote `arrow` não tem versão WebAssembly; os dados do painel são agregados e pequenos |
| 02/12/2026 | Tabela-mestra com código IBGE de 7 dígitos (API de localidades) e de 6 dígitos (SIAPS/C6), região de saúde e macro | Resolve a junção 6 × 7 dígitos; dígito verificador conferido nos 223 municípios |
| 02/12/2026 | Avaliação multidimensional: total PB = 105.409 (soma dos municípios) | 106.551 soma tipos de equipe e conta duas vezes quem passou por mais de uma equipe |
| 02/12/2026 | Funil com ajuste de sobredispersão ligado por padrão | Sem ajuste, 192 dos 223 municípios ficam fora do limite de 99,8% (φ = 275): a variação é estrutural, não acaso |
| 02/12/2026 | Painel 1 com 8 indicadores: 6 do Censo 2022 (API do SIDRA, extração reproduzível) e 2 de serviço (SIAPS) | Conforme a referência do painel |
| 02/12/2026 | Índice de envelhecimento com 60 anos ou mais (RIPSA), não 65+ | Padrão da saúde; a aba 1A da v10 usa 65+ e não é comparável |
| 02/12/2026 | Indicadores do Censo sem funil: dispersão em relação à Paraíba, sem limites | Censo é contagem completa, sem erro amostral |
| 02/12/2026 | C6 transcrito da aba 5A da v10 (Q1/2026) até haver extração direta do SIAPS | A consulta ao SIAPS foi bloqueada nesta sessão |
| 02/12/2026 | Nome público: **Paraíba Amiga da Pessoa Idosa**; marca e paleta próprias (pasta `identidade/`) | Aprovado por Matheus Spricido |
| 02/12/2026 | Autoria explícita: "Idealização, levantamento de dados e desenvolvimento: Matheus Spricido" na tela de espera, cabeçalho, Sobre e rodapé | Decisão de Matheus antes de qualquer transferência institucional |
| 02/12/2026 | Repositório fica na conta pessoal até a transferência para a ESP-PB | Transferência depende de permissão institucional |
| 02/12/2026 | Versão 1.1: tela de carregamento, link compartilhável, clique no mapa, alerta de qualidade, comparação por região nos indicadores do Censo | Revisão crítica da v1 |
| 02/12/2026 | Esteira v2: catálogo de fichas (`fichas/*.yml` com bloco, recortes, comparação) + base longa única (indicador × nível × território × recorte) + telas geradas do catálogo | Novo indicador sem código de tela; modelo do OOBr |
| 02/12/2026 | Recortes do Censo: sexo, faixa etária e situação do domicílio (tabela 10089), só onde há numerador e denominador | Regra 1 |
| 02/12/2026 | Faixas do analfabetismo: 60–64, 65–74, 75–79, 80+ (únicas possíveis na tabela 9542); demais: 60–69, 70–79, 80+ | Limite da fonte |
| 02/12/2026 | Novo indicador: idosos que vivem na zona rural (22,3% na PB) | Recorte mais paraibano |
| 02/12/2026 | Comparador "municípios do mesmo porte" (até 5 mil, 5–10, 10–20, 20–50, 50 mil ou mais) | Equivalente à "categoria" do OOBr |
| 02/12/2026 | Denominador zero = "não se aplica" (nunca zero); serviço acima de 100% sinalizado como denominador desatualizado | Regras 3 e 6 |
| 02/12/2026 | Selo "instável" para indicadores de serviço com menos de 20 eventos no município | Municípios pequenos |
| 02/12/2026 | v1.3: aba "Visão geral" (Paraíba, macro, região ou município) com 11 números absolutos e 9 cartões de indicador; cada cartão compara com PB, região/macro e mediana dos municípios do mesmo porte, mostra homens × mulheres e a posição entre os 223 municípios; botão imprimir/PDF; link para o indicador completo | Equivalente à "Visão Geral" do OOBr |
| 02/12/2026 | O painel abre na Visão geral da Paraíba | Fluxo recorte → visão geral → indicador |
| 02/12/2026 | v1.4 – bloco da APS: dimensão "período" na base; avaliação multidimensional com duas janelas de 12 meses por município (out/24–set/25 e out/25–set/26) e série mensal só da Paraíba (jan/2024–set/2026); C6 com as 4 faixas de conceito por território e série estadual (Q2/2025, Q3/2025, Q1/2026) | Únicos recortes de tempo com numerador e denominador nas entradas atuais (regra 1) |
| 02/12/2026 | C6 sem selo "instável": o conceito de cada equipe é resultado oficial, não estimativa | Evitar alerta em quase todos os municípios |
| 02/12/2026 | v1.4.1: links compartilhados abrem exatamente o que foi enviado (aba, indicador, recorte, território); a escolha de recorte não se perde quando a tela se redesenha | Correção encontrada na conferência da publicação |
| 02/12/2026 | Extração do Censo tenta o SIDRA 3 vezes; se o IBGE estiver fora do ar, usa a última extração conferida do repositório (Censo 2022 é definitivo) e roda as mesmas conferências | Build falhou por tempo esgotado na API do SIDRA |
| 02/12/2026 | "Em números" com absoluto e percentual (denominador dito em cada caso) | Pedido de Matheus |
| 02/12/2026 | Projeção do IBGE (Revisão 2024, 2000–2070) na Visão geral: % de 60+ e índice de envelhecimento, Paraíba × Nordeste × Brasil; virada da PB em 2030 (NE 2031, BR 2029); linha da Revisão 2018 (virada 2033) para mostrar a mudança | Pedido de Matheus; o "2033" vinha da revisão anterior |
| 02/12/2026 | ILPI na esteira (Painel 3): residentes em ILPI (Censo 2022, tabela 9869, só UF), unidades e vagas do SUAS (Censo SUAS, por município), licença sanitária (AGEVISA-PB, depende de ofício) | Pedido de Matheus; fichas em fichas/planejadas/ |
| 07/12/2026 | **v2.0 — Painel 2 (internações e mortalidade)** no mesmo site, bloco "Internações e mortalidade": mortalidade 60+, mortalidade por quedas, óbitos com causa mal definida, óbitos no domicílio, internação SUS 60+, internação por fratura de fêmur | Pedido de Matheus ("próxima etapa"); escolha dos indicadores por recomendação técnica |
| 07/12/2026 | Fonte: TabNet/DATASUS (SIM e SIH por município de residência); o FTP do DATASUS não é acessível do ambiente de desenvolvimento. Migrar para microdados quando for preciso CID detalhada (ICSAP) ou fluxo residência → internação | Recomendação técnica |
| 07/12/2026 | Denominador do ano do registro: estimativas populacionais do Ministério da Saúde por município, idade e sexo 2000–2025 (soma de 2022 = 613.099, igual à projeção do IBGE) | Recomendação técnica (cumpre a regra 3 no Painel 2) |
| 07/12/2026 | Janela de 3 anos por município (SIM 2022–2024, definitivo; SIH 2023–2025, ano de processamento); série anual só da PB 2010–2025 | Recomendação técnica |
| 07/12/2026 | Taxas ajustadas por idade (padronização indireta, 60–69/70–79/80+, padrão = PB na janela); denominador "pessoas-ano padronizadas" para manter funil e agregação; série com padronização direta pela população 60+ PB 2022 | Recomendação técnica |
| 07/12/2026 | Painel 2 sem rótulo de bom ou ruim; caixa "fora do esperado" mostra acima e abaixo | Recomendação técnica |
| 07/12/2026 | v2.0.1: caixas de informação (tooltips) presas dentro de cada gráfico, para não serem cortadas na borda do cartão; no funil do Painel 2 a caixa mostra o número de casos em vez das pessoas-ano padronizadas | Pedido de Matheus |
| 07/12/2026 | v2.0.2: caixas de informação desenhadas fora do gráfico (não são cortadas pelo cartão) e sempre do lado com mais espaço | Pedido de Matheus |
| 07/12/2026 | v2.0.3: linha da projeção da Revisão 2018 retirada do gráfico; a comparação (virada em 2033 na Revisão 2018, antecipada em 3 anos) fica só no texto explicativo | Decisão (Matheus) |
| 07/12/2026 | **v3.0 — Painel 3 (rede de cuidados e proteção)**, bloco no mesmo site: notificações de violência contra pessoas idosas (SINAN 2022–2024, residência), médicos geriatras no SUS (CNES), idosos em município com EMAD do Melhor em Casa (CNES); quadros de perfil das notificações e de idosos em ILPI (Censo 2022, só UF); série anual 2015–2025 de violência interpessoal e lesão autoprovocada | Decisão (Matheus, "Painel 3"); indicadores por recomendação técnica |
| 07/12/2026 | Tipo "rede": contado onde está o estabelecimento; comparação por posição na região, sem funil | Recomendação técnica (regra 7) |
| 07/12/2026 | Violência: indicador de capacidade de notificação, sem bom/ruim; lesão autoprovocada fora do numerador (só no perfil e na série) | Recomendação técnica |
| 07/12/2026 | Censo SUAS e BPC por município pendentes: as páginas de dados do MDS redirecionam para aviso; AGEVISA depende de ofício | Pendência |
| 07/12/2026 | v3.1: geriatras deixam de ser indicador municipal (220 de 223 municípios com zero) e viram o quadro "Referência em geriatria no SUS" por macrorregião (Macro III: 164 mil idosos, nenhum geriatra no SUS no CNES) | Decisão (Matheus), por recomendação técnica |
| 07/12/2026 | v3.1: violência com comparação Brasil e Nordeste (mesma definição: SINAN, vítima 60+, residência, sem autoprovocada): 2022–2024 PB 2,4 · NE 9,5 · BR 9,7 por 10 mil/ano; série 2015–2025 com as três linhas; PB conferida entre base estadual e nacional | Pedido de Matheus |
| 08/12/2026 | v3.2 (antiga 1.6): avaliação multidimensional com denominador = estimativa do Ministério da Saúde de 2025 (regra 3 cumprida em todo o painel). PB 15,5% (antes 17,1% com o Censo 2022); janela anterior 11,4% (antes 12,5%); nenhum município acima de 100% | Recomendação técnica (pendência da regra 3) |
| 08/12/2026 | v3.3 (antiga 2.1, parcial): óbito hospitalar por fratura de fêmur (SIH 2023–2025, residência; PB 3,4%, 159/4.722; homens 4,5% · mulheres 2,9%) e quadro "Onde internam" por região de saúde (residência × região do hospital; PB: 74,7% na própria região, 18,0% em outra região da mesma macro, 6,1% em outra macro, 1,3% sem hospital identificado na PB) | Matheus ("vamos seguir"); recomendação técnica |
| 08/12/2026 | ICSAP fica pendente: exige CID de cada internação (microdados); o FTP do DATASUS responde 503 deste ambiente e o TabNet só tem a Lista de Morbidade — não fazer aproximação com nome de ICSAP | Recomendação técnica |
| 08/12/2026 | Fluxo só por região de saúde (TabNet não permite município × hospital como coluna; região é a escala da regulação) | Recomendação técnica |
