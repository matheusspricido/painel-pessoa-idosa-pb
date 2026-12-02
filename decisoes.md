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
