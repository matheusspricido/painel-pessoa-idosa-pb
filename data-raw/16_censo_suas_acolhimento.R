# Painel 3 — Rede de cuidados e proteção: unidades de acolhimento do SUAS para pessoas idosas (Censo SUAS 2023).
# Fonte: Observatório do Censo SUAS (MDS/SNAS), aba "Unidade de acolhimento", filtros UF = Paraíba e
# Público atendido = Pessoas idosas; contagens lidas na tela município a município em 11/12/2026 e conferidas
# com o total do estado (17 unidades; 510 pessoas de 60+ acolhidas). A página de microdados do MDS
# (Censo SUAS – Bases e Resultados) estava fora do ar; quando voltar, trocar a leitura manual pelos microdados.
# Indicador: proporção de pessoas de 60+ que moram em município com unidade de acolhimento do SUAS para idosos
# (mesma lógica do Melhor em Casa). População de 60+ do mesmo ano (2023, estimativa do MS).
# Saída: data-raw/intermediario/extra_suas.csv (entra em 04 pelo bloco genérico "extra_").
suppressMessages(library(dplyr))
REF <- "data-raw/referencia/"
su <- read.csv(paste0(REF, "censo_suas_2023_acolhimento_idosos.csv"), encoding = "UTF-8")
mu <- read.csv(paste0(REF, "municipios_pb.csv"), colClasses = c(cod7 = "character", cod6 = "character"), encoding = "UTF-8")
su <- su |> left_join(mu |> select(municipio, cod7, cod6), by = "municipio")
stopifnot(!anyNA(su$cod7), sum(su$unidades) == 17,
          sum(su$masc_60_79 + su$masc_80mais + su$fem_60_79 + su$fem_80mais) == 510)
pop <- read.csv(paste0(REF, "anual_pop.csv"), colClasses = c(cod6 = "character")) |>
  filter(ano == 2023) |> group_by(cod6) |> summarise(p60 = sum(pop), .groups = "drop")
d <- mu |> select(cod7, cod6) |> left_join(pop, by = "cod6") |> mutate(tem = cod7 %in% su$cod7)
stopifnot(nrow(d) == 223, !anyNA(d$p60))
out <- d |> transmute(indicador = "acolhimento_suas_60", cod7, recorte_tipo = "total", recorte_valor = "total",
                      numerador = ifelse(tem, p60, 0), denominador = p60, periodo = "2023")
cat("Censo SUAS 2023: PB", round(100 * sum(out$numerador) / sum(out$denominador), 1),
    "% das pessoas de 60+ moram em município com unidade de acolhimento do SUAS para idosos\n")
write.csv(out, "data-raw/intermediario/extra_suas.csv", row.names = FALSE)
writeLines("2023", "data-raw/intermediario/extra_suas_padrao.txt")
write.csv(su |> select(cod7, municipio, unidades, masc_60_79, masc_80mais, fem_60_79, fem_80mais),
          "app/dados/acolhimento_suas_2023.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("Censo SUAS: OK\n")
