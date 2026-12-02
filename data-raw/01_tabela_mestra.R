# Tabela-mestra dos municípios da PB
# Entradas: API de localidades do IBGE (código de 7 dígitos e nome oficial)
#           aba 5B da PLANILHA MÃE v10 (código de 6 dígitos, macro, região de saúde)
suppressMessages({library(jsonlite); library(dplyr)})
ibge_arq <- tail(sort(list.files("data-raw/referencia", "^ibge_municipios_pb_.*json$", full.names = TRUE)), 1)
ibge <- fromJSON(ibge_arq, flatten = TRUE) |>
  transmute(cod7 = as.character(id), cod6 = substr(cod7, 1, 6), municipio = nome)
v10 <- read.csv("data-raw/entrada/v10_5B_avaliacao_multidimensional.csv", colClasses = c(cod6 = "character"))

# Conferências da transcrição contra a linha PARAÍBA da aba 5B
stopifnot(nrow(v10) == 223, !anyDuplicated(v10$cod6))
stopifnot(sum(v10$pop60_censo2022) == 615328,
          sum(v10$pessoas_out24_set25) == 77049,
          sum(v10$pessoas_out25_set26) == 105409,
          sum(v10$mulheres_out25_set26) == 64737,
          sum(v10$homens_out25_set26) == 40672,
          all(v10$mulheres_out25_set26 + v10$homens_out25_set26 == v10$pessoas_out25_set26))

# Dígito verificador IBGE confere com o código de 7 dígitos
dv <- function(c6) sapply(c6, function(x) { d <- as.integer(strsplit(x, "")[[1]]); p <- d * c(1,2,1,2,1,2)
  s <- sum(p %/% 10 + p %% 10); (10 - s %% 10) %% 10 })
stopifnot(nrow(ibge) == 223, all(paste0(ibge$cod6, dv(ibge$cod6)) == ibge$cod7))

mestra <- ibge |>
  inner_join(v10 |> select(cod6, macro, regiao_saude), by = "cod6") |>
  mutate(regiao_saude_nome = paste0(regiao_saude, "ª Região de Saúde"),
         macro_nome = paste("Macrorregião", macro)) |>
  arrange(cod7)
stopifnot(nrow(mestra) == 223)
write.csv(mestra, "data-raw/referencia/municipios_pb.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("Tabela-mestra: ", nrow(mestra), "municípios;", length(unique(mestra$regiao_saude)), "regiões;",
    length(unique(mestra$macro)), "macros\n")
print(table(mestra$macro))
