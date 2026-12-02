# Indicador: pessoas idosas com registro de avaliação multidimensional (ficha: fichas/aval_multidimensional.yml)
# Saída: data-raw/intermediario/aval_multidimensional.csv (uma linha por município)
suppressMessages(library(dplyr))

mestra <- read.csv("data-raw/referencia/municipios_pb.csv", colClasses = c(cod7 = "character", cod6 = "character"))
v10 <- read.csv("data-raw/entrada/v10_5B_avaliacao_multidimensional.csv", colClasses = c(cod6 = "character"))

ind <- mestra |>
  inner_join(v10 |> select(-macro, -regiao_saude), by = "cod6") |>
  transmute(
    cod7, cod6, municipio, macro, regiao_saude, regiao_saude_nome,
    numerador = pessoas_out25_set26,
    denominador = pop60_censo2022,
    numerador_janela_anterior = pessoas_out24_set25,
    mulheres = mulheres_out25_set26,
    homens = homens_out25_set26,
    proporcao = numerador / denominador * 100
  )

# Conferências: chaves e totais (regra: taxa agregada = soma num ÷ soma den)
stopifnot(nrow(ind) == 223, !anyDuplicated(ind$cod7), all(ind$numerador <= ind$denominador))
stopifnot(sum(ind$numerador) == 105409, sum(ind$denominador) == 615328)

dir.create("data-raw/intermediario", recursive = TRUE, showWarnings = FALSE)
write.csv(ind, "data-raw/intermediario/aval_multidimensional.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat(sprintf("PB: %s / %s = %.1f%%\n", format(sum(ind$numerador), big.mark = "."),
            format(sum(ind$denominador), big.mark = "."), sum(ind$numerador) / sum(ind$denominador) * 100))
