# ATENÇÃO: o indicador está suspenso (ficha em fichas/planejadas/) porque a planilha conta o benefício no município de
# emissão, não no de residência. O script continua guardando a série para uso futuro por região/macro.
# Painel 4 — Renda e proteção social: benefícios do INSS emitidos por município (Ministério da Previdência Social).
# Fonte: "Emitidos por Municípios" (gov.br/previdencia): ben_municipios_especie_<ano>.xlsx e
# ben_municipios_clientela_<ano>.xlsx, posição de dezembro. No GitHub Actions tenta baixar o ano mais recente;
# se não conseguir, usa a última extração conferida em data-raw/referencia/inss_municipios_<ano>.csv.
# Indicador: aposentadorias por idade emitidas em dezembro por 100 pessoas de 60+ (estimativa do MS do mesmo ano).
# Saída: data-raw/intermediario/extra_previdencia.csv (entra em 04 pelo bloco genérico "extra_").
suppressMessages(library(dplyr))
REF <- "data-raw/referencia/"
URL <- "https://www.gov.br/previdencia/pt-br/assuntos/previdencia-social/arquivos/"
le_planilha <- function(ano) {
  if (!requireNamespace("readxl", quietly = TRUE)) return(NULL)
  f1 <- tempfile(fileext = ".xlsx"); f2 <- tempfile(fileext = ".xlsx")
  ok <- function(u, f) isTRUE(tryCatch(download.file(u, f, mode = "wb", quiet = TRUE) == 0, error = function(e) FALSE)) && file.size(f) > 1e5
  if (!ok(paste0(URL, "ben_municipios_especie_", ano, ".xlsx"), f1)) return(NULL)
  e <- readxl::read_excel(f1, sheet = 1, col_names = FALSE, .name_repair = "minimal")
  e <- e[grepl("^25[0-9]{5}$", as.character(e[[2]])), ]
  if (nrow(e) != 223) return(NULL)
  d <- data.frame(cod7 = as.character(e[[2]]), nome = trimws(e[[1]]), apos_total = as.numeric(e[[4]]), apos_idade = as.numeric(e[[5]]),
                  total_prev = as.numeric(e[[11]]), assist_ble = as.numeric(e[[12]]), total = as.numeric(e[[13]]), ano = ano,
                  competencia = paste0("dez/", ano))
  if (ok(paste0(URL, "ben_municipios_clientela_", ano, ".xlsx"), f2)) {
    c <- readxl::read_excel(f2, sheet = 1, col_names = FALSE, .name_repair = "minimal")
    c <- c[grepl("^25[0-9]{5}$", as.character(c[[2]])), ]
    d <- d |> left_join(data.frame(cod7 = as.character(c[[2]]), rgps_total = as.numeric(c[[7]]), rgps_urbano = as.numeric(c[[8]]),
                                   rgps_rural = as.numeric(c[[9]])), by = "cod7")
  }
  d
}
ano_atual <- as.integer(format(Sys.Date(), "%Y"))
for (a in c(ano_atual, ano_atual - 1)) {
  d <- tryCatch(le_planilha(a), error = function(e) NULL)
  if (!is.null(d)) {
    stopifnot(sum(d$apos_idade) > 100000, all(d$apos_idade <= d$apos_total))
    write.csv(d, paste0(REF, "inss_municipios_", a, ".csv"), row.names = FALSE, fileEncoding = "UTF-8"); cat("INSS: baixado", a, "\n"); break
  }
}
arqs <- sort(list.files(REF, "^inss_municipios_[0-9]{4}\\.csv$", full.names = TRUE), decreasing = TRUE)
if (!length(arqs)) { cat("INSS: sem extração.\n"); quit(save = "no") }
ins <- read.csv(arqs[1], colClasses = c(cod7 = "character")); a <- ins$ano[1]
pop <- read.csv(paste0(REF, "anual_pop.csv"), colClasses = c(cod6 = "character")) |>
  group_by(cod6, ano) |> summarise(p60 = sum(pop), .groups = "drop")
ap <- min(a, max(pop$ano))
d <- ins |> mutate(cod6 = substr(cod7, 1, 6)) |> left_join(pop |> filter(ano == ap) |> select(cod6, p60), by = "cod6")
stopifnot(nrow(d) == 223, !anyNA(d$p60), !anyNA(d$apos_idade))
per <- paste0(ins$competencia[1], if (ap != a) paste0(" (população de ", ap, ")") else "")
out <- d |> transmute(indicador = "aposent_idade_100", cod7, recorte_tipo = "total", recorte_valor = "total",
                      numerador = apos_idade, denominador = p60, periodo = per)
cat("INSS", per, ": PB", sum(out$numerador), "aposentadorias por idade /", sum(out$denominador), "pessoas 60+ =",
    round(100 * sum(out$numerador) / sum(out$denominador), 1), "por 100\n")
write.csv(out, "data-raw/intermediario/extra_previdencia.csv", row.names = FALSE)
writeLines(per, "data-raw/intermediario/extra_previdencia_padrao.txt")
cat("INSS: OK\n")
