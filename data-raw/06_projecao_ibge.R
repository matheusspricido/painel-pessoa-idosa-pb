# Projeções da População do IBGE (Revisão 2024, 2000–2070) para Paraíba, Nordeste e Brasil
# + índice de envelhecimento da Revisão 2018 da Paraíba (SIDRA, tabela 7358), só para comparação.
# Saídas: data-raw/referencia/projecao_ibge2024.csv, data-raw/referencia/projecao_ibge2018_pb.csv
#         app/dados/projecao.csv (o app lê este)
# Se o IBGE estiver fora do ar, usa a última extração conferida do repositório.
suppressMessages({library(readxl); library(jsonlite)})
options(timeout = 300)
dir.create("data-raw/brutos", showWarnings = FALSE, recursive = TRUE)
ftp <- "https://ftp.ibge.gov.br/Projecao_da_Populacao/Projecao_da_Populacao_2024/"
ref24 <- "data-raw/referencia/projecao_ibge2024.csv"
ref18 <- "data-raw/referencia/projecao_ibge2018_pb.csv"

baixa <- function(arq) {
  dest <- file.path("data-raw/brutos", arq)
  for (k in 1:3) {
    ok <- tryCatch({ download.file(paste0(ftp, arq), dest, mode = "wb", quiet = TRUE); TRUE },
                   error = function(e) { message("IBGE ", arq, ": ", conditionMessage(e)); FALSE })
    if (ok) return(dest)
    Sys.sleep(15 * k)
  }
  stop("Projeção indisponível: ", arq)
}
le_tab <- function(f) {                       # cabeçalho na linha 7
  x <- as.data.frame(read_excel(f, skip = 6, col_names = TRUE))
  x[!is.na(x$ANO), ]
}

# 1) Revisão 2024 --------------------------------------------------------------------------
p24 <- tryCatch({
  g <- le_tab(baixa("projecoes_2024_tab3_grupos_etarios_especificos.xlsx"))
  ind <- le_tab(baixa("projecoes_2024_tab4_indicadores.xlsx"))
  locs <- c("25" = "Paraíba", "2" = "Nordeste", "0" = "Brasil")
  g <- g[g$`CÓD.` %in% as.numeric(names(locs)), ]; ind <- ind[ind$`CÓD.` %in% as.numeric(names(locs)), ]
  m <- merge(g[, c("ANO", "CÓD.", "POP_T", "0-14_T", "60+_T", "80+_T")],
             ind[, c("ANO", "CÓD.", "IE60", "e60_T")], by = c("ANO", "CÓD."))
  data.frame(ano = as.integer(m$ANO), local = unname(locs[as.character(m$`CÓD.`)]),
             pop_total = round(m$POP_T), pop_0_14 = round(m$`0-14_T`), pop_60 = round(m$`60+_T`), pop_80 = round(m$`80+_T`),
             ie60_ibge = round(m$IE60, 2), e60 = round(m$e60_T, 2))
}, error = function(e) { message("Revisão 2024: ", conditionMessage(e)); NULL })
if (is.null(p24)) {
  stopifnot("Sem IBGE e sem extração anterior" = file.exists(ref24))
  p24 <- read.csv(ref24, encoding = "UTF-8"); message("AVISO: usando extração anterior da projeção (Revisão 2024)")
} else write.csv(p24[order(p24$local, p24$ano), ], ref24, row.names = FALSE)

# 2) Revisão 2018, Paraíba (só o índice de envelhecimento) -------------------------------------
p18 <- tryCatch({
  u <- paste0("https://apisidra.ibge.gov.br/values/t/7358/n3/25/v/606/p/all/c2/6794/",
              "c287/93070,93084,93085,93095,93096,93097,93098,113623/c1933/all")
  x <- fromJSON(u)[-1, ]
  x$v <- as.numeric(x$V); x$ano <- as.integer(x$D6N)
  x$grupo <- ifelse(x$D5C %in% c("93070", "93084", "93085"), "jovens", "idosos")
  a <- tapply(x$v, list(x$ano, x$grupo), sum)
  data.frame(ano = as.integer(rownames(a)), ie60_rev2018 = round(a[, "idosos"] / a[, "jovens"] * 100, 2))
}, error = function(e) { message("Revisão 2018: ", conditionMessage(e)); NULL })
if (is.null(p18)) {
  stopifnot("Sem SIDRA e sem extração anterior" = file.exists(ref18))
  p18 <- read.csv(ref18); message("AVISO: usando extração anterior da Revisão 2018")
} else write.csv(p18, ref18, row.names = FALSE)

# 3) Indicadores e conferências ----------------------------------------------------------------
p24$pct_60 <- round(p24$pop_60 / p24$pop_total * 100, 2)
p24$ie60   <- round(p24$pop_60 / p24$pop_0_14 * 100, 2)
stopifnot(nrow(p24) == 3 * 71, all(range(p24$ano) == c(2000, 2070)))
stopifnot(all(abs(p24$ie60 - p24$ie60_ibge) < 0.05))          # nosso cálculo = índice publicado pelo IBGE
virada <- sapply(split(p24, p24$local), function(d) min(d$ano[d$ie60 >= 100]))
virada18 <- min(p18$ano[p18$ie60_rev2018 >= 100])
cat("Ano em que há mais idosos (60+) que crianças (0–14):", paste(names(virada), virada, collapse = "; "),
    "| Paraíba na Revisão 2018:", virada18, "\n")
stopifnot(virada[["Paraíba"]] == 2030, virada18 == 2033)      # muda só se o IBGE publicar nova revisão: revisar textos

out <- merge(p24[, c("ano", "local", "pop_total", "pop_0_14", "pop_60", "pop_80", "pct_60", "ie60", "e60")],
             data.frame(ano = p18$ano, local = "Paraíba", ie60_rev2018 = p18$ie60_rev2018), all.x = TRUE)
write.csv(out[order(out$local, out$ano), ], "app/dados/projecao.csv", row.names = FALSE, na = "")
cat("Projeção: OK\n")
