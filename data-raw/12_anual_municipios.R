# Períodos anuais por município (para escolher o ano no painel): SIM, SIH-SUS, SINAN e ICSAP, 60+, total (sem sexo).
# Fonte: TabNet/DATASUS (sim/cnv/obt10pb, sih/cnv/nrpb, sinannet/cnv/violepb) e estimativas populacionais do MS
# (popsvs2024br) do PRÓPRIO ano (regra 3). ICSAP: microdados do SIH (sih_rd_<ano>.csv), só 2023–2025.
# Mesmas definições das janelas do painel. Ajuste por idade igual ao do painel (padronização indireta; padrão =
# taxas da Paraíba no mesmo ano), de modo que a Paraíba tem a taxa bruta do ano e a soma dos numeradores ÷ soma
# dos denominadores dá a taxa ajustada de qualquer região.
# Saída: data-raw/intermediario/anual.csv (entra na base longa em 04 com periodo = ano).
source("data-raw/tabnet.R")
suppressMessages({library(dplyr); library(tidyr)})
REF <- "data-raw/referencia/"
FX  <- c("60 a 69 anos", "70 a 79 anos", "80 anos e mais")
fx3 <- function(x) c("60 a 69 anos" = "60–69", "70 a 79 anos" = "70–79", "80 anos e mais" = "80+")[x]
cod6 <- function(x) substr(x, 1, 6)
meses <- function(a) paste(c("Jan","Fev","Mar","Abr","Mai","Jun","Jul","Ago","Set","Out","Nov","Dez"), a, sep = "/")
ANOS <- as.character(2015:2025)
log_q <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")

extrai <- function() {
  o <- list()
  o$pop <- bind_rows(lapply(ANOS, function(a) { log_q("pop", a)
    tabnet("ibge/cnv/popsvs2024br", "Município", "Faixa Etária 1", "População residente", a,
           list("Unidade da Federação" = "Paraíba", "Faixa Etária 1" = FX)) |> mutate(ano = as.integer(a)) })) |>
    transmute(cod6 = cod6(linha), ano, faixa = fx3(coluna), pop = valor)
  vs <- list(todos = list(), quedas = list("Grupo CID-10" = "Quedas"),
             mal_definidas = list("Capítulo CID-10" = "XVIII.Sint sinais e achad anorm ex clín e laborat"),
             domicilio = list("Local ocorrência" = "Domicílio"))
  o$sim <- bind_rows(lapply(ANOS, function(a) bind_rows(lapply(names(vs), function(v) { log_q("SIM", a, v)
    tabnet("sim/cnv/obt10pb", "Município", "Faixa Etária", "Óbitos p/Residênc", a, c(list("Faixa Etária" = FX), vs[[v]])) |>
      mutate(ano = as.integer(a), variante = v) })))) |>
    transmute(cod6 = cod6(linha), ano, variante, faixa = fx3(coluna), n = valor)
  vh <- list(todas = list(), femur = list("Lista Morb CID-10" = "Fratura do fêmur"))
  o$sih <- bind_rows(lapply(ANOS, function(a) bind_rows(c(
    lapply(names(vh), function(v) { log_q("SIH", a, v)
      tabnet("sih/cnv/nrpb", "Município", "Faixa Etária 1", "Internações", meses(a), c(list("Faixa Etária 1" = FX), vh[[v]])) |>
        mutate(ano = as.integer(a), variante = v) }),
    list({ log_q("SIH óbitos fêmur", a)
      tabnet("sih/cnv/nrpb", "Município", "Faixa Etária 1", "Óbitos", meses(a),
             list("Faixa Etária 1" = FX, "Lista Morb CID-10" = "Fratura do fêmur")) |> mutate(ano = as.integer(a), variante = "femur_obitos") }))))) |>
    transmute(cod6 = cod6(linha), ano, variante, faixa = fx3(coluna), n = valor)
  o$viol <- bind_rows(lapply(ANOS, function(a) bind_rows(lapply(c("todas", "Sim"), function(ap) { log_q("SINAN", a, ap)
    tabnet("sinannet/cnv/violepb", "Município de residência", "Não ativa", "Freqüência", a,
           c(list("Faixa Etária" = "60 e mais"), if (ap == "Sim") list("Lesão Autoprov" = "Sim"))) |>
      mutate(ano = as.integer(a), parte = ap) })))) |>
    transmute(cod6 = cod6(linha), ano, parte, n = valor)
  o
}
arqs <- c("pop", "sim", "sih", "viol")
x <- tryCatch(extrai(), error = function(e) { message("Extração anual falhou: ", conditionMessage(e)); NULL })
if (is.null(x)) {
  f <- paste0(REF, "anual_", arqs, ".csv"); stopifnot("Sem TabNet e sem extração anual anterior" = all(file.exists(f)))
  x <- lapply(f, read.csv, colClasses = c(cod6 = "character"), encoding = "UTF-8"); names(x) <- arqs
  message("AVISO: usando a extração anual anterior guardada em ", REF)
} else for (a in arqs) write.csv(x[[a]], paste0(REF, "anual_", a, ".csv"), row.names = FALSE)

mestra <- read.csv(paste0(REF, "municipios_pb.csv"), colClasses = c(cod7 = "character", cod6 = "character"))
for (a in arqs) x[[a]] <- x[[a]] |> filter(cod6 %in% mestra$cod6)
stopifnot(n_distinct(x$pop$cod6) == 223, all(table(x$pop$ano) == 223 * 3))

# ---- Cálculo por ano ----------------------------------------------------------------------------
pop <- x$pop
ajustada <- function(id, ev) {           # ev: cod6, ano, faixa, o
  bind_rows(lapply(sort(unique(pop$ano)), function(a) {
    p <- pop |> filter(ano == a); e <- ev |> filter(ano == a)
    if (!nrow(e)) return(NULL)
    d <- e |> group_by(cod6, faixa) |> summarise(o = sum(o), .groups = "drop") |> right_join(p, by = c("cod6", "faixa")) |> mutate(o = coalesce(o, 0))
    r <- d |> group_by(faixa) |> summarise(r = sum(o) / sum(pop)); rpb <- sum(d$o) / sum(d$pop)
    d |> left_join(r, by = "faixa") |> group_by(cod6) |> summarise(numerador = sum(o), e = sum(pop * r), .groups = "drop") |>
      transmute(indicador = id, cod6, ano = a, numerador, denominador = round(e / rpb, 2))
  }))
}
proporcao <- function(id, parte, todo) {
  t <- todo |> group_by(cod6, ano) |> summarise(denominador = sum(o), .groups = "drop")
  p <- parte |> group_by(cod6, ano) |> summarise(numerador = sum(o), .groups = "drop")
  t |> left_join(p, by = c("cod6", "ano")) |> mutate(numerador = coalesce(numerador, 0), indicador = id) |>
    right_join(expand.grid(cod6 = mestra$cod6, ano = unique(t$ano), stringsAsFactors = FALSE), by = c("cod6", "ano")) |>
    mutate(indicador = id, numerador = coalesce(numerador, 0), denominador = coalesce(denominador, 0))
}
sv <- function(v) x$sim |> filter(variante == v) |> transmute(cod6, ano, faixa, o = n)
hv <- function(v) x$sih |> filter(variante == v) |> transmute(cod6, ano, faixa, o = n)
A <- bind_rows(
  ajustada("mort_60", sv("todos")), ajustada("mort_quedas_60", sv("quedas")),
  proporcao("mal_definidas_60", sv("mal_definidas"), sv("todos")), proporcao("obito_domicilio_60", sv("domicilio"), sv("todos")),
  ajustada("intern_60", hv("todas")), ajustada("fratura_femur_60", hv("femur")),
  proporcao("letalidade_femur_60", hv("femur_obitos"), hv("femur")))
# ICSAP: microdados (2023–2025)
for (a in 2023:2025) { f <- paste0(REF, "sih_rd_", a, ".csv")
  if (file.exists(f)) { r <- read.csv(f, colClasses = c(cod6 = "character")) |> filter(cod6 %in% mestra$cod6)
    A <- bind_rows(A, ajustada("icsap_60", r |> group_by(cod6, faixa) |> summarise(o = sum(icsap), .groups = "drop") |> mutate(ano = a)),
                   proporcao("icsap_prop_60", r |> transmute(cod6, ano = a, o = icsap), r |> transmute(cod6, ano = a, o = internacoes))) } }
# violência interpessoal = todas − autoprovocada, por 10 mil pessoas-ano (sem ajuste, como no painel)
vi <- x$viol |> group_by(cod6, ano) |> summarise(n = sum(n[parte == "todas"]) - sum(n[parte == "Sim"]), .groups = "drop")
py <- pop |> group_by(cod6, ano) |> summarise(denominador = sum(pop), .groups = "drop")
A <- bind_rows(A, py |> left_join(vi, by = c("cod6", "ano")) |> transmute(indicador = "viol_notif_60", cod6, ano, numerador = coalesce(n, 0), denominador))

# ---- Conferências: a soma dos anos da janela = valor da janela do painel ------------------------
P <- bind_rows(read.csv("data-raw/intermediario/painel2.csv", colClasses = c(cod7 = "character")),
               read.csv("data-raw/intermediario/painel3.csv", colClasses = c(cod7 = "character"))) |> filter(recorte_tipo == "total")
jan <- list(mort_60 = 2022:2024, mort_quedas_60 = 2022:2024, mal_definidas_60 = 2022:2024, obito_domicilio_60 = 2022:2024,
            intern_60 = 2023:2025, fratura_femur_60 = 2023:2025, letalidade_femur_60 = 2023:2025, icsap_60 = 2023:2025, icsap_prop_60 = 2023:2025,
            viol_notif_60 = 2022:2024)
ck <- bind_rows(lapply(names(jan), function(id) data.frame(indicador = id,
  anual = sum(A$numerador[A$indicador == id & A$ano %in% jan[[id]]]), janela = sum(P$numerador[P$indicador == id]))))
ck$dif <- ck$anual - ck$janela; print(ck)
stopifnot(all(abs(ck$dif) <= pmax(2, 0.001 * ck$janela)))    # sexo ignorado entra no anual (total), não na janela por sexo
stopifnot(!anyNA(A$numerador), !anyNA(A$denominador), all(A$denominador >= 0))

prelim <- c(mort_60 = 2025, mort_quedas_60 = 2025, mal_definidas_60 = 2025, obito_domicilio_60 = 2025, viol_notif_60 = 2025)
A <- A |> left_join(mestra[, c("cod6", "cod7")], by = "cod6") |>
  transmute(indicador, cod7, recorte_tipo = "total", recorte_valor = "total", numerador, denominador,
            periodo = ifelse(!is.na(prelim[indicador]) & ano >= prelim[indicador], paste(ano, "(preliminar)"), as.character(ano)))
write.csv(A, "data-raw/intermediario/anual.csv", row.names = FALSE)
cat("Anual: ", nrow(A), "linhas; anos", paste(range(as.integer(substr(A$periodo, 1, 4))), collapse = "–"), "\n")
