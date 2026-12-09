# Brasil, Nordeste e as 27 UFs com a MESMA definição dos indicadores do Painel 2 e da violência (Painel 3)
# Fonte: TabNet/DATASUS (SIM obt10uf, SIH nruf, SINAN violebr) e estimativas populacionais do MS (popsvs2024br).
# Taxas: padronização DIRETA pela estrutura etária de 60+ da Paraíba na mesma janela (faixas 60–69, 70–79, 80+).
# Com esse padrão, a taxa ajustada da Paraíba é igual à taxa do painel, e Brasil, Nordeste e UFs ficam comparáveis
# entre si e com a Paraíba. Proporções (causa mal definida, óbito no domicílio, óbito hospitalar por fêmur): sem ajuste.
# ICSAP por UF vem dos microdados do SIH (sih_rd_uf_<ano>.csv, gerados por 10_auditoria_sih_rd.R), quando existirem.
# Saídas: app/dados/uf.csv (indicador × UF) e linhas de Nordeste/Brasil acrescentadas a app/dados/referencia_br.csv.
source("data-raw/tabnet.R")
suppressMessages({library(dplyr); library(tidyr)})
REF <- "data-raw/referencia/"
FX  <- c("60 a 69 anos", "70 a 79 anos", "80 anos e mais")
fx3 <- function(x) c("60 a 69 anos" = "60–69", "70 a 79 anos" = "70–79", "80 anos e mais" = "80+")[x]
JAN_SIM <- as.character(2022:2024); JAN_SIH <- as.character(2023:2025); JAN_VIOL <- as.character(2022:2024)
meses <- function(anos) as.vector(outer(c("Jan","Fev","Mar","Abr","Mai","Jun","Jul","Ago","Set","Out","Nov","Dez"), anos, paste, sep = "/"))
log_q <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
uf_nome <- function(x) trimws(sub("^[0-9]+ ", "", x))

UFS <- data.frame(
  cod = c(11:17, 21:29, 31:33, 35, 41:43, 50:53),
  sigla = c("RO","AC","AM","RR","PA","AP","TO","MA","PI","CE","RN","PB","PE","AL","SE","BA","MG","ES","RJ","SP","PR","SC","RS","MS","MT","GO","DF"),
  nome = c("Rondônia","Acre","Amazonas","Roraima","Pará","Amapá","Tocantins","Maranhão","Piauí","Ceará","Rio Grande do Norte",
           "Paraíba","Pernambuco","Alagoas","Sergipe","Bahia","Minas Gerais","Espírito Santo","Rio de Janeiro","São Paulo",
           "Paraná","Santa Catarina","Rio Grande do Sul","Mato Grosso do Sul","Mato Grosso","Goiás","Distrito Federal"),
  regiao = c(rep("Norte", 7), rep("Nordeste", 9), rep("Sudeste", 4), rep("Sul", 3), rep("Centro-Oeste", 4)))

extrai <- function() {
  o <- list()
  log_q("população por UF")
  o$pop <- bind_rows(lapply(as.character(2022:2025), function(a)
    tabnet("ibge/cnv/popsvs2024br", "Unidade da Federação", "Faixa Etária 1", "População residente", a,
           list("Faixa Etária 1" = FX)) |> mutate(ano = as.integer(a)))) |>
    transmute(uf = uf_nome(linha), ano, faixa = fx3(coluna), pop = valor)
  vs <- list(todos = list(), quedas = list("Grupo CID-10" = "Quedas"),
             mal_definidas = list("Capítulo CID-10" = "XVIII.Sint sinais e achad anorm ex clín e laborat"),
             domicilio = list("Local ocorrência" = "Domicílio"))
  o$sim <- bind_rows(lapply(names(vs), function(v) { log_q("SIM", v)
    tabnet("sim/cnv/obt10uf", "Unidade da Federação", "Faixa Etária", "Óbitos p/Residênc", JAN_SIM,
           c(list("Faixa Etária" = FX), vs[[v]])) |> mutate(variante = v) })) |>
    transmute(uf = uf_nome(linha), variante, faixa = fx3(coluna), n = valor)
  vh <- list(todas = list(), femur = list("Lista Morb CID-10" = "Fratura do fêmur"))
  o$sih <- bind_rows(lapply(names(vh), function(v) { log_q("SIH", v)
    tabnet("sih/cnv/nruf", "Unidade da Federação", "Faixa Etária 1", "Internações", meses(JAN_SIH),
           c(list("Faixa Etária 1" = FX), vh[[v]])) |> mutate(variante = v) })) |>
    transmute(uf = uf_nome(linha), variante, faixa = fx3(coluna), n = valor)
  log_q("SIH óbitos fêmur")
  o$femur_obitos <- tabnet("sih/cnv/nruf", "Unidade da Federação", "Faixa Etária 1", "Óbitos", meses(JAN_SIH),
                           list("Faixa Etária 1" = FX, "Lista Morb CID-10" = "Fratura do fêmur")) |>
    transmute(uf = uf_nome(linha), faixa = fx3(coluna), n = valor)
  log_q("SINAN violência por UF")
  o$viol <- tabnet("sinannet/cnv/violebr", "UF de residência", "Lesão Autoprov", "Freqüência", JAN_VIOL,
                   list("Faixa Etária" = "60 e mais")) |> transmute(uf = uf_nome(linha), lesao = coluna, n = valor)
  o
}
arqs <- c("pop", "sim", "sih", "femur_obitos", "viol")
x <- tryCatch(extrai(), error = function(e) { message("Extração por UF falhou: ", conditionMessage(e)); NULL })
if (is.null(x)) {
  f <- paste0(REF, "uf_", arqs, ".csv"); stopifnot("Sem TabNet e sem extração anterior por UF" = all(file.exists(f)))
  x <- lapply(f, read.csv, encoding = "UTF-8"); names(x) <- arqs
  message("AVISO: usando a extração anterior por UF guardada em ", REF)
} else for (a in arqs) write.csv(x[[a]], paste0(REF, "uf_", a, ".csv"), row.names = FALSE)

# só as 27 UFs (tira Total e linhas de ignorado)
for (a in arqs) x[[a]] <- x[[a]] |> filter(uf %in% UFS$nome)
stopifnot(n_distinct(x$pop$uf) == 27, n_distinct(x$sim$uf) == 27, n_distinct(x$sih$uf) == 27)

# ---- Cálculo ----------------------------------------------------------------------------------
py <- function(anos) x$pop |> filter(ano %in% as.integer(anos)) |> group_by(uf, faixa) |> summarise(py = sum(pop), .groups = "drop")
# padronização direta pela estrutura etária da PB na janela
direta <- function(id, ev, anos, M) {
  p <- py(anos); w <- p |> filter(uf == "Paraíba") |> mutate(w = py / sum(py)) |> select(faixa, w)
  d <- ev |> group_by(uf, faixa) |> summarise(n = sum(n), .groups = "drop") |> right_join(p, by = c("uf", "faixa")) |>
    mutate(n = coalesce(n, 0)) |> left_join(w, by = "faixa")
  grupo <- function(g) g |> summarise(numerador = sum(n), pessoas_ano = sum(py), valor = sum(w * n / py) * M, .groups = "drop")
  ufs <- d |> group_by(uf) |> grupo()
  reg <- d |> left_join(UFS[, c("nome", "regiao")], by = c("uf" = "nome")) |>
    group_by(regiao, faixa, w) |> summarise(n = sum(n), py = sum(py), .groups = "drop") |> group_by(local = regiao) |> grupo()
  br <- d |> group_by(faixa, w) |> summarise(n = sum(n), py = sum(py), .groups = "drop") |> mutate(local = "Brasil") |> group_by(local) |> grupo()
  bind_rows(ufs |> rename(local = uf) |> mutate(nivel = "uf"), reg |> mutate(nivel = "regiao"), br |> mutate(nivel = "brasil")) |>
    mutate(indicador = id, denominador = pessoas_ano)
}
proporcao <- function(id, parte, todo) {
  a <- parte |> group_by(uf) |> summarise(n = sum(n)); b <- todo |> group_by(uf) |> summarise(d = sum(n))
  d <- inner_join(a, b, by = "uf") |> left_join(UFS[, c("nome", "regiao")], by = c("uf" = "nome"))
  bind_rows(d |> transmute(local = uf, nivel = "uf", numerador = n, denominador = d),
            d |> group_by(local = regiao) |> summarise(numerador = sum(n), denominador = sum(d)) |> mutate(nivel = "regiao"),
            d |> summarise(numerador = sum(n), denominador = sum(d)) |> mutate(local = "Brasil", nivel = "brasil")) |>
    mutate(indicador = id, valor = numerador / denominador * 100)
}
sv <- function(v) x$sim |> filter(variante == v); hv <- function(v) x$sih |> filter(variante == v)
R <- bind_rows(
  direta("mort_60", sv("todos"), JAN_SIM, 1000),
  direta("mort_quedas_60", sv("quedas"), JAN_SIM, 1e5),
  proporcao("mal_definidas_60", sv("mal_definidas"), sv("todos")),
  proporcao("obito_domicilio_60", sv("domicilio"), sv("todos")),
  direta("intern_60", hv("todas"), JAN_SIH, 1000),
  direta("fratura_femur_60", hv("femur"), JAN_SIH, 1e4),
  proporcao("letalidade_femur_60", x$femur_obitos, hv("femur")))
# ICSAP por UF de residência (microdados), se a extração já gerou os arquivos
arq_icsap <- paste0(REF, "sih_rd_uf_", JAN_SIH, ".csv")
if (all(file.exists(arq_icsap))) {
  ic <- bind_rows(lapply(arq_icsap, read.csv, colClasses = c(uf = "character"))) |>
    mutate(uf = UFS$nome[match(as.integer(uf), UFS$cod)]) |> filter(!is.na(uf))
  # conferência por UF: internações 60+ dos microdados × TabNet (mesma regra de aceite: até 0,1%, mínimo 1)
  cf <- ic |> group_by(uf) |> summarise(rd = sum(internacoes)) |> inner_join(hv("todas") |> group_by(uf) |> summarise(tn = sum(n)), by = "uf")
  cf$dif_pct <- round(100 * (cf$rd - cf$tn) / cf$tn, 3); print(as.data.frame(cf |> arrange(-abs(dif_pct)) |> head(5)))
  write.csv(cf, "app/dados/conferencia_sih_uf.csv", row.names = FALSE, fileEncoding = "UTF-8")
  if (all(abs(cf$rd - cf$tn) <= pmax(1, 0.001 * cf$tn))) {
    R <- bind_rows(R, direta("icsap_60", ic |> transmute(uf, faixa, n = icsap), JAN_SIH, 1000),
                   proporcao("icsap_prop_60", ic |> transmute(uf, n = icsap), ic |> transmute(uf, n = internacoes)))
  } else cat("ICSAP por UF fora da regra de aceite em alguma UF: Brasil e UFs não publicados para o ICSAP.\n")
} else cat("ICSAP por UF: aguardando a próxima extração dos microdados.\n")
# violência interpessoal = todas − lesão autoprovocada "Sim", 60+, por 10 mil pessoas-ano (sem ajuste, como no painel)
vi <- x$viol |> group_by(uf) |> summarise(n = sum(n[lesao != "Sim"])) |>
  inner_join(py(JAN_VIOL) |> group_by(uf) |> summarise(py = sum(py)), by = "uf") |> left_join(UFS[, c("nome", "regiao")], by = c("uf" = "nome"))
R <- bind_rows(R, bind_rows(
  vi |> transmute(local = uf, nivel = "uf", numerador = n, denominador = py),
  vi |> group_by(local = regiao) |> summarise(numerador = sum(n), denominador = sum(py)) |> mutate(nivel = "regiao"),
  vi |> summarise(numerador = sum(n), denominador = sum(py)) |> mutate(local = "Brasil", nivel = "brasil")) |>
  mutate(indicador = "viol_notif_60", valor = numerador / denominador * 1e4))

# ---- Conferências ------------------------------------------------------------------------------
P <- bind_rows(read.csv("data-raw/intermediario/painel2.csv", colClasses = c(cod7 = "character")),
               read.csv("data-raw/intermediario/painel3.csv", colClasses = c(cod7 = "character")))
pb_painel <- P |> filter(recorte_tipo == "total") |> group_by(indicador) |> summarise(n = sum(numerador))
pb_uf <- R |> filter(local == "Paraíba") |> select(indicador, n_uf = numerador, v_uf = valor)
ck <- inner_join(pb_painel, pb_uf, by = "indicador") |> mutate(dif = n_uf - n, dif_pct = round(100 * dif / n, 3))
print(as.data.frame(ck))
# a tabulação por UF inclui residentes com município ignorado e sexo ignorado: diferença pequena e explicada
stopifnot(all(abs(ck$dif_pct) < 0.5))
stopifnot(all(R$valor[R$nivel == "uf"] >= 0), n_distinct(R$local[R$nivel == "uf"]) == 27)

# posição da PB entre as 27 UFs (1º = maior valor)
R <- R |> group_by(indicador) |> mutate(posicao = ifelse(nivel == "uf", rank(-ifelse(nivel == "uf", valor, NA), ties.method = "min", na.last = "keep"), NA)) |> ungroup()
periodo <- c(mort_60 = "2022–2024", mort_quedas_60 = "2022–2024", mal_definidas_60 = "2022–2024", obito_domicilio_60 = "2022–2024",
             intern_60 = "2023–2025", fratura_femur_60 = "2023–2025", letalidade_femur_60 = "2023–2025", icsap_60 = "2023–2025", icsap_prop_60 = "2023–2025",
             viol_notif_60 = "2022–2024")
R$periodo <- periodo[R$indicador]
R <- R |> left_join(UFS[, c("nome", "sigla", "regiao")], by = c("local" = "nome"))
write.csv(R |> transmute(indicador, nivel, local, sigla, regiao_uf = regiao, numerador, denominador = round(denominador, 2),
                         valor = round(valor, 4), posicao, periodo), "app/dados/uf.csv", row.names = FALSE, fileEncoding = "UTF-8")

# Nordeste e Brasil nos cartões: substitui só os indicadores calculados aqui (Censo continua vindo de 09)
rb <- read.csv("app/dados/referencia_br.csv", encoding = "UTF-8")
novos <- R |> filter(local %in% c("Nordeste", "Brasil")) |> transmute(local, valor = round(valor, 2), indicador, periodo)
rb <- bind_rows(rb |> filter(!indicador %in% novos$indicador), novos)
write.csv(rb, "app/dados/referencia_br.csv", row.names = FALSE, fileEncoding = "UTF-8")
print(as.data.frame(R |> filter(local %in% c("Paraíba", "Nordeste", "Brasil")) |> select(indicador, local, valor, posicao)))
cat("Brasil/UF: OK\n")
