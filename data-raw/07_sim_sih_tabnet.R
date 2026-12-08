# Painel 2 — Internações (SIH-SUS) e mortalidade (SIM) de pessoas idosas, por município de residência
# Fonte: TabNet/DATASUS (tabulações públicas). Denominador: Estimativas populacionais do Ministério da
# Saúde por município, idade e sexo 2000–2025 (TabNet ibge/cnv/popsvs2024br) — população do próprio ano.
# Saídas brutas em data-raw/referencia/tabnet_*.csv (guardadas no repositório: se o TabNet cair,
# a esteira usa a última extração conferida).
source("data-raw/tabnet.R")
suppressMessages({library(dplyr); library(tidyr)})

FX  <- c("60 a 69 anos", "70 a 79 anos", "80 anos e mais")
JAN_SIM <- as.character(2022:2024)                     # SIM: 2024 definitivo; 2025 preliminar (nota do TabNet)
JAN_SIH <- as.character(2023:2025)                     # SIH: ano de processamento, anos completos
SERIE   <- 2010:2025
meses   <- function(anos) as.vector(outer(c("Jan","Fev","Mar","Abr","Mai","Jun","Jul","Ago","Set","Out","Nov","Dez"), anos, paste, sep = "/"))
cod6    <- function(x) substr(x, 1, 6)
fx3     <- function(x) c("60 a 69 anos" = "60–69", "70 a 79 anos" = "70–79", "80 anos e mais" = "80+")[x]
REF <- "data-raw/referencia/"
log_q <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")

extrai <- function() {
  out <- list()
  # 1) População 60+ por município × faixa × sexo × ano (2022–2025) e série PB 2010–2025
  pop <- list()
  for (a in as.character(2022:2025)) for (s in c("Masculino", "Feminino")) {
    log_q("população", a, s)
    pop[[paste(a, s)]] <- tabnet("ibge/cnv/popsvs2024br", "Município", "Faixa Etária 1", "População residente", a,
                                 list("Unidade da Federação" = "Paraíba", "Faixa Etária 1" = FX, "Sexo" = s)) |>
      mutate(ano = as.integer(a), sexo = ifelse(s == "Masculino", "homens", "mulheres"))
  }
  out$pop <- bind_rows(pop) |> transmute(cod6 = cod6(linha), ano, sexo, faixa = fx3(coluna), pop = valor)
  log_q("população série")
  out$pop_serie <- tabnet("ibge/cnv/popsvs2024br", "Ano", "Faixa Etária 1", "População residente", as.character(SERIE),
                          list("Unidade da Federação" = "Paraíba", "Faixa Etária 1" = FX)) |>
    transmute(ano = as.integer(linha), faixa = fx3(coluna), pop = valor)

  # 2) SIM — óbitos de residentes 60+, janela 2022–2024, por município × faixa × sexo, em 4 recortes de causa/local
  sim <- list()
  variantes <- list(todos = list(), quedas = list("Grupo CID-10" = "Quedas"),
                    mal_definidas = list("Capítulo CID-10" = "XVIII.Sint sinais e achad anorm ex clín e laborat"),
                    domicilio = list("Local ocorrência" = "Domicílio"))
  for (v in names(variantes)) for (s in c("Masc", "Fem")) {
    log_q("SIM", v, s)
    sim[[paste(v, s)]] <- tabnet("sim/cnv/obt10pb", "Município", "Faixa Etária", "Óbitos p/Residênc", JAN_SIM,
                                 c(list("Faixa Etária" = FX, "Sexo" = s), variantes[[v]])) |>
      mutate(variante = v, sexo = ifelse(s == "Masc", "homens", "mulheres"))
  }
  out$sim <- bind_rows(sim) |> transmute(cod6 = cod6(linha), variante, sexo, faixa = fx3(coluna), obitos = valor)
  log_q("SIM sexo ignorado (controle)")
  out$sim_ign <- sum(tabnet("sim/cnv/obt10pb", "Faixa Etária", "Não ativa", "Óbitos p/Residênc", JAN_SIM,
                            list("Faixa Etária" = FX, "Sexo" = "Ign"))$valor)
  log_q("SIM série PB")
  out$sim_serie <- bind_rows(lapply(c("todos", "quedas"), function(v)
    tabnet("sim/cnv/obt10pb", "Ano do Óbito", "Faixa Etária", "Óbitos p/Residênc", as.character(SERIE),
           c(list("Faixa Etária" = FX), variantes[[v]])) |> mutate(variante = v))) |>
    transmute(ano = as.integer(linha), variante, faixa = fx3(coluna), obitos = valor)
  log_q("SIM capítulos")
  out$sim_cap <- tabnet("sim/cnv/obt10pb", "Município", "Capítulo CID-10", "Óbitos p/Residênc", JAN_SIM,
                        list("Faixa Etária" = FX)) |> transmute(cod6 = cod6(linha), capitulo = coluna, n = valor)

  # 3) SIH-SUS — internações de residentes 60+, janela 2023–2025 (processamento), município × faixa × sexo
  sih <- list()
  vs <- list(todas = list(), femur = list("Lista Morb CID-10" = "Fratura do fêmur"))
  for (v in names(vs)) for (s in c("Masc", "Fem")) {
    log_q("SIH", v, s)
    sih[[paste(v, s)]] <- tabnet("sih/cnv/nrpb", "Município", "Faixa Etária 1", "Internações", meses(JAN_SIH),
                                 c(list("Faixa Etária 1" = FX, "Sexo" = s), vs[[v]])) |>
      mutate(variante = v, sexo = ifelse(s == "Masc", "homens", "mulheres"))
  }
  out$sih <- bind_rows(sih) |> transmute(cod6 = cod6(linha), variante, sexo, faixa = fx3(coluna), internacoes = valor)
  log_q("SIH série PB")
  out$sih_serie <- bind_rows(lapply(names(vs), function(v)
    tabnet("sih/cnv/nrpb", "Ano processamento", "Faixa Etária 1", "Internações", meses(SERIE),
           c(list("Faixa Etária 1" = FX), vs[[v]])) |> mutate(variante = v))) |>
    transmute(ano = as.integer(linha), variante, faixa = fx3(coluna), internacoes = valor)
  # óbitos hospitalares por fratura de fêmur (residência × faixa × sexo) e fluxo residência → hospital (por região de saúde)
  fo <- list()
  for (s in c("Masc", "Fem")) {
    log_q("SIH óbitos fêmur", s)
    fo[[s]] <- tabnet("sih/cnv/nrpb", "Município", "Faixa Etária 1", "Óbitos", meses(JAN_SIH),
                      list("Faixa Etária 1" = FX, "Sexo" = s, "Lista Morb CID-10" = "Fratura do fêmur")) |>
      mutate(sexo = ifelse(s == "Masc", "homens", "mulheres"))
  }
  out$femur_obitos <- bind_rows(fo) |> transmute(cod6 = cod6(linha), sexo, faixa = fx3(coluna), obitos = valor)
  log_q("SIH fluxo: hospital × região do hospital")
  out$fluxo_local <- tabnet("sih/cnv/nipb", "Estabelecimento", "Região de Saúde (CIR)", "Internações", meses(JAN_SIH),
                            list("Faixa Etária 1" = FX)) |> filter(valor > 0) |> transmute(estab = linha, regiao_hosp = coluna, n = valor)
  log_q("SIH fluxo: hospital × região de residência")
  out$fluxo_resid <- tabnet("sih/cnv/nrpb", "Estabelecimento", "Região de Saúde (CIR)", "Internações", meses(JAN_SIH),
                            list("Faixa Etária 1" = FX)) |> filter(valor > 0) |> transmute(estab = linha, regiao_res = coluna, n = valor)
  log_q("SIH fluxo: total por região de residência")
  out$fluxo_tot <- tabnet("sih/cnv/nrpb", "Região de Saúde (CIR)", "Não ativa", "Internações", meses(JAN_SIH),
                          list("Faixa Etária 1" = FX)) |> transmute(regiao_res = linha, n = valor)
  log_q("SIH capítulos")
  out$sih_cap <- tabnet("sih/cnv/nrpb", "Município", "Capítulo CID-10", "Internações", meses(JAN_SIH),
                        list("Faixa Etária 1" = FX)) |> transmute(cod6 = cod6(linha), capitulo = coluna, n = valor)
  out
}

arqs <- c("pop", "pop_serie", "sim", "sim_serie", "sim_cap", "sih", "sih_serie", "sih_cap", "femur_obitos", "fluxo_local", "fluxo_resid", "fluxo_tot")
x <- tryCatch(extrai(), error = function(e) { message("Extração do TabNet falhou: ", conditionMessage(e)); NULL })
if (is.null(x)) {
  f <- paste0(REF, "tabnet_", arqs, ".csv")
  stopifnot("Sem TabNet e sem extração anterior" = all(file.exists(f)))
  x <- lapply(f, read.csv, colClasses = c(cod6 = "character"), encoding = "UTF-8"); names(x) <- arqs
  x$sim_ign <- readLines(paste0(REF, "tabnet_sim_ign.txt"))[1] |> as.numeric()
  message("AVISO: usando a extração anterior do TabNet guardada em ", REF)
} else {
  for (a in arqs) write.csv(x[[a]], paste0(REF, "tabnet_", a, ".csv"), row.names = FALSE)
  writeLines(as.character(x$sim_ign), paste0(REF, "tabnet_sim_ign.txt"))
}

# ---- Conferências ----------------------------------------------------------------------------
mestra <- read.csv(paste0(REF, "municipios_pb.csv"), colClasses = c(cod7 = "character", cod6 = "character"))
pop_m <- x$pop |> filter(cod6 %in% mestra$cod6)
stopifnot(n_distinct(pop_m$cod6) == 223, nrow(pop_m) == 223 * 4 * 2 * 3)
# soma dos municípios = série estadual, ano a ano
ck <- pop_m |> group_by(ano) |> summarise(p = sum(pop)) |>
  inner_join(x$pop_serie |> group_by(ano) |> summarise(s = sum(pop)), by = "ano")
stopifnot(all(ck$p == ck$s))
stopifnot(sum(x$pop_serie$pop[x$pop_serie$ano == 2022]) == 613099)        # = projeção IBGE 2024 para 2022
# SIM: soma dos sexos + ignorado = série do mesmo período
tot_sim <- sum(x$sim$obitos[x$sim$variante == "todos"])
ser_sim <- sum(x$sim_serie$obitos[x$sim_serie$variante == "todos" & x$sim_serie$ano %in% as.integer(JAN_SIM)])
cat("SIM 60+ 2022–2024: municípios (sexo conhecido) =", tot_sim, "| ignorado =", x$sim_ign, "| série PB =", ser_sim, "\n")
stopifnot(tot_sim + x$sim_ign == ser_sim)
stopifnot(sum(x$sim_cap$n) == ser_sim)
tot_sih <- sum(x$sih$internacoes[x$sih$variante == "todas"])
ser_sih <- sum(x$sih_serie$internacoes[x$sih_serie$variante == "todas" & x$sih_serie$ano %in% as.integer(JAN_SIH)])
cat("SIH 60+ 2023–2025:", tot_sih, "| série PB =", ser_sih, "| capítulos =", sum(x$sih_cap$n), "\n")
stopifnot(abs(tot_sih - ser_sih) / ser_sih < 0.001)                                  # diferença = sexo ignorado
# a tabulação por capítulo do TabNet perde 2 internações de 203 mil (um município, 2023–2025); só é usada como contexto
stopifnot(abs(sum(x$sih_cap$n) - ser_sih) <= 10)
stopifnot(!any(duplicated(x$fluxo_local$estab)), all(x$fluxo_resid$estab %in% x$fluxo_local$estab))
stopifnot(sum(x$fluxo_tot$n) == ser_sih, sum(x$fluxo_resid$n) <= ser_sih)
cat("Fluxo: internações com hospital identificado na PB =", sum(x$fluxo_resid$n), "de", ser_sih, "\n")
cat("Fêmur: óbitos hospitalares 60+ =", sum(x$femur_obitos$obitos), "\n")
cat("SIM/SIH TabNet: OK\n")
