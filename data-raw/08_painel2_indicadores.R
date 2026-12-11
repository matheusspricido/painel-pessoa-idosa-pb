# Painel 2 — cálculo dos indicadores de internação e mortalidade a partir da extração do TabNet (07).
# Taxas ajustadas por idade (padronização indireta, faixas 60–69, 70–79, 80+; padrão = taxas da Paraíba
# na mesma janela). Para usar o mesmo funil e a mesma agregação dos outros indicadores, cada linha leva:
#   numerador   = eventos observados (O)
#   denominador = pessoas-ano "padronizadas" = esperados (E) ÷ taxa bruta da Paraíba
# Assim valor = O ÷ denominador × multiplicador = (O/E) × taxa da PB, a variância é a de Poisson (O/E),
# e a soma dos numeradores ÷ soma dos denominadores dá a taxa ajustada de qualquer região. Na Paraíba
# toda, E = O e o valor é a taxa bruta.
# Saídas: data-raw/intermediario/painel2.csv (entra na base longa), app/dados/series/<id>.csv,
#         app/dados/causas.csv (principais causas por território).
suppressMessages({library(dplyr); library(tidyr)})
REF <- "data-raw/referencia/"
lc <- function(a) read.csv(paste0(REF, "tabnet_", a, ".csv"), colClasses = c(cod6 = "character"), encoding = "UTF-8")
mestra <- read.csv(paste0(REF, "municipios_pb.csv"), colClasses = c(cod7 = "character", cod6 = "character"))
pop <- lc("pop") |> filter(cod6 %in% mestra$cod6)
sim <- lc("sim"); sih <- lc("sih")
fora <- c(sim = sum(sim$obitos[sim$variante == "todos" & !sim$cod6 %in% mestra$cod6]),
          sih = sum(sih$internacoes[sih$variante == "todas" & !sih$cod6 %in% mestra$cod6]))
cat("Eventos com município de residência ignorado (fora do cálculo municipal):", fora, "\n")
sim <- sim |> filter(cod6 %in% mestra$cod6); sih <- sih |> filter(cod6 %in% mestra$cod6)

JAN_SIM <- 2022:2024; JAN_SIH <- 2023:2025
py <- function(anos) pop |> filter(ano %in% anos) |> group_by(cod6, sexo, faixa) |> summarise(py = sum(pop), .groups = "drop")

# Taxa ajustada por idade (indireta) por município × sexo; devolve linhas no formato da base longa
ajustada <- function(id, eventos, pyr) {
  d <- eventos |> right_join(pyr, by = c("cod6", "sexo", "faixa")) |> mutate(o = coalesce(o, 0))
  padrao <- d |> group_by(faixa) |> summarise(r = sum(o) / sum(py))
  r_pb <- sum(d$o) / sum(d$py)
  ms <- d |> left_join(padrao, by = "faixa") |> group_by(cod6, sexo) |>
    summarise(o = sum(o), e = sum(py * r), py = sum(py), .groups = "drop") |>
    mutate(den = round(e / r_pb, 2))
  tot <- ms |> group_by(cod6) |> summarise(o = sum(o), den = sum(den), py = sum(py))
  bind_rows(tot |> transmute(indicador = id, cod6, recorte_tipo = "total", recorte_valor = "total", numerador = o, denominador = den, pessoas_ano = py),
            ms |> transmute(indicador = id, cod6, recorte_tipo = "sexo", recorte_valor = sexo, numerador = o, denominador = den, pessoas_ano = py))
}
# Proporção simples entre óbitos (sem ajuste): parte ÷ todos, total e por sexo
proporcao <- function(id, parte, todos) {
  d <- todos |> group_by(cod6, sexo) |> summarise(d = sum(o), .groups = "drop") |>
    left_join(parte |> group_by(cod6, sexo) |> summarise(n = sum(o), .groups = "drop"), by = c("cod6", "sexo")) |>
    mutate(n = coalesce(n, 0))
  t <- d |> group_by(cod6) |> summarise(n = sum(n), d = sum(d))
  bind_rows(t |> transmute(indicador = id, cod6, recorte_tipo = "total", recorte_valor = "total", numerador = n, denominador = d),
            d |> transmute(indicador = id, cod6, recorte_tipo = "sexo", recorte_valor = sexo, numerador = n, denominador = d))
}
ev_sim <- function(v) sim |> filter(variante == v) |> transmute(cod6, sexo, faixa, o = obitos)
ev_sih <- function(v) sih |> filter(variante == v) |> transmute(cod6, sexo, faixa, o = internacoes)

# ---- ICSAP (microdados do SIH, 10_auditoria_sih_rd.R). Entra só se as três bases existirem. ----
# Aceite (decisão de 08/12/2026): diferença com o TabNet de até 0,1% por faixa, sempre publicada.
arq_rd <- paste0(REF, "sih_rd_", JAN_SIH, ".csv")
tem_icsap <- all(file.exists(arq_rd))
icsap_linhas <- function() {
  if (!tem_icsap) { cat("ICSAP: microdados do SIH ainda não gravados; indicador fica fora.\n"); return(NULL) }
  rd <- bind_rows(lapply(arq_rd, read.csv, colClasses = c(cod6 = "character"), encoding = "UTF-8")) |>
    filter(cod6 %in% mestra$cod6)
  conf <- bind_rows(lapply(paste0(REF, "sih_rd_conferencia_", JAN_SIH, ".csv"), read.csv, encoding = "UTF-8"))
  stopifnot(nrow(conf) == 6 * length(JAN_SIH), all(abs(conf$diferenca) <= pmax(1, floor(0.001 * conf$tabnet))))
  # Segunda conferência: mesma janela do TabNet usado em intern_60, por sexo × faixa
  cmp <- rd |> group_by(sexo, faixa) |> summarise(rd = sum(internacoes), .groups = "drop") |>
    left_join(sih |> filter(variante == "todas") |> group_by(sexo, faixa) |> summarise(tn = sum(internacoes), .groups = "drop"),
              by = c("sexo", "faixa"))
  print(as.data.frame(cmp)); stopifnot(all(abs(cmp$rd - cmp$tn) <= pmax(1, 0.001 * cmp$tn)))
  t <- conf |> filter(variante == "todas") |> group_by(ano) |>
    summarise(tabnet = sum(tabnet), microdados = sum(microdados), diferenca = sum(diferenca), .groups = "drop") |>
    mutate(diferenca_pct = round(100 * diferenca / tabnet, 3),
           icsap = sapply(ano, function(a) sum(read.csv(paste0(REF, "sih_rd_", a, ".csv"), colClasses = c(cod6 = "character"))$icsap)))
  write.csv(t, "app/dados/conferencia_sih.csv", row.names = FALSE, fileEncoding = "UTF-8"); print(as.data.frame(t))
  # soma os três anos antes do ajuste (uma linha por município × sexo × faixa)
  bind_rows(
    ajustada("icsap_60", rd |> group_by(cod6, sexo, faixa) |> summarise(o = sum(icsap), .groups = "drop"), py(JAN_SIH)),
    # proporção das internações 60+ que são por ICSAP (desconta o acesso ao hospital; base para a referência alcançável)
    proporcao("icsap_prop_60", rd |> transmute(cod6, sexo, o = icsap), rd |> transmute(cod6, sexo, o = internacoes)))
}

# ---- Fluxo de internação por município (microdados do SIH, residência × município do hospital) ----
arq_fl <- paste0(REF, "sih_rd_fluxo_", JAN_SIH, ".csv")
fluxo_linhas <- function() {
  if (!all(file.exists(arq_fl))) { cat("Fluxo municipal: aguardando a extração dos microdados.\n"); return(NULL) }
  f <- bind_rows(lapply(arq_fl, read.csv, colClasses = c(cod6 = "character", destino = "character"))) |>
    filter(cod6 %in% mestra$cod6) |> group_by(cod6, destino) |> summarise(n = sum(internacoes), .groups = "drop")
  reg <- setNames(mestra$regiao_saude, mestra$cod6)
  f <- f |> mutate(mesmo_mun = destino == cod6, mesma_reg = !is.na(reg[destino]) & reg[destino] == reg[cod6])
  # conferência: total do fluxo = total da base agregada usada no ICSAP (mesmos registros)
  tot_rd <- sum(bind_rows(lapply(arq_rd, read.csv, colClasses = c(cod6 = "character"))) |> filter(cod6 %in% mestra$cod6) |> pull(internacoes))
  cat("Fluxo: total", sum(f$n), "| base agregada", tot_rd, "\n"); stopifnot(abs(sum(f$n) - tot_rd) <= 0.001 * tot_rd)
  # destinos para o quadro "para onde vão" (município, outro estado agrupado)
  nomes <- setNames(mestra$municipio, mestra$cod6)
  fora_pb <- grepl("^(11|12|13|14|15|16|17|21|22|23|24|26|27|28|29|31|32|33|35|41|42|43|50|51|52|53)[0-9]{4}$", f$destino)
  f <- f |> mutate(dest = case_when(destino %in% mestra$cod6 ~ nomes[destino],
                                   fora_pb ~ "Outro estado",
                                   TRUE ~ "Município do hospital não identificado"))
  dd <- f |>
    group_by(cod6, dest) |> summarise(n = sum(n), .groups = "drop") |>
    left_join(mestra[, c("cod6", "cod7")], by = "cod6")
  write.csv(dd |> transmute(cod7, destino = dest, n), "app/dados/fluxo_municipio.csv", row.names = FALSE, fileEncoding = "UTF-8")
  macro_de_mun <- setNames(mestra$macro, mestra$cod6)
  reg_nome <- setNames(mestra$regiao_saude_nome, mestra$cod6)
  fr <- f |> mutate(rr = sprintf("R%02d", reg[cod6]), macro = paste0("M", macro_de_mun[cod6]),
                    categoria = case_when(mesma_reg ~ "Na própria região de saúde",
                      !is.na(reg[destino]) & macro_de_mun[destino] == macro_de_mun[cod6] ~ "Em outra região da mesma macro",
                      !is.na(reg[destino]) ~ "Em outra macrorregião",
                      fora_pb ~ "Em outro estado",
                      TRUE ~ "Município do hospital não identificado"),
                    destino_regiao = reg_nome[destino])
  categorias <- fr |> group_by(rr, macro, categoria) |> summarise(n = sum(n), .groups = "drop")
  outros <- fr |> filter(!mesma_reg, !is.na(destino_regiao)) |>
    group_by(rr, macro, destino_regiao) |> summarise(n = sum(n), .groups = "drop")
  resume_fluxo <- function(base, coluna, tipo) {
    base |> group_by(cod = .data[[coluna]], item) |> summarise(n = sum(n), .groups = "drop") |>
      mutate(tipo = .env$tipo)
  }
  categorias <- categorias |> rename(item = categoria)
  outros <- outros |> rename(item = destino_regiao)
  quadro <- bind_rows(
    categorias |> mutate(uf = "25") |> resume_fluxo("uf", "categoria") |> mutate(nivel = "uf"),
    resume_fluxo(categorias, "macro", "categoria") |> mutate(nivel = "macro"),
    resume_fluxo(categorias, "rr", "categoria") |> mutate(nivel = "regiao"),
    resume_fluxo(outros, "macro", "destino") |> mutate(nivel = "macro"),
    resume_fluxo(outros, "rr", "destino") |> mutate(nivel = "regiao"))
  stopifnot(all(vapply(c("uf", "macro", "regiao"), function(nv)
    sum(quadro$n[quadro$nivel == nv & quadro$tipo == "categoria"]) == sum(f$n), logical(1))))
  write.csv(quadro |> select(nivel, cod, tipo, item, n) |> mutate(fonte = "microdados"), "app/dados/fluxo.csv", row.names = FALSE)
  t <- f |> group_by(cod6) |> summarise(d = sum(n), m = sum(n[mesmo_mun]), r = sum(n[mesma_reg]))
  bind_rows(t |> transmute(indicador = "interna_no_municipio_60", cod6, recorte_tipo = "total", recorte_valor = "total", numerador = m, denominador = d),
            t |> transmute(indicador = "interna_na_regiao_60", cod6, recorte_tipo = "total", recorte_valor = "total", numerador = r, denominador = d))
}

# Fratura de fêmur (microdados RD): proporção operada e dias de internação dos operados (aproximação da espera;
# o SIH não traz a data da cirurgia). Também grava o resumo por hospital para o quadro "Onde operam".
arq_fm <- paste0(REF, "sih_rd_femur_", JAN_SIH, ".csv")
femur_linhas <- function() {
  if (!all(file.exists(arq_fm))) { cat("Fêmur (cirurgia): aguardando a extração dos microdados.\n"); return(NULL) }
  f <- bind_rows(lapply(arq_fm, read.csv, colClasses = c(cod6 = "character", hospital = "character"))) |> filter(cod6 %in% mestra$cod6)
  tot_rd <- sum(bind_rows(lapply(arq_rd, read.csv, colClasses = c(cod6 = "character"))) |> filter(cod6 %in% mestra$cod6) |> pull(femur))
  cat("Fêmur: internações", sum(f$internacoes), "| base agregada", tot_rd, "| operadas", sum(f$operadas),
      "| média de dias dos operados", round(sum(f$dias_operadas) / sum(f$operadas), 1), "\n")
  stopifnot(sum(f$internacoes) == tot_rd, all(f$operadas <= f$internacoes))
  hosp <- f |> group_by(hospital) |> summarise(internacoes = sum(internacoes), operadas = sum(operadas),
                                               dias_operadas = sum(dias_operadas), operadas_ate7 = sum(operadas_ate7), .groups = "drop")
  nomes_hosp <- lc("fluxo_local") |> transmute(hospital = substr(estab, 1, 7), nome = sub("^[0-9]+ ", "", estab)) |>
    distinct(hospital, .keep_all = TRUE)
  hosp <- hosp |> left_join(nomes_hosp, by = "hospital")
  write.csv(hosp, "app/dados/femur_hospital.csv", row.names = FALSE)
  t <- f |> group_by(cod6) |> summarise(i = sum(internacoes), o = sum(operadas), d = sum(dias_operadas), .groups = "drop")
  bind_rows(t |> transmute(indicador = "femur_operados_60", cod6, recorte_tipo = "total", recorte_valor = "total", numerador = o, denominador = i),
            t |> transmute(indicador = "femur_dias_operados_60", cod6, recorte_tipo = "total", recorte_valor = "total", numerador = d, denominador = o))
}

P <- bind_rows(
  ajustada("mort_60", ev_sim("todos"), py(JAN_SIM)),
  ajustada("mort_quedas_60", ev_sim("quedas"), py(JAN_SIM)),
  proporcao("mal_definidas_60", ev_sim("mal_definidas"), ev_sim("todos")),
  proporcao("obito_domicilio_60", ev_sim("domicilio"), ev_sim("todos")),
  ajustada("intern_60", ev_sih("todas"), py(JAN_SIH)),
  ajustada("fratura_femur_60", ev_sih("femur"), py(JAN_SIH)),
  # óbito hospitalar por fratura de fêmur: óbitos ÷ internações (mesma AIH), sem ajuste
  icsap_linhas(),
  fluxo_linhas(),
  femur_linhas(),
  proporcao("letalidade_femur_60", lc("femur_obitos") |> filter(cod6 %in% mestra$cod6) |> transmute(cod6, sexo, faixa, o = obitos),
            ev_sih("femur"))
) |> left_join(mestra[, c("cod6", "cod7")], by = "cod6") |> select(-cod6) |> relocate(cod7, .after = indicador)

# Conferências: na Paraíba toda a taxa ajustada = taxa bruta; recortes de sexo somam o total
pb <- P |> filter(recorte_tipo == "total") |> group_by(indicador) |>
  summarise(o = sum(numerador), den = sum(denominador), py = sum(pessoas_ano, na.rm = TRUE))
aj <- pb |> filter(py > 0)
stopifnot(all(abs(aj$den - aj$py) / aj$py < 1e-4))
stopifnot(pb$o[pb$indicador == "mort_60"] == 64606 - fora[["sim"]])
dir.create("data-raw/intermediario", showWarnings = FALSE)
write.csv(P |> select(-pessoas_ano), "data-raw/intermediario/painel2.csv", row.names = FALSE)
print(as.data.frame(pb))

# ---- Séries anuais da Paraíba: taxa bruta e ajustada por idade (padrão direto: população 60+ da PB em 2022) ----
ps <- lc("pop_serie"); w <- ps |> filter(ano == 2022) |> mutate(w = pop / sum(pop)) |> select(faixa, w)
serie <- function(eventos, col, mult, ult_def, ult) eventos |> rename(o = all_of(col)) |>
  inner_join(ps, by = c("ano", "faixa")) |> left_join(w, by = "faixa") |> filter(ano <= ult) |>
  group_by(ano) |> summarise(eventos = sum(o), pessoas = sum(pop),
                             taxa_bruta = round(sum(o) / sum(pop) * mult, 2),
                             taxa_ajustada = round(sum(w * o / pop) * mult, 2)) |>
  mutate(situacao = ifelse(ano > ult_def, "preliminar", "definitivo"))
ss <- lc("sim_serie"); hs <- lc("sih_serie")
dir.create("app/dados/series", recursive = TRUE, showWarnings = FALSE)
S <- list(mort_60 = serie(ss |> filter(variante == "todos"), "obitos", 1000, 2024, 2025),
          mort_quedas_60 = serie(ss |> filter(variante == "quedas"), "obitos", 1e5, 2024, 2025),
          intern_60 = serie(hs |> filter(variante == "todas"), "internacoes", 1000, 2025, 2025),
          fratura_femur_60 = serie(hs |> filter(variante == "femur"), "internacoes", 1e4, 2025, 2025))
for (i in names(S)) write.csv(S[[i]], paste0("app/dados/series/", i, ".csv"), row.names = FALSE)
print(S$mort_60); print(S$intern_60)

# ---- Principais causas (capítulos da CID-10) por território, 60+ -----------------------------------------
cap_nome <- c("I" = "Infecciosas e parasitárias", "II" = "Neoplasias (câncer)", "III" = "Sangue e imunidade",
  "IV" = "Endócrinas e metabólicas (inclui diabetes)", "V" = "Transtornos mentais", "VI" = "Sistema nervoso",
  "VII" = "Olho", "VIII" = "Ouvido", "IX" = "Aparelho circulatório", "X" = "Aparelho respiratório",
  "XI" = "Aparelho digestivo", "XII" = "Pele", "XIII" = "Osteomuscular", "XIV" = "Aparelho geniturinário",
  "XV" = "Gravidez e parto", "XVI" = "Perinatais", "XVII" = "Malformações", "XVIII" = "Causas mal definidas",
  "XIX" = "Lesões, fraturas e envenenamentos", "XX" = "Causas externas (quedas, acidentes, violências)",
  "XXI" = "Contatos com serviços de saúde", "XXII" = "Códigos especiais (inclui covid-19)")
romano <- c("I","II","III","IV","V","VI","VII","VIII","IX","X","XI","XII","XIII","XIV","XV","XVI","XVII","XVIII","XIX","XX","XXI","XXII")
cap_sim <- lc("sim_cap") |> mutate(r = sub("^Cap ", "", capitulo), fonte = "obitos")
cap_sih <- lc("sih_cap") |> mutate(r = romano[as.integer(sub("^Cap ", "", capitulo))], fonte = "internacoes")
cc <- bind_rows(cap_sim, cap_sih) |> filter(cod6 %in% mestra$cod6, n > 0) |>
  mutate(capitulo = paste0(r, " · ", cap_nome[r])) |> left_join(mestra[, c("cod6", "cod7", "macro", "regiao_saude")], by = "cod6")
stopifnot(!anyNA(cc$capitulo))
causas <- bind_rows(
  cc |> transmute(nivel = "municipio", cod = cod7, fonte, capitulo, n),
  cc |> group_by(nivel = "regiao", cod = sprintf("R%02d", regiao_saude), fonte, capitulo) |> summarise(n = sum(n), .groups = "drop"),
  cc |> group_by(nivel = "macro", cod = paste0("M", macro), fonte, capitulo) |> summarise(n = sum(n), .groups = "drop"),
  cc |> group_by(nivel = "uf", cod = "25", fonte, capitulo) |> summarise(n = sum(n), .groups = "drop"))
write.csv(causas, "app/dados/causas.csv", row.names = FALSE, fileEncoding = "UTF-8")
print(causas |> filter(nivel == "uf") |> group_by(fonte) |> mutate(pct = round(n / sum(n) * 100, 1)) |> arrange(fonte, -n) |> slice_head(n = 5) |> as.data.frame())
# Enquanto a extração municipal não estiver completa, mantém a visualização regional do TabNet.
if (!all(file.exists(arq_fl))) {
  # ---- Fluxo: onde os idosos de cada região de saúde internam (SIH-SUS 2023–2025) ----
  rcod <- function(x) sprintf("R%02d", as.integer(substr(x, 4, 5)))
  fl_loc <- lc("fluxo_local") |> transmute(estab, rh = rcod(regiao_hosp))
  fl <- lc("fluxo_resid") |> transmute(estab, rr = rcod(regiao_res), n) |> left_join(fl_loc, by = "estab")
  stopifnot(!anyNA(fl$rh))
  macro_de <- mestra |> distinct(r = sprintf("R%02d", regiao_saude), macro) |> (\(d) setNames(d$macro, d$r))()
  tot <- lc("fluxo_tot") |> transmute(rr = rcod(regiao_res), total = n)
  dest <- fl |> mutate(cat = case_when(rh == rr ~ "Na própria região de saúde",
                                       macro_de[rh] == macro_de[rr] ~ "Em outra região da mesma macro",
                                       TRUE ~ "Em outra macrorregião")) |>
    group_by(rr, cat) |> summarise(n = sum(n), .groups = "drop")
  fora <- tot |> left_join(fl |> group_by(rr) |> summarise(id = sum(n)), by = "rr") |>
    transmute(rr, cat = "Hospital não identificado na Paraíba (provável outro estado)", n = total - id)
  stopifnot(all(fora$n >= 0))
  base_fl <- bind_rows(dest, fora) |> mutate(macro = macro_de[rr])
  nomes_reg <- lc("fluxo_tot") |> transmute(rr = rcod(regiao_res), nome = sub("^[0-9]+ ", "", regiao_res))
  top <- fl |> filter(rh != rr) |> group_by(rr, rh) |> summarise(n = sum(n), .groups = "drop") |>
    left_join(nomes_reg |> rename(rh = rr, destino = nome), by = "rh")
  fluxo <- bind_rows(
    base_fl |> transmute(nivel = "regiao", cod = rr, tipo = "categoria", item = cat, n),
    base_fl |> group_by(nivel = "macro", cod = paste0("M", macro), tipo = "categoria", item = cat) |> summarise(n = sum(n), .groups = "drop"),
    base_fl |> group_by(nivel = "uf", cod = "25", tipo = "categoria", item = cat) |> summarise(n = sum(n), .groups = "drop"),
    top |> transmute(nivel = "regiao", cod = rr, tipo = "destino", item = destino, n),
    top |> mutate(macro = macro_de[rr]) |> group_by(nivel = "macro", cod = paste0("M", macro), tipo = "destino", item = destino) |>
      summarise(n = sum(n), .groups = "drop"))
  stopifnot(sum(fluxo$n[fluxo$nivel == "uf" & fluxo$tipo == "categoria"]) == sum(tot$total))
  write.csv(fluxo |> mutate(fonte = "tabnet"), "app/dados/fluxo.csv", row.names = FALSE, fileEncoding = "UTF-8")
  print(fluxo |> filter(nivel == "uf") |> mutate(pct = round(n / sum(n) * 100, 1)) |> as.data.frame())
  print(base_fl |> group_by(rr) |> mutate(pct = round(n / sum(n) * 100, 1)) |> filter(cat == "Na própria região de saúde") |> arrange(pct) |> as.data.frame())
}
cat("Painel 2: OK\n")
