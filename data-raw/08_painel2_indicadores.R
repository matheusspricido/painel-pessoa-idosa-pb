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

P <- bind_rows(
  ajustada("mort_60", ev_sim("todos"), py(JAN_SIM)),
  ajustada("mort_quedas_60", ev_sim("quedas"), py(JAN_SIM)),
  proporcao("mal_definidas_60", ev_sim("mal_definidas"), ev_sim("todos")),
  proporcao("obito_domicilio_60", ev_sim("domicilio"), ev_sim("todos")),
  ajustada("intern_60", ev_sih("todas"), py(JAN_SIH)),
  ajustada("fratura_femur_60", ev_sih("femur"), py(JAN_SIH))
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
cat("Painel 2: OK\n")
