# Base longa única do painel (esteira v2)
# Uma linha por: indicador × nível × território × recorte (tipo e valor), com numerador, denominador e valor.
# Saídas para o app (app/dados/):
#   catalogo.json      – fichas dos indicadores, na ordem do catálogo
#   territorios.csv    – municípios, regiões, macros e PB, com porte e hierarquia
#   ind/<id>.csv       – dados de cada indicador (lidos pelo app só quando o indicador é aberto)
#   municipios.csv     – colunas extras de tabela (cor ou raça, conceitos do C6, janela anterior)
#   versao.json
suppressMessages({library(dplyr); library(tidyr); library(jsonlite); library(yaml)})

mestra <- read.csv("data-raw/referencia/municipios_pb.csv", colClasses = c(cod7 = "character", cod6 = "character"))
pop    <- read.csv("data-raw/referencia/censo_pop.csv", colClasses = c(cod7 = "character"))
alf    <- read.csv("data-raw/referencia/censo_alf.csv", colClasses = c(cod7 = "character"))
cor    <- read.csv("data-raw/referencia/censo_cor.csv", colClasses = c(cod7 = "character"))
dom    <- read.csv("data-raw/referencia/censo_dom.csv", colClasses = c(cod7 = "character"))
p2     <- read.csv("data-raw/intermediario/painel2.csv", colClasses = c(cod7 = "character"))   # 08_painel2_indicadores.R
p3     <- read.csv("data-raw/intermediario/painel3.csv", colClasses = c(cod7 = "character"))   # 09_painel3_rede_protecao.R
aval   <- read.csv("data-raw/intermediario/aval_multidimensional.csv", colClasses = c(cod7 = "character", cod6 = "character"))
c6     <- read.csv("data-raw/entrada/v10_5A_c6_q1_2026.csv", colClasses = c(cod6 = "character")) |>
  inner_join(mestra[, c("cod6", "cod7")], by = "cod6")
stopifnot(nrow(c6) == 223, sum(c6$equipes) == 1682)

# ---- Catálogo ---------------------------------------------------------------------
fichas <- lapply(list.files("fichas", "\\.yml$", full.names = TRUE), yaml::read_yaml)
names(fichas) <- sapply(fichas, `[[`, "id")
# Fichas que dependem de um arquivo extraído à parte (ex.: ICSAP, microdados do SIH) só entram quando ele existe
fichas <- Filter(function(f) is.null(f$requer_arquivo) || file.exists(f$requer_arquivo), fichas)
fichas <- fichas[order(sapply(fichas, `[[`, "ordem"))]

# ---- Peças do Censo ----------------------------------------------------------------
g60 <- c("60-64", "65-69", "70-74", "75-79", "80-84", "85-89", "90-94", "95-99", "100+")
faixa3 <- function(g) case_when(g %in% c("60-64", "65-69") ~ "60–69", g %in% c("70-74", "75-79") ~ "70–79", TRUE ~ "80+")
popw <- pop |>
  group_by(cod7, sexo, situacao) |>
  summarise(total = sum(valor[grupo == "total"]), p0_14 = sum(valor[grupo %in% c("0-4", "5-9", "10-14")]),
            p60 = sum(valor[grupo %in% g60]), p80 = sum(valor[grupo %in% g60[5:9]]),
            p60_69 = sum(valor[grupo %in% g60[1:2]]), p70_79 = sum(valor[grupo %in% g60[3:4]]), .groups = "drop")
geral   <- function(d) d |> filter(sexo == "total", situacao == "total")
porsexo <- function(d) d |> filter(sexo != "total", situacao == "total")
porsit  <- function(d) d |> filter(sexo == "total", situacao != "total")
linha <- function(id, d, num, den, tipo = "total", valor = "total")
  tibble(indicador = id, cod7 = d$cod7, recorte_tipo = tipo, recorte_valor = valor, numerador = num, denominador = den)

L <- list()
# Proporção 60+, 80+ entre idosos, índice de envelhecimento: total, sexo, situação
for (spec in list(list("pct_60", "p60", "total"), list("pct_80_idosos", "p80", "p60"), list("indice_envelhecimento", "p60", "p0_14"))) {
  id <- spec[[1]]; n <- spec[[2]]; dn <- spec[[3]]
  a <- geral(popw); b <- porsexo(popw); s <- porsit(popw)
  L[[length(L) + 1]] <- linha(id, a, a[[n]], a[[dn]])
  L[[length(L) + 1]] <- linha(id, b, b[[n]], b[[dn]], "sexo", b$sexo)
  L[[length(L) + 1]] <- linha(id, s, s[[n]], s[[dn]], "situacao", s$situacao)
}
# Idosos na zona rural: total, sexo, faixa
rur <- popw |> filter(situacao %in% c("total", "rural")) |>
  pivot_longer(c(p60, p60_69, p70_79, p80), names_to = "faixa", values_to = "v") |>
  select(cod7, sexo, situacao, faixa, v) |> pivot_wider(names_from = situacao, values_from = v)
nome_faixa <- c(p60 = "total", p60_69 = "60–69", p70_79 = "70–79", p80 = "80+")
a <- rur |> filter(sexo == "total", faixa == "p60"); L[[length(L) + 1]] <- linha("pct_rural_60", a, a$rural, a$total)
b <- rur |> filter(sexo != "total", faixa == "p60"); L[[length(L) + 1]] <- linha("pct_rural_60", b, b$rural, b$total, "sexo", b$sexo)
f <- rur |> filter(sexo == "total", faixa != "p60"); L[[length(L) + 1]] <- linha("pct_rural_60", f, f$rural, f$total, "faixa_etaria", nome_faixa[f$faixa])

# Pretos e pardos 60+: total, sexo, faixa
corw <- cor |> mutate(faixa = faixa3(grupo)) |>
  group_by(cod7, sexo, faixa) |>
  summarise(num = sum(valor[cor %in% c("preta", "parda")]), den = sum(valor[cor == "total"]), .groups = "drop")
a <- corw |> filter(sexo == "total") |> group_by(cod7) |> summarise(num = sum(num), den = sum(den))
L[[length(L) + 1]] <- linha("pretos_pardos_60", a, a$num, a$den)
b <- corw |> filter(sexo != "total") |> group_by(cod7, sexo) |> summarise(num = sum(num), den = sum(den), .groups = "drop")
L[[length(L) + 1]] <- linha("pretos_pardos_60", b, b$num, b$den, "sexo", b$sexo)
f <- corw |> filter(sexo == "total")
L[[length(L) + 1]] <- linha("pretos_pardos_60", f, f$num, f$den, "faixa_etaria", f$faixa)

# Analfabetismo 60+: total, sexo, faixa (faixas da tabela 9542)
alfw <- alf |> pivot_wider(names_from = tipo, values_from = valor)
a <- alfw |> filter(sexo == "total") |> group_by(cod7) |> summarise(num = sum(nao_alfab), den = sum(pessoas))
L[[length(L) + 1]] <- linha("analfabetismo_60", a, a$num, a$den)
b <- alfw |> filter(sexo != "total") |> group_by(cod7, sexo) |> summarise(num = sum(nao_alfab), den = sum(pessoas), .groups = "drop")
L[[length(L) + 1]] <- linha("analfabetismo_60", b, b$num, b$den, "sexo", b$sexo)
f <- alfw |> filter(sexo == "total") |> mutate(faixa = sub("-", "–", faixa))
L[[length(L) + 1]] <- linha("analfabetismo_60", f, f$nao_alfab, f$pessoas, "faixa_etaria", f$faixa)

# Moram sós (domicílios unipessoais com responsável 60+): total, sexo do responsável
domw <- dom |> pivot_wider(names_from = tipo, values_from = valor)
a <- domw |> filter(sexo == "total"); L[[length(L) + 1]] <- linha("unipessoal_60", a, a$dom_resp60_unipessoal, a$dom_resp60)
b <- domw |> filter(sexo != "total"); L[[length(L) + 1]] <- linha("unipessoal_60", b, b$dom_resp60_unipessoal, b$dom_resp60, "sexo", b$sexo)

# Avaliação multidimensional: total e sexo. Denominador = estimativa populacional do Ministério da Saúde de 2025
# (a mais recente; as duas janelas, out/2024–set/2025 e out/2025–set/2026, ficam majoritariamente em 2025–2026).
# Cumpre a regra 3 (denominador do ano do registro) — antes era o Censo 2022 fixo.
ANO_DEN_AVAL <- 2025
pms <- read.csv("data-raw/referencia/tabnet_pop.csv", colClasses = c(cod6 = "character")) |>
  filter(ano == ANO_DEN_AVAL) |> group_by(cod6, sexo) |> summarise(p = sum(pop), .groups = "drop") |>
  pivot_wider(names_from = sexo, values_from = p) |> left_join(mestra[, c("cod6", "cod7")], by = "cod6")
stopifnot(nrow(pms) == 223, !anyNA(pms$cod7))
av <- aval |> select(-denominador) |> left_join(pms |> transmute(cod7, den_h = homens, den_m = mulheres, denominador = homens + mulheres), by = "cod7")
L[[length(L) + 1]] <- linha("aval_multidimensional", av, av$numerador, av$denominador)
L[[length(L) + 1]] <- bind_rows(linha("aval_multidimensional", av, av$homens, av$den_h, "sexo", "homens"),
                                linha("aval_multidimensional", av, av$mulheres, av$den_m, "sexo", "mulheres"))
# C6: total
L[[length(L) + 1]] <- linha("c6_otimo_bom", c6, c6$otimo + c6$bom, c6$equipes)

# Painel 2 (SIM e SIH, calculado em 08_painel2_indicadores.R): total e sexo
L[[length(L) + 1]] <- as_tibble(p2)
L[[length(L) + 1]] <- as_tibble(p3)

mun <- bind_rows(L)
# Período: o padrão de cada indicador vem da ficha (periodos[1]); a avaliação multidimensional tem também a janela anterior
per_padrao <- sapply(fichas, function(f) if (length(f$periodos)) f$periodos[[1]] else f$competencia)
mun$periodo <- unname(per_padrao[mun$indicador])
stopifnot(per_padrao[["aval_multidimensional"]] == "out/2025–set/2026")
mun <- bind_rows(mun, tibble(indicador = "aval_multidimensional", cod7 = aval$cod7, recorte_tipo = "total", recorte_valor = "total",
                             numerador = av$numerador_janela_anterior, denominador = av$denominador, periodo = "out/2024–set/2025"))
# Períodos anuais (12_anual_municipios.R): total, ano a ano, para escolher o período no painel
if (file.exists("data-raw/intermediario/anual.csv")) {
  an <- read.csv("data-raw/intermediario/anual.csv", colClasses = c(cod7 = "character"), encoding = "UTF-8") |>
    filter(indicador %in% names(fichas))
  mun <- bind_rows(mun, as_tibble(an))
}
# Vacina contra influenza (14_vacina_influenza_indicador.R): anos civis, período padrão = último ano completo
if (file.exists("data-raw/intermediario/vacina.csv") && "vacina_influenza_60" %in% names(fichas)) {
  vc <- read.csv("data-raw/intermediario/vacina.csv", colClasses = c(cod7 = "character", periodo = "character"), encoding = "UTF-8")
  pad <- readLines("data-raw/intermediario/vacina_padrao.txt")
  per_padrao[["vacina_influenza_60"]] <- pad; fichas$vacina_influenza_60$periodos <- list(pad)
  fichas$vacina_influenza_60$competencia <- paste0(pad, " (ano civil; outros anos no seletor de período)")
  mun <- bind_rows(mun |> filter(indicador != "vacina_influenza_60"), as_tibble(vc))
}
# Indicadores de fontes avulsas (scripts 15+): data-raw/intermediario/extra_<fonte>.csv, com o período em cada linha;
# o período padrão vem de extra_<fonte>_padrao.txt (ou do primeiro período do arquivo)
for (f in list.files("data-raw/intermediario", "^extra_[a-z0-9_]+\\.csv$", full.names = TRUE)) {
  ex <- read.csv(f, colClasses = c(cod7 = "character", periodo = "character"), encoding = "UTF-8") |> filter(indicador %in% names(fichas))
  if (!nrow(ex)) next
  pf <- sub("\\.csv$", "_padrao.txt", f); pad <- if (file.exists(pf)) readLines(pf)[1] else ex$periodo[1]
  for (i in unique(ex$indicador)) { per_padrao[[i]] <- pad; fichas[[i]]$periodos <- list(pad); fichas[[i]]$competencia <- pad }
  mun <- bind_rows(mun |> filter(!indicador %in% unique(ex$indicador)), as_tibble(ex))
}
stopifnot(all(sort(unique(mun$indicador)) == sort(names(fichas))))
stopifnot(!anyNA(mun$numerador), !anyNA(mun$denominador), all(mun$denominador >= 0), all(mun$numerador >= 0))
# Denominador zero (ex.: município sem população rural): valor "não se aplica", nunca zero (regra 6)
sem_den <- mun |> filter(denominador == 0)
if (nrow(sem_den)) { cat("Recortes sem denominador (valor não se aplica):\n"); print(as.data.frame(sem_den)) }
# Proporções do Censo nunca passam de 100%; nos indicadores de serviço isso pode ocorrer porque o
# denominador é o Censo 2022 (população de 2022 contra registros de 2025–26) — fica sinalizado, não é erro.
tipo_ind <- sapply(mun$indicador, function(i) fichas[[i]]$tipo)
stopifnot(all(mun$numerador <= mun$denominador | mun$indicador == "indice_envelhecimento" | mun$denominador == 0 | tipo_ind %in% c("servico", "protecao", "media")))
acima <- mun |> filter(numerador > denominador, tipo_ind == "servico")
if (nrow(acima)) { cat("Serviço acima de 100% (denominador Censo 2022 desatualizado):\n"); print(as.data.frame(acima)) }

# ---- Validação: recortes aditivos somam o total ----------------------------------------
tot <- mun |> filter(recorte_tipo == "total") |> select(indicador, cod7, periodo, n0 = numerador, d0 = denominador)
soma <- mun |> filter(recorte_tipo != "total") |> group_by(indicador, cod7, periodo, recorte_tipo) |>
  summarise(n = sum(numerador), d = sum(denominador), .groups = "drop") |> left_join(tot, by = c("indicador", "cod7", "periodo"))
falhas <- soma |> filter(n != n0 | abs(d - d0) > 0.01)   # denominadores padronizados têm casas decimais
if (nrow(falhas)) { print(head(falhas)); stop("Recortes não somam o total") }
# Totais de controle (PLANILHA MÃE v10 e Censo)
ctrl <- mun |> filter(recorte_tipo == "total", periodo == per_padrao[indicador]) |> group_by(indicador) |> summarise(n = sum(numerador), d = sum(denominador))
chk <- function(id, n, d) stopifnot(ctrl$n[ctrl$indicador == id] == n, ctrl$d[ctrl$indicador == id] == d)
chk("pct_60", 615328, 3974687); chk("aval_multidimensional", 105409, sum(av$denominador)); chk("c6_otimo_bom", 1463, 1682)
chk("unipessoal_60", 95576, 373407); chk("analfabetismo_60", 229183, 615328); chk("pretos_pardos_60", 367412, 615328)
chk("mal_definidas_60", 3419, 64598); chk("obito_domicilio_60", 19664, 64598)
stopifnot(ctrl$n[ctrl$indicador == "mort_60"] == 64598, ctrl$n[ctrl$indicador == "intern_60"] == 203124)
stopifnot(ctrl$n[ctrl$indicador == "viol_notif_60"] == 463)
chk("letalidade_femur_60", 159, 4722)

# ---- Territórios e porte ---------------------------------------------------------------
popmun <- geral(popw) |> select(cod7, pop_total = total)
porte <- function(p) cut(p, c(0, 5000, 10000, 20000, 50000, Inf), right = FALSE,
                         labels = c("até 5 mil", "5 a 10 mil", "10 a 20 mil", "20 a 50 mil", "50 mil ou mais"))
mestra <- mestra |> left_join(popmun, by = "cod7") |> mutate(porte = as.character(porte(pop_total)))
terr <- bind_rows(
  mestra |> transmute(nivel = "municipio", cod = cod7, nome = municipio, macro, regiao_saude, regiao_saude_nome, porte, pop_total),
  mestra |> group_by(regiao_saude, regiao_saude_nome, macro) |> summarise(pop_total = sum(pop_total), .groups = "drop") |>
    transmute(nivel = "regiao", cod = sprintf("R%02d", regiao_saude), nome = regiao_saude_nome, macro, regiao_saude, regiao_saude_nome, porte = NA, pop_total),
  mestra |> group_by(macro) |> summarise(pop_total = sum(pop_total)) |>
    transmute(nivel = "macro", cod = paste0("M", macro), nome = paste("Macrorregião", macro), macro, regiao_saude = NA, regiao_saude_nome = NA, porte = NA, pop_total),
  tibble(nivel = "uf", cod = "25", nome = "Paraíba", macro = NA, regiao_saude = NA, regiao_saude_nome = NA, porte = NA, pop_total = sum(mestra$pop_total))
)
print(table(mestra$porte))

# ---- Agregação por nível (soma dos numeradores ÷ soma dos denominadores) ---------------
m <- mun |> left_join(mestra |> select(cod7, macro, regiao_saude), by = "cod7")
agrega <- function(d, nivel, chave) d |> group_by(indicador, periodo, recorte_tipo, recorte_valor, cod = chave(d)) |>
  summarise(numerador = sum(numerador), denominador = sum(denominador), .groups = "drop") |> mutate(nivel = nivel)
base <- bind_rows(
  m |> transmute(indicador, periodo, nivel = "municipio", cod = cod7, recorte_tipo, recorte_valor, numerador, denominador),
  agrega(m, "regiao", function(d) sprintf("R%02d", d$regiao_saude)),
  agrega(m, "macro", function(d) paste0("M", d$macro)),
  agrega(m, "uf", function(d) rep("25", nrow(d)))
)
mult <- sapply(fichas, function(f) if (is.null(f$multiplicador)) 100 else f$multiplicador)
pct  <- sapply(fichas, function(f) is.null(f$unidade) || f$unidade == "%")
base <- base |> mutate(valor = ifelse(denominador > 0, numerador / denominador * mult[indicador], NA))

# ---- Referência alcançável (Achievable Benchmarks of Care, Kiefe et al. 1998; Weissman et al. 1999) ----------
# Só nos indicadores de proporção com direção clara (ficha: referencia$abc = "maior" ou "menor"). Período padrão,
# total, municípios. Fração ajustada (x+1)/(d+2) para não premiar município pequeno; ordena; acumula até ≥ 10% do
# denominador da PB; benchmark = soma dos numeradores ÷ soma dos denominadores desse grupo.
for (i in names(fichas)) {
  dir <- fichas[[i]]$referencia$abc; if (is.null(dir)) next
  x <- base |> filter(indicador == i, nivel == "municipio", recorte_tipo == "total", periodo == per_padrao[[i]], denominador > 0)
  x$apf <- (x$numerador + 1) / (x$denominador + 2)
  x <- x[order(if (dir == "maior") -x$apf else x$apf), ]
  k <- which(cumsum(x$denominador) >= 0.1 * sum(x$denominador))[1]
  g <- x[seq_len(k), ]
  fichas[[i]]$referencia$abc_valor <- round(sum(g$numerador) / sum(g$denominador) * mult[[i]], 2)
  fichas[[i]]$referencia$abc_n <- nrow(g)
  fichas[[i]]$referencia$abc_periodo <- per_padrao[[i]]
  cat("ABC", i, dir, ":", fichas[[i]]$referencia$abc_valor, "(", nrow(g), "municípios )\n")
}

# ---- Meta oficial (só onde existe: ficha referencia$meta_valor) — quantos municípios atingem no período padrão ----
for (i in names(fichas)) {
  mv <- fichas[[i]]$referencia$meta_valor; if (is.null(mv)) next
  x <- base |> filter(indicador == i, nivel == "municipio", recorte_tipo == "total", periodo == per_padrao[[i]], denominador > 0)
  fichas[[i]]$referencia$meta_n <- sum(x$valor >= mv); fichas[[i]]$referencia$meta_total <- nrow(x)
  fichas[[i]]$referencia$meta_periodo <- per_padrao[[i]]
  cat("Meta", i, ":", sum(x$valor >= mv), "de", nrow(x), "municípios atingem", mv, "\n")
}

# Selos: instável (indicadores de serviço com menos de 20 eventos no município); soma de pessoas únicas
base <- base |> mutate(
  instavel = sapply(indicador, function(i) fichas[[i]]$tipo == "servico" && !isFALSE(fichas[[i]]$selo_instavel)) &
             nivel == "municipio" & numerador < 20,
  nota = case_when(indicador == "aval_multidimensional" & nivel != "municipio" ~ "soma dos municípios",
                   !is.na(valor) & valor > 100 & pct[indicador] ~ ifelse(indicador == "vacina_influenza_60", "acima de 100%: estimativa populacional do MS abaixo da população real ou vacinação de quem não mora no município", "acima de 100%: denominador do Censo 2022 desatualizado"),
                   is.na(valor) ~ "não se aplica (denominador zero)",
                   TRUE ~ "")
)

# ---- Saídas ---------------------------------------------------------------------------------
dir.create("app/dados/ind", recursive = TRUE, showWarnings = FALSE)
unlink(c("app/dados/indicadores.csv", "app/dados/fichas.json", list.files("app/dados/ind", full.names = TRUE)))
for (i in names(fichas)) write.csv(base[base$indicador == i, -1] |> mutate(valor = round(valor, 4)),
                                   file.path("app/dados/ind", paste0(i, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(terr, "app/dados/territorios.csv", row.names = FALSE, fileEncoding = "UTF-8")
writeLines(toJSON(fichas, auto_unbox = TRUE, pretty = TRUE), "app/dados/catalogo.json", useBytes = TRUE)

# Séries estaduais (só existem para a Paraíba nas entradas atuais)
dir.create("app/dados/series", recursive = TRUE, showWarnings = FALSE)
sm <- read.csv("data-raw/entrada/v10_5B_serie_mensal_pb.csv")
ano <- substr(sm$competencia, 1, 4)
stopifnot(sum(sm$procedimentos[ano == "2024"]) == 69406, sum(sm$pessoas_mes[ano == "2024"]) == 59871,
          sum(sm$procedimentos[ano == "2025"]) == 139983, sum(sm$pessoas_mes[ano == "2025"]) == 126211,
          sum(sm$procedimentos[ano == "2026"]) == 128431, sum(sm$pessoas_mes[ano == "2026"]) == 115800)
write.csv(sm, "app/dados/series/aval_multidimensional.csv", row.names = FALSE)
cs <- read.csv("data-raw/entrada/v10_5A_c6_serie_pb.csv")
stopifnot(all(cs$otimo + cs$bom + cs$suficiente + cs$regular == cs$equipes),
          cs$otimo[3] == sum(c6$otimo), cs$bom[3] == sum(c6$bom), cs$suficiente[3] == sum(c6$suficiente), cs$regular[3] == sum(c6$regular))
write.csv(cs, "app/dados/series/c6_otimo_bom.csv", row.names = FALSE)

# Extras de tabela por município
corx <- cor |> filter(sexo == "total") |> group_by(cod7, cor) |> summarise(v = sum(valor), .groups = "drop") |>
  pivot_wider(names_from = cor, values_from = v, names_prefix = "p60_")
extras <- mestra |> select(cod7) |>
  left_join(corx |> select(cod7, p60_branca, p60_preta, p60_parda, p60_amarela, p60_indigena), by = "cod7") |>
  left_join(aval |> select(cod7, aval_janela_anterior = numerador_janela_anterior), by = "cod7") |>
  left_join(c6 |> select(cod7, c6_otimo = otimo, c6_bom = bom, c6_suficiente = suficiente, c6_regular = regular), by = "cod7")
write.csv(extras, "app/dados/municipios.csv", row.names = FALSE, fileEncoding = "UTF-8")
file.copy("data-raw/referencia/malha_municipios_pb_ibge_minima.geojson", "app/dados/malha_pb.geojson", overwrite = TRUE)
writeLines(toJSON(list(versao = readLines("VERSION")[1],
                       gerado_em = format(Sys.time(), "%d/%m/%Y", tz = "America/Fortaleza")), auto_unbox = TRUE),
           "app/dados/versao.json")

cat("Base longa:", nrow(base), "linhas;", length(fichas), "indicadores\n")
print(base |> filter(nivel == "uf") |> transmute(indicador, recorte_tipo, recorte_valor, valor = round(valor, 1)) |> as.data.frame())
