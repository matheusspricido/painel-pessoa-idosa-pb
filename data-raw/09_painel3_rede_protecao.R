# Painel 3 — Rede de cuidados e proteção da pessoa idosa
# Fontes (TabNet/DATASUS, SIDRA/IBGE):
#   SINAN violência interpessoal/autoprovocada (sinannet/cnv/violepb), 60 e mais, município de RESIDÊNCIA
#   CNES profissionais (cnes/cnv/prid02pb) e equipes (cnes/cnv/equipepb), município do ESTABELECIMENTO
#   Censo 2022, SIDRA 9869 (moradores de ILPI) e 9514 (população 60+) — só Brasil, Nordeste e UF
# Denominadores: estimativas populacionais do MS (data-raw/referencia/tabnet_pop.csv, extraídas em 07).
# Saídas: data-raw/intermediario/painel3.csv; app/dados/violencia_perfil.csv; app/dados/ilpi_uf.csv;
#         app/dados/series/viol_notif_60.csv; referência bruta em data-raw/referencia/p3_*.csv
source("data-raw/tabnet.R")
suppressMessages({library(dplyr); library(tidyr); library(jsonlite)})
REF <- "data-raw/referencia/"
JAN_VIOL <- as.character(2022:2024)          # SINAN: 2022–2024 consolidados; 2025 "sujeito à revisão"
SERIE    <- as.character(2015:2025)
CNES_COMP <- NULL                             # competência do CNES: a mais recente disponível no TabNet
cod6 <- function(x) substr(x, 1, 6)
log_q <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
FX <- list("Faixa Etária" = "60 e mais")

extrai <- function() {
  o <- list()
  comp <- tn_formulario("cnes/cnv/prid02pb")$Arquivos$rotulo[1]
  o$cnes_comp <- data.frame(competencia = comp)
  # --- SINAN: total e lesão autoprovocada, por município × sexo (janela) ---
  v <- list()
  for (s in c("Masculino", "Feminino")) for (ap in c("todas", "Sim")) {
    log_q("SINAN", s, ap)
    f <- c(FX, list("Sexo" = s), if (ap == "Sim") list("Lesão Autoprov" = "Sim"))
    v[[paste(s, ap)]] <- tabnet("sinannet/cnv/violepb", "Município de residência", "Não ativa", "Freqüência", JAN_VIOL, f) |>
      mutate(sexo = ifelse(s == "Masculino", "homens", "mulheres"), parte = ifelse(ap == "Sim", "autoprovocada", "todas"))
  }
  o$viol <- bind_rows(v) |> transmute(cod6 = cod6(linha), sexo, parte, n = valor)
  # --- perfil das notificações (janela), por município: tipos, repetição, autor ---
  perfil <- c("Viol Física" = "Física", "Viol Psico/moral" = "Psicológica/moral", "Viol Negli/Aband" = "Negligência/abandono",
              "Viol Finan/Econo" = "Financeira/econômica", "Viol Sexual" = "Sexual", "Viol repetição" = "Violência de repetição",
              "Filha(a)" = "Autor: filho(a)", "Conjuge" = "Autor: cônjuge", "Cuidador(a)" = "Autor: cuidador(a)",
              "Lesão Autoprov" = "Lesão autoprovocada")
  p <- list()
  for (k in names(perfil)) {
    log_q("SINAN perfil", k)
    campo <- if (k == "Filha(a)") "Filha(a)" else k
    p[[k]] <- tabnet("sinannet/cnv/violepb", "Município de residência", "Não ativa", "Freqüência", JAN_VIOL,
                     c(FX, setNames(list("Sim"), campo))) |> mutate(item = perfil[[k]])
  }
  o$perfil <- bind_rows(p) |> transmute(cod6 = cod6(linha), item, n = valor)
  log_q("SINAN total (todas as notificações 60+)")
  o$viol_tot <- tabnet("sinannet/cnv/violepb", "Município de residência", "Não ativa", "Freqüência", JAN_VIOL, FX) |>
    transmute(cod6 = cod6(linha), n = valor)
  log_q("SINAN série PB")
  o$viol_serie <- tabnet("sinannet/cnv/violepb", "Ano da Notific", "Lesão Autoprov", "Freqüência", SERIE, FX) |>
    transmute(ano = as.integer(linha), autoprov = coluna, n = valor)
  # Brasil e Nordeste (mesma definição: vítima de 60+, por residência) para comparação
  log_q("SINAN série Brasil e Nordeste")
  o$viol_serie_br <- bind_rows(
    tabnet("sinannet/cnv/violebr", "Ano da Notific", "Lesão Autoprov", "Freqüência", SERIE, FX) |> mutate(local = "Brasil"),
    tabnet("sinannet/cnv/violebr", "Ano da Notific", "Lesão Autoprov", "Freqüência", SERIE,
           c(FX, list("Região de residência" = "2 Região Nordeste"))) |> mutate(local = "Nordeste"),
    tabnet("sinannet/cnv/violebr", "Ano da Notific", "Lesão Autoprov", "Freqüência", SERIE,
           c(FX, list("UF de residência" = "Paraíba"))) |> mutate(local = "Paraíba (base nacional)")) |>
    transmute(local, ano = as.integer(linha), autoprov = coluna, n = valor)
  log_q("População 60+ por região")
  o$pop_regiao <- tabnet("ibge/cnv/popsvs2024br", "Ano", "Região", "População residente", SERIE,
                         list("Faixa Etária 1" = c("60 a 69 anos", "70 a 79 anos", "80 anos e mais"))) |>
    transmute(ano = as.integer(linha), regiao = coluna, pop = valor)
  # --- CNES ---
  log_q("CNES geriatras", comp)
  o$geriatras <- tabnet("cnes/cnv/prid02pb", "Município", "Atende no SUS", "Quantidade", comp,
                        list("Ocupações em geral" = "Médico geriatra")) |> transmute(cod6 = cod6(linha), sus = coluna, n = valor)
  log_q("CNES Melhor em Casa")
  o$emad <- tabnet("cnes/cnv/equipepb", "Município", "Tipo da Equipe", "Quantidade", comp,
                   list("Tipo da Equipe" = c("22 EMAD - EQUIPE MULTIDISCIPLINAR DE ATENCAO DOMICILIAR TIPO I",
                                             "46 EMAD - EQUIPE MULTIDISCIPLINAR DE ATENCAO DOMICILIAR TIPO II",
                                             "23 EMAP - EQUIPE MULTIDISCIPLINAR DE APOIO"))) |>
    transmute(cod6 = cod6(linha), tipo = substr(coluna, 1, 7), n = valor)
  # --- Censo 2022: moradores de ILPI (9869) e população 60+ (9514), BR / NE / PB ---
  log_q("SIDRA ILPI")
  il <- fromJSON("https://apisidra.ibge.gov.br/values/t/9869/n3/25/n2/2/n1/1/v/13079/p/all/c2/6794/c58/95253,3520,95252,2503/c125/72486")[-1, ]
  pp <- fromJSON(paste0("https://apisidra.ibge.gov.br/values/t/9514/n3/25/n2/2/n1/1/v/93/p/all/c2/6794/",
                        "c287/93095,93096,93097,93098,49108,49109,60040,60041,6653/c286/113635"))[-1, ]
  o$ilpi <- data.frame(local = il$D1N, grupo = il$D5N, n = as.numeric(il$V))
  o$pop60_uf <- data.frame(local = pp$D1N, v = as.numeric(pp$V)) |> group_by(local) |> summarise(pop = sum(v)) |> as.data.frame()
  o
}

arqs <- c("cnes_comp", "viol", "perfil", "viol_tot", "viol_serie", "viol_serie_br", "pop_regiao", "geriatras", "emad", "ilpi", "pop60_uf")
x <- tryCatch(extrai(), error = function(e) { message("Extração do Painel 3 falhou: ", conditionMessage(e)); NULL })
if (is.null(x)) {
  f <- paste0(REF, "p3_", arqs, ".csv"); stopifnot("Sem fonte e sem extração anterior" = all(file.exists(f)))
  x <- lapply(f, function(a) read.csv(a, colClasses = c(cod6 = "character"), encoding = "UTF-8")); names(x) <- arqs
  message("AVISO: usando a extração anterior do Painel 3 guardada em ", REF)
} else for (a in arqs) write.csv(x[[a]], paste0(REF, "p3_", a, ".csv"), row.names = FALSE)

mestra <- read.csv(paste0(REF, "municipios_pb.csv"), colClasses = c(cod7 = "character", cod6 = "character"))
pop <- read.csv(paste0(REF, "tabnet_pop.csv"), colClasses = c(cod6 = "character")) |> filter(cod6 %in% mestra$cod6)
comp <- x$cnes_comp$competencia[1]

# ---- Conferências ----
vt <- x$viol |> filter(parte == "todas") |> summarise(n = sum(n)) |> pull(n)
ser <- sum(x$viol_serie$n[x$viol_serie$ano %in% as.integer(JAN_VIOL)])
cat("SINAN 60+ 2022–2024: por sexo (M+F) =", vt, "| total por município =", sum(x$viol_tot$n), "| série =", ser, "\n")
stopifnot(sum(x$viol_tot$n) == ser, vt <= ser, ser - vt <= 5)       # diferença = sexo ignorado/em branco
stopifnot(nrow(x$ilpi) == 12, nrow(x$pop60_uf) == 3)
stopifnot(x$ilpi$n[x$ilpi$local == "Paraíba" & x$ilpi$grupo == "Total"] == 1767, x$pop60_uf$pop[x$pop60_uf$local == "Paraíba"] == 615328)

# ---- Indicadores municipais (formato da base longa) ----
py_viol <- pop |> filter(ano %in% as.integer(JAN_VIOL)) |> group_by(cod6, sexo) |> summarise(py = sum(pop), .groups = "drop")
vi <- x$viol |> filter(cod6 %in% mestra$cod6) |> pivot_wider(names_from = parte, values_from = n, values_fill = 0) |>
  mutate(n = todas - autoprovocada) |> select(cod6, sexo, n)
vs <- py_viol |> left_join(vi, by = c("cod6", "sexo")) |> mutate(n = coalesce(n, 0))
vtot <- vs |> group_by(cod6) |> summarise(n = sum(n), py = sum(py))
p60_25 <- pop |> filter(ano == 2025) |> group_by(cod6) |> summarise(p = sum(pop))
ger <- x$geriatras |> filter(sus == "Sim", cod6 %in% mestra$cod6) |> select(cod6, g = n)
em  <- x$emad |> filter(substr(tipo, 1, 2) %in% c("22", "46"), cod6 %in% mestra$cod6) |> group_by(cod6) |> summarise(e = sum(n))
lin <- function(id, cod6, num, den, rt = "total", rv = "total")
  tibble(indicador = id, cod6 = cod6, recorte_tipo = rt, recorte_valor = rv, numerador = num, denominador = den)
P <- bind_rows(
  lin("viol_notif_60", vtot$cod6, vtot$n, vtot$py),
  lin("viol_notif_60", vs$cod6, vs$n, vs$py, "sexo", vs$sexo),
  p60_25 |> left_join(em, by = "cod6") |> mutate(tem = coalesce(e, 0) > 0) |> with(lin("melhor_em_casa_60", cod6, ifelse(tem, p, 0), p))
) |> left_join(mestra[, c("cod6", "cod7")], by = "cod6") |> select(-cod6) |> relocate(cod7, .after = indicador)
stopifnot(n_distinct(P$cod7[P$indicador == "melhor_em_casa_60"]) == 223, !anyNA(P$cod7))
write.csv(P, "data-raw/intermediario/painel3.csv", row.names = FALSE)
print(P |> filter(recorte_tipo == "total") |> group_by(indicador) |> summarise(n = sum(numerador), d = sum(denominador), com = sum(numerador > 0)) |> as.data.frame())
cat("EMAD (I+II) na PB:", sum(em$e), "em", nrow(em), "municípios; geriatras SUS:", sum(ger$g), "em", sum(ger$g > 0), "municípios; CNES", comp, "\n")

# ---- Perfil das notificações por território (janela) ----
pf <- bind_rows(x$perfil, x$viol_tot |> mutate(item = "Notificações (todas)")) |> filter(cod6 %in% mestra$cod6) |>
  left_join(mestra[, c("cod6", "cod7", "macro", "regiao_saude")], by = "cod6")
perfil <- bind_rows(
  pf |> transmute(nivel = "municipio", cod = cod7, item, n),
  pf |> group_by(nivel = "regiao", cod = sprintf("R%02d", regiao_saude), item) |> summarise(n = sum(n), .groups = "drop"),
  pf |> group_by(nivel = "macro", cod = paste0("M", macro), item) |> summarise(n = sum(n), .groups = "drop"),
  pf |> group_by(nivel = "uf", cod = "25", item) |> summarise(n = sum(n), .groups = "drop"))
write.csv(perfil, "app/dados/violencia_perfil.csv", row.names = FALSE, fileEncoding = "UTF-8")
print(perfil |> filter(nivel == "uf") |> as.data.frame())

# ---- Série PB: notificações de violência interpessoal e autoprovocada 60+ por 10 mil ----
ps <- read.csv(paste0(REF, "tabnet_pop_serie.csv")) |> group_by(ano) |> summarise(pop = sum(pop))
conta <- function(d) d |> group_by(local, ano) |> summarise(todas = sum(n), autoprov = sum(n[autoprov == "Sim"]), .groups = "drop") |>
  mutate(interpessoal = todas - autoprov)
pr <- x$pop_regiao |> filter(!grepl("Ignorado|Total", regiao))
popl <- bind_rows(ps |> mutate(local = "Paraíba"),
                  pr |> group_by(ano) |> summarise(pop = sum(pop)) |> mutate(local = "Brasil"),
                  pr |> filter(grepl("Nordeste", regiao)) |> group_by(ano) |> summarise(pop = sum(pop)) |> mutate(local = "Nordeste"))
sv <- bind_rows(conta(x$viol_serie |> mutate(local = "Paraíba")), conta(x$viol_serie_br |> filter(local != "Paraíba (base nacional)"))) |>
  inner_join(popl, by = c("local", "ano")) |>
  mutate(taxa_interpessoal = round(interpessoal / pop * 1e4, 2), taxa_autoprov = round(autoprov / pop * 1e4, 2),
         situacao = ifelse(ano >= 2025, "preliminar", "definitivo"))
# a Paraíba na base nacional deve bater com a base estadual
pbn <- conta(x$viol_serie_br |> filter(local == "Paraíba (base nacional)"))
dif <- sv |> filter(local == "Paraíba") |> inner_join(pbn, by = "ano") |> mutate(d = abs(todas.x - todas.y))
cat("Diferença PB base estadual × nacional (notificações/ano):", paste(dif$ano, dif$d, collapse = "; "), "\n")
stopifnot(all(dif$d[dif$ano %in% as.integer(JAN_VIOL)] <= 5))
stopifnot(all(popl |> filter(ano %in% as.integer(SERIE)) |> count(ano) |> pull(n) == 3))
write.csv(sv, "app/dados/series/viol_notif_60.csv", row.names = FALSE); print(sv |> filter(ano >= 2022) |> as.data.frame())
# referência para os cartões: taxa da janela 2022–2024
ref <- sv |> filter(ano %in% as.integer(JAN_VIOL), local != "Paraíba") |> group_by(local) |>
  summarise(valor = round(sum(interpessoal) / sum(pop) * 1e4, 2)) |> mutate(indicador = "viol_notif_60", periodo = "2022–2024")
# Censo Demográfico 2022, SIDRA 10089, variável 93, ambos os sexos.
# Controles por território obtidos na mesma tabulação dos municípios (03).
# O Nordeste é a grande região 2 e o Brasil é o nível 1; pessoa por residência.
# Grupos: 60+, 80+, 0–14 e 60+ rural resultam da soma das faixas quinquenais.
censo_br <- data.frame(
  local = c("Nordeste", "Brasil"),
  pop = c(54658515, 203080756), idosos = c(7914880, 32113490),
  idosos80 = c(1247253, 4586954), criancas = c(11550470, 40129261),
  idosos_rural = c(1928107, 4275020)
) |>
  transmute(local, pct_60 = 100 * idosos / pop, pct_80_idosos = 100 * idosos80 / idosos,
            indice_envelhecimento = 100 * idosos / criancas, pct_rural_60 = 100 * idosos_rural / idosos) |>
  tidyr::pivot_longer(-local, names_to = "indicador", values_to = "valor") |>
  mutate(periodo = "2022")
ref <- bind_rows(ref, censo_br)
write.csv(ref, "app/dados/referencia_br.csv", row.names = FALSE, fileEncoding = "UTF-8"); print(ref)

# ---- Referência em geriatria no SUS por macrorregião (quadro, não indicador) ----
gm <- mestra |> select(cod6, municipio, macro) |> left_join(p60_25, by = "cod6") |> left_join(ger, by = "cod6") |> mutate(g = coalesce(g, 0))
write.csv(gm |> group_by(macro) |> summarise(geriatras = sum(g), idosos = sum(p),
                                             municipios = paste(sprintf("%s (%d)", municipio[g > 0], g[g > 0]), collapse = "; ")),
          "app/dados/geriatras_macro.csv", row.names = FALSE, fileEncoding = "UTF-8")
print(read.csv("app/dados/geriatras_macro.csv"))

# ---- ILPI (Censo 2022), Brasil / Nordeste / Paraíba ----
il <- x$ilpi |> group_by(local) |> summarise(moradores = sum(n[grupo == "Total"]), idosos = sum(n[grupo != "Total"])) |>
  left_join(x$pop60_uf, by = "local") |> mutate(pct = round(idosos / pop * 100, 2))
write.csv(il, "app/dados/ilpi_uf.csv", row.names = FALSE, fileEncoding = "UTF-8"); print(il)
writeLines(toJSON(list(cnes = comp), auto_unbox = TRUE), "app/dados/competencias_p3.json")
cat("Painel 3: OK\n")
