# Extração do Censo Demográfico 2022 (IBGE/SIDRA) para os 223 municípios da PB, com recortes
# Saídas (data-raw/referencia/):
#   censo_pop.csv   – população por município × sexo × situação do domicílio × grupo de idade (tabela 10089)
#   censo_alf.csv   – pessoas 60+ e não alfabetizadas por município × sexo × faixa (tabela 9542)
#   censo_cor.csv   – pessoas 60+ por município × sexo × faixa × cor ou raça (tabela 9606)
#   censo_dom.csv   – domicílios com responsável 60+, total e unipessoais, por sexo do responsável (tabela 9879)
# Cada consulta é guardada em data-raw/brutos/ com a data, para auditoria.
suppressMessages({library(jsonlite); library(dplyr); library(tidyr)})

api  <- "https://apisidra.ibge.gov.br/values"
terr <- "/n6/in%20n3%2025"
dir.create("data-raw/brutos", showWarnings = FALSE, recursive = TRUE)

options(timeout = 180)
sidra <- function(nome, t, resto) {
  x <- NULL
  for (tentativa in 1:3) {                                  # a API do IBGE às vezes demora: tenta 3 vezes
    x <- tryCatch(fromJSON(paste0(api, "/t/", t, terr, resto)), error = function(e) { message("SIDRA ", t, ": ", conditionMessage(e)); NULL })
    if (!is.null(x)) break
    Sys.sleep(20 * tentativa)
  }
  if (is.null(x)) stop("SIDRA indisponível para a tabela ", t)
  writeLines(toJSON(x, auto_unbox = TRUE), sprintf("data-raw/brutos/sidra_%s_%s.json", nome, format(Sys.Date(), "%Y%m%d")))
  hdr <- x[1, ]; x <- x[-1, ]; names(x) <- as.character(hdr)
  stopifnot(!any(x$Valor %in% c("X", "..", "...")))        # sigilo/indisponível: parar e decidir
  x$valor <- suppressWarnings(as.numeric(x$Valor)); x$valor[x$Valor == "-"] <- 0
  stopifnot(!anyNA(x$valor))
  x
}
sexo_cod <- function(s) recode(s, "Total" = "total", "Homens" = "homens", "Mulheres" = "mulheres")

# O Censo 2022 é definitivo: se o SIDRA estiver fora do ar, usa a última extração conferida do repositório
extraiu <- tryCatch({
# 1) População por sexo × situação × idade (10089) -------------------------------
grupos <- c("1140" = "0-4", "1141" = "5-9", "1142" = "10-14", "1152" = "60-64", "1153" = "65-69", "1154" = "70-74",
            "1155" = "75-79", "6802" = "80-84", "6803" = "85-89", "92963" = "90-94", "92964" = "95-99", "92965" = "100+",
            "95253" = "total")
pop <- sidra("10089_pop_situacao", 10089, paste0("/v/93/p/2022/c2/all/c58/", paste(names(grupos), collapse = ","),
                                                 "/c2661/32776/c1/all"))
pop <- pop |> transmute(cod7 = `Município (Código)`, sexo = sexo_cod(Sexo),
                        situacao = recode(`Situação do domicílio`, "Total" = "total", "Urbana" = "urbana", "Rural" = "rural"),
                        grupo = grupos[`Grupo de idade (Código)`], valor)
stopifnot(nrow(pop) == 223 * 3 * 3 * length(grupos))
write.csv(pop, "data-raw/referencia/censo_pop.csv", row.names = FALSE)

# 2) Alfabetização 60+ (9542): idades 60–64 uma a uma, 65+, 75+, 80+ ------------------
alf <- sidra("9542_alfabetizacao", 9542,
             "/v/950/p/2022/c59/93024,1024/c2/all/c86/95251/c287/6613,6614,6615,6616,6617,3000,9486,113623")
alf <- alf |> transmute(cod7 = `Município (Código)`, sexo = sexo_cod(Sexo),
                        tipo = ifelse(`Alfabetização (Código)` == "93024", "pessoas", "nao_alfab"),
                        idade = `Idade (Código)`, valor) |>
  pivot_wider(names_from = idade, values_from = valor) |>
  transmute(cod7, sexo, tipo,
            `60-64` = `6613` + `6614` + `6615` + `6616` + `6617`,
            `65-74` = `3000` - `9486`, `75-79` = `9486` - `113623`, `80+` = `113623`) |>
  pivot_longer(c(`60-64`, `65-74`, `75-79`, `80+`), names_to = "faixa", values_to = "valor")
stopifnot(all(alf$valor >= 0))
write.csv(alf, "data-raw/referencia/censo_alf.csv", row.names = FALSE)

# 3) Cor ou raça 60+ (9606) ---------------------------------------------------------
idade_9606 <- c("93095" = "60-64", "93096" = "65-69", "93097" = "70-74", "93098" = "75-79", "49108" = "80-84",
                "49109" = "85-89", "60040" = "90-94", "60041" = "95-99", "6653" = "100+")
cor <- sidra("9606_cor_raca", 9606, paste0("/v/93/p/2022/c86/all/c2/all/c287/", paste(names(idade_9606), collapse = ",")))
cor <- cor |> transmute(cod7 = `Município (Código)`, sexo = sexo_cod(Sexo),
                        cor = tolower(iconv(`Cor ou raça`, to = "ASCII//TRANSLIT")),
                        grupo = idade_9606[`Idade (Código)`], valor)
write.csv(cor, "data-raw/referencia/censo_cor.csv", row.names = FALSE)

# 4) Domicílios com responsável 60+ (9879), por sexo do responsável --------------------
dom <- sidra("9879_domicilios", 9879,
             "/v/800/p/2022/c460/45902,12076/c68/9902/c11561/all/c12237/104570/c11562/72598")
dom <- dom |> transmute(cod7 = `Município (Código)`,
                        sexo = recode(`Sexo da pessoa responsável pelo domicílio`, "Total" = "total", "Homens" = "homens", "Mulheres" = "mulheres"),
                        tipo = ifelse(`Espécie de unidade doméstica (Código)` == "45902", "dom_resp60", "dom_resp60_unipessoal"), valor)
write.csv(dom, "data-raw/referencia/censo_dom.csv", row.names = FALSE)
TRUE
}, error = function(e) { message("Extração do SIDRA falhou: ", conditionMessage(e)); FALSE })

if (!extraiu) {
  arqs <- sprintf("data-raw/referencia/censo_%s.csv", c("pop", "alf", "cor", "dom"))
  stopifnot("Sem SIDRA e sem extração anterior no repositório" = all(file.exists(arqs)))
  le <- function(a) read.csv(a, colClasses = c(cod7 = "character"), encoding = "UTF-8")
  pop <- le(arqs[1]); alf <- le(arqs[2]); cor <- le(arqs[3]); dom <- le(arqs[4])
  message("AVISO: usando a extração anterior do Censo 2022 guardada em data-raw/referencia/ (conferências abaixo continuam valendo)")
}

# Conferências cruzadas ---------------------------------------------------------------
p60 <- pop |> filter(sexo == "total", situacao == "total", !grupo %in% c("0-4", "5-9", "10-14", "total")) |> summarise(v = sum(valor))
stopifnot(p60$v == 615328)                                                            # total 60+ (v10 e tabela 9514)
stopifnot(sum(alf$valor[alf$sexo == "total" & alf$tipo == "pessoas"]) == 615328)
stopifnot(sum(cor$valor[cor$sexo == "total" & cor$cor == "total"]) == 615328)
chk <- pop |> filter(grupo == "total") |> pivot_wider(names_from = situacao, values_from = valor)
stopifnot(all(chk$urbana + chk$rural == chk$total))                                  # urbana + rural = total
chk <- pop |> filter(situacao == "total") |> pivot_wider(names_from = sexo, values_from = valor)
stopifnot(all(chk$homens + chk$mulheres == chk$total))                               # homens + mulheres = total
chk <- dom |> pivot_wider(names_from = sexo, values_from = valor)
stopifnot(all(chk$homens + chk$mulheres == chk$total))
stopifnot(sum(dom$valor[dom$sexo == "total" & dom$tipo == "dom_resp60"]) == 373407)
cat("Censo 2022 PB com recortes: OK\n")
