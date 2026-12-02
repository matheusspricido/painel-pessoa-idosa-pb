# Extração do Censo Demográfico 2022 (IBGE/SIDRA) para os 223 municípios da PB
# Saída: data-raw/referencia/censo2022_pb_municipios.csv (uma linha por município)
# Cada consulta é guardada em data-raw/brutos/ com a data, para auditoria.
suppressMessages({library(jsonlite); library(dplyr); library(tidyr)})

api <- "https://apisidra.ibge.gov.br/values"
terr <- "/n6/in%20n3%2025"            # municípios da UF 25 (Paraíba)
dir.create("data-raw/brutos", showWarnings = FALSE, recursive = TRUE)

sidra <- function(nome, caminho) {
  url <- paste0(api, "/t/", caminho$t, terr, caminho$resto)
  x <- fromJSON(url)
  arq <- sprintf("data-raw/brutos/sidra_%s_%s.json", nome, format(Sys.Date(), "%Y%m%d"))
  writeLines(toJSON(x, auto_unbox = TRUE), arq)
  hdr <- x[1, ]; x <- x[-1, ]
  names(x) <- as.character(hdr)
  x$valor <- suppressWarnings(as.numeric(x$Valor))   # "-" (zero) e "X" (sigilo) viram NA
  x$valor[x$Valor == "-"] <- 0
  stopifnot(!any(x$Valor %in% c("X", "..", "...")))  # sigilo ou indisponível: parar e decidir
  x
}

# 1) População por idade (tabela 9514) -------------------------------------------
idade_cod <- c(total = "100362", a0_4 = "93070", a5_9 = "93084", a10_14 = "93085",
               a60_64 = "93095", a65_69 = "93096", a70_74 = "93097", a75_79 = "93098",
               a80_84 = "49108", a85_89 = "49109", a90_94 = "60040", a95_99 = "60041", a100 = "6653")
pop <- sidra("9514_idade", list(t = 9514, resto = paste0("/v/93/p/2022/c2/all/c286/113635/c287/",
                                                          paste(idade_cod, collapse = ","))))
pop <- pop |>
  transmute(cod7 = `Município (Código)`, sexo = Sexo,
            faixa = names(idade_cod)[match(`Idade (Código)`, idade_cod)], valor) |>
  pivot_wider(names_from = c(faixa), values_from = valor) |>
  mutate(p0_14 = a0_4 + a5_9 + a10_14,
         p60 = a60_64 + a65_69 + a70_74 + a75_79 + a80_84 + a85_89 + a90_94 + a95_99 + a100,
         p65 = p60 - a60_64,
         p80 = a80_84 + a85_89 + a90_94 + a95_99 + a100)
pop_tot <- pop |> filter(sexo == "Total") |> select(cod7, pop_total = total, p0_14, p60, p65, p80)
pop_sx  <- pop |> filter(sexo != "Total") |> select(cod7, sexo, p60) |>
  pivot_wider(names_from = sexo, values_from = p60) |> rename(p60_homens = Homens, p60_mulheres = Mulheres)

# 2) Alfabetização 60+ (tabela 9542) ---------------------------------------------
alf <- sidra("9542_alfabetizacao", list(t = 9542, resto =
  "/v/950/p/2022/c59/93024,1024/c2/6794/c86/95251/c287/6613,6614,6615,6616,6617,3000"))
alf <- alf |>
  mutate(cod7 = `Município (Código)`, tipo = ifelse(`Alfabetização (Código)` == "93024", "p60_15mais", "p60_nao_alfab")) |>
  group_by(cod7, tipo) |> summarise(valor = sum(valor), .groups = "drop") |>
  pivot_wider(names_from = tipo, values_from = valor)

# 3) Cor ou raça 60+ (tabela 9606) -----------------------------------------------
idade60 <- idade_cod[c("a60_64","a65_69","a70_74","a75_79","a80_84","a85_89","a90_94","a95_99","a100")]
cor <- sidra("9606_cor_raca", list(t = 9606, resto = paste0("/v/93/p/2022/c86/all/c2/6794/c287/",
                                                             paste(idade60, collapse = ","))))
cor <- cor |>
  mutate(cod7 = `Município (Código)`, cor = paste0("p60_", tolower(iconv(`Cor ou raça`, to = "ASCII//TRANSLIT")))) |>
  group_by(cod7, cor) |> summarise(valor = sum(valor), .groups = "drop") |>
  pivot_wider(names_from = cor, values_from = valor)

# 4) Domicílios com responsável 60+ (tabela 9879) ---------------------------------
dom <- sidra("9879_domicilios", list(t = 9879, resto =
  "/v/800/p/2022/c460/45902,12076/c68/9902/c11561/100679/c12237/104570/c11562/72598"))
dom <- dom |>
  transmute(cod7 = `Município (Código)`,
            tipo = ifelse(`Espécie de unidade doméstica (Código)` == "45902", "dom_resp60", "dom_resp60_unipessoal"), valor) |>
  pivot_wider(names_from = tipo, values_from = valor)

# Junta e confere ------------------------------------------------------------------
censo <- pop_tot |> left_join(pop_sx, by = "cod7") |> left_join(alf, by = "cod7") |>
  left_join(cor, by = "cod7") |> left_join(dom, by = "cod7")

stopifnot(nrow(censo) == 223, !anyDuplicated(censo$cod7), !anyNA(censo))
stopifnot(sum(censo$p60) == 615328)                                   # total 60+ da v10
stopifnot(all(censo$p60_homens + censo$p60_mulheres == censo$p60))
stopifnot(all(censo$p60_15mais == censo$p60))                         # 60+ da tabela de alfabetização = 60+ da 9514
stopifnot(all(censo$p60_total == censo$p60))                          # idem, tabela de cor ou raça

write.csv(censo, "data-raw/referencia/censo2022_pb_municipios.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("Censo 2022 PB: ", nrow(censo), "municípios; pop", sum(censo$pop_total), "; 60+", sum(censo$p60), "\n")
