# Monta a base do app: todos os indicadores em formato longo + fichas + malha
# Saídas: app/dados/indicadores.csv, app/dados/municipios.csv, app/dados/fichas.json, app/dados/malha_pb.geojson
suppressMessages({library(dplyr); library(jsonlite); library(yaml)})

mestra <- read.csv("data-raw/referencia/municipios_pb.csv", colClasses = c(cod7 = "character", cod6 = "character"))
censo  <- read.csv("data-raw/referencia/censo2022_pb_municipios.csv", colClasses = c(cod7 = "character"))
aval   <- read.csv("data-raw/intermediario/aval_multidimensional.csv", colClasses = c(cod7 = "character", cod6 = "character"))
c6     <- read.csv("data-raw/entrada/v10_5A_c6_q1_2026.csv", colClasses = c(cod6 = "character"))

# Conferências das entradas
stopifnot(nrow(c6) == 223, !anyDuplicated(c6$cod6), all(c6$cod6 %in% mestra$cod6),
          all(c6$otimo + c6$bom + c6$suficiente + c6$regular == c6$equipes),
          sum(c6$otimo) == 190, sum(c6$bom) == 1273, sum(c6$suficiente) == 206,
          sum(c6$regular) == 13, sum(c6$equipes) == 1682)
stopifnot(nrow(censo) == 223, all(censo$cod7 %in% mestra$cod7))

c6 <- c6 |> inner_join(mestra |> select(cod6, cod7), by = "cod6")

ind <- function(id, d, num, den, mult = 100) data.frame(indicador = id, cod7 = d$cod7, numerador = num, denominador = den,
                                                       valor = num / den * mult)
longo <- bind_rows(
  ind("aval_multidimensional", aval, aval$numerador, aval$denominador),
  ind("pct_60", censo, censo$p60, censo$pop_total),
  ind("pct_80_idosos", censo, censo$p80, censo$p60),
  ind("indice_envelhecimento", censo, censo$p60, censo$p0_14),
  ind("analfabetismo_60", censo, censo$p60_nao_alfab, censo$p60),
  ind("unipessoal_60", censo, censo$dom_resp60_unipessoal, censo$dom_resp60),
  ind("pretos_pardos_60", censo, censo$p60_preta + censo$p60_parda, censo$p60),
  ind("c6_otimo_bom", c6, c6$otimo + c6$bom, c6$equipes)
)
stopifnot(!anyNA(longo), all(longo$denominador > 0), nrow(longo) == 8 * 223)

# Fichas: ordem de exibição e textos
ordem <- c("pct_60", "pct_80_idosos", "indice_envelhecimento", "analfabetismo_60", "unipessoal_60",
           "pretos_pardos_60", "aval_multidimensional", "c6_otimo_bom")
fichas <- lapply(ordem, function(i) yaml::read_yaml(file.path("fichas", paste0(i, ".yml"))))
names(fichas) <- ordem
stopifnot(all(sort(unique(longo$indicador)) == sort(ordem)))

# Colunas extras exibidas na tabela de alguns indicadores
extras <- censo |> transmute(cod7, p60_branca, p60_preta, p60_parda, p60_amarela, p60_indigena, p60_homens, p60_mulheres)
muni <- mestra |> left_join(extras, by = "cod7") |>
  left_join(aval |> select(cod7, aval_janela_anterior = numerador_janela_anterior, aval_mulheres = mulheres, aval_homens = homens), by = "cod7") |>
  left_join(c6 |> select(cod7, c6_otimo = otimo, c6_bom = bom, c6_suficiente = suficiente, c6_regular = regular), by = "cod7")

dir.create("app/dados", recursive = TRUE, showWarnings = FALSE)
unlink(c("app/dados/aval_multidimensional.csv", "app/dados/ficha_aval_multidimensional.yml"))
write.csv(longo, "app/dados/indicadores.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(muni, "app/dados/municipios.csv", row.names = FALSE, fileEncoding = "UTF-8")
writeLines(toJSON(fichas, auto_unbox = TRUE, pretty = TRUE), "app/dados/fichas.json", useBytes = TRUE)
file.copy("data-raw/referencia/malha_municipios_pb_ibge_minima.geojson", "app/dados/malha_pb.geojson", overwrite = TRUE)
writeLines(toJSON(list(versao = readLines("VERSION")[1],
                       gerado_em = format(Sys.time(), "%d/%m/%Y", tz = "America/Fortaleza")), auto_unbox = TRUE),
           "app/dados/versao.json")

# Resumo estadual para conferência
res <- longo |> group_by(indicador) |>
  summarise(numerador = sum(numerador), denominador = sum(denominador), .groups = "drop") |>
  mutate(valor_pb = round(numerador / denominador * 100, 1))
print(as.data.frame(res[match(ordem, res$indicador), ]))
