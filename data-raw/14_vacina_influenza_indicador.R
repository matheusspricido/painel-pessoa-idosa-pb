# Indicador: cobertura vacinal contra influenza em pessoas de 60+ (pessoas vacinadas ÷ população estimada de 60+).
# Entrada: data-raw/referencia/vacina_influenza_60_<ano>.csv (13_vacina_influenza_extrai.R, no GitHub Actions) e
# estimativas populacionais do MS por município (data-raw/referencia/anual_pop.csv, 12_anual_municipios.R).
# Denominador do próprio ano; para o ano ainda sem estimativa publicada, usa a última disponível e o período
# leva "(parcial)" quando o ano não terminou. Saída: data-raw/intermediario/vacina.csv (entra em 04).
suppressMessages(library(dplyr))
REF <- "data-raw/referencia/"
arqs <- list.files(REF, "^vacina_influenza_60_[0-9]{4}\\.csv$", full.names = TRUE)
if (!length(arqs)) { cat("Vacina influenza: aguardando a extração.\n"); quit(save = "no") }
mestra <- read.csv(paste0(REF, "municipios_pb.csv"), colClasses = c(cod7 = "character", cod6 = "character"))
pop <- read.csv(paste0(REF, "anual_pop.csv"), colClasses = c(cod6 = "character")) |>
  group_by(cod6, ano) |> summarise(p60 = sum(pop), .groups = "drop")
ult_pop <- max(pop$ano)
# Controle de completude: cada mês é comparado com o mesmo mês dos outros anos (registros de todas as vacinas na PB,
# arquivo de diagnóstico do 13). Queda de mais de 50% contra a mediana dos outros anos marca o ano como incompleto:
# ele continua no seletor, mas não é o período padrão nem é julgado pela meta.
dg <- bind_rows(lapply(list.files(REF, "^vacina_influenza_diag_[0-9]{4}\\.csv$", full.names = TRUE), function(f)
  read.csv(f) |> transmute(ano = as.integer(sub(".*_([0-9]{4})\\.csv$", "\\1", f)), mes, registros_pb)))
incompleto <- c()
if (nrow(dg)) for (a in unique(dg$ano)) {
  x <- dg |> filter(ano == a) |> left_join(dg |> filter(ano != a) |> group_by(mes) |> summarise(ref = median(registros_pb), .groups = "drop"), by = "mes")
  fal <- x |> filter(!is.na(ref), registros_pb < 0.5 * ref)
  if (nrow(fal)) cat("Vacina", a, ": meses com poucos registros (menos da metade dos outros anos):", paste(fal$mes, collapse = ", "), "\n")
  incompleto[as.character(a)] <- nrow(fal) > 0
}
V <- bind_rows(lapply(arqs, function(f) {
  v <- read.csv(f, colClasses = c(cod6 = "character")); a <- v$ano[1]; ap <- min(a, ult_pop)
  meses <- v$meses[1]; completo <- grepl("–12$", meses) && a < as.integer(format(Sys.Date(), "%Y"))   # ano em curso é sempre parcial
  d <- mestra |> select(cod6, cod7) |> left_join(v |> select(cod6, vacinados_unicos), by = "cod6") |>
    left_join(pop |> filter(ano == ap) |> select(cod6, p60), by = "cod6") |>
    mutate(numerador = coalesce(vacinados_unicos, 0L), denominador = p60)
  stopifnot(nrow(d) == 223, !anyNA(d$denominador))
  inc <- incompleto[as.character(a)]; inc <- completo && !is.na(inc) && inc   # ano em curso já é "parcial"
  notas <- c(if (!completo) "parcial", if (inc) "dados incompletos", if (ap != a) paste0("população de ", ap))
  per <- paste0(a, if (length(notas)) paste0(" (", paste(notas, collapse = "; "), ")") else "")
  cat(per, ": PB", sum(d$numerador), "/", sum(d$denominador), "=", round(100 * sum(d$numerador) / sum(d$denominador), 1),
      "% | denominador de", ap, "| municípios ≥ 90%:", sum(d$numerador / d$denominador >= 0.9), "\n")
  d |> transmute(indicador = "vacina_influenza_60", cod7, recorte_tipo = "total", recorte_valor = "total",
                 numerador, denominador, periodo = per, ano = a, ano_pop = ap)
}))
# período padrão = último ano completo; ele vem primeiro no arquivo (o app abre no primeiro período)
ok <- V$ano[!grepl("parcial|incompleto", V$periodo)]
padrao <- if (length(ok)) max(ok) else max(V$ano)
V <- V |> arrange(ano != padrao, desc(ano))
write.csv(V |> select(-ano, -ano_pop), "data-raw/intermediario/vacina.csv", row.names = FALSE)
writeLines(as.character(padrao), "data-raw/intermediario/vacina_padrao.txt")
cat("Vacina influenza (indicador): OK; padrão", padrao, "\n")
