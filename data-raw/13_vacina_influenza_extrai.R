# Vacina contra influenza em pessoas de 60+ por município de residência (Paraíba)
# Fonte: microdados de vacinação do SI-PNI/RNDS (OpenDataSUS), lidos com o pacote healthbR (espelho com
# partição por ano, mês e UF; na falha do espelho, o próprio pacote recorre ao OpenDataSUS).
# Roda no GitHub Actions (workflow extrair-vacina.yml). Regra da Nota Técnica nº 118/2025-CGICI/DPNI/SVSA/MS:
# cobertura = pessoas com 60+ vacinadas contra influenza ÷ população estimada de 60+ × 100; meta 90%.
# Aqui o numerador é o número de PESSOAS distintas (código anonimizado do paciente) com ao menos uma dose da
# vacina influenza no ano civil, com 60+ na data da vacina, residentes no município. Registros apagados da RNDS
# ficam de fora. Grava data-raw/referencia/vacina_influenza_60_<ano>.csv e um diagnóstico por ano.
suppressMessages({library(healthbR); library(dplyr)})
ANOS <- as.integer(strsplit(Sys.getenv("VAC_ANOS", "2024,2025,2026"), ",")[[1]])
REF <- "data-raw/referencia/"
st <- sipni_status("microdados")
vars <- c("co_paciente", "co_municipio_paciente", "sg_uf_paciente", "nu_idade_paciente", "ds_vacina", "sg_vacina",
          "ds_dose_vacina", "dt_vacina", "st_documento", "dt_deletado_rnds")
for (ano in ANOS) {
  meses <- sort(unique(st$month[st$year == ano])); cat("== ano", ano, "meses:", meses, "\n")
  if (!length(meses)) next
  partes <- list(); diag <- list()
  for (m in meses) {
    d <- tryCatch(sipni_data(year = ano, uf = "PB", month = m, vars = vars),
                  error = function(e) { message("falha ", ano, "/", m, ": ", conditionMessage(e)); NULL })
    if (is.null(d) || !nrow(d)) next
    d <- as.data.frame(d)
    if (m == meses[1]) { cat("colunas:", paste(names(d), collapse = ", "), "\n") }
    # vacina contra influenza (gripe); exclui Haemophilus influenzae b (Hib), que também contém "influenza"
    flu <- d[grepl("influenza", d$ds_vacina, ignore.case = TRUE) & !grepl("haemophilus|influenzae", d$ds_vacina, ignore.case = TRUE), ]
    diag[[length(diag) + 1]] <- data.frame(mes = m, registros_pb = nrow(d), registros_influenza = nrow(flu),
      apagados = sum(!is.na(flu$dt_deletado_rnds) & nzchar(as.character(flu$dt_deletado_rnds))),
      vacinas = paste(names(table(flu$ds_vacina)), collapse = " | "),
      st_documento = paste(names(table(flu$st_documento)), collapse = " | "))
    flu <- flu[is.na(flu$dt_deletado_rnds) | !nzchar(as.character(flu$dt_deletado_rnds)), ]
    sem_id <- is.na(flu$co_paciente) | !nzchar(as.character(flu$co_paciente))
    diag[[length(diag)]]$sem_codigo_paciente <- sum(sem_id)
    flu <- flu[!sem_id, ]
    flu$idade <- suppressWarnings(as.integer(flu$nu_idade_paciente))
    flu <- flu[!is.na(flu$idade) & flu$idade >= 60, ]
    partes[[length(partes) + 1]] <- data.frame(pac = as.character(flu$co_paciente),
      cod6 = substr(as.character(flu$co_municipio_paciente), 1, 6), mes = m, stringsAsFactors = FALSE)
    rm(d, flu); invisible(gc())
  }
  if (!length(partes)) next
  x <- bind_rows(partes)
  res <- x |> filter(substr(cod6, 1, 2) == "25") |>
    group_by(cod6) |> summarise(doses = n(), vacinados = n_distinct(pac), .groups = "drop")
  # cada pessoa conta uma vez na PB (se mudou de município no ano, fica no da 1ª dose)
  pri <- x |> filter(substr(cod6, 1, 2) == "25") |> arrange(mes) |> distinct(pac, .keep_all = TRUE) |> count(cod6, name = "vacinados_unicos")
  res <- res |> left_join(pri, by = "cod6") |> mutate(vacinados_unicos = coalesce(vacinados_unicos, 0L), ano = ano,
                                                       meses = paste(range(meses), collapse = "–"))
  cat("PB residentes 60+: doses", sum(res$doses), "| pessoas", sum(res$vacinados_unicos), "| municípios", nrow(res), "\n")
  stopifnot(nrow(res) >= 200, all(res$doses >= res$vacinados))
  write.csv(res, paste0(REF, "vacina_influenza_60_", ano, ".csv"), row.names = FALSE)
  write.csv(bind_rows(diag), paste0(REF, "vacina_influenza_diag_", ano, ".csv"), row.names = FALSE)
}
cat("Vacina influenza: OK\n")
