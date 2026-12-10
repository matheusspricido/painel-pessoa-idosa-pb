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
# Nomes das colunas variam entre o espelho R2 e o CSV do OpenDataSUS (healthbR não renomeia): lê todas as
# colunas no primeiro mês, escolhe por nome e registra no log o que encontrou.
pega <- function(nm, cand) { k <- cand[cand %in% nm]; if (length(k)) k[1] else NA_character_ }
C_VAC <- c("ds_vacina", "descricao_vacina", "no_vacina", "nome_vacina", "sg_vacina", "sigla_vacina", "sg_imunobiologico")
C_PAC <- c("co_paciente", "codigo_paciente", "id_paciente")
C_MUN <- c("co_municipio_paciente", "codigo_municipio_paciente", "co_ibge_municipio_paciente")
C_IDA <- c("nu_idade_paciente", "numero_idade_paciente", "idade_paciente")
C_DEL <- c("dt_deletado_rnds", "data_deletado_rnds")
C_DOC <- c("st_documento", "status_documento")
vars <- NULL
for (ano in ANOS) {
  meses <- sort(unique(st$month[st$year == ano])); cat("== ano", ano, "meses:", meses, "\n")
  if (!length(meses)) next
  partes <- list(); diag <- list()
  for (m in meses) {
    d <- tryCatch(sipni_data(year = ano, uf = "PB", month = m, vars = vars),
                  error = function(e) { message("falha ", ano, "/", m, ": ", conditionMessage(e)); NULL })
    if (is.null(d) || !nrow(d)) next
    d <- as.data.frame(d)
    nm <- names(d); cv <- pega(nm, C_VAC); cp <- pega(nm, C_PAC); cm <- pega(nm, C_MUN); ci <- pega(nm, C_IDA)
    cd <- pega(nm, C_DEL); cdoc <- pega(nm, C_DOC)
    if (m == meses[1]) {
      cat("colunas:", paste(nm, collapse = ", "), "\n")
      cat("usadas: vacina =", cv, "| paciente =", cp, "| município =", cm, "| idade =", ci, "| apagado =", cd, "\n")
      if (!is.na(cv)) { tv <- sort(table(d[[cv]]), decreasing = TRUE); cat("vacinas mais frequentes:\n"); print(head(tv, 25)) }
    }
    if (anyNA(c(cv, cp, cm, ci))) stop("coluna obrigatória ausente (ver lista acima)")
    d$ds_vacina <- as.character(d[[cv]]); d$co_paciente <- as.character(d[[cp]])
    d$co_municipio_paciente <- as.character(d[[cm]]); d$nu_idade_paciente <- d[[ci]]
    d$dt_deletado_rnds <- if (!is.na(cd)) as.character(d[[cd]]) else NA_character_
    d$st_documento <- if (!is.na(cdoc)) as.character(d[[cdoc]]) else NA_character_
    # vacina contra influenza (gripe); exclui Haemophilus influenzae b (Hib), que também contém "influenza"
    # no espelho R2 só vem a sigla (sg_imunobiologico): influenza = siglas iniciadas por "INF"/"FLU" ou com "INFLU"
    flu <- d[grepl("^(INF|FLU)|influenza|gripe", d$ds_vacina, ignore.case = TRUE) & !grepl("haemophilus|influenzae|hib", d$ds_vacina, ignore.case = TRUE), ]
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
    if (!nrow(flu)) { rm(d, flu); next }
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
