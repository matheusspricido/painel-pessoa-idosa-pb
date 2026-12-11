# Extração e auditoria das AIH reduzidas (RD) do SIH-SUS.
# Regra de aceite (decisão de Matheus, 08/12/2026): os microdados podem diferir do TabNet em até 0,1%
# por faixa etária (mínimo de 1 internação), e a diferença é sempre publicada na ficha do indicador.
# Abrangência Brasil: grava data-raw/referencia/sih_rd_<ano>.csv (residentes na PB internados em
# qualquer UF) e a conferência com o TabNet; abrangência PB serve só para testar o acesso à fonte.
# Ano de processamento; residência na PB; 60+; exclui AIH de prorrogação.
# O anexo da Portaria SAS/MS 221/2008 distingue categorias de subcategorias.
# https://bvsms.saude.gov.br/bvs/saudelegis/sas/2008/prt0221_17_04_2008.html
suppressPackageStartupMessages(library(dplyr))

cid_icsap <- function(cid) {
  cid <- gsub("[^A-Z0-9]", "", toupper(trimws(cid)))
  categoria <- substr(cid, 1, 3)
  subcategoria <- substr(cid, 1, 4)
  entre <- function(letra, numeros) sprintf("%s%02d", letra, numeros)
  categorias <- c("A36","A37","B26","B06","B05","A95","B16","A19","A18","B77",
                  "E86","D50","H66","J00","J01","J02","J03","J06","J31","J13","J14",
                  "J45","J46","J20","J21","J40","J41","J42","J43","J44","J47",
                  "I10","I11","I20","I50","J81","I69","G45","G46","G40","G41",
                  "N10","N11","N12","N30","N34","A46","L01","L02","L03","L04",
                  "L08","N70","N71","N72","N73","N75","N76","O23","A50",
                  entre("A",33:35),entre("I",0:2),entre("A",51:53),
                  entre("B",50:54),entre("A",0:9),entre("E",40:46),
                  entre("E",50:64),entre("I",63:67),entre("K",25:28))
  subcategorias <- c("G000", paste0("A15",0:9), paste0("A16",0:9), paste0("A17",0:9),
                      "J153","J154","J158","J159","J181","N390","K920","K921","K922","P350",
                      as.vector(outer(entre("E",10:14),0:9,paste0)))
  !is.na(cid) & (categoria %in% categorias | subcategoria %in% subcategorias)
}

executar <- function() {
  ano <- as.integer(Sys.getenv("SIH_ANO", "2025"))
  abrangencia <- Sys.getenv("SIH_ABRANGENCIA", "PB")
  stopifnot(ano %in% 2023:2025, abrangencia %in% c("PB", "Brasil"))
  ufs <- if (abrangencia == "PB") "PB" else
    c("RO","AC","AM","RR","PA","AP","TO","MA","PI","CE","RN","PB","PE","AL",
      "SE","BA","MG","ES","RJ","SP","PR","SC","RS","MS","MT","GO","DF")
  tarefas <- expand.grid(uf = ufs, mes = 1:12, stringsAsFactors = FALSE)
  dir.create("auditoria-sih", showWarnings = FALSE)
  saida <- function(x, nome) write.csv(x, file.path("auditoria-sih", nome), row.names = FALSE)
  baixar <- function(uf, mes) {
    nome <- sprintf("RD%s%02d%02d.dbc", uf, ano %% 100L, mes)
    arquivo <- tempfile(fileext = ".dbc")
    on.exit(unlink(arquivo))
    caminho <- paste0("ftp.datasus.gov.br/dissemin/publicos/SIHSUS/200801_/Dados/", nome)
    for (protocolo in c("ftp", "https")) {
      status <- system2("curl", c("--fail", "--silent", "--show-error", "--location",
                                  "--retry", "4", "--retry-delay", "10", "--retry-all-errors", "--connect-timeout", "20", "--max-time", "300",
                                  "--output", shQuote(arquivo), shQuote(paste0(protocolo, "://", caminho))))
      if (status == 0L && isTRUE(file.size(arquivo) > 32)) {
        rd <- tryCatch(read.dbc::read.dbc(arquivo, as.is = TRUE),
                       error = function(e) { message(nome, ": ", conditionMessage(e)); NULL })
        if (!is.null(rd)) return(rd)
      }
      unlink(arquivo)
    }
    stop("Não foi possível ler ", nome)
  }

  processar <- function(i) {
    uf <- tarefas$uf[i]
    mes <- tarefas$mes[i]
    rd <- baixar(uf, mes)
    stopifnot(all(c("MUNIC_RES","SEXO","MUNIC_MOV","CNES","COD_IDADE","IDADE","IDENT",
                    "DIAG_PRINC","ANO_CMPT","MES_CMPT") %in% names(rd)))
    stopifnot(nrow(rd) > 0, all(as.integer(rd$ANO_CMPT) == ano),
              all(as.integer(rd$MES_CMPT) == mes))
    base <- rd |>
      transmute(residencia = as.character(MUNIC_RES), atendimento = as.character(MUNIC_MOV),
                hospital = as.character(CNES), unidade_idade = as.integer(COD_IDADE),
                idade = as.integer(IDADE), tipo_aih = as.integer(IDENT),
                cid = as.character(DIAG_PRINC),
                proc = if ("PROC_REA" %in% names(rd)) as.character(PROC_REA) else NA_character_,
                dias = if ("DIAS_PERM" %in% names(rd)) suppressWarnings(as.integer(DIAS_PERM)) else NA_integer_,
                obito = if ("MORTE" %in% names(rd)) as.character(MORTE) == "1" else NA,
                sexo = case_when(trimws(SEXO) == "1" ~ "homens", trimws(SEXO) %in% c("2", "3") ~ "mulheres",
                                 TRUE ~ "ignorado")) |>
      filter(tipo_aih == 1L, (unidade_idade == 4L & idade >= 60L) | unidade_idade == 5L) |>
      mutate(faixa = case_when(unidade_idade == 5L | idade >= 80L ~ "80+",
                               idade >= 70L ~ "70–79", TRUE ~ "60–69"),
             icsap = cid_icsap(cid))
    list(pb = base |> filter(grepl("^25[0-9]{4}$", residencia)) |>
           count(residencia, atendimento, hospital, sexo, faixa,
                 icsap, femur = grepl("^S72", toupper(trimws(cid))), name = "n"),
         # Fratura de fêmur (S72): operado = procedimento principal cirúrgico (grupo 04.08 osteomuscular ou 04.15 outras
         # cirurgias, ex.: politraumatizado). O SIH não traz a data da cirurgia; os dias de internação dos operados são a
         # aproximação possível da espera (no SUS a permanência longa na fratura de fêmur costuma ser pré-operatória).
         femur = base |> filter(grepl("^25[0-9]{4}$", residencia), grepl("^S72", toupper(trimws(cid)))) |>
           mutate(operado = grepl("^04(08|15)", proc)) |>
           group_by(residencia, hospital, faixa, operado) |>
           summarise(n = n(), dias_ate7 = sum(dias <= 7, na.rm = TRUE), dias = sum(dias, na.rm = TRUE),
                     obitos = sum(obito, na.rm = TRUE), .groups = "drop"),
         # todas as UFs de residência: ICSAP comparável por UF (mesma lista, mesma idade, mesmo tipo de AIH)
         uf = base |> mutate(uf = substr(residencia, 1, 2)) |> count(uf, faixa, icsap, name = "n"))
  }
  processar_seguro <- function(i) {
    tryCatch({ r <- processar(i); list(dados = r$pb, uf = r$uf, femur = r$femur, erro = NA_character_) },
             error = function(e) list(dados = NULL, uf = NULL, femur = NULL, erro = conditionMessage(e)))
  }
  indices <- seq_len(nrow(tarefas))
  partes <- if (.Platform$OS.type == "unix" && abrangencia == "Brasil") {
    parallel::mclapply(indices, processar_seguro, mc.cores = 2L, mc.preschedule = FALSE)
  } else {
    lapply(indices, processar_seguro)
  }
  tarefas$erro <- vapply(partes, function(p) {
    if (is.list(p)) p$erro else "O processo de leitura terminou sem retornar dados."
  }, character(1))
  tarefas$lido <- is.na(tarefas$erro)
  saida(tarefas, "arquivos.csv")
  if (!all(tarefas$lido)) {
    print(tarefas[!tarefas$lido, ])
    stop("Extração incompleta. Consulte arquivos.csv e o log.")
  }

  x <- bind_rows(lapply(partes, "[[", "dados"))
  municipios <- read.csv("data-raw/referencia/municipios_pb.csv", colClasses = c(cod6 = "character"))
  stopifnot(length(unique(municipios$cod6)) == 223L)
  desconhecidos <- x |> filter(!residencia %in% municipios$cod6)
  saida(desconhecidos |> count(residencia, faixa, wt = n), "residencia_sem_codigo_municipal.csv")
  validos <- x |> filter(residencia %in% municipios$cod6)
  tabnet_faixa <- read.csv("data-raw/referencia/tabnet_sih_serie.csv", encoding = "UTF-8") |>
    filter(.data$ano == .env$ano)
  resumir_faixa <- function(base) {
    bind_rows(base |> count(faixa, wt = n, name = "quantidade") |> mutate(variante = "todas"),
              base |> filter(femur) |> count(faixa, wt = n, name = "quantidade") |> mutate(variante = "femur"))
  }
  controle_faixa <- tabnet_faixa |>
    select(variante, faixa, controle_tabnet = internacoes) |>
    left_join(resumir_faixa(x), by = c("variante", "faixa")) |>
    rename(rd_bruto = quantidade) |>
    left_join(resumir_faixa(validos), by = c("variante", "faixa")) |>
    rename(rd_municipios = quantidade) |>
    mutate(diferenca = rd_municipios - controle_tabnet,
           diferenca_pct = round(100 * diferenca / controle_tabnet, 3),
           limite = pmax(1, floor(0.001 * controle_tabnet)),
           aceita = abs(diferenca) <= limite)
  saida(controle_faixa, "conferencia_por_faixa.csv")
  print(as.data.frame(controle_faixa))
  tabnet <- tabnet_faixa |> group_by(variante) |>
    summarise(n = sum(internacoes), .groups = "drop")
  controle <- data.frame(ano, abrangencia, total_rd = sum(x$n),
                         controle_tabnet = tabnet$n[tabnet$variante == "todas"],
                         femur_rd = sum(x$n[x$femur]),
                         femur_tabnet = tabnet$n[tabnet$variante == "femur"])
  saida(controle, "conferencia_tabnet.csv")
  print(controle)
  if (abrangencia == "Brasil") {
    # Os candidatos sempre ficam no artefato para inspeção. O app não os consome.
    saida(validos |> group_by(residencia, faixa) |>
            summarise(internacoes = sum(n), icsap = sum(n[icsap]), .groups = "drop"),
          "icsap_candidato_por_municipio_faixa.csv")
    saida(validos |> group_by(residencia, atendimento, hospital) |>
            summarise(internacoes = sum(n), .groups = "drop"), "fluxo_candidato_por_municipio_hospital.csv")
    sem_sexo <- sum(validos$n[validos$sexo == "ignorado"])
    cat("Internações com sexo ignorado:", sem_sexo, "\n")
    stopifnot(nrow(controle_faixa) == 6L, all(controle_faixa$aceita), sem_sexo <= 0.001 * sum(validos$n))
    # Base agregada que entra no painel (08_painel2_indicadores.R) e conferência publicada
    saida(validos |> filter(sexo != "ignorado") |> group_by(cod6 = residencia, sexo, faixa) |>
            summarise(internacoes = sum(n), icsap = sum(n[icsap]), femur = sum(n[femur]), .groups = "drop"),
          paste0("sih_rd_", ano, ".csv"))
    saida(controle_faixa |> transmute(ano = .env$ano, variante, faixa, tabnet = controle_tabnet,
                                      microdados = rd_municipios, diferenca, diferenca_pct, sexo_ignorado = sem_sexo),
          paste0("sih_rd_conferencia_", ano, ".csv"))
    saida(bind_rows(lapply(partes, "[[", "uf")) |> filter(grepl("^[1-5][0-9]$", uf)) |> group_by(uf, faixa) |>
            summarise(internacoes = sum(n), icsap = sum(n[icsap]), .groups = "drop"),
          paste0("sih_rd_uf_", ano, ".csv"))
    # Fluxo: município de residência × município do hospital (MUNIC_MOV), internações 60+ (total, ICSAP, fêmur)
    saida(validos |> group_by(cod6 = residencia, destino = atendimento) |>
            summarise(internacoes = sum(n), icsap = sum(n[icsap]), femur = sum(n[femur]), .groups = "drop"),
          paste0("sih_rd_fluxo_", ano, ".csv"))
    # Fratura de fêmur por residência e hospital: internações, operadas, dias de internação dos operados
    fm <- bind_rows(lapply(partes, "[[", "femur")) |> filter(residencia %in% municipios$cod6) |>
      group_by(cod6 = residencia, hospital, faixa) |>
      summarise(internacoes = sum(n), operadas = sum(n[operado]), dias_operadas = sum(dias[operado]),
                operadas_ate7 = sum(dias_ate7[operado]), obitos = sum(obitos), .groups = "drop")
    stopifnot(sum(fm$internacoes) == sum(validos$n[validos$femur]))   # mesma contagem do fêmur já conferido com o TabNet
    cat("Fêmur", ano, ": internações", sum(fm$internacoes), "| operadas", sum(fm$operadas),
        "| média de dias dos operados", round(sum(fm$dias_operadas) / max(1, sum(fm$operadas)), 1), "\n")
    saida(fm, paste0("sih_rd_femur_", ano, ".csv"))
  }
}
if (sys.nframe() == 0L) executar()
