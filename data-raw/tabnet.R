# Cliente mínimo do TabNet (DATASUS) — consulta tabulações públicas por POST.
# Uso: tabnet("sim/cnv/obt10pb", linha = "Município", coluna = "Faixa Etária",
#             incremento = "Óbitos p/Residênc", anos = c("2023","2024"),
#             filtros = list("Faixa Etária" = c("60 a 69 anos", "70 a 79 anos", "80 anos e mais")))
# Rótulos são os textos que aparecem no formulário do TabNet. Devolve data.frame longo:
# linha, coluna, valor. Falha com erro claro se um rótulo não existir.
suppressMessages({library(httr); library(xml2)})

.tn_base <- "http://tabnet.datasus.gov.br/cgi/"
.tn_cache <- new.env()

.tn_limpa <- function(x) trimws(gsub("\\s+", " ", x))

tn_formulario <- function(def) {
  if (!is.null(.tn_cache[[def]])) return(.tn_cache[[def]])
  r <- NULL
  for (k in 1:3) {
    r <- tryCatch(GET(paste0(.tn_base, "deftohtm.exe?", def, ".def"), timeout(90)), error = function(e) NULL)
    if (!is.null(r) && status_code(r) == 200) break
    Sys.sleep(10 * k)
  }
  if (is.null(r) || status_code(r) != 200) stop("TabNet indisponível: ", def)
  h <- read_html(content(r, as = "raw"), encoding = "ISO-8859-1")
  sels <- xml_find_all(h, "//select")
  f <- lapply(sels, function(s) {
    o <- xml_find_all(s, ".//option")
    data.frame(valor = xml_attr(o, "value"), rotulo = .tn_limpa(xml_text(o)),
               padrao = !is.na(xml_attr(o, "selected")), stringsAsFactors = FALSE)
  })
  names(f) <- xml_attr(sels, "name")
  .tn_cache[[def]] <- f
  f
}

.tn_acha <- function(f, campo, rotulos) {
  op <- f[[campo]]
  if (is.null(op)) stop("Campo não existe no formulário: ", campo)
  v <- op$valor[match(rotulos, op$rotulo)]
  # tolera prefixo de código (ex.: "250010 AGUA BRANCA") e o "@" de categorias
  falta <- is.na(v)
  if (any(falta)) v[falta] <- sapply(rotulos[falta], function(r) {
    i <- which(sub("^@", "", op$rotulo) == r | startsWith(op$rotulo, paste0(r, " ")))
    if (length(i) == 1) op$valor[i] else NA_character_
  })
  if (any(is.na(v))) stop("Rótulo não encontrado em ", campo, ": ", paste(rotulos[is.na(v)], collapse = "; "))
  v
}

tabnet <- function(def, linha, coluna = "Não ativa", incremento, anos, filtros = list()) {
  f <- tn_formulario(def)
  corpo <- list(Linha = .tn_acha(f, "Linha", linha),
                Coluna = .tn_acha(f, "Coluna", coluna),
                Incremento = .tn_acha(f, "Incremento", incremento))
  arq <- .tn_acha(f, "Arquivos", anos)
  # todos os filtros S* começam em "Todas as categorias"
  for (campo in grep("^S", names(f), value = TRUE)) {
    corpo[[campo]] <- f[[campo]]$valor[1]
  }
  for (nome in names(filtros)) {
    campo <- paste0("S", gsub(" ", "_", nome))
    if (is.null(f[[campo]])) {                     # o TabNet às vezes duplica "_" no nome do campo
      alt <- names(f)[gsub("_+", "_", names(f)) == gsub("_+", "_", campo)]
      if (length(alt) == 1) campo <- alt
    }
    corpo[[campo]] <- .tn_acha(f, campo, filtros[[nome]])
  }
  # o TabNet espera o formulário codificado em ISO-8859-1
  enc <- function(x) {
    b <- charToRaw(iconv(x, "UTF-8", "ISO-8859-1"))
    paste(vapply(b, function(y) {
      ch <- rawToChar(y)
      if (grepl("^[A-Za-z0-9._~-]$", ch)) ch else sprintf("%%%02X", as.integer(y))
    }, ""), collapse = "")
  }
  pares <- unlist(lapply(names(corpo), function(n) paste0(enc(n), "=", vapply(corpo[[n]], enc, ""))))
  pares <- c(pares, paste0("Arquivos=", vapply(arq, enc, "")), "formato=prn", "mostre=Mostra", "zeradas=exibirlinhaszeradas")
  corpo_enc <- paste(pares, collapse = "&")
  r <- NULL
  for (k in 1:3) {
    r <- tryCatch(POST(paste0(.tn_base, "tabcgi.exe?", def, ".def"), body = corpo_enc,
                       content_type("application/x-www-form-urlencoded"), timeout(300)),
                  error = function(e) { message("TabNet: ", conditionMessage(e)); NULL })
    if (!is.null(r) && status_code(r) == 200) break
    Sys.sleep(15 * k)
  }
  if (is.null(r) || status_code(r) != 200) stop("TabNet sem resposta: ", def)
  h <- read_html(content(r, as = "raw"), encoding = "ISO-8859-1")
  pre <- xml_text(xml_find_first(h, "//pre"))
  if (is.na(pre)) stop("TabNet não devolveu tabela (", def, "): ", substr(.tn_limpa(xml_text(h)), 1, 300))
  linhas <- strsplit(pre, "\r?\n")[[1]]
  linhas <- linhas[grepl(";", linhas)]
  # leitura respeitando aspas (nomes de estabelecimento podem conter ";")
  tb <- read.table(text = linhas, sep = ";", quote = '"', header = FALSE, colClasses = "character",
                   comment.char = "", fill = TRUE, strip.white = TRUE)
  cab <- unlist(tb[1, ]); m <- as.matrix(tb[-1, , drop = FALSE])
  perdidas <- sum(m[, ncol(m)] == "" | is.na(m[, ncol(m)]))
  if (perdidas > 0) warning("TabNet: ", perdidas, " linha(s) com colunas faltando em ", def)
  num <- function(x) { x <- gsub("\\.", "", x); x[x %in% c("-", "")] <- "0"; as.numeric(x) }
  out <- data.frame(linha = rep(m[, 1], ncol(m) - 1), coluna = rep(cab[-1], each = nrow(m)),
                    valor = num(as.vector(m[, -1, drop = FALSE])), stringsAsFactors = FALSE)
  out[out$linha != "Total" & out$coluna != "Total", ]
}
