# Paraíba Amiga da Pessoa Idosa – Painel de indicadores
# Esteira v2: telas geradas a partir do catálogo (dados/catalogo.json) e da base longa (dados/ind/<id>.csv)
library(shiny)
library(bslib)
library(reactable)
library(jsonlite)

# ---- Catálogo, territórios e dados ---------------------------------------------------
catalogo <- jsonlite::fromJSON("dados/catalogo.json", simplifyVector = FALSE)
terr     <- read.csv("dados/territorios.csv", colClasses = c(cod = "character"), encoding = "UTF-8")
extras   <- read.csv("dados/municipios.csv", colClasses = c(cod7 = "character"), encoding = "UTF-8")
proj     <- read.csv("dados/projecao.csv", encoding = "UTF-8")
causas   <- read.csv("dados/causas.csv", colClasses = c(cod = "character"), encoding = "UTF-8")   # SIM 2022–2024 e SIH 2023–2025, 60+
vperfil  <- read.csv("dados/violencia_perfil.csv", colClasses = c(cod = "character"), encoding = "UTF-8")   # SINAN 2022–2024, 60+
ilpi_uf  <- read.csv("dados/ilpi_uf.csv", encoding = "UTF-8")                                             # Censo 2022, SIDRA 9869
aval_mes_mun <- read.csv("dados/series/aval_multidimensional_siaps_mensal.csv",
                         colClasses = c(codigo = "character"), check.names = FALSE)
# Conferência dos microdados do SIH com o TabNet (gerada em 08 quando o ICSAP entra)
conf_sih <- if (file.exists("dados/conferencia_sih.csv")) read.csv("dados/conferencia_sih.csv") else NULL
texto_conf_sih <- function() {
  x <- conf_sih
  paste0("o ICSAP vem dos microdados do SIH (cada internação com seu CID), porque o TabNet não tem a lista oficial. ",
         "Antes de publicar, o total de internações 60+ dos microdados é comparado com o do TabNet. ",
         paste0(x$ano, ": ", ifelse(x$diferenca == 0, "igual",
                paste0(ifelse(x$diferenca > 0, "+", ""), x$diferenca, ifelse(abs(x$diferenca) == 1, " internação (", " internações ("),
                       formatC(abs(x$diferenca_pct), format = "f", digits = 2, decimal.mark = ","), "%)")), collapse = "; "),
         ". A regra é aceitar até 0,1% por faixa etária e publicar a diferença; acima disso, o indicador não é atualizado. ",
         "A diferença provável vem de arquivos reprocessados pelo DATASUS depois da consulta ao TabNet.")
}
refbr    <- read.csv("dados/referencia_br.csv", encoding = "UTF-8")
ufdados  <- if (file.exists("dados/uf.csv")) read.csv("dados/uf.csv", encoding = "UTF-8") else
  data.frame(indicador = character(0), nivel = character(0), local = character(0), sigla = character(0), regiao_uf = character(0),
             numerador = numeric(0), denominador = numeric(0), valor = numeric(0), posicao = numeric(0), periodo = character(0))
ids_uf <- unique(ufdados$indicador)
fluxo_mun <- if (file.exists("dados/fluxo_municipio.csv")) read.csv("dados/fluxo_municipio.csv", colClasses = c(cod7 = "character"), encoding = "UTF-8") else NULL
# rótulo de contagem acompanha o período escolhido (ex.: "óbitos em 2022–2024" → "óbitos em 2019")
rot_cont <- function(id, per) { rc <- catalogo[[id]]$rotulo_contagem; if (is.null(rc)) return(NULL)
  if (!is.null(per) && grepl("^[0-9]{4}", per)) sub("[0-9]{4}–[0-9]{4}", sub(" .*$", "", per), rc) else rc }
eh_ano <- function(p) grepl("^[0-9]{4}( |$)", p)
# anos com dado anual (SIM/SIH/SINAN até 2025; 2026 só entra quando houver vacina com o ano)
anos_cmp <- as.character(if ("vacina_influenza_60" %in% names(catalogo)) 2026:2015 else 2025:2015)
nivel_ref <- c(contexto = "Indicador de contexto: sem meta", sem_meta = "Sem meta oficial", diretriz = "Diretriz oficial (sem meta numérica)",
               classificacao = "Classificação oficial", meta_tendencia = "Meta nacional de tendência", historica = "Sem meta vigente (referência histórica)",
               norma = "Norma de habilitação (sem meta de cobertura)", meta_oficial = "Meta oficial")
abc_de <- function(id) catalogo[[id]]$referencia$abc_valor
meta_de <- function(id) catalogo[[id]]$referencia$meta_valor
# posição com empates: "64º maior valor entre 223" ou "64º a 223º maior valor entre 223 (160 empatados)"
pos_txt <- function(pos, emp, n) if (is.na(pos)) NULL else if (!is.na(emp) && emp > 1)
  paste0(pos, "º a ", pos + emp - 1, "º maior valor entre ", n, " (", emp, " empatados)") else paste0(pos, "º maior valor entre ", n)
txt_meta <- function(id, v, per = NULL) { m <- meta_de(id); if (is.null(m) || is.na(v)) return(NULL)
  if (!is.null(per) && grepl("parcial|incompleto", per)) return(paste0(if (grepl("incompleto", per)) "dados incompletos" else "ano em curso", ": sem julgamento da meta de ", fmt_v(m, unid(id))))
  if (v >= m) paste0("atingiu a meta de ", fmt_v(m, unid(id))) else paste0("abaixo da meta de ", fmt_v(m, unid(id))) }
caixa_ref <- function(id) { r <- catalogo[[id]]$referencia; if (is.null(r)) return(NULL); u <- unid(id)
  div(class = "ref-box",
    div(class = "ref-nivel", nivel_ref[[r$nivel]]),
    div(r$texto),
    if (!is.null(r$meta_n)) div(class = "ref-abc", paste0(r$meta_n, " de ", r$meta_total, " municípios atingiram a meta em ", r$meta_periodo, ".")),
    if (!is.null(r$abc_valor)) div(class = "ref-abc", paste0("Alcançável na PB: ", fmt_v(r$abc_valor, u), " — valor já atingido pelo grupo de ", r$abc_n,
      " municípios com ", if (r$abc == "menor") "menores" else "maiores", " valores que reúne pelo menos 10% do denominador da PB (método ABC, Kiefe e colaboradores, 1998), período ",
      r$abc_periodo, ". É referência, não meta: não classifica ninguém como bom ou ruim.")),
    if (!is.null(r$fonte)) div(class = "ref-fonte", "Fonte: ", if (!is.null(r$url)) tags$a(href = r$url, target = "_blank", r$fonte) else r$fonte)) }
pos_uf <- function(id) { x <- ufdados[ufdados$indicador == id & ufdados$local == "Paraíba", ]
  if (nrow(x)) paste0(x$posicao[1], "º maior entre as 27 UFs") else NULL }
fluxo    <- read.csv("dados/fluxo.csv", encoding = "UTF-8")                                               # SIH-SUS 2023–2025, região de residência × região do hospital                                       # Brasil e Nordeste, mesma definição
femur_hospital <- if (file.exists("dados/femur_hospital.csv"))
  read.csv("dados/femur_hospital.csv", colClasses = c(hospital = "character")) else NULL
suas_municipios <- if (file.exists("dados/acolhimento_suas_2023.csv"))
  read.csv("dados/acolhimento_suas_2023.csv", colClasses = c(cod7 = "character"), encoding = "UTF-8") else NULL
ger_macro <- read.csv("dados/geriatras_macro.csv", encoding = "UTF-8")                                    # CNES, geriatras no SUS
txt_br <- function(id, u) { r <- refbr[refbr$indicador == id, ]
  if (!nrow(r)) return(NULL); paste(paste(r$local, fmt_v(r$valor, u)), collapse = " · ") }   # IBGE, Projeções da População, Revisão 2024
malha    <- jsonlite::fromJSON("dados/malha_pb.geojson", simplifyVector = FALSE)
versao   <- jsonlite::fromJSON("dados/versao.json")
muni     <- terr[terr$nivel == "municipio", ]
regioes  <- terr[terr$nivel == "regiao", ]; regioes <- regioes[order(regioes$regiao_saude), ]

cache <- new.env()
dados_ind <- function(id) {                      # carrega o indicador só quando é aberto
  if (is.null(cache[[id]])) cache[[id]] <- read.csv(file.path("dados/ind", paste0(id, ".csv")),
                                                    colClasses = c(cod = "character", nota = "character"),
                                                    encoding = "UTF-8", na.strings = "NA")
  cache[[id]]$nota[is.na(cache[[id]]$nota)] <- ""
  # o período padrão da ficha vem primeiro (todo o app usa o primeiro período como padrão)
  f <- catalogo[[id]]; pd <- if (length(f$periodos)) f$periodos[[1]] else f$competencia
  if (!is.null(pd) && pd %in% cache[[id]]$periodo) cache[[id]] <- cache[[id]][order(cache[[id]]$periodo != pd), ]
  cache[[id]]
}

rotulo_recorte <- c(total = "Total", sexo = "Sexo", faixa_etaria = "Faixa etária", situacao = "Situação do domicílio")
rotulo_valor <- c(total = "Total", homens = "Homens", mulheres = "Mulheres", urbana = "Urbana", rural = "Rural")
rv_label <- function(v) ifelse(v %in% names(rotulo_valor), rotulo_valor[v], v)

blocos <- unique(sapply(catalogo, `[[`, "bloco"))
escolhas <- lapply(blocos, function(b) {
  ids <- names(catalogo)[sapply(catalogo, `[[`, "bloco") == b]
  setNames(ids, sapply(catalogo[ids], `[[`, "nome_curto"))
}); names(escolhas) <- blocos

ids_serie <- names(catalogo)[sapply(catalogo, function(f) !is.null(f$serie))]
escolhas_terr <- list(
  "Estado" = c("Paraíba" = "uf:25"),
  "Macrorregiões" = setNames(paste0("macro:", terr$cod[terr$nivel == "macro"]), terr$nome[terr$nivel == "macro"]),
  "Regiões de saúde" = setNames(paste0("regiao:", regioes$cod), regioes$nome),
  "Municípios" = setNames(paste0("municipio:", muni$cod[order(muni$nome)]), sort(muni$nome)))

fmt_n <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
fmt_v <- function(x, u = "%", d = 1) ifelse(is.na(x), "não se aplica",
  paste0(formatC(x, format = "f", digits = d, decimal.mark = ","),
         if (u == "%") "%" else if (u %in% c("", "por 100")) "" else paste0(" ", u)))
unid  <- function(id) if (!is.null(catalogo[[id]]$unidade)) catalogo[[id]]$unidade else "%"
mult  <- function(id) if (!is.null(catalogo[[id]]$multiplicador)) catalogo[[id]]$multiplicador else 100
fonte_curta <- function(id) if (!is.null(catalogo[[id]]$fonte_curta)) catalogo[[id]]$fonte_curta else
  if (catalogo[[id]]$tipo == "censo") "IBGE, Censo 2022" else if (id == "c6_otimo_bom") "SIAPS" else "SIAPS; IBGE"
rotulo_x <- function(id) if (!is.null(catalogo[[id]]$eixo_x)) catalogo[[id]]$eixo_x else
  if (id == "c6_otimo_bom") "Equipes avaliadas" else "Pessoas com 60 anos ou mais"

# ---- Funil -------------------------------------------------------------------------------
calc_phi <- function(x, n, p0) {
  z <- (x / n - p0) / sqrt(p0 * (1 - p0) / n); q <- quantile(z, c(0.1, 0.9), na.rm = TRUE)
  max(1, mean(pmin(pmax(z, q[1]), q[2])^2, na.rm = TRUE))
}
classifica <- function(x, n, p0, phi) {
  se <- sqrt(phi * p0 * (1 - p0) / n); p <- x / n
  ifelse(p > p0 + 3.09 * se, "Muito acima da PB", ifelse(p > p0 + 1.96 * se, "Acima da PB",
  ifelse(p < p0 - 3.09 * se, "Muito abaixo da PB", ifelse(p < p0 - 1.96 * se, "Abaixo da PB", "Dentro do esperado"))))
}
cores_classe <- c("Muito acima da PB" = "#0E5A7A", "Acima da PB" = "#6FA3B8", "Dentro do esperado" = "#A3A9AD",
                  "Abaixo da PB" = "#E0A458", "Muito abaixo da PB" = "#B5562A")

caixa <- function(titulo, valor, sub = NULL) div(class = "caixa",
  div(class = "caixa-titulo", titulo), div(class = "caixa-valor", valor), if (!is.null(sub)) div(class = "caixa-sub", sub))

estilo <- "
:root{--pa-azul:#0E5A7A;--pa-azul-fundo:#0B4A65;--pa-mar:#E3EEF3;--pa-sol:#F2A541;--pa-terra:#C8553D;--pa-areia:#F4F7F9;--pa-tinta:#17262E;--pa-linha:#DCE4E9}
body{background:var(--pa-areia);color:var(--pa-tinta);overflow-x:hidden}
a{color:var(--pa-azul)}
:focus-visible{outline:3px solid var(--pa-sol)!important;outline-offset:2px}
/* ---- Acessibilidade: botão flutuante e preferências ---- */
.a11y-btn{position:fixed;left:14px;bottom:14px;z-index:2000;width:48px;height:48px;border-radius:50%;border:2px solid #fff;
  background:var(--pa-azul);color:#fff;font-size:1.35rem;display:flex;align-items:center;justify-content:center;box-shadow:0 2px 8px rgba(0,0,0,.25);cursor:pointer}
.a11y-painel{position:fixed;left:14px;bottom:72px;z-index:2000;width:min(300px,calc(100vw - 28px));background:#fff;color:var(--pa-tinta);
  border:1px solid var(--pa-linha);border-radius:12px;box-shadow:0 6px 24px rgba(0,0,0,.2);padding:14px 14px 10px}
.a11y-painel[hidden]{display:none}
.a11y-painel h2{font-size:1rem;font-weight:700;margin:0 0 8px;color:var(--pa-azul)}
.a11y-linha{display:flex;align-items:center;justify-content:space-between;gap:8px;padding:7px 0;border-top:1px solid var(--pa-linha);font-size:.92rem}
.a11y-linha:first-of-type{border-top:0}
.a11y-grupo{display:flex;gap:4px}
.a11y-grupo button,.a11y-tg{border:1px solid var(--pa-azul);background:#fff;color:var(--pa-azul);border-radius:8px;padding:3px 10px;font-weight:600;min-width:40px;min-height:34px}
.a11y-tg[aria-pressed='true']{background:var(--pa-azul);color:#fff}
.a11y-rodape{display:flex;justify-content:space-between;align-items:center;margin-top:8px;font-size:.8rem}
.a11y-rodape button{border:0;background:none;color:var(--pa-terra);text-decoration:underline;padding:0}
@media print{.a11y-btn,.a11y-painel,[vw]{display:none!important}}
html.a11y-links a{text-decoration:underline!important}
html.a11y-espaco body{letter-spacing:.04em;word-spacing:.12em}
html.a11y-espaco p,html.a11y-espaco li,html.a11y-espaco .c,html.a11y-espaco td{line-height:1.8!important}
html.a11y-contraste body,html.a11y-contraste .card,html.a11y-contraste .card-header,html.a11y-contraste .vg-card,html.a11y-contraste .bslib-sidebar-layout>.sidebar,
html.a11y-contraste .navbar,html.a11y-contraste .modal-content,html.a11y-contraste .dropdown-menu,html.a11y-contraste .a11y-painel,
html.a11y-contraste .vg-cab,html.a11y-contraste table,html.a11y-contraste th,html.a11y-contraste td,html.a11y-contraste .cit-bloco{background:#000!important;color:#fff!important;border-color:#fff!important}
html.a11y-contraste,html.a11y-contraste body{background:#000!important}
html.a11y-contraste body *{background-color:transparent!important;background-image:none!important;color:#fff;border-color:#888}
html.a11y-contraste [_echarts_instance_],html.a11y-contraste .graf{background-color:#fff!important;border:2px solid #fff;border-radius:6px}
html.a11y-contraste [_echarts_instance_] *{background-color:transparent!important}
html.a11y-contraste body nav.navbar,html.a11y-contraste body .navbar.navbar-default{background:#000!important}
html.a11y-contraste .marca div,html.a11y-contraste .marca small{color:#fff!important}
html.a11y-contraste body .navbar .nav-link.active{color:#fff!important;text-decoration:underline!important}
html.a11y-contraste .a11y-btn{background-color:#FFD400!important;color:#000!important;border-color:#000!important}
html.a11y-contraste .navbar,html.a11y-contraste .bslib-page-navbar>.navbar{border-bottom:2px solid #FFD400!important}
html.a11y-contraste a,html.a11y-contraste .nav-link,html.a11y-contraste .navbar-brand,html.a11y-contraste h1,html.a11y-contraste h2,html.a11y-contraste h3,
html.a11y-contraste h4,html.a11y-contraste h5{color:#FFD400!important}
html.a11y-contraste .text-muted,html.a11y-contraste small{color:#E6E6E6!important}
html.a11y-contraste .btn,html.a11y-contraste .a11y-grupo button,html.a11y-contraste .a11y-tg,html.a11y-contraste .form-select,html.a11y-contraste .form-control,
html.a11y-contraste .selectize-input,html.a11y-contraste .selectize-dropdown{background:#000!important;color:#fff!important;border:2px solid #FFD400!important}
html.a11y-contraste .a11y-tg[aria-pressed='true']{background:#FFD400!important;color:#000!important}
html.a11y-contraste .po-barra{background:#333!important}html.a11y-contraste .po-barra div{background:#FFD400!important}
html.a11y-contraste .grafico,html.a11y-contraste canvas{border:2px solid #fff}

.card{border-color:var(--pa-linha);box-shadow:none}
.bslib-sidebar-layout>.sidebar{background:#fff;border-color:var(--pa-linha)}
@media (max-width:576px){.marca small{display:none}.marca{font-size:.95rem}.marca img{width:30px;height:30px}}
@media (max-width:400px){.marca{font-size:.82rem!important;gap:6px}.navbar>.container-fluid{padding-left:8px;padding-right:8px}.navbar-brand{margin-right:4px;min-width:0;white-space:normal}}
.navbar{background:#fff!important;border-bottom:3px solid var(--pa-sol)}
.navbar .nav-link{font-weight:700}
.navbar .nav-link.active{color:var(--pa-azul)!important}
.marca{display:flex;align-items:center;gap:10px;color:var(--pa-azul);font-weight:700;line-height:1.1}
.marca img{width:38px;height:38px}
.marca small{display:block;font-weight:400;color:#55626A;font-size:.75rem}
.caixas{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:12px;margin:8px 0 14px}
@media (max-width:900px){.caixas{grid-template-columns:repeat(2,minmax(0,1fr))}}
.caixa{background:#fff;border:1px solid var(--pa-linha);border-top:3px solid var(--pa-azul);border-radius:10px;padding:10px 14px}
.caixa-titulo{font-size:.8rem;color:#55626A}
.caixa-valor{font-size:1.5rem;font-weight:700;color:var(--pa-tinta);line-height:1.2}
.caixa-sub{font-size:.78rem;color:#55626A}
.card-header{background:#fff;font-weight:600;color:var(--pa-azul)}
.subtitulo{color:#55626A;margin-bottom:4px}
.chip{display:inline-block;background:#EEF4F6;color:var(--pa-azul);border-radius:14px;padding:2px 10px;font-size:.8rem;margin:0 6px 4px 0}
.alerta-qualidade{background:#FBEDE8;border-left:4px solid var(--pa-terra);padding:8px 12px;border-radius:6px;font-size:.85rem;margin-bottom:10px}
.cit-bloco{border:1px solid #E7E2D6;border-radius:8px;padding:10px 12px;margin:0 0 10px;background:#FBFCFD}
.cit-bloco .cit-cab{display:flex;justify-content:space-between;align-items:center;gap:8px;margin-bottom:4px}
.cit-bloco .cit-cab b{color:#0E5A7A;font-size:.9rem}
.cit-texto{font-size:.93rem;line-height:1.55;overflow-wrap:anywhere}
.cit-texto.cod{font-family:ui-monospace,Consolas,monospace;font-size:.82rem;white-space:pre-wrap}
.cit-metodos li{margin-bottom:4px}
.rodape{font-size:.8rem;color:#55626A;border-top:1px solid #E7E2D6;margin-top:18px;padding:12px 4px}
.vg-cab{background:var(--pa-azul-fundo);color:#fff;border-radius:14px;padding:26px 30px 22px;margin-bottom:18px;position:relative;overflow:hidden}
.vg-cab::after{content:'';position:absolute;right:-60px;top:-60px;width:220px;height:220px;border-radius:50%;background:var(--pa-sol);opacity:.9}
.vg-cab>*{position:relative;z-index:1}
html.a11y-contraste .vg-cab::after{display:none}
.vg-cab>*{position:relative;z-index:1;max-width:820px}
.vg-cab .onde{font-size:.95rem;color:#CFE3EC}
.vg-cab h3{color:#fff;font-size:clamp(1.9rem,4vw,2.8rem);font-weight:600;line-height:1.05;margin:2px 0 10px;letter-spacing:-.02em}
.vg-num b,.caixa-valor,.vg-card .v,.cmp-num{font-variant-numeric:tabular-nums}
.vg-cab .frase{font-size:clamp(1.05rem,2vw,1.3rem);line-height:1.4;color:#fff}
.vg-cab .frase b{color:var(--pa-sol)}
.vg-cab .sub{color:#CFE3EC;font-size:.9rem;margin-top:8px}
.vg-cab .fontes{color:#9FC1CF;font-size:.76rem;margin-top:12px}
@media (max-width:576px){.vg-cab{padding:20px 18px}.vg-cab::after{display:none}.vg-cab{border-top:6px solid var(--pa-sol)}
  .marca small{display:none!important}.marca{font-size:.92rem!important}.marca img{width:28px!important;height:28px!important}
  .navbar>.container-fluid{padding-left:10px;padding-right:10px;flex-wrap:nowrap}.navbar-toggler{padding:4px 8px;margin-left:6px}
  .vg-num{grid-template-columns:1fr 1fr!important}.vg-num b{font-size:1.15rem!important}}
.vg-bloco{color:var(--pa-tinta);font-size:1.3rem;font-weight:700;margin:28px 0 10px}
.vg-grade{display:grid;grid-template-columns:repeat(auto-fill,minmax(250px,1fr));gap:12px}
.vg-proj{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(380px,100%),1fr));gap:14px}
.vg-proj .graf{height:340px;width:100%}
.vg-proj-fatos{display:grid;grid-template-columns:repeat(auto-fill,minmax(200px,1fr));gap:10px;margin-bottom:12px}
.vg-proj-fatos div{background:#fff;border:1px solid #E7E2D6;border-left:4px solid var(--pa-terra);border-radius:8px;padding:8px 12px}
.vg-proj-fatos b{display:block;font-size:1.25rem;color:var(--pa-tinta)}
.vg-proj-fatos span{font-size:.78rem;color:#55626A}
.vg-texto{font-size:.9rem;color:#34424A;max-width:980px}
.vg-causas{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(320px,100%),1fr));gap:14px;margin:4px 0 18px}
.vg-causas .cx{background:#fff;border:1px solid #E7E2D6;border-radius:10px;padding:12px 14px}
.vg-causas h6{font-size:.85rem;color:var(--pa-tinta);margin:0 0 8px;font-weight:700}
.vg-causas .l{display:grid;grid-template-columns:1fr 52px;gap:6px;align-items:center;font-size:.78rem;margin:5px 0}
.vg-causas .b{height:8px;background:#E9EEF0;border-radius:4px;overflow:hidden;margin-top:2px}
.vg-causas .b i{display:block;height:100%;background:var(--pa-azul)}
.vg-causas .p{text-align:right;font-weight:600;color:var(--pa-tinta)}
.vg-card{background:#fff;border:1px solid var(--pa-linha);border-radius:12px;padding:12px 14px;display:flex;flex-direction:column;gap:4px}
.vg-card .t{font-size:.85rem;color:#55626A;min-height:2.2em}
.vg-card .v{font-size:1.6rem;font-weight:700;color:var(--pa-tinta);line-height:1.1}
.vg-card .per,.ab-num .per{display:inline-block;align-self:flex-start;font-size:.72rem;font-weight:600;color:#0E5A7A;background:#E6F0F4;border-radius:999px;padding:1px 8px}
.vg-card .ler,.ab-num .ler{font-size:.74rem;color:#8A5A12;background:#FFF6E6;border-left:3px solid #F2A541;padding:4px 6px;border-radius:4px}
@media (min-width:768px){.vg-cab .fontes,.vg-cab .sub{max-width:calc(100% - 170px)}}
.ab-acoes{display:flex;flex-wrap:wrap;gap:8px;margin:2px 0 16px}
.ab-acoes .btn{white-space:normal}
.ab-perguntas{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(290px,100%),1fr));gap:14px;margin-bottom:22px}
.ab-q{background:#fff;border:1px solid var(--pa-linha);border-radius:12px;padding:14px 16px;display:flex;flex-direction:column;gap:12px}
.ab-q h4{font-size:1.02rem;font-weight:700;color:var(--pa-tinta);margin:0}
.ab-q h4 span{display:block;font-size:.78rem;font-weight:400;color:#55626A;margin-top:2px}
.ab-num{display:flex;flex-direction:column;gap:3px;border-top:1px solid #EEF1F3;padding-top:10px}
.ab-num .v{font-size:1.7rem;font-weight:700;color:var(--pa-tinta);line-height:1.1;font-variant-numeric:tabular-nums}
.ab-num .l{font-size:.86rem;color:#17262E}
.ab-num .d{font-size:.76rem;color:#55626A}
.ab-num a{font-size:.78rem}
.ab-conf{font-size:.8rem;color:#34424A;margin:0;padding-left:1.1em}
.ab-conf li{margin:4px 0}
.ab-parecidos{font-size:.84rem;background:#fff;border:1px solid var(--pa-linha);border-radius:10px;padding:8px 12px;margin:-6px 0 16px}
.aviso-mapa{font-size:.78rem;color:#8A5A12;background:#FFF6E6;border-left:3px solid #F2A541;padding:6px 10px;margin:8px 12px 0;border-radius:4px}
.vg-card .c{font-size:.78rem;color:#55626A}
.vg-card .r{font-size:.78rem;color:var(--pa-azul)}
.vg-card .aviso{font-size:.75rem;color:var(--pa-terra)}
.vg-card a{font-size:.78rem}
.vg-num{display:grid;grid-template-columns:repeat(auto-fill,minmax(185px,1fr));gap:0;background:#fff;border:1px solid var(--pa-linha);border-radius:12px;overflow:hidden}
.vg-num div{padding:12px 16px;border-right:1px solid var(--pa-linha);border-bottom:1px solid var(--pa-linha);margin:0 -1px -1px 0}
.vg-num b{display:block;font-size:1.4rem;color:var(--pa-tinta);line-height:1.15}
.vg-num em{display:block;font-style:normal;font-size:.8rem;font-weight:600;color:var(--pa-azul);margin:-2px 0 2px}
.vg-num span{font-size:.78rem;color:#55626A}
.vg-pos{position:relative;height:18px;margin:6px 4px 0}
.vg-pos .trilho{position:absolute;top:8px;left:0;right:0;height:3px;background:#E7E2D6;border-radius:2px}
.vg-pos .pb{position:absolute;top:2px;width:2px;height:14px;background:var(--pa-tinta)}
.vg-pos .eu{position:absolute;top:3px;width:12px;height:12px;margin-left:-6px;border-radius:50%;background:var(--pa-sol);border:2px solid #fff;box-shadow:0 0 0 1px var(--pa-sol)}
.vg-pos-leg{display:flex;justify-content:space-between;font-size:.68rem;color:#8A949A;margin:0 4px}
@media print{.navbar,.bslib-sidebar-layout>.sidebar,.no-print,.rodape a{display:none!important}
  .vg-card,.vg-num div{break-inside:avoid}body{background:#fff}}
.ref-box{background:#F1F7F3;border-left:4px solid #2E7D5B;border-radius:6px;padding:8px 12px;font-size:.84rem;margin:0 0 10px;color:#2A3A33}
.ref-nivel{font-weight:700;color:#2E7D5B;font-size:.86rem}
.ref-abc{margin-top:4px;color:#1F4D38}
.ref-fonte{margin-top:4px;font-size:.76rem;color:#55626A}
.po-linha{display:grid;grid-template-columns:minmax(120px,1.4fr) 2fr 60px 64px;gap:10px;align-items:center;padding:3px 0;font-size:.88rem}
.po-barra{background:var(--pa-mar);height:12px;border-radius:6px;overflow:hidden}
@media (max-width:480px){.po-linha{grid-template-columns:1fr auto auto;row-gap:2px}.po-linha .po-barra{grid-column:1 / -1;grid-row:2}}
.po-barra div{background:var(--pa-azul);height:100%}
.po-val{font-weight:700;text-align:right;font-variant-numeric:tabular-nums}
.po-n{color:#6A767C;text-align:right;font-size:.78rem}
.cmp-wrap{overflow-x:auto}
.cmp-tab{width:100%;border-collapse:collapse;font-size:.85rem}
.cmp-tab th{position:sticky;top:0;background:#fff;color:var(--pa-azul);border-bottom:2px solid #E7E2D6;padding:6px 8px;text-align:right;vertical-align:bottom}
.cmp-tab th:first-child{text-align:left}
.cmp-tab td{border-bottom:1px solid #EFEBE2;padding:6px 8px;vertical-align:top}
.cmp-ind{min-width:220px;max-width:340px}
.cmp-v{text-align:right;min-width:110px}
.cmp-num{font-weight:700;color:var(--pa-tinta)}
.cmp-n{font-size:.72rem;color:#6A767C}
.cmp-dot{display:inline-block;width:8px;height:8px;border-radius:50%;margin-right:4px}
.cmp-bloco td{background:#F4F1EA;color:var(--pa-azul);font-weight:700;font-size:.8rem;padding:4px 8px}
@media (max-width:600px){.cmp-ind{min-width:130px}.cmp-v{min-width:74px}.cmp-tab{font-size:.78rem}}
@media print{.cmp-tab{font-size:.72rem}.cmp-tab th{position:static}}
.autoria-sobre{border-left:4px solid var(--pa-sol);padding:6px 12px;background:var(--pa-areia);border-radius:6px;margin:10px 0}
"

# ---- Interface ---------------------------------------------------------------------------
ui <- page_navbar(
  title = div(class = "marca", tags$img(src = "marca.svg", alt = ""),
              div("Paraíba Amiga da Pessoa Idosa", tags$small("Painel de indicadores · por Matheus Spricido"))),
  window_title = "Paraíba Amiga da Pessoa Idosa – Painel de indicadores",
  header = tagList(tags$head(tags$script(src = "echarts.min.js"), tags$script(src = "graficos.js"), tags$style(estilo)),
    # Acessibilidade: botão flutuante (texto maior, alto contraste, espaçamento, links sublinhados, Libras)
    tags$button(type = "button", class = "a11y-btn no-print", id = "a11y-abrir", `aria-expanded` = "false", `aria-controls` = "a11y-painel",
                title = "Acessibilidade", `aria-label` = "Abrir opções de acessibilidade", HTML("&#9855;")),
    div(id = "a11y-painel", class = "a11y-painel no-print", role = "region", `aria-label` = "Opções de acessibilidade", hidden = NA,
      tags$h2("Acessibilidade"),
      div(class = "a11y-linha", span(id = "a11y-rot-fonte", "Tamanho do texto"),
          div(class = "a11y-grupo", role = "group", `aria-labelledby` = "a11y-rot-fonte",
              tags$button(type = "button", `data-a11y` = "menor", `aria-label` = "Diminuir texto", "A\u2212"),
              tags$button(type = "button", `data-a11y` = "normal", `aria-label` = "Texto no tamanho normal", "A"),
              tags$button(type = "button", `data-a11y` = "maior", `aria-label` = "Aumentar texto", "A+"))),
      div(class = "a11y-linha", span("Alto contraste"), tags$button(type = "button", class = "a11y-tg", `data-a11y` = "contraste", `aria-pressed` = "false", "Ativar")),
      div(class = "a11y-linha", span("Mais espaço entre linhas"), tags$button(type = "button", class = "a11y-tg", `data-a11y` = "espaco", `aria-pressed` = "false", "Ativar")),
      div(class = "a11y-linha", span("Sublinhar links"), tags$button(type = "button", class = "a11y-tg", `data-a11y` = "links", `aria-pressed` = "false", "Ativar")),
      div(class = "a11y-linha", span("Libras (VLibras)"), tags$button(type = "button", class = "a11y-tg", `data-a11y` = "libras", `aria-pressed` = "false", "Ativar")),
      div(class = "a11y-rodape", tags$button(type = "button", `data-a11y` = "restaurar", "Restaurar padrão"),
          span(class = "text-muted", "Fica salvo neste navegador")))),
  theme = bs_theme(version = 5, primary = "#0E5A7A", secondary = "#C8553D", warning = "#F2A541",
                   fg = "#17262E", bg = "#FFFFFF", "font-size-base" = "0.98rem",
                   base_font = font_link("Lexend", href = "https://fonts.googleapis.com/css2?family=Lexend:wght@300;400;600;700&display=swap"),
                   heading_font = font_link("Lexend", href = "https://fonts.googleapis.com/css2?family=Lexend:wght@300;400;600;700&display=swap")),
  fillable = FALSE,
  id = "abas",
  nav_panel(
    "Visão geral", value = "visao",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        selectInput("vg_terr", "Território", escolhas_terr, selected = "uf:25"),
        tags$small(class = "text-muted d-block mb-2",
          "Escolha a Paraíba, uma macrorregião, uma região de saúde ou um município. Cada cartão leva ao indicador completo."),
        actionButton("vg_comparar", "Comparar com a região, a macro e a Paraíba", icon = icon("table-columns"), class = "btn-primary btn-sm mb-2 no-print w-100", style = "white-space:normal"),
        actionButton("copiar_vg", "Copiar link desta visão", icon = icon("link"), class = "btn-outline-primary btn-sm no-print"),
        tags$button(class = "btn btn-outline-secondary btn-sm mt-2 no-print", onclick = "window.print()", icon("print"), " Imprimir / salvar PDF"),
        hr(),
        tags$small(class = "text-muted",
          "Barra de posição: o círculo laranja é o território; o traço escuro é a Paraíba; as pontas são o menor e o maior valor entre os 223 municípios.")
      ),
      uiOutput("vg_cabecalho"),
      uiOutput("vg_abertura"),
      uiOutput("vg_corpo"),
      uiOutput("vg_projecao_texto"),
      div(class = "vg-proj",
        card(card_header("Pessoas com 60 anos ou mais na população (%)"), div(id = "proj_pct", class = "graf")),
        card(card_header("Índice de envelhecimento: idosos para cada 100 crianças"), div(id = "proj_ie", class = "graf"))),
      tags$small(class = "text-muted d-block mb-3",
        "Fonte: IBGE, Projeções da População, Revisão 2024 (2000–2070); Revisão 2018 citada no texto (SIDRA, tabela 7358). Idosos = 60 anos ou mais; crianças = 0 a 14 anos. ",
        "A projeção se refere a 1º de julho de cada ano e inclui ajustes metodológicos do IBGE; por isso seus valores não coincidem exatamente com os do Censo 2022 usados nos cartões acima."),
      uiOutput("rodape_vg")
    )
  ),
  nav_panel(
    "Indicadores", value = "indicadores",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        selectInput("ind", "Indicador", escolhas, selected = names(catalogo)[1]),
        uiOutput("seletor_periodo"),
        uiOutput("seletor_recorte"),
        selectInput("macro", "Macrorregião", c("Todas", sort(unique(muni$macro)))),
        selectInput("regiao", "Região de saúde", c("Todas", regioes$nome)),
        selectInput("muni", "Município em destaque", c("Nenhum", sort(muni$nome))),
        conditionalPanel("input.muni != 'Nenhum'",
          checkboxInput("mesmo_porte", "Comparar com municípios do mesmo porte", FALSE)),
        tags$small(class = "text-muted", "Dica: clique em um município no mapa ou no gráfico para destacá-lo."),
        uiOutput("opcao_funil"),
        actionButton("ind_comparar", "Comparar territórios em todos os indicadores", icon = icon("table-columns"), class = "btn-primary btn-sm mt-2 w-100", style = "white-space:normal"),
        actionButton("copiar", "Copiar link desta visão", icon = icon("link"), class = "btn-outline-primary btn-sm mt-2"),
        uiOutput("nota_lateral")
      ),
      h4(textOutput("titulo"), class = "mb-1", style = "color:#0E5A7A"),
      uiOutput("subtitulo"),
      uiOutput("chips"),
      uiOutput("referencia_ind"),
      uiOutput("alerta"),
      uiOutput("caixas"),
      conditionalPanel("input.muni != 'Nenhum'",
        card(card_header(textOutput("ind_cmp_titulo", inline = TRUE)), div(id = "ind_cmp", style = "height:260px"),
             tags$small(class = "text-muted", textOutput("ind_cmp_nota", inline = TRUE)))),
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(6, 6)),
        card(card_header("Valor por município"), full_screen = TRUE, uiOutput("aviso_mapa"), div(id = "mapa", style = "height:440px")),
        card(card_header(textOutput("titulo_comp", inline = TRUE)), full_screen = TRUE, div(id = "funil", style = "height:440px"))
      ),
      conditionalPanel(sprintf("['%s'].includes(input.ind)", paste(ids_serie, collapse = "','")),
        card(card_header("Evolução no tempo"), div(id = "evolucao", style = "height:340px"),
             tags$small(class = "text-muted", textOutput("nota_evolucao", inline = TRUE)))),
      uiOutput("para_onde_ui"),
      uiOutput("evol_terr_ui"),
      uiOutput("uf_ui"),
      card(card_header("Recortes do indicador no território selecionado"), uiOutput("recortes_resumo")),
      card(
        card_header(class = "d-flex justify-content-between align-items-center",
                    "Tabela por município", downloadButton("baixar", "Baixar CSV", class = "btn-sm")),
        reactableOutput("tabela")
      ),
      card(card_header("Ficha do indicador"), uiOutput("ficha")),
      uiOutput("rodape")
    )
  ),
  nav_panel(
    "Comparar", value = "comparar",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        selectizeInput("cmp_terr", "Territórios (até 5)", escolhas_terr, selected = "uf:25", multiple = TRUE,
                       options = list(maxItems = 5, plugins = list("remove_button"), placeholder = "Escolha até 5 territórios")),
        uiOutput("cmp_atalho"),
        selectInput("cmp_recorte", "Recorte", c("Total" = "total|total", "Homens" = "sexo|homens", "Mulheres" = "sexo|mulheres")),
        selectInput("cmp_periodo", "Período", c("Mais recente de cada indicador" = "padrao", setNames(anos_cmp, anos_cmp))),
        conditionalPanel("input.cmp_periodo != 'padrao'",
          checkboxInput("cmp_so_ano", "Só indicadores do ano selecionado", FALSE)),
        selectInput("cmp_ind", "Indicador do gráfico", escolhas, selected = "mort_60"),
        checkboxInput("cmp_br", "Mostrar Nordeste e Brasil (só com a mesma definição)", TRUE),
        downloadButton("cmp_baixar", "Baixar a tabela (CSV)", class = "btn-sm btn-outline-primary no-print"),
        tags$button(class = "btn btn-outline-secondary btn-sm mt-2 no-print", onclick = "window.print()", icon("print"), " Imprimir / salvar PDF"),
        actionButton("copiar_cmp", "Copiar link desta comparação", icon = icon("link"), class = "btn-outline-primary btn-sm mt-2 no-print"),
        hr(),
        tags$small(class = "text-muted",
          "Posição: 1º = maior valor entre os 223 municípios (não é nota). ",
          "Situação no funil: só nos indicadores de serviço; mostra se o município se afasta da Paraíba mais do que o acaso explicaria, sem dizer se é bom ou ruim.")
      ),
      h4("Comparar territórios", class = "mb-1", style = "color:#0E5A7A"),
      uiOutput("cmp_sub"),
      card(card_header(textOutput("cmp_graf_titulo", inline = TRUE)),
           conditionalPanel("output.cmp_tem_dados === 'true'", div(id = "cmp_graf", style = "height:360px")),
           conditionalPanel("output.cmp_tem_dados === 'false'", tags$p(class = "text-muted my-3", role = "status",
             "Sem dados para este indicador no período, recorte e territórios selecionados.")),
           tags$small(class = "text-muted", textOutput("cmp_graf_nota", inline = TRUE))),
      uiOutput("cmp_evol_ui"),
      card(card_header("Todos os indicadores lado a lado"), uiOutput("cmp_tabela")),
      uiOutput("rodape_cmp")
    )
  ),
  nav_panel(
    "Como citar", value = "citar",
    card(
      h4("Como citar o painel", style = "color:#0E5A7A"),
      p("O painel pode ser usado em artigos, trabalhos de conclusão, dissertações, notas técnicas, relatórios de gestão e apresentações. ",
        "Cite o painel e, sempre que possível, também a fonte primária do dado (SIM, SIH, SINAN, IBGE, SIAPS etc.). ",
        "A data de acesso abaixo é a de hoje; troque pela data em que você consultou o dado."),
      p(class = "small", HTML('<strong>Licença:</strong> os dados, textos e gráficos do painel podem ser copiados, adaptados e republicados, inclusive para fins comerciais, desde que citada a fonte (<a href="https://creativecommons.org/licenses/by/4.0/deed.pt_BR" target="_blank">Creative Commons Atribuição 4.0, CC BY 4.0</a>). Os dados de origem seguem as condições de cada fonte oficial.')),
      uiOutput("cit_painel")
    ),
    card(
      h5("Citar um indicador"),
      p(class = "text-muted", "Escolha o indicador e o período usados no seu texto. Sai a frase de fonte para tabela ou figura, ",
        "a referência da fonte primária e um link que abre o painel exatamente nesse indicador."),
      layout_columns(col_widths = c(6, 3, 3),
        selectInput("cit_ind", "Indicador", escolhas, selected = names(catalogo)[1]),
        uiOutput("cit_per_ui"),
        selectInput("cit_muni", "Município (opcional)", c("Nenhum", sort(muni$nome)))),
      uiOutput("cit_indicador")
    ),
    card(
      h5("Boas práticas ao usar os números"),
      tags$ul(
        tags$li("Informe o período e o recorte (território, sexo, faixa etária) junto de cada número."),
        tags$li("Dados do ano mais recente do SIM e do SINAN são preliminares e podem mudar; informe a versão do painel e a data de acesso."),
        tags$li("Taxas de município pequeno oscilam muito: prefira janelas de 3 anos ou a média móvel e mencione o selo 'instável' quando aparecer."),
        tags$li("Valores de Brasil, Nordeste e UFs nas taxas são padronizados pela estrutura etária de 60+ da Paraíba; diga isso ao compará-los."),
        tags$li("A linha 'alcançável na PB' (método ABC) é referência, não meta oficial. Só a vacina contra influenza tem meta oficial (90%)."),
        tags$li("Não classifique municípios como bons ou ruins a partir do painel sem meta ou classificação oficial.")
      ),
      h5("Métodos usados no painel"),
      tags$ul(class = "cit-metodos",
        tags$li(HTML("Gráfico de funil: SPIEGELHALTER, D. J. Funnel plots for comparing institutional performance. <em>Statistics in Medicine</em>, v. 24, n. 8, p. 1185-1202, 2005.")),
        tags$li(HTML("Referência alcançável (ABC): KIEFE, C. I. et al. Identifying achievable benchmarks of care: concepts and methodology. <em>International Journal for Quality in Health Care</em>, v. 10, n. 5, p. 443-447, 1998.")),
        tags$li("Lista de condições sensíveis à Atenção Primária: BRASIL. Ministério da Saúde. Secretaria de Atenção à Saúde. Portaria nº 221, de 17 de abril de 2008.")
      ),
      p(tags$small("Fórmula, numerador, denominador, fonte e cuidados de cada indicador estão na ficha técnica, na aba Indicadores. ",
                   "O código e o registro de decisões ficam no ",
                   HTML('<a href="https://github.com/matheusspricido/painel-pessoa-idosa-pb" target="_blank">repositório aberto</a>.')))
    )
  ),
  nav_panel(
    "Sobre", value = "sobre",
    card(
      h4("Sobre o painel", style = "color:#0E5A7A"),
      p("Paraíba Amiga da Pessoa Idosa é um painel público para a gestão estadual e municipal acompanhar a situação da ",
        "pessoa idosa na Paraíba (223 municípios, 16 regiões de saúde, 3 macrorregiões)."),
      div(class = "autoria-sobre",
        p(strong("Idealização, levantamento de dados e desenvolvimento: Matheus Spricido.")),
        p("Validação técnica: Secretaria de Estado da Saúde da Paraíba (SES-PB).")),
      h5("Regras de leitura"),
      tags$ul(
        tags$li("Um recorte (sexo, faixa etária, situação do domicílio) só aparece quando há numerador e denominador para ele."),
        tags$li("Valores de região, macrorregião e Paraíba são a soma dos numeradores dividida pela soma dos denominadores."),
        tags$li("Nenhum município é rotulado como bom ou ruim sem meta ou classificação oficial."),
        tags$li("Indicadores do Censo são contagem completa: o painel mostra posição, não margem de erro."),
        tags$li("Nos indicadores da Atenção Primária, o gráfico de funil mostra quem se afasta da Paraíba mais do que o acaso explicaria; valores com menos de 20 eventos recebem o selo 'instável'."),
        tags$li("Porte do município (população total, Censo 2022): até 5 mil, 5 a 10 mil, 10 a 20 mil, 20 a 50 mil, 50 mil ou mais."),
        tags$li("Nordeste, Brasil e as 27 UFs só aparecem quando a definição é a mesma (mesma idade, mesma causa, mesma fonte e mesmo período). Taxas comparadas entre UFs são padronizadas pela estrutura etária de 60+ da Paraíba."),
        tags$li("Período: cada indicador abre na janela mais recente; SIM, SIH e SINAN também podem ser vistos ano a ano (2015–2025), sempre com o denominador do próprio ano. Em município pequeno, prefira a média móvel de 3 anos."),
        tags$li("Referência: cada indicador diz se existe meta oficial, diretriz, meta histórica ou nenhuma meta, com a fonte. Onde a direção é clara e o método se aplica, o painel mostra o valor alcançável na PB (método ABC): o que os municípios com melhor resultado já atingem. É referência, não meta.")
      ),
      uiOutput("sobre_atualizacao"),
      p(tags$small("Código aberto: ", tags$a(href = "https://github.com/matheusspricido/painel-pessoa-idosa-pb", target = "_blank",
                                            "github.com/matheusspricido/painel-pessoa-idosa-pb"),
                   ". Dados e textos do painel: licença CC BY 4.0 (cite a fonte). Gráficos: Apache ECharts (licença Apache 2.0). Malha municipal: IBGE."))
    )
  )
)

# ---- Servidor ----------------------------------------------------------------------------
server <- function(input, output, session) {

  regiao_pendente <- reactiveVal(NULL); recorte_pendente <- reactiveVal(NULL); periodo_pendente <- reactiveVal(NULL)
  url_pronta <- reactiveVal(FALSE)   # só reescreve o endereço depois de ler o link recebido

  observeEvent(input$parametros_url, {
    q <- input$parametros_url
    if (!is.null(q$ind) && q$ind %in% names(catalogo)) updateSelectInput(session, "ind", selected = q$ind)
    if (!is.null(q$muni) && q$muni %in% muni$nome) updateSelectInput(session, "muni", selected = q$muni)
    if (!is.null(q$per) && !identical(q$aba, "comparar")) {   # link antigo com só o ano (ex.: 2025) acha "2025 (dados incompletos)"
      pp <- q$per; ind0 <- if (!is.null(q$ind) && q$ind %in% names(catalogo)) q$ind else names(catalogo)[1]
      ps0 <- unique(dados_ind(ind0)$periodo); if (!pp %in% ps0) { k <- ps0[eh_ano(ps0) & substr(ps0, 1, 4) == substr(pp, 1, 4)]; if (length(k)) pp <- k[1] }
      periodo_pendente(pp) }
    if (!is.null(q$recorte)) recorte_pendente(list(ind = if (is.null(q$ind)) "pct_60" else q$ind, rec = q$recorte))
    if (!is.null(q$terr) && q$terr %in% unlist(escolhas_terr)) updateSelectInput(session, "vg_terr", selected = q$terr)
    if (!is.null(q$aba) && q$aba %in% c("visao", "indicadores", "comparar", "citar", "sobre")) nav_select("abas", q$aba)
    if (identical(q$aba, "comparar")) {
      if (!is.null(q$cmp)) { v <- intersect(strsplit(q$cmp, ",", fixed = TRUE)[[1]], unlist(escolhas_terr)); if (length(v)) updateSelectizeInput(session, "cmp_terr", selected = head(v, 5)) }
      if (!is.null(q$ind) && q$ind %in% names(catalogo)) updateSelectInput(session, "cmp_ind", selected = q$ind)
      if (!is.null(q$rec) && q$rec %in% c("total|total", "sexo|homens", "sexo|mulheres")) updateSelectInput(session, "cmp_recorte", selected = q$rec)
      if (!is.null(q$per) && q$per %in% anos_cmp) updateSelectInput(session, "cmp_periodo", selected = q$per)
    }
    if (!is.null(q$regiao)) regiao_pendente(q$regiao)
    if (!is.null(q$macro) && q$macro %in% muni$macro) updateSelectInput(session, "macro", selected = q$macro)
    else if (!is.null(q$regiao)) updateSelectInput(session, "regiao", selected = q$regiao)
    if (length(q) > 1) later::later(function() url_pronta(TRUE), 1.5) else url_pronta(TRUE)
  }, once = TRUE)

  observeEvent(input$macro, {
    regs <- if (input$macro == "Todas") regioes else regioes[regioes$macro == input$macro, ]
    sel <- if (!is.null(regiao_pendente()) && regiao_pendente() %in% regs$nome) regiao_pendente() else "Todas"
    regiao_pendente(NULL)
    updateSelectInput(session, "regiao", choices = c("Todas", regs$nome), selected = sel)
  }, ignoreInit = TRUE)

  ficha <- reactive(catalogo[[input$ind]])
  u <- reactive(unid(input$ind))
  eh_servico <- reactive(ficha()$tipo == "servico")
  base_todos <- reactive(dados_ind(input$ind))
  periodos_ind <- reactive({ ps <- unique(base_todos()$periodo); c(ps[1], sort(ps[-1], decreasing = TRUE)) })
  output$seletor_periodo <- renderUI({
    ps <- periodos_ind(); if (length(ps) < 2) return(NULL)
    pend <- isolate(periodo_pendente()); sel <- if (!is.null(pend) && pend %in% ps) pend else ps[1]
    if (!is.null(pend) && pend %in% ps) periodo_pendente(NULL)
    selectInput("periodo", "Período", ps, selected = sel)
  })
  periodo <- reactive(if (!is.null(input$periodo) && input$periodo %in% periodos_ind()) input$periodo
                       else if (!is.null(periodo_pendente()) && periodo_pendente() %in% periodos_ind()) periodo_pendente() else periodos_ind()[1])

  base <- reactive({ b <- base_todos(); b[b$periodo == periodo(), ] })

  # Recorte: só os permitidos na ficha (regra 1)
  output$seletor_recorte <- renderUI({
    rec <- unlist(ficha()$recortes)
    if (!length(rec) || !any(base()$recorte_tipo %in% rec))
      return(tags$small(class = "text-muted d-block mb-2", "Sem recortes disponíveis para este indicador neste período."))
    b <- base(); ops <- c("Total" = "total|total")
    for (r in rec) {
      vals <- unique(b$recorte_valor[b$recorte_tipo == r]); if (!length(vals)) next
      ops <- c(ops, setNames(paste(r, vals, sep = "|"), paste0(rotulo_recorte[r], ": ", rv_label(vals))))
    }
    pend <- isolate(recorte_pendente()); atual <- isolate(input$recorte)
    sel <- if (!is.null(atual) && atual %in% ops) atual else "total|total"   # re-desenho não apaga a escolha
    if (!is.null(pend) && identical(pend$ind, input$ind)) { if (pend$rec %in% ops) sel <- pend$rec; recorte_pendente(NULL) }  # mantém o pendente até o indicador certo carregar
    selectInput("recorte", "Recorte", ops, selected = sel)
  })
  recorte <- reactive({
    r <- if (is.null(input$recorte)) "total|total" else input$recorte
    p <- strsplit(r, "|", fixed = TRUE)[[1]]
    b <- base(); if (!any(b$recorte_tipo == p[1] & b$recorte_valor == p[2])) p <- c("total", "total")
    list(tipo = p[1], valor = p[2], rotulo = if (p[1] == "total") "Total" else paste0(rotulo_recorte[p[1]], ": ", rv_label(p[2])))
  })

  observe({
    req(url_pronta())
    if (identical(input$abas, "citar"))
      session$sendCustomMessage("url", list(aba = "citar"))
    else if (identical(input$abas, "visao"))
      session$sendCustomMessage("url", list(aba = "visao", terr = input$vg_terr))
    else if (identical(input$abas, "comparar"))
      session$sendCustomMessage("url", list(aba = "comparar", cmp = paste(input$cmp_terr, collapse = ","), ind = input$cmp_ind,
                                            rec = if (!identical(input$cmp_recorte, "total|total")) input$cmp_recorte,
                                            per = if (!identical(input$cmp_periodo, "padrao")) input$cmp_periodo))
    else
      session$sendCustomMessage("url", list(aba = "indicadores", ind = input$ind, per = if (!is.null(input$periodo) && input$periodo != periodos_ind()[1]) input$periodo, recorte = input$recorte, macro = input$macro,
                                            regiao = input$regiao, muni = input$muni))
  })
  # ---- Como citar ----
  URL_PAINEL <- "https://matheusspricido.github.io/painel-pessoa-idosa-pb/"
  mes_abnt <- c("jan.", "fev.", "mar.", "abr.", "maio", "jun.", "jul.", "ago.", "set.", "out.", "nov.", "dez.")
  mes_van  <- c("jan", "fev", "mar", "abr", "maio", "jun", "jul", "ago", "set", "out", "nov", "dez")
  hoje <- function() { d <- Sys.Date(); list(d = as.integer(format(d, "%d")), m = as.integer(format(d, "%m")), a = format(d, "%Y")) }
  ano_versao <- sub(".*/", "", versao$gerado_em)
  bloco_cit <- function(rotulo, id_txt, conteudo, cod = FALSE)
    div(class = "cit-bloco",
        div(class = "cit-cab", tags$b(rotulo),
            tags$button(type = "button", class = "btn btn-outline-primary btn-sm cit-copiar", `data-alvo` = id_txt, icon("copy"), " Copiar")),
        div(id = id_txt, class = paste("cit-texto", if (cod) "cod"), conteudo))

  output$cit_painel <- renderUI({
    h <- hoje(); v <- versao$versao
    tagList(
      bloco_cit("ABNT (NBR 6023:2018)", "cit_abnt", HTML(paste0(
        "SPRICIDO, Matheus. <strong>Paraíba Amiga da Pessoa Idosa</strong>: painel de indicadores. Versão ", v, ". João Pessoa, ", ano_versao,
        ". Painel eletrônico. Disponível em: ", URL_PAINEL, ". Acesso em: ", h$d, " ", mes_abnt[h$m], " ", h$a, "."))),
      bloco_cit("Vancouver", "cit_van", paste0(
        "Spricido M. Paraíba Amiga da Pessoa Idosa: painel de indicadores [Internet]. Versão ", v, ". João Pessoa: [s.n.]; ", ano_versao,
        " [citado ", h$a, " ", mes_van[h$m], " ", h$d, "]. Disponível em: ", URL_PAINEL)),
      bloco_cit("APA (7ª ed.)", "cit_apa", HTML(paste0(
        "Spricido, M. (", ano_versao, "). <em>Paraíba Amiga da Pessoa Idosa: Painel de indicadores</em> (Versão ", v, ") [Painel de dados]. ", URL_PAINEL))),
      bloco_cit("BibTeX", "cit_bib", paste0(
        "@misc{spricido", ano_versao, "painel,\n",
        "  author       = {Spricido, Matheus},\n",
        "  title        = {Para{\\'\\i}ba Amiga da Pessoa Idosa: painel de indicadores},\n",
        "  year         = {", ano_versao, "},\n",
        "  version      = {", v, "},\n",
        "  howpublished = {\\url{", URL_PAINEL, "}},\n",
        "  note         = {Acesso em: ", h$d, " ", mes_abnt[h$m], " ", h$a, "}\n}"), cod = TRUE)
    )
  })

  ref_primaria <- function(id) {
    h <- hoje(); ac <- paste0(" Acesso em: ", h$d, " ", mes_abnt[h$m], " ", h$a, ".")
    tab <- "Disponível em: http://tabnet.datasus.gov.br."
    refs <- list(
      SIM   = paste0("BRASIL. Ministério da Saúde. Sistema de Informações sobre Mortalidade (SIM). Brasília, DF: DATASUS. ", tab, ac),
      SIH   = if (grepl("microdados", fonte_curta(id))) paste0("BRASIL. Ministério da Saúde. Sistema de Informações Hospitalares do SUS (SIH/SUS): arquivos de AIH reduzida (RD), todas as UFs. Brasília, DF: DATASUS. Disponível em: https://datasus.saude.gov.br/transferencia-de-arquivos/.", ac)
              else paste0("BRASIL. Ministério da Saúde. Sistema de Informações Hospitalares do SUS (SIH/SUS). Brasília, DF: DATASUS. ", tab, ac),
      SINAN = paste0("BRASIL. Ministério da Saúde. Sistema de Informação de Agravos de Notificação (SINAN): violência interpessoal/autoprovocada. Brasília, DF: DATASUS. ", tab, ac),
      CNES  = paste0("BRASIL. Ministério da Saúde. Cadastro Nacional de Estabelecimentos de Saúde (CNES). Brasília, DF: DATASUS. ", tab, ac),
      PNI   = paste0("BRASIL. Ministério da Saúde. Sistema de Informação do Programa Nacional de Imunizações (SI-PNI/RNDS): microdados de vacinação. Brasília, DF: Ministério da Saúde. Disponível em: https://dadosabertos.saude.gov.br.", ac),
      SIAPS = paste0("BRASIL. Ministério da Saúde. Secretaria de Atenção Primária à Saúde. Sistema de Informação para a Atenção Primária à Saúde (Siaps): relatórios públicos. Brasília, DF: Ministério da Saúde.", ac),
      MS    = paste0("BRASIL. Ministério da Saúde. Estimativas populacionais por município, idade e sexo, 2000-2025. Brasília, DF: DATASUS. ", tab, ac),
      IBGE  = paste0("IBGE. Censo Demográfico 2022. Rio de Janeiro: IBGE, 2023. Disponível em: https://sidra.ibge.gov.br.", ac))
    fc <- fonte_curta(id); chaves <- character()
    if (grepl("SIM", fc)) chaves <- c(chaves, "SIM"); if (grepl("SIH", fc)) chaves <- c(chaves, "SIH")
    if (grepl("SINAN", fc)) chaves <- c(chaves, "SINAN"); if (grepl("CNES", fc)) chaves <- c(chaves, "CNES")
    if (grepl("PNI", fc)) chaves <- c(chaves, "PNI"); if (grepl("SIAPS", fc)) chaves <- c(chaves, "SIAPS")
    if (grepl("IBGE", fc)) chaves <- c(chaves, "IBGE")
    if (grepl("(^|; )MS$", fc) || grepl("Estimativas populacionais do Ministério", paste(catalogo[[id]]$fonte_denominador, ""))) chaves <- c(chaves, "MS")
    unname(unlist(refs[unique(chaves)]))
  }

  output$cit_per_ui <- renderUI({
    ps <- unique(dados_ind(input$cit_ind)$periodo); ps <- c(ps[1], sort(ps[-1], decreasing = TRUE))
    selectInput("cit_per", "Período", ps, selected = ps[1])
  })

  output$cit_indicador <- renderUI({
    id <- input$cit_ind; f <- catalogo[[id]]; req(f)
    per <- if (!is.null(input$cit_per) && input$cit_per %in% dados_ind(id)$periodo) input$cit_per else unique(dados_ind(id)$periodo)[1]
    h <- hoje()
    q <- c(aba = "indicadores", ind = id, per = if (per != unique(dados_ind(id)$periodo)[1]) per,
           muni = if (!is.null(input$cit_muni) && input$cit_muni != "Nenhum") input$cit_muni)
    link <- paste0(URL_PAINEL, "?", paste(names(q), vapply(q, utils::URLencode, "", reserved = TRUE), sep = "=", collapse = "&"))
    terr_txt <- if (!is.null(input$cit_muni) && input$cit_muni != "Nenhum") paste0(input$cit_muni, " (PB)") else "Paraíba e municípios"
    prim <- ref_primaria(id)
    tagList(
      bloco_cit("Fonte para tabela ou figura", "cit_fonte", paste0(
        "Fonte: ", if (f$tipo == "censo") "IBGE, Censo Demográfico 2022" else paste0(fonte_curta(id), ", ", per), ". Elaborado a partir do painel Paraíba Amiga da Pessoa Idosa, versão ", versao$versao,
        " (Spricido, ", ano_versao, "). Indicador: ", f$nome, ". Território: ", terr_txt, ". Acesso em: ", h$d, " ", mes_abnt[h$m], " ", h$a, ".")),
      bloco_cit("Fonte primária do dado (citar também, ABNT)", "cit_prim", lapply(prim, function(r) div(r, style = "margin-bottom:6px"))),
      p(class = "text-muted small", "Detalhe da seleção usada: ", f$fonte_numerador,
        if (!is.null(f$fonte_denominador) && !f$fonte_denominador %in% c("Mesma fonte.", f$fonte_numerador)) paste0(" Denominador: ", f$fonte_denominador)),
      bloco_cit("Link direto para este indicador", "cit_link", link),
      if (!is.null(f$situacao) && f$situacao != "definitivo")
        p(class = "text-muted small", paste0("Situação deste indicador: ", f$situacao, ". Informe isso no texto."))
    )
  })

  observeEvent(input$copiar, session$sendCustomMessage("copiar_link", list()))
  observeEvent(input$copiar_vg, session$sendCustomMessage("copiar_link", list()))
  observeEvent(input$link_copiado, showNotification("Link copiado.", duration = 3))
  observeEvent(input$clique_municipio, {
    novo <- if (identical(input$muni, input$clique_municipio)) "Nenhum" else input$clique_municipio
    updateSelectInput(session, "muni", selected = novo)
  })

  # Linhas do recorte escolhido
  sel <- reactive({ b <- base(); r <- recorte(); b[b$recorte_tipo == r$tipo & b$recorte_valor == r$valor, ] })
  linha_nivel <- function(nivel, cod) { s <- sel(); s[s$nivel == nivel & s$cod == cod, ] }
  pb <- reactive(linha_nivel("uf", "25"))
  p0 <- reactive(pb()$numerador / pb()$denominador)

  porte_dest <- reactive(if (input$muni != "Nenhum") muni$porte[muni$nome == input$muni] else NA)
  no_recorte <- reactive({
    d <- muni
    if (input$macro != "Todas") d <- d[d$macro == input$macro, ]
    if (!is.null(input$regiao) && input$regiao != "Todas") d <- d[d$regiao_saude_nome == input$regiao, ]
    if (isTRUE(input$mesmo_porte) && !is.na(porte_dest())) d <- d[d$porte == porte_dest(), ]
    d$cod
  })

  output$opcao_funil <- renderUI(if (eh_servico())
    checkboxInput("ajuste", "Considerar que os municípios registram de formas diferentes (recomendado)", TRUE))
  phi <- reactive({
    if (!eh_servico() || isFALSE(input$ajuste)) return(1)
    d <- dados(); d <- d[!is.na(d$valor) & d$denominador > 0, ]; calc_phi(d$numerador, d$denominador, p0())
  })

  dados <- reactive({
    s <- sel(); d <- s[s$nivel == "municipio", ]
    d <- merge(d, muni[, c("cod", "nome", "macro", "regiao_saude", "regiao_saude_nome", "porte")], by = "cod")
    d$recorte <- d$cod %in% no_recorte()
    d
  })
  dados_cls <- reactive({
    d <- dados()
    d$classe <- if (eh_servico()) classifica(d$numerador, d$denominador, p0(), phi()) else "Municípios"
    d$alerta <- ifelse(input$ind == "aval_multidimensional" & recorte()$tipo == "total" & !is.na(d$valor) & d$valor < 1,
                       "Registro abaixo de 1%: provável falha de envio do procedimento (sistema próprio)", "")
    d
  })

  territorio <- reactive({
    if (!is.null(input$regiao) && input$regiao != "Todas") list(nivel = "regiao", cod = regioes$cod[regioes$nome == input$regiao], nome = input$regiao)
    else if (input$macro != "Todas") list(nivel = "macro", cod = paste0("M", input$macro), nome = paste("Macrorregião", input$macro))
    else list(nivel = "uf", cod = "25", nome = "Paraíba")
  })

  output$titulo <- renderText(ficha()$nome)
  output$subtitulo <- renderUI(tags$p(class = "subtitulo",
    paste0("Período: ", periodo(), " · Fonte: ", fonte_curta(input$ind), " · Situação: ", ficha()$situacao)))
  output$chips <- renderUI(div(
    span(class = "chip", paste("Recorte:", recorte()$rotulo)),
    span(class = "chip", paste("Território:", territorio()$nome)),
    if (input$muni != "Nenhum") span(class = "chip", paste("Destaque:", input$muni,
                                                           if (isTRUE(input$mesmo_porte)) paste0("(porte ", porte_dest(), ")") else ""))))
  output$referencia_ind <- renderUI(caixa_ref(input$ind))
  output$titulo_comp <- renderText(if (eh_servico()) "Comparação com a Paraíba (gráfico de funil)" else "Municípios por região de saúde")

  output$alerta <- renderUI({
    if (identical(ficha()$id, "icsap_60") && !is.null(conf_sih))
      return(div(class = "alerta-qualidade", strong("Conferência com o TabNet: "), texto_conf_sih()))
    d <- dados_cls(); a <- d[d$recorte & d$alerta != "", ]
    if (!nrow(a)) return(NULL)
    div(class = "alerta-qualidade", strong("Atenção à qualidade do registro: "),
        paste0(nrow(a), " município(s) com registro abaixo de 1%, provavelmente por falha de envio do procedimento ",
               "(sistema próprio): ", paste(head(a$nome[order(-a$denominador)], 6), collapse = ", "),
               if (nrow(a) > 6) " e outros." else "."), " Os valores desses municípios não indicam ausência de cuidado.")
  })

  output$nota_lateral <- renderUI(tagList(hr(),
    tags$small(class = "text-muted d-block",
      if (eh_servico()) "Fora dos limites do funil indica diferença maior do que o acaso explicaria, não qualidade do serviço."
      else if (grepl("^interna_n", input$ind)) "Fluxo de internação: o valor depende sobretudo de haver hospital no território, por isso a comparação mostra posição, sem funil. Destaque um município para ver para onde vão as internações."
      else if (ficha()$tipo == "rede") "Rede: o serviço é contado onde está o estabelecimento e atende moradores de outros municípios. Leia pela região e pela macro; a comparação mostra posição, não desempenho."
      else "Censo é contagem completa: não há margem de erro. A comparação mostra posição, não desempenho."),
    div(class = "mt-2", if (ficha()$situacao == "preliminar") tags$span(class = "badge text-bg-warning", "Dado preliminar")
                        else tags$span(class = "badge text-bg-success", "Dado definitivo"))))

  output$caixas <- renderUI({
    t <- territorio(); lt <- linha_nivel(t$nivel, t$cod); d <- dados_cls(); r <- d[d$recorte & !is.na(d$valor), ]
    nota <- if (nrow(lt) && lt$nota != "") paste0(" (", lt$nota, ")") else ""
    c1 <- caixa(paste0(t$nome, if (recorte()$tipo != "total") paste0(" · ", recorte()$rotulo) else "",
                       " · ", if (ficha()$tipo == "censo") "Censo 2022" else periodo()), fmt_v(lt$valor, u()),
                paste(c(if (t$nivel != "uf") paste("Paraíba:", fmt_v(pb()$valor, u())) else "valor do estado",
                        if (recorte()$tipo == "total" && periodo() == periodos_ind()[1]) txt_br(input$ind, u()),
                        if (recorte()$tipo == "total" && t$nivel == "uf" && periodo() == periodos_ind()[1]) pos_uf(input$ind),
                        if (nrow(lt)) txt_meta(input$ind, lt$valor, periodo())), collapse = " · "))
    rc <- rot_cont(input$ind, periodo())
    c2 <- if (!is.null(rc)) caixa(if (grepl("vacinad", rc)) "Pessoas vacinadas no período" else "Casos no período", fmt_n(lt$numerador), paste0(rc, nota, if (grepl("ajustada por idade", ficha()$nome)) " · taxa ajustada por idade" else ""))
          else if (!is.null(ficha()$rotulo_razao)) caixa(ficha()$rotulo_razao[1], fmt_n(lt$numerador), paste0(sub("{den}", fmt_n(lt$denominador), ficha()$rotulo_razao[2], fixed = TRUE), nota))
          else caixa("Numerador / denominador", fmt_n(lt$numerador), paste0("de ", fmt_n(round(lt$denominador)),
                     if (!is.null(ficha()$denominador_curto)) paste0(" ", ficha()$denominador_curto) else "", nota))
    c3 <- if (eh_servico() && ficha()$painel >= 2) caixa("Municípios fora do esperado",
            paste(sum(r$classe == "Muito acima da PB"), "acima ·", sum(r$classe == "Muito abaixo da PB"), "abaixo"), "fora do limite de 99,8% do funil")
          else if (eh_servico()) caixa("Municípios muito abaixo da PB", paste(sum(r$classe == "Muito abaixo da PB"), "de", nrow(r)), "fora do limite de 99,8% do funil")
          else if (nrow(r)) caixa("Faixa entre os municípios", paste(fmt_v(min(r$valor), u()), "a", fmt_v(max(r$valor), u())),
                                  { nmin <- sum(r$valor == min(r$valor)); paste0(if (nmin > 1) paste(nmin, "municípios no mínimo") else r$nome[which.min(r$valor)], " – ", r$nome[which.max(r$valor)]) }) else caixa("Faixa", "—")
    c4 <- if (input$muni != "Nenhum") {
      dm <- d[d$nome == input$muni, ]; pares <- d[d$porte == porte_dest() & !is.na(d$valor), ]
      caixa(paste(input$muni, "· mesmo porte"), if (nrow(dm) && is.na(dm$valor) && isTRUE(dm$denominador == 0)) "sem casos no período" else fmt_v(dm$valor, u()),
            paste0("mediana de ", nrow(pares), " municípios de ", porte_dest(), ": ", fmt_v(median(pares$valor), u())))
    } else caixa("Mediana dos municípios", fmt_v(if (nrow(r)) median(r$valor) else NA, u()), paste(nrow(r), "municípios no recorte"))
    div(class = "caixas", c1, c2, c3, c4)
  })

  observe({
    d <- dados_cls(); dest <- input$muni; v <- d$valor[!is.na(d$valor)]
    q <- if (length(v)) quantile(v, c(0.02, 0.98)) else c(0, 1)
    if (length(v) && ceiling(q[[2]]) <= floor(q[[1]])) q <- range(v)       # quase todos iguais (ex.: geriatras = 0): usa mínimo e máximo
    if (ceiling(q[[2]]) <= floor(q[[1]])) q <- c(q[[1]], q[[1]] + 1)
    pacote <- list(id = "mapa", unidade = u(), fonte = fonte_curta(input$ind), min = floor(q[[1]]), max = ceiling(q[[2]]),
      dados = lapply(seq_len(nrow(d)), function(i) list(
        name = d$cod[i], value = if (is.na(d$valor[i])) NULL else round(d$valor[i], 1), nome = d$nome[i], reg = d$regiao_saude_nome[i],
        num = fmt_n(d$numerador[i]), den = fmt_n(d$denominador[i]),
        alerta = paste(c(d$alerta[i], if (isTRUE(d$instavel[i])) "instável: poucos casos (menos de 20)", if (d$nota[i] != "") d$nota[i]), collapse = " · "),
        qual = d$alerta[i] != "", recorte = d$recorte[i], destaque = dest != "Nenhum" && d$nome[i] == dest)))
    if (!isTRUE(session$userData$malha)) { pacote$malha <- malha; session$userData$malha <- TRUE }
    session$sendCustomMessage("mapa", pacote)
  })

  observe({
    d <- dados_cls(); d <- d[!is.na(d$valor), ]; dest <- input$muni; pp <- p0()
    if (eh_servico()) {
      ph <- phi()
      classes <- lapply(names(cores_classe), function(cl) {
        s <- d[d$classe == cl, ]
        list(nome = cl, cor = cores_classe[[cl]], pontos = lapply(seq_len(nrow(s)), function(i) list(
          x = s$denominador[i], y = round(s$valor[i], 1), nome = s$nome[i], n = s$numerador[i],
          recorte = s$recorte[i], destaque = dest != "Nenhum" && s$nome[i] == dest)))
      })
      ns <- unique(round(exp(seq(log(max(1, min(d$denominador) * 0.8)), log(max(d$denominador) * 1.05), length.out = 120))))
      M <- mult(input$ind); teto <- if (u() == "%") 100 else Inf
      lim <- function(z, s) { y <- pmax(0, pmin(teto, (pp + s * z * sqrt(ph * pp * (1 - pp) / ns)) * M))
        lapply(seq_along(ns), function(i) c(ns[i], round(y[i], 2))) }
      session$sendCustomMessage("funil", list(
        id = "funil", p0 = round(pp * M, 1), classes = classes, unidade = u(),
        xmin = max(1, 10^floor(log10(min(d$denominador)))), xmax = 10^ceiling(log10(max(d$denominador))),
        xnome = paste(rotulo_x(input$ind), "(escala log)"), xnome_curto = rotulo_x(input$ind), rot_n = rot_cont(input$ind, periodo()),
        lim95sup = lim(1.96, 1), lim95inf = lim(1.96, -1), lim998sup = lim(3.09, 1), lim998inf = lim(3.09, -1),
        abc = if (!is.null(abc_de(input$ind)) && recorte()$tipo == "total" && periodo() == periodos_ind()[1]) abc_de(input$ind),
        meta = meta_de(input$ind),
        nota = if (ph > 1) "Limites alargados: os municípios registram de formas muito diferentes" else "Limites do acaso"))
    } else {
      d$ri <- match(d$regiao_saude, regioes$regiao_saude) - 1
      d <- d[order(d$ri, d$valor), ]
      d$j <- ave(seq_len(nrow(d)), d$ri, FUN = function(k) if (length(k) == 1) 0 else (seq_along(k) - 1) / (length(k) - 1) * 0.6 - 0.3)
      s <- sel()
      vr <- sapply(regioes$cod, function(cc) { x <- s$valor[s$nivel == "regiao" & s$cod == cc]; if (length(x)) x else NA })
      session$sendCustomMessage("regioes", list(
        id = "funil", p0 = round(pb()$valor, 1), unidade = u(),
        regioes = regioes$nome, rotulos = paste0(regioes$regiao_saude, "ª"), valor_regiao = round(unname(vr), 1),
        ynome = if (u() == "%") "%" else u(),
        ymax = if (u() == "%") min(100, ceiling(max(d$valor) / 10) * 10) else ceiling(max(d$valor) / 50) * 50,
        pontos = lapply(seq_len(nrow(d)), function(i) list(i = d$ri[i], j = round(d$j[i], 3), y = round(d$valor[i], 1),
          nome = d$nome[i], recorte = d$recorte[i], destaque = dest != "Nenhum" && d$nome[i] == dest))))
    }
  })


  # ---- Município em destaque × região × macro × Paraíba (× Nordeste e Brasil) -------------
  output$ind_cmp_titulo <- renderText(if (input$muni != "Nenhum") paste0(input$muni, " comparado com a região, a macro e a Paraíba"))
  output$ind_cmp_nota <- renderText(paste0(
    if (eh_servico()) "Barras finas: intervalo de 95%. " else "Sem margem de erro (contagem completa ou rede). ", "Linha laranja: Paraíba. ",
    "Recorte: ", recorte()$rotulo, ". Período: ", periodo(), ". Nordeste e Brasil só no total e com a mesma definição."))
  observe({
    req(input$muni != "Nenhum", identical(input$abas, "indicadores"))
    i <- muni[muni$nome == input$muni, ][1, ]; s <- sel(); id <- input$ind
    alvos <- list(list(nome = input$muni, nivel = "municipio", cod = i$cod),
                  list(nome = i$regiao_saude_nome, nivel = "regiao", cod = sprintf("R%02d", i$regiao_saude)),
                  list(nome = paste("Macrorregião", i$macro), nivel = "macro", cod = paste0("M", i$macro)),
                  list(nome = "Paraíba", nivel = "uf", cod = "25"))
    d <- dados_cls(); vv <- d$valor[!is.na(d$valor)]; pos <- rank(-vv, ties.method = "min"); names(pos) <- d$cod[!is.na(d$valor)]
    emp <- sapply(vv, function(v) sum(vv == v)); names(emp) <- names(pos)
    itens <- lapply(alvos, function(a) { x <- s[s$nivel == a$nivel & s$cod == a$cod, ]; if (!nrow(x) || is.na(x$valor)) return(NULL)
      icv <- ic_terr(id, x$numerador, x$denominador)
      list(nome = a$nome, valor = round(x$valor, 4), lo = if (is.na(icv[1])) NULL else round(icv[1], 4), hi = if (is.na(icv[2])) NULL else round(icv[2], 4),
           ref = FALSE, n = if (u() == "%") paste(fmt_n(x$numerador), "de", fmt_n(round(x$denominador))) else paste(fmt_n(x$numerador), "casos"), pos = if (a$nivel == "municipio" && !is.na(pos[a$cod])) pos_txt(pos[[a$cod]], emp[[a$cod]], length(pos)) else NULL) })
    if (recorte()$tipo == "total" && periodo() == periodos_ind()[1]) for (loc in c("Nordeste", "Brasil")) { v <- refbr$valor[refbr$indicador == id & refbr$local == loc]
      if (length(v)) itens[[length(itens) + 1]] <- list(nome = loc, valor = round(v[1], 4), ref = TRUE) }
    itens <- Filter(Negate(is.null), itens)
    session$sendCustomMessage("comparar", list(id = "ind_cmp", unidade = u(), pb = round(pb()$valor, 4), itens = itens,
      linhas = c(if (!is.null(abc_de(id)) && recorte()$tipo == "total" && periodo() == periodos_ind()[1])
        list(list(nome = "Alcançável na PB", valor = abc_de(id), cor = "#2E7D5B")),
        if (!is.null(meta_de(id))) list(list(nome = "Meta oficial", valor = meta_de(id), cor = "#2E7D5B")))))
  })

  # ---- Evolução ano a ano por território (períodos anuais da base longa) --------------------------
  anos_ind <- reactive({ ps <- periodos_ind(); sort(ps[eh_ano(ps)]) })
  output$evol_terr_ui <- renderUI({
    if (length(anos_ind()) < 3) return(NULL)
    if (recorte()$tipo != "total") return(tags$small(class = "text-muted d-block mb-3", "A evolução ano a ano existe só no total (os anos isolados não têm recorte por sexo)."))
    card(card_header(class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
                     "Evolução ano a ano: território, município em destaque e Paraíba",
                     div(class = "d-flex gap-3 align-items-center", style = "font-weight:400;font-size:.85rem",
                         if (length(anos_ind()) >= 5) checkboxInput("evol_mm3", "Média móvel de 3 anos", value = isolate(input$muni) != "Nenhum" && !is.null(isolate(input$muni))))),
         div(id = "evol_terr", style = "height:340px"),
         tags$small(class = "text-muted", textOutput("evol_terr_nota", inline = TRUE)))
  })
  serie_terr <- function(b, nivel, cod, anos, mm3) {
    x <- b[b$nivel == nivel & b$cod == cod & b$recorte_tipo == "total" & b$periodo %in% anos, ]
    x <- x[match(anos, x$periodo), ]; M <- mult(input$ind)
    if (!mm3) return(list(v = round(x$valor, 4), n = x$numerador))
    v <- sapply(seq_along(anos), function(k) if (k < 3) NA else { j <- (k - 2):k
      d <- sum(x$denominador[j]); if (d > 0) round(sum(x$numerador[j]) / d * M, 4) else NA })
    list(v = v, n = sapply(seq_along(anos), function(k) if (k < 3) NA else sum(x$numerador[(k - 2):k])))
  }
  observe({
    req(identical(input$abas, "indicadores"), length(anos_ind()) >= 3, recorte()$tipo == "total")
    b <- base_todos(); anos <- anos_ind(); mm3 <- isTRUE(input$evol_mm3) && length(anos) >= 5; t <- territorio()
    alvos <- list(list(nome = "Paraíba", nivel = "uf", cod = "25", cor = "#1F2A30", largura = 2.5))
    if (t$nivel != "uf") alvos[[2]] <- list(nome = t$nome, nivel = t$nivel, cod = t$cod, cor = "#0E5A7A", largura = 2.5)
    if (input$muni != "Nenhum") alvos[[length(alvos) + 1]] <- list(nome = input$muni, nivel = "municipio",
                                                                   cod = muni$cod[muni$nome == input$muni], cor = "#F2A541", largura = 3)
    series <- lapply(alvos, function(a) { s <- serie_terr(b, a$nivel, a$cod, anos, mm3)
      list(nome = a$nome, dados = s$v, cor = a$cor, largura = a$largura, tracejado = "solid") })
    rot <- ifelse(grepl("parcial|incompleto", anos), paste0(substr(anos, 1, 4), "*"), sub(" \\(preliminar\\)", "", anos)); if (mm3) rot <- ifelse(seq_along(rot) < 3, rot, paste0(as.integer(substr(rot, 1, 4)) - 2, "–", substr(rot, 3, 4)))
    if (mm3) { keep <- -(1:2); rot <- rot[keep]; anos <- anos[keep]; series <- lapply(series, function(z) { z$dados <- z$dados[keep]; z }) }
    pre <- anos[grepl("preliminar|parcial|incompleto", anos)]
    session$sendCustomMessage("evolucao", list(id = "evol_terr", tipo = "linha", x = rot, series = series, decimais = 1,
      preliminar = if (length(pre)) rot[match(pre[1], anos)] else NULL, ynome = u(),
      rotulo_pre = if (any(grepl("parcial|incompleto", pre))) "* parcial ou incompleto" else "preliminar"))
  })
  output$evol_terr_nota <- renderText(paste0(
    if (length(anos_ind()) >= 5) "Cada ponto é um ano (ou, com a média móvel, a soma de 3 anos: numeradores ÷ denominadores). " else "Cada ponto é um ano. ",
    if (grepl("ajustada por idade", ficha()$nome)) "Taxas ajustadas por idade com a Paraíba do mesmo ano como padrão: a linha da Paraíba é a taxa bruta do ano e inclui o efeito do envelhecimento; para a tendência estadual sem esse efeito, veja o gráfico \"Evolução no tempo\". " else "",
    "Em município pequeno, um ano isolado oscila muito", if (length(anos_ind()) >= 5) ": prefira a média móvel. " else ". ",
    if (grepl("Estimativa|estimativa|pessoas-ano|Pessoas-ano|população", ficha()$denominador)) paste0("Denominador: estimativas do Ministério da Saúde do próprio ano", if (any(grepl("população de", anos_ind()))) " (o ano em curso usa a última estimativa publicada)" else "", ". ") else "Denominador do próprio ano. ",
    if (any(grepl("parcial|incompleto", anos_ind()))) "* ano parcial (em curso) ou com dados incompletos na fonte: não compare com os demais anos. " else "",
    "Escolha um ano específico no seletor \"Período\" para ver o mapa e o funil daquele ano."))

  # ---- Para onde vão: municípios onde os idosos do município em destaque se internam --------------
  output$para_onde_ui <- renderUI({
    if (is.null(fluxo_mun) || !grepl("^interna_n", input$ind)) return(NULL)
    nota_fluxo <- tags$p(class = "small mb-2", style = "color:var(--pa-terra)",
      "Fluxo, não desempenho: o valor depende sobretudo de haver hospital no município ou na região. Município sem hospital tem 0% no próprio município por definição.")
    if (input$muni == "Nenhum") return(tagList(nota_fluxo, tags$small(class = "text-muted d-block mb-3",
      "Escolha um município em destaque para ver para onde vão as internações dos idosos que moram nele.")))
    cod <- muni$cod[muni$nome == input$muni]; x <- fluxo_mun[fluxo_mun$cod7 == cod, ]; req(nrow(x))
    x <- x[order(-x$n), ]; tot <- sum(x$n); top <- head(x, 8); resto <- tot - sum(top$n)
    linhas <- lapply(seq_len(nrow(top)), function(k) { p <- top$n[k] / tot * 100
      div(class = "po-linha", span(class = "po-nome", if (top$destino[k] == input$muni) paste(top$destino[k], "(o próprio município)") else top$destino[k]),
          div(class = "po-barra", div(style = sprintf("width:%.1f%%", p))),
          span(class = "po-val", paste0(formatC(p, format = "f", digits = 1, decimal.mark = ","), "%")), span(class = "po-n", fmt_n(top$n[k]))) })
    card(card_header(paste0("Para onde vão as internações de idosos de ", input$muni)),
         nota_fluxo, div(class = "po", linhas),
         tags$small(class = "text-muted", paste0("Internações SUS de residentes 60+ em 2023–2025 (", fmt_n(tot), " no total), por município do hospital.",
           if (resto > 0) paste0(" Outros destinos: ", fmt_n(resto), " internações.") else "",
           " Fonte: SIH-SUS, microdados (residência × município do hospital).")))
  })

  # ---- Paraíba entre as 27 UFs (mesma definição; taxas padronizadas pela estrutura etária da PB) -----
  output$uf_ui <- renderUI({
    if (!(input$ind %in% ids_uf)) return(NULL)
    if (recorte()$tipo != "total" || periodo() != periodos_ind()[1])
      return(tags$small(class = "text-muted d-block mb-3", "A comparação com as 27 UFs, o Nordeste e o Brasil aparece só no total e no período padrão, onde a definição é a mesma."))
    card(card_header("A Paraíba entre as 27 unidades da federação"), full_screen = TRUE, div(id = "uf_graf", style = "height:700px"),
         tags$small(class = "text-muted", textOutput("uf_nota", inline = TRUE)))
  })
  output$uf_nota <- renderText({
    x <- ufdados[ufdados$indicador == input$ind, ]; req(nrow(x))
    paste0("Mesma definição do painel, por UF de residência, ", x$periodo[1], ". ",
           if (u() == "%") "Proporção sem ajuste por idade. " else if (input$ind == "viol_notif_60") "Taxa bruta, sem ajuste por idade (como no painel). " else
             "Taxas padronizadas pela estrutura etária de 60+ da Paraíba (padronização direta): a Paraíba tem o mesmo valor do painel e as UFs ficam comparáveis entre si. Municípios e regiões usam padronização indireta contra a Paraíba; por isso a comparação de um município com o Brasil é aproximada. ",
           "Laranja: Paraíba; azul: demais UFs do Nordeste; linhas: Nordeste e Brasil. Fonte: ",
           if (grepl("^icsap", input$ind)) "SIH-SUS, microdados por UF de residência (conferidos com o TabNet por UF)." else paste0(fonte_curta(input$ind), " (TabNet por UF)."),
           if (input$ind == "viol_notif_60") " Diferenças medem sobretudo quanto cada UF notifica." else "")
  })
  observe({
    req(identical(input$abas, "indicadores"), input$ind %in% ids_uf, recorte()$tipo == "total", periodo() == periodos_ind()[1])
    x <- ufdados[ufdados$indicador == input$ind & ufdados$nivel == "uf", ]; x <- x[order(-x$valor), ]
    ne <- ufdados$valor[ufdados$indicador == input$ind & ufdados$local == "Nordeste"]
    br <- ufdados$valor[ufdados$indicador == input$ind & ufdados$local == "Brasil"]
    session$sendCustomMessage("comparar", list(id = "uf_graf", unidade = u(), pb = NULL, passo = 22, semRotuloIC = TRUE,
      linhas = list(list(nome = "Nordeste", valor = round(ne, 4), cor = "#C8553D"), list(nome = "Brasil", valor = round(br, 4), cor = "#7A868C")),
      itens = lapply(seq_len(nrow(x)), function(k) list(nome = paste0(x$posicao[k], "º ", x$local[k]), valor = round(x$valor[k], 4), ref = FALSE,
        cor = if (x$local[k] == "Paraíba") "#F2A541" else if (x$regiao_uf[k] == "Nordeste") "#0E5A7A" else "#B9C0C4",
        n = if (u() == "%") paste(fmt_n(x$numerador[k]), "de", fmt_n(round(x$denominador[k]))) else paste(fmt_n(x$numerador[k]), "casos")))))
  })

  # ---- Evolução no tempo (séries disponíveis) -------------------------------------------
  output$nota_evolucao <- renderText({
    if (is.null(ficha()$serie)) return("")
    switch(ficha()$serie,
      mensal_pb = paste(
        if (!is.null(input$muni) && input$muni != "Nenhum")
          "Município selecionado, todos os sexos. SIAPS, consulta de 08/12/2026, out/2025 a set/2026."
        else "Série estadual para este recorte. Fonte: SIAPS, Planilha Mãe v10.",
        "Cada mês conta pessoas distintas naquele mês. Para medir as pessoas distintas em 12 meses, consulte o total da janela."),
      quadrimestral_pb = "Série do estado por quadrimestre. Para o território ou município selecionado, a última barra mostra o 1º quadrimestre de 2026.",
      anual_viol = "Série do total (todos os sexos), qualquer que seja o recorte escolhido. Notificações por 10 mil pessoas de 60+, por residência da vítima, mesma definição para Paraíba, Nordeste e Brasil (SINAN; população: estimativas do Ministério da Saúde). 2025: dados sujeitos à revisão. A comparação mede notificações registradas. Taxas mais baixas são compatíveis com subnotificação, cuja magnitude requer investigação.",
      anual_pb = paste("Série anual da Paraíba. Taxa ajustada: padronização direta pela população de 60+ da Paraíba em 2022 (tira o efeito do envelhecimento ao longo dos anos).",
                       "Denominador: estimativas do Ministério da Saúde do próprio ano.", if (startsWith(input$ind, "mort")) "2025: SIM preliminar." else "Ano de processamento da AIH."))
  })
  observe({
    req(!is.null(ficha()$serie)); input$abas
    if (ficha()$serie == "mensal_pb") {
      rotulos_meses <- function(competencia) {
        paste0(c("jan","fev","mar","abr","mai","jun","jul","ago","set","out","nov","dez")[as.integer(substr(competencia, 6, 7))],
               "/", substr(competencia, 3, 4))
      }
      if (!is.null(input$muni) && input$muni != "Nenhum") {
        cod6 <- substr(muni$cod[match(input$muni, muni$nome)], 1L, 6L)
        competencias <- grep("^[0-9]{4}-[0-9]{2}$", names(aval_mes_mun), value = TRUE)
        sm <- aval_mes_mun[aval_mes_mun$codigo == cod6, competencias, drop = FALSE]
        req(nrow(sm) == 1L)
        session$sendCustomMessage("evolucao", list(id = "evolucao", tipo = "linha",
          x = rotulos_meses(competencias), ynome = input$muni,
          series = list(list(nome = "Pessoas com avaliação no mês", dados = as.integer(unlist(sm))))))
      } else {
        sm <- read.csv("dados/series/aval_multidimensional.csv")
        session$sendCustomMessage("evolucao", list(id = "evolucao", tipo = "linha", x = rotulos_meses(sm$competencia),
          series = list(list(nome = "Pessoas com avaliação no mês", dados = sm$pessoas_mes),
                        list(nome = "Procedimentos registrados", dados = sm$procedimentos)),
          marca = list(x = "fev/25", texto = "IVCF-20 no PEC (fev/2025)"), ynome = "Paraíba"))
      }
    } else if (ficha()$serie == "anual_viol") {
      sv <- read.csv("dados/series/viol_notif_60.csv", encoding = "UTF-8"); anos <- sort(unique(sv$ano))
      sl <- function(loc, col) sv[[col]][sv$local == loc][match(anos, sv$ano[sv$local == loc])]
      session$sendCustomMessage("evolucao", list(id = "evolucao", tipo = "linha", x = as.character(anos),
        series = list(list(nome = "Paraíba – violência interpessoal", dados = sl("Paraíba", "taxa_interpessoal"), cor = "#0E5A7A", largura = 3),
                      list(nome = "Nordeste – violência interpessoal", dados = sl("Nordeste", "taxa_interpessoal"), cor = "#C8553D", tracejado = "dashed"),
                      list(nome = "Brasil – violência interpessoal", dados = sl("Brasil", "taxa_interpessoal"), cor = "#7A868C", tracejado = "dotted"),
                      list(nome = "Paraíba – lesão autoprovocada", dados = sl("Paraíba", "taxa_autoprov"), cor = "#6FA3B8", largura = 1.5),
                      list(nome = "Brasil – lesão autoprovocada", dados = sl("Brasil", "taxa_autoprov"), cor = "#B9C0C4", tracejado = "dotted", largura = 1.5)),
        preliminar = as.character(min(sv$ano[sv$situacao == "preliminar"])), ynome = "por 10 mil pessoas de 60+", decimais = 1))
    } else if (ficha()$serie == "anual_pb") {
      sa <- read.csv(paste0("dados/series/", input$ind, ".csv"))
      session$sendCustomMessage("evolucao", list(id = "evolucao", tipo = "linha", x = as.character(sa$ano),
        series = list(list(nome = "Taxa ajustada por idade", dados = sa$taxa_ajustada),
                      list(nome = "Taxa bruta", dados = sa$taxa_bruta)),
        marca = list(x = "2020", texto = "covid-19 (2020–2021)"),
        preliminar = if (any(sa$situacao == "preliminar")) as.character(min(sa$ano[sa$situacao == "preliminar"])) else NULL,
        ynome = paste("Paraíba,", u()), decimais = 1))
    } else {
      cs <- read.csv("dados/series/c6_otimo_bom.csv")
      t <- territorio(); cods <- if (t$nivel == "regiao") muni$cod[muni$regiao_saude == as.integer(sub("R", "", t$cod))] else
        if (t$nivel == "macro") muni$cod[muni$macro == sub("M", "", t$cod)] else character(0)
      if (input$muni != "Nenhum") { cods <- muni$cod[muni$nome == input$muni]; nm <- input$muni } else nm <- t$nome
      x <- paste("Paraíba", cs$quadrimestre); vals <- cs[, c("otimo", "bom", "suficiente", "regular")]
      if (length(cods)) { e <- extras[extras$cod7 %in% cods, ]
        x <- c(x, paste(nm, "Q1/2026")); vals <- rbind(vals, c(sum(e$c6_otimo), sum(e$c6_bom), sum(e$c6_suficiente), sum(e$c6_regular))) }
      pct <- round(vals / rowSums(vals) * 100, 1)
      session$sendCustomMessage("evolucao", list(id = "evolucao", tipo = "empilhado", x = x,
        series = list(list(nome = "Ótimo", dados = pct$otimo, cor = "#0E5A7A"), list(nome = "Bom", dados = pct$bom, cor = "#6FA3B8"),
                      list(nome = "Suficiente", dados = pct$suficiente, cor = "#F2A541"), list(nome = "Regular", dados = pct$regular, cor = "#C8553D")),
        ynome = "% das equipes"))
    }
  })

  # Todos os recortes do indicador no território (e no município em destaque)
  output$recortes_resumo <- renderUI({
    rec <- unlist(ficha()$recortes)
    if (!length(rec)) return(tags$p(class = "text-muted", "Este indicador não tem recortes disponíveis nas fontes atuais."))
    b <- base(); t <- territorio()
    cods <- list(list(nivel = t$nivel, cod = t$cod, nome = t$nome))
    if (input$muni != "Nenhum") cods[[2]] <- list(nivel = "municipio", cod = muni$cod[muni$nome == input$muni], nome = input$muni)
    linhas <- b[b$recorte_tipo %in% c("total", rec), ]
    tab <- do.call(rbind, lapply(cods, function(cc) {
      x <- linhas[linhas$nivel == cc$nivel & linhas$cod == cc$cod, ]
      data.frame(Território = cc$nome, Recorte = unname(rotulo_recorte[x$recorte_tipo]), Categoria = unname(rv_label(x$recorte_valor)),
                 Numerador = x$numerador, Denominador = x$denominador, Valor = round(x$valor, 1), check.names = FALSE)
    }))
    reactable(tab, compact = TRUE, striped = TRUE, pagination = FALSE, groupBy = "Território",
              defaultExpanded = TRUE,
              columns = list(Numerador = colDef(format = colFormat(separators = TRUE, locales = "pt-BR")),
                             Denominador = colDef(name = if (grepl("ajustada por idade", ficha()$nome)) "Pessoas-ano padronizadas" else "Denominador",
                                                  format = colFormat(separators = TRUE, locales = "pt-BR")),
                             Valor = colDef(name = if (u() == "%") "Valor (%)" else "Valor", format = colFormat(digits = 1, locales = "pt-BR"))))
  })


  # ===================== Comparar territórios ===========================================
  ic_terr <- function(id, n, d) {          # intervalo de 95% do próprio território (sem sentido em Censo e rede)
    if (catalogo[[id]]$tipo != "servico" || is.na(n) || is.na(d) || d <= 0) return(c(NA, NA))
    if (unid(id) == "%") { z <- 1.96; p <- n / d; den <- 1 + z^2 / d
      c((p + z^2 / (2 * d) - z * sqrt(p * (1 - p) / d + z^2 / (4 * d^2))) / den,
        (p + z^2 / (2 * d) + z * sqrt(p * (1 - p) / d + z^2 / (4 * d^2))) / den) * 100
    } else c(if (n == 0) 0 else qchisq(0.025, 2 * n) / 2, qchisq(0.975, 2 * (n + 1)) / 2) / d * mult(id)
  }
  per_curto <- function(id) { f <- catalogo[[id]]
    nt <- c(nota_rec(id), nota_per(id)); nt <- if (length(nt)) paste(nt, collapse = "; ") else NULL
    base <- if (f$tipo == "censo") fonte_curta(id) else {
      pr <- if (!identical(input$cmp_periodo, "padrao")) per_cmp(todos()[[id]]) else NA
      paste0(if (!is.na(pr)) pr else if (length(f$periodos)) f$periodos[[1]] else sub(" \\(.*$", "", f$competencia), " · ", fonte_curta(id)) }
    if (!is.null(nt)) paste0(base, " (", nt, ")") else base }
  cmp_lista <- reactive({
    sel <- input$cmp_terr; if (!length(sel)) sel <- "uf:25"
    lapply(sel, function(x) { p <- strsplit(x, ":", fixed = TRUE)[[1]]; t <- terr[terr$nivel == p[1] & terr$cod == p[2], ][1, ]
      list(nivel = p[1], cod = p[2], nome = t$nome, info = t) })
  })
  cmp_rec <- reactive(strsplit(if (is.null(input$cmp_recorte)) "total|total" else input$cmp_recorte, "|", fixed = TRUE)[[1]])
  per_cmp <- function(b) {          # período usado na comparação para um indicador (NA = não há esse ano)
    p <- input$cmp_periodo; if (is.null(p) || p == "padrao") return(b$periodo[1])
    if (!tem_anual(b)) return(b$periodo[1])        # sem série anual (Censo, APS, CNES): usa o único/mais recente período
    if (cmp_rec()[1] != "total") return(b$periodo[1])   # anos isolados só existem no total: usa a janela padrão
    ps <- unique(b$periodo); k <- ps[substr(ps, 1, 4) == p & eh_ano(ps)]; if (length(k)) k[1] else NA }
  tem_anual <- function(b) !identical(b$periodo[1], b$periodo[nrow(b)]) && any(eh_ano(unique(b$periodo[-1])))
  usa_padrao <- function(id) { b <- todos()[[id]]; identical(per_cmp(b), b$periodo[1]) }
  nota_per <- function(id) {        # por que o indicador não está no ano escolhido
    b <- todos()[[id]]; if (identical(input$cmp_periodo, "padrao") || is.null(input$cmp_periodo)) return(NULL)
    if (!is.null(nota_rec(id))) return(NULL)
    if (!tem_anual(b)) return("sem série anual: período mais recente")
    if (cmp_rec()[1] != "total") return("ano isolado só no total: janela padrão")
    if (is.na(per_cmp(b))) { ps <- unique(b$periodo); a <- substr(ps[eh_ano(ps)], 1, 4)
      return(if (length(a) && input$cmp_periodo < min(a)) paste0("série anual começa em ", min(a)) else paste0("sem dado para ", input$cmp_periodo)) }
    NULL }
  nota_rec <- function(id) {        # recorte escolhido não existe para o indicador
    r <- cmp_rec(); if (r[1] == "total") return(NULL); b <- todos()[[id]]
    if (!any(b$recorte_tipo == r[1] & b$recorte_valor == r[2])) paste0("sem recorte por ", tolower(rotulo_recorte[r[1]])) else NULL }
  linha_cmp <- function(id, nivel, cod) {
    b <- todos()[[id]]; r <- cmp_rec(); per <- per_cmp(b); if (is.na(per)) return(b[0, ])
    b[b$periodo == per & b$nivel == nivel & b$cod == cod & b$recorte_tipo == r[1] & b$recorte_valor == r[2], ]
  }
  # posição entre os 223 e situação no funil, por indicador (recorte escolhido)
  cmp_municipios <- reactive({
    r <- cmp_rec()
    lapply(setNames(names(catalogo), names(catalogo)), function(id) {
      b <- todos()[[id]]; pr <- per_cmp(b); if (is.na(pr)) return(NULL)
      b <- b[b$periodo == pr & b$recorte_tipo == r[1] & b$recorte_valor == r[2], ]
      m <- b[b$nivel == "municipio" & !is.na(b$valor), ]; if (!nrow(m)) return(NULL)
      m$pos <- rank(-m$valor, ties.method = "min"); m$emp <- sapply(m$valor, function(v) sum(m$valor == v)); m$classe <- NA_character_
      if (catalogo[[id]]$tipo == "servico") {
        pbl <- b[b$nivel == "uf", ]; pp <- pbl$numerador / pbl$denominador
        if (length(pp) == 1 && pp > 0 && pp < 1) {
          ok <- m$denominador > 0; ph <- calc_phi(m$numerador[ok], m$denominador[ok], pp)
          m$classe[ok] <- classifica(m$numerador[ok], m$denominador[ok], pp, ph) }
      }
      m
    })
  })
  ref_cmp <- function(id, local) { if (!isTRUE(input$cmp_br) || cmp_rec()[1] != "total" || !usa_padrao(id)) return(NA)
    v <- refbr$valor[refbr$indicador == id & refbr$local == local]; if (length(v)) v[1] else NA }

  output$cmp_atalho <- renderUI({
    l <- cmp_lista(); if (length(l) != 1 || l[[1]]$nivel == "uf") return(NULL)
    actionButton("cmp_hier", paste("Comparar", l[[1]]$nome, "com a região, a macro e a Paraíba"), class = "btn-sm btn-outline-secondary mb-2 w-100", style = "white-space:normal")
  })
  hierarquia <- function(nivel, cod) {
    t <- terr[terr$nivel == nivel & terr$cod == cod, ][1, ]
    c(paste0(nivel, ":", cod),
      if (nivel == "municipio") paste0("regiao:", sprintf("R%02d", t$regiao_saude)),
      if (nivel %in% c("municipio", "regiao")) paste0("macro:M", t$macro), "uf:25")
  }
  observeEvent(input$cmp_hier, { l <- cmp_lista()[[1]]; updateSelectizeInput(session, "cmp_terr", selected = hierarquia(l$nivel, l$cod)) })
  ir_comparar <- function(terr_sel, ind = NULL) {   # vindo da Visão geral ou da aba Indicadores
    p <- strsplit(terr_sel, ":", fixed = TRUE)[[1]]
    updateSelectizeInput(session, "cmp_terr", selected = hierarquia(p[1], p[2]))
    if (!is.null(ind) && ind %in% names(catalogo)) updateSelectInput(session, "cmp_ind", selected = ind)
    nav_select("abas", "comparar")
  }
  observeEvent(input$vg_comparar, ir_comparar(input$vg_terr))
  observeEvent(input$ind_comparar, {
    t <- territorio()
    sel <- if (input$muni != "Nenhum") paste0("municipio:", muni$cod[muni$nome == input$muni]) else paste0(t$nivel, ":", t$cod)
    ir_comparar(sel, input$ind)
  })

  output$cmp_sub <- renderUI({
    l <- cmp_lista(); r <- cmp_rec()
    tags$p(class = "subtitulo", paste0(paste(sapply(l, `[[`, "nome"), collapse = " × "),
      " · recorte: ", if (r[1] == "total") "total" else rv_label(r[2]),
      if (identical(input$cmp_periodo, "padrao")) ". Cada indicador no seu período mais recente; detalhes na aba Indicadores."
      else paste0(". Ano ", input$cmp_periodo, " nos indicadores com série anual (SIM, SIH, SINAN e SI-PNI); os demais aparecem no período mais recente, indicado em cada linha.")))
  })

  cmp_df <- reactive({
    l <- cmp_lista(); mm <- cmp_municipios()
    do.call(rbind, lapply(names(catalogo), function(id) do.call(rbind, c(
      lapply(l, function(t) { x <- linha_cmp(id, t$nivel, t$cod); if (nrow(x) > 1) x <- x[1, ]
        v <- if (nrow(x)) x$valor else NA; n <- if (nrow(x)) x$numerador else NA; d <- if (nrow(x)) x$denominador else NA
        pos <- NA; cl <- NA; empv <- NA
        if (t$nivel == "municipio" && !is.null(mm[[id]])) { k <- match(t$cod, mm[[id]]$cod); cl <- mm[[id]]$classe[k]
          pos <- mm[[id]]$pos[k]; empv <- mm[[id]]$emp[k] }
        icv <- ic_terr(id, n, d)
        data.frame(id = id, territorio = t$nome, nivel = t$nivel, valor = v, numerador = n, denominador = d,
                   ic_inf = icv[1], ic_sup = icv[2], posicao = pos, empate = empv, n_mun = if (is.null(mm[[id]])) NA else nrow(mm[[id]]), funil = cl,
                   instavel = if (nrow(x)) isTRUE(x$instavel) else FALSE, stringsAsFactors = FALSE) }),
      lapply(c("Nordeste", "Brasil"), function(loc) { v <- ref_cmp(id, loc); if (is.na(v)) return(NULL)
        data.frame(id = id, territorio = loc, nivel = "ref", valor = v, numerador = NA, denominador = NA, ic_inf = NA, ic_sup = NA,
                   posicao = NA, empate = NA, n_mun = NA, funil = NA, instavel = FALSE, stringsAsFactors = FALSE) })))))
  })

  output$cmp_tabela <- renderUI({
    df <- cmp_df(); l <- cmp_lista(); nomes <- sapply(l, `[[`, "nome")
    refs <- intersect(c("Nordeste", "Brasil"), unique(df$territorio[df$nivel == "ref"]))
    cols <- c(nomes, refs)
    cor_cl <- c("Muito acima da PB" = "#0E5A7A", "Acima da PB" = "#6FA3B8", "Dentro do esperado" = "#A3A9AD",
                "Abaixo da PB" = "#E0A458", "Muito abaixo da PB" = "#B5562A")
    curto <- c("Muito acima da PB" = "muito acima da PB", "Acima da PB" = "acima da PB", "Dentro do esperado" = "dentro do esperado",
               "Abaixo da PB" = "abaixo da PB", "Muito abaixo da PB" = "muito abaixo da PB")
    celula <- function(id, nm) {
      x <- df[df$id == id & df$territorio == nm, ]; u <- unid(id)
      if (nrow(x) && is.na(x$valor) && isTRUE(x$denominador == 0)) return(tags$td(class = "cmp-v", span(class = "text-muted small", "sem casos no período")))
      if ((!nrow(x) || is.na(x$valor)) && nm %in% c("Nordeste", "Brasil")) {
        mot <- if (!any(refbr$indicador == id & refbr$local == nm)) "sem dado com a mesma definição" else if (cmp_rec()[1] != "total") "só no recorte total" else if (!usa_padrao(id)) "só no período mais recente"
               else "sem dado com a mesma definição"
        return(tags$td(class = "cmp-v", span(class = "text-muted small", mot))) }
      if (!nrow(x) || is.na(x$valor)) return(tags$td(class = "cmp-v", span(class = "text-muted", title = "Sem dado para este período ou recorte (motivo na linha do indicador)", "—")))
      tags$td(class = "cmp-v",
        div(class = "cmp-num", style = "white-space:nowrap", fmt_v(x$valor, u)),
        if (!is.na(x$numerador)) div(class = "cmp-n", if (!is.null(catalogo[[id]]$rotulo_contagem) && u != "%") paste(fmt_n(x$numerador), "casos")
                                                     else if (length(catalogo[[id]]$rotulo_razao) >= 3) sub("{num}", fmt_n(x$numerador), sub("{den}", fmt_n(round(x$denominador)), catalogo[[id]]$rotulo_razao[3], fixed = TRUE), fixed = TRUE)
                                                     else paste0(fmt_n(x$numerador), " de ", fmt_n(round(x$denominador)))),
        if (!is.na(x$posicao)) div(class = "cmp-n", pos_txt(x$posicao, x$empate, x$n_mun)),
        if (!is.na(x$funil)) div(class = "cmp-n", span(class = "cmp-dot", style = paste0("background:", cor_cl[[x$funil]])), curto[[x$funil]]),
        if (isTRUE(x$instavel)) div(class = "cmp-n", style = "color:var(--pa-terra)", "instável"),
        if (!is.null(meta_de(id)) && x$nivel != "ref") { tm <- txt_meta(id, x$valor, per_cmp(todos()[[id]]))
          div(class = "cmp-n", style = paste0("font-weight:600;color:", if (grepl("^atingiu", tm)) "#2E7D5B" else if (grepl("abaixo|não atingiu", tm)) "var(--pa-terra)" else "#55626A"), tm) })
    }
    so_ano <- isTRUE(input$cmp_so_ano) && !identical(input$cmp_periodo, "padrao")
    no_ano <- function(id) { if (catalogo[[id]]$tipo == "censo") return(input$cmp_periodo == "2022")
      b <- todos()[[id]]; if (!tem_anual(b)) return(identical(b$periodo[1], input$cmp_periodo))
      pr <- per_cmp(b); !is.na(pr) && is.null(nota_per(id)) && substr(pr, 1, 4) == input$cmp_periodo }
    corpo <- lapply(blocos, function(bl) {
      ids <- names(catalogo)[sapply(catalogo, `[[`, "bloco") == bl]
      if (so_ano) ids <- ids[vapply(ids, no_ano, logical(1))]
      if (!length(ids)) return(NULL)
      tagList(tags$tr(class = "cmp-bloco", tags$td(colspan = length(cols) + 1, bl)),
        lapply(ids, function(id) tags$tr(
          tags$td(class = "cmp-ind", tags$a(href = "#", onclick = sprintf("Shiny.setInputValue('cmp_ind_click','%s',{priority:'event'});return false;", id),
                                           catalogo[[id]]$nome_curto),
                  div(class = "cmp-n", per_curto(id)),
                  if (!is.null(abc_de(id)) && usa_padrao(id) && cmp_rec()[1] == "total")
                    div(class = "cmp-n", style = "color:#2E7D5B", paste0("Alcançável na PB: ", fmt_v(abc_de(id), unid(id)))),
                  div(class = "cmp-n", style = "color:#8A949A", nivel_ref[[catalogo[[id]]$referencia$nivel]])),
          lapply(cols, function(nm) celula(id, nm)))))
    })
    if (so_ano && all(vapply(corpo, is.null, logical(1))))
      return(tags$p(class = "text-muted my-3", role = "status", paste0("Nenhum indicador tem dado exatamente de ", input$cmp_periodo,
        ". Desmarque \"Só indicadores do ano selecionado\" para ver cada indicador no período mais próximo.")))
    div(class = "cmp-wrap", tags$table(class = "cmp-tab",
      tags$thead(tags$tr(tags$th("Indicador"), lapply(cols, function(nm) tags$th(nm, if (nm %in% refs) div(class = "cmp-n", "mesma definição"))))),
      tags$tbody(corpo)),
      tags$small(class = "text-muted d-block mt-2",
        "— = sem dado para este território ou recorte, ou definição diferente fora da Paraíba. Clique no nome do indicador para vê-lo no gráfico acima."))
  })
  observeEvent(input$cmp_ind_click, updateSelectInput(session, "cmp_ind", selected = input$cmp_ind_click))

  cmp_graf_dados <- reactive({
    req(input$cmp_ind)
    df <- cmp_df()
    df[df$id == input$cmp_ind & !is.na(df$valor), ]
  })
  output$cmp_tem_dados <- renderText(if (nrow(cmp_graf_dados())) "true" else "false")
  outputOptions(output, "cmp_tem_dados", suspendWhenHidden = FALSE)
  output$cmp_graf_titulo <- renderText(catalogo[[input$cmp_ind]]$nome)
  output$cmp_graf_nota <- renderText({
    if (!nrow(cmp_graf_dados())) return(NULL)
    f <- catalogo[[input$cmp_ind]]
    paste0(if (f$tipo == "servico") "Barras finas: intervalo de 95% do próprio território (quanto o valor poderia variar só pelo acaso). " else
             "Contagem completa ou rede de serviços: sem margem de erro. ",
           "Linha laranja: Paraíba. ", if (!is.null(meta_de(input$cmp_ind))) "Linha verde: meta oficial. " else if (!is.null(abc_de(input$cmp_ind))) "Linha verde tracejada: valor alcançável na PB (referência, não meta). " else "",
           if (isTRUE(input$cmp_br)) "Nordeste e Brasil aparecem só quando a definição é a mesma. " else "",
           "Período: ", if (f$tipo == "censo") "Censo 2022" else { pr <- per_cmp(todos()[[input$cmp_ind]]); if (is.na(pr)) "sem dado para o período escolhido" else pr },
           ". Fonte: ", fonte_curta(input$cmp_ind), ".")
  })
  observe({
    req(identical(input$abas, "comparar")); id <- input$cmp_ind; df <- cmp_graf_dados()
    if (!nrow(df)) return()
    pbv <- linha_cmp(id, "uf", "25")$valor; if (!length(pbv)) pbv <- NULL else pbv <- round(pbv, 4)
    session$sendCustomMessage("comparar", list(id = "cmp_graf", unidade = unid(id), pb = if (length(pbv)) round(pbv, 4) else NULL,
      linhas = c(if (!is.null(abc_de(id)) && usa_padrao(id) && cmp_rec()[1] == "total")
        list(list(nome = "Alcançável na PB", valor = abc_de(id), cor = "#2E7D5B")),
        if (!is.null(meta_de(id))) list(list(nome = "Meta oficial", valor = meta_de(id), cor = "#2E7D5B"))),
      itens = lapply(seq_len(nrow(df)), function(k) list(nome = df$territorio[k], valor = round(df$valor[k], 4),
        lo = if (is.na(df$ic_inf[k])) NULL else round(df$ic_inf[k], 4), hi = if (is.na(df$ic_sup[k])) NULL else round(df$ic_sup[k], 4),
        ref = df$nivel[k] == "ref", n = if (is.na(df$numerador[k])) NULL else if (unid(id) == "%") paste(fmt_n(df$numerador[k]), "de", fmt_n(round(df$denominador[k]))) else paste(fmt_n(df$numerador[k]), "casos"),
        pos = pos_txt(df$posicao[k], df$empate[k], df$n_mun[k])))))
  })
  output$cmp_evol_ui <- renderUI({
    b <- todos()[[input$cmp_ind]]; if (sum(eh_ano(unique(b$periodo))) < 3 || cmp_rec()[1] != "total") return(NULL)
    card(card_header(class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
                     "Evolução ano a ano dos territórios escolhidos",
                     div(style = "font-weight:400;font-size:.85rem", if (sum(eh_ano(unique(b$periodo))) >= 5) checkboxInput("cmp_mm3", "Média móvel de 3 anos", value = isolate(isTRUE(input$cmp_mm3))))),
         div(id = "cmp_evol", style = "height:320px"),
         tags$small(class = "text-muted", "Cada ponto é um ano (ou a soma de 3 anos com a média móvel). Denominador do próprio ano. Município pequeno oscila muito de um ano para outro: prefira a média móvel."))
  })
  observe({
    req(identical(input$abas, "comparar"), cmp_rec()[1] == "total")
    id <- input$cmp_ind; b <- todos()[[id]]; anos <- sort(unique(b$periodo)[eh_ano(unique(b$periodo))]); req(length(anos) >= 3)
    mm3 <- isTRUE(input$cmp_mm3) && length(anos) >= 5; M <- mult(id); cores <- c("#0E5A7A", "#F2A541", "#C8553D", "#6FA3B8", "#1F2A30")
    series <- lapply(seq_along(cmp_lista()), function(k) { t <- cmp_lista()[[k]]
      x <- b[b$nivel == t$nivel & b$cod == t$cod & b$recorte_tipo == "total" & b$periodo %in% anos, ]; x <- x[match(anos, x$periodo), ]
      v <- if (!mm3) round(x$valor, 4) else sapply(seq_along(anos), function(j) if (j < 3) NA else {
        d <- sum(x$denominador[(j - 2):j]); if (d > 0) round(sum(x$numerador[(j - 2):j]) / d * M, 4) else NA })
      list(nome = t$nome, dados = v, cor = if (t$nivel == "uf") "#1F2A30" else cores[k], largura = if (t$nivel == "uf") 2.5 else 2.5, tracejado = "solid") })
    rot <- ifelse(grepl("parcial|incompleto", anos), paste0(substr(anos, 1, 4), "*"), sub(" \\(preliminar\\)", "", anos)); if (mm3) rot <- ifelse(seq_along(rot) < 3, rot, paste0(as.integer(substr(rot, 1, 4)) - 2, "–", substr(rot, 3, 4)))
    if (mm3) { keep <- -(1:2); rot <- rot[keep]; anos <- anos[keep]; series <- lapply(series, function(z) { z$dados <- z$dados[keep]; z }) }
    pre <- anos[grepl("preliminar|parcial|incompleto", anos)]
    session$sendCustomMessage("evolucao", list(id = "cmp_evol", tipo = "linha", x = rot, series = series, decimais = 1,
      preliminar = if (length(pre)) rot[match(pre[1], anos)] else NULL, ynome = unid(id),
      rotulo_pre = if (any(grepl("parcial|incompleto", pre))) "* parcial ou incompleto" else "preliminar"))
  })
  output$cmp_baixar <- downloadHandler(
    filename = function() "comparacao_territorios_pb.csv",
    content = function(f) { df <- cmp_df(); df$indicador <- sapply(df$id, function(i) catalogo[[i]]$nome_curto)
      df$unidade <- sapply(df$id, unid); df$periodo <- sapply(df$id, function(i) if (catalogo[[i]]$tipo == "censo") "2022" else catalogo[[i]]$competencia)
      df$periodo <- sapply(df$id, function(i) { if (catalogo[[i]]$tipo == "censo") return("2022"); pr <- per_cmp(todos()[[i]]); if (is.na(pr)) "" else pr })
      df$recorte <- if (cmp_rec()[1] == "total") "total" else rv_label(cmp_rec()[2]); df$fonte <- sapply(df$id, fonte_curta)
      df$n_mun[df$nivel != "municipio" | sapply(df$id, function(i) catalogo[[i]]$tipo) == "rede"] <- NA
      for (k in c("valor", "denominador", "ic_inf", "ic_sup")) df[[k]] <- round(df[[k]], 4)
      write.csv2(df[, c("indicador", "periodo", "recorte", "unidade", "territorio", "valor", "numerador", "denominador", "ic_inf", "ic_sup", "posicao", "n_mun", "funil", "fonte")],
                 f, row.names = FALSE, fileEncoding = "UTF-8", na = "") })
  observeEvent(input$copiar_cmp, session$sendCustomMessage("copiar_link", list()))
  output$rodape_cmp <- renderUI(div(class = "rodape", paste0("Versão ", versao$versao, " · dados processados em ", versao$gerado_em,
    ". Paraíba Amiga da Pessoa Idosa · idealização e desenvolvimento: Matheus Spricido.")))

  # ===================== Visão geral do território =====================================
  todos <- reactive({ x <- lapply(names(catalogo), dados_ind); names(x) <- names(catalogo); x })
  vg <- reactive({
    p <- strsplit(input$vg_terr, ":", fixed = TRUE)[[1]]
    t <- terr[terr$nivel == p[1] & terr$cod == p[2], ][1, ]
    list(nivel = p[1], cod = p[2], nome = t$nome, info = t)
  })
  pega <- function(id, nivel, cod, rt = "total", rv = "total", per = NULL) {
    b <- todos()[[id]]; if (is.null(per)) per <- b$periodo[1]
    b[b$periodo == per & b$nivel == nivel & b$cod == cod & b$recorte_tipo == rt & b$recorte_valor == rv, ]
  }
  barra_pos <- function(id, v) {
    b <- todos()[[id]]; m <- b$valor[b$periodo == b$periodo[1] & b$nivel == "municipio" & b$recorte_tipo == "total" & !is.na(b$valor)]
    pbv <- pega(id, "uf", "25")$valor; lo <- min(m); hi <- max(m); pos <- function(x) max(0, min(100, (x - lo) / (hi - lo) * 100))
    tagList(div(class = "vg-pos", div(class = "trilho"), div(class = "pb", style = sprintf("left:%.1f%%", pos(pbv))),
                if (!is.na(v)) div(class = "eu", style = sprintf("left:%.1f%%", pos(v)))),
            div(class = "vg-pos-leg", span(fmt_v(lo, unid(id))), span(fmt_v(hi, unid(id)))))
  }

  per_card <- function(id, l) if (catalogo[[id]]$tipo == "censo") "Censo 2022" else as.character(l$periodo[1])
  txt_contagem <- function(id, l) { f <- catalogo[[id]]
    if (!is.null(f$rotulo_contagem) && unid(id) != "%") return(paste(fmt_n(l$numerador), f$rotulo_contagem))
    if (!is.null(f$denominador_curto)) return(paste0(fmt_n(l$numerador), " de ", fmt_n(round(l$denominador)), " ", f$denominador_curto))
    if (length(f$rotulo_razao) >= 3) return(sub("{num}", fmt_n(l$numerador), sub("{den}", fmt_n(round(l$denominador)), f$rotulo_razao[3], fixed = TRUE), fixed = TRUE))
    paste0(fmt_n(l$numerador), " de ", fmt_n(round(l$denominador))) }
  link_ind <- function(id, txt = "Ver o indicador →")
    tags$a(href = "#", class = "no-print", onclick = sprintf("Shiny.setInputValue('ir_ind','%s',{priority:'event'});return false;", id), txt)
  output$vg_abertura <- renderUI({
    t <- vg(); i <- t$info
    num_ind <- function(id, rotulo) { l <- pega(id, t$nivel, t$cod); if (!nrow(l) || is.na(l$valor)) return(NULL)
      div(class = "ab-num", span(class = "per", per_card(id, l)), div(class = "v", fmt_v(l$valor, unid(id))),
          div(class = "l", rotulo), div(class = "d", txt_contagem(id, l)),
          if (!is.null(catalogo[[id]]$aviso_leitura) && id != "aval_multidimensional") div(class = "ler", catalogo[[id]]$aviso_leitura),
          if (id == "aval_multidimensional" && t$nivel == "municipio" && l$valor < 1) div(class = "ler", catalogo[[id]]$aviso_leitura),
          link_ind(id)) }
    p30 <- pj[pj$ano == 2030, ]
    proj30 <- div(class = "ab-num", span(class = "per", "Projeção para 2030"),
      div(class = "v", paste0(fv(p30$pct_60), "%")),
      div(class = "l", paste0("da população da Paraíba terá 60 anos ou mais em 2030", if (t$nivel != "uf") " (o IBGE não projeta por município)")),
      div(class = "d", paste0(fmt_n(p30$pop_60), " pessoas de 60+, das quais ", fmt_n(p30$pop_80), " com 80+, em ", fmt_n(p30$pop_total),
                              " habitantes. IBGE, Projeções da População, Revisão 2024 (1º de julho).")))
    # o que confirmar antes de citar, conforme o território
    mac <- if (t$nivel == "uf") ger_macro$macro else if (t$nivel == "macro") sub("^M", "", t$cod) else i$macro
    gz <- ger_macro[ger_macro$macro %in% mac & ger_macro$geriatras == 0, ]
    cnes <- jsonlite::fromJSON("dados/competencias_p3.json")$cnes
    av <- pega("aval_multidimensional", t$nivel, t$cod)
    conf <- c(
      if (nrow(gz)) paste0("Geriatria: 0 vínculos de médico geriatra registrados no CNES (", cnes, ") na Macro ", paste(gz$macro, collapse = ", "),
                           ". Registro no CNES não é toda a oferta: confirmar com a regulação."),
      "Violência: a taxa é de notificações registradas; diferenças na capacidade de detectar e notificar afetam a comparação entre municípios.",
      "Fratura de fêmur: o painel mostra internações com cirurgia e dias de internação dos operados; o percentual operado em até 48 horas depende do registro hospitalar do horário.",
      if (t$nivel == "municipio" && nrow(av) && !is.na(av$valor) && av$valor < 1) "Avaliação multidimensional abaixo de 1%: provável falha de envio do registro (sistema próprio), não ausência de cuidado.")
    tagList(
      div(class = "ab-acoes no-print",
        tags$button(type = "button", class = "btn btn-primary btn-sm", onclick = "var s=document.getElementById('vg_terr');if(s&&s.selectize){s.selectize.clear(true);s.selectize.focus();}",
                    icon("magnifying-glass"), " Buscar município"),
        tags$button(type = "button", class = "btn btn-outline-primary btn-sm", onclick = "Shiny.setInputValue('vg_comparar',Date.now(),{priority:'event'})",
                    icon("table-columns"), " Comparar territórios"),
        downloadButton("baixar_ficha", "Baixar ficha deste território", class = "btn-outline-primary btn-sm", icon = icon("file-arrow-down")),
        tags$button(type = "button", class = "btn btn-outline-secondary btn-sm", onclick = "Shiny.setInputValue('ir_fontes',Date.now(),{priority:'event'})",
                    icon("book-open"), " Ver fontes")),
      ui_parecidos(t),
      div(class = "ab-perguntas",
        div(class = "ab-q", tags$h4("Quem está envelhecendo?", span("População de 60+ hoje e a projeção do IBGE")),
            num_ind("pct_60", "da população tem 60 anos ou mais"), proj30),
        div(class = "ab-q", tags$h4("Como o cuidado está chegando?", span("Atenção Primária e internações")),
            num_ind("aval_multidimensional", "das pessoas de 60+ têm avaliação multidimensional registrada na APS"),
            num_ind("intern_60", "internações SUS por 1.000 pessoas de 60+ por ano (ajustada por idade)")),
        div(class = "ab-q", tags$h4("Onde investigar lacunas?", span("Acesso regional, rede de proteção e o que confirmar")),
            num_ind("interna_na_regiao_60", "das internações de idosos ocorreram na própria região de saúde"),
            if (t$nivel == "municipio") {
              tem <- !is.null(suas_municipios) && t$cod %in% suas_municipios$cod7
              n_u <- if (tem) suas_municipios$unidades[suas_municipios$cod7 == t$cod] else 0
              rg <- pega("acolhimento_suas_60", "regiao", sprintf("R%02d", i$regiao_saude))
              div(class = "ab-num", span(class = "per", "Censo SUAS 2023"),
                  div(class = "v", if (tem) paste(n_u, if (n_u == 1) "unidade" else "unidades") else "Nenhuma unidade"),
                  div(class = "l", "de acolhimento do SUAS para pessoas idosas no município"),
                  div(class = "d", if (isTRUE(rg$valor == 0)) paste0("Nenhum município da ", i$regiao_saude_nome, " tem unidade.") else
                    paste0("Na ", i$regiao_saude_nome, ", ", fmt_v(rg$valor, "%"), " dos idosos moram em município com unidade.")),
                  link_ind("acolhimento_suas_60"))
            } else num_ind("acolhimento_suas_60", "dos idosos moram em município com unidade de acolhimento do SUAS para idosos"),
            div(class = "ab-num", span(class = "per", "Antes de citar"), tags$ul(class = "ab-conf", lapply(conf, tags$li))))),
      div(class = "vg-bloco", "Todos os indicadores do território"))
  })
  observeEvent(input$ir_fontes, nav_select("abas", "citar"))

  # ---- Municípios parecidos: mesmo porte, perfil etário e rural mais próximos (Censo 2022) ----
  parecidos <- function(cod, k = 4) {
    i <- terr[terr$nivel == "municipio" & terr$cod == cod, ][1, ]
    v <- function(id) { b <- todos()[[id]]; b <- b[b$periodo == b$periodo[1] & b$nivel == "municipio" & b$recorte_tipo == "total", ]
      setNames(b$valor, b$cod) }
    cand <- muni$cod[muni$porte == i$porte & muni$cod != cod]
    x60 <- v("pct_60"); x80 <- v("pct_80_idosos"); xr <- v("pct_rural_60")
    z <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
    Z <- cbind(z(x60), z(x80), z(xr)); rownames(Z) <- names(x60)
    d <- sqrt(rowSums((Z[cand, , drop = FALSE] - matrix(Z[cod, ], length(cand), 3, byrow = TRUE))^2))
    names(sort(d))[seq_len(min(k, length(d)))]
  }
  ui_parecidos <- function(t) {
    if (t$nivel != "municipio") return(NULL)
    pc <- parecidos(t$cod); nm <- muni$nome[match(pc, muni$cod)]
    div(class = "ab-parecidos no-print",
      tags$b("Municípios parecidos: "), paste0(paste(nm, collapse = ", "), ". "),
      tags$span(class = "text-muted", paste0("Mesmo porte (", t$info$porte, ") e perfil mais próximo em idosos, 80+ e zona rural (Censo 2022). ")),
      tags$a(href = "#", onclick = "Shiny.setInputValue('cmp_parecidos',Date.now(),{priority:'event'});return false;", "Comparar com eles →"))
  }
  observeEvent(input$cmp_parecidos, {
    t <- vg(); if (t$nivel != "municipio") return()
    updateSelectizeInput(session, "cmp_terr", selected = c(paste0("municipio:", t$cod), paste0("municipio:", parecidos(t$cod))))
    nav_select("abas", "comparar")
  })

  # ---- Ficha do território (HTML para imprimir ou salvar em PDF) ----
  output$baixar_ficha <- downloadHandler(
    filename = function() paste0("ficha_", gsub("[^a-z0-9]+", "_", tolower(iconv(vg()$nome, to = "ASCII//TRANSLIT"))), ".html"),
    content = function(file) {
      t <- vg(); i <- t$info
      esc <- function(x) htmltools::htmlEscape(as.character(x))
      ref_niv <- if (t$nivel == "municipio") c("regiao", sprintf("R%02d", i$regiao_saude), "Região") else
                 if (t$nivel == "regiao") c("macro", paste0("M", i$macro), "Macro") else NULL
      linhas <- unlist(lapply(blocos, function(bl) {
        ids <- names(catalogo)[sapply(catalogo, `[[`, "bloco") == bl]
        rr <- unlist(lapply(ids, function(id) {
          l <- pega(id, t$nivel, t$cod); if (!nrow(l)) return(NULL); u <- unid(id); f <- catalogo[[id]]
          rv <- if (!is.null(ref_niv)) { r <- pega(id, ref_niv[1], ref_niv[2]); if (nrow(r)) fmt_v(r$valor, u) else "–" } else NULL
          pb <- if (t$nivel != "uf") fmt_v(pega(id, "uf", "25")$valor, u) else NULL
          sprintf("<tr><td>%s%s</td><td class='n'>%s</td>%s%s<td>%s</td><td>%s</td><td>%s</td></tr>",
                  esc(f$nome_curto), if (!is.null(f$aviso_leitura)) paste0("<div class='ler'>", esc(f$aviso_leitura), "</div>") else "",
                  esc(if (is.na(l$valor)) "–" else fmt_v(l$valor, u)),
                  if (!is.null(rv)) sprintf("<td class='n'>%s</td>", esc(rv)) else "", if (!is.null(pb)) sprintf("<td class='n'>%s</td>", esc(pb)) else "",
                  esc(per_card(id, l)), esc(txt_contagem(id, l)), esc(fonte_curta(id)))
        }))
        if (is.null(rr)) NULL else c(sprintf("<tr class='bl'><th colspan='%d'>%s</th></tr>", 5 + !is.null(ref_niv) + (t$nivel != "uf"), esc(bl)), rr)
      }))
      cab <- paste0("<tr><th>Indicador</th><th>", esc(t$nome), "</th>", if (!is.null(ref_niv)) paste0("<th>", ref_niv[3], "</th>") else "",
                    if (t$nivel != "uf") "<th>Paraíba</th>" else "", "<th>Período</th><th>Numerador e denominador</th><th>Fonte</th></tr>")
      hier <- if (t$nivel == "municipio") paste0(i$regiao_saude_nome, " · Macrorregião ", i$macro, " · porte ", i$porte) else
              if (t$nivel == "regiao") paste0("Macrorregião ", i$macro) else "223 municípios · 16 regiões de saúde · 3 macrorregiões"
      par <- if (t$nivel == "municipio") paste0("<p><b>Municípios parecidos</b> (mesmo porte e perfil etário e rural mais próximo): ",
                                                esc(paste(muni$nome[match(parecidos(t$cod), muni$cod)], collapse = ", ")), ".</p>") else ""
      link <- paste0(URL_PAINEL, "?aba=visao&terr=", utils::URLencode(input$vg_terr, reserved = TRUE))
      html <- paste0('<!DOCTYPE html><html lang="pt-BR"><head><meta charset="utf-8"><title>Ficha – ', esc(t$nome), '</title>
<style>body{font-family:system-ui,Segoe UI,Arial,sans-serif;color:#17262E;margin:24px;font-size:12px}
h1{color:#0E5A7A;font-size:20px;margin:0}h1+p{margin:2px 0 10px;color:#55626A}
table{border-collapse:collapse;width:100%}th,td{border-bottom:1px solid #DDE3E6;padding:4px 6px;text-align:left;vertical-align:top}
td.n{text-align:right;white-space:nowrap;font-weight:600}tr.bl th{background:#E6F0F4;color:#0E5A7A;font-size:12px}
.ler{font-size:10.5px;color:#8A5A12;margin-top:2px}.rod{margin-top:14px;color:#55626A;font-size:10.5px}
@media print{body{margin:10mm}tr{page-break-inside:avoid}}</style></head><body>
<h1>Paraíba Amiga da Pessoa Idosa · ', esc(t$nome), '</h1><p>', esc(hier), '</p>', par,
'<table>', cab, paste(linhas, collapse = ""), '</table>
<div class="rod"><p><b>Como ler:</b> cada número traz o período e o denominador. Valores de região, macro e Paraíba são a soma dos numeradores dividida pela soma dos denominadores. Nenhum território é rotulado como bom ou ruim sem meta oficial.</p>
<p>Fonte: SPRICIDO, M. Paraíba Amiga da Pessoa Idosa, versão ', esc(versao$versao), ', dados gerados em ', esc(versao$gerado_em),
'. Mesmo recorte no painel: <a href="', link, '">', esc(link), '</a>. Licença CC BY 4.0.</p></div></body></html>')
      writeLines(html, file, useBytes = TRUE)
    })

  # ---- Sobre: atualização de cada fonte e novidades ----
  output$sobre_atualizacao <- renderUI({
    fontes <- vapply(names(catalogo), fonte_curta, "")
    per <- vapply(names(catalogo), function(id) if (catalogo[[id]]$tipo == "censo") "Censo 2022" else as.character(todos()[[id]]$periodo[1]), "")
    sit <- vapply(names(catalogo), function(id) as.character(catalogo[[id]]$situacao), "")
    g <- split(names(catalogo), fontes)
    nov <- read.csv("dados/novidades.csv", encoding = "UTF-8")
    tagList(
      h5("Atualização de cada fonte"),
      p(class = "small text-muted", paste0("Versão ", versao$versao, ", dados gerados em ", versao$gerado_em,
        ". A publicação automática roda todo dia 5 e a cada mudança; a coluna mostra o período mais recente que o painel usa.")),
      div(class = "cmp-wrap", tags$table(class = "table table-sm small",
        tags$thead(tags$tr(tags$th("Fonte"), tags$th("Período mais recente no painel"), tags$th("Situação"), tags$th("Indicadores"))),
        tags$tbody(lapply(names(g), function(fn) { ids <- g[[fn]]
          tags$tr(tags$td(fn), tags$td(paste(unique(per[ids]), collapse = "; ")), tags$td(paste(unique(sit[ids]), collapse = "; ")),
                  tags$td(paste(vapply(ids, function(id) catalogo[[id]]$nome_curto, ""), collapse = "; "))) })))),
      h5("O que mudou nas últimas versões"),
      tags$ul(class = "small", lapply(seq_len(nrow(nov)), function(k) tags$li(tags$b(paste0("v", nov$versao[k], " (", nov$data[k], "): ")), nov$texto[k]))))
  })
  output$aviso_mapa <- renderUI({ a <- catalogo[[input$ind]]$aviso_leitura; if (is.null(a)) NULL else div(class = "aviso-mapa", a) })

  output$vg_cabecalho <- renderUI({
    t <- vg(); i <- t$info
    p60 <- pega("pct_60", t$nivel, t$cod); hm <- pega("pct_60", t$nivel, t$cod, "sexo", "homens"); mu <- pega("pct_60", t$nivel, t$cod, "sexo", "mulheres")
    hier <- switch(t$nivel,
      municipio = paste0(i$regiao_saude_nome, " · Macrorregião ", i$macro, " · porte: ", i$porte),
      regiao = paste0("Macrorregião ", i$macro, " · ", sum(muni$regiao_saude == i$regiao_saude), " municípios"),
      macro = paste0(sum(muni$macro == i$macro), " municípios"),
      uf = "223 municípios · 16 regiões de saúde · 3 macrorregiões")
    div(class = "vg-cab",
      div(class = "onde", hier),
      tags$h3(t$nome),
      div(class = "sub", paste0("População total ", fmt_n(i$pop_total), " (Censo 2022). Entre os idosos, ",
                                formatC(hm$numerador / mu$numerador * 100, format = "f", digits = 1, decimal.mark = ","),
                                " homens para cada 100 mulheres.")),
      div(class = "fontes", "Fontes: IBGE, Censo 2022; SIAPS; SI-PNI/RNDS (vacinação); SIM, SIH-SUS, SINAN e CNES (DATASUS); estimativas populacionais do Ministério da Saúde. Censo, SIM e SIH definitivos; Atenção Primária preliminar."))
  })

  output$vg_corpo <- renderUI({
    t <- vg(); i <- t$info
    cartao <- function(id) {
      f <- catalogo[[id]]; l <- pega(id, t$nivel, t$cod); u <- unid(id); if (!nrow(l)) return(NULL)
      comp <- c(if (t$nivel != "uf") paste("PB", fmt_v(pega(id, "uf", "25")$valor, u)),
                if (t$nivel == "municipio") paste("Região", fmt_v(pega(id, "regiao", sprintf("R%02d", i$regiao_saude))$valor, u)),
                if (t$nivel == "regiao") paste("Macro", fmt_v(pega(id, "macro", paste0("M", i$macro))$valor, u)),
                txt_br(id, u), if (t$nivel == "uf") pos_uf(id))
      pares <- NULL
      if (t$nivel == "municipio") {
        b <- todos()[[id]]; cods <- muni$cod[muni$porte == i$porte]
        vv <- b$valor[b$periodo == b$periodo[1] & b$nivel == "municipio" & b$recorte_tipo == "total" & b$cod %in% cods & !is.na(b$valor)]
        pares <- paste0("Mediana de ", length(vv), " municípios de ", i$porte, ": ", fmt_v(median(vv), u))
      }
      sx <- NULL
      if ("sexo" %in% unlist(f$recortes)) {
        h <- pega(id, t$nivel, t$cod, "sexo", "homens"); m <- pega(id, t$nivel, t$cod, "sexo", "mulheres")
        if (nrow(h) && nrow(m)) sx <- paste0(if (id == "unipessoal_60") "Responsável homem " else "Homens ", fmt_v(h$valor, u),
                                             " · ", if (id == "unipessoal_60") "mulher " else "mulheres ", fmt_v(m$valor, u))
      }
      aviso <- c(if (isTRUE(l$instavel)) "instável: poucos casos (menos de 20)", if (l$nota != "") l$nota,
                 if (id == "aval_multidimensional" && t$nivel == "municipio" && !is.na(l$valor) && l$valor < 1) "registro abaixo de 1%: provável falha de envio")
      extra <- NULL
      if (id == "aval_multidimensional") {
        a0 <- pega(id, t$nivel, t$cod, per = "out/2024–set/2025")
        if (nrow(a0)) extra <- div(class = "r", paste0("Janela anterior (out/24–set/25): ", fmt_v(a0$valor, u), " · ",
          ifelse(l$numerador >= a0$numerador, "+", "−"), fmt_n(abs(l$numerador - a0$numerador)), " pessoas"))
      }
      if (id == "c6_otimo_bom") {
        cods <- if (t$nivel == "municipio") t$cod else if (t$nivel == "regiao") muni$cod[muni$regiao_saude == i$regiao_saude] else
                if (t$nivel == "macro") muni$cod[muni$macro == i$macro] else muni$cod
        e <- extras[extras$cod7 %in% cods, ]; v4 <- c(sum(e$c6_otimo), sum(e$c6_bom), sum(e$c6_suficiente), sum(e$c6_regular))
        cores4 <- c("#0E5A7A", "#6FA3B8", "#F2A541", "#C8553D"); nomes4 <- c("ótimo", "bom", "suficiente", "regular")
        extra <- tagList(
          div(style = "display:flex;height:10px;border-radius:5px;overflow:hidden;margin-top:4px",
              lapply(1:4, function(k) if (v4[k] > 0) div(style = sprintf("width:%.1f%%;background:%s", v4[k] / sum(v4) * 100, cores4[k])))),
          div(class = "c", paste(paste0(v4, " ", nomes4), collapse = " · ")))
      }
      div(class = "vg-card",
        div(class = "t", f$nome_curto),
        span(class = "per", per_card(id, l)),
        div(class = "v", fmt_v(l$valor, u)),
        div(class = "c", txt_contagem(id, l)),
        if (!is.null(f$aviso_leitura)) div(class = "ler", f$aviso_leitura),
        if (length(comp)) div(class = "c", paste(comp, collapse = " · ")),
        if (!is.null(pares) && !grepl("^interna_n", id)) div(class = "c", pares),
        if (grepl("^interna_n", id)) div(class = "c", style = "color:var(--pa-terra)", "Fluxo, não desempenho: depende de haver hospital no município ou na região."),
        if (!is.null(abc_de(id))) div(class = "c", style = "color:#2E7D5B", paste0("Alcançável na PB: ", fmt_v(abc_de(id), u), " (referência, não meta)")),
        if (!is.null(meta_de(id))) { ok_meta <- !is.na(l$valor) && l$valor >= meta_de(id)
          div(class = "c", style = paste0("font-weight:600;color:", if (ok_meta) "#2E7D5B" else "var(--pa-terra)"),
              paste0("Meta oficial ", fmt_v(meta_de(id), u), ": ", if (ok_meta) "atingiu" else "não atingiu")) },
        if (!is.null(sx)) div(class = "r", sx),
        extra,
        if (length(aviso)) div(class = "aviso", paste("⚠", paste(aviso, collapse = "; "))),
        barra_pos(id, l$valor),
        div(class = "c", paste0("Fonte: ", fonte_curta(id), " · ", f$situacao)),
        tags$a(href = "#", class = "no-print", onclick = sprintf("Shiny.setInputValue('ir_ind','%s',{priority:'event'});return false;", id),
               "Ver o indicador completo →"))
    }
    cods <- if (t$nivel == "municipio") t$cod else if (t$nivel == "regiao") muni$cod[muni$regiao_saude == i$regiao_saude] else
            if (t$nivel == "macro") muni$cod[muni$macro == i$macro] else muni$cod
    quadro_causas <- function(fonte, titulo) {
      x <- causas[causas$nivel == t$nivel & causas$cod == t$cod & causas$fonte == fonte, ]
      if (!nrow(x)) return(NULL)
      x <- x[order(-x$n), ]; tot <- sum(x$n); x <- head(x, 5)
      div(class = "cx", tags$h6(paste0(titulo, " (", fmt_n(tot), ")")),
        lapply(seq_len(nrow(x)), function(k) div(class = "l",
          div(sub("^[IVX]+ · ", "", x$capitulo[k]), div(class = "b", tags$i(style = sprintf("width:%.1f%%", x$n[k] / x$n[1] * 100)))),
          div(class = "p", fmt_v(x$n[k] / tot * 100)))))
    }
    quadro_fluxo <- function() {
      nv <- if (t$nivel == "municipio") "regiao" else t$nivel
      cd <- if (t$nivel == "municipio") sprintf("R%02d", i$regiao_saude) else t$cod
      x <- fluxo[fluxo$nivel == nv & fluxo$cod == cd, ]
      if (!nrow(x)) return(NULL)
      cat_ <- x[x$tipo == "categoria", ]; tot <- sum(cat_$n)
      ordem <- c("Na própria região de saúde", "Em outra região da mesma macro", "Em outra macrorregião",
                 "Em outro estado", "Município do hospital não identificado",
                 "Hospital não identificado na Paraíba (provável outro estado)")
      cat_ <- cat_[match(ordem, cat_$item), ]; cat_ <- cat_[!is.na(cat_$n), ]
      de <- x[x$tipo == "destino", ]; de <- head(de[order(-de$n), ], 3)
      onde <- switch(nv, regiao = paste("Idosos que moram na", terr$nome[terr$nivel == "regiao" & terr$cod == cd]),
                     macro = paste("Idosos que moram na", t$nome), uf = "Idosos da Paraíba")
      div(class = "cx", tags$h6(paste0("Onde internam (SUS, 2023–2025, ", fmt_n(tot), " internações)")),
        div(class = "c", style = "font-size:.76rem;color:#55626A;margin-bottom:4px",
            paste0(onde, if (t$nivel == "municipio") paste0(", região de ", t$nome) else "")),
        lapply(seq_len(nrow(cat_)), function(k) div(class = "l",
          div(cat_$item[k], div(class = "b", tags$i(style = sprintf("width:%.1f%%", cat_$n[k] / tot * 100)))),
          div(class = "p", fmt_v(cat_$n[k] / tot * 100)))),
        if (nrow(de) && nv != "uf") div(class = "c", style = "font-size:.74rem;color:#55626A;margin-top:6px",
          paste0("Principais destinos fora da região: ", paste(sprintf("%s (%s)", de$item, fmt_v(de$n / tot * 100)), collapse = "; "))))
    }
    quadro_femur <- function() {
      if (t$nivel != "uf" || is.null(femur_hospital)) return(NULL)
      x <- femur_hospital[femur_hospital$operadas > 0, ]
      if (!nrow(x)) return(NULL)
      total <- sum(x$operadas)
      x <- head(x[order(-x$operadas, x$hospital), ], 8)
      nome_bonito <- function(v) vapply(strsplit(tolower(v), " +"), function(w) {
        w <- ifelse(w %in% c("de", "da", "do", "das", "dos", "e"), w, paste0(toupper(substr(w, 1, 1)), substring(w, 2)))
        w[w == "Dep"] <- "Dep."; w[w == "Dr"] <- "Dr."; paste(w, collapse = " ") }, "")
      hospital <- if ("nome" %in% names(x)) ifelse(is.na(x$nome) | !nzchar(x$nome), paste("CNES", x$hospital), nome_bonito(x$nome)) else paste("CNES", x$hospital)
      div(class = "cx", tags$h6("Onde operam fraturas de fêmur"),
          tags$p(class = "c small", "Oito hospitais com mais internações cirúrgicas de residentes 60+ da Paraíba, SUS 2023–2025."),
          tags$table(class = "table table-sm mb-1", style = "font-size:.78rem",
            tags$thead(tags$tr(tags$th("Hospital"), tags$th(class = "text-end", "Internações operadas"))),
            tags$tbody(lapply(seq_len(nrow(x)), function(k)
              tags$tr(tags$td(hospital[k]), tags$td(class = "text-end", fmt_n(x$operadas[k])))),
              if (total > sum(x$operadas)) tags$tr(tags$td("Demais hospitais"),
                tags$td(class = "text-end", fmt_n(total - sum(x$operadas)))))),
          tags$small(class = "text-muted", paste(fmt_n(total), "internações operadas ao todo. Fonte: microdados do SIH-SUS.")))
    }
    quadro_suas <- function() {
      if (is.null(suas_municipios)) return(NULL)
      x <- suas_municipios[suas_municipios$cod7 %in% cods, ]
      acolhidos <- with(x, masc_60_79 + masc_80mais + fem_60_79 + fem_80mais)
      div(class = "cx", tags$h6("Unidades de acolhimento do SUAS por município"),
          if (nrow(x)) tags$table(class = "table table-sm mb-1", style = "font-size:.78rem",
            tags$thead(tags$tr(tags$th("Município"), tags$th(class = "text-end", "Unidades"),
              tags$th(class = "text-end", "Pessoas 60+ acolhidas"))),
            tags$tbody(lapply(seq_len(nrow(x)), function(k)
              tags$tr(tags$td(x$municipio[k]), tags$td(class = "text-end", fmt_n(x$unidades[k])),
                tags$td(class = "text-end", fmt_n(acolhidos[k]))))))
          else tags$p(class = "c small", "Nenhuma unidade no recorte publicado para este território."),
          tags$small(class = "text-muted", "Censo SUAS 2023. Contagens declaradas pelas unidades; a coluna de acolhidos representa pessoas e a base não informa vagas."))
    }
    quadro_violencia <- function() {
      x <- vperfil[vperfil$nivel == t$nivel & vperfil$cod == t$cod, ]
      tot <- sum(x$n[x$item == "Notificações (todas)"])
      itens <- c("Física", "Psicológica/moral", "Negligência/abandono", "Financeira/econômica", "Sexual",
                 "Violência de repetição", "Autor: filho(a)", "Autor: cônjuge", "Lesão autoprovocada")
      corpo <- if (tot < 20) tags$p(class = "c", style = "font-size:.8rem;color:#55626A",
          paste0(fmt_n(tot), " notificações em 3 anos: poucos casos para descrever o perfil. Veja a região de saúde ou a macro."))
        else lapply(itens, function(it) { v <- sum(x$n[x$item == it]); div(class = "l",
          div(it, div(class = "b", tags$i(style = sprintf("width:%.1f%%", v / tot * 100)))), div(class = "p", fmt_v(v / tot * 100))) })
      div(class = "cx", tags$h6(paste0("Perfil das notificações de violência contra pessoas idosas, 2022–2024 (", fmt_n(tot), ")")),
          corpo, div(class = "c", style = "font-size:.72rem;color:#55626A;margin-top:6px",
                     "Percentual sobre todas as notificações; uma notificação pode ter mais de um tipo. Inclui lesões autoprovocadas."))
    }
    quadro_geriatria <- function() {
      mac <- if (t$nivel %in% c("municipio", "regiao", "macro")) i$macro else NA
      x <- ger_macro[order(ger_macro$macro), ]; nomes <- c(I = "Macro I – João Pessoa", II = "Macro II – Campina Grande", III = "Macro III – Sertão/Alto Sertão")
      div(class = "cx", tags$h6(paste0("Geriatria no SUS (", sum(x$geriatras), " vínculos no CNES)")),
        lapply(seq_len(nrow(x)), function(k) {
          dest <- !is.na(mac) && x$macro[k] == mac
          div(style = paste0("padding:6px 8px;border-radius:6px;margin:4px 0;", if (dest) "background:#FFF4E3;border:1px solid #F2A541" else "background:#F6F8F9"),
            div(style = "display:flex;justify-content:space-between;font-size:.82rem;font-weight:600;color:var(--pa-tinta)",
                span(nomes[[x$macro[k]]]), span(style = "white-space:nowrap;margin-left:8px", if (x$geriatras[k] == 0) "0 vínculos" else paste(x$geriatras[k], "vínculos"))),
            div(style = "font-size:.76rem;color:#55626A",
                paste0(fmt_n(x$idosos[k]), " idosos · ",
                       if (x$geriatras[k] == 0) "sem vínculo identificado para o CBO médico geriatra" else paste0("1 vínculo para ", fmt_n(round(x$idosos[k] / x$geriatras[k])), " idosos"),
                       if (nzchar(x$municipios[k])) paste0(" · ", x$municipios[k]) else "")),
            if (dest) div(style = "font-size:.72rem;color:#8A5A12", paste0("Macro de ", t$nome)))
        }),
        div(class = "c", style = "font-size:.72rem;color:#55626A;margin-top:6px",
            paste0("Vínculos de médico geriatra (CBO) em estabelecimentos que atendem no SUS, CNES ", jsonlite::fromJSON("dados/competencias_p3.json")$cnes,
                   "; idosos em 2025 (estimativas do Ministério da Saúde). A oferta assistencial e as referências regionais devem ser confirmadas com a regulação.")))
    }
    quadro_ilpi <- function() {
      x <- ilpi_uf[match(c("Paraíba", "Nordeste", "Brasil"), ilpi_uf$local), ]
      div(class = "cx", tags$h6("Pessoas idosas que moram em instituição de longa permanência (ILPI), Censo 2022"),
        lapply(seq_len(nrow(x)), function(k) div(class = "l",
          div(paste0(x$local[k], ": ", fmt_n(x$idosos[k]), " idosos"), div(class = "b", tags$i(style = sprintf("width:%.1f%%", x$pct[k] / max(x$pct) * 100)))),
          div(class = "p", paste0(formatC(x$pct[k], format = "f", digits = 2, decimal.mark = ","), "%")))),
        div(class = "c", style = "font-size:.72rem;color:#55626A;margin-top:6px",
            "Percentual sobre a população de 60+. O IBGE não divulga esse dado por município; unidades e vagas por município (Censo SUAS) e licença sanitária (AGEVISA) estão na esteira."))
    }
    blocos_ui <- lapply(blocos, function(bl) {
      ids <- names(catalogo)[sapply(catalogo, `[[`, "bloco") == bl]
      tagList(div(class = "vg-bloco", bl),
        if (bl == "Internações e mortalidade") tagList(
          div(class = "vg-causas",
            quadro_causas("obitos", "Principais causas de óbito de pessoas idosas, 2022–2024"),
            quadro_causas("internacoes", "Principais causas de internação SUS de pessoas idosas, 2023–2025"),
            quadro_fluxo(), quadro_femur()),
          tags$small(class = "text-muted d-block mb-2", "Causas: capítulos da CID-10, por município de residência. Onde internam: região de saúde de residência × região do hospital. Fontes: SIM e SIH-SUS (DATASUS). O quadro de fluxo usa microdados quando disponíveis, ou TabNet para o recorte regional.")),
        if (bl == "Rede de cuidados e proteção") tagList(
          div(class = "vg-causas", quadro_violencia(), quadro_ilpi(), quadro_geriatria(), quadro_suas()),
          tags$small(class = "text-muted d-block mb-2", "Violência: SINAN 2022–2024, por município de residência, vítimas de 60+. ILPI: IBGE, Censo 2022 (tabela 9869), só existe por estado.")),
        div(class = "vg-grade", lapply(ids, cartao)))
    })

    # Em números (contagens absolutas)
    n <- function(id, rt = "total", rv = "total", campo = "numerador") pega(id, t$nivel, t$cod, rt, rv)[[campo]]
    e <- extras[extras$cod7 %in% cods, ]
    av_h <- n("aval_multidimensional", "sexo", "homens"); av_m <- n("aval_multidimensional", "sexo", "mulheres")
    pv <- function(id, txt, rt = "total", rv = "total") paste0(fmt_v(n(id, rt, rv, "valor")), " ", txt)
    pc <- function(a, b) fmt_v(if (is.na(b) || b == 0) NA else a / b * 100, d = 0)
    c6 <- c(sum(e$c6_otimo), sum(e$c6_bom), sum(e$c6_suficiente), sum(e$c6_regular)); c6t <- sum(c6)
    # cada item: número absoluto, percentual (com o denominador dito) e rótulo
    num <- list(
      c(fmt_n(n("pct_60")), pv("pct_60", "da população"), "pessoas com 60 anos ou mais"),
      c(fmt_n(n("pct_80_idosos")), pv("pct_80_idosos", "dos idosos"), "pessoas com 80 anos ou mais"),
      c(fmt_n(n("pct_rural_60")), pv("pct_rural_60", "dos idosos"), "idosos na zona rural"),
      c(fmt_n(n("analfabetismo_60")), pv("analfabetismo_60", "dos idosos"), "idosos não alfabetizados"),
      c(fmt_n(n("analfabetismo_60", "faixa_etaria", "80+")), pv("analfabetismo_60", "dos idosos de 80+", "faixa_etaria", "80+"),
        "idosos de 80+ não alfabetizados"),
      c(fmt_n(n("unipessoal_60")), pv("unipessoal_60", "dos domicílios com responsável idoso"), "idosos que moram sozinhos (domicílios)"),
      c(fmt_n(n("pretos_pardos_60")), pv("pretos_pardos_60", "dos idosos"), "idosos pretos e pardos"),
      c(fmt_n(n("aval_multidimensional")), pv("aval_multidimensional", "dos idosos (estimativa 2025)"),
        paste0("pessoas com avaliação multidimensional", if (t$nivel != "municipio") " (soma dos municípios)" else "")),
      c(formatC(av_h / av_m * 100, format = "f", digits = 1, decimal.mark = ","),
        paste0(fmt_v(n("aval_multidimensional", "sexo", "homens", "valor")), " dos homens · ",
               fmt_v(n("aval_multidimensional", "sexo", "mulheres", "valor")), " das mulheres"),
        "homens avaliados para cada 100 mulheres avaliadas"),
      c(fmt_n(n("c6_otimo_bom", campo = "denominador")), pv("c6_otimo_bom", "ótimo ou bom"), "equipes eSF/eAP avaliadas no C6"),
      c(fmt_n(n("mort_60")), paste(fmt_v(n("mort_60", campo = "valor"), "por 1.000"), "por ano"), "óbitos de pessoas idosas em 2022–2024"),
      c(fmt_n(n("intern_60")), paste(fmt_v(n("intern_60", campo = "valor"), "por 1.000"), "por ano"), "internações SUS de pessoas idosas em 2023–2025"),
      c(fmt_n(n("viol_notif_60")), paste(fmt_v(n("viol_notif_60", campo = "valor"), "por 10 mil"), "por ano"), "notificações de violência contra pessoas idosas em 2022–2024"),
      c(paste0(fmt_n(c6[1]), " / ", fmt_n(c6[2]), " / ", fmt_n(c6[3]), " / ", fmt_n(c6[4])),
        paste(sapply(c6, pc, b = c6t), collapse = " / "),
        "equipes no C6: ótimo / bom / suficiente / regular"))
    tagList(
      div(class = "vg-bloco", "Em números"),
      div(class = "vg-num", lapply(num, function(x) div(tags$b(x[1]), tags$em(x[2]), span(x[3])))),
      blocos_ui)
  })

  # ---- Projeção do IBGE (só existe para estados e regiões) ----
  ano_hoje <- min(max(as.integer(format(Sys.Date(), "%Y")), 2000L), 2070L)
  pp <- function(loc) proj[proj$local == loc, ]
  virada <- function(v, anos) anos[which(v >= 100)[1]]
  pj <- pp("Paraíba"); v_pb <- virada(pj$ie60, pj$ano); v_ne <- virada(pp("Nordeste")$ie60, pp("Nordeste")$ano)
  v_br <- virada(pp("Brasil")$ie60, pp("Brasil")$ano); r18 <- pj[!is.na(pj$ie60_rev2018), ]; v_18 <- virada(r18$ie60_rev2018, r18$ano)
  fv <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
  output$vg_projecao_texto <- renderUI({
    h <- pj[pj$ano == ano_hoje, ]; f <- pj[pj$ano == 2070, ]; pico <- pj[which.max(pj$pop_total), ]
    tagList(
      div(class = "vg-bloco", "Para onde vamos: projeção do IBGE até 2070"),
      if (vg()$nivel != "uf") tags$p(class = "vg-texto text-muted",
        "O IBGE projeta a população apenas para estados e regiões; não há projeção oficial por município. Os números abaixo são da Paraíba."),
      div(class = "vg-proj-fatos",
        div(tags$b(paste0(fv(h$pct_60), "%")), span(paste0("da população da Paraíba tem 60 anos ou mais em ", ano_hoje, " (", fmt_n(h$pop_60), " pessoas)"))),
        div(tags$b(v_pb), span(paste0("ano em que a Paraíba passa a ter mais idosos que crianças (índice acima de 100); Nordeste: ", v_ne, "; Brasil: ", v_br))),
        div(tags$b(paste0(fv(f$pct_60), "%")), span(paste0("da população terá 60 anos ou mais em 2070 (", fmt_n(f$pop_60), " pessoas)"))),
        div(tags$b(fv(f$ie60 / 100, 1)), span(paste0("idosos para cada criança em 2070 (índice de envelhecimento ", fv(f$ie60, 0), ")")))),
      tags$p(class = "vg-texto", tags$b("O que é o índice de envelhecimento? "), paste0(
        "É o número de pessoas com 60 anos ou mais para cada 100 crianças de 0 a 14 anos. Abaixo de 100, há mais crianças do que idosos; ",
        "acima de 100, há mais idosos. Em ", ano_hoje, " a Paraíba está em ", fv(h$ie60, 1), ". Pela projeção do IBGE, cruza a linha de 100 em ",
        v_pb, " e chega a ", fv(f$ie60, 0), " em 2070. A população total da Paraíba deve atingir o máximo em ", pico$ano,
        " (", fmt_n(pico$pop_total), " pessoas) e depois diminuir, enquanto o número de idosos continua crescendo.")),
      tags$p(class = "vg-texto text-muted", paste0(
        "Na projeção anterior do IBGE (Revisão 2018), a virada da Paraíba seria em ", v_18,
        ". A Revisão 2024, refeita com o Censo 2022, antecipou a virada em ", v_18 - v_pb, " anos.")))
  })
  serie <- function(loc, campo) lapply(pp(loc)[[campo]], function(v) if (is.na(v)) NULL else v)
  session$sendCustomMessage("projecao", list(
    anos = pj$ano, hoje = ano_hoje, virada = v_pb,
    pct = list(pb = serie("Paraíba", "pct_60"), ne = serie("Nordeste", "pct_60"), br = serie("Brasil", "pct_60")),
    ie = list(pb = serie("Paraíba", "ie60"), ne = serie("Nordeste", "ie60"), br = serie("Brasil", "ie60"))))

  output$rodape_vg <- renderUI(div(class = "rodape",
    paste0("Versão ", versao$versao, " · dados processados em ", versao$gerado_em, ". "),
    "Paraíba Amiga da Pessoa Idosa · idealização e desenvolvimento: Matheus Spricido · validação técnica SES-PB."))

  observeEvent(input$ir_ind, {
    t <- vg()
    nav_select("abas", "indicadores")
    updateSelectInput(session, "ind", selected = input$ir_ind)
    if (t$nivel == "municipio") {
      updateSelectInput(session, "muni", selected = t$nome); updateSelectInput(session, "macro", selected = "Todas")
    } else if (t$nivel == "regiao") {
      updateSelectInput(session, "muni", selected = "Nenhum")
      if (identical(input$macro, t$info$macro)) updateSelectInput(session, "regiao", selected = t$nome)
      else { regiao_pendente(t$nome); updateSelectInput(session, "macro", selected = t$info$macro) }
    } else if (t$nivel == "macro") {
      updateSelectInput(session, "muni", selected = "Nenhum"); updateSelectInput(session, "macro", selected = t$info$macro)
    }
  })

  tabela_df <- reactive({
    d <- dados_cls(); d <- d[d$recorte, ]; d <- d[order(-d$valor, na.last = TRUE), ]
    nm_v <- if (u() == "%") "Valor (%)" else paste0("Valor (", u(), ")")
    out <- data.frame(`Município` = d$nome, `Região de saúde` = d$regiao_saude_nome, Macro = d$macro, Porte = d$porte,
                      Numerador = d$numerador, Denominador = d$denominador, check.names = FALSE)
    out[[nm_v]] <- round(d$valor, 1)
    e <- extras[match(d$cod, extras$cod7), ]
    if (input$ind == "pretos_pardos_60" && recorte()$tipo == "total")
      for (cor in c("branca", "preta", "parda", "amarela", "indigena"))
        out[[paste0("% ", sub("indigena", "indígena", cor))]] <- round(e[[paste0("p60_", cor)]] / d$denominador * 100, 1)
    if (input$ind == "aval_multidimensional" && recorte()$tipo == "total")
      out[["Janela anterior (%)"]] <- round(e$aval_janela_anterior / d$denominador * 100, 1)
    if (input$ind == "c6_otimo_bom") { out$`Ótimo` <- e$c6_otimo; out$Bom <- e$c6_bom; out$Suficiente <- e$c6_suficiente; out$Regular <- e$c6_regular }
    if (eh_servico()) out$`Comparação com a PB` <- d$classe
    obs <- trimws(paste(ifelse(d$alerta != "", "⚠ provável falha de envio", ""), ifelse(d$instavel, "instável (menos de 20 casos)", ""), d$nota))
    if (any(obs != "")) out$`Observação` <- obs
    out
  })

  output$tabela <- renderReactable({
    df <- tabela_df(); cols <- list()
    for (nm in names(df)) if (is.numeric(df[[nm]]))
      cols[[nm]] <- colDef(format = if (nm %in% c("Numerador", "Denominador", "Ótimo", "Bom", "Suficiente", "Regular"))
                                      colFormat(separators = TRUE, locales = "pt-BR") else colFormat(digits = 1, locales = "pt-BR"))
    if ("Comparação com a PB" %in% names(df))
      cols$`Comparação com a PB` <- colDef(minWidth = 150, style = function(v) list(color = cores_classe[[v]], fontWeight = 600))
    if ("Observação" %in% names(df)) cols$`Observação` <- colDef(minWidth = 190, style = list(color = "#B5562A"))
    reactable(df, searchable = TRUE, defaultPageSize = 10, compact = TRUE, striped = TRUE, columns = cols,
              rowStyle = function(i) if (input$muni != "Nenhum" && df$`Município`[i] == input$muni) list(background = "#FDF1DE", fontWeight = 600),
              language = reactableLang(searchPlaceholder = "Buscar município", pageInfo = "{rowStart}–{rowEnd} de {rows}",
                                       pagePrevious = "Anterior", pageNext = "Próxima", noData = "Sem dados"))
  })

  output$baixar <- downloadHandler(
    filename = function() paste0(input$ind, "_", gsub("\\|", "_", if (is.null(input$recorte)) "total" else input$recorte), "_pb.csv"),
    content = function(f) write.csv2(tabela_df(), f, row.names = FALSE, fileEncoding = "UTF-8"))

  output$ficha <- renderUI({
    f <- ficha()
    item <- function(rot, txt) if (!is.null(txt)) tags$tr(tags$th(style = "width:22%;vertical-align:top", rot), tags$td(txt))
    rec <- unlist(f$recortes)
    tags$table(class = "table table-sm",
      item("Indicador", f$nome), item("Bloco", f$bloco),
      item("Situação", paste0(f$situacao, " (fórmula v", f$versao_formula, ")")),
      item("O que mede", f$o_que_mede), item("Fórmula", f$formula),
      item("Numerador", f$numerador), item("Denominador", f$denominador),
      item("Fonte do numerador", f$fonte_numerador), item("Fonte do denominador", f$fonte_denominador),
      item("Competência", f$competencia),
      item("Recortes disponíveis", if (length(rec)) paste(rotulo_recorte[rec], collapse = ", ") else "nenhum"),
      item("Agregação", f$agregacao), item("Comparação", f$comparacao_texto),
      item("Cuidados", if (length(f$cuidados)) tags$ul(lapply(f$cuidados, tags$li))),
      if (identical(f$id, "icsap_60") && !is.null(conf_sih)) item("Conferência com o TabNet", texto_conf_sih()),
      item("Referência", caixa_ref(f$id)))
  })

  output$rodape <- renderUI(div(class = "rodape",
    paste0("Versão ", versao$versao, " · dados processados em ", versao$gerado_em, " · período mostrado: ", periodo(), ". "),
    "Paraíba Amiga da Pessoa Idosa · idealização e desenvolvimento: Matheus Spricido · validação técnica SES-PB. ",
    tags$a(href = "https://github.com/matheusspricido/painel-pessoa-idosa-pb", target = "_blank", "Código e dados abertos")))
  # no celular a barra lateral começa fechada: os seletores precisam existir mesmo escondidos
  # (link com período e ajuste do funil). Fica no fim porque outputOptions exige a saída já definida.
  for (o in c("seletor_periodo", "seletor_recorte", "opcao_funil")) outputOptions(output, o, suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
