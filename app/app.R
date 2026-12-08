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
fluxo    <- read.csv("dados/fluxo.csv", encoding = "UTF-8")                                               # SIH-SUS 2023–2025, região de residência × região do hospital                                       # Brasil e Nordeste, mesma definição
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
:root{--pa-azul:#0E5A7A;--pa-sol:#F2A541;--pa-terra:#C8553D;--pa-areia:#FBFAF7;--pa-tinta:#1F2A30}
body{background:var(--pa-areia)}
.navbar{background:#fff!important;border-bottom:3px solid var(--pa-sol)}
.marca{display:flex;align-items:center;gap:10px;color:var(--pa-azul);font-weight:700;line-height:1.1}
.marca img{width:38px;height:38px}
.marca small{display:block;font-weight:400;color:#55626A;font-size:.75rem}
.caixas{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:12px;margin:8px 0 14px}
@media (max-width:900px){.caixas{grid-template-columns:repeat(2,minmax(0,1fr))}}
.caixa{background:#fff;border:1px solid #E7E2D6;border-left:4px solid var(--pa-azul);border-radius:8px;padding:10px 14px}
.caixa-titulo{font-size:.8rem;color:#55626A}
.caixa-valor{font-size:1.5rem;font-weight:700;color:var(--pa-tinta);line-height:1.2}
.caixa-sub{font-size:.78rem;color:#55626A}
.card-header{background:#fff;font-weight:600;color:var(--pa-azul)}
.subtitulo{color:#55626A;margin-bottom:4px}
.chip{display:inline-block;background:#EEF4F6;color:var(--pa-azul);border-radius:14px;padding:2px 10px;font-size:.8rem;margin:0 6px 4px 0}
.alerta-qualidade{background:#FBEDE8;border-left:4px solid var(--pa-terra);padding:8px 12px;border-radius:6px;font-size:.85rem;margin-bottom:10px}
.rodape{font-size:.8rem;color:#55626A;border-top:1px solid #E7E2D6;margin-top:18px;padding:12px 4px}
.vg-cab{background:#fff;border:1px solid #E7E2D6;border-top:4px solid var(--pa-sol);border-radius:10px;padding:16px 20px;margin-bottom:14px}
.vg-cab h3{color:var(--pa-azul);margin:0 0 4px}
.vg-cab .sub{color:#55626A}
.vg-bloco{color:var(--pa-azul);font-size:1.05rem;font-weight:700;margin:18px 0 8px;border-bottom:2px solid #E7E2D6;padding-bottom:4px}
.vg-grade{display:grid;grid-template-columns:repeat(auto-fill,minmax(250px,1fr));gap:12px}
.vg-proj{display:grid;grid-template-columns:repeat(auto-fit,minmax(380px,1fr));gap:14px}
.vg-proj .graf{height:340px;width:100%}
.vg-proj-fatos{display:grid;grid-template-columns:repeat(auto-fill,minmax(200px,1fr));gap:10px;margin-bottom:12px}
.vg-proj-fatos div{background:#fff;border:1px solid #E7E2D6;border-left:4px solid var(--pa-terra);border-radius:8px;padding:8px 12px}
.vg-proj-fatos b{display:block;font-size:1.25rem;color:var(--pa-tinta)}
.vg-proj-fatos span{font-size:.78rem;color:#55626A}
.vg-texto{font-size:.9rem;color:#34424A;max-width:980px}
.vg-causas{display:grid;grid-template-columns:repeat(auto-fit,minmax(320px,1fr));gap:14px;margin:4px 0 18px}
.vg-causas .cx{background:#fff;border:1px solid #E7E2D6;border-radius:10px;padding:12px 14px}
.vg-causas h6{font-size:.85rem;color:var(--pa-tinta);margin:0 0 8px;font-weight:700}
.vg-causas .l{display:grid;grid-template-columns:1fr 52px;gap:6px;align-items:center;font-size:.78rem;margin:5px 0}
.vg-causas .b{height:8px;background:#E9EEF0;border-radius:4px;overflow:hidden;margin-top:2px}
.vg-causas .b i{display:block;height:100%;background:var(--pa-azul)}
.vg-causas .p{text-align:right;font-weight:600;color:var(--pa-tinta)}
.vg-card{background:#fff;border:1px solid #E7E2D6;border-radius:10px;padding:12px 14px;display:flex;flex-direction:column;gap:4px}
.vg-card .t{font-size:.85rem;color:#55626A;min-height:2.2em}
.vg-card .v{font-size:1.6rem;font-weight:700;color:var(--pa-tinta);line-height:1.1}
.vg-card .c{font-size:.78rem;color:#55626A}
.vg-card .r{font-size:.78rem;color:var(--pa-azul)}
.vg-card .aviso{font-size:.75rem;color:var(--pa-terra)}
.vg-card a{font-size:.78rem}
.vg-num{display:grid;grid-template-columns:repeat(auto-fill,minmax(170px,1fr));gap:10px}
.vg-num div{background:#fff;border:1px solid #E7E2D6;border-left:4px solid var(--pa-sol);border-radius:8px;padding:8px 12px}
.vg-num b{display:block;font-size:1.25rem;color:var(--pa-tinta)}
.vg-num em{display:block;font-style:normal;font-size:.8rem;font-weight:600;color:var(--pa-azul);margin:-2px 0 2px}
.vg-num span{font-size:.78rem;color:#55626A}
.vg-pos{position:relative;height:18px;margin:6px 4px 0}
.vg-pos .trilho{position:absolute;top:8px;left:0;right:0;height:3px;background:#E7E2D6;border-radius:2px}
.vg-pos .pb{position:absolute;top:2px;width:2px;height:14px;background:var(--pa-tinta)}
.vg-pos .eu{position:absolute;top:3px;width:12px;height:12px;margin-left:-6px;border-radius:50%;background:var(--pa-sol);border:2px solid #fff;box-shadow:0 0 0 1px var(--pa-sol)}
.vg-pos-leg{display:flex;justify-content:space-between;font-size:.68rem;color:#8A949A;margin:0 4px}
@media print{.navbar,.bslib-sidebar-layout>.sidebar,.no-print,.rodape a{display:none!important}
  .vg-card,.vg-num div{break-inside:avoid}body{background:#fff}}
.autoria-sobre{border-left:4px solid var(--pa-sol);padding:6px 12px;background:var(--pa-areia);border-radius:6px;margin:10px 0}
"

# ---- Interface ---------------------------------------------------------------------------
ui <- page_navbar(
  title = div(class = "marca", tags$img(src = "marca.svg", alt = ""),
              div("Paraíba Amiga da Pessoa Idosa", tags$small("Painel de indicadores · por Matheus Spricido"))),
  window_title = "Paraíba Amiga da Pessoa Idosa – Painel de indicadores",
  header = tags$head(tags$script(src = "echarts.min.js"), tags$script(src = "graficos.js"), tags$style(estilo)),
  theme = bs_theme(version = 5, primary = "#0E5A7A", secondary = "#C8553D", warning = "#F2A541",
                   fg = "#1F2A30", bg = "#FFFFFF", base_font = font_collection("system-ui", "sans-serif")),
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
        actionButton("copiar_vg", "Copiar link desta visão", icon = icon("link"), class = "btn-outline-primary btn-sm no-print"),
        tags$button(class = "btn btn-outline-secondary btn-sm mt-2 no-print", onclick = "window.print()", icon("print"), " Imprimir / salvar PDF"),
        hr(),
        tags$small(class = "text-muted",
          "Barra de posição: o círculo laranja é o território; o traço escuro é a Paraíba; as pontas são o menor e o maior valor entre os 223 municípios.")
      ),
      uiOutput("vg_cabecalho"),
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
        actionButton("copiar", "Copiar link desta visão", icon = icon("link"), class = "btn-outline-primary btn-sm mt-2"),
        uiOutput("nota_lateral")
      ),
      h4(textOutput("titulo"), class = "mb-1", style = "color:#0E5A7A"),
      uiOutput("subtitulo"),
      uiOutput("chips"),
      uiOutput("alerta"),
      uiOutput("caixas"),
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(6, 6)),
        card(card_header("Valor por município"), full_screen = TRUE, div(id = "mapa", style = "height:440px")),
        card(card_header(textOutput("titulo_comp", inline = TRUE)), full_screen = TRUE, div(id = "funil", style = "height:440px"))
      ),
      conditionalPanel(sprintf("['%s'].includes(input.ind)", paste(ids_serie, collapse = "','")),
        card(card_header("Evolução no tempo"), div(id = "evolucao", style = "height:340px"),
             tags$small(class = "text-muted", textOutput("nota_evolucao", inline = TRUE)))),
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
    "Sobre",
    card(
      h4("Sobre o painel", style = "color:#0E5A7A"),
      p("Paraíba Amiga da Pessoa Idosa é um painel público para a gestão estadual e municipal acompanhar a situação da ",
        "pessoa idosa na Paraíba (223 municípios, 16 regiões de saúde, 3 macrorregiões)."),
      div(class = "autoria-sobre",
        p(strong("Idealização, levantamento de dados e desenvolvimento: Matheus Spricido.")),
        p("Produto técnico em desenvolvimento no Mestrado Profissional em Saúde da Família (PROFSAÚDE). ",
          "Validação técnica: Secretaria de Estado da Saúde da Paraíba (SES-PB).")),
      h5("Regras de leitura"),
      tags$ul(
        tags$li("Um recorte (sexo, faixa etária, situação do domicílio) só aparece quando há numerador e denominador para ele."),
        tags$li("Valores de região, macrorregião e Paraíba são a soma dos numeradores dividida pela soma dos denominadores."),
        tags$li("Nenhum município é rotulado como bom ou ruim sem meta ou classificação oficial."),
        tags$li("Indicadores do Censo são contagem completa: o painel mostra posição, não margem de erro."),
        tags$li("Nos indicadores da Atenção Primária, o gráfico de funil mostra quem se afasta da Paraíba mais do que o acaso explicaria; valores com menos de 20 eventos recebem o selo 'instável'."),
        tags$li("Porte do município (população total, Censo 2022): até 5 mil, 5 a 10 mil, 10 a 20 mil, 20 a 50 mil, 50 mil ou mais.")
      ),
      p(tags$small("Código aberto: ", tags$a(href = "https://github.com/matheusspricido/painel-pessoa-idosa-pb", target = "_blank",
                                            "github.com/matheusspricido/painel-pessoa-idosa-pb"),
                   ". Gráficos: Apache ECharts (licença Apache 2.0). Malha municipal: IBGE."))
    )
  )
)

# ---- Servidor ----------------------------------------------------------------------------
server <- function(input, output, session) {

  regiao_pendente <- reactiveVal(NULL); recorte_pendente <- reactiveVal(NULL)
  url_pronta <- reactiveVal(FALSE)   # só reescreve o endereço depois de ler o link recebido

  observeEvent(input$parametros_url, {
    q <- input$parametros_url
    if (!is.null(q$ind) && q$ind %in% names(catalogo)) updateSelectInput(session, "ind", selected = q$ind)
    if (!is.null(q$muni) && q$muni %in% muni$nome) updateSelectInput(session, "muni", selected = q$muni)
    if (!is.null(q$recorte)) recorte_pendente(list(ind = if (is.null(q$ind)) "pct_60" else q$ind, rec = q$recorte))
    if (!is.null(q$terr) && q$terr %in% unlist(escolhas_terr)) updateSelectInput(session, "vg_terr", selected = q$terr)
    if (!is.null(q$aba) && q$aba %in% c("visao", "indicadores")) nav_select("abas", q$aba)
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
  periodos_ind <- reactive(unique(base_todos()$periodo))
  output$seletor_periodo <- renderUI({
    ps <- periodos_ind(); if (length(ps) < 2) return(NULL)
    selectInput("periodo", "Período", ps, selected = ps[1])
  })
  periodo <- reactive(if (!is.null(input$periodo) && input$periodo %in% periodos_ind()) input$periodo else periodos_ind()[1])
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
    if (identical(input$abas, "visao"))
      session$sendCustomMessage("url", list(aba = "visao", terr = input$vg_terr))
    else
      session$sendCustomMessage("url", list(aba = "indicadores", ind = input$ind, recorte = input$recorte, macro = input$macro,
                                            regiao = input$regiao, muni = input$muni))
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
    if (!eh_servico() || !isTRUE(input$ajuste)) return(1)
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
      else if (ficha()$tipo == "rede") "Rede: o serviço é contado onde está o estabelecimento e atende moradores de outros municípios. Leia pela região e pela macro; a comparação mostra posição, não desempenho."
      else "Censo é contagem completa: não há margem de erro. A comparação mostra posição, não desempenho."),
    div(class = "mt-2", if (ficha()$situacao == "preliminar") tags$span(class = "badge text-bg-warning", "Dado preliminar")
                        else tags$span(class = "badge text-bg-success", "Dado definitivo"))))

  output$caixas <- renderUI({
    t <- territorio(); lt <- linha_nivel(t$nivel, t$cod); d <- dados_cls(); r <- d[d$recorte & !is.na(d$valor), ]
    nota <- if (nrow(lt) && lt$nota != "") paste0(" (", lt$nota, ")") else ""
    c1 <- caixa(paste0(t$nome, if (recorte()$tipo != "total") paste0(" · ", recorte()$rotulo) else ""), fmt_v(lt$valor, u()),
                paste(c(if (t$nivel != "uf") paste("Paraíba:", fmt_v(pb()$valor, u())) else "valor do estado",
                        if (recorte()$tipo == "total") txt_br(input$ind, u())), collapse = " · "))
    rc <- ficha()$rotulo_contagem
    c2 <- if (!is.null(rc)) caixa("Casos no período", fmt_n(lt$numerador), paste0(rc, nota, if (grepl("ajustada por idade", ficha()$nome)) " · taxa ajustada por idade" else ""))
          else caixa("Numerador / denominador", fmt_n(lt$numerador), paste0("de ", fmt_n(lt$denominador), nota))
    c3 <- if (eh_servico() && ficha()$painel >= 2) caixa("Municípios fora do esperado",
            paste(sum(r$classe == "Muito acima da PB"), "acima ·", sum(r$classe == "Muito abaixo da PB"), "abaixo"), "fora do limite de 99,8% do funil")
          else if (eh_servico()) caixa("Municípios muito abaixo da PB", paste(sum(r$classe == "Muito abaixo da PB"), "de", nrow(r)), "fora do limite de 99,8% do funil")
          else if (nrow(r)) caixa("Faixa entre os municípios", paste(fmt_v(min(r$valor), u()), "a", fmt_v(max(r$valor), u())),
                                  paste0(r$nome[which.min(r$valor)], " – ", r$nome[which.max(r$valor)])) else caixa("Faixa", "—")
    c4 <- if (input$muni != "Nenhum") {
      dm <- d[d$nome == input$muni, ]; pares <- d[d$porte == porte_dest() & !is.na(d$valor), ]
      caixa(paste(input$muni, "· mesmo porte"), fmt_v(dm$valor, u()),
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
        xnome = paste(rotulo_x(input$ind), "(escala log)"), xnome_curto = rotulo_x(input$ind), rot_n = ficha()$rotulo_contagem,
        lim95sup = lim(1.96, 1), lim95inf = lim(1.96, -1), lim998sup = lim(3.09, 1), lim998inf = lim(3.09, -1),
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
      anual_viol = "Notificações por 10 mil pessoas de 60+, por residência da vítima, mesma definição para Paraíba, Nordeste e Brasil (SINAN; população: estimativas do Ministério da Saúde). 2025: dados sujeitos à revisão. A comparação mede notificações registradas. Taxas mais baixas são compatíveis com subnotificação, cuja magnitude requer investigação.",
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
      data.frame(Território = cc$nome, Recorte = rotulo_recorte[x$recorte_tipo], Categoria = rv_label(x$recorte_valor),
                 Numerador = x$numerador, Denominador = x$denominador, Valor = round(x$valor, 1), check.names = FALSE)
    }))
    reactable(tab, compact = TRUE, striped = TRUE, pagination = FALSE, groupBy = "Território",
              defaultExpanded = TRUE,
              columns = list(Numerador = colDef(format = colFormat(separators = TRUE, locales = "pt-BR")),
                             Denominador = colDef(format = colFormat(separators = TRUE, locales = "pt-BR")),
                             Valor = colDef(name = if (u() == "%") "Valor (%)" else "Valor", format = colFormat(digits = 1, locales = "pt-BR"))))
  })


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

  output$vg_cabecalho <- renderUI({
    t <- vg(); i <- t$info
    p60 <- pega("pct_60", t$nivel, t$cod); hm <- pega("pct_60", t$nivel, t$cod, "sexo", "homens"); mu <- pega("pct_60", t$nivel, t$cod, "sexo", "mulheres")
    hier <- switch(t$nivel,
      municipio = paste0(i$regiao_saude_nome, " · Macrorregião ", i$macro, " · porte: ", i$porte),
      regiao = paste0("Macrorregião ", i$macro, " · ", sum(muni$regiao_saude == i$regiao_saude), " municípios"),
      macro = paste0(sum(muni$macro == i$macro), " municípios"),
      uf = "223 municípios · 16 regiões de saúde · 3 macrorregiões")
    div(class = "vg-cab",
      tags$h3(t$nome), div(class = "sub", hier),
      div(class = "sub mt-1", paste0("População total: ", fmt_n(i$pop_total), " · pessoas com 60 anos ou mais: ", fmt_n(p60$numerador),
                                     " (", fmt_v(p60$valor), ") · ", formatC(hm$numerador / mu$numerador * 100, format = "f", digits = 1, decimal.mark = ","),
                                     " homens idosos para cada 100 mulheres idosas")),
      div(class = "sub mt-1", tags$small("Fontes: IBGE, Censo 2022; SIAPS; SIM, SIH-SUS, SINAN e CNES (DATASUS); estimativas populacionais do Ministério da Saúde. Dados do Censo, SIM e SIH definitivos; dados da Atenção Primária preliminares.")))
  })

  output$vg_corpo <- renderUI({
    t <- vg(); i <- t$info
    cartao <- function(id) {
      f <- catalogo[[id]]; l <- pega(id, t$nivel, t$cod); u <- unid(id); if (!nrow(l)) return(NULL)
      comp <- c(if (t$nivel != "uf") paste("PB", fmt_v(pega(id, "uf", "25")$valor, u)),
                if (t$nivel == "municipio") paste("Região", fmt_v(pega(id, "regiao", sprintf("R%02d", i$regiao_saude))$valor, u)),
                if (t$nivel == "regiao") paste("Macro", fmt_v(pega(id, "macro", paste0("M", i$macro))$valor, u)),
                txt_br(id, u))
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
        div(class = "v", fmt_v(l$valor, u)),
        div(class = "c", if (!is.null(f$rotulo_contagem)) paste(fmt_n(l$numerador), f$rotulo_contagem)
                         else paste0(fmt_n(l$numerador), " de ", fmt_n(l$denominador))),
        if (length(comp)) div(class = "c", paste(comp, collapse = " · ")),
        if (!is.null(pares)) div(class = "c", pares),
        if (!is.null(sx)) div(class = "r", sx),
        extra,
        if (length(aviso)) div(class = "aviso", paste("⚠", paste(aviso, collapse = "; "))),
        barra_pos(id, l$valor),
        div(class = "c", paste0(if (f$tipo == "censo") "Censo 2022" else f$competencia, " · ", f$situacao)),
        tags$a(href = "#", class = "no-print", onclick = sprintf("Shiny.setInputValue('ir_ind','%s',{priority:'event'});return false;", id),
               "Ver o indicador completo →"))
    }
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
            quadro_fluxo()),
          tags$small(class = "text-muted d-block mb-2", "Causas: capítulos da CID-10, por município de residência. Onde internam: região de saúde de residência × região do hospital. Fonte: SIM e SIH-SUS (DATASUS/TabNet).")),
        if (bl == "Rede de cuidados e proteção") tagList(
          div(class = "vg-causas", quadro_violencia(), quadro_ilpi(), quadro_geriatria()),
          tags$small(class = "text-muted d-block mb-2", "Violência: SINAN 2022–2024, por município de residência, vítimas de 60+. ILPI: IBGE, Censo 2022 (tabela 9869), só existe por estado.")),
        div(class = "vg-grade", lapply(ids, cartao)))
    })

    # Em números (contagens absolutas)
    n <- function(id, rt = "total", rv = "total", campo = "numerador") pega(id, t$nivel, t$cod, rt, rv)[[campo]]
    cods <- if (t$nivel == "municipio") t$cod else if (t$nivel == "regiao") muni$cod[muni$regiao_saude == i$regiao_saude] else
            if (t$nivel == "macro") muni$cod[muni$macro == i$macro] else muni$cod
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
      if (identical(f$id, "icsap_60") && !is.null(conf_sih)) item("Conferência com o TabNet", texto_conf_sih()))
  })

  output$rodape <- renderUI(div(class = "rodape",
    paste0("Versão ", versao$versao, " · dados processados em ", versao$gerado_em, " · competência deste indicador: ", ficha()$competencia, ". "),
    "Paraíba Amiga da Pessoa Idosa · idealização e desenvolvimento: Matheus Spricido · produto técnico em desenvolvimento no PROFSAÚDE · validação técnica SES-PB. ",
    tags$a(href = "https://github.com/matheusspricido/painel-pessoa-idosa-pb", target = "_blank", "Código e dados abertos")))
}

shinyApp(ui, server)
