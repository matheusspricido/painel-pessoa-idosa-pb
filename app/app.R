# Painel Público da Pessoa Idosa – Paraíba
# Painel 1: Envelhecimento, equidade e cuidado na APS (8 indicadores)
library(shiny)
library(bslib)
library(reactable)
library(jsonlite)

# ---- Dados -------------------------------------------------------------------
ind    <- read.csv("dados/indicadores.csv", colClasses = c(cod7 = "character"), encoding = "UTF-8")
muni   <- read.csv("dados/municipios.csv", colClasses = c(cod7 = "character", cod6 = "character"), encoding = "UTF-8")
fichas <- jsonlite::fromJSON("dados/fichas.json", simplifyVector = FALSE)
malha  <- jsonlite::fromJSON("dados/malha_pb.geojson", simplifyVector = FALSE)

ind <- merge(ind, muni[, c("cod7", "municipio", "macro", "regiao_saude", "regiao_saude_nome")], by = "cod7")

fmt_n   <- function(x) formatC(x, format = "d", big.mark = ".")
fmt_v   <- function(x, u = "%", d = 1) paste0(formatC(x, format = "f", digits = d, decimal.mark = ","), if (u == "%") "%" else "")
unid    <- function(id) if (!is.null(fichas[[id]]$unidade)) fichas[[id]]$unidade else "%"
tipo    <- function(id) fichas[[id]]$tipo
fonte_curta <- function(id) switch(tipo(id), censo = "IBGE, Censo 2022", if (id == "c6_otimo_bom") "SIAPS" else "SIAPS; IBGE")
rotulo_x <- function(id) switch(id,
  pct_60 = "População residente", unipessoal_60 = "Domicílios com responsável 60+",
  indice_envelhecimento = "Pessoas com 60 anos ou mais", c6_otimo_bom = "Equipes avaliadas",
  "Pessoas com 60 anos ou mais")

escolhas <- list(
  "Demografia e condições de vida (Censo 2022)" =
    setNames(c("pct_60", "pct_80_idosos", "indice_envelhecimento", "analfabetismo_60", "unipessoal_60", "pretos_pardos_60"),
             sapply(c("pct_60", "pct_80_idosos", "indice_envelhecimento", "analfabetismo_60", "unipessoal_60", "pretos_pardos_60"),
                    function(i) fichas[[i]]$nome)),
  "Cuidado na Atenção Primária" =
    setNames(c("aval_multidimensional", "c6_otimo_bom"), sapply(c("aval_multidimensional", "c6_otimo_bom"), function(i) fichas[[i]]$nome))
)
ids_servico <- c("aval_multidimensional", "c6_otimo_bom")

# ---- Funil: limites binomiais com ajuste opcional de sobredispersão -------------
calc_phi <- function(x, n, p0) {
  z  <- (x / n - p0) / sqrt(p0 * (1 - p0) / n)
  q  <- quantile(z, c(0.1, 0.9))
  max(1, mean(pmin(pmax(z, q[1]), q[2])^2))
}
classifica <- function(x, n, p0, phi) {
  se <- sqrt(phi * p0 * (1 - p0) / n); p <- x / n
  ifelse(p > p0 + 3.09 * se, "Acima do limite de 99,8%",
  ifelse(p > p0 + 1.96 * se, "Acima do limite de 95%",
  ifelse(p < p0 - 3.09 * se, "Abaixo do limite de 99,8%",
  ifelse(p < p0 - 1.96 * se, "Abaixo do limite de 95%", "Dentro dos limites"))))
}
cores_classe <- c("Acima do limite de 99,8%" = "#1b6b93", "Acima do limite de 95%" = "#6fa8c7",
                  "Dentro dos limites" = "#9aa0a6",
                  "Abaixo do limite de 95%" = "#e0a458", "Abaixo do limite de 99,8%" = "#b5562a")

# ---- Interface -----------------------------------------------------------------
ui <- page_navbar(
  title = "Painel da Pessoa Idosa – Paraíba",
  header = tags$head(tags$script(src = "echarts.min.js"), tags$script(src = "graficos.js"),
                     tags$style(".bslib-value-box .value-box-value{font-size:1.6rem} .bslib-value-box{min-height:0}")),
  theme = bs_theme(version = 5, primary = "#1b6b93", base_font = font_collection("system-ui", "sans-serif")),
  fillable = FALSE,
  nav_panel(
    "Envelhecimento, equidade e APS",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        selectInput("ind", "Indicador", escolhas, selected = "pct_60"),
        selectInput("macro", "Macrorregião", c("Todas", sort(unique(muni$macro)))),
        selectInput("regiao", "Região de saúde", "Todas"),
        selectInput("muni", "Destacar município", c("Nenhum", sort(muni$municipio))),
        conditionalPanel(
          sprintf("['%s'].includes(input.ind)", paste(ids_servico, collapse = "','")),
          checkboxInput("ajuste", "Ajustar limites do funil à variação entre municípios", TRUE)
        ),
        uiOutput("nota_lateral")
      ),
      h4(textOutput("titulo"), class = "mb-0"),
      uiOutput("subtitulo"),
      uiOutput("caixas"),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Valor por município"), full_screen = TRUE, div(id = "mapa", style = "height:430px")),
        card(card_header(textOutput("titulo_comp", inline = TRUE)), full_screen = TRUE, div(id = "funil", style = "height:430px"))
      ),
      card(
        card_header(class = "d-flex justify-content-between align-items-center",
                    "Tabela por município", downloadButton("baixar", "Baixar CSV", class = "btn-sm")),
        reactableOutput("tabela")
      ),
      card(card_header("Ficha do indicador"), uiOutput("ficha"))
    )
  ),
  nav_panel(
    "Sobre",
    card(
      h4("Sobre o painel"),
      p("Painel público para a gestão estadual e municipal acompanhar a situação da pessoa idosa na Paraíba ",
        "(223 municípios, 16 regiões de saúde, 3 macrorregiões)."),
      p("Responsável: Escola de Saúde Pública da Paraíba (ESP-PB). Validação técnica: Secretaria de Estado da Saúde (SES-PB)."),
      p("Regras: um recorte só aparece quando há numerador e denominador para ele; valores agregados são a soma dos numeradores ",
        "dividida pela soma dos denominadores; nenhum município é rotulado como bom ou ruim sem meta ou classificação oficial."),
      p("Versão de teste. Os números são preliminares e podem mudar após a validação dos dados."),
      p(tags$small("Gráficos: Apache ECharts (licença Apache 2.0). Malha municipal: IBGE."))
    )
  )
)

# ---- Servidor ------------------------------------------------------------------
server <- function(input, output, session) {

  observeEvent(input$macro, {
    regs <- if (input$macro == "Todas") muni else muni[muni$macro == input$macro, ]
    regs <- unique(regs[order(regs$regiao_saude), "regiao_saude_nome"])
    updateSelectInput(session, "regiao", choices = c("Todas", regs))
  })

  ficha <- reactive(fichas[[input$ind]])
  u <- reactive(unid(input$ind))
  eh_servico <- reactive(tipo(input$ind) == "servico")

  base <- reactive(ind[ind$indicador == input$ind, ])
  no_recorte <- reactive({
    d <- muni
    if (input$macro != "Todas") d <- d[d$macro == input$macro, ]
    if (!is.null(input$regiao) && input$regiao != "Todas") d <- d[d$regiao_saude_nome == input$regiao, ]
    d$cod7
  })
  p0 <- reactive(sum(base()$numerador) / sum(base()$denominador))
  phi <- reactive({
    if (!eh_servico() || !isTRUE(input$ajuste)) return(1)
    b <- base(); calc_phi(b$numerador, b$denominador, p0())
  })

  dados <- reactive({
    d <- base()
    d$recorte <- d$cod7 %in% no_recorte()
    d$classe <- if (eh_servico()) classifica(d$numerador, d$denominador, p0(), phi()) else "Municípios"
    d
  })

  nome_recorte <- reactive({
    if (!is.null(input$regiao) && input$regiao != "Todas") input$regiao
    else if (input$macro != "Todas") paste("Macrorregião", input$macro) else "Paraíba"
  })

  output$titulo <- renderText(ficha()$nome)
  output$subtitulo <- renderUI(tags$p(class = "text-muted",
    paste0(fichas[[input$ind]]$competencia, " · Fonte: ", fonte_curta(input$ind), " · Situação: ", ficha()$situacao)))
  output$titulo_comp <- renderText(if (eh_servico()) "Comparação com a Paraíba (gráfico de funil)" else "Municípios em relação à Paraíba")

  output$nota_lateral <- renderUI({
    tagList(
      tags$small(class = "text-muted d-block",
        if (eh_servico()) "Fora dos limites do funil indica diferença maior do que o acaso explicaria, não qualidade do serviço."
        else "Censo é contagem completa: não há margem de erro. A comparação mostra posição, não desempenho."),
      hr(),
      if (ficha()$situacao == "preliminar") tags$span(class = "badge text-bg-warning", "Dado preliminar")
      else tags$span(class = "badge text-bg-success", "Dado definitivo")
    )
  })

  output$caixas <- renderUI({
    d <- dados(); r <- d[d$recorte, ]
    v_rec <- sum(r$numerador) / sum(r$denominador) * 100
    caixa3 <- if (eh_servico()) {
      value_box(title = "Municípios abaixo do limite de 99,8%",
                value = paste(sum(r$classe == "Abaixo do limite de 99,8%"), "de", nrow(r)), p("em relação à Paraíba"))
    } else {
      value_box(title = "Faixa entre os municípios", value = paste(fmt_v(min(r$valor), u()), "a", fmt_v(max(r$valor), u())),
                p(paste0("mínimo: ", r$municipio[which.min(r$valor)], "; máximo: ", r$municipio[which.max(r$valor)])))
    }
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(title = nome_recorte(), value = fmt_v(v_rec, u()),
                p(if (nome_recorte() != "Paraíba") paste("Paraíba:", fmt_v(p0() * 100, u())) else "valor do estado")),
      value_box(title = "Numerador / denominador", value = fmt_n(sum(r$numerador)),
                p(paste("de", fmt_n(sum(r$denominador)), if (input$ind == "aval_multidimensional") "(soma dos municípios)" else ""))),
      caixa3,
      value_box(title = "Mediana dos municípios", value = fmt_v(median(r$valor), u()), p(paste(nrow(r), "municípios no recorte")))
    )
  })

  observe({
    d <- dados(); dest <- input$muni
    q <- quantile(d$valor, c(0.02, 0.98))
    pacote <- list(id = "mapa", unidade = u(), fonte = fonte_curta(input$ind),
      min = floor(q[[1]]), max = ceiling(q[[2]]),
      dados = lapply(seq_len(nrow(d)), function(i) list(
        name = d$cod7[i], value = round(d$valor[i], 1), nome = d$municipio[i], reg = d$regiao_saude_nome[i],
        num = fmt_n(d$numerador[i]), den = fmt_n(d$denominador[i]),
        recorte = d$recorte[i], destaque = dest != "Nenhum" && d$municipio[i] == dest)))
    if (!isTRUE(session$userData$malha)) { pacote$malha <- malha; session$userData$malha <- TRUE }
    session$sendCustomMessage("mapa", pacote)
  })

  observe({
    d <- dados(); dest <- input$muni; ph <- phi(); pp <- p0()
    xmin <- max(1, 10^floor(log10(min(d$denominador)))); xmax <- 10^ceiling(log10(max(d$denominador)))
    cls <- if (eh_servico()) names(cores_classe) else "Municípios"
    classes <- lapply(cls, function(cl) {
      s <- d[d$classe == cl, ]
      list(nome = cl, cor = if (cl == "Municípios") "#1b6b93" else cores_classe[[cl]],
           pontos = lapply(seq_len(nrow(s)), function(i) list(
             x = s$denominador[i], y = round(s$valor[i], 1), nome = s$municipio[i],
             recorte = s$recorte[i], destaque = dest != "Nenhum" && s$municipio[i] == dest)))
    })
    msg <- list(id = "funil", p0 = round(pp * 100, 1), classes = classes, unidade = u(),
                xmin = xmin, xmax = xmax, xnome = paste(rotulo_x(input$ind), "(escala log)"), xnome_curto = rotulo_x(input$ind),
                ynome = if (u() == "%") "%" else u(),
                ymax = if (u() == "%") min(100, ceiling(max(d$valor) / 10) * 10) else ceiling(max(d$valor) / 50) * 50,
                nota = "")
    if (eh_servico()) {
      ns <- unique(round(exp(seq(log(max(1, min(d$denominador) * 0.8)), log(max(d$denominador) * 1.05), length.out = 120))))
      lim <- function(z, s) {
        y <- pmax(0, pmin(100, (pp + s * z * sqrt(ph * pp * (1 - pp) / ns)) * 100))
        lapply(seq_along(ns), function(i) c(ns[i], round(y[i], 2)))
      }
      msg$lim95sup <- lim(1.96, 1); msg$lim95inf <- lim(1.96, -1)
      msg$lim998sup <- lim(3.09, 1); msg$lim998inf <- lim(3.09, -1)
      msg$ymax <- 100
      msg$nota <- if (ph > 1) paste0("Limites ajustados à variação entre municípios (φ = ", round(ph, 1), ")") else "Limites binomiais sem ajuste"
    }
    session$sendCustomMessage("funil", msg)
  })

  tabela_df <- reactive({
    d <- dados(); d <- d[d$recorte, ]; d <- d[order(-d$valor), ]
    nm_v <- if (u() == "%") "Valor (%)" else paste0("Valor (", u(), ")")
    out <- data.frame(`Município` = d$municipio, `Região de saúde` = d$regiao_saude_nome, Macro = d$macro,
                      Numerador = d$numerador, Denominador = d$denominador, check.names = FALSE)
    out[[nm_v]] <- round(d$valor, 1)
    m <- muni[match(d$cod7, muni$cod7), ]
    if (input$ind == "pretos_pardos_60") {
      for (cor in c("branca", "preta", "parda", "amarela", "indigena"))
        out[[paste0("% ", sub("indigena", "indígena", cor))]] <- round(m[[paste0("p60_", cor)]] / d$denominador * 100, 1)
    }
    if (input$ind == "aval_multidimensional") out[["Janela anterior (%)"]] <- round(m$aval_janela_anterior / d$denominador * 100, 1)
    if (input$ind == "c6_otimo_bom") {
      out$`Ótimo` <- m$c6_otimo; out$Bom <- m$c6_bom; out$Suficiente <- m$c6_suficiente; out$Regular <- m$c6_regular
    }
    if (eh_servico()) out$`Comparação com a PB` <- d$classe
    out
  })

  output$tabela <- renderReactable({
    df <- tabela_df()
    cols <- list(Numerador = colDef(format = colFormat(separators = TRUE, locales = "pt-BR")),
                 Denominador = colDef(format = colFormat(separators = TRUE, locales = "pt-BR")))
    if ("Comparação com a PB" %in% names(df))
      cols$`Comparação com a PB` <- colDef(minWidth = 170, style = function(v) list(color = cores_classe[[v]], fontWeight = 600))
    reactable(df, searchable = TRUE, defaultPageSize = 10, compact = TRUE, striped = TRUE, columns = cols,
              language = reactableLang(searchPlaceholder = "Buscar município", pageInfo = "{rowStart}–{rowEnd} de {rows}",
                                       pagePrevious = "Anterior", pageNext = "Próxima", noData = "Sem dados"))
  })

  output$baixar <- downloadHandler(
    filename = function() paste0(input$ind, "_pb.csv"),
    content = function(f) write.csv2(tabela_df(), f, row.names = FALSE, fileEncoding = "UTF-8")
  )

  output$ficha <- renderUI({
    f <- ficha()
    item <- function(rot, txt) if (!is.null(txt)) tags$tr(tags$th(style = "width:22%;vertical-align:top", rot), tags$td(txt))
    tags$table(class = "table table-sm",
      item("Indicador", f$nome),
      item("Situação", paste0(f$situacao, " (fórmula v", f$versao_formula, ")")),
      item("O que mede", f$o_que_mede),
      item("Fórmula", f$formula),
      item("Numerador", f$numerador),
      item("Denominador", f$denominador),
      item("Fonte do numerador", f$fonte_numerador),
      item("Fonte do denominador", f$fonte_denominador),
      item("Competência", f$competencia),
      item("Agregação", f$agregacao),
      item("Comparação", f$comparacao),
      item("Cuidados", if (length(f$cuidados)) tags$ul(lapply(f$cuidados, tags$li))))
  })
}

shinyApp(ui, server)
