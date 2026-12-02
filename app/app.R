# Paraíba Amiga da Pessoa Idosa – Painel de indicadores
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
versao <- jsonlite::fromJSON("dados/versao.json")

ind <- merge(ind, muni[, c("cod7", "municipio", "macro", "regiao_saude", "regiao_saude_nome")], by = "cod7")

# Alerta de qualidade: registro abaixo de 1% na avaliação multidimensional
ind$alerta <- ifelse(ind$indicador == "aval_multidimensional" & ind$valor < 1,
                     "Registro abaixo de 1%: provável falha de envio do procedimento (sistema próprio)", "")

fmt_n   <- function(x) formatC(x, format = "d", big.mark = ".")
fmt_v   <- function(x, u = "%", d = 1) paste0(formatC(x, format = "f", digits = d, decimal.mark = ","), if (u == "%") "%" else "")
unid    <- function(id) if (!is.null(fichas[[id]]$unidade)) fichas[[id]]$unidade else "%"
tipo    <- function(id) fichas[[id]]$tipo
fonte_curta <- function(id) switch(tipo(id), censo = "IBGE, Censo 2022", if (id == "c6_otimo_bom") "SIAPS" else "SIAPS; IBGE")
rotulo_x <- function(id) switch(id, c6_otimo_bom = "Equipes avaliadas", "Pessoas com 60 anos ou mais")

nomes_curtos <- c(
  pct_60 = "Pessoas com 60 anos ou mais (% da população)",
  pct_80_idosos = "Pessoas com 80 anos ou mais (% dos idosos)",
  indice_envelhecimento = "Índice de envelhecimento",
  analfabetismo_60 = "Idosos não alfabetizados",
  unipessoal_60 = "Idosos que moram sozinhos (domicílios)",
  pretos_pardos_60 = "Idosos pretos e pardos",
  aval_multidimensional = "Avaliação multidimensional registrada na APS",
  c6_otimo_bom = "Equipes Ótimo ou Bom no C6 (cuidado da pessoa idosa)")
ids_censo   <- c("pct_60", "pct_80_idosos", "indice_envelhecimento", "analfabetismo_60", "unipessoal_60", "pretos_pardos_60")
ids_servico <- c("aval_multidimensional", "c6_otimo_bom")
escolhas <- list("População e condições de vida (Censo 2022)" = setNames(ids_censo, nomes_curtos[ids_censo]),
                 "Cuidado na Atenção Primária" = setNames(ids_servico, nomes_curtos[ids_servico]))
regioes_ord <- unique(muni[order(muni$regiao_saude), c("regiao_saude", "regiao_saude_nome")])

# ---- Funil: limites binomiais com ajuste opcional para diferenças de registro ----
calc_phi <- function(x, n, p0) {
  z  <- (x / n - p0) / sqrt(p0 * (1 - p0) / n)
  q  <- quantile(z, c(0.1, 0.9))
  max(1, mean(pmin(pmax(z, q[1]), q[2])^2))
}
classifica <- function(x, n, p0, phi) {
  se <- sqrt(phi * p0 * (1 - p0) / n); p <- x / n
  ifelse(p > p0 + 3.09 * se, "Muito acima da PB",
  ifelse(p > p0 + 1.96 * se, "Acima da PB",
  ifelse(p < p0 - 3.09 * se, "Muito abaixo da PB",
  ifelse(p < p0 - 1.96 * se, "Abaixo da PB", "Dentro do esperado"))))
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
.alerta-qualidade{background:#FBEDE8;border-left:4px solid var(--pa-terra);padding:8px 12px;border-radius:6px;font-size:.85rem;margin-bottom:10px}
.autoria-sobre{border-left:4px solid var(--pa-sol);padding:6px 12px;background:var(--pa-areia);border-radius:6px;margin:10px 0}
.rodape{font-size:.8rem;color:#55626A;border-top:1px solid #E7E2D6;margin-top:18px;padding:12px 4px}
"

# ---- Interface -----------------------------------------------------------------
ui <- page_navbar(
  title = div(class = "marca", tags$img(src = "marca.svg", alt = ""),
              div("Paraíba Amiga da Pessoa Idosa", tags$small("Painel de indicadores · por Matheus Spricido"))),
  window_title = "Paraíba Amiga da Pessoa Idosa – Painel de indicadores",
  header = tags$head(tags$script(src = "echarts.min.js"), tags$script(src = "graficos.js"), tags$style(estilo)),
  theme = bs_theme(version = 5, primary = "#0E5A7A", secondary = "#C8553D", warning = "#F2A541",
                   fg = "#1F2A30", bg = "#FFFFFF", base_font = font_collection("system-ui", "sans-serif")),
  fillable = FALSE,
  nav_panel(
    "Envelhecimento, equidade e APS",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        selectInput("ind", "Indicador", escolhas, selected = "pct_60"),
        selectInput("macro", "Macrorregião", c("Todas", sort(unique(muni$macro)))),
        selectInput("regiao", "Região de saúde", c("Todas", regioes_ord$regiao_saude_nome)),
        selectInput("muni", "Município em destaque", c("Nenhum", sort(muni$municipio))),
        tags$small(class = "text-muted", "Dica: clique em um município no mapa ou no gráfico para destacá-lo."),
        conditionalPanel(
          sprintf("['%s'].includes(input.ind)", paste(ids_servico, collapse = "','")),
          checkboxInput("ajuste", "Considerar que os municípios registram de formas diferentes (recomendado)", TRUE)
        ),
        actionButton("copiar", "Copiar link desta visão", icon = icon("link"), class = "btn-outline-primary btn-sm"),
        uiOutput("nota_lateral")
      ),
      h4(textOutput("titulo"), class = "mb-1", style = "color:#0E5A7A"),
      uiOutput("subtitulo"),
      uiOutput("alerta"),
      uiOutput("caixas"),
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(6, 6)),
        card(card_header("Valor por município"), full_screen = TRUE, div(id = "mapa", style = "height:440px")),
        card(card_header(textOutput("titulo_comp", inline = TRUE)), full_screen = TRUE, div(id = "funil", style = "height:440px"))
      ),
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
        tags$li("Um recorte só aparece quando há numerador e denominador para ele."),
        tags$li("Valores de região, macrorregião e Paraíba são a soma dos numeradores dividida pela soma dos denominadores."),
        tags$li("Nenhum município é rotulado como bom ou ruim sem meta ou classificação oficial."),
        tags$li("Indicadores do Censo são contagem completa: o painel mostra posição, não margem de erro."),
        tags$li("Nos indicadores da Atenção Primária, o gráfico de funil mostra quais municípios se afastam da Paraíba mais do que o acaso explicaria.")
      ),
      p(tags$small("Código aberto: ", tags$a(href = "https://github.com/matheusspricido/painel-pessoa-idosa-pb", target = "_blank",
                                            "github.com/matheusspricido/painel-pessoa-idosa-pb"),
                   ". Gráficos: Apache ECharts (licença Apache 2.0). Malha municipal: IBGE."))
    )
  )
)

# ---- Servidor ------------------------------------------------------------------
server <- function(input, output, session) {

  regiao_pendente <- reactiveVal(NULL)

  # Parâmetros do link compartilhável
  observeEvent(input$parametros_url, {
    q <- input$parametros_url
    if (!is.null(q$ind) && q$ind %in% names(fichas)) updateSelectInput(session, "ind", selected = q$ind)
    if (!is.null(q$muni) && q$muni %in% muni$municipio) updateSelectInput(session, "muni", selected = q$muni)
    if (!is.null(q$regiao)) regiao_pendente(q$regiao)
    if (!is.null(q$macro) && q$macro %in% muni$macro) updateSelectInput(session, "macro", selected = q$macro)
    else if (!is.null(q$regiao)) updateSelectInput(session, "regiao", selected = q$regiao)
  }, once = TRUE)

  observeEvent(input$macro, {
    regs <- if (input$macro == "Todas") muni else muni[muni$macro == input$macro, ]
    regs <- unique(regs[order(regs$regiao_saude), "regiao_saude_nome"])
    sel <- if (!is.null(regiao_pendente()) && regiao_pendente() %in% regs) regiao_pendente() else "Todas"
    regiao_pendente(NULL)
    updateSelectInput(session, "regiao", choices = c("Todas", regs), selected = sel)
  }, ignoreInit = TRUE)

  observe({
    session$sendCustomMessage("url", list(ind = input$ind, macro = input$macro, regiao = input$regiao, muni = input$muni))
  })
  observeEvent(input$copiar, session$sendCustomMessage("copiar_link", list()))
  observeEvent(input$link_copiado, showNotification("Link copiado.", duration = 3))

  observeEvent(input$clique_municipio, {
    novo <- if (identical(input$muni, input$clique_municipio)) "Nenhum" else input$clique_municipio
    updateSelectInput(session, "muni", selected = novo)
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
  output$subtitulo <- renderUI(tags$p(class = "subtitulo",
    paste0("Competência: ", ficha()$competencia, " · Fonte: ", fonte_curta(input$ind), " · Situação: ", ficha()$situacao)))
  output$titulo_comp <- renderText(if (eh_servico()) "Comparação com a Paraíba (gráfico de funil)" else "Municípios por região de saúde")

  output$alerta <- renderUI({
    d <- dados(); a <- d[d$recorte & d$alerta != "", ]
    if (!nrow(a)) return(NULL)
    div(class = "alerta-qualidade",
        strong("Atenção à qualidade do registro: "),
        paste0(nrow(a), " município(s) com registro abaixo de 1%, provavelmente por falha de envio do procedimento ",
               "(sistema próprio): ", paste(head(a$municipio[order(-a$denominador)], 6), collapse = ", "),
               if (nrow(a) > 6) " e outros." else "."),
        " Os valores desses municípios não indicam ausência de cuidado.")
  })

  output$nota_lateral <- renderUI({
    tagList(
      hr(),
      tags$small(class = "text-muted d-block",
        if (eh_servico()) "Fora dos limites do funil indica diferença maior do que o acaso explicaria, não qualidade do serviço."
        else "Censo é contagem completa: não há margem de erro. A comparação mostra posição, não desempenho."),
      div(class = "mt-2",
          if (ficha()$situacao == "preliminar") tags$span(class = "badge text-bg-warning", "Dado preliminar")
          else tags$span(class = "badge text-bg-success", "Dado definitivo"))
    )
  })

  output$caixas <- renderUI({
    d <- dados(); r <- d[d$recorte, ]
    v_rec <- sum(r$numerador) / sum(r$denominador) * 100
    c1 <- caixa(nome_recorte(), fmt_v(v_rec, u()),
                if (nome_recorte() != "Paraíba") paste("Paraíba:", fmt_v(p0() * 100, u())) else "valor do estado")
    c2 <- caixa("Numerador / denominador", fmt_n(sum(r$numerador)),
                paste("de", fmt_n(sum(r$denominador)), if (input$ind == "aval_multidimensional") "(soma dos municípios)" else ""))
    c3 <- if (eh_servico()) {
      caixa("Municípios muito abaixo da PB", paste(sum(r$classe == "Muito abaixo da PB"), "de", nrow(r)), "fora do limite de 99,8% do funil")
    } else {
      caixa("Faixa entre os municípios", paste(fmt_v(min(r$valor), u()), "a", fmt_v(max(r$valor), u())),
            paste0(r$municipio[which.min(r$valor)], " – ", r$municipio[which.max(r$valor)]))
    }
    c4 <- if (input$ind == "aval_multidimensional") {
      m <- muni[muni$cod7 %in% r$cod7, ]
      caixa("Homens por 100 mulheres avaliadas", formatC(sum(m$aval_homens) / sum(m$aval_mulheres) * 100, format = "f", digits = 1, decimal.mark = ","),
            paste0("na população 60+: ", formatC(sum(m$p60_homens) / sum(m$p60_mulheres) * 100, format = "f", digits = 1, decimal.mark = ",")))
    } else caixa("Mediana dos municípios", fmt_v(median(r$valor), u()), paste(nrow(r), "municípios no recorte"))
    div(class = "caixas", c1, c2, c3, c4)
  })

  observe({
    d <- dados(); dest <- input$muni
    q <- quantile(d$valor, c(0.02, 0.98))
    pacote <- list(id = "mapa", unidade = u(), fonte = fonte_curta(input$ind),
      min = floor(q[[1]]), max = ceiling(q[[2]]),
      dados = lapply(seq_len(nrow(d)), function(i) list(
        name = d$cod7[i], value = round(d$valor[i], 1), nome = d$municipio[i], reg = d$regiao_saude_nome[i],
        num = fmt_n(d$numerador[i]), den = fmt_n(d$denominador[i]), alerta = d$alerta[i],
        recorte = d$recorte[i], destaque = dest != "Nenhum" && d$municipio[i] == dest)))
    if (!isTRUE(session$userData$malha)) { pacote$malha <- malha; session$userData$malha <- TRUE }
    session$sendCustomMessage("mapa", pacote)
  })

  observe({
    d <- dados(); dest <- input$muni; pp <- p0()
    if (eh_servico()) {
      ph <- phi()
      cls <- names(cores_classe)
      classes <- lapply(cls, function(cl) {
        s <- d[d$classe == cl, ]
        list(nome = cl, cor = cores_classe[[cl]], pontos = lapply(seq_len(nrow(s)), function(i) list(
          x = s$denominador[i], y = round(s$valor[i], 1), nome = s$municipio[i],
          recorte = s$recorte[i], destaque = dest != "Nenhum" && s$municipio[i] == dest)))
      })
      ns <- unique(round(exp(seq(log(max(1, min(d$denominador) * 0.8)), log(max(d$denominador) * 1.05), length.out = 120))))
      lim <- function(z, s) {
        y <- pmax(0, pmin(100, (pp + s * z * sqrt(ph * pp * (1 - pp) / ns)) * 100))
        lapply(seq_along(ns), function(i) c(ns[i], round(y[i], 2)))
      }
      session$sendCustomMessage("funil", list(
        id = "funil", p0 = round(pp * 100, 1), classes = classes, unidade = u(),
        xmin = max(1, 10^floor(log10(min(d$denominador)))), xmax = 10^ceiling(log10(max(d$denominador))),
        xnome = paste(rotulo_x(input$ind), "(escala log)"), xnome_curto = rotulo_x(input$ind),
        lim95sup = lim(1.96, 1), lim95inf = lim(1.96, -1), lim998sup = lim(3.09, 1), lim998inf = lim(3.09, -1),
        nota = if (ph > 1) "Limites alargados: os municípios registram de formas muito diferentes" else "Limites do acaso"))
    } else {
      d$ri <- match(d$regiao_saude, regioes_ord$regiao_saude) - 1
      d <- d[order(d$ri, d$valor), ]
      d$j <- ave(seq_len(nrow(d)), d$ri, FUN = function(k) if (length(k) == 1) 0 else (seq_along(k) - 1) / (length(k) - 1) * 0.6 - 0.3)
      vr <- sapply(seq_len(nrow(regioes_ord)) - 1, function(i) { s <- d[d$ri == i, ]; sum(s$numerador) / sum(s$denominador) * if (u() == "%") 100 else 100 })
      session$sendCustomMessage("regioes", list(
        id = "funil", p0 = round(pp * 100, 1), unidade = u(),
        regioes = regioes_ord$regiao_saude_nome, rotulos = paste0(regioes_ord$regiao_saude, "ª"),
        valor_regiao = round(vr, 1),
        ynome = if (u() == "%") "%" else u(),
        ymax = if (u() == "%") min(100, ceiling(max(d$valor) / 10) * 10) else ceiling(max(d$valor) / 50) * 50,
        pontos = lapply(seq_len(nrow(d)), function(i) list(
          i = d$ri[i], j = round(d$j[i], 3), y = round(d$valor[i], 1), nome = d$municipio[i],
          recorte = d$recorte[i], destaque = dest != "Nenhum" && d$municipio[i] == dest))))
    }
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
    if (input$ind == "aval_multidimensional") {
      out[["Janela anterior (%)"]] <- round(m$aval_janela_anterior / d$denominador * 100, 1)
      out$Mulheres <- m$aval_mulheres; out$Homens <- m$aval_homens
      out[["Homens por 100 mulheres"]] <- round(ifelse(m$aval_mulheres > 0, m$aval_homens / m$aval_mulheres * 100, NA), 1)
      out$Alerta <- ifelse(d$alerta != "", "⚠ provável falha de envio", "")
    }
    if (input$ind == "c6_otimo_bom") {
      out$`Ótimo` <- m$c6_otimo; out$Bom <- m$c6_bom; out$Suficiente <- m$c6_suficiente; out$Regular <- m$c6_regular
    }
    if (eh_servico()) out$`Comparação com a PB` <- d$classe
    out
  })

  output$tabela <- renderReactable({
    df <- tabela_df()
    num <- colFormat(separators = TRUE, locales = "pt-BR")
    dec <- colFormat(digits = 1, locales = "pt-BR")
    cols <- list()
    for (nm in names(df)) {
      if (is.numeric(df[[nm]])) cols[[nm]] <- colDef(format = if (all(df[[nm]] == round(df[[nm]]), na.rm = TRUE) && !grepl("%|Valor|100", nm)) num else dec)
    }
    if ("Comparação com a PB" %in% names(df))
      cols$`Comparação com a PB` <- colDef(minWidth = 150, style = function(v) list(color = cores_classe[[v]], fontWeight = 600))
    if ("Alerta" %in% names(df)) cols$Alerta <- colDef(minWidth = 170, style = list(color = "#B5562A"))
    reactable(df, searchable = TRUE, defaultPageSize = 10, compact = TRUE, striped = TRUE, columns = cols,
              rowStyle = function(i) if (input$muni != "Nenhum" && df$`Município`[i] == input$muni) list(background = "#FDF1DE", fontWeight = 600),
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

  output$rodape <- renderUI(div(class = "rodape",
    paste0("Versão ", versao$versao, " · dados processados em ", versao$gerado_em,
           " · competência deste indicador: ", ficha()$competencia, ". "),
    "Paraíba Amiga da Pessoa Idosa · idealização e desenvolvimento: Matheus Spricido · produto técnico em desenvolvimento no PROFSAÚDE · validação técnica SES-PB. ",
    tags$a(href = "https://github.com/matheusspricido/painel-pessoa-idosa-pb", target = "_blank", "Código e dados abertos")))
}

shinyApp(ui, server)
