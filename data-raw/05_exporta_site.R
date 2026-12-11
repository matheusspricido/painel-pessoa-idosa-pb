# Gera o site estático (Shinylive) com título, descrição, ícone e tela de carregamento
cabeca <- '
<meta name="description" content="Paraíba Amiga da Pessoa Idosa, por Matheus Spricido: painel público de indicadores sobre a população idosa e o cuidado na Atenção Primária nos 223 municípios da Paraíba.">
<meta property="og:title" content="Paraíba Amiga da Pessoa Idosa – Painel de indicadores">
<meta property="og:description" content="Indicadores da população idosa e do cuidado na APS por município, região de saúde e macrorregião da Paraíba.">
<meta name="author" content="Matheus Spricido">
<link rel="icon" type="image/svg+xml" href="./marca.svg">
<style>
  #splash{position:fixed;inset:0;z-index:9999;background:#FBFAF7;display:flex;flex-direction:column;
    align-items:center;justify-content:center;font-family:system-ui,sans-serif;color:#1F2A30;text-align:center;padding:24px}
  #splash img{width:88px;height:88px}
  #splash h1{font-size:1.5rem;margin:16px 0 4px;color:#0E5A7A}
  #splash p{margin:4px 0;color:#55626A;max-width:420px}
  #splash .barra{width:220px;height:6px;border-radius:3px;background:#E7E2D6;overflow:hidden;margin-top:18px}
  #splash .barra span{display:block;width:40%;height:100%;background:#F2A541;animation:corre 1.4s ease-in-out infinite}
  #splash .autoria{margin-top:28px;font-size:.85rem;color:#55626A;border-top:2px solid #F2A541;padding-top:10px}
  #splash .autoria strong{color:#0E5A7A;font-size:1rem}
  @keyframes corre{0%{transform:translateX(-100%)}100%{transform:translateX(260%)}}
  #splash{overflow-y:auto}
  #splash .nums{display:grid;grid-template-columns:repeat(auto-fit,minmax(150px,1fr));gap:10px;max-width:760px;width:100%;margin:18px 0 4px;text-align:left}
  #splash .nums div{background:#fff;border:1px solid #E7E2D6;border-radius:10px;padding:10px 12px}
  #splash .nums b{display:block;font-size:1.35rem;color:#0E5A7A;line-height:1.15}
  #splash .nums span{display:block;font-size:.8rem;color:#1F2A30}
  #splash .nums em{display:block;font-style:normal;font-size:.7rem;color:#55626A;margin-top:2px}
  #splash .nums-tit{font-size:.85rem;color:#55626A;margin-top:14px}
  @media (max-height:700px),(max-width:420px){#splash{justify-content:flex-start}#splash img{width:56px;height:56px}#splash h1{font-size:1.2rem}}
</style>'

# Números principais da Paraíba, gravados na própria página: aparecem enquanto o painel carrega
br <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
uf <- function(id) { x <- read.csv(file.path("app/dados/ind", paste0(id, ".csv")), encoding = "UTF-8")
  x <- x[x$periodo == x$periodo[1] & x$nivel == "uf" & x$recorte_tipo == "total", ]; stopifnot(nrow(x) == 1); x }
pr <- read.csv("app/dados/projecao.csv", encoding = "UTF-8"); p30 <- pr[pr$local == "Paraíba" & pr$ano == 2030, ]
a <- uf("pct_60"); b <- uf("aval_multidimensional"); c <- uf("intern_60"); d <- uf("interna_na_regiao_60"); e <- uf("acolhimento_suas_60")
nums <- list(
  c(paste0(br(a$valor), "%"), "da população tem 60 anos ou mais", paste0(br(a$numerador, 0), " pessoas · Censo 2022")),
  c(paste0(br(p30$pct_60), "%"), "terá 60 anos ou mais em 2030", paste0(br(p30$pop_60, 0), " pessoas · IBGE, Projeções, Revisão 2024")),
  c(paste0(br(b$valor), "%"), "dos idosos com avaliação multidimensional na APS", paste0(br(b$numerador, 0), " de ", br(b$denominador, 0), " · ", b$periodo, " · SIAPS (preliminar)")),
  c(br(c$valor), "internações SUS por 1.000 idosos por ano", paste0(c$periodo, " · SIH-SUS, ajustada por idade")),
  c(paste0(br(d$valor), "%"), "das internações de idosos na própria região de saúde", paste0(br(d$numerador, 0), " de ", br(d$denominador, 0), " · SIH-SUS 2023–2025")),
  c(paste0(br(e$valor), "%"), "dos idosos em município com acolhimento do SUAS para idosos", "Censo SUAS 2023"))
html_nums <- paste0('<p class="nums-tit">Paraíba em números, enquanto o painel carrega:</p><div class="nums">',
  paste(vapply(nums, function(n) sprintf("<div><b>%s</b><span>%s</span><em>%s</em></div>", n[1], n[2], n[3]), ""), collapse = ""), "</div>")

corpo <- '
<div id="splash" role="status" aria-live="polite">
  <img src="./marca.svg" alt="">
  <h1>Paraíba Amiga da Pessoa Idosa</h1>
  <p>Painel de indicadores da população idosa e do cuidado na Atenção Primária</p>
  <div class="barra"><span></span></div>
  <p><small>Carregando. Na primeira visita pode levar até 30 segundos; nas próximas, abre mais rápido.</small></p>
  NUMEROS_PB
  <p class="autoria">Idealização, levantamento de dados e desenvolvimento<br><strong>Matheus Spricido</strong></p>
</div>'

corpo <- sub("NUMEROS_PB", html_nums, corpo, fixed = TRUE)
unlink("site", recursive = TRUE)
shinylive::export("app", "site", template_params = list(
  title = "Paraíba Amiga da Pessoa Idosa – Painel de indicadores",
  include_in_head = cabeca,
  include_before_body = corpo
))
file.copy("app/www/marca.svg", "site/marca.svg", overwrite = TRUE)
html <- readLines("site/index.html", encoding = "UTF-8")
html <- sub('<html lang="en">', '<html lang="pt-BR">', html, fixed = TRUE)
writeLines(html, "site/index.html", useBytes = TRUE)
stopifnot(any(grepl("splash", html)), any(grepl("Paraíba Amiga", html)))
cat("Site gerado em site/\n")
