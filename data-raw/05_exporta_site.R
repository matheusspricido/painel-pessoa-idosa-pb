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
</style>'

corpo <- '
<div id="splash" role="status" aria-live="polite">
  <img src="./marca.svg" alt="">
  <h1>Paraíba Amiga da Pessoa Idosa</h1>
  <p>Painel de indicadores da população idosa e do cuidado na Atenção Primária</p>
  <div class="barra"><span></span></div>
  <p><small>Carregando. Na primeira visita pode levar até 30 segundos; nas próximas, abre mais rápido.</small></p>
  <p class="autoria">Idealização, levantamento de dados e desenvolvimento<br><strong>Matheus Spricido</strong></p>
</div>'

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
