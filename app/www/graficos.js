// Caixinha de informação: desenhada fora do gráfico (não é cortada pelo cartão) e sempre do lado com mais espaço
const TT = {
  appendToBody: true,
  position: function (pt, params, dom, rect, size) {
    const el = size.viewSize, c = size.contentSize, m = 14;
    let x = pt[0] < el[0] / 2 ? pt[0] + m : pt[0] - c[0] - m;
    let y = pt[1] - c[1] / 2;
    y = Math.max(-c[1] / 2, Math.min(y, el[1] - c[1] / 2));
    return [x, y];
  }
};
// Parâmetros do link capturados ao carregar a página, antes de qualquer reescrita do endereço
const PARAM_INICIAIS = (function () {
  const q = { lido: '1' };
  try { const w = (window.top && window.top.location) ? window.top : window;
        new URLSearchParams(w.location.search).forEach((v, k) => q[k] = v); } catch (e) {}
  return q;
})();
// Gráficos do painel com Apache ECharts (licença Apache 2.0)
(function () {
  const graficos = {};
  function grafico(id) {
    const el = document.getElementById(id);
    if (!el) return null;
    if (!graficos[id] || graficos[id].getDom() !== el) {
      graficos[id] = echarts.init(el, null, { renderer: 'canvas' });
      // clique em município (mapa ou gráfico) seleciona o município
      graficos[id].on('click', p => {
        const nome = p.data && p.data.nome;
        if (nome) Shiny.setInputValue('clique_municipio', nome, { priority: 'event' });
      });
    }
    return graficos[id];
  }
  const redimensiona = () => Object.values(graficos).forEach(g => g.resize());
  window.addEventListener('resize', redimensiona);
  // gráficos criados em aba escondida têm tamanho zero: redimensiona ao trocar de aba
  $(document).on('shown.bs.tab', () => setTimeout(redimensiona, 50));
  $(document).one('shiny:idle', () => setTimeout(tiraSplash, 300));
  const fmt = (v, u) => v.toLocaleString('pt-BR', { minimumFractionDigits: 1, maximumFractionDigits: 1 }) + (u === '%' ? '%' : '');
  const fmtN = v => v.toLocaleString('pt-BR');
  let mapaRegistrado = false;

  // Janela de nível mais alto (o Shinylive roda o app dentro de um iframe do mesmo site)
  function topo() { try { return window.top.document ? window.top : window; } catch (e) { return window; } }

  function tiraSplash() {
    try { const s = topo().document.getElementById('splash'); if (s) s.remove(); } catch (e) {}
  }

  // Link compartilhável: lê ?ind=&macro=&regiao=&muni= e mantém a barra de endereço atualizada
  $(document).on('shiny:connected', function () {
    Shiny.setInputValue('parametros_url', PARAM_INICIAIS);
  });
  Shiny.addCustomMessageHandler('url', function (m) {
    try {
      const w = topo(); const p = new URLSearchParams();
      Object.keys(m).forEach(k => { if (m[k] && m[k] !== 'Todas' && m[k] !== 'Nenhum') p.set(k, m[k]); });
      const s = p.toString();
      w.history.replaceState(null, '', w.location.pathname + (s ? '?' + s : ''));
    } catch (e) {}
  });
  Shiny.addCustomMessageHandler('copiar_link', function (m) {
    let url = window.location.href;
    try { url = topo().location.href; } catch (e) {}
    const ok = () => Shiny.setInputValue('link_copiado', Date.now(), { priority: 'event' });
    if (navigator.clipboard) navigator.clipboard.writeText(url).then(ok, () => window.prompt('Copie o link:', url));
  });

  Shiny.addCustomMessageHandler('mapa', function (m) {
    if (m.malha && !mapaRegistrado) { echarts.registerMap('PB', m.malha); mapaRegistrado = true; }
    const g = grafico(m.id); if (!g) return;
    g.setOption({
      tooltip: { ...TT, trigger: 'item', formatter: p => p.data ?
        `<b>${p.data.nome}</b><br>${p.data.reg}<br>${(p.data.value === null || p.data.value === undefined) ? 'não se aplica' : fmt(p.data.value, m.unidade)} (${p.data.num} de ${p.data.den})` +
        (p.data.alerta ? `<br><span style="color:#B5562A">⚠ ${p.data.alerta}</span>` : '') +
        '<br><small>Clique para selecionar</small>' : '' },
      visualMap: { min: m.min, max: m.max, orient: 'horizontal', left: 'center', bottom: 4, itemWidth: 12, itemHeight: 160,
        calculable: false, text: [fmt(m.max, m.unidade) + ' ou mais', fmt(m.min, m.unidade) + ' ou menos'],
        inRange: { color: ['#EEF4F6', '#B9D3DD', '#6FA3B8', '#2F7895', '#0E5A7A'] }, textStyle: { fontSize: 11 } },
      series: [{ type: 'map', map: 'PB', nameProperty: 'codarea', roam: true, selectedMode: false,
        layoutCenter: ['50%', '44%'], layoutSize: '95%',
        emphasis: { label: { show: false }, itemStyle: { areaColor: '#F2A541' } },
        itemStyle: { borderColor: '#fff', borderWidth: 0.4 },
        data: m.dados.map(d => Object.assign({}, d, {
          itemStyle: { areaColor: (d.value === null || d.value === undefined) ? '#D9D9D9' : undefined,
                       opacity: d.recorte ? 1 : 0.25, borderColor: d.destaque ? '#1F2A30' : (d.qual ? '#B5562A' : '#fff'),
                       borderWidth: d.destaque ? 2.5 : (d.qual ? 1.2 : 0.4) }
        })) }],
      graphic: [{ type: 'text', right: 6, top: 4, style: { text: 'Fonte: ' + m.fonte, fontSize: 10, fill: '#888' } }]
    }, true);
    tiraSplash();
  });

  // Indicadores de serviço: gráfico de funil
  Shiny.addCustomMessageHandler('funil', function (m) {
    const g = grafico(m.id); if (!g) return;
    const linha = (dados, nome, cor, tipo) => ({ type: 'line', name: nome, data: dados, showSymbol: false, silent: true,
      lineStyle: { color: cor, width: 1, type: tipo }, tooltip: { show: false } });
    const pontos = m.classes.map(c => ({ type: 'scatter', name: c.nome, itemStyle: { color: c.cor },
      data: c.pontos.map(p => ({ value: [p.x, p.y], nome: p.nome, n: p.n, classe: c.nome,
        symbolSize: p.destaque ? 16 : 8,
        itemStyle: { opacity: p.recorte ? 0.9 : 0.15, borderColor: '#1F2A30', borderWidth: p.destaque ? 2 : 0 } })) }));
    g.setOption({
      tooltip: { ...TT, trigger: 'item', formatter: p => `<b>${p.data.nome}</b><br>${fmt(p.data.value[1], m.unidade)} ${m.unidade === '%' ? '' : m.unidade}<br>` +
        (m.rot_n ? `${fmtN(p.data.n)} ${m.rot_n}` : `${m.xnome_curto}: ${fmtN(p.data.value[0])}`) + `<br><span style="color:#55626A">${p.data.classe}</span>` },
      legend: { bottom: 0, itemWidth: 10, textStyle: { fontSize: 11 }, data: m.classes.map(c => c.nome) },
      grid: { left: 55, right: 40, top: 28, bottom: 80 },
      xAxis: { type: 'log', min: m.xmin, max: m.xmax, name: m.xnome, nameLocation: 'middle', nameGap: 28,
        axisLabel: { formatter: v => fmtN(v) } },
      yAxis: m.unidade === '%' ? { type: 'value', min: 0, max: 100, name: '%', nameLocation: 'middle', nameGap: 38 }
             : { type: 'value', min: 0, name: m.unidade, nameLocation: 'middle', nameGap: 42 },
      series: [
        linha(m.lim95sup, '95%', '#6FA3B8', 'dashed'), linha(m.lim95inf, '95% inf', '#E0A458', 'dashed'),
        linha(m.lim998sup, '99,8%', '#0E5A7A', 'solid'), linha(m.lim998inf, '99,8% inf', '#B5562A', 'solid'),
        { type: 'line', data: [], markLine: { silent: true, symbol: 'none', lineStyle: { color: '#1F2A30', width: 1.5, type: 'solid' },
          label: { formatter: 'Paraíba: ' + fmt(m.p0, m.unidade), position: 'insideStartTop' }, data: [{ yAxis: m.p0 }] } }
      ].concat(pontos),
      graphic: [{ type: 'text', right: 10, top: 0, style: { text: m.nota, fontSize: 10, fill: '#888' } }]
    }, true);
  });

  // Indicadores do Censo: municípios agrupados por região de saúde, com o valor da região e da Paraíba
  Shiny.addCustomMessageHandler('regioes', function (m) {
    const g = grafico(m.id); if (!g) return;
    const pontos = m.pontos.map(p => ({ value: [p.i + p.j, p.y], nome: p.nome, reg: m.regioes[p.i],
      symbolSize: p.destaque ? 16 : 7,
      itemStyle: { color: '#2F7895', opacity: p.recorte ? 0.85 : 0.15, borderColor: '#1F2A30', borderWidth: p.destaque ? 2 : 0 } }));
    const regs = m.valor_regiao.map((v, i) => ({ value: [i, v], nome_reg: m.regioes[i] }));
    g.setOption({
      tooltip: { ...TT, trigger: 'item', formatter: p => p.data.nome ?
        `<b>${p.data.nome}</b><br>${p.data.reg}<br>${fmt(p.data.value[1], m.unidade)}<br><small>Clique para selecionar</small>` :
        `<b>${p.data.nome_reg}</b><br>valor da região: ${fmt(p.data.value[1], m.unidade)}` },
      grid: { left: 50, right: 16, top: 28, bottom: 70 },
      xAxis: { type: 'value', min: -1, max: m.regioes.length, interval: 1,
        axisLabel: { formatter: v => (m.rotulos[Math.round(v)] && Math.abs(v - Math.round(v)) < 0.01) ? m.rotulos[Math.round(v)] : '', fontSize: 10, rotate: 0, hideOverlap: false },
        splitLine: { show: false }, name: 'Região de saúde', nameLocation: 'middle', nameGap: 30 },
      yAxis: { type: 'value', min: 0, max: m.ymax, name: m.ynome, nameLocation: 'middle', nameGap: 36 },
      legend: { bottom: 0, itemWidth: 12, textStyle: { fontSize: 11 }, data: ['Municípios', 'Valor da região'] },
      series: [
        { type: 'scatter', name: 'Municípios', data: pontos, itemStyle: { color: '#2F7895' } },
        { type: 'scatter', name: 'Valor da região', data: regs, symbol: 'rect', symbolSize: [22, 4], itemStyle: { color: '#C8553D' }, z: 5 },
        { type: 'line', data: [], markLine: { silent: true, symbol: 'none', lineStyle: { color: '#1F2A30', width: 1.5 },
          label: { formatter: 'Paraíba: ' + fmt(m.p0, m.unidade), position: 'insideEndTop' }, data: [{ yAxis: m.p0 }] } }
      ]
    }, true);
  });
})();

// Evolução no tempo: linha (série mensal) ou barras empilhadas (distribuição por período)
function desenhaEvolucao(m, tentativa) {
  const el = document.getElementById(m.id);
  // o cartão é criado pelo servidor e pode chegar depois da mensagem: tenta de novo por até 5 s
  if (!el || el.clientWidth === 0) { if ((tentativa || 0) < 25) setTimeout(() => desenhaEvolucao(m, (tentativa || 0) + 1), 200); return; }
  let g = echarts.getInstanceByDom(el) || echarts.init(el);
  const fmtN = v => (v == null ? '' : v.toLocaleString('pt-BR', m.decimais ? { minimumFractionDigits: m.decimais, maximumFractionDigits: m.decimais } : {}));
  const ult = m.x[m.x.length - 1];
  const series = m.series.map((s, k) => m.tipo === 'linha'
    ? { type: 'line', name: s.nome, data: s.dados, smooth: false, symbolSize: 4,
        lineStyle: { width: k === 0 ? 2.5 : 1.5, type: k === 0 ? 'solid' : 'dashed' },
        itemStyle: { color: k === 0 ? '#0E5A7A' : '#C8553D' },
        markLine: (k === 0 && m.marca) ? { silent: true, symbol: 'none', lineStyle: { color: '#F2A541', width: 2 },
          label: { formatter: m.marca.texto, position: 'insideEndTop', color: '#55626A' }, data: [{ xAxis: m.marca.x }] } : undefined,
        markArea: (k === 0 && m.preliminar) ? { silent: true, itemStyle: { color: 'rgba(242,165,65,0.12)' },
          label: { formatter: 'preliminar', color: '#8A6A2E', fontSize: 10, position: 'insideTop' },
          data: [[{ xAxis: m.preliminar }, { xAxis: ult }]] } : undefined }
    : { type: 'bar', name: s.nome, stack: 'total', data: s.dados, itemStyle: { color: s.cor }, barMaxWidth: 46,
        label: { show: true, formatter: p => p.value >= 6 ? p.value.toLocaleString('pt-BR') + '%' : '', color: '#fff', fontSize: 10 } });
  g.setOption({
    tooltip: { ...TT, trigger: 'axis', valueFormatter: v => m.tipo === 'linha' ? fmtN(v) : (v == null ? '' : v.toLocaleString('pt-BR') + '%') },
    legend: { bottom: 0, textStyle: { fontSize: 11 } },
    grid: { left: 60, right: 20, top: 24, bottom: 60 },
    xAxis: { type: 'category', data: m.x, axisLabel: { fontSize: 10, interval: (m.tipo === 'linha' && m.x.length > 20) ? 2 : 0 } },
    yAxis: { type: 'value', name: m.ynome, max: m.tipo === 'linha' ? null : 100, axisLabel: { formatter: v => v.toLocaleString('pt-BR') } },
    series: series
  }, true);
  setTimeout(() => g.resize(), 50);
}
Shiny.addCustomMessageHandler('evolucao', function (m) { desenhaEvolucao(m, 0); });

// Projeção do IBGE: % de idosos e índice de envelhecimento, Paraíba × Nordeste × Brasil
let PROJ = null;
function desenhaProjecao(tentativa) {
  const m = PROJ; if (!m) return;
  const e1 = document.getElementById('proj_pct'), e2 = document.getElementById('proj_ie');
  if (!e1 || !e2 || e1.clientWidth === 0) {           // aba escondida: desenha quando ela aparecer
    if ((tentativa || 0) < 25) setTimeout(() => desenhaProjecao((tentativa || 0) + 1), 200); return;
  }
  const anos = m.anos.map(String), iH = m.anos.indexOf(m.hoje), iV = m.anos.indexOf(m.virada), iV18 = m.anos.indexOf(m.virada18);
  const f1 = v => v == null ? '' : v.toLocaleString('pt-BR', { maximumFractionDigits: 1 });
  const base = (nomeY, fmtY) => ({
    tooltip: { ...TT, trigger: 'axis', valueFormatter: v => f1(v) + fmtY },
    legend: { bottom: 0, textStyle: { fontSize: 11 } },
    grid: { left: 52, right: 24, top: 28, bottom: e1.clientWidth < 500 ? 84 : 58 },
    xAxis: { type: 'category', data: anos, boundaryGap: false, axisLabel: { interval: 9, fontSize: 11 } },
    yAxis: { type: 'value', name: nomeY, nameTextStyle: { align: 'left' }, axisLabel: { formatter: v => v.toLocaleString('pt-BR') + fmtY } }
  });
  const linha = (nome, dados, cor, larg, tipo, extra) => Object.assign(
    { type: 'line', name: nome, data: dados, showSymbol: false, lineStyle: { width: larg, type: tipo || 'solid', color: cor }, itemStyle: { color: cor } },
    extra || {});
  const hoje = { silent: true, symbol: 'none', lineStyle: { color: '#F2A541', width: 2 },
                 label: { formatter: 'hoje (' + m.hoje + ')', position: 'insideEndTop', color: '#55626A' }, data: [{ xAxis: iH }] };
  const g1 = echarts.getInstanceByDom(e1) || echarts.init(e1);
  g1.setOption(Object.assign(base('%', '%'), { series: [
    linha('Paraíba', m.pct.pb, '#0E5A7A', 3, 'solid', { markLine: hoje, areaStyle: { color: 'rgba(14,90,122,0.08)' } }),
    linha('Nordeste', m.pct.ne, '#C8553D', 1.5, 'dashed'),
    linha('Brasil', m.pct.br, '#7A868C', 1.5, 'dotted')
  ] }), true);
  const g2 = echarts.getInstanceByDom(e2) || echarts.init(e2);
  g2.setOption(Object.assign(base('índice', ''), { series: [
    linha('Paraíba', m.ie.pb, '#0E5A7A', 3, 'solid', {
      markLine: { silent: true, symbol: 'none', data: [
        { yAxis: 100, lineStyle: { color: '#1F2A30', width: 1.5 }, label: { formatter: 'acima de 100: mais idosos que crianças', position: 'insideStartTop', color: '#1F2A30', fontSize: 11 } },
        { xAxis: iH, lineStyle: { color: '#F2A541', width: 2 }, label: { formatter: 'hoje', position: 'insideEndTop', color: '#55626A' } }] },
      markPoint: { symbol: 'circle', symbolSize: 12, itemStyle: { color: '#F2A541', borderColor: '#0E5A7A', borderWidth: 2 },
        label: { show: true, position: 'top', distance: 42, formatter: 'Virada: ' + m.virada, color: '#0E5A7A', fontWeight: 'bold', fontSize: 14,
          backgroundColor: '#fff', padding: [2, 6], borderRadius: 4, borderColor: '#F2A541', borderWidth: 1 },
        data: [{ coord: [iV, m.ie.pb[iV]] }] } }),
    linha('Nordeste', m.ie.ne, '#C8553D', 1.5, 'dashed'),
    linha('Brasil', m.ie.br, '#7A868C', 1.5, 'dotted'),
    linha('Paraíba (projeção anterior, 2018)', m.ie.pb18, '#9DBFCE', 1.5, 'dashed', {
      markPoint: { symbol: 'circle', symbolSize: 7, itemStyle: { color: '#9DBFCE' },
        label: { show: true, position: 'right', offset: [2, 12], formatter: String(m.virada18) + ' na projeção de 2018', color: '#55626A', fontSize: 10 },
        data: [{ coord: [iV18, m.ie.pb18[iV18]] }] } })
  ] }), true);
  setTimeout(() => { g1.resize(); g2.resize(); }, 50);
}
Shiny.addCustomMessageHandler('projecao', function (m) { PROJ = m; desenhaProjecao(0); });
$(document).on('shown.bs.tab', () => setTimeout(() => desenhaProjecao(0), 80));
window.addEventListener('resize', () => ['proj_pct', 'proj_ie'].forEach(id => {
  const el = document.getElementById(id); const g = el && echarts.getInstanceByDom(el); if (g) g.resize(); }));
