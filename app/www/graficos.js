const ULTIMO = {};   // última mensagem de cada gráfico desenhado por mensagem do servidor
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
  // Como citar: copia o texto do bloco
  $(document).on('click', '.cit-copiar', function () {
    const b = this, el = document.getElementById(b.getAttribute('data-alvo')); if (!el) return;
    const txt = el.innerText.trim();
    const feito = () => { const o = b.innerHTML; b.textContent = 'Copiado'; setTimeout(() => { b.innerHTML = o; }, 1500); };
    if (navigator.clipboard) navigator.clipboard.writeText(txt).then(feito, () => window.prompt('Copie o texto:', txt));
    else window.prompt('Copie o texto:', txt);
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
    const estreito = g.getWidth() < 480;   // celular: legenda em mais linhas, eixo com nome curto
    const linha = (dados, nome, cor, tipo) => ({ type: 'line', name: nome, data: dados, showSymbol: false, silent: true,
      lineStyle: { color: cor, width: 1, type: tipo }, tooltip: { show: false } });
    const pontos = m.classes.map(c => ({ type: 'scatter', name: c.nome, itemStyle: { color: c.cor },
      data: c.pontos.map(p => ({ value: [p.x, p.y], nome: p.nome, n: p.n, classe: c.nome,
        symbolSize: p.destaque ? 16 : 8,
        itemStyle: { opacity: p.recorte ? 0.9 : 0.15, borderColor: '#1F2A30', borderWidth: p.destaque ? 2 : 0 } })) }));
    g.setOption({
      tooltip: { ...TT, trigger: 'item', formatter: p => `<b>${p.data.nome}</b><br>${fmt(p.data.value[1], m.unidade)} ${m.unidade === '%' ? '' : m.unidade}<br>` +
        (m.rot_n ? `${fmtN(p.data.n)} ${m.rot_n}` : `${m.xnome_curto}: ${fmtN(p.data.value[0])}`) + `<br><span style="color:#55626A">${p.data.classe}</span>` },
      legend: { bottom: 0, itemWidth: 10, itemGap: 6, textStyle: { fontSize: estreito ? 10 : 11 }, data: m.classes.map(c => c.nome) },
      grid: { left: estreito ? 42 : 55, right: estreito ? 14 : 40, top: 28, bottom: estreito ? 118 : 80 },
      xAxis: { type: 'log', min: m.xmin, max: m.xmax, name: estreito ? 'Pessoas (escala log)' : m.xnome, nameLocation: 'middle', nameGap: 28,
        axisLabel: { formatter: v => fmtN(v) } },
      yAxis: m.unidade === '%' ? { type: 'value', min: 0, max: 100, name: '%', nameLocation: 'middle', nameGap: 38 }
             : { type: 'value', min: 0, name: m.unidade, nameLocation: 'middle', nameGap: 42 },
      series: [
        linha(m.lim95sup, '95%', '#6FA3B8', 'dashed'), linha(m.lim95inf, '95% inf', '#E0A458', 'dashed'),
        linha(m.lim998sup, '99,8%', '#0E5A7A', 'solid'), linha(m.lim998inf, '99,8% inf', '#B5562A', 'solid'),
        { type: 'line', data: [], markLine: { silent: true, symbol: 'none', lineStyle: { color: '#1F2A30', width: 1.5, type: 'solid' },
          label: { formatter: 'Paraíba: ' + fmt(m.p0, m.unidade), position: 'insideStartTop' }, data: [{ yAxis: m.p0 }] } }
      ].concat(m.meta == null ? [] : [{ type: 'line', data: [], markLine: { silent: true, symbol: 'none',
          lineStyle: { color: '#2E7D5B', width: 2.5, type: 'solid' },
          label: { formatter: 'Meta oficial: ' + fmt(m.meta, m.unidade), position: 'insideEndTop', color: '#2E7D5B', fontWeight: 700,
                   backgroundColor: 'rgba(255,255,255,0.85)', padding: [1, 3] }, data: [{ yAxis: m.meta }] } }])
      .concat(m.abc == null ? [] : [{ type: 'line', data: [], markLine: { silent: true, symbol: 'none',
          lineStyle: { color: '#2E7D5B', width: 1.5, type: [6, 4] },
          label: { formatter: 'Alcançável na PB: ' + fmt(m.abc, m.unidade), position: 'insideEndBottom', color: '#2E7D5B', backgroundColor: 'rgba(255,255,255,0.85)', padding: [1, 3] }, data: [{ yAxis: m.abc }] } }])
      .concat(pontos),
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
        lineStyle: { width: s.largura || (k === 0 ? 2.5 : 1.5), type: s.tracejado || (k === 0 ? 'solid' : 'dashed') },
        itemStyle: { color: s.cor || (k === 0 ? '#0E5A7A' : '#C8553D') },
        markLine: (k === 0 && m.marca) ? { silent: true, symbol: 'none', lineStyle: { color: '#F2A541', width: 2 },
          label: { formatter: m.marca.texto, position: 'insideEndTop', color: '#55626A' }, data: [{ xAxis: m.marca.x }] } : undefined,
        markArea: (k === 0 && m.preliminar) ? { silent: true, itemStyle: { color: 'rgba(242,165,65,0.12)' },
          label: { formatter: m.rotulo_pre || 'preliminar', color: '#8A6A2E', fontSize: 10, position: 'insideTop' },
          data: [[{ xAxis: m.preliminar }, { xAxis: ult }]] } : undefined }
    : { type: 'bar', name: s.nome, stack: 'total', data: s.dados, itemStyle: { color: s.cor }, barMaxWidth: 46,
        label: { show: true, formatter: p => p.value >= 6 ? p.value.toLocaleString('pt-BR') + '%' : '', color: '#fff', fontSize: 10 } });
  g.setOption({
    tooltip: { ...TT, trigger: 'axis', valueFormatter: v => m.tipo === 'linha' ? fmtN(v) : (v == null ? '' : v.toLocaleString('pt-BR') + '%') },
    legend: { bottom: 0, textStyle: { fontSize: 11 } },
    grid: { left: 60, right: 20, top: 24, bottom: 60 },
    xAxis: { type: 'category', data: m.x, axisLabel: { fontSize: 10, interval: (m.tipo === 'linha' && m.x.length > 20) ? 2 : 0 } },
    yAxis: { type: 'value', name: m.ynome, nameTextStyle: { align: 'left' }, min: 0, max: m.tipo === 'linha' ? null : 100, axisLabel: { formatter: v => v.toLocaleString('pt-BR') } },
    series: series
  }, true);
  setTimeout(() => g.resize(), 50);
}
Shiny.addCustomMessageHandler('evolucao', function (m) { ULTIMO[m.id] = { f: desenhaEvolucao, m: m }; desenhaEvolucao(m, 0); });

// Projeção do IBGE: % de idosos e índice de envelhecimento, Paraíba × Nordeste × Brasil
let PROJ = null;
function desenhaProjecao(tentativa) {
  const m = PROJ; if (!m) return;
  const e1 = document.getElementById('proj_pct'), e2 = document.getElementById('proj_ie');
  if (!e1 || !e2 || e1.clientWidth === 0) {           // aba escondida: desenha quando ela aparecer
    if ((tentativa || 0) < 25) setTimeout(() => desenhaProjecao((tentativa || 0) + 1), 200); return;
  }
  const anos = m.anos.map(String), iH = m.anos.indexOf(m.hoje), iV = m.anos.indexOf(m.virada);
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
    linha('Brasil', m.ie.br, '#7A868C', 1.5, 'dotted')
  ] }), true);
  setTimeout(() => { g1.resize(); g2.resize(); }, 50);
}
Shiny.addCustomMessageHandler('projecao', function (m) { PROJ = m; desenhaProjecao(0); });
$(document).on('shown.bs.tab', () => setTimeout(() => desenhaProjecao(0), 80));
window.addEventListener('resize', () => ['proj_pct', 'proj_ie'].forEach(id => {
  const el = document.getElementById(id); const g = el && echarts.getInstanceByDom(el); if (g) g.resize(); }));

// Comparar territórios: barras horizontais, intervalo de 95% e linha da Paraíba
function desenhaComparar(m, tentativa) {
  const el = document.getElementById(m.id);
  if (!el || el.clientWidth === 0) { if ((tentativa || 0) < 25) setTimeout(() => desenhaComparar(m, (tentativa || 0) + 1), 200); return; }
  const g = echarts.getInstanceByDom(el) || echarts.init(el);
  const it = m.itens.slice().reverse();               // primeiro escolhido fica no topo
  const pct = m.unidade === '%';
  const f = v => v == null ? '' : v.toLocaleString('pt-BR', { minimumFractionDigits: 1, maximumFractionDigits: 1 }) + (pct ? '%' : '');
  const nomes = it.map(x => x.nome);
  const estreito = el.clientWidth < 600;
  const temIC = it.some(x => x.lo != null);
  const series = [{
    type: 'bar', name: 'valor', barMaxWidth: 34,
    data: it.map(x => ({ value: x.valor, itemStyle: { color: x.cor || (x.ref ? '#B9C0C4' : (x.nome === 'Paraíba' ? '#1F2A30' : '#0E5A7A')) }, item: x })),
    label: { show: !temIC, position: 'right', distance: 6, formatter: p => f(p.value), fontSize: 11, color: '#1F2A30',
             backgroundColor: 'rgba(255,255,255,0.85)', padding: [1, 3] },
    markLine: (m.pb == null && !m.linhas) ? undefined : { silent: true, symbol: 'none',
      data: (m.pb == null ? [] : [{ xAxis: m.pb, lineStyle: { color: '#F2A541', width: 2, type: 'solid' },
                                     label: { formatter: 'Paraíba ' + f(m.pb), position: 'end', color: '#8A5A12', fontSize: 11 } }])
        .concat((m.linhas || []).filter(l => l.valor != null).map((l, k) => ({ xAxis: l.valor,
          lineStyle: { color: l.cor, width: 1.5, type: 'dashed' },
          label: { formatter: l.nome + ' ' + f(l.valor), position: 'end', distance: k % 2 ? 18 : 4, color: l.cor, fontSize: 11 } }))) }
  }];
  if (temIC) series.push({
    type: 'custom', name: 'intervalo de 95%', silent: true, z: 5,
    renderItem: (params, api) => {
      const x = it[params.dataIndex];
      const y = api.coord([0, params.dataIndex])[1], fim = api.coord([x.valor, 0])[0], h = 7;
      const st = { stroke: '#F2A541', lineWidth: 2 };
      const filhos = [];
      let xt = fim;
      if (x.lo != null) {
        const a = api.coord([x.lo, 0])[0], b = api.coord([x.hi, 0])[0]; xt = Math.max(fim, b);
        filhos.push({ type: 'line', shape: { x1: a, y1: y, x2: b, y2: y }, style: st },
                    { type: 'line', shape: { x1: a, y1: y - h, x2: a, y2: y + h }, style: st },
                    { type: 'line', shape: { x1: b, y1: y - h, x2: b, y2: y + h }, style: st });
      }
      filhos.push({ type: 'text', x: xt + 6, y: y, style: { text: f(x.valor), fill: '#1F2A30', fontSize: 11, verticalAlign: 'middle',
                                                            backgroundColor: 'rgba(255,255,255,0.85)', padding: [1, 3] } });
      return { type: 'group', children: filhos };
    },
    data: it.map((x, k) => [k])
  });
  const maxv = Math.max(...it.map(x => x.hi != null ? x.hi : x.valor), m.pb || 0, ...(m.linhas || []).map(l => l.valor || 0));
  g.setOption({
    tooltip: { ...TT, trigger: 'item', formatter: p => {
      const x = p.data && p.data.item; if (!x) return '';
      return '<b>' + x.nome + '</b><br>' + f(x.valor) +
        (x.lo != null ? '<br>intervalo de 95%: ' + f(x.lo) + ' a ' + f(x.hi) : '') +
        (x.n ? '<br>' + x.n : '') + (x.pos ? '<br>posição: ' + x.pos : '') +
        (x.ref ? '<br>referência externa, mesma definição' : ''); } },
    animation: false,
    grid: { left: 6, right: estreito ? 46 : 90, top: 16, bottom: 24, containLabel: true },
    xAxis: { type: 'value', max: () => { const alvo = maxv * 1.15, p = Math.pow(10, Math.floor(Math.log10(alvo || 1))) / 2;
                                         const v = Math.ceil(alvo / p) * p; return pct ? Math.min(100, v) : v; },
             splitNumber: estreito ? 3 : 5,
             axisLabel: { formatter: v => v.toLocaleString('pt-BR') + (pct ? '%' : '') } },
    yAxis: { type: 'category', data: nomes, axisLabel: { fontSize: m.passo ? 10 : 11, width: estreito ? 90 : 170, overflow: 'break' } },
    series: series
  }, true);
  el.style.height = Math.max(220, 60 + it.length * (m.passo || 48)) + 'px';
  setTimeout(() => g.resize(), 50);
}
Shiny.addCustomMessageHandler('comparar', function (m) { ULTIMO[m.id] = { f: desenhaComparar, m: m }; desenhaComparar(m, 0); });
// O servidor às vezes recria o cartão de um gráfico (renderUI) depois de mandar os dados: redesenha no elemento novo
$(function () {
  let t = null;
  const confere = () => Object.keys(ULTIMO).forEach(id => {
    const el = document.getElementById(id);
    if (el && el.clientWidth > 0 && !echarts.getInstanceByDom(el)) ULTIMO[id].f(ULTIMO[id].m, 0);
  });
  new MutationObserver(() => { clearTimeout(t); t = setTimeout(confere, 150); }).observe(document.body, { childList: true, subtree: true });
  $(document).on('shown.bs.tab', () => setTimeout(confere, 120));
  setInterval(confere, 1500);        // rede de segurança: cartões recriados sem mutação observável
});
$(document).on('shown.bs.tab', () => setTimeout(() => {
  const el = document.getElementById('cmp_graf'); const g = el && echarts.getInstanceByDom(el); if (g) g.resize(); }, 80));

// ---- Acessibilidade: preferências guardadas no navegador (texto, contraste, espaçamento, links, Libras) ----
(function () {
  const CHAVE = 'pa-acessibilidade';
  const passos = [0.9, 1, 1.15, 1.3, 1.5];
  let pref = { fonte: 1, contraste: false, espaco: false, links: false, libras: false };
  try { Object.assign(pref, JSON.parse(localStorage.getItem(CHAVE) || '{}')); } catch (e) {}
  const salvar = () => { try { localStorage.setItem(CHAVE, JSON.stringify(pref)); } catch (e) {} };
  const redesenhar = () => setTimeout(() => window.dispatchEvent(new Event('resize')), 60);
  let librasCarregado = false;
  function carregaLibras() {
    if (librasCarregado) { const w = document.querySelector('[vw]'); if (w) w.style.display = ''; return; }
    librasCarregado = true;
    const w = document.createElement('div'); w.setAttribute('vw', ''); w.className = 'enabled';
    w.innerHTML = '<div vw-access-button class="active"></div><div vw-plugin-wrapper><div class="vw-plugin-top-wrapper"></div></div>';
    document.body.appendChild(w);
    const s = document.createElement('script'); s.src = 'https://vlibras.gov.br/app/vlibras-plugin.js';
    s.onload = () => { try { new window.VLibras.Widget('https://vlibras.gov.br/app'); if (typeof window.onload === 'function') window.onload(); } catch (e) { console.log('VLibras', e); } };
    s.onerror = () => { const b = document.querySelector('[data-a11y="libras"]'); if (b) b.textContent = 'Indisponível'; };
    document.head.appendChild(s);
  }
  function aplica() {
    const h = document.documentElement;
    h.style.fontSize = (pref.fonte * 100) + '%';
    h.classList.toggle('a11y-contraste', !!pref.contraste);
    h.classList.toggle('a11y-espaco', !!pref.espaco);
    h.classList.toggle('a11y-links', !!pref.links);
    if (pref.libras) carregaLibras(); else { const w = document.querySelector('[vw]'); if (w) w.style.display = 'none'; }
    document.querySelectorAll('.a11y-tg').forEach(b => { const on = !!pref[b.dataset.a11y];
      b.setAttribute('aria-pressed', on ? 'true' : 'false'); if (b.textContent !== 'Indisponível') b.textContent = on ? 'Desativar' : 'Ativar'; });
    redesenhar();
  }
  function liga() {
    const btn = document.getElementById('a11y-abrir'), painel = document.getElementById('a11y-painel');
    if (!btn || !painel) return setTimeout(liga, 300);
    const fecha = () => { painel.hidden = true; btn.setAttribute('aria-expanded', 'false'); };
    btn.addEventListener('click', () => { const abrir = painel.hidden; painel.hidden = !abrir; btn.setAttribute('aria-expanded', abrir ? 'true' : 'false');
      if (abrir) { const f = painel.querySelector('button'); if (f) f.focus(); } });
    document.addEventListener('keydown', e => { if (e.key === 'Escape' && !painel.hidden) { fecha(); btn.focus(); } });
    document.addEventListener('click', e => { if (!painel.hidden && !painel.contains(e.target) && e.target !== btn && !btn.contains(e.target)) fecha(); });
    painel.addEventListener('click', e => {
      const b = e.target.closest('[data-a11y]'); if (!b) return; const a = b.dataset.a11y;
      let i = passos.indexOf(pref.fonte); if (i < 0) i = 1;
      if (a === 'maior') pref.fonte = passos[Math.min(passos.length - 1, i + 1)];
      else if (a === 'menor') pref.fonte = passos[Math.max(0, i - 1)];
      else if (a === 'normal') pref.fonte = 1;
      else if (a === 'restaurar') pref = { fonte: 1, contraste: false, espaco: false, links: false, libras: false };
      else pref[a] = !pref[a];
      salvar(); aplica();
    });
    aplica();
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', liga); else liga();
})();
