// Gráficos do painel com Apache ECharts (licença Apache 2.0)
(function () {
  const graficos = {};
  function grafico(id) {
    const el = document.getElementById(id);
    if (!el) return null;
    if (!graficos[id] || graficos[id].getDom() !== el) graficos[id] = echarts.init(el, null, { renderer: 'canvas' });
    return graficos[id];
  }
  window.addEventListener('resize', () => Object.values(graficos).forEach(g => g.resize()));
  const fmt = (v, u) => v.toLocaleString('pt-BR', { minimumFractionDigits: 1, maximumFractionDigits: 1 }) + (u === '%' ? '%' : '');
  let mapaRegistrado = false;

  Shiny.addCustomMessageHandler('mapa', function (m) {
    if (m.malha && !mapaRegistrado) { echarts.registerMap('PB', m.malha); mapaRegistrado = true; }
    const g = grafico(m.id); if (!g) return;
    g.setOption({
      tooltip: { trigger: 'item', formatter: p => p.data ?
        `<b>${p.data.nome}</b><br>${p.data.reg}<br>${fmt(p.data.value, m.unidade)} (${p.data.num} de ${p.data.den})` : '' },
      visualMap: { min: m.min, max: m.max, left: 10, bottom: 10, calculable: false,
        text: [fmt(m.max, m.unidade) + ' ou mais', fmt(m.min, m.unidade) + ' ou menos'],
        inRange: { color: ['#f1eef6', '#bdc9e1', '#74a9cf', '#2b8cbe', '#045a8d'] }, textStyle: { fontSize: 11 } },
      series: [{ type: 'map', map: 'PB', nameProperty: 'codarea', roam: true, selectedMode: false,
        emphasis: { label: { show: false }, itemStyle: { areaColor: '#f6c85f' } },
        itemStyle: { borderColor: '#fff', borderWidth: 0.4 },
        data: m.dados.map(d => Object.assign({}, d, {
          itemStyle: { opacity: d.recorte ? 1 : 0.25, borderColor: d.destaque ? '#000' : '#fff', borderWidth: d.destaque ? 2.5 : 0.4 }
        })) }],
      graphic: [{ type: 'text', right: 10, bottom: 8, style: { text: 'Fonte: ' + m.fonte, fontSize: 10, fill: '#888' } }]
    }, true);
  });

  Shiny.addCustomMessageHandler('funil', function (m) {
    const g = grafico(m.id); if (!g) return;
    const linha = (dados, nome, cor, tipo) => ({ type: 'line', name: nome, data: dados, showSymbol: false, silent: true,
      lineStyle: { color: cor, width: 1, type: tipo }, tooltip: { show: false } });
    const pontos = m.classes.map(c => ({ type: 'scatter', name: c.nome, itemStyle: { color: c.cor },
      data: c.pontos.map(p => ({ value: [p.x, p.y], nome: p.nome,
        symbolSize: p.destaque ? 16 : 8,
        itemStyle: { opacity: p.recorte ? 0.9 : 0.15, borderColor: '#000', borderWidth: p.destaque ? 2 : 0 } })) }));
    const limites = m.lim95sup ? [
      linha(m.lim95sup, '95%', '#6fa8c7', 'dashed'), linha(m.lim95inf, '95% inf', '#e0a458', 'dashed'),
      linha(m.lim998sup, '99,8%', '#1b6b93', 'solid'), linha(m.lim998inf, '99,8% inf', '#b5562a', 'solid')] : [];
    g.setOption({
      tooltip: { trigger: 'item', formatter: p => `<b>${p.data.nome}</b><br>${fmt(p.data.value[1], m.unidade)} · ${m.xnome_curto}: ${p.data.value[0].toLocaleString('pt-BR')}` },
      legend: { show: m.classes.length > 1, bottom: 0, itemWidth: 10, textStyle: { fontSize: 11 }, data: m.classes.map(c => c.nome) },
      grid: { left: 55, right: 40, top: 24, bottom: m.classes.length > 1 ? 80 : 50 },
      xAxis: { type: 'log', min: m.xmin, max: m.xmax, name: m.xnome, nameLocation: 'middle', nameGap: 28,
        axisLabel: { formatter: v => v.toLocaleString('pt-BR') } },
      yAxis: { type: 'value', min: 0, max: m.ymax, name: m.ynome, nameLocation: 'middle', nameGap: 38 },
      series: limites.concat([
        { type: 'line', data: [], markLine: { silent: true, symbol: 'none', lineStyle: { color: '#333', width: 1.5, type: 'solid' },
          label: { formatter: 'Paraíba: ' + fmt(m.p0, m.unidade), position: 'insideStartTop' }, data: [{ yAxis: m.p0 }] } }
      ]).concat(pontos),
      graphic: [{ type: 'text', right: 10, top: 0, style: { text: m.nota, fontSize: 10, fill: '#888' } }]
    }, true);
  });
})();
