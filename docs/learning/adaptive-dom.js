'use strict';
(function () {
  const E = window.AdaptiveEngine;
  const U = window.LearningUtils;
  const SVG_NS = 'http://www.w3.org/2000/svg';

  const formatDate = value => new Date(value).toLocaleString('ja-JP', {dateStyle: 'medium', timeStyle: 'short'});
  const percent = (n, total) => total ? Math.round(n / total * 100) + '%' : '未測定';
  const scoreText = rate => rate?.total ? rate.correct + '/' + rate.total +
    (rate.self ? '（自己評価 ' + rate.self + ' 件）' : '') : '未測定';
  const displayAnswer = (question, value) => {
    if (question.options) return [value].flat().map(index => question.options[index]).join('／');
    if (question.type === 'boolean' && typeof value === 'boolean') return value ? '正しい' : '誤り';
    return [value].flat().join('／');
  };
  const uid = () => window.crypto?.randomUUID?.() || Date.now().toString(36) + '-' + Math.random().toString(36).slice(2);
  const today = (at = Date.now()) => {
    const date = new Date(at);
    date.setHours(0, 0, 0, 0);
    return +date;
  };
  const STATUS_CLASS = {
    '未学習': 'unseen',
    '学習済み': 'learning',
    '再学習が必要': 'relearn',
    '習得済み': 'learned',
    '長期定着済み': 'retained'
  };

  function node(tag, value, classes) {
    if (U?.createNode) return U.createNode(tag, value, classes);
    const element = document.createElement(tag);
    if (value != null) element.textContent = value;
    if (classes) element.className = classes;
    return element;
  }

  function svgNode(tag, attrs = {}, text = null) {
    const element = document.createElementNS(SVG_NS, tag);
    for (const [key, value] of Object.entries(attrs)) element.setAttribute(key, String(value));
    if (text != null) element.textContent = text;
    return element;
  }

  function badge(text, kind = '') {
    return node('span', text, 'as-badge' + (kind ? ' as-' + kind : ''));
  }

  function button(text, action, primary = false) {
    const classes = primary ? 'as-primary' : '';
    if (U?.createButton) return U.createButton(text, action, classes);
    const element = node('button', text, classes);
    element.type = 'button';
    element.addEventListener('click', action);
    return element;
  }

  function heading(text) {
    const h = node('h1', text);
    h.tabIndex = -1;
    return h;
  }

  function actions(...children) {
    const group = node('div', null, 'as-actions');
    group.append(...children);
    return group;
  }

  function labeled(text, input) {
    const label = node('label', text);
    label.className = 'as-field';
    label.append(input);
    return label;
  }

  function select(entries, value) {
    const control = node('select');
    for (const [key, name] of entries) {
      const option = node('option', name);
      option.value = key;
      control.append(option);
    }
    control.value = value;
    return control;
  }

  function disclosure(title, ...children) {
    const details = node('details');
    details.append(node('summary', title), ...children);
    return details;
  }

  function table(headings, rows) {
    const wrapper = node('div', null, 'as-table');
    const element = node('table');
    const headingRow = element.createTHead().insertRow();
    for (const text of headings) {
      const th = node('th', text);
      th.scope = 'col';
      headingRow.append(th);
    }
    const body = element.createTBody();
    for (const row of rows) {
      const tr = body.insertRow();
      for (const value of row) {
        const cell = tr.insertCell();
        if (value instanceof Node) cell.append(value);
        else cell.textContent = value;
      }
    }
    wrapper.append(element);
    return wrapper;
  }

  function renderPlanBar(plan, activeId = null) {
    const list = node('ol', null, 'as-plan');
    list.setAttribute('aria-label', '学習セッションの構成');
    for (const phase of plan) {
      const item = node('li', null, phase.id === activeId ? 'is-active' : '');
      item.style.flexGrow = String(Math.max(1, Math.round(phase.ratio * 100)));
      const minutes = Math.max(1, Math.round(phase.seconds / 60));
      item.append(node('span', phase.label, 'as-plan-label'), node('span', minutes + '分', 'as-plan-min'));
      list.append(item);
    }
    return list;
  }

  function renderDependencyGraph(model, analysis, available, onSelect) {
    const visibleIds = new Set(available.map(item => item.id));
    const connected = new Set();
    for (const item of available) {
      const prereqs = (item.prerequisites || []).filter(id => visibleIds.has(id));
      if (prereqs.length) {
        connected.add(item.id);
        prereqs.forEach(id => connected.add(id));
      }
    }
    if (!connected.size) return null;
    const nodes = available.filter(item => connected.has(item.id));
    const depth = new Map();
    const visit = (id, stack = new Set()) => {
      if (depth.has(id)) return depth.get(id);
      if (stack.has(id)) return 0;
      stack.add(id);
      const item = model.items.get(id);
      const prereqs = (item?.prerequisites || []).filter(p => connected.has(p));
      const d = prereqs.length ? Math.max(...prereqs.map(p => visit(p, stack))) + 1 : 0;
      stack.delete(id);
      depth.set(id, d);
      return d;
    };
    nodes.forEach(item => visit(item.id));
    const columns = new Map();
    for (const item of nodes) {
      const col = depth.get(item.id) || 0;
      if (!columns.has(col)) columns.set(col, []);
      columns.get(col).push(item);
    }
    const maxCol = Math.max(...columns.keys());
    const maxRows = Math.max(...[...columns.values()].map(list => list.length));
    const colW = 165;
    const rowH = 54;
    const nodeW = 136;
    const nodeH = 34;
    const padX = 16;
    const padY = 18;
    const width = (maxCol + 1) * colW + padX * 2;
    const height = maxRows * rowH + padY * 2;
    const coords = new Map();
    for (const [col, list] of columns.entries()) {
      const offsetY = (maxRows - list.length) * rowH / 2;
      list.forEach((item, row) => {
        coords.set(item.id, {
          x: padX + col * colW,
          y: padY + offsetY + row * rowH
        });
      });
    }
    const wrap = node('div', null, 'as-graph-wrap');
    const svg = svgNode('svg', {
      viewBox: `0 0 ${width} ${height}`,
      width,
      height,
      class: 'as-graph',
      role: 'img',
      'aria-label': '概念の前提関係グラフ'
    });
    const defs = svgNode('defs');
    const marker = svgNode('marker', {
      id: 'as-arrow', markerWidth: 7, markerHeight: 7, refX: 6, refY: 3.5, orient: 'auto'
    });
    marker.append(svgNode('path', {d: 'M0,0 L7,3.5 L0,7 Z', class: 'as-graph-arrow'}));
    defs.append(marker);
    svg.append(defs);
    for (const item of nodes) {
      const to = coords.get(item.id);
      for (const prereq of item.prerequisites || []) {
        const from = coords.get(prereq);
        if (!from) continue;
        const x1 = from.x + nodeW;
        const y1 = from.y + nodeH / 2;
        const x2 = to.x;
        const y2 = to.y + nodeH / 2;
        const mid = (x1 + x2) / 2;
        svg.append(svgNode('path', {
          d: `M${x1},${y1} C${mid},${y1} ${mid},${y2} ${x2},${y2}`,
          class: 'as-graph-edge',
          'marker-end': 'url(#as-arrow)'
        }));
      }
    }
    for (const item of nodes) {
      const pos = coords.get(item.id);
      const status = E.level(item, analysis.states.get(item.id));
      const g = svgNode('g', {
        class: 'as-graph-node as-status-' + (STATUS_CLASS[status] || 'unseen'),
        tabindex: '0',
        role: 'button',
        'aria-label': (item.mapTitle || item.title) + '（' + status + '）'
      });
      const label = item.mapTitle || item.title;
      const shortLabel = label.length > 11 ? label.slice(0, 10) + '…' : label;
      g.append(
        svgNode('rect', {x: pos.x, y: pos.y, width: nodeW, height: nodeH, rx: 8}),
        svgNode('text', {x: pos.x + nodeW / 2, y: pos.y + 21, 'text-anchor': 'middle'}, shortLabel)
      );
      g.addEventListener('click', () => onSelect(item));
      g.addEventListener('keydown', event => {
        if (event.key === 'Enter' || event.key === ' ') {
          event.preventDefault();
          onSelect(item);
        }
      });
      svg.append(g);
    }
    wrap.append(svg);
    const legend = node('div', null, 'as-legend');
    for (const [label, cls] of Object.entries(STATUS_CLASS)) {
      legend.append(node('span', label, 'as-legend-item as-status-' + cls));
    }
    const container = node('div', null, 'as-graph-section');
    container.append(node('p', 'ノードをクリックすると下の詳細カードへ移動します。矢印は前提知識の向きです。', 'as-muted'), legend, wrap);
    return container;
  }

  window.AdaptiveUIHelpers = {
    formatDate,
    percent,
    scoreText,
    displayAnswer,
    uid,
    today,
    STATUS_CLASS,
    node,
    svgNode,
    badge,
    button,
    heading,
    actions,
    labeled,
    select,
    disclosure,
    table,
    renderPlanBar,
    renderDependencyGraph
  };
})();
