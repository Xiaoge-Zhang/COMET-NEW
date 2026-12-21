// The proposal log has one row per new policy, then separate rows for
// resampling. Only the first evaluations belong on the proposal timeline.
function casTrajectoryData(events, keys) {
  const draw = [], batch = [], best = [];
  let leader = null;
  for (const row of events) {
    if (!['Initial', 'Surrogate'].includes(row.phase)) continue;
    let group = batch[batch.length - 1];
    if (!group || group.step !== row.step) {
      group = {step: row.step, first: draw.length, index: batch.length,
               title: row.title, rows: []};
      batch.push(group);
    }
    group.rows.push(row);
    draw.push({row, step: row.step, index: group.index, values: keys.map(k => row[k]),
               title: `Draw ${draw.length + 1} · #${row.id}`});
    // This descriptive leader uses only evidence available during discovery.
    // A later round's measurements must never change a historical point.
    if (row.status === 'Within cap' && (!leader || row.mortality < leader.mortality)) leader = row;
    group.leader = leader;
  }
  batch.forEach(g => {
    const samples = keys.map(k => g.rows.map(r => r[k]));
    g.low = samples.map(a => Math.min(...a));
    g.high = samples.map(a => Math.max(...a));
    g.values = samples.map(a => a.reduce((sum, x) => sum + x, 0) / a.length);
    best.push({index: g.index, title: g.title, step: g.step, row: g.leader,
               values: keys.map(k => g.leader ? g.leader[k] : null)});
  });
  return {draw, batch, best};
}

function setupWeightTrajectories() {
  const series = casTrajectoryData(log, weightKeys);
  const chart = $('trajectoryChart'), point = $('weightPoint');
  const modes = document.querySelectorAll('#trajectory button[data-mode]');
  const winner = series.draw.findIndex(d => d.row.id === win.id);
  const limit = Math.max(0.4, Math.ceil(10 * Math.max(...series.draw.flatMap(d => d.values))) / 10);
  const format = value => value == null ? '–' : Math.round((value + Number.EPSILON) * 100000) / 1000 + '%';
  const initialCount = series.batch[0].rows.length;
  const hint = {
    batch: 'Each point averages the new policies in one batch. Shading spans the smallest to largest weight tested. The average may not correspond to any single policy.',
    draw: 'Each point is one new policy in proposal order. Blue shows the initial draws. Green shows the policies chosen by the surrogate.',
    best: 'The lines show the weights of the candidate with the lowest observed mortality meeting the travel check so far. Gaps mean none passed. The selected column uses fresh validation results.'
  };
  let mode = 'batch', points = series.batch, focus = Math.min(1, points.length - 1);
  let width = 0, shown = -1;
  const start = '#446b99', model = '#00786c';
  const y = value => 48 - (value / limit) * 42;
  const pad = () => Math.min(width / 4, mode === 'draw' ? 12 : 19);
  const span = () => width - 2 * pad();
  const x = i => points.length === 1 ? width / 2 : pad() + i * span() / (points.length - 1);

  $('weightScale').textContent = `All axes 0–${format(limit)} · Hover to inspect, click to keep a point`;
  $('trajectoryFoot').textContent = `${series.draw.length} distinct candidates. Adaptive replications and validation reuse existing weights. The selected column shows the final policy, including the default if retained.`;
  $('locateWinner').hidden = winner < 0;
  $('locateWinner').textContent = `Find #${win.id}`;
  $('exploreWeights').onclick = () => tab('trajectory');

  function axis() {
    // Thin tick labels to suit the actual width of the Shiny panel.
    const last = points.length - 1, labels = [];
    const spacing = 38 * last / Math.max(1, span());
    const interval = [1, 2, 5, 10, 20, 25, 50, 100, 200, 500].find(n => n >= spacing) || 500;
    for (let i = 0; i <= last; i++) {
      if (i && i !== last && ((mode === 'draw' ? i + 1 : i) % interval ||
          x(i) - labels[labels.length-1].pos < 33 || x(last) - x(i) < 33)) continue;
      const label = mode === 'draw' ? i + 1 : i === 0 ? 'Initial' : 'B' + i;
      labels.push({pos:x(i), label});
    }
    const ticks = labels.map(t => `<text x="${t.pos}" y="16" text-anchor="middle">${t.label}</text>`).join('');
    return `<div class="trajectoryRow trajectoryAxis"><div>Weight</div>
      <svg height="23" aria-hidden="true">${ticks}</svg>
      <div class="focusValue" id="focusHeader"></div><div class="finalValue">Selected<br>#${esc(win.id)}</div></div>`;
  }

  function plot(k) {
    const values = points.map(p => p.values[k]);
    const parts = [], split = mode === 'draw' ? initialCount : 1;
    const length = values.length;
    if (width >= 420) {
      parts.push(`<g text-anchor="end" opacity=".8"><text x="-5" y="10">${format(limit)}</text><text x="-5" y="52">0%</text></g>`);
    }
    const line = (level, dotted) => `<path d="M0 ${y(level)}H${width}" stroke="#dbe6ed" ${dotted?'stroke-dasharray="3 4"':''}/>`;
    parts.push(line(limit, false), line(limit / 2, true), line(0, false));
    if (mode === 'batch') {
      const top = points.map((p,i) => `${x(i)},${y(p.high[k])}`);
      const bottom = points.map((p,i) => `${x(i)},${y(p.low[k])}`);
      parts.push(`<polygon fill="#d9efeb" points="${top.concat(bottom.reverse()).join(' ')}"/>`);
      points.forEach((p,i) => parts.push(`<path d="M${x(i)} ${y(p.low[k])}V${y(p.high[k])}" stroke="#8bbfba" stroke-width="1.5"/>`));
    }
    if (split < length && mode === 'draw') {
      parts.push(`<path d="M${x(split - 0.5)} 2V52" stroke="#7c91a7" stroke-dasharray="3 3"/>`);
    }
    // The best policy changes in steps. Lines joining observed weights or
    // batch averages show their order, with no extra proposals.
    const paths = ['', ''];
    for (let i = 0; i < length; i++) {
      if (values[i] == null) continue;
      const side = Number(i >= split);
      if (!paths[side]) {
        const first = i && values[i - 1] != null ? i - 1 : i;
        paths[side] = `M${x(first)} ${y(values[first])}`;
      }
      paths[side] += mode === 'best' ? `H${x(i)}V${y(values[i])}` : `L${x(i)} ${y(values[i])}`;
    }
    paths.forEach((path,i) => {
      if (path) parts.push(`<path fill="none" stroke="${i ? model : start}" d="${path}" stroke-linejoin="round" stroke-width="${mode==='draw'?1.35:2.1}"/>`);
    });
    if (length <= 65) values.forEach((v,i) => {
      if (v != null) parts.push(`<circle cx="${x(i)}" cy="${y(v)}" r="3.3" stroke="white" fill="${i < split ? start : model}"/>`);
    });
    return `<div class="trajectoryRow">
      <div><b>${labels[k]}</b>${k >= 5 ? '<small>Fixed</small>' : ''}</div>
      <svg height="54" aria-hidden="true">${parts.join('')}
        <g class="weightCursor"><path d="M0 0V54" stroke="#be691f" opacity=".65" stroke-dasharray="3 2"/>
        <circle r="4.8" fill="#b15a14" stroke="white" stroke-width="1.5"/></g>
      </svg>
      <div class="focusValue"><b></b><small></small></div>
      <div class="finalValue"><b>${format(win[weightKeys[k]])}</b></div></div>`;
  }

  function inspect(i) {
    if (i === shown) return;
    shown = i;
    const p = points[i], g = series.batch[p.index];
    const r = p.row, one = g.rows.length === 1;
    point.selectedIndex = i;
    $('weightPrev').disabled = i === 0;
    $('weightNext').disabled = i === points.length - 1;
    $('focusHeader').textContent = mode === 'batch' ? 'Mean' : r ? '#' + r.id : 'No leader';
    const prefix = mode === 'draw' ? g.title : r ? '#' + r.id : '';
    $('trajectoryMeta').textContent = mode === 'batch' ?
      `${g.rows.length} new ${one?'policy':'policies'} · ${one?'Draw':'Draws'} ${g.first+1}${one?'':'–'+(g.first+g.rows.length)}` :
      r ? `${prefix} · ${fmt(r.mortality,3)} deaths per 100 patient-years · ${fmt(r.distance)} NM` : 'No candidate has passed the travel check yet.';
    chart.querySelectorAll('.weightCursor').forEach((cursor,k) => {
      const v = p.values[k], dot = cursor.querySelector('circle');
      cursor.setAttribute('transform', `translate(${x(i)} 0)`);
      dot.setAttribute('visibility', v == null ? 'hidden' : 'visible');
      if (v != null) dot.setAttribute('cy', y(v));
      const cell = cursor.closest('.trajectoryRow').querySelector('.focusValue');
      cell.querySelector('b').textContent = format(v);
      cell.querySelector('small').textContent = mode === 'batch' && g.low[k] !== g.high[k] ?
          format(g.low[k]) + '–' + format(g.high[k]) : '';
    });
  }

  function render() {
    if (!chart.clientWidth) return;
    chart.innerHTML = '<div class="trajectoryRow trajectoryAxis"><div></div><div></div></div>';
    width = chart.firstChild.lastChild.clientWidth;
    chart.innerHTML = axis() + weightKeys.map((_,k) => plot(k)).join('');
    shown = -1;
    inspect(focus);
  }
  function choose(i) {
    focus = Math.min(points.length - 1, Math.max(0, i));
    inspect(focus);
  }
  function switchView(next, at) {
    const current = points[focus], g = series.batch[current.index];
    if (at == null) {
      // Keep the same batch in view when changing the level of detail.
      at = next === 'draw' ? (mode === 'draw' ? focus : g.first) : g.index;
    }
    mode = next;
    points = series[mode];
    focus = at;
    modes.forEach(b => b.setAttribute('aria-pressed', String(b.dataset.mode === mode)));
    $('weightBand').hidden = mode !== 'batch';
    $('trajectoryHint').textContent = hint[mode];
    point.replaceChildren(...points.map((p,i) => new Option(p.title, i)));
    render();
  }
  // Hover previews a point. Click or use the controls to keep it selected.
  function underPointer(e) {
    const svg = e.target.closest('svg');
    if (!svg || points.length === 1) return 0;
    const fraction = (e.clientX - svg.getBoundingClientRect().left - pad()) / span();
    return Math.round(Math.max(0, Math.min(1, fraction)) * (points.length - 1));
  }
  chart.onpointermove = e => {
    if (e.pointerType !== 'touch') inspect(e.target.closest('svg') ? underPointer(e) : focus);
  };
  chart.onpointerleave = () => inspect(focus);
  chart.onclick = e => { if (e.target.closest('svg')) choose(underPointer(e)); };
  modes.forEach(btn => btn.onclick = () => switchView(btn.dataset.mode));
  point.onchange = () => choose(point.selectedIndex);
  $('weightPrev').onclick = () => choose(focus - 1);
  $('weightNext').onclick = () => choose(focus + 1);
  $('locateWinner').onclick = () => switchView('draw', winner);
  $('weightLog').onclick = () => {
    const p = points[focus];
    if (p.row) tracePolicy(p.row.id);
    else { showStep(p.step, true); tab('log'); }
  };
  switchView('batch');
  let lastWidth;
  new ResizeObserver(() => {
    if (chart.clientWidth !== lastWidth) {
      lastWidth = chart.clientWidth;
      render();
    }
  }).observe(chart);
}

if (typeof document !== 'undefined') setupWeightTrajectories();
else if (typeof module !== 'undefined') module.exports = casTrajectoryData;
