
/* ---------- 新增通用图表 / extra chart helpers ---------- */
function frame(id, H, m) { const host = document.getElementById(id); host.innerHTML = '';
  const W = Math.max(300, host.clientWidth); const svg = el('svg', { viewBox: `0 0 ${W} ${H}`, role: 'img' }, host); return { svg, W, H, m }; }
function vbar(id, cfg) { const { svg, W, H } = frame(id, cfg.h || 230); const m = { t: 18, r: 12, b: 26, l: 44 }; const it = cfg.items;
  const ymax = cfg.ymax, X = i => m.l + (i + .5) * (W - m.l - m.r) / it.length, bw = (W - m.l - m.r) / it.length * .6, Y = v => H - m.b - v / ymax * (H - m.t - m.b);
  niceTicks(0, ymax, 4).forEach(t => { el('line', { x1: m.l, x2: W - m.r, y1: Y(t), y2: Y(t), stroke: css('--rule') }, svg); el('text', { x: m.l - 6, y: Y(t) + 4, 'text-anchor': 'end' }, svg).textContent = cfg.yfmt(t); });
  if (cfg.target) { el('line', { x1: m.l, x2: W - m.r, y1: Y(cfg.target.v), y2: Y(cfg.target.v), stroke: css('--vu'), 'stroke-dasharray': '5 3', 'stroke-width': 1.5 }, svg);
    el('text', { x: m.l + 4, y: Y(cfg.target.v) - 5, style: 'fill:var(--vu)' }, svg).textContent = cfg.target.label; }
  it.forEach((d, i) => { const r = el('rect', { x: X(i) - bw / 2, y: Y(d.v), width: bw, height: Y(0) - Y(d.v), fill: cfg.color, rx: 1.5 }, svg);
    el('text', { x: X(i), y: Y(d.v) - 4, 'text-anchor': 'middle', style: 'fill:var(--ink)' }, svg).textContent = cfg.lfmt(d.v);
    el('text', { x: X(i), y: H - 8, 'text-anchor': 'middle' }, svg).textContent = d.x;
    r.addEventListener('pointermove', ev => showTip(`<b>${d.x}</b><div>${cfg.name}：<span class="mono">${cfg.lfmt(d.v)}</span></div>${d.extra || ''}`, ev)); r.addEventListener('pointerleave', hideTip); }); }
function hbars(id, cfg) { const rows = cfg.rows, rh = cfg.rh || 26; const m = { t: 6, r: cfg.rpad || 150, b: 24, l: cfg.lpad || 140 };
  const host = document.getElementById(id); host.innerHTML = ''; const W = Math.max(300, host.clientWidth), H = m.t + m.b + rh * rows.length;
  const svg = el('svg', { viewBox: `0 0 ${W} ${H}`, role: 'img' }, host); const X = v => m.l + v / cfg.xmax * (W - m.l - m.r);
  niceTicks(0, cfg.xmax, 4).forEach(t => { el('line', { x1: X(t), x2: X(t), y1: m.t, y2: H - m.b, stroke: css('--rule') }, svg); el('text', { x: X(t), y: H - 8, 'text-anchor': 'middle' }, svg).textContent = cfg.xfmt(t); });
  rows.forEach((r, i) => { const y = m.t + i * rh; el('text', { x: m.l - 8, y: y + rh * .62, 'text-anchor': 'end', style: 'fill:var(--ink)' }, svg).textContent = r.lab;
    const n = r.vals.length, bh = (rh - 8) / n;
    r.vals.forEach((v, j) => { const rect = el('rect', { x: X(0), y: y + 4 + j * bh, width: Math.max(1, X(v.v) - X(0)), height: bh - 1, fill: v.color, rx: 1.5 }, svg);
      el('text', { x: X(v.v) + 5, y: y + 4 + j * bh + bh * .72, style: 'fill:var(--ink);font-size:10.5px' }, svg).textContent = cfg.vfmt(v.v) + (v.note ? '  ' + v.note : '');
      rect.addEventListener('pointermove', ev => showTip(`<b>${r.lab}</b><div>${v.name || ''} <span class="mono">${cfg.vfmt(v.v)}</span></div>${v.note ? '<div>' + v.note + '</div>' : ''}`, ev)); rect.addEventListener('pointerleave', hideTip); }); }); }
function stackBars(id, data, colors, cfg) { const { svg, W, H } = frame(id, cfg.h || 250); const m = { t: 12, r: 12, b: 26, l: 44 }; const L = data;
  const lo = cfg.lo, hi = cfg.hi, X = i => m.l + (i + .5) * (W - m.l - m.r) / L.length, bw = (W - m.l - m.r) / L.length * .62, Y = v => H - m.b - (v - lo) / (hi - lo) * (H - m.t - m.b);
  niceTicks(lo, hi, 5).forEach(t => { el('line', { x1: m.l, x2: W - m.r, y1: Y(t), y2: Y(t), stroke: t === 0 ? css('--muted') : css('--rule') }, svg); el('text', { x: m.l - 6, y: Y(t) + 4, 'text-anchor': 'end' }, svg).textContent = t; });
  L.forEach((d, i) => { let pos = 0, neg = 0;
    colors.forEach(([k, c]) => { const v = d[k]; const y0 = v >= 0 ? pos : neg, y1 = y0 + v; if (v >= 0) pos = y1; else neg = y1;
      el('rect', { x: X(i) - bw / 2, y: Math.min(Y(y0), Y(y1)), width: bw, height: Math.abs(Y(y0) - Y(y1)), fill: css(c), rx: 1.5 }, svg); });
    el('circle', { cx: X(i), cy: Y(d.dE), r: 3.4, fill: css('--surface'), stroke: css('--ink'), 'stroke-width': 1.5 }, svg);
    el('text', { x: X(i), y: H - 8, 'text-anchor': 'middle' }, svg).textContent = d.year;
    const hit = el('rect', { x: X(i) - bw / 2 - 2, y: m.t, width: bw + 4, height: H - m.t - m.b, fill: 'transparent' }, svg);
    hit.addEventListener('pointermove', ev => showTip(`<b>${d.year}</b><div>队列效应 <span class="mono">${fmt(d.cohort, 2)}</span></div><div>分流率效应 <span class="mono">${fmt(d.rate, 2)}</span></div><div>净变化 <span class="mono">${fmt(d.dE, 2)}</span> 万人</div>`, ev));
    hit.addEventListener('pointerleave', hideTip); }); }

/* ---------- 05 教学难点 ---------- */
function drawTeach() {
  const Q = D.quality;
  lineChart('c-quality', { series: [
      { name: '毕业生获证率', color: css('--extra'), pts: Q.map(d => [d.year, d.cert]) },
      { name: '一→二年级巩固率', color: css('--sv'), pts: Q.filter(d => d.ret12 != null).map(d => [d.year, d.ret12]) },
      { name: '二→三年级巩固率', color: css('--tech'), pts: Q.filter(d => d.ret23 != null).map(d => [d.year, d.ret23]) }],
    ymin: .45, ymax: 1, xmin: 2017, xmax: 2024, yfmt: v => (v * 100).toFixed(0) + '%', tfmt: v => pct(v), bands: [[2020.5, 2024, css('--gh'), .14]], label: '获证率与巩固率' });
  const q17 = Q.find(d => d.year === 2017), q24 = Q.find(d => d.year === 2024);
  const rows = [['高级职称（副高及以上）', 'senior'], ['未定职级', 'untitled'], ['研究生学历', 'postgrad'], ['专科及以下学历', 'subba']]
    .map(([lab, k]) => ({ lab, vals: [{ v: q17[k], color: css('--gh'), name: '2017' }, { v: q24[k], color: css('--sv'), name: '2024' }] }));
  hbars('c-tq', { rows, xmax: .3, xfmt: t => (t * 100).toFixed(0) + '%', vfmt: v => pct(v), rh: 44, lpad: 150, rpad: 56 });
  drawRet(); drawDual();
}
const RET = D.retention; let retSel = '河南';
(() => { const sel = document.getElementById('sel-ret'); const regs = [...new Set(RET.map(d => d.region))];
  sel.innerHTML = regs.map(r => `<option${r === retSel ? ' selected' : ''}>${r}</option>`).join(''); sel.addEventListener('change', e => { retSel = e.target.value; drawRet(); }); })();
function drawRet() { const yrs = [...new Set(RET.map(d => d.year))].sort();
  const med = yrs.map(y => { const v = RET.filter(d => d.year === y).map(d => d.retention_g12).sort((a, b) => a - b); return [y, (v[15] + v[15]) / 2]; });
  const sel = RET.filter(d => d.region === retSel).map(d => [d.year, d.retention_g12]);
  lineChart('c-ret', { series: [{ name: '31 省中位数', color: css('--ink'), pts: med, dots: false }, { name: retSel, color: css('--vu'), pts: sel, r: 3.4 }],
    ymin: .68, ymax: 1.03, xmin: 2017.6, xmax: 2024.4, xticks: yrs, yfmt: v => (v * 100).toFixed(0) + '%', tfmt: v => pct(v), hlines: [[1]],
    extra: [(svg, X, Y) => RET.forEach(d => { if (d.region === retSel) return; const c = el('circle', { cx: X(d.year) + ((d.region.charCodeAt(0) % 9) - 4) * 2, cy: Y(d.retention_g12), r: 2.3, fill: css('--gh'), opacity: .45 }, svg); })], label: '巩固率' });
}
function drawDual() { const { svg, W, H } = frame('c-dual', 300); const m = { t: 10, r: 14, b: 34, l: 44 }; const P = D.dual;
  const xlo = Math.log10(3), xhi = Math.log10(70), X = v => m.l + (Math.log10(v) - xlo) / (xhi - xlo) * (W - m.l - m.r), Y = v => H - m.b - (v - 6) / (46 - 6) * (H - m.t - m.b);
  [3, 5, 10, 20, 50].forEach(t => { el('line', { x1: X(t), x2: X(t), y1: m.t, y2: H - m.b, stroke: css('--rule') }, svg); el('text', { x: X(t), y: H - 18, 'text-anchor': 'middle' }, svg).textContent = t; });
  [10, 20, 30, 40].forEach(t => { el('line', { x1: m.l, x2: W - m.r, y1: Y(t), y2: Y(t), stroke: css('--rule') }, svg); el('text', { x: m.l - 6, y: Y(t) + 4, 'text-anchor': 'end' }, svg).textContent = t; });
  el('text', { x: (W + m.l) / 2, y: H - 3, 'text-anchor': 'middle' }, svg).textContent = '中职生均设备值（千元，对数轴）';
  const med = a => { const s = a.slice().sort((x, y) => x - y); return (s[15]); };
  const em = med(P.map(d => d.equip)), sm = med(P.map(d => d.st));
  el('line', { x1: X(em), x2: X(em), y1: m.t, y2: H - m.b, stroke: css('--muted'), 'stroke-dasharray': '3 3' }, svg); el('line', { x1: m.l, x2: W - m.r, y1: Y(sm), y2: Y(sm), stroke: css('--muted'), 'stroke-dasharray': '3 3' }, svg);
  const QC = { '双短板': '--vu', '设备短板': '--hv', '师资短板': '--extra', '相对充足': '--sv' };
  P.slice().sort((a, b) => b.students - a.students).forEach(d => { const c = el('circle', { cx: X(d.equip), cy: Y(d.st), r: 3 + Math.sqrt(d.students) * .9, fill: css(QC[d.quad]), 'fill-opacity': .75, stroke: css('--surface'), 'stroke-width': 1 }, svg);
    if (['河南', '贵州', '青海', '北京', '上海', '海南', '吉林'].includes(d.region)) el('text', { x: X(d.equip) + 7, y: Y(d.st) - 6, style: `fill:var(--ink);font-weight:${d.region === '河南' ? 700 : 400}` }, svg).textContent = d.region;
    c.addEventListener('pointermove', ev => showTip(`<b>${d.region}</b> · ${d.quad}<div>生均设备 <span class="mono">${fmt(d.equip, 1)} 千元</span></div><div>生师比 <span class="mono">${fmt(d.st, 1)}</span></div><div>在校生 <span class="mono">${fmt(d.students, 1)} 万</span></div>`, ev)); c.addEventListener('pointerleave', hideTip); });
  el('text', { x: m.l + 4, y: m.t + 12, style: 'fill:var(--vu);font-weight:700' }, svg).textContent = '双短板区（左上）';
}

/* ---------- 06 出口 ---------- */
function drawExit() {
  lineChart('c-trans', { series: [{ name: '普高招生', color: css('--gh'), pts: NAT.map(d => [d.year, d.gh_enroll / d.junior_grad]) },
      { name: '中职（含技工）招生', color: css('--tech'), pts: NAT.map(d => [d.year, d.transition_incl]) }],
    ymin: .25, ymax: .7, xmin: 2012, xmax: 2025, yfmt: v => (v * 100).toFixed(0) + '%', tfmt: v => pct(v), label: '初中后去向' });
  vbar('c-zsb', { items: D.progression.map(d => ({ x: d.year, v: d.zsb_rate, extra: `<div>专升本招生 <span class="mono">${fmt(d.zsb, 2)} 万</span></div><div>高职毕业生 <span class="mono">${fmt(d.hv_grad, 1)} 万</span></div>` })),
    ymax: .22, color: css('--hv'), yfmt: t => (t * 100).toFixed(0) + '%', lfmt: v => pct(v), name: '专升本比例' });
  vbar('c-vu', { items: D.vu_share.map(d => ({ x: d.year, v: d.vu_share })), ymax: .12, color: css('--vu'), yfmt: t => (t * 100).toFixed(0) + '%', lfmt: v => pct(v), name: '职业本科占比',
    target: { v: .10, label: '2025 年目标 ≥10%' } });
  const Wg = k => D.wages.filter(d => d.indicator === k).map(d => [d.year, d.value]);
  lineChart('c-wage', { series: [{ name: '高职起薪', color: css('--hv'), pts: Wg('hv_start_wage') }, { name: '本科起薪', color: css('--sv'), pts: Wg('ug_start_wage') }, { name: '农民工月均收入', color: css('--gh'), pts: Wg('migrant_monthly_income') }],
    ymin: 2400, ymax: 6500, xmin: 2012, xmax: 2025, tfmt: v => fmt(v, 0) + ' 元', yfmt: v => v.toLocaleString(), label: '起薪' });
  hbars('c-emp', { rows: [
      { lab: '中职就业率（含升学）', vals: [{ v: 96, color: css('--tech'), note: '2021，教育部' }] },
      { lab: '高职就业率', vals: [{ v: 91, color: css('--tech'), note: '2021，教育部' }] },
      { lab: '中职就业对口度', vals: [{ v: 75.14, color: css('--extra'), note: '2022 届，质量年报' }] },
      { lab: '高职就业对口度', vals: [{ v: 70.56, color: css('--extra'), note: '2022 届，质量年报' }] },
      { lab: '高职起薪＜6000 元占比', vals: [{ v: 81.7, color: css('--hv'), note: '2023 届，麦可思' }] },
      { lab: '本科起薪＜6000 元占比', vals: [{ v: 57.8, color: css('--hv'), note: '2023 届，麦可思' }] }],
    xmax: 100, xfmt: t => t + '%', vfmt: v => v + '%', rh: 26, lpad: 150, rpad: 150 });
}

/* ---------- 07 河南 ---------- */
function drawHenan() {
  const C = D.henan_cmp;
  lineChart('c-hn-share', { series: [{ name: '河南', color: css('--vu'), pts: C.map(d => [d.year, d.h_share]) }, { name: '全国', color: css('--gh'), pts: C.map(d => [d.year, d.n_share]) }],
    ymin: .28, ymax: .46, xmin: 2017, xmax: 2025, yfmt: v => (v * 100).toFixed(0) + '%', tfmt: v => pct(v), label: '河南中职份额' });
  // 百分位哑铃图 / percentile dumbbell
  const LAB = { vg_ratio_enroll: '中职招生比例', sv_transition: '中职分流率', hv_per_10k: '高职密度', sv_equip_per_stu: '生均设备值', sv_stu_teacher: '生师比（越高越差）',
    ext_teacher_ratio: '校外/行业教师比', cert_rate: '毕业生获证率', retention_g12: '一→二年级巩固率', postgrad_share: '教师研究生比例', gdp_pc: '人均 GDP' };
  const host = document.getElementById('c-hn-rank'); host.innerHTML = ''; const W = Math.max(300, host.clientWidth), rh = 24, m = { t: 6, r: 16, b: 24, l: 130 }, keys = Object.keys(LAB), H = m.t + m.b + rh * keys.length;
  const svg = el('svg', { viewBox: `0 0 ${W} ${H}`, role: 'img', 'aria-label': '河南百分位' }, host); const X = v => m.l + v * (W - m.l - m.r);
  el('rect', { x: X(0), y: m.t, width: X(1 / 3) - X(0), height: H - m.t - m.b, fill: css('--soft') }, svg);
  [0, .25, .5, .75, 1].forEach(t => { el('line', { x1: X(t), x2: X(t), y1: m.t, y2: H - m.b, stroke: css('--rule') }, svg); el('text', { x: X(t), y: H - 8, 'text-anchor': 'middle' }, svg).textContent = t * 100 + '%'; });
  keys.forEach((k, i) => { const a = D.henan_rank.find(d => d.var === k && d.year === 2018), b = D.henan_rank.find(d => d.var === k && d.year === 2024); const y = m.t + (i + .5) * rh;
    el('text', { x: m.l - 8, y: y + 4, 'text-anchor': 'end', style: 'fill:var(--ink)' }, svg).textContent = LAB[k];
    el('line', { x1: X(a.pr), x2: X(b.pr), y1: y, y2: y, stroke: css('--gh'), 'stroke-width': 2 }, svg);
    el('circle', { cx: X(a.pr), cy: y, r: 4.5, fill: css('--gh') }, svg); const c = el('circle', { cx: X(b.pr), cy: y, r: 5, fill: css('--vu') }, svg);
    c.addEventListener('pointermove', ev => showTip(`<b>${LAB[k]}</b><div>2018 百分位 <span class="mono">${pct(a.pr, 0)}</span>（${fmt(a.val, 3)}）</div><div>2024 百分位 <span class="mono">${pct(b.pr, 0)}</span>（${fmt(b.val, 3)}）</div>`, ev)); c.addEventListener('pointerleave', hideTip); });
  stackBars('c-hn-lmdi', D.henan_lmdi, [['cohort', '--gh'], ['rate', '--vu']], { lo: -10, hi: 6, h: 240 });
  const n25 = NAT.find(d => d.year === 2025).junior_grad;
  const natIdx = [...NAT.filter(d => d.year >= 2017).map(d => [d.year, d.junior_grad / n25]), ...[...new Map(D.proj_sv.map(d => [d.year, d.junior])).entries()].filter(([y]) => y <= 2040).map(([y, j]) => [y, j / n25])];
  lineChart('c-hn-proj', { series: [{ name: '全国', color: css('--gh'), pts: natIdx, dots: false }, { name: '河南', color: css('--vu'), pts: D.henan_proj.map(d => [d.year, d.idx]) }],
    ymin: .2, ymax: 1.25, xmin: 2017, xmax: 2040, hlines: [[1]], bands: [[2025.5, 2040, css('--soft'), .9]], tfmt: v => v.toFixed(2), label: '初中毕业生指数' });
  const HE = D.henan.filter(d => d.hv_enroll_zk != null);
  const host2 = document.getElementById('c-hn-he'); host2.innerHTML = ''; const W2 = Math.max(300, host2.clientWidth), H2 = 240, m2 = { t: 22, r: 10, b: 26, l: 40 };
  const svg2 = el('svg', { viewBox: `0 0 ${W2} ${H2}`, role: 'img', 'aria-label': '河南高等教育招生' }, host2); const gw = (W2 - m2.l - m2.r) / HE.length, Y2 = v => H2 - m2.b - v / 65 * (H2 - m2.t - m2.b);
  [0, 20, 40, 60].forEach(t => { el('line', { x1: m2.l, x2: W2 - m2.r, y1: Y2(t), y2: Y2(t), stroke: css('--rule') }, svg2); el('text', { x: m2.l - 6, y: Y2(t) + 4, 'text-anchor': 'end' }, svg2).textContent = t; });
  HE.forEach((d, i) => { const x0 = m2.l + i * gw + gw * .14, bw = gw * .34;
    [[d.ug_enroll, '--sv'], [d.hv_enroll_zk, '--hv']].forEach(([v, c], j) => { const r = el('rect', { x: x0 + j * bw, y: Y2(v), width: bw - 1, height: Y2(0) - Y2(v), fill: css(c), rx: 1.5 }, svg2);
      r.addEventListener('pointermove', ev => showTip(`<b>${d.year}</b><div>${j ? '高职（专科）' : '本科'}：<span class="mono">${fmt(v, 2)} 万</span></div><div>毛入学率 <span class="mono">${d.ger_higher}%</span></div>`, ev)); r.addEventListener('pointerleave', hideTip); });
    el('text', { x: x0 + bw, y: H2 - 8, 'text-anchor': 'middle' }, svg2).textContent = d.year;
    el('text', { x: x0 + bw, y: 12, 'text-anchor': 'middle', style: 'font-size:10px' }, svg2).textContent = Math.round(d.ger_higher) + '%'; });
  el('text', { x: m2.l - 4, y: 12, 'text-anchor': 'end', style: 'font-size:10px' }, svg2).textContent = '毛入学率';
  // 表格 / comparison table
  const hp = PANEL.filter(d => d.region === '河南' && d.year === 2024)[0]; const tot = PANEL.filter(d => d.year === 2024);
  const nat = { equip: tot.reduce((a, d) => a + d.sv_equip_per_stu * d.sv_students, 0) / tot.reduce((a, d) => a + d.sv_students, 0),
    st: tot.reduce((a, d) => a + d.sv_students, 0) / tot.reduce((a, d) => a + d.sv_students / d.sv_stu_teacher, 0) };
  const hr = D.retention.find(d => d.region === '河南' && d.year === 2024).retention_g12;
  const qn = D.quality.find(d => d.year === 2024);
  document.getElementById('t-hn').innerHTML = `<thead><tr><th>指标（2024，教育部口径）</th><th>河南</th><th>全国</th></tr></thead><tbody>
    <tr><td>中职占高中阶段招生</td><td class="mono">${pct(hp.vg_ratio_enroll)}</td><td class="mono">${pct(NAT.find(d => d.year === 2024).share_sv_moe)}</td></tr>
    <tr><td>中职在校生（万人）</td><td class="mono">${fmt(hp.sv_students / 1e4, 1)}</td><td class="mono">${fmt(tot.reduce((a, d) => a + d.sv_students, 0) / 1e4, 1)}</td></tr>
    <tr><td>中职生均设备值（元）</td><td class="mono">${fmt(hp.sv_equip_per_stu, 0)}</td><td class="mono">${fmt(nat.equip, 0)}</td></tr>
    <tr><td>中职生师比</td><td class="mono">${fmt(hp.sv_stu_teacher, 1)}</td><td class="mono">${fmt(nat.st, 1)}</td></tr>
    <tr><td>一→二年级巩固率</td><td class="mono">${pct(hr)}</td><td class="mono">${pct(qn.ret12)}</td></tr>
    <tr><td>每万人高职在校生</td><td class="mono">${fmt(hp.hv_per_10k, 0)}</td><td class="mono">${fmt(tot.reduce((a, d) => a + d.hv_per_10k * d.pop_10k, 0) / tot.reduce((a, d) => a + d.pop_10k, 0), 0)}</td></tr>
    <tr><td>人均 GDP（元）</td><td class="mono">${fmt(hp.gdp_pc, 0)}</td><td class="mono">—</td></tr></tbody>`;
}
