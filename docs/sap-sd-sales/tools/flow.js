// Grid-placed flow / table-relationship diagrams -> inline SVG.
// nodes: {id, at:[col,row], t, s?, k?, fields?:["*MATNR Material", ...], span?}  edges: [from,to,label?,{o,i,dash}]
const { esc } = require('./sapgui'), { words } = require('./thai');
const vis = s => [...String(s)].filter(c => !/[\u0E31\u0E34-\u0E3A\u0E47-\u0E4E\u200b]/.test(c)).length;
// width of a line in em, by kind of character; fit() gives the largest size up to fs that stays inside w
const em = s => [...String(s)].reduce((n, c) => n + (/[\u0E31\u0E34-\u0E3A\u0E47-\u0E4E\u200b]/.test(c) ? 0 : /[MW]/.test(c) ? 0.9 : /[A-Z_=]/.test(c) ? 0.68 : /[ .,:/|]/.test(c) ? 0.32 : /[\u0E00-\u0E7F]/.test(c) ? 0.6 : 0.58), 0);
const fit = (s, w, fs) => Math.max(10.5, Math.min(fs, Math.floor(w / em(s) * 10) / 10));
const K = { proc: ['#fff', '#14110f'], sap: ['#1d2bd8', '#1d2bd8', '#fff'], start: ['#14110f', '#14110f', '#fff'], doc: ['#eceefb', '#1d2bd8'], fi: ['#fff1e0', '#b45f06'], pp: ['#e8f4ea', '#2c7a3f'], sd: ['#f6eafa', '#7d3c98'], warn: ['#fdeaea', '#b3261e'], dec: ['#fffbe6', '#8a6d00'], table: ['#fff', '#14110f'], ext: ['#f2f3f5', '#6b7280'] };
function wrap(t, max) {
  const out = [];
  for (const para of String(t).split('\n')) {
    let l = '';
    for (const segment of words(para)) {
      if (vis(l + segment) > max && l.trim()) { out.push(l.trimEnd()); l = segment.trimStart(); } else l += segment;
    }
    out.push(l.trimEnd());
  }
  return out;
}
module.exports = function flow(s, fig) {
  const hl = (s.edges || []).filter(e => e[2]).length, FS = 13, LH = 18, SM = 13, SH = 17, CH = 7.2, cols = Math.max(...s.nodes.map(n => n.at[0] + (n.span || 1))), gapX = s.gapX ?? (hl ? (cols > 3 ? 84 : 96) : 48), gapY = s.gapY ?? 46, colW = s.colW ?? 152, cw = FS * 0.55;
  const ns = {}, rowH = [];
  for (const n of s.nodes) {
    if (ns[n.id]) throw new Error('flow: duplicate node ' + n.id);
    const w = colW * (n.span || 1) + gapX * ((n.span || 1) - 1), max = Math.floor((w - 20) / cw);
    const tl = wrap(n.t, Math.floor(max * 0.94)), sl = n.s ? wrap(n.s, max) : [], fl = (n.fields || []);
    const h = fl.length ? 14 + tl.length * LH + sl.length * SH + 8 + fl.length * 18 + 6 : 16 + tl.length * LH + sl.length * SH;
    ns[n.id] = { ...n, w, h: Math.max(h, 42), tl, sl, fl };
    rowH[n.at[1]] = Math.max(rowH[n.at[1]] || 0, ns[n.id].h);
  }
  for (let i = 0; i < rowH.length; i++) rowH[i] ??= 20;
  const Y = []; let y = 6; rowH.forEach((h, i) => { Y[i] = y; y += h + gapY; });
  const W = cols * colW + (cols - 1) * gapX + 12, H = y - gapY + 6;
  for (const n of Object.values(ns)) { n.x = 6 + n.at[0] * (colW + gapX); n.y = n.fl.length ? Y[n.at[1]] : Y[n.at[1]] + (rowH[n.at[1]] - n.h) / 2; }
  const id = 'a' + fig.no.replace(/\W/g, '_');
  const P = { r: n => [n.x + n.w, n.y + n.h / 2], l: n => [n.x, n.y + n.h / 2], t: n => [n.x + n.w / 2, n.y], b: n => [n.x + n.w / 2, n.y + n.h] };
  let eg = '', lg = '', x0 = 0, x1 = W;
  for (const [f, t, label, o = {}] of s.edges || []) {
    const a = ns[f], b = ns[t];
    if (!a || !b) throw new Error(`flow: edge ${f}->${t} names an unknown node`);
    const dc = b.at[0] - a.at[0], dr = b.at[1] - a.at[1];
    const out = o.o || (dr === 0 ? (dc > 0 ? 'r' : 'l') : dc === 0 || Math.abs(dr) >= 1 && dc === 0 ? (dr > 0 ? 'b' : 't') : dc > 0 ? 'r' : 'l');
    const inn = o.i || (dr === 0 ? (dc > 0 ? 'l' : 'r') : dc === 0 ? (dr > 0 ? 't' : 'b') : dc > 0 ? 'l' : 'r');
    const p = P[out](a), q = P[inn](b);
    if ('rl'.includes(out) && 'rl'.includes(inn) && out !== inn) { const lo = Math.max(a.y, b.y) + 10, hi = Math.min(a.y + a.h, b.y + b.h) - 10; if (lo < hi) p[1] = q[1] = Math.min(Math.max((p[1] + q[1]) / 2, lo), hi); }
    if ('tb'.includes(out) && 'tb'.includes(inn) && out !== inn) { const lo = Math.max(a.x, b.x) + 10, hi = Math.min(a.x + a.w, b.x + b.w) - 10; if (lo < hi) p[0] = q[0] = Math.min(Math.max((p[0] + q[0]) / 2, lo), hi); }
    const hz = c => c === 'r' || c === 'l';
    let pts;
    if (hz(out) && hz(inn)) { const m = out === inn ? (out === 'r' ? Math.max(p[0], q[0]) + 26 : Math.min(p[0], q[0]) - 26) : (inn === 'l' ? q[0] - gapX / 2 : q[0] + gapX / 2); pts = Math.abs(p[1] - q[1]) < 1 ? [p, q] : [p, [m, p[1]], [m, q[1]], q]; }
    else if (!hz(out) && !hz(inn)) { const m = inn === 't' ? q[1] - gapY / 2 : q[1] + gapY / 2; pts = Math.abs(p[0] - q[0]) < 1 ? [p, q] : [p, [p[0], m], [q[0], m], q]; }
    else pts = hz(out) ? [p, [q[0], p[1]], q] : [p, [p[0], q[1]], q];
    for (const [px] of pts) { x0 = Math.min(x0, px - 8); x1 = Math.max(x1, px + 8); } // loops outside the grid stay visible
    eg += `<polyline points="${pts.map(v => v.map(n => +n.toFixed(1)).join(',')).join(' ')}" fill="none" stroke="#4b5563" stroke-width="1.5"${o.dash ? ' stroke-dasharray="5 4"' : ''} marker-end="url(#${id})"/>`;
    for (const n of Object.values(ns)) for (let i = 1; i < pts.length; i++) { // an edge may not run through a box
      const [ax, y1] = pts[i - 1], [bx, y2] = pts[i], g = 3;
      if ((n === a && i === 1) || (n === b && i === pts.length - 1)) continue;
      if (Math.max(ax, bx) > n.x + g && Math.min(ax, bx) < n.x + n.w - g && Math.max(y1, y2) > n.y + g && Math.min(y1, y2) < n.y + n.h - g) { fig.warn?.('edge ' + f + '->' + t + ' runs through box ' + n.id + ' (move a node or set o/i sides)'); break; }
    }
    if (label) {
      let best = 0, bi = 0; for (let i = 1; i < pts.length; i++) { const d = Math.hypot(pts[i][0] - pts[i - 1][0], pts[i][1] - pts[i - 1][1]); if (d > best) { best = d; bi = i; } }
      const mx = (pts[bi][0] + pts[bi - 1][0]) / 2, my = (pts[bi][1] + pts[bi - 1][1]) / 2, flat = Math.abs(pts[bi][1] - pts[bi - 1][1]) < 1, ls = wrap(label, flat ? Math.max(6, Math.floor((best - 22) / CH)) : 18), lw = Math.max(...ls.map(vis)) * CH + 8, lh = ls.length * 15 + 4;
      for (const n of Object.values(ns)) if (mx + lw / 2 > n.x + 6 && mx - lw / 2 < n.x + n.w - 6 && my + lh / 2 > n.y + 5 && my - lh / 2 < n.y + n.h - 5) fig.warn?.('label on ' + f + '->' + t + ' covers box ' + n.id + ' (shorten it or raise gapX/gapY)');
      x0 = Math.min(x0, mx - lw / 2 - 4); x1 = Math.max(x1, mx + lw / 2 + 4);
      lg += `<rect x="${(mx - lw / 2).toFixed(1)}" y="${(my - lh / 2).toFixed(1)}" width="${lw.toFixed(1)}" height="${lh}" rx="3" fill="#fff" fill-opacity=".94"/>` + ls.map((l, i) => `<text x="${mx.toFixed(1)}" y="${(my - lh / 2 + 13 + i * 15).toFixed(1)}" font-size="${SM}" text-anchor="middle" fill="#374151">${esc(l)}</text>`).join('');
    }
  }
  const ng = Object.values(ns).map(n => {
    const [bg, st, fg = '#14110f'] = K[n.k || (n.fl.length ? 'table' : 'proc')] || (() => { throw new Error('flow: unknown k ' + n.k); })();
    const cx = n.x + n.w / 2; let g = `<rect x="${n.x}" y="${n.y.toFixed(1)}" width="${n.w}" height="${n.h}" rx="${n.k === 'start' ? 20 : n.k === 'dec' ? 14 : 4}" fill="${n.fl.length && fg === '#fff' ? '#fff' : bg}" stroke="${st}" stroke-width="1.4"/>`;
    if (n.fl.length) {
      const hh = 10 + n.tl.length * LH + n.sl.length * SH;
      g += `<path d="M${n.x} ${n.y + hh}V${n.y + 4}a4 4 0 0 1 4-4H${n.x + n.w - 4}a4 4 0 0 1 4 4V${n.y + hh}z" fill="${n.k && n.k !== 'table' ? st : '#14110f'}"/>`;
      n.tl.forEach((l, i) => g += `<text x="${n.x + 10}" y="${n.y + 19 + i * LH}" font-size="${fit(l, n.w - 18, FS)}" font-weight="700" fill="#fff">${esc(l)}</text>`);
      n.sl.forEach((l, i) => g += `<text x="${n.x + 10}" y="${n.y + 18 + n.tl.length * LH + i * SH - 1}" font-size="${fit(l, n.w - 18, SM)}" fill="#d7dae0">${esc(l)}</text>`);
      n.fl.forEach((f, i) => { const key = f.startsWith('*'); g += `<text x="${n.x + 10}" y="${n.y + hh + 17 + i * 18}" font-size="${fit(f, n.w - 18, SM)}"${key ? ' font-weight="700"' : ''} fill="${key ? '#1d2bd8' : '#14110f'}">${esc(key ? f.slice(1) : f)}</text>`; });
    } else {
      const th = n.tl.length * LH + n.sl.length * SH; let ty = n.y + (n.h - th) / 2 + 13.5;
      n.tl.forEach(l => { g += `<text x="${cx}" y="${ty.toFixed(1)}" font-size="${fit(l, n.w - 14, FS)}" font-weight="600" text-anchor="middle" fill="${fg}">${esc(l)}</text>`; ty += LH; });
      n.sl.forEach(l => { g += `<text x="${cx}" y="${(ty - 2).toFixed(1)}" font-size="${fit(l, n.w - 14, SM)}" text-anchor="middle" fill="${fg}" fill-opacity=".82">${esc(l)}</text>`; ty += SH; });
    }
    return g;
  }).join('');
  return `<figure class="fig fl" id="fig-${fig.no}"><div class="scroll" tabindex="0"><svg viewBox="${Math.floor(x0)} 0 ${Math.ceil(x1 - x0)} ${H.toFixed(0)}" width="${Math.ceil(x1 - x0)}" role="img" aria-label="${esc(s.caption)}"><defs><marker id="${id}" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0 0L10 5L0 10z" fill="#4b5563"/></marker></defs>${eg}${ng}${lg}</svg></div><figcaption><b>รูปที่ ${fig.no}</b> ${fig.inline(s.caption)}</figcaption></figure>`;
};
