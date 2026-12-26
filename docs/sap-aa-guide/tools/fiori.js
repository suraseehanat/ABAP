// Renders a YAML spec into a simulated SAP Fiori page (hand-drawn HTML and icons; colours from SAP's open Horizon theme, no SAP logo, font or icon).
const { esc, mark } = require('./sapgui');
const ic = (d, c = '#131e29', w = 1.4) => `<svg class="fi-i" viewBox="0 0 16 16" fill="none" stroke="${c}" stroke-width="${w}" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">${d}</svg>`;
const B = '#0064d9', M = '#556b82';
const I = {
  back: ic('<path d="M10 3L5 8l5 5"/>', '#131e29', 1.6), nav: ic('<path d="M6 3l5 5-5 5"/>', M, 1.6), down: ic('<path d="M4 6.5l4 4 4-4"/>', '#131e29', 1.5),
  home: ic('<path d="M2.5 7.5L8 3l5.5 4.5M4 6.8v6h8v-6M6.8 12.8V9.4h2.4v3.4"/>', '#fff'),
  find: ic('<circle cx="7" cy="7" r="4.2"/><path d="M10.2 10.2l3.3 3.3"/>'), bell: ic('<path d="M3.5 11.5h9l-1.2-1.8V7a3.3 3.3 0 0 0-6.6 0v2.7zM6.8 13.3h2.4"/>'),
  vh: ic('<rect x="5.5" y="2.5" width="8" height="8" rx="1.4"/><path d="M10.5 10.5v2a1 1 0 0 1-1 1h-6a1 1 0 0 1-1-1v-6a1 1 0 0 1 1-1h2"/>', B),
  date: ic('<rect x="2.5" y="3.5" width="11" height="10" rx="1.4"/><path d="M2.5 6.5h11M5.5 2.2v2.4M10.5 2.2v2.4"/>', B),
  gear: ic('<circle cx="8" cy="8" r="1.6"/><circle cx="8" cy="8" r="4.2"/><path d="M8 1.8v2M8 12.2v2M1.8 8h2M12.2 8h2M3.6 3.6L5 5M11 11l1.4 1.4M12.4 3.6L11 5M5 11l-1.4 1.4"/>', B),
  sheet: ic('<path d="M9.5 2.5h-6v11h9v-8zM9.5 2.5v3h3M5.6 8l3.2 3.6M8.8 8l-3.2 3.6"/>', B),
  box: '<svg class="fi-ph" viewBox="0 0 48 48" fill="none" stroke="#0064d9" stroke-width="2" stroke-linejoin="round" aria-hidden="true"><path d="M24 9l14 7v16l-14 7-14-7V16zM10 16l14 7 14-7M24 23v16"/></svg>',
};
const ST = { S: ['ok', '✓'], W: ['wa', '!'], E: ['er', '✕'], I: ['in', 'i'] }, st = k => { if (!ST[k]) throw new Error('k must be S/W/E/I, not ' + k); return ST[k]; };
const dot = k => `<i class="fi-dot ${st(k)[0]}">${st(k)[1]}</i>`;
const keys = (o, ok, what) => { for (const k of Object.keys(o || {})) if (!ok.includes(k)) throw new Error(`unknown key "${k}" in ${what}`); return o; };
const btn = b => { const o = typeof b === 'string' ? { t: b } : keys(b, ['t', 'n', 'e', 'line', 'icon', 'k', 'on'], 'a button'); return `<span class="fi-b${o.e ? ' e' : o.line ? ' l' : ''}${o.on ? ' on' : ''}${o.k ? ' ' + st(o.k)[0] : ''}">${o.icon ? I[o.icon] : ''}${o.t ? esc(o.t) : ''}</span>${mark(o.n)}`; };

function field(f) {
  keys(f, ['l', 'v', 'd', 'w', 'vh', 'sel', 'date', 'req', 'ro', 'hot', 'cb', 'rb', 'n', 'k', 'err'], 'a field');
  const lab = `<span class="fi-l">${esc(f.l)}:${f.req ? '<em>*</em>' : ''}</span>`;
  if (f.cb !== undefined) return `<div class="fi-f">${lab}<span class="fi-ro"><i class="fi-cb">${f.cb ? '✓' : ''}</i>${mark(f.n)}</span></div>`;
  if (f.rb !== undefined) return `<div class="fi-f">${lab}<span class="fi-ro"><i class="fi-cb rb">${f.rb ? '●' : ''}</i>${mark(f.n)}</span></div>`;
  if (f.ro) return `<div class="fi-f">${lab}<span class="fi-ro${f.k ? ' ' + st(f.k)[0] : ''}">${esc(f.v ?? '–')}${f.d ? ` <span class="fi-d">(${esc(f.d)})</span>` : ''}${mark(f.n)}</span></div>`;
  const icon = f.vh ? I.vh : f.sel ? I.down : f.date ? I.date : '';
  return `<div class="fi-f">${lab}<span class="fi-r"><span class="fi-in${f.hot ? ' hot' : ''}${f.err ? ' er' : ''}" style="width:${(f.w || Math.max(9, String(f.v ?? '').length + 1)) + (icon ? 3 : 1)}ch"><span>${esc(f.v ?? '')}</span>${icon}</span>${f.d ? `<span class="fi-d">${esc(f.d)}</span>` : ''}${mark(f.n)}</span>${f.err ? `<span class="fi-e">${esc(f.err)}</span>` : ''}</div>`;
}
const form = (fs, cols = 3) => `<div class="fi-g" style="grid-template-columns:repeat(${cols},minmax(0,1fr))">${fs.map(field).join('')}</div>`;
const bar = b => `<span class="fi-bar">${b.map(x => `<i class="${x.k ? st(x.k)[0] : ''}" style="width:${x.w}%"></i>`).join('')}</span>`;
function cell(c) {
  if (typeof c !== 'object' || c === null) return esc(c);
  keys(c, ['v', 's', 'k', 'link', 'n', 'bar', 'in', 'vh', 'cb', 'w', 'b'], 'a table cell');
  if (c.b !== undefined) return btn({ t: c.b, line: true, n: c.n });
  if (c.bar) return bar(c.bar) + mark(c.n);
  if (c.cb !== undefined) return `<i class="fi-cb">${c.cb ? '✓' : ''}</i>${mark(c.n)}`;
  if (c.in !== undefined) return `<span class="fi-in" style="width:${(c.w || String(c.in).length + 2) + (c.vh ? 2 : 0)}ch"><span>${esc(c.in)}</span>${c.vh ? I.vh : ''}</span>${mark(c.n)}`;
  return `${c.k ? `<span class="fi-k ${st(c.k)[0]}">${esc(c.v)}</span>` : c.link ? `<span class="fi-a">${esc(c.v)}</span>` : esc(c.v)}${mark(c.n)}${c.s ? `<small>${esc(c.s)}</small>` : ''}`;
}
function table(t) {
  keys(t, ['title', 'actions', 'cols', 'rows', 'sel', 'nav', 'n'], 'table');
  const cols = t.cols.map(c => typeof c === 'string' ? { h: c } : keys(c, ['h', 'r', 'w', 'n'], 'a column'));
  const rows = t.rows.map(r => Array.isArray(r) ? { c: r } : keys(r, ['c', 'on', 'n'], 'a row'));
  for (const r of rows) if (r.c.length !== cols.length) throw new Error(`a row has ${r.c.length} cells but the table has ${cols.length} columns`);
  return `${t.title || t.actions ? `<div class="fi-th"><b>${esc(t.title || '')}</b>${mark(t.n)}<span class="r">${(t.actions || []).map(btn).join('')}</span></div>` : ''}<table class="fi-t"><thead><tr>${t.sel ? '<th class="c"><i class="fi-cb"></i></th>' : ''}${cols.map(c => `<th${c.r ? ' class="num"' : ''}${c.w ? ` style="width:${c.w}ch"` : ''}>${esc(c.h)}${mark(c.n)}</th>`).join('')}${t.nav ? '<th class="c"></th>' : ''}</tr></thead><tbody>${rows.map(r => `<tr${r.on ? ' class="on"' : ''}>${t.sel ? `<td class="c"><i class="fi-cb">${r.on ? '✓' : ''}</i></td>` : ''}${r.c.map((c, j) => `<td${cols[j].r ? ' class="num"' : ''}>${cell(c)}</td>`).join('')}${t.nav ? `<td class="c">${I.nav}${mark(r.n)}</td>` : ''}</tr>`).join('')}</tbody></table>`;
}
// keep the value of a point clear of the line: below a low point, beside a point on a slope, above the rest
function lab(pts, i, base) {
  const p = pts[i], a = pts[i - 1], b = pts[i + 1], up = q => q && q.y < p.y;
  if ((up(a) || !a) && (up(b) || !b) && p.y + 14 > base) return `x="${p.x + 14}" y="${(p.y - 7).toFixed(1)}"`;   // would print over the axis label
  if ((up(a) || !a) && (up(b) || !b)) return `x="${p.x}" y="${(p.y + 14).toFixed(1)}"`;
  const dx = up(a) && b ? 15 : up(b) && a ? -15 : 0;
  return `x="${(p.x + dx).toFixed(1)}" y="${(p.y - 7).toFixed(1)}"`;
}
// points = [[label, value], ...] drawn as columns, or as one line when curve is true; line = a dashed threshold
function chart(c) {
  keys(c, ['title', 'points', 'curve', 'line', 'lineLabel', 'unit', 'n', 'h'], 'chart');
  const W = 620, H = c.h || 130, top = 20, base = H - 20, max = Math.max(...c.points.map(p => p[1]), c.line || 0) * 1.08 || 1, s = (W - 46) / c.points.length, y = v => base - (base - top) * v / max;
  const pts = c.points.map(([l, v], i) => ({ l, v, x: +(40 + s * (i + .5)).toFixed(1), y: +y(v).toFixed(1) })), w = +(s * .56).toFixed(1);
  const marks = c.curve ? `<path d="M${pts.map(p => p.x + ' ' + p.y).join('L')}" fill="none" stroke="#168eff" stroke-width="2"/>${pts.map(p => `<circle cx="${p.x}" cy="${p.y}" r="3.2" fill="#168eff"/>`).join('')}`
    : pts.map(p => `<rect x="${(p.x - w / 2).toFixed(1)}" y="${p.y}" width="${w}" height="${(base - p.y).toFixed(1)}" fill="#168eff"/>`).join('');
  return `<div class="fi-th"><b>${esc(c.title)}</b>${mark(c.n)}</div><svg class="fi-ch" viewBox="0 0 ${W} ${H}" role="img" aria-label="${esc(c.title)}"><path d="M40 ${base}H${W}" stroke="#a8b3bd"/>${marks}${pts.map((p, i) => `<text x="${p.x}" y="${H - 6}">${esc(p.l)}</text><text ${c.curve ? lab(pts, i, base) : `x="${p.x}" y="${(p.y - 4).toFixed(1)}"`} class="v">${esc(p.v.toLocaleString('en-US'))}</text>`).join('')}${c.line ? `<path d="M40 ${y(c.line)}H${W}" stroke="#aa0808" stroke-dasharray="4 3"/><text x="${W}" y="${y(c.line) - 4}" class="l">${esc(c.lineLabel || '')}</text>` : ''}<text x="34" y="${base}" class="u">0</text>${c.unit ? `<text x="34" y="${top + 4}" class="u">${esc(c.unit)}</text>` : ''}</svg>`;
}
const card = h => `<div class="fi-cd">${h}</div>`;
const strip = s => `<div class="fi-sp ${st(s.k || 'I')[0]}">${dot(s.k || 'I')}<span>${esc(s.t)}${mark(s.n)}</span></div>`;
const tiles = ts => `<div class="fi-ts">${ts.map(t => { keys(t, ['t', 's', 'num', 'unit', 'n', 'k', 'on'], 'a tile'); return `<div class="fi-tl"><b>${esc(t.t)}${mark(t.n)}</b>${t.s ? `<span>${esc(t.s)}</span>` : ''}<p${t.k ? ` class="${st(t.k)[0]}"` : ''}>${t.num !== undefined ? esc(t.num) : I.box}${t.unit ? `<small>${esc(t.unit)}</small>` : ''}</p></div>`; }).join('')}</div>`;
const BODY = ['section', 'n', 'form', 'cols', 'group', 'table', 'chart', 'strip', 'tiles', 'text', 'body', 'cols2', 'items', 'bare'];
const body = (b, plain) => (b || []).map(x => {
  keys(x, BODY, 'a body block');
  const head = x.section !== undefined ? `<div class="fi-se">${esc(x.section)}${mark(x.n)}</div>` : '', grp = x.group ? `<div class="fi-gr">${esc(x.group)}${mark(x.section === undefined ? x.n : 0)}</div>` : '';
  if (x.strip) return strip(x.strip);
  if (x.tiles) return head + tiles(x.tiles);
  if (x.cols2) return head + card(`<div class="fi-2">${x.cols2.map(c => `<div>${body(c, true)}</div>`).join('')}</div>`);
  const inner = grp + (x.form ? form(x.form, x.cols) : '') + (x.table ? table(x.table) : '') + (x.chart ? chart(x.chart) : '') + (x.text ? `<p class="fi-p">${esc(x.text)}</p>` : '') + (x.items ? `<ul class="fi-ms">${x.items.map(m => `<li>${m.k ? dot(m.k) : ''}<span>${esc(m.t)}${mark(m.n)}${m.s ? `<small>${esc(m.s)}</small>` : ''}</span></li>`).join('')}</ul>` : '') + (x.body ? body(x.body, true) : '');
  return plain ? head + (inner ? `<div class="fi-pl">${inner}</div>` : '') : head + (inner ? card(inner) : '');
}).join('');
const dialog = (d, cls = '') => { keys(d, ['title', 'body', 'buttons', 'n'], 'dialog'); return `<div class="fi-dlg ${cls}"><div class="fi-dt">${esc(d.title)}${mark(d.n)}</div><div class="fi-db">${body(d.body, true)}</div>${d.buttons ? `<div class="fi-df">${d.buttons.map(btn).join('')}</div>` : ''}</div>`; };
const TOP = ['mock', 'phone', 'id', 'caption', 'app', 'appN', 'homeN', 'findN', 'bellN', 'userN', 'spaces', 'space', 'spaceN', 'header', 'variant', 'filters', 'filterActions', 'tabs', 'active', 'tabN', 'body', 'dialog', 'popover', 'footer', 'notes'];

module.exports = function fiori(s, fig) {
  if (!s) throw new Error('empty block'); keys(s, TOP, 'fiori'); if (!s.caption) throw new Error('caption required'); if (!s.app && !s.dialog) throw new Error('app or dialog required');
  const h = s.header && keys(s.header, ['title', 'sub', 'image', 'actions', 'facts', 'n', 'status', 'subN'], 'header'), f = s.footer && keys(s.footer, ['t', 'n', 'buttons', 'left'], 'footer');
  const win = s.app ? `<div class="fi-win"><div class="fi-sh">${s.spaces ? '' : I.back}<span class="fi-lg">${I.home}</span>${mark(s.homeN)}<b>${esc(s.app)}</b>${I.down}${mark(s.appN)}<span class="r">${I.find}${mark(s.findN)}${I.bell}${mark(s.bellN)}<span class="fi-av">${esc((fig.user || 'US').slice(0, 2))}</span>${mark(s.userN)}</span></div>
${s.spaces ? `<div class="fi-tb sp">${s.spaces.map((t, i) => `<span${i === (s.space || 0) ? ' class="on"' : ''}>${esc(t)}${i === (s.space || 0) ? mark(s.spaceN) : ''}</span>`).join('')}</div>` : ''}
${h || s.filters || s.variant ? `<div class="fi-oh">${s.variant ? `<div class="fi-va"><b>${esc(s.variant.t || s.variant)}</b>${I.down}${mark(s.variant.n)}</div>` : ''}${h ? `<div class="fi-tp">${h.image ? `<div class="fi-im">${I.box}</div>` : ''}<div><div class="fi-h">${esc(h.title)}${mark(h.n)}${h.status ? ` <span class="fi-k ${st(h.status.k || 'I')[0]}">${esc(h.status.t)}</span>${mark(h.status.n)}` : ''}</div>${h.sub ? `<div class="fi-d0">${esc(h.sub)}${mark(h.subN)}</div>` : ''}</div>${h.actions ? `<div class="fi-ac">${h.actions.map(btn).join('')}</div>` : ''}</div>${h.facts ? `<div class="fi-kp${h.image ? ' im' : ''}">${h.facts.map(x => { keys(x, ['l', 'v', 'k', 'n'], 'a header fact'); return `<div><span>${esc(x.l)}</span><p${x.k ? ` class="fi-k ${st(x.k)[0]}"` : ''}>${esc(x.v)}${mark(x.n)}</p></div>`; }).join('')}</div>` : ''}` : ''}${s.filters ? `<div class="fi-fb">${s.filters.map(field).join('')}<div class="fi-fa">${(s.filterActions || [{ t: 'Go', e: true }, 'Adapt Filters']).map(btn).join('')}</div></div>` : ''}${s.tabs ? `<div class="fi-tb">${s.tabs.map((t, i) => `<span${i === (s.active || 0) ? ' class="on"' : ''}>${esc(t.t || t)}${mark(t.n)}</span>`).join('')}</div>` : '<div class="fi-sp0"></div>'}</div>` : ''}
<div class="fi-ct">${body(s.body)}${s.dialog ? `<div class="fi-ov">${dialog(s.dialog)}</div>` : ''}</div>${s.popover ? `<div class="fi-po">${dialog(s.popover, 'po')}</div>` : ''}${f ? `<div class="fi-ft">${(f.left || []).map(btn).join('')}<span class="sp"></span>${f.t ? `<span class="fi-d0">${esc(f.t)}${mark(f.n)}</span>` : ''}${(f.buttons || []).map(btn).join('')}</div>` : ''}</div>` : `<div class="sg-solo">${dialog(s.dialog)}</div>`;
  const used = [...win.matchAll(/<b class="sg-n">(\d+)<\/b>/g)].map(m => +m[1]), n = (s.notes || []).length;
  for (let i = 1; i <= Math.max(n, ...used, 0); i++) { const k = used.filter(x => x === i).length; if (k !== 1 || i > n) fig.warn(`number ${i} is drawn ${k} time(s) and there are ${n} notes`); }
  const notes = n ? `<ol class="sg-notes">${s.notes.map(x => `<li>${fig.inline(x)}</li>`).join('')}</ol>` : '';
  return `<figure class="fig sg fi${s.mock ? ' mk' : ''}${s.phone ? ' ph' : ''}" id="fig-${fig.no}"><div class="scroll" tabindex="0" role="group" aria-label="${esc((s.mock ? 'ตัวอย่างหน้าจอ AMS: ' : 'หน้าจอ Fiori จำลอง: ') + (s.app || s.dialog.title))}">${win}</div><figcaption><b>รูปที่ ${fig.no}</b> ${fig.inline(s.caption)} <span class="sim">${s.mock ? 'ตัวอย่างหน้าจอ AMS ไม่ใช่จอ SAP' : 'หน้าจอจำลอง'}</span></figcaption>${notes}</figure>`;
};
