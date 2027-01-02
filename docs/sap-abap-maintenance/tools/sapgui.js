// Renders a YAML spec into a simulated SAP GUI window (hand-drawn HTML, no SAP assets).
const esc = s => String(s ?? '').replace(/[&<>"']/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]));
const ic = (d, c = '#5b6b7c') => `<svg class="ic" viewBox="0 0 16 16" fill="none" stroke="${c}" stroke-width="1.7" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">${d}</svg>`;
const I = {
  ok: ic('<circle cx="8" cy="8" r="6.4" fill="#3c9a3c" stroke="#2d7a2d"/><path d="M5 8.2l2.1 2.1L11 6" stroke="#fff"/>'),
  save: ic('<path d="M2.5 2.5h9l2 2v9h-11z" fill="#dbe7f3"/><path d="M5 2.5v4h5v-4M4.5 13.5v-4h7v4"/>', '#2f5f93'),
  back: ic('<circle cx="8" cy="8" r="6.4" fill="#3c9a3c" stroke="#2d7a2d"/><path d="M11 8H5M7.5 5.5L5 8l2.5 2.5" stroke="#fff"/>'),
  exit: ic('<circle cx="8" cy="8" r="6.4" fill="#e8b21c" stroke="#b98a0b"/><path d="M8 11V5M5.5 7.5L8 5l2.5 2.5" stroke="#fff"/>'),
  cancel: ic('<circle cx="8" cy="8" r="6.4" fill="#cf3b34" stroke="#a52a24"/><path d="M5.8 5.8l4.4 4.4M10.2 5.8l-4.4 4.4" stroke="#fff"/>'),
  print: ic('<path d="M4.5 6V2.5h7V6M4.5 11.5h-2V6h11v5.5h-2"/><path d="M4.5 9.5h7v4h-7z" fill="#fff"/>'),
  find: ic('<circle cx="6.8" cy="6.8" r="4"/><path d="M10 10l3.5 3.5"/>'),
  help: ic('<circle cx="8" cy="8" r="6.2" fill="#e9eff6"/><path d="M6.3 6.4c0-2.3 3.5-2.2 3.4 0 0 1.4-1.7 1.4-1.7 2.8M8 11.4v.1"/>', '#2f5f93'),
};
const MSG = { S: ['ok', '✓'], W: ['wa', '!'], E: ['er', '✕'], I: ['in', 'i'] };
const DEFAULT_MENU = ['Edit', 'Goto', 'System', 'Help'];   // book.yaml can set its own with menu:
const mark = n => n ? `<b class="sg-n">${esc(n)}</b>` : '';

function field(f) {
  if (typeof f === 'string') return `<span class="sg-txt">${esc(f)}</span>`;
  if (f.btn !== undefined) return `<span class="sg-f">${mark(f.n)}<span class="sg-btn">${esc(f.btn)}</span></span>`;
  if (f.cb !== undefined) return `<span class="sg-f">${mark(f.n)}<i class="sg-cb${f.ro ? ' ro' : ''}">${f.cb ? '✓' : ''}</i><span class="sg-cl">${esc(f.l)}</span></span>`;
  if (f.rb !== undefined) return `<span class="sg-f">${mark(f.n)}<i class="sg-rb${f.rb ? ' on' : ''}"></i><span class="sg-cl">${esc(f.l)}</span></span>`;
  if (f.t !== undefined) return `<span class="sg-txt">${mark(f.n)}${esc(f.t)}</span>`;
  const w = f.w || Math.max(4, String(f.v ?? '').length + 1);
  const lab = f.l !== undefined ? `<span class="sg-l${f.short ? ' s' : ''}">${esc(f.l)}</span>` : '';
  const val = f.v === undefined || f.v === null || f.v === '' ? (f.req ? '<i class="sg-req">☑</i>' : '&nbsp;') : esc(f.v);
  return `<span class="sg-f">${lab}<span class="sg-in${f.ro ? ' ro' : ''}${f.hot ? ' hot' : ''}" style="width:${w + 1}ch">${val}</span>${f.f4 ? '<i class="sg-f4" title="F4"></i>' : ''}${f.d ? `<span class="sg-d">${esc(f.d)}</span>` : ''}${mark(f.n)}</span>`;
}
const rows = rs => (rs || []).map(r => `<div class="sg-r">${(Array.isArray(r) ? r : [r]).map(field).join('')}</div>`).join('');
function table(t) {
  const cols = t.cols.map(c => typeof c === 'string' ? { h: c } : c);
  const cell = c => typeof c === 'object' && c !== null ? (c.cb !== undefined ? `<i class="sg-cb">${c.cb ? '✓' : ''}</i>${mark(c.n)}` : c.rb !== undefined ? `<i class="sg-rb${c.rb ? ' on' : ''}"></i>${mark(c.n)}` : `${esc(c.v)}${mark(c.n)}`) : esc(c);
  return `<table class="sg-t"><thead><tr>${t.sel === false ? '' : '<th class="sel"></th>'}${cols.map(c => `<th${c.r ? ' class="num"' : ''}${c.w ? ` style="width:${c.w}ch"` : ''}>${esc(c.h)}${mark(c.n)}</th>`).join('')}</tr></thead><tbody>${t.rows.map((r, i) => {
    const cells = Array.isArray(r) ? r : r.c, on = !Array.isArray(r) && r.sel;
    return `<tr class="${on ? 'on' : ''}">${t.sel === false ? '' : '<td class="sel"></td>'}${cells.map((c, j) => `<td${cols[j]?.r ? ' class="num"' : ''}>${cell(c)}</td>`).join('')}</tr>`;
  }).join('')}</tbody></table>`;
}
const KEYS = new Set(['group', 'n', 'rows', 'row', 'table', 'tree', 'text', 'cols2', 'body']);
function body(b) {
  return (b || []).map(x => {
    for (const k of Object.keys(x)) if (!KEYS.has(k)) throw new Error('sapgui: unknown key "' + k + '" in a body block');
    if (x.group !== undefined) return `<fieldset class="sg-g"><legend>${esc(x.group)}${mark(x.n)}</legend>${rows(x.rows)}${['row', 'cols2', 'table', 'tree', 'text'].filter(k => x[k]).map(k => body([{ [k]: x[k] }])).join('')}${x.body ? body(x.body) : ''}</fieldset>`;
    if (x.cols2) return `<div class="sg-2">${x.cols2.map(c => `<div>${body(c)}</div>`).join('')}</div>`;
    if (x.table) return table(x.table);
    if (x.row) return rows([x.row]);
    if (x.rows) return `<div class="sg-h">${rows(x.rows)}</div>`;
    if (x.tree) return `<ul class="sg-tree">${x.tree.map(n => { const o = typeof n === 'string' ? { t: n, i: 0 } : n; return `<li style="padding-left:${(o.i || 0) * 18}px"><i>${o.leaf ? '◦' : '▾'}</i>${esc(o.t)}${mark(o.n)}</li>`; }).join('')}</ul>`;
    if (x.text) return `<p class="sg-p">${esc(x.text)}</p>`;
    throw new Error('sapgui: unknown body block ' + JSON.stringify(x).slice(0, 120));
  }).join('');
}
const status = (s, sys) => {
  const m = s && s.t && MSG[s.k || 'S'];
  if (s && s.t && !m) throw new Error('sapgui: status.k must be S/W/E/I');
  return `<div class="sg-st"><span class="sg-msg ${m ? m[0] : ''}">${m ? `<i>${m[1]}</i>${esc(s.t)}${mark(s.n)}` : ''}</span><span class="sg-sys">${esc(sys || 'S4D (1) 100')}</span><span class="sg-sys">INS</span></div>`;
};
// a tab is a text or {t, n}
const tabs = (ts, on) => `<div class="sg-tabs">${ts.map((t, i) => { const o = typeof t === 'object' && t ? t : { t }; if (o.t === undefined) throw new Error('sapgui: a tab is a text or {t: text, n: number}'); return `<span class="${i === (on || 0) ? 'on' : ''}">${esc(o.t)}${mark(o.n)}</span>`; }).join('')}<span class="more">◂ ▸ ▾</span></div>`;
const dialog = d => `<div class="sg-dlg"><div class="sg-dt"><span>${esc(d.title)}</span><i>×</i></div><div class="sg-db">${d.tabs ? `${tabs(d.tabs, d.active)}<div class="sg-pane">${body(d.body)}</div>` : body(d.body)}</div>${d.buttons ? `<div class="sg-dfoot">${d.buttons.map(b => { const o = typeof b === 'string' ? { t: b } : b; return `<span class="sg-btn">${o.ok ? I.ok : ''}${o.cancel ? I.cancel : ''}${esc(o.t)}${mark(o.n)}</span>`; }).join('')}</div>` : ''}</div>`;

module.exports = function sapgui(s, fig) {
  if (!s || (!s.title && !s.dialog)) throw new Error('sapgui: title or dialog required');
  const win = s.title ? `<div class="sg-win">
<div class="sg-menu">${(s.menu || fig.menu || DEFAULT_MENU).map(m => `<span>${esc(m)}</span>`).join('')}</div>
<div class="sg-std">${I.ok}<span class="sg-cmd">${esc(s.tcode || '')}</span>${mark(s.tcodeN)}<i class="sep"></i>${I.save}${mark(s.saveN)}${I.back}${I.exit}${I.cancel}<i class="sep"></i>${I.print}${I.find}<i class="sep"></i>${I.help}</div>
<div class="sg-title">${esc(s.title)}</div>
${s.apptb ? `<div class="sg-app">${s.apptb.map(b => { const o = typeof b === 'string' ? { t: b } : b; return `<span>${esc(o.t)}${mark(o.n)}</span>`; }).join('')}</div>` : ''}
<div class="sg-body">${s.head ? `<div class="sg-hd">${body(s.head)}</div>` : ''}${s.tabs ? tabs(s.tabs, s.active) : ''}<div class="${s.tabs ? 'sg-pane' : 'sg-plain'}">${body(s.body)}</div>${s.dialog ? `<div class="sg-over">${dialog(s.dialog)}</div>` : ''}</div>
${status(s.status, s.sys || fig.sys)}</div>` : `<div class="sg-solo">${dialog(s.dialog)}</div>`;
  const got = [...win.matchAll(/<b class="sg-n">([^<]*)<\/b>/g)].map(m => m[1]), want = (s.notes || []).map((_, i) => String(i + 1));   // every number on the screen needs its note, and the other way round
  for (const n of want) if (!got.includes(n)) fig.warn?.(`note ${n} has no number on the screen (add n: ${n})`);
  for (const n of new Set(got)) if (!want.includes(n)) fig.warn?.(`number ${n} on the screen has no note`);
  const notes = s.notes ? `<ol class="sg-notes">${s.notes.map(n => `<li>${fig.inline(n)}</li>`).join('')}</ol>` : '';
  return `<figure class="fig sg" id="fig-${fig.no}"><div class="scroll" tabindex="0" role="group" aria-label="${esc('หน้าจอจำลอง: ' + (s.title || s.dialog.title))}">${win}</div><figcaption><b>รูปที่ ${fig.no}</b> ${fig.inline(s.caption || s.title || s.dialog.title)} <span class="sim">หน้าจอจำลอง</span></figcaption>${notes}</figure>`;
};
module.exports.esc = esc; module.exports.mark = mark;
