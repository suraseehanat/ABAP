// node build.js [--only 03,04] [--no-pdf] [--draft] [--check]   content/*.md -> dist/index.html + dist/*.pdf
const fs = require('fs'), path = require('path'), yaml = require('js-yaml');
const MD = require('markdown-it'), attrs = require('markdown-it-attrs'), container = require('markdown-it-container');
const sapgui = require('./sapgui'), fiori = require('./fiori'), flow = require('./flow'), shot = require('./shot'), { esc } = sapgui, { nb } = require('./thai');
const MarkdownIt = MD.default || MD, attrsP = attrs.default || attrs, containerP = container.default || container;
const ROOT = path.join(__dirname, '..'), CONTENT = path.join(ROOT, 'content');
const arg = k => { const i = process.argv.indexOf(k); return i < 0 ? null : process.argv[i + 1] || ''; }, has = k => process.argv.includes(k);
const only = arg('--only')?.split(','), OUT = path.resolve(arg('--out') || path.join(ROOT, 'dist'));
const book = yaml.load(fs.readFileSync(path.join(CONTENT, 'book.yaml'), 'utf8'));
const srcDir = path.join(CONTENT, 'sources'), sources = {};   // sources/NN.yaml, one file per chapter, merged by key
for (const f of fs.existsSync(srcDir) ? fs.readdirSync(srcDir).filter(f => f.endsWith('.yaml')) : []) Object.assign(sources, yaml.load(fs.readFileSync(path.join(srcDir, f), 'utf8')) || {});
const cited = [], problems = [];
if (/@@|TODO/.test(JSON.stringify(book))) problems.push('book.yaml still has TODO values');
let ch = null, figN = 0, secN = 0;
const BOX = { tip: 'เคล็ดลับ', warn: 'ระวัง', note: 'หมายเหตุ', s4: 'S/4HANA ต่างจาก ECC', case: 'กรณีตัวอย่าง', check: 'เช็กลิสต์', dev: 'มุม ABAP' };
const md = new MarkdownIt({ html: false, linkify: true, typographer: false }).use(attrsP);
for (const [k, def] of Object.entries(BOX)) md.use(containerP, k, { render: (t, i) => t[i].nesting === 1 ? `<aside class="box ${k}"><p class="bt">${md.renderInline(t[i].info.trim().slice(k.length).trim() || def)}</p>\n` : '</aside>\n' });
// [@key] citations -> numbered links into the bibliography
md.inline.ruler.before('link', 'cite', (st, silent) => {
  const m = /^\[((?:@[\w.-]+)(?:\s*[;,]\s*@[\w.-]+)*)\]/.exec(st.src.slice(st.pos)); if (!m) return false;
  if (!silent) { const t = st.push('cite', '', 0); t.meta = m[1].split(/[;,]/).map(x => x.trim().slice(1)); }
  st.pos += m[0].length; return true;
});
md.renderer.rules.cite = (t, i) => '<sup class="ci">[' + t[i].meta.map(k => {
  if (!sources[k]) { problems.push(`${ch?.file}: unknown source @${k}`); return '?'; }
  if (!cited.includes(k)) cited.push(k); return `<a href="#src-${k}">${cited.indexOf(k) + 1}</a>`;
}).join(',') + ']</sup>';
md.renderer.rules.text = (t, i) => nb(t[i + 1]?.type === 'cite' ? t[i].content.replace(/ $/, '\u00a0') : t[i].content);   // a source number stays with its sentence
const inline = s => md.renderInline(String(s)), FIG = { sapgui, fiori, flow, shot };
// a figure with "id: name" can be linked from any chapter: [](#fig:name) prints as "รูปที่ 28-3"
const figName = {}, figLinks = h => h.replace(/<a href="#fig:([\w-]+)">.*?<\/a>/g, (_, k) => { if (!figName[k]) { problems.push(`unknown figure name #fig:${k}`); return '?'; } return `<a class="nb" href="#fig-${figName[k]}">รูปที่ ${figName[k]}</a>`; });
md.renderer.rules.fence = (t, i) => {
  const lang = t[i].info.trim().split(/\s+/)[0], src = t[i].content;
  if (FIG[lang]) {
    const line = (t[i].map?.[0] ?? 0) + 1, fig = { no: `${ch.no}-${++figN}`, inline, menu: book.menu, sys: book.system, user: book.user, warn: m => problems.push(`${ch.file}:${line}: ${lang} ${m}`) };
    try {
      const y = yaml.load(src), t = lang === 'sapgui' && String(y?.tcode || '').replace(/^\/[no]/, '');
      if (t && terms.tcode[t]) mention(t, 3);   // the section that shows the screen says more than one that names it in passing
      return FIG[lang](y, fig);
    }
    catch (e) { problems.push(`${ch.file}:${(t[i].map?.[0] ?? 0) + 1}: ${lang} ${e.message.split('\n')[0]}`); return `<pre class="err">${esc(e.message)}</pre>`; }
  }
  if (lang === 'index') return `<!--index:${src.trim()}:${ch.no}-->`;   // filled in when all chapters are rendered
  const file = t[i].info.trim().split(/\s+/)[1];   // ```abap path/to/file: the name is printed above the code
  return `${file ? `<p class="src-file"><code>${esc(file)}</code></p>` : ''}<pre class="code"><code>${esc(src)}</code></pre>`;
};
md.renderer.rules.table_open = () => '<div class="scroll tb"><table>\n';
md.renderer.rules.table_close = () => '</table></div>\n';
const heads = [];
// back-of-book index: every `code` in the text is remembered with the section it stands in (terms.json from make_terms.py says what it is)
const terms = JSON.parse(fs.readFileSync(path.join(__dirname, 'terms.json'), 'utf8')), refs = {};
const mention = (term, w) => { const h = heads.at(-1); if (h) { const r = refs[term] ??= {}; (r[h.id] ??= { no: h.no, n: 0 }).n += w; } };
let inHead = false;
const codes = s => { for (const c of new Set(s.match(/[A-Z][A-Z0-9_.-]*[A-Z0-9]/g) || [])) if (terms.tcode[c]) mention(c, 50); };   // a T-code in a heading stands there without backticks
md.renderer.rules.code_inline = (t, i, o, env, self) => {
  const c = t[i].content.trim().replace(/^\/n/, '');
  if (terms.tcode[c] || terms.msg[c] || terms.table[c] || /^[A-Z][A-Z0-9_]{2,15}-[A-Z][A-Z0-9_]{1,15}$/.test(c)) mention(c, inHead ? 50 : 1);
  if (/^[A-Z0-9+#][A-Z0-9+#_]{0,19} \d{3}$/.test(c) && !terms.msg[c]) problems.push(`${ch.file}: message ${c} is not in terms.json (wrong number, or run make_terms.py)`);
  return `<code${c.length <= 30 && (!/\s/.test(c) || /^[A-Z0-9+#][A-Z0-9+#_]{0,19} \d{3}$/.test(c)) ? ' class="nw"' : ''}${self.renderAttrs(t[i])}>${esc(t[i].content)}</code>`;
};
const INDEX = {
  messages: [terms.msg, 'ข้อความ', 'ข้อความจากระบบ'], tcodes: [terms.tcode, 'T-code', 'ชื่อในระบบ'], tables: [terms.table, 'ตาราง', 'ชื่อในระบบ'], fields: [null, 'ฟิลด์', ''],
};
function index(kind, home) {   // sections of the appendix the index stands in are left out: they only point back at the reader
  if (!INDEX[kind]) throw new Error('index: unknown kind ' + kind);
  const [names, h1, h2] = INDEX[kind], own = names ? Object.keys(names) : Object.keys(refs).filter(k => k.includes('-') && !terms.tcode[k]);
  const rows = own.filter(k => refs[k]).sort((a, b) => a < b ? -1 : 1).map(k => {
    const every = Object.entries(refs[k]).map(([id, r]) => ({ id, ...r })), away = every.filter(r => /^[1-9]/.test(r.no)), all = away.length ? away : every, top = Math.max(...all.map(r => r.n));
    const chap = r => String(r.no).split('.')[0], sum = {}, best = {}; for (const r of all) { sum[chap(r)] = (sum[chap(r)] || 0) + r.n; if (!best[chap(r)] || r.n > best[chap(r)].n) best[chap(r)] = r; }
    const keep = new Set([...all].sort((a, b) => (b.n >= 50) - (a.n >= 50) || (best[chap(b)] === b) - (best[chap(a)] === a) || sum[chap(b)] - sum[chap(a)] || b.n - a.n).slice(0, 7));   // seven sections in book order: first the best one of each chapter, chapters that say most about it first
    const at = all.filter(r => keep.has(r)).map(r => `<a href="#${r.id}">${r.n === top && all.length > 1 && top > 1 ? `<b>${r.no}</b>` : r.no}</a>`).join(', ');
    return names ? `<tr><td><code>${esc(k)}</code></td><td>${esc(names[k])}</td><td class="ix">${at}</td></tr>` : `<li><code>${esc(k)}</code> <span class="ix">${at}</span></li>`;
  });
  return names ? `<div class="scroll tb idx ${kind}"><table><thead><tr><th>${h1}</th><th>${h2}</th><th>อยู่ในหัวข้อ</th></tr></thead><tbody>${rows.join('')}</tbody></table></div>` : `<ul class="idx-f">${rows.join('')}</ul>`;
}
md.renderer.rules.heading_open = (t, i) => {
  const lv = +t[i].tag[1], text = t[i + 1].children.filter(c => c.type === 'text' || c.type === 'code_inline').map(c => c.content).join('');
  inHead = true;
  if (lv === 1) { heads.push({ lv, id: ch.id, text, no: ch.no }); codes(text); return `<h1><span class="cn">${esc(ch.label)}</span>`; }
  if (lv === 2) { const no = `${ch.no}.${++secN}`, id = `s${no.replace('.', '-')}`; heads.push({ lv, id, text, no }); codes(text); return `<h2 id="${id}"><span class="sn">${no}</span> `; }
  codes(text);
  return `<${t[i].tag}>`;
};
md.renderer.rules.heading_close = (t, i) => { inHead = false; return `</${t[i].tag}>\n`; };
const files = fs.readdirSync(CONTENT).filter(f => /^\d\d.*\.md$/.test(f)).sort();
let html = '';
for (const f of files) {
  const no = +f.slice(0, 2) >= 80 ? String.fromCharCode(65 + +f.slice(0, 2) - 80) : String(+f.slice(0, 2)); let n = 0;
  for (const m of fs.readFileSync(path.join(CONTENT, f), 'utf8').matchAll(/^```(\w+)[^\n]*\n([\s\S]*?)^```/gm)) if (FIG[m[1]]) { n++; const id = /^id: *([\w-]+)/m.exec(m[2]); if (id) { if (figName[id[1]]) problems.push(`${f}: figure name ${id[1]} is used twice`); figName[id[1]] = `${no}-${n}`; } }
}
let lastPart;
for (const f of files) {
  const raw = fs.readFileSync(path.join(CONTENT, f), 'utf8'), ap = +f.slice(0, 2) >= 80;
  const no = ap ? String.fromCharCode(65 + +f.slice(0, 2) - 80) : String(+f.slice(0, 2));
  ch = { file: f, no, id: `ch-${no.toLowerCase()}`, label: ap ? `ภาคผนวก ${no}` : no === '0' ? 'ก่อนเริ่ม' : `บทที่ ${no}` };
  if (only && !only.includes(f.slice(0, 2))) continue;
  figN = 0; secN = 0;
  const part = (book.parts || []).filter(p => p.start <= f.slice(0, 2)).pop();   // also when the first chapter of a part is not written yet
  if (part && part !== lastPart) { lastPart = part; heads.push({ lv: 0, id: `p-${part.start}`, text: part.title }); html += `<section class="part" id="p-${part.start}"><p>${esc(part.title)}</p><span>${esc(part.sub || '')}</span></section>`; }
  html += `<section class="ch" id="${ch.id}" style="page:${ch.id}">${md.render(raw)}</section>\n`;
}
html = figLinks(html.replace(/<!--index:(\w+):(\w+)-->/g, (_, k, home) => index(k, home)));
if (cited.length) {
  heads.push({ lv: 1, id: 'sources', text: 'แหล่งอ้างอิง', no: '' });
  html += `<section class="ch" id="sources" style="page:sources"><h1><span class="cn">ท้ายเล่ม</span>แหล่งอ้างอิง</h1><ol class="src">${cited.map(k => `<li id="src-${k}">${esc(sources[k].title)}${sources[k].via ? ` <em>(${esc(sources[k].via)})</em>` : ''}${sources[k].url ? `<br><a class="full" href="${esc(sources[k].url)}">${esc(sources[k].url)}</a>` : ''}</li>`).join('')}</ol></section>`;
}
if (problems.length) console.error('PROBLEMS\n' + problems.map(p => '  ' + p).join('\n'));
if (has('--check')) { console.log(JSON.stringify({ files: files.length, headings: heads.length, cited: cited.length, problems: problems.length })); process.exit(problems.length ? 1 : 0); }
const font = (pkg, sub, w) => `@font-face{font-family:"${pkg.startsWith('sarabun') ? 'Sarabun' : pkg.includes('mono') ? 'Plex Mono' : 'Plex Thai'}";font-weight:${w};font-display:swap;src:url(data:font/woff2;base64,${fs.readFileSync(path.join(__dirname, `node_modules/@fontsource/${pkg}/files/${pkg}-${sub}-${w}-normal.woff2`)).toString('base64')}) format("woff2");unicode-range:${sub === 'thai' ? 'U+02D7,U+0303,U+0331,U+0E01-0E5B,U+200C-200D,U+25CC' : 'U+0000-00FF,U+2000-206F,U+20AC,U+2122,U+2190-2193,U+2212'}}`;
const fonts = [['sarabun', 'thai', 400], ['sarabun', 'latin', 400], ['sarabun', 'thai', 700], ['sarabun', 'latin', 700], ['ibm-plex-sans-thai', 'thai', 600], ['ibm-plex-sans-thai', 'latin', 600], ['ibm-plex-mono', 'latin', 400]].map(a => font(...a)).join('\n');
// paper: each chapter prints on its own named page, so the footer can carry the chapter title
const cssStr = s => '"' + s.replace(/["\\]/g, '') + '"';
const pageCss = () => heads.filter(h => h.lv === 1).map(h => `@page ${h.id}{@bottom-left{content:${cssStr((h.no && h.no !== '0' ? (/\d/.test(h.no) ? 'บทที่ ' : 'ภาคผนวก ') + h.no + '  ' : '') + h.text)}}}`).join('\n');
const css = fs.readFileSync(path.join(__dirname, 'book.css'), 'utf8').replace('"@@FOOTER@@"', () => cssStr(book.footer || book.short)), js = fs.readFileSync(path.join(__dirname, 'book.js'), 'utf8');
const toc = pages => `<nav class="toc" id="toc" aria-label="สารบัญ"><h2 class="th">สารบัญ</h2>${heads.map(h => h.lv === 0 ? `<p class="tp"><a href="#${h.id}">${esc(h.text)}</a></p>` : `<a class="t${h.lv}" href="#${h.id}"><span class="tn">${esc(h.no)}</span><span class="tt">${nb(h.text)}</span>${pages ? `<span class="pg">${pages[h.id] ?? ''}</span>` : ''}</a>`).join('')}</nav>`;
const cover = () => { ch = { file: 'book.yaml', no: '0' }; return `<header class="cover"><div class="ct"><p class="k">${esc(book.kicker)}</p><h1>${esc(book.title)}</h1><p class="s">${nb(book.subtitle)}</p></div><div class="cv">${sapgui({ ...book.cover, caption: '-' }, { no: '0-0', inline, menu: book.menu, sys: book.system }).replace(/<figcaption>.*?<\/figcaption>/s, '')}</div><p class="cf">${esc(book.edition)}</p></header>`; };
// paper: keep the link but print only host and last path part
const shortLinks = h => h.replace(/(<a class="full" href="[^"]*">)https?:\/\/(?:www\.)?([^/<]+)\/[^<]*\/([^/<]+)<\/a>/g, '$1$2/…/$3</a>');
const HINT = esc('ค้นหาในเล่ม' + (book.hint ? ' เช่น ' + book.hint : ''));   // book.yaml hint: three words a reader would search for
const page = (print, pages) => `<!DOCTYPE html><html lang="th"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>${esc(book.short)}</title><meta name="claude:search" content="${esc(book.search)}"><style>${fonts}\n${css}${print ? pageCss() : ''}</style></head><body class="${print ? 'print' : 'web'}">${cover()}${print ? '' : '<div class="bar"><button id="tocbtn" type="button" aria-controls="toc" aria-expanded="false">สารบัญ</button><input id="q" type="search" placeholder="' + HINT + '" aria-label="ค้นหาในเล่ม"><output id="hits"></output></div>'}<div class="wrap">${toc(pages)}<main>${print ? shortLinks(html) : html}</main></div>${print ? '' : `<script>${js}</script>`}</body></html>`;
fs.mkdirSync(OUT, { recursive: true });
fs.writeFileSync(path.join(OUT, 'index.html'), page(false));
(async () => {
  if (!has('--no-pdf')) {
    const { chromium } = require('playwright'), tmp = path.join(OUT, '.print.html'), pdf = path.join(OUT, (book.file || 'book') + '.pdf');
    const b = await chromium.launch(), p = await b.newPage();
    const opt = { path: pdf, format: 'A4', printBackground: true, preferCSSPageSize: true, outline: true, tagged: true };
    // paper only: a tall figure that would leave a gap goes behind the next few blocks (floats.json, written by floats.py)
    const ff = arg('--floats') || path.join(__dirname, 'floats.json'), floats = fs.existsSync(ff) ? JSON.parse(fs.readFileSync(ff, 'utf8')) : {};
    const float = fl => {
      const UP = /ข้างบน|ด้านบน|รูปนี้|จอนี้|รูปที่แล้ว/, DOWN = /ใต้รูป|ข้างล่าง|ด้านล่าง|ถัดไป|ต่อไปนี้/, done = {};
      for (const [no, n] of Object.entries(fl)) {
        const el = document.getElementById('fig-' + no); if (!el || DOWN.test(el.textContent + (el.previousElementSibling?.textContent || ''))) continue;
        let t = el, k = 0;
        while (k < n) { let x = t.nextElementSibling; if (x?.matches('h3,h4')) x = x.nextElementSibling; if (!x || x.matches('h1,h2,figure') || UP.test(x.textContent)) break; t = x; k++; }
        if (k) { t.after(el); done[no] = k; }
      }
      return done;
    };
    const render = async pages => { fs.writeFileSync(tmp, page(true, pages)); await p.goto('file://' + tmp); await p.evaluate(() => document.fonts.ready); const done = await p.evaluate(float, floats); await p.pdf(opt); return done; };
    const done = await render({});
    if (has('--draft')) { console.log('floats ' + JSON.stringify(done)); await b.close(); fs.unlinkSync(tmp); process.exit(0); }
    const map = () => JSON.parse(require('child_process').execFileSync('python3', [path.join(__dirname, 'dests.py'), pdf], { maxBuffer: 1 << 26 }));
    let pages = map(); await render(pages);
    const again = map(); if (JSON.stringify(again) !== JSON.stringify(pages)) { await render(again); }
    await b.close(); fs.unlinkSync(tmp);
  }
  console.log(JSON.stringify({ files: files.length, headings: heads.length, cited: cited.length, problems: problems.length, htmlKB: Math.round(fs.statSync(path.join(OUT, 'index.html')).size / 1024) }));
  process.exit(problems.length ? 1 : 0);
})();
