// node build.js [--only 03,04] [--no-pdf] [--check]   content/*.md -> dist/index.html + dist/*.pdf
const fs = require('fs'), path = require('path'), yaml = require('js-yaml');
const MD = require('markdown-it'), attrs = require('markdown-it-attrs'), container = require('markdown-it-container');
const sapgui = require('./sapgui'), flow = require('./flow'), { esc } = sapgui;
const MarkdownIt = MD.default || MD, attrsP = attrs.default || attrs, containerP = container.default || container;
const ROOT = path.join(__dirname, '..'), CONTENT = path.join(ROOT, 'content');
const arg = k => { const i = process.argv.indexOf(k); return i < 0 ? null : process.argv[i + 1] || ''; }, has = k => process.argv.includes(k);
const only = arg('--only')?.split(','), OUT = arg('--out') || path.join(ROOT, 'dist');
const book = yaml.load(fs.readFileSync(path.join(CONTENT, 'book.yaml'), 'utf8'));
const srcDir = path.join(CONTENT, 'sources'), sources = {};   // sources/NN.yaml, one file per chapter, merged by key
for (const f of fs.existsSync(srcDir) ? fs.readdirSync(srcDir).filter(f => f.endsWith('.yaml')) : []) Object.assign(sources, yaml.load(fs.readFileSync(path.join(srcDir, f), 'utf8')) || {});
const cited = [], problems = [];
let ch = null, figN = 0, secN = 0;
const BOX = { tip: 'เคล็ดลับ', warn: 'ระวัง', note: 'หมายเหตุ', s4: 'S/4HANA ต่างจาก ECC', case: 'กรณีตัวอย่าง', check: 'เช็กลิสต์', dev: 'มุม ABAP' };
const md = new MarkdownIt({ html: false, linkify: true, typographer: false }).use(attrsP);
for (const [k, def] of Object.entries(BOX)) md.use(containerP, k, { render: (t, i) => t[i].nesting === 1 ? `<aside class="box ${k}"><p class="bt">${esc(t[i].info.trim().slice(k.length).trim() || def)}</p>\n` : '</aside>\n' });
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
const inline = s => md.renderInline(String(s));
md.renderer.rules.fence = (t, i) => {
  const lang = t[i].info.trim().split(/\s+/)[0], src = t[i].content;
  if (lang === 'sapgui' || lang === 'flow') {
    const line = (t[i].map?.[0] ?? 0) + 1, fig = { no: `${ch.no}-${++figN}`, inline, warn: m => problems.push(`${ch.file}:${line}: ${lang} ${m}`) };
    try { return (lang === 'flow' ? flow : sapgui)(yaml.load(src), fig); }
    catch (e) { problems.push(`${ch.file}:${(t[i].map?.[0] ?? 0) + 1}: ${lang} ${e.message.split('\n')[0]}`); return `<pre class="err">${esc(e.message)}</pre>`; }
  }
  return `<pre class="code"><code>${esc(src)}</code></pre>`;
};
md.renderer.rules.table_open = () => '<div class="scroll tb"><table>\n';
md.renderer.rules.table_close = () => '</table></div>\n';
const heads = [];
md.renderer.rules.heading_open = (t, i) => {
  const lv = +t[i].tag[1], text = t[i + 1].children.filter(c => c.type === 'text' || c.type === 'code_inline').map(c => c.content).join('');
  if (lv === 1) { heads.push({ lv, id: ch.id, text, no: ch.no }); return `<h1><span class="cn">${esc(ch.label)}</span>`; }
  if (lv === 2) { const no = `${ch.no}.${++secN}`, id = `s${no.replace('.', '-')}`; heads.push({ lv, id, text, no }); return `<h2 id="${id}"><span class="sn">${no}</span> `; }
  return `<${t[i].tag}>`;
};
const files = fs.readdirSync(CONTENT).filter(f => /^\d\d.*\.md$/.test(f)).sort();
let html = '';
for (const f of files) {
  const raw = fs.readFileSync(path.join(CONTENT, f), 'utf8'), ap = +f.slice(0, 2) >= 80;
  const no = ap ? String.fromCharCode(65 + +f.slice(0, 2) - 80) : String(+f.slice(0, 2));
  ch = { file: f, no, id: `ch-${no.toLowerCase()}`, label: ap ? `ภาคผนวก ${no}` : no === '0' ? 'ก่อนเริ่ม' : `บทที่ ${no}` };
  if (only && !only.includes(f.slice(0, 2))) continue;
  figN = 0; secN = 0;
  const part = (book.parts || []).find(p => p.start === f.slice(0, 2));
  if (part) { heads.push({ lv: 0, id: `p-${part.start}`, text: part.title }); html += `<section class="part" id="p-${part.start}"><p>${esc(part.title)}</p><span>${esc(part.sub || '')}</span></section>`; }
  html += `<section class="ch" id="${ch.id}">${md.render(raw)}</section>\n`;
}
if (cited.length) {
  heads.push({ lv: 1, id: 'sources', text: 'แหล่งอ้างอิง', no: '' });
  html += `<section class="ch" id="sources"><h1><span class="cn">ท้ายเล่ม</span>แหล่งอ้างอิง</h1><ol class="src">${cited.map(k => `<li id="src-${k}">${esc(sources[k].title)}${sources[k].via ? ` <em>(${esc(sources[k].via)})</em>` : ''}${sources[k].url ? `<br><a class="full" href="${esc(sources[k].url)}">${esc(sources[k].url)}</a>` : ''}</li>`).join('')}</ol></section>`;
}
if (problems.length) console.error('PROBLEMS\n' + problems.map(p => '  ' + p).join('\n'));
if (has('--check')) { console.log(JSON.stringify({ files: files.length, headings: heads.length, cited: cited.length, problems: problems.length })); process.exit(problems.length ? 1 : 0); }
const font = (pkg, sub, w) => `@font-face{font-family:"${pkg.startsWith('sarabun') ? 'Sarabun' : pkg.includes('mono') ? 'Plex Mono' : 'Plex Thai'}";font-weight:${w};font-display:swap;src:url(data:font/woff2;base64,${fs.readFileSync(path.join(__dirname, `node_modules/@fontsource/${pkg}/files/${pkg}-${sub}-${w}-normal.woff2`)).toString('base64')}) format("woff2");unicode-range:${sub === 'thai' ? 'U+02D7,U+0303,U+0331,U+0E01-0E5B,U+200C-200D,U+25CC' : 'U+0000-00FF,U+2000-206F,U+20AC,U+2122,U+2190-2193,U+2212'}}`;
const fonts = [['sarabun', 'thai', 400], ['sarabun', 'latin', 400], ['sarabun', 'thai', 700], ['sarabun', 'latin', 700], ['ibm-plex-sans-thai', 'thai', 600], ['ibm-plex-sans-thai', 'latin', 600], ['ibm-plex-mono', 'latin', 400]].map(a => font(...a)).join('\n');
const css = fs.readFileSync(path.join(__dirname, 'book.css'), 'utf8'), js = fs.readFileSync(path.join(__dirname, 'book.js'), 'utf8');
const toc = pages => `<nav class="toc" id="toc" aria-label="สารบัญ"><h2 class="th">สารบัญ</h2>${heads.map(h => h.lv === 0 ? `<p class="tp"><a href="#${h.id}">${esc(h.text)}</a></p>` : `<a class="t${h.lv}" href="#${h.id}"><span class="tn">${esc(h.no)}</span><span class="tt">${esc(h.text)}</span>${pages ? `<span class="pg">${pages[h.id] ?? ''}</span>` : ''}</a>`).join('')}</nav>`;
const cover = () => { ch = { file: 'book.yaml', no: '0' }; return `<header class="cover"><div class="ct"><p class="k">${esc(book.kicker)}</p><h1>${esc(book.title)}</h1><p class="s">${esc(book.subtitle)}</p></div><div class="cv">${sapgui({ ...book.cover, caption: '-' }, { no: '0-0', inline }).replace(/<figcaption>.*?<\/figcaption>/s, '')}</div><p class="cf">${esc(book.edition)}</p></header>`; };
// paper: keep the link but print only host and last path part
const shortLinks = h => h.replace(/(<a class="full" href="[^"]*">)https?:\/\/(?:www\.)?([^/<]+)\/[^<]*\/([^/<]+)<\/a>/g, '$1$2/…/$3</a>');
const page = (print, pages) => `<!DOCTYPE html><html lang="th"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>${esc(book.short)}</title><meta name="claude:search" content="${esc(book.search)}"><style>${fonts}\n${css}</style></head><body class="${print ? 'print' : 'web'}">${cover()}${print ? '' : '<div class="bar"><button id="tocbtn" type="button" aria-controls="toc" aria-expanded="false">สารบัญ</button><input id="q" type="search" placeholder="ค้นหาในเล่ม เช่น MRP type, MBEW, ปิดงวด" aria-label="ค้นหาในเล่ม"><output id="hits"></output></div>'}<div class="wrap">${toc(pages)}<main>${print ? shortLinks(html) : html}</main></div>${print ? '' : `<script>${js}</script>`}</body></html>`;
fs.mkdirSync(OUT, { recursive: true });
fs.writeFileSync(path.join(OUT, 'index.html'), page(false));
(async () => {
  if (!has('--no-pdf')) {
    const { chromium } = require('playwright'), tmp = path.join(OUT, '.print.html'), pdf = path.join(OUT, (book.file || 'book') + '.pdf');
    const b = await chromium.launch(), p = await b.newPage();
    const opt = { path: pdf, format: 'A4', printBackground: true, displayHeaderFooter: true, outline: true, tagged: true, margin: { top: '20mm', bottom: '19mm', left: '19mm', right: '19mm' }, headerTemplate: '<span></span>', footerTemplate: `<div style="width:100%;font:8px sans-serif;color:#555;padding:0 19mm;display:flex;justify-content:space-between"><span>${esc(book.footer || book.short)}</span><span class="pageNumber"></span></div>` };
    const render = async pages => { fs.writeFileSync(tmp, page(true, pages)); await p.goto('file://' + tmp); await p.evaluate(() => document.fonts.ready); await p.pdf(opt); };
    await render({});
    const map = () => JSON.parse(require('child_process').execFileSync('python3', [path.join(__dirname, 'dests.py'), pdf], { maxBuffer: 1 << 26 }));
    let pages = map(); await render(pages);
    const again = map(); if (JSON.stringify(again) !== JSON.stringify(pages)) { await render(again); }
    await b.close(); fs.unlinkSync(tmp);
  }
  console.log(JSON.stringify({ files: files.length, headings: heads.length, cited: cited.length, problems: problems.length, htmlKB: Math.round(fs.statSync(path.join(OUT, 'index.html')).size / 1024) }));
  process.exit(problems.length ? 1 : 0);
})();
