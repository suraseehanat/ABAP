// node check_layout.js FILE.html [outDir]
// Reports simulated screens and diagrams that do not fit an A4 text column; with outDir, saves a PNG of every figure.
const { chromium } = require('playwright'), path = require('path'), fs = require('fs');

function audit() {
  const found = [], limit = 172 / 25.4 * 96 / 0.93; // print column in px at the print zoom
  const parts = '.sg-in,.sg-l,.sg-d,.sg-n,.sg-cl,.sg-txt,.sg-t,.sg-app span,.sg-msg';
  for (const w of document.querySelectorAll('main .sg-win,main .sg-dlg')) {
    const id = w.closest('figure').id, keep = w.style.cssText;
    w.style.width = limit + 'px'; w.style.minWidth = 0; w.style.maxWidth = limit + 'px';
    const edge = w.getBoundingClientRect().right;
    let worst = 0, txt = '';
    for (const e of w.querySelectorAll(parts)) {
      const box = (e.closest('.sg-g') || e.closest('.sg-pane') || w).getBoundingClientRect().right;
      const over = e.getBoundingClientRect().right - Math.min(edge, box);
      if (over > worst + 1) { worst = over; txt = e.textContent.slice(0, 40); }
    }
    if (worst > 2) found.push(`${id}: overflows ${Math.round(worst)}px at "${txt}"`);
    for (const e of w.querySelectorAll('.sg-in')) if (e.scrollWidth > e.clientWidth + 1) found.push(`${id}: value cut "${e.textContent}" (raise w)`);
    w.style.cssText = keep;
  }
  for (const s of document.querySelectorAll('main .fl svg')) {
    const width = +s.getAttribute('width');
    if (width > 960) found.push(`${s.closest('figure').id}: diagram ${width}px wide, text will be tiny in print (max 960)`);
  }
  return found;
}

(async () => {
  const [, , file, out] = process.argv;
  const b = await chromium.launch(), p = await b.newPage({ viewport: { width: 1280, height: 900 } });
  await p.goto('file://' + path.resolve(file));
  await p.evaluate(() => document.fonts.ready);
  const bad = await p.evaluate(audit);
  if (out) {
    fs.mkdirSync(out, { recursive: true });
    for (const h of await p.$$('main figure')) await h.screenshot({ path: path.join(out, (await h.getAttribute('id')) + '.png') });
  }
  console.log(bad.length ? 'LAYOUT PROBLEMS\n  ' + bad.join('\n  ') : 'layout ok');
  await b.close();
  process.exit(bad.length ? 1 : 0);
})();
