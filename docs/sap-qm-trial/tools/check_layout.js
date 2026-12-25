// node check_layout.js FILE.html [outDir]
// Reports simulated screens and diagrams that do not fit an A4 text column; with outDir, saves a PNG of every figure.
const { chromium } = require('playwright'), path = require('path'), fs = require('fs');

function audit() {
  const found = [], limit = 172 / 25.4 * 96 / 0.93; // print column in px at the print zoom
  const parts = '.sg-in,.sg-l,.sg-d,.sg-n,.sg-cl,.sg-txt,.sg-t,.sg-app span,.sg-msg,.fi-in,.fi-ro,.fi-d,.fi-t,.fi-b,.fi-tb span,.fi-kp p,.fi-h,.fi-e';
  for (const w of document.querySelectorAll('main .sg-win,main .sg-dlg,main .fi-win,main .sg-solo>.fi-dlg')) {
    const id = w.closest('figure').id, keep = w.style.cssText;
    w.style.width = limit + 'px'; w.style.minWidth = 0; w.style.maxWidth = limit + 'px';
    const edge = w.getBoundingClientRect().right;
    let worst = 0, txt = '';
    for (const e of w.querySelectorAll(parts)) {
      const box = (e.closest('.sg-g') || e.closest('.sg-pane') || e.closest('.fi-f') || e.closest('.fi-cd') || e.closest('.fi-dlg') || w).getBoundingClientRect().right;
      const over = e.getBoundingClientRect().right - Math.min(edge, box);
      if (over > worst + 1) { worst = over; txt = e.textContent.slice(0, 40); }
    }
    for (const g of w.querySelectorAll('.sg-g')) if (!g.querySelector('.sg-r,.sg-t,.sg-tree,.sg-p,.sg-2')) found.push(`${id}: empty group "${g.textContent.slice(0, 40)}"`);
    if (worst > 2) found.push(`${id}: overflows ${Math.round(worst)}px at "${txt}"`);
    for (const e of w.querySelectorAll('.fi-tl b,.fi-tl span,.fi-l')) if (e.scrollWidth > e.clientWidth + 1 && getComputedStyle(e).display === 'block') found.push(`${id}: text cut "${e.textContent}"`);
    for (const e of w.querySelectorAll('.sg-in,.fi-in>span')) if (e.scrollWidth > e.clientWidth + 1) found.push(`${id}: value cut "${e.textContent}" (raise w)`);
    w.style.cssText = keep;
  }
  for (const s of document.querySelectorAll('main .fl svg')) {
    const width = +s.getAttribute('width');
    const boxes = [...s.querySelectorAll('rect:not([fill-opacity])')].map(r => r.getBBox()).filter(b => b.height > 30);
    for (const t of s.querySelectorAll('text')) {   // text wider than the box it stands in
      const b = t.getBBox(), cx = b.x + b.width / 2, cy = b.y + b.height / 2, box = boxes.find(r => b.x >= r.x - 40 && cx > r.x && cx < r.x + r.width && cy > r.y && cy < r.y + r.height);
      if (box && (b.x < box.x + 2 || b.x + b.width > box.x + box.width - 2)) found.push(`${s.closest('figure').id}: text "${t.textContent}" sticks out of its box by ${Math.ceil(Math.max(box.x - b.x, b.x + b.width - box.x - box.width)) + 2}px (shorten it or raise colW)`);
    }
    const tags = [...s.querySelectorAll('rect[fill-opacity=".94"]')].map(r => ({ b: r.getBBox(), t: r.nextElementSibling?.textContent }));   // labels on lines
    tags.forEach((p, i) => tags.slice(i + 1).forEach(q => { if (p.b.x < q.b.x + q.b.width && q.b.x < p.b.x + p.b.width && p.b.y < q.b.y + q.b.height && q.b.y < p.b.y + p.b.height) found.push(`${s.closest('figure').id}: labels "${p.t}" and "${q.t}" overlap (leave the box from another side)`); }));
    if (width > 880) found.push(`${s.closest("figure").id}: diagram ${width}px wide, text will be tiny in print (max 880)`);
  }
  return found;
}

// Screenshots run in parallel, each page keeping only its share of the figures so that a big book stays fast.
async function shoot(browser, url, out, part, parts) {
  const p = await browser.newPage({ viewport: { width: 1280, height: 900 } });
  await p.goto(url);
  await p.evaluate(([i, n]) => {
    const main = document.querySelector('main'), keep = [...main.querySelectorAll('figure')].filter((_, k) => k % n === i);
    main.replaceChildren(...keep);
    document.querySelectorAll('.bar,.skip,.toc').forEach(e => { e.style.visibility = 'hidden'; e.style.position = 'static'; });
  }, [part, parts]);
  await p.evaluate(() => document.fonts.ready);
  for (const h of await p.$$('main figure')) await h.screenshot({ path: path.join(out, (await h.getAttribute('id')) + '.png'), animations: 'disabled' });
  await p.close();
}

(async () => {
  const [, , file, out] = process.argv, url = 'file://' + path.resolve(file), parts = 4;
  const b = await chromium.launch(), p = await b.newPage({ viewport: { width: 1280, height: 900 } });
  await p.goto(url);
  await p.evaluate(() => document.fonts.ready);
  const bad = await p.evaluate(audit);
  await p.close();
  console.log(bad.length ? 'LAYOUT PROBLEMS\n  ' + bad.join('\n  ') : 'layout ok');
  if (out) {
    fs.mkdirSync(out, { recursive: true });
    await Promise.all(Array.from({ length: parts }, (_, i) => shoot(b, url, out, i, parts)));
  }
  await b.close();
  process.exit(bad.length ? 1 : 0);
})();
