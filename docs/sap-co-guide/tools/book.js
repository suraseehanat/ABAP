{
  const $ = i => document.getElementById(i), toc = $('toc'), btn = $('tocbtn'), q = $('q'), hits = $('hits');
  const links = [...toc.querySelectorAll('a')], secs = [...document.querySelectorAll('main .ch')];
  const bar = document.querySelector('.bar'), place = () => { toc.style.top = ''; if (toc.classList.contains('open')) toc.style.top = Math.max(0, bar.getBoundingClientRect().bottom) + 'px'; };
  btn.onclick = () => { const o = toc.classList.toggle('open'); btn.setAttribute('aria-expanded', o); if (o && bar.getBoundingClientRect().top > 0) scrollTo({ top: bar.offsetTop, behavior: 'instant' }); place(); const a = o && toc.querySelector('a.on'); if (a) toc.scrollTop += a.getBoundingClientRect().top - toc.getBoundingClientRect().top - 120; };
  new ResizeObserver(place).observe(bar);
  if (innerWidth < 600) q.placeholder = 'ค้นหาในเล่ม';
  toc.onclick = e => { if (e.target.closest('a')) { toc.classList.remove('open'); place(); btn.setAttribute('aria-expanded', false); } };
  const spy = new IntersectionObserver(es => { for (const e of es) if (e.isIntersecting) { links.forEach(a => a.classList.toggle('on', a.hash === '#' + (e.target.id))); links.find(a => a.classList.contains('on'))?.scrollIntoView({ block: 'nearest' }); } }, { rootMargin: '-12% 0px -80% 0px' });
  document.querySelectorAll('main h2[id], main .ch').forEach(e => spy.observe(e));
  const blocks = secs.flatMap(s => { let cur = s.id; return [...s.children].flatMap(el => { if (el.matches('h2[id]')) cur = el.id; const id = cur, parts = el.matches('.tb,ul,ol') ? [...el.querySelectorAll('tr,li')] : [el]; return parts.map(x => ({ el: x, id, t: x.textContent.toLowerCase() })); }); });
  let found = [], at = -1;
  const run = () => {
    const v = q.value.trim().toLowerCase(); document.querySelectorAll('.hit').forEach(e => e.classList.remove('hit')); found = []; at = -1;
    const per = {}; if (v.length > 1) for (const b of blocks) if (b.t.includes(v)) { found.push(b.el); per[b.id] = 1; }
    links.forEach(a => a.classList.toggle('dim', v.length > 1 && a.classList.contains('t2') && !per[a.hash.slice(1)]));
    hits.textContent = v.length > 1 ? (found.length ? `พบ ${found.length} จุด กด Enter เพื่อไปจุดถัดไป` : 'ไม่พบคำนี้') : '';
  };
  q.oninput = run;
  q.onkeydown = e => { if (e.key !== 'Enter' || !found.length) return; e.preventDefault(); found[at]?.classList.remove('hit'); at = (at + (e.shiftKey ? -1 : 1) + found.length) % found.length; found[at].classList.add('hit'); found[at].scrollIntoView({ block: 'center' }); hits.textContent = `${at + 1} / ${found.length}`; };
}
