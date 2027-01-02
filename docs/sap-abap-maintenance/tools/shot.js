// Real screenshots:  ```shot   caption, images: [{file, alt, t, w, marks: [{x, y, n}]}], tag, notes
const fs = require('fs'), path = require('path');
const { esc } = require('./sapgui');
const TOP = ['id', 'caption', 'images', 'tag', 'notes'], IMG = ['file', 'alt', 't', 'w', 'marks'];
const only = (o, allowed, what) => { for (const k of Object.keys(o)) if (!allowed.includes(k)) throw new Error(`unknown key "${k}" in ${what} (allowed: ${allowed.join(', ')})`); };

module.exports = function shot(s, fig) {
  only(s, TOP, 'shot');
  if (!s.caption) throw new Error('caption is missing');
  if (!s.images?.length) throw new Error('images is missing');
  const seen = [];
  const pics = s.images.map(i => {
    only(i, IMG, 'an image');
    if (!i.alt) throw new Error(`alt is missing for ${i.file}`);
    const file = path.join(__dirname, '..', 'content', 'shots', i.file), kind = path.extname(file).slice(1).replace('jpg', 'jpeg');
    const marks = (i.marks || []).map(m => { seen.push(m.n); return `<span class="sg-n" style="left:${m.x}%;top:${m.y}%">${m.n}</span>`; }).join('');
    return `<div class="sh-i" style="width:${i.w || 230}px"><div class="sh-p"><img src="data:image/${kind};base64,${fs.readFileSync(file).toString('base64')}" alt="${esc(i.alt)}">${marks}</div>${i.t ? `<p>${fig.inline(i.t)}</p>` : ''}</div>`;
  }).join('');
  const want = (s.notes || []).map((_, k) => k + 1), got = [...seen].sort((a, b) => a - b);
  if (JSON.stringify(want) !== JSON.stringify(got)) fig.warn(`marks ${got.join(',')} do not match ${want.length} notes`);
  const notes = s.notes ? `<ol class="sg-notes">${s.notes.map(n => `<li>${fig.inline(n)}</li>`).join('')}</ol>` : '';
  return `<figure class="fig sh" id="fig-${fig.no}"><div class="scroll sh-r">${pics}</div><figcaption><b>รูปที่ ${fig.no}</b> ${fig.inline(s.caption)} <span class="sim">${esc(s.tag || 'ภาพจากแอปที่รันจริง')}</span></figcaption>${notes}</figure>`;
};
