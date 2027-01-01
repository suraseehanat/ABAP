// Pictures of chapter 14: the dots of a label printer, a label with a ruler, the page พิมพ์ป้าย, and a second copy.
import { see, SHOTS, snap, tap, world } from '../e2e/world.mjs';
import { picture } from '../story/picture.ts';

const wanted = name => !process.env.ONLY || name.includes(process.env.ONLY);
const type = async (page, id, text) => { const i = page.locator(`#${id}`).locator('input').first(); await i.fill(text); await i.blur(); };

/** The QR of the app as a label printer of 8 dots per mm prints it: black or white, nothing between. A corner, enlarged. */
const printed = (page, mm) => page.evaluate(async size => {
  const dots = Math.round(size * 8), zoom = 12, part = Math.round(dots * 19 / 41);
  const draw = (w, h) => { const c = Object.assign(document.createElement('canvas'), { width: w, height: h }); return [c, c.getContext('2d')]; };
  const img = new Image(dots, dots); img.src = '/api/labels/TC-MC-0012/qr'; await img.decode();
  const [small, s] = draw(dots, dots); s.imageSmoothingEnabled = false; s.drawImage(img, 0, 0, dots, dots);
  const grey = s.getImageData(0, 0, dots, dots).data;
  const [big, b] = draw(part * zoom, part * zoom);
  for (let y = 0; y < part; y++) for (let x = 0; x < part; x++) {
    b.fillStyle = grey[4 * (y * dots + x)] < 128 ? '#111' : '#fff';
    b.fillRect(x * zoom, y * zoom, zoom, zoom);
  }
  b.fillStyle = '#b9c6d3';              // the dots of the print head
  for (let i = 0; i <= part; i++) { b.fillRect(i * zoom, 0, 1, part * zoom); b.fillRect(0, i * zoom, part * zoom, 1); }
  document.body.innerHTML = '';
  document.body.style.cssText = 'margin:0;background:#fff;overflow:hidden';
  document.body.append(Object.assign(big, { id: 'dots', style: `display:block;width:${part * zoom / 2}px` }));
  return small.width;
}, mm);

/** The label of the page, enlarged, with its measures in millimetres and a ruler that starts at the black edge of the QR. */
const withRuler = page => page.evaluate(() => {
  const label = document.querySelector('.tag-sheet .tag-label').outerHTML, UP = 14, LEFT = 9, W = 74, H = 57, X = 3, Y = 4.25, B = 16.5;
  const line = (x1, y1, x2, y2, more = '') => `<line x1="${x1}" y1="${y1}" x2="${x2}" y2="${y2}" ${more}/>`;
  const text = (x, y, t, more = '') => `<text x="${x}" y="${y}" ${more}>${t}</text>`;
  const across = (x1, x2, y, t) => line(x1, y, x2, y) + line(x1, y - .8, x1, y + .8) + line(x2, y - .8, x2, y + .8)
    + text((x1 + x2) / 2, y - 1, t, 'text-anchor="middle"');
  const ticks = Array.from({ length: 61 }, (_, i) => line(X + i * .5, 32, X + i * .5, 32 + (i % 20 === 0 ? 4 : i % 10 === 0 ? 3.1 : i % 2 ? 1.1 : 2), 'stroke="#5b4a12" stroke-width=".12"')
    + (i % 20 ? '' : text(X + i * .5, 39, i / 2, 'text-anchor="middle" fill="#5b4a12"'))).join('');
  document.body.innerHTML = `<div id="drawing" style="position:relative;width:${W}mm;height:${H}mm;background:#fff;overflow:hidden">
    <div style="position:absolute;left:${LEFT}mm;top:${UP}mm">${label}</div>
    <svg viewBox="${-LEFT} ${-UP} ${W} ${H}" style="position:absolute;inset:0;width:100%;height:100%;font:600 2.5px 'Sarabun',sans-serif"
      fill="#0b5cab" stroke="#0b5cab" stroke-width=".18"><style>text{stroke:none}</style>
      <path d="M1 2.25h20.5v20.5h-20.5zM${X} ${Y}v${B}h${B}v-${B}z" fill="#ffb300" fill-opacity=".38" fill-rule="evenodd" stroke="none"/>
      ${across(0, 50, -8.6, '50 มม.')}${across(1, 21.5, -3.2, '')}${text(23, -2.3, '20.5 มม. รวมขอบขาว')}
      ${line(-3, 0, -3, 25)}${line(-3.8, 0, -2.2, 0)}${line(-3.8, 25, -2.2, 25)}${text(-4.6, 12.5, '25 มม.', 'text-anchor="middle" transform="rotate(-90 -4.6 12.5)"')}
      ${line(X, Y + B, X, 32, 'stroke-dasharray=".7 .5" stroke="#c62828"')}${line(X + B, Y + B, X + B, 32, 'stroke-dasharray=".7 .5" stroke="#c62828"')}
      <rect x="0" y="32" width="36" height="9.5" rx=".6" fill="#fbe9ad" stroke="#b9983a"/>${ticks}
      ${text(38, 36.2, 'ดำถึงดำ 16.5 มม.', 'fill="#c62828"')}
    </svg></div>`;
  document.body.style.cssText = 'margin:0;background:#fff;overflow:hidden;zoom:2.8';
});

if (wanted('labels') || wanted('dots') || wanted('ruler')) {
  const w = await world('golive', { sap: false });
  let p = await w.open('weld.keeper', '/labels', { device: 'pc', height: 560 });
  await see(p, 'TC-MC-0013');
  await p.getByRole('checkbox').first().click();
  await see(p, 'พิมพ์ 2 ใบ');
  await p.setViewportSize({ width: 1060, height: 450 });
  await snap(p, 'labels');
  await withRuler(p);
  await p.waitForTimeout(500);
  if (SHOTS) await p.locator('#drawing').screenshot({ path: `${SHOTS}/ruler.png` });
  for (const [name, mm] of [['dots-full', 20.5], ['dots-small', 15]]) {
    p = await w.open('weld.keeper', '/labels', { device: 'pc' });
    await see(p, 'TC-MC-0013');
    await printed(p, mm);
    if (SHOTS) await p.locator('#dots').screenshot({ path: `${SHOTS}/${name}.png` });
  }
  await w.stop();
}

// 18.05.2027: the sparks have burnt the label of the spot welding machine
if (wanted('copy')) {
  const w = await world('resolved', { play: async p => { p.at('2027-05-18 09:00'); } });
  // the camera sees the label of the machine beside it
  const p = await w.open('weld.keeper', '/labels/reprint?tag=TC-MC-0012', { label: 'TC-MC-0005', name: 'ชุดเชื่อม MIG' });
  const width = 390, part = height => ({ clip: { x: 0, y: 0, width, height } });
  await see(p, 'ยืนยันว่าเป็นเครื่องนี้');
  await type(p, 'serial', 'SW35-2611-079');
  const chooser = p.waitForEvent('filechooser');
  await tap(p, 'ถ่ายรูปป้ายเดิม');
  await (await chooser).setFiles({ name: 'photo.png', mimeType: 'image/png', buffer: picture({ tag: 'TC-MC-0012', serial: null, close: true }) });
  await see(p, 'ถ่ายใหม่');
  await tap(p, 'ออกป้ายใบที่ 2');
  await see(p, 'Serial number ไม่ตรง');
  await p.setViewportSize({ width, height: 900 });
  await snap(p, 'copy-wrong', part(560));
  await type(p, 'serial', 'SW35-2611-078');
  await tap(p, 'ออกป้ายใบที่ 2');
  await see(p, 'ลอกใบเดิม');
  await p.setViewportSize({ width, height: 440 });
  await snap(p, 'copy-print');
  await tap(p, 'ติดแล้ว สแกนป้ายใหม่');
  await see(p, 'ป้ายที่สแกนคือ TC-MC-0005');
  await snap(p, 'copy-other');
  await w.stop();
}
