// Scanning, printing and reprinting labels in a real browser. The camera is a drawing: any label, in any light.
//   AMS_DIST=$PWD/dist node e2e/labels.mjs      SHOTS=folder takes pictures, ONLY=text runs a part
import assert from 'node:assert/strict';
import QRCode from 'qrcode';
import { run, see, SHOTS, snap, tap, world } from './world.mjs';

/** A company for each test: the numbers one test takes are still free in the next, and its server always ends. */
const inCompany = test => async () => {
  const w = await world('golive', { sap: false });
  try { return await test(w); } finally { await w.stop(); }
};
const READY = 'ให้ QR อยู่ในกรอบ';
const at = (page, path, timeout = 8000) => page.waitForURL(u => u.pathname + u.search === path, { timeout });

/** Number and size of the pages in a PDF, for example "2 pages of 210 x 297 mm". */
function pagesOf(pdf) {
  const boxes = [...pdf.toString('latin1').matchAll(/\/MediaBox ?\[0 0 ([\d.]+) ([\d.]+)\]/g)];
  const [width, height] = boxes[0].slice(1).map(points => Math.round(points / 72 * 25.4));
  return `${boxes.length} pages of ${width} x ${height} mm`;
}

/** Runs inside the page: a camera that films what show() draws, and a list of every track that was handed out. */
function fakeCamera() {
  const canvas = Object.assign(document.createElement('canvas'), { width: 1280, height: 960 }), ctx = canvas.getContext('2d');
  let draw = () => { };
  setInterval(() => { ctx.filter = 'none'; ctx.fillStyle = '#5a6570'; ctx.fillRect(0, 0, 1280, 960); draw(); }, 40);
  window.show = async (svg, { angle = 0, light = 1, dirt = 0, blur = 0, size = 420 } = {}) => {
    const img = new Image(size, size);
    img.src = 'data:image/svg+xml,' + encodeURIComponent(svg);
    await img.decode();
    draw = () => {
      ctx.save();
      ctx.filter = `blur(${blur}px)`;
      ctx.translate(640, 480); ctx.rotate(angle * Math.PI / 180);
      ctx.drawImage(img, -size / 2, -size / 2, size, size);
      ctx.fillStyle = '#4a3a2a'; ctx.beginPath(); ctx.arc(size * .1, size * .1, dirt, 0, 7); ctx.fill();
      ctx.restore();
      ctx.fillStyle = `rgb(0 0 0 / ${1 - light})`; ctx.fillRect(0, 0, 1280, 960);
    };
  };
  window.tracks = [];
  window.live = () => window.tracks.filter(t => t.readyState === 'live').length;
  navigator.mediaDevices.getUserMedia = async () => {
    if (window.refuse) throw new DOMException('no', window.refuse);
    const [track] = canvas.captureStream(20).getTracks();
    track.getCapabilities = () => ({ torch: true });
    track.applyConstraints = async c => { window.torch = c.advanced[0].torch; };
    window.tracks.push(track);
    return new MediaStream([track]);
  };
}
/** A page with that camera. show() holds the label of a tag, or any other text, in front of it. */
async function openWithCamera(w, user, path) {
  const page = await w.open(user, '/');
  await page.addInitScript(fakeCamera);
  await page.goto(w.url + path);
  const show = async (text, how) => {
    const link = text.startsWith('TC-') ? `https://tag.example.com/${text}` : text;
    const svg = await QRCode.toString(link, { type: 'svg', errorCorrectionLevel: 'H', margin: 4 });
    await page.evaluate(([s, h]) => window.show(s, h), [svg, how]);
  };
  return { page, show };
}
/** Counts how often the phone asks the server for a tag. */
const countAsked = page => {
  const count = { asked: 0 };
  page.on('request', r => { if (r.url().includes('/api/tags/')) count.asked++; });
  return count;
};
/** window.print() would wait for a person, so it only counts here. */
const fakePrinter = page => page.evaluate(() => { window.printed = 0; window.print = () => { window.printed++; }; });
const choose = (page, n) => page.locator('ui5-checkbox').nth(n).click();
const search = async (page, text) => {
  await page.locator('.tag-bar input').fill(text); await page.keyboard.press('Enter'); await page.waitForTimeout(400);
};

await run({
  // ---------- scanning
  'the real camera path: tap scan, the label of the welder opens its page': inCompany(async w => {
    const page = await w.open('weld.keeper', '/', { label: 'TC-MC-0012', name: 'เครื่องเชื่อมจุด' });
    await page.locator('.shell ui5-button[icon="bar-code"]').click();
    await at(page, '/items/M-000012');
  }),
  'dark, tilted, dirty and blurred labels are read': inCompany(async w => {
    const { page, show } = await openWithCamera(w, 'weld.keeper', '/scan'), times = [];
    const allAtOnce = { light: 0.2, angle: 160, dirt: 40 };
    for (const how of [{ light: 0.12 }, { angle: 35 }, { dirt: 55 }, { blur: 3 }, { size: 230 }, allAtOnce]) {
      await page.goto(w.url + '/scan'); await see(page, READY);
      const t0 = Date.now();
      await show('TC-MC-0012', how);
      await at(page, '/items/M-000012').catch(() => { throw new Error('not read: ' + JSON.stringify(how)); });
      times.push(Date.now() - t0);
    }
    return times.join(' ') + ' ms';
  }),
  'labels one after another: each is told once, and each problem in its own words': inCompany(async w => {
    const { page, show } = await openWithCamera(w, 'weld.keeper', '/scan'), count = countAsked(page);
    await see(page, READY); await snap(page, 'scan');
    await show('TC-MC-0014'); await see(page, 'เลขนี้จองไว้แล้ว'); await snap(page, 'scan-reserved');
    await page.waitForTimeout(2500); assert.equal(count.asked, 1, 'the same label was asked for again');
    await show('TC-MC-0777', { light: 0.2, angle: -20, dirt: 40 });
    await see(page, 'ไม่พบเลขป้ายนี้ในระบบ'); await snap(page, 'scan-dark');
    await show('https://www.example.org/win'); await see(page, 'QR นี้ไม่ใช่ป้ายของบริษัท');
    assert.ok(page.url().endsWith('/scan'), 'a foreign link was followed');
    await show('TC-MC-0007'); await at(page, '/items/M-000007');
    await page.goBack(); await see(page, 'หรือพิมพ์เลขป้าย');
  }),
  'the reader of the browser comes first, the label in the middle counts, zxing steps in when it fails': inCompany(async w => {
    const { page, show } = await openWithCamera(w, 'weld.keeper', '/');
    await page.addInitScript(() => {
      const label = (tag, x, y) => ({ rawValue: 'https://tag.example.com/' + tag, boundingBox: new DOMRect(x, y, 100, 100) });
      window.BarcodeDetector = class {
        static getSupportedFormats = async () => ['qr_code'];
        async detect() {
          if (location.hash === '#broken') throw new DOMException('no service', 'NotSupportedError');
          return [label('TC-MC-0005', 20, 20), label('TC-MC-0007', 280, 260)];
        }
      };
    });
    await page.goto(w.url + '/scan'); await at(page, '/items/M-000007');
    await page.goto(w.url + '/scan#broken'); await see(page, READY);
    await show('TC-MC-0012'); await at(page, '/items/M-000012');
  }),
  'the camera is let go when the page is left or hidden, and taken again': inCompany(async w => {
    const { page } = await openWithCamera(w, 'weld.keeper', '/scan');
    await see(page, READY); assert.equal(await page.evaluate('live()'), 1);
    const hide = hidden => page.evaluate(value => {
      Object.defineProperty(document, 'hidden', { value, configurable: true });
      document.dispatchEvent(new Event('visibilitychange'));
    }, hidden);
    await hide(true); await page.waitForFunction('live() === 0');
    await hide(false); await page.waitForFunction('live() === 1');
    for (const h of [true, false, true, false]) await hide(h);                       // a nervous thumb
    await page.waitForTimeout(500); assert.equal(await page.evaluate('live()'), 1);
    await page.locator('ui5-button[icon="home"]').click(); await page.waitForFunction('live() === 0');
  }),
  'the torch has a button only when the camera has a lamp': inCompany(async w => {
    const { page } = await openWithCamera(w, 'weld.keeper', '/scan');
    await tap(page, 'เปิดไฟฉาย'); await see(page, 'ปิดไฟฉาย'); assert.equal(await page.evaluate('torch'), true);
    await tap(page, 'ปิดไฟฉาย'); await see(page, 'เปิดไฟฉาย'); assert.equal(await page.evaluate('torch'), false);
    const button = page.locator('.scanner p ui5-button'), { width } = await button.boundingBox();
    await see(page, 'ยังอ่านไม่ได้', 15_000); await snap(page, 'scan-slow'); // now it is needed
    assert.equal((await button.boundingBox()).width, width, 'the hint has cut the button');
    const plain = await w.open('weld.keeper', '/scan'); await see(plain, READY);
    assert.equal(await plain.getByText('เปิดไฟฉาย').count(), 0);
  }),
  'no camera: the reason, another try, and typing': inCompany(async w => {
    const { page } = await openWithCamera(w, 'weld.keeper', '/'), refuse = why => page.evaluate(v => { window.refuse = v; }, why);
    await refuse('NotAllowedError'); await page.locator('.shell ui5-button[icon="bar-code"]').click();
    await see(page, 'ยังไม่ได้อนุญาตให้ใช้กล้อง'); await snap(page, 'scan-denied');
    await refuse('NotFoundError'); await tap(page, 'เปิดกล้องอีกครั้ง'); await see(page, 'เครื่องนี้ไม่มีกล้อง');
    await refuse(''); await tap(page, 'เปิดกล้องอีกครั้ง'); await see(page, READY);
    assert.equal(await page.getByText('เครื่องนี้ไม่มีกล้อง').count(), 0, 'the old reason is still there');
    await page.locator('#tag input').fill('TC-MC-12'); await tap(page, 'เปิด'); await see(page, 'เลขป้ายไม่ครบ');
    await page.locator('#tag input').fill(' tc-mc-0012 '); await tap(page, 'เปิด'); await at(page, '/items/M-000012');
  }),
  'the QR reader cannot be loaded: that is the network, not the camera': inCompany(async w => {
    const { page, show } = await openWithCamera(w, 'weld.keeper', '/');
    await page.route('**/assets/zxing-*', route => route.abort());
    await page.locator('.shell ui5-button[icon="bar-code"]').click();
    await see(page, 'โหลดตัวอ่าน QR ไม่ได้'); await snap(page, 'scan-no-reader');
    assert.equal(await page.getByText('เปิดกล้องไม่ได้').count(), 0);
    await page.waitForFunction('live() === 0');
    await page.unroute('**/assets/zxing-*');
    await tap(page, 'เปิดกล้องอีกครั้ง'); await see(page, READY);
    await show('TC-MC-0012'); await at(page, '/items/M-000012');
  }),
  'a link from the phone camera opens the item, and back does not open it again': inCompany(async w => {
    const page = await w.open('weld.keeper', '/items/M-000007');
    await page.goto(w.url + '/TC-MC-0012'); await at(page, '/items/M-000012');
    await page.goBack(); await at(page, '/items/M-000007');
  }),
  'a link that leads nowhere says why, then the camera goes on': inCompany(async w => {
    const { page, show } = await openWithCamera(w, 'weld.keeper', '/scan?tag=TC-MC-0777');
    await see(page, 'TC-MC-0777 ไม่พบเลขป้ายนี้ในระบบ'); await see(page, READY);
    const count = countAsked(page);
    await show('TC-MC-0014'); await see(page, 'TC-MC-0014 เลขนี้จองไว้แล้ว'); await page.waitForTimeout(1500);
    assert.equal(count.asked, 1);
    assert.equal(await page.evaluate('tracks.length'), 1, 'the camera was started again');
  }),
  'the network is gone: the number stays in the field for another try': inCompany(async w => {
    const { page, show } = await openWithCamera(w, 'weld.keeper', '/scan'); await see(page, READY);
    await page.context().setOffline(true); await show('TC-MC-0012'); await see(page, 'ต่อระบบไม่ได้');
    await page.context().setOffline(false); await tap(page, 'เปิด'); await at(page, '/items/M-000012');
  }),

  // ---------- printing
  'reserve, choose, print: the numbers are taken, the first copies are written down once': inCompany(async w => {
    const page = await w.open('weld.keeper', '/labels', { device: 'pc' }); await fakePrinter(page);
    await see(page, 'TC-MC-0013'); await snap(page, 'labels');
    await tap(page, 'จองเลขใหม่'); await page.locator('#count input').fill('3');
    await page.locator('#for input').fill('พัดลมอุตสาหกรรมแบบตั้งพื้นขนาด 24 นิ้วสำหรับพื้นที่เชื่อม');
    await snap(page, 'labels-reserve');
    await tap(page, 'จอง'); await see(page, 'จองแล้ว 3 เลข ตั้งแต่ TC-MC-0015 ถึง TC-MC-0017'); await see(page, 'TC-MC-0017');
    await search(page, 'TC-MC'); await choose(page, 0); await see(page, 'พิมพ์ 5 ใบ'); await snap(page, 'labels-chosen');
    await tap(page, 'พิมพ์ 5 ใบ'); await page.waitForFunction('printed === 1');
    await see(page, 'ไม่มีป้ายในรายการนี้'); await snap(page, 'labels-printed');
    assert.equal(pagesOf(await page.pdf({ preferCSSPageSize: true })), '5 pages of 50 x 25 mm');
    await tap(page, 'พิมพ์ 5 ใบ'); await page.waitForFunction('printed === 2');            // the paper jammed
    const { body } = await (await w.as('weld.keeper')).get('/labels?q=TC-MC-0015');
    assert.deepEqual([body.labels[0].copyNo, body.labels[0].print], [1, 'again']);
    await tap(page, 'พิมพ์แล้ว'); await see(page, 'ใบที่ 1 11.01.2027');
  }),
  'somebody else reserves at the same moment: each number is told': inCompany(async w => {
    const page = await w.open('weld.keeper', '/labels', { device: 'pc' });
    await see(page, 'TC-MC-0013');
    const reserve = async tags => {
      await page.route('**/api/labels/reserve', route => route.fulfill({ json: { tags } }));
      await tap(page, 'จองเลขใหม่');
      await page.locator('#for input').fill('พัดลม');
      await tap(page, 'จอง');
    };
    await reserve(['TC-MC-0024', 'TC-MC-0026']);
    await see(page, 'จองแล้ว 2 เลข คือ TC-MC-0024, TC-MC-0026');
    await snap(page, 'labels-not-in-a-row');
    await reserve(['TC-MC-0027', 'TC-MC-0028']);
    await see(page, 'จองแล้ว 2 เลข ตั้งแต่ TC-MC-0027 ถึง TC-MC-0028');
  }),
  'an A4 page holds 44 labels': inCompany(async w => {
    await (await w.as('office.keeper')).post('/labels/reserve', { group: 'FN', count: 50, reservedFor: 'เก้าอี้ห้องประชุมใหญ่' });
    const page = await w.open('office.keeper', '/labels', { device: 'pc' }); await see(page, 'TC-FN-0200');
    await search(page, 'TC-FN'); await choose(page, 0); await see(page, 'พิมพ์ 50 ใบ');
    await page.locator('ui5-select').click(); await tap(page, 'กระดาษ A4 แผ่นละ 44 ใบ');
    await page.waitForTimeout(400); await snap(page, 'labels-a4');
    const pdf = await page.pdf({ preferCSSPageSize: true, ...(SHOTS && { path: `${SHOTS}/labels-a4.pdf` }) });
    assert.equal(pagesOf(pdf), '2 pages of 210 x 297 mm');
  }),
  'accounting closes the number of a cancelled order and cannot print': inCompany(async w => {
    await (await w.as('acc.asset')).post('/labels/reserve', { group: 'IT', count: 1, reservedFor: 'PR 10000399' });
    const page = await w.open('acc.asset', '/labels', { device: 'pc' }); await see(page, 'PR 10000399');
    assert.equal(await page.locator('ui5-checkbox').count(), 0);
    await page.locator('ui5-table-row', { hasText: 'PR 10000399' }).getByText('ปิดเลข').click();
    await page.locator('#why input').fill('ยกเลิกใบขอซื้อ'); await snap(page, 'labels-close');
    await page.locator('ui5-dialog ui5-button[design="Emphasized"]').click(); await see(page, 'ปิดเลข TC-IT-0018 แล้ว');
    await tap(page, 'ทั้งหมด'); await see(page, 'ยกเลิกใบขอซื้อ'); await snap(page, 'labels-all');
  }),

  // ---------- reprinting
  'the burnt label: proof, photo, print, scan the new one, photo': inCompany(async w => {
    const { page, show } = await openWithCamera(w, 'weld.keeper', '/labels/reprint'); await fakePrinter(page);
    const photo = await page.screenshot();
    const shoot = async button => {
      const chooser = page.waitForEvent('filechooser');
      await tap(page, button);
      await (await chooser).setFiles({ name: 'label.png', mimeType: 'image/png', buffer: photo });
    };
    await page.locator('#q input').fill('เชื่อม'); await tap(page, 'ค้นหา');
    await see(page, 'ชุดเชื่อม MIG'); await snap(page, 'reprint-find');
    await tap(page, 'เครื่องเชื่อมจุด 35 kVA'); await see(page, 'ยืนยันว่าเป็นเครื่องนี้'); await snap(page, 'reprint-proof');
    await page.locator('#serial input').fill('SW35-2611-079'); await shoot('ถ่ายรูปป้ายเดิม'); await see(page, 'ถ่ายใหม่');
    await tap(page, 'ออกป้ายใบที่ 2'); await see(page, 'Serial number ไม่ตรง'); await snap(page, 'reprint-wrong');
    await page.locator('#serial input').fill('SW35-2611-078'); await tap(page, 'ออกป้ายใบที่ 2'); await see(page, 'ลอกใบเดิม');
    await tap(page, 'พิมพ์'); await page.waitForFunction('printed === 1'); await snap(page, 'reprint-print');

    await tap(page, 'ติดแล้ว สแกนป้ายใหม่'); await show('TC-MC-0005');
    await see(page, 'ป้ายที่สแกนคือ TC-MC-0005 ไม่ใช่ TC-MC-0012'); await snap(page, 'reprint-other');
    await page.reload(); await see(page, 'ป้ายใบที่ 2');                                     // the phone was locked: go on here
    // no camera, and no field for the number: the photo alone has to do
    await page.evaluate(() => { window.refuse = 'NotFoundError'; });
    await tap(page, 'ติดแล้ว สแกนป้ายใหม่');
    await see(page, 'สแกนป้ายที่ติดแล้วไม่ได้ ถ่ายรูปให้เห็นเลขป้ายแทน');
    await see(page, 'ถ่ายรูปป้ายที่ติดแล้ว'); await snap(page, 'reprint-no-camera');
    assert.equal(await page.getByText('พิมพ์เลขป้าย').count(), 0);
    await page.reload(); await see(page, 'ป้ายใบที่ 2');
    await tap(page, 'ติดแล้ว สแกนป้ายใหม่'); await show('TC-MC-0012');
    await see(page, 'ป้ายถูกเครื่อง'); await snap(page, 'reprint-right');
    await shoot('ถ่ายรูปหลังติด'); await see(page, 'ติดป้าย TC-MC-0012 ใบที่ 2 แล้ว'); await snap(page, 'reprint-done');
    const { body } = await (await w.as('weld.keeper')).get('/items/M-000012/files');
    assert.deepEqual(body.map(f => f.kind).sort(), ['รูปป้าย', 'รูปป้ายเก่า']);
  }),
});
