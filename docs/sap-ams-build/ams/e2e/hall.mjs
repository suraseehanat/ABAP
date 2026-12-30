// What goes wrong in a real hall: two people on one phone, two tabs, a server that is just being started again, a full
// phone, a new version, a clock that somebody sets right.
//   npx vite build --outDir ../dist-count && AMS_DIST=$PWD/dist-count node e2e/hall.mjs
import assert from 'node:assert/strict';
import { cpSync, mkdtempSync, readdirSync, readFileSync, renameSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import {
  behindProxy, button, counting, emptyCache, enter, hold, login, logout, NO, phone, photo, shoot, START, stored, wait, words,
} from './count-kit.mjs';
import { run, see, snap, tap, world } from './world.mjs';

/** Runs a test in a round of its own. */
const inRound = (make, test) => async () => {
  const w = await make();
  try { await test(w); } finally { await w.stop(); }
};
const gone = (page, text) => page.getByText(text).first().waitFor({ state: 'hidden' });
const user = page => page.evaluate(() => document.querySelector('#me')?.tooltip);
const states = async page => (await stored(page, 'lines')).map(l => l.state);
/** Something without a label, with a photo. */
async function noLabel(page, name) {
  await button(page, 'ไม่มีป้าย');
  await page.locator('#find input').fill(name);
  await button(page, 'ไม่อยู่ในรายการ บันทึกเป็นของที่เจอเพิ่ม');
  await shoot(page);
  await see(page, name);
}
const go = (page, path) => page.evaluate(to => {
  history.pushState(null, '', to);
  dispatchEvent(new PopStateEvent('popstate'));
}, path);

/** A folder with the built app that can be replaced by a "newer" one: other file names, as after a new build. */
function ownDist() {
  const dir = mkdtempSync(join(tmpdir(), 'dist-'));
  cpSync(process.env.AMS_DIST ?? join(import.meta.dirname, '../dist'), dir, { recursive: true });
  const newVersion = () => {
    const old = readdirSync(join(dir, 'assets')).find(f => /^index-.*\.js$/.test(f));
    renameSync(join(dir, 'assets', old), join(dir, 'assets/index-NEWVERSION.js'));
    for (const f of ['index.html', 'files.json'])
      writeFileSync(join(dir, f), readFileSync(join(dir, f), 'utf8').replaceAll(old, 'index-NEWVERSION.js'));
  };
  return { dir, newVersion };
}

await run({
  'two people on one phone: nobody ends an area over the lines of the other': inRound(counting, async w => {
    const page = await phone(w, 'count.a', '/count');
    await enter(page, 'WELD', 'W-01');
    await page.context().setOffline(true);
    await hold(page, 'TC-MC-0012');
    await see(page, 'เก็บไว้ในโทรศัพท์ 1 รายการ');
    await page.locator('#me').click();
    await see(page, 'ยังไม่ได้ส่ง 1 รายการ ถ้าออกจากระบบตอนนี้');
    await snap(page, 'phone-leaving');
    await button(page, 'ออกจากระบบ');
    await see(page, 'เข้าสู่ระบบ');
    await page.context().setOffline(false);
    await login(page, 'count.b');
    await go(page, `/count/${NO}/WELD`);
    await see(page, '1 รายการของคนนับ ก');
    await button(page, 'จบพื้นที่ WELD');
    await button(page, 'จบพื้นที่');
    await see(page, 'โทรศัพท์นี้ยังเก็บรายการของคนอื่น');
    await snap(page, 'phone-others-wait');
    assert.equal((await w.round()).areas.find(a => a.location === 'WELD').finishedAt, null);
    await logout(page);
    await login(page, 'count.a');
    await wait(500);
    assert.equal((await w.linesOf('TC-MC-0012'))[0].countedBy, 'คนนับ ก');
  }),

  'whoever takes the phone after a logout does not see the list': inRound(counting, async w => {
    const page = await phone(w, 'count.b', '/count');
    await see(page, 'รายการในโทรศัพท์ 61 ชิ้น');
    assert.equal((await stored(page, 'lists')).length, 1);
    await logout(page);
    assert.equal((await stored(page, 'lists')).length, 0);
    await login(page, 'staff.061');
    await go(page, `/count/${NO}/OFFICE`);
    await see(page, 'คุณไม่ได้อยู่ในรายชื่อคนนับ');
    // the login of count.b has only ended, his list is still there: it is not for the next one either
    await login2(page, 'count.b');
    await go(page, '/count');
    await see(page, 'รายการในโทรศัพท์ 61 ชิ้น');
    await login2(page, 'staff.061');
    await go(page, `/count/${NO}/OFFICE`);
    await see(page, 'คุณไม่ได้อยู่ในรายชื่อคนนับ');
    assert.doesNotMatch(await words(page), /ขาดอีก/);
  }),

  'a logout without a network counts, also after a reload with signal': inRound(counting, async w => {
    const page = await phone(w, 'count.a', '/count');
    await see(page, 'รายการในโทรศัพท์ 61 ชิ้น');
    await page.context().setOffline(true);
    await logout(page);
    await page.context().setOffline(false);
    await page.reload();
    await see(page, 'เข้าสู่ระบบ');
    await wait(500);
    assert.equal(await user(page), undefined);
    await login(page, 'count.b');
    await page.locator('#me').waitFor();
    await page.reload();
    await page.locator('#me').waitFor();
    assert.equal(await user(page), 'คนนับ ข');
  }),

  'lines go out under the name of their owner, in two tabs and with a slow answer': inRound(behindProxy, async w => {
    const page = await phone(w, 'count.a', '/count');
    await enter(page, 'WELD', 'W-01');
    await page.context().setOffline(true);
    await hold(page, 'TC-MC-0012');
    await see(page, 'เก็บไว้ในโทรศัพท์ 1 รายการ');
    await hold(page, null);
    await noLabel(page, 'เครื่องเจียร หนึ่ง');
    await noLabel(page, 'เครื่องเจียร สอง');
    await see(page, 'เก็บไว้ในโทรศัพท์ 3 รายการ กับ 2 รูป');
    w.rule = q => q.url.includes('/files') ? { after: 2500 } : {};
    await page.context().setOffline(false);
    await see(page, 'กำลังส่ง 2 รูป');
    const tab = await page.context().newPage();       // the first photo is on its way when somebody else takes the phone
    await tab.goto(w.front + '/items');
    await logout(tab);
    await login(tab, 'count.b');
    await see(tab, 'ค้นหาและรายการ');
    await page.waitForFunction(() => document.querySelector('#me')?.tooltip === 'คนนับ ข');
    await wait(3000);
    assert.deepEqual((await stored(page, 'photos')).map(p => [p.userId, p.refused]), [['count.a', undefined]]);
    assert.equal((await w.linesOf('TC-MC-0012'))[0].countedBy, 'คนนับ ก');
  }),

  'a label is counted anew after a minute, and for whoever counts again': inRound(counting, async w => {
    const page = await phone(w, 'count.a', '/count');
    await enter(page, 'WELD', 'W-01');
    await hold(page, 'TC-MC-0012');
    await see(page, 'เครื่องเชื่อมจุด 35 kVA');
    await tap(page, 'ชำรุด');
    await wait(500);
    await hold(page, 'TC-MC-0005');
    await see(page, 'ชุดเชื่อม MIG');
    await hold(page, 'TC-MC-0012');
    await see(page, 'นับแล้วเมื่อ');                    // at once: the same label, no new line
    await hold(page, null);
    const b = await w.as('count.b');                  // a colleague sees it elsewhere, then it is carried back
    const at = new Date(START + Date.now() - w.began).toISOString();
    await b.post(`/rounds/${NO}/lines`, { lines: [{
      lineId: crypto.randomUUID(), roundNo: NO, itemId: null, tagNo: 'TC-MC-0012', location: 'WELD', room: 'W-02',
      condition: 'ใช้งานอยู่', method: 'สแกน', countedAt: at }] });
    assert.equal((await w.linesOf('TC-MC-0012'))[0].result, 'ผิดที่');
    await wait(2200);
    await page.evaluate(() => { window.clockBy += 61_000; });
    await hold(page, 'TC-MC-0012');
    await see(page, 'เครื่องเชื่อมจุด 35 kVA');
    await wait(700);
    const [last] = await w.linesOf('TC-MC-0012');
    assert.deepEqual([last.result, last.countedBy, last.condition], ['ตรง', 'คนนับ ก', 'ชำรุด']);
    await hold(page, null);

    for (const area of ['WELD', 'PRESS', 'PAINT', 'OFFICE']) await w.acc.post(`/rounds/${NO}/areas/${area}/finish`);
    await logout(page);
    await login(page, 'weld.keeper');
    await go(page, `/count/${NO}/WELD?room=W-01`);
    await see(page, 'WELD / W-01');
    await hold(page, 'TC-MC-0012');
    await see(page, 'เครื่องเชื่อมจุด 35 kVA');
    assert.doesNotMatch(await words(page), /นับแล้วเมื่อ/);
    await wait(700);
    assert.equal((await w.linesOf('TC-MC-0012'))[0].countedBy, 'ผู้ดูแลพื้นที่เชื่อม');
  }),

  'a firewall that says no once does not cost a line': inRound(behindProxy, async w => {
    const page = await phone(w, 'count.a', '/count');
    await enter(page, 'WELD', 'W-01');
    await page.context().setOffline(true);
    await hold(page, 'TC-MC-0012');
    await see(page, 'เก็บไว้ในโทรศัพท์ 1 รายการ');
    let times = 0;
    w.rule = q => q.url.endsWith('/lines') && !times++ ? { status: 429 } : {};
    await page.context().setOffline(false);
    await wait(1000);
    assert.equal(times, 1);
    assert.deepEqual(await states(page), ['waiting']);
    await button(page, 'เปลี่ยนห้อง');
    await button(page, 'ส่งตอนนี้');
    await gone(page, /^ยังไม่ได้ส่ง/);
    assert.equal((await w.round()).totals['ตรง'], 1);
  }),

  'AMS is just being started again behind the web server': inRound(behindProxy, async w => {
    const page = await phone(w, 'count.a', '/count');
    await enter(page, 'WELD', 'W-01');
    await page.context().setOffline(true);
    await hold(page, 'TC-MC-0012');
    await see(page, 'เก็บไว้ในโทรศัพท์ 1 รายการ');
    w.rule = () => ({ status: 502 });
    await page.context().setOffline(false);
    await page.reload();
    await see(page, 'WELD / W-01');
    await go(page, '/count');
    await see(page, 'ต่อระบบไม่ได้ ใช้รายการที่อยู่ในโทรศัพท์');
    w.rule = () => ({});
    await button(page, 'ส่งตอนนี้');
    await gone(page, /^ยังไม่ได้ส่ง/);
    assert.equal((await w.round()).totals['ตรง'], 1);
  }),

  'the area is finished while photos still wait, and the page says so': inRound(behindProxy, async w => {
    const page = await phone(w, 'count.a', '/count');
    await enter(page, 'WELD', 'W-01');
    w.rule = q => q.url.includes('/files') ? { status: 500 } : {};
    await noLabel(page, 'เครื่องเจียร หนึ่ง');
    await noLabel(page, 'เครื่องเจียร สอง');
    await button(page, 'เปลี่ยนห้อง');
    await button(page, 'จบพื้นที่ WELD');
    await button(page, 'จบพื้นที่');
    await see(page, 'ผลนับส่งครบ เหลือ 2 รูป');
    await see(page, 'ยังไม่เคยได้รับข้อมูลพื้นที่นี้จาก คนนับ ข');
    await snap(page, 'phone-photos-left');
    assert.doesNotMatch(await words(page), /ข้อมูลส่งครบ/);
    w.rule = () => ({});
    await button(page, 'ส่งตอนนี้');
    await see(page, 'ข้อมูลส่งครบ');
    assert.deepEqual((await w.round()).follow.map(f => f.files.length), [1, 1]);
  }),

  'the copy of the app is complete after a long morning, and it is the newest version': async () => {
    const { dir, newVersion } = ownDist();
    await inRound(() => counting({ AMS_DIST: dir }), async w => {
      const page = await phone(w, 'count.a', '/');
      await page.evaluate(async () => { for (let i = 0; i < 260; i++) await (await fetch('/api/me')).text(); });
      newVersion();                                   // comes out while the page is open
      await go(page, '/count');
      await see(page, 'รายการในโทรศัพท์ 61 ชิ้น');
      assert.doesNotMatch(await words(page), /หน้านี้จะเปิดไม่ได้/);
      await emptyCache(page);
      await page.context().setOffline(true);
      const missing = [];
      page.on('requestfailed', r => !r.url().includes('/api/') && missing.push(r.url()));
      await page.reload();
      await enter(page, 'WELD', 'W-01');
      await hold(page, 'TC-MC-0012');
      await see(page, 'เครื่องเชื่อมจุด 35 kVA');
      await noLabel(page, 'เครื่องเจียร');
      await button(page, 'เปลี่ยนห้อง');
      await page.locator('#menu').click();
      await see(page, 'งานประจำวัน');
      assert.deepEqual(missing, []);
      assert.ok(await page.evaluate(() => document.querySelector('script[type=module]').src.includes('NEWVERSION')));
    })();
  },

  'a full phone opens a new version all the same': async () => {
    const { dir, newVersion } = ownDist();
    await inRound(() => counting({ AMS_DIST: dir }), async w => {
      const page = await phone(w, 'count.a', '/count');
      await enter(page, 'WELD', 'W-01');
      await page.context().setOffline(true);
      await hold(page, 'TC-MC-0012');
      await see(page, 'เก็บไว้ในโทรศัพท์ 1 รายการ');
      const { usage } = await page.evaluate(() => navigator.storage.estimate());
      const cdp = await page.context().newCDPSession(page);
      await cdp.send('Storage.overrideQuotaForOrigin', { origin: w.url, quotaSize: Math.round(usage + 20_000) });
      newVersion();
      await page.context().setOffline(false);
      await page.reload();
      await see(page, 'WELD / W-01');
      await gone(page, 'เก็บไว้ในโทรศัพท์');
      await gone(page, 'กำลังส่ง');
      assert.deepEqual(await states(page), ['sent']);
    })();
  },

  'a second tab does not move the counter to another room': inRound(counting, async w => {
    const page = await phone(w, 'count.a', '/count');
    await enter(page, 'WELD', 'W-01');
    const tab = await page.context().newPage();
    await tab.goto(`${w.url}/count/${NO}/WELD`);
    await tap(tab, 'W-02');
    await see(tab, 'WELD / W-02');
    await tab.close();
    await hold(page, 'TC-MC-0012');
    await see(page, 'เครื่องเชื่อมจุด 35 kVA');
    await hold(page, 'TC-MC-0005');
    await see(page, 'ชุดเชื่อม MIG');
    assert.deepEqual((await stored(page, 'lines')).map(l => l.room), ['W-01', 'W-01']);
  }),

  'from งานของฉัน straight into the area, with the same checks as on the count page': inRound(counting, async w => {
    const init = () => { navigator.serviceWorker.register = async () => { throw new Error('no service worker here'); }; };
    const page = await phone(w, 'count.a', '/', { init, clock: 47 * 60_000 });
    await page.getByText('ตรวจนับพื้นที่ WELD').click();
    await see(page, 'เลือกห้องที่จะนับ');
    await see(page, 'หน้านี้จะเปิดไม่ได้ตอนไม่มีสัญญาณ');
    await see(page, 'นาฬิกาโทรศัพท์ต่างจากระบบ 47 นาที');
    await see(page, 'ไปยังหน้าจอโฮม');
    await snap(page, 'phone-door');
  }),

  'the clock is set right after the list was loaded, and there is no signal to load it again': inRound(counting, async w => {
    const page = await phone(w, 'count.a', '/count', { clock: 47 * 60_000 });
    await see(page, 'นาฬิกาโทรศัพท์ต่างจากระบบ 47 นาที');
    await enter(page, 'WELD', 'W-01');
    await page.context().setOffline(true);
    await page.evaluate(() => {                       // to the settings of the phone and back
      window.clockBy -= 47 * 60_000;
      document.dispatchEvent(new Event('visibilitychange'));
    });
    await wait(300);
    await hold(page, 'TC-MC-0012');
    await see(page, 'เก็บไว้ในโทรศัพท์ 1 รายการ');
    const [{ countedAt }] = await stored(page, 'lines');
    assert.ok(Math.abs(Date.parse(countedAt) - (START + Date.now() - w.began)) < 5000, countedAt);
  }),

  'not this item: the counter takes a wrong line back': inRound(counting, async w => {
    const page = await phone(w, 'count.a', '/count'), pick = async (words, name) => {
      await page.locator('#find input').fill(words);
      await tap(page, name);
      await see(page, 'ถ่ายให้เห็น serial number');
      await shoot(page);
    };
    await enter(page, 'WELD', 'W-01');
    await button(page, 'ไม่มีป้าย');
    await pick('SW35', 'เครื่องเชื่อมจุด 35 kVA');
    await see(page, 'ขาดอีก 1 ชิ้น');
    await snap(page, 'phone-wrong-item');
    await button(page, 'ไม่ใช่ชิ้นนี้');
    await see(page, 'บันทึก เครื่องเชื่อมจุด 35 kVA ผิด ของที่อยู่ตรงหน้าคือชิ้นไหน');
    await pick('2212', 'ชุดเชื่อม MIG');
    await see(page, 'serial MG-2212-114');
    await see(page, 'ขาดอีก 1 ชิ้น');                  // the welding machine again, not the MIG
    await gone(page, 'กำลังส่ง');
    await page.waitForTimeout(500);
    assert.deepEqual([(await w.linesOf('TC-MC-0012')).length, (await w.linesOf('TC-MC-0005')).length], [0, 1]);
    assert.equal((await w.round()).totals['ตรง'], 1);
    await hold(page, 'TC-MC-0012');                    // now he stands in front of it
    await see(page, 'ครบแล้ว');
    await see(page, 'เครื่องเชื่อมจุด 35 kVA');
  }),
  'not this item: the keeper of the place has looked, and the item is missing again': inRound(() => world('followup'), async w => {
    const page = await w.open('paint.keeper', `/rounds/${NO}`, { device: 'pc' });
    await tap(page, 'เครื่องอัดลม 15 kW');
    await button(page, 'ไม่ใช่ชิ้นนี้');
    await see(page, 'คนนับบันทึกว่าเจอ เครื่องอัดลม 15 kW ที่ PAINT / PT-01');
    await page.locator('#other-name input').fill('ปั๊มลมของช่างรับเหมา');
    const file = { name: 'pump.png', mimeType: 'image/png', buffer: photo };
    await page.locator('.ask input[type=file]').setInputFiles(file);
    await see(page, 'pump.png');
    await snap(page, 'pc-wrong-item');
    await button(page, 'บันทึก');
    await see(page, 'ปั๊มลมของช่างรับเหมา');
    const { totals, follow } = (await (await w.as('acc.asset')).get(`/rounds/${NO}`)).body;
    assert.deepEqual(totals, { 'ตรง': 54, 'ผิดที่': 0, 'หาไม่เจอ': 7, 'นอกทะเบียน': 2 });
    assert.equal(follow.find(f => f.name.startsWith('ปั๊มลม')).files.length, 1);
  }),
  'the storage of the phone is full, or fails once': inRound(counting, async w => {
    const init = () => {
      const put = IDBObjectStore.prototype.put, open = IDBFactory.prototype.open;
      IDBObjectStore.prototype.put = function (...a) {
        if (window.full) throw new DOMException('full', 'QuotaExceededError');
        return put.apply(this, a);
      };
      let opens = 0;
      IDBFactory.prototype.open = function (...a) {
        if (opens++) return open.apply(this, a);
        open.call(this, 'broken', 2);
        return open.call(this, 'broken', 1);          // an older version than the one that is there: refused
      };
    };
    const page = await phone(w, 'count.a', '/', { init });
    await wait(500);
    await go(page, '/count');
    await enter(page, 'WELD', 'W-01');
    await hold(page, 'TC-MC-0012');
    await see(page, 'เครื่องเชื่อมจุด 35 kVA');
    await page.evaluate(() => { window.full = true; });
    await tap(page, 'ชำรุด');
    await see(page, 'เก็บลงโทรศัพท์ไม่ได้');
    assert.deepEqual((await stored(page, 'lines')).map(l => l.condition), ['ใช้งานอยู่']);
  }),
}, 3);

/** The session of the user before is over, and somebody else logs in on the page that says so. */
async function login2(page, next) {
  await page.context().clearCookies();
  await page.reload();
  await see(page, 'หมดเวลาแล้ว ล็อกอินใหม่');
  await login(page, next);
  await page.locator('#me').waitFor();
}
