// Counting with a phone in a browser that is really offline, and closing the round on a PC.
//   npx vite build --outDir ../dist-count && AMS_DIST=$PWD/dist-count node e2e/count.mjs
import assert from 'node:assert/strict';
import { AREAS, button, counting, emptyCache, enter, hold, login, NO, phone, photo, shoot, START } from './count-kit.mjs';
import { run, see, SHOTS, snap, tap, world } from './world.mjs';

const errorsOf = page => {
  const all = [];
  page.on('pageerror', e => all.push(e.message));
  return all;
};

/** The rest of the count without a browser: the notebook and two chairs are not there, the press brake stands in WELD,
 *  a grinder has no label. */
async function countAlmostAll(w) {
  const as = Object.fromEntries(await Promise.all(['count.a', 'count.b', 'count.c'].map(async u => [u, await w.as(u)])));
  const items = (await as['count.a'].get(`/rounds/${NO}/list`)).body.items;
  const gone = ['M-000045', 'M-000112', 'M-000113'];
  for (const { location, counters } of AREAS) {
    const lines = items
      .filter(i => i.location === location && !gone.includes(i.itemId) && i.itemId !== 'M-000009')
      .map((i, n) => line(i, location, i.room, n));
    if (location === 'WELD')
      lines.push(
        line(
          items.find(i => i.itemId === 'M-000009'),
          'WELD',
          'W-02',
          50,
        ),
        { ...line({ itemId: null, tagNo: null }, 'WELD', 'W-01', 51), method: 'รูป', note: 'เครื่องเจียร' },
      );
    const answers = (await as[counters[0]].post(`/rounds/${NO}/lines`, { lines })).body;
    assert.ok(
      answers.every(a => a.result),
      JSON.stringify(answers.find(a => a.refused)),
    );
    assert.equal((await as[counters[0]].post(`/rounds/${NO}/areas/${location}/finish`)).body.finished, true);
  }
}
const line = (i, location, room, n) => ({
  lineId: crypto.randomUUID(),
  roundNo: NO,
  itemId: i.itemId,
  tagNo: i.tagNo,
  location,
  room,
  condition: n % 7 === 3 ? 'ไม่ได้ใช้' : 'ใช้งานอยู่',
  method: 'สแกน',
  countedAt: new Date(START + 60_000 + n * 1000).toISOString(),
});

await run(
  {
    async 'count without a network, reload in between, send when the signal is back'() {
      const w = await counting();
      try {
        const page = await phone(w, 'count.a', '/count');
        const errors = errorsOf(page);
        await see(page, 'รายการในโทรศัพท์ 61 ชิ้น');
        await snap(page, 'phone-areas');
        await enter(page);
        await snap(page, 'phone-rooms');

        await page.context().setOffline(true);
        await assert.rejects(
          page.evaluate(() => fetch('/api/me')),
          'the browser is really offline',
        );
        await tap(page, 'W-01');
        await see(page, 'ขาดอีก 2 ชิ้น');
        await hold(page, 'TC-MC-0012');
        await see(page, 'เครื่องเชื่อมจุด 35 kVA');
        await see(page, 'ขาดอีก 1 ชิ้น');
        await see(page, 'เก็บไว้ในโทรศัพท์ 1 รายการ');
        await snap(page, 'phone-scan-offline');

        await emptyCache(page);
        await page.reload();                          // still offline: app, user, room and line come from the phone
        await see(page, 'WELD / W-01');
        await see(page, 'ขาดอีก 1 ชิ้น');
        await see(page, 'เก็บไว้ในโทรศัพท์ 1 รายการ');
        await hold(page, 'TC-MC-0007');
        await see(page, 'รายการบอกว่าอยู่ PRESS / P-01');
        await snap(page, 'phone-wrong-place');
        await tap(page, 'ชำรุด');
        await see(page, 'เก็บไว้ในโทรศัพท์ 3 รายการ'); // saying more about it is a new line
        await button(page, 'สแกนครบห้องแล้ว');
        await see(page, 'ยังไม่เห็น 1 ชิ้น');
        await snap(page, 'phone-not-seen');
        assert.equal((await w.round()).totals['ตรง'], 0, 'nothing has reached the server');

        await page.context().setOffline(false);
        await page.getByText('เก็บไว้ในโทรศัพท์').waitFor({ state: 'hidden' });
        const things = await w.things();
        const of = tag => things.find(t => t.tagNo === tag).lines;
        assert.deepEqual(
          [of('TC-MC-0012').length, of('TC-MC-0012')[0].result, of('TC-MC-0007')[0].result, of('TC-MC-0007')[0].condition],
          [1, 'ตรง', 'ผิดที่', 'ชำรุด'],
        );
        assert.equal(of('TC-MC-0012')[0].countedAt.slice(0, 13), '2027-01-11T01');
        assert.deepEqual(errors, []);
      } finally {
        await w.stop();
      }
    },
    async 'a label nobody can read and a thing nobody knows, each with a photo, without a network'() {
      const w = await counting();
      try {
        const page = await phone(w, 'count.a', '/count');
        const errors = errorsOf(page);
        await enter(page);
        await page.context().setOffline(true);
        await tap(page, 'W-01');
        await button(page, 'ไม่มีป้าย');
        await page.locator('#find input').fill('2212');
        await snap(page, 'phone-no-label');
        await tap(page, 'ชุดเชื่อม MIG');
        await see(page, 'ถ่ายให้เห็น serial number');
        await snap(page, 'phone-no-label-photo');
        await shoot(page);
        await see(page, 'บอกผู้ดูแลพื้นที่ให้พิมพ์ป้ายแทน');
        await see(page, '1 รายการ กับ 1 รูป');
        await snap(page, 'phone-no-label-done');

        await button(page, 'ไม่มีป้าย');
        await page.locator('#find input').fill('เครื่องเจียร');
        await see(page, 'ไม่มีชิ้นนี้ในรายการ');
        await button(page, 'ไม่อยู่ในรายการ บันทึกเป็นของที่เจอเพิ่ม');
        await snap(page, 'phone-find');
        await shoot(page);
        await see(page, '2 รายการ กับ 2 รูป');
        await snap(page, 'phone-find-done');
        await page.context().setOffline(false);
        await page.getByText('เก็บไว้ในโทรศัพท์').waitFor({ state: 'hidden' });
        await page.getByText('กำลังส่ง').waitFor({ state: 'hidden' });
        const { totals, follow } = await w.round();
        assert.deepEqual([totals['ตรง'], totals['นอกทะเบียน']], [1, 1]);
        assert.deepEqual([follow[0].name, follow[0].who, follow[0].files.length], ['เครื่องเจียร', 'บัญชีสินทรัพย์', 1]);
        assert.deepEqual(errors, []);
      } finally {
        await w.stop();
      }
    },
    async 'an area ends when the last phone has sent everything'() {
      const w = await counting();
      try {
        const [a, b] = await Promise.all([
          phone(w, 'count.a', '/count/' + NO + '/WELD'),
          phone(w, 'count.b', '/count/' + NO + '/WELD'),
        ]);
        await Promise.all(
          [a, b].map(async p => {
            await tap(p, 'W-01');
            await see(p, 'ขาดอีก 2 ชิ้น');
          }),
        );
        await hold(a, 'TC-MC-0012');
        await see(a, 'เครื่องเชื่อมจุด 35 kVA');
        await button(a, 'เปลี่ยนห้อง');
        await button(a, 'จบพื้นที่ WELD');
        await see(a, 'ยังไม่เห็น 1 ชิ้น');
        await snap(a, 'phone-finish-ask');
        await button(a, 'จบพื้นที่');
        await see(a, 'ส่วนของคุณจบแล้ว รอ คนนับ ข');
        await snap(a, 'phone-finish-wait');
        assert.equal((await w.round()).areas.find(x => x.location === 'WELD').finishedAt, null);

        await hold(b, 'TC-MC-0005');
        await see(b, 'ชุดเชื่อม MIG');
        await button(b, 'สแกนครบห้องแล้ว');
        await button(b, 'จบพื้นที่ WELD');
        await see(b, 'เห็นครบทุกชิ้นแล้ว');
        await button(b, 'จบพื้นที่');
        await see(b, 'จบพื้นที่ WELD แล้ว');
        assert.ok((await w.round()).areas.find(x => x.location === 'WELD').finishedAt);
      } finally {
        await w.stop();
      }
    },
    async 'the login ends in the hall: the counter goes on, and the lines go out after the next login'() {
      const w = await counting();
      try {
        const page = await phone(w, 'count.a', '/count');
        await enter(page, 'WELD', 'W-01');
        await page.context().setOffline(true);
        await hold(page, 'TC-MC-0012');
        await see(page, 'เก็บไว้ในโทรศัพท์ 1 รายการ');
        await page.context().clearCookies();
        await page.context().setOffline(false);       // one bar of signal, long enough to hear that the session is over
        await see(page, 'หมดเวลาล็อกอินแล้ว');
        await snap(page, 'phone-login-over');
        await page.context().setOffline(true);
        await hold(page, 'TC-MC-0005');
        await see(page, 'เก็บไว้ในโทรศัพท์ 2 รายการ');
        await page.reload();
        await see(page, 'ครบแล้ว');
        await page.context().setOffline(false);
        await button(page, 'ล็อกอิน');
        assert.equal(await page.locator('#u input').inputValue(), 'count.a');
        await login(page, 'count.a');
        await page.getByText('หมดเวลาล็อกอินแล้ว').waitFor({ state: 'hidden' });
        await page.getByText('เก็บไว้ในโทรศัพท์').waitFor({ state: 'hidden' });
        assert.equal((await w.round()).totals['ตรง'], 2);
      } finally {
        await w.stop();
      }
    },
    async 'after the count somebody else has to look again, and a find gets its label'() {
    const w = await counting();
    try {
      await countAlmostAll(w);
      const a = await phone(w, 'count.a', `/count/${NO}/WELD`);
      await see(a, 'เลือกห้องที่จะนับซ้ำ');
      await tap(a, 'W-01');
      await hold(a, 'TC-MC-0012');
      await see(a, 'ไม่ได้บันทึก');
      await see(a, 'คุณเป็นคนนับแถวเดิม');
      await snap(a, 'phone-same-counter');
      await a.goto(w.url + '/count');
      await see(a, 'ระบบไม่รับ 1 รายการ');
      await snap(a, 'phone-refused');
      await button(a, 'อ่านแล้ว ลบออกจากโทรศัพท์');
      await a.getByText('ระบบไม่รับ').waitFor({ state: 'hidden' });

      const keeper = await phone(w, 'weld.keeper', `/count/${NO}/WELD`);
      await tap(keeper, 'W-01');
      await hold(keeper, 'TC-MC-0012');
      await see(keeper, 'เครื่องเชื่อมจุด 35 kVA');
      await hold(keeper, 'TC-MC-0013');                // the label is reserved, the item is not in AMS yet
      await see(keeper, 'เลขนี้จองไว้แล้ว');
      await snap(keeper, 'phone-is-it-the-find');
      await button(keeper, 'ใช่ คือ เครื่องเจียร (WELD / W-01)');
      await keeper.getByText('เป็นของที่เจอตอนไม่มีป้ายหรือไม่').waitFor({ state: 'hidden' });
      await keeper.waitForTimeout(500);
      const things = await w.things();
      const again = things.find(t => t.tagNo === 'TC-MC-0012').lines;
      assert.deepEqual([again.length, again[0].countedBy, again[0].recountOf], [2, 'ผู้ดูแลพื้นที่เชื่อม', again[1].lineId]);
      assert.equal((await w.round()).totals['นอกทะเบียน'], 1, 'the grinder with its label is still one thing');
    } finally {
      await w.stop();
    }
  },
  async 'a phone with a wrong clock is told so, and its lines still get the right time'() {
      const w = await counting();
      try {
        const page = await phone(w, 'count.a', '/count', { clock: 47 * 60_000 });
        await see(page, 'นาฬิกาโทรศัพท์ต่างจากระบบ 47 นาที');
        await snap(page, 'phone-clock');
        await enter(page);
        await tap(page, 'W-01');
        await hold(page, 'TC-MC-0012');
        await see(page, 'เครื่องเชื่อมจุด 35 kVA');
        await page.waitForTimeout(400);
        const { countedAt, receivedAt } = (await w.things()).find(t => t.tagNo === 'TC-MC-0012').lines[0];
        assert.ok(Math.abs(Date.parse(receivedAt) - Date.parse(countedAt)) < 5000);
      } finally {
        await w.stop();
      }
    },
    async 'the follow-up on a phone: my things first, no button that the server would refuse'() {
      const w = await world('followup');
      const page = `/rounds/${NO}`;
      try {
        const office = await w.open('office.keeper', page);
        await see(office, 'รอคุณตาม (6 ชิ้น)');
        const { y } = await office.getByText('รอคุณตาม (6 ชิ้น)').boundingBox();
        assert.ok(y < 664, `the things of the keeper begin at ${y}`);
        await snap(office, 'phone-follow');

        const weld = await w.open('weld.keeper', page);
        await tap(weld, 'เครื่องอัดลม 15 kW');
        await see(weld, 'รอหัวหน้าแผนกอนุมัติคำขอ');
        assert.equal(await weld.getByText('ขอย้ายที่', { exact: true }).count(), 0);
        await button(weld, 'ดูคำขอ RQ-2027-0057');
        await weld.waitForURL('**/requests/RQ-2027-0057');

        const head = await w.open('prod.head', page);
        await see(head, 'เซ็นได้เมื่อตามครบ เหลือ 2 ชิ้น');
        const signs = await head.locator('ui5-button', { hasText: 'เซ็นรับผล' }).allTextContents();
        assert.deepEqual(signs, ['เซ็นรับผล PAINT', 'เซ็นรับผล PRESS']);
        await snap(head, 'phone-sign');
      } finally {
        await w.stop();
      }
    },
    async 'open a round, follow what is missing, sign, close'() {
      const w = await world('golive', { sap: false });
      w.began = Date.now();
      w.acc = await w.as('acc.asset');
      const round = async () => (await w.acc.get(`/rounds/${NO}`)).body;
      const pc = async (user, path = `/rounds/${NO}`) => w.open(user, path, { device: 'pc' });
      try {
        const acc = await pc('acc.asset', '/rounds');
        await see(acc, 'ยังไม่เคยตรวจนับ');
        await button(acc, 'เปิดรอบใหม่');
        for (const { location, counters } of AREAS) {
          const box = acc.locator(`ui5-multi-combobox[accessible-name="คนนับ ${location}"]`);
          await box.locator('input').click();
          for (const c of counters) {
            await acc.keyboard.type({ 'count.a': 'คนนับ ก', 'count.b': 'คนนับ ข', 'count.c': 'คนนับ ค' }[c]);
            await acc.keyboard.press('Enter');
            await acc.waitForTimeout(150);
          }
          await acc.keyboard.press('Tab');
        }
        await snap(acc, 'pc-open');
        await button(acc, 'บันทึก');
        await see(acc, 'ตรวจนับ ' + NO);
        await see(acc, 'คนนับ ก, คนนับ ข');
        await snap(acc, 'pc-ready');
        await button(acc, 'เริ่มนับ');
        await see(acc, 'ต้องนับ 61 ชิ้น');
        await snap(acc, 'pc-counting');

        await countAlmostAll(w);
        await acc.reload();
        await see(acc, 'รอคนอื่นตาม (4 ชิ้น)');
        await see(acc, 'เหลือ 5 ชิ้นที่ยังไม่มีข้อสรุป');
        await snap(acc, 'pc-follow');
        await tap(acc, 'รายชิ้น');
        await see(acc, 'เครื่องตัดเหล็ก 3 เมตร');
        await snap(acc, 'pc-items');
        await tap(acc, 'ส่งไป SAP');
        await see(acc, '200008-0');
        await snap(acc, 'pc-sap-before');

        const holder = await phone(w, 'staff.061', '/count');
        await see(holder, 'ไม่มีใครเจอของที่คุณถืออยู่');
        await snap(holder, 'phone-held');
        await shoot(holder);
        await see(holder, 'ส่งแล้ว 1 รูป');
        await snap(holder, 'phone-held-sent');

        const office = await pc('office.keeper');
        await see(office, 'มีรูปแล้ว รอตรวจ');
        await tap(office, 'โน้ตบุ๊ก 14 นิ้ว');
        await office.waitForFunction(() => [...document.querySelectorAll('.count-shots img')].some(i => i.naturalWidth));
        await snap(office, 'pc-check-photo');
        await button(office, 'รูปถูกต้อง บันทึกว่าเจอ');
        await see(office, 'รอคุณตาม (2 ชิ้น)');
        await tap(office, 'เก้าอี้สำนักงาน 2 ชิ้น');
        await office.locator('#note input').fill('ค้นห้องประชุมกับห้องเก็บของแล้ว ไม่พบ');
        await button(office, 'บันทึก');
        await see(office, 'ไม่พบ');
        await snap(office, 'pc-note');
        for (const n of [1, 2]) {
          // the chairs are lent to a trade fair, and there is a paper for it
          await button(office, 'ยืนยันด้วยเอกสาร');
          await office.locator('#paper input').fill('ใบยืม LN-0042');
          if (n === 1) await snap(office, 'pc-paper');
          await button(office, 'บันทึก');
          await see(office, n === 1 ? 'รอคุณตาม (1 ชิ้น)' : 'รอคนอื่นตาม (2 ชิ้น)');
          if (n === 1) await tap(office, 'เก้าอี้สำนักงาน');
        }
        const press = await w.as('press.keeper');     // the press brake is carried back, and the keeper scans it
        assert.equal(
          (
            await press.post(`/rounds/${NO}/lines`, {
              lines: [{ ...line({ itemId: 'M-000009', tagNo: 'TC-MC-0009' }, 'PRESS', 'P-02', 0), countedAt: '' }],
            })
          ).body[0].refused,
          'line_bad',
        );
        assert.equal(
          (
            await press.post(`/rounds/${NO}/lines`, {
              lines: [
                {
                  ...line({ itemId: 'M-000009', tagNo: 'TC-MC-0009' }, 'PRESS', 'P-02', 0),
                  countedAt: new Date(START + Date.now() - w.began).toISOString(),
                },
              ],
            })
          ).body[0].result,
          'ตรง',
        );

        await acc.reload();
        await tap(acc, 'เครื่องเจียร');
        await acc
          .locator('.count-ways ui5-file-uploader input')
          .setInputFiles({ name: 'back.png', mimeType: 'image/png', buffer: photo });
        await see(acc, 'ตามแล้ว (1 ชิ้น)');
        await snap(acc, 'pc-answered');
        const head = await pc('prod.head');
        for (const { location } of AREAS) {
          await button(head, `เซ็นรับผล ${location}`);
          await head.getByRole('button', { name: `เซ็นรับผล ${location}` }).waitFor({ state: 'hidden' });
        }
        await snap(head, 'pc-signed');
        const lost = { phoneId: crypto.randomUUID(), location: 'WELD', waiting: 2, done: false };
        await (await w.as('count.b')).post(`/rounds/${NO}/phone`, lost);         // a phone that was never heard of again
        await acc.reload();
        await button(acc, 'ปิดรอบ');
        await see(acc, 'คนนับ ข พื้นที่ WELD ค้าง 2 รายการ');
        await snap(acc, 'pc-close-phones');
        await button(acc, 'ปิดรอบโดยไม่รอ');
        await see(acc, 'ปิดรอบเมื่อ');
        await tap(acc, 'ส่งไป SAP');
        await see(acc, 'รอส่ง');
        await snap(acc, 'pc-sap');
        await button(acc, 'พิมพ์ผล');
        if (SHOTS) await acc.pdf({ path: `${SHOTS}/report.pdf`, format: 'A4' });
        assert.equal((await round()).status, 'ปิดแล้ว');
      } finally {
        await w.stop();
      }
    },
  },
  2,
);
