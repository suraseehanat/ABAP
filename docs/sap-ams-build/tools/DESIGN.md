# แบบของระบบ AMS ในเล่มนี้ (สัญญากลาง)

ไฟล์นี้บอกว่าแต่ละส่วนของ `ams/` คุยกันอย่างไร ใครเป็นเจ้าของไฟล์ไหน และเรื่องของไทยแคบิเนตในแอปเดินอย่างไร เหตุผลทางบัญชีอยู่ใน `docs/sap-aa-guide` บทที่ 5, 7, 18 ถึง 24 และ 81 กติกาใดที่ไฟล์นี้ไม่ได้พูดถึง ให้ทำตามเล่มนั้น ถ้าขัดกัน ไฟล์นี้มาก่อน แล้วแจ้งคนคุมงาน

`app/` คือแอปเล็กของบทที่ 1 ปิดแล้ว ห้ามแก้ `ams/` คือระบบเต็มของบทที่ 2 ถึง 20

## กติกาของโค้ด

โค้ดถูกพิมพ์ลงหนังสือ คนอ่านต้องตามได้ทีละไฟล์

- ฟังก์ชันสั้น ไฟล์หนึ่งทำเรื่องเดียว ราว 200 บรรทัดเป็นเพดาน บรรทัดยาวไม่เกิน 130 ตัว บล็อกที่จะพิมพ์ควรไม่เกิน 100
- คอมเมนต์เป็นอังกฤษง่าย ๆ บอกเหตุผล ไม่บอกซ้ำว่าโค้ดทำอะไร ข้อความบนจอเป็นไทย ชื่อสถานะกับบทบาทเป็นคำไทยตามเล่ม Asset Accounting
- ไม่เพิ่ม dependency โดยไม่ถามคนคุมงาน Node 22.18 ขึ้นไป รัน TypeScript ตรง ๆ (ห้ามใช้ enum, namespace, parameter property) import ใส่ `.ts` เสมอ
- เวลาปัจจุบันเอาจาก `server/clock.ts` เท่านั้น ห้ามเรียก `new Date()` เปล่า หรือ `now()` ของ SQL ในโค้ดของระบบ
- เปลี่ยนข้อมูลหลายตารางต้องอยู่ใน `db.tx` เดียว แก้ `ams_item` ผ่าน `changeItem` เท่านั้น เพราะต้องมีร่องรอย
- ตรวจสิทธิ์ที่ server ทุก route ช่องที่ไม่มีสิทธิ์ต้องไม่อยู่ในคำตอบ
- error ที่คนต้องอ่านโยนเป็น `AppError(status, code)` และเพิ่มคำไทยของ code ใน `shared/messages.ts` (แต่ละโมดูลต่อท้ายใต้หัวข้อของตัวเอง) ข้อความต้องบอกว่าเกิดอะไรและทำอะไรต่อ
- จอใช้ชิ้นส่วนใน `web/ui.tsx` สถานะ โหลด ว่าง ผิดพลาด ต้องเหมือนกันทุกจอ จอมือถือใช้ได้ด้วยนิ้วโป้งข้างเดียว ปุ่มหลักอยู่ล่าง
- ห้ามแตะไฟล์ของโมดูลอื่น ถ้าต้องการให้ส่วนกลางเปลี่ยน ให้แจ้งในรายงาน ยกเว้นเพิ่มบรรทัดใน `shared/messages.ts` กับ `shared/types.ts` (เพิ่มได้ แก้ของเดิมไม่ได้)

### ทำงานพร้อมกันโดยไม่ชนกัน

- build เว็บลงโฟลเดอร์ของโมดูลตัวเอง: `npx vite build --outDir ../dist-<โมดูล>` แล้วรัน e2e ด้วย `AMS_DIST=$PWD/dist-<โมดูล>` ห้าม build ลง `dist/`
- แปลง ABAP ลงโฟลเดอร์อื่นได้ด้วยไฟล์ตั้งค่าของตัวเอง แล้วให้ SAP จำลองอ่านด้วย env `ABAP_OUTPUT` (ค่าตั้งต้น `abap/output`)
- `npx tsc -p .` เห็นไฟล์ที่คนอื่นเขียนค้างอยู่ด้วย สนใจเฉพาะ error ในไฟล์ของตัวเอง
- หยุดเฉพาะ process ที่ตัวเองเปิด ด้วย PID ห้ามใช้ `pkill` หรือ `killall`
- ไม่ commit ไม่ push ไม่แตะ git

## ส่วนกลาง (เสร็จแล้ว)

| ไฟล์ | ให้อะไร |
|---|---|
| `db/001` ถึง `005` | ตารางทั้งหมด ตามเล่ม Asset Accounting เพิ่ม `ams_user`, `ams_session`, `opened_by/opened_at/locked_at/closed_at`, `finished_by`, `note`, `created_at`, `mime/path` ถ้าต้องเพิ่มช่อง ให้สร้าง `db/01N_ชื่อโมดูล.sql` ของตัวเอง ห้ามแก้ไฟล์เดิม |
| `server/clock.ts` `db.ts` `http.ts` `auth.ts` | นาฬิกา ฐานข้อมูล (PGlite หรือ PostgreSQL จริง) router ล็อกอิน สิทธิ์ (`sight`, `looksAfter`, `leads`, `holds`, `seesMoney`) |
| `server/items.ts` | `findItems`, `itemRow`, `itemByTag`, `toItem`, `accountStatus`, `changeItem` |
| `server/outbox.ts` | `enqueue(db, {kind, itemId, effectiveOn, requestNo, payload})` คนอื่นใส่คิวผ่านตัวนี้เท่านั้น |
| `server/files.ts` `web/photo.ts` | เก็บรูปและเอกสาร ย่อและส่งรูปจากโทรศัพท์ |
| `web/App.tsx` `Shell.tsx` `Login.tsx` `router.ts` `pages.ts` `ui.tsx` `api.ts` | กรอบจอ เมนู การเปลี่ยนหน้า ชิ้นส่วนกลาง |
| `test/world.ts` | AMS ใหม่หนึ่งชุดต่อหนึ่งไฟล์ทดสอบ `world(routes, วันเวลา)` แล้ว `(await w.as('weld.keeper')).get('/items')` |
| `e2e/world.mjs` | SAP จำลอง + AMS + เบราว์เซอร์จริง `world(ฉาก)`, `open(user, path, {device, label})`, `snap(page, ชื่อ)`, `run({ชื่อ: ฟังก์ชัน})` |
| `story/seed.ts` | บริษัทวันเปิดใช้ 11.01.2027 ผู้ใช้ทุกคนรหัสผ่าน `demo` |

## โมดูลและเจ้าของไฟล์

| โมดูล | ไฟล์ | บทที่ใช้ |
|---|---|---|
| sap-read | `abap/**` ยกเว้นของ sap-write, `mock-sap/**`, `test/mock-sap.test.ts` | 02, 03, 04, 06, 07, 08, 10 |
| sap-write | `abap/src/zcl_ams_asset_change*`, `zams_message*`, `zcl_zams_change_v1_*`, BAPI จำลองใน `abap/sim/bapi/`, `mock-sap/change.mjs`, `test/mock-change.test.ts` | 05, 06, 09 |
| items | `server/routes/items.ts`, `server/todo.ts`, `web/pages/items/**`, `test/items.test.ts`, `e2e/items.mjs` | 11, 12 |
| requests | `server/requests.ts`, `server/routes/requests.ts`, `web/pages/requests/**`, `test/requests.test.ts`, `e2e/requests.mjs` | 13 |
| labels | `server/labels.ts`, `server/routes/labels.ts`, `web/Scanner.tsx`, `web/pages/labels/**`, `test/labels.test.ts`, `e2e/labels.mjs` | 14, 15 |
| count | `server/count.ts`, `server/routes/count.ts`, `web/pages/count/**`, `web/offline/**`, `web/public/**`, `test/count.test.ts`, `e2e/count.mjs` | 16, 17, 18 |
| sync | `server/sap/**`, `server/jobs/{sync,codes,values,remind,scheduler}.ts`, `server/routes/{sync,codes,values}.ts`, `web/pages/sync/**`, `test/{sap,sync,values}.test.ts`, `e2e/sync.mjs` | 03, 04, 07, 08, 10, 19 |
| sender | `server/jobs/sender.ts`, `server/conflicts.ts`, `server/routes/{outbox,conflicts}.ts`, `web/pages/sender/**`, `test/{sender,conflicts}.test.ts`, `e2e/sender.mjs` | 09, 18, 19 |
| story | `story/scenes.ts`, `e2e/year.mjs`, `test/acceptance.test.ts`, `ops/**` | 19, 20 |

## สัญญาระหว่าง AMS กับ SAP

สี่บริการ แยกกันเพราะให้สิทธิ์แยกกันได้ ชื่อช่องเป็นชื่อของ AMS วันที่เป็น Edm.DateTime ยอดเงินเป็น Edm.Decimal (ข้อความใน JSON) เลขที่เติมศูนย์อาจถูกตัดตอนส่งออก AMS จึงเติมกลับเองทุกครั้ง

| Project | บริการ | Entity set | ใช้ |
|---|---|---|---|
| `ZAMS_ASSET_V1` | `ZAMS_ASSET_V1_SRV` | `AssetSet` | อ่านหนึ่งใบด้วย key (company_code, asset_no, sub_no, key_date) เหมือนบทที่ 1 · อ่านทั้งบริษัทด้วย `$filter=company_code eq '1000' and key_date eq datetime'…'` SAP แบ่งหน้าเองด้วย `__next` / `$skiptoken` |
| `ZAMS_VALUE_V1` | `ZAMS_VALUE_V1_SRV` | `PostedValueSet` | `$filter=company_code eq '1000' and area eq '01' and fiscal_year eq '2027' and period eq '006'` |
| `ZAMS_CODE_V1` | `ZAMS_CODE_V1_SRV` | `PlantSet`, `LocationSet`, `CostCenterSet` | รหัส plant ที่ตั้ง cost center |
| `ZAMS_CHANGE_V1` | `ZAMS_CHANGE_V1_SRV` | `ChangeSet` | POST หนึ่งรายการ · GET ด้วย message_id ถามผลที่เคยตอบ |

ชื่อ `ZAMS_VALUE_V1` สั้นกว่า `ZAMS_POSTED_VALUES_V1` ที่เล่ม Asset Accounting ยกเป็นตัวอย่าง เพราะชื่อ class ที่ SEGW สร้าง (`ZCL_ZAMS_VALUE_V1_DPC_EXT`) ยาวได้ไม่เกิน 30 ตัว

**Asset** 13 ช่องของบทที่ 1 (company_code, asset_no, sub_no, key_date, asset_class, description, tag_no, serial_no, deactivation_date, cost_center, plant, location, room) เพิ่มท้ายโดยไม่เปลี่ยนรุ่น: holder_no, quantity, first_acq_date, completeness, orig_asset, dep_key, life_years, life_periods, dep_start, plan_date, plan_apc, plan_nbv, currency สองยอดหลังคือแผนสิ้นปีของ area 01 (จาก `ANLC` สูตรตามภาคผนวก A ของเล่ม Asset Accounting)

**PostedValue** company_code, asset_no, sub_no, area, fiscal_year, period (ทั้งหกช่องเป็น key), value_date, currency, asset_class, apc, accum_depr, nbv, period_dep

**Plant** plant, company_code, name · **Location** plant, location, name · **CostCenter** controlling_area, cost_center, valid_to (key), valid_from, name

**Change** message_id (Edm.String 20 เป็น key), kind (`MOVE`, `TAG`, `COUNT`), company_code, asset_no, sub_no, effective_on, fields (รายชื่อช่องที่ตั้งใจแก้ คั่นด้วยจุลภาค เช่น `location,room` ช่องที่ไม่อยู่ในนี้ SAP ไม่แตะ จึงแยก ค่าว่าง ออกจาก ไม่ได้ส่ง ได้), location, room, holder_no, tag_no, serial_no, counted_on, count_note, test_run · คำตอบเพิ่ม done (`X` เมื่ออ่านซ้ำแล้วตรง), written (`X` เมื่อเขียนจริง ว่างเมื่อค่าตรงอยู่แล้ว), changed_at
- ไม่รับ: HTTP 400 `error.code` = `AA/003` แบบ message class/number และ `error.message.value` เป็นข้อความของ SAP
- message_id เดิมที่เคยเสร็จแล้ว: ตอบผลเดิม ไม่เขียนซ้ำ แม้ค่าใน SAP จะถูกคนแก้ไปแล้ว
- POST ต้องมี `X-CSRF-Token` ที่ขอด้วย `X-CSRF-Token: Fetch` พร้อม cookie ของ session นั้น

### ปุ่มควบคุมของ SAP จำลอง

`POST /sim/{ชื่อ}` รับ JSON ไม่ต้องล็อกอิน มีเฉพาะใน SAP จำลอง asset เขียนแบบ `200012-0`

| ชื่อ | body | ผล |
|---|---|---|
| `day` | `{date}` | ปฏิทินของ SAP เดินไปถึงวันนั้น เหตุการณ์ฝั่งบัญชีของปี 2027 ที่ถึงวันแล้วเกิดขึ้น (ซื้อ โอน ตัดออก รันค่าเสื่อม) สิ่งที่ AMS เขียนไว้คงอยู่ |
| `lock` / `unlock` | `{asset, user}` / `{asset}` | มีคนเปิดทะเบียนค้างใน `AS02` ตอบ `AA/003` |
| `lose-answer` | `{}` | รายการถัดไปถูกบันทึกแล้วสายหลุดก่อนตอบ |
| `change` | `{asset, from, fields: {room: 'W-01'}}` | บัญชีแก้ใน `AS02` |
| `field` | `{asset_class, field, open}` | เปิดปิดช่องตาม screen layout ตอบ `AIST/001` |
| `down` | `{on}` | SAP ไม่ตอบ |
| `right` | `{object, on}` | ให้หรือถอนสิทธิ์ของ AMSRFC01 |
| `state` | `{asset}` | คืนแถวดิบทั้งหมดของทะเบียนนั้น ใช้ในชุดทดสอบ |

env: `SAP_PORT` (8000) `SAP_USER` `SAP_PASSWORD` `SAP_DAY` (2027-01-11) `HOST` บรรทัดแรกเมื่อพร้อม: `simulated SAP on <port>`

ฝั่ง AMS: `SAP_URL` `SAP_CLIENT` `SAP_USER` `SAP_PASSWORD` หรือ `SAP_CERT` กับ `SAP_KEY` (X.509)

## ข้อเท็จจริงที่ค้นมาแล้วและกระทบโค้ด

แหล่งและประโยคต้นทางอยู่ใน `tools/.build/facts/{setup,rights,odata,screens}.md` (ไม่ commit) ค้นที่นั่นก่อนค้นใหม่

ฝั่ง ABAP
- Gateway ไม่บังคับ sap:filterable ให้ โค้ดของเราต้องปฏิเสธ filter ที่ขาดหรือผิดเอง และ `$filter` ที่ไม่ได้เขียนรองรับจะถูกข้ามเงียบ ๆ
- 7.50 ไม่มี OFFSET ใน Open SQL (มาใน 7.51) การแบ่งหน้าใช้ key สุดท้ายเป็น token กับ `ORDER BY` และ `UP TO n ROWS` ใช้ IO_TECH_REQUEST_CONTEXT เพราะพารามิเตอร์ IT_ กับ IV_ เลิกแนะนำแล้ว
- นอก `$batch` เราต้อง commit เอง และการส่งคำตอบ HTTP ทำให้เกิด database commit เอง แถวใน ZAMS_MESSAGE จึงอาจรอดทั้งที่การแก้ทะเบียน (update task) หาย ลำดับที่ใช้: ล็อก message_id → หาใน ZAMS_MESSAGE → ทำงาน → เก็บคำตอบ → COMMIT WORK AND WAIT และต้อง ROLLBACK WORK ก่อนโยน exception ทุกครั้งหลังเขียนครั้งแรก พิจารณา `SET UPDATE TASK LOCAL`
- ไม่ระบุ leading message แล้ว `error.code` จะไม่ใช่ `AA/003` ต้องบอกใน message container
- Gateway ตอบ 500 กับ payload ที่ผิดได้ด้วย จึงห้ามแปล 500 ว่า ลองใหม่ได้ เสมอไป CSRF token ขาดได้ 403 พร้อม header `X-CSRF-Token: Required` และ 403 นั้นไม่แถม token ใหม่
- `ChangeSet` ไม่เกี่ยวกับ change set ของ `$batch` (CHANGESET_BEGIN) บอกคนอ่านครั้งเดียว
- ABAP Unit บน 7.50: `CL_ABAP_TESTDOUBLE` ใช้ได้กับ global interface test seam ใช้ได้ใน class pool และ function group ไม่มี `CL_OSQL_TEST_ENVIRONMENT` ทดสอบ sy-subrc 4 และ 12 ของ `AUTHORITY-CHECK` ด้วย

ฝั่ง AMS
- ส่ง client ของ SAP เป็น HTTP header `sap-client` ไม่ใส่ใน URL และส่ง `accept-language: en` ไม่งั้นข้อความ SAP มาตามภาษาของ user
- เปิดผ่าน http ธรรมดาจะไม่มีทั้ง `navigator.mediaDevices`, `serviceWorker`, `caches`, `navigator.storage` และ `crypto.randomUUID` ให้ตรวจ `window.isSecureContext` ก่อน
- แยกสาเหตุของกล้องด้วย `error.name` เท่านั้น `message` อาจว่าง ไฟฉายดูจาก `track.getCapabilities()`
- แถวนับเขียนลง IndexedDB ด้วย `db.transaction(store, 'readwrite', { durability: 'strict' })` เพราะค่าตั้งต้นของ Chrome ไม่รอให้ลงดิสก์
- service worker รุ่นใหม่ไม่เข้ามาเองเมื่อ reload ให้เสนอเป็นปุ่ม และไม่เสนอระหว่างนับ
- `qrcode` ใช้ระดับ M เป็นค่าตั้งต้น ต้องสั่ง H ลิงก์ 34 ตัวที่ระดับ H จุดละ 0.5 มม. กว้าง 20.5 มม.
- เรียงชื่อไทยด้วย `Intl.Collator('th', { ignorePunctuation: false })`
- ปุ่มแบบ cozy ของ UI5 สูง 36 px ต่ำกว่าที่ Apple (44) กับ Android (48) แนะนำ ปุ่มที่ใช้หน้างานต้องขยาย ตัวหนังสือสีเตือนใช้ `sapCriticalTextColor`
- ชื่อที่ห้ามตัดกลางคำใส่ `white-space: nowrap`

## ฟังก์ชันที่ข้ามโมดูล

| ฟังก์ชัน | ไฟล์ | ใครเรียก |
|---|---|---|
| `createRequest(db, user, {type, reason, itemIds, to})` → `requestNo` · `approve(db, user, no)` · `reject(db, user, no, reason)` · `cancel(db, user, no)` · `confirm(db, user, no, movedOn?)` · `postRetirement(db, user, no, {sapDocNo, fiscalYear, effectiveOn})` | `server/requests.ts` | story, count (อ่านเฉพาะตาราง) |
| `openRound(db, user, {plant, roundNo?, areas})` · `startRound` · `addLines(db, user, no, lines)` · `finishArea(db, user, no, location)` · `signArea` · `closeRound` · `roundView(db, no)` | `server/count.ts` | story |
| `reserveTags(db, user, {group, count, reservedFor})` · `printTags(db, user, tags, reason)` | `server/labels.ts` | story |
| `sap.asset(key, day)` · `sap.assets(company, day)` · `sap.values(company, area, year, period)` · `sap.codes()` · `sap.change(change)` · `sap.changeResult(id)` · class `SapError {kind, message, id?, no?}` kind: `unreachable, login, service, not_found, no_permission, no_location, refused` | `server/sap/index.ts` | sync, sender |
| `readAll(db)` · `readOne(db, key)` · `readCodes(db)` · `readPosted(db, {company, year, period})` | `server/jobs/*.ts` | story, route |
| `sendRound(db)` → สรุปรอบ | `server/jobs/sender.ts` | story, scheduler |
| `compareWithItems(db, runId)` เปิดและปิดข้อขัดแย้งหลังรอบอ่าน | `server/conflicts.ts` | sync เรียกผ่าน `import()` ถ้ามีไฟล์ |

## API ของ AMS

| Route | ใคร | โมดูล |
|---|---|---|
| GET `/api/todo` งานของฉัน: `[{title, count, path, urgent}]` | ทุกคน | items |
| GET `/api/items?q=&location=&status=&holder=&category=&page=` → `{items, total, pageSize}` · GET `/api/items/:id` · `/api/items/:id/values` · `/api/items/:id/history` · GET/POST `/api/items/:id/files` · GET `/api/files/:id` · GET `/api/tags/:tag` · GET `/api/places` | ตามสิทธิ์เห็น | items |
| GET `/api/requests?box=mine,approve,receive,all` · GET `/api/requests/:no` · POST `/api/requests` · POST `/api/requests/:no/{approve,reject,cancel,confirm,post}` · GET `/api/people?q=` | ตามตารางสิทธิ์ | requests |
| GET `/api/labels?state=free,printed,all` · POST `/api/labels/reserve` · POST `/api/labels/print` · POST `/api/labels/:tag/close` | ผู้ดูแลพื้นที่ บัญชีสินทรัพย์จองได้ | labels |
| GET/POST `/api/rounds` · GET `/api/rounds/:no` · POST `/api/rounds/:no/start` · GET `/api/rounds/:no/list` · GET/POST `/api/rounds/:no/lines` · POST `/api/rounds/:no/areas/:location/{finish,sign}` · POST `/api/rounds/:no/close` · POST `/api/lines/:lineId/files` | คนนับ บัญชี หัวหน้าแผนก | count |
| POST `/api/items/:id/refresh` · GET `/api/sync` · POST `/api/sync` · GET `/api/events` | | sync |
| GET/POST `/api/rooms` · GET `/api/codes` · POST `/api/codes/open` | ผู้ดูแลระบบ AMS | sync |
| GET/POST `/api/periods` · POST `/api/periods/publish` | บัญชีสินทรัพย์ | sync |
| GET `/api/outbox?status=` · GET `/api/outbox/:id` · POST `/api/outbox/:id/{retry,cancel}` · GET/POST `/api/freezes` · POST `/api/freezes/:id/release` | ผู้ดูแลระบบ AMS บัญชีดูได้ | sender |
| GET `/api/conflicts` · POST `/api/conflicts/:id/{see,decide}` | ผู้ดูแลพื้นที่ หัวหน้าแผนก | sender |

## หน้าของ AMS

| Path | ชื่อหน้า | โมดูล |
|---|---|---|
| `/` | งานของฉัน | items |
| `/items` `/items/:id` | ค้นหาและรายการ · หน้าเครื่อง (สี่แท็บ ข้อมูลเครื่อง มูลค่า ประวัติ รูปและเอกสาร) | items |
| `/scan` (`?tag=`) | สแกนป้าย | labels |
| `/labels` · `/labels/reprint` | พิมพ์ป้าย · พิมพ์ป้ายแทน (โทรศัพท์) | labels |
| `/requests` `/requests/new?item=` `/requests/:no` · `/approvals` · `/receipts` | คำขอ · อนุมัติคำขอ · รับมอบของ | requests |
| `/count` `/count/:no/:location` | ตรวจนับ | count |
| `/rounds` `/rounds/:no` | สรุปรอบนับ | count |
| `/sap/outbox` `/sap/outbox/:id` · `/conflicts` | รายการส่ง SAP · ข้อมูลที่ไม่ตรงกับ SAP | sender |
| `/sap/sync` · `/sap/events` · `/sap/values` · `/codes` | ผลการอ่านจาก SAP · สิ่งที่เปลี่ยนใน SAP · อ่านมูลค่าจาก SAP · รหัสที่ตั้งและห้อง | sync |

## เรื่องของปี 2027 ในแอป

เลข วัน และคน ตาม `docs/sap-aa-guide/tools/CANON.md` ฉากที่ `story/scenes.ts` ต้องเล่นได้ (ชื่อฉากใช้กับ `AMS_SCENE` และ `world('ฉาก')`)

| ฉาก | เวลา | มีอะไรแล้ว |
|---|---|---|
| `golive` | 11.01.2027 08:00 | seed ยังไม่เคยอ่าน SAP |
| `firstread` | 12.01.2027 05:00 | รอบอ่านแรกครบ รหัสที่ตั้งและ cost center |
| `january` | 03.02.2027 14:30 | เครื่องสำรองไฟเปลี่ยนไปใช้ 320017-0 เครื่องอัดลม M-000014 เข้ามา โน้ตบุ๊กส่งมอบ RQ-2027-0009 ยืนยันงวด 01/2027 |
| `asked` / `approved` | 11.02 / 12.02.2027 | RQ-2027-0015 ย้ายเครื่องเชื่อม W-01 ไป W-02 รออนุมัติ / รอรับ |
| `moved` | 15.02.2027 15:00 | รับแล้ว รายการ รอส่ง |
| `sent` | 15.02.2027 15:46 | 15:15 `AA 003` 15:30 คำตอบหาย 15:45 ส่งแล้ว tries 3 |
| `conflict` | 02.03.2027 05:10 | บัญชีแก้ห้องกลับเป็น W-01 เมื่อวาน รอบอ่านเปิดข้อขัดแย้ง |
| `resolved` | 03.03.2027 05:10 | สแกนที่ W-02 ตัดสินว่า AMS ถูก ส่งใหม่ รอบอ่านปิดเรื่อง |
| `november` | 15.11.2027 09:00 | ของครบตามเล่ม: แขนกล รถลากพาเลท ห้องพ่นสี เตาอบ เข้ามาแล้ว รถยกอยู่บางนา เครื่อง MIG เครื่องเจาะ โน้ตบุ๊กเก่า ตัดออกแล้ว เปิดรอบ CR-2027-01 |
| `counting` | 25.11.2027 08:00 | ล็อก 61 ชิ้นเมื่อ 24.11 17:00 WELD 3 PRESS 3 PAINT 2 OFFICE 53 |
| `painting` | 25.11.2027 14:15 | กำลังนับ PAINT เจอเครื่องอัดลมผิดที่ |
| `followup` | 29.11.2027 08:30 | จบทุกพื้นที่ ตรง 54 ผิดที่ 1 หาไม่เจอ 6 นอกทะเบียน 1 |
| `closed` | 01.12.2027 15:00 | ตรง 55 ผิดที่ 1 หาไม่เจอ 5 นอกทะเบียน 1 คิวผลนับ 12 รายการ |
| `closed-sent` | 01.12.2027 15:16 | ส่งแล้ว 11 (รวมย้ายเครื่องอัดลม) รอส่ง 1 (200009-0 `AA 003`) SAP ไม่รับ 1 (500003-0 `AIST 001`) |
