# แบบของระบบ AMS ในเล่มนี้ (สัญญากลาง)

ไฟล์นี้บอกว่าแต่ละส่วนของ `ams/` คุยกันอย่างไร ใครเป็นเจ้าของไฟล์ไหน และเรื่องของไทยแคบิเนตในแอปเดินอย่างไร เหตุผลทางบัญชีอยู่ใน `docs/sap-aa-guide` บทที่ 5, 7, 18 ถึง 24 และ 81 กติกาใดที่ไฟล์นี้ไม่ได้พูดถึง ให้ทำตามเล่มนั้น ถ้าขัดกัน ไฟล์นี้มาก่อน แล้วแจ้งคนคุมงาน

`app/` คือแอปเล็กของบทที่ 1 ปิดแล้ว ห้ามแก้ `ams/` คือระบบเต็มของบทที่ 2 ถึง 20

## กติกาของโค้ด

โค้ดถูกพิมพ์ลงหนังสือ คนอ่านต้องตามได้ทีละไฟล์

- ฟังก์ชันสั้น ไฟล์หนึ่งทำเรื่องเดียว ราว 200 บรรทัดเป็นเพดาน บรรทัดยาวไม่เกิน 130 ตัว บล็อกที่จะพิมพ์ควรไม่เกิน 100
- คอมเมนต์เป็นอังกฤษง่าย ๆ บอกเหตุผล ไม่บอกซ้ำว่าโค้ดทำอะไร ข้อความบนจอเป็นไทย ชื่อสถานะกับบทบาทเป็นคำไทยตามเล่ม Asset Accounting
- ไม่เพิ่ม dependency โดยไม่ถามคนคุมงาน `abap:build` ดึง open-abap-core รุ่นที่ปักไว้ใน `abap/transpile.json` (`ref`) จาก github.com Node 22.18 ขึ้นไป รัน TypeScript ตรง ๆ (ห้ามใช้ enum, namespace, parameter property) import ใส่ `.ts` เสมอ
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
| `db/001` ถึง `005` | ตารางทั้งหมด ตามเล่ม Asset Accounting เพิ่ม `ams_user`, `ams_session`, `opened_by/opened_at/locked_at/closed_at`, `finished_by`, `note`, `created_at`, `mime/path` ช่องและตารางที่โมดูลเพิ่มเองอยู่ใน `db/011_requests` `012_labels` `013_count` `015_sync` `016_sender` `017_missing` `018_closed_round` (ไม่มี 014) |
| `server/index.ts` `demo.ts` `migrate.ts` | เปิดโปรแกรม (`AMS_SCENE`, `AMS_JOBS=1`, `HOST`, `PORT`) · `npm run demo` · `npm run migrate` ด้วยเจ้าของตาราง |
| `server/sap/check.ts` | `npm run check-sap -- 1000 200012-0 2027-01-11` ลองสี่บริการกับ SAP ที่ `SAP_URL` ชี้ จำลองหรือจริงก็ได้ อ่านอย่างเดียว การแก้ส่งแบบ test run ด้วยห้องเดิม จึงไม่ถึง BAPI ค่าที่ตั้งผิดได้ `FAIL  the settings of AMS` บรรทัดเดียว ยังไม่ถาม SAP |
| `server/clock.ts` `db.ts` `http.ts` `auth.ts` | นาฬิกา ฐานข้อมูล (PGlite หรือ PostgreSQL จริง `db.tx` ซ้อนกันได้ ตัวในคือ savepoint) router ล็อกอิน (scrypt N 16384 r 8 p 5 ตาม OWASP เปลี่ยนค่าแล้วรหัสเดิมใช้ไม่ได้ ล็อกอินสำเร็จทุกครั้งลบ session ที่หมดอายุ) สิทธิ์ (`sight`, `looksAfter`, `leads`, `holds`, `seesMoney`) คำตอบ JSON ทุกครั้งมี header `date` ตามนาฬิกาของ AMS |
| `server/routes/auth.ts` `routes/index.ts` | ล็อกอิน · รวม route ของทุกโมดูลเป็นรายการเดียว ใช้ทั้งโปรแกรมและชุดทดสอบ |
| `server/items.ts` `item-values.ts` `item-files.ts` `history.ts` | `findItems`, `itemRow`, `itemByTag`, `toItem`, `maySee`, `accountStatus`, `changeItem` · เลข SAP และยอดของของ · ไฟล์ของของ · ประวัติจากทุกตาราง |
| `server/outbox.ts` | `enqueue(db, {kind, itemId, effectiveOn, requestNo, payload})` คนอื่นใส่คิวผ่านตัวนี้เท่านั้น |
| `server/files.ts` `web/photo.ts` `web/PhotoButton.tsx` | เก็บรูปและเอกสาร (ดูไบต์แรกว่าตรงชนิด) ย่อและส่งรูปจากโทรศัพท์ ปุ่มถ่ายรูปปุ่มเดียวของทั้งแอป |
| `shared/types.ts` | รวมจาก `shared/types/{basics,items,requests,labels,count,sync,sender}.ts` import ที่เดียวเหมือนเดิม |
| `shared/{tag,room,count,sap,day}.ts` | กติกาที่จอกับ server ใช้ร่วมกัน เลขป้าย ชื่อห้อง ผลการนับ เมื่อไรถือว่า AMS กับ SAP ตรงกัน วันที่ |
| `shared/messages.ts` `shared/sap-messages.ts` | คำไทยของทุก code · ความหมายของคำตอบ SAP ใครแก้ ระบบทำอะไรต่อ |
| `web/App.tsx` `Shell.tsx` `Boundary.tsx` `Login.tsx` `router.ts` `pages.ts` `ui.tsx` `Ask.tsx` `api.ts` | กรอบจอ เมนู การเปลี่ยนหน้า ชิ้นส่วนกลาง (`Page`, `Strip`, `Waiting`, `Empty`, `Card`, `Back`, `useLoad`, `useAction`, `day`, `time`, `tone`) กล่องคำถาม ออกจากระบบแล้วคนถัดไปเริ่มที่หน้าแรก · session หมดขณะเปิด dialog อยู่ `useAction` ส่งสัญญาณ `ams-ask` แล้วฟอร์มล็อกอินขึ้นทับ dialog เอง สิ่งที่กรอกยังอยู่ · 429 ที่ไม่มี code ของ AMS ได้คำของตัวเอง (`too_many`) แต่ `ApiError.code` ยังเป็น `server` โทรศัพท์จึงส่งแถวเดิมใหม่ · หน้าที่ล้มขณะวาดเหลือข้อความกับปุ่มเปิดใหม่ แถบบนกับเมนูยังอยู่ · `tone` รับเฉพาะคำใน `TONES` เพิ่มสถานะแล้วไม่ใส่ที่นั่น `npm run typecheck` จะไม่ผ่าน · `day` รับทั้งวันที่และเวลา (เวลาแปลงเป็นวันของไทยก่อน) · จอแคบกว่า 960 px ทุกปุ่มสูงอย่างน้อย 44 px ปุ่มในแถบกับกล่องคำถาม 48 px |
| `test/world.ts` `test/proxy.ts` | AMS ใหม่หนึ่งชุดต่อหนึ่งไฟล์ทดสอบ `world(routes, วันเวลา)` แล้ว `(await w.as('weld.keeper')).get('/items')` แต่ละคนล็อกอินครั้งเดียว และอีกครั้งเมื่อหมดกะ · ตัวกลางที่ทำคำตอบของ SAP เสีย |
| `e2e/world.mjs` | SAP จำลอง + AMS + เบราว์เซอร์จริง `world(ฉาก)`, `open(user, path, {device, height, label, name, clock, scripts, at})`, `snap(page, ชื่อ)`, `run({ชื่อ: ฟังก์ชัน})` เวลาที่อยู่ระหว่างสองฉากใช้ `world(ฉาก, {play: async p => …})` p มีฐานข้อมูลกับทุกฟังก์ชันของ `story/helpers.ts` นาฬิกาของเบราว์เซอร์อยู่ที่เวลาของฉากเสมอ `snap` แบบ `fullPage` ยืดจอก่อน ปุ่มจึงอยู่ท้ายภาพ สคริปต์จบเมื่อไร (จบเอง error หรือโดนหยุด) โปรแกรมที่เปิดไว้จบตาม |
| `story/seed.ts` | บริษัทวันเปิดใช้ 11.01.2027 ผู้ใช้ทุกคนรหัสผ่าน `demo` |

## โมดูลและเจ้าของไฟล์

| โมดูล | ไฟล์ | บทที่ใช้ |
|---|---|---|
| sap-read | `abap/**` ยกเว้นของ sap-write (`zcl_ams_asset_reader`, `zcl_ams_posted_values`, `zcl_ams_codes`, `zcl_ams_asset_right`, `zcl_ams_filter`, `zcl_ams_http_error`, `zcx_ams_asset`, `zcl_zams_{asset,value,code}_v1_dpc_ext`, `zams_s_*`), `mock-sap/**`, `test/mock-sap.test.ts` | 02, 03, 04, 06, 07, 08, 10 |
| sap-write | `abap/src/zcl_ams_asset_change*`, `zcl_ams_change_message*`, `zif_ams_change_sap`, `zcl_ams_change_sap`, `zcx_ams_change`, `zams_message*` (ตาราง function group และ update function), `zams.msag`, `zcl_zams_change_v1_*`, BAPI จำลองใน `abap/sim/bapi/`, `mock-sap/change.mjs`, `test/mock-change.test.ts` | 05, 06, 09 |
| items | `server/routes/items.ts`, `server/{todo,history,item-files,item-values}.ts`, `web/pages/items/**`, `test/items.test.ts`, `e2e/items.mjs` | 11, 12 |
| requests | `server/{requests,request-rules,request-move,request-steps,request-view}.ts`, `server/routes/requests.ts`, `db/011`, `web/pages/requests/**`, `test/requests.test.ts`, `e2e/requests.mjs` | 13 |
| labels | `server/labels.ts`, `server/routes/labels.ts`, `db/012`, `web/Scanner.tsx` (หน้าที่ไม่มีช่องพิมพ์เลขส่งคำของตัวเองทาง `words`), `web/pages/labels/**`, `test/labels.test.ts`, `e2e/{labels,label}.mjs` | 14, 15 |
| count | `server/count.ts`, `server/count-{open,lines,effects,follow,people,phone,view,lists}.ts`, `server/routes/count.ts`, `shared/count.ts`, `db/{013,018}`, `web/pages/count/**`, `web/offline/**`, `web/public/**`, `vite.config.ts` (`files.json`), `test/count{,-rules,-changes}.test.ts`, `e2e/{count,hall,rounds,count-kit}.mjs` | 16, 17, 18 |
| sync | `server/sap/**`, `server/jobs/{runs,copy,changes,sync,codes,values,period,remind,scheduler}.ts`, `server/routes/{sync,codes,values}.ts`, `shared/{room,sap}.ts`, `db/{015,017}`, `web/pages/sync/**`, `test/{sap,sync,values,answers}.test.ts`, `e2e/sync.mjs` | 03, 04, 07, 08, 10, 19 |
| sender | `server/jobs/sender.ts`, `server/{outbox,outbox-rules,outbox-steps,outbox-view,freezes,conflicts,conflict-steps,conflict-view}.ts`, `server/routes/{outbox,conflicts}.ts`, `shared/sap-messages.ts`, `db/016`, `web/pages/sender/**`, `test/{sender,conflicts}.test.ts`, `e2e/sender.mjs` | 09, 18, 19 |
| story | `story/{scenes,helpers,spring,year,count,forklift,picture}.ts`, `e2e/year.mjs`, `test/{acceptance,roles,backup}.test.ts`, `ops/**`, `server/migrate.ts` | 19, 20 |

## สัญญาระหว่าง AMS กับ SAP

สี่บริการ แยกกันเพราะให้สิทธิ์แยกกันได้ ชื่อช่องเป็นชื่อของ AMS วันที่เป็น Edm.DateTime ยอดเงินเป็น Edm.Decimal (ข้อความใน JSON) เลขที่เติมศูนย์อาจถูกตัดตอนส่งออก AMS จึงเติมกลับเองทุกครั้ง

| Project | บริการ | Entity set | ใช้ |
|---|---|---|---|
| `ZAMS_ASSET_V1` | `ZAMS_ASSET_V1_SRV` | `AssetSet` | อ่านหนึ่งใบด้วย key (company_code, asset_no, sub_no, key_date) เหมือนบทที่ 1 · อ่านทั้งบริษัทด้วย `$filter=company_code eq '1000' and key_date eq datetime'…'` SAP แบ่งหน้าเองด้วย `__next` / `$skiptoken` (หน้าละ 500 ใน SAP จำลองหน้าละ 10) |
| `ZAMS_VALUE_V1` | `ZAMS_VALUE_V1_SRV` | `PostedValueSet` | `$filter=company_code eq '1000' and area eq '01' and fiscal_year eq '2027' and period eq '006'` |
| `ZAMS_CODE_V1` | `ZAMS_CODE_V1_SRV` | `PlantSet`, `LocationSet`, `CostCenterSet` | รหัส plant ที่ตั้ง cost center |
| `ZAMS_CHANGE_V1` | `ZAMS_CHANGE_V1_SRV` | `ChangeSet` | POST หนึ่งรายการ · GET ด้วย message_id ถามผลที่เคยตอบ |

ชื่อ `ZAMS_VALUE_V1` สั้นกว่า `ZAMS_POSTED_VALUES_V1` ที่เล่ม Asset Accounting ยกเป็นตัวอย่าง เพราะชื่อ class ที่ SEGW สร้าง (`ZCL_ZAMS_VALUE_V1_DPC_EXT`) ยาวได้ไม่เกิน 30 ตัว

**Asset** 13 ช่องของบทที่ 1 (company_code, asset_no, sub_no, key_date, asset_class, description, tag_no, serial_no, deactivation_date, cost_center, plant, location, room) เพิ่มท้ายโดยไม่เปลี่ยนรุ่น: holder_no, quantity, first_acq_date, completeness, orig_asset, dep_key, life_years, life_periods, dep_start, plan_date, plan_apc, plan_nbv, currency สองยอดหลังคือแผนสิ้นปีของ area 01 (จาก `ANLC` สูตรตามภาคผนวก A ของเล่ม Asset Accounting) รวม 26 ช่อง ปีที่ยังไม่มีแถวใน `ANLC` ตอบ 404 `No plan values for this fiscal year` จนกว่าจะยกยอดด้วย `FAGLGVTR`

**PostedValue** company_code, asset_no, sub_no, area, fiscal_year, period (ทั้งหกช่องเป็น key), value_date, currency, asset_class, apc, accum_depr, nbv, period_dep

โครงของทุก entity อยู่ใน `abap/src` เป็น structure ใน `SE11` ให้ Import เข้า `SEGW`: `ZAMS_S_ASSET`, `ZAMS_S_POSTED_VALUE`, `ZAMS_S_PLANT`, `ZAMS_S_LOCATION`, `ZAMS_S_COST_CENTER`, `ZAMS_S_CHANGE`

บริการอ่านปฏิเสธด้วย 400 เมื่อ filter ขาด ไม่รู้จัก ยาวเกิน ไม่ใช่ `eq` หรือแปลงเป็น select options ไม่ได้ (เช่น `or` ข้ามสองช่อง) และเมื่อส่ง `$top` `$skip` `$orderby` `$count` `$inlinecount` มา ข้อความเหตุผลของเรามีรายละเอียดต่อท้ายได้ เช่น `No authorization for this asset: asset class 00003200` ฝั่ง AMS จึงเทียบต้นประโยค (`server/sap/error.ts`)

คำตอบของ `AssetSet` กับ `PostedValueSet` ต้องมีครบทุกช่องที่ AMS ใช้ ช่องว่างได้ แต่ขาดไม่ได้ ขาดช่องเดียว AMS ไม่รับทั้งรอบ (`sap_service: holder_no is missing in the answer`) เพิ่มช่องใหม่จึงต้องขึ้นฝั่ง SAP ก่อน

**Plant** plant, company_code, name · **Location** plant, location, name · **CostCenter** controlling_area, cost_center, valid_to (key), valid_from, name

**Change** message_id (Edm.String 20 เป็น key), kind (`MOVE`, `TAG`, `COUNT`), company_code, asset_no, sub_no, effective_on, fields (รายชื่อช่องที่ตั้งใจแก้ คั่นด้วยจุลภาค เช่น `location,room` ช่องที่ไม่อยู่ในนี้ SAP ไม่แตะ จึงแยก ค่าว่าง ออกจาก ไม่ได้ส่ง ได้), location, room, holder_no, tag_no, serial_no, counted_on, count_note, test_run · คำตอบเพิ่ม done (`X` เมื่ออ่านซ้ำแล้วตรง), written (`X` เมื่อเขียนจริง ว่างเมื่อค่าตรงอยู่แล้ว), changed_at (ข้อความ `2027-02-15T15:30:05` ตามนาฬิกาของ SAP)
- ไม่รับ: HTTP 400 `error.code` = `AA/003` แบบ message class/number และ `error.message.value` เป็นข้อความของ SAP
- message_id เดิมที่เคยเสร็จแล้ว: ตอบผลเดิม ไม่เขียนซ้ำ แม้ค่าใน SAP จะถูกคนแก้ไปแล้ว ถ้าค่าที่ส่งมาไม่เหมือนครั้งแรก ตอบ `ZAMS/005`
- ข้อความของเราเอง `ZAMS/001` ถึง `ZAMS/008` อยู่ใน `zams.msag` ความหมายไทยอยู่ใน `shared/sap-messages.ts` ไม่มีสิทธิ์แก้ตอบ 400 `AA/048`
- GET `ChangeSet('…')` ที่ไม่เคยมี ตอบ 404 `ZAMS/006`
- POST ต้องมี `X-CSRF-Token` ที่ขอด้วย `X-CSRF-Token: Fetch` พร้อม cookie ของ session นั้น

### ปุ่มควบคุมของ SAP จำลอง

`POST /sim/{ชื่อ}` รับ JSON ไม่ต้องล็อกอิน มีเฉพาะใน SAP จำลอง asset เขียนแบบ `200012-0`

| ชื่อ | body | ผล |
|---|---|---|
| `reset` | `{}` | กลับไป 11.01.2027 เหมือนเพิ่งเปิดโปรแกรม ลืม message_id เก่า ทุกฉากกดปุ่มนี้ก่อน |
| `day` | `{date}` | ปฏิทินของ SAP เดินไปถึงวันนั้น เหตุการณ์ฝั่งบัญชีของปี 2027 ที่ถึงวันแล้วเกิดขึ้น (ซื้อ โอน ตัดออก รันค่าเสื่อม) สิ่งที่ AMS เขียนไว้คงอยู่ เดินหน้าอย่างเดียว |
| `lock` / `unlock` | `{asset, user}` / `{asset}` | มีคนเปิดทะเบียนค้างใน `AS02` ตอบ `AA/003` |
| `lose-answer` | `{}` | รายการถัดไปถูกบันทึกแล้วสายหลุดก่อนตอบ |
| `change` | `{asset, from, fields: {room: 'W-01'}}` | บัญชีแก้ใน `AS02` ค่าเขียนแบบที่ SAP เก็บ เช่น cost_center `0000001040` |
| `put` | `{table, row}` | ใส่แถวดิบหนึ่งแถวในตารางใดก็ได้ เช่น ที่ตั้งใหม่ใน `T499S` |
| `field` | `{asset_class, field, open}` | เปิดปิดช่องตาม screen layout ตอบ `AIST/001` เริ่มต้น class 5000 ปิดช่อง `counted_on` อยู่ |
| `down` | `{on}` | SAP ไม่ตอบ |
| `right` | `{object, on, asset_class?, service?}` | ให้หรือถอนสิทธิ์ของ AMSRFC01 `A_S_ANLKL` ทั้งหมดหรือ class เดียว `S_SERVICE` ทั้งหมดหรือบริการเดียว เช่น `{"object":"S_SERVICE","service":"ZAMS_VALUE_V1_SRV","on":false}` |
| `state` | `{asset}` | คืนแถวดิบทั้งหมดของทะเบียนนั้น ใช้ในชุดทดสอบ |

env: `SAP_PORT` (8000) `SAP_USER` `SAP_PASSWORD` `SAP_DAY` (2027-01-11) `SAP_PAGE` (10) `SAP_ZEROS=1` (ไม่ตัดศูนย์) `SAP_DOWN=1` `SAP_CA` `SAP_TLS_KEY` `SAP_TLS_CERT` (HTTPS กับใบรับรอง) `ABAP_OUTPUT` `HOST` บรรทัดแรกเมื่อพร้อม: `simulated SAP on <port>`

ฝั่ง AMS: `SAP_URL` `SAP_CLIENT` `SAP_USER` `SAP_PASSWORD` หรือ `SAP_CERT` กับ `SAP_KEY` (X.509) อ่านใหม่ทุกครั้งก่อนเรียก ตัวอย่างครบอยู่ใน `ops/ams.env.example` ใบรับรองกับกุญแจต้องตั้งทั้งคู่ ไม่ตั้งรหัสผ่านแล้วใช้ `demo` ให้เองเฉพาะเมื่อไม่มี `SAP_URL` หรือชี้มาที่ localhost ค่าที่ตั้งผิดได้ `SapError` ชนิด `login` โดยไม่ถาม SAP ไฟล์ที่หาไม่เจอได้ `unreachable` · `AMS_TAG_URL` มีหรือไม่มี / ปิดท้ายก็ได้ · งานสำรองมีไฟล์ของตัวเองตาม `ops/backup.env.example` รหัสผ่านใน `DATABASE_URL` ไม่ขึ้นบนบรรทัดคำสั่ง (`ops/no-password.sh`)

## ข้อเท็จจริงที่ค้นมาแล้วและกระทบโค้ด

แหล่งและประโยคต้นทางอยู่ใน `tools/.build/facts/{setup,rights,odata,screens}.md` (ไม่ commit) ค้นที่นั่นก่อนค้นใหม่

ฝั่ง ABAP
- Gateway ไม่บังคับ sap:filterable ให้ โค้ดของเราต้องปฏิเสธ filter ที่ขาดหรือผิดเอง และ `$filter` ที่ไม่ได้เขียนรองรับจะถูกข้ามเงียบ ๆ
- 7.50 ไม่มี OFFSET ใน Open SQL (มาใน 7.51) การแบ่งหน้าใช้ key สุดท้ายเป็น token กับ `ORDER BY` และ `UP TO n ROWS` ใช้ IO_TECH_REQUEST_CONTEXT เพราะพารามิเตอร์ IT_ กับ IV_ เลิกแนะนำแล้ว
- นอก `$batch` เราต้อง commit เอง และการส่งคำตอบ HTTP ทำให้เกิด database commit เอง แถวใน ZAMS_MESSAGE จึงอาจรอดทั้งที่การแก้ทะเบียน (update task) หาย ลำดับที่ใช้: หาใน ZAMS_MESSAGE → ทำงาน → เก็บคำตอบด้วย update function `Z_AMS_MESSAGE_ADD` (IN UPDATE TASK) → COMMIT WORK AND WAIT → อ่านซ้ำ และต้อง ROLLBACK WORK ก่อนโยน exception ทุกครั้งหลังเขียนครั้งแรก ไม่มี enqueue สองข้อความพร้อมกันตัดสินด้วย primary key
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
| `openRound(db, user, {plant, roundNo?, areas: [{location, counters}]})` → `roundNo` · `startRound` · `addLines(db, user, no, lines)` (ไม่โยน error รายแถว ดู `refused` ในคำตอบ) · `finishArea(db, user, no, location, phoneId?)` · `reportPhone(db, user, no, {phoneId, location, waiting, done})` → `{finished}` · `changeCounters(db, user, no, location, counters)` · `deleteRound(db, user, no)` · `signArea` · `closeRound(db, user, no, withoutPhones?)` · `roundView(db, no)` | `server/count.ts` | story |
| `reserveTags(db, user, {group, count, reservedFor})` · `printTags(db, user, tags, reason)` · `reprintTag` · `closeTag` | `server/labels.ts` | story |
| `sap.asset(key, day)` · `sap.assets(company, day)` · `sap.values(company, area, year, period)` · `sap.codes()` · `sap.change(change)` · `sap.changeResult(id)` · class `SapError {kind, message, id?, no?}` kind: `unreachable, login, service, not_found, no_permission, no_location, no_plan, refused` | `server/sap/index.ts` | sync, sender |
| `readAll(db, missingIsTrue?: string[])` · `readOne(db, key)` · `readCodes(db, missingIsTrue?: string[])` · `confirmPeriod` → `readPosted(db, {company, year, period})` → `publishPeriod` · `overdue(db)` เรื่องที่ค้างเกินเวลา | `server/jobs/*.ts` | story, route |
| `sendRound(db)` → `{roundId, sent, waiting, refused}` · `tick(db)` หนึ่งจังหวะของตัวตั้งเวลา | `server/jobs/{sender,scheduler}.ts` | story, scheduler |
| `compareWithItems(db, runId)` เปิดและปิดข้อขัดแย้งใน transaction ของรอบอ่าน · `see` · `decide` | `server/conflicts.ts`, `server/conflict-steps.ts` | sync, story, route |
| `play(db, scene, after?)` เล่นเรื่องถึงฉากนั้น | `story/scenes.ts` | `server/index.ts`, ชุดทดสอบ |

## API ของ AMS

| Route | ใคร | โมดูล |
|---|---|---|
| POST `/api/login` · POST `/api/logout` · GET `/api/me` | ทุกคน | กลาง |
| GET `/api/todo` งานของฉัน: `[{title, count, path, urgent}]` count เป็น null เมื่อเหลือแค่กดปุ่ม | ทุกคน | items |
| GET `/api/items?q=&plant=&location=&room=&status=&holder=&category=&page=` → `{items, total, pageSize, value}` · GET `/api/items/:id` (มี `may` บอกว่าทำอะไรได้) · `/api/items/:id/values` · `/api/items/:id/history` · GET/POST `/api/items/:id/files` · GET `/api/files/:id` · GET `/api/tags/:tag` · GET `/api/places` | ตามสิทธิ์เห็น | items |
| POST `/api/items/:id` แก้ข้อมูล ช่องละ `{was, now}` | ผู้ดูแลพื้นที่ | items |
| GET `/api/requests?box=mine,approve,receive,all` · GET `/api/requests/:no` · POST `/api/requests` · POST `/api/requests/:no/{approve,reject,cancel,confirm,post}` · GET `/api/people?q=` · GET `/api/request-items?q=` | ตามตารางสิทธิ์ | requests |
| GET `/api/labels?state=free,printed,all&q=` · POST `/api/labels/reserve` · POST `/api/labels/print` · POST `/api/labels/:tag/close` · GET `/api/labels/:tag/qr` | ผู้ดูแลพื้นที่ บัญชีสินทรัพย์จองและปิดเลขได้ | labels |
| GET `/api/count` พื้นที่ของฉันกับของที่ฉันถือ · GET `/api/rounds/:no/list` · POST `/api/rounds/:no/lines` · POST `/api/rounds/:no/phone` · POST `/api/rounds/:no/areas/:location/finish` · POST `/api/lines/:line/files?kind=&key=` | คนนับ ผู้ดูแลพื้นที่ ผู้ถือครอง ฟังก์ชันตรวจเอง | count |
| GET/POST `/api/rounds` · GET `/api/rounds/setup` · GET `/api/rounds/:no` · GET `/api/rounds/:no/{lines,sap}` · POST `/api/rounds/:no/{start,close,delete}` · POST `/api/rounds/:no/areas/:location/{counters,sign}` · POST `/api/lines/:line/notes` | บัญชีทำ หัวหน้าแผนกเซ็น ผู้ดูแลพื้นที่กับผู้ตรวจสอบดู ปิดรอบตอนโทรศัพท์ยังค้างต้องส่ง `withoutPhones: true` | count |
| POST `/api/items/:id/refresh` · GET/POST `/api/sync` (`{what: 'codes'}`, `{missingIsTrue: [ชื่อ]}`) · GET `/api/events` | อ่านใหม่ได้ทุกคนที่เห็นของ สั่งอ่านทั้งบริษัทเฉพาะผู้ดูแลระบบ AMS บัญชีกับผู้ตรวจสอบดู | sync |
| GET/POST `/api/rooms` · GET `/api/codes` · POST `/api/codes/open` | ผู้ดูแลระบบ AMS ผู้ตรวจสอบดูได้ | sync |
| GET/POST `/api/periods` · POST `/api/periods/publish` | บัญชีสินทรัพย์ ผู้ตรวจสอบดูได้ | sync |
| GET `/api/outbox?status=&from=&to=&page=` · GET `/api/outbox/:id` · GET `/api/outbox/:id/sap` ค่าใน SAP ตอนนี้ (`live: false` พร้อม `error` เช่น `sap_no_permission` เมื่อเป็นค่าของรอบอ่านก่อน) · POST `/api/outbox/:id/{retry,cancel}` (retry กับ `{effectiveOn}` หรือ `{newNumber: true}` ได้รายการใหม่) · GET/POST `/api/freezes` · POST `/api/freezes/:id/release` | ผู้ดูแลระบบ AMS บัญชีกับผู้ตรวจสอบดูได้ | sender |
| GET `/api/conflicts` · POST `/api/conflicts/:id/{see,decide}` | ผู้ดูแลพื้นที่ หัวหน้าแผนก บัญชีกับผู้ตรวจสอบดูได้ | sender |

### กติกาของรอบนับที่จอกับ server ต้องเข้าใจตรงกัน

- **พื้นที่จบเองได้** ทุกคนกดจบแล้วและโทรศัพท์รายงานว่าไม่มีอะไรค้าง server จบพื้นที่ให้ `POST …/phone` ตอบ `{finished}` ส่วน `pressed` ใน `PhoneAtWork` บอกว่าคนนั้นกดแล้ว เหลือแค่ส่งของที่ค้าง
- **เปลี่ยนคนนับ** `POST …/areas/:location/counters {counters}` คือรายชื่อใหม่ทั้งชุด ทำได้จนพื้นที่นั้นจบ คนที่นับที่นั่นแล้วหรือโทรศัพท์เคยรายงานแล้วเอาออกไม่ได้ (`counter_has_counted` ชื่ออยู่ใน `detail`) server ไม่รู้เรื่องโทรศัพท์ที่ไม่เคยรายงาน แถวของคนที่ถูกเอาออกได้ `not_counter` และไม่ส่งใหม่เอง จอจึงบอกให้ถามก่อน
- **ลบรอบ** `POST …/delete` ได้เฉพาะ เตรียม หลังจากนั้นได้ `round_started` รอบใหม่ได้เลขเดิม
- **คำขอที่ตอบเรื่องได้** หาไม่เจอ ต้องเป็นตัดออก ผิดที่ ต้องเป็นย้ายที่ หรือตัดออก เพราะของที่รอตัดออกย้ายไม่ได้แล้ว คำขอที่เสร็จก่อนล็อกไม่นับ ใบตัดออกมีแค่วัน ไม่มีเวลา จึงดูว่าของอยู่ในรายการที่ล็อกไหม
- **หลักฐาน** วิธี รูป ที่ไม่มีที่ตั้ง ต้องมีไฟล์ชนิด `รูปจากผู้ถือครอง` (`no_photo`) และอย่างน้อยหนึ่งรูปคนอื่นเป็นคนส่ง (`own_photo`) จอดู `files[].mine`
- **รอบที่ปิดแล้วไม่เปลี่ยนอีก** `closeRound` เก็บรายการที่ต้องตามพร้อมคำตอบ กับวันที่ของทุกเลข SAP ลง `closed_follow` กับ `closed_dates` รอบที่ปิดก่อนมี `db/018` ยังคำนวณสด
- **http ธรรมดา** `/count` ขึ้น `count_insecure` ตั้งแต่เปิดหน้า

### คำขอ ไฟล์ และรอบอ่านที่ล็อกอินไม่ผ่าน

- ย้ายหรือส่งมอบไปที่ตั้งที่มีห้อง ต้องส่ง `room` มาด้วย เป็นชื่อห้อง หรือ null เมื่อตั้งใจไม่ระบุ ไม่มีช่องนี้เลยได้ 422 `request_room` server ตรวจเป็นข้อสุดท้าย จอเตือนก่อนส่งแล้วหนึ่งครั้ง
- ไม่มีใครอนุมัติได้เพราะ AMS ยังไม่รู้ cost center ของของ ได้ 409 `request_no_cost_center` ถ้ารู้แล้วแต่ไม่มีหัวหน้า ได้ `request_no_approver`
- ยืนยันรับของที่อยู่ปลายทางนั้นอยู่แล้ว คำขอเสร็จโดยไม่มีแถวใหม่ใน `ams_move`
- ชนิดไฟล์ของของต้องอยู่ใน `ITEM_FILES` (`server/item-files.ts`) นอกนั้น 400 `item_file_kind` เพราะชนิดบอกว่าใครเปิดได้
- รอบอ่านที่ล้มด้วย `sap_login` ก่อนเปิดโปรแกรมครั้งนี้ นับว่ายังไม่ได้ทำ จึงเริ่มเองหนึ่งครั้งหลังเปิด AMS ใหม่
- token ของการเขียนขอครั้งเดียวต่อรายการ ไม่ได้คำตอบให้รอรอบส่งถัดไป

### เมื่อหายพร้อมกันหลายตัว

- นับแยกทีละ company code (ทะเบียน) และทีละตาราง (รหัส) หายเกิน 3 และเกิน 5% หรือหายหมด รอบอ่านหยุดด้วย `sync_gone` หรือ `sync_codes_gone` ชื่อทั้งหมดอยู่ใน `SyncRunRow.missing` (`ams_sync_log.missing`)
- จอแสดงชื่อเหล่านั้นแล้วส่งกลับมาทั้งรายการใน `missingIsTrue` ยืนยันได้เฉพาะชื่อที่เห็น ถ้ารอบใหม่หายเพิ่มอีกตัว จะหยุดอีกครั้ง ค่า `true` ไม่มีผล
- cost center ที่เปลี่ยนวันสิ้นสุดไม่นับว่าหาย และยังเปิดใช้อยู่ รหัสที่ปิดไปแล้วกลับมาเป็น `ใหม่ รอเปิดใช้`
- ตารางรหัสว่างได้ `sync_incomplete` ยืนยันแทนไม่ได้

### คำตอบของ SAP ที่ต้องตีความ

- เลขที่ `shared/sap-messages.ts` ไม่รู้จัก เป็น `SAP ไม่รับ` เฉพาะเมื่อ SAP ตอบ 400 ถ้าตอบ 500 รายการยัง `รอส่ง` เพราะไม่รู้ว่าบันทึกแล้วหรือยัง
- `then: 'anew'` แบบมี `sameDay` (`ZAMS/005`) ส่งใหม่ด้วยเลขใหม่ วันเดิม `ZAMS/003` เป็น `person` บัญชีแก้ทุกช่วงใน `AS02` แล้วส่งซ้ำเลขเดิม
- งวดที่มีราคาทุนหรือมูลค่าสุทธิติดลบไม่รับทั้งงวด (`period_negative`) ใบที่มีมูลค่าสุทธิแต่ไม่มีราคาทุนอยู่ใน `PeriodView.withoutCosts`

## หน้าของ AMS

| Path | ชื่อหน้า | โมดูล |
|---|---|---|
| `/` | งานของฉัน | items |
| `/items` (`?plant=&location=`) `/items/:id` (`?tab=มูลค่า`) | ค้นหาและรายการ · หน้าเครื่อง (สี่แท็บ ข้อมูลเครื่อง มูลค่า ประวัติ รูปและเอกสาร) | items |
| `/scan` (`?tag=`) | สแกนป้าย | labels |
| `/labels` · `/labels/reprint` | พิมพ์ป้าย · พิมพ์ป้ายแทน (โทรศัพท์) | labels |
| `/requests` `/requests/new?item=&type=` `/requests/:no` · `/approvals` · `/receipts` | คำขอ · เปิดคำขอ · อนุมัติคำขอ · รับมอบของ | requests |
| `/count` `/count/:no/:location` (`?room=`) | ตรวจนับ | count |
| `/rounds` `/rounds/:no` | สรุปรอบนับ | count |
| `/sap/outbox` (`?status=&from=&to=`) `/sap/outbox/:id` · `/conflicts` (`?id=`) | รายการส่ง SAP · ข้อมูลที่ไม่ตรงกับ SAP | sender |
| `/sap/sync` · `/sap/events` · `/sap/values` · `/codes` | ผลการอ่านจาก SAP · สิ่งที่เปลี่ยนใน SAP · อ่านมูลค่าจาก SAP · รหัสที่ตั้งและห้อง | sync |

ยังไม่ได้สร้าง: หน้ารับของใหม่ และหน้าจับคู่เลข SAP เรื่องของปี 2027 เขียนสองอย่างนี้ลงฐานข้อมูลเอง (`story/helpers.ts`)

## เรื่องของปี 2027 ในแอป

เลข วัน และคน ตาม `docs/sap-aa-guide/tools/CANON.md` ฉากที่ `story/scenes.ts` ต้องเล่นได้ (ชื่อฉากใช้กับ `AMS_SCENE` และ `world('ฉาก')`) ทุกฉากเล่นจากต้นใหม่ในไม่กี่วินาที

| ฉาก | เวลา | มีอะไรแล้ว |
|---|---|---|
| `golive` | 11.01.2027 08:00 | seed ยังไม่เคยอ่าน SAP เล่นได้โดยไม่ต้องเปิด SAP จำลอง |
| `firstread` | 12.01.2027 05:01 | รอบอ่านแรกครบ 14 ทะเบียน รหัสที่ตั้งและ cost center 11 รหัส |
| `january` | 03.02.2027 14:31 | ปิดปี 2026 แล้ว เครื่องสำรองไฟเปลี่ยนไปใช้ 320017-0 เครื่องอัดลม M-000014 เข้ามา โน้ตบุ๊กส่งมอบ RQ-2027-0009 เผยแพร่งวด 12/2026 กับ 01/2027 |
| `asked` / `approved` | 11.02.2027 10:25 / 12.02.2027 09:15 | RQ-2027-0015 ย้ายเครื่องเชื่อม W-01 ไป W-02 รออนุมัติ / รอรับ |
| `moved` | 15.02.2027 15:06 | รับแล้วเมื่อ 15:05 รายการ รอส่ง |
| `sent` | 15.02.2027 15:46 | 15:15 `AA 003` 15:30 คำตอบหาย 15:45 ส่งแล้ว tries 3 |
| `conflict` | 02.03.2027 05:10 | บัญชีแก้ห้องกลับเป็น W-01 เมื่อวาน รอบอ่านเปิดข้อขัดแย้ง |
| `resolved` | 03.03.2027 05:10 | สแกนที่ W-02 ตัดสินว่า AMS ถูก ส่งใหม่ รอบอ่านปิดเรื่อง |
| `november` | 15.11.2027 09:00 | ของครบตามเล่ม: แขนกล รถลากพาเลท ห้องพ่นสี เตาอบ เข้ามาแล้ว รถยกอยู่บางนา เครื่อง MIG เครื่องเจาะ โน้ตบุ๊กเก่า ตัดออกแล้ว เปิดรอบ CR-2027-01 (เตรียม) |
| `counting` | 25.11.2027 08:00 | ล็อก 61 ชิ้นเมื่อ 24.11 17:00 WELD 3 PRESS 3 PAINT 2 OFFICE 53 |
| `painting` | 25.11.2027 14:15 | WELD กับ PRESS จบแล้ว PAINT นับครบสองชิ้นแต่ยังไม่กดจบ ยังไม่ได้สแกนเครื่องอัดลมที่ผิดที่ (สแกน `TC-MC-0014` ในห้อง PT-01 แล้วได้ผิดที่) |
| `followup` | 29.11.2027 08:30 | จบทุกพื้นที่ ตรง 54 ผิดที่ 1 หาไม่เจอ 6 นอกทะเบียน 1 เหลือ 8 ชิ้นที่ยังไม่มีข้อสรุป RQ-2027-0057 รออนุมัติ |
| `closed` | 01.12.2027 15:00 | ตรง 55 ผิดที่ 1 หาไม่เจอ 5 นอกทะเบียน 1 คิวผลนับ 12 รายการ |
| `closed-sent` | 01.12.2027 15:16 | ส่งแล้ว 11 (รวมย้ายเครื่องอัดลม) รอส่ง 1 (200009-0 `AA 003` ส่งไป 2 ครั้ง) SAP ไม่รับ 1 (500003-0 `AIST 001`) ดู 13 แถวนี้ด้วย `/sap/outbox?from=2027-11-25&to=2027-12-01` |
