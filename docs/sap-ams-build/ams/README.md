# AMS: ระบบเต็มของบทที่ 2 ถึง 20

ระบบทะเบียนของจริงที่ต่อกับ SAP Asset Accounting: ค้นหาเครื่อง คำขอย้าย ป้าย QR ตรวจนับด้วยโทรศัพท์ อ่านทะเบียนกับมูลค่าจาก SAP และส่งที่ตั้งกลับ บริษัทและคนในตัวอย่างเป็นเรื่องสมมติ

ยังไม่เคยรันกับ SAP จริง ทุกอย่างที่นี่ใช้ SAP จำลอง ซึ่งรันโค้ด ABAP ของเล่มที่แปลงเป็น JavaScript

## เริ่ม

ต้องมี Node.js 22.18 ขึ้นไป กับ git และต้องเข้า github.com ได้ เพราะ `abap:build` กับ `abap:lint` ดึง open-abap-core มาจากที่นั่นทุกครั้งที่รัน `abap:build` ใช้รุ่นที่ปักไว้ใน `abap/transpile.json` ส่วน `abap:lint` ใช้รุ่นล่าสุด

```bash
npm ci
npm run abap:build
npm run build
npm run mock-sap
```

เปิดอีกหน้าต่างหนึ่ง

```bash
npm run demo
```

แล้วเปิด http://localhost:8080 ข้อมูลอยู่ในหน่วยความจำ ปิดแล้วหาย เหลือแค่รูปในโฟลเดอร์ `files` ซึ่งลบทิ้งได้

แบบนี้เปิดได้จากเครื่องเดียวกันเท่านั้น โทรศัพท์จะใช้กล้องและนับตอนไม่มีสัญญาณได้เมื่อเปิดผ่าน HTTPS ตัวอย่างอยู่ใน `ops/nginx.conf`

## ฉากของปี 2027

`AMS_SCENE` บอกว่าจะเริ่มที่จุดไหนของเรื่อง ถ้าไม่ใส่คือ `golive`

```bash
AMS_SCENE=followup npm run demo
```

บน Windows ใช้ PowerShell แบบนี้

```powershell
$env:AMS_SCENE='followup'; npm run demo
```

นาฬิกาของ AMS กับ SAP จำลองจะไปอยู่ที่เวลานั้นเอง ใช้เวลาไม่เกินสองสามวินาที ทุกฉากยกเว้น `golive` ต้องเปิด SAP จำลองไว้ และทุกครั้งที่เริ่ม SAP จำลองจะกลับไปวันแรกก่อน

| ฉาก | เวลา | มีอะไรแล้ว |
|---|---|---|
| `golive` | 11.01.2027 08:00 | วันเปิดใช้ ยังไม่เคยอ่าน SAP |
| `firstread` | 12.01.2027 05:01 | อ่าน SAP ครั้งแรกแล้ว |
| `january` | 03.02.2027 14:31 | ยืนยันงวด 01/2027 แล้ว |
| `asked` · `approved` · `moved` | 11.02 · 12.02 · 15.02.2027 | คำขอย้ายเครื่องเชื่อม RQ-2027-0015 ทีละขั้น |
| `sent` | 15.02.2027 15:46 | ส่งเข้า SAP สำเร็จในรอบที่สาม |
| `conflict` · `resolved` | 02.03 · 03.03.2027 | มีคนแก้ห้องใน SAP แล้วตัดสินว่า AMS ถูก |
| `november` | 15.11.2027 09:00 | เปิดรอบนับ CR-2027-01 |
| `counting` · `painting` | 25.11.2027 08:00 · 14:15 | กำลังนับ 61 ชิ้น |
| `followup` | 29.11.2027 08:30 | นับจบ เหลือ 8 ชิ้นที่ต้องตาม |
| `closed` · `closed-sent` | 01.12.2027 15:00 · 15:16 | ปิดรอบ แล้วส่งวันที่นับเข้า SAP |

ถ้าจะให้ AMS อ่านและส่งเองตามเวลา ใส่ `AMS_JOBS=1` เพิ่มด้วยวิธีเดียวกัน

## ผู้ใช้

รหัสผ่านทุกคนคือ `demo`

| ผู้ใช้ | บทบาท |
|---|---|
| `weld.keeper` `press.keeper` `paint.keeper` `office.keeper` `wh.keeper` | ผู้ดูแลพื้นที่ |
| `prod.head` `office.head` `wh.head` | หัวหน้าแผนก |
| `acc.asset` | บัญชีสินทรัพย์ |
| `ams.admin` | ผู้ดูแลระบบ AMS |
| `auditor` | ผู้ตรวจสอบ |
| `staff.061` `staff.074` | ผู้ถือครอง |
| `count.a` `count.b` `count.c` | คนนับของรอบ CR-2027-01 |

## ตรวจ

```bash
npm run typecheck && npm run abap:lint && npm run abap:test && npm test
```

ชุดทดสอบใช้ PostgreSQL ที่อยู่ในโปรแกรม (PGlite) ถ้าจะลองกับ PostgreSQL จริง ให้สร้างฐานข้อมูลว่างแบบ UTF8 ด้วย user ที่สร้าง role ได้ แล้วรันทีละไฟล์ ทุกไฟล์ล้างฐานข้อมูลนั้นก่อนเริ่ม

```sql
create database ams_test encoding 'UTF8' locale 'C.UTF-8' template template0;
```

```bash
TEST_DATABASE_URL=postgres://postgres@localhost/ams_test node --test --test-concurrency=1 test/*.test.ts
```

ลองบริการในระบบ SAP ของตัวเอง (หรือของจำลอง) ด้วยคำสั่งนี้ อ่านอย่างเดียว ส่วนการแก้ส่งแบบ test run ด้วยห้องเดิม จึงตรวจได้แค่สิทธิ์ในโค้ดของเรา ยังไม่ถึง BAPI เลือกทะเบียนที่ยังใช้อยู่หนึ่งใบ

```bash
SAP_URL=http://localhost:8000 npm run check-sap -- 1000 200012-0 2027-01-11
```

SAP จริงต้องตั้ง `SAP_USER` กับ `SAP_PASSWORD` หรือตั้ง `SAP_CERT` กับ `SAP_KEY` ให้ครบทั้งคู่ รหัสผ่าน `demo` ใช้เองเฉพาะเมื่อ `SAP_URL` ชี้มาที่เครื่องเดียวกัน

ทดสอบบนเบราว์เซอร์จริงต้องมี Playwright (`npm i --no-save playwright && npx playwright install chromium`) และต้อง `npm run build` ก่อน

```bash
node e2e/year.mjs
```

มีอีกเก้าชุด คือ `frame` `items` `requests` `labels` `count` `hall` `rounds` `sync` `sender` ใส่ `SHOTS=โฟลเดอร์` เพื่อเก็บภาพจอ

## โฟลเดอร์

| โฟลเดอร์ | คืออะไร |
|---|---|
| `abap/src` | โค้ด ABAP ที่ใช้ในระบบ SAP |
| `abap/sim`, `mock-sap` | SAP จำลอง ห้ามสร้างในระบบ SAP |
| `db` | ตารางของ AMS รันตามลำดับชื่อ |
| `server` | เซิร์ฟเวอร์ `routes` คือ API `sap` คุยกับ SAP `jobs` คืองานตั้งเวลา |
| `shared` | กติกาและข้อความที่จอกับเซิร์ฟเวอร์ใช้ร่วมกัน |
| `web` | หน้าจอ |
| `story` | บริษัทตัวอย่างกับเหตุการณ์ของปี 2027 |
| `test`, `e2e` | ชุดทดสอบ |
| `ops` | สิทธิ์ในฐานข้อมูล สำรองและกู้คืน systemd และตัวอย่าง HTTPS |

โครงของบริการ (structure ใน `SE11`) อยู่ใน `abap/src` แล้ว ใช้ตอน Import > DDIC Structure ใน `SEGW` คือ `ZAMS_S_ASSET` (Asset) `ZAMS_S_POSTED_VALUE` (PostedValue) `ZAMS_S_PLANT` (Plant) `ZAMS_S_LOCATION` (Location) `ZAMS_S_COST_CENTER` (CostCenter) และ `ZAMS_S_CHANGE` (Change) ช่องวันที่ที่ไม่ใช่ key ให้ติ๊ก Nullable ทุกช่อง วันที่ว่างจึงจะส่งออกเป็น null

## ใช้จริง

ก่อนใช้กับบริษัทจริง ต้องเปลี่ยนล็อกอินใน `server/auth.ts` เป็นของบริษัท และลองทั้งหมดในระบบ SAP ทดสอบก่อน

1. สร้างฐานข้อมูลด้วย `ops/database.sql` แล้ว `npm run migrate` แล้ว `ops/roles.sql`
2. ใส่ข้อมูลชุดแรกด้วยสคริปต์ของบริษัทเอง เล่มนี้ไม่มีให้ ถ้ายังไม่ใส่ จะไม่มีใครล็อกอินได้และรายการของจะว่าง ดูลำดับตารางจากฟังก์ชัน `seed` ใน `story/seed.ts` คือ บริษัท โรงงานกับที่ตั้ง ห้อง ผู้ใช้กับบทบาท เลขป้าย ของ แล้วจึงเลข SAP
3. ตั้งค่าตาม `ops/ams.env.example` แล้วเปิดด้วย `npm start` งานสำรองใช้ไฟล์แยก ดู `ops/backup.env.example`
