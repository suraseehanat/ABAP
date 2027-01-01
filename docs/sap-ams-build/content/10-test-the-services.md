# ทดสอบบริการ และ user ที่ใช้เชื่อม

บ่ายวันอังคารที่ 29 ธันวาคม 2026 คนเขียน ABAP ลองบริการทั้งสี่ตัวใน `/IWFND/GW_CLIENT` ของระบบทดสอบ ได้ 200 ทุกตัว เขาบอกฝั่งเว็บว่าต่อได้เลย แล้วกลับบ้าน เช้าวันรุ่งขึ้นเซิร์ฟเวอร์ของ AMS เรียกบริการอ่านทะเบียนแล้วได้ 403 ทั้งที่สัปดาห์ก่อนยังเรียกได้ ลองอีกสามตัวก็ได้ 403 เหมือนกัน

โค้ด ABAP ไม่ได้ผิด และ URL ก็ถูก `/IWFND/GW_CLIENT` เรียกบริการด้วย user ของคนที่นั่งหน้าจอ ซึ่งเป็นคนเขียนโปรแกรมที่มีสิทธิ์กว้างอยู่แล้ว ส่วน AMS เรียกด้วย AMSRFC01 ที่ทีมสิทธิ์เพิ่งถอด role เดิมออก แล้วใส่ ZAMS_INTERFACE ของบทที่ 6 แทน ใบใหม่ดูและแก้ทะเบียนได้ แต่ยังไม่มีสิทธิ์เรียกบริการ SAP จึงปฏิเสธตั้งแต่ก่อนถึงโค้ดของเรา

จบบทนี้คุณจะมีชุดทดสอบที่ยิงได้ทั้ง SAP จำลองและ SAP จริงด้วยคำสั่งเดียวกัน เห็น 403 แล้วรู้ว่าต้องไปหาใคร มี AMSRFC01 ที่ทำได้แค่งานของ AMS และเข้า SAP ด้วยใบรับรองแทนรหัสผ่าน แล้วปิดท้ายด้วยการเปิด AMS ทั้งตัวกับระบบทดสอบของคุณ

```flow
id: b10-gates
caption: ด่านที่คำขอของ AMS ต้องผ่าน กับเลขที่ได้เมื่อไม่ผ่าน GW_CLIENT เข้าทางเดียวกัน แต่ใช้ user คนละตัว
colW: 184
gapX: 40
gapY: 46
nodes:
  - {id: ams, at: [0, 0], t: "เซิร์ฟเวอร์ของ AMS", s: "ใช้ AMSRFC01", k: ext}
  - {id: icf, at: [1, 0], t: "บริการเปิดใช้อยู่ไหม", s: "ไม่ผ่านได้ 403 หรือ 404", k: sap}
  - {id: login, at: [2, 0], t: "รู้จัก user นี้ไหม", s: "ไม่ผ่านได้ 401", k: sap}
  - {id: srv, at: [3, 0], t: "เรียกบริการนี้ได้ไหม", s: "S_SERVICE ไม่ผ่านได้ 403", k: sap}
  - {id: abap, at: [3, 1], t: "ดู asset class นี้ได้ไหม", s: "โค้ดของเรา ไม่ผ่านได้ 403", k: proc}
  - {id: ok, at: [2, 1], t: "ข้อมูล", s: "200", k: fi}
  - {id: gw, at: [1, 1], t: "GW_CLIENT", s: "ใช้ user ของคุณ", k: ext}
edges:
  - [ams, icf]
  - [icf, login]
  - [login, srv]
  - [srv, abap]
  - [abap, ok, "", {o: l, i: r}]
  - [gw, icf, "", {o: t, i: b, dash: true}]
```

SAP ดูก่อนว่าบริการเปิดใช้อยู่ไหม แล้วจึงตรวจว่าใครเรียก [@help-48d65106] ใน [](#fig:b10-gates) มี 403 อยู่สามด่าน เลขอย่างเดียวจึงไม่บอกว่าต้องไปหาใคร ต้องอ่านข้อความที่มาด้วย ขั้นที่ 3 มีตาราง

::: note ข้อความ 403 ในบทนี้มาจาก SAP จำลอง
เราไม่พบหน้าเอกสารของ SAP ที่บอกว่า Gateway ตอบอะไรเมื่อ user ขาด S_SERVICE เลขกับข้อความที่พิมพ์ในบทเป็นของที่เราใส่ไว้ใน SAP จำลอง ตอนลองในระบบของคุณให้จดของจริงไว้ ขั้นที่ 3 บอกว่าต้องเอาไปแก้ที่ไหน
:::

## ก่อนเริ่มต้องมีอะไรพร้อม

| ต้องมี | ใครเตรียม | ถ้าขาด |
|---|---|---|
| บริการทั้งสี่ตัวอยู่ในระบบทดสอบ เปิดใช้แล้ว และถูกเรียกแล้วอย่างน้อยตัวละครั้ง | คนเขียน ABAP ย้ายขึ้นมาหลังจบบทที่ 9 (บทที่ 6 รอบที่สอง) | ทีมสิทธิ์หาชื่อบริการใน `PFCG` ไม่เจอ |
| AMSRFC01 ชนิด System ผูกกับ role ZAMS_INTERFACE | ทีมสิทธิ์ของ SAP (บทที่ 6) | ผ่านด่าน S_SERVICE แล้วไปติด 403 ของโค้ดเราแทน |
| ที่อยู่ HTTPS ของ SAP และเครือข่ายที่ให้เซิร์ฟเวอร์ของ AMS เข้าถึง | Basis กับทีมเครือข่าย | ต่อไม่ติด ยังไม่ถึงด่านแรก |
| เลขสินทรัพย์ที่ยังใช้อยู่หนึ่งใบในระบบทดสอบ | บัญชีสินทรัพย์ | ลองอ่านรายใบและลองสิทธิ์แก้ไม่ได้ |
| คนที่ออกใบรับรองให้บริษัท | ไอที | ข้ามขั้นที่ 6 แล้วใช้รหัสผ่านในระบบทดสอบไปก่อน |
| PostgreSQL กับคำสั่ง `psql` | คุณเอง (บทที่ 2) | ข้ามขั้นที่ 7 ไปก่อนได้ แต่บทที่ 20 ต้องใช้ |

ยังไม่มีระบบ SAP ก็ทำขั้นที่ 2, 3, 5, 6 และ 7 กับ SAP จำลองได้

## ขั้นที่ 1 เก็บคำถามไว้ใน GW_CLIENT ให้เรียกซ้ำได้

คนส่วนใหญ่พิมพ์ URL ลองทีละครั้งแล้วปิดจอ พอมีคนแก้ class หรือย้ายงานขึ้นระบบทดสอบ ก็ต้องนึก URL ใหม่ และมักลองเฉพาะคำถามที่ควรได้คำตอบ `/IWFND/GW_CLIENT` เก็บคำถามเป็น test case พร้อมเลขสถานะที่ควรได้ แล้วเรียกหลายข้อในครั้งเดียวได้ [@help-062dfe50]

1. เปิด `/IWFND/GW_CLIENT` ในระบบทดสอบ พิมพ์ Request URI แล้วกด Execute ดูว่าคำตอบถูก
2. กด Save ใส่ test group เป็น ZAMS แล้วตั้งชื่อ test case
3. ทำจนครบทั้งหกข้อใน [](#fig:b10-cases) จากนั้นกด Select แล้วค้นด้วย test group ZAMS
4. เลือกทีละแถว กด Set Expected Status แล้วใส่เลขที่ควรได้ตามรูป
5. เลือกทุกแถวแล้วกด Execute

URI ของรายใบอยู่ในบทที่ 1 ที่เหลือใช้ตามนี้ ทุกบรรทัดขึ้นต้นด้วย /sap/opu/odata/sap/ และ %20 คือเว้นวรรค บรรทัดที่สามยาวจึงตัดเป็นสองบรรทัด ตอนพิมพ์ให้ต่อกัน

```
ZAMS_CODE_V1_SRV/PlantSet?$format=json
ZAMS_ASSET_V1_SRV/AssetSet?$filter=company_code%20eq%20'1000'&$format=json
ZAMS_VALUE_V1_SRV/PostedValueSet?$filter=company_code%20eq%20'1000'%20and%20area%20eq%20'01'
  %20and%20fiscal_year%20eq%20'2026'%20and%20period%20eq%20'012'&$format=json
ZAMS_CHANGE_V1_SRV/ChangeSet('X')?$format=json
```

```sapgui
id: b10-cases
caption: ผลของ test group ZAMS ทั้งหกข้อ ตัด URI ส่วนหน้ากับ key ออกให้อ่านง่าย
tcode: /IWFND/GW_CLIENT
title: SAP Gateway Client - Multiple Test
menu: [SAP Gateway Client, Edit, Metadata, System, Help]
apptb: [Re-Test, Set Expected Status, Error Log]
body:
  - table:
      sel: true
      cols: [{h: Test Case, w: 15}, {h: HTTP Method, w: 11}, {h: HTTP Response, w: 13}, {h: Expected, w: 9, n: 1}, {h: Request URI, w: 34}]
      rows:
        - [PLANTS, GET, "200", "200", "ZAMS_CODE_V1_SRV/PlantSet"]
        - [ASSET_ONE, GET, "200", "200", "ZAMS_ASSET_V1_SRV/AssetSet(...)"]
        - [ASSET_UNKNOWN, GET, "404", {v: "404", n: 2}, "ZAMS_ASSET_V1_SRV/AssetSet(...)"]
        - [ASSET_NO_DAY, GET, "400", {v: "400", n: 3}, "ZAMS_ASSET_V1_SRV/AssetSet?$filter="]
        - [VALUES, GET, "200", "200", "ZAMS_VALUE_V1_SRV/PostedValueSet?"]
        - [NEVER_SENT, GET, "404", {v: "404", n: 4}, "ZAMS_CHANGE_V1_SRV/ChangeSet('X')"]
notes:
  - "เลขที่ควรได้ จอจริงเทียบให้ แล้วขึ้นเป็นไฟสี"
  - "ถามเลข 999999999999 ที่ไม่มีในบริษัท"
  - "ถามทั้งบริษัทโดยไม่บอกวันที่"
  - "ถามผลของรายการที่ AMS ไม่เคยส่ง"
```

สามข้อที่ต้องถูกปฏิเสธสำคัญเท่ากับสามข้อที่ต้องได้คำตอบ ถ้าวันหนึ่ง ASSET_NO_DAY กลับได้ 200 แปลว่ามีคนแก้ให้บริการเลือกวันที่แทน AMS และปัญหาในต้นบทที่ 1 จะกลับมา

ชุดนี้มีแต่ข้อที่อ่าน การเขียนลองในบทที่ 9 ถ้าจะใช้ชุดเดียวกันในอีกระบบ ให้เลือก Download to PC แล้วไป Upload to DB ที่นั่น [@help-062dfe50] และแก้เลขสินทรัพย์ให้เป็นใบที่มีจริงในระบบนั้น

## ขั้นที่ 2 ถามจากเครื่องที่รัน AMS ด้วย AMSRFC01

ชุดในขั้นที่ 1 บอกได้ว่าโค้ด ABAP ถูก แต่ยังไม่บอกว่า AMS เรียกได้ คำสั่ง `check-sap` ถามครบสี่บริการผ่านโค้ดชุดเดียวกับที่ AMS ใช้จริง ตั้งแต่ล็อกอิน เติมศูนย์ แปลงวันที่ ไปจนถึงอ่านให้ครบทุกหน้า

ลองกับ SAP จำลองก่อน ถ้ายังเปิดค้างมาจากบทก่อน ให้ปิดแล้วเปิดใหม่ มันจะได้กลับไปวันที่ 11.01.2027 และตัวเลขตรงกับข้างล่าง เปิดหน้าต่างแรกที่โฟลเดอร์ ams แล้วรัน `npm run mock-sap` จากนั้นพิมพ์คำสั่งนี้ในหน้าต่างที่สอง

```
npm run check-sap -- 1000 200012-0 2027-01-11
```

สามค่าท้ายคือ company code เลขสินทรัพย์ และวันที่ ถ้าไม่ใส่วันที่จะใช้วันนี้ ผลต้องขึ้น ok แปดบรรทัด

```
http://localhost:8000  company 1000  asset 200012-0  day 2027-01-11
ok    login, and the codes: 2 plants, 5 locations, 4 cost centers
ok    one asset: Spot welding machine 35 kVA, 1000 WELD W-01, plan 2027-12-31: 940000.00
ok    an asset that does not exist: Asset not found
ok    a list without a day: Filter not supported: key_date eq '...' is missing or too long
ok    the whole company, all pages: 14 assets
ok    posted values of the month before: 11 assets, depreciation 297500.00. Compare it with the depreciation run
ok    the right to change, as a test run: our own check passed, the BAPI was not called (same room)
ok    a message SAP never got: SAP does not know it
```

แต่ละบรรทัดถามบริการเดียว บรรทัดที่ไม่ผ่านจึงบอกเลยว่าติดที่บริการไหน บรรทัดที่ 1 คือบริการรหัส 2 ถึง 5 คือทะเบียน 6 คือยอด ส่วน 7 กับ 8 คือการแก้

คำสั่งนี้ต้องใช้กับระบบที่มีข้อมูลจริงได้โดยไม่มีอะไรเปลี่ยน ในโค้ดให้ดูสองจุด คือข้อที่ต้องถูกปฏิเสธตรวจอย่างไร และข้อที่ลองสิทธิ์แก้ส่งอะไรไป

```ts ams/server/sap/check.ts
/** Some questions have to be refused, and in the way AMS expects. */
async function refused(question: Promise<unknown>, kind: SapErrorKind, text = '') {
  const e = await question.then(() => new Error('SAP has answered, but it should have refused'), e => e);
  if (!(e instanceof SapError) || e.kind !== kind || !e.message.startsWith(text)) throw e;
  return e.message;
}
...
  ['the right to change, as a test run', async () => {
    expect(one, 'not tried, the asset could not be read');
    await sap.change({
      message_id: 'CHECK', kind: 'MOVE', company_code: companyCode, asset_no: key.assetNo, sub_no: key.subNo,
      effective_on: day, fields: 'room', room: one!.room, test_run: 'X',
    });
    return 'our own check passed, the BAPI was not called (same room)';
  }],
```

- **ได้คำตอบทั้งที่ควรถูกปฏิเสธ ถือว่าไม่ผ่าน** ฟังก์ชัน `refused` ดูด้วยว่าปฏิเสธด้วยเหตุที่ AMS รู้จัก ไม่ใช่แค่ error อะไรก็ได้
- **ข้อที่ลองสิทธิ์แก้ส่งห้องที่ทะเบียนมีอยู่แล้ว** พร้อม test_run เป็น X ต่อให้ธงทดสอบเสีย ห้องในทะเบียนก็ยังเหมือนเดิม
- **บรรทัดที่ 8 จับธงที่เสีย** มันถามหาเลขรายการ CHECK ที่บรรทัดที่ 7 เพิ่งส่งไป ถ้า SAP รู้จัก แปลว่ารายการทดสอบถูกบันทึกจริง

### ลองกับ SAP จริง

ให้รันบนเครื่องที่จะรัน AMS จริง ไม่ใช่เครื่องของคุณ เพราะสองเครื่องอาจผ่าน firewall คนละกฎ และเชื่อใบรับรองคนละชุด ที่นั่นต้องมีแค่ Node.js 22.18 ขึ้นไปกับโฟลเดอร์ ams ยังไม่ต้องมีฐานข้อมูล ถ้าไอทียังไม่ได้เตรียมเครื่อง ให้ลองจากเครื่องของคุณก่อน แล้วรันซ้ำที่นั่นวันที่เครื่องมาถึง (บทที่ 20)

```
export SAP_URL=https://<server>:<port> SAP_CLIENT=100 SAP_USER=AMSRFC01
read -rsp 'password: ' SAP_PASSWORD; export SAP_PASSWORD
npm run check-sap -- 1000 <เลขสินทรัพย์>
```

บรรทัดที่สองรับรหัสผ่านโดยไม่แสดงบนจอและไม่ค้างอยู่ในประวัติคำสั่ง ถ้าใบรับรองของ SAP ออกโดยบริษัทเอง ให้ตั้ง NODE_EXTRA_CA_CERTS เหมือนบทที่ 1 ตัวแปรค้างอยู่ในหน้าต่างนี้ คำสั่งของ SAP จำลองให้พิมพ์ในหน้าต่างอื่น ถ้าเผลอสั่ง `npm run demo` ที่นี่ AMS จะไม่ยอมเปิด เพราะเลขสินทรัพย์ของบริษัทตัวอย่างอาจตรงกับทะเบียนจริงของคุณ

ครั้งแรก บริการที่ AMSRFC01 ยังไม่มีสิทธิ์เรียกจะขึ้น FAIL แบบต้นบท ถ้า role เดิมของบทที่ 1 ยังผูกอยู่ บรรทัดที่ 2 ถึง 5 จะผ่านแล้ว จดข้อความใต้คำว่า FAIL ไว้ใช้ในขั้นที่ 3 แล้วกลับมารันใหม่หลังจบขั้นที่ 4 เมื่อครบแปดบรรทัดแล้ว ให้บัญชีเทียบยอดในบรรทัดที่ 6 กับผลรันค่าเสื่อมของเดือนก่อน

### ลองให้ถึง BAPI

มีเรื่องหนึ่งที่แปดบรรทัดนี้ยังไม่ได้ลอง และบรรทัดที่ 7 บอกไว้เองว่า the BAPI was not called มันส่งห้องเดิมไป โค้ดของเราเห็นว่าค่าตรงแล้วจึงจบแค่นั้น เรารู้แค่ว่า AMSRFC01 ผ่านการตรวจสิทธิ์แก้ในโค้ดของเรา ส่วน `BAPI_FIXEDASSET_CHANGE` อาจตรวจสิทธิ์อื่นอีก (บทที่ 6) ให้ส่งห้องที่ต่างจากเดิมหนึ่งครั้งโดยยังเป็น test run โค้ดจะเรียก BAPI แล้ว rollback คำสั่งนี้เรียกฟังก์ชันเดียวกับที่ตัวส่งของ AMS ใช้

```
node -e "import('./server/sap/index.ts').then(async ({ sap }) => console.log(await sap.change({
  message_id: 'TRY-1', kind: 'MOVE', fields: 'room', room: 'W-02', test_run: 'X',
  company_code: '1000', asset_no: '000000200012', sub_no: '0000', effective_on: '2027-01-11' })))"
```

```
{ done: false, written: false, changedAt: null }
```

done เป็น false เพราะไม่ได้บันทึก เมื่อลองกับ SAP จริง ให้พิมพ์ในหน้าต่างที่ตั้งตัวแปรไว้ เปลี่ยน company code เลขสินทรัพย์ ห้อง และวันที่ แล้วเปิด `AS03` ดูว่าห้องยังเป็นห้องเดิม

ถ้าขึ้น SapError กับ `AA 048` "Authorization missing for & & & &" แปลว่ายังขาดสิทธิ์แก้ เครื่องหมาย & คือที่ที่ SAP ใส่ค่าจริง เช่น ชื่อ object ที่ขาด ถ้าอ่านแล้วยังไม่รู้ว่าขาดอะไร ให้เปิด `STAUTHTRACE` แล้วส่งใหม่ (บทที่ 6)

## ขั้นที่ 3 อ่าน 403 ให้รู้ว่าติดที่ใคร

จำลองเรื่องในต้นบทด้วยการถอน S_SERVICE ออกจาก SAP จำลอง แล้วรันคำสั่งเดิมในหน้าต่างที่ไม่ได้ตั้ง SAP_URL

```
curl -X POST http://localhost:8000/sim/right -d '{"object":"S_SERVICE","on":false}'
npm run check-sap -- 1000 200012-0 2027-01-11
```

```
FAIL  login, and the codes
      service · /IWFND/CM_CONSUMER 101 · No authorization to access Service 'ZAMS_CODE_V1_SRV'
FAIL  one asset
      service · /IWFND/CM_CONSUMER 101 · No authorization to access Service 'ZAMS_ASSET_V1_SRV'
...
```

คืนสิทธิ์ด้วย `"on":true` แล้วถอนอีกแบบ คราวนี้ถอนแค่ asset class 2000 ของเครื่องจักร

```
curl -X POST http://localhost:8000/sim/right -d '{"object":"S_SERVICE","on":true}'
curl -X POST http://localhost:8000/sim/right \
  -d '{"object":"A_S_ANLKL","asset_class":"00002000","on":false}'
npm run check-sap -- 1000 200012-0 2027-01-11
```

```
ok    login, and the codes: 2 plants, 5 locations, 4 cost centers
FAIL  one asset
      no_permission · SY 530 · No authorization for this asset
...
```

ทั้งสองแบบเป็น 403 แบบแรกพูดถึงบริการ แปลว่าคำขอไปไม่ถึงโค้ดของเรา แบบหลังเป็นข้อความที่เราเขียนเอง แปลว่าผ่าน S_SERVICE แล้วแต่ขาด asset class เสร็จแล้วคืนสิทธิ์ A_S_ANLKL ด้วย `"on":true`

### ตารางเทียบคำตอบกับสาเหตุ

บทที่ 1 มีตารางสั้นสำหรับลองด้วยมือ ตารางนี้ครบกว่า คำในคอลัมน์ที่สองคือคำแรกที่ `check-sap` พิมพ์ใต้บรรทัด FAIL มีแปดแบบ แยกไว้ใน `server/sap/error.ts`

| ได้อะไรกลับมา | AMS เรียกว่า | สาเหตุ | ใครแก้ |
|---|---|---|---|
| ECONNREFUSED หรือรอจนหมดเวลา | unreachable | ต่อไม่ถึงเครื่อง SAP | Basis กับทีมเครือข่าย |
| SELF_SIGNED_CERT_IN_CHAIN | unreachable | เครื่องของ AMS ไม่รู้จักผู้ออกใบรับรองของ SAP | ไอทีที่ดูแลเซิร์ฟเวอร์ของ AMS ตั้ง NODE_EXTRA_CA_CERTS |
| 401 | login | รหัสผิด user โดนล็อก ผิด client หรือใบรับรองยังไม่ผูกกับ user | ทีมสิทธิ์ของ SAP (ขั้นที่ 5) |
| 403 พูดถึงสิทธิ์เรียก service | service | ขาด S_SERVICE | ทีมสิทธิ์ของ SAP (ขั้นที่ 4) |
| 403 หรือ 404 พูดถึง service ที่หาไม่พบ หรือ ICF node | service | บริการยังไม่เปิดใช้ หรือพิมพ์ชื่อผิด | คนเขียน ABAP หรือ Basis เปิดบริการ (บทที่ 6) |
| 403 พร้อม header X-CSRF-Token: Required [@help-5574ed6c] | service | คำขอที่เขียนไม่มี token หรือ token เก่า | AMS ขอใหม่เอง (บทที่ 9) ถ้าลองด้วย curl ให้ขอ token อีกครั้ง |
| 403 No authorization for this asset | no_permission | ขาด asset class ใน A_S_ANLKL | ทีมสิทธิ์ของ SAP (บทที่ 6) |
| 400 ตอนส่งรายการ พร้อมเลขข้อความ เช่น `AA 048` | refused | SAP ตรวจแล้วไม่รับรายการนี้ | ดูตามเลขข้อความ (บทที่ 9) |
| 400 Filter not supported | service | คำถามขาดเงื่อนไข หรือใช้เงื่อนไขที่บริการไม่รับ | ทีมที่ดูแลโปรแกรม AMS (บทที่ 7) |
| 404 No assets in this company code | not_found | ต่อผิด client หรือใส่ company code ผิด | ไอทีที่ดูแลเซิร์ฟเวอร์ของ AMS ดู SAP_CLIENT ก่อน |
| 404 Asset not found, No location for this date, No plan values for this fiscal year | not_found, no_location, no_plan | ถามถูกที่แล้ว แต่ SAP ไม่มีข้อมูล | ผู้ดูแลระบบ AMS ตรวจเลขกับวันที่ก่อน แล้วถามบัญชีสินทรัพย์ |
| 500 | service | มักเป็นโค้ด ABAP ล้ม | คนเขียน ABAP ดูใน `ST22` |
| 502, 503, 504 | unreachable | ตัวกลางที่อยู่หน้า SAP ตอบแทน | Basis |
| 200 แต่ได้หน้าเว็บแทน JSON | service | มีหน้าล็อกอินคั่นอยู่ | Basis |
| 200 แต่ขึ้นว่า holder_no is missing in the answer | service | บริการในระบบนั้นยังไม่มีช่องครบ 26 ช่อง | คนเขียน ABAP เพิ่มช่อง (บทที่ 7) แล้วย้ายขึ้นไป |

### ถ้าข้อความยังไม่พอ ดูต่อที่ฝั่ง SAP

- **`/IWFND/ERROR_LOG`** จอแรกแสดง error ของวันนี้จากทุก user ให้กด Re-Select แล้วเลือก Free search ใส่ user AMSRFC01 [@help-0ff5ff50] ถ้าไม่เห็นชื่อบริการ ให้ถาม Basis ว่าตั้งระดับการเก็บไว้แค่ไหน ค่าตั้งต้นคือ secure ซึ่งไม่เก็บชื่อบริการ [@help-062dfe50] ส่วน 401 อาจไม่ขึ้นที่นี่เลย ตามเอกสารรุ่นหลังของ SAP [@help-5dced63f]
- **`STAUTHTRACE`** เปิดจับเฉพาะ AMSRFC01 แล้วรัน `check-sap` (วิธีใช้อยู่ในบทที่ 6) แถวของ S_SERVICE น่าจะขึ้นเป็นรหัส hash แทนชื่อบริการ เพราะ SAP เก็บสิทธิ์นี้ไว้แบบนั้น [@help-c6dd8387] เอาค่าในช่อง SRV_NAME ไปหาในตาราง `USOBHASH` ช่อง NAME จะเห็นว่าเป็นบริการไหน และขาดแบบ IWSG หรือ IWSV [@ds-usobhash]

### AMS ทำอะไรเมื่อเจอ 403 ตอนส่ง

ถ้าขาดสิทธิ์ รายการถัดไปในคิวก็จะติดเหมือนกัน ตัวส่งจึงหยุดทั้งคิวตั้งแต่รายการแรก

```shot
id: b10-frozen
caption: หน้ารายการส่ง SAP เมื่อ S_SERVICE ถูกถอนก่อนรอบ 15:15 ตัวส่งลองครั้งเดียวแล้วงดส่งทั้งคิว
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: 10-frozen.png, alt: "หน้ารายการส่ง SAP มีแถบเหลืองบอกว่างดส่งตั้งแต่ 15.02.2027 15:15 และรายการของเครื่องเชื่อมจุดที่รอส่ง", w: 580, marks: [{x: 93, y: 26.3, n: 1}, {x: 33.8, y: 87.5, n: 2}, {x: 24.5, y: 96.5, n: 3}]}
notes:
  - "ทีมสิทธิ์แก้แล้ว ผู้ดูแลระบบ AMS เป็นคนกดปลดงดส่ง รายการที่รอไม่หาย"
  - "เลขนี้แปลว่าขาด S_SERVICE ถ้าขาด A_S_ANLKL จะเป็น AA 048 กดชื่อเครื่องแล้วเห็นข้อความเต็ม ซึ่งมีชื่อบริการ"
  - "แอปเลือกทีมให้จากเลขข้อความ"
```

ตัวส่งรู้ว่าต้องหยุดเพราะเลข /IWFND/CM_CONSUMER 101 อยู่ในตาราง MEANING ของ `shared/sap-messages.ts` ถ้า Gateway ของคุณตอบเลขอื่น ตัวส่งจะถือว่าบริการไม่พร้อม แล้วลองใหม่ทุกรอบแทนที่จะหยุด เลขจริงคือเลขที่คุณจดจากระบบทดสอบในขั้นที่ 2 ตอนที่ AMSRFC01 ยังไม่มี S_SERVICE ถ้าไม่ตรงกับ 101 ให้เพิ่มเป็นอีกบรรทัดในตารางนั้น

## ขั้นที่ 4 ให้สิทธิ์เรียกบริการ บริการละสองรายการ

S_SERVICE คือสิทธิ์เรียกบริการจากนอก SAP โดย OData V2 ตรวจสองรอบ รอบแรกที่ Gateway ด้วยรายการแบบ IWSG รอบที่สองที่ฝั่งข้อมูลด้วยรายการแบบ IWSV แม้สองฝั่งอยู่ในระบบเดียวกันก็ยังตรวจสองรอบ [@help-c6dd8387] บริการสี่ตัวของเราจึงต้องมีแปดรายการใน role ของ AMSRFC01

ให้ทีมสิทธิ์ใส่ในระบบพัฒนา แล้วย้าย role ขึ้นมา ถ้าใส่ตรงในระบบทดสอบ role ที่ย้ายมาครั้งหน้าจะไม่มีแปดรายการนี้

1. เปิดใช้บริการแล้วเรียกตัวละครั้งก่อน เพราะรายการให้เลือกใน `PFCG` มีเฉพาะบริการที่เปิดใช้แล้ว [@help-85be3fff]
2. เปิด role ZAMS_INTERFACE ของบทที่ 6 ใน `PFCG` ไปที่แท็บ Menu เลือก Insert Node แล้วเลือก Authorization Default
3. เลือก TADIR Service แล้วค้นหารายการแบบ IWSV ของ ZAMS_ASSET_V1_SRV กด Apply แล้วกด Copy
4. เพิ่มอีกรายการ คราวนี้เลือก SAP Gateway: Service Groups Metadata แล้วค้นหารายการแบบ IWSG ของบริการเดียวกัน ถ้าจอของคุณไม่มีตัวเลือกนี้ ให้เลือก TADIR Service แล้วใส่ Object Type เป็น IWSG [@help-85be3fff]
5. ทำข้อ 3 กับ 4 จนครบสี่บริการ
6. ไปที่แท็บ Authorizations เลือก Expert Mode for Profile Generation แล้ว save และ generate [@help-2dc74939]
7. ย้าย role ขึ้นระบบทดสอบ แล้วเทียบ user ที่นั่น (บทที่ 6)

```sapgui
id: b10-role
caption: เมนูของ role ZAMS_INTERFACE หลังใส่ครบแปดรายการ
tcode: PFCG
title: Role Maintenance
menu: [Role, Edit, Goto, System, Help]
head:
  - rows: [[{l: Role, v: ZAMS_INTERFACE, w: 30}]]
tabs: [Description, Menu, Authorizations, User]
active: 1
body:
  - cols2:
      - - group: SAP Gateway Service Groups Metadata
          table:
            sel: false
            cols: [{h: IWSG, w: 28, n: 1}]
            rows:
              - [ZAMS_ASSET_V1_SRV_0001]
              - [ZAMS_VALUE_V1_SRV_0001]
              - [ZAMS_CODE_V1_SRV_0001]
              - [ZAMS_CHANGE_V1_SRV_0001]
      - - group: TADIR Service
          table:
            sel: false
            cols: [{h: IWSV, w: 28, n: 2}]
            rows:
              - ["ZAMS_ASSET_V1_SRV 0001"]
              - ["ZAMS_VALUE_V1_SRV 0001"]
              - ["ZAMS_CODE_V1_SRV 0001"]
              - ["ZAMS_CHANGE_V1_SRV 0001"]
notes:
  - "ชื่อเทคนิคที่ตั้งตอน Add Service ต่อด้วยขีดล่างและเลขรุ่น ในระบบของคุณอาจมี Z นำหน้าอีกตัว"
  - "ชื่อบริการจาก `SEGW` เว้นวรรคแล้วตามด้วยเลขรุ่น"
```

จอจริงแสดงแปดรายการต่อกันใต้ Role Menu ภาพนี้แยกเป็นสองฝั่งให้เห็นว่าชื่อเขียนไม่เหมือนกัน ให้เลือกจากรายการค้นหา อย่าพิมพ์เอง

เมื่อใบใหม่ในระบบทดสอบมีครบแปดรายการแล้ว role เดิมของบทที่ 1 ถอดออกได้

ใส่ดอกจันบรรทัดเดียวก็ผ่านเหมือนกัน และเป็นวิธีที่คนเลือกตอนรีบ แต่ดอกจันของ S_SERVICE จำกัดให้เหลือเฉพาะ OData ไม่ได้ [@help-c6dd8387] AMSRFC01 จะเรียกได้ทุกบริการที่เปิดใช้ในระบบ [@help-cd284353] ในเล่มนี้ S_SERVICE ยังเป็นด่านเดียวของบริการรหัส เพราะ ZCL_AMS_CODES อ่านตารางรหัสโดยไม่ตรวจสิทธิ์เพิ่ม

สิทธิ์ข้อมูลของ AMSRFC01 ใช้ตามบทที่ 6 รวมสิทธิ์ที่ BAPI ตรวจเพิ่ม นอกจากนั้นอย่าให้อะไรอีก โดยเฉพาะสิทธิ์ลงบัญชีสินทรัพย์ (คู่มือ Asset Accounting บทที่ 22)

### ลองว่าผ่านเฉพาะที่ควรผ่าน

รัน `check-sap` กับระบบทดสอบอีกครั้ง คราวนี้ต้องได้ ok แปดบรรทัด แล้วลองให้ถึง BAPI ต่อ เรื่องในต้นบทจบตรงนี้โดยไม่มีใครแก้โค้ด

จากนั้นลองด้านตรงข้าม เลือกบริการอื่นหนึ่งตัวที่เปิดใช้อยู่จาก `/IWFND/MAINT_SERVICE` แล้วเรียกด้วย AMSRFC01 curl จะถามรหัสผ่านเอง

```
curl -s -o /dev/null -w '%{http_code}\n' -u AMSRFC01 \
  "https://<server>:<port>/sap/opu/odata/sap/<บริการอื่น>/?sap-client=100"
```

ต้องได้เลขเดียวกับตอนที่ AMSRFC01 ยังไม่มี S_SERVICE ถ้าได้ 200 แปลว่ามีสิทธิ์เกินมาจาก role อื่นหรือจากดอกจัน ถ้าได้ 401 แปลว่าล็อกอินไม่ผ่าน ยังไม่ได้ลองสิทธิ์

## ขั้นที่ 5 ล็อกอินผิดครั้งเดียวต้องหยุด

AMSRFC01 เป็น user ชนิด System เข้าจอ SAP GUI ไม่ได้ รหัสผ่านไม่หมดอายุ และมีแต่ผู้ดูแล user ที่เปลี่ยนรหัสให้ได้ [@help-4b04325e] วันที่เปลี่ยน ต้องแก้ใน AMS พร้อมกัน ถ้าลืม ทุกคำขอของ AMS คือการล็อกอินด้วยรหัสผิดหนึ่งครั้ง แค่ตัวส่งที่ทำงานทุก 15 นาทีก็ผิดครบห้าครั้งในหนึ่งชั่วโมง พอเกินจำนวนที่ตั้งไว้ SAP จะล็อก user แม้คนแก้รหัสใน AMS ถูกแล้วก็ยังเข้าไม่ได้

ผิดได้กี่ครั้งและล็อกแล้วปลดเองไหม หน้าเอกสารของ SAP บอกไม่ตรงกัน หน้าพารามิเตอร์บอกว่าห้าครั้ง และล็อกค้างไว้จนมีคนปลด [@help-4ac3f18f] อีกหน้าบอกว่าสิบสองครั้ง และปลดเองตอนเที่ยงคืน [@help-4cb5f7ac] ให้ Basis เปิด `RZ11` ดูค่า login/fails_to_user_lock กับ login/failed_user_auto_unlock ของระบบคุณ ถ้า user นี้มี security policy ของตัวเอง ให้ดูใน policy แทน [@help-484a0a57]

AMS ไม่รอให้ถึงจำนวนนั้น ได้ 401 ครั้งแรกก็หยุด ดูธง loginRefused ในโค้ด

```ts ams/server/sap/client.ts
  async function ask(path: string, question: Question = {}) {
    if (loginRefused) throw new SapError('login', 'stopped after a refused login, repair it and start AMS again');
    const answer = await send(path, question)
      .catch(e => { throw new SapError('unreachable', `${e.code ?? ''} ${e.message}`.trim()); });
    if (answer.status === 401) loginRefused = true;   // a few more attempts would lock the user in SAP
```

ทั้งแอปใช้ตัวเชื่อมตัวเดียว รอบอ่าน ตัวส่ง และปุ่มอ่านใหม่จึงหยุดพร้อมกัน ธงนี้ไม่ปลดเองเพราะ AMS ไม่มีทางรู้ว่ารหัสถูกแก้แล้วนอกจากลองอีกครั้ง คนที่แก้ต้องเริ่ม AMS ใหม่

ลองดูได้กับ SAP จำลองที่เปิดอยู่ คำสั่งนี้เปิด AMS โดยให้มันถือรหัสผ่านของ SAP ผิด ล็อกอินเป็น ams.admin ตามปกติ แล้วกด อ่านใหม่ทั้งบริษัท ในหน้าผลการอ่านจาก SAP

```
SAP_PASSWORD=other npm run demo
```

```shot
id: b10-login
caption: กดอ่านใหม่ทั้งบริษัทตอนที่ AMS ถือรหัสผ่านผิด
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: 10-login.png, alt: "หน้าผลการอ่านจาก SAP รอบที่ 1 ไม่สำเร็จ เพราะ SAP ไม่รับ user ของ AMS", w: 700, marks: [{x: 91.5, y: 86, n: 1}, {x: 16, y: 93.6, n: 2}]}
notes:
  - "บอกว่าต้องทำอะไรและใครทำ หน้านี้ผู้ดูแลระบบ AMS เป็นคนอ่าน"
  - "ข้อความดิบสำหรับส่งต่อให้ทีม SAP"
```

กดอีกครั้ง ข้อความดิบของรอบที่ 2 จะเปลี่ยนเป็น stopped after a refused login แปลว่ารอบนี้ไม่ได้ถาม SAP เลย ดูเสร็จแล้วปิด AMS ตัวนี้ด้วย Ctrl+C

ตอนแก้ให้ทำตามลำดับนี้

1. ดูใน `SUIM` ที่ Users > With Unsuccessful Logons ว่า AMSRFC01 โดนล็อกหรือยัง ถ้าโดน ทีมสิทธิ์ดับเบิลคลิกแล้วปลดจากรายการนั้นได้ [@help-3cc4bde9] ระหว่างที่ล็อกอยู่อย่าลองรหัส SAP จะไม่บอกว่ารหัสถูกหรือผิด [@help-1bc5d2c8]
2. แก้ SAP_PASSWORD ในไฟล์ตัวแปรของ AMS
3. รัน `check-sap` ด้วยรหัสใหม่หนึ่งครั้ง คำสั่งนี้หยุดเองที่บรรทัดแรกถ้าล็อกอินไม่ผ่าน จึงเสียโอกาสแค่ครั้งเดียว
4. ผ่านแล้วค่อยเริ่ม AMS ใหม่ ถ้าหน้ารายการส่ง SAP ขึ้นว่างดส่ง ให้กดปลดด้วย (บทที่ 19)

## ขั้นที่ 6 ใช้ใบรับรองแทนรหัสผ่าน

**ใบรับรอง X.509** ทำหน้าที่เหมือนบัตรพนักงาน มีสองไฟล์ ไฟล์ .crt บอกว่าเป็นใครและใครรับรอง ให้คนอื่นดูได้ ไฟล์ .key คือกุญแจลับที่พิสูจน์ว่าบัตรเป็นของเราจริง ห้ามเอาออกจากเครื่องที่รัน AMS ทุกครั้งที่ต่อ HTTPS กับ SAP โปรแกรมจะแสดงบัตรนี้ แล้ว SAP แปลงชื่อบนบัตรเป็น AMSRFC01

SAP แนะนำวิธีนี้สำหรับเว็บเซิร์ฟเวอร์ที่เรียก Gateway [@help-c4812151] มันแก้ปัญหาของขั้นที่ 5 ที่ต้นเหตุด้วย เพราะตัวนับรหัสผิดนับเฉพาะการล็อกอินด้วยรหัสผ่าน [@help-1bc5d2c8] จึงไม่มีใครทำให้ AMS หยุดด้วยการเดารหัส

| ลำดับ | ใคร | ทำอะไร |
|---|---|---|
| 1 | ไอทีที่ดูแลเซิร์ฟเวอร์ของ AMS | สร้างกุญแจกับคำขอใบรับรอง ส่งไปเฉพาะไฟล์ .csr |
| 2 | คนที่ออกใบรับรองให้บริษัท | เซ็นแล้วส่งไฟล์ .crt กลับมา |
| 3 | Basis | ใส่ใบรับรองของผู้ออกใน certificate list ของ SSL server PSE ใน `STRUST` [@help-4e126098] |
| 4 | Basis | ผูกใบรับรองกับ AMSRFC01 ใน `CERTRULE` |
| 5 | ไอทีที่ดูแลเซิร์ฟเวอร์ของ AMS | ตั้ง SAP_CERT กับ SAP_KEY แล้วรัน `check-sap` |
| 6 | ทีมสิทธิ์ของ SAP | ปิดรหัสผ่านของ AMSRFC01 |

### สร้างกุญแจ แล้วลองกับ SAP จำลอง

สองบรรทัดแรกคืองานลำดับที่ 1 ใช้กับของจริงได้ CN คือช่องชื่อในใบรับรอง ถ้าผู้ออกกำหนดชื่อบริษัทหรือประเทศด้วย ให้เพิ่มใน -subj ที่เหลือสร้างผู้ออกใบรับรองปลอมไว้ลองบนเครื่องตัวเอง เราลองชุดนี้บน Linux

```
mkdir -p ~/ams-tls && cd ~/ams-tls
openssl req -newkey rsa:2048 -nodes -keyout amsrfc01.key -out amsrfc01.csr -subj "/CN=AMSRFC01"

openssl req -x509 -newkey rsa:2048 -nodes -keyout ca.key -out ca.crt -days 30 -subj "/CN=Test CA"
openssl x509 -req -in amsrfc01.csr -CA ca.crt -CAkey ca.key -CAcreateserial \
  -out amsrfc01.crt -days 30
openssl req -newkey rsa:2048 -nodes -keyout sap.key -out sap.csr -subj "/CN=localhost"
openssl x509 -req -in sap.csr -CA ca.crt -CAkey ca.key -CAcreateserial -out sap.crt -days 30
```

ปิด SAP จำลองตัวเดิม แล้วเปิดใหม่ในโฟลเดอร์ ams แบบ HTTPS

```
SAP_CA=~/ams-tls/ca.crt SAP_TLS_KEY=~/ams-tls/sap.key SAP_TLS_CERT=~/ams-tls/sap.crt \
  npm run mock-sap
```

อีกหน้าต่างหนึ่งในโฟลเดอร์เดียวกัน ตั้งตัวแปรสี่ตัวแล้วถาม ไม่มีรหัสผ่านอยู่ในนี้เลย

```
export SAP_URL=https://localhost:8000 NODE_EXTRA_CA_CERTS=~/ams-tls/ca.crt
export SAP_CERT=~/ams-tls/amsrfc01.crt SAP_KEY=~/ams-tls/amsrfc01.key
npm run check-sap -- 1000 200012-0 2027-01-11
```

ต้องได้ ok แปดบรรทัดเหมือนขั้นที่ 2 บรรทัดหัวเปลี่ยนเป็น https ถ้าใช้ใบรับรองของคนอื่น เช่น sap.crt กับ sap.key จะได้ 401 ที่บรรทัดแรก

ฝั่ง AMS เลือกวิธีล็อกอินจากตัวแปรที่ตั้งไว้

```ts ams/server/sap/client.ts
export function systemFromEnv(): System {
...
  if (SAP_CERT && SAP_KEY)
    return { url, client, cert: file('SAP_CERT', SAP_CERT), key: file('SAP_KEY', SAP_KEY) };
  if (SAP_CERT || SAP_KEY)
    throw new SapError('login', 'SAP_CERT and SAP_KEY belong together, only one of them is set');
  // a real SAP would count the password of the simulated one as a wrong logon
  const password = SAP_PASSWORD || (ON_THIS_COMPUTER.test(url) ? 'demo' : '');
  if (!password) throw new SapError('login', 'SAP_PASSWORD is missing, so AMS did not ask SAP');
  return { url, client, user: SAP_USER || 'AMSRFC01', password };
}
```

- **ต้องตั้งครบทั้ง SAP_CERT และ SAP_KEY** มีแค่ตัวเดียว AMS จะไม่ถาม SAP เลย เพราะถ้ามันกลับไปใช้รหัสผ่านเงียบ ๆ คุณจะเข้าใจว่าใช้ใบรับรองอยู่ จนถึงวันที่ปิดรหัสผ่าน
- **คำว่า demo มีไว้ให้ SAP จำลอง** AMS ใช้คำนี้เฉพาะเมื่อ SAP_URL ชี้มาที่เครื่องตัวเอง ถ้าชี้ไปเครื่องอื่นแล้วไม่มีทั้งใบรับรองและรหัสผ่าน มันหยุดก่อนส่ง เพราะ SAP จริงจะนับ demo เป็นรหัสผิดหนึ่งครั้ง

ในหน้าต่างเดิม ลบตัวแปรทิ้งหนึ่งตัวด้วย `unset SAP_KEY` แล้วรัน `check-sap` อีกครั้ง

```
FAIL  the settings of AMS
      login · SAP_CERT and SAP_KEY belong together, only one of them is set
```

the settings of AMS แปลว่าติดที่ตัวแปรฝั่งเรา ยังไม่ได้ถาม SAP สักข้อ ลองเสร็จแล้วปิดทั้งสองหน้าต่าง ตัวแปรจะได้ไม่ค้าง

### ตั้งในระบบจริง

งานลำดับที่ 3 กับ 4 เป็นของ Basis แต่มีสี่เรื่องที่ต้องคุยกันก่อน

- **ใช้การผูกแบบไหนอยู่** SAP แนะนำแบบกฎใน `CERTRULE` [@help-4e126098] ถ้าระบบคุณยังใช้ตาราง `USREXTID` อย่าเพิ่งเปิดแบบกฎเพื่อ AMS เพราะพอเปิดแล้วตารางเดิมเลิกมีผล [@help-c830fd90] คนที่เข้าด้วยใบรับรองอยู่จะเข้าไม่ได้ กรณีนี้ให้เพิ่มแถวของ AMSRFC01 ใน view VUSREXTID ผ่าน `SM30` แล้วติ๊ก Activated [@help-e3c3a35c]
- **อย่าเปิดทางให้ใบอื่น** กฎที่อ่านชื่อ user จาก CN ใช้กับทุกใบที่ผู้ออกรายนี้เซ็น ใครถือใบที่ CN เป็นชื่อ user อื่น ก็เข้าเป็น user นั้นได้ SAP แนะนำให้ใช้กฎเพราะดูแลง่าย แต่ AMS มีใบเดียว ใช้ Explicit Mapping ก็พอ แบบนี้ผูกใบนั้นใบเดียวเข้ากับ user หนึ่งตัว โดยดูจากชื่อเจ้าของ (subject) กับชื่อผู้ออก [@help-8f1aa732]
- **อย่าบังคับใบรับรองทั้งเซิร์ฟเวอร์** พารามิเตอร์ icm/HTTPS/verify_client มีค่าตั้งต้นเป็น 1 คือ SAP ขอใบรับรอง แต่คนที่ไม่มีก็ยังเข้าได้ ใช้ค่านี้พอ ค่า 2 บังคับให้ทุกคนที่เข้าเซิร์ฟเวอร์นี้ต้องมีใบรับรอง [@help-483e87af] ถ้าจะบังคับ ให้ตั้งที่บริการของ AMS ทีละตัวใน `SICF` [@help-bb5d2251]
- **มี SAP Web Dispatcher คั่นไหม** ถ้ามันแกะ HTTPS เองก่อนส่งต่อให้ SAP ใบรับรองของ AMS จะหยุดอยู่ที่นั่น ต้องตั้งให้มันแนบใบรับรองไปใน header [@help-489ab5d7]

ก่อนให้ AMS เรียกจริง Basis เปิดไฟล์ .crt ใน `CERTRULE` ได้ จอจะบอกว่าใบนี้ตรงกับ user ไหน และ user นั้นมีอยู่หรือไม่ [@help-1fd1aa68]

ฝั่ง AMS ใช้ตัวแปรชุดเดียวกับที่ลองข้างบน เพิ่ม SAP_CLIENT อีกตัว ตัวอย่างอยู่ใน `ops/ams.env.example` ส่วนไฟล์ .key ให้อ่านได้เฉพาะ user ที่รัน AMS (บทที่ 20)

เมื่อ `check-sap` ผ่านด้วยใบรับรองแล้ว ให้ทีมสิทธิ์เปิดแท็บ Logon Data ของ AMSRFC01 ใน `SU01` แล้วกด Deactivate เพื่อปิดรหัสผ่าน [@help-4b04325e] ทำเป็นข้อสุดท้าย เพราะหลังจากนั้น AMS เข้าได้ด้วยใบรับรองทางเดียว ในระบบทดสอบให้รอก่อน ถ้า AMS ของขั้นที่ 7 อยู่บนเครื่องของคุณและยังใช้รหัสผ่าน

### ใบรับรองมีวันหมดอายุ

รหัสผ่านของ user ชนิด System ไม่หมดอายุ แต่ใบรับรองหมด และ AMS ไม่เตือนให้ คำสั่งนี้บอกวันหมดอายุ และบอกว่าจะหมดภายใน 2,592,000 วินาทีหรือ 30 วันไหม

```
openssl x509 -in ~/ams-tls/amsrfc01.crt -noout -enddate -checkend 2592000
```

```
notAfter=Jan 29 11:52:37 2027 GMT
Certificate will expire
```

ถ้าวางไฟล์ใหม่ทับก่อนวันหมดอายุ ไม่ต้องเริ่ม AMS ใหม่ เพราะมันอ่านไฟล์ทุกครั้งก่อนถาม แต่ถ้าปล่อยจนใบหมดอายุไปแล้ว AMS จะได้ 401 และหยุดถามตามขั้นที่ 5 (เราลองกับ SAP จำลอง) คราวนี้วางไฟล์ใหม่แล้วยังต้องเริ่ม AMS ใหม่ด้วย จดวันหมดอายุไว้ในปฏิทินของคนที่ต้องต่อใบ

## ขั้นที่ 7 เปิด AMS ทั้งตัวกับระบบทดสอบ

`check-sap` ผ่านแล้ว แต่ยังไม่มีจอไหนแสดงทะเบียนของบริษัทคุณ ให้เปิด AMS อีกชุดหนึ่งต่อกับระบบทดสอบ โดยเริ่มจากฐานข้อมูลใหม่ที่ว่าง ฐานที่เคยเปิดด้วย `npm run demo` ใช้ไม่ได้ AMS จะไม่ยอมเปิดฐานนั้นกับ SAP เครื่องอื่น เพราะข้างในมีบริษัทตัวอย่างอยู่ทั้งบริษัท

::: tip ซ้อมกับ SAP จำลองก่อนก็ได้
ปิดแล้วเปิด SAP จำลองใหม่ แล้วพิมพ์สองบรรทัดนี้ในหน้าต่างที่ไม่ได้ตั้งตัวแปรของ SAP จริง ใช้หน้าต่างนี้ไปจนจบขั้น บรรทัดแรกล้างเลขป้ายของเครื่องเชื่อมจุดใน SAP ให้เหมือนทะเบียนที่ยังไม่เคยมี AMS บรรทัดที่สองตั้งวันให้ตรงกับข้อมูลของ SAP จำลอง

```
curl -X POST http://localhost:8000/sim/change -d '{"asset":"200012-0","fields":{"tag_no":""}}'
export AMS_NOW=2027-01-11T08:00:00+07:00
```

ตอนเปิด AMS ครั้งที่สองของขั้นนี้ ให้ตั้ง AMS_NOW เป็น 09:00 นาฬิกาของ AMS จะได้ไม่ย้อนไปก่อนรอบที่เพิ่งอ่าน
:::

### ใส่สามแถวแรก แล้วอ่านทะเบียน

ฐานข้อมูลที่ว่างยังไม่มีใครล็อกอินได้ จึงต้องใส่บริษัท ผู้ใช้หนึ่งคน และบทบาทของเขาก่อน ทำบนเครื่องที่มี PostgreSQL ใช้เครื่องของคุณก็ได้ ถ้าไม่ได้ซ้อม ให้ตั้งตัวแปรของ SAP แบบขั้นที่ 2 ในหน้าต่างนั้นก่อน แล้วพิมพ์ในโฟลเดอร์ ams

```
psql -U postgres -h localhost \
  -c "create database ams_sap encoding 'UTF8' locale 'C.UTF-8' template template0"
export DATABASE_URL=postgres://postgres@localhost/ams_sap
npm run migrate
HASH=$(node -e "const a = await import('./server/auth.ts');
  console.log(await a.hashPassword('รหัสผ่านแรก'))")
psql $DATABASE_URL <<SQL
insert into ams_company values ('1000', '01', 2025, '2026-12-31');
insert into ams_user (user_id, name, password_hash) values ('ams.admin', 'ผู้ดูแลระบบ AMS', '$HASH');
insert into ams_user_role (user_id, role, company_code, valid_from)
  values ('ams.admin', 'ผู้ดูแลระบบ AMS', '1000', '2026-12-29');
SQL
npm start
```

ข้อความท้าย migrate ที่บอกให้รัน `ops/roles.sql` ข้ามไปก่อนเหมือนบทที่ 2 สี่ค่าใน `ams_company` คือ company code, area ที่ใช้ลงบัญชี, ปีล่าสุดที่ปิดแล้ว และวันตัดยอด แก้เป็นของบริษัทคุณ รวมทั้ง 1000 ในแถวของบทบาท แล้วเปิด http://localhost:8080 ล็อกอินเป็น ams.admin

1. ที่หน้ารหัสที่ตั้งและห้อง กด อ่านรหัสจาก SAP ใหม่ แล้วเปิดใช้ plant กับที่ตั้งของทะเบียนที่จะลอง (บทที่ 8)
2. ที่หน้าผลการอ่านจาก SAP กด อ่านใหม่ทั้งบริษัท จำนวนที่อ่านต้องเท่ากับบรรทัดที่ 5 ของ `check-sap` ถ้าซ้อมกับ SAP จำลองจะได้ 14

### ส่งเลขป้ายหนึ่งใบให้ถึง SAP

เลือกทะเบียนทดสอบใบที่ช่อง Inventory number ใน `AS03` ยังว่าง แล้วใส่ของหนึ่งชิ้นที่ใช้เลขสินทรัพย์นั้น แก้ company code, plant, ที่ตั้ง, เลขสินทรัพย์ และวันที่ได้มาให้ตรงกับใบนั้น ส่วนเลขป้ายใช้ตามตัวอย่างได้

```
psql $DATABASE_URL <<SQL
insert into ams_tag values ('TC-MC-0012', 'ลองกับระบบทดสอบ', 'ams.admin', now());
insert into ams_item (item_id, tag_no, name, status, plant, location)
  values ('M-000012', 'TC-MC-0012', 'เครื่องเชื่อมจุด 35 kVA', 'พร้อมใช้', '1000', 'WELD');
insert into ams_sap_link (item_id, company_code, asset_no, sub_no, valid_from, reason)
  values ('M-000012', '1000', '000000200012', '0000', '2026-12-09', 'ซื้อเข้า');
SQL
```

กด อ่านใหม่ทั้งบริษัท อีกครั้ง แล้วเปิดหน้ารายการส่ง SAP ต้องมีหนึ่งรายการ คือเลขป้าย TC-MC-0012 สถานะ รอส่ง ช่องเลขป้ายใน SAP ว่างอยู่ AMS จึงเข้าคิวให้เองโดยไม่ถามใคร ส่วนช่องที่ SAP มีค่าแต่ AMS ยังว่าง เช่น ห้องกับ serial number มันไม่ส่ง แต่เปิดเป็นเรื่องให้คนไปดูของก่อน (บทที่ 19)

รายการยังไม่ไปไหน เพราะยังไม่ได้เปิดงานตั้งเวลา ซึ่งมีทั้งรอบอ่านตีห้าและตัวส่ง กด Ctrl+C แล้วเปิดใหม่แบบนี้

```
AMS_JOBS=1 npm start
```

ตัวส่งเริ่มทันที กดชื่อเครื่องในหน้ารายการส่ง SAP สถานะต้องเป็น ส่งแล้ว และช่อง ใน SAP ตอนนี้ ต้องเป็น TC-MC-0012 จากนั้นเปิด `AS03` ดูด้วยตาอีกครั้ง

ถ้านี่เป็นรอบซ้อม ให้ปิด AMS กับหน้าต่างนี้ แล้วลบฐานข้อมูลก่อนทำกับระบบทดสอบ เพราะข้างในเป็นทะเบียนของ SAP จำลอง และ AMS ไม่เตือนเรื่องนี้ให้

```
psql -U postgres -h localhost -c "drop database ams_sap"
```

ชุดที่ต่อกับระบบทดสอบให้เก็บไว้ ทุกข้อที่ต้องลองกับ SAP ของคุณในบทอื่นใช้ชุดนี้ ตั้งแต่ตัดเครือข่ายระหว่างส่งในบทที่ 9 ไปจนถึงใบเซ็นรับงานในบทที่ 20

## ชุดทดสอบไหนตอบเรื่องอะไร

| ชุด | ยิงไปที่ | ตอบเรื่องอะไร | รันเมื่อไร |
|---|---|---|---|
| Test group ZAMS ใน `/IWFND/GW_CLIENT` | SAP จริง ด้วย user ของคุณ | บริการตอบและปฏิเสธถูก | แก้ class หรือย้ายงานเข้าระบบใหม่ |
| `npm run check-sap` | SAP จำลองหรือ SAP จริง ด้วย AMSRFC01 | เครือข่าย ล็อกอิน สิทธิ์ และ AMS อ่านคำตอบออก | เปลี่ยน role รหัสผ่าน ใบรับรอง หรือเครือข่าย |
| `node --test test/mock-sap.test.ts` 22 ข้อ | SAP จำลองเท่านั้น | ABAP ของบริการที่อ่าน กับข้อมูลทั้งปี 2027 | แก้ ABAP |
| `node --test test/sap.test.ts` 17 ข้อ | SAP จำลอง กับเซิร์ฟเวอร์ปลอมในชุดทดสอบ | คำตอบขาดครึ่ง สายหลุด token หมดอายุ ล็อกอินไม่ผ่าน | แก้ไฟล์ใน `server/sap` |

สองชุดหลังสร้างเหตุการณ์ที่เราสั่งให้ SAP จริงทำไม่ได้ เช่น บันทึกแล้วสายหลุดก่อนตอบ มันเปิด SAP จำลองของตัวเองและกดปุ่ม /sim จึงเอาไปยิงระบบจริงไม่ได้

## ผลไม่ถูก ไล่หาที่ไหนก่อน

| อาการ | ดูที่ไหนก่อน | มักเป็นเพราะ |
|---|---|---|
| FAIL the settings of AMS | ข้อความใต้บรรทัดนั้น | ตั้งใบรับรองกับกุญแจไม่ครบคู่ ที่อยู่ไฟล์ผิด หรือไม่มีรหัสผ่าน |
| ใส่ครบแปดรายการแล้วยังได้ 403 | `STAUTHTRACE` แล้วแปลง hash ใน `USOBHASH` | ลืม generate หรือยังไม่ได้เทียบ user (บทที่ 6) |
| เครื่องของคุณผ่าน เครื่อง AMS ได้ unreachable | คำที่อยู่หลัง unreachable | firewall หรือยังไม่ได้ตั้ง NODE_EXTRA_CA_CERTS ถ้าคำนั้นพูดถึง CERT หรือ SIGNATURE |
| รหัสผ่านถูกแต่ได้ 401 | `SUIM` และเลขใน SAP_CLIENT | user โดนล็อกอยู่ หรือถามผิด client |
| ตั้งใบรับรองแล้วได้ 401 | ลองไฟล์ .crt ใน `CERTRULE` | ยังไม่ผูก หรือไม่มีผู้ออกใน `STRUST` ซึ่งทำให้ SAP ไม่ขอใบรับรองจาก AMS เลย [@help-483e87af] |
| ERR_OSSL_X509_KEY_VALUES_MISMATCH | ไฟล์ใน SAP_CERT กับ SAP_KEY | สองไฟล์ไม่ใช่คู่กัน มักเป็นเพราะสร้างกุญแจใหม่หลังส่ง .csr ไปแล้ว |
| แก้รหัสหรือใบรับรองแล้ว AMS ยังบอกว่า SAP ไม่รับ user | เริ่ม AMS ใหม่หรือยัง | AMS หยุดถามตั้งแต่ 401 ครั้งแรก |
| บรรทัดที่ 7 ขึ้น refused กับ ZAMS 003 | วันที่ที่ใส่ในคำสั่ง | หลังวันนั้นมีการย้ายไปห้องอื่นแล้ว ให้ใช้วันที่ในช่วงล่าสุด |

::: check ก่อนไปบทต่อไป
- Test group ZAMS ในระบบทดสอบได้เลขตามที่ตั้งไว้ครบหกข้อ รวมข้อที่ต้องถูกปฏิเสธ
- `check-sap` จากเครื่องที่รัน AMS ได้ ok แปดบรรทัด และลองให้ถึง BAPI แล้วห้องใน `AS03` ไม่เปลี่ยน
- รู้เลขข้อความที่ระบบทดสอบตอบเมื่อไม่มี S_SERVICE และเลขนั้นมีใน `shared/sap-messages.ts`
- AMSRFC01 เรียกบริการอื่นที่ไม่ใช่ของ AMS ไม่ได้
- เปิด AMS ด้วยรหัสผ่านผิดแล้วกดอ่านใหม่สองครั้ง SAP ถูกถามแค่ครั้งเดียว
- มีคนรู้วันหมดอายุของใบรับรอง และรู้ว่าต้องต่อกับใคร
- AMS ที่ต่อกับระบบทดสอบอ่านทะเบียนได้ครบ และเลขป้ายที่มันส่งขึ้นใน `AS03`
:::
