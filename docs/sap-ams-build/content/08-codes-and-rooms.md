# รหัสที่ตั้ง cost center และห้อง

วันพุธที่ 3 กุมภาพันธ์ 2027 หน้างานลองขอย้ายเครื่องด้วยแอปตัวทดลอง ซึ่งต่อกับระบบทดสอบของ SAP ผู้ดูแลพื้นที่เชื่อมขอย้ายเครื่องเชื่อมจุดไปห้อง W-02 แต่ในช่องห้องเขาพิมพ์ว่า W02 อีกคนขอย้ายชุดเชื่อม MIG ไปห้องเดียวกันแล้วพิมพ์ว่า W-02 ทั้งสองค่าเข้า SAP ได้โดยไม่มีคำเตือน บ่ายนั้นหัวหน้าฝ่ายผลิตขอดูว่าห้อง W-02 มีอะไรบ้าง รายงานตอบว่ามีชุดเชื่อม MIG ชุดเดียว

ไม่มีใครทำผิดกติกา เพราะช่องนี้ไม่มีกติกา ห้องใน SAP พิมพ์อะไรก็ได้ไม่เกิน 8 ตัว ไม่มีตารางให้ตรวจ ต่างจากช่องที่ตั้งซึ่งต้องมีรหัสในตาราง `T499S` ก่อน [@ds-anlz] ถ้าปล่อยให้พิมพ์ต่อไป รอบนับปลายปีจะมีห้องที่ไม่มีอยู่จริงให้คนเดินหา

บทนี้เปลี่ยนช่องพิมพ์เป็นรายการให้เลือก ซึ่งมาจากสองทาง ทางแรกเป็นของ SAP มี plant (โรงงานหรือคลัง หลายจอของ AMS เรียกว่า โรงงาน) ที่ตั้ง และ cost center ซึ่ง AMS ลอกมาทุกเช้า ทางที่สองคือห้อง ซึ่ง AMS ดูแลเอง เหตุผลที่แบ่งแบบนี้อยู่ในคู่มือ Asset Accounting บทที่ 3

ที่ตั้งหนึ่งรหัสคือหนึ่งพื้นที่ที่คนหน้างานเรียกกัน เช่น WELD คือพื้นที่เชื่อม ผู้ดูแลพื้นที่เชื่อมจึงเป็นคนดูแลของทุกชิ้นที่มีที่ตั้งเป็น WELD

```flow
id: b08-two-ways
caption: แถวบนคือรหัสที่ลอกจาก SAP แถวล่างคือห้องที่ AMS ดูแลเอง สองทางมาเจอกันที่จอเลือก
colW: 184
gapX: 40
gapY: 44
nodes:
  - {id: tab, at: [0, 0], t: "T001W, T499S, CSKS", s: "ตารางรหัสของ SAP", k: table}
  - {id: srv, at: [1, 0], t: "ZAMS_CODE_V1_SRV", s: "ส่งมาทั้งตาราง", k: sap}
  - {id: cmp, at: [2, 0], t: "เทียบกับสำเนา", s: "ใหม่ เปลี่ยนชื่อ หรือหายไป", k: ext}
  - {id: opn, at: [3, 0], t: "กดเปิดใช้", s: "ผู้ดูแลระบบ AMS", k: proc}
  - {id: typ, at: [0, 1], t: "พิมพ์ชื่อห้อง", s: "เฉพาะผู้ดูแลระบบ AMS", k: start}
  - {id: snd, at: [1, 1], t: "ชื่อคล้ายห้องที่มีอยู่ไหม", s: "W02 กับ W-02", k: ext}
  - {id: rom, at: [2, 1], t: "ams_room", s: "รายการห้อง", k: table}
  - {id: sel, at: [3, 1], t: "จอเลือกที่ตั้งและห้อง", s: "ขอย้าย ค้นหา รอบนับ", k: pp}
edges:
  - [tab, srv]
  - [srv, cmp]
  - [cmp, opn]
  - [opn, sel, "", {o: b, i: t}]
  - [typ, snd]
  - [snd, rom]
  - [rom, sel]
```

## ก่อนเริ่มต้องมีอะไรพร้อม

| ต้องมี | ใครเตรียม | ถ้าขาด |
|---|---|---|
| Class ZCL_AMS_FILTER กับ ZCL_AMS_HTTP_ERROR | คุณเอง (บทที่ 7) | Activate โค้ดของบริการไม่ผ่าน |
| สิทธิ์ S_SERVICE ของ ZAMS_CODE_V1_SRV ให้ AMSRFC01 | ทีมสิทธิ์ของ SAP (บทที่ 10) | ทำบทนี้ได้จนจบ แต่ AMS ที่ต่อกับ SAP จริงจะได้ 403 |
| คนที่เพิ่มที่ตั้งใน `OIAS` ได้ [@ds-oias] | ทีม SAP | AMS เพิ่มที่ตั้งเองไม่ได้ ต้องรอเขา |
| รายชื่อห้องของทุกพื้นที่ สะกดตามป้ายหน้าห้อง | ผู้ดูแลพื้นที่ | ที่ตั้งที่ไม่มีห้อง จอขอย้ายจะไม่ถามห้องเลย |
| แอปในโฟลเดอร์ ams เปิดที่ฉาก `january` | คุณเอง (บทที่ 2) | อ่านได้ แต่ลองตามไม่ได้ |

คำสั่งในบทนี้พิมพ์ในโฟลเดอร์ ams และเขียนสำหรับ bash (บน Windows ใช้ Git Bash) เปิด SAP จำลองในหน้าต่างแรก ถ้ายังเปิดค้างจากบทที่ 7 ใช้ต่อได้

```
npm run mock-sap
```

แล้วเปิด AMS ในหน้าต่างที่สอง นาฬิกาของมันจะเริ่มที่ 03.02.2027 เวลา 14:31

```
AMS_SCENE=january npm run demo
```

เปิดทั้งสองหน้าต่างค้างไว้จนจบบท ถ้าเปิด AMS ใหม่กลางทาง SAP จำลองจะกลับไปวันแรกด้วย รหัสที่คุณเขียนเพิ่มเองในขั้นที่ 1 กับ 2 จะหาย ต้องเขียนใหม่

## ขั้นที่ 1 ให้ SAP ส่งรหัสมาทั้งตาราง

รหัสสามชนิดอยู่คนละตาราง และแต่ละตารางใช้ key ไม่เหมือนกัน Controlling area คือเขตที่บัญชีต้นทุนใช้รหัสชุดเดียวกัน

| รหัส | ตาราง | Key | ชื่ออยู่ที่ |
|---|---|---|---|
| Plant | `T001W` [@ds-t001w] | plant | `T001W-NAME1` |
| ที่ตั้ง | `T499S` [@ds-t499s] | plant กับที่ตั้ง | `T499S-KTEXT` |
| Cost center | `CSKS` [@ds-csks] | controlling area, cost center และวันสิ้นสุด | `CSKT-KTEXT` แยกตามภาษาและวันสิ้นสุด [@ds-cskt] |

`T001W` ไม่มี company code ต้องต่อไปหาที่ `T001K` ด้วยช่อง BWKEY ซึ่งมีในทั้งสองตาราง [@ds-t001k] ส่วนที่ตั้งต้องคู่กับ plant เสมอ เพราะสอง plant ตั้งรหัสซ้ำกันได้

แถวที่คนมักพลาดคือแถวสุดท้าย สมมติว่าบัญชีต้นทุนเปลี่ยนชื่อ 1030 จาก Warehouse Bangna เป็น Bangna logistics ตั้งแต่ 01.07.2027 ถ้าบริษัทตั้งให้เก็บชื่อตามเวลา และคนแก้ระบุช่วงใหม่ SAP จะเพิ่มแถว แล้วย่อช่วงของแถวเดิม [@help-790ad553]

| Cost center | `CSKS-DATAB` ตั้งแต่ | `CSKS-DATBI` ถึง | ชื่อ |
|---|---|---|---|
| 0000001030 | 01.01.2017 | 30.06.2027 | Warehouse Bangna |
| 0000001030 | 01.07.2027 | 31.12.9999 | Bangna logistics |

รหัสเดียวจึงมีสองแถว และแถวที่ลงท้ายด้วยปี 9999 เป็นชื่อที่ยังไม่ถึงวันใช้ บริการต้องส่งมาทั้งสองแถวพร้อมวันสิ้นสุด แล้วให้ AMS เลือกเองว่าวันนี้ใช้แถวไหน

### สร้าง structure, class และ project

สร้างใน package ZAMS และใช้ transport request ใบเดียวกับบทที่ 7 ไฟล์ต้นฉบับอยู่ใน `ams/abap/src`

1. ใน `SE11` สร้าง structure สามตัว คือ ZAMS_S_PLANT, ZAMS_S_LOCATION และ ZAMS_S_COST_CENTER ตัวละสามถึงห้าช่อง ชื่อช่องกับ data element ดูในภาคผนวก A ของเล่มนี้ หรือในไฟล์ .tabl.xml ชื่อเดียวกัน
2. วาง class ZCL_AMS_CODES ซึ่งเป็นตัวอ่านรหัสทั้งสามชนิด แล้ว Activate
3. ใน `SEGW` สร้าง project ชื่อ ZAMS_CODE_V1 แบบบทที่ 1 แล้ว Import > DDIC Structure สามครั้ง ตั้งชื่อ entity type ว่า Plant, Location และ CostCenter
4. ติ๊ก Is Key ตามตารางแรกของขั้นนี้ CostCenter มี key สามช่อง คือ controlling_area, cost_center และ valid_to บริการอ่าน cost center ที่ SAP ทำเองในรุ่นหลังก็ใช้สามช่องนี้ [@help-b6b38883]
5. ติ๊ก Nullable ที่ valid_from แล้วกด Generate Runtime Objects

SAP แนะนำว่าอย่าตั้งชื่อช่องซ้ำกับชื่อ entity type ของมัน [@help-d5a32651] ของเรามี plant ใน Plant กับ location ใน Location ซึ่งต่างกันแค่ตัวพิมพ์ เรายังไม่ได้ลองกับ `SEGW` จริง ถ้าระบบของคุณไม่ยอม ให้เปลี่ยนชื่อ entity type เป็น PlantCode กับ LocationCode โดยคงชื่อ PlantSet กับ LocationSet ไว้ AMS เรียกด้วยชื่อ entity set จึงไม่ต้องแก้ตาม

ZCL_AMS_CODES มีสาม method สั้น ๆ ดูตัวที่ยากที่สุดตัวเดียวพอ ให้ดูว่าต่อตารางชื่อด้วยอะไร

```abap ams/abap/src/zcl_ams_codes.clas.abap
METHOD cost_centers.
  " One number can have several rows, one after the other in time. AMS picks the one that covers its day.
  SELECT c~kokrs AS controlling_area, c~kostl AS cost_center, c~datbi AS valid_to, c~datab AS valid_from,
         t~ktext AS name
    FROM csks AS c
    LEFT OUTER JOIN cskt AS t ON  t~kokrs = c~kokrs
                              AND t~kostl = c~kostl
                              AND t~datbi = c~datbi
                              AND t~spras = @sy-langu
    ORDER BY c~kokrs, c~kostl, c~datbi
    INTO TABLE @rt_cost_centers.
  LOOP AT rt_cost_centers ASSIGNING FIELD-SYMBOL(<ls_cost_center>) WHERE name IS INITIAL.
    <ls_cost_center>-name = <ls_cost_center>-cost_center.      " no text in the language of this user
  ENDLOOP.
ENDMETHOD.
```

- **วันสิ้นสุดต้องอยู่ในเงื่อนไข join** ถ้าลืม `datbi` สองแถวของ 1030 จะจับคู่กับทั้งสองชื่อ กลายเป็นสี่แถว
- **ใช้ `LEFT OUTER JOIN`** ถ้าใช้ `INNER JOIN` cost center ที่ยังไม่มีใครใส่ชื่อภาษานี้จะหายไปจากคำตอบ แล้ว AMS จะเข้าใจว่า SAP เลิกใช้รหัสนั้น โค้ดนี้ใส่รหัสแทนชื่อ แถวจึงอยู่ครบ
- **ภาษามาจากคนเรียก** AMS ส่ง `accept-language: en` ไปทุกครั้ง แต่ถ้ามีคนติ๊ก Mandatory Logon Data ของบริการนี้ใน `SICF` ไว้ SAP จะใช้ภาษาที่ตั้งตรงนั้นแทน [@help-48cae5c9]

ใน class ที่ลงท้ายด้วย _DPC_EXT ให้ redefine สาม method คือ PLANTSET_GET_ENTITYSET, LOCATIONSET_GET_ENTITYSET และ COSTCENTERSET_GET_ENTITYSET แต่ละตัวมีสองบรรทัด บรรทัดแรกเรียก `only_whole` (method ที่เราเพิ่มเองใน class นี้) ให้ตรวจคำถามด้วย `nothing_left` ของบทที่ 7 บรรทัดที่สองเรียกตัวอ่านแล้วส่งต่อ โค้ดอยู่ใน `zcl_zams_code_v1_dpc_ext.clas.abap`

บริการนี้ส่งทั้งตารางเสมอ คำถามที่มี $filter หรือ $top จึงต้องได้ 400 ถ้าปล่อยผ่าน คนถามจะได้ทั้งตารางไปโดยคิดว่ากรองให้แล้ว ฝั่ง AMS ก็ต้องได้ครบทุกแถวเหมือนกัน เพราะขั้นที่ 2 จะปิดรหัสที่ไม่ได้มา

เปิดใช้บริการแบบเดียวกับ ZAMS_VALUE_V1 ในบทที่ 7 แล้วลองใน `/IWFND/GW_CLIENT`

```sapgui
id: b08-client
caption: ถาม CostCenterSet หลังบัญชีต้นทุนเปลี่ยนชื่อ 1030 รหัสเดียวได้สองแถว
tcode: /IWFND/GW_CLIENT
title: SAP Gateway Client
menu: [SAP Gateway Client, Edit, Metadata, System, Help]
apptb: [Execute, Add URI Option]
body:
  - rows:
      - [{l: HTTP Method, v: GET, w: 6}]
      - [{l: Request URI, v: "/sap/opu/odata/sap/ZAMS_CODE_V1_SRV/CostCenterSet?$format=json", w: 66, n: 1}]
  - group: HTTP Response
    rows:
      - [{l: "~status_code", v: "200", w: 6, ro: true}]
    table:
      sel: false
      cols: [{h: cost_center, w: 12}, {h: valid_from, w: 22}, {h: valid_to, w: 24, n: 2}, {h: name, w: 18}]
      rows:
        - ["1010", "/Date(1483228800000)/", "/Date(253402214400000)/", Production]
        - ["1020", "/Date(1483228800000)/", "/Date(253402214400000)/", Maintenance]
        - ["1030", "/Date(1483228800000)/", "/Date(1814313600000)/", {v: Warehouse Bangna, n: 3}]
        - ["1030", "/Date(1814400000000)/", "/Date(253402214400000)/", Bangna logistics]
        - ["1040", "/Date(1483228800000)/", "/Date(253402214400000)/", Office]
notes:
  - "ไม่มี $filter ถ้าใส่ ต้องได้ 400 Filter not supported"
  - "253402214400000 คือ 31.12.9999 ตามเวลา UTC ถ้าโปรแกรมของคุณสร้างเลขนี้จากเที่ยงคืนของไทย จะได้ 30.12.9999 แล้วหาแถวไม่เจอ"
  - "1814313600000 คือ 30.06.2027 วันสุดท้ายของชื่อเดิม"
```

ภาพนี้แกะ JSON ออกมาเป็นตารางให้อ่านง่ายเหมือนบทที่ 1 ในระบบของคุณ ให้หา cost center ที่มีหลายแถวใน `CSKS` มาหนึ่งตัว จำนวนแถวในคำตอบต้องเท่ากับในตาราง ถ้ามากกว่าหรือน้อยกว่า ให้กลับไปดูเงื่อนไขที่ต่อกับ `CSKT`

จากนั้นถาม LocationSet ด้วยแถวสุดท้ายของตารางในขั้นที่ 3 ของบทที่ 7 ซึ่งใช้ or ข้ามช่อง ต้องได้ 400 เหมือนใน SAP จำลอง

ใน SAP จำลองยังไม่มีใครเปลี่ยนชื่อ 1030 ให้เขียนแถวลงตารางเองด้วยปุ่ม `/sim/put` ของบทที่ 2 เปิดหน้าต่างที่สามแล้วพิมพ์ บรรทัดแรกตั้งคำสั่ง put ไว้ใช้ สี่บรรทัดถัดมาต้องได้ {"ok":true} ทุกบรรทัด

```
put() { curl -s -X POST http://localhost:8000/sim/put -d "$1"; echo; }
put '{"table":"CSKS","row":{"kokrs":"1000","kostl":"0000001030","datbi":"20270630","datab":"20170101"}}'
put '{"table":"CSKS","row":{"kokrs":"1000","kostl":"0000001030","datbi":"99991231","datab":"20270701"}}'
put '{"table":"CSKT","row":{"spras":"E","kokrs":"1000","kostl":"0000001030","datbi":"20270630","ktext":"Warehouse Bangna"}}'
put '{"table":"CSKT","row":{"spras":"E","kokrs":"1000","kostl":"0000001030","datbi":"99991231","ktext":"Bangna logistics"}}'
curl -s -u AMSRFC01:demo "http://localhost:8000/sap/opu/odata/sap/ZAMS_CODE_V1_SRV/CostCenterSet?\$format=json"
```

ในคำตอบต้องเห็น 1030 สองแถว (ตัดแถวอื่นกับ `__metadata` ออกแล้ว)

```
{"controlling_area":"1000","cost_center":"1030","valid_to":"/Date(1814313600000)/","valid_from":"/Date(1483228800000)/","name":"Warehouse Bangna"}
{"controlling_area":"1000","cost_center":"1030","valid_to":"/Date(253402214400000)/","valid_from":"/Date(1814400000000)/","name":"Bangna logistics"}
```

## ขั้นที่ 2 เทียบกับสำเนาเดิม อย่าล้างแล้วใส่ใหม่

ตารางรหัสเล็ก วิธีแรกที่คนนึกถึงคือลบทั้งตารางแล้วใส่ของใหม่ เราลองแล้ว ฐานข้อมูลไม่ยอม

```
delete from ams_ref_location;

ERROR:  update or delete on table "ams_ref_location" violates foreign key constraint
        "ams_room_plant_location_fkey" on table "ams_room"
DETAIL:  Key (plant, location)=(1000, WELD) is still referenced from table "ams_room".
```

Foreign key คือกติกาในฐานข้อมูลที่บังคับว่ารหัสที่อ้างถึงต้องมีจริง ห้องอ้างถึงที่ตั้ง ของใน AMS ก็อ้างถึงที่ตั้ง ถ้าถอดกติกานี้ออกเพื่อให้ลบได้ วันไหนที่ SAP ส่งมาไม่ครบ จะมีของที่อยู่ในที่ตั้งซึ่งไม่มีในระบบ โดยไม่มีอะไรเตือน

ให้เทียบทีละแถวแทน ผลที่เป็นไปได้มีห้าอย่าง

| SAP ส่งมาว่า | AMS ทำ |
|---|---|
| มีรหัสที่ไม่เคยเห็น | เพิ่มแถว สถานะ ใหม่ รอเปิดใช้ |
| รหัสที่ใช้อยู่ แต่มีช่วงเวลาใหม่ | เพิ่มแถว สถานะ ใช้อยู่ ไม่ต้องกดเปิดซ้ำ |
| ชื่อเปลี่ยน | แก้ชื่อ แล้วจดค่าเก่ากับใหม่ลง `ams_audit` |
| รหัสหายไป | เปลี่ยนสถานะเป็น ปิดไม่ให้เลือก ไม่ลบแถว |
| รหัสที่ปิดไปแล้วกลับมา | กลับเป็น ใหม่ รอเปิดใช้ ให้มีคนถามก่อนว่ากลับมาทำไม |

โค้ดก้อนนี้ใช้กับทั้งสามตาราง ให้ดูสองคำที่คล้ายกัน คือ `key` กับ `code` และดูว่า `stopIfGone` ทำงานก่อนเริ่มเขียน

```ts ams/server/jobs/codes.ts
const COST_CENTER: CodeTable = {
  name: 'ams_ref_cost_center', key: ['controlling_area', 'cost_center', 'valid_to'], code: ['controlling_area', 'cost_center'],
};
...
    for (const [table, rows] of lists) gone.push(await goneFrom(t, table, rows));
    stopIfGone(gone, missingIsTrue, 'sync_codes_gone');
...
async function compare(t: Db, table: CodeTable, rows: Row[]): Promise<number> {
  const keyOf = by(table.key), codeOf = by(table.code);
  const before = await t.q<Row>(`select * from ${table.name} for update`), here = new Set(rows.map(keyOf));
  const gone = before.filter(r => r.status !== CLOSED && !here.has(keyOf(r)));

  const known = new Map(before.map(r => [keyOf(r), r])), open = new Set(before.filter(r => r.status === OPEN).map(codeOf));
  let changed = 0;
  for (const row of rows) {
    const old = known.get(keyOf(row));
    // a cost center that goes on under the same number in another period needs nobody to open
    // it again. A code that is back after it was closed does: somebody should ask why
    const added = { ...row, status: open.has(codeOf(row)) ? OPEN : NEW };
    if (!old) await add(t, table, added);
    if (!old || await change(t, table, old, old.status === CLOSED ? added : row)) changed++;
  }
  for (const row of gone) await change(t, table, row, { status: CLOSED });
  return changed + gone.length;
}
```

- **`key` ชี้แถว ส่วน `code` คือสิ่งที่คนเลือก** 1030 มีสอง key แต่เป็น code เดียว ถ้าตัดสินจาก key อย่างเดียว 1030 ที่ใช้มาสิบปีจะกลับไปรอเปิดใช้ทุกครั้งที่บัญชีต้นทุนแก้ชื่อ
- **รหัสหายพร้อมกันหลายตัว ให้หยุดทั้งรอบ** `stopIfGone` เป็นรั้วเดียวกับบทที่ 3 ถ้าตารางใดมีรหัสหายเกิน 3 ตัวและเกินร้อยละ 5 หรือหายหมด AMS ยังไม่เขียนอะไร และรอให้คนตัดสิน
- **สามตารางเขียนใน transaction เดียว** ถ้าตารางใดไม่ผ่าน อีกสองตารางก็ไม่เปลี่ยน ทุกจอยังใช้ชุดเดิมที่เข้ากัน

รั้วนับเป็นรหัส ไม่ได้นับเป็นแถว สมมติว่าบัญชีต้นทุนใส่วันสิ้นสุดให้ห้าหน่วยงานที่จะยุบสิ้นปี วันสิ้นสุดอยู่ใน key แถวเดิมห้าแถวจึงหายพร้อมกัน แต่ SAP ยังส่งห้ารหัสนั้นมาในแถวใหม่ รอบนี้จึงผ่าน แถวเดิมถูกปิด ส่วนแถวใหม่เป็น ใช้อยู่ ทันที

ถ้าทีม SAP ลบรหัสหลายตัวจริง รอบอ่านจะหยุดทุกเช้าจนกว่าจะมีคนยืนยัน แถบแดงบนหน้ารหัสที่ตั้งและห้องบอกชื่อรหัสที่หาย ที่ท้ายหน้ามีปุ่ม รหัสถูกลบจริง กดแล้วได้กล่องแบบเดียวกับบทที่ 3 ให้ทีม SAP ยืนยันทุกชื่อในกล่องก่อน แล้วค่อยกดปุ่ม "ลบจริง อ่านต่อ" คำยืนยันใช้ได้เฉพาะชื่อในกล่องนั้น

ถ้า SAP ส่งตารางว่างมา AMS ถือว่าคำตอบไม่ครบ และไม่มีปุ่มให้ยืนยัน เพราะทุกบริษัทต้องมี plant ที่ตั้ง และ cost center อย่างน้อยอย่างละหนึ่งรหัส

ลองให้เห็นสองแบบในรอบเดียว แบบแรกคือ 1030 ที่เปลี่ยนชื่อไว้แล้วในขั้นที่ 1 แบบที่สองคือที่ตั้งใหม่หนึ่งรหัส ชื่อ WH02 เป็นลานจอดรถยกของคลังบางนา คู่มือ Asset Accounting บทที่ 3 เล่าว่าลานนี้เปิดเดือนมิถุนายน เรายืมมาลองก่อน ในระบบจริงทีม SAP เพิ่มใน `OIAS` ส่วน SAP จำลองใช้คำสั่งนี้ พิมพ์ในหน้าต่างเดิมของขั้นที่ 1 เพราะ put ตั้งไว้ที่นั่น

```
put '{"table":"T499S","row":{"werks":"1100","stand":"WH02","ktext":"Bangna yard"}}'
```

เปิด http://localhost:8080/codes ล็อกอินด้วย ams.admin รหัสผ่าน demo กดปุ่ม อ่านรหัสจาก SAP ใหม่ ที่ท้ายหน้า

```shot
id: b08-codes
caption: หน้ารหัสที่ตั้งและห้อง หลังกดอ่านรหัส WH02 เข้ามาแล้วแต่ยังเลือกไม่ได้
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: 08-codes.png, alt: "ตารางที่ตั้งหกแถวกับ cost center สี่แถว แถว WH02 มีปุ่มเปิดใช้", w: 800, marks: [{x: 42, y: 5.4, n: 1}, {x: 58, y: 9, n: 2}, {x: 59, y: 45.8, n: 3}, {x: 69.8, y: 29.6, n: 4}, {x: 91, y: 56.5, n: 5}, {x: 29, y: 88.8, n: 6}]}
notes:
  - "เวลาอ่านล่าสุด คนที่เพิ่งขอรหัสไปจะรู้ว่าทันรอบนี้ไหม"
  - "1030 มีชื่อใหม่ พร้อมวันที่เริ่มใช้ชื่อนั้น"
  - "ห้องเพิ่มได้ที่นี่ ส่วนที่ตั้งไม่มีปุ่มเพิ่ม เพราะต้องเกิดใน SAP ก่อน"
  - "จำนวนของที่อยู่ที่นั่น กดแล้วไปที่รายการของ"
  - "ยังไม่มีจอไหนให้เลือก WH02 จนกว่าจะกดปุ่มนี้"
  - "1030 ยังมีแถวเดียวและใช้ชื่อเดิม เพราะวันนี้คือ 03.02.2027"
```

เมื่อเปิดตัวตั้งเวลาไว้ AMS จะอ่านรหัสเองทุกเช้าต่อจากทะเบียน (บทที่ 19) ปุ่มนี้มีไว้สำหรับวันที่รอถึงพรุ่งนี้ไม่ได้

## ขั้นที่ 3 เปิดใช้ที่ตั้งใหม่

AMS ไม่เปิดรหัสใหม่ให้เอง เพราะมีสองเรื่องที่ SAP ไม่รู้ คือที่นั่นแบ่งห้องอย่างไร และใครเป็นผู้ดูแลพื้นที่ ถ้าเปิดก่อนมีคนดูแล คนที่ขอย้ายของไป WH02 จะกดส่งไม่ผ่าน จอขึ้นว่า "ปลายทางนี้ยังไม่มีผู้ดูแลพื้นที่มายืนยันรับ แจ้งผู้ดูแลระบบ AMS"

ให้ทำตามลำดับนี้

1. ถามคลังบางนาว่าแบ่งห้องหรือไม่ ถ้าแบ่ง กดเพิ่มห้องให้ครบ เพิ่มได้ตั้งแต่ยังไม่เปิดใช้
2. เพิ่มผู้ดูแลพื้นที่ของ WH02 แอปนี้ยังไม่มีหน้าจัดการบทบาท ต้องใช้ SQL (บทที่ 12) ถ้ากำลังลองกับแอปตัวอย่าง ข้ามข้อนี้ได้
3. กดเปิดใช้

ถ้า plant ก็เป็นรหัสใหม่ จะมีการ์ดโรงงานใหม่ขึ้นเหนือตาราง ให้เปิด plant ก่อน ถ้ากดที่ตั้งก่อน จอจะบอกว่า "เปิดใช้โรงงานนี้ก่อน แล้วค่อยเปิดที่ตั้ง"

ดูผลที่หน้าค้นหาและรายการ ก่อนกด ช่องที่ตั้งไม่มี WH02 หลังกดต้องมี อย่าดูที่จอขอย้าย เพราะจอนั้นแสดงเฉพาะที่ตั้งใน plant เดียวกับของ และตอนนี้ยังไม่มีของที่บางนา ถ้าลืมกด หน้าแรกของผู้ดูแลระบบ AMS จะมีงาน ที่ตั้งใหม่จาก SAP รอเปิดใช้ ค้างอยู่จนกว่าจะเปิด

::: note Cost center ในแอปนี้มีไว้ดู
ยังไม่มีจอไหนให้เลือก cost center การเปลี่ยนหน่วยงานที่รับค่าเสื่อมเป็นงานของบัญชีใน SAP (คู่มือ Asset Accounting บทที่ 13) AMS ใช้รายการนี้แสดงชื่อในหน้าเครื่อง การกดเปิดใช้จึงมีผลแค่ให้งาน Cost center ใหม่จาก SAP รอเปิดใช้ หายไปจากหน้าแรก

ถ้าวันหนึ่งทำจอให้เลือก ให้เสนอเฉพาะแถวที่ครอบวันที่หน่วยงานใหม่เริ่มรับค่าเสื่อม ไม่ใช่แถวที่ครอบวันนี้ และเพิ่มช่อง `CSKS-BKZKP` เข้าบริการด้วย ช่องนี้คือตัวล็อกไม่ให้ลงค่าใช้จ่าย [@ds-bkzkp] รหัสที่ถูกล็อกยังอยู่ในช่วงวันที่ตามปกติ ดูจากวันที่อย่างเดียวจึงไม่รู้
:::

## ขั้นที่ 4 ทำรายการห้องที่ไม่มีชื่อซ้ำ

เริ่มจากฐานข้อมูล ให้ตาราง `ams_room` เก็บห้องคู่กับ plant และที่ตั้ง แล้วให้ของใน `ams_item` ที่ระบุห้องต้องอ้างถึงแถวในนั้น สามบรรทัดท้ายของโค้ดนี้อยู่ในตาราง `ams_item`

```sql ams/db/001_items.sql
-- Rooms belong to AMS: SAP accepts any text of 8 characters.
create table ams_room (
  plant    varchar(4)  not null,
  location varchar(10) not null,
  room     varchar(8)  not null,
  primary key (plant, location, room),
  foreign key (plant, location) references ams_ref_location
);
...
  foreign key (plant, location)       references ams_ref_location,
  foreign key (plant, location, room) references ams_room,
  check (room is null or location is not null)       -- with an empty location the foreign key checks nothing
```

ต่อให้โปรแกรมลืมตรวจ ห้อง W02 ที่ไม่มีในรายการก็เข้าไม่ได้ ฐานข้อมูลตอบว่า violates foreign key constraint บรรทัด `check` อุดอีกช่องหนึ่ง คือถ้าที่ตั้งว่าง foreign key จะไม่ตรวจอะไรเลย แล้วของที่ไม่มีที่ตั้งจะมีห้องอะไรก็ได้

แต่ฐานข้อมูลรู้แค่ว่าชื่อตรงกันทุกตัวหรือไม่ ถ้าผู้ดูแลระบบ AMS เพิ่ม W02 เข้าไปเป็นห้องใหม่ เรื่องก็กลับไปเหมือนต้นบท ก่อนเพิ่มจึงต้องตัดส่วนที่คนมักเขียนไม่เหมือนกันออก แล้วเทียบเฉพาะที่เหลือ ให้ดูว่า roomSound ตัดอะไรออกบ้าง

```ts ams/shared/room.ts
/** How a room is written: capitals, and never more than one blank between words. */
export const roomName = (typed: string) => typed.trim().replace(/\s+/g, ' ').toUpperCase();

/** What is left without the things people mix up: signs, blanks, zeros in front, O for 0, I and L for 1. */
export function roomSound(room: string): string {
  const parts = roomName(room).replace(/O/g, '0').replace(/[IL]/g, '1').match(/\d+|[^\d\s\p{P}\p{S}]+/gu) ?? [];
  return parts.map(p => /\d/.test(p) ? String(Number(p)) : p).join('');
}
```

ขีด เครื่องหมาย ช่องว่าง และศูนย์นำหน้าหายไป ตัว O นับเป็นศูนย์ ส่วน I กับ L นับเป็นหนึ่ง เพราะคนอ่านป้ายสลับกันบ่อย ลองกับหลายแบบ ชื่อไหนเหลือเท่ากัน แอปถือว่าอาจเป็นห้องเดียวกัน

```
node -e '
const { roomSound } = await import("./shared/room.ts");
for (const r of ["W-02","W02","W 02","WO2","w-2","W-12"]) console.log(r.padEnd(5), roomSound(r));'

W-02  W2
W02   W2
W 02  W2
WO2   W2
w-2   W2
W-12  W12
```

ค่านี้ใช้เตือน ไม่ใช้ห้าม เพราะบางโรงงานมีทั้งห้อง W-2 และ W-02 จริง โปรแกรมตัดสินแทนไม่ได้ จอจึงถามกลับและให้คนยืนยัน

```shot
id: b08-rooms
caption: ซ้ายคือจอของผู้ดูแลระบบ AMS ซึ่งพิมพ์ชื่อห้องได้ ขวาคือจอของคนขอย้าย ซึ่งเลือกได้อย่างเดียว
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ
images:
  - {file: 08-similar.png, alt: "หน้าต่างเพิ่มห้องใน WELD พิมพ์ W02 แล้วเตือนว่าชื่อคล้ายกับ W-02", t: "เพิ่มห้อง W02 ใน WELD", w: 400, marks: [{x: 28, y: 68, n: 1}, {x: 82, y: 79.5, n: 2}]}
  - {file: 08-choose-room.png, alt: "รายการห้องบนโทรศัพท์มี W-01, W-02 และไม่ระบุห้อง", t: "ช่องห้องตอนขอย้ายเครื่องเชื่อมจุด", w: 330, marks: [{x: 27, y: 83.5, n: 3}]}
notes:
  - "เตือนตั้งแต่ตอนพิมพ์ ยังไม่ต้องกดบันทึก"
  - "ปุ่มเปลี่ยนชื่อเมื่อมีห้องคล้ายกัน คนกดจะได้รู้ว่ากำลังยืนยันอะไร"
  - "ของที่วางนอกห้องต้องเลือกข้อนี้เอง ถ้าไม่เลือกอะไร จอไม่ยอมส่ง"
```

- **เซิร์ฟเวอร์ตรวจซ้ำด้วยไฟล์เดียวกัน** สองคนเพิ่ม W-20 กับ W20 พร้อมกัน จอของแต่ละคนยังไม่เห็นห้องของอีกคน เซิร์ฟเวอร์ล็อกแถวของที่ตั้งไว้ให้ทำทีละคน คนที่สองจึงได้คำเตือนแบบเดียวกับในภาพ พร้อมชื่อห้องที่คนแรกเพิ่งเพิ่ม (ฟังก์ชัน `addRoom` ใน `server/routes/codes.ts`)
- **ยังไม่มีปุ่มลบหรือเปลี่ยนชื่อห้อง** ห้องที่เพิ่มผิดและยังไม่เคยใช้ ให้ผู้ดูแลระบบ AMS ลบแถวใน `ams_room` ด้วย SQL โดยเข้าฐานข้อมูลเป็น ams_owner (บทที่ 20) ห้องที่มีของหรือมีคำขออ้างถึงแล้ว ฐานข้อมูลไม่ยอมให้ลบ

## ขั้นที่ 5 ปิดทางที่ห้องแปลกจะหลุดเข้ามา

จอไม่มีช่องพิมพ์แล้ว แต่ห้องยังเข้ามาได้อีกสามทาง

**ส่งเข้า API ตรง ๆ** คนที่ล็อกอินแล้วเรียก API เองได้โดยไม่ผ่านจอ เซิร์ฟเวอร์จึงต้องเทียบกับรายการทุกครั้ง ลองขอย้ายไป W02 คำสั่งแรกล็อกอินและตอบแค่ {} คำสั่งที่สองส่งคำขอ แล้วต้องได้ error

```
curl -s -c jar -H 'x-ams: 1' -H 'content-type: application/json' \
  -d '{"userId":"weld.keeper","password":"demo"}' http://localhost:8080/api/login
curl -s -b jar -H 'x-ams: 1' -H 'content-type: application/json' \
  -d '{"type":"ย้ายที่","itemIds":["M-000012"],"to":{"location":"WELD","room":"W02"},"reason":"ลองดู"}' \
  http://localhost:8080/api/requests

{"error":"request_place_unknown"}
```

ถ้าอยู่บนจอ คำตอบนี้จะขึ้นเป็น "ไม่มีที่ตั้งหรือห้องนี้ให้เลือกแล้ว เลือกใหม่ หรือแจ้งผู้ดูแลระบบ AMS" คนที่เปิดฟอร์มค้างไว้ข้ามวันก็เจอข้อความนี้ได้ ถ้าที่ตั้งที่เขาเลือกถูกปิดไปแล้ว

**พิมพ์ใน `AS02`** AMS ห้ามคนที่แก้ใน SAP ไม่ได้ แต่รอบอ่านถัดไปจะเห็นว่า W02 ไม่ตรงกับห้องใน AMS แล้วเปิดเรื่องให้ผู้ดูแลพื้นที่ในหน้าข้อมูลที่ไม่ตรงกับ SAP (บทที่ 19) ตรงนี้เราไม่ใช้ `roomSound` ช่วยตัดสินว่าเหมือนกัน เพราะตราบใดที่ SAP ยังเก็บ W02 รายงานฝั่ง SAP ก็ยังมีสองห้อง ทำไมต้องให้คนตัดสิน อยู่ในคู่มือ Asset Accounting บทที่ 20

**ค่าที่พิมพ์ไว้ก่อนมี AMS** ทะเบียนเก่ามักสะกดห้องไว้หลายแบบ รอบอ่านแรกหลังนำของเข้า AMS จะเปิดเรื่องแบบเดียวกับข้อที่แล้วทีละชิ้น ถ้ามีหลายร้อยชิ้นจะไล่ตัดสินไม่ไหว บทที่ 20 จึงให้อ่านทะเบียนจริงใส่ฐานข้อมูลซ้อมก่อนเปิดใช้ แล้วรันคำสั่งนี้ดูว่า SAP มีห้องไหนที่ไม่อยู่ในรายการของเรา

```sql
select s.plant, s.location, s.room, count(*) as assets
from ams_sap_asset s left join ams_room r using (plant, location, room)
where s.value_type = 'plan' and s.value_date = '2027-12-31'      -- one row for each asset
  and s.room is not null and r.room is null
group by 1, 2, 3 order by 1, 2, 3;

 plant | location | room | assets
-------+----------+------+--------
 1000  | WELD     | W02  |      1
```

ผลนี้ได้จาก PostgreSQL หลังแก้ห้องของเครื่องเชื่อมจุดเป็น W02 ใน SAP จำลองแล้วอ่านทะเบียนใหม่ แอปตัวอย่างเก็บฐานข้อมูลไว้ในหน่วยความจำ จึงรันคำสั่งนี้ไม่ได้ ก่อนรันกับข้อมูลของคุณ เปลี่ยน 2027-12-31 เป็นวันสิ้นปีของปีที่อ่าน ไม่อย่างนั้นได้ศูนย์แถวเสมอ

เอาผลให้ผู้ดูแลพื้นที่บอกว่าแต่ละบรรทัดคือห้องไหน ใน AMS ใช้ชื่อจากรายการ ส่วนค่าใน SAP แก้ตามหลังเปิดใช้ (คู่มือ Asset Accounting บทที่ 23) เมื่อได้ศูนย์แถว แปลว่าทุกห้องที่เขียนไว้ใน SAP มีอยู่ในรายการของเราแล้ว

กรณีที่ลองด้วยมือยาก เช่น รหัสหายพร้อมกันห้าตัว หรือสองคนเพิ่มห้องพร้อมกัน อยู่ในชุดทดสอบแล้ว

```
node --test --test-name-pattern="codes|cost center|rooms" test/sync.test.ts

✔ codes: a new one waits, a renamed one is written down, one that vanished is closed and can come back
✔ a cost center that goes on in a new period needs nobody to open it
✔ many cost centers get an end date: the codes are still there, and they stay open
✔ a renamed cost center: its number as people write it, and the day from which the name holds
✔ rooms: 8 characters, no second name for the same room unless somebody insists
```

## ผลไม่ถูก ไล่หาที่ไหนก่อน

| อาการ | ดูที่ไหนก่อน | มักเป็นเพราะ |
|---|---|---|
| ทีม SAP บอกว่าเพิ่มที่ตั้งแล้ว แต่หน้ารหัสไม่มี | เวลาอ่านล่าสุดบนหน้านั้น | ยังไม่ถึงรอบอ่าน หรือเขาเพิ่มไว้ในระบบพัฒนา ยังไม่ได้ย้ายมา |
| ทั้ง plant ไม่ขึ้นเลย | company code ของ plant ใน `T001K` | AMS รับเฉพาะ company code ที่มีในตาราง `ams_company` |
| ที่ตั้งขึ้นในหน้ารหัส แต่ตอนขอย้ายไม่มีให้เลือก | สถานะของแถวนั้น | ยังไม่กดเปิดใช้ หรือที่ตั้งอยู่คนละ plant กับของที่จะย้าย |
| ชื่อ cost center ขึ้นเป็นเลขสิบหลัก | `CSKT` ของรหัสนั้น ช่องภาษา | ไม่มีชื่อในภาษาที่ AMS ใช้ หรือมีคนตั้งภาษาของบริการไว้ใน `SICF` |
| ขึ้นว่าอ่านรหัสไม่สำเร็จ SAP ส่งมาไม่ครบ | ชื่อตารางในบรรทัดเล็กของแถบแดง แล้วเรียกชุดนั้นใน `/IWFND/GW_CLIENT` | บริการส่งตารางว่างมา |
| ขึ้นว่าอ่านรหัสไม่สำเร็จ รหัสหายพร้อมกันหลายตัว | ชื่อรหัสในบรรทัดเล็กของแถบแดง แล้วหาแต่ละตัวในตารางของ SAP | ถ้ายังมีใน SAP แปลว่าบริการส่งมาไม่ครบ ถ้าไม่มี แปลว่าถูกลบจริง ให้ยืนยันตามขั้นที่ 2 |
| รหัสที่ใช้มานานกลับไปเป็น ใหม่ รอเปิดใช้ | `ams_audit` ของรหัสนั้น | เคยหายไปหนึ่งรอบแล้วกลับมา ถามทีม SAP ว่าใครลบ |
| ที่ตั้งถูกปิดแล้วแต่ยังมีของอยู่ | กดตัวเลขในช่องของ (ชิ้น) | SAP เลิกใช้รหัสก่อนที่ของจะย้ายออก ให้ขอย้ายไปที่ตั้งที่ยังใช้อยู่ |

::: check ก่อนไปบทต่อไป
- ถาม CostCenterSet แล้ว cost center ที่มีหลายช่วงได้ครบทุกแถว
- ใส่ $filter หรือ $top แล้วได้ 400 ทุกครั้ง
- ที่ตั้งใหม่ยังเลือกไม่ได้จนกว่าจะกดเปิดใช้
- เพิ่มห้อง W02 ในพื้นที่ที่มี W-02 แล้วแอปถามกลับ
- ส่ง W02 เข้า API ตรง ๆ แล้วถูกปฏิเสธ
- คำสั่งหาห้องใน SAP ที่ไม่มีในรายการ ได้ศูนย์แถว หรือทุกแถวมีคนรับไปแก้แล้ว
:::
