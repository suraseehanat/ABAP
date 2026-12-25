# PP และ MRP: จากแผนถึงของเข้าคลัง

`MM01` ทำให้ระบบรู้จักวัสดุ แต่ยังผลิตไม่ได้ ฝ่ายผลิตต้องสร้าง BOM (รายการชิ้นส่วน), routing (ขั้นตอนและเวลาผลิต) และ production version ต่อ จากนั้นฝ่ายวางแผนใส่แผน รัน MRP ให้ระบบเสนอว่าต้องซื้อหรือผลิตอะไรเมื่อไร แล้วเปลี่ยนข้อเสนอเป็นใบสั่งผลิต

ทั้งบทใช้โจทย์เดียว คือผลิต FG-CABINET-001 จำนวน 100 ตู้ให้เสร็จวันจันทร์ 28.12.2026 โดยวันนี้คือวันอังคาร 01.12.2026 ตารางนี้คือค่าที่สมมติเพิ่มเพื่อให้คำนวณได้ครบ ปฏิทินทำงานคือจันทร์ถึงศุกร์ ไม่นับวันหยุดนักขัตฤกษ์ เลขบัญชี เลขเอกสาร และราคาเป็นตัวอย่างทั้งหมด

| วัสดุ | สต็อกวันนี้ | เวลาที่ใช้ | ค่าอื่นใน material master |
|---|---|---|---|
| FG-CABINET-001 | 0 | ผลิต 2 วันทำงาน | Strategy 40 ใบขายหักออกจากแผนขาย |
| SF-FRAME-001 | 0 | ผลิต 3 วันทำงาน | |
| TG-LOCK-001 | 320 ชิ้น | ซื้อ | MRP Type `VB` สั่งเมื่อสต็อกต่ำกว่า reorder point 200 |
| PK-CARTON-001 | 0 | ผู้ขายส่งใน 7 วันปฏิทิน ตรวจรับ 1 วันทำงาน | Backflush = 1 ตัดสต็อกตอนยืนยันการผลิต |
| RM-STEEL-001 | 1,000 KG | ผู้ขายส่งใน 14 วันปฏิทิน ตรวจรับ 1 วันทำงาน | Rounding value 500 ซื้อทีละ 500 KG |

ฝ่ายจัดซื้อใช้เวลาออก PO 1 วันทำงานทุกตัว ความหมายของแต่ละช่องใน MRP view อยู่ในบทที่ 8

```flow
caption: เส้นทางเอกสารตั้งแต่แผนขายถึงปิดต้นทุน ชื่อในบรรทัดเล็กคือตารางที่เก็บ
nodes:
  - {id: pir, at: [0, 0], t: "MD61 แผนขาย", s: "PBIM, PBED", k: start}
  - {id: mrp, at: [1, 0], t: "MD02 / MD01N", s: รัน MRP, k: sap}
  - {id: plo, at: [2, 0], t: Planned order, s: PLAF, k: doc}
  - {id: ord, at: [3, 0], t: "Order 1000789", s: "AFKO, AFPO", k: pp}
  - {id: so, at: [0, 1], t: "SO 12345", s: "VBAK, VBAP", k: sd}
  - {id: pr, at: [1, 1], t: "PR 10000123", s: "EBAN เหล็ก 500 KG", k: doc}
  - {id: gr, at: [2, 1], t: "PO และรับเหล็ก", s: "บทที่ 16", k: ext}
  - {id: rel, at: [3, 1], t: Release, s: ตรวจของครบไหม, k: pp}
  - {id: set, at: [0, 2], t: Settlement, s: "KO88, CO88", k: fi}
  - {id: rec, at: [1, 2], t: "รับเข้า 101", s: "MATDOC / MSEG", k: sap}
  - {id: conf, at: [2, 2], t: CO11N, s: AFRU, k: pp}
  - {id: gi, at: [3, 2], t: "เบิก 261", s: จาก RESB, k: sap}
edges:
  - [pir, mrp]
  - [so, mrp, "", {o: r, i: l}]
  - [mrp, plo, ผลิตเอง]
  - [mrp, pr, ซื้อ]
  - [plo, ord, CO40]
  - [ord, rel]
  - [pr, gr]
  - [gr, rel, ของพร้อม]
  - [rel, gi]
  - [gi, conf]
  - [conf, rec]
  - [rec, set]
```

## ข้อมูลที่ฝ่ายผลิตต้องสร้างต่อจาก MM01

| สิ่งที่ต้องมี | T-code | ตารางหลัก | ใครทำ | ถ้าไม่มี |
|---|---|---|---|---|
| BOM | `CS01` | `MAST`, `STKO`, `STPO` | วิศวกรรม | MRP เสนอผลิตตู้ แต่ไม่เสนออะไรให้ชิ้นส่วน |
| Work center | `CR01` | `CRHD`, `CRCO` | ฝ่ายผลิตกับบัญชีต้นทุน | สร้าง routing ไม่ได้ |
| Routing | `CA01` | `MAPL`, `PLKO`, `PLPO` | วิศวกรรมการผลิต | ใบสั่งผลิตไม่มีขั้นตอน จึงคิดค่าแรงไม่ได้ |
| Production version | `C223` หรือปุ่ม ProdVersions | `MKAL` | วิศวกรรมการผลิต | S/4HANA หา BOM ไม่เจอ |

ต้องทำตามลำดับ เริ่มจาก material master ของทุกชิ้นส่วนใน plant นั้น แล้วจึงใส่ชิ้นส่วนลง BOM ได้ เมื่อมีทั้ง BOM กับ routing จึงผูกเป็น production version ได้

### BOM ด้วย CS01

BOM ของตู้มีชั้นเดียว คือชิ้นส่วนที่หยิบมาประกอบ ส่วนเหล็กอยู่ใน BOM ของโครง ถ้าใส่เหล็กไว้ใน BOM ของตู้ด้วย MRP จะสั่งเหล็กเป็นสองเท่า

เปิด `CS01` ใส่ Material, Plant และ BOM usage 1 แล้วกด Enter จะได้จอตามรูป กรอกชิ้นส่วนกับจำนวนทีละแถวแล้วกด Save

```sapgui
caption: CS01 รายการชิ้นส่วนของตู้ 1 ชิ้น
tcode: CS01
title: "Create Material BOM: General Item Overview"
menu: [BOM, Edit, Goto, Extras, Environment, System, Help]
apptb: [Subitems, New Entries, Header, Validity]
tabs: [Material, Document, General]
active: 0
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 30, ro: true}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant, n: 1}]
      - [{l: Alternative BOM, v: "1", w: 3, ro: true}, {l: BOM usage, v: "1", w: 2, ro: true, d: Production, n: 2}]
  - table:
      cols: [{h: Item, w: 5}, {h: ICt, w: 4}, {h: Component, w: 15}, {h: Component description, w: 23}, {h: Quantity, w: 9, r: true}, {h: Un, w: 4}, {h: Asm, w: 4}]
      rows:
        - ["0010", {v: L, n: 3}, SF-FRAME-001, Cabinet frame welded, {v: "1", n: 4}, PC, {cb: true, n: 5}]
        - ["0020", L, TG-LOCK-001, Cabinet lock set, "1", PC, {cb: false}]
        - ["0030", L, PK-CARTON-001, Carton box cabinet, "1", PC, {cb: false}]
status: {k: S, t: "Creating BOM for material FG-CABINET-001"}
notes:
  - "BOM เป็นของแต่ละ plant ถ้าจะใช้กับ plant อื่นด้วย ให้ผูกเพิ่มใน `CS07` เก็บที่ `MAST-WERKS`"
  - "**BOM usage** 1 คือใช้ผลิต เก็บที่ `MAST-STLAN` MRP และ costing เลือก usage ตามลำดับที่ตั้งไว้"
  - "**Item category** `STPO-POSTP` L คือของในสต็อก, N คือซื้อเข้าใบสั่งผลิตโดยตรง, T คือข้อความ"
  - "จำนวนต่อ Base quantity ที่หัว BOM `STKO-BMENG` ปกติคือ 1"
  - "**Asm** ระบบติ๊กเองเมื่อชิ้นส่วนมี BOM ของตัวเอง"
```

BOM ของ SF-FRAME-001 มีแถวเดียว คือ RM-STEEL-001 จำนวน 12 KG ต่อ 1 PC

MRP ใช้ข้อมูลจาก BOM ดังนี้

- MRP ใช้เฉพาะ BOM ที่อยู่ในช่วงวันที่ใช้ได้ มีสถานะ active และรายการที่ติ๊กว่าเกี่ยวกับการผลิต [@help-d2abce53] ถ้า BOM ยังไม่ active (`STKO-STLST`) ผลจะเหมือนไม่มี BOM
- ชิ้นส่วนทุกตัวต้องพร้อมในวันเริ่มผลิตตัวแม่ ถ้าชิ้นไหนใช้ทีหลัง ให้ใส่ Lead-time offset เป็นบวก ถ้าต้องมีก่อน ให้ใส่เป็นลบ หน่วยเป็นวันทำงาน [@help-f3abce53] เก็บที่ `STPO-NLFZT`
- ถ้าใส่ Component scrap (ของเสียเผื่อ) ทั้งใน BOM (`STPO-AUSCH`) และใน MRP 4 ระบบใช้ค่าใน BOM

### Work center กับ Routing

Work center คือเครื่องหรือกลุ่มคนที่ทำงานขั้นตอนนั้น สร้างด้วย `CR01` แต่ละ work center ผูกกับ cost center และ activity type (อัตราค่าใช้จ่ายต่อชั่วโมง) ที่ `CRCO` ชั่วโมงที่ฝ่ายผลิตยืนยันจึงคิดเป็นเงินได้

ตัวอย่างใช้ ASSY01 สำหรับประกอบและบรรจุตู้ อยู่ใต้ cost center 1010 อัตรา setup (ตั้งเครื่อง) 500 บาทต่อชั่วโมง แรงงาน 100 บาทต่อชั่วโมง ส่วนโครงผลิตที่ WELD01

```sapgui
caption: CA01 ขั้นตอนการประกอบตู้ setup 60 นาทีต่อล็อต แรงงาน 60 นาทีต่อตู้
tcode: CA01
title: "Create Routing: Operation Overview"
menu: [Routing, Edit, Goto, Details, Extras, Environment, System, Help]
apptb: [Work center, CompAlloc, Sequences, PRT, Insp. charact.]
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {l: "Grp.Count", v: "1", w: 3, ro: true}]
  - table:
      cols: [{h: OpAc, w: 5}, {h: Work ctr, w: 9}, {h: Plnt, w: 5}, {h: Ctrl, w: 5}, {h: Description, w: 18}, {h: Base qty, w: 8, r: true}, {h: UoM, w: 4}, {h: Setup, w: 6, r: true}, {h: Machine, w: 8, r: true}, {h: Labor, w: 6, r: true}]
      rows:
        - ["0010", {v: ASSY01, n: 1}, "1000", {v: PP01, n: 2}, Assemble and pack, {v: "1", n: 3}, PC, "60", "0", "60"]
notes:
  - "**Work center** `PLPO-ARBID` ชี้ไปที่ `CRHD-OBJID` กำหนดอัตราค่าแรงและกำลังการผลิต"
  - "**Control key** `PLPO-STEUS` กำหนดว่าขั้นนี้ต้องยืนยันไหม คิดต้นทุนไหม และรับของเข้าคลังอัตโนมัติไหม"
  - "**Base quantity** `PLPO-BMSCH` เวลา Machine และ Labor เป็นเวลาต่อจำนวนนี้ หน่วยเป็นนาที ส่วน Setup คิดครั้งเดียวต่อใบสั่ง"
```

งาน 100 ตู้ใช้เวลา 60 + 60 × 100 = 6,060 นาที หรือ 101 ชั่วโมงแรงงาน คิดเป็นเงิน 1 × 500 + 100 × 100 = 10,500 บาท ถ้าใส่ Base quantity เป็น 100 โดยไม่แก้เวลา ระบบจะคิดแค่ 60 + 60 = 120 นาที ค่าแรงในต้นทุนหายไปเกือบหมด และไม่มีข้อความเตือน

MRP ใช้เวลาผลิตตู้ 2 วันทำงานจาก material master แต่ใบสั่งผลิตคิดวันจาก routing กับ work center ถ้าทำงานวันละ 8 ชั่วโมง งาน 101 ชั่วโมงจะจบในสองวันได้ต้องมีคนทำพร้อมกันราว 7 คน (101 ÷ 16) จำนวนคนและสูตรเวลาตั้งที่ work center ส่วนการแบ่งงานให้ทำพร้อมกัน (split) ตั้งใน routing [@help-ca00b753] ถ้าสูตรไม่ได้คิดจำนวนคน วันในใบสั่งผลิตจะยาวกว่าแผนหลายเท่า

### Production version

Production version บอกระบบว่าผลิตวัสดุตัวนี้ใช้ BOM ใบไหนกับ routing ใบไหน และใช้ได้ในช่วงจำนวนและช่วงวันใด [@help-31c5bf53] เปิด `MM02` เลือก view MRP 4 กดปุ่ม ProdVersions แล้วเพิ่มแถวใหม่ เปิดรายละเอียดของแถวนั้นจะได้จอตามรูป

```sapgui
caption: รายละเอียด production version เปิดจาก MM02 view MRP 4 หรือ Work Scheduling
dialog:
  title: Production Version Details
  body:
    - rows:
        - [{l: Production Version, v: "0001", w: 5, n: 1}, {v: Assembly line 1, w: 26}]
    - group: Basic data
      rows:
        - [{l: Lock, v: "", w: 2, f4: true, d: Not locked}]
        - [{l: From lot size, v: "1", w: 11}, {l: To lot size, v: "99,999,999", w: 11, n: 2}]
        - [{l: Valid from, v: 01.01.2026, w: 11}, {l: Valid to, v: 31.12.9999, w: 11, n: 3}]
    - group: Planning data
      rows:
        - [{l: Detailed planning, v: "N", w: 2, f4: true, d: Routing}, {l: Group, v: "50000012", w: 9, f4: true}]
        - [{l: Group Counter, v: "1", w: 3}]
    - group: Bill of material
      rows:
        - [{l: Alternative BOM, v: "1", w: 3, f4: true, n: 4}, {l: BOM usage, v: "1", w: 2, f4: true}]
    - group: Miscellaneous data
      rows:
        - [{l: "Receiv. stor. loc.", v: FG01, w: 5, f4: true, n: 5}]
  buttons: [{t: Continue, ok: true}, Check, {t: Cancel, cancel: true}]
notes:
  - "เลขและชื่อ version `MKAL-VERID`, `MKAL-TEXT1`"
  - "ช่วงจำนวน `MKAL-BSTMI`, `MKAL-BSTMA` ใบสั่งที่จำนวนอยู่นอกช่วงนี้จะไม่ใช้ version นี้"
  - "ช่วงวันที่ `MKAL-ADATU`, `MKAL-BDATU` พอหมดอายุ MRP จะเลือก version นี้ไม่ได้"
  - "`MKAL-STLAL`, `MKAL-STLAN` ต้องตรงกับ BOM ที่สร้างไว้"
  - "คลังรับของ `MKAL-ALORT` กรอกครบแล้วกด Check ให้ระบบตรวจว่า BOM และ routing มีจริงในช่วงนั้น"
```

สร้างครบแล้ว เปิด `CS12` เพื่อดูโครงสร้างทุกชั้นของตู้ ถ้าอยากรู้ว่าเหล็กใช้ในอะไรบ้าง เปิด `CS15`

::: s4 ใน S/4HANA ต้องมี production version เสมอ
MRP ใน ECC เลือก BOM ตามจำนวนหรือวันที่ได้ ส่วน S/4HANA บังคับให้มี production version ที่ยังใช้ได้ ถ้าไม่มีจะขึ้น exception 52 "No BOM selected" [@help-3138697806] ถ้าย้ายจาก ECC มา SAP มี report สร้าง version จาก BOM และ routing เดิมให้ทีละมาก (ค้นใน `SE38` ด้วย CS_BOM*MIGRATION*) แล้วตรวจผลใน `MM03` หรือ `C223` [@help-7616dd56] ให้ทำงานนี้ก่อนรัน MRP รอบแรก
:::

## ใส่แผนด้วย MD61

แผนขายที่ใส่ใน `MD61` เรียกว่า planned independent requirements หรือ PIR ใช้บอก MRP ว่าต้องมีตู้กี่ตู้ในวันไหน

1. เปิด `MD61` ใส่ Material, Plant, Version และช่วงวันที่จะวางแผน แล้วกด Enter
2. ในตาราง ใส่จำนวนใต้ช่องวันที่ต้องการ แล้วกด Save
3. เปิด `MD04` ของตู้ ถ้ายังไม่มีใบขายมาหักแผน จะเห็นบรรทัด IndReq จำนวน 100 วันที่ 28.12.2026

| ช่อง | ตัวอย่าง | ความหมายและที่เก็บ |
|---|---|---|
| Material, Plant | FG-CABINET-001, 1000 | วัสดุต้องมี MRP view ของ plant นี้แล้ว หัวแผนเก็บที่ `PBIM` |
| Version | 00 ติ๊ก Active | MRP คิดเฉพาะ version ที่ active (`PBIM-VERVS`) |
| Planning period | D 28.12.2026 | D คือแผนรายวัน วันที่ต้องมีของเก็บที่ `PBED-PDATU` |
| Planned quantity | 100 | จำนวนที่ต้องการ `PBED-PLNMG` |
| Requirements type | VSF | ระบบหาให้จาก strategy 40 [@help-9c22bf53] |

ถ้าใส่แผนเป็นเดือน ปกติระบบถือว่าต้องมีของครบตั้งแต่วันทำงานแรกของเดือน เหมือนกับ forecast รายเดือน [@help-5f97b653] แผนเดือนมกราคม 400 ตู้จึงแปลว่าต้องเสร็จทั้งหมดต้นเดือน ถ้าต้องการสัปดาห์ละ 100 ให้แตกเป็นรายสัปดาห์ตอนกรอก

เมื่อมีใบขายจริง ระบบหักใบขายออกจากแผน เรียกว่า consumption (บทที่ 8) SO 12345 จำนวน 100 ตู้หักแผนหมดพอดี ความต้องการรวมจึงยังเป็น 100 ไม่กลายเป็น 200 และเมื่อส่งของออก PIR จะลดลงตามยอดที่ส่ง ยอดที่ถูกหักแล้วอยู่ที่ `PBED-ENTMG` ยอดที่วางไว้เดิมอยู่ที่ `PBED-UPLMG`

## รัน MRP

การรัน MRP คือให้ระบบเทียบความต้องการกับสต็อกและของที่กำลังจะเข้า แล้วเสนอส่วนที่ขาดเป็น **planned order** (ข้อเสนอผลิตหรือซื้อ) หรือเป็น PR ให้ลองทีละตัวด้วย `MD02` ก่อน ส่วนการรันทั้ง plant เป็นงานประจำของฝ่ายวางแผนหรือ job

1. เปิด `MD02` ใส่ Material, MRP Area และ Plant แล้วตั้งค่าตามรูป
2. กด Enter ระบบขึ้น "Please check input parameters" ให้ตรวจค่าอีกครั้ง แล้วกด Enter อีกครั้งเพื่อรัน
3. ระบบแสดงผลของตู้และชิ้นส่วนทีละตัว ตรวจแล้วกด Save ถ้าออกโดยไม่ Save ข้อเสนอจะไม่ถูกบันทึก
4. เปิด `MD04` ดูว่ามี planned order หรือ PR ขึ้นตามที่คิดไว้

| T-code | วางแผนอะไร | ใช้เมื่อ |
|---|---|---|
| `MD02` | วัสดุตัวเดียว ทุกชั้นของ BOM | ทดสอบ หรือลูกค้าเร่ง |
| `MD03` | วัสดุตัวเดียว ชั้นเดียว | แก้เฉพาะตัว ไม่ให้กระทบชิ้นส่วน |
| `MD01`, `MDBT` | ทั้ง plant (`MD01` รันจากหน้าจอ `MDBT` ตั้งเป็น job) | รอบประจำใน ECC |
| `MD41`, `MD40` | MPS (`MD41` ตัวเดียวทุกชั้น `MD40` ทั้ง plant) | วัสดุสำคัญที่ MRP Type ขึ้นต้นด้วย M |
| `MD01N` | MRP Live ทั้ง plant หรือเลือกวัสดุ | รอบประจำใน S/4HANA |

```sapgui
caption: MD02 ของตู้ ต้องกด Enter สองครั้งระบบจึงรันจริง
tcode: MD02
title: "Single-Item, Multi-Level"
menu: [MRP, Goto, Settings, System, Help]
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, f4: true, n: 1}]
      - [{l: MRP Area, v: "1000", w: 10, f4: true}, {l: Plant, v: "1000", w: 5, f4: true}]
  - group: MRP control parameters
    rows:
      - [{l: Processing key, v: NETCH, w: 6, f4: true, d: Net change in total horizon, n: 2}]
      - [{l: "Create Purchase Req.", v: "1", w: 2, f4: true, d: Purchase requisitions, n: 3}]
      - [{l: "SA deliv. sched. lines", v: "3", w: 2, f4: true, d: Schedule lines}]
      - [{l: Create MRP list, v: "1", w: 2, f4: true, d: MRP list}]
      - [{l: Planning mode, v: "1", w: 2, f4: true, d: Adapt planning data (normal mode), n: 4}]
      - [{l: Scheduling, v: "1", w: 2, f4: true, d: Determination of basic dates, n: 5}]
  - group: Process control parameters
    rows:
      - [{cb: false, l: Also plan unchanged components, n: 6}]
      - [{cb: true, l: Display results before they are saved, n: 7}]
      - [{cb: false, l: Display material list}, {cb: false, l: Simulation mode}]
status: {k: W, t: Please check input parameters}
notes:
  - "ใส่ตู้ซึ่งเป็นตัวแม่ ระบบวางแผนชิ้นส่วนต่อให้ทีละชั้น"
  - "`NETCH` วางแผนเฉพาะตัวที่มีการเปลี่ยนแปลง, `NEUPL` วางแผนใหม่ทั้งหมด (regenerative)"
  - "ของที่ซื้อจะให้ออกเป็นอะไร 1 คือ PR ทันที, 2 คือ PR เฉพาะที่ใกล้ถึงวัน, 3 คือ planned order ก่อน"
  - "1 ปรับจากแผนเดิม, 2 แตก BOM ใหม่, 3 ลบแผนเดิมแล้วสร้างใหม่ ข้อเสนอที่ firmed (ล็อกไม่ให้ MRP แก้) ไม่ถูกลบ"
  - "1 คิดวันจาก material master, 2 คิดละเอียดจาก routing และจองกำลังผลิต"
  - "ติ๊กเมื่ออยากคำนวณชิ้นส่วนซ้ำแม้ไม่มีอะไรเปลี่ยน"
  - "ให้ดูผลก่อนบันทึก ควรติ๊กไว้เมื่อเรียนหรือทดสอบ"
```

ถ้าผลรันไม่ตรงกับที่คิด ให้ตรวจสี่เรื่องนี้

- ระบบจดว่าวัสดุไหนต้องวางแผนไว้ใน **planning file** วัสดุเข้าไฟล์นี้เมื่อสร้าง MRP view ที่มี MRP Type ใช้ได้ [@help-9b97b653] และถูกทำเครื่องหมายให้วางแผนใหม่เมื่อสต็อก ใบสั่ง หรือ MRP view เปลี่ยน
- ถ้าแก้ customizing ระบบไม่ทำเครื่องหมายให้ ต้องรันแบบ regenerative หรือเพิ่มวัสดุเองด้วย `MD20` [@help-a197b653]
- Planning mode มีทั้งบนจอและใน planning file ระบบใช้ค่าที่มากกว่า [@help-4698b653] อย่าตั้งเป็น 3 ทุกคืน เพราะแผนที่คนวางแผนปรับไว้แต่ยังไม่ได้ firm จะถูกลบ
- ตัวเลือกออก PR ใน `MD01` ถูกแทนด้วยค่าใน MRP group ถ้าตั้งไว้ แต่ `MD02` ใช้ค่าบนจออย่างเดียว [@help-4398b653] รันสองแบบจึงอาจได้เอกสารคนละชนิด

::: s4 MRP Live เปลี่ยนอะไรบ้าง
`MD01N` อ่านและคำนวณในฐานข้อมูล ผู้ใช้จะเห็นความต่างสี่เรื่อง [@help-1d4ee551]

- ของที่ซื้อออกเป็น PR เสมอ ไม่ออกเป็น planned order
- ไม่สร้าง MRP list ให้ `MD05` ต้องดูที่ `MD04`
- ไม่มีตัวเลือก planning horizon
- ข้อเสนอที่ยังไม่ได้ firm ถ้าจำนวนหรือวันเปลี่ยน ระบบลบแล้วสร้างใบใหม่ เลข PR จึงเปลี่ยนบ่อย อย่าส่งเลข PR ให้คนอื่นใช้อ้างก่อน firm

MRP Live ไม่เรียก BAdI เดิมของ MRP ทีม ABAP ต้องตรวจโปรแกรมก่อนย้าย
:::

## คำนวณทีละชั้น: 100 ตู้ต้องใช้อะไรบ้าง

MRP เริ่มที่ตู้ก่อน แล้ววางแผนทีละชั้นลงไปตาม low-level code ซึ่งคือชั้นล่างสุดที่วัสดุนั้นอยู่ใน BOM ต่าง ๆ วัสดุที่ใช้หลายชั้นจึงถูกวางแผนครั้งเดียวที่ชั้นล่างสุด หลังรวมความต้องการครบแล้ว [@help-a797b653]

```flow
caption: วันเริ่มผลิตของชั้นบน คือวันที่ชิ้นส่วนชั้นล่างต้องพร้อม
nodes:
  - {id: a, at: [0, 0], t: "แผน 100 ตู้", s: "จันทร์ 28.12", k: start}
  - {id: b, at: [1, 0], t: "FG 100 PC", s: "ผลิต 24.12 ถึง 28.12", k: pp}
  - {id: c, at: [2, 0], t: "SF 100 PC", s: "ผลิต 21.12 ถึง 24.12", k: pp}
  - {id: d, at: [3, 0], t: "เหล็ก 1,200 KG", s: "มี 1,000 ขาด 200", k: sap}
  - {id: e, at: [2, 1], t: "LOCK 100 PC", s: "VB ไม่วางแผนล่วงหน้า", k: warn}
  - {id: g, at: [3, 1], t: "PR 500 KG", s: "ปล่อย 03.12 ถึง 18.12", k: doc}
  - {id: f, at: [2, 2], t: "CARTON 100 PC", s: "ต้องใช้ 24.12", k: sap}
  - {id: h, at: [3, 2], t: "PR 100 PC", s: "ปล่อย 15.12 ถึง 23.12", k: doc}
edges:
  - [a, b]
  - [b, c, "x 1"]
  - [b, e, "x 1", {o: r, i: l}]
  - [b, f, "x 1", {o: r, i: l}]
  - [c, d, "x 12 KG"]
  - [d, g, ปัด 500]
  - [f, h]
```

ในตารางนี้ `EX` คือ lot size แบบเสนอเท่าที่ขาดพอดี

| ชั้น | วัสดุ | ต้องใช้ | วันที่ต้องมี | มีอยู่ | ขาด | Lot size | ข้อเสนอ | วันเริ่มถึงวันเสร็จ |
|---|---|---|---|---|---|---|---|---|
| 0 | FG-CABINET-001 | 100 PC | 28.12 | 0 | 100 | `EX` | Planned order 100 | 24.12 ถึง 28.12 |
| 1 | SF-FRAME-001 | 100 PC | 24.12 | 0 | 100 | `EX` | Planned order 100 | 21.12 ถึง 24.12 |
| 1 | PK-CARTON-001 | 100 PC | 24.12 | 0 | 100 | `EX` | PR 100 | เริ่มทำ PO 15.12 ของถึง 23.12 |
| 1 | TG-LOCK-001 | 100 PC | 24.12 | 320 | ไม่ใช้คิด | ตาม reorder point | ไม่มี เพราะสต็อกยังเกิน 200 | |
| 2 | RM-STEEL-001 | 1,200 KG | 21.12 | 1,000 | 200 | `EX` ปัดขึ้น 500 | PR **500 KG** | เริ่มทำ PO 03.12 ของถึง 18.12 |

วันที่ในตารางคิดย้อนจากวันส่งดังนี้ ฝ่ายจัดซื้อใช้เวลาออก PO 1 วันทำงานทุกตัว

1. ตู้ต้องเสร็จจันทร์ 28.12 ผลิต 2 วันทำงาน นับย้อนผ่านศุกร์ 25.12 จึงต้องเริ่มพฤหัส 24.12
2. โครงต้องพร้อมวันที่ 24.12 ผลิต 3 วันทำงาน จึงต้องเริ่มจันทร์ 21.12 หน้างานทำวันที่ 21, 22 และ 23
3. เหล็ก 100 × 12 = 1,200 KG ต้องพร้อมวันที่ 21.12 มีอยู่ 1,000 ขาด 200 ปัดขึ้นเป็น 500
4. เหล็กใช้เวลาตรวจรับ 1 วันทำงาน ของต้องถึงศุกร์ 18.12 ผู้ขายใช้ 14 วันปฏิทิน ต้องส่ง PO ศุกร์ 04.12 ฝ่ายจัดซื้อใช้ 1 วัน จึงต้องเริ่มพฤหัส 03.12

วันที่เหล่านี้เป็นวันที่ช้าที่สุดที่ยังทัน ในเรื่องนี้จัดซื้อแปลง PR เป็น PO 4500001234 ตั้งแต่วันที่ 01.12 เหล็กจึงเข้าวันที่ 15.12 ก่อนกำหนดสามวัน

เส้นทางที่ยาวที่สุดใช้ 17 วันทำงาน ถ้าลูกค้าสั่งวันนี้แล้วขอของก่อน 24.12 ระบบคิดย้อนแล้ววันเริ่มจะอยู่ในอดีต จึงเปลี่ยนไปคิดเดินหน้าจากวันนี้ และขึ้น exception (ข้อความเตือนของ MRP) ให้คนวางแผนตัดสินใจ

กุญแจล็อกต้องระวังเป็นพิเศษ เพราะ `VB` ไม่ดูว่าอนาคตต้องใช้ 100 ชิ้น ดูแค่ว่าสต็อกต่ำกว่าจุดสั่งหรือยัง เบิกแล้วเหลือ 220 ยังไม่ต่ำกว่า 200 จึงไม่สั่ง ถ้าวันนี้เหลือแค่ 90 ชิ้นและตั้ง reorder point ผิดเป็น 50 ระบบจะไม่เตือนจนถึงวันประกอบ ชิ้นส่วนที่ขาดแล้วต้องหยุดผลิต ควรตั้งเป็น `PD` ถ้ายังใช้ `VB` ต้องทบทวน reorder point เป็นประจำ

::: tip ตรวจผล MRP ด้วยการคิดมือ
จำนวนที่ขาด = ต้องใช้ + safety stock − สต็อก − ของที่จะเข้า จากนั้นบวก scrap แล้วปัดตาม rounding value เช่น ทำ 200 ตู้ ใช้เหล็ก 2,400 − 1,000 = 1,400 ปัดเป็น 1,500 KG ถ้า MRP ให้เลขอื่น ให้ย้อนดูค่าใน MRP view กับ BOM ว่ามีช่องไหนที่ยังไม่ได้นับ
:::

## อ่านจอ MD04

`MD04` เป็นจอที่คนวางแผนใช้มากที่สุด เปิดแล้วใส่ Material กับ Plant แล้วกด Enter ให้อ่านจากบนลงล่างตามวันที่ คอลัมน์ขวาสุดคือยอดที่เหลือหลังรับหรือใช้แต่ละรายการ จอนี้คำนวณสดทุกครั้งที่เปิด ส่วน MRP list ใน `MD05` เป็นผลที่เก็บไว้ ณ ตอนที่รัน [@help-0819ba53]

```sapgui
caption: MD04 ของเหล็กหลังรัน MRP ยอดไม่ติดลบเพราะมี PR 500 KG
tcode: MD04
title: "Stock/Requirements List as of 08:30 hrs"
menu: [List, Edit, Goto, Settings, Environment, System, Help]
apptb: [Show Overview Tree, Refresh, Order Report]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 30, ro: true}]
      - [{l: MRP Area, v: "1000", w: 10, ro: true, d: Rayong Plant}]
      - [{l: Plant, v: "1000", w: 5, ro: true}, {l: MRP Type, v: PD, w: 3, ro: true, n: 1}]
      - [{l: Material Type, v: ROH, w: 5, ro: true}, {l: Unit, v: KG, w: 4, ro: true}]
  - table:
      cols: [{h: Date, w: 11}, {h: MRP element, w: 11}, {h: MRP element data, w: 20}, {h: Resch. date, w: 11}, {h: Ex, w: 4}, {h: Receipt/Reqmt, w: 13, r: true}, {h: Available Qty, w: 13, r: true}]
      rows:
        - [01.12.2026, {v: Stock, n: 2}, "", "", "", "", "1,000"]
        - {c: [21.12.2026, {v: PurRqs, n: 3}, "0010000123/00010", "", {v: "", n: 4}, "500", "1,500"], sel: true}
        - [21.12.2026, {v: DepReq, n: 5}, SF-FRAME-001, "", "", "1,200-", {v: "300", n: 6}]
notes:
  - "ดู MRP Type ก่อน ถ้าเป็น `VB` ความต้องการในจอจะไม่ถูกนำไปคิด ถ้าเป็น `ND` ระบบไม่วางแผนให้"
  - "สต็อกที่ MRP นับว่าใช้ได้ อาจน้อยกว่าของทั้งหมดในคลัง"
  - "PR แสดงวันที่ของพร้อมใช้คือ 21.12 รวมเวลาตรวจรับแล้ว ผู้ขายต้องส่งวันที่ 18.12"
  - "**Ex** เลข exception ถ้ามี ให้ดับเบิลคลิกที่ตัวเลขเพื่ออ่านข้อความในแถบล่าง"
  - "ความต้องการจาก BOM ของโครง ดับเบิลคลิกเพื่อไล่ขึ้นไปหาต้นเหตุ"
  - "ถ้าคอลัมน์นี้ติดลบ แปลว่าของขาดในวันนั้น"
```

ของที่ซื้อดูได้สองวัน กดปุ่ม GR จะเห็นวันที่ของมาถึง กดปุ่ม AV จะเห็นวันที่พร้อมใช้หลังบวกเวลาตรวจรับ [@help-7f98b653] ภาพนี้ใช้ AV จึงเห็น 21.12 ถ้ากด GR จะเห็น 18.12 ตรงกับใน PR

ชื่อย่อในคอลัมน์ MRP element ต่างกันได้เล็กน้อยตาม release ตัวที่เจอบ่อยมีดังนี้ [@help-7859921c]

| MRP element | คืออะไร | ตาราง |
|---|---|---|
| Stock, SafeSt | สต็อกตั้งต้น และแถวที่กัน safety stock ออก | `MARD` |
| IndReq | แผนขาย (PIR) จาก `MD61` | `PBED` |
| Order (CusOrd) | ใบขาย | `VBBE` |
| PlOrd. (PldOrd) | planned order ข้อเสนอของ MRP | `PLAF` |
| PurRqs, POitem | PR และ PO ที่ยังรับไม่ครบ | `EBAN`, `EKPO` |
| PrdOrd | ใบสั่งผลิตที่ยังรับเข้าคลังไม่ครบ | `AFPO` |
| DepReq | ชิ้นส่วนที่ต้องใช้ตาม planned order | `RESB` |
| OrdRes | ชิ้นส่วนที่ต้องใช้ตามใบสั่งผลิต | `RESB` |

Exception message คือเรื่องที่ MRP ขอให้คนตัดสินใจ ระบบไม่แก้ PO หรือใบสั่งผลิตที่ firmed แล้วให้เอง [@help-0a98b653] เลขในระบบมาตรฐานที่ต้องรู้ก่อนมีห้าตัว สองตัวแรกเป็นเรื่องวันที่ไม่ตรงกับความต้องการ [@help-3138697863]

| เลข | ข้อความ | แปลว่า | ต้องทำอะไร |
|---|---|---|---|
| 10 | Bring process forward | มีของกำลังจะเข้า แต่ช้ากว่าวันที่ต้องใช้ | ขอผู้ขายหรือฝ่ายผลิตให้เร็วขึ้น แล้วแก้วันในเอกสาร |
| 15 | Postpone process | ของจะเข้าเร็วกว่าวันที่ต้องใช้ | เลื่อนออกถ้าทำได้ จะได้ไม่เก็บสต็อกนาน |
| 20 | Cancel process | ไม่มีความต้องการใช้ของนี้แล้ว | ตรวจว่ายกเลิกได้ไหม แล้วยกเลิกหรือลดจำนวน |
| 52 | No BOM selected | หา BOM หรือ production version ที่ใช้ได้ไม่เจอ | สร้างหรือต่ออายุ แล้วรัน MRP ใหม่ |
| 53 | No BOM explosion due to missing configuration | วัสดุแบบเลือกสเปกได้ (configurable) ยังไม่ได้เลือกสเปก [@help-3138697806] | ใส่ configuration ให้ครบ แล้วรัน MRP ใหม่ |

ระหว่างรอคนแก้วัน ระบบถือว่าของที่อยู่ใน rescheduling horizon (ช่วงเวลาที่ยอมให้เลื่อนเข้า) จะมาทัน และเสนอใบใหม่เฉพาะส่วนที่ยังขาด [@help-0a98b653] ถ้าไม่มีใครทำตามข้อความเลข 10 ของจะขาดจริงโดยไม่มีข้อเสนอซื้อเพิ่ม

## เปลี่ยน planned order เป็นใบสั่งผลิต

Planned order เป็นแค่ข้อเสนอ ยังเบิกของไม่ได้และยังไม่มีต้นทุน ต้องแปลงเป็นใบสั่งผลิต (production order) ก่อน

1. เปิด `CO40` ใส่เลข planned order แล้วกด Enter หรือดับเบิลคลิกบรรทัด PlOrd. ใน `MD04` แล้วเลือกแปลงจากตรงนั้น
2. ตรวจจำนวนและวันที่ในจอตามรูป
3. กด Release Order สถานะเปลี่ยนจาก CRTD เป็น REL จึงเริ่มเบิกของได้
4. กด Save แถบล่างขึ้น `CO 100` "Order number 1000789 saved"

ถ้ามีหลายใบใช้ `CO41` ซึ่งแปลงทีละหลายใบและเสนอ order type จาก production scheduling profile ให้ [@help-9d01b753] ส่วน `CO01` ใช้สร้างใบสั่งผลิตเองโดยไม่ผ่านแผน โจทย์นี้ได้ใบสั่งผลิตสองใบ คือโครง 1000788 กับตู้ 1000789

```sapgui
caption: ใบสั่งผลิตตู้ที่แปลงจาก planned order ก่อนปล่อย วันและจำนวนมาจาก MRP
tcode: CO40
title: "Production Order Create: Header"
menu: [Order, Edit, Goto, Functions, Environment, System, Help]
apptb: [{t: Release Order, n: 1}, Schedule, Material Availability, Operation Overview, Component Overview]
tabs: [General, Assignment, Goods Receipt, Control, Dates/Qties]
active: 0
body:
  - rows:
      - [{l: Order, v: "%00000000001", w: 13, ro: true}, {l: Type, v: PP01, w: 5, ro: true, n: 2}]
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {l: Plant, v: "1000", w: 5, ro: true}]
      - [{l: Status, v: "CRTD MANC SETC", w: 28, ro: true, n: 3}]
  - group: Quantities
    rows:
      - [{l: Total Qty, v: "100", w: 13, d: PC}, {l: Scrap Portion, v: "0", w: 8}]
      - [{l: Delivered, v: "0", w: 13, ro: true}, {l: "Short/Exc. Rcpt", v: "0", w: 8, ro: true}]
  - group: Dates
    table:
      cols: [{h: "", w: 10}, {h: Basic Dates, w: 14}, {h: Scheduled, w: 14}, {h: Confirmed, w: 14}]
      rows:
        - [End, 28.12.2026, {v: 28.12.2026, n: 4}, ""]
        - [Start, 24.12.2026, 24.12.2026, ""]
  - group: Scheduling
    rows:
      - [{l: Type, v: Backwards, w: 16, f4: true}, {l: Reduction, v: "", w: 12}]
  - group: Floats
    rows:
      - [{l: "Sched. Margin Key", v: "000", w: 4, n: 5}, {l: Release Period, v: "", w: 4, d: Workdays}]
notes:
  - "**Release Order** ปล่อยใบสั่ง ถ้ายังไม่กดปุ่มนี้จะเบิกหรือยืนยันไม่ได้"
  - "**Order type** กำหนดช่วงเลข การตรวจของ และวิธีปิดต้นทุน ตั้งที่ `OPJH` ค่าต่อ plant ตั้งที่ `OPL8`"
  - "CRTD สร้างแล้ว, MANC ยังไม่ตรวจว่าของครบไหม, SETC มีกติกาโอนผลต่าง (settlement rule) แล้ว"
  - "วันที่คิดจาก routing ถ้าห่างจาก Basic Dates มาก แปลว่า In-house production time ใน material master ไม่ตรงจริง"
  - "มาจาก `MARC-FHORI` เวลาเผื่อก่อนและหลังผลิต"
```

เลขในช่อง Order เป็นเลขชั่วคราวจนกว่าจะ Save

ตอนสร้างใบสั่งผลิต ระบบคัดลอก BOM เป็นรายการชิ้นส่วนใน `RESB` และคัดลอก routing เป็นขั้นตอนใน `AFVC` ถ้าแก้ BOM ใน `CS02` ทีหลัง ใบที่สร้างไปแล้วจะไม่เปลี่ยนตาม ต้องสั่งอ่าน master data ใหม่ใน `CO02` หรือแก้ในใบนั้น

สถานะบนใบบอกว่าทำอะไรต่อได้

| สถานะ | แปลว่า | ทำอะไรได้ |
|---|---|---|
| CRTD | สร้างแล้ว | แก้จำนวน แก้วัน แต่ยังเบิก ยืนยัน หรือพิมพ์เอกสารหน้างานไม่ได้ [@help-2f03b753] |
| REL | ปล่อยแล้ว | เบิก ยืนยัน และรับของได้ |
| PCNF / CNF | ยืนยันบางส่วน / ยืนยันครบ | CNF ยังรับของเพิ่มได้ ถ้ายังรับเข้าคลังไม่ครบ |
| PDLV / DLV | รับเข้าคลังบางส่วน / ครบ [@help-32b7021b] | เมื่อเป็น DLV สิ้นงวดจึงคิดผลต่างได้ ก่อนหน้านั้นนับเป็นงานระหว่างทำ (WIP) [@help-e9e31453] |
| TECO | ปิดทางเทคนิค คือไม่ผลิตต่อแล้ว | reservation ถูกลบและ MRP ไม่นับใบนี้ แต่ยังลงเบิกหรือยืนยันที่ลืมได้ [@help-2801b753] |
| CLSD | ปิดบัญชี | ลงต้นทุนเพิ่มไม่ได้แล้ว ปิดได้เมื่อยอดใบสั่งเป็นศูนย์ [@help-daffb753] |

ตอนปล่อย ระบบตรวจว่าชิ้นส่วนครบหรือไม่ ตาม Availability check ใน material master และค่าของ order type (`OPJK`) ดูรายการที่ขาดได้ใน `CO24` ส่วนจะยอมให้ปล่อยทั้งที่ของขาดหรือไม่ ขึ้นกับ customizing

ใบที่ผลิตจบแล้วต้องปิดด้วย TECO ใน `CO02` ถ้าลืม ชิ้นส่วนที่ค้างยังนับเป็นความต้องการ MRP จึงเสนอซื้อเกิน

## เบิกชิ้นส่วนด้วย 261

ใบสั่งผลิตสร้าง reservation (ใบจอง) ให้ชิ้นส่วนทุกตัว เมื่อปล่อยใบแล้ว คลังเบิกได้ตามนี้

1. เปิด `MIGO` เลือก Goods Issue กับ Order ใส่เลขใบสั่งผลิต 1000788 แล้วกด Enter
2. ระบบดึงชิ้นส่วนมาพร้อม movement type 261 ยกเว้น bulk material (ของสิ้นเปลืองที่ไม่ตัดตามใบสั่ง) กับตัวที่ตั้ง backflush [@help-c803b753]
3. แก้จำนวนให้ตรงกับที่หยิบจริง ติ๊ก OK กด Check แล้วกด Post

ถ้าต้องหยิบหลายใบพร้อมกัน ใช้ picking list ใน `CO27`

อย่าเบิกของเข้าผลิตด้วย 201 เข้า cost center เพราะของออกจากคลังจริง แต่ต้นทุนไม่เข้าใบสั่งผลิต และ reservation ยังค้างอยู่ MRP จึงสั่งซื้อซ้ำ

### Backflush: ระบบตัดสต็อกให้ตอนยืนยัน

Backflush คือให้ระบบลง 261 เองตอนยืนยันการผลิต คลังไม่ต้องคีย์เบิก เหมาะกับของราคาถูกที่ใช้ตามสัดส่วนแน่นอน เช่น กล่อง ตั้งได้สามที่

| ตั้งที่ | ค่าที่ตั้ง | มีผลกับ |
|---|---|---|
| Material master `MARC-RGEKZ` | 1 ตัดทุกครั้ง, 2 ให้ work center ตัดสิน, ว่าง ไม่ตัด | วัสดุตัวนี้ทุกใบสั่งผลิต |
| Work center `CRHD-RGEKZ` | ติ๊ก | เฉพาะวัสดุที่ตั้งเป็น 2 |
| Routing หน้า component allocation | ติ๊ก | ชิ้นส่วนนั้นใน routing นี้ ไม่ว่าอีกสองที่ตั้งอะไร [@help-1604b753] |

ถ้าตอนยืนยันสต็อกไม่พอหรือไม่ได้ใส่ Prod. stor. location ปกติใบยืนยันผ่าน แต่การเบิกจะค้างอยู่ใน `COGI` ซึ่งเป็นรายการตัดสต็อกที่ไม่สำเร็จ สต็อกในระบบจึงสูงกว่าของจริงจนกว่าจะมีคนแก้ ควรมีคนรับผิดชอบเปิด `COGI` ทุกวันก่อนรัน MRP

## ยืนยันการผลิตและรับเข้า 101

เมื่อหน้างานทำเสร็จ ให้บันทึกจำนวนของดีและเวลาที่ใช้ใน `CO11N` เรียกว่ายืนยันการผลิต (confirmation)

1. เปิด `CO11N` ใส่เลขใบสั่งผลิตกับขั้นตอน 0010 แล้วกด Enter
2. ใส่ Yield คือจำนวนของดีรอบนี้ Scrap ถ้ามีของเสีย และเวลาที่ใช้จริง
3. เลือก Final confirmation ถ้าขั้นนี้จบแล้ว หรือ Partial ถ้ายังทำต่อ
4. กด Goods Movements เพื่อดูว่าระบบจะตัดและรับอะไร แล้วกด Save แถบล่างต้องบอกว่า failed: 0

```sapgui
caption: CO11N ยืนยันงวดสุดท้าย 90 ตู้ต่อจากงวดแรก 10 ตู้ ระบบตัดกล่องและรับตู้เข้าคลังให้เลย
tcode: CO11N
title: Enter Time Ticket for Production Order
menu: [Confirmation, Edit, Goto, Extras, Environment, System, Help]
apptb: [{t: Goods Movements, n: 6}, Actual Data, Order Info]
body:
  - rows:
      - [{l: Confirmation, v: "", w: 11, f4: true}, {l: Material, v: FG-CABINET-001, w: 18, ro: true}]
      - [{l: Order, v: "1000789", w: 13, f4: true, n: 1}, {v: Steel cabinet 2 doors, w: 30, ro: true}]
      - [{l: "Oper./Activity", v: "0010", w: 5, f4: true, n: 2}, {l: Sequence, v: "0", w: 3}]
      - [{l: "Confirm. type", v: Final confirmation, w: 22, f4: true, n: 3}, {cb: true, l: Clear open reservations, n: 4}]
  - table:
      cols: [{h: "", w: 16}, {h: Curr. t. be conf., w: 16, r: true}, {h: Unit, w: 5}, {h: Confirmed to date, w: 17, r: true}, {h: Planned t. be conf., w: 18, r: true}]
      rows:
        - [Yield, {v: "90", n: 5}, PC, "10", "100"]
        - [Scrap, "0", PC, "0", "0"]
        - [Rework, "0", "", "0", ""]
        - [Setup, "0", MIN, "60", "60"]
        - [Labor, "5,400", MIN, "600", "6,000"]
  - group: Time
    rows:
      - [{l: Posting Date, v: 28.12.2026, w: 11}, {l: Personnel no., v: "", w: 9, f4: true}]
status: {k: S, t: "Confirmation saved (Goods movements: 2, failed: 0)"}
notes:
  - "เลขใบสั่งผลิต ถ้ายังไม่ปล่อยจะยืนยันไม่ได้"
  - "ขั้นตอนที่ยืนยัน ตู้มีขั้นเดียวคือ 0010 จึงเป็นขั้นที่ตั้งให้รับของอัตโนมัติ"
  - "**Final confirmation** บอกว่าขั้นนี้จบแล้ว ถ้ายังทำต่อให้ใช้ Partial"
  - "ล้าง reservation ที่ค้าง MRP จะไม่นับชิ้นส่วนที่ไม่ได้เบิกเป็นความต้องการอีก"
  - "จำนวนของดีรอบนี้ `AFRU-LMNGA` ส่วนเวลาให้ใส่ที่ใช้จริง แรงงานเกินแผนทุก 15 นาทีทำให้ต้นทุนเพิ่ม 25 บาท"
  - "เปิดดูก่อน Save ว่าระบบจะตัดอะไร รับอะไร เข้าคลังไหน"
```

รอบนี้ระบบลงของสองรายการ คือตัด PK-CARTON-001 จำนวน 90 ด้วย 261 (backflush) และรับ FG-CABINET-001 จำนวน 90 ด้วย 101 โครงกับกุญแจล็อกไม่อยู่ในนี้ เพราะคลังเบิกด้วย `MIGO` ไปแล้ว ส่วน setup 60 นาทีลงไว้ในงวดแรก 10 ตู้ทั้งหมด รอบนี้จึงเป็นศูนย์

การรับของอัตโนมัติเปิดได้สองทาง คือที่ control key ของขั้นตอน หรือที่ production scheduling profile ใน Work Scheduling view และทำได้แค่ขั้นตอนเดียวต่อใบ [@help-e003b753] ถ้าไม่ได้เปิด คลังรับเองใน `MIGO` โดยเลือก Goods Receipt กับ Order แล้วใช้ 101

คลังที่รับเข้า ระบบดูจาก production version ก่อน ถ้าไม่มีจึงดู Prod. stor. location ใน material master [@help-2e98b653] ส่วนรับเกินได้ไม่เกิน Overdelivery tolerance (บทที่ 8)

ถ้ายืนยันผิด ให้ยกเลิกด้วย `CO13` ระบบกลับรายการของชิ้นส่วนที่ตัดไปให้ด้วย [@help-17755d86] อย่าลงแค่ 102 เพราะจะคืนเฉพาะตู้ ชั่วโมงแรงงานและชิ้นส่วนที่ backflush ไปแล้วไม่กลับ

## บัญชีของใบสั่งผลิต

ตารางนี้ใช้เส้นเวลาหลักของเล่ม invoice เข้าวันที่ 17 แล้วจึงเบิกเหล็กวันที่ 21 ตอนเบิกมีเหล็ก 1,500 KG มูลค่า 69,500 หรือ 46.33 ต่อ KG ส่วนกรณีที่เบิกก่อน invoice เข้า บทที่ 18 คำนวณเทียบไว้ให้แล้ว

| ใบสั่ง | เหตุการณ์ | เดบิต | เครดิต | บาท |
|---|---|---|---|---|
| โครง 1000788 | 261 เหล็ก 1,200 KG (69,500 ÷ 1,500 × 1,200) | 5110100 เบิกใช้ | 1130100 วัตถุดิบ | 55,600 |
| | ยืนยันแรงงานและเครื่อง 160 × 100 | ใบสั่ง (CO) | Cost center (CO) | 16,000 |
| | 101 โครง 100 × 700 | 1130200 กึ่งสำเร็จรูป | 5210100 รับจากผลิต | 70,000 |
| | Settlement 55,600 + 16,000 − 70,000 | 5190100 ผลต่างราคา | 5210100 | **1,600** |
| ตู้ 1000789 | 261 โครง 70,000 + ล็อก 12,000 + กล่อง 3,000 | 5110100 | 1130200, 1130400, 1130500 | 85,000 |
| | ยืนยัน setup 1 ชม. × 500 + แรงงาน 100 ชม. × 100 | ใบสั่ง (CO) | Cost center (CO) | 10,500 |
| | 101 ตู้ 100 × 1,000 | 1130300 สินค้าสำเร็จรูป | 5210100 | 100,000 |
| | Settlement 85,000 + 10,500 − 100,000 = −4,500 | 5210100 | 5190100 ผลต่างราคา | **4,500** |

ตู้ออกมาถูกกว่ามาตรฐาน 4,500 บาททั้งที่ใช้ของและเวลาตามแผน สาเหตุคือขนาดล็อต ราคามาตรฐานคิดที่ Costing Lot Size 10 จึงมีค่า setup รวมอยู่ตู้ละ 50 บาท ผลิต 100 ตู้เท่ากับรับเข้าโดยมีค่า setup 5,000 แต่ตั้งเครื่องจริงครั้งเดียว 500 `KKS2` แสดงยอดนี้เป็น lot size variance [@help-c4324152] ถ้าดูแค่งวดแรก 10 ตู้จะไม่เห็น เพราะ 8,500 + 1,500 − 10,000 เป็นศูนย์พอดี (บทที่ 18)

ผลต่าง 1,600 บาทของโครงมาจากราคาเหล็กทั้งหมด เบิกจริง 55,600 เทียบกับมาตรฐาน 12 KG × 45.00 × 100 = 54,000

- **ตอนเบิกของ** ระบบเครดิตสต็อก เดบิตบัญชีเปลี่ยนแปลงสินค้าคงเหลือ และเพิ่มต้นทุนจริงของใบสั่งผลิต [@help-e7f14152]
- **ตอนรับของ** บัญชีคู่มาจาก transaction key GBB กับ modifier AUF [@help-e7f14152] ของที่เป็น price control `S` รับเข้าที่ราคามาตรฐานเสมอ ไม่ว่าต้นทุนจริงเท่าไร
- **ตอนสิ้นงวด** ใบที่ยังไม่ DLV หรือ TECO คิดเป็นงานระหว่างทำ (`KKAX`) ใบที่ถึงแล้วคิดผลต่าง (`KKS2`) แล้วโอนผลต่างออกด้วย settlement (`KO88` หรือทั้ง plant ด้วย `CO88`)
- **ตอน settlement** ถ้าต้นทุนเกินมาตรฐาน ระบบเดบิตบัญชีผลต่างราคา ถ้าต่ำกว่าก็เครดิต [@help-e7f14152] บัญชีคู่ใช้ GBB กับ modifier AUA ถ้าตั้งไว้ (บทที่ 18)

ถ้าเบิกครบแต่ลืมรับของ ใบสั่งผลิตจะค้างเป็นงานระหว่างทำ ถ้ารับของแล้วแต่ลืมเบิก จะเห็นผลต่างเป็นกำไรที่ไม่จริง ก่อนปิดงวด คลังกับฝ่ายผลิตจึงต้องตรวจทุกใบว่าลงทั้งเบิกและรับแล้ว

## ช่องใน material master มีผลตอนไหน

| ขั้น | ช่องที่คุม | Table-Field |
|---|---|---|
| ใส่แผน MD61 | Strategy group | `MARC-STRGR` |
| MRP วางแผนตัวนี้หรือไม่ | MRP Type, Plant-sp.matl status | `MARC-DISMM`, `MARC-MMSTA` |
| จำนวนที่เสนอ | Lot size, Rounding value, Safety Stock, Assembly scrap | `MARC-DISLS`, `MARC-BSTRF`, `MARC-EISBE`, `MARC-AUSSS` |
| ออก planned order หรือ PR | Procurement type, Special procurement | `MARC-BESKZ`, `MARC-SOBSL` |
| วันที่เสนอ | In-house production, Plnd Deliv. Time, GR Processing Time | `MARC-DZEIT`, `MARC-PLIFZ`, `MARC-WEBAZ` |
| เลือก BOM ใบไหน | Selection method, production version | `MARC-ALTSL`, `MKAL-VERID` |
| แผนไปอยู่กับใคร | MRP Controller, Prodn Supervisor | `MARC-DISPO`, `MARC-FEVOR` |
| ตรวจของตอนปล่อย | Availability check | `MARC-MTVFP` |
| เบิกจากคลังไหน | Prod. stor. location ถ้า BOM item ระบุคลังไว้ ใช้ค่าใน BOM | `MARC-LGPRO`, `STPO-LGORT` |
| ตัดสต็อกอัตโนมัติ | Backflush | `MARC-RGEKZ` |
| รับเกินได้เท่าไร | Overdelivery tolerance | `MARC-UEETO` |
| ลงบัญชีไหน ราคาอะไร | Valuation Class, Price Control, Standard price | `MBEW-BKLAS`, `MBEW-VPRSV`, `MBEW-STPRS` |

## MRP ไม่เสนออะไรเลย ให้ตรวจตามนี้

เปิด `MD04` ก่อน ถ้าคอลัมน์ Available Qty ไม่ติดลบ แปลว่าของพอ MRP จึงไม่เสนอ ถ้าติดลบให้ตรวจตามตารางจากบนลงล่าง

| สิ่งที่พบ | ดูที่ | แก้อย่างไร |
|---|---|---|
| MRP Type เป็น `ND` หรือว่าง | หัวจอ `MD04` ข้อความ `61 008` "Material ... is not planned automatically" | แก้ MRP Type ใน MRP 1 |
| รัน `MD03` แล้วมีข้อเสนอ แต่รอบใหญ่ไม่มี | `MD21` ไม่มีวัสดุนี้ใน planning file หรือไม่มีเครื่องหมาย NETCH | เพิ่มด้วย `MD20` หรือทั้ง plant ด้วย `MDAB` [@help-3138697698] |
| สถานะวัสดุห้ามวางแผน | ข้อความ `61 130` "Material &1 &2. Status &3 does not allow the planning run" | เปลี่ยน Plant-sp.matl status |
| เป็น `VB` และสต็อกยังเกิน reorder point | MRP 1 | ระบบทำงานปกติ ถ้าต้องการให้วางแผนล่วงหน้า เปลี่ยนเป็น `PD` |
| PIR ไม่ถูกนำไปคิด | version ใน `MD62` ไม่ active หรืออยู่ในช่วง adjustment ของ MRP group [@help-3138697698] | ติ๊ก Active ใน `MD62` หรือปรับค่าใน `OPPR` |
| มีบรรทัด DepReq แต่ไม่ถูกนำไปคิด | MRP dep.requirements = 1 ใน MRP 4 [@help-3138697698] | ลบค่าออก |
| มีบรรทัดใบขายแต่ไม่ถูกนำไปคิด | requirement class ตั้ง No MRP (`OVZG`) หรือ schedule line category ไม่ส่งเข้า MRP [@help-3138697698] | ให้ทีม SD แก้ |
| ขาดเฉพาะ safety stock | MRP group ยอมให้ใช้ safety stock บางส่วน (`OPPR`) [@help-3138697698] | ปรับสัดส่วน หรือยอมรับตามนั้น |
| ตู้มีข้อเสนอ แต่ชิ้นส่วนไม่มี | exception 52 หรือ 53 ที่ planned order ของตู้ [@help-3138697806] | 52 สร้าง BOM หรือ production version ส่วน 53 ใส่ configuration |
| มี PO อยู่แล้วแต่มาช้ากว่าวันที่ใช้ | exception 10 Bring process forward ที่บรรทัด PO | ตกลงกับผู้ขายแล้วแก้วันใน PO |
| ข้อเสนออยู่ไกลกว่าวันที่ขาด | planning time fence ใน MRP 1 คือช่วงใกล้ ๆ ที่ห้าม MRP เปลี่ยนแผน | ลดจำนวนวัน หรือสร้าง planned order เองด้วย `MD11` |
| มีข้อเสนอแต่คนวางแผนไม่เห็น | MRP Controller ใน MRP 1 เป็นของคนอื่น | แก้ MRP Controller |

ถ้า MRP เสนอมากเกินจริง ให้ตรวจสี่อย่างนี้ คือใบสั่งผลิตที่จบแล้วแต่ยังไม่ TECO, reservation เก่าที่ไม่มีใครเบิก, PIR ของเดือนที่ผ่านไปแล้ว และช่วงวันของ consumption ที่แคบเกินไปจนใบขายหักแผนไม่ได้

## ข้อความที่เจอตอนผลิต

| ข้อความ | เจอตอน | สาเหตุและที่แก้ |
|---|---|---|
| `CO 025` "The material has no BOM" | `CO01`, `CO40` | ไม่มี BOM ใน plant นี้ หรือไม่อยู่ในช่วงวันที่ใช้ได้ |
| `CO 026` "Routing for & could not be determined automatically" | `CO01`, `CO40` | ไม่มี routing ที่ปล่อยแล้ว หรือจำนวนอยู่นอกช่วง lot size |
| `CO 047` "Material & is planned for external procurement" | `CO01` | Procurement type เป็น F คือซื้ออย่างเดียว |
| `CO 070` "Work scheduling data of material & is not maintained" | `CO01` | ยังไม่ได้ extend Work Scheduling view |
| `C2 015` "Material & not available in full quantity for order &" | ปล่อยใบสั่งผลิต | ชิ้นส่วนไม่พอ ดูรายการที่ขาดใน `CO24` |
| `C6 013` "Current order status & does not allow goods withdrawals" | เบิก 261 | ใบสั่งผลิตยังไม่ปล่อย หรือปิดไปแล้ว |
| `RU 013` "No confirmations can be made, order is not fully (or partially) released" | `CO11N` | ใบสั่งผลิตยังไม่ปล่อย |
| `RU 038` "Confirmed quantity greater than overdelivery tolerance" | `CO11N` | จำนวนที่ยืนยันเกินที่ยอมให้รับเกิน |
| `M7 021` "Deficit of & & & &" | เบิก หรือ backflush | สต็อกในคลังนั้นไม่พอ |

::: check ก่อนบอกว่าวัสดุใหม่ "พร้อมผลิต"
- ทุกชิ้นส่วนใน BOM มี MRP view และ Accounting view ใน plant เดียวกัน
- `CS12` แตกครบทุกชั้น จำนวนต่อหน่วยถูกต้อง
- มี production version ที่ Check ผ่าน และช่วงวันครอบคลุมทั้งแผน
- ราคามาตรฐานของตู้และโครง release แล้ว (บทที่ 11)
- รัน `MD02` แบบดูผลก่อนบันทึก แล้วเทียบกับเลขที่คิดด้วยมือหนึ่งรอบ
- ลองทำใบสั่งผลิต 1 ตู้ในเครื่องทดสอบ ตั้งแต่ปล่อยจนถึง settlement
:::
