# PP และ MRP: จากแผนถึงของเข้าคลัง

MM01 ทำให้ระบบรู้จักวัสดุ แต่ยังผลิตไม่ได้ ฝ่ายผลิตต้องสร้าง BOM, routing และ production version ต่อ แล้วฝ่ายวางแผนจึงใส่แผน รัน MRP และเปลี่ยนข้อเสนอเป็นใบสั่งผลิต บทนี้เดินเส้นทางนั้นด้วยโจทย์เดียว คือผลิต FG-CABINET-001 จำนวน 100 ตู้ให้เสร็จวันจันทร์ 28.12.2026 โดยวันนี้คือวันอังคาร 01.12.2026

ค่าที่บทนี้สมมติเพิ่มเพื่อให้คำนวณได้ครบ ใช้ปฏิทินจันทร์ถึงศุกร์ ไม่นับวันหยุดนักขัตฤกษ์ เลขบัญชี เลขเอกสาร และราคาเป็นตัวอย่างทั้งหมด

| วัสดุ | สต็อกวันนี้ | เวลา | อื่น ๆ |
|---|---|---|---|
| FG-CABINET-001 | 0 | ผลิต 2 วันทำงาน | Strategy 40 |
| SF-FRAME-001 | 0 | ผลิต 3 วันทำงาน | |
| TG-LOCK-001 | 320 ชิ้น | ซื้อ | `VB` reorder point 200 |
| PK-CARTON-001 | 0 | PDT 7 วันปฏิทิน, GR 1 | Backflush = 1 |
| RM-STEEL-001 | 1,000 KG | PDT 14 วันปฏิทิน, GR 1 | Rounding value 500 |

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

| สิ่งที่ต้องมี | T-code | ตารางหลัก | ใครทำ | ไม่มีแล้วเกิดอะไร |
|---|---|---|---|---|
| BOM | `CS01` | `MAST`, `STKO`, `STPO` | วิศวกรรม | MRP ออก planned order ของตู้ แต่ไม่ออกอะไรให้ชิ้นส่วน |
| Work center | `CR01` | `CRHD`, `CRCO` | ผลิต + บัญชีต้นทุน | สร้าง routing ไม่ได้ |
| Routing | `CA01` | `MAPL`, `PLKO`, `PLPO` | วิศวกรรมการผลิต | ใบสั่งผลิตไม่มีขั้นตอน คิดค่าแรงไม่ได้ |
| Production version | `C223` หรือปุ่ม ProdVersions | `MKAL` | วิศวกรรมการผลิต | S/4HANA เลือก BOM ไม่ได้ |

ลำดับสำคัญ ต้องมี material master ของทุกชิ้นส่วนใน plant นั้นก่อน จึงใส่ลง BOM ได้ และต้องมีทั้ง BOM กับ routing ก่อน จึงผูกเป็น production version ได้

### BOM ด้วย CS01

BOM ของตู้มีชั้นเดียวคือชิ้นส่วนที่หยิบมาประกอบ ส่วนเหล็กอยู่ใน BOM ของโครง ไม่ใช่ BOM ของตู้ ถ้าใส่เหล็กซ้ำทั้งสองที่ MRP จะสั่งเหล็กสองเท่า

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
  - "BOM เป็นของ plant จะใช้ข้าม plant ต้องผูกเพิ่มด้วย `CS07` เก็บที่ `MAST-WERKS`"
  - "**BOM usage** 1 คือใช้ผลิต เก็บที่ `MAST-STLAN` MRP และ costing เลือก usage ตามลำดับที่ตั้งไว้"
  - "**Item category** `STPO-POSTP` L คือของในสต็อก, N คือซื้อเข้าใบสั่งโดยตรง, T คือข้อความ"
  - "จำนวนต่อ Base quantity ในหัว BOM `STKO-BMENG` ปกติคือ 1"
  - "ระบบติ๊กเองเมื่อชิ้นส่วนมี BOM ของตัวเอง"
```

BOM ของ SF-FRAME-001 มีแถวเดียวคือ RM-STEEL-001 จำนวน 12 KG ต่อ 1 PC

สิ่งที่ MRP ใช้จาก BOM

- BOM ต้องอยู่ในช่วงวันที่ใช้ได้ สถานะเปิดให้ MRP ใช้ และรายการต้องติ๊กว่าเกี่ยวกับการผลิต [@help-d2abce53] BOM ใน `STKO-STLST` ที่ยังเป็นสถานะไม่ active จึงเหมือนไม่มี
- ชิ้นส่วนต้องพร้อมในวันเริ่มของ order ตัวแม่ ถ้าชิ้นไหนใช้ทีหลังให้ใส่ Lead-time offset เป็นบวก ถ้าต้องมีก่อนให้ใส่ลบ นับเป็นวันทำงาน [@help-f3abce53] เก็บที่ `STPO-NLFZT`
- Component scrap ใน `STPO-AUSCH` ชนะค่าใน MRP 4

### Work center กับ Routing

Work center (`CR01`) คือเครื่องหรือกลุ่มคน ผูกกับ cost center และ activity type ที่ `CRCO` การผูกนี้ทำให้ชั่วโมงที่ยืนยันกลายเป็นเงิน ตัวอย่างใช้ ASSY01 ประกอบและบรรจุตู้ อยู่ใต้ cost center 1010 อัตรา setup 500 บาทต่อชั่วโมง แรงงาน 100 บาทต่อชั่วโมง ส่วนโครงผลิตที่ WELD01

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
  - "**Control key** `PLPO-STEUS` กำหนดว่าขั้นนี้ต้องยืนยันไหม คิดต้นทุนไหม รับของอัตโนมัติไหม"
  - "**Base quantity** `PLPO-BMSCH` เวลา Machine และ Labor คือต่อจำนวนนี้ หน่วยนาที ส่วน Setup คิดครั้งเดียวต่อ order"
```

งาน 100 ตู้ใช้เวลา 60 + 60 × 100 = 6,060 นาที หรือ 101 ชั่วโมงคน คิดเป็นเงิน 1 × 500 + 100 × 100 = 10,500 บาท ถ้าใส่ Base quantity เป็น 100 โดยไม่แก้เวลา ระบบจะเหลือ 60 + 60 = 120 นาที ค่าแรงใน cost estimate หายไปเกือบหมดและไม่มี error ใด ๆ

MRP กันเวลาตู้ไว้ 2 วันทำงานจาก material master แต่ใบสั่งผลิตคิดวันจาก routing กับ work center งาน 101 ชั่วโมงจะจบในสองวัน วันละ 8 ชั่วโมงได้ ต้องมีคนทำพร้อมกันราว 7 คน (101 ÷ 16) จำนวนคนและสูตรเวลาตั้งที่ work center ส่วนการแบ่งงานขนาน (split) ตั้งใน routing [@help-ca00b753] ถ้าสูตรไม่ได้คิดจำนวนคน วันในใบสั่งจะยาวกว่าแผนหลายเท่า

### Production version

Production version คือใบที่บอกว่าผลิตตัวนี้ใช้ BOM ใบไหนกับ routing ใบไหน ในช่วงจำนวนและช่วงวันใด [@help-31c5bf53]

```sapgui
caption: รายละเอียด production version เปิดจาก MM02 แท็บ MRP 4 หรือ Work Scheduling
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
  - "ช่วงจำนวน `MKAL-BSTMI`, `MKAL-BSTMA` order นอกช่วงนี้จะไม่เลือก version นี้"
  - "ช่วงวันที่ `MKAL-ADATU`, `MKAL-BDATU` หมดอายุเมื่อไร MRP จะเลือกไม่ได้ทันที"
  - "`MKAL-STLAL`, `MKAL-STLAN` ต้องตรงกับ BOM ที่สร้างไว้"
  - "คลังรับของ `MKAL-ALORT` กด Check ให้ระบบตรวจว่า BOM และ routing มีจริงในช่วงนั้น"
```

สร้างครบแล้วมองโครงสร้างทั้งต้นด้วย `CS12` และดูย้อนว่าเหล็กใช้ในอะไรบ้างด้วย `CS15`

::: s4 ใน S/4HANA ไม่มี production version เท่ากับไม่มี BOM
MRP ใน ECC เลือก BOM ตามจำนวนหรือวันที่ได้ ส่วน S/4HANA บังคับให้มี production version ที่ยังใช้ได้ ไม่มีก็ขึ้น exception 52 "No BOM selected" [@help-3138697806] ถ้าย้ายจาก ECC มา SAP มี report สร้าง version จาก BOM และ routing เดิมให้ทีละมาก (ค้นใน `SE38` ด้วย CS_BOM*MIGRATION*) แล้วตรวจผลใน MM03 หรือ `C223` [@help-7616dd56] ให้ใส่งานนี้ในแผนย้ายระบบก่อนรัน MRP รอบแรก
:::

## ใส่แผนด้วย MD61

`MD61` คือที่บันทึก planned independent requirements (PIR) หัวเก็บที่ `PBIM` ส่วนจำนวนรายวันเก็บที่ `PBED`

| ช่อง | ตัวอย่าง | ระบบใช้อย่างไร |
|---|---|---|
| Material, Plant | FG-CABINET-001, 1000 | ต้องมี MRP view ของ plant นี้แล้ว |
| Version | 00, Active ติ๊ก | เฉพาะ version ที่ active (`PBIM-VERVS`) เข้า MRP |
| Planning period | D 28.12.2026 | วันที่ต้องมีของ เก็บที่ `PBED-PDATU` |
| Planned quantity | 100 | `PBED-PLNMG` |
| Requirements type | VSF | ระบบหาให้จาก strategy 40 [@help-9c22bf53] |

ถ้าใส่เป็นเดือน ปกติระบบถือว่าต้องมีของตั้งแต่วันทำงานแรกของเดือน หลักเดียวกับ forecast รายเดือน [@help-5f97b653] แผนเดือนมกราคม 400 ตู้จึงแปลว่าต้องเสร็จทั้งหมดต้นเดือน ไม่ใช่ทยอยสัปดาห์ละ 100 ถ้าอยากทยอยให้แตกเป็นรายสัปดาห์ตอนกรอก

เมื่อขายจริง ใบสั่งขายจะกินแผน (ดู Consumption ในบทที่ 8) ในโจทย์นี้ SO 12345 จำนวน 100 ตู้กินแผนหมดพอดี ความต้องการรวมจึงยังเป็น 100 ไม่ใช่ 200 และเมื่อส่งของออก PIR ลดลงตามยอดที่ส่ง ยอดที่ถูกหักไปแล้วอยู่ที่ `PBED-ENTMG` ยอดที่วางไว้เดิมอยู่ที่ `PBED-UPLMG`

## รัน MRP

| T-code | ทำอะไร | ใช้เมื่อ |
|---|---|---|
| `MD02` | ตัวเดียว ทุกชั้นของ BOM | ทดสอบ หรือลูกค้าเร่ง |
| `MD03` | ตัวเดียว ชั้นเดียว | แก้เฉพาะจุดโดยไม่กระทบชิ้นส่วน |
| `MD01`, `MDBT` | ทั้ง plant หน้าจอ / background | รอบประจำใน ECC |
| `MD41`, `MD40` | MPS รายตัวหลายชั้น / ทั้ง plant | วัสดุ MRP Type กลุ่ม M |
| `MD01N` | MRP Live ใน S/4HANA | รอบประจำใน S/4HANA |

```sapgui
caption: MD02 ของตู้ 100 ใบ กด Enter สองครั้งระบบจึงรันจริง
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
  - "ใส่ตัวแม่ ระบบไล่ลงชิ้นส่วนให้ตามลำดับชั้น"
  - "`NETCH` วางแผนเฉพาะตัวที่มีการเปลี่ยนแปลง, `NEUPL` วางแผนใหม่ทั้งหมด"
  - "ของที่ซื้อ ให้ออกเป็น PR เลย, ออก PR เฉพาะที่ใกล้ถึงวัน หรือออก planned order ก่อน"
  - "1 ปรับจากแผนเดิม, 2 แตก BOM ใหม่, 3 ลบแผนเดิมแล้วสร้างใหม่ ไม่ลบของที่ firmed"
  - "1 คิดวันหยาบจาก material master, 2 คิดจาก routing จริงและลง capacity"
  - "ติ๊กเมื่ออยากคำนวณชิ้นส่วนซ้ำแม้ไม่มีอะไรเปลี่ยน"
  - "ให้ดูผลก่อนบันทึก เหมาะกับการสอนและทดสอบ"
```

เรื่องที่ทำให้ผลรันไม่ตรงใจ

- ระบบจำว่าวัสดุไหนต้องวางแผนไว้ใน planning file วัสดุเข้าไฟล์นี้เมื่อสร้าง MRP view ที่มี MRP Type ใช้ได้ [@help-9b97b653] และถูกติดธงเมื่อสต็อก ใบสั่ง หรือ MRP view เปลี่ยน
- แก้ customizing แล้วธงไม่ติดเอง ต้องรันแบบ regenerative หรือเพิ่มเองด้วย `MD20` [@help-a197b653]
- Planning mode ที่ตั้งบนจอแข่งกับค่าใน planning file ค่าที่มากกว่าชนะ [@help-4698b653] ไม่จำเป็นต้องใส่ 3 ทุกคืน เพราะแผนที่คนวางแผนจัดไว้แล้วแต่ไม่ได้ firm จะหาย
- ตัวเลือกออก PR ใน `MD01` แพ้ค่าที่ตั้งใน MRP group แต่ใน `MD02` ใช้ค่าบนจออย่างเดียว [@help-4398b653] รันสองแบบแล้วได้เอกสารคนละชนิดเพราะเหตุนี้

::: s4 MRP Live เปลี่ยนอะไรบ้าง
`MD01N` อ่านและคำนวณในฐานข้อมูล ผลที่คนใช้งานเจอมีสี่เรื่อง ของที่ซื้อออกเป็น PR เสมอ ไม่ออก planned order ไม่สร้าง MRP list ให้ `MD05` ต้องดูที่ `MD04` ไม่มีตัวเลือก planning horizon และข้อเสนอที่ไม่ได้ firm ถ้าจำนวนหรือวันเปลี่ยน ระบบลบแล้วสร้างใบใหม่ เลข PR จึงเปลี่ยนบ่อยกว่าเดิม [@help-1d4ee551] อย่าจดเลข PR ไปใช้อ้างในอีเมลก่อนที่จะ firm BAdI เดิมก็ไม่ทำงานกับวัสดุที่วางแผนแบบ Live ทีม ABAP ต้องตรวจก่อนย้าย
:::

## ตัวเลขทั้งก้อน: 100 ตู้แตกออกมาเป็นอะไร

MRP เริ่มที่ตู้ก่อน แล้วลงทีละชั้นตาม low-level code วัสดุที่อยู่หลายระดับจะถูกวางแผนที่ระดับต่ำสุด เพื่อให้รวมความต้องการครบก่อนคิด [@help-a797b653]

```flow
caption: วันเริ่มของชั้นบนคือวันที่ต้องมีของของชั้นล่าง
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

| ชั้น | วัสดุ | ต้องใช้ | วันที่ต้องมี | มีอยู่ | ขาด | Lot size | ข้อเสนอ | วันเริ่ม ถึงเสร็จ |
|---|---|---|---|---|---|---|---|---|
| 0 | FG-CABINET-001 | 100 PC | 28.12 | 0 | 100 | `EX` | Planned order 100 | 24.12 ถึง 28.12 |
| 1 | SF-FRAME-001 | 100 PC | 24.12 | 0 | 100 | `EX` | Planned order 100 | 21.12 ถึง 24.12 |
| 1 | PK-CARTON-001 | 100 PC | 24.12 | 0 | 100 | `EX` | PR 100 | ปล่อย 15.12, ของถึง 23.12 |
| 1 | TG-LOCK-001 | 100 PC | 24.12 | 320 | ไม่คิด | ดู ROP | ไม่มี | |
| 2 | RM-STEEL-001 | 1,200 KG | 21.12 | 1,000 | 200 | `EX` ปัด 500 | PR **500 KG** | ปล่อย 03.12, ของถึง 18.12 |

ลองคิดตามทีละขั้น

1. ตู้ต้องเสร็จจันทร์ 28.12 ผลิต 2 วันทำงาน ย้อนผ่านศุกร์ 25.12 ถึงพฤหัส 24.12
2. โครงต้องพร้อมวันที่ 24.12 ผลิต 3 วันทำงาน ย้อนไปจันทร์ 21.12 หน้างานลงมือวันที่ 21, 22 และ 23
3. เหล็ก 100 × 12 = 1,200 KG ต้องพร้อมวันที่ 21.12 มี 1,000 ขาด 200 ปัดขึ้นเป็น 500
4. ตรวจรับ 1 วันทำงาน ของต้องถึงศุกร์ 18.12 ผู้ขายใช้ 14 วันปฏิทิน ต้องส่ง PO ศุกร์ 04.12 ฝ่ายจัดซื้อใช้ 1 วัน จึงต้องเริ่มพฤหัส 03.12

วันที่เหล่านี้คือช้าที่สุดที่ยังทัน ในเรื่องนี้จัดซื้อแปลง PR เป็น PO 4500001234 ตั้งแต่วันที่ 01.12 เหล็กจึงเข้าวันที่ 15.12 ก่อนกำหนดสามวัน

รวมเส้นที่ยาวที่สุดได้ 17 วันทำงาน ถ้าลูกค้าสั่งวันนี้แล้วขอของก่อน 24.12 ระบบคิดย้อนแล้วจะเจอวันเริ่มที่ผ่านไปแล้ว จึงเปลี่ยนเป็นคิดเดินหน้า และขึ้น exception ให้คนวางแผนตัดสินใจ

กุญแจล็อกคือจุดที่ต้องระวัง `VB` ไม่สนความต้องการ 100 ตัวในอนาคต เบิกแล้วเหลือ 220 ยังไม่ต่ำกว่า 200 จึงไม่สั่ง แต่ถ้าวันนี้เหลือแค่ 90 ตัวและ reorder point ถูกตั้งผิดเป็น 50 จะไม่มีใครเตือนเลยจนถึงวันประกอบ ของที่ขาดแล้วไลน์หยุด ถ้ายังใช้ `VB` ต้องทบทวน reorder point เป็นประจำ ไม่อย่างนั้นใช้ `PD`

::: tip ตรวจเลขด้วยสูตรเดียว
จำนวนที่ขาด = ต้องใช้ + safety stock − สต็อก − ของที่จะเข้า จากนั้นบวก scrap แล้วปัดตาม rounding value ถ้าทำ 200 ตู้ เหล็ก 2,400 − 1,000 = 1,400 ปัดเป็น 1,500 KG ถ้า MRP ให้เลขอื่น แปลว่ามีค่าใน MRP view หรือ BOM ที่คุณยังไม่รู้
:::

## อ่าน MD04 ให้เป็น

`MD04` คือจอที่คนวางแผนเปิดทั้งวัน คำนวณสดทุกครั้งที่เปิด ส่วน MRP list ใน `MD05` เป็นภาพนิ่ง ณ ตอนที่รัน [@help-0819ba53]

```sapgui
caption: MD04 ของเหล็กหลังรัน MRP สต็อกพอถึงวันที่ใช้เพราะมี PR 500 KG รองรับ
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
  - "ดู MRP Type ก่อนเสมอ ถ้าเป็น `ND` หรือ `VB` ให้อ่านจอนี้คนละแบบ"
  - "สต็อกที่ใช้วางแผนได้ ไม่ใช่สต็อกทั้งหมดในคลัง"
  - "PR แสดงวันที่ของพร้อมใช้ 21.12 รวมเวลาตรวจรับแล้ว วันที่ผู้ขายต้องส่งคือ 18.12"
  - "เลข exception ดับเบิลคลิกที่ตัวเลขเพื่อดูข้อความในแถบล่าง"
  - "ความต้องการจาก BOM ของโครง ดับเบิลคลิกเพื่อไล่ขึ้นไปหาต้นเหตุ"
  - "คอลัมน์นี้ติดลบเมื่อไร คือขาดของวันนั้น"
```

ของที่ซื้อดูได้สองวัน ปุ่ม GR แสดงวันที่ของมาถึง ปุ่ม AV แสดงวันที่พร้อมใช้หลังบวกเวลาตรวจรับ [@help-7f98b653] ภาพนี้ใช้ AV จึงเห็น 21.12 ถ้ากด GR จะเห็น 18.12 ตรงกับใน PR

ชื่อย่อในคอลัมน์ MRP element ต่างกันได้เล็กน้อยตาม release ตัวที่เจอบ่อยมีดังนี้ [@help-7859921c]

| MRP element | คืออะไร | ตาราง |
|---|---|---|
| Stock, SafeSt | สต็อกตั้งต้น, แถวที่กัน safety stock | `MARD` |
| IndReq | แผนจาก MD61 | `PBED` |
| Order (CusOrd) | ใบสั่งขาย | `VBBE` |
| PlOrd. (PldOrd) | Planned order | `PLAF` |
| PurRqs, POitem | PR, PO | `EBAN`, `EKPO` |
| PrdOrd | ใบสั่งผลิต | `AFPO` |
| DepReq | ความต้องการชิ้นส่วนจาก planned order | `RESB` |
| OrdRes | ความต้องการชิ้นส่วนจากใบสั่งผลิต | `RESB` |

exception ที่ต้องทำทุกวันคือสามตัวที่บอกให้ขยับของที่ firmed แล้ว ได้แก่ Bring process forward, Postpone process และ Cancel process [@help-0a98b653] ในระบบมาตรฐานคือเลข 10, 15 และ 20 MRP ไม่ขยับ PO ให้เอง หน้าที่คุณคือเอาวันที่ใหม่ไปคุยกับผู้ขาย แล้วแก้ใน PO ถ้าของยังอยู่ใน rescheduling horizon ระบบถือว่าคุณจะเลื่อนให้ทัน และเสนอใบใหม่เฉพาะส่วนที่ยังขาด

## Planned order เป็นใบสั่งผลิต

Planned order เป็นแค่ข้อเสนอ ยังเบิกของไม่ได้และไม่มีต้นทุน แปลงทีละใบด้วย `CO40` หรือดับเบิลคลิกจาก `MD04` แปลงทีละหลายใบด้วย `CO41` ซึ่งเสนอ order type จาก production scheduling profile ให้ [@help-9d01b753] ส่วน `CO01` ใช้สร้างเองโดยไม่ผ่านแผน

ตู้ 100 ใบมีใบสั่งผลิตสองใบ คือโครง 1000788 กับตู้ 1000789

```sapgui
caption: ใบสั่งผลิตตู้หลังแปลงจาก planned order วันและจำนวนมาจาก MRP ทั้งหมด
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
  - "ปล่อยใบสั่ง ก่อนกดปุ่มนี้ยังเบิกหรือยืนยันไม่ได้"
  - "**Order type** กำหนดช่วงเลข การตรวจของ และวิธีปิดต้นทุน ตั้งที่ `OPJH` ค่าต่อ plant ตั้งที่ `OPL8`"
  - "CRTD สร้างแล้ว, MANC ยังไม่ตรวจของ, SETC มี settlement rule แล้ว"
  - "วันจาก routing ถ้าห่างจาก Basic Dates มาก แปลว่า In-house production time ใน material master ไม่ตรงจริง"
  - "มาจาก `MARC-FHORI` เวลาเผื่อก่อนและหลังผลิต"
```

ช่อง Order เป็นเลขชั่วคราวจนกว่าจะ save แล้วแถบล่างจึงขึ้น CO 100 "Order number 1000789 saved"

สิ่งที่ถูกคัดลอกเข้าใบสั่งตอนสร้าง คือ BOM กลายเป็นรายการชิ้นส่วนใน `RESB` และ routing กลายเป็นขั้นตอนใน `AFVC` หลังจากนี้แก้ BOM ที่ `CS02` ก็ไม่กระทบใบที่สร้างไปแล้ว ต้องสั่งอ่าน master data ใหม่ใน `CO02` หรือแก้ในใบ

| สถานะ | แปลว่า | ทำอะไรได้ |
|---|---|---|
| CRTD | สร้างแล้ว | แก้จำนวน แก้วัน แต่ยังเบิก ยืนยัน หรือพิมพ์เอกสารหน้างานไม่ได้ [@help-2f03b753] |
| REL | ปล่อยแล้ว | เบิก ยืนยัน รับของ |
| PCNF / CNF | ยืนยันบางส่วน / ครบ | CNF ยังรับของเพิ่มได้ ถ้ายังส่งไม่ครบ |
| PDLV / DLV | รับเข้าคลังบางส่วน / ครบ [@help-32b7021b] | DLV แล้วสิ้นงวดจึงคิดผลต่างได้ ก่อนหน้านั้นนับเป็น WIP [@help-e9e31453] |
| TECO | ปิดทางเทคนิค | reservation ถูกลบ ใบนี้หายจาก MRP แต่ยังลงเบิกหรือยืนยันที่ลืมได้ [@help-2801b753] |
| CLSD | ปิดบัญชี | ลงต้นทุนเพิ่มไม่ได้แล้ว ปิดได้เมื่อยอดใบสั่งเป็นศูนย์ [@help-daffb753] |

ตอนปล่อย ระบบตรวจว่าชิ้นส่วนครบหรือไม่ ตาม Availability check ใน material master และ checking control ของ order type (`OPJK`) ผลเก็บไว้ให้ดูใน `CO24` จะยอมให้ปล่อยทั้งที่ของขาดหรือไม่ ขึ้นกับ customizing ใบที่ลืม TECO คือสาเหตุอันดับต้น ๆ ที่ MRP เสนอซื้อเกิน เพราะชิ้นส่วนที่ค้างยังนับเป็นความต้องการ

## เบิกชิ้นส่วนด้วย 261

ใบสั่งผลิตสร้าง reservation ให้ชิ้นส่วนทุกตัว เบิกได้เมื่อขั้นตอนที่ชิ้นส่วนนั้นผูกอยู่ถูกปล่อยแล้ว และตอนเบิกระบบเสนอ movement type 261 พร้อมทุกตัว ยกเว้น bulk material กับตัวที่ตั้ง backflush [@help-c803b753] เบิกที่ `MIGO` โดยอ้าง Order หรือใช้ picking list `CO27`

ห้ามเบิกด้วย 201 เข้า cost center แล้วบอกว่า "เข้าผลิตเหมือนกัน" ของออกจากคลังจริง แต่ต้นทุนไม่เข้าใบสั่ง และ reservation ยังค้าง MRP จึงสั่งซื้อซ้ำ

### Backflush: ตัดสต็อกตอนยืนยันแทน

Backflush เหมาะกับของราคาถูกที่ใช้ตามสัดส่วนแน่นอน ระบบออก 261 ให้เองตอนยืนยันการผลิต ตั้งได้สามที่และมีลำดับชัดเจน

| ตั้งที่ | ค่า | มีผลเมื่อ |
|---|---|---|
| Material master `MARC-RGEKZ` | 1 ทุกครั้ง, 2 ให้ work center ตัดสิน, ว่าง ไม่ทำ | เสมอ |
| Work center `CRHD-RGEKZ` | ติ๊ก | เฉพาะวัสดุที่ตั้ง 2 |
| Routing หน้า component allocation | ติ๊ก | เสมอ ไม่ว่าอีกสองที่ตั้งอะไร [@help-1604b753] |

ถ้าตอนยืนยันสต็อกไม่พอหรือไม่ได้ใส่ Prod. stor. location ปกติใบยืนยันผ่าน แต่การเบิกค้างอยู่ใน `COGI` สต็อกในระบบจะสูงกว่าของจริงจนกว่าจะมีคนไปแก้ ให้มีเจ้าของ `COGI` และล้างทุกวันก่อนรัน MRP

## ยืนยันการผลิตและรับเข้า 101

```sapgui
caption: CO11N ยืนยันงวดสุดท้าย 90 ตู้ ต่อจากงวดแรก 10 ตู้ พร้อมตัดกล่องและรับตู้เข้าคลังอัตโนมัติ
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
  - "เลขใบสั่งผลิต ใบที่ยังไม่ปล่อยจะไม่ผ่าน"
  - "ขั้นตอนที่ยืนยัน ตู้มีขั้นเดียว 0010 จึงเป็นขั้นที่ตั้งให้รับของอัตโนมัติ"
  - "**Final confirmation** บอกว่าขั้นนี้จบแล้ว ถ้ายังทำต่อให้ใช้ Partial"
  - "ล้าง reservation ที่ค้าง ชิ้นส่วนที่ไม่ได้เบิกจะไม่ดึง MRP ต่อ"
  - "จำนวนของดีรอบนี้ `AFRU-LMNGA` ส่วนเวลาให้ใส่ที่ใช้จริง แรงงานเกินแผนทุก 15 นาทีคือผลต่าง 25 บาท"
  - "เปิดดูก่อน save ว่าระบบจะตัดอะไร รับอะไร เข้าคลังไหน"
```

ในรอบนี้ goods movement มีสองรายการ คือ 261 ของ PK-CARTON-001 จำนวน 90 (backflush) และ 101 ของ FG-CABINET-001 จำนวน 90 งวดแรก 10 ตู้ยืนยันแบบ Partial ไปแล้ว setup 60 นาทีลงไว้ในงวดนั้นทั้งก้อน โครงกับกุญแจไม่อยู่ในรายการนี้เพราะเบิกด้วย `MIGO` แยกไปแล้ว

การรับของอัตโนมัติเปิดได้สองทาง คือที่ control key ของขั้นตอน หรือที่ production scheduling profile ใน Work Scheduling view และทำได้แค่ขั้นตอนเดียวต่อใบ [@help-e003b753] ถ้าไม่เปิด คลังรับเองด้วย `MIGO` อ้าง Order แล้วใช้ 101 คลังที่รับ ระบบดูจาก production version ก่อน ไม่มีจึงดู Prod. stor. location ใน material master [@help-2e98b653] รับเกินได้เท่ากับ Overdelivery tolerance (บทที่ 8)

ยืนยันผิดให้ยกเลิกด้วย `CO13` ระบบลง movement ย้อนกลับของชิ้นส่วนที่ตัดไปให้เอง [@help-17755d86] ถ้าลงแค่ 102 จะคืนเฉพาะตู้ ชั่วโมงและ backflush ยังอยู่

## บัญชีเกิดอะไรขึ้นบ้าง

ตัวเลขเดินตามเส้นเวลาหลักของเล่ม invoice เข้าวันที่ 17 แล้วค่อยเบิกเหล็กวันที่ 21 ตอนเบิกจึงมีเหล็ก 1,500 KG มูลค่า 69,500 หรือ 46.33 ต่อ KG ถ้าเบิกก่อน invoice เข้า ราคาจะเป็น 46.00 เหล็กก้อนนี้เหลือ 55,200 และผลต่างของโครงเหลือ 1,200 บทที่ 18 เทียบสองกรณีไว้

| ใบสั่ง | เหตุการณ์ | Dr | Cr | บาท |
|---|---|---|---|---|
| โครง 1000788 | 261 เหล็ก 1,200 KG (69,500 ÷ 1,500 × 1,200) | 5110100 เบิกใช้ | 1130100 วัตถุดิบ | 55,600 |
| | ยืนยันแรงงานและเครื่อง 160 × 100 | ใบสั่ง (CO) | Cost center (CO) | 16,000 |
| | 101 โครง 100 × 700 | 1130200 กึ่งสำเร็จรูป | 5210100 รับจากผลิต | 70,000 |
| | Settlement 55,600 + 16,000 − 70,000 | 5190100 ผลต่างราคา | 5210100 | **1,600** |
| ตู้ 1000789 | 261 โครง 70,000 + ล็อก 12,000 + กล่อง 3,000 | 5110100 | 1130200, 1130400, 1130500 | 85,000 |
| | ยืนยัน setup 1 ชม. × 500 + แรงงาน 100 ชม. × 100 | ใบสั่ง (CO) | Cost center (CO) | 10,500 |
| | 101 ตู้ 100 × 1,000 | 1130300 สินค้าสำเร็จรูป | 5210100 | 100,000 |
| | Settlement 85,000 + 10,500 − 100,000 = −4,500 | 5210100 | 5190100 ผลต่างราคา | **4,500** |

ตู้ออกมาถูกกว่าแผน 4,500 บาททั้งที่ใช้ของและเวลาตามแผน สาเหตุคือขนาดล็อต ราคามาตรฐานคิดที่ Costing Lot Size 10 มีค่า setup ฝังอยู่ตู้ละ 50 บาท ผลิต 100 ตู้จึงเครดิตออกไป 5,000 แต่ตั้งเครื่องจริงครั้งเดียว 500 `KKS2` แยกก้อนนี้เป็น lot size variance [@help-c4324152] ดูแค่งวดแรก 10 ตู้จะไม่เห็น เพราะ 8,500 + 1,500 − 10,000 เป็นศูนย์พอดี (บทที่ 18)

- เบิกของ เครดิตสต็อก เดบิตบัญชีเปลี่ยนแปลงสินค้าคงเหลือ และเพิ่มต้นทุนจริงของใบสั่ง [@help-e7f14152]
- รับของ บัญชีคู่มาจาก transaction key GBB ตัวแก้ AUF [@help-e7f14152] ของที่เป็น price control `S` รับเข้าที่ราคามาตรฐานเสมอ ไม่ว่าต้นทุนจริงเท่าไร
- ส่วนต่างค้างอยู่ในใบสั่งจนถึงสิ้นงวด ใบที่ยังไม่ DLV หรือ TECO คิดเป็น WIP (`KKAX`) ใบที่ถึงแล้วคิดผลต่าง (`KKS2`) แล้ว settle (`KO88` หรือทั้ง plant ด้วย `CO88`)
- ต้นทุนเกินมาตรฐาน settlement เดบิตบัญชีผลต่างราคา ต่ำกว่ามาตรฐานเครดิต [@help-e7f14152] บัญชีคู่ใช้ GBB ตัวแก้ AUA ถ้าตั้งไว้ (บทที่ 18) ผลต่าง 1,600 บาทของโครงมาจากเหล็กล้วน เบิกจริง 55,600 เทียบกับมาตรฐาน 12 KG × 45.00 × 100 = 54,000

ใบสั่งที่เบิกครบแต่ลืมรับของจะโชว์เป็น WIP ค้าง ส่วนใบที่รับของแล้วแต่ลืมเบิกจะโชว์ผลต่างเป็นกำไรปลอม ทั้งสองแบบบัญชีจะถามคลัง ไม่ใช่ถามฝ่ายผลิต รายละเอียดการปิดงวดอยู่ในบทที่ 18

## ช่องใน material master คุมขั้นไหน

| ขั้น | ช่องที่คุม | Table-Field |
|---|---|---|
| ใส่แผน MD61 | Strategy group | `MARC-STRGR` |
| MRP คิดหรือไม่คิด | MRP Type, Plant-sp.matl status | `MARC-DISMM`, `MARC-MMSTA` |
| จำนวนที่เสนอ | Lot size, Rounding value, Safety Stock, Assembly scrap | `MARC-DISLS`, `MARC-BSTRF`, `MARC-EISBE`, `MARC-AUSSS` |
| ออก planned order หรือ PR | Procurement type, Special procurement | `MARC-BESKZ`, `MARC-SOBSL` |
| วันที่เสนอ | In-house production, Plnd Deliv. Time, GR Processing Time | `MARC-DZEIT`, `MARC-PLIFZ`, `MARC-WEBAZ` |
| แตก BOM | Selection method, production version | `MARC-ALTSL`, `MKAL-VERID` |
| ใครเห็นแผน | MRP Controller, Prodn Supervisor | `MARC-DISPO`, `MARC-FEVOR` |
| ตรวจของตอนปล่อย | Availability check | `MARC-MTVFP` |
| เบิกจากคลังไหน | Prod. stor. location (BOM item ชนะ) | `MARC-LGPRO`, `STPO-LGORT` |
| ตัดสต็อกอัตโนมัติ | Backflush | `MARC-RGEKZ` |
| รับเกินได้เท่าไร | Overdelivery tolerance | `MARC-UEETO` |
| ลงบัญชีไหน ราคาอะไร | Valuation Class, Price Control, Standard price | `MBEW-BKLAS`, `MBEW-VPRSV`, `MBEW-STPRS` |

## MRP ไม่เสนออะไรเลย ไล่ตามนี้

เปิด `MD04` ก่อนทุกครั้ง ถ้าคอลัมน์ Available Qty ไม่ติดลบ MRP ทำถูกแล้ว ถ้าติดลบให้ไล่จากบนลงล่าง

| ตรวจ | ดูที่ | เจอแล้วแก้อย่างไร |
|---|---|---|
| MRP Type เป็น `ND` หรือว่าง | หัวจอ `MD04` ข้อความ 61 008 "Material ... is not planned automatically" | แก้ใน MRP 1 |
| ลอง `MD03` แล้วออก แต่รอบใหญ่ไม่ออก | `MD21` ไม่มีรายการ หรือไม่มีธง NETCH | เพิ่มด้วย `MD20` หรือทั้ง plant ด้วย `MDAB` [@help-3138697698] |
| สถานะวัสดุห้ามวางแผน | ข้อความ 61 130 "Material &1 &2. Status &3 does not allow the planning run" | เปลี่ยน Plant-sp.matl status |
| เป็น `VB` และสต็อกยังเกิน reorder point | MRP 1 | ระบบถูกแล้ว ถ้าต้องการล่วงหน้าให้เปลี่ยนเป็น `PD` |
| PIR ไม่ถูกคิด | version ไม่ active หรืออยู่ในช่วง adjustment ของ MRP group [@help-3138697698] | `MD62`, `OPPR` |
| DepReq โผล่แต่ไม่ถูกคิด | MRP dep.requirements = 1 ใน MRP 4 [@help-3138697698] | ลบค่าออก |
| ใบสั่งขายโผล่แต่ไม่ถูกคิด | requirement class ตั้ง No MRP (`OVZG`) หรือ schedule line category ไม่ส่งเข้า MRP [@help-3138697698] | คุยกับทีม SD |
| ขาดเฉพาะ safety stock | MRP group ให้ใช้ safety stock บางส่วนได้ (`OPPR`) [@help-3138697698] | ปรับสัดส่วน หรือยอมรับ |
| ตู้มีข้อเสนอ แต่ชิ้นส่วนไม่มี | exception 52 ที่ planned order ของตู้ [@help-3138697806] | สร้าง BOM หรือ production version ถ้าเป็น 53 คือวัสดุ configurable ที่ยังไม่มี configuration |
| มี PO อยู่แล้วแต่วันช้าไป | exception ให้เลื่อนเข้า (Bring process forward) | ตกลงกับผู้ขายแล้วแก้วันใน PO |
| ข้อเสนอไปโผล่ไกลกว่าวันที่ขาด | planning time fence และ firming type | ลดรั้ว หรือสร้าง planned order เองด้วย `MD11` |
| เสนอแล้วแต่คนวางแผนไม่เห็น | MRP Controller ผิดคน | แก้ใน MRP 1 |

กลับด้าน ถ้า MRP เสนอเยอะเกินจริง ให้ดูใบสั่งผลิตที่ผลิตจบแล้วยังไม่ TECO, reservation เก่าที่ไม่มีใครเบิก, PIR ของเดือนที่ผ่านไปแล้ว และช่วงวันของ consumption ที่แคบเกินไป สี่อย่างนี้ครอบคลุมเคสส่วนใหญ่

## ข้อความที่เจอระหว่างทาง

| ข้อความจริง | เจอตอน | สาเหตุ |
|---|---|---|
| CO 025 "The material has no BOM" | `CO01`, `CO40` | ไม่มี BOM ใน plant หรือไม่อยู่ในช่วงวันที่ใช้ได้ |
| CO 026 "Routing for & could not be determined automatically" | `CO01`, `CO40` | ไม่มี routing ที่ปล่อยแล้ว หรือ lot อยู่นอกช่วง |
| CO 047 "Material & is planned for external procurement" | `CO01` | Procurement type เป็น F |
| CO 070 "Work scheduling data of material & is not maintained" | `CO01` | ยังไม่ extend Work Scheduling view |
| C2 015 "Material & not available in full quantity for order &" | ปล่อยใบสั่ง | ชิ้นส่วนไม่พอ ดู `CO24` |
| C6 013 "Current order status & does not allow goods withdrawals" | เบิก 261 | ยังไม่ปล่อย หรือปิดไปแล้ว |
| RU 013 "No confirmations can be made, order is not fully (or partially) released" | `CO11N` | ยังไม่ปล่อย |
| RU 038 "Confirmed quantity greater than overdelivery tolerance" | `CO11N` | ผลิตเกิน tolerance |
| `M7 021` "Deficit of & & & &" | เบิก หรือ backflush | สต็อกในคลังนั้นไม่พอ |

::: check ก่อนบอกว่าวัสดุใหม่ "พร้อมผลิต"
- ทุกชิ้นส่วนใน BOM มี MRP view และ Accounting view ใน plant เดียวกัน
- `CS12` แตกครบทุกชั้น จำนวนต่อหน่วยถูกต้อง
- มี production version ที่ Check ผ่าน และช่วงวันครอบคลุมทั้งแผน
- standard price ของ FG และ SF ถูก release แล้ว (บทที่ 11)
- รัน `MD02` แบบดูผลก่อนบันทึก แล้วเทียบกับเลขที่คิดด้วยมือหนึ่งรอบ
- ลองเดินใบสั่งทดสอบ 1 ชิ้น ตั้งแต่ปล่อยจนถึง settlement ในเครื่องทดสอบ
:::
