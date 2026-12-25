# โครงสร้างองค์กรกับระดับข้อมูล

ประโยคที่คลังกับฝ่าย master data เถียงกันบ่อยที่สุดคือ "วัสดุตัวนี้มีในระบบแล้ว" กับ "แต่ระบบบอกว่าไม่มี" ทั้งสองคนพูดถูก คนแรกดูที่ client คนหลังทำงานที่ plant 1100 ซึ่งยังไม่มีใครเปิดข้อมูลให้

วัสดุหนึ่งรหัสคือชุดของแถวข้อมูลที่เก็บคนละระดับองค์กร ใครแยกออกว่าฟิลด์ไหนอยู่ระดับไหน จะรู้ทันทีว่าแก้แล้วกระทบใคร และเมื่อ error ขึ้นจะรู้ว่าขาดแถวไหน

## บริษัทตัวอย่างทั้งหมดอยู่ในรูปนี้

```flow
caption: โครงสร้างของไทยแคบิเนตใน client 100 ชื่อบนเส้นคือตารางที่เก็บการผูก
colW: 200
gapX: 78
gapY: 62
nodes:
  - {id: p1, at: [1, 0], t: "Plant 1000 โรงงานระยอง", s: "valuation area 1000", k: pp, fields: ["RM01 วัตถุดิบ", "SF01 กึ่งสำเร็จรูป", "FG01 สินค้าสำเร็จรูป", "SP01 อะไหล่"]}
  - {id: po, at: [0, 1], t: "Purchasing Org. 1000", s: "Purchasing Group 101", k: doc}
  - {id: cc, at: [1, 1], t: "Company Code 1000", s: "THB งวด 12/2026", k: fi}
  - {id: so, at: [2, 1], t: "Sales Org. 1000", s: "Channel 10, Division 00", k: sd}
  - {id: p2, at: [1, 2], t: "Plant 1100 คลังบางนา", s: "valuation area 1100", k: pp, fields: ["FG01 สินค้าสำเร็จรูป"]}
edges:
  - [cc, p1, T001K, {o: t, i: b}]
  - [cc, p2, T001K, {o: b, i: t}]
  - [po, p1, T024W, {o: t, i: l}]
  - [po, p2, T024W, {o: b, i: l}]
  - [so, p1, TVKWZ, {o: t, i: r}]
  - [so, p2, TVKWZ, {o: b, i: r}]
```

ทุกเส้นวิ่งเข้าหา plant เพราะ plant คือจุดที่จัดซื้อ ผลิต คลัง ขาย และบัญชีมาเจอกัน ส่วน Company Code กับ Purchasing Organization ไม่มีเส้นถึงกันก็ใช้งานได้ SAP ให้ผูกหรือไม่ผูกก็ได้ แต่ plant ต้องผูกกับ company code เสมอ และต้องผูกกับ purchasing organization อย่างน้อยหนึ่งแห่ง [@help-2b7eb653]

| หน่วย | คืออะไร | ตาราง | ตั้งค่าที่ |
|---|---|---|---|
| Client 100 | ชั้นบนสุด ข้อมูลหลักแยกขาดจาก client อื่น | ฟิลด์ MANDT ในทุกตาราง | ทีม Basis |
| Company Code 1000 | หน่วยที่ทำงบการเงินได้เอง | `T001` | `OX02` |
| Plant 1000, 1100 | ที่ผลิต ที่เก็บ หรือที่ให้บริการ | `T001W` | `OX10` |
| Valuation Area 1000, 1100 | ระดับที่คุมมูลค่าสต็อก | `T001K` | `OX14` |
| Storage Location RM01, SF01, FG01, SP01 | แยกสต็อกภายใน plant | `T001L` | `OX09` |
| Purchasing Organization 1000 | หน่วยที่ต่อรองและรับผิดชอบการซื้อ | `T024E` | `OX08` |
| Purchasing Group 101 | คนหรือทีมผู้ซื้อ | `T024` | `OME4` |
| Sales Organization 1000 | หน่วยที่รับผิดชอบการขาย | `TVKO` | `OVX5` |
| Distribution Channel 10 | ช่องทางขาย | `TVTW` | `OVXI` |
| Division 00 | กลุ่มผลิตภัณฑ์ | `TSPA` | `OVXB` |
| MRP Controller 001 | คนวางแผนของ plant นั้น | `T024D` | `OMD0` |

คน master data ไม่ได้ตั้งหน่วยเหล่านี้เอง ทีม customizing ตั้งและส่งขึ้น production ด้วย transport หน้าที่ของเราคือรู้ว่าหน่วยไหนมีแล้ว และใช้รหัสให้ถูก

## หน่วยที่เข้าใจผิดกันบ่อย

### Company Code ไม่มีช่องให้กรอกใน MM01

ค้นทั้งจอก็ไม่เจอ เพราะระบบไม่ถาม เวลาบันทึกหรือโพสต์ คุณใส่แค่ plant กับ storage location แล้วระบบหา company code เองจาก plant ผ่าน valuation area [@help-38b1ba53] ถ้า plant ผูกผิดบริษัท เงินก็ลงงบผิดบริษัทโดยที่คนหน้างานไม่เห็นอะไรผิดบนจอเลย ข้อยกเว้นคือระบบที่คุมมูลค่าระดับ company code จอ Organizational Levels จะถาม Company Code แทน plant ตอนเปิด Accounting [@help-b714c453]

### Plant กับ Valuation Area

Valuation area คือระดับที่เก็บมูลค่าสต็อก ตั้งได้สองแบบ คือเท่ากับ plant หรือเท่ากับ company code [@help-38b1ba53] โดยทั่วไป valuation area หนึ่งแห่งตรงกับ plant หนึ่งแห่ง [@help-f18abd53] ไทยแคบิเนตก็ใช้แบบนั้น รหัส 1000 ในช่อง Plant กับ `MBEW-BWKEY` จึงเป็นเลขเดียวกัน

การเลือกนี้มีผลกับทุก client ในระบบ ไม่ได้เลือกทีละบริษัท [@help-c4dcd353] ถ้าไม่ได้คุมมูลค่าระดับ plant จะเปิด Costing view ไม่ได้เลย [@help-2615c453] โรงงานที่คิดต้นทุนการผลิตจึงใช้ plant แทบทั้งหมด ระบบที่มีสต็อกแล้วอย่าคิดเปลี่ยน งานนั้นเทียบเท่าย้ายข้อมูลใหม่ทั้งระบบ

### Storage Location ซ้ำชื่อได้

เลข plant ต้องไม่ซ้ำกันทั้ง client แต่รหัส storage location ใช้ซ้ำใน plant อื่นได้ [@help-917cbd53] FG01 ของระยองกับ FG01 ของบางนาจึงเป็นคนละที่กัน เวลาคุยกับคลังให้พูดคู่กันเสมอ คือ 1000/FG01 หรือ 1100/FG01

### MM01 ไม่ถาม Purchasing Organization

บน Purchasing view มีแต่ Purchasing Group (`MARC-EKGRP`) ซึ่งเก็บระดับ plant ไม่มีช่อง Purchasing Organization เลย ข้อมูลที่ต่างกันตาม purchasing organization เช่น ราคาซื้อและ lead time ของผู้ขายแต่ละราย อยู่ใน purchasing info record (`EINE-EKORG`) ไม่ได้อยู่ในวัสดุ รายละเอียดอยู่ในบทที่ 7

### Division มีค่าเดียวทั้งบริษัท

Sales Area เกิดจากสามหน่วยรวมกัน คือ sales organization, distribution channel และ division [@help-6f8bc953] แต่ข้อมูลขายของวัสดุ (`MVKE`) มี key แค่สองตัวแรก ส่วน Division เก็บที่ `MARA-SPART` ระดับ client วัสดุหนึ่งรหัสจึงอยู่ได้ division เดียว ใครขอเปลี่ยน Division ของ FG-CABINET-001 ให้ช่องทางขายเดียว ต้องตอบว่าทำไม่ได้ เปลี่ยนแล้วเปลี่ยนทั้งบริษัท

### Warehouse Number มีเฉพาะที่ใช้ WM

Warehouse number กับ storage type มีความหมายก็ต่อเมื่อบริษัทใช้ Warehouse Management [@help-a914c453] บริษัทที่ไม่ใช้จะไม่มี view นี้ให้เลือก ข้อมูลส่วนนี้ลงที่ `MLGN` ต่อ warehouse number และ `MLGT` ต่อ storage type (บทที่ 10)

## หนึ่งรหัสแตกเป็นกี่แถว

FG-CABINET-001 ผลิตที่ระยองและส่งขายจากบางนา ข้อมูลหนึ่งรหัสจึงกระจายแบบนี้

```flow
caption: แถวข้อมูลของ FG-CABINET-001 เมื่อใช้สอง plant หนึ่งช่องทางขาย เส้นประมีเฉพาะบริษัทที่ใช้ WM
colW: 200
gapX: 118
nodes:
  - {id: mara, at: [0, 1], t: "MARA 1 แถว", s: "ทั้ง client", k: doc, fields: ["*MATNR", "MTART = FERT", "MEINS = PC", "SPART = 00"]}
  - {id: marc, at: [1, 0], t: "MARC 2 แถว", s: "MRP, Purchasing", k: pp, fields: ["*WERKS = 1000", "*WERKS = 1100"]}
  - {id: mbew, at: [1, 1], t: "MBEW 2 แถว", s: "ต่อ valuation area", k: fi, fields: ["*BWKEY = 1000", "*BWKEY = 1100"]}
  - {id: mvke, at: [1, 2], t: "MVKE 1 แถว", s: "Sales org. 1 และ 2", k: sd, fields: ["*VKORG = 1000", "*VTWEG = 10"]}
  - {id: mard, at: [2, 0], t: "MARD 2 แถว", s: "Storage", k: pp, fields: ["*1000 / FG01", "*1100 / FG01"]}
  - {id: mlgn, at: [1, 3], t: "MLGN, MLGT", s: "Warehouse Management", k: ext}
edges:
  - [mara, marc, ต่อ plant]
  - [mara, mbew]
  - [mara, mvke, ต่อช่องทางขาย]
  - [marc, mard, ต่อ sloc]
  - [mara, mlgn, "", {dash: true, o: b, i: l}]
```

ข้อมูลระดับ client เช่น คำอธิบาย Base Unit และ Material Group ใช้ร่วมกันทั้งบริษัท [@help-9c14c453] ข้อมูลที่ใช้ได้กับ plant หนึ่งและที่เก็บของ plant นั้น เช่น MRP กับ forecast เก็บระดับ plant [@help-f18abd53] ใช้ตารางนี้ถามตัวเองก่อนแก้ว่าใครจะโดนด้วย

| ระดับ | view ที่เก็บระดับนี้ | key ของแถว | แก้หนึ่งครั้งกระทบ |
|---|---|---|---|
| Client | Basic Data, Classification, คำอธิบาย, หน่วย | วัสดุ | ทุก plant ทุกช่องทางขาย ทันที |
| Plant | Purchasing, MRP, Work Scheduling, Quality, Plant Data | วัสดุ + plant | plant เดียว |
| Valuation area | Accounting, Costing บางส่วน | วัสดุ + valuation area (+ valuation type) | มูลค่าสต็อกของ plant เดียว |
| Storage location | Storage Bin, MRP ระดับ storage location | วัสดุ + plant + storage location | ที่เก็บเดียว |
| Sales org. + channel | Sales org. 1, Sales org. 2, Sales Text | วัสดุ + sales org. + channel | ช่องทางเดียว |
| Warehouse / storage type | Warehouse Mgmt | วัสดุ + warehouse (+ storage type) | คลัง WM เดียว |

คู่มือของ SAP ระบุไว้ด้วยว่าระดับไหนบังคับและระดับไหนเลือกใส่ เช่น MRP, Costing, Quality ต้องมี plant ส่วน Purchasing กับ Storage ใส่ plant หรือไม่ใส่ก็ได้ ข้อมูลที่เห็นจะต่างกันตามที่ใส่ [@help-b714c453] ในหน้างานให้ใส่ plant เสมอเมื่อเปิด Purchasing ไม่อย่างนั้นช่อง Purchasing Group จะไม่โผล่ แล้วคุณจะคิดว่าเป็นเรื่องสิทธิ์

### ฟิลด์ที่อยู่ผิดบ้าน

หลายช่องอยู่บน view ของแผนกหนึ่ง แต่เก็บระดับที่กว้างกว่า view นั้น นี่คือกับดักที่ทำให้คนแก้กระทบ plant อื่นโดยไม่รู้ตัว

| ช่องที่เห็น | เห็นที่ view | เก็บจริงที่ | แปลว่า |
|---|---|---|---|
| Order Unit | Purchasing | `MARA-BSTME` | เปลี่ยนแล้วทุก plant เปลี่ยน |
| Division | Sales org. 1, Basic data 1 | `MARA-SPART` | หนึ่งค่าต่อวัสดุ |
| Gross Weight | Sales, Basic data 1 | `MARA-BRGEW` | ใช้ร่วมกับการขนส่งทุก plant |
| Transportation Group | Sales: General/Plant | `MARA-TRAGR` | ทั้งบริษัท ต่างจาก Loading Group `MARC-LADGR` ที่แยก plant |
| Batch management | Purchasing, Plant Data, Work Scheduling | `MARC-XCHPF` และ `MARA-XCHPF` | ขึ้นกับระดับ batch ที่ตั้งไว้ |
| Delivering Plant | Sales org. 1 | `MVKE-DWERK` | เป็นรหัส plant แต่เก็บต่อช่องทางขาย |

วิธีตรวจที่เร็วที่สุดคือกด F1 แล้วดู Technical Information ตามบทที่ 4 ขึ้นต้นด้วย MARA คือกระทบทั้งบริษัท

## หน้าจอบอกระดับไว้ตรงไหน

จอ Organizational Levels ถามเฉพาะระดับที่ view ซึ่งเลือกไว้ต้องใช้ ถ้าเลือกครบทุกแผนกจะเห็นเต็มแบบนี้

```sapgui
caption: ระดับองค์กรที่ MM01 ถามเมื่อเลือก view ครบทุกแผนก บริษัทที่ไม่ใช้ WM จะไม่เห็นสองช่องล่าง
dialog:
  title: Organizational Levels
  body:
    - group: Organizational levels
      rows:
        - [{l: Plant, v: "1100", w: 6, f4: true, d: Bangna Distribution Center, n: 1}]
        - [{l: Stor. Location, v: FG01, w: 6, f4: true, d: Finished goods, n: 2}]
        - [{l: Sales Org., v: "1000", w: 6, f4: true, d: Thai Cabinet Sales, n: 3}]
        - [{l: Distr. Channel, v: "10", w: 4, f4: true, d: Wholesale}]
        - [{l: Warehouse No., v: "", w: 5, f4: true, n: 4}]
        - [{l: Storage Type, v: "", w: 5, f4: true}]
  buttons: [{t: Continue, ok: true}, "Select View(s)", {t: Cancel, cancel: true}]
notes:
  - "**Plant** ตัวเดียวคุมทั้ง `MARC` และ `MBEW` เมื่อ valuation area เท่ากับ plant"
  - "**Stor. Location** เว้นได้ ถ้าเว้น ระบบซ่อนฟิลด์ระดับนี้เช่น Storage Bin"
  - "**Sales Org.** กับ **Distr. Channel** ต้องใส่คู่กัน ไม่มีช่อง Division เพราะเก็บที่ `MARA`"
  - "**Warehouse No.** มาเมื่อเลือก Warehouse Management view"
```

ใส่ plant 1100 คู่กับ sales org. 1000 ในครั้งเดียวได้ แต่ข้อมูลสองส่วนนี้ลงคนละตารางและไม่เกี่ยวกัน หลัง Enter หัวแท็บจะบอกว่าแท็บนั้นกำลังเขียนลงระดับไหน

```sapgui
caption: หัวของแท็บ Sales org. 1 แสดง sales organization กับ channel ไม่ใช่ plant
tcode: ""
title: "Display Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, {t: Organizational Levels, n: 1}]
tabs: [Basic data 1, Basic data 2, "Sales: sales org. 1", "Sales: sales org. 2", "Sales: General/Plant"]
active: 2
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 40, ro: true}]
      - [{l: Sales Org., v: "1000", w: 5, ro: true, d: Thai Cabinet Sales, n: 2}]
      - [{l: Distr. Chl, v: "10", w: 5, ro: true, d: Wholesale}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, ro: true, d: Piece}, {l: Division, v: "00", w: 4, ro: true, n: 3}]
      - [{l: Sales unit, v: "", w: 4, ro: true}, {l: Material Group, v: FG01, w: 9, ro: true}]
      - [{l: Delivering Plant, v: "1000", w: 5, ro: true, d: Rayong Plant, n: 4}]
notes:
  - "เปลี่ยน plant หรือช่องทางขายโดยไม่ต้องออกจากจอ"
  - "แถวหัวบอกระดับ แท็บ MRP จะเห็น Plant แทน แท็บ Basic data 1 ไม่มีแถวนี้เลย เพราะเป็นระดับ client"
  - "เห็นบนจอขาย แต่เป็น `MARA-SPART`"
  - "`MVKE-DWERK` โรงส่งของที่ระบบเสนอใน sales order"
```

Delivering Plant บนจอนี้เป็นตัวเลือกสุดท้าย เวลาเปิด sales order ระบบดู customer-material info record ก่อน ตามด้วยข้อมูลลูกค้าปลายทาง แล้วค่อยดู Material Master [@help-168bc953] ลูกค้ากรุงเทพฯ ที่ต้องส่งจากบางนาจึงตั้ง 1100 ไว้ที่ลูกค้า ไม่ใช่มาเปลี่ยนช่องนี้ซึ่งกระทบลูกค้าทุกราย

::: tip อ่านแถวหัวก่อนพิมพ์
ถ้าใต้บรรทัด Material มี Plant 1000 ค่าที่แก้มีผลกับระยองเท่านั้น ถ้าไม่มีแถว plant หรือ sales org. เลย ค่าที่แก้มีผลทั้งบริษัท นิสัยนี้กันความผิดพลาดได้มากกว่าการจำตาราง
:::

## วัสดุตัวเดียวใช้สอง plant

ตู้เหล็กผลิตที่ระยอง แล้วโอนไปบางนาเพื่อส่งลูกค้าในกรุงเทพฯ รหัสเดียวกัน แต่สอง plant ใช้คนละวิธี จึงต้องกรอกคนละค่า

| ช่อง | Plant 1000 ระยอง | Plant 1100 บางนา | เหตุผล |
|---|---|---|---|
| MRP Type `MARC-DISMM` | PD | PD | วางแผนทั้งคู่ |
| Procurement Type `MARC-BESKZ` | E ผลิตเอง | F หาจากภายนอก plant | บางนาไม่มีสายผลิต |
| Special procurement `MARC-SOBSL` | ว่าง | key ที่ตั้งไว้ว่าดึงจาก plant 1000 | MRP ของบางนาจะเสนอใบโอน ไม่ใช่ใบสั่งผลิต |
| Planned Delivery Time `MARC-PLIFZ` | ว่าง | 2 วัน | เวลารถวิ่งจากระยอง |
| MRP Controller `MARC-DISPO` | 001 | 001 ของบางนา | รหัสซ้ำได้ แต่คนละคน เพราะ `T024D` ผูกกับ plant |
| Storage Bin `MARD-LGPBE` | A-01-01 | B-12-03 | คนละอาคาร |
| Valuation Class `MBEW-BKLAS` | 7920 | 7920 | บัญชีสินค้าสำเร็จรูปเดียวกัน |
| Standard Price `MBEW-STPRS` | 1,000.00 | 1,000.00 | ตั้งแยกกัน และต่างกันได้ |

ที่เหลือทั้งหมด เช่น คำอธิบาย Base Unit น้ำหนัก Material Group ใช้ค่าเดียวกันเพราะอยู่ระดับ client ใครแก้คำอธิบายที่บางนา ใบสั่งผลิตที่ระยองก็เปลี่ยนตาม

key ของ Special procurement ตั้งใน customizing (ตาราง `T460A`) บริษัทคุณอาจใช้รหัสไม่เหมือนบริษัทอื่น ให้กด F4 แล้วอ่านคำอธิบาย

### โอน 20 ตู้แล้วเกิดอะไรขึ้น

ยอดในตัวอย่างนี้แยกจากออร์เดอร์เดือนธันวาคมในบทที่ 1 ก่อนโอนระยองมี 100 PC บางนามี 20 PC หลังโอน 20 PC ยอดเป็นแบบนี้

```sapgui
caption: MMBE แสดงสต็อกไล่ตามโครงสร้างองค์กรชั้นต่อชั้น
tcode: MMBE
title: "Stock Overview: Basic List"
menu: [List, Edit, Goto, Extras, Environment, System, Help]
apptb: [Detailed Display]
body:
  - group: Selection
    rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 40, ro: true}]
      - [{l: Unit of Measure, v: PC, w: 4, ro: true}]
  - table:
      sel: false
      cols: [{h: Client/Company Code/Plant/Storage Location, w: 46}, {h: Unrestricted use, r: true, w: 17}, {h: Qual. inspection, r: true, w: 16}, {h: Reserved, r: true, w: 12}]
      rows:
        - [{v: Full, n: 1}, "120", "0", "0"]
        - ["    1000 Thai Cabinet Co., Ltd.", "120", "0", "0"]
        - [{v: "        1000 Rayong Plant", n: 2}, "80", "0", "0"]
        - ["            FG01 Finished goods", "80", "0", "0"]
        - [{v: "        1100 Bangna Distribution Center", n: 3}, "40", "0", "0"]
        - ["            FG01 Finished goods", "40", "0", "0"]
status: {k: S, t: ""}
notes:
  - "ยอดทั้ง client รวมแล้วเท่าเดิม 120 PC"
  - "ลดจาก 100 เหลือ 80"
  - "เพิ่มจาก 20 เป็น 40 ถ้าบางนาไม่มีแถวเลย แปลว่ายังไม่ได้ extend"
```

จำนวนรวมไม่เปลี่ยน แต่บัญชีเปลี่ยน เพราะสอง plant อยู่คนละ valuation area การโอนข้าม valuation area ทำให้เกิดเอกสารบัญชีคู่กับ material document [@help-b664bd53] มูลค่า 20 × 1,000.00 = 20,000 บาท ออกจากสต็อกระยองเข้าสต็อกบางนา บัญชีตัวอย่างเป็น 1130300 ทั้งสองฝั่งเพราะใช้ valuation class เดียวกัน ถ้าย้ายระหว่าง storage location ใน plant เดียวกันจะไม่มีเอกสารบัญชี มีแต่ material document

ถ้าบัญชีตั้งราคามาตรฐานที่บางนาเป็น 1,020.00 โดยไม่ได้ตั้งใจ การโอน 20 PC จะมีผลต่าง 400 บาทไปลงบัญชีรายได้หรือค่าใช้จ่ายจากการโอนทุกครั้ง [@help-a35eb653] (transaction key AUM ดูบทที่ 17) ต้นทุนไม่ได้เปลี่ยนจริง มีแต่คนต้องมานั่งหาสาเหตุปลายเดือน

ปลายทางต้องมีข้อมูลระดับ plant อยู่แล้วก่อนโอน ส่วน storage location ระบบสร้างให้ได้ถ้า customizing อนุญาต [@help-b964bd53]

## ระบบหาแถวอย่างไรตอนรับของ

ตอนโพสต์ของเข้า plant 1100 ระบบต้องหาสามแถวให้ครบ ขาดแถวไหนก็หยุดที่ข้อความนั้น ข้อความในรูปคือตัวที่เจอบ่อย เลขจริงอาจต่างไปตามโปรแกรมที่ใช้

```flow
caption: ลำดับการหาข้อมูลแบบย่อเมื่อรับของเข้า 1100/FG01 และทางแก้ของแต่ละจุด
colW: 214
gapX: 92
nodes:
  - {id: s, at: [0, 0], t: "MIGO รับเข้า 1100 / FG01", k: start}
  - {id: q1, at: [0, 1], t: "มีแถวใน MARC ของ 1100 ไหม", k: dec}
  - {id: e1, at: [1, 1], t: "M7 001", s: "Check table MARC: entry", k: warn}
  - {id: f1, at: [2, 1], t: "MM01 extend plant 1100", s: "Purchasing, MRP, Storage"}
  - {id: q2, at: [0, 2], t: "มีแถวใน MBEW ของ 1100 ไหม", k: dec}
  - {id: e2, at: [1, 2], t: "M7 090", s: "Accounting data", k: warn}
  - {id: f2, at: [2, 2], t: "ขอบัญชีเปิด Accounting 1", s: "ที่ plant 1100"}
  - {id: q3, at: [0, 3], t: "มีแถวใน MARD ของ FG01 ไหม", k: dec}
  - {id: e3, at: [1, 3], t: "M7 503", s: "No storage location data", k: warn}
  - {id: f3, at: [2, 3], t: "เปิดด้วย MMSC", s: "หรือให้ระบบสร้างเองที่ OMB3"}
  - {id: ok, at: [0, 4], t: "โพสต์ได้", k: start}
edges:
  - [s, q1]
  - [q1, e1, ไม่มี]
  - [e1, f1, แก้]
  - [q1, q2, มี]
  - [q2, e2, ไม่มี]
  - [e2, f2, แก้]
  - [q2, q3, มี]
  - [q3, e3, ไม่มี]
  - [e3, f3, แก้]
  - [q3, ok, มี]
```

### แถวระดับ storage location เกิดได้สามทาง

ถ้าไม่มีแถวใน `MARD` ระบบเก็บยอดของที่นั่นไม่ได้ และนับสต็อกก็ไม่ได้ [@help-f362bd53] แถวนี้เกิดจาก

1. ใส่ Stor. Location ตอน `MM01` เหมาะกับตัวที่รู้ bin แน่นอนแล้ว
2. `MMSC` (เมนู Other > Enter storage locations) ใส่วัสดุกับ plant แล้วพิมพ์รายชื่อที่เก็บทีเดียวหลายแห่ง [@help-6615c453]
3. ปล่อยให้ระบบสร้างเองตอนรับของครั้งแรก ต้องเปิดไว้ใน customizing ตาม plant และ movement type (`OMB3` ฝั่งรับ `OMB2` ฝั่งจ่าย) และใช้ได้กับสต็อกปกติ ไม่รวม special stock [@help-f362bd53]

ทางที่สามสะดวกจนหลายบริษัทเปิดหมด ผลข้างเคียงคือพิมพ์ storage location ผิดหนึ่งครั้ง ระบบก็ยอมสร้างแถวใหม่ให้ เหล็กแผ่นไปโผล่ใน FG01 โดยไม่มีคำเตือน plant ที่ใช้คนหน้างานหลายกะ ควรปิดทางนี้หรือจำกัดเฉพาะ movement type ที่จำเป็น

## ตรวจว่าอะไรผูกกับอะไร

ก่อน extend วัสดุร้อยตัวไป plant ใหม่ ตรวจก่อนว่า plant นั้นผูกครบ ใช้ `SE16N` ดูตารางเหล่านี้ได้โดยไม่ต้องมีสิทธิ์ customizing

| คำถาม | เปิดตาราง | ดูฟิลด์ | แก้ที่ |
|---|---|---|---|
| Plant 1100 อยู่ company code ไหน | `T001W` แล้วต่อด้วย `T001K` | `T001W-BWKEY` ต่อไปที่ `T001K-BUKRS` | `OX18` |
| Plant 1100 มีที่เก็บอะไรบ้าง | `T001L` | `T001L-LGORT`, `T001L-LGOBE` | `OX09` |
| Purch. org. ไหนซื้อให้ plant นี้ได้ | `T024W` | `T024W-EKORG` | `OX17` |
| Purch. org. ผูกกับบริษัทไหน | `T024E` | `T024E-BUKRS` ว่างได้ | `OX01` |
| Sales org. อยู่บริษัทไหน | `TVKO` | `TVKO-BUKRS` | `OVX3` |
| ช่องทางขายนี้ใช้กับ sales org. ได้ไหม | `TVKOV` | `TVKOV-VTWEG` | `OVXK` |
| ขายช่องทางนี้ส่งจาก plant ไหนได้ | `TVKWZ` | `TVKWZ-WERKS` | `OVX6` |
| Sales area ครบสามตัวไหม | `TVTA` | `TVTA-SPART` | `OVXG` |
| Purchasing Group 101 คือใคร | `T024` | `T024-EKNAM` | `OME4` |

```sapgui
caption: ตรวจว่าสอง plant อยู่ company code เดียวกัน โดยเปิดตาราง T001K
tcode: SE16N
title: General Table Display
menu: [Table, Edit, Goto, Extras, Environment, System, Help]
apptb: [Online, Background]
body:
  - rows:
      - [{l: Table, v: T001K, w: 18, f4: true, d: Valuation area, n: 1}]
      - [{l: Maximum No. of Hits, v: "500", w: 8}]
  - table:
      cols: [{h: ValA, w: 8}, {h: ValGrpCode, w: 12}, {h: CoCd, w: 8}]
      rows:
        - ["1000", {v: "0001", n: 2}, {v: "1000", n: 3}]
        - ["1100", "0001", "1000"]
status: {k: S, t: ""}
notes:
  - "ในระบบจริงผลลัพธ์อยู่จอถัดไปหลังกด F8 ในรูปรวมไว้ด้วยกัน"
  - "`T001K-BWMOD` กลุ่มที่บัญชีใช้แยก G/L ตาม plant รหัส 0001 เป็นตัวอย่าง (บทที่ 18)"
  - "`T001K-BUKRS` ทั้งคู่เป็น 1000 จึงโอนข้าม plant ได้โดยไม่ต้องมีการขายระหว่างบริษัท"
```

Plant เปิดใหม่ที่คัดลอกจาก plant เดิมด้วย `EC02` จะได้การผูกส่วนใหญ่ตามมาด้วย ถ้าสร้างเองทีละตัวใน `OX10` ให้ไล่ตารางข้างบนทุกแถว สองแถวที่ลืมกันบ่อยคือ `T024W` กับ `TVKWZ`

## ผิดตรงไหนบ่อย

| ข้อความ | เกิดอะไรขึ้น | ทำอย่างไร |
|---|---|---|
| `M3 351` Material & not maintained in plant & | เปิด MM02 หรือ MM03 ด้วย plant ที่ยังไม่ได้ extend | ตรวจเลข plant ก่อน ถ้าถูกแล้วค่อย extend ด้วย `MM01` |
| `M3 307` Material already maintained for this transaction/event | ใช้ `MM01` กับ view และ plant ที่มีข้อมูลครบแล้ว | ถ้าตั้งใจ extend แปลว่าใส่ plant ผิด ถ้าตั้งใจแก้ให้ใช้ `MM02` |
| `M3 352` Material & in SLoc & of plant & not maintained | ใส่ storage location ที่ยังไม่มีแถวใน `MARD` | เว้น storage location หรือเปิดด้วย `MMSC` |
| `M3 103` Storage location & does not exist in plant & | รหัสที่เก็บไม่มีใน plant นี้ เช่น RM01 กับ 1100 | ดู `T001L` แล้วใช้รหัสที่มี |
| `M3 355` Sales org. & dist. channel & not maintained for mat. | ไม่มีแถวใน `MVKE` ของช่องทางนั้น | extend Sales view |
| `ME 004` Purchasing organization & not responsible for plant & | ไม่มีแถวใน `T024W` | แจ้งทีม customizing ไม่ใช่ปัญหาของวัสดุ |
| `ME 046` Material & not maintained by Purchasing | extend plant แล้วแต่ข้าม Purchasing view | เพิ่ม Purchasing view ที่ plant นั้น |
| `V1 382` Material &1 is not defined for sales org.&2, distr.chan.&3, language &4 | ขายช่องทางที่ยังไม่ได้เปิด | extend Sales view ของ channel นั้น |

ข้อความทั้งหมดมาจาก message class จริง [@ds-m3; @ds-me; @ds-m7; @ds-v1] ตัวแปร & ในข้อความคือที่ที่ระบบใส่เลขวัสดุหรือ plant ให้ อ่านค่าตรงนั้นก่อนเสมอ หลายเคสจบตรงที่เห็นว่า plant ไม่ใช่ตัวที่ตั้งใจ

::: case Plant ถูกเติมให้เอง
ผู้วางแผนได้รับรายการ reorder point ใหม่ของบางนา 40 รหัส เปิด `MM02` ทีละตัว แต่ parameter WRK ใน `SU3` ของเขาตั้งเป็น 1000 จอ Organizational Levels จึงขึ้น 1000 มาให้ และเขากด Enter ผ่านทุกครั้ง ทั้ง 40 รหัสถูกแก้ที่ระยองแทน ระบบขึ้น "changed" สีเขียวทุกตัว

สัปดาห์ต่อมา MRP ของระยองเสนอซื้อ TG-LOCK-001 ช้าไป เพราะ reorder point 200 ถูกทับเหลือ 30 ส่วนบางนาไม่มีใบเสนอซื้อเลย ตามรอยได้จาก `MM04` ซึ่งเก็บค่าเก่าไว้ แต่ต้องคืนค่าทีละตัว วิธีกันคือดูแถวหัวของแท็บ MRP 1 ให้เห็น Plant 1100 ก่อนพิมพ์ตัวแรก
:::

::: warn extend ผิด plant แล้วลบไม่ได้
ไม่มีปุ่มย้อน แถวที่เกิดใน `MARC` อยู่ตรงนั้นไปจนกว่าจะ archive ทำได้แค่ตั้ง deletion flag ระดับ plant ด้วย `MM06` แล้วใส่ MRP Type `ND` กันไม่ให้ MRP หยิบไปวางแผน รายละเอียดอยู่ในบทที่ 15
:::

::: s4 ใน S/4HANA
โครงสร้างองค์กรและตารางฝั่งตั้งค่าในบทนี้ใช้ชุดเดิม หน้าจอ `MM01` ก็ถามระดับเดิม ที่ต่างคือ `MARC`, `MARD` และ `MBEW` ยอดสต็อกกับมูลค่าคำนวณจาก `MATDOC` และ Material Ledger ตอนอ่าน ไม่ได้เก็บนิ่งไว้ในคอลัมน์เดิม อ่านผ่าน `SE16N` ได้ค่าถูกต้อง แต่ห้ามโปรแกรมใดเขียนตรง ส่วนระบบที่ใช้ EWM แทน WM จะไม่ใช้ `MLGN` กับ `MLGT` เป็นหลัก ดูบทที่ 21
:::

::: check ก่อน extend ไป plant ใหม่
- `T001K` มี plant นี้และผูกกับ company code ที่ถูก
- `T001L` มี storage location ที่จะใช้
- `T024W` มี purchasing organization ที่จะซื้อให้
- `TVKWZ` มี plant นี้ ถ้าจะใช้ส่งขาย
- รู้ว่า plant ใหม่หาของจากไหน ซื้อ ผลิต หรือโอน เพื่อเลือก Procurement Type
- บัญชีบอกราคาตั้งต้นของ plant ใหม่แล้ว
:::
