# โครงสร้างองค์กรกับระดับข้อมูล

ฝ่าย master data กับคลังมักเถียงกันว่า "วัสดุตัวนี้มีในระบบแล้ว" กับ "แต่ระบบบอกว่าไม่มี" ทั้งสองคนพูดถูก คนแรกดูระดับ client คือดูทั้งระบบ คนหลังทำงานที่ plant 1100 ซึ่งยังไม่มีใครเปิดข้อมูลของวัสดุตัวนี้ให้

วัสดุหนึ่งรหัสมีข้อมูลหลายแถว แต่ละแถวเก็บคนละระดับองค์กร ถ้ารู้ว่าช่องไหนอยู่ระดับไหน จะตอบได้ว่าแก้แล้วกระทบใคร และเมื่อเจอ error จะรู้ว่าขาดข้อมูลแถวไหน

## โครงสร้างของบริษัทตัวอย่าง

```flow
caption: โครงสร้างของไทยแคบิเนตใน client 100 ชื่อบนเส้นคือตารางที่เก็บว่าใครผูกกับใคร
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

ทุกเส้นวิ่งเข้าหา plant เพราะจัดซื้อ ผลิต คลัง ขาย และบัญชีใช้ข้อมูลของ plant ร่วมกัน แต่ละ plant ต้องผูกกับ company code เสมอ และต้องผูกกับ purchasing organization อย่างน้อยหนึ่งแห่ง ส่วนการผูก purchasing organization กับ company code นั้น SAP ให้เลือกว่าจะผูกหรือไม่ก็ได้ [@help-2b7eb653]

| หน่วย | คืออะไร | ตาราง | T-code ที่ใช้ตั้งค่า |
|---|---|---|---|
| Client 100 | ชั้นบนสุดของระบบ ข้อมูลหลักแยกขาดจาก client อื่น | ฟิลด์ MANDT ในเกือบทุกตาราง | ทีม Basis (ผู้ดูแลระบบ) เป็นคนตั้ง |
| Company Code 1000 | บริษัทหรือหน่วยที่ทำงบการเงินของตัวเอง | `T001` | `OX02` |
| Plant 1000, 1100 | โรงงาน คลังสินค้า หรือที่ให้บริการ | `T001W` | `OX10` |
| Valuation Area 1000, 1100 | ระดับที่ระบบใช้เก็บมูลค่าสต็อก | `T001K` | `OX14` |
| Storage Location RM01, SF01, FG01, SP01 | ที่เก็บของย่อยภายใน plant | `T001L` | `OX09` |
| Purchasing Organization 1000 | หน่วยที่ต่อรองและรับผิดชอบการซื้อ | `T024E` | `OX08` |
| Purchasing Group 101 | ผู้ซื้อหนึ่งคนหรือหนึ่งทีม | `T024` | `OME4` |
| Sales Organization 1000 | หน่วยที่รับผิดชอบการขาย | `TVKO` | `OVX5` |
| Distribution Channel 10 | ช่องทางขาย เช่น ขายส่ง | `TVTW` | `OVXI` |
| Division 00 | กลุ่มผลิตภัณฑ์ | `TSPA` | `OVXB` |
| MRP Controller 001 | คนวางแผนของ plant นั้น | `T024D` | `OMD0` |

คน master data ไม่ได้ตั้งหน่วยเหล่านี้เอง ทีม customizing (ทีมตั้งค่าระบบ) ตั้งในระบบทดสอบแล้วส่งขึ้น production ให้ งานของเราคือรู้ว่ามีหน่วยไหนอยู่แล้ว และใช้รหัสให้ถูก

## หน่วยที่เข้าใจผิดกันบ่อย

### Company Code ไม่มีช่องให้กรอกใน MM01

ใน MM01 ไม่มีช่อง Company Code เพราะระบบหาเองได้ เวลาบันทึกหรือโพสต์ คุณใส่แค่ plant กับ storage location แล้วระบบหา company code จาก plant ผ่าน valuation area [@help-38b1ba53] ถ้า plant ผูกผิดบริษัท เงินก็ลงงบผิดบริษัท โดยที่บนจอของคนหน้างานไม่มีอะไรผิดปกติเลย ข้อยกเว้นคือระบบที่คุมมูลค่าระดับ company code จอ Organizational Levels จะถาม Company Code แทน plant ตอนเปิด Accounting [@help-b714c453]

### Plant กับ Valuation Area

Valuation area คือระดับที่ระบบเก็บมูลค่าสต็อก ตั้งได้สองแบบ คือหนึ่ง plant ต่อหนึ่ง valuation area หรือทั้ง company code เป็น valuation area เดียว [@help-38b1ba53] โดยทั่วไปใช้แบบแรก [@help-f18abd53] ไทยแคบิเนตก็เช่นกัน รหัส 1000 ในช่อง Plant กับใน `MBEW-BWKEY` จึงเป็นเลขเดียวกัน

การเลือกนี้มีผลกับทุก client ในระบบ เลือกแยกทีละบริษัทไม่ได้ [@help-c4dcd353] ถ้าไม่ได้คุมมูลค่าระดับ plant จะเปิด Costing view ไม่ได้เลย [@help-2615c453] โรงงานที่คิดต้นทุนการผลิตจึงใช้ plant แทบทั้งหมด ระบบที่มีสต็อกแล้วไม่ควรคิดเปลี่ยน เพราะงานใหญ่เท่ากับย้ายข้อมูลใหม่ทั้งระบบ

### Storage Location ใช้รหัสซ้ำข้าม plant ได้

รหัส plant ต้องไม่ซ้ำกันทั้ง client แต่รหัส storage location ใช้ซ้ำใน plant อื่นได้ [@help-917cbd53] FG01 ของระยองกับ FG01 ของบางนาจึงเป็นคนละที่กัน เวลาคุยกับคลังให้บอก plant ด้วยเสมอ เช่น 1000/FG01 หรือ 1100/FG01

### MM01 ไม่ถาม Purchasing Organization

Purchasing view มีแต่ช่อง Purchasing Group (`MARC-EKGRP`) ซึ่งเก็บระดับ plant ไม่มีช่อง Purchasing Organization ข้อมูลที่ต่างกันตาม purchasing organization เช่น ราคาซื้อและ lead time ของผู้ขายแต่ละราย อยู่ใน purchasing info record (`EINE-EKORG`) ซึ่งเก็บแยกจากวัสดุ (บทที่ 7)

### วัสดุหนึ่งรหัสมี Division ได้ค่าเดียว

Sales Area เกิดจากสามหน่วยรวมกัน คือ sales organization, distribution channel และ division [@help-6f8bc953] แต่ข้อมูลขายของวัสดุ (`MVKE`) แยกตามสองตัวแรกเท่านั้น ส่วน Division เก็บที่ `MARA-SPART` ระดับ client วัสดุหนึ่งรหัสจึงอยู่ได้ division เดียว ถ้ามีคนขอเปลี่ยน Division ของ FG-CABINET-001 เฉพาะช่องทางขายเดียว ต้องตอบว่าทำไม่ได้ เพราะเปลี่ยนแล้วมีผลกับทุกช่องทาง

### Warehouse Number มีเฉพาะบริษัทที่ใช้ WM

WM (Warehouse Management) คือโมดูลที่คุมตำแหน่งของในคลังละเอียดกว่า storage location ช่อง Warehouse number กับ Storage type มีความหมายก็ต่อเมื่อบริษัทใช้ WM [@help-a914c453] ถ้าไม่ใช้ จะไม่ต้องกรอก view นี้ ข้อมูลส่วนนี้เก็บที่ `MLGN` แยกตาม warehouse number และ `MLGT` แยกตาม storage type (บทที่ 10)

## วัสดุหนึ่งรหัสมีข้อมูลกี่แถว

FG-CABINET-001 ผลิตที่ระยอง และบางส่วนโอนไปเก็บที่บางนา ข้อมูลของรหัสเดียวจึงแยกเก็บเป็นหลายแถวแบบนี้

```flow
caption: แถวข้อมูลของ FG-CABINET-001 เมื่อใช้สอง plant และหนึ่งช่องทางขาย เส้นประมีเฉพาะบริษัทที่ใช้ WM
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

ถ้าอยากรู้ว่าวัสดุตัวหนึ่งเปิดไว้ที่ plant ไหนแล้ว ให้เปิด `SE16N` ดูตาราง `MARC` ใส่เลขวัสดุแล้วกด F8 หนึ่งแถวคือหนึ่ง plant

ข้อมูลระดับ client เช่น คำอธิบาย Base Unit และ Material Group ใช้ร่วมกันทั้งบริษัท [@help-9c14c453] ข้อมูลที่ใช้เฉพาะ plant หนึ่งและที่เก็บของ plant นั้น เช่น MRP กับ forecast (การพยากรณ์ความต้องการ) เก็บระดับ plant [@help-f18abd53] ก่อนแก้ค่าใด ให้ดูจากตารางนี้ว่ากระทบใครบ้าง

| ระดับ | view ที่เก็บระดับนี้ | หนึ่งแถวแยกตาม | แก้หนึ่งครั้งกระทบ |
|---|---|---|---|
| Client | Basic Data, Classification, คำอธิบาย, หน่วย | วัสดุ | ทุก plant และทุกช่องทางขาย ทันที |
| Plant | Purchasing, MRP, Work Scheduling, Quality, Plant Data | วัสดุ + plant | plant เดียว |
| Valuation area | Accounting, Costing บางส่วน | วัสดุ + valuation area (+ valuation type ถ้าแยกราคาหลายชุดใน plant เดียว) | มูลค่าสต็อกของ plant เดียว |
| Storage location | Storage Bin (ตำแหน่งวางของ), MRP ระดับ storage location | วัสดุ + plant + storage location | storage location เดียว |
| Sales org. + channel | Sales org. 1, Sales org. 2, Sales Text | วัสดุ + sales org. + channel | ช่องทางขายเดียว |
| Warehouse / storage type | Warehouse Mgmt | วัสดุ + warehouse (+ storage type) | คลัง WM เดียว |

SAP ระบุไว้ด้วยว่า view ไหนบังคับให้ใส่ระดับใด เช่น MRP, Costing, Quality ต้องมี plant ส่วน Purchasing กับ Storage จะใส่ plant หรือไม่ก็ได้ แต่ช่องที่เห็นจะต่างกัน [@help-b714c453] เวลาเปิด Purchasing ให้ใส่ plant เสมอ ไม่อย่างนั้นช่อง Purchasing Group จะไม่ขึ้นมา และอาจเข้าใจผิดว่าเป็นเรื่องสิทธิ์

### ช่องที่เก็บคนละระดับกับแท็บที่เห็น

บางช่องอยู่บนแท็บของแผนกหนึ่ง แต่เก็บในระดับที่กว้างกว่าแท็บนั้น คนที่แก้จึงอาจกระทบ plant อื่นโดยไม่รู้ตัว

| ช่องที่เห็น | เห็นที่ view | เก็บจริงที่ | แก้แล้วเกิดอะไร |
|---|---|---|---|
| Order Unit | Purchasing | `MARA-BSTME` | เปลี่ยนพร้อมกันทุก plant |
| Division | Sales org. 1, Basic data 1 | `MARA-SPART` | เปลี่ยนทุกช่องทางขาย เพราะมีค่าเดียวต่อวัสดุ |
| Gross Weight | Sales, Basic data 1 | `MARA-BRGEW` | น้ำหนักที่ใช้คิดขนส่งเปลี่ยนทุก plant |
| Transportation Group | Sales: General/Plant | `MARA-TRAGR` | เปลี่ยนทั้งบริษัท ต่างจาก Loading Group `MARC-LADGR` ในแท็บเดียวกันที่แยกตาม plant |
| Batch management | Purchasing, Plant Data, Work Scheduling | `MARC-XCHPF` และ `MARA-XCHPF` | มีผล plant เดียวหรือทั้งบริษัท ขึ้นกับว่าบริษัทตั้งเลข batch ไว้ที่ระดับไหน (บทที่ 21) |
| Delivering Plant | Sales org. 1 | `MVKE-DWERK` | เปลี่ยนเฉพาะช่องทางขายนั้น ค่าในช่องเป็นรหัส plant แต่ไม่ได้เก็บแยกตาม plant |

วิธีตรวจที่เร็วที่สุดคือวางเคอร์เซอร์ในช่อง กด F1 แล้วดู Technical Information (บทที่ 4) ถ้าชื่อตารางเป็น MARA แปลว่าแก้แล้วกระทบทั้งบริษัท

## ดูจากหน้าจอว่ากำลังแก้ระดับไหน

จอ Organizational Levels ขึ้นมาหลังเลือก view และถามเฉพาะระดับที่ view เหล่านั้นต้องใช้ ถ้าเลือกครบทุกแผนกจะเห็นช่องเต็มแบบนี้

```sapgui
caption: ระดับองค์กรที่ MM01 ถามเมื่อเลือก view ครบทุกแผนก สองช่องล่างขึ้นเฉพาะเมื่อเลือก Warehouse Management view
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
  - "**Plant** ช่องเดียวใช้กับทั้ง `MARC` และ `MBEW` เมื่อ valuation area เท่ากับ plant"
  - "**Stor. Location** เว้นได้ แต่ถ้าเว้น ระบบจะซ่อนช่องระดับนี้ เช่น Storage Bin"
  - "**Sales Org.** กับ **Distr. Channel** ต้องใส่คู่กัน ไม่มีช่อง Division เพราะเก็บที่ `MARA`"
  - "**Warehouse No.** ขึ้นมาเมื่อเลือก Warehouse Management view"
```

ใส่ plant 1100 คู่กับ sales org. 1000 ในครั้งเดียวได้ ข้อมูลสองส่วนนี้ลงคนละตารางและไม่เกี่ยวกัน หลังกด Enter ระบบเปิดจอข้อมูล แถวบนสุดของแต่ละแท็บบอกว่ากำลังเขียนลงระดับไหน

```sapgui
caption: แถวบนสุดของแท็บ Sales org. 1 แสดง sales organization กับ channel แต่ไม่แสดง plant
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
  - "กดปุ่มนี้เพื่อเปลี่ยน plant หรือช่องทางขายโดยไม่ต้องออกจากจอ"
  - "แถวนี้บอกระดับ ในแท็บ MRP จะเห็น Plant แทน ส่วนแท็บ Basic data 1 ไม่มีแถวนี้ เพราะเป็นระดับ client"
  - "Division เห็นบนจอขาย แต่เก็บที่ `MARA-SPART` ระดับ client"
  - "`MVKE-DWERK` คือ plant ที่ระบบเสนอให้ส่งของใน sales order"
```

ระบบใช้ Delivering Plant บนจอนี้เป็นลำดับสุดท้าย เวลาเปิด sales order จะดู customer-material info record (ข้อตกลงของลูกค้ารายนั้นกับวัสดุตัวนั้น) ก่อน ตามด้วยข้อมูลของลูกค้าปลายทาง แล้วค่อยดู Material Master [@help-168bc953] ถ้าลูกค้ากรุงเทพฯ ต้องส่งจากบางนา ให้ตั้ง 1100 ไว้ที่ข้อมูลลูกค้า อย่าเปลี่ยนช่องนี้ เพราะจะกระทบลูกค้าทุกราย

::: tip อ่านแถวบนสุดก่อนพิมพ์
ถ้าใต้บรรทัด Material มี Plant 1000 ค่าที่แก้มีผลกับระยองเท่านั้น ถ้าไม่มีแถว plant หรือ sales org. เลย ค่าที่แก้มีผลทั้งบริษัท
:::

## วัสดุตัวเดียวใช้สอง plant

ตู้เหล็กผลิตที่ระยอง แล้วโอนบางส่วนไปบางนาเพื่อส่งลูกค้าในกรุงเทพฯ (ใบขายในบทที่ 1 ส่งตรงจากระยอง) ทั้งสอง plant ใช้รหัสเดียวกัน แต่หาของคนละวิธี จึงต้องกรอกค่าระดับ plant แยกกัน

| ช่อง | Plant 1000 ระยอง | Plant 1100 บางนา | เหตุผล |
|---|---|---|---|
| MRP Type `MARC-DISMM` | PD | PD | ใช้ MRP วางแผนทั้งสองที่ |
| Procurement Type `MARC-BESKZ` | E ผลิตเอง | F หาจากภายนอก plant | บางนาไม่มีสายการผลิต |
| Special procurement `MARC-SOBSL` | ว่าง | key ที่ตั้งไว้ว่าดึงของจาก plant 1000 | MRP ของบางนาจะเสนอใบโอนจากระยอง แทนที่จะเสนอซื้อจากผู้ขาย |
| Planned Delivery Time `MARC-PLIFZ` | ว่าง | 2 วัน | เวลาขนส่งจากระยอง |
| MRP Controller `MARC-DISPO` | 001 | 001 ของบางนา | รหัสเหมือนกันแต่เป็นคนละคน เพราะ `T024D` เก็บแยกตาม plant |
| Storage Bin `MARD-LGPBE` | A-01-01 | B-12-03 | เก็บคนละอาคาร |
| Valuation Class `MBEW-BKLAS` | 7920 | 7920 | ลงบัญชีสินค้าสำเร็จรูปเดียวกัน |
| Standard Price `MBEW-STPRS` | 1,000.00 | 1,000.00 | ตั้งแยกกัน จึงต่างกันได้ |

ข้อมูลที่เหลือ เช่น คำอธิบาย Base Unit น้ำหนัก และ Material Group อยู่ระดับ client จึงใช้ค่าเดียวกัน ถ้าบางนาแก้คำอธิบาย ระยองก็จะเห็นคำอธิบายใหม่ด้วย

key ของ Special procurement ตั้งใน customizing (ตาราง `T460A`) แต่ละบริษัทใช้รหัสไม่เหมือนกัน ให้กด F4 ที่ช่องแล้วอ่านคำอธิบาย

### โอน 20 ตู้แล้วเกิดอะไรขึ้น

ตัวอย่างนี้แยกจากใบขายเดือนธันวาคมในบทที่ 1 ก่อนโอน ระยองมี 100 PC และบางนามี 20 PC เมื่อโอนไปบางนา 20 PC แล้วเปิด `MMBE` จะเห็นแบบนี้

```sapgui
caption: MMBE แสดงสต็อกไล่ตามโครงสร้างองค์กร จาก client ลงไปถึง storage location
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
  - "Full คือยอดรวมทั้ง client ยังเป็น 120 PC เท่าเดิม"
  - "ระยองลดจาก 100 เหลือ 80"
  - "บางนาเพิ่มจาก 20 เป็น 40 ถ้าไม่มีแถวบางนาเลย แปลว่ายังไม่ได้ extend"
```

จำนวนรวมไม่เปลี่ยน แต่มีการลงบัญชี เพราะสอง plant อยู่คนละ valuation area การโอนแบบนี้ทำให้เกิดเอกสารบัญชีคู่กับ material document [@help-b664bd53] มูลค่า 20 × 1,000.00 = 20,000 บาทออกจากสต็อกระยองเข้าสต็อกบางนา ในตัวอย่างทั้งสองฝั่งเป็นบัญชี 1130300 เพราะใช้ valuation class เดียวกัน แต่ถ้าย้ายระหว่าง storage location ใน plant เดียวกัน จะมีแค่ material document ไม่มีเอกสารบัญชี

ถ้าราคามาตรฐานที่บางนาถูกตั้งเป็น 1,020.00 โดยไม่ได้ตั้งใจ การโอน 20 PC จะเกิดผลต่าง 400 บาททุกครั้ง และไปลงบัญชีรายได้หรือค่าใช้จ่ายจากการโอน [@help-a35eb653] (transaction key AUM ดูบทที่ 17) ต้นทุนจริงไม่ได้เปลี่ยน แต่บัญชีต้องมาหาสาเหตุตอนสิ้นเดือน

plant ปลายทางต้องมีข้อมูลวัสดุระดับ plant อยู่แล้วก่อนโอน ส่วนข้อมูลระดับ storage location ระบบสร้างให้ได้ถ้า customizing อนุญาต [@help-b964bd53]

## ตอนรับของ ระบบตรวจข้อมูลแถวไหนบ้าง

เมื่อรับของเข้า plant 1100 ระบบต้องหาข้อมูลให้ครบสามแถว ถ้าขาดแถวไหน จะโพสต์ไม่ผ่านและขึ้นข้อความของแถวนั้น ข้อความในรูปคือตัวที่เจอบ่อย เลขจริงอาจต่างไปตามโปรแกรมที่ใช้

```flow
caption: ลำดับการตรวจแบบย่อเมื่อรับของเข้า 1100/FG01 และวิธีแก้ของแต่ละจุด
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
  - {id: f3, at: [2, 3], t: "เปิดด้วย MMSC", s: "หรือเปิดให้ระบบสร้างเอง"}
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

### แถวระดับ storage location เกิดได้สามวิธี

ถ้าไม่มีแถวใน `MARD` ระบบจะเก็บยอดของ storage location นั้นไม่ได้ และนับสต็อกก็ไม่ได้ [@help-f362bd53] แถวนี้เกิดได้สามวิธี

1. ใส่ Stor. Location ตอนทำ `MM01` เหมาะกับวัสดุที่รู้แน่นอนแล้วว่าเก็บที่ไหน
2. ใช้ `MMSC` (เมนู Other > Enter storage locations) ใส่วัสดุกับ plant แล้วพิมพ์ storage location ได้ทีเดียวหลายแห่ง [@help-6615c453]
3. ให้ระบบสร้างเองตอนรับของครั้งแรก ต้องเปิดไว้ใน customizing ทั้งสองระดับ คือเปิดให้ plant นั้นที่ `OMJ8` และเปิดให้ movement type ซึ่งคือรหัสสามหลักที่บอกชนิดการรับจ่าย (`OMB3` ฝั่งรับ `OMB2` ฝั่งจ่าย) ถ้าเปิดแค่ระดับเดียว ระบบจะไม่สร้างแถวให้ วิธีนี้ใช้กับสต็อกปกติเท่านั้น ไม่รวม special stock เช่น ของฝากขาย [@help-f362bd53]

วิธีที่สามสะดวก หลายบริษัทจึงเปิดไว้ทั้งหมด ผลเสียคือถ้าพิมพ์ storage location ผิดหนึ่งครั้ง ระบบก็สร้างแถวใหม่ให้โดยไม่เตือน เช่น เหล็กแผ่นไปอยู่ใน FG01 ถ้า plant มีคนรับของหลายกะ ควรปิดวิธีนี้ หรือเปิดเฉพาะ movement type ที่จำเป็น

## ตรวจว่าหน่วยไหนผูกกับหน่วยไหน

ก่อน extend วัสดุร้อยตัวไป plant ใหม่ ให้ตรวจก่อนว่า plant นั้นผูกไว้ครบ เปิดตารางเหล่านี้ด้วย `SE16N` ได้โดยไม่ต้องมีสิทธิ์ customizing ถ้าไม่มีสิทธิ์ `SE16N` ให้ขอทีมไอทีตรวจตามรายการนี้

| คำถาม | เปิดตาราง | ดูฟิลด์ | ถ้าผิด แก้ที่ |
|---|---|---|---|
| Plant 1100 อยู่ company code ไหน | `T001W` แล้วต่อด้วย `T001K` | เอาค่า `T001W-BWKEY` ไปหา `T001K-BUKRS` | `OX18` |
| Plant 1100 มี storage location อะไรบ้าง | `T001L` | `T001L-LGORT` รหัส, `T001L-LGOBE` ชื่อ | `OX09` |
| Purch. org. ไหนซื้อให้ plant นี้ได้ | `T024W` | `T024W-EKORG` | `OX17` |
| Purch. org. ผูกกับบริษัทไหน | `T024E` | `T024E-BUKRS` ว่างได้ถ้าไม่ได้ผูก | `OX01` |
| Sales org. อยู่บริษัทไหน | `TVKO` | `TVKO-BUKRS` | `OVX3` |
| ช่องทางขายนี้ใช้กับ sales org. ได้ไหม | `TVKOV` | `TVKOV-VTWEG` | `OVXK` |
| ขายช่องทางนี้แล้วส่งของจาก plant ไหนได้ | `TVKWZ` | `TVKWZ-WERKS` | `OVX6` |
| มี sales area ครบทั้งสามหน่วยไหม | `TVTA` | `TVTA-SPART` | `OVXG` |
| Purchasing Group 101 คือใคร | `T024` | `T024-EKNAM` ชื่อผู้ซื้อ | `OME4` |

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
  - "พิมพ์ชื่อตารางแล้วกด F8 ในระบบจริงผลลัพธ์อยู่จอถัดไป ในรูปรวมไว้ด้วยกัน"
  - "`T001K-BWMOD` คือกลุ่มที่บัญชีใช้แยก G/L ตาม plant รหัส 0001 เป็นตัวอย่าง (บทที่ 18)"
  - "`T001K-BUKRS` ทั้งสอง plant เป็น 1000 จึงโอนข้าม plant ได้โดยไม่ต้องมีการขายระหว่างบริษัท"
```

ถ้าสร้าง plant ใหม่ด้วยการคัดลอกจาก plant เดิม (`EC02`) การผูกส่วนใหญ่จะตามมาด้วย ถ้าสร้างเองใน `OX10` ให้ไล่ตรวจตารางข้างบนทุกแถว สองแถวที่ลืมกันบ่อยคือ `T024W` กับ `TVKWZ`

## ข้อความที่เจอบ่อยเรื่องระดับข้อมูล

| ข้อความ | เกิดอะไรขึ้น | ทำอย่างไร |
|---|---|---|
| `M3 351` Material & not maintained in plant & | เปิด MM02 หรือ MM03 ด้วย plant ที่ยังไม่ได้ extend | ตรวจเลข plant ก่อน ถ้าถูกแล้วค่อย extend ด้วย `MM01` |
| `M3 307` Material already maintained for this transaction/event | ใช้ `MM01` กับ view และ plant ที่มีข้อมูลครบแล้ว | ถ้าตั้งใจ extend แปลว่าใส่ plant ผิด ถ้าตั้งใจแก้ให้ใช้ `MM02` |
| `M3 352` Material & in SLoc & of plant & not maintained | ใส่ storage location ที่วัสดุนี้ยังไม่มีแถวใน `MARD` | เว้น storage location ว่าง หรือเปิดเพิ่มด้วย `MMSC` |
| `M3 103` Storage location & does not exist in plant & | plant นี้ไม่มีรหัส storage location นั้น เช่น RM01 กับ 1100 | ดูใน `T001L` แล้วใช้รหัสที่มี |
| `M3 355` Sales org. & dist. channel & not maintained for mat. | วัสดุยังไม่มีแถวใน `MVKE` ของช่องทางขายนั้น | extend Sales view ด้วย `MM01` |
| `ME 004` Purchasing organization & not responsible for plant & | ไม่มีแถวใน `T024W` | แจ้งทีม customizing เพราะข้อมูลวัสดุไม่ได้ผิด |
| `ME 046` Material & not maintained by Purchasing | extend plant แล้ว แต่ไม่ได้เลือก Purchasing view | เพิ่ม Purchasing view ที่ plant นั้นด้วย `MM01` |
| `V1 382` Material &1 is not defined for sales org.&2, distr.chan.&3, language &4 | เปิดใบขายในช่องทางที่วัสดุยังไม่ได้ extend | extend Sales view ของช่องทางนั้น |

ข้อความทั้งหมดมาจาก message class จริง [@ds-m3; @ds-me; @ds-m7; @ds-v1] ตรงที่เป็น & ระบบจะใส่เลขวัสดุหรือ plant มาให้ ให้อ่านค่าตรงนั้นก่อน หลายครั้งจะพบว่าใส่ plant ผิดตั้งแต่แรก

::: case แก้ 40 รหัสลงผิด plant เพราะระบบเติม plant ให้เอง
ผู้วางแผนได้รับรายการ reorder point (จุดสั่งซื้อ) ใหม่ของบางนา 40 รหัส แล้วเปิด `MM02` แก้ทีละตัว แต่ค่าเริ่มต้นส่วนตัวใน `SU3` (parameter WRK) ของเขาตั้งเป็น 1000 จอ Organizational Levels จึงเติม 1000 มาให้ และเขากด Enter ผ่านทุกครั้ง ทั้ง 40 รหัสจึงถูกแก้ที่ระยองแทน โดยระบบขึ้นข้อความว่าแก้สำเร็จทุกตัว

สัปดาห์ต่อมา MRP ของระยองเสนอซื้อ TG-LOCK-001 ช้าไป เพราะ reorder point 200 ถูกเปลี่ยนเป็น 30 ส่วนบางนาไม่มีใบเสนอซื้อเลย ค่าเก่ายังดูได้จาก `MM04` แต่ต้องแก้กลับทีละตัว วิธีป้องกันคือดูแถวบนสุดของแท็บ MRP 1 ให้เห็น Plant 1100 ก่อนพิมพ์ตัวแรก
:::

::: warn extend ผิด plant แล้วลบไม่ได้
แถวที่เกิดใน `MARC` จะอยู่จนกว่าจะ archive ไม่มีปุ่มย้อนกลับ ทำได้แค่ตั้งเครื่องหมายขอลบระดับ plant ด้วย `MM06` แล้วใส่ MRP Type `ND` เพื่อไม่ให้ MRP เอาไปวางแผน (บทที่ 15)
:::

::: s4 ใน S/4HANA
โครงสร้างองค์กรและตารางฝั่งตั้งค่าในบทนี้เหมือนเดิม หน้าจอ `MM01` ก็ถามระดับเดิม ที่ต่างคือยอดสต็อกกับมูลค่าใน `MARC`, `MARD` และ `MBEW` ซึ่งระบบคำนวณตอนอ่านจาก `MATDOC` (ตารางเอกสารรับจ่าย) และ Material Ledger (ส่วนที่เก็บมูลค่าวัสดุ) ไม่ได้เก็บไว้ในคอลัมน์เดิมแล้ว อ่านผ่าน `SE16N` ได้ค่าถูกต้อง แต่ห้ามโปรแกรมใดเขียนตรง ส่วนระบบที่ใช้ EWM (ระบบคลังรุ่นใหม่) แทน WM จะไม่ใช้ `MLGN` กับ `MLGT` เป็นหลัก ดูบทที่ 21
:::

::: check ก่อน extend ไป plant ใหม่
- `T001K` มี plant นี้ และผูกกับ company code ที่ถูกต้อง
- `T001L` มี storage location ที่จะใช้
- `T024W` มี purchasing organization ที่จะซื้อให้ plant นี้
- `TVKWZ` มี plant นี้ ถ้าจะใช้ส่งของขาย
- รู้ว่า plant ใหม่ได้ของมาจากไหน (ซื้อ ผลิต หรือโอน) เพื่อเลือก Procurement Type
- บัญชีบอกราคาตั้งต้นของ plant ใหม่แล้ว
:::
