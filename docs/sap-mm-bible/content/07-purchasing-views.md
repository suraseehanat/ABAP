# Purchasing, Purchase Order Text และ Foreign Trade

Purchasing view บอกฝ่ายจัดซื้อสามเรื่อง คือซื้อด้วยหน่วยอะไร ใครเป็นผู้ซื้อ และยอมให้ผู้ขายส่งคลาดได้แค่ไหน ราคาซื้อกับชื่อผู้ขายไม่ได้อยู่ที่นี่ สองอย่างนั้นอยู่ใน purchasing info record ซึ่งต้องทำต่อหลัง MM01 เสมอ บทนี้จึงพาไปถึง info record, source list และ quota arrangement ด้วย เพราะ view นี้ทำงานเดี่ยว ๆ ไม่ได้

ราคา เลข info record และผู้ขายรายที่สองในบทนี้เป็นตัวเลขสมมติ

## ข้อมูลบนจอเดียวกันแต่เก็บคนละระดับ

ก่อนแก้ช่องไหน ให้รู้ก่อนว่าช่องนั้นมีผลกว้างแค่ไหน ตอนเปิด Purchasing view ช่อง Plant ไม่บังคับ เพราะข้อมูลบางช่องไม่ขึ้นกับ plant [@help-ef14c453]

| ระดับ | ช่องบนจอ | แก้แล้วกระทบใคร |
|---|---|---|
| ทั้ง client (`MARA`) | Order Unit, Var. OUn, Purchasing value key, Material Group, Qual.f.FreeGoodsDis., Mfr Part Profile, Mfr Part Number, Manufact. | ทุก plant ทุก purchasing organization |
| Plant (`MARC`) | Purchasing Group, Plant-sp.matl status, Autom. PO, Batch management, GR Processing Time, Post to insp. stock, Critical Part, Quota arr. usage, Source list, JIT Sched. Indicator, Material freight grp | plant นั้น plant เดียว |
| ประเทศ (`MLAN`) | Tax ind. f. material | ทุก plant ในประเทศเดียวกัน |

แถวแรกคือจุดที่พลาดบ่อย จัดซื้อของโรงงานระยองเปลี่ยน Order Unit ให้ตรงกับผู้ขายของตัวเอง แต่คลังบางนาใช้วัสดุตัวเดียวกันจากผู้ขายอีกรายที่ขายเป็นกิโล PO ใบใหม่ของบางนาก็เปลี่ยนหน่วยตามทันที ถ้าผู้ขายแต่ละรายใช้หน่วยไม่เหมือนกัน ให้เก็บหน่วยไว้ที่ info record ของรายนั้น

ช่อง Batch management กับ GR Processing Time ใช้ร่วมกับแผนกอื่นและโผล่ใน view อื่นด้วย [@help-ef14c453] แก้จากจอนี้หรือจอ MRP ก็ลงฟิลด์เดียวกัน

## กลุ่ม General Data

```sapgui
caption: Purchasing view ครึ่งบน ของ RM-STEEL-001 ที่ plant 1000
tcode: ""
title: "Create Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Basic data 2, Purchasing, Foreign trade import, Purchase order text, MRP 1]
active: 1
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 40, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: General Data
    rows:
      - [{l: Base Unit of Measure, v: KG, w: 4, f4: true}, {l: Order Unit, v: TO, w: 4, f4: true, short: true, n: 1}, {l: Var. OUn, v: "", w: 3, f4: true, short: true, n: 2}]
      - [{l: Purchasing Group, v: "101", w: 4, f4: true, n: 3}, {l: Material Group, v: RM01, w: 9, f4: true}]
      - [{l: Plant-sp.matl status, v: "", w: 4, f4: true, n: 4}, {l: Valid from, v: "", w: 10}]
      - [{l: Tax ind. f. material, v: "1", w: 4, f4: true, n: 5}, {l: Qual.f.FreeGoodsDis., v: "", w: 2, f4: true}]
      - [{l: Material freight grp, v: "", w: 8, f4: true}, {cb: false, l: Autom. PO, n: 6}]
      - [{cb: false, l: Batch management, n: 7}]
status: {k: S, t: ""}
notes:
  - "**Order Unit** `MARA-BSTME` หน่วยที่ใช้สั่งซื้อ ใส่เฉพาะเมื่อต่างจาก Base Unit"
  - "**Var. OUn** `MARA-VABME` ยอมให้ PO ใช้หน่วยอื่นได้หรือไม่"
  - "**Purchasing Group** `MARC-EKGRP` ผู้ซื้อที่ดูแลวัสดุนี้"
  - "**Plant-sp.matl status** `MARC-MMSTA` ใช้ระงับการซื้อหรือการใช้งานเฉพาะ plant"
  - "**Tax ind. f. material** `MLAN-TAXIM` ตัวช่วยหา tax code ฝั่งซื้อ"
  - "**Autom. PO** `MARC-KAUTB` อนุญาตให้ ME59N แปลง PR เป็น PO เอง"
  - "**Batch management** `MARC-XCHPF` เปิดแล้วทุกการรับจ่ายต้องมีเลข batch"
```

### Order Unit และ Var. OUn

ปล่อย Order Unit ว่างไว้ได้ถ้าซื้อด้วยหน่วยเดียวกับ Base Unit ใส่เมื่อหน่วยต่างกันเท่านั้น และต้องมีตัวคูณแปลงหน่วยประกอบ [@help-407eb653] ตัวคูณนี้เก็บที่ `MARM-UMREZ` กับ `MARM-UMREN` กรณี TO กับ KG เป็นหน่วยน้ำหนักทั้งคู่ SAP รู้อยู่แล้วว่า 1 TO = 1,000 KG แต่กรณี CAR กับ PC ระบบไม่มีทางรู้ว่ากล่องหนึ่งมีกี่ชิ้น จึงเด้งถาม คนตอบต้องดูกล่องจริง

Var. OUn มีสามค่า ตามโดเมนของฟิลด์ [@ds-mara]

| ค่า | ความหมาย | ใช้เมื่อ |
|---|---|---|
| ว่าง | Not active | ทุก PO ต้องใช้ Order Unit จาก material master เหมาะกับของที่ซื้อหน่วยเดียวมาตลอด |
| 1 | Active | PO ใช้หน่วยอื่นได้ เช่นปกติสั่งเป็นตัน แต่ของด่วนสั่งเป็นกิโล |
| 2 | Active with own price | เหมือน 1 และกำหนดราคาแยกตามหน่วยใน info record ได้ |

ค่าที่ตั้งที่นี่ถูกยกไปเป็นค่าตั้งต้นใน info record [@help-407eb653] และถ้า info record ระบุหน่วยไว้เอง ค่าใน info record ชนะ [@help-af7eb653] ถ้าลืมเปิด Var. OUn แล้วผู้ซื้อพยายามเปลี่ยนหน่วยใน PO จะเจอ `06 720` หรือ `06 721` "Not possible to enter different order unit" [@ds-06]

### Purchasing Group

ไม่ใช่แผนก แต่คือตัวผู้ซื้อหรือทีมย่อย ค่ามาจากตาราง `T024` พร้อมเบอร์โทรที่พิมพ์ลงใน PO ได้ PR ที่ MRP สร้างจะติดกลุ่มนี้ไป ผู้ซื้อจึงเปิด `ME5A` หรือ `ME57` แล้วเห็นเฉพาะงานของตัวเอง ใส่ผิดกลุ่มแล้ว PR จะไปตกในรายการของคนที่ไม่รู้เรื่อง และไม่มีใครซื้อจนของขาด

แก้ `MARC-EKGRP` แล้ว PR กับ PO ที่เปิดไปแล้วไม่เปลี่ยนตาม ต้องแก้ในเอกสารเอง

### Plant-specific material status

สถานะชุดเดียวกันนี้โผล่ใน Costing, MRP, Purchasing, Quality Management และ Work Scheduling ส่วนสถานะระดับทั้งบริษัท (X-plant matl status) อยู่ใน Basic Data ระบบพิจารณาสองตัวร่วมกัน [@help-3415c453] แต่ละรหัสในตาราง `T141` กำหนดว่ากระบวนการไหนเตือนและกระบวนการไหนหยุด ตัวอย่างในเอกสาร SAP คือ 01 บล็อกสำหรับจัดซื้อ และ 02 บล็อกสำหรับ inventory management ของจริงขึ้นกับที่บริษัทตั้งใน `OMS4`

ใช้ช่องนี้แทนการลบเมื่ออยากหยุดซื้อแต่ยังต้องเบิกของที่เหลือให้หมด รายละเอียดการปลดระวางวัสดุอยู่ในบทที่ 15

### Tax indicator

ช่องนี้ไม่ใช่ tax code มันเป็นรหัสกลุ่มภาษีของวัสดุในประเทศของ plant ที่ระบบเอาไปค้น condition ภาษีแล้วเสนอ tax code ให้ PO เก็บแยกที่ `MLAN-TAXIM` โดยมีประเทศเป็น key (`MLAN-ALAND`) บริษัทที่ใส่ tax code ใน info record (`EINE-MWSKZ`) อยู่แล้วมักไม่ใช้ช่องนี้ ถามฝ่ายภาษีก่อนว่าบริษัทใช้ทางไหน อย่าใส่ทั้งสองทางโดยไม่รู้ว่าทางไหนชนะ

### Automatic PO

ติ๊กช่องนี้อย่างเดียวยังไม่พอ `ME59N` จะหยิบ PR ไปสร้าง PO ก็ต่อเมื่อ

- ติ๊ก Autom. PO ที่วัสดุ และติ๊ก automatic purchase order ใน vendor master (`LFM1-KZAUT`) ด้วย
- PR ถูกกำหนดแหล่งซื้อแล้วและแหล่งนั้นชัดเจนตัวเดียว
- มีราคาให้หยิบ [@help-a87fb653]

ใช้กับของที่ราคาตกลงแล้วและสั่งซ้ำ เช่น PK-CARTON-001 ไม่ควรใช้กับเหล็กที่ราคาขยับทุกเดือน เพราะ PO จะออกด้วยราคาเก่าใน info record โดยไม่มีคนมอง

## กลุ่ม Purchasing values

กลุ่มนี้มีช่องให้กรอกช่องเดียว คือ Purchasing value key ช่องที่เหลือเป็นค่าที่ระบบดึงจากตาราง `T405` มาโชว์ แก้บนจอนี้ไม่ได้ ถ้าไม่มีชุดไหนตรงกับที่ต้องการ ให้ขอทีม customizing สร้างชุดใหม่

```sapgui
caption: Purchasing view ครึ่งล่าง เลื่อนจอลงมาจากรูปก่อน
tcode: ""
title: "Create Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Basic data 2, Purchasing, Foreign trade import, Purchase order text, MRP 1]
active: 1
body:
  - group: Purchasing values
    rows:
      - [{l: Purchasing value key, v: "3", w: 4, f4: true, n: 1}, {l: Shipping Instr., v: "", w: 4, ro: true}]
      - [{l: 1st Reminder/Exped., v: "3-", w: 6, ro: true, d: days, n: 2}, {l: Underdel. Tolerance, v: "10.0", w: 6, ro: true, d: percent, n: 3}]
      - [{l: 2nd Reminder/Exped., v: "3", w: 6, ro: true, d: days}, {l: Overdeliv. Tolerance, v: "5.0", w: 6, ro: true, d: percent, n: 4}]
      - [{l: 3rd Reminder/Exped., v: "10", w: 6, ro: true, d: days}, {l: Min. Del. Qty in %, v: "80.0", w: 6, ro: true, d: percent}]
      - [{l: StdValueDelivDateVar, v: "5", w: 6, ro: true, d: days}, {cb: false, l: Unltd Overdelivery, n: 5}]
      - [{cb: true, l: Acknowledgment Reqd}]
  - group: Other data / manufacturer data
    rows:
      - [{l: GR Processing Time, v: "1", w: 4, d: days, n: 6}, {cb: false, l: Post to insp. stock, n: 7}, {cb: false, l: Critical Part, n: 8}]
      - [{l: Quota arr. usage, v: "", w: 2, f4: true, n: 9}, {cb: true, l: Source list, n: 10}]
      - [{l: JIT Sched. Indicator, v: "", w: 2, f4: true}, {l: Mfr Part Profile, v: "", w: 5, f4: true}]
      - [{l: Mfr Part Number, v: "", w: 20}, {l: Manufact., v: "", w: 10, f4: true}]
status: {k: S, t: ""}
notes:
  - "เลือกชุดค่าจาก `T405` เก็บที่ `MARA-EKWSL`"
  - "จำนวนวันเทียบกับวันส่งมอบ เครื่องหมายลบคือเตือนก่อนครบกำหนด"
  - "ส่งขาดไม่เกิน 10% รับได้โดยไม่ขึ้นคำเตือน"
  - "ส่งเกินได้ไม่เกิน 5% เกินกว่านี้รับไม่ได้"
  - "ถ้าติ๊ก จะรับเกินได้ไม่จำกัด"
  - "`MARC-WEBAZ` วันทำงานที่คลังใช้ตรวจรับจนของพร้อมใช้"
  - "`MARC-INSMK` ถ้าติ๊ก ระบบเสนอให้รับเข้าสต็อกตรวจสอบ"
  - "`MARC-KZKRI` บังคับนับเต็มจำนวนเมื่อใช้ inventory sampling"
  - "`MARC-USEQU` เลือกว่าเอกสารชนิดไหนใช้ quota"
  - "`MARC-KORDB` ต้องมี source list ก่อนจึงซื้อได้"
```

### Reminder 1 ถึง 3

ตัวเลขสามช่องคือจำนวนวันหลังครบกำหนดที่ระบบจะออกหนังสือทวงถึงผู้ขาย ใส่ค่าลบถ้าต้องการเตือนล่วงหน้า สำหรับ PO นับจากวันส่งมอบ สำหรับ RFQ นับจากวันปิดรับใบเสนอราคา ระบบทวงได้เฉพาะเอกสารที่ส่งให้ผู้ขายไปแล้ว และต้องตั้ง message determination ไว้ [@help-107eb653] ตัวอย่างบนจอ (3-, 3, 10) ถ้า PO มีกำหนดส่งวันที่ 18 จดหมายฉบับแรกออกวันที่ 15 ฉบับที่สองวันที่ 21 ฉบับที่สามวันที่ 28 เมื่อรัน `ME91F`

ค่าพวกนี้ไม่ทำอะไรเองถ้าไม่มีใครรัน `ME91F` เป็นประจำ ส่วน Acknowledgment Reqd คู่กับ `ME92F` ใช้ทวงใบยืนยันรับ PO

### Tolerance ส่งขาดส่งเกิน

เหล็กแผ่นซื้อเป็นน้ำหนัก ชั่งจริงแทบไม่เคยตรงใบสั่งซื้อ tolerance จึงสำคัญกว่าของนับชิ้น

ในระบบมาตรฐาน ถ้ารับขาดระบบยอมให้ลงและเตือน ถ้าขาดไม่เกิน tolerance ก็ไม่เตือน รับเกินระบบขึ้น error เว้นแต่จะอยู่ใน tolerance หรือเปิด unlimited ไว้ [@help-af63bd53]

การปิดรายการ PO เป็นอีกเรื่อง ระบบติ๊ก delivery completed (`EKPO-ELIKZ`) ให้เองเมื่อขาดไม่เกิน tolerance เฉพาะบริษัทที่เปิดไว้ใน customizing ของ Inventory Management [@help-af63bd53] ถ้าไม่ได้เปิด ส่วนที่ขาดจะเป็นยอดค้างรับต่อไปจนกว่าคลังจะติ๊กเองใน `MIGO`

| สั่ง 500 KG รับจริง | ผลที่ tolerance ขาด 10 เกิน 5 | ข้อความ |
|---|---|---|
| 460 KG | ผ่าน และปิดรายการ PO ให้ถ้า customizing เปิดไว้ | `M7 025` Flagging the item as "delivery completed" เมื่อระบบปิดให้ |
| 400 KG | ผ่าน รายการยังเปิดรออีก 100 KG | เตือนว่าส่งขาด |
| 520 KG | ผ่าน | ไม่มี |
| 540 KG | ไม่ผ่าน | `M7 022` & exceeded by & & & |

ข้อความที่ขึ้นและระดับ (warning หรือ error) ปรับได้ใน customizing ของแต่ละบริษัท

Min. Del. Qty in % กับ StdValueDelivDateVar ไม่มีผลตอนรับของ สองช่องนี้ใช้ให้คะแนนใน vendor evaluation เท่านั้น [@help-407eb653] ถ้าส่งไม่ถึงร้อยละที่ตั้ง ระบบไม่ให้คะแนนการส่งตรงเวลาของการรับครั้งนั้นเลย และจะอ่านค่าจาก material master ก็ต่อเมื่อเปิดตัวเลือกนี้ใน customizing ของ vendor evaluation ไม่อย่างนั้นใช้ค่ากลางที่ตั้งไว้ที่นั่น [@help-4478b653]

::: warn Tolerance ใน material master เป็นแค่ค่าตั้งต้น
ค่าจาก value key ถูกคัดลอกลง info record ตอนสร้าง info record [@help-577fb653] แล้ว PO ดึงจาก info record อีกต่อ ดังนั้นการเปลี่ยน value key ใน MM02 ไม่ย้อนไปแก้ info record และ PO ที่มีอยู่ ถ้าคลังบ่นว่ายังรับเกินไม่ได้ ให้ไล่ดู `EKPO-UEBTO` ใน PO ก่อน แล้วค่อยดู `EINE-UEBTO`
:::

## กลุ่ม Other data และ manufacturer data

### GR Processing Time

จำนวนวันทำงานตั้งแต่ของถึงประตูจนพร้อมใช้ MRP ใช้ค่านี้เผื่อเวลาตรวจรับ เวลารอผู้ขาย (Planned Delivery Time) นับเป็นวันปฏิทิน แต่ GR Processing Time นับเป็นวันทำงาน [@help-6897b653] ใส่ 1 แล้วของที่ส่งวันศุกร์จะพร้อมใช้วันจันทร์ ใส่ 0 แล้วฝ่ายวางแผนจะเห็นว่าของใช้ได้ตั้งแต่วันที่รถมาถึง ทั้งที่ QC ยังไม่ปล่อย

ช่องนี้อยู่บนจอ MRP 2 ด้วย เป็นฟิลด์เดียวกัน (`MARC-WEBAZ`) จัดซื้อกับวางแผนต้องคุยกันก่อนแก้

### Post to inspection stock

ติ๊กแล้ว PO จะเสนอ stock type เป็น quality inspection (`EKPO-INSMK`) พอรับของ จำนวนเข้าสต็อกตรวจสอบ ยังเบิกไปผลิตไม่ได้จนกว่าจะโอนด้วย 321 ช่องนี้เป็นการกักแบบง่าย ไม่มีใบตรวจ ถ้าใช้ QM เต็มรูปแบบให้ตั้ง inspection type แทน ในแอป Manage Product Master ของ S/4HANA ช่องนี้ถูกซ่อนเมื่อมี inspection type ที่เกี่ยวกับสต็อกเปิดอยู่ [@help-00340476] เรื่อง inspection type อยู่ในบทที่ 10 และ 21

### Source list และ quota arrangement usage

Source list ติ๊กแล้วบังคับว่า plant นี้ซื้อวัสดุนี้ได้เฉพาะจากแหล่งใน source list บังคับทั้ง plant ก็ได้ด้วย customizing ในเมนู Purchasing > Source list [@help-787fb653] (T-code `OME5`) ถ้าติ๊กแล้วไม่ทำ source list ผู้ซื้อจะเจอ `06 722` "Material & not included in source list despite source list requirement" [@ds-06]

Quota arr. usage กำหนดว่าเอกสารชนิดไหนนับยอดเข้า quota และใช้ quota เลือกแหล่ง รหัสมาจากตาราง TMQ2 (`TMQ2-USEQU`) ซึ่งมีธงแยกเป็นราย PO, schedule line, planned order, PR, MRP และ production order ถ้าเว้นว่าง quota ที่ทำไว้ใน `MEQ1` จะไม่ถูกใช้ เจอ `06 561` "Please enter quota arrangement usage" เมื่อไรแปลว่าช่องนี้ยังว่าง [@ds-06]

### JIT Sched. Indicator และ Critical Part

JIT Sched. Indicator (`MARC-FABKZ`) อนุญาตให้ออก JIT delivery schedule จาก scheduling agreement ซึ่งระบุวันและเวลาส่งละเอียดกว่า forecast schedule ถ้าไม่เปิดแล้วพยายามออก ระบบตอบ `ME 731` "No provision for JIT delivery schedules for material &"

Critical Part มีผลในวิธีตรวจนับแบบ inventory sampling วัสดุที่ติ๊กจะถูกจัดเข้ากลุ่มนับเต็มจำนวนเสมอ ไม่ถูกสุ่ม [@help-8d62bd53] บริษัทที่ไม่ใช้ sampling ติ๊กไปก็ไม่มีผลกับการซื้อ

### Manufacturer part number

ใช้เมื่อผู้ผลิตกับผู้ขายเป็นคนละราย เช่น SP-BEARING-001 ผลิตโดยยี่ห้อหนึ่งแต่ซื้อผ่านตัวแทน

| สถานการณ์ | ทำอย่างไร |
|---|---|
| มีเลขชิ้นส่วนผู้ผลิตเดียว | กรอก Mfr Part Number กับ Manufact. ในวัสดุตัวเอง จบ |
| มีหลายผู้ผลิตใช้แทนกันได้ | สร้างวัสดุ MPN แยกเป็น material type HERS ต่อหนึ่งเลขผู้ผลิต ผูกกลับมาที่วัสดุของเรา และใส่ Mfr Part Profile ที่วัสดุของเรา |

สต็อกอยู่ที่วัสดุของเราเสมอ ส่วน PO อ้างเลข MPN [@help-6f80b653] ในตาราง PO จึงมีสองช่อง `EKPO-MATNR` คือวัสดุของเรา และ `EKPO-EMATN` คือเลขที่ใช้ซื้อ รายงานที่อ่านแค่ `EKPO-EMATN` จะไม่เจอยอดซื้อของ SP-BEARING-001

## Purchase Order Text

ข้อความนี้คือสิ่งที่ผู้ขายอ่าน ใส่สเปกที่ใช้ปฏิเสธของได้ เช่นมาตรฐาน ความหนา ค่าคลาดเคลื่อน และเอกสารที่ต้องแนบ อย่าใส่ราคา ชื่อผู้ขาย หรือบันทึกภายใน

```sapgui
caption: Purchase Order Text หนึ่งข้อความต่อหนึ่งภาษา ใช้ร่วมกันทุก plant
tcode: ""
title: "Create Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Purchasing, Foreign trade import, Purchase order text, MRP 1, MRP 2]
active: 2
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 40, ro: true}]
  - group: Purchase order text
    rows:
      - [{l: Language, v: EN, w: 4, f4: true, n: 1}, {btn: Create, n: 2}, {btn: Delete}]
    body:
      - table:
          cols: [{h: "Text", w: 72}]
          rows:
            - [{v: "Cold rolled steel sheet, JIS G3141 SPCC-SD", n: 3}]
            - ["Size 1.2 x 1219 x 2438 mm, thickness tolerance +/- 0.08 mm"]
            - ["Mill certificate required with every delivery."]
            - ["Supplier shall print our PO number on every bundle label."]
status: {k: S, t: ""}
notes:
  - "ภาษาของข้อความ ระบบเลือกตามภาษาของผู้ขาย"
  - "เพิ่มภาษาใหม่ กดแล้วจึงพิมพ์ได้"
  - "พิมพ์เป็นบรรทัดสั้น อ่านบนกระดาษ PO ได้"
```

### ข้อความเดินทางไปที่ PO อย่างไร

1. สร้าง PR หรือ PO ระบบคัดลอกข้อความมาให้เอง และแก้ในเอกสารได้โดยไม่กระทบ master ข้อความใช้ได้ทุกระดับองค์กร ไม่แยกราย plant [@help-6915c453]
2. ถ้ามี info record ข้อความ PO text ใน info record ใช้แทนหรือใช้เสริมข้อความจาก material master ได้ [@help-c380b653]
3. ถ้าติ๊ก "No m. text" ใน info record (`EINE-MTXNO`) ข้อความจาก material master จะไม่ถูกหยิบ เหลือเฉพาะของ info record [@help-4b7fb653]

ข้อความเก็บเป็น long text ใน `STXH` และ `STXL` ใช้ text object MATERIAL กับ text ID BEST ในระบบมาตรฐาน นักพัฒนาอ่านด้วย READ_TEXT ไม่ใช่ SELECT เพราะเนื้อความถูกบีบอัด

::: case แก้สเปกแล้ว PO เดิมไม่เปลี่ยน
แผนก QC ให้เพิ่มข้อกำหนด mill certificate ใน material master วันที่ 10 แต่ PO ที่ออกวันที่ 5 ยังพิมพ์ข้อความเก่า เพราะข้อความถูกคัดลอกตอนสร้างรายการ PO ทางแก้คือเปิด PO ใน `ME22N` แก้ข้อความในรายการแล้วส่งใหม่ อีกกรณีที่เจอบ่อยคือ info record ใช้คำสั่ง Copy text ไว้ ข้อความใน info record จึงถูกแช่แข็ง การแก้ที่ material master ไม่มีผลกับผู้ขายรายนั้นอีก [@help-577fb653]
:::

## Foreign Trade: Import

View นี้ให้ข้อมูลสำหรับใบขนและรายงานการค้าระหว่างประเทศ เจ้าของคือทีมนำเข้าหรือภาษีศุลกากร ไม่ใช่ผู้ซื้อ ใน ECC แยกเป็น Foreign Trade: Import (ข้อมูลฝั่งซื้อ) กับ Foreign Trade: Export (ฝั่งขาย ดูบทที่ 9)

```sapgui
caption: Foreign Trade Import ใน ECC 6.0
tcode: ""
title: "Create Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Purchasing, Foreign trade import, Purchase order text, MRP 1, MRP 2]
active: 1
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 40, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: Foreign trade data
    rows:
      - [{l: "Comm./imp. code no.", v: "72092600", w: 17, f4: true, n: 1}]
      - [{l: Export/import group, v: "", w: 4, f4: true, n: 2}]
  - group: Origin
    rows:
      - [{l: Country of origin, v: JP, w: 4, f4: true, d: Japan, n: 3}, {l: Region of origin, v: "", w: 4, f4: true}]
status: {k: S, t: ""}
notes:
  - "`MARC-STAWN` พิกัดศุลกากร ตรวจกับตาราง `T604`"
  - "`MARC-MTVER` กลุ่มวัสดุสำหรับกฎนำเข้าส่งออก"
  - "`MARC-HERKL` ประเทศกำเนิด คือประเทศที่ผลิต ไม่ใช่ประเทศที่ผู้ขายอยู่"
```

ข้อมูลพวกนี้เป็นค่าตั้งต้นของรายการ PO ถ้า info record มีประเทศกำเนิดของผู้ขายรายนั้น ระบบใช้ของ info record [@help-2c07b853] พิกัดใน PO เก็บที่ `EIPO-STAWN` โดยตั้งต้นจาก `MARC-STAWN` [@help-33629155] ถ้าเปิด PO นำเข้าไปก่อนแล้วค่อยเติมพิกัดใน material master PO เดิมไม่ได้ค่าใหม่ ต้องเปิดรายการ PO มาเติมเอง

พิกัด 72092600 บนจอเป็นตัวอย่าง หกหลักแรกตามระบบ HS คือเหล็กแผ่นรีดเย็นที่ไม่เป็นม้วน หนาเกิน 1 มม. แต่ไม่ถึง 3 มม. ให้ทีมศุลกากรเป็นคนยืนยันรหัสของสินค้าจริงทุกครั้ง

::: s4 S/4HANA ย้ายพิกัดออกจาก MARC
ใน S/4HANA แท็บชื่อ International Trade: Import และพิกัดเป็นการจำแนกที่มีช่วงวันที่ เปลี่ยนรหัสตามปีได้โดยไม่ทับของเก่า ระบบเลือกชุดรหัส (numbering scheme) จากประเทศของ plant ตอนย้ายระบบมี migration object แยกสำหรับ MM material commodity [@help-3b67d0f4]

กำหนดรหัสจำนวนมากใช้แอป Classify Products - Commodity Codes ซึ่งเก็บการกำหนดรหัสแบบมีวันเริ่มและวันสิ้นสุด [@help-0b1ba157] โปรแกรม Z ที่อ่าน `MARC-STAWN` ตรง ๆ ต้องแก้ ส่วนการตรวจ embargo และการควบคุมส่งออกเต็มรูปแบบอยู่ใน SAP GTS หรือ International Trade ไม่ใช่ใน material master
:::

## Info record: ราคาของวัสดุหนึ่งตัวจากผู้ขายหนึ่งราย

Purchasing info record ตอบคำถามที่ material master ตอบไม่ได้ คือผู้ขายรายนี้ขายเท่าไร ส่งกี่วัน ใช้รหัสอะไร ข้อมูลทั่วไปเก็บที่ `EINA` (ระดับผู้ขาย + วัสดุ) ข้อมูลราคาและเงื่อนไขเก็บที่ `EINE` (ระดับ purchasing organization หรือ plant) มีสี่ชนิดคือ standard, subcontracting, pipeline และ consignment [@help-4b7fb653] เลือกชนิดผิด PO จะหาราคาไม่เจอ เพราะ PO รายการ item category L หาเฉพาะ info record แบบ subcontracting

ลำดับจอของ `ME11` คือ Initial Screen (Vendor, Material, Purch. Org, Plant) → General Data (หน่วยสั่งซื้อ รหัสของผู้ขาย ประเทศกำเนิด) → Purch. Organization Data 1 → Conditions → Texts

```sapgui
caption: ME11 จอ Purch. Organization Data 1 ของ RM-STEEL-001 กับผู้ขาย 100001
tcode: ME11
title: "Create Info Record: Purch. Organization Data 1"
menu: [Info Record, Edit, Goto, Extras, Environment, System, Help]
apptb: [General Data, Conditions, Texts, Purch. Org. Data 2]
body:
  - rows:
      - [{l: Vendor, v: "100001", w: 10, ro: true, d: Siam Steel Supply}]
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}]
      - [{l: Purchasing Org., v: "1000", w: 6, ro: true}, {l: Plant, v: "1000", w: 6, ro: true, n: 1}]
  - group: Control
    rows:
      - [{l: Pl. Deliv. Time, v: "14", w: 4, d: Days, n: 2}, {l: Tolerance Underdl., v: "10.0", w: 5, d: percent, n: 3}]
      - [{l: Purch. Group, v: "101", w: 4, f4: true}, {l: Tolerance Overdl., v: "5.0", w: 5, d: percent}]
      - [{l: Standard PO Qty, v: "1", w: 8, d: TO}, {cb: false, l: Unlimited}]
      - [{l: Minimum PO Qty, v: "0.5", w: 8, d: TO, n: 4}, {cb: false, l: No M. Text}]
      - [{l: Tax code, v: V7, w: 3, f4: true, n: 5}, {cb: true, l: GR-Based IV, n: 6}]
      - [{l: Conf. Control Key, v: "", w: 5, f4: true}, {cb: true, l: Ackn. Reqd}]
  - group: Conditions
    rows:
      - [{l: Net price, v: "48,000.00", w: 13, d: THB, hot: true, n: 7}, {l: "per", v: "1", w: 5, d: TO}]
      - [{l: Valid to, v: 31.12.9999, w: 12}, {l: Effective Price, v: "48,000.00", w: 13, ro: true}]
      - [{l: Incoterms, v: DAP, w: 4, f4: true, d: Rayong}]
status: {k: S, t: ""}
notes:
  - "เว้น plant ว่าง = ราคาใช้ได้ทุก plant ของ purch. org"
  - "`EINE-APLFZ` จำนวนวันปฏิทินที่ผู้ขายใช้"
  - "ตั้งต้นจาก purchasing value key ใน material master"
  - "`EINE-MINBM` สั่งต่ำกว่านี้ระบบเตือน"
  - "`EINE-MWSKZ` รหัสภาษีซื้อ (V7 เป็นรหัสตัวอย่าง)"
  - "`EINE-WEBRE` บิลต้องอ้างใบรับของ"
  - "`EINE-NETPR` ต่อ `EINE-PEINH` หน่วย `EINE-BPRME`"
```

ระบบเสนอ tolerance กับ purchasing group มาจาก material master ให้แล้ว [@help-577fb653] ที่ต้องพิมพ์เองคือราคา เวลาส่ง และ tax code เมื่อบันทึกขึ้น `06 331` "Purchasing info record & & & & created"

ถ้า PO สั่งต่ำกว่า Minimum PO Qty ระบบเตือน `06 216` "Order quantity below minimum order quantity & & from info record" และ ME59N อาจปัดจำนวนขึ้นให้ถึงขั้นต่ำเมื่อใช้ quantity optimization [@help-f87db653]

::: tip ให้ PO สร้าง info record ให้
ใน `ME21N` ถ้าติ๊ก Info Update ที่รายการ PO ระบบสร้างหรือปรับ info record ให้ตอนบันทึก [@help-517fb653] เหมาะกับการซื้อครั้งแรก แต่ราคาที่ได้คือราคาของ PO ใบนั้น ถ้าเป็นราคาพิเศษครั้งเดียว อย่าติ๊ก
:::

## Source list: อนุญาตให้ซื้อจากใครในช่วงไหน

```sapgui
caption: ME01 อนุญาตผู้ขายหลักและบล็อกผู้ขายที่อยู่ระหว่างแก้ปัญหาคุณภาพ
tcode: ME01
title: "Maintain Source List: Overview Screen"
menu: [Source List, Edit, Goto, Extras, System, Help]
apptb: [Check, New Entries]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - table:
      cols: [{h: Valid from, w: 11}, {h: Valid to, w: 11}, {h: Vendor, w: 9}, {h: POrg, w: 5}, {h: PPl, w: 5}, {h: OUn, w: 4}, {h: Agmt, w: 11}, {h: Item, w: 5}, {h: Fix, w: 4}, {h: Blk, w: 4}, {h: MRP, w: 4}]
      rows:
        - ["01.01.2026", {v: "31.12.2026", n: 1}, "100001", "1000", "", TO, "", "", {v: X, n: 2}, "", {v: "1", n: 4}]
        - ["01.01.2026", "31.12.2026", "100002", "1000", "", TO, "", "", "", {v: X, n: 3}, ""]
status: {k: S, t: ""}
notes:
  - "หมดอายุแล้วเท่ากับไม่มี source list เลย `EORD-BDATU`"
  - "**Fix** แหล่งหลัก มีได้รายเดียวต่อช่วงเวลา `EORD-FLIFN`"
  - "**Blk** ห้ามซื้อจากรายนี้ `EORD-NOTKZ`"
  - "**MRP** 1 = PR จาก MRP ติดผู้ขายนี้ให้เลย 2 = ออก schedule line ของ scheduling agreement `EORD-AUTET`"
```

ความหมายของ Fix, Blk, MRP 1 และ 2 เป็นไปตามเอกสาร SAP [@help-7b7fb653] จุดที่ต้องระวังมีสองข้อ

- บล็อกโดยใส่ช่วงเวลาแต่ไม่ใส่ผู้ขาย จะห้ามซื้อวัสดุนี้จากภายนอกทั้งหมด PO จะขึ้น `06 749` "Source list excludes external procurement of material &"
- วันหมดอายุ 31.12 ของทุกรายการ เท่ากับเช้าวันที่ 1 มกราคมซื้ออะไรไม่ได้เลย ตั้งงาน `ME05` สร้างหรือต่ออายุล่วงหน้า และใช้ `ME06` ใส่ช่วงวันที่ของปีหน้าเพื่อหาวัสดุที่ยังไม่มีรายการ [@help-a82eeac2]

::: s4 MRP ใน S/4HANA ไม่ต้องพึ่ง source list
ใน ECC ต้องมี source list ที่ MRP = 1 หรือ 2 ก่อน MRP จึงเลือกผู้ขายให้ ใน S/4HANA info record ที่ติ๊ก relevant for automatic sourcing และ outline agreement ทุกฉบับใช้เป็นแหล่งได้เลย ลำดับคือ scheduling agreement ก่อน contract ก่อน info record และแหล่งเฉพาะ plant มาก่อนแหล่งระดับ purch. org [@help-79bbb853] MRP Live ออกเป็น PR เสมอเมื่อซื้อภายนอก ยกเว้นได้ schedule line เมื่อ source list สั่งไว้ [@help-1d4ee551]
:::

## Quota arrangement: แบ่งยอดให้ผู้ขายหลายราย

ใช้เมื่อมีผู้ขายมากกว่าหนึ่งรายและต้องการคุมสัดส่วน ก่อนใช้ต้องใส่ Quota arr. usage ใน Purchasing view ตัวอย่างนี้สมมติว่าใส่ช่องนั้นแล้ว และผู้ขาย 100002 แก้เรื่องคุณภาพเสร็จจนปลดบล็อกใน source list แล้ว

```sapgui
caption: MEQ1 สัดส่วน 3 ต่อ 1 ระหว่างผู้ขายสองราย
tcode: MEQ1
title: "Maintain Quota Arrangement: Item Overview"
menu: [Quota Arrangement, Edit, Goto, Extras, System, Help]
apptb: [New Entries, Source]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {l: Plant, v: "1000", w: 6, ro: true}]
      - [{l: Valid from, v: 01.01.2026, w: 12, ro: true}, {l: Valid to, v: 31.12.2026, w: 12, ro: true}]
      - [{l: Minimum Qty Split., v: "", w: 13, d: KG}]
  - table:
      cols: [{h: QAI, w: 4}, {h: P, w: 3}, {h: S, w: 3}, {h: Vendor, w: 9}, {h: PPl, w: 5}, {h: Quota, w: 6, r: true}, {h: "Quota in %", w: 10, r: true}, {h: Allocated Qty, w: 13, r: true}, {h: Quota Base Qty, w: 13, r: true}]
      rows:
        - ["1", {v: F, n: 1}, "", "100001", "", {v: "3", n: 2}, "75.0", {v: "1,500", n: 3}, "0"]
        - ["2", F, "", "100002", "", "1", "25.0", "1,000", {v: "0", n: 4}]
status: {k: S, t: ""}
notes:
  - "Procurement type F ซื้อภายนอก ช่อง S ใส่ K เมื่อเป็น consignment, L เมื่อเป็น subcontracting"
  - "`EQUP-QUOTE` สัดส่วน ใส่เป็นเลขอะไรก็ได้ ระบบคิดร้อยละให้"
  - "`EQUP-QUMNG` ยอดที่จัดสรรไปแล้ว ระบบบวกเอง"
  - "`EQUP-QUBMG` ใช้เมื่อเพิ่มผู้ขายใหม่กลางปี ไม่ให้งานไปกองที่รายใหม่ทั้งหมด"
```

ระบบเลือกรายที่ quota rating ต่ำสุด สูตรคือ (Allocated Qty + Quota Base Qty) หารด้วย Quota [@help-907fb653] จากจอ ผู้ขาย 100001 ได้ 1,500 / 3 = 500 ผู้ขาย 100002 ได้ 1,000 / 1 = 1,000 PR ใบต่อไปจึงไปที่ 100001 ทั้งใบ ถ้าใบนั้นสั่ง 500 KG ระบบบวกเข้า Allocated Qty ตั้งแต่ออกเอกสาร ไม่รอรับของ rating เป็น 2,000 / 3 = 667 ยังต่ำกว่า 1,000 ใบถัดไปจึงเป็นของรายเดิม

ฝั่ง Purchasing ให้ทั้งใบกับรายเดียวเสมอ ไม่แบ่ง [@help-8d7fb653] ถ้าต้องการแบ่ง PR หนึ่งใบเป็นหลายผู้ขายต้องให้ MRP ทำ โดยใช้ lot-sizing procedure ที่เปิด splitting quota [@help-7d97b653] อย่าคาดหวังว่าสัดส่วนจะตรง 75 ต่อ 25 เป๊ะเมื่อ PO ใบหนึ่งใหญ่มาก

## ใครชนะเมื่อค่าไม่ตรงกัน

```flow
caption: ค่าจาก material master เดินผ่าน info record ไปถึง PO และใบรับของ
nodes:
  - {id: mara, at: [0, 0], t: MARA, s: "ทุก plant", k: table, fields: ["BSTME Order Unit", "EKWSL Value key", "VABME Var. OUn"]}
  - {id: marc, at: [0, 1], t: MARC, s: "ราย plant", k: table, fields: ["EKGRP Purch. Group", "WEBAZ GR time", "INSMK Insp. stock"]}
  - {id: info, at: [1, 0], t: "EINA / EINE", s: "ผู้ขาย + วัสดุ", k: table, fields: ["MEINS Order unit", "UEBTO, UNTTO", "NETPR Net price"]}
  - {id: po, at: [2, 0], t: EKPO, s: "รายการ PO", k: table, fields: ["MEINS, UMREZ, UMREN", "UEBTO, UNTTO", "NETPR, WEBAZ, INSMK"]}
  - {id: gr, at: [3, 0], t: MIGO 101, s: "แปลงหน่วย ตรวจ tolerance", k: doc}
  - {id: iv, at: [3, 1], t: MIRO, s: "เทียบราคาใน PO", k: fi}
edges:
  - [mara, info, ค่าตั้งต้น]
  - [info, po, คัดลอก]
  - [marc, po, ดึงตรง, {o: r, i: b}]
  - [po, gr, อ้างอิง]
  - [po, iv, ราคา, {o: r, i: l}]
```

ลูกศรทุกเส้นคือการคัดลอก ณ เวลาสร้างเอกสาร ไม่ใช่การเชื่อมสด แก้ต้นทางแล้วปลายทางที่สร้างไปแล้วไม่เปลี่ยน

| ค่า | ลำดับที่ PO ใช้ | หมายเหตุ |
|---|---|---|
| Order unit | info record ก่อน แล้วจึง material master [@help-af7eb653] | ข้อความ `06 169` "Order unit adopted from info record" หรือ `06 168` "Order unit copied from material master record" บอกว่ามาจากไหน |
| ราคา | conditions ใน contract หรือ info record ถ้าไม่มีอาจเสนอจาก PO ล่าสุดตาม customizing [@help-de7fb653] | ราคาใน Accounting view ไม่ถูกใช้ใน PO |
| Tolerance, reminder | info record ก่อน แล้วจึง value key | value key เป็นแค่ต้นทางตอนสร้าง info record |
| Planned delivery time | PO ใช้ info record ก่อน แล้วจึง `MARC-PLIFZ` | MRP ใช้ของ material master เป็นหลัก จะให้ดูจากแหล่งซื้อหรือไม่ขึ้นกับ customizing (บทที่ 8) |
| Tax code | info record หรือ condition ภาษีที่ใช้ Tax ind. f. material | ขึ้นกับ calculation schema ของบริษัท |
| GR processing time, inspection stock | material master | แก้ในรายการ PO ได้ |
| ข้อความ PO text | info record ก่อนหรือเสริมกัน แล้วจึง material master | ตั้งได้ที่ copying rules ของ text |
| แหล่งซื้อ | quota arrangement → source list → outline agreement และ info record [@help-9c7fb653] | ถ้าเหลือมากกว่าหนึ่งราย ระบบขึ้นรายการให้ผู้ซื้อเลือก แต่ถ้ารันเบื้องหลังจะให้ outline agreement มาก่อน info record |

ถ้าไม่มีราคาจากที่ไหนเลย PO จะหยุดที่ `06 215` "Please enter net price"

## ตัวอย่างเต็ม: สั่งเป็นตัน เก็บเป็นกิโล

ซื้อเหล็กครึ่งตันจาก Siam Steel Supply ราคา 48,000 บาทต่อตัน เท่ากับ 48.00 บาทต่อกิโล

```flow
caption: PO 4500001234 สั่ง 0.500 TO กลายเป็นสต็อก 500 KG และบิลเป็นตัน
nodes:
  - {id: ir, at: [0, 0], t: Info record, s: "48,000 THB ต่อ 1 TO", k: proc}
  - {id: po, at: [1, 0], t: "PO 4500001234", s: "0.500 TO = 24,000 THB", k: doc}
  - {id: gr, at: [2, 0], t: "MIGO 101", s: "รับ 0.500 TO", k: sap}
  - {id: st, at: [3, 0], t: "สต็อก +500 KG", s: "มูลค่า +24,000 ที่ 48.00", k: ext}
  - {id: mm, at: [2, 1], t: MARM, s: "1 TO = 1,000 KG", k: table}
  - {id: iv, at: [1, 1], t: "MIRO 5105601234", s: "0.500 TO x 49,000 = 24,500", k: fi}
edges:
  - [ir, po, ราคา]
  - [po, gr, อ้างอิง]
  - [gr, st, ลงสต็อก]
  - [mm, gr, ตัวคูณ, {o: t, i: b}]
  - [po, iv, เทียบราคา, {o: b, i: t}]
```

| ขั้น | จำนวนบนเอกสาร | ที่ระบบเก็บ |
|---|---|---|
| PO item | 0.500 TO ราคา 48,000.00 ต่อ 1 TO | `EKPO-MENGE` 0.500, `EKPO-MEINS` TO, `EKPO-UMREZ` 1000, `EKPO-UMREN` 1, `EKPO-NETWR` 24,000.00 |
| MIGO 101 | คลังพิมพ์ 0.500 TO หรือ 500 KG ก็ได้ | `MSEG-ERFMG` ตามที่พิมพ์, `MSEG-MENGE` 500 KG เสมอ, `MSEG-DMBTR` 24,000.00 |
| สต็อก | แสดงเป็น KG | 1,000 + 500 = 1,500 KG มูลค่า 69,000 ราคาเฉลี่ย 46.00 |
| MIRO | 0.500 TO ยอด 24,500.00 | บิลแพงกว่า PO 1,000 บาทต่อตัน ส่วนต่าง 500 บาทเข้าสต็อก ราคาเฉลี่ยใหม่ 46.33 |

ถ้าผู้ขายตั้งราคาเป็นกิโลแต่ขายเป็นตัน ให้คง Order Unit เป็น TO แล้วใส่ order price unit ใน info record เป็น KG ราคา 48.00 ต่อ 1 KG order price unit เป็นหน่วยที่ใช้ตรวจบิล [@help-af7eb653] ผลลัพธ์ 24,000 เท่ากัน แต่ผู้ซื้อเทียบกับใบเสนอราคาได้ตรงตัว กรณีที่ตัวคูณไม่แน่นอน เช่นขายเป็นแผ่นแต่คิดเงินตามน้ำหนักชั่งจริง ตอนรับของต้องใส่ทั้งสองจำนวน [@help-b563bd53]

::: case ตัวคูณผิดหนึ่งช่อง ราคาเฉลี่ยพุ่งสามเท่า
สมมติ TG-LOCK-001 นับเป็น PC ซื้อเป็นกล่อง (CAR) กล่องละ 50 ชิ้น 6,000 บาท และเหลือสต็อกอยู่ 200 PC มูลค่า 24,000 (120.00 ต่อชิ้น) ตอน MM01 คนกรอกปล่อยตัวคูณเป็น 1 CAR = 1 PC

รับ 10 CAR มูลค่า 60,000 ระบบบวกสต็อกแค่ 10 PC จึงกลายเป็น 210 PC มูลค่า 84,000 ราคาเฉลี่ย 400.00 ที่ถูกต้องคือ 700 PC มูลค่า 84,000 ราคา 120.00 คลังจะเป็นคนเห็นก่อนเพราะนับได้เกินระบบ 490 ชิ้น

แก้ตัวคูณทีหลังไม่ง่าย เพราะ PO ที่เปิดไปแล้วเก็บตัวคูณเดิมใน `EKPO-UMREZ` ต้อง reverse การรับ แก้หน่วยใน material master แล้วลงรายการ PO ใหม่ ก่อนเปิดใช้วัสดุที่มี Order Unit ให้ทดลองทำ PO หนึ่งใบแล้วดูช่อง Qty in SKU ใน MIGO ว่าตรงกับของจริง
:::

## ข้อความที่เจอบ่อยหลังทำ view นี้

ข้อความทั้งหมดมาจาก message class 06 และ ME [@ds-06; @ds-me]

| ข้อความ | สาเหตุ | แก้ที่ไหน |
|---|---|---|
| `06 771` Material & not maintained by purchasing | ไม่มี Purchasing view ที่ plant ใน PO | `MM01` extend Purchasing view ให้ plant นั้น |
| `06 773` Material & maintained neither by MRP nor by purchasing | ไม่มีทั้ง MRP และ Purchasing view | เหมือนข้างบน |
| `ME 053` Status "&" of material & does not allow external procurement หรือ `ME 054` Material &1 has status "&3" in plant &2 | ติดสถานะใน `MARC-MMSTA` หรือ `MARA-MSTAE` | ถามเจ้าของว่าระงับเพราะอะไร ก่อนแก้ |
| `06 156` Order unit in PO differs from order unit in info record | พิมพ์หน่วยอื่นใน PO | ดูว่าราคาถูกแปลงตามหน่วยแล้วหรือยัง |
| `06 294` Order unit of requisition will be replaced by order unit from info record | PR เป็น KG info record เป็น TO | ปกติ ตรวจจำนวนหลังแปลง |
| `06 723` Source of supply blocked (according to source list) | ผู้ขายติด Blk | `ME01` |
| `06 510` According to quota arrangement, it is not this source's turn | ถึงคิวผู้ขายอีกราย | เลือกตาม quota หรือบันทึกเหตุผล |

::: check ก่อนส่งวัสดุให้จัดซื้อใช้
- Order Unit ต่างจาก Base Unit แล้วตรวจตัวคูณกับหีบห่อจริง
- Purchasing Group เป็นคนที่ยังทำงานอยู่
- Value key ให้ tolerance ที่คลังรับได้จริง โดยเฉพาะของชั่งน้ำหนัก
- ติ๊ก Source list แล้วมีรายการใน `ME01` ที่ยังไม่หมดอายุ
- มี info record ชนิดที่ถูกต้องกับผู้ขายอย่างน้อยหนึ่งราย
- PO text มีสเปกครบในภาษาที่ผู้ขายอ่าน
:::
