# Purchasing, Purchase Order Text และ Foreign Trade

Purchasing view บอกฝ่ายจัดซื้อสามเรื่อง คือซื้อด้วยหน่วยอะไร ใครเป็นผู้ซื้อ และยอมให้ผู้ขายส่งขาดหรือเกินได้แค่ไหน ส่วนราคาซื้อกับชื่อผู้ขายอยู่ใน purchasing info record ซึ่งจัดซื้อต้องทำต่อหลัง MM01 บทนี้จึงอธิบาย info record, source list และ quota arrangement ต่อท้ายด้วย

เปิด view นี้ได้จาก `MM01` ตอนสร้าง หรือ `MM02` ตอนแก้ โดยเลือก Purchasing แล้วใส่ Plant ในจอ Organizational Levels ราคา เลข info record และผู้ขายรายที่สองในบทนี้เป็นตัวเลขสมมติ

## ข้อมูลบนจอเดียวกันแต่เก็บคนละระดับ

ช่องใน Purchasing view มีผลกว้างไม่เท่ากัน บางช่องแก้แล้วมีผลทุก plant บางช่องมีผลแค่ plant ที่เปิดอยู่ ระบบจึงไม่บังคับให้ใส่ Plant ตอนเปิด view นี้ แต่ถ้าไม่ใส่ ช่องระดับ plant จะไม่ขึ้นมาให้กรอก [@help-ef14c453] ก่อนแก้ช่องไหน ให้ดูจากตารางนี้ก่อนว่ากระทบใคร

| ระดับ | ช่องบนจอ | แก้แล้วกระทบใคร |
|---|---|---|
| ทั้ง client (`MARA`) | Order Unit, Var. OUn, Purchasing value key, Material Group, Qual.f.FreeGoodsDis., Mfr Part Profile, Mfr Part Number, Manufact. | ทุก plant ทุก purchasing organization |
| Plant (`MARC`) | Purchasing Group, Plant-sp.matl status, Autom. PO, Batch management, GR Processing Time, Post to insp. stock, Critical Part, Quota arr. usage, Source list, JIT Sched. Indicator, Material freight grp | เฉพาะ plant นั้น |
| ประเทศ (`MLAN`) | Tax ind. f. material | ทุก plant ในประเทศเดียวกัน |

แถวแรกเป็นจุดที่พลาดบ่อย สมมติว่าจัดซื้อของโรงงานระยองเปลี่ยน Order Unit ให้ตรงกับผู้ขายของตัวเอง แต่คลังบางนาซื้อวัสดุตัวเดียวกันจากอีกรายที่ขายเป็นกิโล PO ใบใหม่ของบางนาจะเปลี่ยนหน่วยตามไปด้วย ถ้าผู้ขายแต่ละรายใช้หน่วยไม่เหมือนกัน ให้เก็บหน่วยไว้ที่ info record ของรายนั้น

ช่อง Batch management กับ GR Processing Time ใช้ร่วมกับแผนกอื่นและมีอยู่ใน view อื่นด้วย [@help-ef14c453] ไม่ว่าจะแก้จากจอไหนก็ลงฟิลด์เดียวกัน จึงต้องบอกแผนกนั้นก่อนแก้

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

ถ้าซื้อด้วยหน่วยเดียวกับ Base Unit ให้ปล่อย Order Unit ว่าง ใส่เฉพาะเมื่อหน่วยต่างกัน และต้องมีตัวคูณแปลงหน่วยด้วย [@help-407eb653] ตัวคูณนี้เก็บที่ `MARM-UMREZ` กับ `MARM-UMREN` ถ้าเป็น TO กับ KG ซึ่งเป็นหน่วยน้ำหนักทั้งคู่ SAP รู้อยู่แล้วว่า 1 TO = 1,000 KG แต่ถ้าเป็น CAR กับ PC ระบบไม่รู้ว่ากล่องหนึ่งมีกี่ชิ้น จึงขึ้น popup ถามตัวคูณ ให้ดูจากกล่องจริงก่อนตอบ

Var. OUn (Variable Order Unit) กำหนดว่าผู้ซื้อเปลี่ยนหน่วยใน PO ได้หรือไม่ มีสามค่า [@ds-mara]

| ค่า | ชื่อบนจอ | ผลกับ PO |
|---|---|---|
| ว่าง | Not active | ทุก PO ต้องใช้ Order Unit จาก material master เหมาะกับของที่ซื้อด้วยหน่วยเดียวเสมอ |
| 1 | Active | PO ใช้หน่วยอื่นได้ เช่น ปกติสั่งเป็นตัน แต่ของด่วนสั่งเป็นกิโล |
| 2 | Active with own price | เหมือน 1 และกำหนดราคาแยกตามหน่วยใน info record ได้ |

ตอนสร้าง info record ระบบเอาค่านี้ไปเป็นค่าตั้งต้น [@help-407eb653] ถ้า info record ใส่ไว้ต่างจาก material master ระบบใช้ค่าใน info record [@help-af7eb653] ถ้าไม่ได้เปิด Var. OUn แล้วผู้ซื้อเปลี่ยนหน่วยใน PO จะเจอ `06 720` หรือ `06 721` "Not possible to enter different order unit" [@ds-06]

### Purchasing Group

Purchasing Group คือรหัสของผู้ซื้อหนึ่งคนหรือทีมย่อยหนึ่งทีม ค่ามาจากตาราง `T024` ซึ่งเก็บเบอร์โทรที่พิมพ์ลงใน PO ไว้ด้วย PR ที่ MRP สร้างจะติดรหัสนี้ไป ผู้ซื้อจึงเปิด `ME5A` (รายการ PR) หรือ `ME57` (กำหนดผู้ขายให้ PR) แล้วเลือกดูเฉพาะงานของตัวเองได้ ถ้าใส่ผิดกลุ่ม PR จะไปอยู่ในรายการของคนที่ไม่ได้ดูแลวัสดุนี้ และไม่มีใครซื้อจนของขาด

ถ้าเปลี่ยน Purchasing Group (`MARC-EKGRP`) ทีหลัง PR กับ PO ที่เปิดไปแล้วจะไม่เปลี่ยนตาม ต้องแก้ในเอกสารเอง

### Plant-specific material status

ใช้ช่องนี้เมื่อต้องการหยุดซื้อแต่ยังต้องเบิกของที่เหลือให้หมด ไม่ต้องตั้งลบวัสดุ ขั้นตอนเลิกใช้วัสดุทั้งหมดอยู่ในบทที่ 15

รหัสแต่ละตัวในตาราง `T141` กำหนดว่างานไหนแค่เตือนและงานไหนห้าม บริษัทตั้งรหัสเองที่ `OMS4` ในชุดตัวอย่างของบทที่ 15 รหัสที่ห้ามซื้อแต่ยังให้เบิกคือ 04 ส่วนเอกสารของ SAP ยกตัวอย่างด้วยรหัสอีกชุดที่ความหมายไม่เหมือนกัน [@help-3415c453] ก่อนใช้จึงต้องดูรหัสในระบบของคุณเอง ช่องเดียวกันนี้มีใน view Costing, MRP, Quality Management และ Work Scheduling ด้วย ส่วน X-plant matl status ใน Basic Data มีผลทุก plant และระบบดูสองช่องนี้ร่วมกัน (บทที่ 6)

### Tax indicator

ช่องนี้ใส่รหัสกลุ่มภาษีของวัสดุในประเทศของ plant ระบบเอารหัสไปค้น condition ภาษี แล้วเสนอ tax code ให้ PO อีกที ค่าเก็บแยกตามประเทศที่ `MLAN-TAXIM` (ประเทศอยู่ที่ `MLAN-ALAND`) บริษัทที่ใส่ tax code ใน info record (`EINE-MWSKZ`) อยู่แล้วมักไม่ใช้ช่องนี้ ให้ถามฝ่ายภาษีก่อนว่าบริษัทใช้ทางไหน ถ้าใส่ไว้ทั้งสองทาง ต้องลองสร้าง PO ดูว่า tax code มาจากทางใด

### Automatic PO

ติ๊กช่องนี้อย่างเดียวยังไม่พอ `ME59N` (โปรแกรมแปลง PR เป็น PO อัตโนมัติ) จะสร้าง PO ให้เมื่อครบสามข้อ [@help-a87fb653]

- ติ๊ก Autom. PO ที่วัสดุ และติ๊ก automatic purchase order ใน vendor master (`LFM1-KZAUT`) ด้วย
- PR ระบุแหล่งซื้อไว้แล้ว และมีเพียงแหล่งเดียว
- ระบบหาราคาได้ เช่น จาก info record

เหมาะกับของที่ตกลงราคาแล้วและสั่งซ้ำบ่อย เช่น PK-CARTON-001 ไม่ควรใช้กับเหล็กที่ราคาเปลี่ยนทุกเดือน เพราะ PO จะออกด้วยราคาเก่าใน info record โดยไม่มีใครตรวจก่อน

## กลุ่ม Purchasing values

กลุ่มนี้มีช่องให้กรอกช่องเดียว คือ Purchasing value key ช่องที่เหลือระบบดึงจากตาราง `T405` มาแสดง แก้บนจอนี้ไม่ได้ ถ้าไม่มีรหัสไหนให้ค่าตรงกับที่ต้องการ ให้ขอทีม customizing สร้างรหัสใหม่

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
  - "`MARC-KZKRI` มีผลเมื่อคลังตรวจนับแบบสุ่มเท่านั้น"
  - "`MARC-USEQU` เลือกว่าเอกสารชนิดไหนใช้ quota (สัดส่วนแบ่งซื้อ)"
  - "`MARC-KORDB` ถ้าติ๊ก ต้องทำ source list ก่อนจึงซื้อได้"
```

### ค่าทั้งชุดของรหัส 3

ค่าทุกช่องในกรอบ Purchasing values มาจากหนึ่งแถวในตาราง `T405` [@ds-t405] ตารางข้างล่างแสดงแถวของรหัส 3 ซึ่งเป็นรหัสตัวอย่างที่หนังสือเล่มนี้ใช้กับเหล็กแผ่น ทีม customizing ของแต่ละบริษัทเป็นคนตั้งค่าเอง (บทที่ 23) รหัส 3 ในระบบของคุณจึงอาจให้ค่าต่างจากนี้

| ช่องบนจอ | ฟิลด์ | ค่าของรหัส 3 | แปลว่า |
|---|---|---|---|
| 1st Reminder/Exped. | `T405-MAHN1` | 3- | ทวงครั้งแรก 3 วันก่อนวันส่งมอบ |
| 2nd Reminder/Exped. | `T405-MAHN2` | 3 | ทวงครั้งที่สอง 3 วันหลังวันส่งมอบ |
| 3rd Reminder/Exped. | `T405-MAHN3` | 10 | ทวงครั้งที่สาม 10 วันหลังวันส่งมอบ |
| Underdel. Tolerance | `T405-UNTTO` | 10.0 | รับขาดได้ถึง 10% โดยไม่มีคำเตือน |
| Overdeliv. Tolerance | `T405-UEBTO` | 5.0 | รับเกินได้ไม่เกิน 5% |
| Unltd Overdelivery | `T405-UEBTK` | ไม่ติ๊ก | ใช้ขีด 5% ข้างบน |
| Min. Del. Qty in % | `T405-WEPRZ` | 80.0 | ใช้ให้คะแนนผู้ขายเท่านั้น |
| StdValueDelivDateVar | `T405-WELFZ` | 5 | ใช้ให้คะแนนผู้ขายเท่านั้น |
| Shipping Instr. | `T405-EVERS` | ว่าง | ไม่มีคำสั่งเรื่องขนส่ง |
| Acknowledgment Reqd | `T405-KZABS` | ติ๊ก | ผู้ขายต้องตอบรับ PO |

### Reminder 1 ถึง 3

ตัวเลขสามช่องนี้บอกว่าหลังครบกำหนดกี่วันระบบจึงออกจดหมายทวงผู้ขาย ใส่ค่าลบถ้าต้องการเตือนล่วงหน้า ถ้าเป็น PO นับจากวันส่งมอบ ถ้าเป็น RFQ (ใบขอราคา) นับจากวันปิดรับใบเสนอราคา ระบบทวงได้เฉพาะเอกสารที่ส่งให้ผู้ขายไปแล้ว และต้องตั้ง message determination (เงื่อนไขการออกเอกสาร) ไว้ก่อน [@help-107eb653]

ตามตัวอย่างบนจอ (3-, 3, 10) ถ้า PO มีกำหนดส่งวันที่ 18 จดหมายฉบับแรกออกวันที่ 15 ฉบับที่สองวันที่ 21 และฉบับที่สามวันที่ 28 แต่จดหมายจะออกเมื่อมีคนรัน `ME91F` เท่านั้น จึงควรตั้งให้รันเป็นประจำ ส่วนช่อง Acknowledgment Reqd บอกว่าผู้ขายต้องยืนยันรับ PO กลับมา ใบที่ยังไม่ยืนยันทวงได้ด้วย `ME92F`

### Tolerance ส่งขาดส่งเกิน

Tolerance คือเปอร์เซ็นต์ที่ยอมให้ผู้ขายส่งขาดหรือเกินจาก PO สำคัญมากกับของที่ซื้อเป็นน้ำหนักอย่างเหล็กแผ่น เพราะน้ำหนักชั่งจริงแทบไม่เคยตรงกับใบสั่งซื้อ

ในระบบมาตรฐาน ถ้ารับขาดไม่เกิน tolerance ระบบรับให้โดยไม่เตือน ถ้าขาดมากกว่านั้นระบบเตือนแต่ยังรับได้ ส่วนการรับเกิน ระบบยอมเมื่ออยู่ใน tolerance หรือติ๊ก Unltd Overdelivery ไว้ ถ้าไม่เข้าเงื่อนไขนี้จะขึ้น error [@help-af63bd53]

เมื่อรับขาดแต่ยังอยู่ใน tolerance ระบบจะปิดรายการ PO ให้ด้วยหรือไม่ ขึ้นกับ customizing ของ Inventory Management ถ้าบริษัทเปิดไว้ ระบบติ๊ก delivery completed (`EKPO-ELIKZ` แปลว่าไม่รอรับเพิ่มแล้ว) ให้เอง [@help-af63bd53] ถ้าไม่ได้เปิด ส่วนที่ขาดจะค้างเป็นยอดรอรับ จนกว่าคลังจะติ๊กเองใน `MIGO`

| รับจริง (สั่ง 500 KG) | ผลเมื่อยอมให้ขาด 10% เกิน 5% | ข้อความที่ขึ้น |
|---|---|---|
| 460 KG (ขาด 8%) | ผ่าน และปิดรายการ PO ให้ถ้า customizing เปิดไว้ | `M7 025` Flagging the item as "delivery completed" เมื่อระบบปิดให้ |
| 400 KG (ขาด 20%) | ผ่าน แต่รายการยังเปิดรออีก 100 KG | เตือนว่าส่งขาด |
| 520 KG (เกิน 4%) | ผ่าน | ไม่มี |
| 540 KG (เกิน 8%) | ไม่ผ่าน ต้องลดจำนวนที่รับ หรือให้จัดซื้อแก้ PO | `M7 022` & exceeded by & & & |

ข้อความที่ขึ้นและระดับ (warning หรือ error) ปรับได้ใน customizing ของแต่ละบริษัท

Min. Del. Qty in % กับ StdValueDelivDateVar ไม่มีผลตอนรับของ สองช่องนี้ใช้เฉพาะใน vendor evaluation ซึ่งเป็นการให้คะแนนผู้ขาย [@help-407eb653] ถ้าผู้ขายส่งไม่ถึงเปอร์เซ็นต์ที่ตั้งไว้ ระบบจะไม่ให้คะแนนการส่งตรงเวลาของการรับครั้งนั้น ระบบอ่านสองค่านี้จาก material master ก็ต่อเมื่อเปิดตัวเลือกไว้ใน customizing ของ vendor evaluation ถ้าไม่ได้เปิดจะใช้ค่ากลางที่ตั้งไว้ที่นั่น [@help-4478b653]

::: warn Tolerance ใน material master เป็นแค่ค่าตั้งต้น
ตอนสร้าง info record ระบบคัดลอกค่าจาก value key ลงไป [@help-577fb653] จากนั้น PO ดึงค่าจาก info record อีกต่อหนึ่ง ถ้าเปลี่ยน value key ใน MM02 ทีหลัง info record และ PO ที่มีอยู่แล้วจึงไม่เปลี่ยนตาม เมื่อคลังแจ้งว่ายังรับเกินไม่ได้ ให้ดู `EKPO-UEBTO` ใน PO ก่อน แล้วค่อยดู `EINE-UEBTO` ใน info record
:::

## กลุ่ม Other data และ manufacturer data

### GR Processing Time

GR Processing Time คือจำนวนวันทำงานตั้งแต่ของมาถึงคลังจนตรวจรับเสร็จและพร้อมใช้ MRP เอาค่านี้ไปเผื่อเวลาตรวจรับ ช่องนี้นับเป็นวันทำงาน ต่างจาก Planned Delivery Time (เวลารอผู้ขาย) ที่นับเป็นวันปฏิทิน [@help-6897b653] ถ้าใส่ 1 ของที่ส่งวันศุกร์จะพร้อมใช้วันจันทร์ ถ้าใส่ 0 แผนจะแสดงว่าของใช้ได้ตั้งแต่วันที่รถมาถึง ทั้งที่ QC อาจยังตรวจไม่เสร็จ

ช่องนี้อยู่บนจอ MRP 2 ด้วย เป็นฟิลด์เดียวกัน (`MARC-WEBAZ`) จัดซื้อกับวางแผนต้องคุยกันก่อนแก้

### Post to inspection stock

ถ้าติ๊กช่องนี้ PO จะเสนอ stock type เป็น quality inspection (`EKPO-INSMK`) ของที่รับเข้ามาจึงอยู่ในสต็อกตรวจสอบ เบิกไปผลิตไม่ได้จนกว่าจะโอนเป็นสต็อกใช้ได้ด้วย movement type 321 ใน `MIGO` (บทที่ 17) วิธีนี้เป็นการกักของแบบง่ายที่ไม่มีใบตรวจให้บันทึกผล ถ้าบริษัทใช้ QM เต็มรูปแบบให้ตั้ง inspection type แทน (บทที่ 10 และ 21) ในแอป Manage Product Master ของ S/4HANA ช่องนี้ถูกซ่อนเมื่อมี inspection type ที่เกี่ยวกับสต็อกเปิดอยู่ [@help-00340476]

### Source list และ quota arrangement usage

Source list คือทะเบียนผู้ขายที่อนุญาตให้ซื้อวัสดุหนึ่งตัวใน plant หนึ่ง ถ้าติ๊กช่องนี้ plant นี้จะซื้อวัสดุได้เฉพาะจากผู้ขายในทะเบียน ถ้าต้องการบังคับวัสดุทุกตัวของ plant ให้ตั้งใน customizing เมนู Purchasing > Source list [@help-787fb653] (T-code `OME5`) ถ้าติ๊กไว้แต่ไม่ได้ทำ source list ผู้ซื้อจะเจอ `06 722` "Material & not included in source list despite source list requirement" [@ds-06]

Quota คือสัดส่วนการแบ่งซื้อระหว่างผู้ขายหลายราย ช่อง Quota arr. usage กำหนดว่าเอกสารชนิดไหนนับยอดเข้า quota และใช้ quota เลือกผู้ขาย รหัสมาจากตาราง TMQ2 (`TMQ2-USEQU`) แต่ละรหัสเปิดปิดแยกกันได้สำหรับ PO, schedule line, planned order, PR, MRP และ production order ถ้าเว้นว่าง ระบบไม่ใช้ quota ที่ทำไว้ใน `MEQ1` ถ้าเจอ `06 561` "Please enter quota arrangement usage" แปลว่าช่องนี้ยังว่าง [@ds-06]

### JIT Sched. Indicator และ Critical Part

JIT Sched. Indicator (`MARC-FABKZ`) อนุญาตให้ออก JIT delivery schedule จาก scheduling agreement (สัญญาซื้อที่กำหนดงวดส่ง) JIT delivery schedule ระบุวันและเวลาส่งละเอียดกว่า forecast schedule ถ้าไม่ได้เปิดช่องนี้แล้วพยายามออก ระบบขึ้น `ME 731` "No provision for JIT delivery schedules for material &"

Critical Part ไม่เกี่ยวกับการซื้อ แต่มีผลตอนคลังตรวจนับแบบ inventory sampling ซึ่งสุ่มนับแค่บางรายการ วัสดุที่ติ๊กช่องนี้จะถูกนับเต็มจำนวนเสมอ [@help-8d62bd53] บริษัทที่ไม่ได้ตรวจนับแบบสุ่มไม่ต้องติ๊ก

### Manufacturer part number

ใช้เมื่อผู้ผลิตกับผู้ขายเป็นคนละราย เช่น SP-BEARING-001 ผลิตโดยยี่ห้อหนึ่งแต่ซื้อผ่านตัวแทน เลขชิ้นส่วนที่ผู้ผลิตกำหนดเรียกว่า manufacturer part number (MPN)

| สถานการณ์ | ทำอย่างไร |
|---|---|
| มีเลขชิ้นส่วนจากผู้ผลิตรายเดียว | กรอก Mfr Part Number กับ Manufact. ในวัสดุของเรา แล้วไม่ต้องทำอะไรเพิ่ม |
| ใช้ของจากหลายผู้ผลิตแทนกันได้ | สร้างวัสดุ MPN เป็น Material Type HERS หนึ่งตัวต่อหนึ่งเลขผู้ผลิต ผูกแต่ละตัวกลับมาที่วัสดุของเรา แล้วใส่ Mfr Part Profile ที่วัสดุของเรา |

ในกรณีหลายผู้ผลิต สต็อกเก็บที่วัสดุของเราเสมอ ส่วน PO อ้างเลข MPN [@help-6f80b653] ตาราง PO จึงมีสองช่อง คือ `EKPO-MATNR` เก็บวัสดุของเรา และ `EKPO-EMATN` เก็บเลขที่ใช้ซื้อ ถ้ารายงานอ่านแค่ `EKPO-EMATN` จะหายอดซื้อของ SP-BEARING-001 ไม่เจอ

## Purchase Order Text

ข้อความนี้พิมพ์ลงบน PO ให้ผู้ขายอ่าน จึงควรใส่สเปกที่ใช้อ้างอิงได้เมื่อต้องปฏิเสธของ เช่น มาตรฐาน ความหนา ค่าคลาดเคลื่อน และเอกสารที่ต้องแนบ อย่าใส่ราคา ชื่อผู้ขาย หรือบันทึกภายใน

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
  - "ภาษาของข้อความ ตอนออก PO ระบบเลือกตามภาษาของผู้ขาย"
  - "เลือกภาษาแล้วกด Create ก่อน จึงพิมพ์ข้อความได้"
  - "พิมพ์เป็นบรรทัดสั้น ๆ จะอ่านง่ายเมื่อพิมพ์ลงกระดาษ PO"
```

### ข้อความไปถึง PO อย่างไร

1. เมื่อสร้าง PR หรือ PO ระบบคัดลอกข้อความมาให้เอง ผู้ซื้อแก้ในเอกสารได้โดยไม่กระทบ material master ข้อความใน master มีชุดเดียว ใช้ร่วมกันทุก plant [@help-6915c453]
2. ถ้ามี info record จะพิมพ์ข้อความของ info record แทนหรือเสริมข้อความจาก material master ก็ได้ [@help-c380b653]
3. ถ้าติ๊ก "No m. text" ใน info record (`EINE-MTXNO`) ระบบจะไม่เอาข้อความจาก material master มา ใช้เฉพาะข้อความของ info record [@help-4b7fb653]

สำหรับนักพัฒนา ข้อความนี้เก็บเป็น long text ใน `STXH` และ `STXL` ระบบมาตรฐานใช้ text object MATERIAL กับ text ID BEST ต้องอ่านด้วย READ_TEXT เพราะเนื้อความถูกบีบอัด ใช้ SELECT ไม่ได้

::: case แก้สเปกแล้ว PO เดิมไม่เปลี่ยน
แผนก QC ให้เพิ่มข้อกำหนด mill certificate (ใบรับรองจากโรงเหล็ก) ใน material master วันที่ 10 แต่ PO ที่ออกวันที่ 5 ยังพิมพ์ข้อความเก่า เพราะระบบคัดลอกข้อความไปตั้งแต่ตอนสร้างรายการ PO ทางแก้คือเปิด PO ใน `ME22N` แก้ข้อความในรายการแล้วส่งใหม่

อีกกรณีที่เจอบ่อยคือมีคนใช้คำสั่ง Copy text ใน info record ไว้ info record จึงมีข้อความเป็นของตัวเอง การแก้ที่ material master ไม่มีผลกับผู้ขายรายนั้นอีก ต้องไปแก้ใน info record [@help-577fb653]
:::

## Foreign Trade: Import

View นี้เก็บข้อมูลสำหรับใบขนสินค้าและรายงานการค้าระหว่างประเทศ ทีมนำเข้าหรือทีมศุลกากรควรเป็นคนให้ค่า ใน ECC แยกเป็น Foreign Trade: Import (ข้อมูลฝั่งซื้อ) กับ Foreign Trade: Export (ฝั่งขาย ดูบทที่ 9)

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

ค่าใน view นี้เป็นค่าตั้งต้นของรายการ PO ถ้า info record มีประเทศกำเนิดของผู้ขายรายนั้น ระบบใช้ค่าจาก info record [@help-2c07b853] พิกัดใน PO เก็บที่ `EIPO-STAWN` ซึ่งคัดลอกมาจาก `MARC-STAWN` [@help-33629155] ถ้าเปิด PO นำเข้าไปก่อนแล้วค่อยเติมพิกัดใน material master PO เดิมจะไม่ได้ค่าใหม่ ต้องเปิดรายการ PO แล้วเติมเอง

พิกัด 72092600 บนจอเป็นตัวอย่าง หกหลักแรกตามระบบ HS คือเหล็กแผ่นรีดเย็นที่ไม่เป็นม้วน หนาเกิน 1 มม. แต่ไม่ถึง 3 มม. ให้ทีมศุลกากรเป็นคนยืนยันรหัสของสินค้าจริงทุกครั้ง

::: s4 S/4HANA ย้ายพิกัดออกจาก MARC
ใน S/4HANA แท็บนี้ชื่อ International Trade: Import และพิกัดเก็บพร้อมช่วงวันที่ที่ใช้ได้ จึงใส่รหัสของปีใหม่ได้โดยไม่ทับของเก่า ระบบเลือกชุดรหัส (numbering scheme) จากประเทศของ plant ตอนย้ายระบบมี migration object แยกสำหรับ MM material commodity [@help-3b67d0f4]

ถ้าต้องกำหนดรหัสให้วัสดุจำนวนมาก ใช้แอป Classify Products - Commodity Codes [@help-0b1ba157] โปรแกรม Z ที่อ่าน `MARC-STAWN` ตรง ๆ ต้องแก้ ส่วนการตรวจ embargo และการควบคุมส่งออกเต็มรูปแบบอยู่ใน SAP GTS หรือ International Trade ไม่ใช่ใน material master
:::

## Info record: ราคาของวัสดุหนึ่งตัวจากผู้ขายหนึ่งราย

Purchasing info record เก็บข้อตกลงซื้อขายที่ต่างกันไปตามผู้ขาย เช่น ราคา จำนวนวันส่ง และรหัสที่ผู้ขายใช้เรียกวัสดุตัวนี้ ข้อมูลทั่วไปเก็บที่ `EINA` (ระดับผู้ขาย + วัสดุ) ส่วนราคาและเงื่อนไขเก็บที่ `EINE` (ระดับ purchasing organization หรือ plant)

### จอแรกของ ME11: เลือก Info category ให้ตรงกับวิธีซื้อ

Info record มีสี่ชนิด เลือกที่จอแรก ราคาในแต่ละชนิดเป็นค่าของคนละอย่าง เช่น ค่าวัสดุ หรือค่าจ้างทำ [@help-4b7fb653] วัสดุกับผู้ขายคู่เดียวกันจึงมี info record ได้มากกว่าหนึ่งชนิด

```sapgui
caption: ME11 จอแรก ซื้อเหล็กแผ่นมาเป็นของบริษัท จึงเลือก Standard
tcode: ME11
title: "Create Info Record: Initial Screen"
menu: [Info Record, Edit, Goto, Extras, Environment, System, Help]
body:
  - rows:
      - [{l: Vendor, v: "100001", w: 10, f4: true}]
      - [{l: Material, v: RM-STEEL-001, w: 18, f4: true}]
      - [{l: Purchasing Org., v: "1000", w: 6, f4: true}, {l: Plant, v: "1000", w: 6, f4: true, n: 1}]
      - [{l: Info Record, v: "", w: 12, f4: true, n: 2}]
  - group: Info category
    rows:
      - [{rb: true, l: Standard, n: 3}]
      - [{rb: false, l: Subcontracting}]
      - [{rb: false, l: Pipeline}]
      - [{rb: false, l: Consignment}]
status: {k: S, t: ""}
notes:
  - "เว้น plant ว่างได้ ถ้าราคานี้ใช้กับทุก plant ของ purchasing organization"
  - "เว้นว่างเพื่อให้ระบบออกเลข info record เอง"
  - "`EINE-ESOKZ` เก็บชนิดที่เลือก"
```

| Info category | `EINE-ESOKZ` | เลือกเมื่อ | ราคาที่กรอกคือ |
|---|---|---|---|
| Standard | 0 | ซื้อวัสดุมาเป็นของบริษัท | ราคาซื้อวัสดุ |
| Subcontracting | 3 | ส่งชิ้นส่วนให้ผู้รับจ้างทำ รายการ PO ใช้ item category L | ค่าจ้างทำ |
| Pipeline | P | ใช้ของที่มาตามท่อหรือสาย เช่น น้ำ ไฟฟ้า ต้องมี info record ก่อนจึงบันทึกการใช้ได้ [@help-5762bd53] | ราคาต่อหน่วยที่ใช้ |
| Consignment | 2 | ผู้ขายฝากของไว้ในคลังเรา รายการ PO ใช้ item category K | ราคาที่จ่ายเมื่อเบิกมาใช้ |

ถ้าเลือกชนิดผิด PO จะหาราคาไม่เจอ เช่น รายการ PO แบบจ้างทำจะหาเฉพาะ info record แบบ Subcontracting

1. เปิด `ME11` กรอกจอแรกตามรูป แล้วกด Enter จะพบจอ General Data (หน่วยสั่งซื้อ รหัสของผู้ขาย ประเทศกำเนิด) [@help-577fb653]
2. กด Enter อีกครั้งจะถึงจอ Purch. Organization Data 1 กรอกราคา เวลาส่ง และเงื่อนไขตามรูปถัดไป
3. กด Save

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
  - "ถ้าเว้น plant ว่าง ราคาจะใช้ได้กับทุก plant ของ purch. org"
  - "`EINE-APLFZ` ผู้ขายใช้เวลาส่งกี่วัน นับเป็นวันปฏิทิน"
  - "ระบบเสนอค่าจาก purchasing value key ใน material master"
  - "`EINE-MINBM` สั่งต่ำกว่านี้ระบบเตือน"
  - "`EINE-MWSKZ` รหัสภาษีซื้อ (V7 เป็นรหัสตัวอย่าง)"
  - "`EINE-WEBRE` ตอนบันทึก invoice ต้องอ้างใบรับของ"
  - "ราคา `EINE-NETPR` ต่อจำนวน `EINE-PEINH` ในหน่วย `EINE-BPRME` ตรวจให้ครบทั้งสามช่อง"
```

ระบบเสนอ tolerance กับ purchasing group จาก material master ให้แล้ว [@help-577fb653] คุณต้องพิมพ์ราคา เวลาส่ง และ tax code เอง บันทึกสำเร็จจะขึ้น `06 331` "Purchasing info record & & & & created"

ถ้า PO สั่งต่ำกว่า Minimum PO Qty ระบบเตือน `06 216` "Order quantity below minimum order quantity & & from info record" ส่วน ME59N ปัดจำนวนขึ้นให้ถึงขั้นต่ำได้ถ้าเปิด quantity optimization ไว้ [@help-f87db653]

### ผู้ขายขึ้นราคา: เพิ่มช่วงราคาใหม่ใน ME12

สมมติ Siam Steel Supply แจ้งขึ้นราคาเหล็กจากตันละ 48,000 เป็น 50,000 บาท เริ่ม 01.01.2027 ราคาใน info record เก็บแยกตามช่วงวันที่ [@help-d27fb653] ให้เพิ่มช่วงใหม่ อย่าพิมพ์ทับราคาเดิม ก่อนถึงวันเริ่มจะยังออก PO ด้วยราคาเดิมได้ และดูย้อนหลังได้ว่าราคาเปลี่ยนเมื่อไร

1. เปิด `ME12` กรอกจอแรกเหมือนตอนสร้าง แล้วกด Enter สองครั้งจนถึงจอ Purch. Organization Data 1 [@help-5d7fb653]
2. กด **Conditions** หรือเลือกเมนู Extras > Conditions ถ้ามีหลายช่วงอยู่แล้ว ระบบเปิดหน้าต่างให้เลือกช่วงเดิมหรือสร้างช่วงใหม่ ให้เลือกสร้างช่วงใหม่ [@help-ea7fb653] ถ้ามีช่วงเดียว จากประสบการณ์ปกติหน้าต่างนี้ก็ขึ้นเหมือนกัน แต่ถ้าจอราคาของช่วงเดิมเปิดขึ้นมาเลย อย่าพิมพ์ทับ ให้กดย้อนกลับโดยไม่บันทึก แล้วถามทีมจัดซื้อหรือ IT ว่าสร้างช่วงใหม่ตรงไหน
3. ใส่วันที่เริ่ม วันที่สิ้นสุด และราคาใหม่ตามรูป แล้วกด Save ระบบขึ้น `06 335` "Purchasing info record & & & & changed"
4. เปิด Conditions อีกครั้งเพื่อตรวจ ต้องเห็นสองช่วงที่ไม่ทับกัน คือ 48,000 ถึง 31.12.2026 และ 50,000 ตั้งแต่ 01.01.2027 จากประสบการณ์ `ME12` ตัดช่วงเดิมให้จบก่อนวันเริ่มของช่วงใหม่เอง และอาจขึ้น `VK 181` "Conditions with alternative validity periods have been limited" ส่วนแอป Manage Purchasing Info Records ตัดให้เองตั้งแต่ S/4HANA 2025 FPS02 รุ่นก่อนหน้านั้นต้องแก้วันสิ้นสุดของช่วงเดิมเอง ไม่อย่างนั้นบันทึกไม่ได้ [@help-bcfd75af]

```sapgui
caption: ME12 จอราคาของช่วงใหม่ เริ่มใช้ 01.01.2027
tcode: ME12
title: "Change Gross Price Condition (PB00): Condition Supplements"
menu: [Info Record, Edit, Goto, Extras, Environment, System, Help]
body:
  - rows:
      - [{l: Vendor, v: "100001", w: 10, ro: true, d: Siam Steel Supply}]
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}]
      - [{l: Purchasing Org., v: "1000", w: 6, ro: true}, {l: Plant, v: "1000", w: 6, ro: true}]
  - group: Validity
    rows:
      - [{l: Valid From, v: "01.01.2027", w: 12, hot: true, n: 1}, {l: Valid to, v: "31.12.9999", w: 12, n: 2}]
  - table:
      cols: [{h: CnTy, w: 6}, {h: Name, w: 18}, {h: Amount, w: 14, r: true}, {h: Unit, w: 6}, {h: per, w: 5, r: true}, {h: UoM, w: 5}]
      rows:
        - [{v: PB00, n: 3}, Gross Price, {v: "50,000.00", n: 4}, THB, "1", TO]
        - ["\u00A0", "", "", "", "", ""]
status: {k: S, t: ""}
notes:
  - "วันแรกที่ใช้ราคาใหม่ เก็บที่ `A017-DATAB` (info record ระดับ plant)"
  - "วันสุดท้ายของช่วง เก็บที่ `A017-DATBI`"
  - "PB00 คือราคาตั้งต้นในระบบมาตรฐาน บริษัทอาจใช้รหัสอื่น ส่วนลดหรือค่าขนส่งใส่เป็น condition บรรทัดถัดไป"
  - "ราคาใหม่ต่อ 1 TO เก็บที่ `KONP-KBETR`"
```

ระบบหาราคาตอนที่สร้างรายการ PO แล้วคัดลอกลง PO ใบนั้น [@help-de7fb653] หลังจากนั้นราคาใน info record กับราคาใน PO เป็นคนละค่ากัน [@help-4e7fb653]

| PO | ราคาต่อตัน |
|---|---|
| ใบที่เปิดไว้ก่อนใส่ราคาใหม่ | 48,000 เหมือนเดิม แม้จะยังไม่ได้รับของ |
| ใบใหม่ วันที่ PO เป็น 28.12.2026 กำหนดส่งเดือนมกราคม | 48,000 เมื่อระบบคิดจากวันที่ PO |
| ใบใหม่ วันที่ PO ตั้งแต่ 01.01.2027 | 50,000 |

- ถ้าผู้ขายคิดราคาตามวันส่งของ ให้ใส่ Pr. Date Cat. (`EINE-MEPRF` กำหนดว่าคิดราคาจากวันไหน) ใน info record เป็น 2 ซึ่งคือวันส่งของ แล้ว PO ที่กำหนดส่งในเดือนมกราคมจะได้ราคาใหม่ [@help-de7fb653; @ds-meprf]
- ถ้าตกลงกันว่าใบที่ค้างส่งต้องใช้ราคาใหม่ด้วย ให้แก้ราคาในแท็บ Conditions ของรายการใน `ME22N` ก่อนรับของ ถ้ารับของไปแล้ว ส่วนต่างจะถูกปรับตอนตรวจ invoice [@help-db22b853] (บทที่ 16)
- ถ้าผู้ขายรายเดียวขึ้นราคาหลายวัสดุพร้อมกัน ใช้ `MEKP` ใส่เป็นเปอร์เซ็นต์หรือจำนวนเงินได้ทีเดียว รอบแรกระบบแค่จำลองให้ดู ต้องเอาเครื่องหมายที่ Test run ออกจึงจะบันทึกจริง [@help-0580b653]

::: tip ให้ PO สร้าง info record ให้
ใน `ME21N` ถ้าติ๊ก Info Update ที่รายการ PO ระบบจะสร้าง info record ให้ตอนบันทึกถ้ายังไม่มี และจด PO ใบนี้ไว้เป็นเอกสารซื้อล่าสุด [@help-517fb653] เหมาะกับการซื้อครั้งแรก

การติ๊กที่ PO ไม่ได้สร้างราคาพร้อมช่วงวันที่ใน info record [@help-517fb653] แต่เมื่อหาราคาอื่นไม่เจอ PO ใบถัดไปอาจดึงราคาจาก PO ใบนี้ไปใช้ ขึ้นกับ customizing [@help-de7fb653] ถ้าเป็นราคาพิเศษที่ได้ครั้งเดียว อย่าติ๊ก และถ้าตกลงราคาระยะยาวแล้ว ให้ใส่ราคาใน `ME12` เองด้วย
:::

## Source list: อนุญาตให้ซื้อจากใครในช่วงไหน

เปิด `ME01` ใส่ Material กับ Plant แล้วกด Enter จากนั้นใส่ผู้ขายรายละหนึ่งแถว พร้อมช่วงวันที่ที่อนุญาตให้ซื้อ [@help-7b7fb653]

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
        - ["01.01.2026", {v: "31.12.2026", n: 1}, "100001", "1000", "", TO, "", "", {v: X, n: 2}, "", {v: "1", n: 3}]
        - ["01.01.2026", "31.12.2026", "100002", "1000", "", TO, "", "", "", {v: X, n: 4}, ""]
status: {k: S, t: ""}
notes:
  - "`EORD-BDATU` หลังวันนี้แถวนี้ใช้ไม่ได้ ถ้าหมดอายุทุกแถวก็เท่ากับไม่มี source list"
  - "**Fix** `EORD-FLIFN` ผู้ขายหลักที่ระบบเลือกก่อน มีได้รายเดียวในช่วงเวลาหนึ่ง"
  - "**MRP** `EORD-AUTET` ใส่ 1 แล้ว PR จาก MRP จะระบุผู้ขายรายนี้ให้ ใส่ 2 แล้ว MRP ออกงวดส่ง (schedule line) ของ scheduling agreement ให้เลย"
  - "**Blk** `EORD-NOTKZ` ห้ามซื้อจากรายนี้"
```

จุดที่ต้องระวังมีสองข้อ

- ถ้าติ๊ก Blk แล้วใส่แค่ช่วงเวลา ไม่ใส่ผู้ขาย ระบบจะห้ามซื้อวัสดุนี้จากภายนอกทุกรายในช่วงนั้น [@help-7b7fb653] PO จะขึ้น `06 749` "Source list excludes external procurement of material &"
- ถ้าทุกรายการหมดอายุวันที่ 31.12 วัสดุที่บังคับ source list จะซื้อไม่ได้ตั้งแต่เช้าวันที่ 1 มกราคม ให้ใช้ `ME05` สร้างหรือต่ออายุล่วงหน้าทีละหลายวัสดุ แล้วใช้ `ME06` ใส่ช่วงวันที่ของปีหน้าเพื่อหาวัสดุที่ยังไม่มีรายการ [@help-a82eeac2]

::: s4 MRP ใน S/4HANA ไม่ต้องพึ่ง source list
ใน ECC ต้องมี source list ที่ MRP = 1 หรือ 2 ก่อน MRP จึงเลือกผู้ขายให้ ใน S/4HANA ระบบใช้ info record ที่ติ๊ก relevant for automatic sourcing และ outline agreement (contract หรือ scheduling agreement) ทุกฉบับเป็นแหล่งซื้อได้เลย โดยเลือก scheduling agreement ก่อน ตามด้วย contract และ info record แหล่งที่ระบุ plant มาก่อนแหล่งระดับ purch. org [@help-79bbb853]

**รวม 1605:** เมื่อซื้อภายนอก MRP Live ออกเป็น PR เสมอ ยกเว้นเมื่อ source list กำหนดให้ออกเป็น schedule line [@help-1d4ee551]
:::

## Quota arrangement: แบ่งยอดให้ผู้ขายหลายราย

ใช้เมื่อมีผู้ขายมากกว่าหนึ่งรายและต้องการคุมสัดส่วนการซื้อ ก่อนใช้ต้องใส่ Quota arr. usage ใน Purchasing view จากนั้นเปิด `MEQ1` ใส่ Material กับ Plant กำหนดช่วงวันที่ แล้วเลือกช่วงนั้นเพื่อเข้าจอ Item Overview ใส่ผู้ขายกับสัดส่วน [@help-8d7fb653]

ตัวอย่างนี้สมมติว่าใส่ Quota arr. usage แล้ว และผู้ขาย 100002 แก้เรื่องคุณภาพเสร็จจนปลดบล็อกใน source list แล้ว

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
  - "ช่อง P (Procurement type) F คือซื้อภายนอก ช่อง S (Special procurement) ใส่ K เมื่อเป็น consignment, L เมื่อเป็น subcontracting"
  - "`EQUP-QUOTE` สัดส่วน ใส่เป็นเลขอะไรก็ได้ ระบบคิดร้อยละให้"
  - "`EQUP-QUMNG` ยอดที่จัดสรรไปแล้ว ระบบบวกเอง"
  - "`EQUP-QUBMG` ใส่ยอดตั้งต้นให้ผู้ขายที่เพิ่มกลางปี ไม่อย่างนั้นยอดซื้อจะไปที่รายใหม่ทั้งหมดจนกว่าจะตามทันรายเดิม"
```

ระบบเลือกผู้ขายที่มี quota rating ต่ำสุด [@help-907fb653]

**Quota rating = (Allocated Qty + Quota Base Qty) ÷ Quota**

จากจอข้างบน ผู้ขาย 100001 ได้ 1,500 ÷ 3 = 500 ส่วน 100002 ได้ 1,000 ÷ 1 = 1,000 PR ใบต่อไปจึงให้ 100001 ทั้งใบ ถ้าใบนั้นสั่ง 500 KG ระบบบวกเข้า Allocated Qty ทันทีที่ออกเอกสาร ไม่รอรับของ rating ของ 100001 จึงเป็น 2,000 ÷ 3 = 667 ซึ่งยังต่ำกว่า 1,000 ใบถัดไปจึงเป็นของรายเดิมอีก

PR ที่ผู้ซื้อเปิดเองให้ผู้ขายรายเดียวทั้งใบ ระบบแบ่งหนึ่งความต้องการให้หลายผู้ขายได้เฉพาะตอนรัน MRP [@help-8d7fb653] และต้องใช้ lot-sizing procedure ที่เปิด splitting quota ไว้ [@help-7d97b653] ถ้า PO ใบหนึ่งมีจำนวนมาก สัดส่วนจริงจะไม่ตรง 75 ต่อ 25 พอดี

## เมื่อค่าไม่ตรงกัน PO ใช้ค่าจากไหน

```flow
caption: ค่าจาก material master เดินผ่าน info record ไปถึง PO และใบรับของ
nodes:
  - {id: mara, at: [0, 0], t: MARA, s: "ทุก plant", k: table, fields: ["BSTME Order Unit", "EKWSL Value key", "VABME Var. OUn"]}
  - {id: marc, at: [0, 1], t: MARC, s: "ราย plant", k: table, fields: ["EKGRP Purch. Group", "WEBAZ GR time", "INSMK Insp. stock"]}
  - {id: info, at: [1, 0], t: "EINA / EINE", s: "ผู้ขาย + วัสดุ", k: table, fields: ["MEINS Order unit", "UEBTO, UNTTO", "NETPR Net price"]}
  - {id: po, at: [2, 0], t: EKPO, s: "รายการ PO", k: table, fields: ["MEINS", "UMREZ, UMREN", "UEBTO, UNTTO", "NETPR, WEBAZ, INSMK"]}
  - {id: gr, at: [3, 0], t: MIGO 101, s: "แปลงหน่วย ตรวจ tolerance", k: doc}
  - {id: iv, at: [3, 1], t: MIRO, s: "เทียบราคาใน PO", k: fi}
edges:
  - [mara, info, ค่าตั้งต้น]
  - [info, po, คัดลอก]
  - [marc, po, ดึงตรง, {o: r, i: b}]
  - [po, gr, อ้างอิง]
  - [po, iv, ราคา, {o: r, i: l}]
```

ลูกศรจาก master ไปยัง PO คือการคัดลอกค่าตอนสร้างเอกสาร ถ้าแก้ต้นทางทีหลัง เอกสารที่สร้างไปแล้วไม่เปลี่ยนตาม

| ค่า | ลำดับที่ PO ใช้ | หมายเหตุ |
|---|---|---|
| Order unit | info record ก่อน แล้วจึง material master [@help-af7eb653] | ข้อความ `06 169` "Order unit adopted from info record" หรือ `06 168` "Order unit copied from material master record" บอกว่าหน่วยมาจากไหน |
| ราคา | conditions ใน contract หรือ info record ถ้าไม่มีอาจเสนอจาก PO ล่าสุดตาม customizing [@help-de7fb653] | ราคาใน Accounting view ไม่ถูกใช้ใน PO |
| Tolerance, reminder | info record ก่อน แล้วจึง purchasing value key | ระบบคัดลอกค่าจาก value key ลง info record ตั้งแต่ตอนสร้าง info record |
| Planned delivery time | info record ก่อน แล้วจึง `MARC-PLIFZ` | ส่วน MRP ใช้ค่าใน material master เป็นหลัก ถ้าจะให้ใช้ค่าจากแหล่งซื้อต้องตั้ง customizing (บทที่ 8) |
| Tax code | info record หรือ condition ภาษีที่ใช้ Tax ind. f. material | ขึ้นกับ calculation schema ของบริษัท |
| GR processing time, inspection stock | material master | แก้ในรายการ PO ได้ |
| ข้อความ PO text | ข้อความของ info record มาก่อน จะให้พิมพ์ข้อความของ material master ด้วยก็ได้ | ปรับได้ที่ copying rules ของ text ใน customizing |
| แหล่งซื้อ | quota arrangement → source list → outline agreement และ info record [@help-9c7fb653] | ถ้าเหลือมากกว่าหนึ่งราย ระบบขึ้นรายการให้ผู้ซื้อเลือก แต่ถ้ารันแบบ background ระบบเลือก outline agreement ก่อน info record |

ถ้าระบบหาราคาจากที่ไหนไม่ได้เลย PO จะขึ้น `06 215` "Please enter net price" ให้ผู้ซื้อพิมพ์ราคาเอง

## ตัวอย่างเต็ม: สั่งเป็นตัน เก็บเป็นกิโล

ตัวอย่างนี้ซื้อเหล็กครึ่งตันจาก Siam Steel Supply ราคา 48,000 บาทต่อตัน หรือ 48.00 บาทต่อกิโล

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

ถ้าผู้ขายขายเป็นตันแต่ตั้งราคาเป็นกิโล ให้ใช้ Order Unit เป็น TO เหมือนเดิม แล้วใส่ order price unit (หน่วยของราคา) ใน info record เป็น KG ราคา 48.00 ต่อ 1 KG ระบบใช้หน่วยนี้ตอนตรวจบิลด้วย [@help-af7eb653] ยอดรวมเท่ากับ 24,000 เหมือนเดิม แต่ผู้ซื้อเทียบราคากับใบเสนอราคาได้ตรงกว่า ส่วนของที่ตัวคูณไม่แน่นอน เช่น ขายเป็นแผ่นแต่คิดเงินตามน้ำหนักที่ชั่งจริง ตอนรับของต้องใส่ทั้งสองจำนวน [@help-b563bd53]

::: case ตัวคูณผิดหนึ่งช่อง ราคาเฉลี่ยพุ่งสามเท่า
TG-LOCK-001 นับเป็น PC แต่ซื้อเป็นกล่อง (CAR) กล่องละ 50 ชิ้น ราคา 6,000 บาท สมมติว่าเหลือสต็อก 200 PC มูลค่า 24,000 (120.00 ต่อชิ้น) และตอน MM01 คนกรอกใส่ตัวคูณผิดเป็น 1 CAR = 1 PC

เมื่อรับ 10 CAR มูลค่า 60,000 ระบบบวกสต็อกแค่ 10 PC เป็น 210 PC มูลค่า 84,000 ราคาเฉลี่ยจึงกลายเป็น 400.00 ที่ถูกต้องคือ 700 PC มูลค่า 84,000 ราคา 120.00 คนที่เห็นก่อนมักเป็นคลัง เพราะนับของได้มากกว่าในระบบ 490 ชิ้น

การแก้ตัวคูณทีหลังไม่ง่าย เพราะ PO ที่เปิดไปแล้วเก็บตัวคูณเดิมไว้ใน `EKPO-UMREZ` ต้องยกเลิกการรับของ แก้ตัวคูณใน material master แล้วสร้างรายการ PO ใหม่ วิธีป้องกันคือ ก่อนเปิดใช้วัสดุที่มี Order Unit ให้ทดลองทำ PO หนึ่งใบ แล้วดูช่อง Qty in SKU (จำนวนในหน่วยสต็อก) ใน `MIGO` ว่าตรงกับของจริงหรือไม่
:::

## ข้อความที่เจอบ่อยหลังทำ view นี้

ข้อความทั้งหมดมาจาก message class 06 และ ME [@ds-06; @ds-me]

| ข้อความ | สาเหตุ | แก้ที่ไหน |
|---|---|---|
| `06 771` Material & not maintained by purchasing | ไม่มี Purchasing view ที่ plant ใน PO | `MM01` extend Purchasing view ให้ plant นั้น |
| `06 773` Material & maintained neither by MRP nor by purchasing | ไม่มีทั้ง MRP และ Purchasing view | เหมือนแถวบน และเพิ่ม MRP view ถ้าวัสดุต้องวางแผน |
| `ME 053` Status "&" of material & does not allow external procurement หรือ `ME 054` Material &1 has status "&3" in plant &2 | ติดสถานะใน `MARC-MMSTA` หรือ `MARA-MSTAE` | ถามทีม master data ว่าระงับเพราะอะไร ก่อนเปลี่ยนสถานะ |
| `06 156` Order unit in PO differs from order unit in info record | ผู้ซื้อพิมพ์หน่วยอื่นใน PO | ตรวจใน PO ว่าราคาตรงกับหน่วยใหม่แล้ว |
| `06 294` Order unit of requisition will be replaced by order unit from info record | PR เป็น KG info record เป็น TO | เป็นเรื่องปกติ ให้ตรวจจำนวนหลังแปลงหน่วย |
| `06 723` Source of supply blocked (according to source list) | ผู้ขายรายนี้ถูกติ๊ก Blk ใน source list | เปลี่ยนผู้ขาย หรือปลดใน `ME01` |
| `06 510` According to quota arrangement, it is not this source's turn | ถึงคิวผู้ขายอีกราย | เลือกผู้ขายตาม quota ถ้าจำเป็นต้องซื้อจากรายเดิม ให้จดเหตุผลไว้ |

::: check ก่อนส่งวัสดุให้จัดซื้อใช้
- ถ้า Order Unit ต่างจาก Base Unit ตรวจตัวคูณกับหีบห่อจริงแล้ว
- Purchasing Group เป็นของผู้ซื้อที่ยังดูแลวัสดุนี้อยู่
- Value key ให้ tolerance ที่คลังรับได้จริง โดยเฉพาะของที่ซื้อเป็นน้ำหนัก
- ถ้าติ๊ก Source list มีรายการใน `ME01` ที่ยังไม่หมดอายุ
- มี info record ชนิดที่ถูกต้องกับผู้ขายอย่างน้อยหนึ่งราย
- PO text มีสเปกครบในภาษาที่ผู้ขายอ่าน
:::
