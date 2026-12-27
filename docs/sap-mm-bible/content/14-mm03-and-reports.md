# MM03 และรายงานที่ใช้ตอบคำถาม

คำถามเรื่องวัสดุเกือบทั้งหมดตอบได้จากจอที่เปิดดูอย่างเดียว ไม่ต้องแก้ข้อมูล และไม่ต้องรอ IT ดึงให้ บทนี้เริ่มจาก MM03 ซึ่งดูวัสดุทีละตัว แล้วไปที่รายงานซึ่งดูได้หลายตัว ถ้ามีคำถามอยู่แล้ว ให้เปิดตาราง "คำถามไหนใช้ T-code ไหน" ก่อน

ปริมาณ มูลค่า และเลขเอกสารในรูปเป็นตัวอย่างของบริษัทสมมติในเล่มนี้ ถ้าไม่ได้บอกวันไว้ คือยอดเช้าวันที่ 18 ธันวาคม 2026 หลังบันทึก invoice เหล็กแล้ว และก่อนเริ่มผลิตโครง

## MM03 ดูวัสดุทีละตัว

`MM03` หน้าตาเหมือน MM02 แต่ทุกช่องเป็นสีเทาและแก้ไม่ได้ ใส่เลขวัสดุแล้วกด Enter เลือก view ใส่ plant แล้วกด Enter อีกครั้งก็ถึงจอข้อมูล เปิดค้างไว้ได้เพราะไม่ lock คนอื่น ผู้ใช้ทุกแผนกจึงควรมีสิทธิ์นี้แม้ไม่มีสิทธิ์แก้ ถ้าดูบน Fiori บทที่ 28 มีตารางบอกว่า view ไหนย้ายไปอยู่แท็บไหน

```sapgui
caption: MM03 เลือก view แล้วระบุ plant ที่ต้องการดู
tcode: MM03
title: Display Material (Initial Screen)
apptb: [{t: "Select View(s)", n: 2}, {t: "Organizational Levels", n: 3}, "Data"]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 20, f4: true, d: Steel sheet 1.2 mm, n: 1}]
status: {k: S, t: ""}
notes:
  - "ถ้าไม่รู้เลข กด F4 แล้วค้นด้วยคำอธิบาย (ดูหัวข้อ F4 ข้างล่าง)"
  - "ครั้งแรกให้เลือกทุก view ที่สนใจแล้วกด Default setting ครั้งต่อไปไม่ต้องติ๊กใหม่ รายการนี้แสดงเฉพาะ view ที่วัสดุตัวนี้มีข้อมูลแล้ว ถ้าไม่มี Accounting 1 ในรายการ แปลว่ายังไม่มีใครสร้างให้ที่ plant ไหนเลย"
  - "ใช้เปลี่ยน plant ที่กำลังดู กดปุ่มนี้จากจอข้อมูลได้เลย ไม่ต้องย้อนกลับมาหน้าแรก"
```

ถ้าอยู่ในจอข้อมูลแล้วอยากดู plant 1100 ให้กด **Organizational Levels** เปลี่ยนเลข plant แล้วกด Enter แท็บเดิมจะแสดงค่าของ plant ใหม่ ถ้าขึ้น `M3 351` "Material & not maintained in plant &" แปลว่า plant นั้นยังไม่มีข้อมูล ต้องเพิ่มด้วย MM01 (บทที่ 5)

ปุ่ม **Additional Data** เปิดข้อมูลที่ไม่ได้อยู่ในแท็บไหน ได้แก่ คำอธิบายทุกภาษา หน่วยสำรองพร้อมอัตราแปลง EAN และข้อความ ถ้ากดจากแท็บที่ใส่ plant เช่น MRP 1 จะมี **Consumption** ด้วย คือยอดใช้ย้อนหลังแยกรายงวดของ plant นั้น เลือกดูยอดรวม (total) หรือเฉพาะที่ไม่ได้วางแผน (unplanned) ได้ [@help-0215c453]

ถ้าอยากรู้ว่าเมื่อวันที่ 1 พฤศจิกายนช่องไหนมีค่าอะไร ให้ใช้ `MM19` หรือเมนู Material > Display > Display at key date [@help-2f15c453] ระบบคำนวณย้อนจากประวัติการแก้ไข (change document) บางเรื่องจึงดูย้อนไม่ได้ เช่น classification, long text และ consumption [@help-2c15c453]

### อ่านวัสดุหนึ่งตัวในสองนาที

เมื่อเจอวัสดุที่ไม่เคยรู้จัก ไล่ดูเจ็ดจุดนี้ตามลำดับ

| ลำดับ | ส่วนของจอ | ดูช่องไหน | บอกอะไร |
|---|---|---|---|
| 1 | หัวจอ | Material Type ในวงเล็บ | เป็นของประเภทไหน คุมสต็อกและมูลค่าหรือไม่ |
| 2 | Basic Data 1 | Base Unit, X-plant matl status | นับเป็นหน่วยอะไร และยังใช้อยู่หรือกำลังเลิกใช้ |
| 3 | Purchasing | Order Unit, Purchasing Group | ซื้อเป็นหน่วยอะไร ผู้ซื้อกลุ่มไหนดูแล |
| 4 | MRP 1 | MRP Type, MRP Controller, Lot Size | ระบบวางแผนให้หรือไม่ ใครเป็นผู้วางแผน |
| 5 | MRP 2 | Procurement Type, Planned Deliv. Time | ซื้อหรือผลิตเอง ใช้เวลากี่วัน |
| 6 | Accounting 1 | Valuation Class, Price Control, ราคา, Total Stock, Total Value | มูลค่าเท่าไร ลงบัญชีไหน |
| 7 | Plant Stock | Unrestricted, Quality Inspection, Blocked | ใน plant นี้มีของที่ใช้ได้ รอตรวจ และถูกห้ามใช้เท่าไร |

```sapgui
caption: Accounting 1 ใน MM03 ตอบได้ทั้งราคา ปริมาณ และมูลค่าของทั้ง plant
tcode: ""
title: "Display Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels]
tabs: [Basic data 1, Purchasing, MRP 1, MRP 2, Accounting 1, Plant stock]
active: 4
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 34, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: General Valuation Data
    rows:
      - [{l: Base Unit of Measure, v: KG, w: 4, ro: true}, {l: Currency, v: THB, w: 5, ro: true}]
      - [{l: Valuation Class, v: "3000", w: 6, ro: true, n: 1}, {l: Current period, v: "12 2026", w: 8, ro: true}]
  - group: Prices and Values
    rows:
      - [{l: Price control, v: V, w: 3, ro: true}, {l: Price Unit, v: "1", w: 6, ro: true, n: 3}]
      - [{l: Moving price, v: "46.33", w: 12, ro: true, n: 2}, {l: Standard price, v: "", w: 12, ro: true}]
      - [{l: Total Stock, v: "1,500", w: 12, ro: true}, {l: Total Value, v: "69,500.00", w: 14, ro: true, n: 4}]
status: {k: S, t: ""}
notes:
  - "`MBEW-BKLAS` ระบบใช้ค่านี้หาบัญชีสต็อก (บทที่ 18)"
  - "ราคาเฉลี่ยที่แสดงถูกปัดเศษแล้ว ถ้าต้องการค่าที่ละเอียดกว่า ให้เอา Total Value หาร Total Stock"
  - "บอกว่าราคาข้าง ๆ เป็นราคาต่อกี่หน่วย ถ้าช่องนี้เป็น 1000 ราคาจะแสดงเป็น 46,333 คือราคาต่อ 1,000 KG"
  - "`MBEW-SALK3` รวมทุก Storage Location ใน plant ทั้งของที่ใช้ได้ ของรอตรวจ (QI) และของ blocked"
```

## คำถามไหนใช้ T-code ไหน

| คำถาม | T-code | ดูอะไรในจอ |
|---|---|---|
| ใครสร้าง สร้างเมื่อไร | `SE16N` ตาราง `MARA` | `MARA-ERNAM` กับ `MARA-ERSDA` ถ้ารู้ชื่อคนแล้ว ใช้ `MM60` เลือกตามผู้สร้างได้ |
| ใครแก้อะไรล่าสุด | `MM04` | วันที่ ชื่อคนแก้ ค่าเก่าและค่าใหม่ (บทที่ 13) |
| คนหนึ่งสร้างหรือแก้วัสดุตัวไหนบ้างในช่วงวันที่ | `RSSCD100` | เลขวัสดุ วันที่ T-code และช่องที่แก้ ของการ Save แต่ละครั้ง (หัวข้อ MM04 ของบทนี้) |
| มีใน plant ไหนบ้าง | `SE16N` ตาราง `MARC` | หนึ่งแถวคือหนึ่ง plant ส่วน `MMBE` บอกเฉพาะเรื่องสต็อก |
| วัสดุประเภทนี้มีกี่ตัว | `MM60` | ใส่ Material Type แล้วดูจำนวนบรรทัด |
| วัสดุตัวไหนยังขาด Accounting view | `MM50` | ใส่ Maintenance status เป็น B แล้วดูรายชื่อที่ขึ้นมา |
| ตอนนี้มีของเท่าไร อยู่ที่ไหน | `MMBE` | ยอดของวัสดุหนึ่งตัวในทุก plant |
| ทั้งคลังมีอะไร มูลค่าเท่าไร | `MB52` | ยอดและมูลค่าของหลายวัสดุในรายงานเดียว |
| ณ วันที่ 30 พฤศจิกายน มีเท่าไร | `MB5B` | ยอดต้นช่วงและปลายช่วงของวันที่ที่ใส่ |
| ของหายไปไหน ใครเบิก | `MB51` | movement type และชื่อผู้ใช้ของแต่ละรายการ |
| ของกำลังเดินทางระหว่าง plant | `MB5T` | ยอด stock in transit |
| ของที่ส่งไปให้ผู้รับจ้างผลิต | `MBLB` | ยอดแยกตามผู้รับจ้าง |
| จะขาดเมื่อไร มี PO มาไหม | `MD04` | บรรทัดแรกที่ยอดคงเหลือติดลบ และบรรทัด POitem |
| ใช้ในสินค้าตัวไหน | `CS15` | รายชื่อสินค้าที่มีวัสดุนี้ใน BOM |
| ซื้อจากใคร ราคาเท่าไร | `ME1M` | info record ของผู้ขายแต่ละราย |
| เคยซื้อราคาเท่าไร | `ME1P` หรือ `ME2M` | ราคาใน PO ที่ผ่านมา |
| ใช้เดือนละเท่าไร | `MM03` Additional Data > Consumption หรือ `MC.9` | ยอดใช้แยกรายงวด |
| ของตัวไหนเคลื่อนไหวช้า หรือค้างไม่ถูกใช้เลย | `MC46`, `MC50` | รายชื่อวัสดุที่ไม่ถูกใช้มานาน |
| มูลค่าสต็อกตรงกับบัญชีไหม | `MB5L` | ผลต่างของแต่ละบัญชี |
| ใครจองของไว้ | `MB25` | ใบจอง (reservation) ที่ยังเบิกไม่ครบ |
| ต้นทุนมาจากอะไร | `CK13N` | รายการต้นทุนที่คำนวณไว้ (cost estimate) |

```flow
caption: รายงานสต็อกแบ่งตามเวลาที่ถาม และตารางที่แต่ละรายงานอ่าน
nodes:
  - {id: a, at: [0, 0], t: "รายการที่เกิดแล้ว", s: "MB51", k: sap}
  - {id: b, at: [1, 0], t: "ยอด ณ วันที่", s: "MB5B", k: sap}
  - {id: c, at: [2, 0], t: "ยอดตอนนี้", s: "MMBE, MB52", k: sap}
  - {id: d, at: [3, 0], t: "ยอดที่จะเป็น", s: "MD04, CO09", k: sap}
  - {id: s, at: [0, 1], t: MSEG, s: เอกสาร movement, fields: ["*MBLNR", "BWART", "MENGE"]}
  - {id: m, at: [2, 1], t: MARD / MBEW, s: ยอดปัจจุบัน, fields: ["LABST Unrestricted", "SALK3 Value"]}
  - {id: r, at: [3, 1], t: "PO, PR, SO, order", s: "เอกสารที่เปิดอยู่", k: doc}
edges:
  - [s, a, อ่าน]
  - [m, c, อ่าน]
  - [r, d, รวมกับยอด]
  - [m, b, ยอดตั้งต้น]
  - [s, b, หักย้อนหลัง]
```

ระบบไม่ได้เก็บยอดของทุกวันไว้ `MB5B` จึงเริ่มจากยอดปัจจุบันแล้วหักรายการย้อนกลับไปถึงวันที่ถาม และช้ากว่า `MB52` มาก ให้ใส่วัสดุกับ plant ทุกครั้ง รายงานสต็อกกลุ่มนี้ คือ `MB52`, `MB5B`, `MB5T`, `MBLB` และ `CO09` ใช้ได้ทั้ง ECC และ S/4HANA [@help-5307b753]

## MMBE: ของตัวนี้อยู่ที่ไหนบ้าง

`MMBE` แสดงสต็อกของวัสดุหนึ่งตัวในทุก plant และทุก Storage Location พร้อมกัน ต่างจากแท็บ Plant Stock ใน MM03 ที่เห็นทีละ plant ที่จอแรกใส่เลขวัสดุ เว้น Plant ว่างถ้าต้องการดูทุก plant แล้วกด Execute [@help-7b24ba53]

```sapgui
caption: MMBE แสดงยอดเป็นชั้น จากบริษัท ลงไป plant และ storage location
tcode: MMBE
title: "Stock Overview: Basic List"
menu: [List, Edit, Goto, Extras, System, Help]
apptb: [Detailed Display, New Selection]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}]
      - [{l: Material Type, v: ROH, w: 6, ro: true, d: Raw materials}, {l: Unit of Measure, v: KG, w: 4, n: 1}]
  - table:
      sel: false
      cols: [{h: Client/Company Code/Plant/Storage Location, w: 38}, {h: Unrestricted use, w: 14, r: true}, {h: Qual. inspection, w: 14, r: true}, {h: Reserved, w: 10, r: true}]
      rows:
        - [Full, "1,500.000", "", "1,200.000"]
        - ["   1000 Thai Cabinet Co., Ltd.", "1,500.000", "", "1,200.000"]
        - ["      1000 Rayong Plant", {v: "1,500.000", n: 2}, "", {v: "1,200.000", n: 3}]
        - ["         RM01 Raw materials", "1,500.000", "", ""]
status: {k: S, t: ""}
notes:
  - "พิมพ์ TO แล้วกด New Selection ระบบแสดงยอดเป็นตันให้ หน่วยที่ใช้ได้ดูที่เมนู Extras > Allowed Units of Measure"
  - "Unrestricted use คือของที่เบิกได้ ส่วน Qual. inspection คือของที่ยังรอผลตรวจ"
  - "production order 1000788 จองไว้แล้ว 1,200 KG แต่ระบบยังไม่หักออกจาก unrestricted ของที่ยังว่างจริงจึงเหลือ 300 KG"
```

ดับเบิลคลิกที่แถวเพื่อดู stock type ทั้งหมดของระดับนั้น [@help-7b24ba53] ก่อนตอบใครว่ามีของเท่าไร ให้หักช่อง Reserved ออกจาก Unrestricted ก่อน หรือเปิด `CO09` ซึ่งคำนวณยอดที่ยังว่างให้ ส่วนจอ Fiori ที่ทำงานเดียวกับ `MMBE` คือ [](#fig:fiori-stock)

## MB52: ทั้งคลังมีอะไรบ้าง

`MB52` แสดงสต็อกของหลายวัสดุพร้อมมูลค่า ใช้ตอนปิดเดือน ตอนนับสต็อก หรือเมื่อมีคนถามว่าคลังนี้มีของมูลค่าเท่าไร ใส่ Plant เลือกช่องด้านล่างให้ตรงกับที่ต้องการ แล้วกด Execute

```sapgui
caption: จอใส่เงื่อนไขของ MB52 ช่องติ๊กด้านล่างมีผลกับรายการที่ได้มากที่สุด
tcode: MB52
title: Display Warehouse Stocks of Material
menu: [Program, Edit, Goto, System, Help]
apptb: [Execute, {t: Get Variant, n: 4}]
body:
  - group: Database Selections
    rows:
      - [{l: Material, v: "", w: 18, f4: true}, {l: to, v: "", w: 18, f4: true, short: true}]
      - [{l: Plant, v: "1000", w: 6, f4: true}, {l: Storage Location, v: "", w: 6, f4: true}]
      - [{l: Material Type, v: "", w: 6, f4: true}, {l: Material Group, v: "", w: 9, f4: true}]
  - group: Selection
    rows:
      - [{cb: false, l: Also Select Special Stocks, n: 1}]
  - group: List Display
    rows:
      - [{cb: false, l: Display Negative Stocks Only, n: 2}]
      - [{cb: false, l: Display Batch Stocks}]
      - [{cb: true, l: No Zero Stock Lines, n: 3}]
      - [{cb: false, l: Do Not Display Values}]
status: {k: S, t: ""}
notes:
  - "ถ้าไม่ติ๊ก จะไม่เห็นของที่ผู้ขายฝากไว้กับเรา (consignment), ของที่ผูกกับใบขาย (sales order stock) และของที่อยู่กับผู้รับจ้าง"
  - "แสดงเฉพาะยอดติดลบ ใช้ตอนปิดเดือน ถ้าไม่มีบรรทัดขึ้นมาเลยแปลว่าไม่มียอดติดลบ"
  - "ซ่อนบรรทัดที่ยอดเป็นศูนย์ ปกติติ๊กไว้ เอาออกเมื่ออยากรู้ว่าวัสดุถูกเปิดใน Storage Location นั้นแล้วหรือยัง"
  - "เรียกชุดเงื่อนไขที่บันทึกไว้ (ดูหัวข้อ variant ท้ายบท)"
```

```sapgui
caption: ผลของ MB52 ของวันที่ 18.12.2026 หนึ่งแถวต่อวัสดุต่อ Storage Location
title: Display Warehouse Stocks of Material
menu: [List, Edit, Goto, Views, Settings, System, Help]
apptb: [Details, Sort, Set Filter, Total, Export]
body:
  - table:
      sel: false
      cols: [{h: Material, w: 15}, {h: Plnt, w: 5}, {h: SLoc, w: 5}, {h: Unrestricted, w: 11, r: true}, {h: BUn, w: 4}, {h: Value Unrestricted, w: 13, r: true}, {h: In Quality Insp., w: 11, r: true}, {h: Blocked, w: 8, r: true}]
      rows:
        - [RM-STEEL-001, "1000", RM01, "1,500", KG, {v: "69,500.00", n: 1}, "0", "0"]
        - [TG-LOCK-001, "1000", RM01, {v: "320", n: 2}, PC, "38,400.00", "0", "0"]
        - [SP-BEARING-001, "1000", SP01, "10", PC, "8,500.00", "0", {v: "2", n: 3}]
        - [NV-GLOVE-001, "1000", SP01, "80", PAA, {v: "0.00", n: 4}, "0", "0"]
status: {k: S, t: ""}
notes:
  - "มูลค่าคิดจากราคาปัจจุบันของ plant ไม่ใช่ราคาตอนรับ"
  - "ใบสั่งผลิตตู้ 1000789 จะเบิก 100 PC เหลือ 220 ซึ่งใกล้จุดสั่งซื้อ (reorder point) 200 แล้ว ให้ดูต่อใน `MD04`"
  - "ของ blocked ยังนับมูลค่าเต็มอยู่ในบัญชี ถ้าเป็นของเสียจริงให้ตัดทิ้ง อย่าปล่อยค้างไว้"
  - "ถุงมือเป็น UNBW ระบบนับจำนวนให้แต่ไม่คุมมูลค่า"
```

MB52 แสดงยอด ณ เวลาที่กด Execute รายการนี้ดึงวันที่ 18 ธันวาคม หลังรับเหล็ก 500 KG และก่อนเบิกเหล็กไปทำโครง โครง กล่อง และตู้ไม่ขึ้นในรายการ เพราะตอนนั้นยอดยังเป็นศูนย์และติ๊ก No Zero Stock Lines ไว้ กล่องมาถึงวันที่ 23 โครงผลิตวันที่ 21 ถึง 23 และตู้ผลิตวันที่ 24 ถึง 28 (บทที่ 19)

ถ้าต้องการดูต่อ ให้เลือกแถวแล้วกดปุ่ม Call Up Report ระบบเปิด MB51, stock in transit, reservation, MD04 หรือเอกสารจัดซื้อ โดยใส่วัสดุกับ plant ให้เลย [@help-4d70f69e]

::: warn มูลค่าใน MB52 ไม่ใช่หลักฐานปิดบัญชี
MB52 คิดมูลค่าโดยเอาปริมาณของแต่ละ Storage Location คูณราคา ผลรวมจึงอาจต่างจากบัญชีเล็กน้อยเพราะการปัดเศษ เวลาเทียบกับบัญชีแยกประเภทให้ใช้ `MB5L`
:::

## MB51: เกิดอะไรขึ้นกับของ

`MB51` แสดงการเคลื่อนไหวของสต็อกทุกรายการ ใช้ตอบว่าใครรับ ใครเบิก เบิกเข้า cost center ไหน และยกเลิกไปแล้วหรือยัง ที่จอแรกใส่วัสดุ plant และช่วง Posting Date แล้วกด Execute

```sapgui
caption: MB51 ประวัติของ RM-STEEL-001 หนึ่งแถวคือหนึ่งรายการเอกสาร
tcode: MB51
title: Material Document List
menu: [List, Edit, Goto, Views, Settings, System, Help]
apptb: [Details, Detailed List, Total, Export]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}, {l: Plant, v: "1000", w: 6, ro: true}]
  - table:
      sel: false
      cols: [{h: SLoc, w: 5}, {h: MvT, w: 4}, {h: S, w: 2}, {h: Mat. Doc., w: 11}, {h: Item, w: 4}, {h: Pstng Date, w: 11}, {h: Qty in UnE, w: 11, r: true}, {h: EUn, w: 4}, {h: User Name, w: 10}]
      rows:
        - [RM01, {v: "101", n: 1}, "", {v: "5000005678", n: 2}, "1", "15.12.2026", {v: "0.500", n: 3}, TO, MMUSER01]
        - [RM01, "561", "", "4900000102", "1", "25.11.2026", "1,000", KG, MMUSER01]
status: {k: S, t: ""}
notes:
  - "movement type บอกชนิดงาน 101 รับของ, 201 เบิกเข้า cost center, 261 เบิกเข้า order, 601 ส่งลูกค้า ส่วน 561 ในบรรทัดล่างคือยอดยกมาตอนเริ่มใช้ระบบ (ภาคผนวก C)"
  - "ดับเบิลคลิกเพื่อเปิดเอกสาร แล้วกดปุ่ม FI Documents เพื่อดูรายการบัญชี"
  - "Qty in UnE คือจำนวนในหน่วยที่คนลงรายการพิมพ์ (unit of entry) ใบรับนี้พิมพ์เป็นตันตาม PO 0.500 TO จึงเท่ากับ 500 KG ในสต็อก ถ้าจะรวมยอดหลายแถว ให้เพิ่มคอลัมน์จำนวนใน Base Unit (`MSEG-MENGE`) ก่อน"
```

ข้อแนะนำเวลาใช้ `MB51`

- ใส่ Posting Date ทุกครั้ง เพราะตารางนี้ใหญ่ ถ้าไม่ใส่จะรอนานมาก
- ถ้าหาการเบิก ให้กรอง movement type เป็น 201 กับ 202 พร้อมกัน จะเห็นทั้งใบเบิกและใบที่ยกเลิก
- ถ้าอยากเห็น Cost Center, Order หรือเลข PO ให้กด Detailed List แล้วเพิ่มคอลัมน์ใน layout

::: s4 S/4HANA: ข้อมูลอยู่ที่ไหน
ECC เก็บใน `MKPF` กับ `MSEG` ส่วน S/4HANA เก็บในตารางเดียวคือ `MATDOC` MB51 ใช้ได้เหมือนเดิมทั้งสองระบบ คนที่เขียนรายงานเองควรอ่านผ่าน CDS view (บทที่ 22)
:::

## MB5B: ณ วันนั้นมีเท่าไร

ใช้ `MB5B` เมื่อมีคนถามยอดย้อนหลัง เช่น ผู้ตรวจสอบบัญชี ที่จอแรกใส่วัสดุ plant และช่วงวันที่ เลือกชนิดสต็อกตามตารางท้ายหัวข้อนี้ แล้วกด Execute

```sapgui
caption: MB5B แบบ Valuated Stock ให้ทั้งปริมาณและมูลค่า ณ วันแรกกับวันสุดท้ายของช่วงที่เลือก
tcode: MB5B
title: Stocks for Posting Date
menu: [List, Edit, Goto, Settings, System, Help]
apptb: [Details, Export]
body:
  - rows:
      - [{l: Valuation Area, v: "1000", w: 6, ro: true}, {l: Material, v: RM-STEEL-001, w: 18, ro: true}]
  - table:
      sel: false
      cols: [{h: "", w: 30}, {h: Quantity, w: 14, r: true}, {h: BUn, w: 4}, {h: Value, w: 14, r: true}, {h: Crcy, w: 5}]
      rows:
        - ["Stock on 01.12.2026", "1,000", KG, "45,000.00", THB]
        - ["Total/Val. of receipts", {v: "500", n: 1}, KG, {v: "24,500.00", n: 2}, THB]
        - ["Total/Val. of issues", "0", KG, "0.00", THB]
        - ["Stock on 18.12.2026", "1,500", KG, "69,500.00", THB]
status: {k: S, t: ""}
notes:
  - "รับของ 500 KG จาก PO 4500001234"
  - "24,000 มาจากตอนรับของ อีก 500 มาจากใบแจ้งหนี้ที่ราคา 49.00 (บทที่ 18)"
```

| ชนิดสต็อกที่เลือก | ได้อะไร | ใช้เมื่อ |
|---|---|---|
| Storage Loc./Batch Stock | ปริมาณอย่างเดียว แยกตาม Storage Location | คลังต้องการเทียบกับยอดนับ |
| Valuated Stock | ปริมาณกับมูลค่ารวมทั้ง plant | บัญชีต้องการมูลค่า ณ วันนั้น |
| Special Stock | ยอดของ consignment, project stock หรือ sales order stock | ต้องการดูของกลุ่มพิเศษเหล่านี้ |

ยอดจากสองแบบแรกอาจไม่เท่ากัน เช่น ของที่กำลังโอนข้าม plant นับอยู่ใน Valuated Stock แล้ว แต่ยังไม่อยู่ใน Storage Location ใด

## MD04: จะขาดเมื่อไร

`MD04` เริ่มจากสต็อกปัจจุบัน แล้วเรียงเอกสารทุกใบที่จะทำให้ของเพิ่มหรือลดตามวันที่ พร้อมยอดคงเหลือหลังเอกสารแต่ละใบ ใส่วัสดุกับ plant แล้วกด Enter ระบบคำนวณใหม่ทุกครั้งที่เปิด ต่างจาก `MD05` ที่แสดงผลของ MRP รอบล่าสุดและไม่เปลี่ยนจนกว่าจะรันใหม่ [@help-0819ba53] ใน S/4HANA รวม 1605 ถ้ารันด้วย MRP Live (`MD01N`) จะไม่มีรายการให้ `MD05` แสดง จึงต้องดูที่ `MD04` [@help-1d4ee551]

```sapgui
caption: MD04 อ่านคอลัมน์ Available Qty จากบนลงล่าง บรรทัดแรกที่ติดลบคือวันที่ของขาด
tcode: MD04
title: "Stock/Requirements List as of 09:20 hrs"
menu: [List, Edit, Goto, Settings, Environment, System, Help]
apptb: [Show Overview Tree, Refresh]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}]
      - [{l: Plant, v: "1000", w: 6, ro: true}, {l: MRP type, v: PD, w: 4, ro: true}]
  - table:
      sel: false
      cols: [{h: Date, w: 11}, {h: MRP element, w: 12}, {h: MRP element data, w: 24}, {h: Excep., w: 6}, {h: Rec./reqd qty, w: 11, r: true}, {h: Available Qty, w: 11, r: true}]
      rows:
        - ["18.12.2026", Stock, "", "", "", "1,500"]
        - ["21.12.2026", OrdRes, {v: SF-FRAME-001, n: 1}, "", "1,200-", "300"]
        - ["08.01.2027", POitem, "4500001260/00010", {v: "15", n: 2}, "500", {v: "800", n: 3}]
        - ["11.01.2027", {v: DepReq, n: 4}, SF-FRAME-001, "", "600-", "200"]
        - ["18.01.2027", DepReq, SF-FRAME-001, "", "600-", {v: "400-", n: 5}]
status: {k: S, t: ""}
notes:
  - "OrdRes คือของที่ใบสั่งผลิตจองไว้ ใบนี้คือ production order 1000788 ซึ่งจะเบิก 1,200 KG ทำโครง 100 ชิ้น"
  - "คอลัมน์นี้คือ exception message เป็นคำแนะนำจากระบบว่าควรทำอะไรกับเอกสารใบนั้น เลข 15 แปลว่าเลื่อนวันส่งออกไปได้ เพราะของมาถึงวันที่ 8 แต่เริ่มใช้วันที่ 11"
  - "จะมี 800 จริงก็ต่อเมื่อของตาม PO ใบนี้ (POitem) มาตรงวัน"
  - "DepReq คือความต้องการที่มาจากแผนผลิตโครง SF-FRAME-001 ซึ่งยังไม่ได้เปิดเป็นใบสั่งผลิต"
  - "วันที่ 18 ของจะขาด 400 KG ถ้ารัน MRP แล้วยังไม่มีใบเสนอซื้อมาเติม ให้ไล่ตามผังในบทที่ 26"
```

คำแนะนำให้เลื่อนเข้า เลื่อนออก หรือยกเลิก ขึ้นเฉพาะกับเอกสารที่ MRP แก้เองไม่ได้ เช่น PO ใบสั่งผลิต หรือ PR ที่มีคนล็อกไว้ ผู้วางแผนจึงต้องไปแก้เอกสารนั้นเอง [@help-0a98b653] เลขที่เจอบ่อยคือ 10 เลื่อนเข้า และ 15 เลื่อนออก [@help-3138697863]

ถ้าต้องดูหลายวัสดุพร้อมกันตาม MRP Controller ใช้ `MD07` ส่วนความหมายของ MRP element กับ exception ตัวอื่นที่ใช้บ่อยอยู่ในบทที่ 19 จอ Fiori ที่ทำงานเดียวกับ `MD07` คือ [](#fig:fiori-monitor) ส่วนจอที่ดูวัสดุทีละตัวแบบ `MD04` คือ [](#fig:fiori-manage)

## CS15: ใช้ในสินค้าตัวไหน

ก่อนเปลี่ยน เลิกใช้ หรือปรับราคาวัตถุดิบ ต้องรู้ก่อนว่ามีสินค้าตัวไหนใช้วัสดุนี้อยู่ `CS15` ค้นย้อนจากส่วนประกอบขึ้นไปหาสินค้าตาม BOM

```sapgui
caption: CS15 แบบหลายชั้น เหล็กอยู่ในโครง และโครงอยู่ในตู้
tcode: CS15
title: "Where-Used List: Material"
menu: [List, Edit, Goto, Extras, System, Help]
apptb: [Header Details, Print]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}]
      - [{l: Plant, v: "1000", w: 6, ro: true}, {cb: true, l: Multi-level, n: 1}]
  - table:
      sel: false
      cols: [{h: Level, w: 6}, {h: Component material, w: 18}, {h: Component description, w: 26}, {h: Required qty, w: 11, r: true}, {h: Un, w: 4}, {h: Resulting qty, w: 12, r: true}]
      rows:
        - [".1", SF-FRAME-001, Cabinet frame welded, "12", KG, "1 PC"]
        - ["..2", FG-CABINET-001, Steel cabinet 2 doors, "1", PC, "1 PC"]
status: {k: S, t: ""}
notes:
  - "ถ้าไม่ติ๊ก จะเห็นแค่ชั้นเดียวคือโครง แล้วอาจสรุปผิดว่าไม่กระทบตู้"
```

`CS15` ดูจาก BOM เท่านั้น ถ้าวัสดุถูกเบิกตรงเข้า cost center หรือขายตรง จะไม่ขึ้นในรายงานนี้ ให้ดู `MB51` ประกอบ

## ME1M: ซื้อจากใคร ราคาเท่าไร

ถ้ารู้วัสดุแล้วอยากรู้ว่าใครขาย ใช้ `ME1M` ถ้ารู้ผู้ขายแล้วอยากรู้ว่าขายอะไรบ้าง ใช้ `ME1L` ทั้งสองอ่านจาก info record คือราคาและเวลาส่งของผู้ขายหนึ่งรายต่อวัสดุหนึ่งตัว ส่วนราคาที่เคยซื้อจริงตาม PO ดูใน `ME1P` [@help-2307b753]

```sapgui
caption: ME1M ราคาในรูปเป็นราคาต่อตัน ต้องหาร 1,000 ก่อนเทียบกับราคาใน material master
tcode: ME1M
title: Info Records per Material
menu: [List, Edit, Goto, Environment, System, Help]
apptb: [Info Record, PO Price History]
body:
  - table:
      sel: false
      cols: [{h: Material, w: 15}, {h: Info Record, w: 11}, {h: Supplier, w: 28}, {h: POrg, w: 5}, {h: Net Price, w: 12, r: true}, {h: Per, w: 7}, {h: Plan Del., w: 9}]
      rows:
        - [RM-STEEL-001, {v: "5300000123", n: 1}, 100001 Siam Steel Supply, "1000", "48,000.00", {v: 1 TO, n: 2}, {v: 14 Days, n: 3}]
status: {k: S, t: ""}
notes:
  - "คลิกเพื่อเปิด info record (`ME13`) ดูเงื่อนไขราคาและ PO ล่าสุด"
  - "48,000 ต่อตัน เท่ากับ 48.00 ต่อ KG"
  - "PO ใช้เวลาส่งจาก info record ส่วน MRP ใช้ `MARC-PLIFZ` ใน material master สองค่านี้จึงควรตรงกัน"
```

## MM04: ใครเปลี่ยนค่านี้

ถ้าเมื่อวานยังทำได้แต่วันนี้ทำไม่ได้ ให้เปิด `MM04` ดูก่อนว่ามีใครแก้ค่าอะไรไปบ้าง ในตัวอย่างนี้ คลังถามว่าทำไมลูกปืนหมดแล้ว MRP ยังไม่เสนอซื้อ

```sapgui
caption: MM04 รายละเอียดการแก้ของ SP-BEARING-001 มีคนเปลี่ยน MRP Type จาก VB เป็น ND
tcode: MM04
title: Display Material Change Documents
apptb: [Choose]
body:
  - rows:
      - [{l: Material, v: SP-BEARING-001, w: 18, ro: true}, {l: Changed by, v: MMUSER01, w: 12, ro: true}]
  - table:
      sel: false
      cols: [{h: Plant, w: 6}, {h: Field, w: 30}, {h: Old value, w: 12}, {h: New value, w: 12}]
      rows:
        - ["1000", MRP Type, VB, {v: ND, n: 1}]
status: {k: S, t: ""}
notes:
  - "ND คือไม่ให้ MRP วางแผน จึงไม่มีใบเสนอซื้อ ให้ถามเหตุผลจากคนแก้ก่อนเปลี่ยนกลับ เพราะอาจกำลังเลิกใช้วัสดุนี้"
```

วิธีอ่านรายการ และวิธีค้นหลายวัสดุพร้อมกันจากตาราง `CDHDR` กับ `CDPOS` อยู่ในบทที่ 13

### ใครสร้างหรือแก้วัสดุหลายตัว โดยไม่ใช้ SE16N

MM04 เริ่มจากเลขวัสดุ ถ้าเริ่มจากชื่อคนหรือช่วงวันที่ เช่น "สัปดาห์นี้ MMUSER01 แก้อะไรไปบ้าง" ให้ใช้รายงาน `RSSCD100` ซึ่งอ่าน change document ของข้อมูลทุกชนิดในระบบ [@ds-tcode-rsscd100] จึงต้องบอกก่อนว่าต้องการของ material master

```sapgui
caption: RSSCD100 ทุกอย่างที่ MMUSER01 สร้างหรือแก้ใน material master ระหว่าง 1 ถึง 21 ธันวาคม
tcode: RSSCD100
title: Display Change Documents
menu: [Program, Edit, Goto, System, Help]
apptb: [{t: Execute, n: 4}, Get Variant]
body:
  - rows:
      - [{l: Object Class, v: MATERIAL, w: 16, f4: true, hot: true, n: 1}]
      - [{l: Object ID, v: "", w: 20, f4: true, n: 2}]
      - [{l: Changed by, v: MMUSER01, w: 14, f4: true}]
      - [{l: From Date, v: "01.12.2026", w: 12, f4: true, n: 3}, {l: To Date, v: "21.12.2026", w: 12, f4: true}]
status: {k: S, t: ""}
notes:
  - "ชื่อชนิดข้อมูลของ material master ส่วนผู้ขาย PO และเรื่องอื่นใช้ชื่ออื่น"
  - "ช่องนี้คือเลขวัสดุ เว้นว่างเพื่อดูทุกตัว"
  - "ใส่ช่วงวันที่ทุกครั้งและเริ่มจากช่วงสั้น เพราะระบบเก็บประวัติของทุกแผนกไว้ด้วยกัน"
  - "ผลบอกเลขวัสดุ วันที่ เวลา ผู้ใช้ T-code ช่องที่แก้ ค่าเก่า และค่าใหม่"
```

ชื่อช่องอาจต่างจากนี้เล็กน้อยตาม release ในผลลัพธ์ แถวที่ T-code เป็น MM01 คือการสร้างใหม่หรือ extend แถว MM02 คือการแก้ และ MM17 คือการแก้ทีละมาก ถ้าระบบไม่ให้เปิด ให้ขอ IT รันให้ โดยส่งชื่อผู้ใช้กับช่วงวันที่ไป

ถ้าอยากรู้แค่ว่าใครสร้างวัสดุตัวไหน `MM60` ในหัวข้อถัดไปเลือกตามผู้สร้างได้

::: s4 ทางเลือกเพิ่มใน S/4HANA
จอแรกของ MM04 ในบางระบบมีช่องติ๊กให้แสดงการแก้ทุกช่องของทุกเอกสารในตารางเดียว ไม่ต้องเปิดทีละเอกสาร ช่องนี้มากับส่วน Defense and Security [@help-aa3135b9] ส่วนแอป Manage Product Master Data ค้นวัสดุตามผู้สร้างและวันที่แก้ล่าสุดได้ [@help-d637b1db]
:::

## MM60: รายชื่อวัสดุ

`MM60` แสดงรายชื่อวัสดุ เลือกได้ตามเลขวัสดุ plant, Material Type, Material Group และผู้สร้าง ถ้าได้จำนวนน้อยกว่าที่คิด ให้ดูช่อง **Valuated Materials Only** ที่จอแรก ช่องนี้ติ๊กมาให้ตั้งแต่ต้น ผลคือเห็นเฉพาะวัสดุที่มีทั้งข้อมูลระดับ plant และข้อมูลบัญชี [@help-7414c453] เอาเครื่องหมายออกแล้วเรียกใหม่จะเห็นครบ

```sapgui
caption: MM60 ใช้หาค่าที่ผิดปกติได้ เช่น วัสดุที่ Price Control ไม่เหมือนตัวอื่นในกลุ่มเดียวกัน
tcode: MM60
title: Materials List
menu: [List, Edit, Goto, Settings, System, Help]
apptb: [Details, Set Filter, Export]
body:
  - table:
      sel: false
      cols: [{h: Material, w: 15}, {h: Plnt, w: 5}, {h: Material Description, w: 22}, {h: MTyp, w: 5}, {h: Matl Group, w: 9}, {h: BUn, w: 4}, {h: ValCl, w: 6}, {h: Pr., w: 3}, {h: Price, w: 9, r: true}]
      rows:
        - [RM-STEEL-001, "1000", Steel sheet 1.2 mm, ROH, RM01, KG, "3000", V, "46.33"]
        - [SF-FRAME-001, "1000", Cabinet frame welded, HALB, SF01, PC, "7900", S, "700.00"]
        - [FG-CABINET-001, "1000", Steel cabinet 2 doors, FERT, FG01, PC, "7920", S, "1,000.00"]
        - [TG-LOCK-001, "1000", Cabinet lock set, HAWA, TG01, PC, "3100", V, "120.00"]
        - [PK-CARTON-001, "1000", Carton box cabinet, VERP, PK01, PC, "3050", V, "30.00"]
        - [SP-BEARING-001, "1000", Bearing 6204, ERSA, SP01, PC, "3040", V, "850.00"]
status: {k: S, t: ""}
```

NV-GLOVE-001 กับ NS-PEN-001 ไม่อยู่ในรายการ เพราะไม่มีข้อมูลบัญชี ถ้าต้องการเห็นต้องเอาเครื่องหมายที่ Valuated Materials Only ออก

## MM50: วัสดุไหนยังขาดข้อมูล

เจ้าของ view ควรเปิด `MM50` ทุกสัปดาห์ ใส่ Maintenance status ของแผนกตัวเองแล้วกด Execute ระบบแสดงวัสดุที่แผนกนั้นยังไม่ได้กรอก เลือกวัสดุแล้วกด Maintain materials ก็เข้าไปกรอกต่อได้ทันที [@help-e914c453]

```sapgui
caption: MM50 บัญชีหาวัสดุที่ยังไม่มี Accounting view ใน plant 1000
tcode: MM50
title: List Extendable Materials
menu: [Program, Edit, Goto, System, Help]
apptb: [Execute]
body:
  - rows:
      - [{l: Material, v: "", w: 18, f4: true}]
      - [{l: Maintenance status, v: B, w: 4, f4: true, d: Accounting, n: 1}]
      - [{l: Plant, v: "1000", w: 6, f4: true}, {l: Material Type, v: ROH, w: 6, f4: true, n: 2}]
      - [{l: Created On, v: "01.12.2026", w: 12}, {l: to, v: "31.12.2026", w: 12, short: true}]
status: {k: S, t: ""}
notes:
  - "B = Accounting, E = Purchasing, D = MRP รหัสครบทุกตัวอยู่ในบทที่ 5"
  - "ดูทีละ Material Type จะแบ่งงานง่ายกว่า และเทียบค่ากับวัสดุตัวอื่นในประเภทเดียวกันได้"
```

## MC.9, MC46, MC50: ยอดใช้รายเดือนและของที่ไม่เคลื่อนไหว

ถ้าอยากเห็นแนวโน้มหลายเดือน ใช้ `MC.9` ซึ่งดูตามวัสดุ หรือ `MCBA` (ตาม plant), `MCBC` (ตาม Storage Location) และ `MCBG` (ตาม MRP Controller) รายงานกลุ่มนี้เร็ว เพราะอ่านจากตารางสรุป S031 กับ S032 ที่ระบบเติมให้ทุกครั้งที่ของเคลื่อนไหว [@help-a20ec453] ถ้าอยากหาของที่เคลื่อนไหวช้า (slow-moving) ใช้ `MC46` และหาของที่ค้างไม่ถูกใช้ (dead stock) ใช้ `MC50` สองตัวนี้อ่านจากเอกสารโดยตรง [@help-7010c453]

ตัวเลขในรูปเป็นตัวอย่างแยกจากเส้นเวลาหลักของเล่ม สมมติว่าโรงงานใช้ระบบมาหลายเดือนแล้ว

```sapgui
caption: MC.9 ดูแนวโน้มรายเดือน ดับเบิลคลิกวัสดุเพื่อแตกเป็นงวด
tcode: MC.9
title: "Material Analysis: Stock: Drilldown"
menu: [Analysis, Edit, Goto, View, Extras, Settings, System, Help]
apptb: [Switch Drilldown, Choose Key Figures]
body:
  - rows:
      - [{l: Material, v: TG-LOCK-001, w: 18, ro: true, d: Cabinet lock set}]
  - table:
      sel: false
      cols: [{h: Month, w: 9}, {h: Valuated stock, w: 15, r: true}, {h: Val.stock value, w: 15, r: true}, {h: Total usage, w: 12, r: true}]
      rows:
        - ["10.2026", "310 PC", "37,200.00", "150 PC"]
        - ["11.2026", "460 PC", "55,200.00", "150 PC"]
        - ["12.2026", "320 PC", "38,400.00", {v: "140 PC", n: 1}]
status: {k: S, t: ""}
notes:
  - "ใช้เดือนละราว 150 PC สต็อก 320 PC จึงพอใช้อีกราวสองเดือน ตัวเลขนี้ใช้ทบทวน reorder point ได้ (บทที่ 8)"
```

::: s4 S/4HANA: ถาม IT ก่อนใช้ตัวเลขจาก MC.9
**รวม 1605:** รายงานกลุ่ม MC.9, MCBA, MCBC และ MCBG ถูกต้องเมื่อระบบยังอัปเดตตารางสรุปอยู่ บางบริษัทปิดไว้ใน customizing ให้ลองเทียบยอดใช้หนึ่งเดือนกับ MB51 ก่อน ถ้าไม่ตรงอย่าใช้

ถ้าใช้ S/4HANA รุ่นเต็ม ดูรายชื่อวัสดุบน Fiori ได้ที่แอป Product List [@help-ff42eac0]
:::

## SE16N: เมื่อไม่มีรายงานไหนตอบได้

`SE16N` เปิดดูตารางในฐานข้อมูลโดยตรง เหมาะกับคำถามแบบ "วัสดุทุกตัวใน plant 1000 ที่ MRP Type เป็น ND" ใส่ชื่อตารางแล้วกด Enter ระบบแสดงรายชื่อช่องให้ใส่เงื่อนไข จากนั้นกด Online เพื่อดูผล

หลายบริษัทไม่ให้สิทธิ์ `SE16N` ในระบบจริง เพราะผู้ใช้จะเห็นข้อมูลโดยไม่ผ่านการตรวจสิทธิ์ของแต่ละโปรแกรม คู่มือความปลอดภัยของ SAP Payroll ก็แนะนำให้ถอดสิทธิ์นี้ [@help-934fab2a] ถ้าเปิดไม่ได้ ให้ขอ IT ดึงให้ตามเงื่อนไขในตารางท้ายหัวข้อ

```sapgui
caption: SE16N ใส่ชื่อตาราง ใส่เงื่อนไข แล้วเลือกคอลัมน์ที่จะแสดง
tcode: SE16N
title: General Table Display
menu: [Table, Edit, Goto, Extras, System, Help]
apptb: [Online, Background, {t: Number of Entries, n: 3}]
body:
  - rows:
      - [{l: Table, v: MARC, w: 12, f4: true, d: Plant Data for Material, n: 1}]
      - [{l: Maximum no. of hits, v: "500", w: 8, n: 2}]
  - table:
      sel: false
      cols: [{h: Fld name, w: 22}, {h: O., w: 3}, {h: Fr.Value, w: 16}, {h: To value, w: 10}, {h: Output, w: 7}, {h: Technical name, w: 14}]
      rows:
        - [Material, "", "", "", {cb: true}, MATNR]
        - [Plant, "", "1000", "", {cb: true}, WERKS]
        - [MRP Type, "", ND, "", {cb: true}, DISMM]
        - [Maintenance status, "", {v: "*D*", n: 4}, "", {cb: true}, PSTAT]
status: {k: S, t: ""}
notes:
  - "ตารางหลัก: `MARA` ทั่วไป, `MARC` plant, `MARD` storage location, `MBEW` ราคา, `MVKE` ขาย, `MAKT` คำอธิบาย"
  - "ค่าตั้งต้นคือ 500 แถว ถ้าได้ผล 500 พอดี แปลว่าน่าจะยังมีอีก ให้เพิ่มเลขนี้แล้วเรียกใหม่"
  - "กดนับจำนวนแถวก่อนดึงจริง ถ้ามากเกินไปให้ใส่เงื่อนไขเพิ่ม"
  - "D คือรหัสของ MRP เงื่อนไขนี้เลือกเฉพาะวัสดุที่มี MRP view แล้ว"
```

| คำถาม | ตาราง | เงื่อนไข |
|---|---|---|
| วัสดุที่ฉันสร้างเดือนนี้ | `MARA` | `MARA-ERNAM` = MMUSER01 และ `MARA-ERSDA` เป็นช่วงวันที่ของเดือนนี้ |
| วัสดุที่ใส่ status กำลังเลิกใช้ | `MARC` | `MARC-MMSTA` = 03 (รหัสตัวอย่างในบทที่ 15) |
| วัสดุที่ยังไม่มี Accounting view | `MARC` | `MARC-PSTAT` ไม่เหมือน \*B\* |
| วัสดุที่มีสต็อกแต่มูลค่าเป็นศูนย์ | `MBEW` | `MBEW-SALK3` = 0 และ `MBEW-LBKUM` > 0 |
| วัสดุที่ใส่ deletion flag แล้วแต่ยังมีของ | `MARC` แล้วต่อด้วย `MARD` | หา `MARC-LVORM` = X แล้วนำเลขวัสดุไปดู `MARD-LABST` > 0 |
| วัสดุที่ไม่มีคำอธิบายภาษาอังกฤษ | `MAKT` | หา `MAKT-SPRAS` = EN แล้วเทียบกับรายชื่อวัสดุทั้งหมดว่าตัวไหนไม่มีแถว |

ถ้าต้องการเงื่อนไข "ไม่เท่ากับ" หรือ "ไม่เหมือน" ให้กดที่คอลัมน์ O. (Option) แล้วเลือกเครื่องหมาย ส่วนการต่อหลายตารางเข้าด้วยกันอยู่ในบทที่ 22

## ค้นวัสดุด้วย F4 ให้เจอ

กด F4 ที่ช่อง Material ระบบเปิดหน้าต่างค้นหา (search help ชื่อ MAT1) ซึ่งมีหลายวิธีค้นแยกเป็นแท็บ กดลูกศรมุมขวาเพื่อดูแท็บที่เหลือ ใส่คำค้นแล้วกด Enter จากนั้นดับเบิลคลิกวัสดุที่ต้องการ เลขจะไปอยู่ในช่องให้เอง

```sapgui
caption: F4 ที่ช่อง Material ค้นด้วยคำอธิบาย ใช้ * แทนข้อความที่ไม่รู้
dialog:
  title: Find Material Number (1)
  body:
    - rows:
        - [{t: "Material by Description  |  Material by Material Type  |  Material by Old Material Number", n: 1}]
        - [{l: Material Description, v: "*steel*1.2*", w: 30, hot: true, n: 2}]
        - [{l: Language Key, v: EN, w: 4, f4: true, n: 3}]
        - [{l: Material, v: "", w: 18}]
        - [{l: Maximum No. of Hits, v: "500", w: 6}]
  buttons: [{t: Continue, ok: true}, Multiple Selection, {t: Cancel, cancel: true}]
notes:
  - "ถ้ารู้ข้อมูลอื่น เช่น เลขเก่าจากระบบเดิม EAN หรือค่า classification ให้เปลี่ยนไปแท็บนั้น ชื่อแท็บขึ้นกับที่บริษัทตั้ง"
  - "`*` แทนตัวอักษรกี่ตัวก็ได้ `+` แทนหนึ่งตัว ถ้าไม่ใส่ `*` หน้าคำ จะเจอเฉพาะชื่อที่ขึ้นต้นด้วยคำนั้น"
  - "ถ้าหาไม่เจอทั้งที่มั่นใจว่ามี ให้ดูช่องภาษาก่อน คำอธิบายอาจมีแค่ภาษาไทย"
```

| สิ่งที่รู้อยู่แล้ว | ค้นทางไหน |
|---|---|
| คำบางคำในชื่อ | แท็บ Description ใส่ `*` หน้าและหลังคำ |
| ขนาด เนื้อวัสดุ หรือเกรด | แท็บ classification ถ้าบริษัทใส่ค่าไว้ (บทที่ 6) |
| เลขจากระบบเก่า | แท็บ Old material number (`MARA-BISMT`) |
| บาร์โค้ด | แท็บ EAN |
| เลขที่ลูกค้าใช้เรียก | `VD59` รายงาน customer-material info |
| เลขที่ผู้ขายใช้เรียก | `ME1L` เปิด info record ของผู้ขายรายนั้น แล้วหาในช่อง supplier material number |
| ผู้ขายที่เคยซื้อ หรือเลข PO เก่า | `ME2L` แสดง PO ของผู้ขายรายนั้น ถ้ามีเลข PO ให้เปิดด้วย `ME23N` แล้วดูเลขวัสดุในรายการ |

## เก็บเงื่อนไขไว้ใช้ซ้ำ และส่งออก

**Variant** คือชุดเงื่อนไขที่บันทึกไว้เรียกใช้ซ้ำ กรอกเงื่อนไขในจอแรกของรายงานแล้วกดไอคอน Save ตั้งชื่อ เช่น PLANT1000-RM ครั้งต่อไปกด Get Variant (Shift+F5) แล้วเลือกชื่อนั้น ถ้ามีช่องวันที่ ให้ตั้งเป็นวันที่ที่ระบบคำนวณเอง เช่น วันแรกของเดือน ในคอลัมน์ Selection Variable ไม่อย่างนั้นจะได้รายงานของเดือนเก่าโดยไม่รู้ตัว

**Layout** คือชุดคอลัมน์ของผลลัพธ์ กด Change Layout เพื่อเลือกคอลัมน์ เรียงลำดับ และรวมยอด แล้วกด Save Layout ชื่อที่ขึ้นต้นด้วย `/` ทุกคนใช้ได้ ชื่อที่ขึ้นต้นด้วยตัวอักษรเห็นเฉพาะคนสร้าง

**ส่งออก Excel** คลิกขวาที่ตารางแล้วเลือก Spreadsheet หรือใช้เมนู List > Export ถ้าจอนั้นไม่มีเมนูนี้ ให้พิมพ์ `%pc` ในช่องคำสั่ง ก่อนส่งไฟล์ต่อให้ตรวจสามอย่าง

- เลขวัสดุที่เป็นตัวเลขล้วน เลขศูนย์ข้างหน้าหายไปหรือไม่
- ค่าติดลบ SAP แสดงเครื่องหมายไว้ข้างหลัง เช่น 1,200- Excel อาจอ่านเป็นข้อความ ทำให้รวมยอดผิด
- จำนวนแถวตรงกับที่จอบอกหรือไม่

ถ้ารายงานใช้เวลาเกินไม่กี่นาที ให้รันเบื้องหลังด้วยเมนู Program > Execute in Background แล้วไปเปิดผลใน `SP02`

::: check ก่อนส่งตัวเลขให้ผู้บริหาร
- เขียนกำกับว่าตัวเลขมาจาก T-code ไหน plant ไหน และดึงเมื่อไร
- บอกว่ารวม special stock ของ blocked และของรอตรวจ (QI) หรือไม่
- เทียบมูลค่ากับ `MB5L` แล้ว
- จดชื่อ variant กับ layout ไว้ คราวหน้าจะได้ดึงด้วยเงื่อนไขเดียวกัน
:::
