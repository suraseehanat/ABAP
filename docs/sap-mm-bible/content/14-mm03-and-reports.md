# MM03 และรายงานที่ใช้ตอบคำถาม

คำถามเรื่องวัสดุเกือบทั้งหมดตอบได้จากจอที่เปิดดูอย่างเดียว ไม่ต้องแก้ ไม่ต้องขอ IT ดึงข้อมูล บทนี้เริ่มจาก MM03 สำหรับดูวัสดุทีละตัว แล้วไปที่รายงานสำหรับดูหลายตัว เรียงตามคำถามที่ถูกถามจริงในออฟฟิศ ปริมาณ มูลค่า และเลขเอกสารในรูปเป็นตัวอย่างของบริษัทสมมติในเล่มนี้ ถ้าไม่ได้บอกวันไว้ คือยอดเช้าวันที่ 18 ธันวาคม 2026 หลังบันทึก invoice เหล็กแล้ว และก่อนเริ่มผลิตโครง

## MM03 ดูวัสดุทีละตัว

`MM03` หน้าตาเหมือน MM02 แต่ทุกช่องเป็นสีเทา เปิดค้างไว้ได้ ไม่ lock ใคร ผู้ใช้ทุกแผนกควรมีสิทธิ์นี้แม้ไม่มีสิทธิ์แก้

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
  - "ถ้าไม่รู้เลข กด F4 ค้นด้วยคำอธิบาย (หัวข้อ F4 ข้างล่าง)"
  - "ครั้งแรกให้เลือกทุก view ที่สนใจแล้วกด Default setting ครั้งต่อไปไม่ต้องติ๊กใหม่ รายการนี้โชว์เฉพาะ view ที่มีข้อมูล จึงบอกได้ทันทีว่ายังขาด view ไหน"
  - "เปลี่ยน plant โดยไม่ต้องออกจากจอ กดปุ่มนี้ในจอข้อมูลได้เลย"
```

อยู่ในจอข้อมูลแล้วอยากดู plant 1100 ให้กด **Organizational Levels** เปลี่ยนเลขแล้ว Enter แท็บเดิมจะโหลดค่าของ plant ใหม่ ถ้ากด Enter แล้วขึ้น `M3 351` แปลว่า plant นั้นยังไม่มีข้อมูล

ปุ่ม **Additional Data** เปิดข้อมูลที่ไม่ผูกกับแท็บ: คำอธิบายทุกภาษา หน่วยสำรองพร้อมอัตราแปลง EAN ข้อความ และ **Consumption** ซึ่งแสดงยอดใช้ย้อนหลังรายงวดของ plant นั้น สลับระหว่าง total กับ unplanned ได้ [@help-0215c453]

อยากรู้ว่าเมื่อวันที่ 1 พฤศจิกายนค่าเป็นอะไร ให้ใช้ `MM19` หรือเมนู Material > Display > Display at key date [@help-2f15c453] ระบบอ่านจาก change document จึงย้อนดูไม่ได้ทุกช่อง เช่น classification, long text และ consumption [@help-2c15c453]

### อ่านวัสดุหนึ่งตัวในสองนาที

| ลำดับ | แท็บ | มองช่องไหน | รู้อะไร |
|---|---|---|---|
| 1 | หัวจอ | Material Type ในวงเล็บ | คุมสต็อกและมูลค่าหรือไม่ |
| 2 | Basic Data 1 | Base Unit, X-plant matl status | นับเป็นอะไร ยังใช้อยู่ไหม |
| 3 | Purchasing | Order Unit, Purchasing Group | ซื้อเป็นหน่วยอะไร ใครดูแล |
| 4 | MRP 1 | MRP Type, MRP Controller, Lot Size | วางแผนอัตโนมัติไหม ใครวางแผน |
| 5 | MRP 2 | Procurement Type, Planned Deliv. Time | ซื้อหรือผลิต ใช้เวลากี่วัน |
| 6 | Accounting 1 | Valuation Class, Price Control, ราคา, Total Stock, Total Value | มูลค่าเท่าไร ลงบัญชีไหน |
| 7 | Plant Stock | Unrestricted, Quality Inspection, Blocked | มีของเท่าไรใน plant นี้ |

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
  - "`MBEW-BKLAS` ใช้หาบัญชีสต็อก (บทที่ 18)"
  - "ราคาที่แสดงถูกปัด ราคาจริงคือ Total Value หาร Total Stock"
  - "ราคาต่อกี่หน่วย ถ้าเป็น 1000 ราคา 46,333 คือราคาต่อ 1,000 KG"
  - "`MBEW-SALK3` รวมทุก Storage Location ใน plant รวมของใน QI และ blocked"
```

## คำถามไหนใช้ T-code ไหน

| คำถาม | T-code | ดูที่ |
|---|---|---|
| ใครสร้าง สร้างเมื่อไร | `SE16N` ตาราง `MARA` | `MARA-ERNAM`, `MARA-ERSDA` ถ้ารู้ชื่อคนแล้ว ใช้ `MM60` เลือกตามผู้สร้าง |
| ใครแก้อะไรล่าสุด | `MM04` | บทที่ 13 |
| มีใน plant ไหนบ้าง | `SE16N` ตาราง `MARC` | หนึ่งแถวคือหนึ่ง plant ส่วน `MMBE` บอกเฉพาะเรื่องสต็อก |
| วัสดุประเภทนี้มีกี่ตัว | `MM60` | จำนวนบรรทัด |
| วัสดุตัวไหนยังขาด Accounting view | `MM50` | Maintenance status B |
| ตอนนี้มีของเท่าไร อยู่ที่ไหน | `MMBE` | ทีละวัสดุ |
| ทั้งคลังมีอะไร มูลค่าเท่าไร | `MB52` | หลายวัสดุ |
| ณ วันที่ 30 พฤศจิกายน มีเท่าไร | `MB5B` | ย้อนหลังได้ |
| ของหายไปไหน ใครเบิก | `MB51` | movement type และ user |
| ของกำลังเดินทางระหว่าง plant | `MB5T` | stock in transit |
| ของที่ส่งไปให้ผู้รับจ้างผลิต | `MBLB` | ต่อ vendor |
| จะขาดเมื่อไร มี PO มาไหม | `MD04` | บรรทัดที่ติดลบ |
| ใช้ในสินค้าตัวไหน | `CS15` | BOM ที่อ้าง |
| ซื้อจากใคร ราคาเท่าไร | `ME1M` | info record |
| เคยซื้อราคาเท่าไร | `ME1P` หรือ `ME2M` | ประวัติ PO |
| ใช้เดือนละเท่าไร | `MM03` Additional Data > Consumption, `MC.9` | รายงวด |
| ของไม่ขยับ ของตาย | `MC46`, `MC50` | อายุการเคลื่อนไหว |
| มูลค่าสต็อกตรงกับบัญชีไหม | `MB5L` | ผลต่างต่อบัญชี |
| ใครจองของไว้ | `MB25` | reservation ที่เปิดอยู่ |
| ต้นทุนมาจากอะไร | `CK13N` | cost estimate |

```flow
caption: เลือกรายงานจากเวลา ถามอดีต ถามตอนนี้ หรือถามอนาคต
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

`MB5B` ไม่มีตารางยอดรายวันให้อ่าน มันเริ่มจากยอดปัจจุบันแล้วหักรายการย้อนกลับไปถึงวันที่ถาม จึงช้ากว่า `MB52` มาก ใส่วัสดุกับ plant ทุกครั้ง รายงานสต็อกกลุ่มนี้ คือ `MB52`, `MB5B`, `MB5T`, `MBLB` และ `CO09` ยังอยู่ในคู่มือ S/4HANA ครบ [@help-5307b753]

## MMBE: ของตัวนี้อยู่ที่ไหนบ้าง

`MMBE` แสดงวัสดุหนึ่งตัวในทุกระดับองค์กร ต่างจากแท็บ Plant Stock ใน MM03 ที่เห็นทีละ plant [@help-7b24ba53] เลือก Display Version และระดับที่จะกางได้ที่จอแรก

```sapgui
caption: MMBE กางเป็นชั้น บริษัท plant storage location ดับเบิลคลิกที่แถวเพื่อดูทุก stock type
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
  - "เปลี่ยนเป็น TO แล้วกด New Selection ระบบแปลงหน่วยให้ หน่วยที่ใช้ได้ดูที่เมนู Extras > Allowed Units of Measure"
  - "ของที่เบิกได้จริงคือช่องนี้ช่องเดียว"
  - "production order 1000788 จองไว้แล้ว ยังไม่ถูกหักจาก unrestricted ของว่างจริงจึงเหลือ 300 KG"
```

การเปลี่ยนหน่วยและดูรายละเอียดเป็นไปตามเอกสาร SAP [@help-7b24ba53] คนมักอ่านแค่ Unrestricted แล้วไปรับปากลูกค้า ให้ดู Reserved ด้วยทุกครั้ง หรือไปดู `CO09` ที่คำนวณให้

## MB52: ทั้งคลังมีอะไรบ้าง

`MB52` ให้หลายวัสดุพร้อมมูลค่า ใช้ตอนปิดเดือน ตอนนับสต็อก และตอนถามว่าคลังนี้มีเงินจมอยู่เท่าไร

```sapgui
caption: จอเลือกของ MB52 สามช่องด้านล่างเปลี่ยนผลลัพธ์มากที่สุด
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
  - "ไม่ติ๊กจะไม่เห็นของ consignment, sales order stock และของที่อยู่กับผู้รับจ้าง"
  - "ติ๊กตอนปิดเดือน ผลลัพธ์ที่ดีคือไม่มีบรรทัดเลย"
  - "ติ๊กไว้เสมอ ยกเว้นตอนต้องการรู้ว่าวัสดุมีแถว MARD แล้วหรือยัง"
  - "เรียกชุดเงื่อนไขที่บันทึกไว้"
```

```sapgui
caption: ผลของ MB52 หนึ่งแถวต่อวัสดุต่อ Storage Location
title: Display Warehouse Stocks of Material
menu: [List, Edit, Goto, Views, Settings, System, Help]
apptb: [Details, Sort, Set Filter, Total, Export]
body:
  - table:
      sel: false
      cols: [{h: Material, w: 15}, {h: Plnt, w: 5}, {h: SLoc, w: 5}, {h: Unrestricted, w: 11, r: true}, {h: BUn, w: 4}, {h: Value Unrestricted, w: 13, r: true}, {h: In Quality Insp., w: 11, r: true}, {h: Blocked, w: 8, r: true}]
      rows:
        - [RM-STEEL-001, "1000", RM01, "1,500", KG, {v: "69,500.00", n: 1}, "0", "0"]
        - [SF-FRAME-001, "1000", SF01, "40", PC, "28,000.00", "0", "0"]
        - [TG-LOCK-001, "1000", RM01, {v: "320", n: 2}, PC, "38,400.00", "0", "0"]
        - [PK-CARTON-001, "1000", RM01, "400", PC, "12,000.00", "0", "0"]
        - [FG-CABINET-001, "1000", FG01, "25", PC, "25,000.00", "0", "0"]
        - [SP-BEARING-001, "1000", SP01, "10", PC, "8,500.00", "0", {v: "2", n: 3}]
status: {k: S, t: ""}
notes:
  - "มูลค่าคิดจากราคาปัจจุบันของ plant ไม่ใช่ราคาตอนรับ"
  - "ใบสั่งผลิตตู้ 1000789 จะเบิก 100 เหลือ 220 PC ใกล้จุดสั่งซื้อ 200 แล้ว ไปดู `MD04` ต่อ"
  - "ของ blocked มีมูลค่าเต็ม ถ้าของเสียจริงต้องตัดทิ้ง ไม่ใช่จอดไว้"
```

ถ้าคลิกแถวแล้วใช้ปุ่ม Call Up Report จะกระโดดไป MB51, stock in transit, reservation, MD04 หรือเอกสารจัดซื้อ โดยพาวัสดุกับ plant ไปให้ [@help-4d70f69e] เร็วกว่าเปิด T-code ใหม่แล้วพิมพ์ซ้ำ

::: warn มูลค่าใน MB52 ไม่ใช่หลักฐานปิดบัญชี
MB52 คูณปริมาณกับราคาต่อ Storage Location ผลรวมอาจต่างจากบัญชีเล็กน้อยเพราะการปัดเศษ เวลาเทียบกับบัญชีแยกประเภทให้ใช้ `MB5L`
:::

## MB51: เกิดอะไรขึ้นกับของ

`MB51` คือสมุดบันทึกการเคลื่อนไหวทั้งหมด หนึ่งแถวต่อหนึ่งรายการใน material document ใช้ตอบว่าใครรับ ใครเบิก เข้า cost center ไหน และยกเลิกหรือยัง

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
        - [RM01, {v: "101", n: 1}, "", {v: "5000005678", n: 2}, "1", "15.12.2026", "500", KG, MMUSER01]
        - [RM01, "561", "", "4900000102", "1", "25.11.2026", "1,000", KG, MMUSER01]
status: {k: S, t: ""}
notes:
  - "movement type บอกชนิดงาน 101 รับ, 201 เบิกเข้า cost center, 261 เบิกเข้า order, 601 ส่งลูกค้า (ภาคผนวก C)"
  - "ดับเบิลคลิกเพื่อเปิดเอกสาร แล้วกดปุ่ม FI Documents ดูรายการบัญชี"
```

เคล็ดที่ใช้บ่อย: ใส่ Posting Date ทุกครั้งเพราะตารางนี้ใหญ่, กรอง movement type เป็น 201 กับ 202 พร้อมกันจะเห็นทั้งเบิกและยกเลิก, เปลี่ยนเป็นมุมมอง Detailed List แล้วเลือก layout เองเพื่อเพิ่มคอลัมน์ Cost Center, Order และ PO

::: s4 ข้อมูลอยู่ที่ไหน
ECC เก็บใน `MKPF` กับ `MSEG` ส่วน S/4HANA เก็บในตารางเดียวคือ `MATDOC` MB51 ใช้ได้เหมือนเดิมทั้งสองระบบ คนที่เขียนรายงานเองควรอ่านผ่าน CDS view (บทที่ 22)
:::

## MB5B: ณ วันนั้นมีเท่าไร

ผู้ตรวจสอบบัญชีชอบถามคำถามนี้ ใส่วัสดุ plant ช่วงวันที่ แล้วเลือกชนิดสต็อก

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
  - "GR 500 KG จาก PO 4500001234"
  - "24,000 ตอนรับ บวก 500 ที่ปรับจากใบแจ้งหนี้ราคา 49.00 (บทที่ 18)"
```

| เลือก | ได้อะไร | ใช้เมื่อ |
|---|---|---|
| Storage Loc./Batch Stock | ปริมาณอย่างเดียว แยก SLoc | คลังถามยอดนับ |
| Valuated Stock | ปริมาณกับมูลค่า ระดับ plant | บัญชีถาม |
| Special Stock | consignment, project, sales order | ถามของชนิดพิเศษ |

ยอดสองแบบไม่เท่ากันได้ เช่น ของที่กำลังโอนข้าม plant อยู่ในมูลค่าแล้วแต่ไม่อยู่ใน Storage Location ใด

## MD04: จะขาดเมื่อไร

`MD04` รวมสต็อกกับเอกสารทุกใบที่จะเพิ่มหรือลดของ เรียงตามวันที่ แล้วคำนวณยอดคงเหลือไล่ลงมา ทุกครั้งที่เปิดระบบคำนวณใหม่จากข้อมูลตอนนั้น ต่างจาก `MD05` ที่เป็นภาพนิ่งของรอบ MRP ล่าสุด [@help-0819ba53] ใน S/4HANA ถ้ารันด้วย MRP Live (`MD01N`) ระบบไม่สร้าง MRP list ให้ `MD05` อ่าน จึงต้องดูที่ `MD04` [@help-1d4ee551]

```sapgui
caption: MD04 อ่านคอลัมน์ขวาสุดจากบนลงล่าง บรรทัดแรกที่ติดลบคือวันที่ของขาด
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
        - ["11.01.2027", DepReq, SF-FRAME-001, "", "600-", "200"]
        - ["18.01.2027", DepReq, SF-FRAME-001, "", "600-", {v: "400-", n: 4}]
status: {k: S, t: ""}
notes:
  - "production order 1000788 จะเบิก 1,200 KG สำหรับโครง 100 ชิ้น ดับเบิลคลิกเปิดเอกสารได้"
  - "exception message บอกให้ทำอะไรกับเอกสารใบนั้น 15 คือเลื่อนออกได้ เพราะใช้จริงวันที่ 11 ของมาถึงวันที่ 8"
  - "800 เป็นจริงเมื่อของตาม PO ใบถัดไปมาตรงวัน"
  - "ขาด 400 KG ถ้า MRP วิ่งแล้วยังไม่มี proposal มาปิด ให้ไล่ตามผังในบทที่ 26"
```

exception กลุ่มเลื่อนเข้า เลื่อนออก และยกเลิก ขึ้นเฉพาะกับเอกสารที่ fix แล้ว เช่น PO ใบสั่งผลิต หรือ PR ที่คนล็อกไว้ เพราะ MRP แก้เอกสารพวกนี้เองไม่ได้ [@help-0a98b653] เลขที่เจอบ่อยคือ 10 เลื่อนเข้า และ 15 เลื่อนออก [@help-3138697863]

ดูหลายวัสดุพร้อมกันตาม MRP Controller ใช้ `MD07` ส่วนความหมายของ MRP element กับ exception ทุกตัวอยู่ในบทที่ 19

## CS15: ใช้ในสินค้าตัวไหน

ก่อนเปลี่ยน เลิกใช้ หรือขึ้นราคาวัตถุดิบ ต้องรู้ก่อนว่าใครใช้

```sapgui
caption: CS15 แบบหลายชั้น เหล็กไปอยู่ในเฟรม แล้วเฟรมไปอยู่ในตู้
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
  - "ไม่ติ๊กจะเห็นแค่ชั้นเดียว คือเฟรม แล้วคนมักสรุปผิดว่าไม่กระทบตู้"
```

CS15 ดูเฉพาะ BOM ถ้าวัสดุเบิกตรงเข้า cost center หรือขายตรง จะไม่ขึ้นที่นี่ ให้ดู MB51 ประกอบ

## ME1M: ซื้อจากใคร ราคาเท่าไร

SAP จัดรายงานตระกูลนี้ไว้ตอบสองคำถามคือ ใครขายวัสดุนี้ (`ME1M`) และผู้ขายรายนี้ขายอะไร (`ME1L`) ประวัติราคาจาก PO ใช้ `ME1P` [@help-2307b753]

```sapgui
caption: ME1M ราคาต่อ TO ต้องหาร 1,000 ก่อนเทียบกับราคาในวัสดุ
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
  - "คลิกเปิด `ME13` ดูเงื่อนไขและ PO ล่าสุด"
  - "48,000 ต่อตัน เท่ากับ 48.00 ต่อ KG"
  - "lead time ใน info record ใช้ใน PO ส่วน MRP ใช้ `MARC-PLIFZ` สองค่านี้ควรตรงกัน"
```

## MM04: ใครเปลี่ยนค่าที่ทำให้พัง

ถ้าเมื่อวานยังดี วันนี้ผิด ให้เปิด `MM04` ก่อนเดา ตัวอย่างนี้คือคลังถามว่าทำไมลูกปืนหมดแล้ว MRP ไม่เสนอซื้อ

```sapgui
caption: MM04 รายละเอียดการแก้ของ SP-BEARING-001 คำตอบอยู่ในบรรทัดเดียว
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
  - "มีคนปิดการวางแผนไว้ ถามเหตุผลก่อนแก้กลับ อาจเป็นเพราะกำลังเลิกใช้"
```

วิธีอ่านรายการ ตาราง `CDHDR` กับ `CDPOS` และการค้นทีละหลายวัสดุ อยู่ในบทที่ 13

## MM60: รายชื่อวัสดุ

`MM60` คือทะเบียนวัสดุ เลือกตามวัสดุ plant ชนิด กลุ่ม และผู้สร้าง ช่อง **Valuated Materials Only** ติ๊กมาให้ตั้งแต่ต้น ผลคือเห็นเฉพาะตัวที่มีทั้ง plant data และ accounting data [@help-7414c453] ถ้านับแล้วได้น้อยกว่าที่คิด เอาเครื่องหมายนี้ออกก่อน

```sapgui
caption: MM60 ใช้กวาดดูค่าผิดปกติ เช่น วัสดุเดียวกลุ่มที่ Price Control ไม่เหมือนเพื่อน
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
status: {k: S, t: "", n: 1}
notes:
  - "NV-GLOVE-001 กับ NS-PEN-001 ไม่อยู่ในรายการ เพราะไม่มี Accounting view ต้องเอา Valuated Materials Only ออก"
```

## MM50: วัสดุไหนยังขาดข้อมูล

ใช้ทุกสัปดาห์โดยเจ้าของ view ใส่ Maintenance status ของแผนกตัวเอง ระบบแสดงวัสดุที่แผนกนั้นยังไม่ได้กรอก เลือกแล้วกด Maintain materials เข้าไปกรอกต่อได้ทันที [@help-e914c453]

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
  - "B = Accounting, E = Purchasing, D = MRP รหัสครบอยู่ในบทที่ 5"
  - "ไล่ทีละ type จะแบ่งงานง่ายกว่า และตรวจค่ากับเพื่อนในกลุ่มเดียวกันได้"
```

## ตระกูล MC.x และรายงานของตาย

`MC.9` (วัสดุ), `MCBA` (plant), `MCBC` (Storage Location), `MCBG` (MRP Controller) อ่านจากตารางสรุป S031 กับ S032 ที่ระบบเติมให้ทุกครั้งที่มี goods movement [@help-a20ec453] จึงเร็วและดูแนวโน้มหลายเดือนได้ ส่วน `MC46` slow-moving และ `MC50` dead stock อ่านจากเอกสารโดยตรง ไม่พึ่งตารางสรุป [@help-7010c453]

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
  - "ใช้เดือนละราว 150 ตัว ของ 320 พออีกราวสองเดือน ใช้ตัวเลขนี้ทบทวน reorder point ในบทที่ 8"
```

::: s4 ถาม IT ก่อนเชื่อ MC.x
รายงานกลุ่มนี้ถูกต้องเมื่อระบบยังอัปเดตตารางสรุปอยู่ ซึ่งปิดได้ใน customizing ให้ลองเทียบยอดใช้หนึ่งเดือนกับ MB51 ก่อน ถ้าไม่ตรงอย่าใช้ ทางฝั่ง Fiori มีแอป Product List สำหรับรายชื่อวัสดุ [@help-ff42eac0]
:::

## SE16N: เมื่อไม่มีรายงานตอบได้

`SE16N` เปิดดูตารางตรง ๆ เหมาะกับคำถามแบบ "ทุกวัสดุใน plant 1000 ที่ MRP Type เป็น ND" หลายบริษัทไม่ให้สิทธิ์ใน production เพราะดูข้อมูลได้โดยไม่ผ่านการตรวจสิทธิ์ของแอปพลิเคชัน คู่มือความปลอดภัยของ SAP ฝั่ง Payroll ถึงกับแนะนำให้ถอดสิทธิ์นี้ในระบบจริง [@help-934fab2a]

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
        - [Maintenance status, "", "*D*", "", {cb: true}, PSTAT]
status: {k: S, t: ""}
notes:
  - "ตารางหลัก: `MARA` ทั่วไป, `MARC` plant, `MARD` storage location, `MBEW` ราคา, `MVKE` ขาย, `MAKT` คำอธิบาย"
  - "ค่าตั้งต้น 500 ถ้าผลลัพธ์ได้ 500 พอดี แปลว่ายังมีอีก"
  - "กดนับก่อนดึงจริง กันดึงล้านแถว"
```

| คำถาม | ตาราง | เงื่อนไข |
|---|---|---|
| วัสดุที่ฉันสร้างเดือนนี้ | `MARA` | `MARA-ERNAM` = MMUSER01, `MARA-ERSDA` ช่วงวันที่ |
| วัสดุที่ใส่ status กำลังเลิกใช้ | `MARC` | `MARC-MMSTA` = 03 |
| ไม่มี Accounting view | `MARC` | `MARC-PSTAT` ไม่เหมือน \*B\* |
| ราคาเป็นศูนย์แต่มีสต็อก | `MBEW` | `MBEW-SALK3` = 0, `MBEW-LBKUM` > 0 |
| ใส่ deletion flag แล้วแต่ยังมีของ | `MARC` แล้วไป `MARD` | `MARC-LVORM` = X |
| ไม่มีคำอธิบายภาษาอังกฤษ | `MAKT` | เทียบจำนวนแถวระหว่างภาษา |

เงื่อนไขแบบ "ไม่เท่ากับ" หรือ "ไม่เหมือน" กดที่คอลัมน์ O. (Option) เพื่อเลือกเครื่องหมาย การต่อหลายตารางเข้าด้วยกันอยู่ในบทที่ 22

## ค้นวัสดุด้วย F4 ให้เจอ

ช่อง Material ทุกจอใช้ search help ชุดเดียวกัน (MAT1) ซึ่งมีหลายวิธีค้นซ้อนกันเป็นแท็บ กดลูกศรมุมขวาเพื่อดูแท็บที่เหลือ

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
  - "เปลี่ยนแท็บเมื่อรู้ข้อมูลอื่น เช่น เลขเก่าจากระบบเดิม EAN หรือค่า classification ชื่อแท็บขึ้นกับที่บริษัทตั้ง"
  - "`*` แทนกี่ตัวก็ได้ `+` แทนหนึ่งตัว ใส่ `*` หน้าคำด้วย ไม่อย่างนั้นหาเฉพาะที่ขึ้นต้น"
  - "ไม่เจอทั้งที่มั่นใจว่ามี ให้ดูช่องภาษาก่อน คำอธิบายอาจมีแค่ภาษาไทย"
```

| รู้อะไรอยู่ | ค้นทางไหน |
|---|---|
| คำในชื่อ | Description ใส่ `*` หน้าและหลัง |
| ขนาด วัสดุ เกรด | classification ถ้าบริษัทใส่ค่าไว้ (บทที่ 6) |
| เลขจากระบบเก่า | Old material number `MARA-BISMT` |
| บาร์โค้ด | EAN |
| เลขของลูกค้า | `VD59` customer-material info |
| เลขของผู้ขาย | `ME1M` หรือช่อง supplier material number ใน info record |
| ใบ PO ที่เคยซื้อ | `ME2M`, `ME2L` |

## เก็บเงื่อนไขไว้ใช้ซ้ำ และส่งออก

**Variant** กรอกเงื่อนไขในจอเลือกแล้วกดไอคอน Save ตั้งชื่อเช่น PLANT1000-RM ครั้งต่อไปกด Get Variant (Shift+F5) วันที่ให้ตั้งเป็นค่าที่คำนวณเอง เช่น วันแรกของเดือน ในคอลัมน์ Selection Variable ไม่อย่างนั้นจะได้รายงานเดือนเก่าโดยไม่รู้ตัว

**Layout** คือชุดคอลัมน์ของผลลัพธ์ กด Change Layout เลือกคอลัมน์ เรียง รวมยอด แล้ว Save Layout ชื่อที่ขึ้นต้นด้วย `/` เห็นทุกคน ชื่อที่ขึ้นต้นด้วยตัวอักษรเห็นคนเดียว

**ส่งออก Excel** คลิกขวาที่ตารางแล้วเลือก Spreadsheet หรือเมนู List > Export จอที่ไม่มีเมนูนี้ให้พิมพ์ `%pc` ในช่องคำสั่ง ก่อนส่งไฟล์ต่อให้ตรวจสามอย่าง

- เลขวัสดุที่เป็นตัวเลขล้วน ศูนย์ข้างหน้าหายหรือไม่
- ค่าติดลบ SAP พิมพ์เครื่องหมายไว้ข้างหลัง เช่น 1,200- Excel อาจอ่านเป็นข้อความแล้วรวมยอดผิด
- จำนวนแถวตรงกับที่จอบอก

รายงานที่ช้าเกินไม่กี่นาทีให้รันเบื้องหลัง เลือกเมนู Program > Execute in Background แล้วไปเปิดผลใน `SP02`

::: check ก่อนส่งตัวเลขให้ผู้บริหาร
- เขียนกำกับว่าใช้ T-code ไหน plant ไหน ดึงเมื่อไร
- บอกว่ารวม special stock, blocked และ QI หรือไม่
- มูลค่าเทียบกับ `MB5L` แล้ว
- เก็บชื่อ variant กับ layout ไว้ เพื่อดึงซ้ำได้ตัวเลขแบบเดียวกัน
:::
