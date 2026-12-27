# Inventory Management: ของเข้า ของออก ของคงเหลือ

ทุกครั้งที่ของขยับ ระบบสร้างเอกสารหนึ่งใบเรียกว่า material document ยอดสต็อกเปลี่ยนได้ด้วยเอกสารเท่านั้น และเอกสารที่ลงแล้วแก้จำนวนหรือวัสดุไม่ได้ ถ้าผิดต้องกลับรายการแล้วลงใหม่ [@help-1363bd53; @help-4963bd53] ก่อนลงทุกใบ คนคลังจึงต้องตอบให้ได้สามข้อ คือใช้ movement type อะไร ของย้ายจากช่องไหนไปช่องไหน และมีผลกับบัญชีหรือไม่

เลขบัญชี ราคา cost center และเลขเอกสารในบทนี้เป็นตัวอย่างของบริษัทไทยแคบิเนต ส่วนความหมายเต็มของ movement type ทุกตัวอยู่ในภาคผนวก C

ยอดสต็อกทุกตัวในบทนี้แยกจากเส้นเวลาหลักของเล่ม โครง ตู้ และกุญแจในรูปเป็นยอดสมมติ ส่วนเหล็กสมมติว่าเดือนธันวาคมมีแค่สองรายการ คือรับ 500 KG ตาม PO และเบิก 120 KG เข้าใบสั่งผลิตตัวอย่าง 1000780 เพื่อทำโครง 10 ตัว โดยยังไม่ได้ลง invoice ราคาเฉลี่ยจึงเป็น 46.00 ทั้งบท

## Stock type: ของอยู่ในคลังแต่ใช้ได้ไม่เท่ากัน

วัสดุเดียวกันใน storage location เดียวกันถูกแยกยอดเป็นหลายช่องตามว่าใช้ได้หรือยัง ช่องเหล่านี้เรียกว่า stock type การเบิกไปใช้ทำได้จาก unrestricted (ใช้ได้ทันที) เท่านั้น ของใน quality inspection (รอผลตรวจ) กับ blocked (ห้ามใช้) เอาออกได้เฉพาะเพื่อสุ่มตรวจหรือตัดทิ้ง [@help-d164bd53]

```flow
caption: เลขบนเส้นคือ movement type ที่ย้ายของจากช่องหนึ่งไปอีกช่องหนึ่ง
gapX: 78
nodes:
  - {id: po, at: [0, 1], t: "ของจากผู้ขาย", s: "อ้าง PO", k: start}
  - {id: grb, at: [0, 2], t: "GR blocked stock", s: "103 เข้า 105 ออก ยังไม่ใช่ของเรา", k: ext}
  - {id: qi, at: [1, 0], t: "Quality inspection", s: "MARD-INSME", k: warn}
  - {id: ur, at: [1, 1], t: "Unrestricted", s: "MARD-LABST", k: sap}
  - {id: bl, at: [1, 2], t: "Blocked", s: "MARD-SPEME", k: warn}
  - {id: out, at: [2, 1], t: "ใช้หรือขาย", s: "201 261 601", k: doc}
  - {id: tr, at: [2, 0], t: "Stock in transfer", s: "อยู่ในยอดปลายทาง", k: dec}
  - {id: ur2, at: [3, 0], t: "Unrestricted", s: "plant ปลายทาง", k: sap}
  - {id: sc, at: [2, 2], t: "ตัดทิ้ง", s: "ลงบัญชีสูญเสีย", k: doc}
edges:
  - [po, ur, "101"]
  - [po, grb, "103", {o: b, i: t}]
  - [qi, ur, "321", {o: b, i: t}]
  - [bl, ur, "343", {o: t, i: b}]
  - [ur, out, ""]
  - [ur, tr, "303", {o: r, i: l}]
  - [tr, ur2, "305"]
  - [bl, sc, "555"]
```

| Stock type | เก็บที่ | มีมูลค่าไหม | เบิกใช้ได้ไหม | ของเข้าช่องนี้ด้วย |
|---|---|---|---|---|
| Unrestricted | `MARD-LABST` | มี | ได้ | 101, 321, 343 |
| Quality inspection | `MARD-INSME` | มี | ไม่ได้ | 101 ที่ stock type เป็น quality, 322 |
| Blocked | `MARD-SPEME` | มี | ไม่ได้ | 101 ที่ stock type เป็น blocked, 344, 350 |
| Restricted-use | `MARD-EINME` | มี | จำกัดตามสถานะของ batch | batch ที่ status เป็น restricted (บทที่ 21) |
| Returns | `MARD-RETME` | ไม่มี | ไม่ได้ | ลูกค้าคืนของผ่าน SD (บทที่ 20) |
| Stock in transfer ใน plant เดียวกัน | `MARD-UMLME` | มี | ไม่ได้ | 313 |
| Stock in transfer ข้าม plant | `MARC-UMLMC` | มี นับเป็นของ plant ปลายทาง | ไม่ได้ | 303 |
| Stock in transit | `MARC-TRAME` | มี นับเป็นของ plant ปลายทาง | ไม่ได้ | 641 หรือ 351 จาก stock transport order |
| GR blocked stock | ประวัติ PO `EKBE-WESBS` | ไม่มี | ไม่ได้ | 103 |

ความหมายของแต่ละช่อง และข้อที่ว่า returns กับ GR blocked stock ไม่มีมูลค่า เป็นไปตามเอกสาร SAP [@help-fc62bd53; @help-d663bd53] ถ้าวัสดุคุม batch ระบบเก็บยอดแยกราย batch ที่ `MCHB` ด้วย โดย unrestricted, quality inspection และ blocked อยู่ที่ `MCHB-CLABS`, `MCHB-CINSM` และ `MCHB-CSPEM`

สองคำที่คนใช้สลับกันคือ stock in transfer กับ stock in transit **In transfer** มาจากการโอนสองขั้นที่คลังคีย์เองใน `MIGO` ส่วน **in transit** มาจาก stock transport order ซึ่งเป็น PO ที่ plant หนึ่งขอของจากอีก plant [@help-fc62bd53] ต้นทางจ่ายออกด้วย 351 เมื่อไม่มี delivery [@help-0601b953] หรือ 641 เมื่อส่งผ่าน delivery [@help-0962bd53] ของทั้งสองแบบไม่อยู่ในใบตรวจนับเพราะยังอยู่บนรถ ถ้ายอดค้างข้ามเดือน ให้ตามหาของแล้วให้ปลายทางลงรับ

::: note GR blocked stock กับ blocked stock คนละเรื่อง
**Blocked stock** เป็นของเราแล้วและมีมูลค่าแล้ว แต่ห้ามใช้ ส่วน **GR blocked stock** เป็นของที่วางอยู่ที่ท่ารับแต่เรายังไม่ยอมรับ เช่น ใบรับรองจากผู้ขายยังไม่มา ระบบจดไว้ในประวัติ PO เท่านั้น ไม่เข้ายอดสต็อกและยังไม่ลงบัญชี [@help-d663bd53] เมื่อเอกสารครบจึงใช้ 105 รับเข้าจริง
:::

## MIGO จอเดียวสำหรับทุกการเคลื่อนไหว

`MIGO` แบ่งจอเป็นสามส่วน บรรทัดบนสุดเลือกว่าจะทำอะไรและอ้างเอกสารอะไร ส่วนกลางเป็นหัวเอกสารกับตารางรายการ ส่วนล่างเป็นรายละเอียดของรายการที่เลือก เปิดจอแล้วให้ดูบรรทัดบนสุดก่อน เพราะระบบจำค่าที่ใช้ครั้งก่อนไว้ ถ้าไม่ตรงกับงานให้เปลี่ยนก่อนพิมพ์อย่างอื่น ลำดับการรับของตาม PO ทีละขั้นอยู่ในบทที่ 16

```sapgui
caption: รับ RM-STEEL-001 จำนวน 0.500 TO หรือ 500 KG ตาม PO 4500001234 กด Check ผ่านแล้ว ก่อนกด Post
tcode: MIGO
title: "Goods Receipt Purchase Order 4500001234 - MMUSER01"
menu: [Goods Receipt, Edit, Goto, Settings, System, Help]
apptb: [Show Overview, {t: Hold, n: 8}, {t: Check, n: 9}, Post, Help]
body:
  - rows:
      - [{v: Goods Receipt, w: 22, f4: true, n: 1}, {v: Purchase Order, w: 20, f4: true, n: 2}, {v: "4500001234", w: 12}, {v: "101", w: 5, f4: true, n: 3}]
  - group: General
    rows:
      - [{l: Document Date, v: 15.12.2026, w: 11, f4: true, n: 4}, {l: Delivery Note, v: DO-7781, w: 16, n: 6}]
      - [{l: Posting Date, v: 15.12.2026, w: 11, f4: true, n: 5}, {l: Vendor, v: Siam Steel Supply, w: 24, ro: true}]
      - [{l: HeaderText, v: "", w: 26}]
  - table:
      cols: [{h: Line, w: 5}, {h: Mat. Short Text, w: 22}, {h: OK, w: 4}, {h: Qty in UnE, w: 12, r: true}, {h: EUn, w: 5}, {h: SLoc, w: 14}, {h: Stock Type, w: 16}, {h: Plnt, w: 8}]
      rows:
        - {c: ["1", Steel sheet 1.2 mm, {cb: true, n: 7}, "0.500", TO, Raw materials, Unrestricted, Rayong], sel: true}
status: {k: S, t: Document is O.K.}
notes:
  - "**Action** เลือกงานที่จะทำ เช่น Goods Receipt, Goods Issue, Transfer Posting, Display, Cancellation, Return Delivery"
  - "**Reference** เลือกเอกสารที่อ้าง เช่น Purchase Order, Order, Reservation, Material Document ถ้าไม่อ้างเอกสารใดให้ใช้ Other"
  - "Movement type ที่ระบบเสนอให้ตาม Action กับ Reference"
  - "วันที่บนใบส่งของ"
  - "วันที่ลงบัญชี กำหนดงวดที่ยอดเปลี่ยน `MKPF-BUDAT`"
  - "เลขใบส่งของของผู้ขาย `MKPF-XBLNR` ใส่ทุกครั้ง บัญชีใช้ค้นหาใบรับตอนลง invoice"
  - "ติ๊กทุกบรรทัดที่รับจริง บรรทัดที่ไม่ติ๊กจะไม่ถูกบันทึก"
  - "พักเอกสารไว้ก่อน ยอดยังไม่เปลี่ยน เรียกคืนได้จาก Overview"
  - "ให้ระบบตรวจทุกอย่างโดยยังไม่บันทึก"
```

ถ้ากด Post โดยไม่ได้ติ๊ก OK เลย ระบบขึ้น `MIGO 007` "You have not flagged any items as OK" ถ้ากด Check แล้วไม่มีอะไรผิด จะขึ้น `MIGO 026` "Document is O.K." [@ds-migo] เมื่อ Post แล้วแถบล่างขึ้น `MIGO 012` "Material document 5000005678 posted" ให้จดเลขนี้ลงใบส่งของ เพราะการแก้ไขหลังจากนี้ต้องใช้เลขเอกสาร

ส่วนล่างของจอเป็นรายละเอียดของรายการที่เลือก แท็บที่ต้องดูทุกครั้งคือ Where ซึ่งบอกว่าของจะเข้าคลังไหนและเข้า stock type ใด

```sapgui
caption: รายละเอียดของ item 1 แท็บ Where เลือกที่วางและ stock type
tcode: ""
title: "Goods Receipt Purchase Order 4500001234 - MMUSER01"
menu: [Goods Receipt, Edit, Goto, Settings, System, Help]
apptb: [Show Overview, Hold, Check, Post, Help]
tabs: [Material, Quantity, Where, Purchase Order Data, Partner]
active: 2
body:
  - rows:
      - [{l: Movement Type, v: "101", w: 5, f4: true, d: GR goods receipt}, {l: Stock Type, v: Unrestricted-Use, w: 20, f4: true, n: 1}]
      - [{l: Plant, v: Rayong Plant, w: 22, ro: true}, {v: "1000", w: 5, ro: true}]
      - [{l: Storage Location, v: Raw materials, w: 22, hot: true, n: 2}, {v: RM01, w: 5, f4: true}]
      - [{l: Goods recipient, v: "", w: 14}, {l: Unloading Point, v: DOCK-1, w: 16}]
      - [{l: Text, v: "", w: 44}]
  - rows:
      - [{cb: true, l: Item OK}, {l: Line, v: "1", w: 4}, {btn: Delete}, {btn: Contents}]
notes:
  - "**Stock Type** เปลี่ยนเป็น Quality Inspection หรือ Blocked ได้ตรงนี้ `MSEG-INSMK` ถ้า inspection setup ของวัสดุตั้งให้เข้า quality inspection (บทที่ 10) ระบบเลือกให้และเปลี่ยนไม่ได้"
  - "**Storage Location** ต้องมีก่อนบันทึก ค่ามาจาก PO หรือจาก `MARC-LGFSB` ถ้าว่างจะเจอ `M7 039` Enter a storage location"
```

| แท็บ | เปิดดูเมื่อ |
|---|---|
| Material | ต้องใส่ batch หรือวันผลิต |
| Quantity | จำนวนที่นับได้ไม่เท่ากับใบส่งของ หรือคีย์คนละหน่วยกับที่เก็บสต็อก |
| Where | เลือก storage location และ stock type |
| Purchase Order Data | ผู้ขายจะไม่ส่งส่วนที่เหลือแล้ว ต้องปิดรายการด้วย delivery completed |
| Account Assignment | ของซื้อมาใช้เลยโดยไม่เข้าสต็อก ต้องดูว่าลงหน่วยงานไหน |

การกด Post ครั้งเดียวทำให้เกิด material document, เอกสารบัญชี (ถ้ารายการนั้นมีผลกับบัญชี), ยอดสต็อกใหม่, มูลค่าสต็อกใหม่ และประวัติใน PO [@help-1963bd53; @help-ac63bd53]

### เบิกของไปใช้

การเบิกใช้จอเดียวกัน ต่างกันที่บรรทัดบนสุดและต้องบอกว่าใครรับค่าใช้จ่าย ตัวอย่างนี้แผนกซ่อมบำรุงเบิกตลับลูกปืน 4 ตลับเข้า cost center 4110

1. เลือก Goods Issue กับ Other แล้วใส่ movement type 201
2. ใส่วัสดุในแท็บ Material จำนวนในแท็บ Quantity และ plant กับ storage location ในแท็บ Where
3. ใส่ Cost Center ในแท็บ Account Assignment
4. ติ๊ก OK กด Check แล้วกด Post ยอด unrestricted ใน `MMBE` จะลดลง 4

```sapgui
caption: เบิก SP-BEARING-001 สี่ตลับด้วย 201 กรอบล่างคือแท็บ Account Assignment
tcode: MIGO
title: "Goods Issue Other - MMUSER01"
menu: [Goods Receipt, Edit, Goto, Settings, System, Help]
apptb: [Show Overview, Hold, Check, Post, Help]
body:
  - rows:
      - [{v: Goods Issue, w: 22, f4: true}, {v: Other, w: 20, f4: true}, {v: "201", w: 5, f4: true, d: GI for cost center}]
  - table:
      cols: [{h: Line, w: 5}, {h: Mat. Short Text, w: 22}, {h: OK, w: 4}, {h: Qty in UnE, w: 12, r: true}, {h: EUn, w: 5}, {h: SLoc, w: 14}, {h: Stock Type, w: 16}, {h: Plnt, w: 8}]
      rows:
        - {c: ["1", Bearing 6204, {cb: true}, "4", PC, Spare parts, Unrestricted, Rayong], sel: true}
  - group: "Detail data: Account Assignment"
    rows:
      - [{l: G/L Account, v: "", w: 11, f4: true, n: 1}, {l: Cost Center, v: "4110", w: 11, f4: true, n: 2}]
status: {k: S, t: Material document 4900000948 posted}
notes:
  - "ปล่อยว่างได้ ระบบหาบัญชีให้จาก movement type กับ valuation class"
  - "หน่วยงานที่รับค่าใช้จ่าย `MSEG-KOSTL`"
```

ถ้าเบิกให้ใบสั่งผลิต ให้เลือก Goods Issue กับ Order แล้วใส่เลขใบสั่ง ระบบดึงรายการชิ้นส่วนมาให้พร้อม movement type 261 ถ้ามีใบจองอยู่แล้ว ให้เลือก Reference เป็น Reservation แล้วใส่เลขใบจอง

### ลงผิดแล้วแก้อย่างไร

เอกสารที่ลงแล้วลบไม่ได้ ต้องกลับรายการตามนี้

1. ใน `MIGO` เลือก Cancellation กับ Material Document ใส่เลขเอกสารเดิมแล้วกด Enter
2. ติ๊ก OK ที่รายการที่จะกลับ ระบบใช้ movement type กลับรายการให้เอง เช่น 101 กลับด้วย 102
3. กด Check แล้วกด Post จากนั้นลงรายการที่ถูกต้องใหม่

SAP แนะนำให้กลับโดยอ้างเอกสารเดิมแบบนี้ เพราะระบบคัดลอกรายการให้และตามได้ว่าใบไหนกลับใบไหน มูลค่าก็ต่างกันด้วย ถ้าอ้างเอกสารเดิม การเบิกและการโอนกลับด้วยมูลค่าเดิม ส่วนการรับจาก PO หรือใบสั่งผลิตกลับด้วยมูลค่าใน PO หรือใบสั่งนั้น ถ้าคีย์ 202 เองโดยไม่อ้าง ระบบคิดมูลค่าใหม่จากราคาวันนี้ [@help-4963bd53]

ตัวอย่างเช่น มีเหล็ก 1,500 KG ราคา 46.00 เบิก 100 KG เป็นค่าใช้จ่าย 4,600 บาท วันต่อมา invoice เข้ามาแพงกว่า PO 500 บาท ระบบลงเงินก้อนนี้ที่เหล็กที่เหลือ 1,400 KG ราคาขยับเป็น 46.36 ถ้ากลับการเบิกโดยอ้างเอกสารเดิม ค่าใช้จ่ายลดลง 4,600 พอดี ถ้าคีย์ 202 เอง ค่าใช้จ่ายลดลงราว 4,636 ทำให้ cost center มีเศษ 36 บาทที่ต้องตามหาตอนสิ้นเดือน

::: warn กลับ GR ไม่ได้เพราะ QA ตัดสินไปแล้ว
วัสดุที่เปิด QM จะมี inspection lot (ใบตรวจของฝ่ายคุณภาพ) เกิดขึ้นตอนรับของ ถ้าฝ่ายคุณภาพปล่อยของจาก lot ไปบางส่วนแล้ว การกลับ 101 จะเจอ `QA 046` "You cannot cancel GR, since inspection lot is already partly posted" [@ds-qa] ให้คืนของด้วย 122 จาก stock type ที่ของอยู่จริงแทน
:::

## Movement type ที่ใช้ทุกวัน

Movement type คือรหัสสามหลักที่บอกระบบว่าของเข้าหรือออก แตะ stock type ไหน ต้องกรอกอะไรเพิ่ม และลงบัญชีไหน [@help-1663bd53] ค่าตั้งดูได้ที่ `OMJJ` เก็บที่ตาราง `T156` เลขที่ใช้กลับรายการเกือบทุกตัวคือเลขเดิมบวกหนึ่ง

| งาน | Movement type | ใน MIGO เลือก | เอกสารบัญชี |
|---|---|---|---|
| รับจาก PO | 101 / 102 | Goods Receipt, Purchase Order | มี |
| รับจาก production order | 101 / 102 | Goods Receipt, Order | มี |
| คืนผู้ขาย | 122 / 123 | Return Delivery, Material Document | มี |
| รับไว้ก่อนยังไม่ยอมรับ | 103 แล้ว 105 | Goods Receipt, Purchase Order | มีตอน 105 |
| เบิกเข้า cost center | 201 / 202 | Goods Issue, Other | มี |
| เบิกเข้า order | 261 / 262 | Goods Issue, Order | มี |
| ส่งขาย | 601 / 602 | ไม่ใช้ MIGO ทำใน `VL02N` | มี |
| โอน storage location ขั้นเดียว | 311 / 312 | Transfer Posting, Other | ไม่มี |
| โอน plant ขั้นเดียว | 301 / 302 | Transfer Posting, Other | มี ถ้าคนละ valuation area |
| โอน plant สองขั้น | 303 แล้ว 305 | Transfer Posting, Other | มีตอน 303 |
| ปล่อยจาก QI | 321 / 322 | Transfer Posting, Other | ไม่มี |
| ปลด blocked | 343 / 344 | Transfer Posting, Other | ไม่มี |
| เปลี่ยนรหัสวัสดุ | 309 / 310 | Transfer Posting, Other | มี |
| ตัดทิ้ง | 551 จาก unrestricted, 553 จาก QI, 555 จาก blocked | Goods Issue, Other | มี |
| ยอดยกมา | 561 / 562 | Goods Receipt, Other | มี |
| ปรับผลนับ | 701 เพิ่ม / 702 ลด | ระบบใช้เองใน `MI07` | มี |

::: s4 T-code ชุด MB บน S/4HANA
S/4HANA ให้ใช้ `MIGO` เป็นตัวหลัก เอกสารเปรียบเทียบความสามารถของแอประบุว่า MIGO ทำได้ครบทุก movement type ส่วนแอป Fiori แต่ละตัวทำได้เฉพาะงาน [@help-de29287f] (บทที่ 28) T-code เก่า เช่น `MB01`, `MB1A`, `MB1B`, `MB1C`, `MB11`, `MB31`, `MBST` เอกสาร SAP ระบุว่าแทนด้วย MIGO แล้ว [@help-39000617] จึงไม่ควรเขียนคู่มืองานใหม่ด้วย T-code ชุดนี้ ถ้ามี batch input หรือ LSMW ที่บันทึกจากจอชุดนี้ ต้องเขียนใหม่ด้วย BAPI (บทที่ 24) ส่วนรายงาน `MB51`, `MB52`, `MB5B` ยังใช้ได้
:::

### ปล่อยของจาก quality inspection ด้วย 321

ใช้กับวัสดุที่เข้า quality inspection เพราะติ๊ก Post to insp. stock ใน material master หรือเพราะคนรับเลือก stock type เอง ตัวอย่างนี้โครง SF-FRAME-001 จำนวน 5 PC ตรวจผ่านแล้ว จึงย้ายให้เบิกใช้ได้ (รูป `MB52` ท้ายบทแสดงยอดก่อนย้าย)

1. เปิด `MIGO` เลือก Transfer Posting กับ Other แล้วใส่ 321
2. ฝั่ง From ใส่ Material SF-FRAME-001, Plant 1000, Stor. Loc. SF01 และจำนวน 5 PC ฝั่ง Dest เว้น Stor. Loc. ว่างเมื่อของยังอยู่ที่เดิม [@help-ce64bd53]
3. กด Check ถ้าขึ้น "Document is O.K." จึงกด Post แล้วจดเลขเอกสาร
4. เปิด `MMBE` ช่อง Qual. inspection ต้องลดลง 5 และช่อง Unrestricted use ต้องเพิ่มขึ้น 5 มูลค่าสต็อกเท่าเดิม จึงไม่มีเอกสารบัญชี

```sapgui
caption: ปล่อยโครง 5 PC จาก quality inspection ให้เบิกใช้ได้
tcode: MIGO
title: "Transfer Posting Other - MMUSER01"
menu: [Goods Receipt, Edit, Goto, Settings, System, Help]
apptb: [Show Overview, Hold, Check, Post, Help]
tabs: [Transfer Posting, Material, Quantity, Where, Partner]
active: 0
body:
  - rows:
      - [{l: "Transfer posting type", v: "321", w: 5, f4: true, d: TF quality to unrestr., n: 1}]
  - cols2:
      - - group: From
          rows:
            - [{l: Material, v: SF-FRAME-001, w: 18, f4: true}]
            - [{l: Plant, v: "1000", w: 6, f4: true}]
            - [{l: Stor. Loc., v: SF01, w: 6, f4: true, n: 2}]
      - - group: Dest
          rows:
            - [{l: Material, v: SF-FRAME-001, w: 18, ro: true}]
            - [{l: Plant, v: "1000", w: 6, ro: true}]
            - [{l: Stor. Loc., v: "", w: 6, f4: true, n: 3}]
  - rows:
      - [{l: Quantity, v: "5", w: 14}, {l: Unit of Entry, v: PC, w: 5, f4: true}]
status: {k: S, t: Material document 4900000972 posted}
notes:
  - "321 จาก quality inspection ไป unrestricted เลขนี้กำหนด stock type ทั้งสองฝั่งให้แล้ว"
  - "Storage location ที่ของรอตรวจอยู่"
  - "ใส่เมื่อจะย้ายไปเก็บที่อื่นพร้อมกัน"
```

ถ้าปล่อยผิด ให้กลับด้วย Cancellation ตามขั้นตอนข้างบน ระบบใช้ 322 ให้เอง ถ้าตรวจแล้วไม่ผ่าน ให้ใช้ 350 ย้ายไป blocked stock แทน เมื่อแก้ไขของเสร็จจึงปลดด้วย 343 [@help-d164bd53]

::: warn วัสดุที่เปิด QM ปล่อยใน MIGO ไม่ได้
ถ้าวัสดุมี inspection lot คุมอยู่ ของออกจาก quality inspection ได้ทาง QM เท่านั้น [@help-d164bd53] ข้อความของกรณีนี้คือ `QA 495` "Change the inspection stock of material & in QM only" [@ds-qa] ให้แจ้งฝ่ายคุณภาพบันทึก usage decision ใน `QA11` และใส่จำนวนที่ผ่านในแท็บ Inspection Lot Stock ระบบจึงลง 321 ตามจำนวนนั้น (บทที่ 21) ถ้าบันทึกแค่ผลตัดสินแต่ไม่ใส่จำนวน ของจะยังอยู่ที่เดิม
:::

## โอนของ: ทำไม 311 ไม่ลงบัญชีแต่ 301 ลง

ระบบเก็บมูลค่าสต็อกที่ระดับ valuation area ซึ่งในบริษัทนี้คือ plant ไม่ได้เก็บแยกราย storage location เมื่อย้ายเหล็กจาก RM01 ไป SF01 ใน plant 1000 มูลค่ารวมของ plant เท่าเดิม จึงไม่มีเอกสารบัญชี แต่เมื่อย้ายตู้จาก plant 1000 ไป 1100 มูลค่าลดที่ plant หนึ่งและเพิ่มที่อีก plant ระบบจึงสร้างเอกสารบัญชี [@help-9e64bd53; @help-b664bd53]

```flow
caption: โอนข้าม plant แบบขั้นเดียวกับสองขั้น แบบสองขั้นมองเห็นของที่ยังอยู่บนรถ
gapX: 88
nodes:
  - {id: a1, at: [0, 0], t: "FG01 plant 1000", s: "ออก 20 PC", k: sap}
  - {id: a2, at: [1, 0], t: "FG01 plant 1100", s: "เข้า 20 PC ทันที", k: sap}
  - {id: a3, at: [2, 0], t: "เอกสาร 1 ใบ", s: "2 item มีบัญชี", k: doc}
  - {id: b1, at: [0, 1], t: "FG01 plant 1000", s: "ออก 20 PC", k: sap}
  - {id: b2, at: [1, 1], t: "In transfer 1100", s: "MARC-UMLMC", k: dec}
  - {id: b3, at: [2, 1], t: "FG01 plant 1100", s: "เข้า 20 PC", k: sap}
  - {id: b4, at: [1, 2], t: "เอกสารใบที่ 1", s: "2 item มีบัญชี", k: doc}
  - {id: b5, at: [2, 2], t: "เอกสารใบที่ 2", s: "1 item ไม่มีบัญชี", k: doc}
edges:
  - [a1, a2, "301"]
  - [a2, a3, "", {dash: true}]
  - [b1, b2, "303"]
  - [b2, b3, "305"]
  - [b2, b4, "", {o: b, i: t, dash: true}]
  - [b3, b5, "", {o: b, i: t, dash: true}]
```

| | 311 | 313 แล้ว 315 | 301 | 303 แล้ว 305 | Stock transport order |
|---|---|---|---|---|---|
| ข้าม plant | ไม่ | ไม่ | ใช่ | ใช่ | ใช่ |
| เห็นของระหว่างทาง | ไม่ | เห็น | ไม่ | เห็น | เห็น |
| ทำ reservation ล่วงหน้าได้ | ได้ | ไม่ได้ [@help-ad64bd53] | ได้ | ไม่ได้ [@help-c1d5bb53] | ใช้ PO แทน |
| คนทำต้องมีสิทธิ์ทั้งสองฝั่ง | ใช่ | ไม่ต้อง | ใช่ [@help-b664bd53] | ไม่ต้อง | ไม่ต้อง |
| เหมาะกับ | ย้ายระหว่างคลังที่ติดกัน | ย้ายข้ามอาคาร มีคนรับอีกคน | ต้องการให้ยอดย้ายทันที | ของอยู่บนรถข้ามวัน | ส่งประจำ ต้องวางแผนและมีใบส่งของ |

มูลค่าที่โอนใช้ราคาของ plant ต้นทาง [@help-0262bd53] ถ้า plant ปลายทางมีราคาไม่เท่ากัน ส่วนต่างไปที่ไหนขึ้นกับ price control ของปลายทาง ถ้าเป็น `V` ส่วนต่างเข้าสต็อกและราคาเฉลี่ยขยับ ถ้าเป็น `S` ส่วนต่างลงบัญชีรายได้หรือค่าใช้จ่ายจากการโอน ซึ่งใช้ transaction key AUM ไม่ใช่ PRD [@help-a35eb653; @help-3695a190]

สมมติ plant 1100 ตั้ง standard price ของ FG-CABINET-001 ไว้ 1,020 แล้วโอน 20 ตู้จาก plant 1000 ที่ราคา 1,000 เอกสารบัญชีจะเป็นแบบนี้

| บัญชี | เดบิต | เครดิต |
|---|---|---|
| 1130300 สินค้าสำเร็จรูป plant 1100 | 20,400 | |
| 1130300 สินค้าสำเร็จรูป plant 1000 | | 20,000 |
| บัญชีผลต่างจากการโอน (key AUM) | | 400 |

ถ้าสอง plant อยู่คนละ company code ระบบสร้างเอกสารบัญชีสองใบและพักยอดผ่านบัญชีระหว่างบริษัท [@help-c864bd53] ส่วนวัสดุที่เปิด split valuation (ตีราคาได้หลายราคาใน plant เดียว) โอนข้าม plant แบบสองขั้นไม่ได้ ต้องใช้ 301 หรือ stock transport order [@help-9e64bd53]

การโอนขั้นเดียวให้เปิด `MIGO` เลือก Transfer Posting กับ Other ใส่ 301 กรอกฝั่ง From ฝั่ง Dest และจำนวน แล้วกด Check และ Post

```sapgui
caption: โอน FG-CABINET-001 จำนวน 20 ตู้จากระยองไปบางนาด้วย 301
tcode: MIGO
title: "Transfer Posting Other - MMUSER01"
menu: [Goods Receipt, Edit, Goto, Settings, System, Help]
apptb: [Show Overview, Hold, Check, Post, Help]
tabs: [Transfer Posting, Material, Quantity, Where, Partner]
active: 0
body:
  - rows:
      - [{l: "Transfer posting type", v: "301", w: 5, f4: true, d: TF trfr plnt to plnt, n: 1}]
  - cols2:
      - - group: From
          rows:
            - [{l: Material, v: FG-CABINET-001, w: 18, f4: true}]
            - [{l: Plant, v: "1000", w: 6, f4: true}]
            - [{l: Stor. Loc., v: FG01, w: 6, f4: true}]
            - [{l: Special Stock, v: "", w: 3, f4: true, n: 2}]
      - - group: Dest
          rows:
            - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}]
            - [{l: Plant, v: "1100", w: 6, f4: true, n: 3}]
            - [{l: Stor. Loc., v: FG01, w: 6, f4: true}]
            - [{l: Batch, v: "", w: 11}]
  - rows:
      - [{l: Quantity, v: "20", w: 14}, {l: Unit of Entry, v: PC, w: 5, f4: true}]
status: {k: S, t: Material document 4900000912 posted, n: 4}
notes:
  - "301 โอนข้าม plant, 311 โอนข้าม storage location, 309 เปลี่ยนรหัสวัสดุ ช่องฝั่ง Dest ที่กรอกได้เปลี่ยนตามเลขนี้"
  - "ใส่ E, K หรือ Q เมื่อโอนของที่เป็น special stock"
  - "FG-CABINET-001 ต้องมีข้อมูลระดับ plant 1100 และ Accounting ของ 1100 ก่อน"
  - "เอกสารใบเดียวมีสอง item คือออกจาก 1000 กับเข้า 1100"
```

ก่อนโอนครั้งแรก วัสดุต้องมีข้อมูลที่ plant ปลายทางแล้ว [@help-b964bd53] ถ้ายังไม่ได้ extend ระบบขึ้น `M7 001` "Check table MARC: entry FG-CABINET-001 1100 does not exist" ถ้ามีข้อมูล plant แล้วแต่ไม่มี Accounting ของปลายทาง จะเจอ `M7 090` [@ds-m7] ส่วนข้อมูลระดับ storage location ระบบสร้างให้เองได้ถ้า customizing อนุญาต

ถ้าของเสียหายระหว่างทางตอนใช้ 303 อย่าปล่อยยอดค้างใน stock in transfer ให้เลือกหนึ่งในสองทาง คือกลับ 303 แล้วตัดทิ้งที่ต้นทาง หรือรับ 305 เต็มจำนวนแล้วตัดทิ้งที่ปลายทาง [@help-bf64bd53] ค่าใช้จ่ายจะลงที่ plant ที่ตัดทิ้ง จึงควรเลือกฝั่งที่ต้องรับผิดชอบความเสียหาย

## Reservation จองของไว้ก่อนเบิก

Reservation คือใบขอให้คลังเตรียมของไว้เบิกในวันข้างหน้า หนึ่งใบมี movement type เดียวและปลายทางเดียว เช่น cost center เดียว [@help-ade0ba53] ใบที่เกิดเองจาก production order, maintenance order และ network เป็น reservation ชนิดเดียวกัน เก็บที่ `RESB` เหมือนกัน

เปิด `MB21` ใส่ base date (วันที่ต้องการใช้ของ), movement type และ plant แล้วกด Enter จะได้จอตามรูป กรอกปลายทางกับรายการแล้วกด Save

```sapgui
caption: จอง SP-BEARING-001 สี่ตลับให้แผนกซ่อมบำรุง cost center 4110
tcode: MB21
title: "Create Reservation: New Items"
menu: [Reservation, Edit, Goto, Environment, System, Help]
apptb: [New Items, Delete, Details]
body:
  - rows:
      - [{l: Movement Type, v: "201", w: 5, ro: true, d: GI for cost center, n: 1}, {l: Goods recipient, v: MAINT, w: 13}]
      - [{l: Cost Center, v: "4110", w: 11, f4: true, n: 2}, {l: G/L Account, v: "", w: 11, f4: true, n: 3}]
  - table:
      cols: [{h: Itm, w: 5}, {h: Material, w: 19}, {h: Quantity, w: 11, r: true}, {h: UnE, w: 5}, {h: Plnt, w: 6}, {h: SLoc, w: 6}, {h: Batch, w: 9}, {h: M, w: 4}, {h: FIs, w: 5}]
      rows:
        - ["1", SP-BEARING-001, "4", PC, "1000", SP01, "", {cb: true, n: 4}, {cb: false, n: 5}]
        - ["2", "", "", "", "1000", "", "", {cb: true}, {cb: false}]
        - ["3", "", "", "", "1000", "", "", {cb: true}, {cb: false}]
status: {k: S, t: Document 0000045120 posted}
notes:
  - "Movement type มาจากจอแรก ทั้งใบใช้ได้ตัวเดียว"
  - "ช่องปลายทางเปลี่ยนตาม movement type ถ้าเป็น 261 จะถามเลข order แทน"
  - "ปล่อยว่างได้ ระบบหาบัญชีให้ตอนเบิก ถ้าใส่ไว้ ระบบใช้บัญชีที่ใส่"
  - "**M** คือ Movement allowed ถ้าไม่ติ๊กจะเบิกตามบรรทัดนี้ไม่ได้ `RESB-XWAOK`"
  - "**FIs** คือ Final issue ติ๊กเมื่อเบิกครบหรือไม่เอาส่วนที่เหลือแล้ว `RESB-KZEAR`"
```

การจองไม่ลดยอด unrestricted ของยังอยู่ที่เดิม และคนอื่นเบิกไปได้ถ้าไม่ได้เปิด availability check สิ่งที่ลดคือยอดที่ MRP นับว่ายังเหลือให้ใช้ [@help-ade0ba53; @help-ff62bd53] ถ้ามีคนถามว่าจองไว้แล้วทำไมของหาย คำตอบคือใบจองไม่ได้กันของไว้ให้

ตลับลูกปืนตัวนี้เป็นข้อยกเว้นของ MRP ด้วย เพราะวางแผนแบบ `VB` คือสั่งซื้อเมื่อสต็อกต่ำกว่าจุดสั่ง ระบบแสดงใบจองใน `MD04` แต่ไม่นำไปคำนวณ [@help-b697b653] จองไว้ 4 ตลับจึงไม่ทำให้เสนอซื้อเพิ่ม จนกว่าจะเบิกจริงแล้วสต็อกต่ำกว่า Reorder Point

| ต้องการ | ใช้ |
|---|---|
| ดูว่าเบิกตามใบจองไปแล้วเท่าไร | เทียบ `RESB-ENMNG` (เบิกแล้ว) กับ `RESB-BDMNG` (ที่ขอไว้) |
| ดูใบจองทั้งหมดของวัสดุ | `MB25` หรือ `MD04` |
| แก้ใบจอง | `MB22` |
| ล้างใบจองเก่า | `MBVR` ค่ามาตรฐานลบใบที่เลยวันต้องการมากกว่า 30 วัน และเปิดให้เบิกใบที่จะถึงใน 10 วัน [@help-5f64bd53] |

ถ้าไม่เคยรัน `MBVR` ใบจองเก่าของวัสดุที่วางแผนแบบ `PD` ยังนับเป็นความต้องการอยู่ MRP จึงเสนอซื้อของที่ไม่มีใครใช้แล้ว บริษัทที่ใช้ระบบมาหลายปีควรล้างใบจองเก่าเป็นประจำ

## Special stock: ของที่มีเจ้าของหรือที่อยู่พิเศษ

ของบางส่วนอยู่ในคลังเราแต่ไม่ใช่ของเรา บางส่วนเป็นของเราแต่อยู่ที่อื่น ระบบแยกยอดเหล่านี้ออกจากสต็อกปกติด้วยตัวอักษรหนึ่งตัว เรียกว่า special stock indicator เก็บที่ `MSEG-SOBKZ`

| ตัว | ชื่อ | ของใคร อยู่ที่ไหน | เก็บที่ (คีย์ที่เพิ่มมา) | เข้าอย่างไร | ออกอย่างไร |
|---|---|---|---|---|---|
| K | Vendor consignment | ของผู้ขาย อยู่ในคลังเรา | `MKOL-LIFNR` | 101 K จาก PO item category K | เบิก 201 K แล้วเป็นหนี้ผู้ขาย หรือ 411 K โอนเป็นของเรา [@help-c361bd53] |
| O | ของที่ส่งให้ผู้รับจ้าง | ของเรา อยู่ที่ผู้รับจ้าง | `MSLB-LIFNR` | 541 ส่งออกไป ไม่มีเอกสารบัญชี [@help-e361bd53] | 543 ตัดเองตอนรับงานจ้างทำ |
| E | Sales order stock | ของเรา ผูกกับ sales order | `MSKA-VBELN` | 101 E จาก PO หรือ production order | 601 E หรือ 411 E เข้าสต็อกกลาง [@help-6362bd53] |
| Q | Project stock | ของเรา ผูกกับ WBS | `MSPR-PSPNR` | 101 Q | 221 Q หรือ 411 Q เข้าสต็อกกลาง [@help-6662bd53] |
| W | Customer consignment | ของเรา อยู่ที่ลูกค้า | `MSKU-KUNNR` | 631 ผ่าน delivery | 633 เมื่อลูกค้าใช้ |
| V | Returnable packaging | พาเลต ลังของเรา อยู่ที่ลูกค้า | `MSKU-KUNNR` | 621 ผ่าน delivery | 622 เมื่อลูกค้าคืน |

ความหมายของ 541, 543, 621, 623, 631 และ 633 เป็นไปตามรายการ movement type ของ SAP [@help-8b7b5fe7] ถ้าลูกค้าเก็บพาเลตไว้และเราต้องคิดเงิน ให้ตัดของในแถว V ด้วย 623 แทน 622

ของแบบ O, W และ V อยู่นอกบริษัท ระบบจึงเก็บยอดแค่ระดับ plant ส่วน K, E และ Q อยู่ในคลังเรา ระบบเก็บถึง storage location และแยกเป็น unrestricted, quality inspection และ blocked ได้ [@help-a061bd53; @help-a361bd53]

ถ้าดู `MB52` แล้วของขาดไป ให้ตรวจก่อนว่าหน้าเลือกเงื่อนไขติ๊ก Also Select Special Stocks ไว้หรือไม่ ถ้าไม่ติ๊ก ยอดของ special stock จะไม่ขึ้นเลย ยอดที่อยู่กับผู้รับจ้างดูที่ `MBLB` ส่วน consignment จากผู้ขายดูที่ `MB54`

## ดูยอดคงเหลือ

### MMBE: วัสดุหนึ่งตัวในทุกที่เก็บ

เปิด `MMBE` ใส่เลขวัสดุ จะจำกัด plant ด้วยก็ได้ แล้วกด Execute (F8)

```sapgui
caption: ยอดของ RM-STEEL-001 หลังรับ PO แยกตามชั้นองค์กร
tcode: MMBE
title: "Stock Overview: Basic List"
menu: [List, Edit, Goto, Extras, Environment, System, Help]
apptb: [Full Screen, Expand Subtree, Collapse Subtree, {t: Detailed Display, n: 4}]
body:
  - group: Selection
    rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 28, ro: true}]
      - [{l: Material Type, v: ROH, w: 6, ro: true, d: Raw materials}, {l: Unit of Measure, v: KG, w: 4, ro: true}]
  - table:
      sel: false
      cols: [{h: "Client/Company Code/Plant/Storage Location", w: 40}, {h: Unrestricted use, w: 16, r: true}, {h: Qual. inspection, w: 15, r: true}, {h: Reserved, w: 12, r: true}, {h: On-order stock, w: 14, r: true}]
      rows:
        - [Full, "1,500.000", "", "120.000", ""]
        - ["\u00A0\u00A01000 Thai Cabinet Co., Ltd.", "1,500.000", "", "120.000", ""]
        - ["\u00A0\u00A0\u00A0\u00A01000 Rayong Plant", {v: "1,500.000", n: 1}, "", {v: "120.000", n: 2}, {v: "", n: 3}]
        - ["\u00A0\u00A0\u00A0\u00A0\u00A0\u00A0RM01 Raw materials", "1,500.000", "", "", ""]
notes:
  - "ของที่เบิกได้ตอนนี้"
  - "ยอดที่ถูกจองไว้ 120 KG มาจากใบสั่งผลิต 1000780 ทำโครง 10 ตัว ตัวละ 12 KG ระบบยังไม่หักออกจาก unrestricted"
  - "PO 4500001234 รับครบแล้ว จึงไม่มีของค้างส่ง"
  - "ดับเบิลคลิกแถวหรือกดปุ่มนี้ จะเห็นทุก stock type รวม blocked, restricted, returns และ in transfer"
```

`MMBE` แสดงทุก stock type และ special stock ของวัสดุหนึ่งตัวทุกระดับองค์กรในจอเดียว [@help-5863bd53] แต่จอเห็นได้ทีละไม่กี่คอลัมน์ ถ้าหาของไม่เจอ ให้เลื่อนไปดูคอลัมน์ทางขวาหรือเปลี่ยน display version ถ้าอยากรู้ว่าใช้ได้จริงกี่กิโลหลังหักของที่จองและรวมของที่กำลังจะเข้า ให้เปิด `MD04` หรือ `CO09`

### MB52: ทั้งคลังพร้อมมูลค่า

เปิด `MB52` ใส่ Plant กับ Storage Location ถ้าเว้นช่อง Material ไว้จะได้ทุกตัวในคลังนั้น แล้วกด Execute รูปหน้าเลือกเงื่อนไขและความหมายของช่องติ๊กทุกช่องอยู่ในบทที่ 14

```sapgui
caption: MB52 แสดงยอด ณ ตอนที่รัน ดูย้อนหลังไม่ได้ ในรูปเป็นยอดหลังรับเหล็กและก่อนเบิก 120 KG
tcode: MB52
title: Display Warehouse Stocks of Material
menu: [List, Edit, Goto, Settings, System, Help]
apptb: [Details, Sort Asc., Sort Desc., Set Filter, Total, Spreadsheet]
body:
  - table:
      sel: false
      cols: [{h: Material, w: 17}, {h: Plnt, w: 6}, {h: SLoc, w: 6}, {h: BUn, w: 5}, {h: Unrestricted, w: 13, r: true}, {h: Value Unrestricted, w: 16, r: true}, {h: In Quality Insp., w: 12, r: true}, {h: Blocked, w: 9, r: true}, {h: Transit/Transf., w: 13, r: true}]
      rows:
        - [RM-STEEL-001, "1000", RM01, KG, "1,500", {v: "69,000.00", n: 1}, "0", "0", "0"]
        - [SF-FRAME-001, "1000", SF01, PC, "40", "28,000.00", {v: "5", n: 2}, "0", "0"]
        - [FG-CABINET-001, "1000", FG01, PC, "30", "30,000.00", "0", "0", "0"]
        - [FG-CABINET-001, "1100", FG01, PC, "20", "20,000.00", "0", "0", "0"]
        - [TG-LOCK-001, "1000", RM01, PC, "320", "38,400.00", "0", "0", "0"]
        - [NV-GLOVE-001, "1000", SP01, PAA, "80", {v: "0.00", n: 3}, "0", "0", "0"]
notes:
  - "จำนวนคูณราคาปัจจุบันใน `MBEW` ไม่ใช่ราคาตอนรับ"
  - "ของที่รอฝ่ายคุณภาพตัดสิน"
  - "Material Type UNBW คุมจำนวนแต่ไม่มีมูลค่า"
```

NS-PEN-001 ไม่อยู่ในรายงานนี้ เพราะ NLAG ไม่คุมสต็อก ซื้อเข้ามาก็ตัดเป็นค่าใช้จ่ายทันที ถ้ามีคนถามว่าปากกาเหลือกี่ด้าม ต้องไปนับเอง ในระบบไม่มียอด

### MB51: ใครทำอะไรกับของเมื่อไร

ใส่ Material, Plant และช่วง Posting Date แล้วกด Execute ถ้าไม่จำกัดวันที่ รายงานจะรันนานมาก

```sapgui
caption: ประวัติของ RM-STEEL-001 ในเดือนธันวาคม 2026
tcode: MB51
title: Material Document List
menu: [List, Edit, Goto, Extras, Environment, Settings, System, Help]
apptb: [Detail List, Material Document, Accounting Docs]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 28, ro: true}, {v: "1000", w: 5, ro: true, d: Rayong Plant}]
  - table:
      cols: [{h: SLoc, w: 6}, {h: MvT, w: 5}, {h: S, w: 3}, {h: Mat. Doc., w: 12}, {h: Item, w: 5}, {h: Pstng Date, w: 12}, {h: Qty in UnE, w: 12, r: true}, {h: EUn, w: 5}, {h: Order, w: 10}, {h: User Name, w: 11}]
      rows:
        - {c: [RM01, {v: "101", n: 1}, "", "5000005678", "1", 15.12.2026, {v: "0.500", n: 3}, TO, "", MMUSER01], sel: true}
        - [RM01, "261", "", "4900000955", "1", 17.12.2026, {v: "120-", n: 2}, KG, "1000780", MMUSER01]
notes:
  - "ค้นด้วย movement type ได้ เช่น 551 เพื่อดูของที่ตัดทิ้งทั้งเดือน"
  - "เครื่องหมายลบท้ายตัวเลขคือของออก ดับเบิลคลิกเพื่อเปิดเอกสารใน `MIGO`"
  - "จำนวนแสดงในหน่วยที่คีย์ ใบรับเป็น TO ใบเบิกเป็น KG ถ้าจะรวมยอดให้เพิ่มคอลัมน์จำนวนใน Base Unit (`MSEG-MENGE`)"
```

### MB5B: ยอด ณ วันที่ย้อนหลัง

ใส่วัสดุกับช่วงวันที่ เลือกแบบ Valuated Stock เมื่อต้องการเห็นมูลค่า แล้วกด Execute

```sapgui
caption: ยอดต้นงวด รับ จ่าย และปลายงวด 12/2026 แบบ valuated stock รันก่อนลงผลตรวจนับในหัวข้อถัดไป
tcode: MB5B
title: Stocks for Posting Date
menu: [List, Edit, Goto, Settings, System, Help]
body:
  - rows:
      - [{l: Valuation Area, v: "1000", w: 6, ro: true}, {l: Company Code, v: "1000", w: 6, ro: true}]
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 28, ro: true}]
  - table:
      sel: false
      cols: [{h: "", w: 36}, {h: Quantity, w: 14, r: true}, {h: BUn, w: 5}, {h: Amount, w: 16, r: true}, {h: Crcy, w: 6}]
      rows:
        - [{v: Stock/value on 01.12.2026, n: 1}, "1,000", KG, "45,000.00", THB]
        - [Total/value of receipts, "500", KG, "24,000.00", THB]
        - [Total/value of issues, "120-", KG, {v: "5,520.00-", n: 2}, THB]
        - [Stock/value on 31.12.2026, "1,380", KG, {v: "63,480.00", n: 3}, THB]
notes:
  - "ระบบไม่ได้เก็บยอดรายวัน แต่คำนวณย้อนจากเอกสารทุกใบ รายงานจึงช้าเมื่อเลือกช่วงกว้าง"
  - "120 KG ที่ราคาเฉลี่ย 46.00"
  - "ตัวเลขที่บัญชีใช้เทียบกับ G/L ถ้าเลือกแบบ storage location stock จะเห็นแต่จำนวน"
```

| คำถาม | ใช้ |
|---|---|
| วัสดุนี้มีที่ไหนบ้าง | `MMBE` |
| ทั้งคลังมีอะไรเท่าไร มูลค่าเท่าไร ตอนนี้ | `MB52` |
| วันที่ 30 เหลือเท่าไร | `MB5B` |
| ใครเบิกไป | `MB51` |
| ยอดสต็อกตรงกับ G/L ไหม | `MB5L` ควรรันทุกเดือนพร้อม `MB5K` ซึ่งตรวจว่าข้อมูลสต็อกสอดคล้องกัน [@help-5863bd53] |
| ของค้างบนรถมีอะไรบ้าง | `MB5T` สำหรับ stock transport order ส่วนที่ออกด้วย 303 ดูช่อง in transfer ใน `MMBE` |
| ใบรับที่ยังไม่มี invoice | `MB5S` |

## ตรวจนับสต็อก

การตรวจนับคือการบอกระบบว่านับของจริงได้เท่าไร แล้วให้ระบบลงบัญชีส่วนต่าง เอกสารนับหนึ่งใบใช้ได้กับ plant เดียวและ storage location เดียว และ special stock ต้องแยกใบ [@help-2461bd53]

```flow
caption: ลำดับการตรวจนับ ต้องดูส่วนต่างให้จบก่อนลง MI07 เพราะลงแล้วยอดและบัญชีเปลี่ยนทันที
nodes:
  - {id: a, at: [0, 0], t: "MI01", s: "สร้างเอกสารนับ", k: sap}
  - {id: b, at: [1, 0], t: "MI21", s: "พิมพ์ใบให้คนนับ", k: sap}
  - {id: c, at: [2, 0], t: "MI04", s: "คีย์จำนวนที่นับได้", k: sap}
  - {id: d, at: [2, 1], t: "MI20", s: "ดูส่วนต่าง", k: sap}
  - {id: e, at: [3, 1], t: "MI11", s: "นับใหม่", k: warn}
  - {id: f, at: [1, 1], t: "MI07", s: "ลงส่วนต่าง", k: fi}
  - {id: g, at: [0, 1], t: "701 หรือ 702", s: "ยอดและบัญชีเปลี่ยน", k: doc}
edges:
  - [a, b]
  - [b, c]
  - [c, d, "", {o: b, i: t}]
  - [d, e, "ต่างมาก"]
  - [e, c, "", {o: t, i: r}]
  - [d, f, "ยอมรับ", {o: l, i: r}]
  - [f, g, "", {o: l, i: r}]
```

```sapgui
caption: MI01 สร้างเอกสารนับของคลัง RM01 และเลือกว่าจะห้ามขยับของระหว่างนับหรือไม่
tcode: MI01
title: "Create Physical Inventory Document: Initial Screen"
menu: [Physical Inventory Document, Edit, Goto, Environment, System, Help]
body:
  - rows:
      - [{l: Document Date, v: 28.12.2026, w: 11, f4: true}]
      - [{l: Planned count date, v: 28.12.2026, w: 11, f4: true, n: 1}]
  - group: Location of Phys. Inventory
    rows:
      - [{l: Plant, v: "1000", w: 6, f4: true}]
      - [{l: Storage Location, v: RM01, w: 6, f4: true}]
      - [{l: Special Stock, v: "", w: 3, f4: true, n: 2}]
  - group: Other Information
    rows:
      - [{cb: true, l: Posting Block, n: 3}, {cb: false, l: Freeze book invntory, n: 4}]
      - [{l: Phys. Inventory No., v: YE2026-RM01, w: 17, n: 5}]
      - [{l: Phys. Inventory Ref., v: "", w: 17}]
status: {k: S, t: ""}
notes:
  - "กำหนดปีบัญชีของเอกสาร `IKPF-GIDAT` ต้องลงส่วนต่างภายในปีนี้"
  - "ใส่ K หรือ E เมื่อนับ special stock ซึ่งต้องแยกเอกสารจากของปกติ"
  - "ห้ามรับจ่ายวัสดุในใบนี้จนกว่าจะคีย์ผลนับ `IKPF-SPERR`"
  - "ตรึงยอดในระบบไว้ใช้เทียบ `IKPF-XBUFI` ใช้เมื่อหยุดรับจ่ายของไม่ได้"
  - "ชื่อรอบนับ `IKPF-INVNU` ใส่ทุกครั้ง จะได้ดึงเอกสารทั้งรอบขึ้นมาพร้อมกันตอนคีย์และดูส่วนต่าง"
```

กด Enter แล้วกรอกวัสดุที่จะนับทีละแถว กด Save จะได้เลขเอกสารนับ ถ้าต้องนับทั้งคลังให้ใช้ `MI31` สร้างเอกสารทีละมาก

Posting Block กับ Freeze book inventory ใช้คนละสถานการณ์ ถ้าหยุดรับจ่ายระหว่างนับได้ ให้ติ๊ก Posting Block ใครรับจ่ายวัสดุตัวนั้นจะเจอ `M7 100` "Material & & & blocked due to a physical inventory" [@ds-m7] ถ้าหยุดไม่ได้ ให้ใช้ Freeze เอกสาร SAP ยกตัวอย่างว่า ระบบมี 100 นับได้ 90 แล้วมีของเข้าอีก 20 ก่อนคีย์ผลนับ ถ้า freeze ไว้ ส่วนต่างคือ 10 ถ้าไม่ freeze ระบบเอา 120 มาเทียบ ส่วนต่างจึงกลายเป็น 30 [@help-4561bd53]

```sapgui
caption: MI04 คีย์ผลนับ ช่อง ZC ใช้เมื่อนับแล้วไม่มีของ
tcode: MI04
title: "Enter Inventory Count: Collect. Processing"
menu: [Physical Inventory, Edit, Goto, Extras, Settings, System, Help]
apptb: [Previous Entry, Next Entry, Details]
body:
  - rows:
      - [{l: Phys. Inventory Doc., v: "100000045", w: 11, ro: true}, {l: Count date, v: 28.12.2026, w: 11, n: 1}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}, {l: Storage Location, v: RM01, w: 6, ro: true}]
  - table:
      cols: [{h: Itm, w: 5}, {h: Material, w: 17}, {h: Material Description, w: 22}, {h: Batch, w: 8}, {h: STy, w: 4}, {h: Quantity, w: 12, r: true}, {h: UnE, w: 5}, {h: ZC, w: 4}]
      rows:
        - ["1", RM-STEEL-001, Steel sheet 1.2 mm, "", {v: "1", n: 2}, "1,350", KG, {cb: false}]
        - ["2", TG-LOCK-001, Cabinet lock set, "", "1", "325", PC, {cb: false}]
        - ["3", PK-CARTON-001, Carton box cabinet, "", "1", "", PC, {cb: true, n: 3}]
notes:
  - "วันที่นับจริง กำหนดงวดที่จะลงส่วนต่าง"
  - "Stock type 1 คือ unrestricted, 2 quality inspection, 4 blocked วัสดุที่มีของหลายสถานะต้องนับแยกบรรทัด"
  - "นับแล้วไม่มีของ ให้ติ๊กช่องนี้ `ISEG-XNULL` ถ้าพิมพ์ 0 ระบบถือว่ายังไม่ได้นับ"
```

ถ้าปล่อยทั้งช่องจำนวนและ ZC ว่าง ระบบขึ้น `M7 410` "Enter count value or zero count indicator for item &" [@ds-m7] ที่ต้องมีช่อง ZC แยก เพราะเลขศูนย์ในช่องจำนวนแปลว่ายังไม่ได้นับ [@help-4861bd53] และถ้าใส่วันนับเป็นของเดือนก่อน ระบบจะเอายอดสิ้นเดือนก่อนมาเทียบ ไม่ใช่ยอดของวันนั้น [@help-e264bd53]

จากนั้นเปิด `MI20` ใส่ Plant กับเลขเอกสารนับ หรือใส่ชื่อรอบ YE2026-RM01 เพื่อดูทั้งรอบ แล้วกด Execute จะได้รายการส่วนต่างก่อนลงบัญชี

```sapgui
caption: MI20 รายการส่วนต่างของเอกสารนับ 100000045 ยอดในระบบยังไม่เปลี่ยน
tcode: MI20
title: List of Inventory Differences
menu: [List, Edit, Goto, Environment, Settings, System, Help]
apptb: [Change Count, Post Difference, List of Unposted Docs]
body:
  - table:
      cols: [{h: Phys.Inv.Doc, w: 11}, {h: Itm, w: 4}, {h: Material, w: 15}, {h: SLoc, w: 5}, {h: Book quantity, w: 10, r: true}, {h: Qty Counted, w: 10, r: true}, {h: Difference qty, w: 10, r: true}, {h: BUn, w: 4}, {h: Difference amt., w: 11, r: true}, {h: Crcy, w: 5}]
      rows:
        - {c: ["100000045", "1", RM-STEEL-001, RM01, {v: "1,380", n: 1}, "1,350", {v: "30-", n: 2}, KG, {v: "1,380.00-", n: 3}, THB], sel: true}
        - ["100000045", "2", TG-LOCK-001, RM01, "320", "325", "5", PC, "600.00", THB]
        - ["100000045", "3", PK-CARTON-001, RM01, "0", {v: "0", n: 4}, "0", PC, "0.00", THB]
status: {k: S, t: ""}
notes:
  - "ยอดในระบบ ณ ตอนที่คีย์ผลนับ `ISEG-BUCHM`"
  - "ลบแปลว่านับได้น้อยกว่าระบบ"
  - "ส่วนต่างคูณราคาปัจจุบัน ให้ไล่ดูจากยอดเงินมากก่อน"
  - "ติ๊ก ZC ไว้และในระบบก็เป็นศูนย์ จึงไม่มีอะไรให้ลงใน `MI07`"
```

บรรทัดไหนต่างมาก ให้หาสาเหตุใน `MB51` ก่อน แล้วสั่งนับใหม่ด้วย `MI11` เมื่อทุกบรรทัดอธิบายได้หรือยอมรับได้แล้วจึงลงส่วนต่างใน `MI07`

```sapgui
caption: MI07 ส่วนต่างเป็นเงิน ตรวจก่อนกด Post เพราะลงแล้วลบไม่ได้
tcode: MI07
title: "Post Inventory Difference: Overview"
menu: [Difference, Edit, Goto, Extras, Settings, System, Help]
apptb: [{t: Post, n: 5}, Select All, Deselect All, Details]
body:
  - rows:
      - [{l: Phys. Inventory Doc., v: "100000045", w: 11, ro: true}, {l: Posting Date, v: 28.12.2026, w: 11, ro: true, n: 1}]
  - table:
      cols: [{h: Itm, w: 5}, {h: Material, w: 17}, {h: STy, w: 4}, {h: Book quantity, w: 13, r: true}, {h: Qty Counted, w: 12, r: true}, {h: Difference qty, w: 13, r: true}, {h: BUn, w: 5}, {h: Difference amt., w: 14, r: true}, {h: Reas., w: 6}]
      rows:
        - {c: ["1", RM-STEEL-001, "1", "1,380", "1,350", "30-", KG, {v: "1,380.00-", n: 2}, {v: "0001", n: 4}], sel: true}
        - {c: ["2", TG-LOCK-001, "1", "320", "325", "5", PC, {v: "600.00", n: 3}, ""], sel: true}
status: {k: S, t: ""}
notes:
  - "งวดถูกกำหนดตั้งแต่ตอนนับ ลงได้ในงวดนั้น หรืองวดถัดไปถ้ายังเปิดให้ลงย้อน"
  - "ขาด 30 KG × 46.00 ระบบใช้ movement type 702"
  - "เกิน 5 PC × 120.00 ระบบใช้ movement type 701"
  - "เหตุผล `MSEG-GRUND` บริษัทตั้งรายการเองได้ใน customizing"
  - "ถ้าส่วนต่างเกินวงเงินที่ตั้งไว้ต่อเอกสารหรือต่อรายการ ระบบไม่ให้ลง ต้องให้คนที่วงเงินสูงกว่าเป็นคนกด"
```

ระบบคิดส่วนต่างเป็นเงินด้วยราคาปัจจุบันของวัสดุ ราคาต่อหน่วยจึงไม่เปลี่ยนเพราะการนับ ถ้าของขาด ระบบเครดิตบัญชีสต็อกและเดบิตค่าใช้จ่ายจากการตรวจนับ ถ้าของเกินก็ลงกลับข้าง [@help-6c61bd53] วงเงินที่แต่ละคนลงได้ตั้งที่ `OMJ2` แยกเป็นต่อเอกสารและต่อรายการ [@help-5161bd53] ส่วน movement type ระบบเลือกให้ คือ 701 กับ 702 สำหรับ unrestricted, 703 กับ 704 สำหรับ quality inspection และ 707 กับ 708 สำหรับ blocked [@help-96d7c353]

::: case นับเหล็กได้เกินระบบ 500 KG
คลังนับ RM-STEEL-001 ได้ 1,880 KG ระบบมี 1,380 ก่อนลง 701 ให้เปิด `MB51` ดูของที่รับในสัปดาห์นั้น กรณีนี้พบว่ารถเข้าเช้าวันนับ ของลงแล้วแต่ยังไม่มีใครทำ `MIGO` ถ้าลง 701 ไปก่อน พอรับ PO ตามหลัง สต็อกจะเกินจริง 500 KG และงบจะมีรายได้จากการตรวจนับที่ไม่จริง 23,000 บาท ทางที่ถูกคือลง GR ให้เสร็จก่อน แล้วสั่งนับใหม่ด้วย `MI11`
:::

## บัญชีที่เกิดจากการเคลื่อนไหวแต่ละแบบ

ตารางนี้ใช้ราคาเหล็กที่ 46.00 หลังรับ PO แต่ละแถวเป็นตัวอย่างแยกกัน รหัสต่อท้าย GBB เช่น INV และ VNG บอกว่าสต็อกลดเพราะอะไร ความหมายครบทุกตัวมีในเอกสาร SAP [@help-da2d9d3e] วิธีที่ระบบเลือกบัญชีอยู่ในบทที่ 11 และ 18

| เหตุการณ์ | MvT | เดบิต | เครดิต | จำนวนเงิน |
|---|---|---|---|---|
| รับเหล็ก 500 KG ตาม PO ราคา 48.00 | 101 | 1130100 RM | 2110900 GR/IR | 24,000 |
| เบิกเหล็ก 120 KG เข้าใบสั่งผลิตโครงตู้ 1000780 | 261 | 5110100 เบิกใช้ | 1130100 RM | 5,520 |
| เบิกตลับลูกปืน 4 ตลับให้แผนกซ่อมบำรุง | 201 | 5110100 เบิกใช้ | 1130600 อะไหล่ | 3,400 |
| รับตู้ 10 ตู้จากการผลิต | 101 | 1130300 FERT | 5210100 รับจากการผลิต | 10,000 |
| ส่งตู้ 5 ตู้ให้ลูกค้า | 601 | 5200100 ต้นทุนขาย | 1130300 FERT | 5,000 |
| ย้ายเหล็กจาก RM01 ไป SF01 | 311 | ไม่มี | ไม่มี | 0 |
| ปล่อย TG-LOCK-001 จาก QI | 321 | ไม่มี | ไม่มี | 0 |
| โอนตู้ 20 ตู้ไป plant 1100 ราคาเท่ากัน | 301 | 1130300 plant 1100 | 1130300 plant 1000 | 20,000 |
| ตัดเหล็กเป็นสนิมทิ้ง 10 KG | 551 | บัญชีของสูญเสีย (GBB-VNG) | 1130100 RM | 460 |
| นับขาด 30 KG | 702 | บัญชีส่วนต่างตรวจนับ (GBB-INV) | 1130100 RM | 1,380 |
| เบิกถุงมือ NV-GLOVE-001 ให้หน้างาน | 201 | ไม่มี | ไม่มี | 0 |

ถ้า `MIGO` ลงแล้วแต่ไม่มีเอกสารบัญชี ให้ดูก่อนว่าวัสดุมีมูลค่าไหม และการเคลื่อนไหวนั้นข้าม valuation area หรือไม่ วัสดุที่ไม่มีมูลค่ากับการโอนภายใน valuation area เดียวกันไม่มีเอกสารบัญชีเป็นปกติ

## Material document อยู่ในตารางไหน

Material document หนึ่งใบระบุด้วยเลขเอกสารกับปี [@help-1363bd53] ใน ECC ข้อมูลหัวใบอยู่ที่ `MKPF` รายการอยู่ที่ `MSEG` แล้วระบบไปปรับยอดใน `MARD`, `MARC` และ `MBEW` อีกที

| ฟิลด์ | เก็บอะไร |
|---|---|
| `MKPF-MBLNR`, `MKPF-MJAHR` | เลขเอกสารกับปี |
| `MKPF-BUDAT`, `MKPF-CPUDT` | วันที่ลงบัญชีกับวันที่คีย์จริง ถ้าต่างกันแปลว่าลงย้อนหลังหรือล่วงหน้า |
| `MKPF-XBLNR` | เลขใบส่งของ |
| `MKPF-USNAM` | คนทำ |
| `MSEG-BWART`, `MSEG-SHKZG` | movement type กับทิศทาง S คือของเข้า H คือของออก |
| `MSEG-MENGE`, `MSEG-ERFMG` | จำนวนใน Base Unit กับจำนวนในหน่วยที่คีย์ |
| `MSEG-DMBTR` | มูลค่าเป็นเงินบริษัท |
| `MSEG-EBELN`, `MSEG-AUFNR`, `MSEG-KOSTL`, `MSEG-RSNUM` | เลข PO, order, cost center และ reservation ที่อ้าง |
| `MSEG-UMWRK`, `MSEG-UMLGO`, `MSEG-UMMAT` | plant, storage location และวัสดุปลายทางเมื่อโอน |
| `MSEG-XAUTO` | บอกว่าเป็น item ที่ระบบสร้างเอง เช่น ฝั่งรับของ 301 |
| `MSEG-SMBLN` | เลขเอกสารเดิม เมื่อใบนี้เป็นใบกลับรายการ |

::: s4 S/4HANA: MATDOC แทน MKPF กับ MSEG และยอดคงเหลือไม่ได้ถูกเก็บแล้ว
- S/4HANA เก็บหัวและรายการของ material document รวมในตารางเดียวชื่อ `MATDOC` โปรแกรมเก่าที่อ่าน `MKPF`, `MSEG` ยังทำงานได้ผ่าน CDS compatibility view [@help-75bcb653]
- `MARD` กับ `MARC` เหลือเก็บเฉพาะข้อมูลหลัก ยอดที่เห็นตอน select คำนวณสดจากเอกสาร โดยใช้ตารางย่อ `MATDOC_EXTRACT` ช่วยให้เร็ว ทุกการเคลื่อนไหวจึงเป็นการเพิ่มแถวอย่างเดียว ไม่ต้องล็อกแถวเดิมเพื่อแก้ยอด [@help-33621672; @help-7a29ed56]
- คนใช้งานจึงติดล็อกน้อยลงเมื่อหลายคนรับจ่ายวัสดุตัวเดียวกันพร้อมกัน ส่วนคนเขียนโปรแกรมห้าม update `MARD-LABST` ตรง และถ้าต้องการแค่ข้อมูลหลักให้อ่าน view `V_MARD_MD` แทน จะไม่เสียเวลาคำนวณยอด [@help-33621672]
:::

## ทำไมระบบไม่ยอมให้ขยับของ

เมื่อ `MIGO` ขึ้นข้อความสีแดง ต้นเหตุมักอยู่ใน material master ไม่ได้อยู่ที่คนคีย์ ตารางนี้ไล่จากระดับกว้างไปแคบ ข้อความเป็นข้อความจริงใน message class M7 [@ds-m7]

| ตรวจอะไร | ฟิลด์ | ข้อความที่เจอ | แก้ที่ |
|---|---|---|---|
| เปิด plant นี้ไว้หรือยัง | แถว `MARC` | `M7 001` Check table &: entry & & & does not exist | `MM01` extend plant |
| Material Type คุมสต็อกหรือไม่ | ค่าตั้งของ Material Type แยกตาม valuation area | `M7 206` Material & not managed in stock on quantity basis | ใช้ PO แบบมี account assignment (บทที่ 3) |
| มีข้อมูลที่ storage location นี้ไหม | แถว `MARD` | `M7 503` No storage location data for & in & & | `MM01` ใส่ storage location หรือ `MMSC` เมื่อเพิ่มหลายที่ |
| มี Accounting ไหม | แถว `MBEW` | `M7 090` Accounting data not yet maintained for material & & | `MM01` เลือก Accounting 1 |
| มี valuation class ไหม | `MBEW-BKLAS` | `M7 232` Maintain the valuation class in the material master first | `MM02` Accounting 1 |
| ถูกสั่งลบไว้หรือไม่ | `MARC-LVORM`, `MARD-LVORM` | `M7 127` Material & & & flagged for deletion | `MM06` เอาเครื่องหมายออก |
| Status ห้ามขยับหรือไม่ | `MARC-MMSTA`, `MARA-MSTAE` | `M7 092` หรือข้อความตาม status ที่บริษัทตั้ง | ถามเจ้าของ status (บทที่ 15) |
| ต้องใส่ batch ไหม | `MARC-XCHPF` | `M7 041` Enter a batch | ใส่เลข batch หรือสร้างด้วย `MSC1N` |
| ต้องใส่วันผลิตหรือวันหมดอายุไหม | `MARA-MHDHB`, `MARA-MHDRZ` | `M7 217` Enter a date of production หรือ `M7 216` Enter shelf life expiration date | ใส่ตามวันที่พิมพ์บนกล่อง |
| ของพอไหม | `MARD-LABST`, `MARC-XMCNG` | `M7 021` Deficit of & & & & | ดู stock type อื่นใน `MMBE` |
| กำลังนับอยู่ไหม | `MARD-SPERR` | `M7 100` Material & & & blocked due to a physical inventory | รอให้คีย์ผลนับก่อน |
| งวดเปิดไหม | `MARV-LFMON` | `M7 053` Posting only possible in periods &1 and &2 in company code &3 | แก้ posting date หรือให้บัญชีเปิดงวด |

ระบบตรวจว่าของพอสองชั้น ชั้นแรกตรวจยอดใน stock type นั้น ทำเองเสมอและตั้งปิดเองไม่ได้ ถ้าขาดจะเป็น error ชั้นที่สองตรวจแบบ MRP ว่าของถูกจองให้งานอื่นแล้วหรือยัง ชั้นนี้เปิดด้วยช่อง Availability check ใน material master และตั้งได้ว่าจะแค่เตือนหรือห้าม [@help-8c64bd53] ถ้าไม่แน่ใจว่ายอดไหนขยับได้ ให้ดู Movable quantity ในรายละเอียดของรายการ ระบบแสดงเฉพาะยอดที่ movement type นั้นใช้ได้ [@help-8f64bd53]

### งวดกับการลงย้อนหลัง

คลังลงรายการได้สองงวด คืองวดปัจจุบันกับงวดก่อนหน้า งวดก่อนหน้าลงได้ต่อเมื่อเปิดไว้ใน `MMRV` (`MARV-XRUEM`) [@help-c2a92524] เมื่อเลื่อนงวดด้วย `MMPV` แล้ว งวดที่เก่ากว่านั้นลงไม่ได้อีก

สองงวดนี้เป็นของ MM ส่วน FI มีงวดของตัวเองใน `OB52` รายการที่ลงบัญชีต้องเปิดงวดไว้ทั้งสองฝั่ง ถ้า MM เปิดแต่ FI ปิด จะเจอ `F5 201` "Posting period & & is not open" [@ds-f5]

เมื่อลงย้อนหลัง ยอดของงวดก่อน (`MARD-VMLAB`) กับยอดปัจจุบันเปลี่ยนพร้อมกัน ตัวเลขของเดือนที่บัญชีสรุปไปแล้วจึงขยับ ถ้ารัน `MB5B` ของเดือนเดิมวันที่ 1 กับวันที่ 5 แล้วได้ไม่เท่ากัน สาเหตุที่พบบ่อยคือคลังลงย้อนโดยไม่ได้บอกบัญชี รายละเอียดการปิดงวดอยู่ในบทที่ 15

### ยอดติดลบ

ถ้าบริษัทเปิดให้สต็อกติดลบ (เงื่อนไขอยู่ในบทที่ 10) ยอดจะเป็นลบชั่วคราวระหว่างรอใบรับ ให้มีคนดึงรายการติดลบจาก `MB52` ทุกวันแล้วไล่แก้ สาเหตุที่พบบ่อยคือยังไม่ได้ทำ GR เบิกผิด storage location หรือ backflush (ระบบตัดวัตถุดิบเองตอนยืนยันการผลิต) ตัดตาม BOM ที่ใส่จำนวนเกินจริง ต้องแก้ให้หมดก่อนปิดเดือนและก่อนสร้างเอกสารนับ

::: check ก่อนบอกว่าสต็อกในระบบผิด
1. เปิด `MMBE` ดูทุก stock type รวมคอลัมน์ทางขวา ของอาจอยู่ใน quality inspection หรือ blocked
2. ดู special stock ของอาจผูกกับ sales order หรือ project หรืออยู่กับผู้รับจ้าง
3. ดู storage location อื่นใน plant เดียวกัน
4. เปิด `MB51` ย้อน 7 วัน ดูว่าของที่เพิ่งเข้ามีใบรับ 101 แล้วหรือยัง และมีใบเบิกที่คีย์หน่วยผิดหรือไม่
5. ดู in transfer ใน `MMBE` กับ `MB5T` ของอาจยังอยู่ระหว่างทาง
6. ถ้าครบห้าข้อแล้วยังไม่ตรง จึงเปิดเอกสารนับ
:::
