# Inventory Management: ของเข้า ของออก ของคงเหลือ

ทุกครั้งที่ของขยับ ระบบต้องมีเอกสารหนึ่งใบ ไม่มีเอกสารก็ไม่มีการเปลี่ยนยอด และเอกสารที่ลงแล้วแก้จำนวนหรือวัสดุไม่ได้ ถ้าผิดต้องกลับรายการแล้วลงใหม่ [@help-1363bd53; @help-4963bd53] เข้าใจข้อนี้แล้วงานคลังใน SAP เหลือคำถามแค่สามข้อ ใช้ movement type อะไร จากช่องไหนไปช่องไหน และบัญชีรับรู้หรือไม่

เลขบัญชี ราคา cost center และเลขเอกสารในบทนี้เป็นตัวอย่างของบริษัทไทยแคบิเนต ส่วนความหมายเต็มของ movement type ทุกตัวอยู่ในภาคผนวก C

ยอดเหล็กในบทนี้เป็นตัวอย่างแยกจากเส้นเวลาหลักของเล่ม เดือนธันวาคมมีแค่สองเหตุการณ์ คือรับ 500 KG ตาม PO กับเบิก 120 KG เข้าใบสั่งผลิตตัวอย่าง 1000780 เพื่อทำโครง 10 ตัว และยังไม่ลง invoice ราคาเฉลี่ยจึงอยู่ที่ 46.00 ตลอดบท

## Stock type: ของอยู่ในคลังแต่ใช้ได้ไม่เท่ากัน

ของกองเดียวกันใน storage location เดียวกันแยกเป็นหลายช่องตามว่าใช้ได้หรือยัง ช่องเหล่านี้เรียก stock type เบิกไปใช้ได้จาก unrestricted เท่านั้น ของใน quality inspection กับ blocked เอาออกได้แค่เพื่อสุ่มตรวจหรือทิ้ง [@help-d164bd53]

```flow
caption: เลข movement type บนเส้นคือกุญแจที่ย้ายของจากช่องหนึ่งไปอีกช่อง
gapX: 78
nodes:
  - {id: po, at: [0, 1], t: "ของจาก vendor", s: "อ้าง PO", k: start}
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

| Stock type | เก็บที่ | ของเรามีมูลค่าไหม | เบิกใช้ได้ไหม | เข้าด้วยอะไร |
|---|---|---|---|---|
| Unrestricted | `MARD-LABST` | มี | ได้ | 101, 321, 343 |
| Quality inspection | `MARD-INSME` | มี | ไม่ได้ | 101 ที่ stock type เป็น quality, 322 |
| Blocked | `MARD-SPEME` | มี | ไม่ได้ | 101 ที่ stock type เป็น blocked, 344, 350 |
| Restricted-use | `MARD-EINME` | มี | จำกัด | batch ที่ status เป็น restricted (บทที่ 21) |
| Returns | `MARD-RETME` | ไม่มี | ไม่ได้ | ลูกค้าคืนของผ่าน SD (บทที่ 20) |
| Stock in transfer ใน plant เดียวกัน | `MARD-UMLME` | มี | ไม่ได้ | 313 |
| Stock in transfer ข้าม plant | `MARC-UMLMC` | มี อยู่ในยอดของ plant ปลายทาง | ไม่ได้ | 303 |
| Stock in transit | `MARC-TRAME` | มี อยู่ในยอดของ plant ปลายทาง | ไม่ได้ | 641 หรือ 351 จาก stock transport order |
| GR blocked stock | ประวัติ PO `EKBE-WESBS` | ไม่มี | ไม่ได้ | 103 |

ความหมายของแต่ละช่อง และข้อที่ว่า returns กับ GR blocked stock ไม่มีมูลค่า เป็นไปตามเอกสาร SAP [@help-fc62bd53; @help-d663bd53] ถ้าวัสดุคุม batch ยอดชุดเดียวกันจะมีอีกชั้นที่ `MCHB` ฟิลด์ `MCHB-CLABS`, `MCHB-CINSM`, `MCHB-CSPEM`

สองคำที่คนใช้สลับกันคือ in transfer กับ in transit ตัวแรกมาจากการโอนสองขั้นที่คนคลังคีย์เองใน `MIGO` ตัวหลังมาจาก stock transport order ที่จัดซื้อเปิด [@help-fc62bd53] ออกด้วย 351 เมื่อไม่มี delivery [@help-0601b953] และ 641 เมื่อส่งผ่าน delivery [@help-0962bd53] ทั้งคู่ไม่อยู่ในใบตรวจนับ เพราะของอยู่บนรถ ถ้าค้างข้ามเดือนให้ไล่หา ไม่ใช่รอให้หายเอง

::: note GR blocked stock กับ blocked stock คนละเรื่อง
**Blocked stock** คือของเราแล้ว มีมูลค่าแล้ว แต่ห้ามใช้ ส่วน **GR blocked stock** คือของวางอยู่ที่ท่ารับแต่ยังไม่ยอมรับ เช่น ใบรับรองจาก vendor ยังไม่มา ระบบจดไว้ในประวัติ PO เท่านั้น ไม่เข้ายอดสต็อกและยังไม่ลงบัญชี [@help-d663bd53] เมื่อเอกสารครบค่อยใช้ 105 รับเข้าจริง
:::

## MIGO จอเดียวสำหรับทุกการเคลื่อนไหว

`MIGO` แบ่งจอเป็นสามส่วน บรรทัดบนสุดบอกว่าจะทำอะไรและอ้างอะไร ส่วนกลางเป็นหัวเอกสารกับรายการ ส่วนล่างเป็นรายละเอียดของรายการที่เลือก ก่อนพิมพ์อย่างอื่นให้ดูบรรทัดบนก่อนเสมอ เพราะค่าที่ใช้ครั้งก่อนจะค้างอยู่

```sapgui
caption: รับ RM-STEEL-001 จำนวน 500 KG ตาม PO 4500001234 ก่อนกด Post
tcode: MIGO
title: "Goods Receipt Purchase Order 4500001234 - MMUSER01"
menu: [Goods Receipt, Edit, Goto, Settings, System, Help]
apptb: [Show Overview, {t: Hold, n: 9}, {t: Check, n: 8}, Post, Help]
body:
  - rows:
      - [{v: Goods Receipt, w: 22, f4: true, n: 1}, {v: Purchase Order, w: 20, f4: true, n: 2}, {v: "4500001234", w: 12}, {v: "101", w: 5, f4: true, n: 3, d: GR goods receipt}]
  - group: General
    rows:
      - [{l: Document Date, v: 15.12.2026, w: 11, f4: true, n: 4}, {l: Delivery Note, v: DO-7781, w: 16, n: 6}]
      - [{l: Posting Date, v: 15.12.2026, w: 11, f4: true, n: 5}, {l: Vendor, v: Siam Steel Supply, w: 24, ro: true}]
      - [{l: HeaderText, v: "", w: 26}]
  - table:
      cols: [{h: Line, w: 5}, {h: Mat. Short Text, w: 22}, {h: OK, w: 4}, {h: Qty in UnE, w: 12, r: true}, {h: EUn, w: 5}, {h: SLoc, w: 14}, {h: Stock Type, w: 16}, {h: Plnt, w: 8}]
      rows:
        - {c: ["1", Steel sheet 1.2 mm, {cb: true, n: 7}, "500", KG, Raw materials, Unrestricted, Rayong], sel: true}
status: {k: S, t: Document is O.K.}
notes:
  - "**Action** จะทำอะไร: Goods Receipt, Goods Issue, Transfer Posting, Display, Cancellation, Return Delivery"
  - "**Reference** อ้างอะไร: Purchase Order, Order, Reservation, Material Document, Other"
  - "Movement type ที่ใช้เป็นค่าตั้งต้น ระบบเสนอตาม Action กับ Reference"
  - "วันที่บนใบส่งของ"
  - "วันที่ลงบัญชี กำหนดงวดที่ยอดเปลี่ยน `MKPF-BUDAT`"
  - "เลขใบส่งของของ vendor ใส่ให้ครบ ตอนตรวจ invoice ใช้ค้นและจับคู่ `MKPF-XBLNR`"
  - "ต้องติ๊กทุกบรรทัดที่รับจริง บรรทัดที่ไม่ติ๊กจะไม่ถูกบันทึก"
  - "ตรวจครบทุกอย่างโดยยังไม่บันทึก"
  - "พักไว้ก่อน ยังไม่กระทบยอด เรียกคืนจาก Overview"
```

ถ้ากด Post โดยไม่ติ๊ก OK เลย ระบบขึ้น `MIGO 007` "You have not flagged any items as OK" กด Check แล้วผ่านได้ `MIGO 026` "Document is O.K." [@ds-migo] เมื่อบันทึกจริงแถบล่างบอก `MIGO 012` "Material document 5000005678 posted" ให้จดเลขนี้ลงใบส่งของ เพราะการแก้ทุกอย่างหลังจากนี้เริ่มจากเลขเอกสาร

ส่วนล่างของจอมีรายละเอียดราย item แท็บที่ต้องดูทุกครั้งคือ Where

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
  - "เปลี่ยนเป็น Quality Inspection หรือ Blocked ได้ตรงนี้ เก็บที่ `MSEG-INSMK` ถ้า inspection setup ของวัสดุตั้งให้เข้า quality inspection (บทที่ 10) ระบบเลือกให้และเปลี่ยนไม่ได้"
  - "ต้องมีก่อนบันทึก ค่ามาจาก PO หรือจาก `MARC-LGFSB` ถ้าว่างเจอ `M7 039` Enter a storage location"
```

| แท็บ | เปิดดูเมื่อ |
|---|---|
| Material | ต้องใส่ batch หรือวันผลิต |
| Quantity | หน่วยที่นับไม่ตรงกับ PO จำนวนในใบส่งของไม่เท่าของที่นับได้ |
| Where | เลือก storage location, stock type |
| Purchase Order Data | ปิด PO item ด้วย delivery completed เมื่อ vendor จะไม่ส่งส่วนที่เหลือแล้ว |
| Account Assignment | ของรับแล้วใช้เลย ไม่เข้าสต็อก |

สิ่งที่เกิดหลังกด Post ครั้งเดียว ได้แก่ material document, accounting document ถ้าเกี่ยวกับบัญชี, ยอดสต็อก, มูลค่าสต็อก และประวัติใน PO [@help-1963bd53; @help-ac63bd53]

### ลงผิดแล้วแก้อย่างไร

ใน `MIGO` เลือก Cancellation กับ Material Document ใส่เลขเอกสารเดิม ระบบดึงรายการเดิมมาและใช้ movement type กลับรายการให้ (101 กลับด้วย 102) SAP แนะนำให้กลับโดยอ้างเอกสารเดิม เพราะระบบคัดลอกรายการให้และตามได้ว่าใบไหนกลับใบไหน เรื่องมูลค่าก็ต่างกันด้วย การเบิกและการโอนที่กลับโดยอ้างเอกสารเดิมใช้มูลค่าเดิม ส่วนการรับจาก PO หรือใบสั่งผลิตใช้มูลค่าจาก PO หรือใบสั่งนั้น ถ้าคีย์ 202 เองโดยไม่อ้าง ระบบคิดมูลค่าใหม่จากราคาวันนี้ [@help-4963bd53]

ตัวอย่างให้เห็นเงิน มีเหล็ก 1,500 KG ราคา 46.00 เบิก 100 KG ตัดค่าใช้จ่ายไป 4,600 วันต่อมา invoice เข้ามาแพงกว่า PO 500 บาท เงินก้อนนี้ลงบนของที่เหลือ 1,400 KG ราคาขยับเป็น 46.36 ถ้ากลับโดยอ้างเอกสารเดิม ค่าใช้จ่ายกลับมา 4,600 พอดี ถ้าคีย์ 202 เอง กลับมาราว 4,636 มีเศษ 36 บาทค้างใน cost center ให้คนตามหาตอนสิ้นเดือน

::: warn กลับ GR ไม่ได้เพราะ QA ตัดสินไปแล้ว
วัสดุที่เปิด QM เมื่อปล่อยของจาก inspection lot ไปบางส่วนแล้ว ระบบขึ้น `QA 046` "You cannot cancel GR, since inspection lot is already partly posted" [@ds-qa] ให้คืนของด้วย 122 จากช่องที่ของอยู่จริงแทน
:::

## Movement type ที่ใช้ทุกวัน

Movement type คือรหัสสามหลักที่บอกระบบครบในตัว ของเข้าหรือออก แตะ stock type ไหน ต้องกรอกอะไรเพิ่ม และจะไปหาบัญชีไหน [@help-1663bd53] ค่าตั้งอยู่ที่ `OMJJ` ตาราง `T156-BWART` เลขที่กลับรายการคือเลขเดิมบวกหนึ่งเกือบทุกตัว

| งาน | Movement type | ใน MIGO เลือก | เอกสารบัญชี |
|---|---|---|---|
| รับจาก PO | 101 / 102 | Goods Receipt, Purchase Order | มี |
| รับจาก production order | 101 / 102 | Goods Receipt, Order | มี |
| คืน vendor | 122 / 123 | Return Delivery, Material Document | มี |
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
S/4HANA ให้ใช้ `MIGO` เป็นตัวหลัก เอกสารเปรียบเทียบความสามารถของแอปวาง MIGO เป็นตัวที่ทำได้ครบทุก movement type ส่วนแอป Fiori แต่ละตัวทำได้เฉพาะงาน [@help-de29287f] T-code เก่า เช่น `MB01`, `MB1A`, `MB1B`, `MB1C`, `MB11`, `MB31`, `MBST` เอกสาร SAP ระบุว่าแทนด้วย MIGO แล้ว [@help-39000617] อย่าเขียนคู่มืองานใหม่บน T-code ชุดนี้ และใครมี batch input หรือ LSMW ที่บันทึกจากจอชุดนี้ต้องเขียนใหม่ด้วย BAPI (บทที่ 24) ส่วนตัวรายงาน `MB51`, `MB52`, `MB5B` ยังใช้ได้
:::

## โอนของ ทำไม 311 ไม่ลงบัญชีแต่ 301 ลง

มูลค่าสต็อกเก็บระดับ valuation area ซึ่งบริษัทนี้คือ plant ไม่ได้เก็บราย storage location ย้ายเหล็กจาก RM01 ไป SF01 ใน plant 1000 ยอดเงินรวมของ plant 1000 เท่าเดิม จึงไม่มีอะไรให้บัญชีบันทึก แต่ย้ายตู้จาก plant 1000 ไป 1100 เงินต้องออกจากกองหนึ่งไปอีกกองหนึ่ง ระบบจึงสร้างเอกสารบัญชี [@help-9e64bd53; @help-b664bd53]

```flow
caption: โอนข้าม plant แบบขั้นเดียวกับสองขั้น ต่างกันที่ระบบรู้หรือไม่ว่าของอยู่บนรถ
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
| เหมาะกับ | คลังติดกัน | ข้ามอาคาร | ปรับยอดด่วน | รถวิ่งข้ามวัน | งานประจำ มีการวางแผนและใบส่งของ |

มูลค่าที่โอนใช้ราคาของ plant ต้นทาง [@help-0262bd53] ถ้า plant ปลายทางมีราคาไม่เท่ากัน ผลขึ้นกับ price control ของปลายทาง เป็น `V` ส่วนต่างเข้าไปในสต็อกแล้วราคาเฉลี่ยขยับ เป็น `S` ส่วนต่างไปบัญชีรายได้หรือค่าใช้จ่ายจากการโอน ใช้ transaction key AUM ไม่ใช่ PRD [@help-a35eb653; @help-3695a190] สมมติ plant 1100 ตั้ง standard price ของ FG-CABINET-001 ไว้ 1,020 โอน 20 ตู้จาก plant 1000 ที่ราคา 1,000

| บัญชี | เดบิต | เครดิต |
|---|---|---|
| 1130300 สินค้าสำเร็จรูป plant 1100 | 20,400 | |
| 1130300 สินค้าสำเร็จรูป plant 1000 | | 20,000 |
| บัญชีผลต่างจากการโอน (key AUM) | | 400 |

ถ้าสอง plant อยู่คนละ company code ระบบสร้างเอกสารบัญชีสองใบแล้วพักยอดผ่านบัญชีระหว่างบริษัท [@help-c864bd53] ส่วนวัสดุที่เปิด split valuation โอนข้าม plant แบบสองขั้นไม่ได้ ต้องใช้ 301 หรือ stock transport order [@help-9e64bd53]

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
  - "301 ข้าม plant, 311 ข้าม storage location, 309 เปลี่ยนรหัสวัสดุ เปลี่ยนเลขแล้วช่องฝั่ง Dest เปลี่ยนตาม"
  - "ใส่ E, K หรือ Q เมื่อโอนของ special stock"
  - "FG-CABINET-001 ต้องมีข้อมูลระดับ plant 1100 และ Accounting ของ 1100 ก่อน"
  - "ใบเดียวจบ มีสอง item ออกจาก 1000 กับเข้า 1100"
```

ก่อนโอนครั้งแรกวัสดุต้องมีข้อมูลที่ plant ปลายทางแล้ว [@help-b964bd53] ถ้ายังไม่ extend ระบบขึ้น `M7 001` "Check table MARC: entry FG-CABINET-001 1100 does not exist" ถ้ามี `MARC` แต่ไม่มี Accounting ของปลายทางจะเป็น `M7 090` [@ds-m7] ส่วน storage location ระบบสร้างให้เองได้ถ้า customizing อนุญาต

ของเสียหายระหว่างทางตอนใช้ 303 ห้ามปล่อยยอดค้างใน stock in transfer ให้กลับ 303 แล้วตัดทิ้งที่ต้นทาง หรือรับ 305 เต็มจำนวนแล้วตัดทิ้งที่ปลายทาง [@help-bf64bd53] เลือกตามว่าใครเป็นคนรับผิดชอบความเสียหาย เพราะค่าใช้จ่ายจะไปตก plant นั้น

## Reservation จองของไว้ก่อนเบิก

Reservation คือใบขอเบิกล่วงหน้า หนึ่งใบมี movement type เดียวและบัญชีปลายทางเดียว [@help-ade0ba53] ใบที่เกิดเองจาก production order, maintenance order และ network ก็เป็น reservation ชนิดเดียวกัน เก็บที่ `RESB` เหมือนกัน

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
  - "ใส่จากจอแรกพร้อม base date และ plant ทั้งใบใช้ตัวเดียว"
  - "ช่องบังคับเปลี่ยนตาม movement type 261 จะถาม order แทน"
  - "ปล่อยว่างให้ระบบหาบัญชีเองตอนเบิก ถ้าใส่ไว้ ระบบใช้บัญชีนี้แทนการหาอัตโนมัติ"
  - "Movement allowed ไม่ติ๊กแล้วเบิกไม่ได้ `RESB-XWAOK`"
  - "Final issue เบิกครบแล้วหรือไม่เอาส่วนที่เหลือ `RESB-KZEAR`"
```

จองแล้วยอด unrestricted ไม่ลด ของยังนอนอยู่ที่เดิมและคนอื่นหยิบได้ถ้าไม่มี availability check ยอดที่ลดคือยอดที่ MRP เห็นว่าเหลือใช้ [@help-ade0ba53; @help-ff62bd53] ฝ่ายที่บอกว่า "จองไว้แล้วทำไมของหาย" จึงมักเข้าใจ reservation ผิดว่าเป็นการกันของ

ข้อยกเว้นอยู่ที่ลูกปืนตัวนี้พอดี วัสดุที่วางแผนแบบ `VB` ระบบแสดงใบจองใน `MD04` ให้เห็นแต่ไม่นำมาคิด [@help-b697b653] จองไว้ 4 ตลับจึงไม่ทำให้ซื้อเพิ่ม จนกว่าจะเบิกจริงแล้วสต็อกต่ำกว่าจุดสั่ง

| คำถาม | ดูที่ |
|---|---|
| เบิกไปแล้วเท่าไร | `RESB-ENMNG` เทียบกับที่ขอ `RESB-BDMNG` |
| ใบจองทั้งหมดของวัสดุ | `MB25` หรือ `MD04` |
| แก้ใบจอง | `MB22` |
| ล้างใบเก่า | `MBVR` ค่ามาตรฐานลบใบที่เลยวันต้องการมากกว่า 30 วัน และเปิดให้เบิกใบที่จะถึงใน 10 วัน [@help-5f64bd53] |

ถ้าไม่เคยรัน `MBVR` ใบจองเก่าหลายปีของวัสดุที่วางแผนแบบ `PD` จะถ่วง MRP ให้ซื้อของที่ไม่มีใครต้องการแล้ว เป็นงานล้างที่คุ้มที่สุดงานหนึ่งในคลังที่เปิดระบบมานาน

## Special stock ของที่มีเจ้าของหรือที่อยู่พิเศษ

ของบางกองอยู่ในคลังเราแต่ไม่ใช่ของเรา บางกองเป็นของเราแต่อยู่ที่อื่น ระบบแยกยอดออกจากสต็อกปกติด้วยตัวอักษรหนึ่งตัวที่ `MSEG-SOBKZ`

| ตัว | ชื่อ | ของใคร อยู่ที่ไหน | ตาราง (คีย์เพิ่ม) | เข้าอย่างไร | ออกอย่างไร |
|---|---|---|---|---|---|
| K | Vendor consignment | ของ vendor อยู่คลังเรา | `MKOL-LIFNR` | 101 K จาก PO item category K | เบิก 201 K แล้วเป็นหนี้ vendor หรือ 411 K โอนเป็นของเรา [@help-c361bd53] |
| O | ของที่ส่งให้ผู้รับจ้าง | ของเรา อยู่ที่ vendor | `MSLB-LIFNR` | 541 ส่งออกไป ไม่มีเอกสารบัญชี [@help-e361bd53] | 543 ตัดเองตอนรับงานจ้างทำ |
| E | Sales order stock | ของเรา ผูกกับ sales order | `MSKA-VBELN` | 101 E จาก PO หรือ production order | 601 E หรือ 411 E เข้าสต็อกกลาง [@help-6362bd53] |
| Q | Project stock | ของเรา ผูกกับ WBS | `MSPR-PSPNR` | 101 Q | 221 Q หรือ 411 Q เข้าสต็อกกลาง [@help-6662bd53] |
| W | Customer consignment | ของเรา อยู่ที่ลูกค้า | `MSKU-KUNNR` | 631 ผ่าน delivery | 633 เมื่อลูกค้าใช้ |
| V | Returnable packaging | พาเลต ลังของเรา อยู่ที่ลูกค้า | `MSKU-KUNNR` | 621 ผ่าน delivery | 622 เมื่อลูกค้าคืน |

ความหมายของ 541, 543, 621, 623, 631 และ 633 เป็นไปตามรายการ movement type ของ SAP [@help-8b7b5fe7] ถ้าลูกค้าเก็บพาเลตไว้และต้องคิดเงิน แถว V ออกด้วย 623 แทน 622

ตัว O, W, V อยู่นอกบริษัท ระบบจึงเก็บที่ระดับ plant ไม่มี storage location ส่วน K, E, Q อยู่ในคลังเราจึงเก็บถึง storage location และแยก unrestricted, quality inspection, blocked ได้ [@help-a061bd53; @help-a361bd53]

ก่อนบอกว่าของหายจาก `MB52` ให้ดูว่าหน้าเลือกเงื่อนไขติ๊ก Also Select Special Stocks ไว้หรือไม่ ไม่ติ๊กแล้วยอดพิเศษจะไม่ขึ้นเลย ยอดที่อยู่กับผู้รับจ้างดูที่ `MBLB` และ consignment จาก vendor ดูที่ `MB54`

## ดูยอดคงเหลือ

### MMBE วัสดุหนึ่งตัว ทุกที่เก็บ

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
  - "ยอดที่ถูกจองไว้ 120 KG มาจากใบสั่งผลิต 1000780 ทำโครง 10 ตัว ตัวละ 12 KG ยังไม่ถูกหักจาก unrestricted"
  - "PO 4500001234 รับครบแล้ว จึงไม่มีของค้างส่ง"
  - "ดับเบิลคลิกแถวหรือกดปุ่มนี้ เห็นทุก stock type รวม blocked, restricted, returns, in transfer"
```

`MMBE` แสดงทุก stock type และ special stock ของวัสดุตัวเดียวทุกระดับองค์กรในจอเดียว [@help-5863bd53] คอลัมน์แรก ๆ มีจำกัด ของที่หาไม่เจอมักอยู่ในคอลัมน์ทางขวาที่ต้องเลื่อนหรือเปลี่ยน display version ถ้าอยากรู้ว่าใช้ได้จริงกี่กิโลหลังหักที่จองและรวมที่กำลังจะเข้า ให้ไป `MD04` หรือ `CO09`

### MB52 ทั้งคลัง พร้อมมูลค่า

```sapgui
caption: ยอดทั้ง company code 1000 ณ ตอนที่รัน MB52 ดูย้อนหลังไม่ได้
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
        - [FG-CABINET-001, "1000", FG01, PC, "25", "25,000.00", "0", "0", "0"]
        - [FG-CABINET-001, "1100", FG01, PC, "20", "20,000.00", "0", "0", "0"]
        - [TG-LOCK-001, "1000", RM01, PC, "320", "38,400.00", "0", "0", "0"]
        - [NV-GLOVE-001, "1000", SP01, PAA, "80", {v: "0.00", n: 3}, "0", "0", "0"]
notes:
  - "จำนวน คูณ ราคาปัจจุบันใน `MBEW` ไม่ใช่ราคาตอนรับ"
  - "ของที่รอ QA ตัดสิน"
  - "UNBW คุมจำนวนแต่ไม่มีมูลค่า"
```

NS-PEN-001 ไม่อยู่ในรายงานนี้และจะไม่มีวันอยู่ เพราะ NLAG ไม่คุมสต็อก ซื้อเข้ามาก็ตัดเป็นค่าใช้จ่ายทันที ใครมาถามว่าปากกาเหลือกี่ด้าม SAP ตอบไม่ได้

### MB51 ใครทำอะไรกับของเมื่อไร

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
        - {c: [RM01, {v: "101", n: 1}, "", "5000005678", "1", 15.12.2026, "500", KG, "", MMUSER01], sel: true}
        - [RM01, "261", "", "4900000955", "1", 17.12.2026, {v: "120-", n: 2}, KG, "1000780", MMUSER01]
notes:
  - "ค้นด้วย movement type ได้ เช่น 551 เพื่อดูของที่ตัดทิ้งทั้งเดือน"
  - "เครื่องหมายลบอยู่ท้ายตัวเลขคือของออก ดับเบิลคลิกเปิดเอกสารใน MIGO"
```

### MB5B ยอด ณ วันที่ย้อนหลัง

```sapgui
caption: ยอดต้นงวด รับ จ่าย และปลายงวด 12/2026 แบบ valuated stock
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
  - "ระบบไม่ได้เก็บยอดรายวัน คำนวณย้อนจากเอกสารทุกใบ จึงช้าเมื่อเลือกกว้าง"
  - "120 KG ที่ราคาเฉลี่ย 46.00"
  - "ตัวเลขที่บัญชีเอาไปกระทบกับ G/L เลือก valuated stock ถ้าเลือก storage location stock จะเห็นแต่จำนวน"
```

| คำถาม | ใช้ |
|---|---|
| วัสดุนี้มีที่ไหนบ้าง | `MMBE` |
| ทั้งคลังมีอะไรเท่าไร มูลค่าเท่าไร ตอนนี้ | `MB52` |
| เมื่อวันที่ 30 เหลือเท่าไร | `MB5B` |
| ใครเบิกไป | `MB51` |
| ยอดสต็อกตรงกับ G/L ไหม | `MB5L` ควรรันทุกเดือนพร้อม `MB5K` [@help-5863bd53] |
| ของค้างบนรถจาก stock transport order | `MB5T` ส่วนที่ออกด้วย 303 ดูช่อง in transfer ใน `MMBE` |
| ใบรับที่ยังไม่มี invoice | `MB5S` |

## ตรวจนับสต็อก

ตรวจนับคือการบอกระบบว่าของจริงมีเท่าไร แล้วให้ระบบลงบัญชีส่วนต่าง เอกสารนับหนึ่งใบใช้กับ plant เดียว storage location เดียว และแยกใบของ special stock [@help-2461bd53]

```flow
caption: เส้นทางตรวจนับ จุดที่ต้องหยุดคิดคือก่อน MI07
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
  - "กำหนดปีบัญชีของเอกสาร `IKPF-GIDAT` ลงส่วนต่างต้องอยู่ในปีนี้"
  - "ใส่ K หรือ E เมื่อนับของพิเศษ แยกเอกสารจากของปกติ"
  - "ห้ามรับจ่ายวัสดุในใบนี้จนกว่าจะคีย์ผลนับ `IKPF-SPERR`"
  - "ล็อกยอดในระบบไว้ใช้เทียบ `IKPF-XBUFI` ใช้เมื่อหยุดจ่ายของไม่ได้"
  - "ใส่ชื่อรอบนับไว้เสมอ ใช้ดึงทั้งรอบขึ้นมาทีเดียวตอนคีย์และดูส่วนต่าง `IKPF-INVNU`"
```

Posting Block กับ Freeze book inventory แก้ปัญหาคนละแบบ ติ๊ก Posting Block แล้วใครรับจ่ายวัสดุตัวนั้นจะเจอ `M7 100` "Material & & & blocked due to a physical inventory" [@ds-m7] เหมาะกับการปิดคลังนับ ถ้าปิดไม่ได้ให้ใช้ freeze เอกสาร SAP ยกตัวอย่างว่ายอดระบบ 100 นับได้ 90 ระหว่างรอคีย์มีของเข้าอีก 20 ถ้า freeze ไว้ส่วนต่างคือ 10 ถ้าไม่ freeze ระบบเอา 120 มาเทียบ ส่วนต่างกลายเป็น 30 [@help-4561bd53]

```sapgui
caption: MI04 คีย์ผลนับ ช่อง ZC ใช้เมื่อนับแล้วไม่เหลือ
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
        - ["3", TG-LOCK-001, Cabinet lock set, "", "2", "50", PC, {cb: false}]
        - ["4", PK-CARTON-001, Carton box cabinet, "", "1", "", PC, {cb: true, n: 3}]
notes:
  - "วันที่นับจริง กำหนดงวดที่จะลงส่วนต่าง ใส่วันผิดเดือนแล้วยอดเทียบจะเป็นของสิ้นเดือนก่อน"
  - "Stock type 1 unrestricted, 2 quality inspection, 4 blocked นับแยกบรรทัด"
  - "นับแล้วเป็นศูนย์ต้องติ๊กช่องนี้ พิมพ์ 0 ระบบถือว่ายังไม่ได้นับ `ISEG-XNULL`"
```

ถ้าปล่อยทั้งช่องจำนวนและ ZC ว่าง ระบบขึ้น `M7 410` "Enter count value or zero count indicator for item &" [@ds-m7] ระบบถือว่าเลขศูนย์แปลว่ายังไม่ได้นับ จึงต้องมีช่อง ZC แยก [@help-4861bd53] และถ้าใส่วันนับเป็นของเดือนก่อน ระบบจะเอายอดสิ้นเดือนก่อนมาเทียบ ไม่ใช่ยอดของวันนั้น [@help-e264bd53]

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
  - "งวดถูกกำหนดตั้งแต่ตอนนับ ลงได้ในงวดนั้น หรือลงย้อนได้ถ้ายังเปิดให้ลงงวดก่อน"
  - "ขาด 30 KG คูณ 46.00 ใช้ movement type 702"
  - "เกิน 5 PC คูณ 120.00 ใช้ movement type 701"
  - "เหตุผล ตั้งรายการเองได้ใน customizing `MSEG-GRUND`"
  - "เกินวงเงินที่ตั้งไว้ต่อเอกสารหรือต่อรายการ ระบบไม่ให้ลง ต้องให้คนที่วงเงินสูงกว่าทำ"
```

ส่วนต่างคิดที่ราคาปัจจุบันของวัสดุ ราคาจึงไม่เปลี่ยนเพราะการนับ ของขาดเครดิตบัญชีสต็อกแล้วเดบิตบัญชีค่าใช้จ่ายจากการตรวจนับ ของเกินกลับด้าน [@help-6c61bd53] วงเงินที่แต่ละคนลงได้ตั้งที่ `OMJ2` แยกเป็นต่อเอกสารและต่อรายการ [@help-5161bd53] 701 กับ 702 ใช้กับ unrestricted ถ้าเป็น QI ใช้ 703, 704 ถ้าเป็น blocked ใช้ 707, 708 [@help-96d7c353]

::: case นับเจอเกิน 500 กิโลทั้งที่เพิ่งนับเมื่อเดือนก่อน
คลังนับ RM-STEEL-001 ได้ 1,880 KG ระบบมี 1,380 ก่อนลง 701 ให้เปิด `MB51` ดูของที่รับในสัปดาห์นั้น เจอว่ารถเข้าเช้าวันนับ ของลงแล้วแต่ยังไม่มีใครทำ `MIGO` ถ้าลง 701 ไปก่อน พอรับ PO ตามหลังสต็อกจะเบิ้ลอีก 500 KG และมีรายได้จากการตรวจนับปลอม 23,000 บาท ทางที่ถูกคือลง GR ให้จบ แล้วทำเอกสารนับใหม่ด้วย `MI11`
:::

## บัญชีที่เกิดจากการเคลื่อนไหวแต่ละแบบ

ตัวเลขต่อเนื่องกันทั้งเดือน ใช้ราคา RM-STEEL-001 ที่ 46.00 หลังรับ PO ความหมายของรหัสต่อท้าย GBB เช่น INV และ BSA มีในเอกสาร SAP [@help-da2d9d3e] วิธีที่ระบบเลือกบัญชีอยู่ในบทที่ 11 และ 18

| เหตุการณ์ | MvT | เดบิต | เครดิต | จำนวนเงิน |
|---|---|---|---|---|
| รับเหล็ก 500 KG ตาม PO ราคา 48.00 | 101 | 1130100 RM | 2110900 GR/IR | 24,000 |
| เบิกเหล็ก 120 KG เข้าใบสั่งผลิตโครงตู้ 1000780 | 261 | 5110100 เบิกใช้ | 1130100 RM | 5,520 |
| เบิกตลับลูกปืน 4 ตัวให้แผนกซ่อม | 201 | 5110100 เบิกใช้ | 1130600 อะไหล่ | 3,400 |
| รับตู้ 10 ตู้จากการผลิต | 101 | 1130300 FERT | 5210100 รับจากการผลิต | 10,000 |
| ส่งตู้ 5 ตู้ให้ลูกค้า | 601 | 5200100 ต้นทุนขาย | 1130300 FERT | 5,000 |
| ย้ายเหล็กจาก RM01 ไป SF01 | 311 | ไม่มี | ไม่มี | 0 |
| ปล่อย TG-LOCK-001 จาก QI | 321 | ไม่มี | ไม่มี | 0 |
| โอนตู้ 20 ตู้ไป plant 1100 ราคาเท่ากัน | 301 | 1130300 plant 1100 | 1130300 plant 1000 | 20,000 |
| ตัดเหล็กเป็นสนิมทิ้ง 10 KG | 551 | บัญชีของสูญเสีย (GBB-VNG) | 1130100 RM | 460 |
| นับขาด 30 KG | 702 | บัญชีส่วนต่างตรวจนับ (GBB-INV) | 1130100 RM | 1,380 |
| ส่งถุงมือ NV-GLOVE-001 ให้หน้างาน | 201 | ไม่มี | ไม่มี | 0 |

ข้อสังเกตที่ช่วยไล่ปัญหา ถ้า `MIGO` ลงแล้วเปิดเอกสารบัญชีไม่ได้ ให้ถามก่อนว่าวัสดุมีมูลค่าไหม และการเคลื่อนไหวนั้นข้าม valuation area หรือไม่ ก่อนจะสงสัยว่าระบบพัง

## Material document อยู่ในตารางไหน

Material document หนึ่งใบระบุด้วยเลขเอกสารกับปี [@help-1363bd53] ใน ECC หัวอยู่ `MKPF` รายการอยู่ `MSEG` แล้วระบบ update ยอดใน `MARD`, `MARC`, `MBEW` แยกอีกที

| ฟิลด์ | เก็บอะไร |
|---|---|
| `MKPF-MBLNR`, `MKPF-MJAHR` | เลขเอกสารกับปี |
| `MKPF-BUDAT`, `MKPF-CPUDT` | วันลงบัญชี กับวันที่คีย์จริง ต่างกันคือลงย้อนหลัง |
| `MKPF-XBLNR` | เลขใบส่งของ |
| `MKPF-USNAM` | คนทำ |
| `MSEG-BWART`, `MSEG-SHKZG` | movement type กับทิศทาง S เข้า H ออก |
| `MSEG-MENGE`, `MSEG-ERFMG` | จำนวนใน Base Unit กับจำนวนในหน่วยที่คีย์ |
| `MSEG-DMBTR` | มูลค่าเป็นเงินบริษัท |
| `MSEG-EBELN`, `MSEG-AUFNR`, `MSEG-KOSTL`, `MSEG-RSNUM` | อ้าง PO, order, cost center, reservation |
| `MSEG-UMWRK`, `MSEG-UMLGO`, `MSEG-UMMAT` | ปลายทางเมื่อโอน |
| `MSEG-XAUTO` | item ที่ระบบสร้างเอง เช่น ฝั่งรับของ 301 |
| `MSEG-SMBLN` | กลับเอกสารใบไหน |

::: s4 MATDOC แทน MKPF กับ MSEG และยอดคงเหลือไม่ได้ถูกเก็บแล้ว
- S/4HANA เก็บหัวและรายการของ material document รวมในตารางเดียวชื่อ `MATDOC` โปรแกรมเก่าที่อ่าน `MKPF`, `MSEG` ยังทำงานได้ผ่าน CDS compatibility view [@help-75bcb653]
- `MARD` กับ `MARC` เหลือเก็บเฉพาะข้อมูลหลัก ยอดที่เห็นตอน select คำนวณสดจากเอกสาร โดยใช้ตารางย่อ `MATDOC_EXTRACT` ช่วยให้เร็ว ทุกการเคลื่อนไหวจึงเป็นการเพิ่มแถวอย่างเดียว ไม่ต้องแย่งกัน update ยอดแถวเดิม [@help-33621672; @help-7a29ed56]
- ผลกับคนใช้คือรับจ่ายวัสดุตัวเดียวกันพร้อมกันหลายคนติดล็อกน้อยลง ส่วนผลกับคนเขียนโปรแกรมคือห้าม update `MARD-LABST` ตรง และถ้าต้องการแค่ข้อมูลหลักให้อ่าน view `V_MARD_MD` แทน จะไม่เสียเวลาคำนวณยอด [@help-33621672]
:::

## ทำไมระบบไม่ยอมให้ขยับของ

เมื่อ `MIGO` ขึ้นสีแดง ปัญหามักอยู่ใน material master ไม่ใช่ที่คนคีย์ ตารางนี้ไล่จากระดับกว้างไปแคบ ข้อความเป็นข้อความจริงใน class M7 [@ds-m7]

| ตรวจอะไร | ฟิลด์ | ข้อความที่เจอ | แก้ที่ |
|---|---|---|---|
| เปิด plant นี้ไว้หรือยัง | แถว `MARC` | `M7 001` Check table &: entry & & & does not exist | `MM01` extend plant |
| Material type คุมสต็อกหรือไม่ | ค่าของ material type ราย valuation area | `M7 206` Material & not managed in stock on quantity basis | ใช้ PO แบบมี account assignment (บทที่ 3) |
| มีแถว storage location ไหม | แถว `MARD` | `M7 503` No storage location data for & in & & | `MMSC` |
| มี Accounting ไหม | แถว `MBEW` | `M7 090` Accounting data not yet maintained for material & & | `MM01` เลือก Accounting 1 |
| มี valuation class ไหม | `MBEW-BKLAS` | `M7 232` Maintain the valuation class in the material master first | `MM02` Accounting 1 |
| ถูกสั่งลบไว้หรือไม่ | `MARC-LVORM`, `MARD-LVORM` | `M7 127` Material & & & flagged for deletion | `MM06` เอาเครื่องหมายออก |
| Status ห้ามขยับหรือไม่ | `MARC-MMSTA`, `MARA-MSTAE` | ข้อความตาม status ที่บริษัทตั้ง | เจ้าของ status (บทที่ 15) |
| ต้องใส่ batch ไหม | `MARC-XCHPF` | `M7 041` Enter a batch | ใส่หรือสร้างด้วย `MSC1N` |
| ต้องใส่วันผลิตหรือวันหมดอายุไหม | `MARA-MHDHB`, `MARA-MHDRZ` | `M7 217` Enter a date of production, `M7 216` | ดูจากกล่อง |
| ของพอไหม | `MARD-LABST`, `MARC-XMCNG` | `M7 021` Deficit of & & & & | ดู stock type อื่นใน `MMBE` |
| กำลังนับอยู่ไหม | `MARD-SPERR` | `M7 100` | รอคีย์ผลนับ |
| งวดเปิดไหม | `MARV-LFMON` | `M7 053` Posting only possible in periods &1 and &2 in company code &3 | แก้ posting date หรือให้บัญชีเปิดงวด |

เรื่องของไม่พอมีสองชั้น ชั้นแรกเช็กยอดใน stock type นั้น ระบบทำเองเสมอ ปิดไม่ได้ ขาดคือ error ชั้นที่สองเช็กแบบ MRP ว่าของถูกจองให้คนอื่นหรือยัง ชั้นนี้เปิดด้วย availability check ใน material master และตั้งได้ว่าจะเตือนหรือห้าม [@help-8c64bd53] ถ้าสงสัยว่ายอดไหนขยับได้จริงให้ใช้ Movable quantity ในรายละเอียดของรายการ ระบบแสดงเฉพาะยอดที่ movement type นั้นใช้ได้ [@help-8f64bd53]

### งวดกับการลงย้อนหลัง

คลังลงได้สองงวด งวดปัจจุบันกับงวดก่อนหน้า และงวดก่อนหน้าลงได้ต่อเมื่อเปิดเครื่องหมายไว้ใน `MMRV` เก็บที่ `MARV-XRUEM` [@help-c2a92524] พอเลื่อนงวดด้วย `MMPV` แล้ว งวดที่ห่างเกินหนึ่งงวดลงไม่ได้อีก ไม่มีทางลัด

สองงวดนี้เป็นของ MM ส่วน FI มีงวดของตัวเองใน `OB52` การเคลื่อนไหวที่ลงบัญชีต้องผ่านทั้งสองด่าน ผ่าน MM แต่ติด FI จะเจอ `F5 201` "Posting period & & is not open" [@ds-f5]

ลงย้อนแล้วเกิดอะไร ยอดงวดก่อน (`MARD-VMLAB`) กับยอดปัจจุบันเปลี่ยนพร้อมกัน งบเดือนที่บัญชีปิดไปแล้วจึงขยับ คลังที่ลงย้อนโดยไม่บอกบัญชีคือสาเหตุอันดับต้นที่ `MB5B` ที่รันวันที่ 1 กับวันที่ 5 ได้ตัวเลขไม่เท่ากัน รายละเอียดการปิดงวดอยู่ในบทที่ 15

### ยอดติดลบ

ถ้าเปิดให้ติดลบไว้ตามเงื่อนไขในบทที่ 10 ยอดจะเป็นลบชั่วคราวระหว่างรอใบรับ ให้มีคนดึงรายการติดลบทุกวันจาก `MB52` แล้วไล่ทีละตัว ส่วนมากเจอหนึ่งในสามสาเหตุ ยังไม่ได้ทำ GR, เบิกผิด storage location หรือ backflush ตามสูตรที่ BOM ใส่จำนวนเกินจริง ต้องเคลียร์ให้หมดก่อนปิดเดือนและก่อนทำเอกสารนับ

::: check ก่อนบอกว่าสต็อกในระบบผิด
1. เปิด `MMBE` ดูทุก stock type รวมคอลัมน์ทางขวา ของอาจอยู่ใน QI หรือ blocked
2. ดู special stock ของอาจผูกกับ sales order, project หรืออยู่กับผู้รับจ้าง
3. ดู storage location อื่นใน plant เดียวกัน
4. `MB51` ย้อน 7 วัน หา 101 ที่ยังไม่ลง และการเบิกที่คีย์หน่วยผิด
5. ดู in transfer ใน `MMBE` กับ `MB5T` ของอาจยังอยู่ระหว่างทาง
6. ถ้าครบห้าข้อแล้วยังไม่ตรง ค่อยเปิดเอกสารนับ
:::
