# Procure-to-Pay: จาก MM01 ถึงจ่ายเงิน

บทนี้ตามเหล็ก 500 KG หนึ่งงวดตั้งแต่ใบขอซื้อจนเงินออกจากธนาคาร ทุกขั้นตอบคำถามเดียวกันสี่ข้อ คือใครทำ ระบบหยิบค่าไหนจาก material master เขียนลงตารางอะไร และลงบัญชีอย่างไร เมื่อเอกสารมีค่าแปลก ๆ จะได้ย้อนไปหาช่องที่กรอกผิดใน MM01 ได้ถูกจอ

G/L account, เลขเอกสาร, tax code และราคาในบทนี้เป็นตัวเลขสมมติ ภาษีซื้อคิด 7% โรงงานใช้ info record และ Purchasing view ตามที่ตั้งไว้ในบทที่ 7

## เส้นทางทั้งเส้น

```flow
caption: การซื้อหนึ่งรอบของ RM-STEEL-001 พร้อมเลขเอกสาร
nodes:
  - {id: mm, at: [0, 0], t: MM01, s: "RM-STEEL-001 พร้อมใช้", k: start}
  - {id: pr, at: [1, 0], t: "PR 10000123", s: "ME51N หรือ MRP", k: doc}
  - {id: po, at: [2, 0], t: "PO 4500001234", s: "ME21N 0.500 TO", k: doc}
  - {id: gr, at: [3, 0], t: "GR 5000005678", s: "MIGO 101 รับ 500 KG", k: sap}
  - {id: iv, at: [3, 1], t: "Invoice 5105601234", s: "MIRO 26,215 รวมภาษี", k: fi}
  - {id: op, at: [2, 1], t: "เจ้าหนี้ค้างจ่าย", s: "ครบกำหนด 30.12.2026", k: fi}
  - {id: pay, at: [1, 1], t: "F110", s: "จ่ายและล้างยอด", k: fi}
  - {id: end, at: [0, 1], t: "จบรอบ", s: "GR/IR = 0 เจ้าหนี้ = 0", k: proc}
edges:
  - [mm, pr]
  - [pr, po, อนุมัติ]
  - [po, gr, ของมา]
  - [gr, iv, บิลมา, {o: b, i: t}]
  - [iv, op, ตั้งหนี้, {o: l, i: r}]
  - [op, pay, ถึงกำหนด, {o: l, i: r}]
  - [pay, end, "", {o: l, i: r}]
```

| ขั้น | T-code | ใครทำ | ตารางหลัก | ลงบัญชีไหม |
|---|---|---|---|---|
| ขอซื้อ | `ME51N` หรือ MRP | ผู้ขอ หรือฝ่ายวางแผน | `EBAN`, `EBKN` | ไม่ลง |
| อนุมัติ | `ME54N`, `ME29N` | หัวหน้าตามวงเงิน | `EBAN`, `EKKO` | ไม่ลง |
| สั่งซื้อ | `ME21N` | ผู้ซื้อ | `EKKO`, `EKPO`, `EKET`, `EKKN` | ไม่ลง (มีแต่ยอดผูกพันถ้าซื้อเข้าหน่วยงาน) |
| รับของ | `MIGO` | คลัง | `MKPF`, `MSEG`, `EKBE`, `BKPF`, `BSEG` | ลง สต็อกกับ GR/IR |
| ตรวจบิล | `MIRO` | บัญชีเจ้าหนี้ | `RBKP`, `RSEG`, `EKBE`, `BKPF`, `BSEG` | ลง GR/IR กับเจ้าหนี้ |
| จ่ายเงิน | `F110` หรือ F-53 | การเงิน | `BKPF`, `BSEG`, `REGUH`, `REGUP` | ลง เจ้าหนี้กับธนาคาร |

PR กับ PO เป็นสัญญา ยังไม่ใช่บัญชี ตัวเลขแรกในงบเกิดตอนรับของ ดังนั้นถ้าคลังรับของช้าไปหนึ่งเดือน สต็อกกับเจ้าหนี้ในงบก็ช้าไปหนึ่งเดือนด้วย

## ค่าจาก material master ไปอยู่ตรงไหน

```flow
caption: view ไหนป้อนเอกสารไหน
nodes:
  - {id: mrp, at: [0, 0], t: "MRP 1, MRP 2", s: MARC, k: table, fields: ["DISMM, DISPO", "BSTRF, DISLS", "PLIFZ, WEBAZ"]}
  - {id: pur, at: [0, 1], t: Purchasing, s: "MARA, MARC", k: table, fields: ["EKGRP Purch. Group", "BSTME Order Unit", "KORDB Source list"]}
  - {id: sto, at: [0, 2], t: "Storage, QM", s: "MARC, MARD", k: table, fields: ["XCHPF Batch", "INSMK Insp. stock", "LGORT Stor. Loc."]}
  - {id: pr, at: [1, 0], t: PR, s: EBAN, k: doc}
  - {id: po, at: [1, 1], t: PO, s: "EKKO, EKPO, EKET", k: doc}
  - {id: gr, at: [1, 2], t: "Goods receipt", s: "MKPF, MSEG", k: sap}
  - {id: iv, at: [1, 3], t: Invoice, s: "RBKP, RSEG", k: fi}
  - {id: ir, at: [2, 1], t: Info record, s: "EINA, EINE", k: table, fields: ["NETPR ราคา", "UEBTO, UNTTO", "MWSKZ Tax code"]}
  - {id: acc, at: [2, 2], t: Accounting 1, s: MBEW, k: table, fields: ["BKLAS Val. Class", "VPRSV Price Control", "VERPR, STPRS"]}
edges:
  - [mrp, pr, จำนวน วันที่]
  - [pur, po, ค่าตั้งต้น]
  - [sto, gr, ที่เก็บ]
  - [pr, po, "", {o: b, i: t}]
  - [po, gr, "", {o: b, i: t}]
  - [gr, iv, "", {o: b, i: t}]
  - [ir, po, ราคา, {o: l, i: r}]
  - [acc, gr, บัญชี, {o: l, i: r}]
  - [acc, iv, ผลต่าง, {o: b, i: r}]
```

ราคาใน Accounting 1 ไม่เคยไปถึง PO ราคาซื้อมาจาก info record หรือที่ผู้ซื้อพิมพ์ Accounting 1 ทำงานตอนรับของกับตอนบิลมา โดย Valuation Class เลือกบัญชีสต็อก และ Price Control ตัดสินว่าส่วนต่างราคาจะเข้าสต็อกหรือเข้าบัญชีผลต่าง

## ขั้นที่ 1 ใบขอซื้อ ME51N

```sapgui
caption: ME51N ใบขอซื้อเหล็ก 500 KG
tcode: ME51N
title: Create Purchase Requisition
menu: [Purchase Requisition, Edit, Goto, Environment, System, Help]
apptb: [Document Overview On, Hold, Check, Personal Setting]
body:
  - rows:
      - [{v: NB Purchase requisition, w: 26, f4: true, n: 1}, {l: "Purch. Requisition", v: "", w: 12, ro: true}, {cb: true, l: Source Determination, n: 2}]
  - table:
      cols: [{h: Item, w: 5}, {h: A, w: 3}, {h: I, w: 3}, {h: Material, w: 14}, {h: Short Text, w: 19}, {h: Quantity, w: 9, r: true}, {h: Unit, w: 5}, {h: Deliv. Date, w: 11}, {h: Matl Group, w: 9}, {h: Plant, w: 6}, {h: PGr, w: 5}]
      rows:
        - {c: ["10", {v: "", n: 3}, "", RM-STEEL-001, Steel sheet 1.2 mm, "500", {v: KG, n: 4}, 15.12.2026, RM01, "1000", {v: "101", n: 5}], sel: true}
  - group: "Item 10: Valuation"
    rows:
      - [{l: Valuation Price, v: "45.00", w: 11, d: THB, n: 6}, {l: "per", v: "1", w: 5, d: KG}]
      - [{cb: true, l: Goods Receipt}, {cb: true, l: Invoice Receipt}]
status: {k: S, t: Purchase requisition number 10000123 created}
notes:
  - "Document type `EBAN-BSART` NB คือใบขอซื้อปกติ"
  - "ติ๊กแล้วระบบหาผู้ขายจาก quota, source list, info record ให้"
  - "Account assignment ว่าง = ซื้อเข้าสต็อก ใส่ K = ซื้อเข้าหน่วยงาน"
  - "ตัวอย่างนี้ขอเป็น Base Unit KG ใส่หน่วยอื่นที่มีตัวคูณใน material master ก็ได้"
  - "Purchasing Group จาก `MARC-EKGRP`"
  - "ราคาประมาณจาก `MBEW` ใช้คิดวงเงินอนุมัติ ไม่ใช่ราคาที่จะซื้อ"
```

ข้อความหลังบันทึกคือ `06 402` "Purchase requisition number & created" ถ้า PR มาจาก MRP ช่อง `EBAN-ESTKZ` จะเป็น B จำนวนถูกปัดตาม rounding value 500 ใน MRP 1 แล้ว และวันที่คิดย้อนจากวันที่ต้องใช้ด้วย Planned Delivery Time 14 วันกับ GR Processing Time 1 วัน (บทที่ 8)

| ช่องใน PR | มาจาก view | ฟิลด์ต้นทาง | เก็บที่ |
|---|---|---|---|
| Short Text | Basic Data 1 | `MAKT-MAKTX` | `EBAN-TXZ01` |
| Matl Group | Basic Data 1 | `MARA-MATKL` | `EBAN-MATKL` |
| PGr | Purchasing | `MARC-EKGRP` | `EBAN-EKGRP` |
| MRP Controller | MRP 1 | `MARC-DISPO` | `EBAN-DISPO` |
| GR Processing Time | Purchasing, MRP 2 | `MARC-WEBAZ` | `EBAN-WEBAZ` |
| Valuation Price | Accounting 1 | `MBEW-VERPR` หรือ `MBEW-STPRS` | `EBAN-PREIS` |

แถวสุดท้ายมีผลมากกว่าที่คิด ถ้าบัญชีใส่ราคาใน Accounting 1 เป็น 45.00 ต่อ 1,000 KG แทนที่จะเป็นต่อ 1 KG มูลค่า PR จะเล็กลงพันเท่า และหลุดสายอนุมัติไปเงียบ ๆ

### Release strategy แบบย่อ

Release strategy คือการกำหนดว่าใบแบบไหนต้องให้ใครอนุมัติ ตามเงื่อนไข เช่นวงเงิน plant หรือ material group ใบที่ไม่เข้าเงื่อนไขใดเลยถือว่าอนุมัติแล้วโดยอัตโนมัติ [@help-3880b653] แต่ละ strategy มีได้ไม่เกินแปด release code [@help-3b80b653]

- PR อนุมัติเป็นรายการหรือทั้งใบก็ได้ ส่วน PO, contract, scheduling agreement และ RFQ อนุมัติได้ทั้งใบเท่านั้น [@help-3580b653]
- PR ที่ยังไม่อนุมัติจะเปิดเป็น PO ไม่ได้ ส่วน PO ที่ยังไม่อนุมัติจะยังส่งให้ผู้ขายไม่ได้ ควบคุมด้วย release indicator [@help-3e80b653]
- เงื่อนไขของ PO ใช้มูลค่าสุทธิ (`CEKKO-GNETW`) ส่วน PR รายรายการใช้มูลค่ารายการ (`CEBAN-GSWRT`)

แก้จำนวนหรือราคาหลังอนุมัติแล้วสายอนุมัติอาจเริ่มใหม่ ขึ้นกับ customizing ของ release indicator ผู้อนุมัติใช้ `ME54N` ทีละใบหรือ `ME55` ทีละกองสำหรับ PR และ `ME29N` หรือ `ME28` สำหรับ PO

::: s4 Flexible workflow
S/4HANA มี flexible workflow ให้เลือกใช้แทน release strategy ตั้งเงื่อนไขและผู้อนุมัติในแอป Manage Workflows ผู้อนุมัติกดใน My Inbox ถ้าเปิดใช้แล้วยังไม่ได้สร้าง workflow เลย PO ทุกใบจะถูกอนุมัติเองทั้งหมด [@help-b33a97f3] ตรวจข้อนี้ก่อน go-live ทุกครั้ง ส่วน release strategy แบบเดิมยังมีในเอกสารของ S/4HANA on-premise
:::

## ขั้นที่ 2 ใบสั่งซื้อ ME21N

ผู้ซื้อเปิด `ME21N` ลาก PR จาก Document Overview มาใส่ หรือรวม PR หลายใบด้วย `ME57` หน่วยเปลี่ยนจาก KG เป็น TO ตรงนี้ เพราะ info record สั่งเป็นตัน

```sapgui
caption: ME21N ใบสั่งซื้อ 0.500 ตัน กับ tab Delivery ของรายการ 10
tcode: ME21N
title: Create Purchase Order
menu: [Purchase Order, Edit, Goto, Environment, System, Help]
apptb: [Document Overview On, Hold, Check, Print Preview, Messages]
body:
  - rows:
      - [{v: NB Standard PO, w: 16, f4: true}, {l: Vendor, v: "100001 Siam Steel Supply", w: 26, f4: true, short: true, n: 1}, {l: Doc. Date, v: 01.12.2026, w: 12, short: true}]
      - [{l: Purch. Org., v: "1000", w: 6, f4: true}, {l: Purch. Group, v: "101", w: 5, f4: true, short: true}, {l: Company Code, v: "1000", w: 6, f4: true, short: true}]
  - table:
      cols: [{h: Itm, w: 4}, {h: A, w: 3}, {h: I, w: 3}, {h: Material, w: 13}, {h: PO Quantity, w: 9, r: true}, {h: OUn, w: 5}, {h: Deliv. Date, w: 11}, {h: Net Price, w: 11, r: true}, {h: Curr, w: 5}, {h: Per, w: 4}, {h: OPU, w: 5}, {h: Plant, w: 6}, {h: SLoc, w: 5}]
      rows:
        - {c: ["10", "", "", RM-STEEL-001, "0.500", {v: TO, n: 2}, 15.12.2026, {v: "48,000.00", n: 3}, THB, "1", TO, "1000", RM01], sel: true}
  - group: "Item 10: Delivery"
    rows:
      - [{l: Overdeliv. Tol., v: "5.0", w: 6, d: "%", n: 4}, {l: Stock Type, v: Unrestricted use, w: 18, f4: true, n: 5}]
      - [{l: Underdel. Tol., v: "10.0", w: 6, d: "%"}, {l: GR Proc. Time, v: "1", w: 4, d: days}]
      - [{cb: false, l: Unlimited}, {cb: true, l: Goods Receipt, n: 6}, {cb: false, l: GR Non-Valuated}, {cb: false, l: Deliv. Compl.}]
  - group: "Item 10: Invoice"
    rows:
      - [{cb: true, l: Inv. Receipt}, {cb: true, l: "GR-Bsd IV", n: 7}, {cb: false, l: Final Invoice}, {l: Tax Code, v: V7, w: 4, f4: true, short: true, n: 8}]
status: {k: S, t: Standard PO created under the number 4500001234}
notes:
  - "`EKKO-LIFNR` ผู้ขายกำหนดสกุลเงินและ payment terms ของใบ"
  - "`EKPO-MEINS` หน่วยสั่งซื้อ ตัวคูณเก็บที่ `EKPO-UMREZ` กับ `EKPO-UMREN`"
  - "`EKPO-NETPR` จาก info record ไม่ใช่จาก Accounting view"
  - "`EKPO-UEBTO` ค่าจาก purchasing value key ผ่าน info record"
  - "`EKPO-INSMK` ตั้งต้นจาก Post to insp. stock"
  - "`EKPO-WEPOS` ถ้าไม่ติ๊ก รายการนี้รับของไม่ได้"
  - "`EKPO-WEBRE` บิลจับคู่กับใบรับเป็นราย ๆ"
  - "`EKPO-MWSKZ` MIRO หยิบรหัสนี้ไปใช้"
```

บันทึกแล้วได้ `06 017` "& created under the number &" ข้อมูลหัวใบอยู่ที่ `EKKO` รายการอยู่ที่ `EKPO` วันส่งกับจำนวนรายงวดอยู่ที่ `EKET` (`EKET-EINDT`, `EKET-MENGE`) เมื่อรับของแล้ว `EKET-WEMNG` จะเพิ่ม ยอดค้างรับจึงคิดจาก `EKET-MENGE` ลบ `EKET-WEMNG` เลข PR ต้นทางอยู่ที่ `EKPO-BANFN` กับ `EKPO-BNFPO` ส่วนฝั่ง PR ระบบเพิ่ม `EBAN-BSMNG` จำนวนที่สั่งแล้ว ครบเมื่อไร PR ก็ปิด

| ระบบอ่านจาก material master | ฟิลด์ | ใช้ทำอะไรใน PO |
|---|---|---|
| Purchasing: Order Unit | `MARA-BSTME` | หน่วยสั่งซื้อ ถ้าไม่มี info record |
| Purchasing: Purch. value key | `MARA-EKWSL` | tolerance กับรอบทวง ส่งผ่าน info record |
| Purchasing: Source list | `MARC-KORDB` | ติ๊กแล้วสั่งได้เฉพาะผู้ขายใน source list |
| Purchasing: Post to insp. stock | `MARC-INSMK` | ช่อง Stock Type |
| Purchasing: GR Processing Time | `MARC-WEBAZ` | `EKPO-WEBAZ` ที่ MRP ใช้ต่อ |
| MRP 2: Planned Deliv. Time | `MARC-PLIFZ` | วันส่งที่ระบบเสนอเมื่อ info record ไม่มี planned delivery time ใส่วันเร็วกว่านั้นระบบเตือน |
| Purchase Order Text | long text | ข้อความที่พิมพ์ให้ผู้ขาย |

สามช่องที่คนมองข้ามแล้วกลับมาเจ็บตอนบิลมา

- **GR-Based IV** ติ๊กแล้วบิลอ้างใบรับแต่ละใบ และต้องมีใบรับก่อนจึงลงบิลได้ [@help-a97eb653] เหมาะกับของที่ทยอยส่ง
- **Tax Code** ว่างไว้ คนลงบิลต้องเดาเอง
- **Deliv. Compl.** ติ๊กแล้วยอดค้างรับเป็นศูนย์ MRP จะไม่นับของส่วนที่เหลืออีก

## ขั้นที่ 3 รับของ MIGO

ของถึงวันที่ 15 ธันวาคม 2026 คลังชั่งได้ 500 KG ใบส่งของเลข DO-7781

```sapgui
caption: MIGO รับของตาม PO 4500001234 ด้วย movement type 101
tcode: MIGO
title: "Goods Receipt Purchase Order 4500001234 - MMUSER01"
menu: [Goods Receipt, Edit, Goto, Environment, System, Help]
apptb: [Show Overview, Hold, Check, Post, Help]
body:
  - rows:
      - [{v: A01 Goods Receipt, w: 20, f4: true, n: 1}, {v: R01 Purchase Order, w: 20, f4: true}, {v: "4500001234", w: 12}, {v: "101", w: 5, f4: true, n: 2}]
  - group: General
    rows:
      - [{l: Document Date, v: 15.12.2026, w: 12}, {l: Delivery Note, v: DO-7781, w: 16, n: 3}]
      - [{l: Posting Date, v: 15.12.2026, w: 12, n: 4}, {l: Vendor, v: Siam Steel Supply, w: 20, ro: true}]
  - table:
      cols: [{h: Line, w: 5}, {h: Mat. Short Text, w: 22}, {h: OK, w: 4}, {h: Qty in UnE, w: 11, r: true}, {h: EUn, w: 5}, {h: SLoc, w: 14}, {h: Stock type, w: 16}, {h: Plnt, w: 14}]
      rows:
        - {c: ["1", Steel sheet 1.2 mm, {v: X, n: 5}, "0.500", TO, {v: RM01, n: 6}, Unrestricted use, Rayong Plant], sel: true}
  - group: "Detail data: Quantity"
    rows:
      - [{l: Qty in Unit of Entry, v: "0.500", w: 13, d: TO}, {l: Qty in SKU, v: "500", w: 13, ro: true, d: KG, n: 7}]
      - [{l: Qty in Delivery Note, v: "0.500", w: 13, d: TO}, {l: Quantity Ordered, v: "0.500", w: 13, ro: true, d: TO}]
      - [{l: '"Del.Completed" Ind.', v: 1 Set automatically, w: 20, f4: true, n: 8}]
status: {k: S, t: Material document 5000005678 posted}
notes:
  - "สองช่องแรกบอกว่าทำอะไรกับเอกสารอะไร A01 รับของ, R01 อ้าง PO"
  - "Movement type 101 = รับตาม PO เก็บที่ `MSEG-BWART`"
  - "`MKPF-XBLNR` บัญชีใช้เลขใบส่งของตามหาตอนลงบิล"
  - "`MKPF-BUDAT` ตัดสินว่าลงงวดไหน"
  - "ไม่ติ๊ก Item OK รายการนั้นไม่ถูกรับ"
  - "`MSEG-LGORT` ที่เก็บ ถ้า PO ไม่ระบุ คลังใส่เอง"
  - "จำนวนที่เข้าสต็อกจริงเป็น Base Unit ดูช่องนี้ก่อนกด Post"
  - "1 ปิดรายการตามที่ customizing ตั้งไว้ 2 Set ปิดเลย 3 Do not set ยังไม่ปิด"
```

ข้อความหลัง post คือ `MIGO 012` "Material document & posted" การรับของครั้งเดียวทำให้เกิดหลายอย่างพร้อมกัน ทั้ง material document, accounting document, ยอดสต็อก, PO history, ใบตรวจ (ถ้าเปิด QM) และ transfer requirement (ถ้าใช้ WM) [@help-ac63bd53]

ก่อนยอมให้ post ระบบอ่าน material master ดังนี้

| ตรวจอะไร | อ่านจาก | ถ้าไม่ผ่าน |
|---|---|---|
| มี accounting view ที่ plant นี้ไหม | `MBEW-BKLAS` | `M7 090` Accounting data not yet maintained for material & & |
| งวดวัสดุเปิดอยู่ไหม | `MARV-LFMON` ของ company code | `M7 053` Posting only possible in periods &1 and &2 in company code &3 |
| สถานะวัสดุ | `MARC-MMSTA` | `M7 092` Material &1 has status &3 in plant &2 |
| รับเกินไหม | `EKPO-UEBTO` | `M7 022` & exceeded by & & & |
| ต้องมี batch ไหม | `MARC-XCHPF` | ต้องใส่หรือให้ระบบออกเลข batch |
| ลงบัญชีสต็อกไหน | `MBEW-BKLAS` กับ customizing | `M8 147` Account determination for entry & not possible |

บัญชีที่เกิดจากใบรับ

| | บัญชี (ตัวอย่าง) | Transaction key | Debit | Credit |
|---|---|---|---|---|
| สินค้าคงเหลือ วัตถุดิบ | 1130100 | BSX | 24,000.00 | |
| GR/IR clearing | 2110900 | WRX | | 24,000.00 |

RM-STEEL-001 เป็น price control V มูลค่าที่รับเข้าใช้ราคา PO ทั้งก้อน ราคาเฉลี่ยขยับจาก 45.00 เป็น 46.00 ถ้าเป็นวัสดุ price control S เช่นราคามาตรฐาน 45.00 สต็อกจะขึ้นแค่ 22,500 ส่วน 1,500 ที่เหลือเข้าบัญชีผลต่างราคา (PRD) ทันทีที่รับของ [@help-5d70b653]

ถ้าของยังไม่แน่ใจว่าจะรับ ใช้ 103 รับเข้า GR blocked stock ก่อน จำนวนนี้ยังไม่ลงบัญชีและไม่ลดยอดค้างรับของ PO [@help-d963bd53] พอยอมรับแล้วค่อยปล่อยด้วย 105 ค่อยลงบัญชีตอนนั้น

## ขั้นที่ 4 ตรวจบิล MIRO

ผู้ขายส่งบิลลงวันที่ 16 ธันวาคม คิดตันละ 49,000 แพงกว่า PO ตันละ 1,000

```sapgui
caption: MIRO บิล 24,500 บวกภาษี 1,715 อ้าง PO 4500001234
tcode: MIRO
title: "Enter Incoming Invoice: Company Code 1000"
menu: [Invoice Document, Edit, Goto, System, Help]
apptb: [Show PO Structure, Show Worklist, Hold, Simulate, Messages]
body:
  - rows:
      - [{l: Transaction, v: 1 Invoice, w: 20, f4: true, n: 1}, {l: Balance, v: "0.00", w: 14, ro: true, d: THB, n: 2}]
  - group: Basic data
    rows:
      - [{l: Invoice date, v: 16.12.2026, w: 12, n: 3}, {l: Reference, v: SS-26-1188, w: 16, n: 4}]
      - [{l: Posting Date, v: 17.12.2026, w: 12}, {cb: true, l: Calculate tax}]
      - [{l: Amount, v: "26,215.00", w: 14, d: THB, n: 5}, {l: Tax amount, v: "1,715.00", w: 14, ro: true, d: V7}]
      - [{l: Terms of payment, v: "14 days net", w: 16, ro: true}, {l: Baseline Date, v: 16.12.2026, w: 12, n: 6}]
  - group: PO Reference
    rows:
      - [{v: 1 Purchase Order/Scheduling Agreement, w: 38, f4: true}, {v: "4500001234", w: 12}, {v: "", w: 6}]
    body:
      - table:
          cols: [{h: Item, w: 5}, {h: Amount, w: 12, r: true}, {h: Quantity, w: 9, r: true}, {h: Order Unit, w: 6}, {h: Purchase order, w: 12}, {h: Item, w: 5}, {h: PO Text, w: 20}, {h: Tax Code, w: 5}, {h: Booking OK, w: 8}]
          rows:
            - {c: ["1", {v: "24,500.00", n: 7}, "0.500", TO, "4500001234", "10", Steel sheet 1.2 mm, V7, X], sel: true}
status: {k: S, t: Document no. 5105601234 created}
notes:
  - "Invoice, Credit memo, Subsequent debit หรือ Subsequent credit"
  - "ต้องเป็นศูนย์หรืออยู่ใน tolerance BD จึง post ได้"
  - "วันที่บนบิล payment terms ชุดนี้ใช้เป็นฐานของวันครบกำหนด"
  - "`RBKP-XBLNR` เลขบิลผู้ขาย ใช้ตรวจบิลซ้ำ"
  - "`RBKP-RMWWR` ยอดรวมภาษี พิมพ์จากกระดาษ อย่าก๊อปจากยอดที่ระบบเสนอ"
  - "`RBKP-ZFBDT` + 14 วัน = 30.12.2026"
  - "ระบบเสนอ 24,000.00 ตามราคา PO แก้เป็นยอดจริงบนบิล"
```

ติ๊ก Calculate tax แล้วระบบคิดช่อง Tax amount ให้จาก tax code และยอดรายการ ถ้าภาษีบนกระดาษต่างกันเพราะปัดเศษ ให้เอาติ๊กออกแล้วพิมพ์ตามใบกำกับภาษี

บันทึกแล้วได้ `M8 060` "Document no. & created" ระบบสร้างเอกสารสองใบ คือใบ invoice ของ MM (`RBKP`, `RSEG`) กับเอกสารบัญชี (`BKPF`, `BSEG`) สองใบโยงกันด้วย `BKPF-AWKEY`

| | บัญชี (ตัวอย่าง) | Transaction key | Debit | Credit |
|---|---|---|---|---|
| GR/IR clearing | 2110900 | WRX | 24,000.00 | |
| สินค้าคงเหลือ วัตถุดิบ | 1130100 | BSX | 500.00 | |
| ภาษีซื้อ | บัญชีภาษีของบริษัท | VST | 1,715.00 | |
| เจ้าหนี้ Siam Steel Supply | 2110100 | จาก vendor master | | 26,215.00 |

ตอนนี้ระบบอ่าน Accounting 1 อีกรอบ คือ Valuation Class (`MBEW-BKLAS`), Price Control (`MBEW-VPRSV`) และจำนวนคงเหลือ (`MBEW-LBKUM`) ส่วนต่าง 500 เข้าสต็อกเพราะเป็น price control V และของยังอยู่ครบ 500 KG ราคาเฉลี่ยจึงเป็น 69,500 / 1,500 = 46.33

ถ้าเบิกไปผลิตแล้วก่อนบิลมา ผลเปลี่ยนทันที สมมติเบิกไป 1,300 KG เหลือ 200 KG มูลค่า 9,200 (46.00) บิลเดียวกันมีส่วนต่าง 500 สำหรับ 500 KG ระบบใส่เข้าสต็อกเฉพาะส่วนที่ยังเหลือ คือ 500 × 200 / 500 = 200 อีก 300 เข้าบัญชีผลต่างราคา 5190100 ราคาเฉลี่ยใหม่คือ 9,400 / 200 = 47.00 เอกสาร SAP อธิบายกรณีนี้ว่า ไม่มี stock coverage [@help-6370b653]

## Three-way match และ tolerance

ระบบเทียบสามอย่าง คือที่สั่ง (PO) ที่ได้รับ (GR) และที่เรียกเก็บ (invoice) เทียบทีละรายการ ผลต่างที่เกิน tolerance ไม่ได้ห้ามลงบิล แต่ลงแล้วบิลถูกบล็อก ระบบใส่ R ในช่อง Payment block ของบรรทัดเจ้าหนี้ (`BSEG-ZLSPR`) การเงินจึงจ่ายไม่ได้ และรายการเดียวที่ผิดทำให้ทั้งใบถูกบล็อก [@help-7870b653]

| Key | ตรวจอะไร | สูตร | เหตุผลบล็อกใน `RSEG` |
|---|---|---|---|
| PP | ราคา | ยอดบิล เทียบจำนวนบิล × ราคา PO | `RSEG-SPGRP` (P) |
| DQ | จำนวน | ราคา PO × (จำนวนบิล ลบส่วนที่รับแล้วแต่ยังไม่มีบิล) | `RSEG-SPGRM` (Q) |
| DW | บิลมาก่อนของ | ราคา PO × จำนวนบิลสะสม | `RSEG-SPGRM` (Q) |
| ST | บิลมาก่อนวันส่ง | ยอดรายการ × จำนวนวันที่มาก่อน | `RSEG-SPGRT` (D) |
| BD | เศษสตางค์ | Balance ท้ายจอ | ไม่บล็อก ลงบัญชี small differences ให้ |
| VP | ราคาเฉลี่ยขยับมากไป | % เทียบราคาเฉลี่ยก่อนลงบิล | ไม่บล็อก แค่เตือน |

สูตรในตารางเป็นไปตามเอกสารการตั้ง tolerance [@help-ec236b54] ตั้งค่าใน `OMR6` แยกราย company code ลงตาราง `T169G` จุดที่ผู้เริ่มระบบพลาดบ่อยคือไม่ได้ตั้ง key DW เลย ผลคือบิลทุกใบที่มาก่อนของถูกบล็อกหมด [@help-ec236b54]

กลับมาที่บิลของเรา แพงกว่า PO 500 บาทหรือ 2.08% ถ้า OMR6 ตั้ง PP ไว้ 5% ผ่านเงียบ ๆ ถ้าตั้ง 2% จอขึ้น `M8 083` "Price too high (tolerance limit of & % exceeded)" แล้วพอ post ได้ข้อความ `M8 075` "Document no. & created (Blocked for payment)"

::: note ผู้ขายแก้ราคาแล้ว บิลไม่หลุดบล็อกเอง
แก้ราคาใน PO ให้ตรงหรือของที่ขาดตามมาส่งครบ เหตุผลบล็อกหายไปแล้วก็จริง แต่บิลยังบล็อกอยู่จนกว่าจะมีคนปล่อย [@help-8a70b653] ใช้ `MRBR` รันแบบ Release automatically ทุกวัน ระบบจะปล่อยเฉพาะใบที่เหตุผลหมดแล้ว ใบที่ถูกบล็อกด้วยมือที่หัวเอกสารไม่ถูกปล่อยด้วยวิธีนี้ [@help-7371b653] ส่วนใบที่เหตุผลยังอยู่ต้องให้ผู้ซื้อตัดสินใจ
:::

ของที่ต้องตรวจคุณภาพก็บล็อกได้ ถ้าจำนวนยังอยู่ใน quality inspection บิลจะติดเหตุผล I จนกว่าจะตัดสินใบตรวจ เมื่อใช้ QM เอกสาร SAP แนะนำให้ใช้ GR-based IV คู่กัน เพื่อให้บล็อกเฉพาะบิลของใบรับที่ยังไม่ผ่าน [@help-7b70b653]

## ขั้นที่ 5 จ่ายเงิน

จากจุดนี้เป็นงานของการเงิน MM ส่งต่อให้แค่บรรทัดเจ้าหนี้ค้างจ่ายที่มีวันครบกำหนดและไม่มีบล็อก `F110` ทำงานสองจังหวะ จังหวะแรกสร้าง payment proposal ให้คนตรวจ จังหวะที่สองจ่ายเฉพาะรายการที่อยู่ใน proposal [@help-77ead353]

```sapgui
caption: F110 tab Parameter ของรอบจ่ายสิ้นปี
tcode: F110
title: "Automatic Payment Transactions: Parameters"
menu: [Parameter, Edit, Goto, Proposal, Payment run, Environment, System, Help]
apptb: [Status, Proposal, Payment Run]
tabs: [Status, Parameter, Free selection, Additional Log, Printout/data medium]
active: 1
body:
  - rows:
      - [{l: Run Date, v: 30.12.2026, w: 12, n: 1}, {l: Identification, v: DOM01, w: 8, n: 2}]
      - [{l: Posting Date, v: 30.12.2026, w: 12}, {l: Docs Entered up to, v: 30.12.2026, w: 12, n: 3}]
  - group: Payments control
    body:
      - table:
          cols: [{h: Company codes, w: 20}, {h: Pmt meths, w: 12}, {h: Next p/date, w: 12}]
          rows:
            - ["1000", {v: T, n: 4}, {v: 06.01.2027, n: 5}]
  - group: Accounts
    rows:
      - [{l: Vendor, v: "100001", w: 12, f4: true}, {l: "to", v: "", w: 12, f4: true, short: true}]
status: {k: S, t: ""}
notes:
  - "วันที่รันรอบนี้"
  - "รหัสรอบ ใช้แยกเมื่อรันหลายรอบในวันเดียว"
  - "ใช้วันที่คีย์เอกสาร ไม่ใช่ posting date"
  - "วิธีจ่าย ต้องตรงกับที่อนุญาตใน vendor master"
  - "ระบบใช้วันนี้ตัดสินว่าบิลไหนรอรอบหน้าได้"
```

ความหมายของวันที่สามช่องนี้เป็นไปตามเอกสาร SAP [@help-31c0cc53] ถ้าบิล 5105601234 ไม่โผล่ใน proposal ให้ดู exception list ก่อน สาเหตุที่พบบ่อยคือยังติด payment block R จาก MIRO, vendor master ถูกบล็อก, ไม่มีเลขบัญชีธนาคารสำหรับวิธีจ่ายที่เลือก หรือวันครบกำหนดยังไม่ถึง

| | บัญชี (ตัวอย่าง) | Debit | Credit |
|---|---|---|---|
| เจ้าหนี้ Siam Steel Supply | 2110100 | 26,215.00 | |
| เงินฝากธนาคารระหว่างทาง | บัญชีพักของธนาคารที่จ่าย | | 26,215.00 |

จ่ายใบเดียวด่วน ๆ ใช้ F-53 ลงจ่ายและเลือกรายการที่จะล้างเอง หลังจ่าย `BSEG-AUGBL` กับ `BSEG-AUGDT` ของบรรทัดเจ้าหนี้จะมีเลขและวันที่ของเอกสารจ่าย จุดนั้นคือปลายทางของรอบ

ตรวจผลรวมทั้งรอบ บัญชี 1130100 เพิ่ม 24,500 (24,000 ตอนรับ 500 ตอนบิล) บัญชี 2110900 เดบิตเครดิตเท่ากันที่ 24,000 เหลือศูนย์ เจ้าหนี้เหลือศูนย์ เงินออก 26,215

## อ่าน PO history ให้เป็น

เวลามีคนถามว่า PO นี้ถึงไหนแล้ว เปิด `ME23N` เลือกรายการ แล้วดู tab Purchase Order History ทุกใบรับและทุกบิลอยู่ในตาราง `EKBE`

```sapgui
caption: ME23N ประวัติของ PO 4500001234 รายการ 10
tcode: ME23N
title: "Standard PO 4500001234 Created by MMUSER01"
menu: [Purchase Order, Edit, Goto, Environment, System, Help]
apptb: [Document Overview On, Other Purchase Order, Print Preview, Messages]
tabs: [Quantities/Weights, Delivery, Invoice, Conditions, Purchase Order History, Confirmations]
active: 4
body:
  - table:
      cols: [{h: Sh. Text, w: 9}, {h: MvT, w: 5}, {h: Material Document, w: 13}, {h: Item, w: 5}, {h: Posting Date, w: 11}, {h: Quantity, w: 9, r: true}, {h: OUn, w: 5}, {h: Amount in LC, w: 12, r: true}, {h: L.cur, w: 6}]
      rows:
        - [{v: GR, n: 1}, "101", "5000005678", "1", 15.12.2026, "0.500", TO, "24,000.00", THB]
        - ["Tr./Ev. Goods receipt", "", "", "", "", {v: "0.500", n: 2}, TO, "24,000.00", THB]
        - [{v: IR-L, n: 3}, "", "5105601234", "1", 17.12.2026, "0.500", TO, "24,500.00", THB]
        - ["Tr./Ev. Invoice receipt", "", "", "", "", {v: "0.500", n: 4}, TO, "24,500.00", THB]
status: {k: S, t: ""}
notes:
  - "`EKBE-VGABE` = 1 ใบรับของ"
  - "ยอดรวมที่รับแล้ว"
  - "`EKBE-VGABE` = 2 invoice receipt"
  - "จำนวนต้องเท่ากับที่รับ ถ้าไม่เท่า GR/IR ค้าง"
```

## GR/IR ค้างและ MR11

บัญชี GR/IR เป็นที่พักระหว่างใบรับกับบิล [@help-2d70b653] จะเหลือศูนย์ก็ต่อเมื่อจำนวนรับกับจำนวนที่เรียกเก็บเท่ากัน ราคาต่างกันไม่ทำให้ค้าง เพราะ MIRO ล้าง GR/IR ด้วยมูลค่าตามราคา PO ส่วนต่างไปลงบัญชีอื่น

สมมติผู้ขายเรียกเก็บแค่ 0.480 TO ที่ราคา PO ส่วน 0.020 TO แถมไม่คิดเงิน MIRO ล้าง GR/IR 23,040 เหลือค้างเครดิต 960 ไม่มีวันหายเอง ทางออกตามเอกสารมีสามทาง คือคืนของส่วนเกิน ยกเลิกบิล หรือล้างด้วยมือ [@help-5b7fbb53]

ล้างด้วย `MR11` รายการนี้ได้ผลเหมือนลงบิลส่วนที่เหลือ ฝั่งตรงข้ามจึงไปตาม price control [@help-3a73b653]

| วัสดุ | ฝั่งตรงข้ามของ GR/IR |
|---|---|
| Price control V และมีสต็อกพอ | บัญชีสต็อก ราคาเฉลี่ยเปลี่ยน |
| Price control V สต็อกไม่พอ | แบ่งเข้าสต็อกตามที่เหลือ ส่วนเกินเข้าผลต่างราคา |
| Price control S | ผลต่างราคา |
| ซื้อเข้าหน่วยงานหรือสินทรัพย์ | บัญชีและ cost center ใน PO |

วิธีทำงานที่ปลอดภัย ดู `MB5S` ทุกเดือน ไล่ถามผู้ซื้อกับคลังก่อน แล้วค่อยรัน MR11 แบบ prepare list ตรวจรายการแล้วจึง post ถ้าล้างผิด ยกเลิกใน `MR11SHOW` ยอดค้างเดิมจะกลับมา [@help-3773b653]

::: warn MR11 ไม่ใช่ถังขยะ
รายการที่ค้างเพราะบิลยังไม่มา ล้างด้วย MR11 แล้วบิลมาทีหลัง GR/IR จะค้างใหม่อีกข้าง และราคาเฉลี่ยของวัสดุถูกแก้สองรอบ ล้างเฉพาะรายการที่ยืนยันแล้วว่าจะไม่มีบิลหรือไม่มีของตามมาอีก
:::

## ถอยหลัง: ยกเลิก คืนของ และรับคืน

| สถานการณ์ | ใช้อะไร | ผลกับ PO | ผลบัญชี |
|---|---|---|---|
| คีย์รับผิด ของยังอยู่ | 102 ผ่าน `MIGO` แบบ Cancellation อ้างใบรับเดิม (ใน ECC ใช้ `MBST` ได้ด้วย) | ยอดค้างรับกลับมา | กลับรายการของ 101 |
| ของเสีย ส่งกลับผู้ขาย | 122 Return Delivery อ้าง PO หรือใบรับเดิม | ยอดค้างรับเพิ่มเท่าที่คืน | กลับรายการ พร้อมเอกสารแนบไปกับของ |
| ตกลงคืนโดยออก PO รับคืน | PO ที่ติ๊ก Returns Item (`EKPO-RETPO`) แล้วรับด้วย 161 | เป็นรายการแยก | สต็อกลด GR/IR รอ credit memo |
| รับเข้า GR blocked stock แล้วไม่เอา | 124 | ลด GR blocked stock | ไม่ลงบัญชี เพราะยังไม่เคยลง |
| ผู้ขายส่งของมาแทน | 123 อ้างใบคืน 122 | ปิดยอดค้างที่คืน | เหมือนรับของ |
| บิลลงผิด | `MR8M` | จำนวนที่บิลแล้วกลับไป | ลงฝั่งตรงข้ามทุกบรรทัดรวมภาษีซื้อ แล้วต้องล้างคู่บิลกับใบยกเลิกใน FI [@help-4071b653] |
| ผู้ขายออกใบลดหนี้ | `MIRO` เลือก Transaction เป็น Credit memo | จำนวนที่บิลแล้วลดลง | เดบิตเจ้าหนี้ เครดิต GR/IR และภาษีซื้อ |

Credit memo ลงกลับข้างกับ invoice เสมอ ฝั่งเจ้าหนี้เป็นเดบิต [@help-3471b653] ฝั่งเครดิตมี GR/IR กับภาษีซื้อ (VST) และถ้ายอดต่างจากที่ล้าง GR/IR ส่วนต่างไปที่สต็อกหรือผลต่างราคาตาม price control [@help-3d71b653] เช่นผู้ขายลดหนี้ 100 KG ที่ราคาในบิล ยอด 4,900 บวกภาษี 343 เจ้าหนี้ลดลง 5,243 ถ้าผู้ขายลดแค่ราคาโดยจำนวนเท่าเดิม ให้ใช้ Subsequent credit แทน เพราะ credit memo ลดจำนวนที่บิลแล้วใน PO history ด้วย [@help-3471b653]

102 กับ 122 ให้ผลบัญชีเหมือนกันแต่ความหมายต่างกัน 102 แปลว่าไม่เคยเกิด 122 แปลว่าเกิดแล้วส่งกลับ ถ้าคลังใช้ 102 ทุกครั้งเพราะสะดวก คนที่ดึง `MB51` ด้วย movement type 122 เพื่อดูของเสียที่ส่งคืนผู้ขายจะได้ตัวเลขต่ำเกินจริง ใน 122 ระบบกลับทั้งสต็อกและบัญชีที่เกิดตอนรับ และยอดค้างรับของ PO เพิ่มขึ้นเท่าจำนวนที่คืน [@help-e563bd53]

ถ้า PO ใช้ GR-based IV และบิลลงไปแล้ว ต้องยกเลิกบิลก่อนจึงจะคืนของได้ เว้นแต่ customizing (`OMBZ`) อนุญาต หรือจะรับของรอบใหม่โดยอ้างใบคืนเพื่อให้บิลเดิมยังผูกกันอยู่ก็ได้ [@help-eb63bd53]

ราคาของการกลับรายการก็มีหลัก ถ้าอ้างเอกสารเดิมระบบใช้มูลค่าของเอกสารเดิมหรือของ PO ถ้าไม่อ้างจะใช้ราคาปัจจุบันใน material master [@help-4963bd53] ดังนั้นอย่ากลับใบรับด้วยการเบิก 201 เพราะจะได้ 46.33 ไม่ใช่ 48.00 และ PO ไม่รู้เรื่อง

## รูปแบบการซื้ออื่น

ตัวที่เปลี่ยนรูปแบบคือ account assignment category (`EKPO-KNTTP`) กับ item category (`EKPO-PSTYP`) สองช่องนี้กำหนดว่าต้องมีเลขวัสดุไหม ต้องรับของไหม ต้องมีบิลไหม [@help-a37eb653] บนจอเห็นเป็นตัวอักษร แต่ `EKPO-PSTYP` เก็บเป็นเลข 0 ปกติ, 2 consignment, 3 subcontracting, 5 third-party, 7 stock transfer, 9 service คนเขียนรายงานต้องกรองด้วยเลข

| รูปแบบ | ช่อง A / I | รับของ | บัญชีตอนรับ | บิล |
|---|---|---|---|---|
| ซื้อเข้าสต็อก | ว่าง / ว่าง | 101 | BSX / WRX | MIRO |
| ซื้อใช้เลย | K / ว่าง | 101 เข้า cost center | ค่าใช้จ่ายใน PO / WRX | MIRO |
| Consignment | ว่าง / K | 101 K ไม่มีมูลค่า | ไม่มี | ไม่มีบิล ใช้ `MRKO` จากยอดเบิก |
| Subcontracting | ว่าง / L | 101 พร้อม 543 ของวัตถุดิบ | ดูด้านล่าง | MIRO ค่าจ้าง |
| Stock transport order | ว่าง / U | 101 หลัง 351 หรือ 641 | ลงตอนจ่ายออก | ไม่มี (ใน company code เดียวกัน) |
| Service | K / D | ใบ service entry sheet | ค่าใช้จ่าย / WRX | MIRO |

### ซื้อเข้าหน่วยงาน (K)

NS-PEN-001 เป็น NLAG ไม่คุมสต็อก PO ต้องมี account assignment ถ้าเว้นว่างจะเจอ `ME 062` ข้อมูลหน่วยงานเก็บใน `EKKN` (`EKKN-KOSTL`, `EKKN-SAKTO`) รับของแล้วไม่มีสต็อก ลงค่าใช้จ่ายที่ราคา PO ทันที ผู้รับของเปลี่ยนไม่ได้ตอนรับ [@help-a363bd53] ถ้าติ๊ก GR Non-Valuated ค่าใช้จ่ายจะไปลงตอนบิลแทน

RM-STEEL-001 ก็ซื้อแบบ K ได้ เช่นซื้อเหล็กให้แผนกซ่อมบำรุงโดยไม่ผ่านคลัง แต่ยอดนั้นจะไม่เข้าราคาเฉลี่ยและไม่อยู่ในสต็อก

### Consignment (K ที่ item category)

ของวางที่เราแต่เป็นของผู้ขาย สต็อกแยกด้วย special stock indicator K และไม่มีมูลค่า พอเบิกใช้จึงเกิดหนี้ที่ราคาใน consignment info record [@help-4c13b953] ผู้ขายไม่ส่งบิล เราเป็นคนสรุปยอดเบิกแล้วตั้งหนี้เองด้วย `MRKO` เป็นรอบ [@help-1e6fb653] PO ไม่ต้องใส่ราคา

### Subcontracting (L)

ส่งวัตถุดิบให้ผู้รับจ้าง แล้วซื้อค่าแรงกลับมาเป็นชิ้นงาน เช่นจ้างเชื่อม SF-FRAME-001 โดยส่ง RM-STEEL-001 ไปให้

1. โอนเหล็กไปสต็อกที่ผู้ขาย movement type 541 สต็อกยังเป็นของเรา ยังมีมูลค่า และ MRP ยังเห็น [@help-4f13b953]
2. รับชิ้นงานด้วย 101 ระบบตัดเหล็กที่ผู้ขายให้เองด้วย 543 มูลค่าชิ้นงาน = ค่าจ้าง + มูลค่าวัตถุดิบ [@help-ec61bd53]
3. ถ้าใช้เหล็กมากหรือน้อยกว่าแผน ปรับด้วย Subsequent Adjustment ใน MIGO [@help-ef61bd53]

ใบรับหนึ่งใบมีหลายบรรทัดบัญชี สต็อกชิ้นงานกับ change in stock คู่หนึ่ง ค่าจ้างกับ GR/IR อีกคู่ และการใช้วัตถุดิบกับสต็อกวัตถุดิบอีกคู่ [@help-eba8b953] ดูยอดของที่อยู่กับผู้รับจ้างใน `ME2O` หรือ `MBLB`

### Stock transport order (U)

โรงงานระยองส่ง FG-CABINET-001 ไปคลังบางนา คลังบางนาเปิด PO ประเภท UB โดยระบุ supplying plant (`EKKO-RESWK`) แทนผู้ขาย ระยองจ่ายออกด้วย 351 หรือถ้าทำ delivery ใช้ 641 ของอยู่ใน stock in transit ของบางนาจนกว่าจะรับด้วย 101 ใช้ราคาประเมินของ plant ต้นทาง [@help-5213b953] รายงานของกลางทางใช้ `MB5T`

### Service

ไม่มีวัสดุให้รับ คนตรวจรับงานบันทึก service entry sheet ใน `ML81N` แล้วให้ผู้มีอำนาจ accept บิลลงได้หลังใบนี้ถูกรับแล้วเท่านั้น [@help-0ad9bb53] ใน S/4HANA มี lean services ซื้อบริการเหมือนซื้อวัสดุ แยกด้วย Product Type Group 1 (Material) กับ 2 (Service) ซึ่งมาจาก material type [@help-ecc31656] และบันทึกผลงานในแอป Manage Service Entry Sheets - Lean Services [@help-4ac8acf8]

## ต่างกันตรงไหนใน S/4HANA

::: s4 สิ่งที่คนย้ายจาก ECC ต้องปรับ
- Material document เก็บในตารางเดียวคือ `MATDOC` แทน `MKPF` กับ `MSEG` [@help-75bcb653] ชื่อเดิมยังอ่านได้ แต่โปรแกรม Z ห้ามเขียนตรง ยอดสต็อกใน `MARD` และ `MARC` ไม่ถูกเก็บแล้ว คำนวณสดจาก `MATDOC` ผ่าน CDS view [@help-7a29ed56]
- `MIRO` ยังเขียน `RBKP`, `RSEG`, `BKPF` และ `BSEG` เหมือนเดิม บรรทัดบัญชีชุดเดียวกัน (GR/IR สต็อก ภาษีซื้อ เจ้าหนี้) ลงใน `ACDOCA` ด้วย [@help-fbbc914e] โปรแกรมที่อ่านแต่ `BSEG` จะไม่เห็นมิติของ CO และ Material Ledger ที่อยู่ใน `ACDOCA`
- ผู้ขายเป็น Business Partner สร้างและแก้ใน `BP` ลูกค้าและผู้ขายทุกรายต้องแปลงเป็น BP ก่อนย้ายระบบ [@help-25b46c82] ฟิลด์เดิมอย่าง `LFA1-LIFNR`, `LFB1-AKONT` และ `LFM1-ZTERM` ยังอยู่ และ PO ยังเก็บเลขผู้ขายใน `EKKO-LIFNR` บริษัทส่วนใหญ่ตั้งเลขนี้ให้ตรงกับเลข BP
- การอนุมัติเลือกได้ระหว่าง release strategy กับ flexible workflow
- `ME21N`, `MIGO`, `MIRO` และ `F110` ใช้ใน SAP GUI ได้เหมือนเดิม ส่วน `MBST` และ T-code MB รุ่นเก่าที่ใช้ลงรายการแทนด้วย `MIGO` [@help-39000617] (บทที่ 17)
:::

## ไล่ปัญหาย้อนกลับไปที่ MM01

| อาการ | ดูที่ไหน | ช่องต้นเหตุ |
|---|---|---|
| MRP ไม่สร้าง PR | `MD04` ไม่มีบรรทัด PurRqs | MRP Type เป็น ND หรือ Procurement Type เป็น E |
| PR ไปอยู่กับผู้ซื้อผิดคน | `ME5A` | `MARC-EKGRP` |
| PO สั่งเป็นหน่วยแปลก | `EKPO-UMREZ` | `MARA-BSTME` หรือ info record |
| รับของไม่ได้ `M7 090` | `MM03` Accounting 1 | ยังไม่ extend Accounting view ที่ plant |
| รับได้แต่เข้า quality inspection | MIGO ช่อง Stock type | `MARC-INSMK` หรือ inspection type |
| ลงบัญชีสต็อกผิดบัญชี | เอกสารบัญชีของ `MIGO` | `MBEW-BKLAS` |
| ส่วนต่างบิลเข้า 5190100 ทุกครั้ง | เอกสารบัญชีของ `MIRO` | Price control S หรือสต็อกไม่พอ |
| บิลถูกบล็อกเหตุผล I | `MIR4`, `MRBR` | ของยังอยู่ใน quality inspection |

::: check จบรอบแล้วต้องเป็นแบบนี้
- PO history มีใบรับกับบิลจำนวนเท่ากัน
- `MB5S` ไม่มียอดค้างของ PO นี้
- `MB5B` หรือ `MMBE` ได้ 1,500 KG และราคาเฉลี่ยใน Accounting 1 เป็น 46.33
- บรรทัดเจ้าหนี้มีเลขเอกสารล้างจาก F110
:::
