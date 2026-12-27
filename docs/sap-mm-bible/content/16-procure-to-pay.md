# Procure-to-Pay: จาก MM01 ถึงจ่ายเงิน

บทนี้ตามเหล็ก 500 KG หนึ่งงวด ตั้งแต่ใบขอซื้อ (PR) ใบสั่งซื้อ (PO) ใบรับของ (GR) และบิลของผู้ขาย (invoice) จนเงินออกจากธนาคาร แต่ละขั้นบอกว่าใครทำ กรอกอะไรบนจอไหน ระบบหยิบค่าอะไรจาก material master และลงบัญชีอย่างไร เวลาเอกสารมีค่าแปลก คุณจะย้อนไปหาช่องที่กรอกผิดใน MM01 ได้ถูกแท็บ

เลขบัญชี (G/L account) เลขเอกสาร tax code และราคาในบทนี้เป็นตัวเลขสมมติ ภาษีซื้อคิด 7% ส่วนราคาใน info record และค่าใน Purchasing view ใช้ตามที่ตั้งไว้ในบทที่ 7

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
| สั่งซื้อ | `ME21N` | ผู้ซื้อ | `EKKO`, `EKPO`, `EKET`, `EKKN` | ไม่ลง ถ้าซื้อเข้าหน่วยงานจะมีแค่ยอดผูกพัน (commitment) ใน CO |
| รับของ | `MIGO` | คลัง | `MKPF`, `MSEG`, `EKBE`, `BKPF`, `BSEG` | เดบิตสต็อก เครดิต GR/IR |
| ลงบิล | `MIRO` | บัญชีเจ้าหนี้ | `RBKP`, `RSEG`, `EKBE`, `BKPF`, `BSEG` | เดบิต GR/IR เครดิตเจ้าหนี้ |
| จ่ายเงิน | `F110` หรือ `F-53` | การเงิน | `BKPF`, `BSEG`, `REGUH`, `REGUP` | เดบิตเจ้าหนี้ เครดิตธนาคาร |

PR เป็นคำขอภายในบริษัท ส่วน PO เป็นข้อตกลงกับผู้ขาย ทั้งสองใบยังไม่ลงบัญชี ตัวเลขแรกในงบเกิดตอนรับของ ถ้าคลังบันทึกรับช้าไปหนึ่งเดือน สต็อกกับหนี้ในงบก็ช้าไปหนึ่งเดือนด้วย

**GR/IR** ในตารางเป็นบัญชีพักระหว่างวันที่รับของกับวันที่ลงบิล ตอนรับของระบบเครดิตบัญชีนี้ไว้ก่อน พอลงบิลจึงเดบิตล้างออก เมื่อรับของครบและลงบิลครบ ยอดต้องเป็นศูนย์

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

ราคาใน Accounting 1 ไม่ถูกส่งไปที่ PO ราคาซื้อมาจาก info record หรือผู้ซื้อพิมพ์เอง ระบบอ่าน Accounting 1 ตอนรับของกับตอนลงบิล โดยใช้ Valuation Class เลือกบัญชีสต็อก และใช้ Price Control ตัดสินว่าส่วนต่างราคาไปที่ไหน ถ้าเป็น V (ราคาเฉลี่ยที่ขยับตามของที่ซื้อ) ส่วนต่างเข้าสต็อก ถ้าเป็น S (ราคามาตรฐานที่คงที่) ส่วนต่างเข้าบัญชีผลต่างราคา

## ขั้นที่ 1 ใบขอซื้อ ME51N

ในเรื่องหลักของเล่ม MRP เป็นคนออก PR ใบนี้ (บทที่ 19) ถ้าผู้ใช้ขอซื้อเอง ให้ทำตามลำดับนี้

1. พิมพ์ `ME51N` แล้วกด Enter ปล่อยประเภทเอกสารเป็น NB
2. ในตาราง กรอก Material, Quantity, Deliv. Date และ Plant แล้วกด Enter ระบบเติม Short Text, Unit, Matl Group และ PGr ให้จาก material master
3. ดูราคาประเมินในแท็บ Valuation ด้านล่าง
4. กด Check ถ้าไม่มีข้อความสีแดงให้กด Save แถบล่างจะบอกเลข PR

```sapgui
caption: ME51N ใบขอซื้อเหล็ก 500 KG กรอบล่างคือแท็บ Valuation ของรายการ 10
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
  - "ประเภทเอกสาร NB คือใบขอซื้อปกติ `EBAN-BSART`"
  - "ติ๊กแล้วระบบหาผู้ขายให้จาก quota arrangement, source list หรือ info record (บทที่ 7)"
  - "คอลัมน์ A คือ account assignment ปล่อยว่างเมื่อซื้อเข้าสต็อก ใส่ K เมื่อซื้อเข้าหน่วยงาน"
  - "ตัวอย่างขอเป็น KG ซึ่งเป็น Base Unit จะใส่หน่วยอื่นที่มีตัวคูณใน material master ก็ได้"
  - "Purchasing Group มาจาก `MARC-EKGRP`"
  - "ราคาประเมินจาก `MBEW` ใช้คิดวงเงินอนุมัติ ไม่ใช่ราคาที่จะซื้อจริง"
```

ข้อความหลังบันทึกคือ `06 402` "Purchase requisition number & created" เปิดดูใบเดิมอีกครั้งได้ด้วย `ME53N`

ใบที่ MRP ออกให้มี `EBAN-ESTKZ` เป็น B จำนวนถูกปัดขึ้นตาม Rounding value 500 ใน MRP 1 แล้ว วันส่งคิดย้อนจากวันที่ต้องใช้โดยหัก GR Processing Time 1 วัน และวันที่ต้องออก PO หัก Planned Delivery Time ต่ออีก 14 วัน (บทที่ 8) ใบของ MRP ในบทที่ 19 จึงขอของวันที่ 18.12.2026 ซึ่งช้าที่สุดที่ยังทันผลิต ส่วนในรูปนี้ผู้ขอใส่ 15.12.2026 เพราะสั่งวันที่ 1 แล้วผู้ขายส่งได้ใน 14 วัน

| ช่องใน PR | มาจาก view | ฟิลด์ต้นทาง | เก็บใน PR ที่ |
|---|---|---|---|
| Short Text | Basic Data 1 | `MAKT-MAKTX` | `EBAN-TXZ01` |
| Matl Group | Basic Data 1 | `MARA-MATKL` | `EBAN-MATKL` |
| PGr | Purchasing | `MARC-EKGRP` | `EBAN-EKGRP` |
| MRP Controller | MRP 1 | `MARC-DISPO` | `EBAN-DISPO` |
| GR Processing Time | Purchasing, MRP 2 | `MARC-WEBAZ` | `EBAN-WEBAZ` |
| Valuation Price | Accounting 1 | `MBEW-VERPR` หรือ `MBEW-STPRS` | `EBAN-PREIS` |

ระวังแถวสุดท้าย ถ้าบัญชีใส่ราคาใน Accounting 1 เป็น 45.00 ต่อ 1,000 KG แทนที่จะเป็นต่อ 1 KG มูลค่าของ PR จะเล็กลงพันเท่า ใบที่ควรถึงผู้จัดการก็ไม่เข้าเงื่อนไขอนุมัติ และระบบไม่เตือนอะไร

### Release strategy แบบย่อ

Release strategy คือกติกาว่าใบแบบไหนต้องให้ใครอนุมัติ ระบบเลือกจากเงื่อนไข เช่น วงเงิน plant หรือ Material Group ใบที่ไม่เข้าเงื่อนไขใดเลยถือว่าอนุมัติแล้ว [@help-3880b653] ผู้อนุมัติแต่ละคนมี release code ของตัวเอง หนึ่ง strategy มีได้ไม่เกินแปด code [@help-3b80b653]

- PR อนุมัติเป็นรายการหรือทั้งใบก็ได้ ส่วน PO, contract, scheduling agreement และ RFQ อนุมัติได้ทั้งใบเท่านั้น [@help-3580b653]
- PR ที่ยังไม่อนุมัติเปิดเป็น PO ไม่ได้ และ PO ที่ยังไม่อนุมัติส่งให้ผู้ขายไม่ได้ ตัวที่คุมเรื่องนี้คือ release indicator ซึ่งบอกว่าใบอยู่ในสถานะอนุมัติขั้นไหน [@help-3e80b653]
- เงื่อนไขวงเงินของ PO ดูมูลค่าสุทธิทั้งใบ (`CEKKO-GNETW`) ส่วน PR ที่อนุมัติเป็นรายการดูมูลค่าของรายการนั้น (`CEBAN-GSWRT`)

ผู้อนุมัติ PR เปิดใบด้วย `ME54N` ไปที่แท็บ Release Strategy แล้วกด Release [@help-2c81b653] ถ้ามีหลายใบใช้ `ME55` อนุมัติทีเดียวเป็นชุด ฝั่ง PO ใช้ `ME29N` กับ `ME28` แบบเดียวกัน ถ้ามีคนแก้จำนวนหรือราคาหลังอนุมัติแล้ว อาจต้องเริ่มอนุมัติใหม่ ขึ้นกับ customizing ของ release indicator

::: s4 S/4HANA: Flexible workflow
S/4HANA มี flexible workflow ให้เลือกใช้แทน release strategy เงื่อนไขและผู้อนุมัติตั้งในแอป Manage Workflows ผู้อนุมัติกดอนุมัติใน My Inbox ถ้าเปิดใช้แล้วแต่ยังไม่ได้สร้าง workflow ระบบจะอนุมัติ PO ทุกใบให้เอง [@help-b33a97f3] จึงต้องตรวจข้อนี้ก่อน go-live ส่วน release strategy แบบเดิมยังมีในเอกสารของ S/4HANA on-premise
:::

## ขั้นที่ 2 ใบสั่งซื้อ ME21N

ผู้ซื้อแปลง PR เป็น PO ตามลำดับนี้ [@help-2f81b653]

1. เปิด `ME21N` แล้วกด Document Overview On กดปุ่ม Selection Variant เลือก Purchase Requisitions แล้วค้นด้วยเลข PR หรือ Purchasing Group รายการที่ค้นได้จะอยู่ทางซ้ายของจอ
2. ใส่ Vendor ที่หัว PO แล้วกด Enter
3. เลือก PR ทางซ้ายแล้วลากไปวางบนรูปรถเข็น ระบบคัดลอกวัสดุ จำนวน และวันส่งมาใส่ในรายการ แล้วดึงราคาและหน่วยจาก info record จำนวน 500 KG จึงขึ้นเป็น 0.500 TO เพราะ info record สั่งเป็นตัน
4. ตรวจวันส่งให้ตรงกับที่ตกลงกับผู้ขาย แล้วตรวจแท็บ Delivery กับ Invoice ของรายการ
5. กด Check แล้ว Save

ถ้ามี PR หลายใบ ใช้ `ME57` ระบุผู้ขายให้แต่ละใบก่อน แล้วค่อยออก PO รวม

```sapgui
caption: ME21N ใบสั่งซื้อ 0.500 ตัน กรอบล่างสองกรอบคือแท็บ Delivery และ Invoice ของรายการ 10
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
  - "**Vendor** `EKKO-LIFNR` สกุลเงินและเงื่อนไขจ่ายเงินของใบมาจากข้อมูลผู้ขาย"
  - "**OUn** หน่วยสั่งซื้อ `EKPO-MEINS` ตัวคูณกลับเป็น KG เก็บที่ `EKPO-UMREZ` กับ `EKPO-UMREN`"
  - "**Net Price** `EKPO-NETPR` มาจาก info record ไม่ใช่จาก Accounting view อ่านคู่กับ Per และ OPU คือ 48,000 ต่อ 1 TO"
  - "**Overdeliv. Tol.** รับเกินได้กี่เปอร์เซ็นต์ `EKPO-UEBTO` มาจาก purchasing value key ผ่าน info record"
  - "**Stock Type** ของที่รับจะเข้าสต็อกช่องไหน `EKPO-INSMK` ตั้งต้นจาก Post to insp. stock ในวัสดุ"
  - "**Goods Receipt** ถ้าไม่ติ๊ก รายการนี้รับของไม่ได้ `EKPO-WEPOS`"
  - "**GR-Bsd IV** ให้บิลจับคู่กับใบรับทีละใบ `EKPO-WEBRE`"
  - "**Tax Code** `EKPO-MWSKZ` MIRO หยิบรหัสนี้ไปคิดภาษี"
```

บันทึกแล้วแถบล่างขึ้น `06 017` "& created under the number &" พร้อมเลข PO บันทึกแล้วไม่ได้แปลว่าผู้ขายได้รับใบแล้ว วิธีส่งและวิธีดูว่าส่งสำเร็จอยู่ท้ายขั้นนี้

ข้อมูลหัวใบเก็บที่ `EKKO` รายการเก็บที่ `EKPO` ส่วนวันส่งกับจำนวนของแต่ละงวดเก็บที่ `EKET` (`EKET-EINDT`, `EKET-MENGE`) ยอดค้างรับคือ `EKET-MENGE` ลบด้วยจำนวนที่รับแล้ว `EKET-WEMNG` PO เก็บเลข PR ต้นทางไว้ที่ `EKPO-BANFN` กับ `EKPO-BNFPO` ส่วน PR เก็บจำนวนที่สั่งไปแล้วไว้ที่ `EBAN-BSMNG` เมื่อสั่งครบ PR จะปิดเอง

| ระบบอ่านจาก material master | ฟิลด์ | ใช้ทำอะไรใน PO |
|---|---|---|
| Purchasing: Order Unit | `MARA-BSTME` | เป็นหน่วยสั่งซื้อเมื่อไม่มี info record |
| Purchasing: Purch. value key | `MARA-EKWSL` | กำหนด tolerance กับรอบทวงของ โดยส่งผ่าน info record |
| Purchasing: Source list | `MARC-KORDB` | ถ้าติ๊กไว้ สั่งได้เฉพาะผู้ขายที่อยู่ใน source list |
| Purchasing: Post to insp. stock | `MARC-INSMK` | เป็นค่าตั้งต้นของช่อง Stock Type |
| Purchasing: GR Processing Time | `MARC-WEBAZ` | คัดลอกไปที่ `EKPO-WEBAZ` ให้ MRP รู้ว่าของพร้อมใช้หลังวันส่งกี่วัน |
| MRP 2: Planned Deliv. Time | `MARC-PLIFZ` | ใช้คิดวันส่งที่ระบบเสนอ เมื่อ info record ไม่มี planned delivery time ถ้าใส่วันเร็วกว่านั้นระบบเตือน |
| Purchase Order Text | long text | เป็นข้อความที่พิมพ์ให้ผู้ขายอ่าน |

สามช่องใน PO ที่คนมักข้าม แล้วเกิดปัญหาตอนรับของหรือลงบิล

- **GR-Based IV** ถ้าติ๊ก บิลต้องอ้างใบรับแต่ละใบ และต้องรับของก่อนจึงลงบิลได้ [@help-a97eb653] เหมาะกับของที่ผู้ขายทยอยส่ง
- **Tax Code** ถ้าปล่อยว่าง คนลงบิลต้องเลือกรหัสภาษีเองใน `MIRO`
- **Deliv. Compl.** ถ้าติ๊ก ระบบถือว่าของที่เหลือจะไม่มาอีก ยอดค้างรับเป็นศูนย์ และ MRP ไม่นับของส่วนนั้น

### ส่ง PO ให้ผู้ขาย

เมื่อบันทึก PO ระบบหา message record คือข้อมูลที่ตั้งไว้ว่าใบแบบนี้หรือผู้ขายรายนี้ให้ส่งทางไหน ถ้าพบก็สร้าง message ให้หนึ่งรายการ [@help-fe7db653] message ในที่นี้คือตัว PO ในรูปที่พร้อมส่ง พร้อมคำสั่งว่าส่งทางไหน ถึงใคร และส่งเมื่อไร [@help-b47fb653] เก็บที่ตาราง `NAST` [@ds-nast] ระบบมาตรฐานใช้ message type ชื่อ NEU ทั้งกับใบใหม่และใบที่แก้แล้วส่งซ้ำ [@help-fb7db653]

1. เปิด `ME22N` ใส่เลข PO แล้วกดปุ่ม Messages จะเห็น message ทุกรายการของใบนี้
2. ดูบรรทัด NEU ถ้าสถานะเป็นสีเขียว ใบนี้ส่งแล้ว ถ้าเป็นสีเหลือง ระบบสร้าง message ไว้แต่ยังไม่ส่ง
3. ใบที่ยังไม่ส่ง ให้เปิด `ME9F` ใส่เลข PO กด Execute เลือกบรรทัด แล้วกด Output Message จอนี้เลือกส่งหลายใบพร้อมกันได้
4. กลับไปดูปุ่ม Messages อีกครั้ง สถานะต้องเปลี่ยนเป็นสีเขียวและมีวันเวลาที่ส่ง

```sapgui
caption: จอ Messages ของ PO 4500001234 ซึ่งส่งเป็นอีเมลถึงผู้ขายแล้ว
tcode: ME22N
title: "Purchase Order 4500001234: Output"
menu: [Edit, Goto, Extras, System, Help]
apptb: [Communication Method, Processing Log, Further Data, Repeat Output, Change Output]
body:
  - table:
      cols: [{h: Status, w: 7}, {h: Out., w: 5}, {h: Description, w: 15}, {h: Medium, w: 15}, {h: Fun, w: 4}, {h: Partner, w: 8}, {h: Lan, w: 4}, {h: Ch., w: 4}, {h: Processing, w: 11}, {h: Time, w: 9}]
      rows:
        - {c: [{v: Green, n: 1}, {v: NEU, n: 2}, New PO printout, {v: External send, n: 3}, {v: VN, n: 4}, "100001", EN, "", 01.12.2026, "10:42:15"], sel: true}
status: {k: S, t: ""}
notes:
  - "สีของไฟบนจอ มาจาก `NAST-VSTAT` ค่า 0 ยังไม่ส่ง, 1 ส่งสำเร็จ, 2 ส่งไม่สำเร็จ"
  - "Message type `NAST-KSCHL`"
  - "ส่งทางไหน `NAST-NACHA` ที่ใช้บ่อยคือ 1 พิมพ์, 5 External send (อีเมล), 6 EDI (ส่งข้อมูลเข้าระบบของผู้ขายโดยตรง)"
  - "ผู้รับ VN คือผู้ขาย (เก็บเป็น LF)"
```

ปุ่ม Further Data บอกเวลาส่ง ซึ่งเก็บที่ `NAST-VSZTP` ค่า 4 ส่งทันทีที่กด Save ค่า 1 กับ 2 รอโปรแกรม `RSNAST00` ที่ตั้งให้รันเป็นรอบ ค่า 3 รอคนกดส่งใน `ME9F` [@help-b47fb653] ใบที่ผู้ขายบอกว่าไม่ได้รับมักติดอยู่ที่ข้อใดข้อหนึ่งในตารางนี้

| สิ่งที่เห็นในจอ Messages | สาเหตุที่พบบ่อย | ทำอย่างไร |
|---|---|---|
| ไม่มีบรรทัด NEU | ไม่มี message record ที่ตรงกับใบนี้ [@help-fe7db653] | สร้างใน `MN04` ระดับประเภทเอกสาร หรือระดับประเภทเอกสาร + purchasing organization + ผู้ขาย ส่วน PO ที่ค้างอยู่ให้พิมพ์ NEU เองในจอนี้แล้ว Save |
| สีเหลือง และ PO ยังไม่อนุมัติครบ | ระบบสร้าง message ไว้แต่ไม่ยอมให้ส่งจนกว่า PO จะอนุมัติ [@help-017eb653] | ตามผู้อนุมัติใน `ME29N` |
| สีเหลือง และ PO อนุมัติแล้ว | เวลาส่งเป็น 1, 2 หรือ 3 จึงต้องรอโปรแกรมหรือรอคนกด | ส่งใน `ME9F` หรือให้ทีมระบบตรวจว่า `RSNAST00` ยังรันอยู่ |
| สีแดง | ผู้ขายไม่มีอีเมลใน vendor master [@help-757db653] ไม่ได้ระบุเครื่องพิมพ์ หรือใบที่แก้ไม่มีช่องที่ต้องพิมพ์เปลี่ยนไปเลย [@help-0d7eb653] | กด Processing Log อ่านเหตุผล แก้ข้อมูล แล้วกด Repeat Output |

จดหมายทวงในบทที่ 7 ออกได้เฉพาะใบที่ส่งให้ผู้ขายแล้ว [@help-107eb653] PO ที่ค้างเป็นสีเหลืองจึงไม่ถูกทวงแม้เลยกำหนดส่ง

::: s4 S/4HANA มีวิธีออกเอกสารแบบใหม่ให้เลือก
S/4HANA ตั้งกฎการส่งในแอป Output Parameter Determination ได้ เช่น ส่งทางอีเมลและใช้แบบฟอร์มไหน [@help-1f58b664] ใบที่ใช้แบบใหม่ไม่ผ่าน `NAST` [@help-46835584] ถ้าสร้าง `MN04` แล้ว PO ยังไม่มีบรรทัด NEU ให้ถามทีมระบบก่อนว่าบริษัทใช้แบบไหน
:::

## ขั้นที่ 3 รับของ MIGO

ของถึงวันที่ 15 ธันวาคม 2026 คลังชั่งได้ 500 KG ใบส่งของเลข DO-7781

1. เปิด `MIGO` บรรทัดบนสุดเลือก Goods Receipt กับ Purchase Order ใส่เลข PO ดูว่า movement type เป็น 101 แล้วกด Enter รายการจาก PO จะขึ้นในตาราง
2. ใส่ Document Date กับ Delivery Note ตามใบส่งของ
3. ตรวจจำนวนในแท็บ Quantity และที่เก็บในแท็บ Where
4. ติ๊ก OK ที่รายการ กด Check แล้วกด Post

จอ `MIGO` ใช้ได้กับการรับ เบิก และโอนทุกแบบ คำอธิบายแต่ละส่วนของจออยู่ในบทที่ 17

```sapgui
caption: MIGO รับของตาม PO 4500001234 ด้วย movement type 101 กรอบล่างคือแท็บ Quantity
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
  - "สองช่องแรกบอกว่าจะทำอะไรและอ้างเอกสารอะไร A01 คือรับของ R01 คืออ้าง PO บางเครื่องไม่แสดงรหัสนำหน้า"
  - "Movement type 101 คือรับตาม PO เก็บที่ `MSEG-BWART`"
  - "เลขใบส่งของ `MKPF-XBLNR` บัญชีใช้ค้นหาใบรับตอนลงบิล"
  - "Posting Date `MKPF-BUDAT` เป็นตัวตัดสินว่าลงงวดไหน"
  - "รายการที่ไม่ติ๊ก OK จะไม่ถูกรับ"
  - "ที่เก็บ `MSEG-LGORT` ถ้า PO ไม่ระบุไว้ คลังต้องใส่เอง"
  - "จำนวนที่เข้าสต็อกจริงในหน่วย Base Unit ดูช่องนี้ก่อนกด Post ทุกครั้ง"
  - "1 ให้ระบบปิดรายการตามเงื่อนไขใน customizing, 2 ปิดทันที, 3 ยังไม่ปิด"
```

Post แล้วแถบล่างขึ้น `MIGO 012` "Material document & posted" ให้จดเลขนี้ลงใบส่งของ การรับครั้งเดียวทำให้เกิด material document, เอกสารบัญชี, ยอดสต็อก และประวัติใน PO พร้อมกัน ถ้าวัสดุเปิด QM ระบบสร้าง inspection lot ให้ฝ่ายคุณภาพ และถ้าคลังใช้ WM ระบบสร้าง transfer requirement เพื่อขนของเข้าชั้น [@help-ac63bd53]

ก่อนให้ Post ระบบตรวจเรื่องเหล่านี้ ส่วนใหญ่อ่านจาก material master

| ตรวจอะไร | อ่านจาก | ถ้าไม่ผ่าน |
|---|---|---|
| มี accounting view ที่ plant นี้ไหม | `MBEW-BKLAS` | `M7 090` Accounting data not yet maintained for material & & |
| งวดวัสดุเปิดอยู่ไหม | `MARV-LFMON` ของ company code | `M7 053` Posting only possible in periods &1 and &2 in company code &3 |
| สถานะวัสดุ | `MARC-MMSTA` | `M7 092` Material &1 has status &3 in plant &2 |
| รับเกินที่สั่งไหม | `EKPO-UEBTO` | `M7 022` & exceeded by & & & |
| ต้องมี batch ไหม | `MARC-XCHPF` | ต้องใส่เลข batch หรือให้ระบบออกเลขให้ |
| หาบัญชีสต็อกเจอไหม | `MBEW-BKLAS` กับ customizing | `M8 147` Account determination for entry & not possible |

บัญชีที่เกิดจากใบรับเป็นดังนี้ Transaction key คือรหัสที่ระบบใช้ค้นเลขบัญชี (บทที่ 18)

| | บัญชี (ตัวอย่าง) | Transaction key | Debit | Credit |
|---|---|---|---|---|
| สินค้าคงเหลือ วัตถุดิบ | 1130100 | BSX | 24,000.00 | |
| GR/IR clearing | 2110900 | WRX | | 24,000.00 |

RM-STEEL-001 เป็น price control V ระบบจึงใช้ราคา PO เป็นมูลค่าที่รับเข้าทั้งก้อน ราคาเฉลี่ยขยับจาก 45.00 เป็น (45,000 + 24,000) ÷ 1,500 = 46.00 ถ้าเป็นวัสดุ price control S ที่มีราคามาตรฐาน 45.00 สต็อกจะขึ้นแค่ 22,500 ส่วนอีก 1,500 เข้าบัญชีผลต่างราคา (transaction key PRD) ทันทีที่รับของ [@help-5d70b653]

ถ้ายังไม่แน่ใจว่าจะรับของไว้หรือไม่ ใช้ movement type 103 รับเข้า GR blocked stock ก่อน จำนวนนี้ยังไม่ลงบัญชีและไม่ลดยอดค้างรับของ PO [@help-d963bd53] เมื่อตกลงรับแล้วใช้ 105 ปล่อยเข้าสต็อก ระบบลงบัญชีตอนนั้น

## ขั้นที่ 4 ตรวจบิล MIRO

ผู้ขายส่งบิลลงวันที่ 16 ธันวาคม คิดตันละ 49,000 แพงกว่า PO ตันละ 1,000 บัญชีเจ้าหนี้ลงบิลวันที่ 17 ธันวาคม

1. เปิด `MIRO` เลือก Transaction เป็น Invoice ถ้าระบบถาม company code ให้ใส่ 1000
2. ใส่ Invoice date, Reference และ Amount ตามกระดาษ แล้วติ๊ก Calculate tax
3. ที่ PO Reference ใส่เลข PO แล้วกด Enter ระบบเสนอรายการที่รับของแล้วแต่ยังไม่ได้ลงบิล
4. แก้ Amount ของรายการเป็นยอดก่อนภาษีบนบิล เพราะระบบเสนอมาที่ราคา PO
5. ดูว่า Balance เป็นศูนย์ กด Simulate เพื่อดูบรรทัดบัญชี แล้วกด Post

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
  - "เลือกว่าเป็นบิล (Invoice) ใบลดหนี้ (Credit memo) หรือปรับราคาทีหลัง (Subsequent debit, Subsequent credit)"
  - "ต้องเป็นศูนย์หรืออยู่ใน tolerance BD จึง Post ได้"
  - "วันที่บนบิล เงื่อนไขจ่ายเงินชุดนี้นับวันครบกำหนดจากวันนี้"
  - "เลขบิลของผู้ขาย `RBKP-XBLNR` ระบบใช้ตรวจว่าลงบิลซ้ำหรือไม่"
  - "ยอดรวมภาษี `RBKP-RMWWR` ให้พิมพ์จากกระดาษ อย่าลอกจากยอดที่ระบบเสนอ"
  - "วันที่เริ่มนับ `RBKP-ZFBDT` บวก 14 วัน ครบกำหนด 30.12.2026"
  - "ระบบเสนอ 24,000.00 ตามราคา PO แก้เป็นยอดจริงบนบิลแล้ว"
```

เมื่อติ๊ก Calculate tax ระบบคิดช่อง Tax amount ให้จาก tax code และยอดรายการ ถ้าภาษีบนกระดาษต่างไปเพราะปัดเศษ ให้เอาเครื่องหมายออกแล้วพิมพ์ยอดตามใบกำกับภาษี

Post แล้วแถบล่างขึ้น `M8 060` "Document no. & created" ระบบสร้างเอกสารสองใบ คือใบ invoice ของ MM (`RBKP`, `RSEG`) กับเอกสารบัญชี (`BKPF`, `BSEG`) ทั้งสองใบโยงกันด้วย `BKPF-AWKEY`

| | บัญชี (ตัวอย่าง) | Transaction key | Debit | Credit |
|---|---|---|---|---|
| GR/IR clearing | 2110900 | WRX | 24,000.00 | |
| สินค้าคงเหลือ วัตถุดิบ | 1130100 | BSX | 500.00 | |
| ภาษีซื้อ | บัญชีภาษีของบริษัท | VST | 1,715.00 | |
| เจ้าหนี้ Siam Steel Supply | 2110100 | จาก vendor master | | 26,215.00 |

ตอนลงบิลระบบอ่าน Accounting 1 อีกครั้ง คือ Valuation Class (`MBEW-BKLAS`), Price Control (`MBEW-VPRSV`) และจำนวนคงเหลือ (`MBEW-LBKUM`) ส่วนต่าง 500 บาทเข้าสต็อก เพราะวัสดุเป็น V และในคลังมีเหล็กไม่น้อยกว่า 500 KG ที่ลงบิล ราคาเฉลี่ยจึงเป็น 69,500 ÷ 1,500 = 46.33

ถ้าเบิกเหล็กไปผลิตก่อนบิลมา ผลจะต่างไป สมมติเบิกไป 1,300 KG เหลือ 200 KG มูลค่า 9,200 (ราคา 46.00) แล้วบิลใบเดียวกันเข้ามา ส่วนต่าง 500 บาทเป็นของเหล็ก 500 KG แต่ในคลังเหลือ 200 KG ระบบจึงใส่เข้าสต็อกแค่ 500 × 200 ÷ 500 = 200 บาท อีก 300 บาทเข้าบัญชีผลต่างราคา 5190100 ราคาเฉลี่ยใหม่คือ 9,400 ÷ 200 = 47.00 เอกสาร SAP เรียกกรณีนี้ว่าไม่มี stock coverage คือสต็อกที่เหลือไม่พอรองรับจำนวนในบิล [@help-6370b653]

## Three-way match และ tolerance

Three-way match คือการเทียบสามอย่างทีละรายการ ได้แก่ที่สั่ง (PO) ที่ได้รับ (GR) และที่ผู้ขายเรียกเก็บ (invoice) ถ้าต่างกันเกินขีดที่ตั้งไว้ (tolerance) บิลยังลงบัญชีได้ แต่ระบบบล็อกไม่ให้จ่าย โดยใส่ R ในช่อง Payment block ของบรรทัดเจ้าหนี้ (`BSEG-ZLSPR`) ผิดแค่รายการเดียวก็บล็อกทั้งใบ [@help-7870b653]

| Key | ตรวจอะไร | ระบบคิดจาก | ผลเมื่อเกินขีด |
|---|---|---|---|
| PP | ราคาต่างจาก PO | ยอดในบิล เทียบกับจำนวนในบิล × ราคา PO | บล็อกเหตุผลราคา P (`RSEG-SPGRP`) |
| DQ | จำนวนเกินที่รับ | ราคา PO × จำนวนในบิลส่วนที่เกินของที่รับแล้วแต่ยังไม่มีบิล | บล็อกเหตุผลจำนวน Q (`RSEG-SPGRM`) |
| DW | บิลมาก่อนรับของ | ราคา PO × จำนวนในบิลสะสม | บล็อกเหตุผลจำนวน Q (`RSEG-SPGRM`) |
| ST | บิลมาก่อนวันส่ง | ยอดรายการ × จำนวนวันที่มาก่อน | บล็อกเหตุผลวันที่ D (`RSEG-SPGRT`) |
| BD | ยอดไม่ลงตัวเป็นเศษสตางค์ | ช่อง Balance บนจอ `MIRO` | ในขีดระบบลงบัญชี small differences ให้ เกินขีด Post ไม่ได้ |
| VP | ราคาเฉลี่ยขยับมากไป | ราคาเฉลี่ยใหม่เทียบกับก่อนลงบิล เป็น % | แค่เตือน ไม่บล็อก |

สูตรในตารางเป็นไปตามเอกสารการตั้ง tolerance [@help-ec236b54] ค่าตั้งแยกราย company code ใน `OMR6` เก็บที่ตาราง `T169G` บริษัทที่เพิ่งเริ่มใช้ระบบมักลืมตั้ง key DW ผลคือบิลทุกใบที่มาก่อนของถูกบล็อกหมด [@help-ec236b54]

บิลของเราแพงกว่า PO 500 บาท หรือ 2.08% ถ้า `OMR6` ตั้ง PP ไว้ที่ 5% บิลจะผ่านโดยไม่มีข้อความ ถ้าตั้งไว้ที่ 2% จอขึ้น `M8 083` "Price too high (tolerance limit of & % exceeded)" และเมื่อ Post จะได้ `M8 075` "Document no. & created (Blocked for payment)"

::: note ผู้ขายแก้ราคาแล้ว บิลไม่หลุดบล็อกเอง
เมื่อแก้ราคาใน PO ให้ตรงแล้ว หรือของที่ขาดตามมาส่งครบ เหตุผลที่บล็อกก็หมดไป แต่บิลยังจ่ายไม่ได้จนกว่าจะมีคนปล่อย [@help-8a70b653] ให้รัน `MRBR` แบบ Release automatically ทุกวัน ระบบปล่อยเฉพาะใบที่เหตุผลหมดแล้ว ใบที่มีคนบล็อกด้วยมือที่หัวเอกสารไม่ถูกปล่อยด้วยวิธีนี้ [@help-7371b653] ส่วนใบที่เหตุผลยังอยู่ ผู้ซื้อต้องตัดสินว่าจะยอมจ่ายหรือให้ผู้ขายแก้บิล จอรายการของ `MRBR` อยู่ในบทที่ 18
:::

ของที่ต้องตรวจคุณภาพก็ทำให้บิลติดบล็อกได้ ถ้าของยังอยู่ใน quality inspection บิลจะติดเหตุผล I จนกว่าฝ่ายคุณภาพจะตัดสินผลตรวจ เมื่อใช้ QM เอกสาร SAP แนะนำให้ติ๊ก GR-Based IV ใน PO ด้วย ระบบจะได้บล็อกเฉพาะบิลของใบรับที่ยังไม่ผ่าน [@help-7b70b653]

## ขั้นที่ 5 จ่ายเงิน

ขั้นนี้เป็นงานของฝ่ายการเงิน สิ่งที่ MM ส่งต่อให้คือยอดเจ้าหนี้ที่มีวันครบกำหนดและไม่ติดบล็อก `F110` จ่ายเป็นสองจังหวะ จังหวะแรกสร้าง payment proposal ซึ่งเป็นรายการที่จะจ่ายให้คนตรวจก่อน จังหวะที่สองจ่ายเฉพาะรายการที่อยู่ใน proposal [@help-77ead353]

1. เปิด `F110` ใส่ Run Date กับ Identification แล้วไปที่แท็บ Parameter
2. กรอกตามรูป กด Save แล้วกลับไปที่แท็บ Status ซึ่งบอกว่ารอบนี้ทำถึงขั้นไหนแล้ว
3. กด Proposal แล้วเปิดรายการมาตรวจ ใบไหนยังไม่ควรจ่ายให้บล็อกไว้ใน proposal
4. กด Payment Run ระบบลงบัญชีและสร้างข้อมูลให้ธนาคาร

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
  - "วันที่รันรอบจ่ายนี้"
  - "รหัสรอบ ตั้งเองได้ ใช้แยกเมื่อรันหลายรอบในวันเดียว"
  - "นับเอกสารที่คีย์ถึงวันนี้ ระบบดูวันที่คีย์ ไม่ได้ดู posting date"
  - "วิธีจ่าย ต้องตรงกับที่อนุญาตไว้ใน vendor master"
  - "วันจ่ายรอบถัดไป ระบบใช้ตัดสินว่าบิลไหนรอไปจ่ายรอบหน้าได้"
```

ความหมายของช่องวันที่เป็นไปตามเอกสาร SAP [@help-31c0cc53] ถ้าบิล 5105601234 ไม่อยู่ใน proposal ให้ดู exception list ซึ่งบอกรายการที่จ่ายไม่ได้พร้อมเหตุผล ที่พบบ่อยคือยังติด payment block R จาก `MIRO` ข้อมูลผู้ขายถูกบล็อก ผู้ขายไม่มีเลขบัญชีธนาคารสำหรับวิธีจ่ายที่เลือก หรือยังไม่ถึงวันครบกำหนด

| | บัญชี (ตัวอย่าง) | Debit | Credit |
|---|---|---|---|
| เจ้าหนี้ Siam Steel Supply | 2110100 | 26,215.00 | |
| เงินฝากธนาคารรอตัดบัญชี | บัญชีพักของธนาคารที่จ่าย | | 26,215.00 |

ถ้าต้องจ่ายด่วนใบเดียว ใช้ `F-53` ลงรายการจ่ายแล้วเลือกบิลที่จะล้างเอง หลังจ่ายแล้ว บรรทัดเจ้าหนี้จะมีเลขเอกสารจ่ายที่ `BSEG-AUGBL` และวันที่ล้างที่ `BSEG-AUGDT` ถ้าสองช่องนี้มีค่า แปลว่าบิลใบนี้จบแล้ว

::: note ภาษีหัก ณ ที่จ่ายตั้งที่ผู้ขาย
ค่าบริการและค่าจ้างในไทยมักต้องหักภาษี ณ ที่จ่าย (withholding tax) คือบริษัทหักเงินส่วนหนึ่งจากยอดที่จ่ายแล้วนำส่งสรรพากรแทนผู้ขาย material master ไม่มีช่องนี้ ข้อมูลอยู่ในส่วน company code ของผู้ขาย ใน ECC และ 1605 เปิด `XK02` แท็บ Withholding tax ใน S/4HANA เปิด `BP` role FLVN00 แท็บ Vendor: Withholding Tax [@help-22f8204c]

- ช่องที่ต้องใส่คือชนิดภาษี (`LFBW-WITHT`) รหัสอัตรา (`LFBW-WT_WITHCD`) และ recipient type (`LFBW-QSREC`) ซึ่งบอกว่ายอดนี้ต้องยื่นในแบบ ภ.ง.ด. 2, 3, 53 หรือ 54 [@ds-lfbw; @help-0d84d053]
- ติ๊กช่อง Subject (`LFBW-WT_SUBJCT`) ของชนิดภาษีนั้นด้วย ถ้าไม่ติ๊ก ตอนลงบิลจะเลือกชนิดภาษีนี้ไม่ได้ [@help-22f8204c] และระบบไม่หักให้
- ชนิดภาษีเป็นตัวกำหนดว่าระบบหักตอนลงบิลหรือตอนจ่ายเงิน การตั้งค่าสำหรับประเทศไทยหักตอนจ่ายเงิน [@help-b983d053] ยอดเจ้าหนี้หลัง `MIRO` จึงยังเต็มจำนวน แล้ว `F110` จ่ายจริงน้อยลงเท่ากับภาษีที่หัก
- ถ้าผู้ขายถูกหักผิดหรือไม่ถูกหัก ให้แก้ที่ข้อมูลผู้ขายก่อนลงบิล อัตราและรายการที่ต้องหักให้ถามฝ่ายบัญชี ตัวอย่างเหล็กในบทนี้ไม่มีการหัก
:::

เมื่อจบรอบ ให้ตรวจยอดรวมตามนี้ บัญชีสต็อก 1130100 เพิ่ม 24,500 (24,000 ตอนรับของ และ 500 ตอนลงบิล) บัญชี GR/IR 2110900 เดบิตกับเครดิตฝั่งละ 24,000 จึงเป็นศูนย์ เจ้าหนี้เป็นศูนย์ และเงินออก 26,215

## ดูว่า PO ถึงขั้นไหนแล้ว (PO history)

เวลามีคนถามว่า PO นี้ถึงไหนแล้ว ให้เปิด `ME23N` กด Other Purchase Order ใส่เลข PO เลือกรายการ แล้วดูแท็บ Purchase Order History ใบรับและบิลทุกใบของรายการนั้นอยู่ที่นี่ ข้อมูลเก็บที่ตาราง `EKBE`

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
  - "GR คือใบรับของ `EKBE-VGABE` = 1"
  - "บรรทัด Tr./Ev. คือยอดรวม ตรงนี้คือจำนวนที่รับแล้วทั้งหมด"
  - "IR-L คือบิล `EKBE-VGABE` = 2"
  - "จำนวนในบิลต้องเท่ากับจำนวนที่รับ ถ้าไม่เท่า GR/IR จะค้าง"
```

## GR/IR ค้างและ MR11

บัญชี GR/IR เป็นที่พักระหว่างใบรับกับบิล [@help-2d70b653] ยอดเป็นศูนย์เมื่อจำนวนที่รับเท่ากับจำนวนในบิล ราคาที่ต่างกันไม่ทำให้ค้าง เพราะ `MIRO` ล้าง GR/IR ตามราคา PO แล้วลงส่วนต่างที่บัญชีอื่น

สมมติผู้ขายเรียกเก็บแค่ 0.480 TO ที่ราคา PO ส่วนอีก 0.020 TO แถมให้ `MIRO` ล้าง GR/IR แค่ 23,040 เหลือเครดิตค้าง 960 ยอดนี้ไม่หายเอง เอกสาร SAP ให้ทางออกไว้สามทาง คือคืนของส่วนที่เกิน ยกเลิกบิล หรือล้างด้วยมือ [@help-5b7fbb53]

การล้างด้วยมือใช้ `MR11` ผลทางบัญชีเหมือนลงบิลส่วนที่เหลือ ฝั่งตรงข้ามของ GR/IR จึงขึ้นกับ price control [@help-3a73b653]

| วัสดุหรือรายการใน PO | ฝั่งตรงข้ามของ GR/IR |
|---|---|
| Price control V และมีสต็อกพอ | บัญชีสต็อก ราคาเฉลี่ยเปลี่ยน |
| Price control V แต่สต็อกไม่พอ | เข้าบัญชีสต็อกตามส่วนที่ยังเหลือ ที่เกินเข้าบัญชีผลต่างราคา |
| Price control S | ผลต่างราคา |
| ซื้อเข้าหน่วยงานหรือสินทรัพย์ | บัญชีและ cost center ใน PO |

วิธีที่ปลอดภัยคือเปิด `MB5S` ทุกเดือนเพื่อดูยอดค้าง ถามผู้ซื้อกับคลังว่ายังมีของหรือบิลตามมาอีกไหม แล้วรัน `MR11` แบบ Prepare List ให้ระบบแสดงรายการก่อน ตรวจแล้วจึงลงบัญชี ถ้าล้างผิด ยกเลิกได้ใน `MR11SHOW` ยอดค้างเดิมจะกลับมา [@help-3773b653] จอรายการของ `MR11` และวิธีอ่านทีละช่องอยู่ในบทที่ 18

::: warn อย่าใช้ MR11 กับรายการที่บิลยังไม่มา
ถ้าล้างไปแล้วบิลมาทีหลัง GR/IR จะค้างใหม่อีกข้าง และราคาเฉลี่ยของวัสดุถูกแก้สองรอบ ให้ล้างเฉพาะรายการที่ผู้ซื้อยืนยันแล้วว่าไม่มีบิลหรือของตามมาอีก
:::

## เมื่อต้องแก้: ยกเลิก คืนของ และลดหนี้

| สถานการณ์ | ใช้อะไร | ผลกับ PO | ผลบัญชี |
|---|---|---|---|
| คีย์รับผิด ของยังอยู่ | 102 ผ่าน `MIGO` เลือก Cancellation อ้างใบรับเดิม (ใน ECC ใช้ `MBST` ได้ด้วย) | ยอดค้างรับกลับมา | กลับรายการของ 101 |
| ของเสีย ส่งกลับผู้ขาย | 122 ผ่าน `MIGO` เลือก Return Delivery อ้าง PO หรือใบรับเดิม | ยอดค้างรับเพิ่มเท่าที่คืน | กลับรายการของ 101 และพิมพ์เอกสารแนบไปกับของได้ |
| ตกลงคืนโดยเปิด PO รับคืน | PO ที่ติ๊ก Returns Item (`EKPO-RETPO`) แล้วลงด้วย 161 | เป็นรายการแยกจาก PO เดิม | สต็อกลด GR/IR ค้างรอใบลดหนี้ |
| รับเข้า GR blocked stock แล้วไม่เอา | 124 | GR blocked stock ลด | ไม่ลงบัญชี เพราะตอนรับ 103 ก็ยังไม่ลง |
| ผู้ขายส่งของมาแทนที่คืนไป | 123 อ้างใบคืน 122 | ยอดค้างที่คืนไว้ปิดลง | เหมือนรับของ |
| ลงบิลผิด | `MR8M` | จำนวนที่ลงบิลแล้วลดกลับ | ลงฝั่งตรงข้ามทุกบรรทัดรวมภาษีซื้อ แล้วต้องล้างคู่บิลกับใบยกเลิกใน FI [@help-4071b653] |
| ผู้ขายออกใบลดหนี้ | `MIRO` เลือก Transaction เป็น Credit memo | จำนวนที่ลงบิลแล้วลดลง | เดบิตเจ้าหนี้ เครดิต GR/IR และภาษีซื้อ |

Credit memo หรือใบลดหนี้ลงกลับข้างกับบิล ฝั่งเจ้าหนี้เป็นเดบิต [@help-3471b653] ฝั่งเครดิตเป็น GR/IR กับภาษีซื้อ (VST) ถ้ายอดลดหนี้ต่างจากมูลค่าที่ล้าง GR/IR ส่วนต่างไปที่สต็อกหรือผลต่างราคาตาม price control [@help-3d71b653] เช่น ผู้ขายลดหนี้เหล็ก 100 KG ที่ราคาในบิล ยอด 4,900 บวกภาษี 343 เจ้าหนี้ลดลง 5,243

Credit memo ลดจำนวนที่ลงบิลแล้วใน PO history ด้วย [@help-3471b653] ถ้าผู้ขายลดแค่ราคาแต่จำนวนเท่าเดิม ให้เลือก Subsequent credit แทน

102 กับ 122 ลงบัญชีเหมือนกัน แต่ใช้คนละกรณี 102 ใช้ยกเลิกใบรับที่คีย์ผิด ส่วน 122 ใช้เมื่อรับของจริงแล้วส่งคืน ระบบกลับทั้งสต็อกและบัญชีที่เกิดตอนรับ และเพิ่มยอดค้างรับของ PO เท่าจำนวนที่คืน [@help-e563bd53] ถ้าคลังใช้ 102 ทุกครั้งเพราะสะดวก คนที่ดึง `MB51` ด้วย 122 เพื่อดูของเสียที่ส่งคืนจะได้ตัวเลขต่ำกว่าจริง

ถ้า PO ติ๊ก GR-Based IV และลงบิลไปแล้ว ต้องยกเลิกบิลก่อนจึงจะคืนของได้ ยกเว้น customizing (`OMBZ`) อนุญาตให้คืนก่อน ในกรณีหลัง ถ้าไม่อยากยกเลิกบิล ให้รับของที่มาแทนโดยอ้างใบคืน บิลเดิมจะยังจับคู่กับใบรับได้ [@help-eb63bd53]

เวลากลับรายการให้อ้างเอกสารเดิมเสมอ ระบบจะใช้มูลค่าของเอกสารเดิมหรือของ PO ถ้าไม่อ้าง ระบบใช้ราคาปัจจุบันใน material master [@help-4963bd53] และอย่าแก้ใบรับที่ผิดด้วยการเบิก 201 เพราะสต็อกจะถูกตัดที่ 46.33 แทนที่จะเป็น 48.00 และยอดค้างรับของ PO ไม่กลับมา

## รูปแบบการซื้ออื่น

PO แต่ละรายการบอกรูปแบบการซื้อด้วยสองช่อง คือคอลัมน์ A (account assignment category `EKPO-KNTTP`) กับคอลัมน์ I (item category `EKPO-PSTYP`) สองช่องนี้กำหนดว่าต้องใส่เลขวัสดุไหม ต้องรับของไหม และต้องมีบิลไหม [@help-a37eb653]

ช่อง I บนจอเป็นตัวอักษร แต่ `EKPO-PSTYP` เก็บเป็นเลข คือ 0 ปกติ, 2 consignment, 3 subcontracting, 5 third-party, 7 stock transfer และ 9 service คนเขียนรายงานต้องกรองด้วยเลข

| รูปแบบ | ช่อง A / ช่อง I | รับของด้วย | บัญชีตอนรับ | บิล |
|---|---|---|---|---|
| ซื้อเข้าสต็อก | ว่าง / ว่าง | 101 | เดบิตสต็อก เครดิต GR/IR | `MIRO` |
| ซื้อแล้วใช้เลย | K / ว่าง | 101 เข้า cost center | เดบิตค่าใช้จ่ายใน PO เครดิต GR/IR | `MIRO` |
| Consignment (ของฝากขาย) | ว่าง / K | 101 K ไม่มีมูลค่า | ไม่มี | ผู้ขายไม่ส่งบิล ตั้งหนี้จากยอดเบิกด้วย `MRKO` |
| Subcontracting (จ้างผลิต) | ว่าง / L | 101 พร้อมตัดวัตถุดิบ 543 | สามคู่ ดูด้านล่าง | `MIRO` เฉพาะค่าจ้าง |
| Stock transport order (โอนข้าม plant) | ว่าง / U | 101 หลังต้นทางจ่ายออกด้วย 351 หรือ 641 | ไม่มี เพราะลงตั้งแต่ตอนจ่ายออก | ไม่มี ถ้าอยู่ใน company code เดียวกัน |
| Service (งานบริการ) | K / D | ใบ service entry sheet | เดบิตค่าใช้จ่าย เครดิต GR/IR | `MIRO` |

### ซื้อเข้าหน่วยงาน (K)

NS-PEN-001 เป็น Material Type NLAG ซึ่งไม่คุมสต็อก PO จึงต้องใส่ K ในช่อง A พร้อม cost center ถ้าเว้นว่างจะเจอ `ME 062` "Account assignment mandatory for material & (enter acc. ass. cat.)" ข้อมูลหน่วยงานเก็บใน `EKKN` (`EKKN-KOSTL`, `EKKN-SAKTO`) เมื่อรับของ ระบบลงค่าใช้จ่ายที่ราคา PO ทันทีและไม่มีสต็อกเพิ่ม ชื่อผู้รับของที่จัดซื้อใส่ไว้ใน PO คลังแก้ตอนรับไม่ได้ [@help-a363bd53] ถ้า PO ติ๊ก GR Non-Valuated ค่าใช้จ่ายจะไปลงตอนลงบิลแทน

วัสดุที่คุมสต็อกอย่าง RM-STEEL-001 ก็ซื้อแบบ K ได้ เช่น ซื้อเหล็กให้แผนกซ่อมบำรุงใช้โดยไม่ผ่านคลัง ยอดนั้นจะไม่เข้าสต็อกและไม่มีผลกับราคาเฉลี่ย

### Consignment (K ในช่อง I)

ของอยู่ในคลังเราแต่ยังเป็นของผู้ขาย ระบบแยกสต็อกไว้ด้วย special stock indicator K และไม่ตีมูลค่า หนี้เกิดเมื่อเราเบิกใช้ ตามราคาใน consignment info record [@help-4c13b953] PO จึงไม่ต้องใส่ราคา ผู้ขายไม่ส่งบิล เราเป็นคนสรุปยอดเบิกแล้วตั้งหนี้ด้วย `MRKO` เป็นรอบ [@help-1e6fb653]

### Subcontracting (L ในช่อง I)

บริษัทส่งวัตถุดิบให้ผู้รับจ้าง แล้วจ่ายเฉพาะค่าจ้างเมื่อได้ชิ้นงานกลับมา ตัวอย่างนี้แยกจากรอบซื้อเหล็กข้างบน งานเชื่อมในโรงงานเต็ม จึงจ้างผู้ขาย 100003 เชื่อมโครง SF-FRAME-001 จำนวน 10 PC ค่าจ้างชิ้นละ 150 บาท โดยส่งเหล็กของเราไปให้ เลขผู้ขายและค่าจ้างเป็นตัวเลขสมมติ

ก่อนจ้างครั้งแรกให้เตรียมข้อมูลตามลำดับนี้

| ต้องมี | ทำที่ | ใช้ทำอะไร |
|---|---|---|
| BOM ของชิ้นงาน | `CS01` ตรวจใน `CS03` | SF-FRAME-001 1 PC ใช้ RM-STEEL-001 12 KG ระบบแตก BOM นี้เพื่อรู้ว่าต้องส่งอะไรให้ผู้รับจ้าง [@help-d161bd53] |
| Purchasing view ของชิ้นงาน | `MM01` เพิ่ม view ที่ plant 1000 | วัสดุที่ผลิตเองมักยังไม่มี ถ้าขาดจะเจอ `ME 046` หรือ `06 771` ทั้งตอนสร้าง info record และตอนเปิด PO |
| Info record ชนิด Subcontracting | `ME11` เลือกช่อง Subcontracting ในจอแรก | เก็บค่าจ้าง 150.00 ต่อ 1 PC ไม่รวมค่าเหล็ก [@help-d161bd53] |
| Special procurement `30` ใน MRP 2 | `MM02` คู่กับ Procurement type F (บทที่ 8) | ให้ MRP ออก PR แบบจ้างทำพร้อมความต้องการเหล็กให้เอง [@help-63adce53] ถ้าจ้างเป็นครั้งคราวไม่ต้องใส่ ผู้ซื้อเปิด PO เองได้ |

1. เปิด `ME21N` ใส่ผู้ขาย 100003 แล้วใส่ Purch. Org 1000, Purch. Group 101 และ Company Code 1000 ในแท็บ Org. Data ของหัวใบ ในรายการพิมพ์ L ที่คอลัมน์ I แล้วใส่ SF-FRAME-001 จำนวน 10 PC วันส่ง 28.12.2026 กด Enter ระบบเสนอค่าจ้างจาก info record และแตก BOM เป็นรายการชิ้นส่วน
2. เลือกแท็บ Material Data แล้วกดปุ่ม Components ตรวจว่าเหล็กเป็น 120 KG (10 × 12) แก้จำนวนได้ถ้าผู้รับจ้างใช้ไม่ตรงสูตร จากนั้นกด Save

```sapgui
caption: PO จ้างเชื่อมโครง กรอบล่างคือรายการชิ้นส่วนที่เปิดจากปุ่ม Components
tcode: ME21N
title: Create Purchase Order
menu: [Purchase Order, Edit, Goto, Environment, System, Help]
apptb: [Document Overview On, Hold, Check, Print Preview, Messages]
body:
  - rows:
      - [{v: NB Standard PO, w: 16, f4: true}, {l: Vendor, v: "100003 Rayong Welding Works", w: 28, f4: true, short: true}, {l: Doc. Date, v: 17.12.2026, w: 12, short: true}]
  - table:
      cols: [{h: Itm, w: 4}, {h: A, w: 3}, {h: I, w: 3}, {h: Material, w: 14}, {h: PO Quantity, w: 9, r: true}, {h: OUn, w: 5}, {h: Deliv. Date, w: 11}, {h: Net Price, w: 9, r: true}, {h: Curr, w: 5}, {h: Per, w: 4}, {h: OPU, w: 5}, {h: Plant, w: 6}, {h: SLoc, w: 5}]
      rows:
        - {c: ["10", "", {v: L, n: 1}, SF-FRAME-001, "10", PC, 28.12.2026, {v: "150.00", n: 2}, THB, "1", PC, "1000", SF01], sel: true}
  - group: "Item 10: Material Data"
    rows:
      - [{l: Material Group, v: SF01, w: 10, f4: true}, {btn: Components, n: 3}, {btn: Explode BOM}]
  - group: "Components of item 10"
    body:
      - table:
          cols: [{h: Item, w: 5}, {h: Material, w: 14}, {h: Description, w: 18}, {h: Reqmt Qty, w: 10, r: true}, {h: UoM, w: 4}, {h: Fix, w: 4}, {h: Reqmt Date, w: 11}, {h: Plant, w: 6}]
          rows:
            - ["0010", RM-STEEL-001, Steel sheet 1.2 mm, {v: "120", n: 4}, KG, {v: "", n: 5}, {v: 18.12.2026, n: 6}, "1000"]
status: {k: S, t: Standard PO created under the number 4500001290}
notes:
  - "L คือ subcontracting เก็บใน `EKPO-PSTYP` เป็น 3"
  - "ค่าจ้างต่อชิ้น ไม่รวมค่าเหล็ก"
  - "เปิดรายการชิ้นส่วน ถ้าแก้ BOM หลังสร้าง PO ให้กด Explode BOM เพื่อดึงใหม่"
  - "10 PC × 12 KG เมื่อแก้จำนวนสั่ง ระบบปรับจำนวนนี้ตามสัดส่วน"
  - "ติ๊ก Fix เมื่อต้องการให้จำนวนชิ้นส่วนคงที่ ไม่เปลี่ยนตามจำนวนสั่ง"
  - "วันที่ต้องส่งเหล็กถึงผู้รับจ้าง คือวันส่งของชิ้นงานลบด้วย planned delivery time ตัวอย่างนี้ 10 วัน"
```

การคิดวันที่และการปรับจำนวนชิ้นส่วนเป็นไปตามเอกสาร SAP [@help-d461bd53; @help-d161bd53] รายการชิ้นส่วนพิมพ์ไปกับ PO ผู้รับจ้างจึงรู้ว่าจะได้รับอะไรจากเรา

3. ส่งเหล็กไปให้ เปิด `MIGO` เลือก Transfer Posting กับ Other ใส่ movement type 541 กับ special stock O ใส่ RM-STEEL-001, plant 1000, RM01 และ 120 KG ฝั่ง Dest ใส่เลขผู้รับจ้าง 100003 ที่ช่อง Vendor แล้วกด Check และ Post ใบนี้ไม่มีเอกสารบัญชี เพราะเหล็กยังเป็นสต็อกที่มีมูลค่าของเรา [@help-e361bd53] MRP ก็ยังมองเห็น [@help-4f13b953] ตรวจผลที่ `MBLB` ต้องเห็น 120 KG อยู่กับผู้ขาย 100003
4. เมื่อโครงเสร็จ เปิด `MIGO` เลือก Goods Receipt กับ Purchase Order ใส่เลข PO แล้วกด Enter ระบบเสนอโครงด้วย 101 และเพิ่มบรรทัดเหล็กด้วย 543 ให้เอง [@help-ec61bd53] ถ้าผู้รับจ้างใช้เหล็กไม่ตรงแผน ให้แก้จำนวนในบรรทัด 543 ก่อน Post

```sapgui
caption: รับโครง 10 PC จากผู้รับจ้าง ระบบเพิ่มบรรทัดตัดเหล็ก 543 ให้เอง
tcode: MIGO
title: "Goods Receipt Purchase Order 4500001290 - MMUSER01"
menu: [Goods Receipt, Edit, Goto, Environment, System, Help]
apptb: [Show Overview, Hold, Check, Post, Help]
body:
  - rows:
      - [{v: A01 Goods Receipt, w: 20, f4: true}, {v: R01 Purchase Order, w: 20, f4: true}, {v: "4500001290", w: 12}, {v: "101", w: 5, f4: true}]
  - table:
      cols: [{h: Line, w: 5}, {h: Mat. Short Text, w: 22}, {h: OK, w: 4}, {h: Qty in UnE, w: 10, r: true}, {h: EUn, w: 5}, {h: SLoc, w: 6}, {h: MvT, w: 5}, {h: S, w: 3}, {h: Vendor, w: 22}]
      rows:
        - {c: ["1", Cabinet frame welded, X, "10", PC, SF01, "101", {v: O, n: 1}, Rayong Welding Works], sel: true}
        - ["2", Steel sheet 1.2 mm, X, {v: "120", n: 2}, KG, {v: "", n: 3}, {v: "543", n: 4}, {v: O, n: 5}, Rayong Welding Works]
status: {k: S, t: Material document 5000005702 posted}
notes:
  - "O ที่บรรทัดโครงบอกแค่ว่าเป็นงานจ้างทำ โครงเข้าเป็นสต็อกปกติของ SF01 (ช่องนี้มาจากประสบการณ์ เอกสาร SAP ไม่ได้ระบุ)"
  - "จำนวนเหล็กที่ใช้จริง แก้ได้ก่อน Post"
  - "ว่างไว้ เพราะเหล็กไม่ได้อยู่ใน storage location ของเรา"
  - "543 ตัดเหล็กออกจากยอดที่อยู่กับผู้รับจ้าง"
  - "O ที่บรรทัดเหล็กคือของเราที่อยู่กับผู้รับจ้าง (บทที่ 17)"
```

ใบรับใบเดียวจึงลงบัญชีสามคู่ [@help-eba8b953] เหล็กคิดที่ราคาเฉลี่ย ณ วันรับ คือ 69,500 ÷ 1,500 ต่อ KG

| คู่ที่ | รายการ | รหัสใน `OBYC` | บัญชี (ตัวอย่าง) | Debit | Credit |
|---|---|---|---|---|---|
| 1 | โครงเข้าคลัง 10 × 700 | BSX | 1130200 | 7,000.00 | |
| 1 | เปลี่ยนแปลงสต็อก (change in stock) | BSV | ตามผังบัญชีบริษัท | | 7,000.00 |
| 2 | ค่าจ้างภายนอก 10 × 150 | FRL | ตามผังบัญชีบริษัท | 1,500.00 | |
| 2 | GR/IR | WRX | 2110900 | | 1,500.00 |
| 3 | วัตถุดิบที่ผู้รับจ้างใช้ | GBB-VBO [@help-da2d9d3e] | ตามผังบัญชีบริษัท | 5,560.00 | |
| 3 | เหล็ก 120 KG | BSX | 1130100 | | 5,560.00 |

รหัสในคอลัมน์ที่สามคือชื่อที่ระบบใช้ค้นเลขบัญชี (บทที่ 18) สามรหัสที่การซื้อปกติไม่ใช้คือ BSV, FRL และ GBB-VBO ให้ฝ่ายบัญชีผูกบัญชีไว้ก่อนรับงานใบแรก ถ้ายังไม่ผูก `MIGO` จะขึ้น `M8 147` สองรหัสแรกมาจากประสบการณ์ ให้เทียบกับ `OBYC` ของบริษัทอีกครั้ง

ต้นทุนจริงของโครงล็อตนี้คือ 1,500 + 5,560 = 7,060 สูงกว่าราคามาตรฐาน 60 บาท ค่าตั้งต้นของระบบไม่ลง 60 บาทนี้เป็นผลต่างราคาตอนรับ เพราะแต่ละบรรทัดมีคู่ของตัวเอง บริษัทที่ต้องการเห็นยอดนี้ในบัญชีผลต่างราคาต้องเปิดใน customizing ของ Inventory Management ถ้าชิ้นงานเป็น price control V สต็อกจะเข้าที่ 7,060 เลย [@help-eba8b953] ส่วน `MIRO` ลงเฉพาะค่าจ้าง 1,500 กับภาษี

ถ้ารู้ทีหลังว่าผู้รับจ้างใช้เหล็กมากหรือน้อยกว่าที่ตัดไป ให้ปรับด้วย Subsequent Adjustment ใน `MIGO` [@help-ef61bd53] เมื่อมี PO จ้างทำหลายใบ `ME2O` แสดงว่าผู้รับจ้างแต่ละรายต้องได้ชิ้นส่วนอะไรอีกเท่าไร และลง 541 จากรายการนั้นได้เลย [@help-e661bd53] ถ้าบริษัทเปิด business function `LOG_MM_OM_1` ไว้ จะใช้ `ME2ON` (Subcontracting Cockpit) แทนได้ [@help-3362167247] จอนี้รวมเอกสารของงานจ้างทำไว้ที่เดียว [@help-cb60bd53]

### Stock transport order (U ในช่อง I)

ใช้เมื่อ plant หนึ่งขอของจากอีก plant โดยมีใบสั่งให้ตามได้ว่าของออกหรือถึงแล้ว ตัวอย่างคือคลังบางนา (plant 1100) ขอ FG-CABINET-001 จำนวน 20 PC จากโรงงานระยอง (plant 1000) แบบที่ง่ายที่สุดมีสามขั้น

1. บางนาเปิด `ME21N` เลือกประเภท UB ใส่ 1000 ที่ช่อง Supplying Plant (`EKKO-RESWK`) แทนผู้ขาย ใส่แท็บ Org. Data เหมือนใบจ้างทำข้างบน ในรายการใส่วัสดุ จำนวน และ Plant 1100 ช่อง I จะเป็น U แล้วกด Save
2. ระยองเปิด `MIGO` เลือก Goods Issue กับ Purchase Order ใส่เลข PO ดูว่า movement type เป็น 351 ใส่ Stor. Loc. FG01 ของระยอง แล้ว Post ของย้ายไปอยู่ใน stock in transit ของบางนา เปิด `MB5T` ต้องเห็น 20 PC
3. เมื่อของถึง บางนาเปิด `MIGO` เลือก Goods Receipt กับ Purchase Order แล้ว Post ด้วย 101 เข้า FG01 ยอดใน `MB5T` จะหายไป

ถ้าต้นทางต้องจัดของ พิมพ์ใบส่ง หรือจองรถ ให้จ่ายออกผ่าน delivery ของ Shipping แทนขั้นที่ 2 ถ้าสอง plant อยู่คนละ company code และต้องออกบิลระหว่างกัน ให้ใช้ PO ประเภท NB ตารางนี้เทียบสามแบบ [@help-5213b953]

| | UB ไม่มี delivery | UB มี delivery | NB ข้าม company code |
|---|---|---|---|
| ใน PO | UB ช่อง I เป็น U ใส่ supplying plant | UB ช่อง I เป็น U ใส่ supplying plant | NB ช่อง I ว่าง ใส่ผู้ขายที่ผูกกับ plant ต้นทาง [@help-ba60bd53] |
| ต้นทางจ่ายออก | 351 ใน `MIGO` | สร้าง delivery แบบ NL จาก `VL10B` แล้ว Post Goods Issue ด้วย 641 | delivery แบบ NLCC แล้ว Post Goods Issue ด้วย 643 |
| ปลายทางรับ | 101 อ้าง PO | 101 อ้าง delivery เพื่อให้สถานะของ delivery เปลี่ยนด้วย [@help-0962bd53] | 101 อ้าง delivery |
| บิล | ไม่มี | ไม่มี | ต้นทางออก billing type IV ปลายทางลงบิลใน `MIRO` |
| บัญชี | มูลค่าย้ายตอนจ่ายออก ใช้ราคาของต้นทาง [@help-0601b953] ตอนรับไม่ลงบัญชี [@help-1e62bd53] | เหมือนแบบแรก | ต้นทางลงสต็อกออกและรายได้ ปลายทางลงสต็อกเข้าคู่กับ GR/IR ที่ราคา PO [@help-2962bd53] |
| view ที่ plant ต้นทาง | Accounting | Basic Data, Accounting, Sales: Sales Org. Data (item category group NORM), Sales: General/Plant Data (loading group, transportation group) [@help-bd60bd53] | เหมือนแบบที่สอง และ MRP [@help-ba60bd53] |
| view ที่ plant ปลายทาง | Basic Data, Purchasing, Accounting | Basic Data, Purchasing, Accounting [@help-bd60bd53] | เพิ่มข้อมูล Sales ของ sales area ที่ใช้คิดเงินระหว่างบริษัท [@help-ba60bd53] |

ระยองกับบางนาในเล่มนี้อยู่ company code เดียวกัน จึงใช้สองแบบแรก แบบที่สองและสามต้องสร้าง plant ปลายทางเป็นลูกค้า และให้ทีม customizing ผูก delivery type กับ supplying plant ไว้ก่อน [@help-bd60bd53] ถ้ายังไม่ผูก แบบ UB จะจ่ายออกได้แค่ใน `MIGO`

### Service (D ในช่อง I)

งานบริการไม่มีของให้รับ คนตรวจรับงานจึงบันทึก service entry sheet ใน `ML81N` แล้วให้ผู้มีอำนาจ accept บิลลงได้หลังใบนี้ถูก accept แล้วเท่านั้น [@help-0ad9bb53]

ใน S/4HANA (ไม่รวม 1605) มี lean services ซึ่งซื้อบริการได้เหมือนซื้อวัสดุ ระบบแยกด้วย Product Type Group 1 (Material) กับ 2 (Service) ที่มาจาก Material Type [@help-ecc31656] และบันทึกผลงานในแอป Manage Service Entry Sheets - Lean Services [@help-4ac8acf8]

## สัญญาซื้อระยะยาวและใบขอราคา

ถ้าซื้อของเดิมจากผู้ขายรายเดิมทั้งปี ทำสัญญาในระบบไว้หนึ่งใบแล้วสั่งโดยอ้างสัญญาได้ ระบบเรียกสัญญากลุ่มนี้ว่า outline agreement มีสองแบบ เก็บใน `EKKO` กับ `EKPO` เหมือน PO

| | Contract | Scheduling agreement |
|---|---|---|
| ตกลงอะไรไว้ | ราคา ช่วงเวลา และจำนวนรวม (quantity contract) หรือมูลค่ารวม (value contract) [@help-037fb653] | ราคา ช่วงเวลา จำนวนรวม และกำหนดส่งเป็นงวด [@help-217fb653] |
| สร้างที่ | `ME31K` | `ME31L` |
| สั่งของแต่ละครั้ง | เปิด PO อ้างสัญญา เรียกว่า release order | เพิ่มงวดส่ง (schedule line) ใน `ME38` ไม่ต้องเปิด PO ใหม่ |
| รับของและลงบิล | อ้าง PO | อ้างเลข scheduling agreement |
| เหมาะกับ | ของที่รู้ยอดทั้งปี แต่ยังไม่รู้วันใช้ | ของที่ใช้ทุกสัปดาห์และส่งถี่ ใบเดียวแทน PO ได้จำนวนมาก [@help-247fb653] |

ตัวอย่าง contract ของเหล็ก 10 TO สำหรับปี 2027 ที่ราคา 48,000 ต่อ TO

1. เปิด `ME31K` ใส่ผู้ขาย 100001 เลือก Agreement Type MK ซึ่งเป็นแบบกำหนดจำนวน (แบบกำหนดมูลค่าคือ WK) ใส่ Purch. Org 1000 กับ Purch. Group 101 แล้วกด Enter
2. ใส่ช่วงวันที่ใช้ได้ 01.01.2027 ถึง 31.12.2027 (`EKKO-KDATB`, `EKKO-KDATE`) แล้วกด Enter
3. ใส่ RM-STEEL-001, Target Quantity 10 TO (`EKPO-KTMNG`), ราคา 48,000 และ Plant 1000 แล้วกด Save
4. ตอนสั่งแต่ละครั้ง เปิด `ME21N` ใส่เลขสัญญากับเลขรายการที่คอลัมน์ Outline Agreement ในตารางรายการ (`EKPO-KONNR`, `EKPO-KTPNR`) ใส่จำนวนกับวันส่ง ราคา ผู้ขาย และเงื่อนไขจ่ายเงินมาจากสัญญา [@help-1b7fb653]
5. ดูว่าสั่งไปแล้วเท่าไรใน `ME33K` เลือกรายการแล้วเปิด release documentation (ตาราง `EKAB`)

Scheduling agreement แบบ LP ส่งงวดให้ผู้ขายทันทีที่ Save ส่วนแบบ LPA งวดที่ใส่ใน `ME38` ยังเป็นข้อมูลภายใน จนกว่าผู้ซื้อจะสร้าง scheduling agreement release ใน `ME84` [@help-217fb653] ถ้าใส่ MRP เป็น 2 ใน source list (บทที่ 7) MRP จะเพิ่มงวดส่งให้เอง

ถ้ายังไม่รู้ว่าจะซื้อจากใคร ให้ขอราคาก่อน เปิด `ME41` สร้างใบขอราคา (RFQ) ส่งให้ผู้ขายหลายราย ใส่ราคาที่แต่ละรายเสนอใน `ME47` แล้วเทียบกันใน `ME49` [@help-797eb653] เอกสารของ S/4HANA ระบุว่าจอ RFQ ชุดนี้จะถูกแทนด้วยแอป Fiori [@help-707eb653]

## ต่างกันตรงไหนใน S/4HANA

::: s4 S/4HANA: สิ่งที่คนย้ายจาก ECC ต้องปรับ
- Material document เก็บในตารางเดียวคือ `MATDOC` แทน `MKPF` กับ `MSEG` [@help-75bcb653] ชื่อเดิมยังอ่านได้ แต่โปรแกรม Z ห้ามเขียนตรง ส่วนยอดสต็อกใน `MARD` และ `MARC` ไม่ถูกเก็บแล้ว ระบบคำนวณสดจาก `MATDOC` ผ่าน CDS view [@help-7a29ed56]
- **รวม 1605:** `MIRO` ยังเขียน `RBKP`, `RSEG`, `BKPF` และ `BSEG` เหมือนเดิม บรรทัดบัญชีชุดเดียวกัน (GR/IR สต็อก ภาษีซื้อ เจ้าหนี้) ลงใน `ACDOCA` ด้วย [@help-fbbc914e] โปรแกรมที่อ่านแต่ `BSEG` จะไม่เห็นมิติของ CO และ Material Ledger ที่อยู่ใน `ACDOCA`
- ผู้ขายเป็น Business Partner สร้างและแก้ใน `BP` ลูกค้าและผู้ขายทุกรายต้องแปลงเป็น BP ก่อนย้ายระบบ [@help-25b46c82] ฟิลด์เดิมอย่าง `LFA1-LIFNR`, `LFB1-AKONT` และ `LFM1-ZTERM` ยังอยู่ และ PO ยังเก็บเลขผู้ขายใน `EKKO-LIFNR` บริษัทส่วนใหญ่ตั้งเลขนี้ให้ตรงกับเลข BP
- การอนุมัติเลือกได้ระหว่าง release strategy กับ flexible workflow
- `ME21N`, `MIGO`, `MIRO` และ `F110` ใช้ใน SAP GUI ได้เหมือนเดิม จอ Fiori ที่ใช้เปิด PO และรับของชุดเดียวกันนี้คือ [](#fig:fiori-po) และ [](#fig:fiori-gr) ส่วน `MBST` และ T-code MB รุ่นเก่าที่ใช้ลงรายการแทนด้วย `MIGO` [@help-39000617] (บทที่ 17)
:::

## ไล่ปัญหาย้อนกลับไปที่ MM01

| อาการ | ดูที่ไหน | ช่องที่มักเป็นต้นเหตุ |
|---|---|---|
| MRP ไม่ออก PR | `MD04` ไม่มีบรรทัด PurRqs | MRP Type เป็น ND หรือ Procurement Type เป็น E |
| PR ไปอยู่กับผู้ซื้อผิดคน | `ME5A` | Purchasing Group (`MARC-EKGRP`) |
| PO ขึ้นหน่วยไม่ตรงกับที่ผู้ขายใช้ | หน่วยและตัวคูณในรายการ PO (`EKPO-UMREZ`) | Order Unit (`MARA-BSTME`) หรือหน่วยใน info record |
| รับของไม่ได้ ขึ้น `M7 090` | `MM03` Accounting 1 | ยังไม่ได้ extend Accounting view ที่ plant นั้น |
| รับได้แต่ของเข้า quality inspection | `MIGO` ช่อง Stock type | Post to insp. stock (`MARC-INSMK`) หรือ inspection type |
| ลงบัญชีสต็อกผิดบัญชี | เอกสารบัญชีของ `MIGO` | Valuation Class (`MBEW-BKLAS`) |
| ส่วนต่างบิลเข้า 5190100 ทุกครั้ง | เอกสารบัญชีของ `MIRO` | Price Control เป็น S หรือสต็อกไม่พอตอนลงบิล |
| บิลถูกบล็อกเหตุผล I | `MIR4`, `MRBR` | ของยังอยู่ใน quality inspection |

::: check จบรอบแล้วต้องเป็นแบบนี้
- PO history มีใบรับกับบิลจำนวนเท่ากัน
- `MB5S` ไม่มียอดค้างของ PO นี้
- `MB5B` หรือ `MMBE` ได้ 1,500 KG และราคาเฉลี่ยใน Accounting 1 เป็น 46.33
- บรรทัดเจ้าหนี้มีเลขเอกสารล้างจาก `F110`
:::
