# Accounting และ Costing

ใน Accounting 1 มีช่องที่ต้องกรอกเองแค่สี่ช่อง คือ Valuation Class, Price control, ราคา และ Price Unit แต่ถ้าใส่ผิดจะแก้ยาก เพราะทุกเอกสารรับจ่ายหลังจากนั้นลงบัญชีและตีราคาตามค่านี้ บทนี้ใช้ RM-STEEL-001 เป็นตัวอย่างของที่ซื้อเข้า และ FG-CABINET-001 เป็นตัวอย่างของที่ผลิตเอง ราคา เลขบัญชี และเลขเอกสารทุกตัวเป็นค่าสมมติ

ข้อมูลชุดนี้เก็บที่ระดับ **valuation area** คือขอบเขตที่วัสดุหนึ่งตัวใช้ราคาเดียวกัน บริษัทเลือกครั้งเดียวตอนขึ้นระบบว่าจะให้เป็น plant หรือ company code [@help-2315c453] บริษัทตัวอย่างใช้ plant ดังนั้น plant 1000 กับ 1100 มีราคาและ valuation class ต่างกันได้ บริษัทที่ใช้ Costing view ต้องเลือกระดับ plant เท่านั้น [@help-2615c453] ดูค่าที่ตั้งไว้ได้ที่ `OX14`

## สี่ view แบ่งงานกันอย่างไร

| View | เก็บเรื่องอะไร | เจ้าของข้อมูล | ตารางหลัก | Maintenance status |
|---|---|---|---|---|
| Accounting 1 | บัญชีสต็อกของวัสดุ ราคา และวิธีคุมราคา | บัญชีต้นทุน | `MBEW` | B |
| Accounting 2 | ราคาสำหรับปิดงบเมื่อราคาตลาดต่ำกว่าทุน และการตีราคาแบบ LIFO (เข้าหลังออกก่อน) | บัญชีการเงิน | `MBEW` | B |
| Costing 1 | ข้อมูลที่ใช้คำนวณต้นทุนมาตรฐาน เช่น คิดครั้งละกี่ชิ้น | บัญชีต้นทุนร่วมกับฝ่ายผลิต | `MARC`, `MBEW` | G |
| Costing 2 | ต้นทุนมาตรฐานของงวดก่อน งวดนี้ และงวดหน้า | บัญชีต้นทุน | `MBEW` | G |

ราคากับ valuation class แสดงทั้งใน Accounting และ Costing แต่เป็นข้อมูลชุดเดียวกัน เมื่อมีค่าแล้วให้แก้จากฝั่ง Accounting ฝั่ง Costing แสดงให้ดูอย่างเดียว [@help-2315c453]

## Accounting 1 บน ECC

ช่องที่เน้นไว้ในรูปคือสี่ช่องที่ต้องกรอกเอง ช่องอื่นปล่อยว่างหรือระบบใส่ให้

```sapgui
caption: Accounting 1 ของวัตถุดิบบน ECC ที่ยังไม่ใช้ material ledger
tcode: ""
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Accounting 1, Accounting 2, Costing 1, Costing 2, Plant stock]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: "Steel sheet 1.2 mm", w: 34, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: KG, w: 5, ro: true, d: Kilogram}, {l: Valuation Category, v: "", w: 3, f4: true, n: 1}]
      - [{l: Currency, v: THB, w: 5, ro: true}, {l: Current period, v: "12 2026", w: 9, ro: true, n: 2}]
      - [{l: Price determ., v: "", w: 3, f4: true}, {cb: false, l: ML act.}]
  - group: Current valuation
    rows:
      - [{l: Valuation Class, v: "3000", w: 6, f4: true, hot: true, n: 3}]
      - [{l: "VC: Sales order stk", v: "", w: 6, f4: true, n: 4}, {l: Proj. stk val. class, v: "", w: 6, f4: true}]
      - [{l: Price control, v: V, w: 3, f4: true, hot: true, n: 5}, {l: Price Unit, v: "1", w: 6, hot: true, n: 6}]
      - [{l: Moving price, v: "45.00", w: 12, hot: true, n: 7}, {l: Standard price, v: "", w: 12}]
      - [{l: Total Stock, v: "1,000", w: 12, ro: true, n: 8}, {l: Total Value, v: "45,000.00", w: 14, ro: true}]
      - [{l: Future price, v: "", w: 12, n: 9}, {l: Valid from, v: "", w: 11}]
      - [{btn: Previous period/year}, {btn: Std cost estimate}]
status: {k: S, t: ""}
notes:
  - "**Valuation Category** ถ้าทั้ง plant ใช้ราคาเดียวให้ปล่อยว่าง ใส่เมื่อทำ split valuation คือวัสดุตัวเดียวมีหลายราคา"
  - "**Current period** คืองวด MM ปัจจุบันจาก `MARV` ถ้าไม่ตรงเดือนจริง แปลว่ายังไม่ได้เลื่อนงวด (บทที่ 15)"
  - "**Valuation Class** กำหนดว่าสต็อกของวัสดุนี้ลงบัญชีสินค้าคงเหลือตัวไหน"
  - "**VC: Sales order stk** และ **Proj. stk val. class** ใส่เมื่ออยากให้สต็อกที่ผูกกับ sales order หรือ project ลงคนละบัญชีกับสต็อกปกติ"
  - "**Price control** ใส่ V ถ้าใช้ราคาเฉลี่ย ใส่ S ถ้าใช้ราคามาตรฐาน"
  - "**Price Unit** บอกว่าราคาที่พิมพ์เป็นราคาต่อกี่หน่วย"
  - "**Moving price** ต้องใส่เมื่อเลือก V ส่วน **Standard price** ต้องใส่เมื่อเลือก S"
  - "**Total Stock** และ **Total Value** ระบบคำนวณให้ พิมพ์เองไม่ได้"
  - "**Future price** ราคาที่ตั้งไว้ล่วงหน้า ยังไม่มีผลจนกว่าจะ release"
```

| ช่องบนจอ | เก็บที่ | ใส่อะไรกับ RM-STEEL-001 | ระบบเอาไปใช้ทำอะไร |
|---|---|---|---|
| Valuation Category | `MBEW-BWTTY` | ว่าง | กำหนดว่าจะแยกราคาตามเกณฑ์ใด ใช้เมื่อทำ split valuation |
| Valuation Class | `MBEW-BKLAS` | 3000 | หาเลขบัญชีที่ผูกไว้ใน `OBYC` ทุกครั้งที่รับหรือจ่าย |
| VC: Sales order stk | `MBEW-EKLAS` | ว่าง | หาบัญชีของ sales order stock (special stock E) |
| Proj. stk val. class | `MBEW-QKLAS` | ว่าง | หาบัญชีของ project stock (special stock Q) |
| Price control | `MBEW-VPRSV` | V | กำหนดว่าจะใช้ราคาช่องไหนตีมูลค่าเวลารับหรือจ่าย |
| Price Unit | `MBEW-PEINH` | 1 | หารราคาให้เป็นราคาต่อ 1 หน่วย |
| Moving price | `MBEW-VERPR` | 45.00 ตอนสร้าง | หลังจากนั้นระบบคำนวณใหม่เองเมื่อรับของหรือลง invoice |
| Standard price | `MBEW-STPRS` | ว่าง | เป็นราคาคงที่ของวัสดุที่ใช้ S |
| Total Stock | `MBEW-LBKUM` | ระบบใส่ | แสดงปริมาณที่มีมูลค่าทั้ง valuation area |
| Total Value | `MBEW-SALK3` | ระบบใส่ | แสดงมูลค่าสต็อก ผลรวมของทุกวัสดุที่ใช้บัญชีเดียวกันต้องเท่ากับยอดบัญชีสินค้าคงเหลือ (transaction key BSX) |
| Future price, Valid from | `MBEW-ZKPRS`, `MBEW-ZKDAT` | ว่าง | กลายเป็นราคาปัจจุบันเมื่อถึงวันที่กำหนดและมีคน release |
| ML act. | `MBEW-MLMAA` | ระบบใส่ | บอกว่าวัสดุนี้ใช้ material ledger (ML) ซึ่งเป็นส่วนที่เก็บมูลค่าสต็อกได้หลายสกุลเงิน |
| Price determ. | `MBEW-MLAST` | ว่าง ถ้าไม่ใช้ ML | 2 = คิดราคาทีละรายการ 3 = คิดราคารายงวด ใช้กับ actual costing (การคิดต้นทุนจริงตอนสิ้นงวด) |

ปุ่ม **Previous period/year** เปิดค่าของงวดก่อนและปีก่อน ปุ่ม **Std cost estimate** เปิดผลคำนวณต้นทุนมาตรฐาน [@help-2315c453] ค่าของงวดก่อนเก็บในฟิลด์ที่ขึ้นต้นด้วย VM และค่าของปีก่อนขึ้นต้นด้วย VJ เช่น `MBEW-VMKUM`, `MBEW-VMVER`, `MBEW-VJSAL`

### Total Stock มากกว่ายอดที่หยิบได้

Total Stock นับของทุกประเภทที่มีมูลค่าใน valuation area ทั้ง unrestricted, quality inspection, blocked, ของที่กำลังโอน และของเราที่ฝากไว้กับลูกค้าหรือผู้รับจ้าง [@help-0712c453] จึงมักมากกว่าช่อง unrestricted ใน `MMBE` ของฝากขายจากผู้ขาย ไม่นับ เพราะยังไม่ใช่ของเราและไม่มีมูลค่าในบัญชี [@help-4c13b953] ส่วน sales order stock กับ project stock ที่มีมูลค่าเก็บอยู่คนละตาราง ถ้าต้องเทียบยอดกับบัญชีให้ใช้ `MB5L` (บทที่ 18)

ราคาบนจอเป็นค่าที่ปัดเศษแล้ว เวลาตีมูลค่าจริงระบบใช้มูลค่ารวมหารด้วยปริมาณรวม [@help-6a5eb653] เช่น สต็อก 1,500 KG มูลค่า 69,500 จอแสดงราคา 46.33 แต่เมื่อเบิก 100 KG ระบบตัด 4,633.33 ถ้าเอา 46.33 ไปคูณใน Excel จะได้ 4,633.00 ซึ่งไม่ตรงกับบัญชี

## Accounting 1 บน S/4HANA

```sapgui
caption: Accounting 1 บน S/4HANA ราคาย้ายไปอยู่ในตารางแยกตามสกุลเงิน
tcode: ""
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Accounting 1, Accounting 2, Costing 1, Costing 2, Plant stock]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: "Steel sheet 1.2 mm", w: 34, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: General Valuation Data
    rows:
      - [{l: Total Stock, v: "1,000", w: 12, ro: true}, {l: Base Unit of Measure, v: KG, w: 5, ro: true}]
      - [{l: Valuation Class, v: "3000", w: 6, f4: true, hot: true}, {l: Valuation Category, v: "", w: 3, f4: true}]
      - [{l: "VC: Sales Order Stk", v: "", w: 6, f4: true}, {l: Proj. Stk Val. Class, v: "", w: 6, f4: true}]
      - [{l: Price Determ., v: "2", w: 3, f4: true, d: Transaction-Based, n: 1}, {btn: Mat. Price Analysis, n: 2}]
  - group: Prices and Values
    table:
      cols: [{h: "", w: 24}, {h: Company code currency, r: true, w: 24}, {h: Group currency, r: true, w: 22}]
      rows:
        - [{v: Currency, n: 3}, THB, USD]
        - [Standard Price, "0.00", "0.00"]
        - [{v: Per. Unit Price, n: 4}, "45.00", "1.29"]
        - [Price Unit, "1", "1"]
        - [{v: Price Control, n: 5}, V, V]
        - [Inventory Value, "45,000.00", "1,285.71"]
    rows:
      - [{btn: Std Cost Estimate}]
status: {k: S, t: ""}
notes:
  - "**Price Determ.** 2 ใช้ได้กับทั้ง S และ V ส่วน 3 ใช้กับ S เท่านั้น และมีไว้ใช้คู่กับ actual costing"
  - "**Mat. Price Analysis** เปิด `CKM3N` ของวัสดุตัวนี้"
  - "แต่ละคอลัมน์คือสกุลเงินหนึ่งชุด จำนวนคอลัมน์ขึ้นกับที่บริษัทตั้งไว้ใน material ledger อัตราในรูปสมมติ 35 บาทต่อดอลลาร์"
  - "**Per. Unit Price** คือช่องเดียวกับ Moving price ของ ECC ใส่ราคาที่นี่เมื่อ Price Control เป็น V"
  - "**Price Control** ใส่ V หรือ S ความหมายเหมือน ECC"
```

ช่องที่ต้องกรอกยังเป็นสี่ช่องเดิมเหมือน ECC ส่วนตำแหน่งและชื่อป้ายอาจต่างจากรูปตาม release และการตั้งค่าของบริษัท ECC และ 1605 ที่ใช้ material ledger อยู่แล้วก็เห็นจอคล้ายรูปนี้ ถ้าไม่ได้ใช้ ให้ดูรูปในหัวข้อ Accounting 1 บน ECC แทน ก่อนใช้งานให้ตรวจสี่ช่องใน Accounting 1 ตามที่เอกสาร SAP แนะนำ คือ ML act., Price determ., Price control และ Valuation class [@help-69f1d353ca]

::: s4 S/4HANA: อะไรเปลี่ยนในเรื่องมูลค่า
- **S/4HANA ทุกระบบต้องใช้ material ledger** ส่วน actual costing จะใช้หรือไม่ก็ได้ [@help-97f1d353] ตั้งแต่ release 1610 สองเรื่องนี้แยกเป็นคนละ component และ material ledger เก็บมูลค่าหลายสกุลเงินร่วมกับ universal journal [@help-bcd6cc53] การมี material ledger จึงไม่ได้แปลว่าต้องปิด actual costing ทุกเดือน
- **อย่าใส่ Price Determ. 3 ถ้าไม่ได้ใช้ actual costing** เอกสาร SAP ไม่แนะนำให้ใช้ค่านี้ในกรณีนั้น [@help-6cf1d353]
- **หลายคนบันทึกรับจ่ายวัสดุ V ตัวเดียวกันพร้อมกันได้ดีขึ้น** ระบบที่ขึ้นใหม่ใช้การล็อกแบบที่ไม่ต้องรอกันเป็นค่าเริ่มต้นและปิดไม่ได้ ระบบที่ย้ายมาจาก ECC เลือกเปิดเองได้ แต่เปิดแล้วย้อนกลับไม่ได้ [@help-c966c712] ผลข้างเคียงคือวัสดุ S จะไม่มีราคา moving average ให้ดูเทียบอีก [@help-73a2b953]
- **ตาราง FMLT_PRICE เป็นทางเลือกของระบบที่มีข้อมูลราคามาก** ใช้เก็บราคาแทนแถวรายงวดใน `CKMLPP`, `CKMLCR` และ `CKMLPR` มีตั้งแต่ release 2023 และต้องขอสิทธิ์เปิดใช้จาก SAP ก่อน [@help-085ebc97] ถ้าบริษัทเปิดแล้ว ให้ทดสอบรายงาน Z ที่อ่านราคาจากตาราง CKML ใหม่
:::

## Valuation Class: เลขสี่หลักที่เลือกบัญชีให้

วัสดุแต่ละตัวไม่ได้มีบัญชีของตัวเอง วัสดุที่คล้ายกันใช้บัญชีสินค้าคงเหลือร่วมกัน โดยจัดกลุ่มด้วย valuation class บริษัทตัวอย่างใช้ค่าตามตารางนี้

| Material Type | ตัวอย่างในเล่ม | Valuation class | บัญชีสต็อก (ตัวอย่าง) |
|---|---|---|---|
| ROH | RM-STEEL-001 | 3000 | 1130100 |
| HALB | SF-FRAME-001 | 7900 | 1130200 |
| FERT | FG-CABINET-001 | 7920 | 1130300 |
| HAWA | TG-LOCK-001 | 3100 | 1130400 |
| VERP | PK-CARTON-001 | 3050 | 1130500 |
| ERSA | SP-BEARING-001 | 3040 | 1130600 |

::: warn อย่าเลือก valuation class จากคำอธิบายที่ฟังดูใกล้เคียง
F4 ของ ROH อาจมี 3000, 3001, 3002 ที่ชื่อคล้ายกัน ถ้าไม่แน่ใจให้เปิด `MM03` ดูวัสดุกลุ่มเดียวกันที่ใช้มานาน หรือถามบัญชีต้นทุน ถ้าเลือกผิด ระบบจะไม่เตือน เพราะทุกค่าในรายการใช้กับ Material Type นั้นได้ กว่าจะรู้มักเป็นตอนบัญชีปิดงบ
:::

รายการใน F4 ขึ้นกับ Material Type ตามแผนภาพนี้

```flow
caption: Material Type จำกัดว่าเลือก valuation class ไหนได้ แล้ว valuation class จึงพาไปหาบัญชี
nodes:
  - {id: t134, at: [0, 0], t: T134, s: Material Type, k: table, fields: ["*MTART = ROH", "KKREF = 0001", "VPRSV = V"]}
  - {id: t025, at: [1, 0], t: T025, s: Valuation Class, k: table, fields: ["*BKLAS = 3000", "KKREF = 0001"]}
  - {id: mbew, at: [2, 0], t: MBEW, s: ค่าที่ผู้ใช้เลือก, k: table, fields: ["*MATNR, BWKEY", "BKLAS = 3000"]}
  - {id: t030, at: [3, 0], t: T030, s: ตั้งด้วย OBYC, k: table, fields: ["*KTOSL = BSX", "*BKLAS = 3000", "KONTS = 1130100"]}
  - {id: omsk, at: [0, 1], t: OMSK, s: ผูกสามอย่างนี้ในจอเดียว, k: sap}
  - {id: err, at: [2, 1], t: M3 180, s: เลือกนอกกลุ่มที่อนุญาต, k: warn}
edges:
  - [t134, t025, KKREF ตรงกัน]
  - [t025, mbew, ให้เลือก]
  - [mbew, t030, หาบัญชี]
  - [omsk, t134, ตั้งค่า, {o: t, i: b}]
  - [mbew, err, ไม่ผ่าน, {o: b, i: t, dash: true}]
```

Material Type กับ valuation class เชื่อมกันด้วยรหัสกลางชื่อ **account category reference** (`T134-KKREF` และ `T025-KKREF`) Material Type กำหนดว่าใช้รหัสกลางตัวไหน แล้วรหัสกลางกำหนดว่ามี valuation class ใดให้เลือก [@help-28eb4596] คำอธิบายที่เห็นใน F4 มาจาก `T025T` และ `T025L`

Material Type เดียวมีหลาย valuation class ได้ ถ้าบริษัทอยากแยกเหล็กกับสารเคมีคนละบรรทัดในงบ ให้สร้าง valuation class เพิ่มใต้ account category reference เดิม แล้วผูกบัญชีใน `OBYC` ไม่ต้องสร้าง Material Type ใหม่ ถ้าลืมผูกบัญชี การรับของใบแรกจะไม่ผ่านและขึ้น `M8 147` (บทที่ 18)

## Price Control: V หรือ S

ใส่ V กับของที่ซื้อเข้า และใส่ S กับของที่ผลิตเอง เอกสาร SAP แนะนำ V สำหรับวัตถุดิบและของซื้อมาขายไป และ S สำหรับของกึ่งสำเร็จรูปและสินค้าสำเร็จรูป ส่วนบริษัทที่ใช้ actual costing ควรใช้ S ทั้งหมด [@help-d3f0d353]

เมื่อเลือก **V (moving average price)** ระบบคิดราคาเฉลี่ยใหม่ทุกครั้งที่รับของหรือลง invoice ในราคาที่ต่างจากเดิม เมื่อเลือก **S (standard price)** ราคาจะคงที่ และผลต่างทั้งหมดไปลงบัญชีผลต่างราคา (price difference, transaction key PRD) [@help-6a5eb653] ตารางนี้ใช้เหตุการณ์ชุดเดียวกันเทียบให้เห็นความต่าง

| เหตุการณ์ | ถ้า RM-STEEL-001 เป็น V 45.00 | ถ้าเป็น S 45.00 |
|---|---|---|
| ตั้งต้น 1,000 KG | มูลค่า 45,000 | มูลค่า 45,000 |
| รับ 500 KG ราคา PO 48.00 | มูลค่าสต็อกเพิ่ม 24,000 ราคาใหม่ 46.00 | มูลค่าสต็อกเพิ่ม 22,500 ผลต่าง 1,500 ลงบัญชี PRD |
| Invoice มาในราคา 49.00 | มูลค่าสต็อกเพิ่มอีก 500 ราคาใหม่ 46.33 | ผลต่างอีก 500 ลงบัญชี PRD ราคายังเป็น 45.00 |
| มูลค่าสต็อกสุดท้าย | 69,500 | 67,500 |
| ผลต่างในงบกำไรขาดทุน | 0 | 2,000 |

แต่ละแบบมีข้อที่ต้องระวังต่างกัน

| เลือก | เหมาะกับ | สิ่งที่ต้องระวัง |
|---|---|---|
| V | ของที่ซื้อจากภายนอก ราคาขยับบ่อย และอยากให้มูลค่าสต็อกใกล้ราคาที่ซื้อจริง | ถ้าพิมพ์ราคาหรือหน่วยผิดในใบเดียว ราคาเฉลี่ยจะเพี้ยนทันที และใบเบิกหลังจากนั้นจะใช้ราคาที่เพี้ยน |
| S | ของที่ผลิตเอง มี BOM กับ routing (ขั้นตอนการผลิต) และอยากวัดผลต่างการผลิต | ต้องคำนวณและ release ต้นทุนเป็นรอบ และต้องมีคนตรวจบัญชีผลต่าง |

ถ้าใช้ V กับของผลิตเอง ราคาอาจพุ่งทั้งที่ของไม่ได้แพงขึ้น เพราะตอนสิ้นงวดผลต่างของใบสั่งผลิตหลายใบถูกโอน (settle) เข้าสต็อกที่เหลืออยู่ไม่กี่ชิ้น เอกสาร SAP มีตัวอย่างคำนวณเรื่องนี้ [@help-bef1d353]

ค่าที่ระบบเสนอมาจาก Material Type (`T134-VPRSV`) ถ้าบริษัทตั้งบังคับไว้ (`T134-KZVPR`) จะเปลี่ยนเป็นค่าอื่นไม่ได้ ดูการตั้งค่านี้ได้ที่ `OMS2`

::: case ราคาเหล็กเหลือ 7.54 บาทเพราะใบรับใบเดียว
ผู้ซื้อเปิด PO เป็น TO แต่ใส่ราคาต่อ KG คือ 48.00 แทนที่จะเป็น 48,000.00 เมื่อรับเข้า 5 TO ระบบจึงคิดว่าได้เหล็ก 5,000 KG มาในราคา 240 บาท สต็อกเดิม 1,000 KG มูลค่า 45,000 กลายเป็น 6,000 KG มูลค่า 45,240 ราคาเฉลี่ยตกจาก 45.00 เหลือ 7.54 ถ้าสต็อกเดิมเหลือแค่ 10 KG มูลค่า 450 ราคาจะเหลือ 0.14 บาท

ใบเบิกทุกใบที่ออกก่อนมีคนเห็นจะใช้ราคานี้ วิธีแก้คือกลับรายการรับของ แก้ PO แล้วรับใหม่ ส่วนใบเบิกที่ออกไปแล้วต้องให้บัญชีปรับ
:::

### เปลี่ยน price control ภายหลัง

วัสดุที่มีสต็อกแล้วยังเปลี่ยน price control ได้ ภายใต้เงื่อนไขในตารางนี้ [@help-7f5eb653]

| ทิศทาง | ทำได้เมื่อ | ผลกับมูลค่าสต็อก |
|---|---|---|
| S เป็น V | ทำได้ทุกเมื่อ | ไม่เปลี่ยน |
| V เป็น S | ทำได้ ยกเว้นวัสดุเป็น header ของ split valuation หรือ standard price มาจาก cost estimate (ผลคำนวณต้นทุน) และไม่เท่ากับ moving average price | ไม่เปลี่ยน |

ยังมีเงื่อนไขอื่นที่ทำให้เปลี่ยนไม่ได้ เช่น Material Type บังคับค่าไว้ หรือวัสดุใช้ Price Determ. 3 ซึ่งต้องเป็น S [@help-5af1d353] ข้อความที่จะเห็นคือ `M3 551` "You cannot change the price control indicator" หรือ `M3 160` "Price control cannot be changed (cost component split exists)" ถ้าระบบยอมให้เปลี่ยน ให้ทำต้นงวดหลังเลื่อนงวดแล้ว เพราะการบันทึกรายการย้อนงวดต้องใช้ price control เดียวกันทั้งสองงวด (`M7 087`)

## Price Unit และวิธีเก็บราคาเศษสตางค์

ช่องราคาเก็บทศนิยมได้เท่าสกุลเงิน เงินบาทจึงได้สองตำแหน่ง ของชิ้นเล็กที่ราคา 0.0375 บาทพิมพ์ตรง ๆ ไม่ได้ ให้ใส่เป็นราคาต่อหลายชิ้นแทน เช่น 37.50 บาทต่อ 1,000 ชิ้น

| วิธีใส่ | Price Unit | ราคาที่ระบบเก็บ | มูลค่าของ 100,000 ชิ้น |
|---|---|---|---|
| ปัดเป็น 0.04 | 1 | 0.04 ต่อ 1 ชิ้น | 4,000.00 (สูงไป 6.7%) |
| ใส่ราคาต่อ 1,000 ชิ้น | 1000 | 37.50 ต่อ 1,000 ชิ้น | 3,750.00 |

- วัสดุ S ต้องระวังเรื่องนี้มากที่สุด เพราะระบบใช้ราคาที่ปัดแล้วตีมูลค่าจริง ส่วนวัสดุ V ระบบใช้มูลค่าหารด้วยปริมาณ ราคาที่ปัดแล้วมีไว้แสดงบนจอเท่านั้น
- Price Unit ใน material master ไม่เกี่ยวกับ price unit ใน PO (`EKPO-PEINH`) ฝ่ายซื้อจะตกลงราคาต่อ 100 ขณะที่บัญชีเก็บราคาต่อ 1,000 ก็ได้
- Costing Lot Size ห้ามเล็กกว่า Price Unit (`M3 406`) จึงต้องตั้ง Price Unit ก่อน แล้วค่อยตั้ง lot size
- เมื่อเปลี่ยน Price Unit ใน `MM02` ระบบแปลงราคาให้ตามสัดส่วน ถ้าทศนิยมไม่พอจะเตือน `M3 137` ถ้าต้องเปลี่ยนราคาพร้อมกันให้ทำใน `MR21`

::: warn ราคาถูกแต่ Price Unit ผิด
SF-FRAME-001 ราคา 700.00 ต่อ 1 PC ถ้าใส่ Price Unit เป็น 10 ระบบจะตีมูลค่าแค่ชิ้นละ 70 บาท แต่บนจอยังเห็นเลข 700.00 เหมือนเดิม เวลาตรวจราคาจึงต้องอ่านสองช่องนี้คู่กัน
:::

## Split Valuation: วัสดุเดียว หลายราคา

ใช้เมื่อของรหัสเดียวกันต้องเก็บราคาแยกกัน เช่น ของผลิตเองกับของซื้อนอก ของในประเทศกับของนำเข้า ของใหม่กับของซ่อม **valuation category** บอกว่าแยกด้วยเกณฑ์อะไร ส่วน **valuation type** คือชื่อของแต่ละกลุ่มราคา เช่น LOCAL กับ IMPORT ระบบมาตรฐานมีตัวอย่างให้ เช่น B แยกตามวิธีจัดหา H แยกตามแหล่งที่มา และ X แยกตาม batch โดยระบบสร้าง valuation type ให้เองตอนรับของ [@help-f65eb653]

ตัวอย่างนี้สมมติว่าโรงงานอยากแยกเหล็กในประเทศกับเหล็กนำเข้า ในบทอื่น RM-STEEL-001 ใช้ราคาเดียวตามปกติ ข้อมูลในตาราง `MBEW` จะมีสามแถว คือแถวรวม (header) หนึ่งแถว และแถวของแต่ละ valuation type

```flow
caption: แถว header รวมยอดของทุก valuation type ราคาของ header คือค่าเฉลี่ย
nodes:
  - {id: h, at: [1, 0], t: MBEW header, s: BWTAR ว่าง, k: table, fields: ["*BWKEY = 1000", "BWTTY = H", "LBKUM = 1,000", "SALK3 = 46,400", "VPRSV = V, VERPR = 46.40"]}
  - {id: a, at: [0, 1], t: "MBEW แถว LOCAL", s: เหล็กในประเทศ, k: table, fields: ["*BWTAR = LOCAL", "LBKUM = 600", "SALK3 = 27,000", "VERPR = 45.00"]}
  - {id: b, at: [2, 1], t: "MBEW แถว IMPORT", s: เหล็กนำเข้า, k: table, fields: ["*BWTAR = IMPORT", "LBKUM = 400", "SALK3 = 19,400", "VERPR = 48.50"]}
edges:
  - [a, h, รวมยอด, {o: t, i: l}]
  - [b, h, รวมยอด, {o: t, i: r}]
```

สร้างตามลำดับนี้ [@help-fc5eb653]

1. เปิด `MM01` สร้าง Accounting 1 ตามปกติ ใส่ Valuation Category เช่น H เว้น Valuation Type ไว้ และใส่ Price control เป็น V แล้ว Save จะได้แถว header
2. เปิด `MM01` ด้วยรหัสเดิมอีกครั้ง หน้าต่าง Organizational Levels จะมีช่อง Valuation Type เพิ่มขึ้นมา ใส่ LOCAL แล้วกรอกราคากับ valuation class ของ LOCAL แล้ว Save
3. ทำข้อ 2 ซ้ำกับ IMPORT แต่ละ valuation type จะใช้ price control หรือ valuation class ต่างกันก็ได้

จากนั้นทุกครั้งที่รับหรือจ่าย ต้องระบุว่าเป็นของ valuation type ไหน ใน `MIGO` ให้ใส่ที่ช่อง Batch [@help-0763bd53] ถ้าลืมใส่จะเจอ `M7 149` "Enter a valuation type in field 'Batch'" และถ้ายังไม่ได้สร้าง Accounting 1 ของ valuation type นั้น ก็รับของไม่ได้

::: note ตัดสินใจเรื่อง split valuation ก่อนมีสต็อก
ถ้าจะเปิดทีหลัง ต้องไม่มีสต็อกและไม่มีเอกสารค้าง ไม่อย่างนั้นจะเจอ `M3 194` "The valuation category cannot be changed; choose "Display errors"" ถ้าบริษัทคำนวณต้นทุนมาตรฐานด้วย ให้รู้ว่า cost estimate ปรับราคาได้แค่แถว header ปรับราคาของแต่ละ valuation type ไม่ได้ [@help-d3f0d353]
:::

## สต็อกที่ผูกกับ sales order และ project

ของที่ผลิตให้ลูกค้ารายเดียวโดยเฉพาะเก็บเป็น sales order stock (E) ส่วนของที่ผลิตหรือซื้อให้โครงการเก็บเป็น project stock (Q) ช่อง VC: Sales order stk และ Proj. stk val. class ใน Accounting 1 กำหนดว่าสต็อกสองแบบนี้ลงบัญชีไหน [@help-bba4b953] ถ้าปล่อยว่าง ระบบใช้ valuation class เดียวกับสต็อกปกติ ใส่ค่าเมื่อบัญชีอยากเห็นยอดแยก เช่น ให้ตู้ที่ทำตามแบบลูกค้าอยู่คนละบัญชีกับตู้มาตรฐาน

ถ้าบริษัทเลือกให้สต็อกสองแบบนี้มีมูลค่า ราคาและมูลค่าจะเก็บใน `EBEW` และ `QBEW` แยกจาก `MBEW` โดยระบุเลข sales order กับ item หรือ WBS element (เลขงานย่อยของโครงการ) ด้วย ถ้ารวมมูลค่าจาก `MBEW` แล้วได้ต่ำกว่ายอดบัญชี ให้ดูสองตารางนี้ต่อ

## Accounting 2: ราคาสำหรับปิดงบ

ผู้ใช้ MM ไม่ต้องกรอก view นี้ บัญชีใช้ตอนปิดงบเพื่อเก็บราคาที่ปรับลดแล้ว

```sapgui
caption: Accounting 2 ของ RM-STEEL-001 สมมติว่าบัญชีใช้ราคาปิดงบ 43.50
tcode: ""
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Accounting 1, Accounting 2, Costing 1, Costing 2, Plant stock]
active: 1
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: "Steel sheet 1.2 mm", w: 34, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: Determination of lowest value
    rows:
      - [{l: Tax price 1, v: "43.50", w: 12, n: 1}, {l: Commercial price 1, v: "43.50", w: 12}]
      - [{l: Tax price 2, v: "", w: 12}, {l: Commercial price 2, v: "", w: 12}]
      - [{l: Tax price 3, v: "", w: 12}, {l: Commercial price 3, v: "", w: 12}]
      - [{l: Devaluation ind., v: "", w: 4, n: 2}, {l: Price unit, v: "1", w: 6, n: 3}]
  - group: LIFO data
    rows:
      - [{cb: false, l: LIFO/FIFO-relevant, n: 4}]
      - [{l: LIFO pool, v: "", w: 6, f4: true}]
status: {k: S, t: ""}
notes:
  - "**Tax price** และ **Commercial price** ราคาที่ใช้ปิดงบด้านภาษีและด้านบัญชี อย่างละสามช่อง เก็บที่ `MBEW-BWPRS`, `MBEW-BWPRH` เป็นต้น"
  - "**Devaluation ind.** ตัวนับของเคลื่อนช้า โปรแกรม `MRN2` บวกให้ 1 ทุกครั้งที่พบว่าของยังเคลื่อนช้า และล้างเป็นศูนย์เมื่อกลับมาเคลื่อนเร็ว เก็บที่ `MBEW-ABWKZ`"
  - "**Price unit** ใช้กับราคาในกลุ่มนี้เท่านั้น แยกจาก Price Unit ใน Accounting 1 เก็บที่ `MBEW-BWPEI`"
  - "**LIFO/FIFO-relevant** ติ๊กเมื่อวัสดุตีราคาแบบ LIFO หรือ FIFO เก็บที่ `MBEW-XLIFO`"
```

ราคาหกช่องนี้ไม่มีผลกับการรับจ่ายประจำวัน มีไว้ใช้กับหลักบัญชีที่ให้แสดงสต็อกด้วยราคาทุนหรือราคาตลาดแล้วแต่ราคาไหนต่ำกว่า เช่น ของที่ซื้อมา 10 บาทแต่ราคาตลาดเหลือ 7 ต้องแสดงที่ 7 ส่วนของที่ราคาตลาดขึ้นไป 15 ยังแสดงที่ 10 [@help-595fb653]

บัญชีต้องเป็นคนกำหนดว่าแต่ละช่องเก็บราคาจากวิธีไหน และเขียนไว้เป็นเอกสาร SAP ให้ตัวอย่างว่า Tax price 1 เก็บราคาตลาด Tax price 2 เก็บราคาที่คิดจากจำนวนเดือนที่สต็อกใช้ได้ (range of coverage) และ Tax price 3 เก็บราคาที่คิดจากอัตราการเคลื่อนไหว (movement rate) [@help-aa5fb653] โปรแกรมที่เติมค่าให้สามวิธีนี้คือ `MRN0`, `MRN1` และ `MRN2` ตามลำดับ `MRN2` ใช้ Devaluation ind. เลือกเปอร์เซ็นต์ที่จะหักราคา ถ้ารันปีละครั้ง เลขนี้จะเท่ากับจำนวนปีที่ของเคลื่อนช้า [@help-8f5fb653]

สองช่อง LIFO ด้านล่างใช้เฉพาะบริษัทที่กฎหมายและมาตรฐานบัญชีของประเทศอนุญาต ถ้าใช้ ให้ติ๊กที่วัสดุ และใส่ LIFO pool เมื่อต้องการรวมหลายวัสดุเป็นกลุ่มเดียว [@help-ec5fb653] บริษัทในไทยที่ใช้มาตรฐานการรายงานทางการเงินไม่ใช้ LIFO ให้เว้นว่าง

## Costing 1: ข้อมูลที่ใช้คำนวณต้นทุน

Costing 1 เก็บข้อมูลที่ `CK11N` ใช้คำนวณต้นทุนมาตรฐานของวัสดุ ผลคำนวณเรียกว่า cost estimate สำหรับของที่ผลิตเอง ช่องที่ต้องดูให้ครบคือ With Qty Structure, Material origin, Variance Key, Profit Center และ Costing Lot Size

```sapgui
caption: Costing 1 ของสินค้าสำเร็จรูปที่ผลิตเอง
tcode: ""
title: "Change Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Accounting 1, Accounting 2, Costing 1, Costing 2, Plant stock]
active: 2
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: "Steel cabinet 2 doors", w: 34, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 5, ro: true, d: piece}, {cb: false, l: Do Not Cost, n: 1}]
      - [{l: Origin group, v: "", w: 6, f4: true, n: 2}, {cb: true, l: With Qty Structure, n: 3}]
      - [{l: Overhead Group, v: "", w: 12, f4: true, n: 4}, {cb: true, l: Material origin, n: 5}]
      - [{l: Variance Key, v: "000001", w: 8, f4: true, n: 6}, {l: Plant-sp.matl status, v: "", w: 4, f4: true}]
      - [{l: Profit Center, v: "1000", w: 12, f4: true, n: 7}]
  - group: Quantity structure data
    rows:
      - [{l: Alternative BOM, v: "", w: 4}, {l: BOM Usage, v: "", w: 3, f4: true, n: 8}]
      - [{l: Group, v: "", w: 10, f4: true}, {l: Group Counter, v: "", w: 4}]
      - [{l: Task List Type, v: "", w: 3, f4: true}, {l: SpecProcurem Costing, v: "", w: 4, f4: true, n: 9}]
      - [{l: Costing Lot Size, v: "10", w: 10, hot: true, n: 10}, {l: Production Version, v: "", w: 6, f4: true}]
status: {k: S, t: ""}
notes:
  - "**Do Not Cost** ติ๊กแล้วไม่สร้าง cost estimate ให้วัสดุนี้ เก็บที่ `MARC-NCOST`"
  - "**Origin group** แยกวัสดุที่ใช้ cost element (รหัสประเภทค่าใช้จ่าย) เดียวกันออกเป็นกลุ่มย่อย เก็บที่ `MBEW-HRKFT`"
  - "**With Qty Structure** ให้คำนวณจาก BOM และ routing เก็บที่ `MBEW-EKALR`"
  - "**Overhead Group** ใช้เลือกอัตราค่าใช้จ่ายทางอ้อมใน costing sheet เก็บที่ `MBEW-KOSGR`"
  - "**Material origin** ให้ CO บันทึกเลขวัสดุคู่กับ cost element เก็บที่ `MBEW-HKMAT`"
  - "**Variance Key** เป็นค่าตั้งต้นของใบสั่งผลิต ใช้ตอนคำนวณผลต่าง เก็บที่ `MARC-AWSLS`"
  - "**Profit Center** เป็นช่องเดียวกับใน Sales และ Plant data เก็บที่ `MARC-PRCTR`"
  - "กลุ่ม **Quantity structure data** ใส่เมื่อมี BOM หรือ routing หลายชุดและต้องการระบุชุดที่ใช้คิดต้นทุน ถ้าเว้นว่างระบบเลือกให้"
  - "**SpecProcurem Costing** ใช้แทน special procurement ของ MRP เฉพาะตอนคิดต้นทุน เก็บที่ `MARC-SOBSK`"
  - "**Costing Lot Size** จำนวนที่ใช้คำนวณหนึ่งรอบ เก็บที่ `MARC-LOSGR`"
```

ความหมายของช่องในกลุ่ม General data มาจากเอกสาร Product Cost Controlling [@help-9994d753]

### Costing Lot Size เปลี่ยนต้นทุนต่อชิ้น

ให้ใส่ขนาดล็อตที่ผลิตจริงบ่อยที่สุด ไม่จำเป็นต้องเท่ากับ lot size ของ MRP เลขนี้บอกว่าระบบคิดต้นทุนจากการผลิตรอบละกี่ชิ้น [@help-9f94d753] ค่าใช้จ่ายที่จ่ายครั้งเดียวต่อรอบ เช่น ค่าตั้งเครื่อง (setup) จะถูกหารด้วยเลขนี้

สมมติค่าประกอบของ FG-CABINET-001 มาจากค่าแรงเดินงาน 100 บาทต่อตู้ กับค่า setup 500 บาทต่อรอบ ผลของแต่ละ lot size เป็นดังนี้

| Costing Lot Size | Setup ต่อตู้ | ค่าประกอบต่อตู้ | ต้นทุนรวมต่อตู้ |
|---|---|---|---|
| 1 | 500.00 | 600.00 | 1,450.00 |
| 10 | 50.00 | 150.00 | **1,000.00** |
| 100 | 5.00 | 105.00 | 955.00 |

ถ้าใส่ 1 เพราะไม่รู้จะใส่อะไร ต้นทุนจะเป็น 1,450 เท่ากับราคาขายพอดี และฝ่ายขายจะเข้าใจว่าสินค้าไม่มีกำไร ถ้าใส่สูงเกินจริง ต้นทุนมาตรฐานจะต่ำไป และใบสั่งผลิตจะเห็นผลต่างขาดทุนทุกใบ

### ช่องที่ลืมบ่อยและผลที่ตามมา

| ช่อง | ถ้าลืมใส่ | เห็นปัญหาที่ไหน |
|---|---|---|
| With Qty Structure | ระบบไปหา cost estimate แบบที่ไม่ใช้ BOM กับ routing แทน | `CK11N` ของวัสดุตัวแม่ที่ใช้วัสดุนี้ จะได้ราคาจากแหล่งที่ผิด |
| Material origin | รายงานใบสั่งผลิตมีแต่ยอดรวมของ cost element ไม่แยกรายวัสดุ | รายงาน `KKBC_ORD` |
| Variance Key | คำนวณผลต่างของใบสั่งผลิตไม่ได้ | `KKS2` ตอนปิดงวด |
| Profit Center | ถ้าใช้ profit center accounting แบบเดิม ยอดไปอยู่ที่ dummy profit center (ศูนย์กำไรสำรอง) [@help-094ad953] ถ้าเก็บใน General Ledger อย่างเดียว (new G/L, S/4HANA และ 1605) ช่องนี้ในรายการบัญชีจะว่าง [@help-bb4fd753-1605] บางบริษัทตั้งให้บันทึกไม่ผ่าน | งบแยก profit center |

Variance Key ตั้งให้ขึ้นเองตาม plant ได้ที่ `OKVW` ส่วน Material origin ให้ติ๊กตั้งแต่ตอนสร้าง เพราะมีผลกับรายการที่เกิดหลังติ๊กเท่านั้น เอกสารเก่าจะไม่ถูกเติมย้อนหลัง

ก่อนเปลี่ยน Profit Center ให้ถามบัญชีทุกครั้ง โดยเฉพาะใน S/4HANA และระบบที่ใช้ new G/L เพราะสต็อกเดิมไม่ถูกย้ายตามทันที และเอกสารที่ทำต่อจากของเดิม เช่น ใบรับของจาก PO ที่เปิดไว้แล้ว ยังใช้ profit center ในเอกสารต้นทาง [@help-094ad953]

## Costing 2: ผลที่ได้จากการคำนวณ

```sapgui
caption: Costing 2 ของ FG-CABINET-001 แสดงราคามาตรฐานสามช่วงเวลา
tcode: ""
title: "Change Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Accounting 1, Accounting 2, Costing 1, Costing 2, Plant stock]
active: 3
body:
  - group: Standard Cost Estimate
    table:
      cols: [{h: Cost Estimate, w: 20}, {h: Future, r: true, w: 14}, {h: Current, r: true, w: 14}, {h: Previous, r: true, w: 14}]
      rows:
        - [{v: Period / Fiscal Year, n: 1}, "1 2027", "1 2026", "1 2025"]
        - [Planned price, "1,030.00", "1,000.00", "980.00"]
        - [Standard price, "", {v: "1,000.00", n: 2}, "980.00"]
  - group: Planned prices
    rows:
      - [{l: Planned price 1, v: "", w: 12, n: 3}, {l: Planned price date 1, v: "", w: 11}]
      - [{l: Planned price 2, v: "", w: 12}, {l: Planned price date 2, v: "", w: 11}]
      - [{l: Planned price 3, v: "", w: 12}, {l: Planned price date 3, v: "", w: 11}]
  - group: Valuation Data
    rows:
      - [{l: Valuation Class, v: "7920", w: 6, ro: true, n: 4}, {l: Price control, v: S, w: 3, ro: true}]
      - [{l: Price Unit, v: "1", w: 6, ro: true}, {l: Current period, v: "12 2026", w: 9, ro: true}]
      - [{l: Standard price, v: "1,000.00", w: 12, ro: true}, {l: Moving price, v: "", w: 12, ro: true}]
status: {k: S, t: ""}
notes:
  - "**Future** ได้มาเมื่อ mark ใน `CK24` **Current** ได้มาเมื่อ release ส่วน **Previous** คือราคาที่ถูกแทน"
  - "**Standard price** ช่อง Current คือราคาที่ใช้ตีมูลค่าสต็อกจริง เก็บที่ `MBEW-STPRS`"
  - "**Planned price 1 ถึง 3** ราคาที่พิมพ์เองเพื่อให้ cost estimate ใช้ ระบบจะเลือกช่องไหนขึ้นกับ valuation variant ที่บัญชีตั้งไว้ เก็บที่ `MBEW-ZPLP1` ถึง `MBEW-ZPLP3`"
  - "**Valuation Data** เป็นข้อมูลชุดเดียวกับ Accounting 1 แก้จากจอนี้ไม่ได้"
```

ตัวเลขในกลุ่ม Standard Cost Estimate พิมพ์แก้ไม่ได้ ต้องมาจากการคำนวณ ราคา 1,030.00 ในช่อง Future สมมติว่าแผนปี 2027 ใช้ราคาเหล็ก 47.50 โครงตู้ใช้เหล็ก 12 KG ต้นทุนจึงแพงขึ้น 30 บาท

ราคาจะเลื่อนจาก Future ไป Current และ Previous ตามลำดับนี้

1. คำนวณด้วย `CK11N` (ทีละวัสดุ) หรือ `CK40N` (หลายวัสดุพร้อมกัน) ถ้าไม่มี error จะได้ cost estimate สถานะ KA ถ้ามี error จะได้สถานะ KF ซึ่ง mark ไม่ได้ [@help-9196d753]
2. **Mark** ใน `CK24` คือการจองราคานี้ไว้ใช้ในงวดหน้า ราคาจะขึ้นที่ช่อง Future และยังไม่มีผลกับสต็อก
3. **Release** ใน `CK24` เมื่อถึงงวดที่ราคาเริ่มใช้ ราคาจะย้ายไปช่อง Current ราคาเดิมย้ายไป Previous และระบบตีมูลค่าสต็อกใหม่ทันที [@help-d4efd453]

ก่อนกด release ให้เทียบราคาใหม่กับราคาเดิมทุกบรรทัด เพราะ release ได้งวดละครั้งและย้อนไม่ได้ [@help-9d96d753] ถึงลบ cost estimate ทิ้ง ราคาเดิมก็ไม่กลับมา รอบคำนวณทั้งหมดอยู่ในบทที่ 18

### Planned price กับ Future price ต่างกันอย่างไร

| ช่อง | อยู่ที่ | ใช้ทำอะไร | มีผลกับมูลค่าสต็อกหรือไม่ |
|---|---|---|---|
| Future price | Accounting 1 (`MBEW-ZKPRS`) | ราคาสต็อกของงวดหน้าที่พิมพ์เอง | มีผลเมื่อ release ด้วย `CKME` หรือเมื่อระบบ release ให้ตามที่ตั้งไว้ |
| Planned price 1 ถึง 3 | Costing 2 (`MBEW-ZPLP1` ถึง `MBEW-ZPLP3`) | ราคาวัตถุดิบที่ใช้คิดต้นทุนของวัสดุตัวแม่ | ไม่มีผล |
| Planned price ช่อง Future | Costing 2 (`MBEW-ZPLPR`) | ราคาจาก cost estimate ที่ mark แล้ว | มีผลเมื่อ release |

ถ้ามีทั้ง cost estimate ที่ mark ไว้และ Future price ที่พิมพ์เอง ระบบใช้ cost estimate ก่อน [@help-73a2b953]

RM-STEEL-001 ควรใส่ Planned price 1 ไว้ เพราะราคา V ขยับได้ทุกครั้งที่รับของหรือลง invoice ถ้าให้ต้นทุนมาตรฐานของตู้ใช้ราคา V ในวันที่กดคำนวณ การคำนวณคนละวันอาจได้ต้นทุนไม่เท่ากัน

## ทำไมมีสต็อกแล้วเปลี่ยน Valuation Class ไม่ได้

สมมติ RM-STEEL-001 มีสต็อกมูลค่า 45,000 ซึ่งลงอยู่ในบัญชี 1130100 ถ้าเปลี่ยน valuation class ไปเป็นตัวที่ผูกกับบัญชี 1130400 โดยไม่ย้ายมูลค่า การเบิกครั้งต่อไปจะตัดยอดจาก 1130400 ส่วน 45,000 จะค้างอยู่ใน 1130100 ตลอดไป ระบบจึงไม่ให้เปลี่ยน และขึ้น `M3 368` "The valuation class cannot be changed, choose 'Display error'" เมื่อกดปุ่มนั้น ระบบจะบอกว่าติดเรื่องอะไร ที่พบบ่อยคือยังมีสต็อกในงวดนี้หรืองวดก่อน หรือมี PO หรือใบสั่งผลิตค้างอยู่

ใน ECC และ S/4HANA ที่ยังไม่มีเครื่องมือในกล่องถัดไป ให้นำสต็อกออก เปลี่ยน valuation class แล้วนำสต็อกกลับ ข้างล่างเป็นภาพรวม ส่วนวิธีกดทีละหน้าจออยู่ในบทที่ 13

1. ตกลงกับบัญชีเรื่องวัน เลขบัญชี และงวด ช่วงที่ทำง่ายคือต้นงวดใหม่ก่อนเริ่มรับจ่าย ขณะที่ยังบันทึกย้อนงวดก่อนได้ เพราะยอดของงวดก่อนต้องเป็นศูนย์ด้วย
2. เคลียร์ PO, invoice และใบสั่งผลิตที่ค้างของวัสดุนั้น
3. นำสต็อกออกให้เป็นศูนย์ทุก storage location และทุก stock type รวม special stock ด้วย movement type ที่บัญชีกำหนด เช่น 562 สำหรับ unrestricted
4. เปิด `MM02` เปลี่ยน Valuation Class ใน Accounting 1 แล้ว Save
5. นำสต็อกกลับด้วยปริมาณเดิม เช่น 561 และพิมพ์มูลค่าเดิมลงในช่องจำนวนเงินด้วย ถ้าปล่อยให้ระบบคูณจากราคาที่ปัดแล้ว จะมีเศษค้างในบัญชีคู่
6. รัน `MB5L` ผลต่างของทั้งสองบัญชีต้องเป็นศูนย์ และยอดในบัญชีคู่ของ 561/562 ต้องหักกันเป็นศูนย์

::: s4 S/4HANA 2025 มีเครื่องมือเปลี่ยน valuation class โดยตรง
ตั้งแต่ 2025 FPS02 มีแอป Manage Valuation Class Changes ซึ่งเปลี่ยน valuation class และสร้างรายการโอนมูลค่าจากบัญชีเก่าไปบัญชีใหม่ให้ เอกสารระบุว่าใช้ได้ใน SAP S/4HANA Cloud Private Edition และต้องตั้งค่ากับให้สิทธิ์ก่อน [@help-da65855c] ใช้ได้โดยไม่ต้องหยุดระบบ แต่แอปไม่ย้ายรายการค้างในบัญชีที่ต้องจับคู่รายการ (open item) เช่น GR/IR ซึ่งเป็นบัญชีพักของที่รับแล้วแต่ยังไม่ได้ลง invoice [@help-eba2b194]
:::

## MR21: เปลี่ยนราคาวัสดุที่มีสต็อก

เมื่อวัสดุมีสต็อก การเปลี่ยนราคาทำให้มูลค่าสต็อกเปลี่ยน จึงต้องมีเอกสารบัญชี และต้องเปลี่ยนที่ `MR21` แทน `MM02` ใช้ได้ทั้งวัสดุ S และ V [@help-73a2b953] เมนูคือ Logistics > Materials Management > Valuation > Material Price Change > Change Material Prices [@help-82a2b953]

1. เปิด `MR21` ใส่ Posting Date, Company Code และ Plant แล้วกด Enter
2. พิมพ์ Material กับ New price ทีละบรรทัด กด Enter ระบบแสดงราคาเดิมให้เทียบ
3. ตรวจราคาและ price unit แล้ว Save

ตัวเลขในรูปเป็นตัวอย่างแยก บทอื่นยังใช้ราคาเดิม

```sapgui
caption: เปลี่ยนราคาสองวัสดุในเอกสารเดียว ขณะที่ทั้งคู่มีสต็อก
tcode: MR21
title: Price Change - Overview Screen
menu: [Price Change, Edit, Goto, System, Help]
body:
  - rows:
      - [{l: Company Code, v: "1000", w: 6, ro: true}, {l: Plant, v: "1000", w: 6, ro: true}]
      - [{l: Posting Date, v: "23.12.2026", w: 11, ro: true, n: 1}, {l: Reference, v: "PC-2026-12", w: 16}]
  - table:
      cols: [{h: Material, w: 14}, {h: Val. Type, w: 9}, {h: New price, r: true, w: 11}, {h: Unit, r: true, w: 6}, {h: Old price, r: true, w: 11}, {h: Crcy, w: 6}, {h: Total Stock, r: true, w: 11}]
      rows:
        - {c: [TG-LOCK-001, "", {v: "125.00", n: 2}, {v: "1", n: 3}, "120.00", THB, "320"], sel: true}
        - [PK-CARTON-001, "", "31.50", "1", "30.00", THB, "100"]
status: {k: S, t: ""}
notes:
  - "**Posting Date** กำหนดงวดของเอกสารบัญชี ย้อนลงงวดก่อนได้ถ้ายังเปิดให้ย้อน (บทที่ 15)"
  - "**New price** ราคาใหม่ ระบบคำนวณมูลค่าที่เปลี่ยนให้ กุญแจ 320 × 5.00 = 1,600.00 กล่อง 100 × 1.50 = 150.00"
  - "**Unit** คือ price unit เปลี่ยนพร้อมราคาได้"
```

เมื่อบันทึกสำเร็จ แถบสถานะแจ้ง "Price change document ... posted" [@ds-ckprch] ระบบเดบิต 1130400 จำนวน 1,600 และ 1130500 จำนวน 150 แล้วเครดิตบัญชีรายได้หรือค่าใช้จ่ายจากการตีราคารวม 1,750 ส่วนปริมาณสต็อกไม่เปลี่ยน ถ้าวัสดุไม่มีสต็อก ราคาจะเปลี่ยนโดยไม่มีเอกสารบัญชี ตรวจราคาใหม่ได้ใน `MM03` ที่ Accounting 1

ระบบที่ใช้ material ledger มีแท็บของสกุลเงินอื่นด้วย ราคาแต่ละสกุลเงินเปลี่ยนแยกกัน จึงต้องเปิดแท็บเหล่านั้นและใส่ราคาใหม่ให้ครบ [@help-82a2b953]

::: warn สามกรณีที่ไม่ควรใช้ MR21
- วัสดุ S ที่มี standard cost estimate ให้คำนวณและ release ใหม่ ถ้าพิมพ์ราคาทับ ราคาจะไม่ตรงกับรายละเอียดต้นทุนที่เก็บไว้ และระบบอาจเตือนด้วย `M8 155`
- วัสดุ V ที่ราคาเพี้ยนเพราะ PO หรือ invoice ผิด ให้แก้ที่เอกสารต้นเหตุก่อน
- วัสดุที่สต็อกติดลบ ระบบไม่ให้เปลี่ยนราคา (`M8 345`) ต้องแก้ยอดติดลบก่อน
:::

## ข้อความที่เจอตอนกรอก

ข้อความทั้งหมดในตารางมาจาก message class M3 [@ds-m3]

| ข้อความ | สาเหตุ | ทำอย่างไร |
|---|---|---|
| `M3 407` Enter a valuation class | เปิด Accounting 1 แล้วไม่ใส่ Valuation Class | ใส่ตามตารางของบริษัท |
| `M3 180` Valuation class & not allowed for material type & | Valuation class นี้ใช้กับ Material Type ของวัสดุไม่ได้ เพราะ account category reference ไม่ตรงกัน | กด F4 แล้วเลือกจากรายการ |
| `M3 129` The valuation class & does not exist | พิมพ์เลขที่ไม่มีในระบบ | กด F4 แล้วเลือกจากรายการ |
| `M3 834` Specify a price control | ช่อง Price control ว่าง | ใส่ S หรือ V |
| `M3 131` With price control V, enter a moving average price | เลือก V แต่ไม่ใส่ราคา | ใส่ Moving price |
| `M3 132` With price control S, enter a standard price | เลือก S แต่ไม่ใส่ราคา | ใส่ Standard price |
| `M3 185` Only price control "V" is possible for split valuation | ใส่ S ที่แถว header ของ split valuation | ใช้ V ที่ header แล้วค่อยใช้ S ที่แต่ละ valuation type |
| `M3 137` The new price unit causes rounding errors in the standard price | ลด Price Unit แล้วทศนิยมของราคาไม่พอ | ใช้ Price Unit ที่ใหญ่พอ |
| `M3 406` The costing lot size must not be smaller than the price unit | Costing Lot Size เล็กกว่า Price Unit | เพิ่ม Costing Lot Size |
| `M3 410` Profit center & not defined | ไม่มี profit center นี้ในระบบ หรือยังไม่ถึงวันหรือเลยวันที่ใช้ได้แล้ว | ขอเลขที่ถูกจากบัญชีบริหาร |
| `M3 650` Costing data is only useful if valuation takes place at plant level | บริษัทตีราคาที่ระดับ company code | ไม่ต้องเปิด Costing view |

## ตารางเบื้องหลัง

| ตาราง | เก็บอะไร | คีย์ที่ใช้ค้น |
|---|---|---|
| `MBEW` | ราคา มูลค่า และ valuation class ของสต็อกปกติ | MATNR, BWKEY, BWTAR |
| `MBEWH` | ประวัติรายงวดของ `MBEW` | คีย์ของ `MBEW` เพิ่ม LFGJA (ปี) กับ LFMON (งวด) |
| `EBEW`, `QBEW` | ข้อมูลแบบเดียวกันของ sales order stock และ project stock | คีย์ของ `MBEW` เพิ่ม SOBKZ และเลขเอกสารหรือ WBS |
| `T025`, `T025K`, `T134` | valuation class, account category reference, ค่าตั้งต้นของ Material Type | BKLAS, KKREF, MTART |
| `CKMLHD` | แถวหลักของ material ledger ใช้หาเลข `CKMLHD-KALNR` จากวัสดุกับ valuation area | MATNR, BWKEY |
| `CKMLPP` | ปริมาณรายงวดใน material ledger | KALNR, BDATJ, POPER |
| `CKMLCR` | ราคาและมูลค่ารายงวดแยกตามสกุลเงิน | KALNR, BDATJ, POPER, CURTP |

ถ้าค้นงวด 10/2026 ใน `MBEWH` แล้วไม่เจอแถว ไม่ได้แปลว่ายอดเป็นศูนย์ เพราะระบบสร้างแถวของงวดก่อนเฉพาะเมื่อข้อมูลของงวดนั้นเปลี่ยน [@help-7480c153] ให้ดูแถวของงวดถัดไปที่มีอยู่ ถ้าไม่มีเลยให้ใช้ค่าปัจจุบันใน `MBEW`

ใน S/4HANA (ไม่รวม 1605) รายการของ material ledger เก็บที่ตาราง MLDOC [@help-60754d5d] และ actual costing แบบใหม่เก็บข้อมูลแยกต่างหาก [@help-bcd6cc53] รายงาน Z เดิมที่อ่านผลต่างรายงวดจากตาราง CKML ต้องตรวจใหม่ก่อนใช้ ส่วน 1605 ตาราง `CKMLPP` กับ `CKMLCR` ไม่อยู่ในรายชื่อที่ถูกเปลี่ยน ให้อ่านแบบ ECC ที่กลายเป็น view ชื่อเดิมคือตารางเอกสารของ material ledger เช่น `MLIT`, `MLPP`, `MLCR` และ `MLCD` [@help-872f6152-1605] รายงาน Z ยังอ่านได้ แต่เขียนลงไม่ได้ [@help-3b6ad354-1605]

::: dev อ่านราคาจากตารางได้ แต่ห้ามเขียนตรง
เปิด `SE16N` ที่ตาราง `MBEW` ใส่ MATNR กับ BWKEY แล้วดู `MBEW-VPRSV` ก่อน ถ้าเป็น V ให้ใช้ราคาใน `MBEW-VERPR` ถ้าเป็น S ให้ใช้ `MBEW-STPRS` แล้วหารด้วย `MBEW-PEINH` ทุกครั้ง

ใน S/4HANA ตารางนี้ยังอ่านได้ แต่ยอดสต็อกและมูลค่าคำนวณมาจาก `MATDOC` และ material ledger ผ่าน CDS view ห้าม UPDATE ตรงทุกกรณี การเปลี่ยนราคาต้องทำผ่าน `MR21` หรือ BAPI (บทที่ 24)
:::

## ตรวจก่อนบันทึก

::: check Accounting และ Costing
- Valuation Class ตรงกับวัสดุกลุ่มเดียวกันที่บัญชีใช้อยู่
- อ่านราคาคู่กับ Price Unit แล้วได้ราคาต่อหน่วยที่ถูก
- ของที่ซื้อเข้าเป็น V และของที่ผลิตเองเป็น S หรือเป็นไปตามนโยบายของบัญชี
- ของที่ผลิตเองติ๊ก With Qty Structure และ Material origin แล้ว
- Costing Lot Size เป็นขนาดล็อตที่ผลิตจริง และไม่เล็กกว่า Price Unit
- ใส่ Profit Center แล้ว และเลขนั้นยังใช้ได้ในวันนี้
- ถ้าจะเก็บของที่ plant อื่นด้วย ต้องสร้าง Accounting 1 ของ plant นั้นแล้ว
:::
