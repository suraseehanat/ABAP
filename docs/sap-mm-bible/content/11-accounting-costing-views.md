# Accounting และ Costing

Accounting 1 เป็น view ที่ผู้ใช้ MM กรอกน้อยช่องที่สุด แต่พลาดแล้วแก้แพงที่สุด เพราะค่าที่ใส่กลายเป็นบัญชีและราคาของทุกเอกสารที่ตามมา บทนี้ใช้ RM-STEEL-001 เป็นตัวแทนของซื้อเข้า และ FG-CABINET-001 เป็นตัวแทนของผลิตเอง ราคา เลขบัญชี และเลขเอกสารทุกตัวในบทนี้เป็นค่าสมมติ

ข้อมูลชุดนี้เก็บที่ระดับ **valuation area** ซึ่งบริษัทเลือกครั้งเดียวตอนขึ้นระบบว่าจะเป็น plant หรือ company code [@help-2315c453] บริษัทตัวอย่างใช้ plant ดังนั้น plant 1000 กับ 1100 มีราคาและ valuation class แยกกันได้ บริษัทที่ใช้ Costing view ต้องเลือกระดับ plant เท่านั้น [@help-2615c453] ดูค่าที่ตั้งไว้ได้ที่ `OX14`

## สี่ view แบ่งงานกันอย่างไร

| View | คำถามที่ตอบ | เจ้าของข้อมูล | ตารางหลัก | Maintenance status |
|---|---|---|---|---|
| Accounting 1 | ของชิ้นนี้ลงบัญชีไหน ราคาเท่าไร คุมราคาแบบไหน | บัญชีต้นทุน | `MBEW` | B |
| Accounting 2 | ราคาที่ใช้ปิดงบเมื่อมูลค่าตลาดต่ำกว่าทุน และ LIFO | บัญชีการเงิน | `MBEW` | B |
| Costing 1 | จะคำนวณต้นทุนมาตรฐานจากอะไร ครั้งละกี่ชิ้น | บัญชีต้นทุนร่วมกับฝ่ายผลิต | `MARC`, `MBEW` | G |
| Costing 2 | ต้นทุนมาตรฐานเดิม ปัจจุบัน อนาคต เป็นเท่าไร | บัญชีต้นทุน | `MBEW` | G |

ราคากับ valuation class ปรากฏทั้งใน Accounting และ Costing แต่เป็นข้อมูลชุดเดียวกัน แก้ได้จากฝั่ง Accounting ฝั่ง Costing แสดงอย่างเดียวเมื่อมีค่าแล้ว [@help-2315c453]

## Accounting 1 บน ECC

```sapgui
caption: Accounting 1 ของวัตถุดิบบน ECC ที่ยังไม่เปิด material ledger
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
      - [{l: Moving price, v: "45.00", w: 12, n: 7}, {l: Standard price, v: "", w: 12}]
      - [{l: Total Stock, v: "1,000", w: 12, ro: true, n: 8}, {l: Total Value, v: "45,000.00", w: 14, ro: true}]
      - [{l: Future price, v: "", w: 12, n: 9}, {l: Valid from, v: "", w: 11}]
      - [{btn: Previous period/year}, {btn: Std cost estimate}]
status: {k: S, t: ""}
notes:
  - "**Valuation Category** ว่างไว้ถ้าทั้ง plant ใช้ราคาเดียว ใส่เมื่อทำ split valuation"
  - "**Current period** คืองวด MM ปัจจุบันจาก `MARV` ถ้าไม่ตรงเดือนจริง แปลว่ายังไม่ได้เลื่อนงวด (บทที่ 15)"
  - "**Valuation Class** ช่องที่พาไปหาบัญชีสินค้าคงเหลือ เก็บที่ `MBEW-BKLAS`"
  - "**VC: Sales order stk** และ **Proj. stk val. class** ใส่เมื่ออยากให้สต็อกที่ผูกกับ sales order หรือ project ลงคนละบัญชีกับสต็อกปกติ"
  - "**Price control** V หรือ S เก็บที่ `MBEW-VPRSV`"
  - "**Price Unit** ราคาที่พิมพ์เป็นราคาต่อกี่หน่วย เก็บที่ `MBEW-PEINH`"
  - "**Moving price** บังคับเมื่อเลือก V ส่วน **Standard price** บังคับเมื่อเลือก S"
  - "**Total Stock** และ **Total Value** ระบบคุมเอง พิมพ์ไม่ได้"
  - "**Future price** ราคาที่ตั้งรอไว้ ยังไม่มีผลจนกว่าจะ release"
```

ตารางนี้ไล่ทุกช่องที่มีผลจริง

| ช่องบนจอ | เก็บที่ | ใส่อะไรกับ RM-STEEL-001 | ระบบเอาไปทำอะไรต่อ |
|---|---|---|---|
| Valuation Category | `MBEW-BWTTY` | ว่าง | เปิดให้แยกราคาตาม valuation type |
| Valuation Class | `MBEW-BKLAS` | 3000 | หาเลขบัญชีผ่าน `OBYC` ทุกครั้งที่ของเคลื่อน |
| VC: Sales order stk | `MBEW-EKLAS` | ว่าง | หาบัญชีของ sales order stock (special stock E) |
| Proj. stk val. class | `MBEW-QKLAS` | ว่าง | หาบัญชีของ project stock (special stock Q) |
| Price control | `MBEW-VPRSV` | V | เลือกราคาที่ใช้ตีค่าการเคลื่อนไหว |
| Price Unit | `MBEW-PEINH` | 1 | ตัวหารของราคา |
| Moving price | `MBEW-VERPR` | 45.00 ตอนสร้าง | หลังจากนั้นระบบคำนวณเอง |
| Standard price | `MBEW-STPRS` | ว่าง | ราคาคงที่ของวัสดุ S |
| Total Stock | `MBEW-LBKUM` | ระบบใส่ | ปริมาณทั้ง valuation area ที่มีมูลค่า |
| Total Value | `MBEW-SALK3` | ระบบใส่ | มูลค่าสต็อก รวมทุกวัสดุในบัญชีเดียวกันแล้วต้องเท่ากับยอดบัญชี BSX |
| Future price, Valid from | `MBEW-ZKPRS`, `MBEW-ZKDAT` | ว่าง | รอ release เป็นราคาปัจจุบัน |
| Price determ. | `MBEW-MLAST` | ว่างถ้าไม่ใช้ ML | 2 = ตามรายการ, 3 = รายงวดสำหรับ actual costing |
| ML act. | `MBEW-MLMAA` | ระบบใส่ | บอกว่าวัสดุนี้อยู่ใน material ledger |

ปุ่ม **Previous period/year** เปิดค่าของงวดก่อนและปีก่อน ปุ่ม **Std cost estimate** เปิดผลคำนวณต้นทุนมาตรฐาน [@help-2315c453] ค่าหลังปุ่มแรกอยู่ในกลุ่มฟิลด์ที่ขึ้นต้นด้วย VM และ VJ เช่น `MBEW-VMKUM`, `MBEW-VMVER`, `MBEW-VJSAL`

### Total Stock มากกว่ายอดที่หยิบได้

Total Stock นับของทุกก้อนที่มีมูลค่าใน valuation area ทั้ง unrestricted, quality inspection, blocked, ของที่กำลังโอน และของเราที่ฝากไว้กับลูกค้าหรือผู้รับจ้าง [@help-0712c453] ของฝากขายจาก vendor ไม่นับเพราะยังไม่ใช่ของเราและไม่มีมูลค่าในบัญชี [@help-4c13b953] ส่วน sales order stock กับ project stock ที่มีมูลค่าเก็บอยู่คนละตาราง ยอดนี้จึงมักมากกว่าช่อง unrestricted ใน `MMBE` ถ้าต้องกระทบยอดกับบัญชีให้ใช้ `MB5L` (บทที่ 18)

ราคาที่แสดงเป็นค่าปัดเศษ เมื่อตีค่าจริงระบบใช้มูลค่ารวมหารด้วยปริมาณรวม [@help-6a5eb653] ถ้าสต็อกเหลือ 1,500 KG มูลค่า 69,500 จอแสดง 46.33 แต่เบิก 100 KG ระบบตัด 4,633.33 ไม่ใช่ 4,633.00 คนที่เอา 46.33 ไปคูณใน Excel จะได้เศษไม่ตรงกับบัญชีทุกครั้ง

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
        - [Per. Unit Price, "45.00", "1.29"]
        - [Price Unit, "1", "1"]
        - [{v: Price Control, n: 4}, V, V]
        - [Inventory Value, "45,000.00", "1,285.71"]
    rows:
      - [{btn: Std Cost Estimate}]
status: {k: S, t: ""}
notes:
  - "**Price Determ.** 2 ใช้ได้กับทั้ง S และ V ส่วน 3 ใช้กับ S เท่านั้นและตั้งใจให้ทำงานคู่กับ actual costing"
  - "**Mat. Price Analysis** เปิด `CKM3N` ของวัสดุตัวนี้"
  - "แต่ละคอลัมน์คือสกุลเงินหรือ valuation หนึ่งชุด จำนวนคอลัมน์ขึ้นกับที่บริษัทตั้งไว้ใน material ledger อัตราในรูปสมมติ 35 บาทต่อดอลลาร์"
  - "ความหมายของ V กับ S เหมือน ECC ทุกอย่าง"
```

ตำแหน่งช่องและชื่อป้ายในรูปต่างได้ตาม release และการตั้งค่า field selection แต่เนื้อหาคือชุดเดิม สิ่งที่เปลี่ยนจริงอยู่หลังจอ

::: s4 อะไรเปลี่ยนในเรื่องมูลค่า
- **Material ledger บังคับใช้** ส่วน actual costing ยังเป็นทางเลือก [@help-97f1d353] ตั้งแต่ release 1610 สองเรื่องนี้แยกเป็นคนละ component และ material ledger เก็บหลายสกุลเงินโดยผูกกับ universal journal [@help-bcd6cc53] เปิด ML จึงไม่ได้แปลว่าต้องรันปิด actual costing ทุกเดือน
- **Price Determ. 3 ไม่ใช่ค่าที่ควรใส่เผื่อไว้** เอกสาร SAP ไม่แนะนำให้ใช้ 3 ถ้าไม่ได้เปิด actual costing [@help-6cf1d353]
- **วัสดุ V รับการ post พร้อมกันได้ดีขึ้น** ระบบที่ขึ้นใหม่ใช้การล็อกแบบไม่ผูกขาดเป็นค่าเริ่มต้นและปิดไม่ได้ ระบบที่ migrate มาเลือกเปิดเองได้ แต่เปิดแล้วย้อนกลับไม่ได้ [@help-c966c712] ผลข้างเคียงคือวัสดุ S ไม่มี moving average ทางสถิติให้ดูอีก [@help-73a2b953]
- **ตาราง FMLT_PRICE เป็นทางเลือกของระบบที่ข้อมูลราคาใหญ่มาก** ใช้เก็บราคาแทนแถวรายงวดใน `CKMLPP`, `CKMLCR` และ `CKMLPR` มีตั้งแต่ release 2023 และต้องขอสิทธิ์เปิดใช้จาก SAP ก่อน [@help-085ebc97] ถ้าบริษัทเปิดแล้ว รายงาน Z ที่อ่านราคาจากตาราง CKML ตรง ๆ ต้องทดสอบใหม่
:::

ใน ECC ที่เปิด material ledger ไว้แล้ว จอจะหน้าตาใกล้แบบหลังนี้เช่นกัน ก่อนใช้งาน SAP ให้ตรวจสี่ช่องใน Accounting 1 คือ ML act., Price determ., Price control และ Valuation class [@help-69f1d353ca]

## Valuation Class: เลขสี่หลักที่เลือกบัญชีให้

SAP ไม่มีบัญชีแยกรายวัสดุ วัสดุที่คล้ายกันใช้บัญชีสต็อกร่วมกัน และตัวที่จัดกลุ่มคือ valuation class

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

ตัวเชื่อมตรงกลางชื่อ **account category reference** (`T134-KKREF` และ `T025-KKREF`) เอกสาร SAP อธิบายห่วงโซ่นี้ตรงกัน คือ Material Type กำหนด account category reference แล้ว account category reference กำหนดว่ามี valuation class ใดให้เลือก [@help-28eb4596] คำอธิบายที่เห็นใน F4 มาจาก `T025T` และ `T025L`

| Material Type | ตัวอย่างในเล่ม | Valuation class | บัญชีสต็อก (ตัวอย่าง) |
|---|---|---|---|
| ROH | RM-STEEL-001 | 3000 | 1130100 |
| HALB | SF-FRAME-001 | 7900 | 1130200 |
| FERT | FG-CABINET-001 | 7920 | 1130300 |
| HAWA | TG-LOCK-001 | 3100 | 1130400 |
| VERP | PK-CARTON-001 | 3050 | 1130500 |
| ERSA | SP-BEARING-001 | 3040 | 1130600 |

Material Type หนึ่งมีหลาย valuation class ได้ บริษัทที่อยากเห็นเหล็กกับสารเคมีแยกบรรทัดในงบ ก็สร้าง valuation class เพิ่มใต้ account category reference เดิม แล้วผูกบัญชีใน `OBYC` ไม่ต้องสร้าง Material Type ใหม่ แต่ถ้าสร้าง valuation class แล้วลืมผูกบัญชี ใบรับของใบแรกจะล้มด้วย `M8 147` (บทที่ 18)

::: warn อย่าเลือก valuation class จากคำอธิบายที่ฟังดูใกล้เคียง
F4 ของ ROH อาจมี 3000, 3001, 3002 ที่ชื่อคล้ายกัน ถ้าไม่แน่ใจให้เปิด `MM03` ของวัสดุกลุ่มเดียวกันที่ใช้มานาน หรือถามบัญชีต้นทุน เลือกผิดแล้วระบบไม่เตือน เพราะทุกตัวในรายการถูกต้องสำหรับ Material Type นั้น คนที่เจอคือบัญชีตอนปิดงบ
:::

## Price Control: V หรือ S

**V (moving average price)** ให้ราคาวิ่งตามของที่ซื้อจริง ราคาเปลี่ยนเมื่อรับของหรือรับ invoice ในราคาที่ไม่เท่าราคาเดิม **S (standard price)** ให้ราคานิ่ง ผลต่างทั้งหมดไปลงบัญชี price difference [@help-6a5eb653]

ตัวเลขชุดเดียวกัน ให้ผลไม่เหมือนกัน

| เหตุการณ์ | ถ้า RM-STEEL-001 เป็น V 45.00 | ถ้าเป็น S 45.00 |
|---|---|---|
| ตั้งต้น 1,000 KG | มูลค่า 45,000 | มูลค่า 45,000 |
| รับ 500 KG ราคา PO 48.00 | สต็อกเพิ่ม 24,000 ราคาใหม่ 46.00 | สต็อกเพิ่ม 22,500 ผลต่าง 1,500 ลง PRD |
| Invoice มา 49.00 | สต็อกเพิ่มอีก 500 ราคาใหม่ 46.33 | ผลต่างอีก 500 ลง PRD ราคายัง 45.00 |
| มูลค่าสต็อกสุดท้าย | 69,500 | 67,500 |
| ผลต่างในงบกำไรขาดทุน | 0 | 2,000 |

SAP แนะนำให้ใช้ V กับวัตถุดิบและของซื้อมาขายไป ใช้ S กับของกึ่งสำเร็จรูปและสินค้าสำเร็จรูป ส่วนบริษัทที่เปิด actual costing ควรใช้ S ทั้งหมด [@help-d3f0d353] ถ้าใช้ V กับของผลิตเอง ใบสั่งผลิตหลายใบ settle ผลต่างเข้าสต็อกที่เหลืออยู่ไม่กี่ชิ้น ราคาจะพุ่งทั้งที่ของไม่ได้แพงขึ้นจริง SAP มีตัวอย่างคำนวณเรื่องนี้ไว้ [@help-bef1d353]

| เลือก | เมื่อ | สิ่งที่ต้องยอมรับ |
|---|---|---|
| V | ซื้อจากภายนอก ราคาขยับบ่อย อยากให้สต็อกใกล้ทุนจริง | พิมพ์ราคาหรือหน่วยผิดในใบเดียว ราคาเพี้ยนทันทีและทุกใบเบิกหลังจากนั้นใช้ราคาที่เพี้ยน |
| S | ผลิตเอง มี BOM กับ routing อยากวัดผลต่างการผลิต | ต้องมีรอบคำนวณและ release ต้นทุน และต้องมีคนอ่านบัญชีผลต่าง |

ค่าที่ระบบเสนอมาจาก Material Type (`T134-VPRSV`) และถ้าตั้งบังคับไว้ (`T134-KZVPR`) จะเปลี่ยนเป็นอย่างอื่นไม่ได้ ดูด้วย `OMS2`

::: case ราคาเหล็กเหลือ 7.54 บาทในใบรับใบเดียว
ผู้ซื้อเปิด PO เป็น TO แต่ใส่ราคาต่อ KG คือ 48.00 แทน 48,000.00 รับเข้า 5 TO ระบบคิดว่าได้เหล็ก 5,000 KG มาในราคา 240 บาท สต็อกเดิม 1,000 KG มูลค่า 45,000 กลายเป็น 6,000 KG มูลค่า 45,240 ราคาเฉลี่ยตกจาก 45.00 เหลือ 7.54 ถ้าสต็อกเดิมเหลือแค่ 10 KG มูลค่า 450 ราคาจะเหลือ 0.14 บาท ใบเบิกทุกใบก่อนมีคนเห็นจะใช้ราคานี้ การแก้คือกลับรายการรับของ แก้ PO แล้วรับใหม่ ส่วนใบเบิกที่ออกไปแล้วต้องให้บัญชีปรับ
:::

### เปลี่ยน price control ภายหลัง

หลายคนเข้าใจว่ามีสต็อกแล้วเปลี่ยนไม่ได้เลย เอกสาร SAP บอกละเอียดกว่านั้น [@help-7f5eb653]

| ทิศทาง | ทำได้เมื่อ | ผลกับมูลค่าสต็อก |
|---|---|---|
| S เป็น V | ทำได้ทุกเมื่อ | ไม่เปลี่ยน |
| V เป็น S | ทำได้ ยกเว้นเป็น header ของ split valuation หรือ standard price มาจาก cost estimate และไม่เท่า moving average price | ไม่เปลี่ยน |

ในหน้างานเงื่อนไขอื่นยังขวางได้อีก เช่น Material Type บังคับค่าไว้ หรือวัสดุใช้ Price Determ. 3 ซึ่งต้องเป็น S [@help-5af1d353] ข้อความที่จะเห็นคือ `M3 551` You cannot change the price control indicator หรือ `M3 160` Price control cannot be changed (cost component split exists) ถึงทำได้ก็ควรทำต้นงวดหลังเลื่อนงวดแล้ว เพราะการ post ย้อนงวดต้องใช้ price control เดียวกันทั้งสองงวด (`M7 087`)

## Price Unit และวิธีเก็บราคาเศษสตางค์

ช่องราคาเก็บทศนิยมเท่าสกุลเงิน เงินบาทได้สองตำแหน่ง ของชิ้นเล็กที่ราคา 0.0375 บาทจึงพิมพ์ตรง ๆ ไม่ได้ ทางออกคือยืดตัวหาร

| วิธีใส่ | Price Unit | ราคาที่ระบบเก็บ | มูลค่าของ 100,000 ชิ้น |
|---|---|---|---|
| ปัดเป็น 0.04 | 1 | 0.04 ต่อ 1 | 4,000.00 (สูงไป 6.7%) |
| ใช้ price unit | 1000 | 37.50 ต่อ 1,000 | 3,750.00 |

ข้อควรรู้เรื่อง price unit

- เรื่องนี้สำคัญกับวัสดุ S มากที่สุด เพราะราคาที่ปัดแล้วถูกใช้ตีค่าจริง วัสดุ V ใช้มูลค่าหารปริมาณ ราคาที่ปัดเป็นแค่ตัวแสดงผล
- Price Unit ในมาสเตอร์ไม่เกี่ยวกับ price unit ในราคาของ PO (`EKPO-PEINH`) ฝ่ายซื้อซื้อต่อ 100 แต่บัญชีเก็บต่อ 1,000 ได้
- Costing Lot Size ห้ามเล็กกว่า Price Unit (`M3 406`) ตั้ง price unit ก่อนแล้วค่อยตั้ง lot size
- เปลี่ยน price unit ใน `MM02` แล้วระบบแปลงราคาให้ตามสัดส่วน ถ้าแปลงแล้วทศนิยมไม่พอจะเตือน `M3 137` ถ้าต้องเปลี่ยนราคาไปพร้อมกันให้ทำใน `MR21`

::: warn พิมพ์ราคาถูก แต่ price unit ผิด
SF-FRAME-001 ราคา 700.00 ต่อ 1 PC ถ้าใส่ Price Unit 10 ระบบจะตีค่าชิ้นละ 70 บาท จอดูปกติเพราะเลข 700.00 ยังอยู่ตรงเดิม เวลาตรวจราคาให้อ่านสองช่องคู่กันเสมอ
:::

## Split Valuation: วัสดุเดียว หลายราคา

ใช้เมื่อของรหัสเดียวกันต้องมีราคาคนละก้อน เช่น ผลิตเองกับซื้อนอก ในประเทศกับนำเข้า ของใหม่กับของซ่อม **valuation category** บอกว่าแยกด้วยเกณฑ์อะไร **valuation type** คือแต่ละก้อน ระบบมาตรฐานมีตัวอย่างให้ เช่น B แยกตามวิธีจัดหา, H แยกตามแหล่งที่มา และ X ที่สร้าง batch เป็น valuation type ให้เองตอนรับของ [@help-f65eb653]

สมมติโรงงานอยากแยกเหล็กในประเทศกับเหล็กนำเข้า (ในเล่มนี้ RM-STEEL-001 ไม่ได้ทำ split จริง)

```flow
caption: Header รวมยอดของทุก valuation type ราคาของ header คือค่าเฉลี่ย
nodes:
  - {id: h, at: [1, 0], t: MBEW header, s: BWTAR ว่าง, k: table, fields: ["*BWKEY = 1000", "BWTTY = H", "LBKUM = 1,000", "SALK3 = 46,400", "VPRSV = V, VERPR = 46.40"]}
  - {id: a, at: [0, 1], t: "MBEW ก้อน LOCAL", s: เหล็กในประเทศ, k: table, fields: ["*BWTAR = LOCAL", "LBKUM = 600", "SALK3 = 27,000", "VERPR = 45.00"]}
  - {id: b, at: [2, 1], t: "MBEW ก้อน IMPORT", s: เหล็กนำเข้า, k: table, fields: ["*BWTAR = IMPORT", "LBKUM = 400", "SALK3 = 19,400", "VERPR = 48.50"]}
edges:
  - [a, h, รวมยอด, {o: t, i: l}]
  - [b, h, รวมยอด, {o: t, i: r}]
```

ลำดับการสร้าง [@help-fc5eb653]

1. `MM01` สร้าง Accounting 1 ตามปกติ ใส่ Valuation Category (เช่น H) เว้น valuation type ว่างไว้ และ Price control ต้องเป็น V บันทึกแล้วได้ header
2. `MM01` รหัสเดิมอีกครั้ง คราวนี้ popup Organizational Levels มีช่อง Valuation Type เพิ่มขึ้นมา ใส่ LOCAL แล้วกรอกราคากับ valuation class ของก้อนนี้
3. ทำซ้ำกับ IMPORT จะใช้ price control คนละแบบหรือ valuation class คนละตัวต่อก้อนก็ได้

จากนั้นทุกรายการต้องบอกว่าเป็นก้อนไหน ใน MIGO ช่องที่ใส่ valuation type คือช่อง Batch [@help-0763bd53] ลืมใส่จะเจอ `M7 149` Enter a valuation type in field 'Batch' และถ้าก้อนนั้นยังไม่ได้สร้าง Accounting ก็รับไม่ได้เหมือนวัสดุที่ไม่มี Accounting view

::: note ตัดสินใจก่อนมีสต็อก
เปิด split valuation ทีหลังทำได้เฉพาะตอนสต็อกและเอกสารค้างเป็นศูนย์ ไม่อย่างนั้นจะเจอ `M3 194` The valuation category cannot be changed; choose "Display errors" ถ้าใช้ product costing อยู่ด้วย ต้องรู้ว่า cost estimate ปล่อยราคาได้ที่ระดับ header เท่านั้น ปล่อยลงแต่ละ valuation type ไม่ได้ [@help-d3f0d353]
:::

## สต็อกที่ผูกกับ sales order และ project

ของที่ผลิตเฉพาะลูกค้ารายหนึ่งเก็บเป็น sales order stock (E) หรือ project stock (Q) ถ้าบริษัทเลือกให้สต็อกแบบนี้มีมูลค่า ราคาและมูลค่าจะไม่อยู่ใน `MBEW` แต่อยู่ใน `EBEW` และ `QBEW` ซึ่งมีคีย์เพิ่มเป็นเลข sales order กับ item หรือ WBS element

สองช่องใน Accounting 1 ใช้กำหนดว่าสต็อกแบบนี้ลงบัญชีไหน [@help-bba4b953] ปล่อยว่างแปลว่าใช้ valuation class เดียวกับสต็อกปกติ ใส่ค่าเมื่อบัญชีอยากเห็นยอดแยก เช่น ให้ตู้ที่ทำตามแบบลูกค้าอยู่คนละบัญชีกับตู้มาตรฐาน ในรายงานมูลค่า ถ้าอ่านแต่ `MBEW` แล้วยอดต่ำกว่าบัญชี ให้ตามต่อที่สองตารางนี้

## Accounting 2: ราคาสำหรับปิดงบ

```sapgui
caption: Accounting 2 ช่องที่คนส่วนใหญ่ปล่อยว่างจนถึงวันปิดปี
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
  - "**Tax price** กับ **Commercial price** เก็บราคาที่ใช้ปิดงบด้านภาษีและด้านบัญชี อย่างละสามช่อง เช่น `MBEW-BWPRS` และ `MBEW-BWPRH`"
  - "**Devaluation ind.** ตัวนับของเคลื่อนช้า `MRN2` บวกให้ 1 ทุกครั้งที่พบว่ายังเคลื่อนช้า และล้างเป็นศูนย์เมื่อกลับมาเคลื่อนเร็ว เก็บที่ `MBEW-ABWKZ`"
  - "**Price unit** ของราคาในกลุ่มนี้แยกจาก Accounting 1 เก็บที่ `MBEW-BWPEI`"
  - "**LIFO/FIFO-relevant** ติ๊กเมื่อวัสดุอยู่ในการตีราคาแบบ LIFO หรือ FIFO เก็บที่ `MBEW-XLIFO`"
```

ราคาหกช่องนี้ไม่กระทบการ post ประจำวัน มีไว้สำหรับหลักราคาทุนหรือราคาตลาดที่ต่ำกว่า ของที่ซื้อมา 10 แต่ตลาดเหลือ 7 ต้องแสดงที่ 7 ส่วนของที่ตลาดขึ้นไป 15 ยังแสดงที่ 10 [@help-595fb653]

ช่องไหนเก็บผลของวิธีไหน SAP ไม่บังคับ เอกสารให้ตัวอย่างว่า Tax price 1 เก็บผลจากราคาตลาด 2 จากจำนวนเดือนที่สต็อกใช้ได้ 3 จากอัตราการเคลื่อนไหว [@help-aa5fb653] ข้อตกลงนี้ต้องมาจากฝ่ายบัญชีและเขียนไว้เป็นเอกสาร โปรแกรมที่เติมค่าคือ `MRN0` (ราคาตลาด), `MRN1` (range of coverage) และ `MRN2` (movement rate) ตัวหลังใช้ Devaluation ind. เลือกเปอร์เซ็นต์ที่จะหักราคา ถ้ารันปีละครั้ง เลขนี้เท่ากับจำนวนปีที่ของเคลื่อนช้า [@help-8f5fb653]

LIFO สองช่องล่างใช้เฉพาะบริษัทที่กฎหมายและมาตรฐานบัญชีของประเทศอนุญาต ติ๊กที่วัสดุแล้วใส่ pool ถ้าต้องการรวมหลายวัสดุเป็นกลุ่มเดียว [@help-ec5fb653] บริษัทในไทยที่ใช้มาตรฐานการรายงานทางการเงินไม่ใช้ LIFO จึงเว้นว่าง

## Costing 1: ข้อมูลที่ CK11N หยิบไปคำนวณ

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
  - "**Origin group** แยกต้นทุนวัสดุที่อยู่ใต้ cost element เดียวกันออกเป็นกลุ่ม เก็บที่ `MBEW-HRKFT`"
  - "**With Qty Structure** คำนวณจาก BOM และ routing เก็บที่ `MBEW-EKALR`"
  - "**Overhead Group** ใช้เลือกอัตราค่าใช้จ่ายทางอ้อมใน costing sheet เก็บที่ `MBEW-KOSGR`"
  - "**Material origin** ให้ CO บันทึกเลขวัสดุคู่กับ cost element เก็บที่ `MBEW-HKMAT`"
  - "**Variance Key** ส่งต่อไปเป็นค่าตั้งต้นของใบสั่งผลิต ใช้ตอนคำนวณผลต่าง เก็บที่ `MARC-AWSLS`"
  - "**Profit Center** เก็บที่ `MARC-PRCTR` เป็นช่องเดียวกับใน Sales และ Plant Data"
  - "กลุ่ม BOM กับ routing ใส่เมื่อมีหลายทางเลือกและต้องการล็อกตัวที่ใช้คิดต้นทุน เว้นว่างแปลว่าให้ระบบเลือก"
  - "**SpecProcurem Costing** ใช้แทน special procurement ของ MRP เฉพาะตอนคิดต้นทุน เก็บที่ `MARC-SOBSK`"
  - "**Costing Lot Size** จำนวนที่ใช้คำนวณหนึ่งรอบ เก็บที่ `MARC-LOSGR`"
```

ความหมายของช่องกลุ่ม General data ในรูปเป็นไปตามเอกสารของ Product Cost Controlling [@help-9994d753]

### Costing Lot Size เปลี่ยนต้นทุนต่อชิ้น

Costing lot size เป็นฐานปริมาณของการคิดต้นทุน [@help-9f94d753] ค่าที่โตตามจำนวนชิ้นไม่ได้รับผลกระทบ แต่ค่า setup ที่จ่ายครั้งเดียวต่อรอบถูกหารด้วยเลขนี้ สมมติค่าประกอบ 150 บาทต่อตู้ของ FG-CABINET-001 มาจากค่าแรงเดินงาน 100 บาทต่อตู้ กับค่า setup 500 บาทต่อรอบ

| Costing Lot Size | Setup ต่อตู้ | ค่าประกอบต่อตู้ | ต้นทุนตู้ |
|---|---|---|---|
| 1 | 500.00 | 600.00 | 1,450.00 |
| 10 | 50.00 | 150.00 | **1,000.00** |
| 100 | 5.00 | 105.00 | 955.00 |

ใส่ 1 เพราะ "ไม่รู้จะใส่อะไร" ทำให้ต้นทุนเท่าราคาขายพอดีและฝ่ายขายคิดว่าสินค้าไม่มีกำไร ใส่สูงเกินจริงทำให้ใบสั่งผลิตขาดทุนทุกใบ ให้ใส่ขนาดล็อตที่ผลิตจริงบ่อยที่สุด และไม่จำเป็นต้องเท่ากับ lot size ของ MRP

### ช่องที่ลืมบ่อยและผลที่ตามมา

| ช่อง | ถ้าลืม | เห็นปัญหาที่ไหน |
|---|---|---|
| With Qty Structure | ระบบไปหา cost estimate แบบไม่มี BOM กับ routing แทน | ต้นทุนของตัวแม่ใน `CK11N` หยิบราคาผิดแหล่ง |
| Material origin | รายงานใบสั่งผลิตเห็นแต่ยอดรวมของ cost element แยกรายวัสดุไม่ได้ | `KKBC_ORD` |
| Variance Key | คำนวณผลต่างของใบสั่งผลิตไม่ได้ตอนปิดงวด | `KKS2` |
| Profit Center | ยอดไปอยู่ที่ dummy profit center [@help-094ad953] บางบริษัทตั้งให้ post ไม่ผ่าน | งบแยก profit center |

ตั้งค่า variance key ให้ขึ้นเองต่อ plant ได้ที่ `OKVW` ติ๊ก Material origin ให้ครบตั้งแต่สร้าง เพราะมีผลกับรายการที่เกิดหลังติ๊กเท่านั้น เอกสารเก่าไม่ถูกเติมย้อนหลัง

Profit Center เป็นช่องที่เปลี่ยนแล้วกระทบกว้าง สต็อกเดิมไม่ถูกย้ายตามทันที และเอกสารต่อเนื่องอย่างใบรับของจาก PO ยังใช้ profit center ที่จับไว้ในเอกสารต้นทาง [@help-094ad953] ใน S/4HANA และระบบที่ใช้ new G/L ต้องถามบัญชีก่อนเปลี่ยนทุกครั้ง

## Costing 2: ผลที่กลับมาจากการคำนวณ

```sapgui
caption: Costing 2 ราคามาตรฐานสามช่วงเวลา และ planned price ที่ใส่เอง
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
  - "**Future** มาจากการ mark ใน `CK24`, **Current** มาจากการ release, **Previous** คือตัวที่ถูกแทน"
  - "ราคาที่ใช้ตีค่าสต็อกจริง เก็บที่ `MBEW-STPRS`"
  - "**Planned price 1 ถึง 3** พิมพ์เอง เก็บที่ `MBEW-ZPLP1` ถึง `MBEW-ZPLP3` ให้ cost estimate หยิบไปใช้ตาม valuation variant"
  - "กลุ่มนี้คือข้อมูลเดียวกับ Accounting 1 แสดงให้ดูเฉย ๆ"
```

ข้อมูล standard cost estimate บนจอนี้แก้ไม่ได้ ต้องมาจากการคำนวณ ตัวเลขอนาคต 1,030.00 ในรูปมาจากสมมติว่าแผนปี 2027 ใช้ราคาเหล็ก 47.50 โครงตู้ใช้เหล็ก 12 KG จึงแพงขึ้น 30 บาท

ลำดับที่ราคาเลื่อนจากซ้ายไปขวา

1. `CK11N` หรือ `CK40N` คำนวณ ได้ cost estimate สถานะ KA ถ้ามี error จะเป็น KF และ mark ไม่ได้ [@help-9196d753]
2. **Mark** ใน `CK24` ราคาไปอยู่ช่อง Future ยังไม่มีผลกับสต็อก
3. **Release** ในงวดที่ราคาเริ่มใช้ ราคาย้ายเป็น Current ราคาเดิมเป็น Previous และสต็อกถูกตีค่าใหม่ทันที [@help-d4efd453]

Release ได้งวดละครั้งและย้อนไม่ได้ [@help-9d96d753] ลบ cost estimate แล้วราคาเก่าไม่กลับมา จึงควรเทียบราคาใหม่กับราคาเดิมทุกบรรทัดก่อนกด การเดินรอบนี้ทั้งกระบวนอยู่ในบทที่ 18

**Planned price กับ future price ไม่ใช่ตัวเดียวกัน**

| ช่อง | อยู่ที่ | ใช้ทำอะไร | มีผลกับสต็อกไหม |
|---|---|---|---|
| Future price | Accounting 1 (`MBEW-ZKPRS`) | ราคาสต็อกงวดหน้าที่ตั้งเอง | มี เมื่อ release ด้วย `CKME` หรือระบบ release ให้อัตโนมัติตามที่ตั้งไว้ |
| Planned price 1 ถึง 3 | Costing 2 (`MBEW-ZPLP1`) | ราคาวัตถุดิบสำหรับคิดต้นทุนตัวแม่ | ไม่มี |
| Future planned price | Costing 2 (`MBEW-ZPLPR`) | ผล mark จาก cost estimate | มี เมื่อ release |

ถ้ามีทั้ง cost estimate ที่ mark ไว้และ future price ที่ใส่เอง ระบบหยิบ cost estimate ก่อน [@help-73a2b953]

ใช้ Planned price 1 กับ RM-STEEL-001 เป็นเรื่องที่ควรทำ เพราะราคา V ขยับได้ทุกครั้งที่รับของหรือลง invoice ถ้าให้ต้นทุนมาตรฐานของตู้อิงราคา V ในวันที่กดคำนวณ คำนวณสองวันอาจได้สองราคา

## ทำไมมีสต็อกแล้วเปลี่ยน Valuation Class ไม่ได้

มูลค่า 45,000 ของ RM-STEEL-001 นั่งอยู่ในบัญชี 1130100 แล้ว ถ้าเปลี่ยน valuation class เป็นตัวที่ชี้ไป 1130400 เฉย ๆ การเบิกครั้งหน้าจะเครดิต 1130400 ทั้งที่ของเข้าทาง 1130100 บัญชีหนึ่งค้างยอดไม่มีวันหมด อีกบัญชีติดลบ ระบบจึงกันไว้ด้วย `M3 368` The valuation class cannot be changed, choose 'Display error' กดปุ่มนั้นแล้วระบบบอกว่าติดเรื่องอะไร ที่พบบ่อยคือยังมีสต็อกในงวดนี้หรืองวดก่อน และมี PO หรือใบสั่งผลิตค้าง

วิธีที่ทำกันใน ECC และ S/4HANA ที่ยังไม่มีเครื่องมือในกล่องถัดไป ลำดับกดทีละหน้าจออยู่ในบทที่ 13

1. ตกลงกับบัญชีเรื่องวัน เลขบัญชี และงวด ช่วงที่ทำง่ายคือต้นงวดใหม่ก่อนเริ่มรับจ่าย ขณะที่ยังลงย้อนงวดก่อนได้ เพราะยอดของงวดก่อนต้องเป็นศูนย์ด้วย
2. เคลียร์ PO, invoice และใบสั่งผลิตที่ค้างของวัสดุนั้น
3. นำสต็อกออกให้เป็นศูนย์ทุก storage location และทุก stock type รวม special stock ด้วย movement type ที่บัญชีกำหนด เช่น 562 สำหรับ unrestricted
4. `MM02` เปลี่ยน valuation class แล้วบันทึก
5. นำสต็อกกลับด้วยปริมาณเดิม เช่น 561 และพิมพ์มูลค่าเดิมลงในช่องจำนวนเงินด้วย ถ้าปล่อยให้ระบบคูณจากราคาที่ปัดแล้ว เศษจะค้างในบัญชีคู่
6. รัน `MB5L` ดูทั้งสองบัญชี และดูว่าบัญชีคู่ของ 561/562 เป็นศูนย์

::: s4 S/4HANA 2025 มีเครื่องมือเปลี่ยน valuation class โดยตรง
ตั้งแต่ 2025 FPS02 มีแอป Manage Valuation Class Changes เปลี่ยน valuation class พร้อมสร้างรายการโอนมูลค่าจากบัญชีเก่าไปบัญชีใหม่ให้ เอกสารระบุว่าใช้ได้ใน SAP S/4HANA Cloud Private Edition และต้องตั้งค่ากับให้สิทธิ์ก่อน [@help-da65855c] ทำได้โดยไม่ต้องหยุดระบบ แต่ไม่ย้ายรายการค้างในบัญชีที่คุมแบบ open item เช่น GR/IR [@help-eba2b194]
:::

## MR21: เปลี่ยนราคาให้มีเอกสารบัญชีรองรับ

เมื่อวัสดุมีสต็อก การเปลี่ยนราคาคือการเปลี่ยนมูลค่าสินทรัพย์ จึงต้องมีเอกสารบัญชี และนั่นคืองานของ `MR21` ไม่ใช่ `MM02` เดินเมนูจาก Logistics > Materials Management > Valuation > Material Price Change > Change Material Prices [@help-82a2b953] และเปลี่ยนได้ทั้งวัสดุ S และ V [@help-73a2b953] ตัวเลขในรูปเป็นตัวอย่างแยก บทอื่นยังใช้ราคาเดิม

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
  - "**New price** ราคาใหม่ ระบบคำนวณมูลค่าที่เปลี่ยนให้เอง ล็อก 320 × 5.00 = 1,600.00 กล่อง 100 × 1.50 = 150.00"
  - "**Unit** คือ price unit เปลี่ยนตรงนี้พร้อมราคาได้"
```

บันทึกแล้วระบบเดบิต 1130400 จำนวน 1,600 และ 1130500 จำนวน 150 เครดิตบัญชีรายได้หรือค่าใช้จ่ายจากการตีราคารวม 1,750 ส่วนปริมาณไม่เปลี่ยน ถ้าไม่มีสต็อก ราคาเปลี่ยนอย่างเดียวไม่มีเอกสารบัญชี

ระบบที่เปิด material ledger มีแท็บของสกุลเงินอื่นด้วย ราคาแต่ละสกุลเปลี่ยนแยกกัน จึงต้องเปิดแท็บเหล่านั้นและใส่ราคาใหม่ให้ครบ [@help-82a2b953]

::: warn สามกรณีที่ไม่ควรใช้ MR21
- วัสดุ S ที่มี standard cost estimate ให้คำนวณและ release ใหม่ ถ้าพิมพ์ราคาทับ ราคาจะไม่ตรงกับ cost component ที่เก็บไว้ และระบบอาจเตือนด้วย `M8 155`
- ราคา V เพี้ยนเพราะ PO หรือ invoice ผิด ให้แก้ที่เอกสารต้นเหตุก่อน
- สต็อกติดลบ ระบบไม่ยอม (`M8 345`) ต้องแก้ยอดติดลบก่อน
:::

## ข้อความที่เจอตอนกรอก

ข้อความจริงจาก message class M3 [@ds-m3]

| ข้อความ | สาเหตุ | ทำอย่างไร |
|---|---|---|
| `M3 407` Enter a valuation class | เปิด Accounting แล้วไม่ใส่ | ใส่ตามตารางของบริษัท |
| `M3 180` Valuation class & not allowed for material type & | คนละ account category reference | กด F4 เลือกจากรายการ |
| `M3 129` The valuation class & does not exist | พิมพ์เลขผิด | กด F4 |
| `M3 834` Specify a price control | ช่อง price control ว่าง | ใส่ S หรือ V |
| `M3 131` With price control V, enter a moving average price | เลือก V แต่ไม่ใส่ราคา | ใส่ Moving price |
| `M3 132` With price control S, enter a standard price | เลือก S แต่ไม่ใส่ราคา | ใส่ Standard price |
| `M3 185` Only price control "V" is possible for split valuation | ใส่ S ที่ header ของ split valuation | ใช้ V ที่ header แล้วค่อยใช้ S ที่แต่ละก้อน |
| `M3 137` The new price unit causes rounding errors in the standard price | ลด price unit แล้วทศนิยมหาย | ใช้ price unit ที่ใหญ่พอ |
| `M3 406` The costing lot size must not be smaller than the price unit | Lot size เล็กกว่า price unit | เพิ่ม lot size |
| `M3 410` Profit center & not defined | ไม่มี profit center นี้ หรือวันที่ไม่ครอบคลุม | ถาม CO |
| `M3 650` Costing data is only useful if valuation takes place at plant level | บริษัทตีราคาที่ระดับ company code | ไม่ใช้ Costing view |

## ตารางเบื้องหลัง

| ตาราง | เก็บอะไร | คีย์ที่ใช้ค้น |
|---|---|---|
| `MBEW` | ราคา มูลค่า valuation class ของสต็อกปกติ | MATNR, BWKEY, BWTAR |
| `MBEWH` | ประวัติรายงวดของ `MBEW` | เพิ่ม LFGJA, LFMON |
| `EBEW`, `QBEW` | แบบเดียวกันของ sales order stock และ project stock | เพิ่ม SOBKZ และเลขเอกสารหรือ WBS |
| `T025`, `T025K`, `T134` | valuation class, account category reference, ค่าตั้งต้นของ Material Type | BKLAS, KKREF, MTART |
| `CKMLHD` | หัวของ material ledger แปลงวัสดุกับ valuation area เป็นเลข `CKMLHD-KALNR` | MATNR, BWKEY |
| `CKMLPP` | ปริมาณรายงวดใน material ledger | KALNR, BDATJ, POPER |
| `CKMLCR` | ราคาและมูลค่ารายงวดแยกตามสกุลเงิน | KALNR, BDATJ, POPER, CURTP |

`MBEWH` หลอกคนอ่านบ่อย ระบบสร้างแถวของงวดก่อนก็ต่อเมื่อข้อมูลที่เกี่ยวกับงวดเปลี่ยนเท่านั้น [@help-7480c153] ถ้าหางวด 10/2026 แล้วไม่เจอแถว ไม่ได้แปลว่ายอดเป็นศูนย์ ให้ดูแถวของงวดถัดไปที่มีอยู่ ถ้าไม่มีเลยจึงใช้ค่าปัจจุบันใน `MBEW`

ใน S/4HANA รายการของ material ledger เก็บที่ตาราง MLDOC [@help-60754d5d] และ actual costing แบบใหม่มีที่เก็บข้อมูลของตัวเอง [@help-bcd6cc53] รายงาน Z เดิมที่อ่านผลต่างรายงวดจากตาราง CKML ต้องตรวจใหม่ก่อนใช้

::: dev อ่านได้ เขียนเองไม่ได้
ดูราคาเร็วที่สุดใช้ `SE16N` ที่ `MBEW` ใส่ MATNR กับ BWKEY แล้วอ่าน `MBEW-VPRSV` ก่อน จึงรู้ว่าต้องใช้ `MBEW-VERPR` หรือ `MBEW-STPRS` แล้วหารด้วย `MBEW-PEINH` ทุกครั้ง ใน S/4HANA ตารางนี้ยังอ่านได้ แต่ยอดสต็อกและมูลค่าคำนวณมาจาก `MATDOC` และ material ledger ผ่าน CDS view ห้าม UPDATE ตรงทุกกรณี เปลี่ยนราคาให้ผ่าน `MR21` หรือ BAPI (บทที่ 24)
:::

## ตรวจก่อนบันทึก

::: check Accounting และ Costing
- Valuation class ตรงกับวัสดุกลุ่มเดียวกันที่บัญชีใช้อยู่
- อ่านราคาคู่กับ price unit แล้วได้ราคาต่อชิ้นที่ถูก
- ของซื้อเข้าเป็น V ของผลิตเองเป็น S หรือเป็นไปตามนโยบายที่บัญชีเขียนไว้
- ของผลิตเองติ๊ก With Qty Structure และ Material origin
- Costing lot size เป็นขนาดล็อตที่ผลิตจริง และไม่เล็กกว่า price unit
- Profit center ใส่แล้วและยังใช้งานได้ในวันนี้
- plant อื่นที่จะเก็บของตัวนี้ มี Accounting ของตัวเองแล้ว
:::
