# FI/CO: เงินวิ่งตามของ

คนคลังกด Post ใน `MIGO` หนึ่งครั้ง ระบบสร้างเอกสารบัญชีให้พร้อมกันโดยไม่ถามเลขบัญชีสักช่อง ทุกอย่างมาจากสองที่ คือค่าใน Accounting view ของวัสดุ กับตารางที่ตั้งไว้ใน `OBYC` บทนี้ตามเงินตั้งแต่เหล็กเข้าโรงงานจนตู้ถึงมือลูกค้า เลขบัญชี ราคา และเลขเอกสารทั้งหมดเป็นตัวอย่างสมมติ บริษัทคุณใช้เลขอื่นแน่นอน

## เอกสารบัญชีใบแรก: รับเหล็กจาก PO

PO 4500001234 สั่ง RM-STEEL-001 จำนวน 500 KG ราคา 48.00 บาทต่อ KG ก่อนรับมีสต็อก 1,000 KG มูลค่า 45,000 พอกด Post ได้ material document 5000005678 เปิดใน `MIGO` แบบ Display > Material Document ไปที่แท็บ Doc. Info แล้วกดปุ่ม FI Documents จะเจอใบนี้ (ECC เปิดจาก `MB03` ได้ด้วย)

```sapgui
caption: เอกสารบัญชีที่ระบบสร้างจาก MIGO movement type 101
tcode: FB03
title: "Display Document: Data Entry View"
menu: [Document, Edit, Goto, Extras, Settings, Environment, System, Help]
apptb: [Display Currency, General Ledger View]
body:
  - group: Data Entry View
    rows:
      - [{l: Document Number, v: "5000000812", w: 12, ro: true, n: 1}, {l: Company Code, v: "1000", w: 6, ro: true}]
      - [{l: Fiscal Year, v: "2026", w: 6, ro: true}, {l: Posting Date, v: "15.12.2026", w: 11, ro: true}]
      - [{l: Period, v: "12", w: 4, ro: true}, {l: Currency, v: THB, w: 5, ro: true}]
  - table:
      cols: [{h: CoCd, w: 5}, {h: Itm, r: true, w: 4}, {h: PK, w: 4}, {h: Account, w: 9}, {h: Description, w: 24}, {h: Amount, r: true, w: 14}, {h: Curr., w: 5}]
      rows:
        - ["1000", "1", {v: "89", n: 2}, "1130100", {v: Raw materials, n: 3}, "24,000.00", THB]
        - ["1000", "2", "96", "2110900", {v: GR/IR clearing, n: 4}, "24,000.00-", THB]
status: {k: S, t: ""}
notes:
  - "เลขเอกสาร FI คนละชุดกับ material document ตัวเชื่อมคือ `BKPF-AWTYP` กับ `BKPF-AWKEY` ซึ่งเก็บเลข material document ต่อด้วยปี"
  - "**PK** posting key มาจากการตั้งค่าของ transaction key ไม่ได้มาจากผู้ใช้"
  - "บัญชีนี้มาจาก BSX กับ valuation class 3000"
  - "บัญชีนี้มาจาก WRX รับของก่อน invoice จึงใช้ราคา PO แล้วรอใบแจ้งหนี้มาหักล้าง"
```

หลังรับ วัสดุมี 1,500 KG มูลค่า 69,000 ราคาเฉลี่ยใหม่ 46.00 รายละเอียดของหน้าจอ `MIGO` อยู่ในบทที่ 17 ส่วนใบวางบิลอยู่ในบทที่ 16 บทนี้สนใจเฉพาะบรรทัดบัญชี

## ระบบหาเลขบัญชีเจอได้อย่างไร

คำถามเดียวที่ `T030` ตอบคือ "คีย์ชุดนี้ลงบัญชีไหน" ทุกอย่างก่อนหน้านั้นคือการประกอบคีย์

```flow
caption: การประกอบคีย์ก่อนอ่าน T030 จาก movement type และจากวัสดุ
nodes:
  - {id: mv, at: [0, 0], t: T156, s: "MIGO 101", k: table, fields: ["*BWART = 101", "BUSTR = 101"]}
  - {id: sy, at: [1, 0], t: T156SY, s: หา value string, k: table, fields: ["*BUSTR, KZBEW, SOBKZ...", "BUSTW = WE01"]}
  - {id: tw, at: [2, 0], t: T156W, s: รายชื่อคีย์ที่ใช้ได้, k: table, fields: ["*BUSTW = WE01", "VORSL = BSX, WRX, PRD..."]}
  - {id: cl, at: [0, 1], t: MBEW, s: จากวัสดุ, k: table, fields: ["BKLAS = 3000"]}
  - {id: gr, at: [1, 1], t: T001K, s: จาก plant, k: table, fields: ["BWMOD = 0001"]}
  - {id: tx, at: [2, 1], t: T156X, s: จาก movement type, k: table, fields: ["KOMOK = VBR, AUF..."]}
  - {id: key, at: [3, 1], t: Transaction key, s: BSX WRX PRD GBB, k: proc}
  - {id: t30, at: [1, 2], t: T030, s: ตั้งด้วย OBYC, k: table, fields: ["*KTOPL, KTOSL, BWMOD", "*KOMOK, BKLAS", "KONTS / KONTH"]}
  - {id: gl, at: [3, 2], t: G/L account, s: "1130100", k: fi}
edges:
  - [mv, sy, BUSTR]
  - [sy, tw, BUSTW]
  - [tw, key, ได้คีย์, {o: r, i: t}]
  - [cl, t30, "", {o: b, i: t}]
  - [gr, t30, "", {o: b, i: t}]
  - [tx, t30, "", {o: b, i: t}]
  - [key, t30, "", {o: b, i: t}]
  - [t30, gl, เลขบัญชี]
```

| คีย์ | มาจากไหน | ตัวอย่าง | ใครตั้ง |
|---|---|---|---|
| Chart of accounts | `T001-KTOPL` ของ company code | ผังบัญชีของบริษัท | FI ด้วย `OBY6` |
| Transaction key | `T156W-VORSL` ตาม value string | BSX, WRX, PRD, GBB | SAP ตั้งมาให้ ไม่ควรแก้ |
| Valuation grouping code | `T001K-BWMOD` | 0001 ใช้ร่วมกันทั้ง plant 1000 และ 1100 | MM ด้วย `OMWD` |
| Account modifier | `T156X-KOMOK` | VBR, VAX, AUF | MM ด้วย `OMWN` |
| Valuation class | `MBEW-BKLAS` | 3000 | ผู้สร้างวัสดุ |

**Valuation area** คือ plant จึงอ่านราคาและ valuation class คนละแถวต่อ plant ส่วน **valuation grouping code** จัดหลาย plant ให้ใช้ชุดบัญชีเดียวกัน ถ้าไม่มีสิ่งนี้ บริษัทที่มี 40 plant ต้องตั้ง `OBYC` ซ้ำ 40 รอบ เปิดใช้ด้วย `OMWM`

**Value string** (`T156SY-BUSTW`) คือรายชื่อ transaction key ที่ movement นี้อาจใช้ ระบบไม่ได้หาจากเลข movement type ตรง ๆ แต่ผ่านรหัสอ้างอิงใน `T156-BUSTR` บวกกับเงื่อนไขอื่น เช่น มี PO หรือ production order (`T156SY-KZBEW`) และเป็น special stock หรือไม่ movement type 101 ตัวเดียวจึงลงบัญชีต่างกันได้ตามที่มาของการรับ การรับจาก PO ใช้ WE01 ซึ่งมี BSX, WRX, PRD, ค่าขนส่ง และตัวอื่นอยู่ในรายชื่อ ระบบใช้เฉพาะตัวที่มียอด วัสดุ V ที่รับราคา PO จึงเห็นแค่ BSX กับ WRX

**Account modifier** มีความหมายกับ GBB มากที่สุด เพราะ GBB คือบัญชีคู่ของสต็อกที่มีได้หลายความหมาย

| GBB + modifier | ใช้เมื่อ | บัญชีตัวอย่าง |
|---|---|---|
| VBR | เบิกใช้ให้ cost center หรือ production order (201, 261) | 5110100 |
| AUF | รับของจาก production order (101) | 5210100 |
| VAX | ส่งของให้ลูกค้า ไม่มี account assignment ใน sales order | 5200100 |
| VAY | ส่งของให้ลูกค้า เมื่อ sales order item เป็นตัวเก็บต้นทุน | ตาม CO |
| VNG | ทำลายของ (551) | บัญชีของเสีย |
| INV | ผลต่างจากการนับ (701, 702) | บัญชีผลต่างนับสต็อก |
| BSA | ตั้งยอดยกมา (561) | บัญชีพักยกยอด |

การใช้ VAY เมื่อ sales order item ถือต้นทุนและรายได้ และ VAX เมื่อไม่ถือ เป็นไปตามเอกสาร SAP [@help-1e20ba53]

### OBYC: ที่ที่คำตอบเก็บอยู่

```sapgui
caption: OBYC เลือก transaction BSX แล้วผูก valuation class กับบัญชี
tcode: OBYC
title: "Configuration Accounting Maintain : Automatic Posts - Accounts"
menu: [Edit, Goto, Extras, System, Help]
apptb: [Posting Key, Procedures, {t: Rules, n: 1}]
body:
  - rows:
      - [{l: Chart of Accounts, v: "1000", w: 6, ro: true, d: Thai Cabinet CoA}]
      - [{l: Transaction, v: BSX, w: 5, ro: true, d: Inventory posting, n: 2}]
  - group: Account assignment
    table:
      cols: [{h: Valuation modif., w: 16}, {h: Valuation class, w: 16}, {h: Account, w: 14}]
      rows:
        - [{v: "0001", n: 3}, "3000", {v: "1130100", n: 4}]
        - ["0001", "3040", "1130600"]
        - ["0001", "3050", "1130500"]
        - ["0001", "3100", "1130400"]
        - ["0001", "7900", "1130200"]
        - ["0001", "7920", "1130300"]
status: {k: S, t: ""}
notes:
  - "**Rules** เลือกว่า transaction นี้แยกบัญชีตามอะไรบ้าง เดบิตกับเครดิต, modifier, valuation class ถ้าไม่ติ๊ก valuation class ทุกวัสดุจะลงบัญชีเดียว เก็บที่ `T030R`"
  - "**Transaction** หนึ่งแถวในรายการของกลุ่ม RMK คือหนึ่ง transaction key"
  - "**Valuation modif.** คือ valuation grouping code ไม่ใช่เลข plant"
  - "แก้ตรงนี้มีผลกับทุกวัสดุใน valuation class นั้นทันที และไม่ย้ายยอดเก่าให้"
```

ก่อนเพิ่มหรือแก้แถว ลอง simulate ด้วย `OMWB` หรือปุ่ม Simulation ใส่ plant, วัสดุ และ movement type แล้วดูว่าได้บัญชีครบทุก transaction key หรือไม่ บัญชีที่ผูกกับ BSX ควรตั้งใน `FS00` ให้รับเฉพาะรายการอัตโนมัติ (`SKB1-XINTB`) ไม่อย่างนั้นคนจะ post มือเข้าไปแล้วยอดไม่ตรงกับสต็อก

Transaction key ที่ผู้ใช้ MM เจอในเอกสารจริง

| Key | ความหมาย | เกิดตอนไหน |
|---|---|---|
| BSX | สินค้าคงเหลือ | ทุกครั้งที่มูลค่าสต็อกเปลี่ยน |
| WRX | GR/IR | รับของและรับ invoice |
| PRD | ผลต่างราคา | วัสดุ S หรือวัสดุ V ที่ของหมดไปแล้ว |
| GBB | บัญชีคู่ของสต็อก | เบิก, ขาย, รับผลิต, ทำลาย, นับ |
| UMB | รายได้หรือค่าใช้จ่ายจากการตีราคาใหม่ | `MR21`, `MR22`, release ต้นทุนมาตรฐาน |
| FR1 | พักค่าขนส่งที่วางแผนไว้ | รับของจาก PO ที่มีค่าขนส่ง |
| KDM | ผลต่างอัตราแลกเปลี่ยน | PO ต่างสกุลเงิน |

เอกสาร SAP จับคู่ BSX กับ UMB เมื่อตีราคาใหม่ และ BSX กับ KDM เมื่ออัตราแลกเปลี่ยนต่างกัน [@help-6ff1d353] ถ้ารับของหลัง invoice ระบบใช้ราคาใน invoice ตีค่าการรับแทนราคา PO [@help-be5eb653]

## ตามเหล็กหนึ่งล็อตจนเป็นตู้

```flow
caption: เส้นทางของเงิน จาก PO ถึงใบแจ้งหนี้ลูกค้า ในกล่องคือบัญชีเดบิตและเครดิต
nodes:
  - {id: gr, at: [0, 0], t: "1 รับเหล็ก 101", k: ext, fields: ["Dr 1130100", "Cr 2110900"]}
  - {id: iv, at: [1, 0], t: "2 Invoice MIRO", k: fi, fields: ["Dr 2110900, 1130100", "Cr 2110100"]}
  - {id: gi, at: [2, 0], t: "3 เบิกเหล็ก 261", k: pp, fields: ["Dr 5110100", "Cr 1130100"]}
  - {id: sf, at: [3, 0], t: "4 รับโครงตู้ 101", k: pp, fields: ["Dr 1130200", "Cr 5210100"]}
  - {id: gi2, at: [3, 1], t: "5 เบิกประกอบ 261", k: pp, fields: ["Dr 5110100", "Cr 1130200, 400, 500"]}
  - {id: fg, at: [2, 1], t: "6 รับตู้ 101", k: pp, fields: ["Dr 1130300", "Cr 5210100"]}
  - {id: dl, at: [1, 1], t: "7 ส่งของ 601", k: sd, fields: ["Dr 5200100", "Cr 1130300"]}
  - {id: bl, at: [0, 1], t: "8 Billing", k: sd, fields: ["Dr ลูกหนี้", "Cr รายได้"]}
edges:
  - [gr, iv, ""]
  - [iv, gi, ""]
  - [gi, sf, ""]
  - [sf, gi2, ""]
  - [gi2, fg, ""]
  - [fg, dl, ""]
  - [dl, bl, ""]
```

### Invoice มา 49 บาท ของยังอยู่ครบ

Vendor วางบิล 500 KG ราคา 49.00 รวม 24,500 สูงกว่า PO 500 บาท สต็อกยังอยู่ 1,500 KG ซึ่งมากกว่าจำนวนใน invoice ผลต่างทั้งหมดจึงเข้าสต็อก [@help-6070b653]

| บัญชี | Dr | Cr |
|---|---:|---:|
| 2110900 GR/IR | 24,000.00 | |
| 1130100 Raw materials | 500.00 | |
| 2110100 เจ้าหนี้ 100001 | | 24,500.00 |

สต็อก 1,500 KG มูลค่า 69,500 ราคาใหม่ 46.33 (ภาษีซื้อไม่ได้แสดงเพื่อให้เห็นเฉพาะมูลค่าของ)

ถ้า invoice ราคา 48.00 เท่า PO บัญชีสต็อกจะไม่ถูกแตะเลย ระบบ post เข้าสต็อกจาก invoice เฉพาะเมื่อมีผลต่างราคา [@help-2d70b653]

### Invoice มา 49 บาท แต่ของถูกใช้ไปแล้ว

ลองเปลี่ยนลำดับเหตุการณ์เป็นอีกสถานการณ์หนึ่ง สมมติ invoice ยังไม่มา แต่ฝ่ายผลิตเบิกเหล็ก 1,200 KG เข้าใบสั่งผลิต 1000788 ไปทำโครงตู้ 100 ตัวแล้ว เบิกที่ราคา 46.00 เป็นเงิน 55,200 เหลือ 300 KG มูลค่า 13,800

ผลต่าง 500 บาทมาจากเหล็ก 500 KG แต่ในคลังเหลือ 300 KG ระบบจึงแบ่งตามสัดส่วนที่ยังอยู่ [@help-6370b653]

- เข้าสต็อก 500 × 300 ÷ 500 = **300**
- เข้า PRD 500 − 300 = **200**

```sapgui
caption: ปุ่ม Simulate ใน MIRO แสดงบรรทัดบัญชีก่อน post กรณีของเหลือไม่พอรับผลต่าง
dialog:
  title: "Simulate Document in THB (Document currency)"
  body:
    - table:
        cols: [{h: Position, r: true, w: 8}, {h: A, w: 3}, {h: G/L, w: 9}, {h: Act/Mat/Ast/Vndr, w: 34}, {h: Amount, r: true, w: 13}, {h: PO, w: 11}]
        rows:
          - ["1", K, {v: "2110100", n: 1}, "100001 / Siam Steel Supply", "24,500.00-", ""]
          - ["2", W, "2110900", "RM-STEEL-001 / GR/IR clearing", "24,000.00", "4500001234"]
          - ["3", M, {v: "1130100", n: 2}, "RM-STEEL-001 / Raw materials", "300.00", "4500001234"]
          - ["4", S, {v: "5190100", n: 3}, "Price differences", "200.00", "4500001234"]
    - row: [{l: Balance, v: "0.00", w: 12, ro: true}]
  buttons: [{t: Post, ok: true}, {t: Back, cancel: true}]
notes:
  - "เจ้าหนี้มาจาก reconciliation account ใน vendor master ไม่ใช่จาก `OBYC`"
  - "ส่วนที่ยังมีของรองรับ ไหลเข้ามูลค่าสต็อก"
  - "ส่วนที่ของหมดไปแล้ว ไหลเข้าบัญชีผลต่างราคาทันที ไม่ย้อนไปหาใบสั่งผลิตที่ใช้เหล็กไป"
```

หลัง post เหลือ 300 KG มูลค่า 14,100 ราคา 47.00 เทียบสามกรณี

| สต็อกตอนลง invoice | เข้าสต็อก | เข้า PRD | ราคาหลังลง |
|---:|---:|---:|---:|
| 1,500 KG | 500 | 0 | 46.33 |
| 300 KG | 300 | 200 | 47.00 |
| 0 KG | 0 | 500 | ค้างที่ 46.00 |

ระบบดูแค่ยอดรวมของวัสดุในขณะนั้น ไม่ได้ดูว่าเป็นเหล็กจาก PO ใบไหน ถ้ามี invoice สามใบมาพร้อมกัน แต่ละใบมองว่ามีสต็อก 300 KG ให้ใช้เต็มจำนวน ผลต่างซ้อนกันสามชั้นบนของกองเดียว ราคาจึงสูงเกินจริงได้ SAP ยกเรื่องนี้เป็นข้อเสียของ V ไว้ตรง ๆ [@help-bef1d353]

::: warn Invoice ช้าทำให้ต้นทุนเพี้ยน
เหล็กที่เบิกไปแล้วถูกตีค่าที่ 46.00 และไม่ถูกคิดใหม่ ยิ่ง invoice ช้า ของยิ่งเหลือน้อย ผลต่างยิ่งไปกองที่ PRD แทนที่จะอยู่ในต้นทุนของเหล็ก การตามให้ invoice ลงก่อนของหมดเป็นงานของจัดซื้อกับบัญชีร่วมกัน
:::

### วัสดุราคามาตรฐาน: ผลต่างออกตั้งแต่ตอนรับ

เดือนนี้เครื่องเชื่อมเสีย โรงงานจึงซื้อโครงตู้ SF-FRAME-001 จากข้างนอก 10 PC ราคา 720 ขณะที่ราคามาตรฐานคือ 700 สต็อกรับได้แค่ราคามาตรฐาน ส่วนเกินออกบัญชีผลต่างทันที [@help-5d70b653]

| บัญชี | Dr | Cr |
|---|---:|---:|
| 1130200 Semifinished | 7,000.00 | |
| 5190100 Price differences | 200.00 | |
| 2110900 GR/IR | | 7,200.00 |

ถ้า invoice มา 730 อีก 100 บาทก็ลง PRD เหมือนกัน ราคามาตรฐานยัง 700.00 ตลอด ยอดใน 5190100 บอกว่าซื้อแพงกว่ามาตรฐานไปเท่าไร

### เบิกเข้าผลิต

กลับมาที่เส้นเวลาหลัก ใบสั่งผลิต 1000789 สั่งประกอบตู้ทั้งหมด 100 PC และทยอยรับเข้าคลัง ตารางนี้เป็นรอบแรก 10 PC โครง ล็อก และกล่องตัดด้วย 261 จะเบิกเองหรือ backflush ก็ได้ ระบบตีค่าแต่ละตัวด้วยราคาของมันเอง

| บัญชี | Dr | Cr |
|---|---:|---:|
| 5110100 วัสดุใช้ไป (production order 1000789) | 8,500.00 | |
| 1130200 SF-FRAME-001 10 × 700 | | 7,000.00 |
| 1130400 TG-LOCK-001 10 × 120 | | 1,200.00 |
| 1130500 PK-CARTON-001 10 × 30 | | 300.00 |

บัญชี 5110100 ต้องเป็น cost element ด้วย CO จึงเห็นยอดบนใบสั่งผลิต ถ้าไม่ใช่จะเจอ `KI 236` ส่วนค่าแรงและเครื่องจักร 1,500 บาท (setup 500 กับค่าแรง 10 ชั่วโมง × 100) เข้าใบสั่งผลิตจากการ confirm ด้วย activity type เป็นการย้ายต้นทุนจาก cost center มาที่ใบสั่งผลิต ใน ECC ใช้ secondary cost element ซึ่งมีอยู่เฉพาะใน CO [@help-fcc7d853] ใน S/4HANA บันทึกเป็นรายการใน universal journal ด้วย เพราะ secondary cost element เป็นบัญชี G/L ประเภทหนึ่งแล้ว [@help-523b8a55] เดบิตกับเครดิตเท่ากัน กำไรรวมจึงไม่เปลี่ยน

### รับตู้เข้าคลังสินค้าสำเร็จรูป

รับ FG-CABINET-001 รอบแรก 10 PC ที่ราคามาตรฐาน 1,000 ระบบใช้ BSX กับ GBB modifier AUF [@help-f1d0d753]

| บัญชี | Dr | Cr |
|---|---:|---:|
| 1130300 Finished goods | 10,000.00 | |
| 5210100 Cost of goods manufactured | | 10,000.00 |

หลังรอบแรก ใบสั่งผลิตมีเดบิต 8,500 + 1,500 และเครดิต 10,000 เหลือศูนย์เพราะใช้ของและเวลาเท่ามาตรฐาน ถ้าทำอีก 9 รอบแบบเดียวกันโดยตั้งเครื่องใหม่ทุกรอบ ครบ 100 PC จะเป็นเดบิต 85,000 + 15,000 และเครดิต 100,000 ยังเหลือศูนย์

ถ้าตั้งเครื่องครั้งเดียวแล้วเดินรวด 100 PC ค่าแรงและเครื่องจริงเหลือ 500 + 10,000 = 10,500 ใบสั่งผลิตจะเหลือเครดิต 4,500 ผลต่างนี้เกิดเพราะผลิตล็อตใหญ่กว่า Costing Lot Size 10 ที่ใช้คิดมาตรฐาน SAP จัดไว้ในกลุ่ม lot size variance [@help-c4324152]

ใบสั่งผลิตโครงตู้ 1000788 มักไม่ลงตัว เพราะเหล็กเป็น V ทำโครง 100 ตัวใช้เหล็ก 1,200 KG ราคาที่เบิกขึ้นกับว่า invoice ลงแล้วหรือยัง

| ใบสั่งผลิตโครงตู้ 100 PC | มาตรฐาน | เบิกก่อน invoice | เบิกหลัง invoice |
|---|---:|---:|---:|
| เหล็ก 1,200 KG | 54,000 (ที่ 45.00) | 55,200 (ที่ 46.00) | 55,600 (ที่ 46.33) |
| ค่าแรงและเครื่อง 160 ต่อตัว | 16,000 | 16,000 | 16,000 |
| รับเข้าที่ราคามาตรฐาน 700 | 70,000 | 70,000 | 70,000 |
| ผลต่างค้างในใบสั่งผลิต | 0 | **1,200** | **1,600** |

เส้นเวลาหลักของเล่มลง invoice วันที่ 17.12 ก่อนเริ่มทำโครงวันที่ 21.12 จึงเป็นช่องขวาสุด ช่องกลางคือสถานการณ์เดียวกับหัวข้อ invoice มาทีหลัง ซึ่งบทที่ 19 ใช้

ตอนปิดงวด settlement (`KO88` หรือ `CO88`) ล้างยอดค้างนี้ กรณีช่องกลางเดบิต 5190100 จำนวน 1,200 เครดิตบัญชี GBB อีก 1,200 ฝั่งเครดิตใช้ modifier AUA ถ้าตั้งไว้ ถ้าไม่ตั้งใช้ AUF ตัวเดิม [@help-fcc7d853]

### ส่งของให้ลูกค้า

เมื่อรับตู้ครบ 100 ใบ Delivery 80004567 ของใบขาย 12345 ตัดสต็อกทั้ง 100 ใบด้วย movement type 601

| บัญชี | Dr | Cr |
|---|---:|---:|
| 5200100 ต้นทุนขาย | 100,000.00 | |
| 1130300 Finished goods | | 100,000.00 |

Billing 90003456 เครดิตรายได้ 4100100 จำนวน 145,000 (100 × 1,450) เครดิตภาษีขาย 2140100 จำนวน 10,150 (VAT 7%) และเดบิตลูกหนี้ 1120100 รวม 155,150 บัญชีรายได้มาจาก `VKOA` ของ SD ไม่ได้ผ่าน `OBYC` กำไรขั้นต้น 45,000 ถูกต้องก็ต่อเมื่อราคามาตรฐาน 1,000 ถูกต้อง

## GR/IR: บัญชีที่ควรเป็นศูนย์แต่ไม่เคยเป็น

2110900 คือที่พักระหว่างรับของกับรับ invoice เดบิตค้างแปลว่า invoice มาแล้วของยังไม่มา เครดิตค้างแปลว่าของมาแล้ว invoice ยังไม่มา [@help-f47fd153]

| เครื่องมือ | ทำอะไร | ใช้เมื่อ |
|---|---|---|
| `F.13` | จับคู่รายการเดบิตกับเครดิตของ PO และ item เดียวกันแล้ว clear เมื่อยอดรวมเป็นศูนย์ | ทุกเดือน |
| `MR11` | ล้างยอดที่เหลือเพราะจำนวนรับกับจำนวน invoice ไม่เท่ากัน | เมื่อรู้แน่ว่าไม่มีของหรือ invoice มาอีก |
| `MR11SHOW` | ดูและยกเลิกเอกสารที่ `MR11` สร้าง | ล้างผิด |
| `F.19` | โอนยอดค้างไปแสดงเป็นของที่ยังไม่ได้รับ invoice หรือ invoice ที่ยังไม่ได้รับของ ในงบ | วันปิดงบ |

`F.13` ไม่แตะมูลค่า ส่วน `MR11` แตะ สมมติรับเหล็ก 500 KG แต่ vendor วางบิลแค่ 480 KG และตกลงกันว่าจบ เหลือเครดิต 20 × 48.00 = 960 ใน GR/IR เพราะเป็นวัสดุ V และยังมีสต็อกพอ `MR11` จะเดบิต 2110900 จำนวน 960 เครดิตสต็อก 960 ถ้าสต็อกไม่พอหรือเป็นวัสดุ S ฝั่งเครดิตไปลง PRD [@help-3a73b653]

::: case รัน MR11 เร็วไปหนึ่งสัปดาห์
บัญชีเห็น GR/IR ค้างตั้งแต่สองเดือนก่อน รัน `MR11` ล้างทิ้ง สัปดาห์ถัดมา invoice ของจริงมาถึง ลง `MIRO` แล้ว GR/IR กลับมาค้างอีกข้าง ต้นทุนเหล็กถูกลดไปแล้วและต้องแก้ด้วย `MR11SHOW` ก่อนล้างให้จัดซื้อยืนยันทีละ PO และตั้ง Delivery Completed กับ Final Invoice ใน PO ให้ตรงความจริง
:::

## กระทบยอดสต็อกกับบัญชี

```sapgui
caption: MB5L เทียบมูลค่าใน material master กับยอดบัญชีที่ผูกกับ BSX สมมติรันเย็นวันที่ 23.12.2026
tcode: MB5L
title: "List of Stock Values: Balances"
menu: [List, Edit, Goto, System, Help]
body:
  - table:
      cols: [{h: CoCd, w: 5}, {h: G/L Acct, w: 9}, {h: Short Text, w: 20}, {h: Materials, r: true, w: 14}, {h: Stock Account, r: true, w: 14}, {h: Variances, r: true, w: 12}, {h: Crcy, w: 5}]
      rows:
        - {c: ["1000", "1130100", Raw materials, {v: "13,900.00", n: 1}, {v: "14,350.00", n: 2}, {v: "450.00-", n: 3}, THB], sel: true}
        - ["1000", "1130200", Semifinished, "70,000.00", "70,000.00", "0.00", THB]
        - ["1000", "1130400", Trading goods, "38,400.00", "38,400.00", "0.00", THB]
        - ["1000", "1130500", Packaging, "3,000.00", "3,000.00", "0.00", THB]
status: {k: S, t: ""}
notes:
  - "ผลรวมของ `MBEW-SALK3` รวม special stock ที่มีมูลค่า ของวัสดุที่ valuation class ชี้มาบัญชีนี้ ในรูปคือเหล็กที่เหลือ 300 KG หลังเบิกทำโครง"
  - "ยอดของบัญชีใน FI ในรูปสมมติว่ามีคน post มือเพิ่มเข้าไป 450"
  - "ต้องเป็นศูนย์ ถ้าไม่ใช่ มีคนแตะข้างเดียว"
```

`MB5L` เป็นรายงานที่ SAP ให้รันเดือนละครั้งหรือปลายปี [@help-5863bd53] ผลต่างมักมาจากเรื่องเดิมสามเรื่อง

- มีคน post มือเข้าบัญชีสต็อกด้วย `FB50` เพราะบัญชีไม่ได้ตั้งให้รับเฉพาะรายการอัตโนมัติ
- แก้บัญชีใน `OBYC` หรือเปลี่ยน valuation class โดยไม่ได้โอนยอดเก่า
- บัญชีเดียวกันถูกผูกไว้ทั้ง BSX และ transaction key อื่น

หาต้นเหตุโดยเปิด `FAGLL03` หรือ `FBL3N` ของบัญชีนั้น แล้วกรองเอกสารที่ document type ไม่ใช่ของ MM

`MB5B` ตอบอีกคำถาม คือยอด ณ วันที่ในอดีตและความเคลื่อนไหวระหว่างสองวัน ใช้แบบ Valuated Stock เมื่อต้องการเห็นมูลค่า อย่าเอายอดจาก `MB5B` ของสิ้นเดือนไปเทียบกับ `MB5L` ที่รันวันนี้ เพราะคนละวัน

## เปลี่ยนราคาและปรับมูลค่า

`MR21` เปลี่ยนราคา ระบบคูณกับสต็อกแล้ว post ส่วนต่าง `MR22` ใส่จำนวนเงินที่อยากเพิ่มหรือลด ระบบหารกลับเป็นราคาให้

```sapgui
caption: MR21 ลดราคา SP-BEARING-001 สมมติว่ามีสต็อก 40 PC บนระบบที่ใช้หลายสกุลเงิน
tcode: MR21
title: Price Change - Overview Screen
menu: [Price Change, Edit, Goto, System, Help]
tabs: [Company code currency, Group currency]
body:
  - rows:
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}, {l: Posting Date, v: "25.12.2026", w: 11, ro: true}]
  - table:
      cols: [{h: Material, w: 15}, {h: New price, r: true, w: 11}, {h: Unit, r: true, w: 5}, {h: Old price, r: true, w: 11}, {h: Crcy, w: 5}, {h: Reval. Reason, w: 13}]
      rows:
        - {c: [SP-BEARING-001, {v: "780.00", n: 1}, "1", "850.00", THB, {v: "", n: 2}], sel: true}
status: {k: S, t: ""}
notes:
  - "มูลค่าที่เปลี่ยน 40 × (780 − 850) = 2,800.00- ระบบเดบิต UMB 2,800 เครดิต 1130600 จำนวน 2,800 อย่าลืมเปิดแท็บ Group currency แล้วใส่ราคาใหม่ด้วย"
  - "**Revaluation reason** ใช้แยกบัญชีคู่ตามเหตุผล เช่น ด้อยค่า กับแก้ราคาผิด ถ้าบริษัทตั้งไว้"
```

การเปลี่ยนราคา post เข้าบัญชีสต็อกเท่ากับปริมาณคูณส่วนต่างราคา คู่กับบัญชีรายได้หรือค่าใช้จ่าย [@help-385fb653] ราคาของแต่ละสกุลเงินใน material ledger เปลี่ยนแยกกัน [@help-82a2b953] เหตุผลการตีราคาและ modifier ของบัญชีคู่ตั้งได้ใน customizing [@help-53a193ed]

`MR22` เหมาะกับค่าใช้จ่ายที่มาทีหลัง เช่น ค่าขนส่งเหล็ก 3,000 บาทของล็อต 500 KG ที่ตอนนี้เหลือ 300 KG ใส่ reference quantity 500 ระบบแบ่งให้เหมือน invoice [@help-76a2b953]

| บัญชี | Dr | Cr |
|---|---:|---:|
| 1130100 Raw materials (3,000 × 300 ÷ 500) | 1,800.00 | |
| 5190100 Price differences | 1,200.00 | |
| บัญชีคู่จาก UMB | | 3,000.00 |

มูลค่าจาก 14,100 เป็น 15,900 ราคา 53.00 ถ้าไม่ใส่ reference quantity ทั้ง 3,000 จะลงของ 300 KG และราคาจะเป็น 57.00 สำหรับวัสดุ S ยอดทั้งก้อนลง PRD มูลค่าสต็อกไม่เปลี่ยน

## ราคามาตรฐานมาจากไหน: CK11N ถึง CK24

ตู้หนึ่งใบราคา 1,000.00 ไม่ได้เกิดจากการพิมพ์ แต่เกิดจากการไล่ BOM กับ routing

```flow
caption: ต้นทุนมาตรฐานเดินจากข้อมูลผลิตไปถึงบัญชีสต็อก
nodes:
  - {id: bom, at: [0, 0], t: BOM และ routing, s: ใช้อะไร เท่าไร กี่ชั่วโมง, k: pp}
  - {id: pr, at: [0, 1], t: ราคาวัตถุดิบ, s: "Planned price, S หรือ V", k: sap}
  - {id: act, at: [0, 2], t: อัตรา activity, s: KP26 ต่อ cost center, k: fi}
  - {id: ck, at: [1, 1], t: CK11N / CK40N, s: Valuation variant เลือกราคา, k: sap}
  - {id: kk, at: [2, 1], t: KEKO + KEPH, s: cost estimate, k: table, fields: ["FEH_STA = KA", "cost component"]}
  - {id: mk, at: [3, 0], t: CK24 Mark, s: ราคาอนาคตใน MBEW, k: sap}
  - {id: rl, at: [3, 1], t: CK24 Release, s: STPRS ใหม่, k: sap}
  - {id: fi, at: [3, 2], t: ตีราคาสต็อก, s: BSX กับ UMB, k: fi}
edges:
  - [bom, ck, "", {o: r, i: t}]
  - [pr, ck, ""]
  - [act, ck, "", {o: r, i: b}]
  - [ck, kk, save]
  - [kk, mk, "", {o: t, i: l}]
  - [mk, rl, ""]
  - [rl, fi, มีสต็อก]
```

```sapgui
caption: ผลของ CK11N ที่ costing lot size 10 PC รวม 10,000.00 เท่ากับใบละ 1,000.00
tcode: CK11N
title: Create Material Cost Estimate with Quantity Structure
menu: [Costing, Edit, Goto, Costs, Extras, Settings, System, Help]
apptb: ["Costing Structure On/Off", "Detail List On/Off"]
tabs: [Costing Data, Dates, Qty Struct., Valuation, History, Costs]
active: 5
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true, d: Steel cabinet 2 doors}]
      - [{l: Costing Variant, v: PPC1, w: 6, ro: true, n: 1}, {l: Costing Lot Size, v: "10", w: 8, ro: true, d: PC, n: 2}]
  - table:
      cols: [{h: Itm, r: true, w: 4}, {h: I, w: 3}, {h: Resource, w: 26}, {h: Cost Elem., w: 10}, {h: Quantity, r: true, w: 9}, {h: Un, w: 4}, {h: Total Value, r: true, w: 12}]
      rows:
        - ["1", {v: M, n: 3}, "1000 SF-FRAME-001", "5110100", "10", PC, "7,000.00"]
        - ["2", M, "1000 TG-LOCK-001", "5110100", "10", PC, "1,200.00"]
        - ["3", M, "1000 PK-CARTON-001", "5110100", "10", PC, "300.00"]
        - ["4", {v: E, n: 4}, "ASSEMBLY SETUP", "9430100", "1", HR, "500.00"]
        - ["5", E, "ASSEMBLY LABOR", "9430100", "10", HR, "1,000.00"]
        - {c: ["", "", "Cost of goods manufactured", "", "", "", {v: "10,000.00", n: 5}], sel: true}
status: {k: S, t: ""}
notes:
  - "**Costing Variant** กำหนดวันที่ วิธีเลือก BOM กับ routing และราคา ตั้งที่ `OKKN`"
  - "ดึงจาก Costing 1 (`MARC-LOSGR`)"
  - "**M** คือวัสดุ ราคาโครงตู้ 700.00 มาจาก cost estimate ของตัวมันเองที่คำนวณพร้อมกัน"
  - "**E** คือ internal activity คูณอัตราจาก `KP26` ค่า setup คิดครั้งเดียวต่อล็อต"
  - "หารด้วย 10 ได้ 1,000.00 ต่อ PC ตัวเลขนี้คือสิ่งที่จะถูก mark"
```

ระดับล่างคิดแบบเดียวกัน โครงตู้ 1 ตัว = เหล็ก 12 KG × 45.00 = 540 บวกค่าแรงและเครื่อง 160 = 700 ถ้าราคาเหล็กที่ใช้คำนวณเปลี่ยน 1 บาท ตู้เปลี่ยน 12 บาท

ลำดับทำงานของรอบราคาปี

1. ใส่ Planned price ของวัตถุดิบใน Costing 2 และอัตรา activity ใน `KP26`
2. `CK11N` ทดลองทีละตัว แล้ว `CK40N` คำนวณทั้ง plant จากล่างขึ้นบน
3. ตรวจตัวที่สถานะ KF และตัวที่ราคากระโดดเทียบกับของเดิม
4. `CK24` เปิดสิทธิ์ mark ของ company code และงวด แล้ว mark ราคาไปอยู่ช่องอนาคต ยังไม่แตะมูลค่าสต็อก [@help-9196d753]
5. ต้นงวดที่เริ่มใช้ หลังเลื่อนงวด MM แล้ว `CK24` Release ราคาใหม่กลายเป็นราคาปัจจุบัน และสต็อกถูกตีค่าใหม่ [@help-d4efd453]

ถ้าต้นปี 2027 release ตู้ที่ 1,030 ขณะมีตู้ในคลัง 60 ใบ ระบบเดบิต 1130300 จำนวน 1,800 คู่กับ UMB ใครเห็นกำไรโดดในเดือนมกราคมให้ถามก่อนว่ามาจากการ release หรือไม่ การคำนวณล้มเหลวมักบอกเหตุผลตรง ๆ เช่น `CK 465` No price could be determined for material/batch &1 plant &2 แปลว่าวัสดุลูกไม่มีราคาตามที่ valuation variant มองหา และ `CK 229` No routing could be determined for material &

## Material ledger และ actual costing แบบย่อ

Material ledger เก็บปริมาณ ราคา และผลต่างของแต่ละวัสดุเป็นรายงวดหลายสกุลเงิน ถ้าเปิด **actual costing** เพิ่ม ระบบจะเอาผลต่างที่สะสมใน PRD มาแจกคืนให้วัสดุตอนสิ้นงวด ได้ราคาจริงเฉลี่ยของงวด (periodic unit price)

| | ไม่ใช้ actual costing | ใช้ actual costing |
|---|---|---|
| Price Determ. ใน Accounting 1 | 2 | 3 และ price control ต้องเป็น S |
| ผลต่างราคา | จบที่บัญชี PRD | เก็บรายวัสดุ แล้วแจกไปที่ของที่ใช้ไปกับของที่เหลือ |
| งานสิ้นงวด | ไม่มีเพิ่ม | รัน `CKMLCP` ทุกงวด |
| ดูรายวัสดุ | `CKM3N` เห็นประวัติราคา | `CKM3N` เห็นที่มาของผลต่างครบ |

เงื่อนไขของฝั่งขวามาจากเอกสาร SAP [@help-c8f1d353] รอบ `CKMLCP` เดินตามลำดับ selection, หาลำดับระดับ, settlement, แล้ว post closing ขั้นสุดท้ายสร้างเอกสารสองใบ ใบหนึ่งในงวดที่ปิด อีกใบกลับรายการส่วนของสต็อกคงเหลือในงวดถัดไป [@help-59a67782] ถ้าเลือกให้ตีค่าสต็อกใหม่ด้วย ช่อง price control ของงวดก่อนจะเปลี่ยนเป็น V หลังปิด ไม่ได้มีใครแก้วัสดุ

## ปิดงวด: MMPV กับ OB52 ต้องไปด้วยกัน

สองฝั่งคุมงวดคนละตารางและไม่รู้จักกัน

| | งวด MM | งวด FI |
|---|---|---|
| เลื่อนด้วย | `MMPV` | `OB52` |
| ตาราง | `MARV` | `T001B` |
| เปิดได้ | งวดปัจจุบัน และงวดก่อนถ้าอนุญาต | ช่วงงวดแยกตามประเภทบัญชี |
| ปิดแล้วเปิดคืน | ถอยกลับไม่ได้ในทางปกติ | เปิดปิดได้ตลอด |
| ข้อความเมื่อไม่เปิด | `M7 053` | `F5 201` |

`MMPV` รันเดือนละครั้งเมื่อเข้างวดใหม่ [@help-18d9464a] วันที่ 1 มกราคม 2027 ถ้า MM เลื่อนแล้วแต่ `OB52` ยังเปิดแค่ 12/2026 การรับของทุกใบจะล้มที่ FI กลับกัน ถ้า `OB52` เปิดแล้วแต่ลืม `MMPV` จะล้มที่ MM ก่อนถึง FI เลย วิธีที่ไม่สะดุดคือ FI เปิดงวดใหม่ไว้ล่วงหน้าในวันสุดท้ายของเดือน แล้ว `MMPV` รันหลังเที่ยงคืน

เมื่อยัง post ย้อนงวดก่อนได้ ใบรับของที่ลงวันที่ธันวาคมจะเปลี่ยนทั้งยอดงวดก่อนและงวดปัจจุบัน [@help-475fb653] วัสดุ S ที่ราคาเปลี่ยนตอนต้นงวดจะได้เอกสารเพิ่มอีกใบเพื่อปรับมูลค่าให้ตรงราคาใหม่ [@help-505fb653] ปิดงวดก่อนด้วย `MMRV` ทันทีที่บัญชีบอกว่าจบ งานปิดงวดทั้งรายการอยู่ในบทที่ 15

## Profit center และ CO-PA

ใบรับของไม่มีช่องให้ใส่ profit center แต่บรรทัด BSX มี เพราะระบบหยิบ `MARC-PRCTR` ของวัสดุใน plant นั้นมาให้ สองวัสดุใน valuation class เดียวกันจึงอยู่บัญชีเดียวกันแต่คนละ profit center ได้ และงบแยก profit center จะผิดเงียบ ๆ ถ้าช่องนี้ว่าง

| รายการ | Profit center มาจาก |
|---|---|
| บรรทัดสต็อก (BSX) | วัสดุใน plant |
| เบิกให้ cost center หรือ production order | cost center หรือใบสั่งผลิต |
| ส่งของและ billing | sales order item ซึ่งตั้งต้นจากวัสดุ |

สำหรับรายการต้นทุนและรายได้ ระบบยึด profit center ของ CO object จริงที่ถือรายการนั้น [@help-094ad953] เบิกข้าม profit center แล้วระบบเตือน `KI 156` เป็นเรื่องที่ต้องถาม CO ว่ายอมรับหรือไม่ ไม่ใช่แก้ master ให้ข้อความหาย

ฝั่งกำไรตามลูกค้าและสินค้า ต้นทุนขายจาก delivery กับรายได้จาก billing ไปพบกันใน CO-PA ถ้าบริษัทใช้ costing-based ต้นทุนเข้าไปตอน billing [@help-be96d753] จึงมีช่วงที่ FI มีต้นทุนขายแล้วแต่ CO-PA ยังไม่มี Material Group และ Product Hierarchy ในวัสดุคือสิ่งที่ทำให้รายงานแยกกลุ่มสินค้าได้

::: s4 ใน S/4HANA บรรทัดเดียวอยู่ที่เดียว
- FI, CO, asset, material ledger และ margin analysis อยู่ใน universal journal ตาราง `ACDOCA` ชุดเดียวกัน จึงไม่ต้องกระทบยอด FI กับ CO อีก ส่วน costing-based CO-PA ไม่ได้รวมอยู่ในนั้น แต่ยังรันคู่กันได้ [@help-523b8a55]
- Cost element คือ G/L account ประเภทหนึ่ง สร้างที่ `FS00` ไม่ใช้ `KA01` แล้ว อาการ `KI 236` จึงแก้ที่ account type ของบัญชี
- เอกสารวัสดุอยู่ใน `MATDOC` เส้นทางจากของไปบัญชียังใช้ `OBYC` ตารางเดิม และ T-account ทุกใบในบทนี้เหมือนกัน
- รายงานที่เขียนเองให้อ่านยอดจาก `ACDOCA` หรือ CDS view แทนการรวม `BSEG`
:::

## เมื่อ post ไม่ผ่าน

ข้อความจาก message class M7, M8, F5 และ KI [@ds-m7; @ds-m8; @ds-f5; @ds-ki]

| ข้อความ | สาเหตุที่เจอจริง | แก้ที่ไหน ใครแก้ |
|---|---|---|
| `M8 147` Account determination for entry & not possible | ไม่มีแถวใน `T030` สำหรับคีย์ชุดนั้น ข้อความบอกคีย์ เช่น BSX, grouping code, valuation class | ถ้า valuation class ผิดแก้ `MM02` ถ้าถูกแล้วเพิ่มใน `OBYC` โดย FI |
| `M7 090` Accounting data not yet maintained for material & & | ไม่มี Accounting view ใน plant ที่รับ | `MM01` extend โดยบัญชีต้นทุน |
| `M7 232` Maintain the valuation class in the material master first | มีแถว `MBEW` แต่ valuation class ว่าง | `MM02` |
| `M7 053` Posting only possible in periods &1 and &2 in company code &3 | วันที่ post อยู่นอกงวดที่ MM เปิด | แก้ Posting Date หรือรัน `MMPV` |
| `F5 201` Posting period & & is not open | `OB52` ยังไม่เปิดงวดนั้น | FI |
| `F5 286` Period &/& is not open for account type & and G/L & | เปิดงวดแล้วแต่ไม่ครบประเภทบัญชี ตัวที่ลืมบ่อยคือ M | FI ที่ `OB52` |
| `M7 055` G/L account & does not exist in company code & | บัญชีมีในผังแต่ยังไม่สร้างใน company code | FI ที่ `FS00` |
| `M7 161` G/L account & blocked for posting in company code & | บัญชีถูกบล็อก | FI ที่ `FS00` |
| `F5 351` Account & & is blocked for posting | บัญชีหรือเจ้าหนี้ถูกบล็อก | FI |
| `KI 235` Account & requires an assignment to a CO object | บัญชีผลต่างหรือค่าใช้จ่ายเป็น cost element แต่ไม่มี cost center | ตั้งค่าเริ่มต้นที่ `OKB9` โดย CO |
| `KI 161` Cost center &/& does not exist on &. | Cost center หมดอายุหรือยังไม่เริ่ม ณ วันที่ post | แก้ cost center หรือวันที่ |
| `M7 303` Moving average price & becomes unrealistic: & | ปริมาณหรือราคาใน PO ผิดหน่วย | หยุด อย่ากดผ่าน แก้ PO ก่อน |
| `M7 309` Stock value is negative: & -> see long text | กลับรายการด้วยมูลค่าที่สูงกว่าสต็อกที่เหลือ | บัญชีต้นทุนดูลำดับเอกสาร |
| `M7 687` Block for the period closing is active | กำลังรันปิดงวดอยู่ | รอโปรแกรมจบ |
| `M8 346` Material debit/credit not allowed due to negative stock | `MR22` กับวัสดุที่ยอดติดลบ | แก้ยอดติดลบก่อน |

::: tip อ่าน M8 147 ให้ครบก่อนโทรหา FI
เปิด long text แล้วจดสี่ค่า คือ transaction key, valuation grouping code, account modifier และ valuation class ถ้า key เป็น BSX เกือบทุกครั้งคือวัสดุใหม่ที่ใส่ valuation class ที่ยังไม่ผูกบัญชี ถ้าเป็น GBB ให้ดู modifier ว่าตรงกับ movement type ที่ใช้หรือไม่ ลองซ้ำใน `OMWB` ด้วยวัสดุและ movement เดียวกันก่อน จะเห็นช่องที่ว่างทันที
:::

::: check ก่อนส่งงวดให้บัญชี
- `MB5L` ทุก company code ผลต่างเป็นศูนย์
- GR/IR: รัน `F.13` แล้ว ยอดที่เหลืออธิบายได้ทุก PO
- ไม่มีวัสดุที่สต็อกเป็นศูนย์แต่มูลค่าไม่เป็นศูนย์ใน `MBEW`
- ราคา V ที่ขยับเกินเกณฑ์ของบริษัทในเดือนนั้นมีคนตรวจแล้ว
- ใบสั่งผลิตที่ปิดแล้ว settle ครบ
- งวดใหม่เปิดทั้งใน `OB52` และ `MMPV`
:::
