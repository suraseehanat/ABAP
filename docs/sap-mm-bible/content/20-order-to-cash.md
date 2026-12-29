# SD: จากใบขายถึงใบแจ้งหนี้

ลูกค้า 200001 Bangkok Office Mart สั่ง FG-CABINET-001 จำนวน 10 PC บทนี้เดินตามใบขายใบเดียวตั้งแต่ตั้งราคาจนรับเงิน แล้วชี้ว่าแต่ละขั้นหยิบฟิลด์ไหนจาก material master ไปใช้ คนที่ดูแล master data จะได้เห็นว่า ถ้ากรอก Sales view (บทที่ 9) ผิด งานขายจะไปติดที่ขั้นไหน

เลขบัญชี ราคา และเลขเอกสารในบทนี้เป็นตัวอย่างทั้งหมด ใบขาย 12358 เป็นการขายจากสต็อกที่มีอยู่ คนละใบกับใบขาย 12345 จำนวน 100 PC ที่ใช้เล่าเรื่องในบทอื่น เลข delivery และ invoice จึงเป็นคนละชุด บัญชีที่เพิ่มจากบทอื่นคือลูกหนี้ 1120100, รายได้ 4100100 และภาษีขาย 2140100

## เส้นทางทั้งสาย

```flow
caption: หนึ่งออเดอร์ลงบัญชีสามจุด คือตอนส่งของ ตอนออก invoice และตอนรับเงิน
nodes:
  - {id: price, at: [0, 0], t: "VK11 ราคาขาย", s: "PR00 1,450.00 / PC", k: sd}
  - {id: so, at: [1, 0], t: "VA01 Sales order", s: "12358 จำนวน 10 PC", k: sd}
  - {id: dn, at: [2, 0], t: "VL01N Delivery", s: "80004583 หยิบของ", k: sd}
  - {id: gi, at: [3, 0], t: "Post Goods Issue", s: "601 ต้นทุน 10,000", k: fi}
  - {id: inv, at: [3, 1], t: "VF01 Invoice", s: "90003471 รวม 15,515", k: sd}
  - {id: ar, at: [2, 1], t: "Accounting document", s: "Dr ลูกหนี้ 15,515", k: fi}
  - {id: pay, at: [1, 1], t: "F-28 รับชำระ", s: "ล้างลูกหนี้", k: fi}
edges:
  - [price, so, ราคา]
  - [so, dn, ถึงกำหนด]
  - [dn, gi, หยิบครบ]
  - [gi, inv, ของออกแล้ว]
  - [inv, ar, ส่งเข้า FI]
  - [ar, pay, ครบกำหนด]
```

| ขั้น | T-code | ใช้อะไรจาก material master | ผลที่เกิด |
|---|---|---|---|
| ตั้งราคา | `VK11` | `MVKE-KONDM`, `MVKE-PMATN`, หน่วยขาย | ได้แถวราคา (condition record) ยังไม่ลงบัญชี |
| สั่งขาย | `VA01` | Sales view ทั้งชุด, `MARC-DISMM`, `MARC-MTVFP`, `MARC-STRGR` | ส่งความต้องการ 10 PC ให้ MRP ยังไม่ลงบัญชี |
| ส่งของ | `VL01N` / `VL02N` | น้ำหนัก, loading group `MARC-LADGR`, storage condition `MARA-RAUBE`, batch, serial | ได้ใบส่งของ (delivery) สต็อกยังไม่ลด |
| ตัดสต็อก | `VL02N` ปุ่ม Post Goods Issue | `MBEW-BKLAS`, ราคาต้นทุน | สต็อกลด 10 PC และลงบัญชีต้นทุนขาย |
| วางบิล | `VF01` | `MVKE-KTGRM`, tax classification ที่คัดลอกมาตั้งแต่ตอนสั่งขาย | ตั้งลูกหนี้ รับรู้รายได้และภาษีขาย |
| รับเงิน | `F-28` | ไม่ใช้ | ล้างยอดลูกหนี้ |

## ตั้งราคาที่ VK11

ใบขายจะขึ้นราคาเองได้เมื่อมีคนบันทึกราคาไว้ก่อน แถวราคาที่บันทึกไว้เรียกว่า condition record และแยกตาม condition type คือชนิดของรายการ เช่น ราคา ส่วนลด ภาษี [@help-d18dc953] ราคาขายต่อหน่วยในระบบมาตรฐานเดิมคือ `PR00` ส่วนเอกสาร S/4HANA รุ่นใหม่ใช้ PPR0 [@help-bbf7b6ce] ถ้าไม่แน่ใจว่าบริษัทคุณใช้ตัวไหน ให้เปิดใบขายใบเก่าแล้วดูที่แท็บ Conditions

เปิด `VK11` ใส่ condition type แล้วกด Enter ระบบจะถามว่าผูกราคากับอะไร (key combination) เลือกแบบ Material with release status แล้วกรอกตามรูป กด Save แล้วแถบล่างขึ้น "Condition records saved" ข้อมูลลงตาราง `A304` ซึ่งมี key เป็น Sales Org, Distribution Channel และวัสดุ [@ds-a304]

```sapgui
caption: บันทึกราคาขาย 1,450.00 บาทต่อ PC ให้ช่องทาง 10
tcode: VK11
title: "Create Price Condition (PR00) : Fast Entry"
menu: [Condition, Edit, Goto, Extras, Environment, System, Help]
apptb: [Key combination]
body:
  - rows:
      - [{l: Sales Organization, v: "1000", w: 6, f4: true, d: Thai Cabinet Sales}]
      - [{l: Distribution Channel, v: "10", w: 4, f4: true, d: Wholesale, n: 1}]
  - group: Material with release status
    body:
      - table:
          cols: [{h: Material, w: 17}, {h: Description, w: 20}, {h: Amount, w: 10, r: true}, {h: Unit, w: 6}, {h: per, w: 5, r: true}, {h: UoM, w: 5}, {h: Valid From, w: 11}, {h: Valid to, w: 11}]
          rows:
            - [FG-CABINET-001, Steel cabinet 2 doors, {v: "1,450.00", n: 2}, THB, "1", PC, "01.01.2026", {v: "31.12.9999", n: 3}]
status: {k: S, t: Condition records saved}
notes:
  - "ราคาผูกกับช่องทางขาย ถ้าขายในช่องทาง 20 ด้วย ต้องบันทึกอีกแถว เว้นแต่ตั้งช่องทางอ้างอิงของราคาไว้"
  - "เก็บที่ `KONP-KBETR` ราคานี้ยังไม่รวม VAT"
  - "เมื่อปรับราคา ให้สร้างแถวใหม่ที่เริ่มวันใหม่ ระบบจะปิดช่วงเก่าให้เอง อย่าพิมพ์ทับราคาเดิม"
```

ถ้าช่วงวันที่ใหม่ทับช่วงเดิมทั้งช่วง ระบบจะถามก่อนลบหรือปรับของเดิม ส่วนภาษีขายมี condition record แยกต่างหาก (`MWST` ในระบบมาตรฐาน) ระบบเลือกอัตราภาษีจาก tax classification ของลูกค้าคู่กับของวัสดุ วิธีตรวจอยู่ในบทที่ 9

## VA01: ใบขาย

เปิด `VA01` หน้าแรกใส่ Order Type `OR`, Sales Org 1000, Distribution Channel 10, Division 00 แล้วกด Enter ระบบเปิดจอ Overview ให้กรอกห้าอย่าง คือลูกค้า เลข PO ของลูกค้า วันที่ขอรับ วัสดุ และจำนวน กด Enter อีกครั้ง ช่องที่เหลือระบบเติมให้จาก master data

```sapgui
caption: ใบขาย 10 PC หลังกด Enter ราคา item category และ plant ในบรรทัดเป็นค่าที่ระบบเติมให้
tcode: VA01
title: "Create Standard Order: Overview"
menu: [Sales document, Edit, Goto, Extras, Environment, System, Help]
apptb: [Orders]
tabs: [Sales, Item overview, Item detail, Ordering party, Procurement, Shipping]
active: 0
body:
  - rows:
      - [{l: Standard Order, v: "", w: 11, ro: true}, {l: Net value, v: "14,500.00", w: 13, ro: true, d: THB}]
      - [{l: Sold-To Party, v: "200001", w: 11, f4: true, d: Bangkok Office Mart, n: 1}]
      - [{l: Ship-To Party, v: "200001", w: 11, f4: true, d: Bangkok Office Mart}]
      - [{l: PO Number, v: PO-2026-0118, w: 16}, {l: PO date, v: "14.12.2026", w: 11}]
      - [{l: Req. deliv.date, v: "21.12.2026", w: 11, f4: true, n: 2}, {l: Deliver.Plant, v: "", w: 5, f4: true}]
      - [{cb: false, l: Complete dlv.}, {l: Total Weight, v: "145", w: 10, ro: true, d: KG}]
      - [{l: Delivery block, v: "", w: 4, f4: true}, {l: Billing block, v: "", w: 4, f4: true}]
  - group: All items
    body:
      - table:
          cols: [{h: Item, w: 5}, {h: Material, w: 16}, {h: Order Quantity, w: 9, r: true}, {h: Un, w: 4}, {h: Description, w: 20}, {h: ItCa, w: 6}, {h: Plnt, w: 6}, {h: Amount, w: 10, r: true}, {h: Net value, w: 11, r: true}]
          rows:
            - ["10", {v: FG-CABINET-001, n: 3}, "10", PC, Steel cabinet 2 doors, {v: TAN, n: 4}, {v: "1000", n: 5}, "1,450.00", "14,500.00"]
status: {k: S, t: ""}
notes:
  - "ลูกค้าผู้สั่งซื้อ ระบบดึงที่ส่งของ (ship-to), ผู้จ่ายเงิน (payer), เงื่อนไขชำระเงิน และกลุ่มภาษีของลูกค้ามาให้"
  - "วันที่ลูกค้าขอรับ ระบบใช้วันนี้เป็นจุดตั้งต้นคำนวณวันส่ง"
  - "รหัสวัสดุ `VBAP-MATNR` ถ้ายังไม่มี Sales view ของช่องทางนี้ ระบบจะหยุดตรงนี้ด้วยข้อความ `V1 382`"
  - "Item category `VBAP-PSTYV` ระบบหาให้ เปลี่ยนเองได้เฉพาะตัวที่ customizing อนุญาต"
  - "Plant `VBAP-WERKS` มาจาก info record, ลูกค้า หรือวัสดุ ตามลำดับในบทที่ 9"
```

พอใส่วัสดุแล้วกด Enter ระบบตรวจและหาค่าต่อกันหกขั้นในครั้งเดียว ถ้ามีข้อความขึ้น ให้เทียบกับลำดับนี้ว่าติดที่ขั้นไหน

1. อ่าน `MVKE` ของ sales area ที่ใช้จริง แล้วตรวจสถานะขายและ Min. order qty
2. หา item category
3. หา plant, shipping point และ route
4. หา schedule line category แล้วตรวจ availability check
5. คิดราคา ส่วนลด ภาษี และต้นทุน
6. ตรวจว่าข้อมูลครบหรือไม่ แล้วจดช่องที่ขาดไว้ใน incompletion log

ระบบคัดลอกค่าจาก material master ลงใบขาย (`VBAP`) ตั้งแต่ตอนนี้ ถ้าแก้ master ทีหลัง ใบขายเดิมจะไม่เปลี่ยนตาม

### ค่าที่ระบบหาให้เอง

ระบบเอาค่าจาก material master ไปจับคู่กับค่าจากใบขายหรือจากลูกค้า แล้วเปิดตารางใน customizing เพื่อหาคำตอบ ในแผนภาพนี้หนึ่งแถวคือหนึ่งคำตอบ และรหัสบนเส้นคือ T-code ที่ใช้เปิดดูตารางนั้น ค่าทางซ้ายเป็นของ FG-CABINET-001

```flow
caption: ฟิลด์ของวัสดุ จับคู่กับค่าจากใบขายหรือลูกค้า แล้วได้ค่าที่ควบคุมเอกสาร (รหัสผลลัพธ์เป็นตัวอย่าง)
nodes:
  - {id: a1, at: [0, 0], t: "MTPOS = NORM", s: "Sales: sales org. 2", k: sap}
  - {id: a2, at: [1, 0], t: "T184", s: "+ Order Type OR", k: table}
  - {id: a3, at: [2, 0], t: "Item category TAN", s: "คิดราคา ส่งของ วางบิล", k: sd}
  - {id: b1, at: [0, 1], t: "DISMM = PD", s: "MRP 1", k: sap}
  - {id: b2, at: [1, 1], t: "TVEPZ", s: "+ Item category TAN", k: table}
  - {id: b3, at: [2, 1], t: "Schedule line CP", s: "ส่งเข้า MRP ตัดด้วย 601", k: sd}
  - {id: c1, at: [0, 2], t: "LADGR = 0002", s: "Sales: General/Plant", k: sap}
  - {id: c2, at: [1, 2], t: "TVSTZ", s: "+ Shipping cond. + Plant", k: table}
  - {id: c3, at: [2, 2], t: "Shipping point 1000", s: "แผนกจัดส่งระยอง", k: sd}
  - {id: d1, at: [0, 3], t: "TRAGR = 0001", s: "Sales: General/Plant", k: sap}
  - {id: d2, at: [1, 3], t: "TROLZ", s: "+ โซนต้นทาง ปลายทาง", k: table}
  - {id: d3, at: [2, 3], t: "Route R00010", s: "ระยอง ไป กรุงเทพ", k: sd}
  - {id: e1, at: [0, 4], t: "KTGRM = 03", s: "Sales: sales org. 2", k: sap}
  - {id: e2, at: [1, 4], t: "C001 ถึง C005", s: "+ กลุ่มลูกค้า + ERL", k: table}
  - {id: e3, at: [2, 4], t: "บัญชี 4100100", s: "รายได้สินค้าผลิต", k: fi}
edges:
  - [a1, a2]
  - [a2, a3, VOV4]
  - [b1, b2]
  - [b2, b3, VOV5]
  - [c1, c2]
  - [c2, c3, OVL2]
  - [d1, d2]
  - [d2, d3, 0VRF]
  - [e1, e2]
  - [e2, e3, VKOA]
  - [a3, b2, TAN, {dash: true, o: b, i: t}]
```

**Item category** บอกว่าบรรทัดนี้คิดราคาไหม ส่งของไหม และวางบิลจากอะไร ระบบหาจากค่าสี่ตัว คือ sales document type, item category group, item usage และ item category ของบรรทัดแม่ [@help-dc89c953] เก็บที่ตาราง `T184` [@ds-t184] บรรทัดขายปกติไม่มี usage และไม่มีบรรทัดแม่ จึงใช้แค่ OR กับ NORM และได้ TAN ถ้าเป็นของแถม (free goods) ที่อยู่ใต้บรรทัด TAN จะได้ TANN และราคาเป็นศูนย์ [@help-c864b653] ถ้าค่าชุดนี้ไม่มีในตาราง จะเจอ `V1 320` ซึ่งแสดงค่าทั้งสี่ไว้ในวงเล็บ ให้นำค่าเหล่านั้นไปเทียบใน `VOV4` [@ds-v1]

**Schedule line category** คือรหัสของบรรทัดกำหนดส่ง บอกว่าจะส่งความต้องการเข้า MRP และตรวจสต็อกหรือไม่ ระบบหาจาก item category กับ MRP Type ของวัสดุ [@help-cb64b653] เก็บที่ `TVEPZ` [@ds-tvepz] เปิดดูได้ที่ `VOV5` คู่ TAN กับ PD ได้ CP ซึ่งส่งความต้องการเข้า MRP และตรวจสต็อก ส่วน CN ไม่ทำทั้งสองอย่าง [@help-cb64b653] รหัสนี้กำหนด movement type `601` ที่จะใช้ตอนตัดสต็อกด้วย (`TVEP-BWART`)

ถ้าฝ่ายวางแผนเปลี่ยน MRP Type จาก PD เป็น ND ใบขายใหม่จะได้รหัสตามคู่ TAN กับ ND ใน `VOV5` แทน และถ้ารหัสนั้นไม่ส่งความต้องการ MRP จะไม่เห็นใบขายใหม่อีก

::: note T184L ไม่ใช่ตารางของ schedule line
`T184L` มีชื่อคล้าย `T184` จนจำสลับกันบ่อย แต่ใช้หา item category ของ **delivery** จาก delivery type, item category group, usage และบรรทัดแม่ [@help-df89c953; @ds-t184l] ตั้งที่ `0184` ส่วนใหญ่ใช้กับบรรทัดบรรจุภัณฑ์ที่เพิ่มเข้ามาตอนทำ delivery
:::

**Shipping point** คือจุดที่รถมารับของ ระบบหาจาก shipping condition ของลูกค้า, loading group ของวัสดุ และ plant [@help-8fd7e5ec] ส่วน **route** คือเส้นทางส่ง หาจากประเทศและโซนของ shipping point, shipping condition, transportation group และโซนปลายทางของ ship-to [@help-601bbf53] ตอนทำ delivery ระบบหา route ใหม่โดยเพิ่มกลุ่มน้ำหนักได้ [@help-601bbf53]

### Availability check: ยืนยันวันไหนได้

ถ้าของพอ ระบบยืนยันวันส่งให้เลยโดยไม่ขึ้นจออะไร ใบขาย 12358 เป็นแบบนี้ จอ Availability check จะขึ้นเมื่อยืนยันครบตามวันที่ขอไม่ได้ ระบบนับสต็อกและรายการรับจ่ายตามขอบเขตที่ตั้งไว้สำหรับ checking group ของวัสดุ (`MARC-MTVFP`) กับ checking rule ของใบขาย [@help-3c7bbb53] ถ้า requirements class (ชุดกติกาของความต้องการ ได้จาก strategy group) ปิดการตรวจไว้ จะเปิดที่ schedule line category แทนไม่ได้ [@help-3c7bbb53]

ลองสมมติว่าของไม่พอ FG01 เหลือ 15 PC และมีใบขายเดิมยืนยันไปแล้ว 10 PC คอลัมน์สุดท้ายคือ ATP (available-to-promise) หรือจำนวนที่ยังไม่มีใครจอง (ตารางไม่แสดงใบขาย 12345 กับใบสั่งผลิตของใบนั้น)

| วันที่ | รายการใน `MD04` | จำนวน | ยังรับปากลูกค้าได้ (ATP) |
|---|---|---|---|
| 14.12.2026 | Stock | 15 | 5 |
| 18.12.2026 | ใบขายเดิม | -10 | หักไว้ในแถวแรกแล้ว |
| 23.12.2026 | Production order 1000794 | +10 | 15 |

ใบขายใหม่ขอ 10 PC วันที่ 21.12.2026 ระบบเสนอสามทางให้เลือก คือส่งแค่ 5 PC ตามวันที่ขอ, รอส่งครบ 10 PC หลังรับของจากการผลิตวันที่ 23.12, หรือแบ่งส่งสองรอบ รอบละ 5 PC ทางที่เลือกเก็บเป็นบรรทัดใน `VBEP` โดยจำนวนที่ยืนยันอยู่ที่ `VBEP-BMENG`

ระบบตรวจสต็อก ณ วันที่ของต้องพร้อม ซึ่งมาก่อนวันที่ลูกค้าขอ โดยถอยจากวันที่ขอตามเวลาเดินทางของ route และเวลาหยิบกับขึ้นของ วันนี้เรียกว่า material availability date (`VBEP-MBDAT`) [@help-303ebda8] ถ้าเดินทาง 2 วันและเตรียมของ 1 วัน ของที่ลูกค้าขอวันที่ 21 ต้องพร้อมตั้งแต่วันที่ 18 (ตัวอย่างนับวันปฏิทิน ระบบจริงข้ามวันหยุดตามปฏิทินของ shipping point)

::: case ยืนยันไม่ได้ทั้งที่ `MMBE` มีของ
สาเหตุที่พบบ่อยมีสามอย่าง คือของอยู่คนละ plant กับบรรทัดใบขาย, ของอยู่ในสถานะ quality inspection หรือ blocked ซึ่งขอบเขตการตรวจอาจไม่นับ, หรือใบขายอื่นจองไปแล้ว ให้เปิด `CO09` ดูยอด ATP แบบเดียวกับที่ใบขายเห็น แล้วใช้ตัวเลขจากจอนี้คุยกับฝ่ายขาย
:::

พอบันทึกใบขาย ระบบส่งความต้องการ 10 PC ให้ MRP เก็บแยกรายใบใน `VBBE` และเห็นเป็นบรรทัดของใบขายใน `MD04` วัสดุนี้ใช้ strategy group 40 ใบขายจึงไปหักแผนผลิตล่วงหน้า (planned independent requirements) ก่อน MRP จะเสนอผลิตเพิ่มเฉพาะส่วนที่เกินแผน [@help-3923bf53] รายละเอียดอยู่บทที่ 19

### ราคาในใบขาย

ดับเบิลคลิกบรรทัด 10 แล้วเปิดแท็บ Conditions จอนี้แสดงว่าราคา ภาษี และต้นทุนมาจากไหน

```sapgui
caption: "Conditions ของบรรทัด 10 กำไรขั้นต้นเห็นได้ตั้งแต่ตอนรับออเดอร์"
tcode: ""
title: "Create Standard Order: Item Data"
menu: [Sales document, Edit, Goto, Extras, Environment, System, Help]
tabs: [Sales A, Sales B, Shipping, Billing Document, Conditions, Account assignment]
active: 4
body:
  - rows:
      - [{l: Sales Document Item, v: "10", w: 6, ro: true}, {l: Item category, v: TAN, w: 5, ro: true, d: Standard Item}]
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true, d: Steel cabinet 2 doors}]
      - [{l: Quantity, v: "10", w: 10, ro: true, d: PC}, {l: Net, v: "14,500.00", w: 12, ro: true, d: THB}]
      - [{l: Tax, v: "1,015.00", w: 12, ro: true, d: THB}]
  - table:
      cols: [{h: CnTy, w: 7}, {h: Name, w: 20}, {h: Amount, w: 11, r: true}, {h: Crcy, w: 6}, {h: per, w: 5, r: true}, {h: UoM, w: 5}, {h: Condition value, w: 15, r: true}, {h: Curr., w: 6}]
      rows:
        - [{v: PR00, n: 1}, Price, "1,450.00", THB, "1", PC, "14,500.00", THB]
        - ["", Net Value for Item, "1,450.00", THB, "1", PC, "14,500.00", THB]
        - [{v: MWST, n: 2}, Output Tax, "7.000", "%", "", "", "1,015.00", THB]
        - ["", Total, "1,551.50", THB, "1", PC, "15,515.00", THB]
        - [{v: VPRS, n: 3}, Internal price, "1,000.00", THB, "1", PC, "10,000.00", THB]
        - ["", Profit Margin, "450.00", THB, "1", PC, "4,500.00", THB]
status: {k: S, t: ""}
notes:
  - "ราคาที่บันทึกไว้ใน `VK11` ถ้าไม่มีแถวนี้ แปลว่าไม่มีราคาของช่องทางนี้ในวันที่ใช้คิดราคา"
  - "ภาษีขาย ได้จาก tax classification ของลูกค้าคู่กับของวัสดุ"
  - "ต้นทุนจาก `MBEW` แสดงไว้คำนวณกำไรเท่านั้น ไม่เรียกเก็บจากลูกค้า บางบริษัทซ่อนแถวนี้จากคนที่ไม่มีสิทธิ์"
```

กด Save แล้วแถบล่างขึ้น "Standard Order 12358 has been saved" (`V1 311`) [@ds-v1] จดเลขนี้ไว้ใช้ทำ delivery

ถ้าราคาหรือช่องบังคับขาด ใบขายยังบันทึกได้ แต่ระบบจดช่องที่ขาดไว้ใน incompletion log ใบที่ยังไม่ครบอาจทำ delivery ไม่ได้ (`VL 096`) หรือออก invoice ไม่ได้ (`VF 069`) ขึ้นกับกลุ่มสถานะที่บริษัทตั้งไว้ ฝ่ายขายควรเปิด `V.02` ไล่ดูใบที่ค้างทุกเช้า

## VL01N และ VL02N: หยิบของและตัดสต็อก

เปิด `VL01N` ใส่ shipping point, Selection date และเลขใบขาย แล้วกด Enter ระบบดึงเฉพาะบรรทัดที่ยืนยันจำนวนแล้วและถึงวันส่งไม่เกิน Selection date มาไว้ในจอ Overview กด Save จะได้เลข delivery 80004583 ถ้าต้องทำหลายใบ ใช้ `VL10A` ทำเป็นชุดจากรายการที่ถึงกำหนด

delivery ใบหนึ่งมี shipping point เดียวและเปลี่ยนภายหลังไม่ได้ [@help-5d1bbf53] ถ้าใบขายมีสองบรรทัดที่ได้ shipping point ต่างกัน ระบบจึงแยกเป็นสอง delivery

เมื่อคลังหยิบของเสร็จ ให้เปิด `VL02N` ใส่เลข delivery ไปที่แท็บ Picking กรอกจำนวนที่หยิบจริง แล้วกด Post Goods Issue ตัดสำเร็จแล้วแถบล่างขึ้นว่าบันทึก delivery แล้ว และ document flow จะมีบรรทัด GD goods issue เพิ่มขึ้นมา

```sapgui
caption: "แท็บ Picking ต้องหยิบครบก่อนกด Post Goods Issue"
tcode: VL02N
title: "Outbound Delivery 80004583 Change: Overview"
menu: [Outbound Delivery, Edit, Goto, Extras, Environment, Subsequent functions, System, Help]
apptb: [{t: Post Goods Issue, n: 5}]
tabs: [Item Overview, Picking, Loading, Transport, Status Overview, Goods Movement Data]
active: 1
body:
  - rows:
      - [{l: Outbound deliv., v: "80004583", w: 11, ro: true}, {l: Document Date, v: "18.12.2026", w: 11}]
      - [{l: Ship-to party, v: "200001", w: 11, ro: true, d: Bangkok Office Mart}]
      - [{l: Pick Date/Time, v: "18.12.2026", w: 11}, {l: OvrllPickStatus, v: C, w: 3, ro: true, d: Fully picked, n: 1}]
      - [{l: Warehouse No., v: "", w: 5, ro: true}, {l: OvrllWM status, v: "", w: 3, ro: true, d: No WM trnsf ord reqd}]
  - group: All Items
    body:
      - table:
          cols: [{h: Item, w: 6}, {h: Material, w: 17}, {h: Plnt, w: 6}, {h: SLoc, w: 8}, {h: Deliv. qty, w: 10, r: true}, {h: Un, w: 4}, {h: Picked qty, w: 12, r: true}, {h: Un, w: 4}, {h: Batch, w: 8}, {h: ItCa, w: 6}]
          rows:
            - ["10", FG-CABINET-001, "1000", {v: FG01, n: 2}, {v: "10", n: 3}, PC, {v: "10", n: 4}, PC, "", TAN]
status: {k: S, t: ""}
notes:
  - "สถานะการหยิบของทั้งใบ A คือยังไม่เริ่ม, B หยิบบางส่วน, C หยิบครบ"
  - "storage location ที่หยิบของ `LIPS-LGORT` ถ้าเว้นว่างจะตัดสต็อกไม่ได้ ขึ้น `VL 604`"
  - "จำนวนที่จะส่ง `LIPS-LFIMG` ลดลงได้ ส่วนที่เหลือไปอยู่ใน delivery ใบถัดไป"
  - "จำนวนที่หยิบจริง ถ้าบรรทัดนี้ต้องหยิบของ ต้องเท่ากับ Deliv. qty จึงจะตัดสต็อกได้"
  - "กดแล้วสต็อกลดและลงบัญชีทันที"
```

ช่อง SLoc ระบบเสนอให้ได้จาก shipping point, plant และ storage condition ของวัสดุ (`MARA-RAUBE` ในแท็บ Plant data / stor. 1) [@help-961bbf53] ถ้าไม่ได้ตั้งไว้ คนหยิบต้องใส่เอง ส่วนคลังที่ใช้ WM หรือ EWM ไม่ต้องคีย์จำนวนที่หยิบ เพราะระบบคลังส่งมาให้ (บทที่ 21)

### แพ็กลงกล่องใน VL02N

ถ้าบริษัทบันทึกการบรรจุใน SAP ให้แพ็กก่อนกด Post Goods Issue เพราะหลังตัดสต็อกแล้วแก้จำนวนที่แพ็กไม่ได้ [@help-df8cbf53] ทุกกล่องที่แพ็กจะกลายเป็น handling unit หนึ่งหน่วย คือสินค้ากับบรรจุภัณฑ์ที่ระบบนับเป็นของชิ้นเดียว มีเลขของตัวเองไว้ติดฉลากและสแกน [@help-f81ab853] ตัวอย่างนี้ใส่ตู้กล่องละหนึ่งใบ จึงได้สิบหน่วย

1. เปิด `VL02N` ใส่ 80004583 แล้วเลือกเมนู Edit > Pack [@help-df8cbf53] จอเปลี่ยนเป็นจอแพ็กชื่อ Processing Handling Units for Outbound Delivery ครึ่งบนคือกล่อง ครึ่งล่างคือสินค้าที่รอแพ็ก
2. ที่แท็บ Pack material ในส่วน All existing HUs (available for packing) ใส่ `PK-CARTON-001` ในช่อง Packaging materials แล้วกด Enter จะได้ handling unit เปล่าหนึ่งแถว ช่อง Handling unit ว่างไว้ให้ระบบออกเลขเอง [@help-198cbf53]
3. ในส่วน Material to be packed เลือกบรรทัด FG-CABINET-001 ใส่ Partial quantity 1 และ Total quantity 10
4. เลือก handling unit แถวที่เพิ่งสร้าง แล้วเลือกเมนู Edit > Pack > New HU for partial qty of material ระบบสร้างกล่องเพิ่มจนครบสิบใบ และใส่ตู้ให้กล่องละ 1 PC [@help-1f8cbf53]
5. ตรวจว่ามี handling unit สิบแถว และไม่มีจำนวนเหลือให้แพ็ก แล้วกด Save
6. ดูผลได้ที่ `VL03N` เมนูเดียวกัน เลขในช่อง Handling unit ของแต่ละแถวคือเลขที่พิมพ์ลงฉลากติดกล่อง

ถ้าจะวางกล่องบนพาเลตอีกชั้น ให้สร้าง handling unit ของพาเลตเพิ่มหนึ่งแถว แล้วใช้แท็บ Pack HUs เลือกกล่องใส่ลงพาเลต เพราะ handling unit ซ้อนกันได้หลายชั้น [@help-df8cbf53] ถ้าใส่ผิดกล่อง ให้เอาออก (Unpack) แล้วแพ็กใหม่ได้จนกว่าจะตัดสต็อก

เลขบนกล่องเก็บที่ `VEKP-EXIDV` กล่องที่ใช้อยู่ที่ `VEKP-VHILM` ส่วนของข้างในอยู่ใน `VEPO` ซึ่งมีทั้งเลข delivery (`VEPO-VBELN`) วัสดุ และจำนวน (`VEPO-VEMNG`)

จอนี้อ่านค่าจาก material master สามช่อง

- **Packaging material type** ของกล่อง (`MARA-VHART` ตั้งชนิดที่ `VHAR`) กำหนดวิธีให้เลข handling unit และกำหนดว่า delivery จะมีบรรทัดของกล่องเพิ่มหรือไม่ [@help-2f8dbf53] กล่องของตู้ถูกตัดสต็อกไปแล้วตอนผลิต จึงต้องใช้ชนิดที่ไม่เพิ่มบรรทัด ไม่อย่างนั้นจะถูกตัดซ้ำ (บทที่ 12)
- **Matl Grp Pack.Matls** ของตู้ (`MARA-MAGRV` ตั้งกลุ่มที่ `VEGR`) ใช้ตอนกดดูรายการบรรจุภัณฑ์ที่อนุญาต ถ้าว่าง ระบบแสดงรายการให้เลือกไม่ได้ [@help-428cbf53] คู่ของกลุ่มกับชนิดที่ใช้ด้วยกันได้ตั้งที่ `VHZU`
- **Allowed pkg weight** ของกล่อง (`MARA-ERGEW`) ถ้าน้ำหนักเกิน 25 KG ระบบใส่ให้เท่าที่ใส่ได้แล้วแจ้งเตือน [@help-df8cbf53]

FG01 ในตัวอย่างไม่ได้บังคับใช้ handling unit จึงตัดสต็อกได้แม้แพ็กไม่ครบ และระบบไม่เทียบจำนวนที่แพ็กกับจำนวนที่ส่ง คลังที่ตั้งเป็น HU-managed ต้องแพ็กให้เท่ากับจำนวนที่ส่งก่อน จึงจะตัดสต็อกได้ [@help-8b9ccf53]

### Post Goods Issue ทำอะไรบ้าง

- สต็อกใน FG01 ลด 10 PC ด้วย movement type `601`
- มูลค่าย้ายจากบัญชีสินค้าคงเหลือไปเป็นต้นทุนขาย
- ความต้องการของใบขายหายไปจาก `MD04`
- สถานะ serial number เปลี่ยน และ document flow มีบรรทัดใหม่

ทั้งสี่ข้อเป็นไปตามเอกสาร SAP ข้อมูลในเอกสารตัดสต็อกยกมาจาก delivery ทั้งหมด ถ้าจำนวนหรือคลังผิดจึงต้องแก้ที่ delivery [@help-cb1fbf53]

| บัญชี | Transaction key | Debit | Credit |
|---|---|---|---|
| 5200100 ต้นทุนขาย | GBB-VAX | 10,000.00 | |
| 1130300 สินค้าสำเร็จรูป | BSX | | 10,000.00 |

มูลค่ามาจากราคาต้นทุนใน Accounting 1 คือ 10 PC คูณ 1,000.00 ไม่เกี่ยวกับราคาขาย บัญชีต้นทุนขายหาจาก transaction key GBB กับรหัสย่อย (general modification) ระบบใช้ `VAX` เมื่อบรรทัดใบขายไม่ได้เก็บต้นทุนเอง และใช้ `VAY` เมื่อบรรทัดเก็บต้นทุนและรายได้เอง เช่น make-to-order บางแบบ [@help-e5cbd853; @help-1e20ba53] ทั้งสองรหัสตั้งบัญชีที่ `OBYC` (บทที่ 18)

ถ้าตัดสต็อกผิด ให้ยกเลิกด้วย `VL09` [@help-9c0e2579] ระบบกลับรายการแล้วคืนสถานะ delivery ให้แก้ต่อได้ อย่ากลับรายการที่เอกสารวัสดุโดยตรง (`MIGO` หรือ `MBST` ใน ECC) เพราะสถานะของ delivery จะไม่เปลี่ยนตาม

::: s4 S/4HANA: แยกต้นทุนขายตามองค์ประกอบ (รวม 1605)
ค่าเริ่มต้นคือต้นทุนขายลงบัญชีเดียวตาม account determination ถ้าผูก cost splitting profile กับ company code ไว้ S/4HANA จะแยกยอดนี้ออกเป็นหลายบัญชีตาม cost component เช่น วัตถุดิบ ค่าแรง [@help-2dd0c754] บัญชีจึงเห็นได้ว่าในต้นทุน 1,000 บาทของตู้หนึ่งใบ เป็นค่าเหล็กเท่าไร
:::

## VF01: ใบแจ้งหนี้

เปิด `VF01` ใส่เลข delivery กด Enter ตรวจยอด แล้วกด Save แถบล่างจะขึ้น "Document 90003471 has been saved" ใบขายที่เป็น TAN วางบิลจาก delivery จึงต้องตัดสต็อกก่อน ถ้ายังไม่ตัดจะเจอ `VF 066` [@ds-vf] จำนวนที่วางบิลคือจำนวนที่ส่ง ลบด้วยส่วนที่วางบิลไปแล้ว [@help-e56fb653] ถ้าต้องออกบิลวันละหลายใบ ใช้ `VF04` ดึงรายการค้างทั้งหมดมาทำพร้อมกัน

```sapgui
caption: ใส่เลข delivery แล้วกด Enter เพื่อดูยอดก่อนบันทึก
tcode: VF01
title: Create Billing Document
menu: [Billing document, Edit, Goto, Settings, System, Help]
apptb: [Billing due list, Billing document overview, Selection list]
body:
  - group: Default data
    rows:
      - [{l: Billing Type, v: "", w: 28, n: 1}, {l: Serv.rendered, v: "", w: 11}]
      - [{l: Billing Date, v: "18.12.2026", w: 11, n: 2}, {l: Pricing Date, v: "", w: 11}]
  - group: Docs to be processed
    body:
      - table:
          cols: [{h: Document, w: 12}, {h: Item, w: 7}, {h: SD document categ., w: 18}, {h: Processing status, w: 20}, {h: Bill. Docum., w: 12}]
          rows:
            - [{v: "80004583", n: 3}, "", "", "", ""]
            - ["", "", "", "", ""]
status: {k: S, t: ""}
notes:
  - "เว้นว่างไว้ ระบบจะใช้ billing type ที่ตั้งไว้กับใบขาย OR คือ F2 (`TVAK-FKARV`)"
  - "วันที่ลงบัญชีและวันเริ่มนับเครดิต `VBRK-FKDAT` งวดบัญชีของวันนี้ต้องเปิดอยู่"
  - "ใส่เลข delivery ถ้าใส่เลขใบขาย 12358 ระบบมักบอกว่าเอกสารนี้วางบิลไม่ได้ เช่น `VF 016`"
```

พอบันทึก ระบบส่งข้อมูลเข้า FI ทันที เว้นแต่ตั้ง posting block ไว้ [@help-7269b753]

| บัญชี | มาจาก | Debit | Credit |
|---|---|---|---|
| 1120100 ลูกหนี้ 200001 | บัญชีคุมยอดลูกหนี้ (reconciliation account) ใน customer master | 15,515.00 | |
| 4100100 รายได้ขายสินค้า | `VKOA` account key ERL | | 14,500.00 |
| 2140100 ภาษีขาย 7% | tax code ใน condition ภาษี | | 1,015.00 |

กำไรขั้นต้นของออเดอร์นี้ 14,500 ลบ 10,000 เท่ากับ 4,500 บาท ถ้าตัดสต็อกวันที่ 31 แต่ออก invoice วันที่ 1 ของเดือนถัดไป ต้นทุนกับรายได้จะอยู่คนละงวด บัญชีจึงไล่ `VF04` ก่อนปิดงวดทุกครั้ง

Billing type อื่นที่ใช้บ่อยคือ F1 วางบิลจากใบขาย, F5 กับ F8 เป็น pro forma, G2 ลดหนี้, L2 เพิ่มหนี้, RE ลดหนี้จากการคืนของ และ S1 ยกเลิก invoice [@help-d96fb653]

### หาบัญชีรายได้: VKOA

ระบบหาบัญชีรายได้จากค่าห้าตัว คือ chart of accounts, Sales Org, กลุ่มบัญชีของลูกค้า (`KNVV-KTGRD`), กลุ่มบัญชีของวัสดุ (`MVKE-KTGRM`) และ account key จาก pricing procedure [@help-a270b653] ค่าเหล่านี้ตั้งไว้ในห้าตาราง ระบบเริ่มค้นจากตารางที่เจาะจงที่สุด ถ้าไม่เจอจึงไปตารางที่กว้างขึ้น เจอแล้วหยุด ลำดับมาตรฐานเป็นดังนี้ [@help-68d8c353]

| ตาราง | ค่าที่ใช้ค้น นอกจาก chart of accounts และ Sales Org |
|---|---|
| `C001` | กลุ่มลูกค้า + กลุ่มวัสดุ + account key [@ds-c001] |
| `C002` | กลุ่มลูกค้า + account key |
| `C003` | กลุ่มวัสดุ + account key |
| `C005` | account key |
| `C004` | ไม่ใช้ค่าอื่นเพิ่ม ทั้ง Sales Org ลงบัญชีเดียว |

```sapgui
caption: "VKOA ตารางแรก กลุ่มวัสดุ 03 กับ 01 ลงบัญชีรายได้คนละตัว (เลขบัญชีตัวอย่าง)"
tcode: VKOA
title: "Change View \"Cust.Grp/MaterialGrp/AcctKey\": Overview"
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: [New Entries]
body:
  - table:
      cols: [{h: App, w: 5}, {h: CndTy., w: 8}, {h: ChAc, w: 7}, {h: SOrg., w: 7}, {h: AAG, w: 6}, {h: AAG, w: 6}, {h: ActKy, w: 7}, {h: G/L Account, w: 13}, {h: Provision acc., w: 14}]
      rows:
        - [V, {v: KOFI, n: 1}, "1000", "1000", {v: "01", n: 2}, {v: "01", n: 3}, ERL, "4100200", ""]
        - {c: [V, KOFI, "1000", "1000", "01", "03", {v: ERL, n: 4}, "4100100", ""], sel: true}
        - [V, KOFI, "1000", "1000", "01", "03", ERS, "4190100", {v: "", n: 5}]
status: {k: S, t: ""}
notes:
  - "condition type สำหรับหาบัญชี ใช้ KOFK แทนเมื่อบรรทัดผูกกับ CO object เช่น internal order แต่ถ้าผูกกับ profitability segment อย่างเดียว ยังใช้ KOFI"
  - "กลุ่มลูกค้า 01 ในประเทศ `C001-KTGRD`"
  - "กลุ่มวัสดุ 01 สินค้าซื้อมาขายไป, 03 สินค้าสำเร็จรูป `C001-KTGRM`"
  - "ERL รายได้, ERS ส่วนลด ผูกกับ condition type ใน pricing procedure"
  - "บัญชีตั้งพัก ใช้กับส่วนลดที่คืนให้ลูกค้าตามยอดซื้อสะสม (rebate)"
```

ถ้าหาบัญชีไม่เจอ invoice จะถูกบันทึกแต่ไม่ลงบัญชี และขึ้น `VF 051` "Document & saved (error in account determination)" [@ds-vf] สาเหตุหลักคือกลุ่มบัญชีของลูกค้าหรือของวัสดุว่าง [@help-a570b653] ให้แก้ตามนี้

1. เปิด `VF03` ใช้เมนู Environment > Account determination analysis > Revenue accounts ดูว่าระบบค้นด้วยค่าอะไรบ้าง และตัวไหนว่าง
2. เปิด `VF02` เติมกลุ่มบัญชีใน invoice แล้วกดปล่อยเข้าบัญชี ไม่ต้องยกเลิกใบเดิม [@help-a570b653]
3. กลับไปเติม `MVKE-KTGRM` ที่วัสดุ ไม่อย่างนั้น invoice ใบต่อไปจะค้างเหมือนกัน

ดูใบที่ค้างทั้งหมดได้ที่ `VFX3`

### ส่งต่อให้บัญชีลูกหนี้

งานฝั่งขายจบที่ invoice เมื่อลูกค้าโอนเงิน 15,515.00 บาท ฝ่ายการเงินลงรับเงินที่ `F-28` เลือก invoice 90003471 แล้วล้างลูกหนี้ ใบที่ยังไม่จ่ายดูได้ที่ `FBL5N` ถ้าลูกค้าได้ส่วนลดจ่ายเร็ว ยอดที่ใช้คิดส่วนลดขึ้นกับเงื่อนไขชำระเงินและช่อง Cash discount ใน Sales: sales org. 1 ของวัสดุ

## อ่านทั้งสายจาก document flow

เมื่อมีคนถามว่าออเดอร์นี้ถึงไหนแล้ว ให้เปิดเอกสารใบไหนก็ได้ในสายนี้ (`VA03`, `VL03N`, `VF03`) แล้วกดปุ่ม Document flow

```sapgui
caption: ใบขาย 12358 เดินจบ เหลือรอลูกค้าจ่ายเงิน
tcode: ""
title: Document Flow
menu: [Document flow, Edit, Goto, Environment, System, Help]
apptb: [Status overview, Display document, Service documents]
body:
  - rows:
      - [{l: Business partner, v: "200001", w: 11, ro: true, d: Bangkok Office Mart}]
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true, d: Steel cabinet 2 doors}]
  - table:
      cols: [{h: Document, w: 44}, {h: On, w: 12}, {h: Status, w: 16}]
      rows:
        - ["Standard Order 12358 / 10", "14.12.2026", Completed]
        - ["    Outbound Delivery 80004583 / 10", "18.12.2026", {v: Completed, n: 1}]
        - ["        GD goods issue:delvy 4900000961 / 1", "18.12.2026", {v: complete, n: 2}]
        - ["        Invoice 90003471 / 10", "18.12.2026", Completed]
        - ["            Accounting document 90003471", "18.12.2026", {v: Not cleared, n: 3}]
status: {k: S, t: ""}
notes:
  - "Completed ของ delivery แปลว่าวางบิลครบแล้ว ถ้ายังเป็น Being processed คือรอ invoice"
  - "เอกสารวัสดุของ 601 ถ้าไม่มีบรรทัดนี้ แปลว่ายังไม่ตัดสต็อก"
  - "เปลี่ยนเป็น Cleared เมื่อการเงินล้างลูกหนี้"
```

## ตารางเบื้องหลัง

```flow
caption: เอกสารสามชุดมีโครง header กับ item เหมือนกัน เอกสารถัดไปเก็บเลขของใบก่อนไว้ที่ VGBEL และ VGPOS
colW: 200
nodes:
  - {id: vbak, at: [0, 0], t: VBAK, s: ใบขาย header, fields: ["*VBELN = 12358", "AUART, VKORG", "KUNNR = 200001"]}
  - {id: likp, at: [1, 0], t: LIKP, s: delivery header, fields: ["*VBELN = 80004583", "VSTEL, ROUTE", "WADAT_IST"]}
  - {id: vbrk, at: [2, 0], t: VBRK, s: invoice header, fields: ["*VBELN = 90003471", "FKART = F2", "KUNRG, FKDAT"]}
  - {id: vbap, at: [0, 1], t: VBAP, s: ใบขาย item, fields: ["*VBELN + POSNR", "MATNR, WERKS", "PSTYV = TAN"]}
  - {id: lips, at: [1, 1], t: LIPS, s: delivery item, fields: ["*VBELN + POSNR", "VGBEL = 12358", "LFIMG, LGORT"]}
  - {id: vbrp, at: [2, 1], t: VBRP, s: invoice item, fields: ["*VBELN + POSNR", "VGBEL = 80004583", "AUBEL = 12358"]}
  - {id: vbep, at: [0, 2], t: VBEP, s: schedule line, fields: ["*VBELN + POSNR + ETENR", "BMENG, EDATU", "MBDAT, ETTYP"]}
  - {id: vbfa, at: [1, 2], t: VBFA, s: document flow, fields: ["*VBELV ใบก่อน", "VBELN ใบถัดไป", "VBTYP_N, RFMNG"]}
edges:
  - [vbak, vbap]
  - [vbap, vbep]
  - [likp, lips]
  - [vbrk, vbrp]
  - [vbap, lips, VGBEL]
  - [lips, vbrp, VGBEL]
  - [lips, vbfa, จดความสัมพันธ์, {dash: true}]
```

::: dev ไล่จากวัสดุไปถึง invoice
- เริ่มที่ `VBAP-MATNR` แล้วไป `LIPS-VGBEL` + `LIPS-VGPOS` จากนั้นไป `VBRP-VGBEL` + `VBRP-VGPOS`
- ถ้าต้องการแค่ใบขายกับ invoice ใช้ `VBRP-AUBEL` + `VBRP-AUPOS` ข้าม delivery ได้
- ถ้าไม่รู้ว่าเอกสารถัดไปเป็นชนิดอะไร ให้ใช้ `VBFA` แล้วแยกชนิดด้วย `VBFA-VBTYP_N` เช่น J delivery, R เอกสารวัสดุ, M invoice, N ยกเลิก invoice [@ds-vbtyp]
- เงื่อนไขราคาของใบขายต่อด้วย `VBAK-KNUMV` ส่วนของ invoice ต่อด้วย `VBRK-KNUMV`
- บรรทัด batch split ใน `LIPS` ใช้เลข item ใหม่ และชี้กลับไปบรรทัดแม่ด้วย `LIPS-UECHA` ถ้ารวมทั้งบรรทัดแม่และบรรทัดลูก ยอดอาจซ้ำ
:::

::: s4 ตาราง SD ที่เปลี่ยนใน S/4HANA
- สถานะเอกสารที่ ECC เก็บใน `VBUK` (header) กับ `VBUP` (item) ย้ายไปอยู่ในตารางเอกสารเอง เช่น `VBAK`, `VBAP`, `LIKP`, `LIPS` โปรแกรมเดิมที่ join `VBUK` เพื่อดูสถานะต้องแก้
- เงื่อนไขราคาของใบขายและ invoice ที่ ECC เก็บใน `KONV` ใช้ตาราง `PRCD_ELEMENTS` แทน [@help-b0998b9d] ใบสั่งซื้อก็ใช้ตารางเดียวกัน [@help-1d6f6bea] ส่วน condition record จาก `VK11` ยังอยู่ใน `KONH` และ `KONP` [@help-bc563053]
- โปรแกรมใหม่ควรอ่านผ่าน CDS view เช่น `I_SALESDOCUMENT`, `I_DELIVERYDOCUMENT`, `I_BILLINGDOCUMENTBASIC` เพราะกระทบน้อยกว่าเมื่อ SAP เปลี่ยนตาราง
:::

## รูปแบบการขายที่เปลี่ยนเส้นทาง

สามแบบแรกในตารางกำหนดจากช่องใน material master หนึ่งหรือสองช่อง ส่วนการคืนของไม่ต้องตั้งอะไรที่วัสดุ

| แบบ | ตั้งใน material master | Item category | ตัดสต็อก | วางบิลจาก |
|---|---|---|---|---|
| ขายจากสต็อก | item category group NORM, strategy group 40 | TAN | `601` | delivery |
| ผลิตตามสั่ง | strategy group 20 หรือ item category group 0001 | TAN หรือ TAK | `601` จากสต็อกของใบขาย | delivery |
| Third-party | item category group BANS | TAS | ไม่มี เพราะของไม่ผ่านคลังเรา | จำนวนที่ผู้ขายวางบิลมาแล้ว |
| คืนของ | ไม่ต้องตั้ง | REN | `651` หรือ `653` รับกลับ | ใบคืน (order type `RE`) |

### ผลิตตามสั่ง (make-to-order)

การขายแบบนี้คือรับออเดอร์ก่อนแล้วจึงผลิต ระบบรู้จาก requirements type (ชนิดของความต้องการ) ซึ่งมากับ strategy group ใน MRP 3 ดูแค่ item category จึงไม่พอ ตัวอย่างของ SAP สำหรับ strategy 20 ยังใช้กลุ่ม NORM ได้ TAN และ CP เหมือนขายจากสต็อก แต่ requirements type เป็น KE [@help-4424bf53] ผลที่ต่างคือ

- `MD04` แยกส่วนของแต่ละใบขายออกจากสต็อกรวม และของที่ผลิตเสร็จเข้าไปอยู่ในส่วนของใบขายนั้น [@help-4424bf53]
- สต็อกเป็น special stock `E` ผูกกับเลขใบขายและบรรทัด ใบขายอื่นหยิบไปใช้ไม่ได้จนกว่าจะโอน [@help-3c66b653]
- ตอนทำ delivery ระบบตรวจเฉพาะสต็อกของใบขายนั้น [@help-2766b653]

วัสดุที่ลูกค้าเลือกขนาด สี หรือจำนวนชั้นเองใช้ Material Type `KMAT` กับ strategy 25 ซึ่งให้ requirements type KEK [@help-9c22bf53] และกลุ่ม 0002 ตอนทำใบขาย ระบบจะเปิดจอให้เลือก characteristic (คุณสมบัติ เช่น สี ขนาด) ก่อนคิดราคา ต้องมี class และ configuration profile ครบ (บทที่ 6 และบทที่ 21)

### Third-party: ผู้ขายส่งถึงลูกค้า

ถ้าใส่ BANS ที่ Item category group วัสดุตัวนั้นจะได้ TAS ทุกครั้งที่ขาย พอบันทึกใบขาย ระบบสร้าง purchase requisition ให้เอง หนึ่งบรรทัด PR ต่อหนึ่ง schedule line [@help-6f66b653] จากนั้นเดินตามบทที่ 16 โดยที่อยู่ส่งใน PO เป็นของลูกค้า ของไม่ผ่านคลังเราจึงไม่มี delivery และไม่มี `601`

TAS ในระบบมาตรฐานวางบิลลูกค้าได้หลังจากผู้ขายวางบิลมาแล้ว และได้เท่าจำนวนที่ผู้ขายวางบิล [@help-8466b653] ถ้า `VF01` บอก `VF 147` "No open billing quantity has been determined" ให้ถามบัญชีเจ้าหนี้ก่อนว่า `MIRO` ลงหรือยัง ถ้าเป็นสินค้าที่ปกติขายจากสต็อก และให้ผู้ขายส่งแทนเพียงบางครั้ง ไม่ต้องแก้ master ให้เปลี่ยน TAN เป็น TAS ที่บรรทัดใบขาย [@help-6f66b653]

### คืนของ

ลูกค้า 200001 ส่งตู้คืน 2 PC เพราะกล่องบุบระหว่างขนส่ง งานนี้มีเอกสารต่อกันสี่ใบ คือใบคืน (returns order), delivery รับคืน (returns delivery), เอกสารวัสดุตอนรับของ และใบลดหนี้ (credit memo) ของที่กลับเข้ามาจะอยู่สถานะไหน ขึ้นกับ movement type ใน schedule line category [@help-1864bd53]

| Movement type | ของไปอยู่สถานะ | ลงบัญชีตอนรับ |
|---|---|---|
| `651` | Blocked stock returns ยังไม่มีมูลค่า | ยังไม่ลง จะลงเมื่อโอนเข้า unrestricted ด้วย `453` |
| `653` | Unrestricted | ลงทันที กลับด้านกับ `601` |
| `655` | Quality inspection | ลงทันที |
| `657` | Blocked | ลงทันที |

ถ้าเลือกได้ให้ใช้ `651` เพราะของที่ยังไม่ได้ตรวจจะไม่ถูกนับเป็นสต็อกพร้อมขาย ขั้นตอนต่อไปนี้ใช้ `651`

1. เปิด `VA01` ใส่ Order Type `RE` กับ sales area เดิม กดปุ่ม Create with Reference เลือกแท็บ Billing Document ใส่ 90003471 แล้วกด Copy ระบบคัดลอกลูกค้าและวัสดุมาให้ ตรวจว่าราคาเป็น 1,450.00 ตรงกับที่วางบิลไว้ เพราะวิธีคัดลอกราคาขึ้นกับ customizing
2. แก้จำนวนจาก 10 เป็น 2 PC ใส่ Order reason แล้วกด Save จะได้ใบคืน 60000125 ถ้าลืมแก้จำนวน ใบลดหนี้จะคืนเงินเต็มทั้งใบ
3. เมื่อของมาถึง เปิด `VL01N` ใส่ shipping point, Selection date และ 60000125 แล้วกด Enter ระบบใช้ delivery type `LR` (returns delivery) [@help-018cbf53] ใส่ SLoc FG01 ในบรรทัด แล้วกด Save ได้ delivery รับคืน 84000031 ถ้าของมาไม่ครบ ให้ลดจำนวนใน delivery ให้เท่ากับของที่มาถึง เพราะ delivery ใบนี้แบ่งรับเป็นงวดไม่ได้ [@help-ec5057f7] แล้วแก้จำนวนในใบคืนด้วย `VA02` ให้เท่ากัน เพราะใบลดหนี้คิดตามจำนวนในใบคืน [@help-3e71b653]
4. เปิด `VL02N` ใส่ 84000031 แล้วกดปุ่มที่อยู่ตำแหน่งเดียวกับ Post Goods Issue โดยทั่วไปปุ่มของใบรับคืนขึ้นว่า Post Goods Receipt delivery รับคืนใช้จอของขาส่ง แต่ผลคือรับของเข้า [@help-bbe075c1] ได้เอกสารวัสดุ 4900000975 เปิด `MMBE` จะเห็น 2 PC ในช่อง Returns (`MARD-RETME`) และ Unrestricted ยังไม่เพิ่ม
5. ตรวจสภาพตู้ แล้วเปิด `MIGO` เลือก Transfer Posting กับ Other ถ้าขายต่อได้ใช้ `453` ย้ายเข้า unrestricted ถ้ายังต้องตรวจต่อใช้ `457` เข้า quality inspection ถ้าเสียใช้ `459` เข้า blocked [@help-1864bd53] ในตัวอย่างบุบแค่กล่อง ตู้ยังขายได้ จึงใช้ `453` ได้เอกสารวัสดุ 4900000978
6. หัวหน้าขายตรวจยอดแล้วปลด billing block ที่ `V.23` หรือเปิดใบคืนใน `VA02` แล้วลบค่าในช่อง Billing block ระบบมาตรฐานใส่ 08 (check credit memo) ให้ใบ RE ทุกใบ [@help-ad65b653]
7. เปิด `VF01` ใส่เลขใบคืน 60000125 แล้วกด Save จะได้ใบลดหนี้ billing type RE เลข 90003488 ถ้าขึ้น `VF 064` แปลว่ายังไม่ได้ปลดในข้อ 6
8. เปิดใบคืนใน `VA03` แล้วกด Document flow ต้องเห็น delivery รับคืน เอกสารวัสดุ และใบลดหนี้ครบ

```sapgui
caption: "ใบคืน 2 PC ที่ยังติด billing block จึงรับของได้ แต่ยังออกใบลดหนี้ไม่ได้"
tcode: VA02
title: "Change Returns 60000125: Overview"
menu: [Sales document, Edit, Goto, Extras, Environment, System, Help]
apptb: [Orders]
tabs: [Sales, Item overview, Item detail, Ordering party, Procurement, Shipping]
active: 0
body:
  - rows:
      - [{l: Returns, v: "60000125", w: 11, ro: true}, {l: Net value, v: "2,900.00", w: 13, ro: true, d: THB}]
      - [{l: Sold-To Party, v: "200001", w: 11, ro: true, d: Bangkok Office Mart}]
      - [{l: PO Number, v: PO-2026-0118, w: 16}, {l: PO date, v: "14.12.2026", w: 11}]
      - [{l: Order reason, v: Z01, w: 5, f4: true, d: Damaged in transit, n: 1}, {l: Deliver.Plant, v: "1000", w: 5, f4: true}]
      - [{l: Delivery block, v: "", w: 4, f4: true}, {l: Billing block, v: "08", w: 4, f4: true, d: Check credit memo, n: 2}]
  - group: All items
    body:
      - table:
          cols: [{h: Item, w: 5}, {h: Material, w: 16}, {h: Order Quantity, w: 9, r: true}, {h: Un, w: 4}, {h: Description, w: 20}, {h: ItCa, w: 6}, {h: Plnt, w: 6}, {h: Amount, w: 10, r: true}, {h: Net value, w: 11, r: true}]
          rows:
            - ["10", FG-CABINET-001, {v: "2", n: 3}, PC, Steel cabinet 2 doors, {v: REN, n: 4}, "1000", "1,450.00", "2,900.00"]
status: {k: S, t: ""}
notes:
  - "สาเหตุที่คืน ใช้แยกยอดคืนในรายงานขาย รหัสในรูปเป็นตัวอย่าง บริษัทกำหนดเอง"
  - "ลบค่านี้แล้วบันทึกเพื่อปลด หรือปลดทีละหลายใบที่ `V.23`"
  - "จำนวนที่คืน แก้จาก 10 ที่คัดลอกมาจาก invoice"
  - "Item category ของการคืน schedule line ที่ต่อจากรหัสนี้เป็นตัวกำหนดว่าใช้ `651` หรือ `653`"
```

| ขั้น | Debit | Credit |
|---|---|---|
| รับคืนด้วย `651` | ไม่มีเอกสารบัญชี | |
| โอนด้วย `453` จำนวน 2 PC × 1,000.00 | 1130300 สินค้าสำเร็จรูป 2,000.00 | 5200100 ต้นทุนขาย 2,000.00 |
| ใบลดหนี้ 90003488 | 4100100 รายได้ 2,900.00 และ 2140100 ภาษีขาย 203.00 | 1120100 ลูกหนี้ 3,103.00 |

บัญชีฝั่ง Credit ของ `453` มาจากค่าที่บริษัทตั้งใน `OBYC` ในตัวอย่างตั้งให้ลดต้นทุนขาย ถ้าบริษัทใช้ `653` รายการแถวที่สองจะลงตั้งแต่ตอนรับคืน และไม่มีข้อ 5

## ใบขายหรือ delivery ที่ติดวงเงินเครดิต

ตอนบันทึกใบขาย สร้าง delivery หรือตัดสต็อก ระบบเทียบยอดค้างของลูกค้ารวมกับเอกสารใหม่ กับวงเงินเครดิตที่ฝ่ายการเงินให้ไว้ บริษัทเลือกได้ว่าจะตรวจที่จุดไหนบ้าง ถ้าตั้งเป็น error ใบที่ไม่ผ่านจะบันทึกไม่ได้เลย ถ้าตั้งให้เตือน เอกสารยังบันทึกได้แต่ติดสถานะเครดิตไว้ [@help-7178d086] ECC และ 1605 เก็บสถานะนี้ที่ `VBUK-CMGST` ส่วน S/4HANA มีช่อง CMGST อยู่ใน `VBAK` และ `LIKP` [@help-7178d086] เอกสารที่ติดมีอาการดังนี้

- จำนวนที่ยืนยันในใบขายกลายเป็น 0 ทั้งที่มีของ [@help-082d39ec]
- สร้าง delivery ไม่ได้ ขึ้น `VL 060` "Order blocked for delivery as a result of credit check"
- ถ้าติดที่ delivery จะตัดสต็อกไม่ได้ ขึ้น `V1 183` "Goods issue from delivery not possible due to credit block"

ให้เปิด `VA03` เลือกเมนู Goto > Header > Status ดู Overall credit status ก่อน [@help-ac611d33] ถ้าติดจริง ให้ฝ่ายขายส่งเลขใบขายกับวันที่ลูกค้าขอรับของให้เจ้าหน้าที่เครดิตในฝ่ายการเงินเป็นคนปลด

ใน ECC ปลดตามนี้ [@help-4d6c287e]

1. เปิด `VKM1` (รายการเอกสารที่ติดเครดิต) ใส่ credit control area และ Credit account `200001` แล้วกด Execute ถ้ารู้เลขเอกสารอยู่แล้ว ใช้ `VKM3` สำหรับใบขาย และ `VKM5` สำหรับ delivery
2. ดูในบรรทัดว่ามูลค่าเอกสารเท่าไร ใช้วงเงินไปกี่เปอร์เซ็นต์ และติดเพราะเรื่องอะไร [@help-d9afc653]
3. ถ้าลูกค้าเพิ่งจ่ายเงินหรือเพิ่งได้เพิ่มวงเงิน ให้เลือกบรรทัดแล้วสั่งตรวจใหม่ (Recheck) ก่อน ถ้ายังไม่ผ่านแต่ตัดสินใจให้ส่งของ ให้สั่ง Release แล้วบันทึก ถ้าไม่ให้ส่ง สั่ง Reject ซึ่งเป็นการยกเลิกเอกสารใบนั้น ผลของแต่ละบรรทัดขึ้นในคอลัมน์ซ้ายของรายการ
4. กลับไปดูสถานะใน `VA03` ปลดด้วยคนจะเป็น Released (`D`) ตรวจใหม่แล้วผ่านจะเป็น Approved (`A`) [@help-ab7f7d00] แล้วดูจำนวนที่ยืนยันด้วย ถ้ายังเป็น 0 ให้ตรวจ availability ใหม่ใน `VA02` ก่อนทำ delivery

ใน S/4HANA ระบบสร้างบันทึกชื่อ documented credit decision ให้เอกสารที่ติดทุกใบ เจ้าหน้าที่เครดิตทำงานจากบันทึกนี้ [@help-5cd16abf]

1. ใน SAP GUI เปิด `UKM_MY_DCDS` แล้วเลือก My Documented Credit Decisions จะเห็นใบที่มอบหมายให้คุณ [@help-13d704db] ถ้าใช้ Fiori เปิดแอป Manage Documented Credit Decisions แล้วเลือก My Documents with Credit Block
2. เปิดบันทึกของใบขาย ดูยอดค้างและยอดที่ใช้ตรวจ แล้วกด Recheck ถ้าผ่าน ระบบปลดใบขายและปิดบันทึกให้
3. ถ้าไม่ผ่าน กด Release หรือ Reject พร้อมใส่เหตุผล

`VKM3` ไม่มีใน S/4HANA แล้ว ส่วน `VKM1` กับ `VKM4` ยังใช้ได้เป็นทางสำรองเมื่อบันทึกมีปัญหา [@help-ab7f7d00]

ถ้าใช้ S/4HANA Finance 1605 ให้ถามทีมเครดิตก่อนว่าบริษัทคุมเครดิตแบบไหน [@help-4d4653b0-1605] แบบเดิม (`FD32`) ปลดตามขั้นของ ECC แบบ SAP Credit Management (`UKM_BP`) ก็ปลดที่ `VKM1` ได้ และถ้าระบบสร้าง documented credit decision ไว้ จะปลดจากบันทึกนั้นตามขั้นของ S/4HANA ใน SAP GUI ก็ได้ [@help-4d6c287e] ถ้าพิมพ์ `UKM_MY_DCDS` แล้วไม่เปิด ให้เข้าเมนู Accounting > Financial Supply Chain Management > Credit Management > Documented Credit Decisions

สิทธิ์ปลดใน ECC และ 1605 คุมด้วย authorization object `V_KNKK_FRE` กับ `V_VBUK_FRE` ซึ่ง S/4HANA ไม่ใช้แล้ว [@help-9b299d8b] ส่วน S/4HANA กำหนดเป็นวงเงินได้ว่ายอดเกินเท่าไรต้องมีผู้อนุมัติเพิ่ม รวมแล้วเกี่ยวข้องได้สูงสุดสี่คน [@help-9515a775] ใน S/4HANA ฝ่ายขายเองต้องมีสิทธิ์ดูวงเงิน (`F_UKM_SGMT` activity 03) ถ้าไม่มี ระบบตรวจเครดิตไม่ได้และบล็อกใบขายไว้ก่อน [@help-9b299d8b] ถ้าใบขายของผู้ใช้คนเดียวติดทุกใบ ให้ตรวจสิทธิ์นี้ก่อนตามหาวงเงิน

## ปัญหาที่เจอบ่อย

| ข้อความ | เกิดที่ | สาเหตุที่พบบ่อย | แก้อย่างไร |
|---|---|---|---|
| `V1 382` Material … is not defined for sales org. … | `VA01` | ไม่มีแถว `MVKE` ในช่องทางนี้ | `MM01` extend Sales view |
| `V1 032` Customer … is not defined for sales from … | `VA01` | ลูกค้าไม่มี sales area นี้ | extend ลูกค้าใน `BP` (ECC และ 1605 ใช้ `VD01`) |
| `V1 391` Material … does not exist in plant … | `VA01` | plant ที่เสนอไม่มีข้อมูลวัสดุ | extend plant หรือแก้ plant ในบรรทัด |
| `V1 320` No item category available (Table T184 …) | `VA01` | item category group ไม่เข้าคู่กับ order type | แก้ `MVKE-MTPOS` หรือ `VOV4` |
| `V1 479` Schedule line categ. … cannot be determined | `VA01` | ไม่มีคู่ item category กับ MRP Type นี้ | เพิ่มคู่ใน `VOV5` |
| `V1 212` No pricing procedure could be determined | `VA01` | ลูกค้าไม่มี customer pricing procedure | เติมใน customer master แล้วตรวจคู่ใน `OVKK` |
| `V1 225` Taxes could not be determined correctly | `VA01` | tax classification ว่าง หรือไม่มี condition ภาษี | บทที่ 9 หัวข้อ Tax data |
| `VL 248` No schedule lines due for delivery … | `VL01N` | Selection date เร็วไป หรือใบขายยืนยันได้ 0 | เลื่อน Selection date แล้วดูจำนวนที่ยืนยันใน `VBEP-BMENG` |
| `VL 027` Shipping from shipping point … is not possible | `VL01N` | shipping point ไม่ตรงกับ plant ในใบขาย | ดูแท็บ Shipping ของบรรทัด |
| `VL 412` Material … does not exist in storage location … | `VL02N` | วัสดุไม่ถูกสร้างใน sloc ที่ใส่ | `MMSC` หรือเปลี่ยน sloc |
| `VL 060` Order blocked for delivery as a result of credit check | `VL01N` | ใบขายติดวงเงินเครดิต | ให้เจ้าหน้าที่เครดิตตรวจและปลด |
| `VL 609` Delivery has not yet been put away / picked (completely) | Post Goods Issue | ยังไม่ใส่ Picked qty หรือใส่ไม่ครบ | กรอกให้ครบในแท็บ Picking |
| `VL 605` The batches are not defined for delivery item … | Post Goods Issue | วัสดุคุม batch แต่ไม่ระบุ batch | ใส่ batch ใน `VL02N` ถ้าหยิบหลาย batch ใช้ batch split |
| `VF 066` Goods issue has not been posted for the delivery | `VF01` | ยังไม่ตัดสต็อก | กด Post Goods Issue ใน `VL02N` |
| `VF 096` The material tax classification is missing … | `VF01` | ค่าภาษีวัสดุว่างในใบขาย | แก้ `MLAN` แล้ว update ราคาในใบขาย |
| `VF 051` … error in account determination | หลังบันทึก | `MVKE-KTGRM` หรือ `KNVV-KTGRD` ว่าง | เติมใน `VF02` แล้วปล่อยเข้าบัญชี |
| `VF 305` … Item … has already been completely billed | `VF01` | วางบิลไปแล้ว | เปิด document flow หา invoice ใบเดิม |

ข้อความใน V1, VL และ VF มาจาก repository ของ SAP [@ds-v1; @ds-vl; @ds-vf] ถ้าใบขายสร้าง delivery ไม่ได้โดยไม่มีข้อความชัดเจน ให้ดู log ใน `VL01N` ก่อน แล้วดูว่าหัวใบขายมี Delivery block หรือติดวงเงินเครดิตหรือไม่ วิธีปลดเครดิตอยู่ในหัวข้อก่อนหน้านี้

::: check ทดสอบวัสดุใหม่หนึ่งรอบก่อนเปิดขายจริง
- `VA01` ได้ item category, plant, shipping point และ route ครบโดยไม่พิมพ์เอง
- แท็บ Conditions มีราคา ภาษี และ VPRS เท่ากับต้นทุนใน Accounting 1
- `MD04` เห็นความต้องการของใบขายทดสอบ
- Post Goods Issue ลงบัญชีต้นทุนขายกับสินค้าคงเหลือถูกตัว
- `VF03` ปุ่ม Accounting เปิดเอกสารบัญชีได้ และรายได้ลงบัญชีที่ตั้งใจ
:::
