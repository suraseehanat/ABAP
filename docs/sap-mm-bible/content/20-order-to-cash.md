# SD: จากใบสั่งขายถึงใบแจ้งหนี้

ลูกค้า 200001 Bangkok Office Mart สั่ง FG-CABINET-001 จำนวน 10 PC บทนี้เดินตามใบสั่งขายใบเดียวตั้งแต่ตั้งราคาจนรับเงิน แล้วชี้ว่าแต่ละขั้นหยิบฟิลด์ไหนจาก material master ไปใช้ คนที่ดูแล master data จะได้เห็นว่าช่องที่กรอกผิดในบทที่ 9 ไปหยุดงานใครและหยุดตรงไหน

เลขบัญชี ราคา และเลขเอกสารในบทนี้เป็นตัวอย่างทั้งหมด ใบสั่งขาย 12358 เป็นการขายจากสต็อกที่มีอยู่ คนละใบกับใบสั่งขาย 12345 จำนวน 100 PC ที่ใช้เล่าเรื่องในบทอื่น เลข delivery และ invoice จึงเป็นคนละชุด บัญชีที่เพิ่มจากบทอื่นคือลูกหนี้ 1120100, รายได้ 4100100 และภาษีขาย 2140100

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
| ตั้งราคา | `VK11` | `MVKE-KONDM`, `MVKE-PMATN`, หน่วยขาย | condition record ยังไม่ลงบัญชี |
| สั่งขาย | `VA01` | Sales view ทั้งชุด, `MARC-DISMM`, `MARC-MTVFP`, `MARC-STRGR` | ความต้องการเข้า MRP |
| ส่งของ | `VL01N` / `VL02N` | น้ำหนัก, `MARC-LADGR`, `MARA-RAUBE`, batch, serial | เอกสารส่งของ ยังไม่ตัดสต็อก |
| ตัดสต็อก | `VL02N` ปุ่ม Post Goods Issue | `MBEW-BKLAS`, ราคาต้นทุน | สต็อกลด ลงต้นทุนขาย |
| วางบิล | `VF01` | `MVKE-KTGRM`, tax classification ที่ก๊อปมาตอนสั่งขาย | ตั้งลูกหนี้ รับรู้รายได้และภาษีขาย |

## ตั้งราคาที่ VK11

ระบบหาราคาเองได้เมื่อมี condition record ของแต่ละ condition type ที่ต้องใช้อยู่แล้ว [@help-d18dc953] ราคาขายต่อหน่วยในระบบมาตรฐานเดิมคือ `PR00` ส่วนเอกสาร S/4HANA รุ่นใหม่ใช้ PPR0 [@help-bbf7b6ce] ให้ดูจาก pricing procedure ของใบขายจริง ใส่ condition type แล้วเลือก key combination แบบ Material with release status ข้อมูลจะลงตาราง `A304` ซึ่งมี key เป็น Sales Org, Distribution Channel และวัสดุ [@ds-a304]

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
  - "ราคาผูกกับช่องทาง ถ้าขายช่องทาง 20 ต้องมีอีกแถว เว้นแต่ตั้งช่องทางอ้างอิงของราคาไว้"
  - "เก็บที่ `KONP-KBETR` ราคานี้ยังไม่รวม VAT"
  - "ปรับราคาให้สร้างแถวใหม่ที่เริ่มวันใหม่ ระบบตัดช่วงเก่าให้เอง อย่าพิมพ์ทับราคาเดิม"
```

ถ้าบันทึกช่วงวันที่ชนกับของเดิมทั้งช่วง ระบบถามก่อนลบหรือปรับ ส่วนภาษีมี condition record แยก (`MWST` ในระบบมาตรฐาน) ใช้คู่ tax classification ของลูกค้ากับวัสดุ วิธีตรวจอยู่ในบทที่ 9

## VA01: ใบสั่งขาย

หน้าแรกใส่ Order Type `OR`, Sales Org 1000, Distribution Channel 10, Division 00 แล้วกด Enter จอ Overview ต้องการแค่ลูกค้า เลข PO ของลูกค้า วันที่ขอรับ วัสดุ และจำนวน ที่เหลือระบบเติมให้

```sapgui
caption: ใบสั่งขาย 10 PC กรอกลูกค้า เลข PO วันที่ วัสดุ และจำนวน ที่เหลือมาจาก master data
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
  - "ผู้สั่ง ระบบดึง ship-to, payer, เงื่อนไขชำระเงิน และกลุ่มภาษีของลูกค้ามา"
  - "วันที่ลูกค้าขอรับ ใช้เป็นจุดตั้งต้นคำนวณวันส่ง"
  - "`VBAP-MATNR` ถ้าไม่มี Sales view หยุดตรงนี้ด้วย `V1 382`"
  - "Item category `VBAP-PSTYV` ระบบหาให้ เปลี่ยนเองได้เฉพาะตัวที่ customizing อนุญาต"
  - "Plant `VBAP-WERKS` มาจาก info record, ลูกค้า หรือวัสดุ ตามลำดับในบทที่ 9"
```

พอกด Enter หลังใส่วัสดุ ระบบทำงานต่อกันหลายขั้นในครั้งเดียว ลำดับนี้ช่วยเดาได้ว่าติดที่ขั้นไหน

1. อ่าน `MVKE` ของ sales area ที่ใช้จริง ตรวจสถานะขายและ Min. order qty
2. หา item category
3. หา plant, shipping point และ route
4. หา schedule line category แล้วตรวจ availability check
5. คิดราคา ส่วนลด ภาษี และต้นทุน
6. ตรวจความครบของข้อมูล (incompletion log)

ค่าจาก material master ถูกก๊อปลง `VBAP` ตอนนี้ แก้ master ทีหลังไม่ทำให้ใบเดิมเปลี่ยนตาม

### ตัวที่ระบบหาให้เอง

การหาแต่ละตัวใช้กุญแจหลายดอกจากหลายแหล่ง material master เป็นแค่หนึ่งในนั้น แผนภาพนี้ใช้ค่าจริงของ FG-CABINET-001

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

**Item category** หาจากสี่กุญแจ คือ sales document type, item category group, item usage และ item category ของบรรทัดแม่ [@help-dc89c953] เก็บที่ตาราง `T184` [@ds-t184] บรรทัดปกติ usage กับบรรทัดแม่ว่างไว้ OR + NORM จึงได้ TAN ถ้าเป็น free goods ที่ห้อยอยู่ใต้ TAN จะได้ TANN และราคาเป็นศูนย์ [@help-c864b653] ถ้าคู่นี้ไม่มีในตาราง จะเจอ `V1 320` พร้อมค่ากุญแจทั้งสี่ในวงเล็บ อ่านสี่ค่านั้นแล้วเปิด `VOV4` เทียบได้เลย [@ds-v1]

**Schedule line category** หาจาก item category กับ MRP type ของวัสดุ [@help-cb64b653] เก็บที่ `TVEPZ` [@ds-tvepz] ดูที่ `VOV5` TAN กับ PD ได้ CP ซึ่งส่งความต้องการเข้า MRP และตรวจสต็อก ส่วน CN ไม่ทำทั้งสองอย่าง [@help-cb64b653] ตัวนี้ยังถือ movement type `601` ที่จะใช้ตอนตัดสต็อกด้วย (`TVEP-BWART`) ฝ่ายวางแผนเปลี่ยน MRP type จาก PD เป็น ND ครั้งเดียว ใบขายใหม่ก็ได้หมวดอื่นตามคู่ TAN กับ ND ใน `VOV5` ถ้าหมวดนั้นไม่ส่งความต้องการ MRP จะไม่เห็นใบขายใหม่อีก

::: note T184L ไม่ใช่ตารางของ schedule line
ชื่อคล้ายกันจนจำสลับกันบ่อย `T184L` ใช้หา item category ของ **delivery** จาก delivery type, item category group, usage และบรรทัดแม่ [@help-df89c953; @ds-t184l] ตั้งที่ `0184` ใช้มากกับบรรทัดบรรจุภัณฑ์ที่เพิ่มเข้ามาตอนทำ delivery
:::

**Shipping point** หาจาก shipping condition ของลูกค้า, loading group ของวัสดุ และ plant [@help-8fd7e5ec] ส่วน **route** หาจากประเทศและโซนของ shipping point, shipping condition, transportation group และโซนปลายทางของ ship-to [@help-601bbf53] ตอนทำ delivery ระบบหา route ใหม่โดยเพิ่มกลุ่มน้ำหนักได้ [@help-601bbf53]

### Availability check: ยืนยันวันไหนได้

จอ Availability check จะขึ้นเมื่อยืนยันตามวันที่ขอไม่ได้ครบ ระบบนับสต็อกและรายการรับจ่ายตามขอบเขตที่ตั้งไว้สำหรับ checking group ของวัสดุ (`MARC-MTVFP`) กับ checking rule ของใบขาย [@help-3c7bbb53] ถ้า requirements class ปิดการตรวจไว้ schedule line category เปิดเองไม่ได้ [@help-3c7bbb53]

ใบขาย 12358 มีของพอจึงยืนยันครบโดยไม่ขึ้นจอนี้ ลองสมมติอีกแบบว่าของไม่พอ FG01 เหลือ 15 PC และมีใบขายเดิมยืนยันไปแล้ว 10 PC (ตารางไม่แสดงใบสั่งขาย 12345 กับใบสั่งผลิตของใบนั้น)

| วันที่ | รายการใน `MD04` | จำนวน | เหลือสัญญาได้ (ATP) |
|---|---|---|---|
| 14.12.2026 | Stock | 15 | 5 |
| 18.12.2026 | ใบขายเดิม | -10 | |
| 23.12.2026 | Production order 1000794 | +10 | 15 |

ใบขายใหม่ขอ 10 PC วันที่ 21.12.2026 ระบบเสนอสามทาง ส่ง 5 PC ตามวันที่ขอแล้วจบ, รอส่งครบ 10 PC หลังรับของจากการผลิตวันที่ 23.12, หรือแบ่งส่งสองรอบ รอบละ 5 PC ผลที่เลือกเก็บเป็นบรรทัดใน `VBEP` ฟิลด์ `VBEP-BMENG` คือจำนวนที่ยืนยัน

วันที่ใช้ตรวจสต็อกไม่ใช่วันที่ลูกค้าขอ ระบบถอยจากวันที่ขอตามเวลาเดินทางของ route และเวลาหยิบกับขึ้นของ จนได้ material availability date (`VBEP-MBDAT`) [@help-303ebda8] เวลาเดินทาง 2 วันกับเตรียมของ 1 วัน หมายความว่าของต้องพร้อมวันที่ 18 ไม่ใช่วันที่ 21 (ตัวอย่างนับวันปฏิทิน ระบบจริงข้ามวันหยุดตามปฏิทินของ shipping point)

::: case ยืนยันไม่ได้ทั้งที่ `MMBE` มีของ
ไล่ตามนี้ ของอยู่คนละ plant กับบรรทัดใบขาย, ของติด quality inspection หรือ blocked ซึ่งขอบเขตการตรวจอาจไม่นับ, หรือถูกใบขายอื่นจองไปแล้ว `CO09` แสดงยอด ATP ที่ใบขายเห็นจริง ใช้จอนี้คุยกันแทน `MMBE`
:::

พอบันทึก ความต้องการ 10 PC ถูกส่งไปที่ MRP แยกรายใบเก็บใน `VBBE` เห็นเป็นบรรทัดของใบขายใน `MD04` วัสดุนี้ใช้ strategy group 40 ใบขายจึงไปหักกับแผนผลิตล่วงหน้า (planned independent requirements) ก่อน ส่วนที่เกินแผนจะทำให้ MRP เสนอผลิตเพิ่ม [@help-3923bf53] รายละเอียดอยู่บทที่ 19

### ราคาในใบขาย

ดับเบิลคลิกบรรทัด 10 แล้วเปิดแท็บ Conditions จอนี้บอกที่มาของทุกบาท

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
  - "มาจาก `VK11` ไม่มีแถวนี้แปลว่าไม่มีราคาของช่องทางนี้ในวันที่ใช้คิดราคา"
  - "มาจากคู่ tax classification ลูกค้ากับวัสดุ"
  - "ต้นทุนจาก `MBEW` เป็นค่าสถิติ ไม่เรียกเก็บจากลูกค้า คนทั่วไปอาจไม่มีสิทธิ์เห็น"
```

ราคาขาดหรือช่องบังคับขาด ใบขายยังบันทึกได้แต่ค้างใน incompletion log เอกสารที่ค้างอาจทำ delivery ไม่ได้ `VL 096` หรือออก invoice ไม่ได้ `VF 069` ขึ้นกับกลุ่มสถานะที่ตั้งไว้ ใช้ `V.02` ไล่ดูทุกเช้า บันทึกสำเร็จจะเห็นข้อความรูปแบบ `V1 311` คือ "Standard Order 12358 has been saved" [@ds-v1]

## VL01N และ VL02N: หยิบของและตัดสต็อก

ทำ delivery ทีละใบด้วย `VL01N` ใส่ shipping point, วันที่ และเลขใบขาย หรือทำเป็นชุดจากรายการถึงกำหนดด้วย `VL10A` ระบบดึงเฉพาะ schedule line ที่ยืนยันจำนวนแล้วและถึงวันส่ง delivery ใบหนึ่งมี shipping point เดียวและเปลี่ยนภายหลังไม่ได้ [@help-5d1bbf53] ใบขายที่สองบรรทัดได้ shipping point ต่างกันจึงแตกเป็นสอง delivery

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
  - "สถานะหยิบรวม A ยังไม่เริ่ม, B บางส่วน, C ครบ"
  - "`LIPS-LGORT` ที่หยิบของ ว่างอยู่จะตัดสต็อกไม่ได้ `VL 604`"
  - "`LIPS-LFIMG` จำนวนที่จะส่ง ลดได้ ส่วนที่เหลือรอ delivery ใบถัดไป"
  - "จำนวนที่หยิบจริง ต้องเท่ากับ Deliv. qty เมื่อบรรทัดต้องหยิบ"
  - "กดแล้วสต็อกลดและลงบัญชีทันที"
```

ช่อง SLoc ระบบเสนอให้ได้จาก shipping point, plant และ storage condition ของวัสดุ [@help-961bbf53] ตัวหลังคือ `MARA-RAUBE` ในแท็บ Plant data / Storage 1 ถ้าไม่ได้ตั้งไว้ คนหยิบต้องใส่เอง คลังที่ใช้ WM หรือ EWM จะรับจำนวนหยิบจากคลังแทนการคีย์ อยู่บทที่ 21

### Post Goods Issue ทำอะไรบ้าง

- สต็อกใน FG01 ลด 10 PC ด้วย movement type `601`
- มูลค่าย้ายออกจากบัญชีสินค้าคงเหลือ
- ความต้องการของใบขายหายไปจาก `MD04`
- สถานะ serial number เปลี่ยน และ document flow มีบรรทัดใหม่

สี่ข้อนี้เป็นไปตามเอกสาร SAP ซึ่งระบุด้วยว่าข้อมูลในเอกสารตัดสต็อกมาจาก delivery ทั้งหมด แก้ตรงนั้นไม่ได้ ต้องแก้ที่ delivery [@help-cb1fbf53]

| บัญชี | Transaction key | Debit | Credit |
|---|---|---|---|
| 5200100 ต้นทุนขาย | GBB-VAX | 10,000.00 | |
| 1130300 สินค้าสำเร็จรูป | BSX | | 10,000.00 |

มูลค่ามาจากราคาต้นทุนใน Accounting 1 คือ 10 PC คูณ 1,000.00 ไม่เกี่ยวกับราคาขาย บัญชีฝั่งต้นทุนใช้ general modification `VAX` เมื่อบรรทัดใบขายไม่ได้เป็นตัวรับต้นทุน และใช้ `VAY` เมื่อบรรทัดรับต้นทุนและรายได้เอง เช่น make-to-order บางแบบ [@help-e5cbd853; @help-1e20ba53] ทั้งสองตัวตั้งที่ `OBYC` (บทที่ 18)

ตัดสต็อกผิดให้ยกเลิกด้วย `VL09` [@help-9c0e2579] ระบบกลับรายการแล้วคืนสถานะ delivery ให้แก้ต่อได้ อย่ากลับรายการจากเอกสารวัสดุโดยตรง (`MIGO` หรือ `MBST` ใน ECC) เพราะสถานะฝั่งขายจะไม่ตามกัน

::: s4 แยกต้นทุนขายตามองค์ประกอบ
ต้นทุนขายลงบัญชีเดียวตาม account determination เป็นค่าเริ่มต้น S/4HANA แตกยอดนี้เป็นหลายบัญชีตาม cost component เช่น วัตถุดิบ ค่าแรง ได้ ด้วย cost splitting profile ที่ผูกกับ company code [@help-2dd0c754] ตู้ใบนี้จึงเห็นได้ว่า 1,000 บาทเป็นเหล็กเท่าไร
:::

## VF01: ใบแจ้งหนี้

บรรทัด TAN วางบิลจาก delivery จึงต้องตัดสต็อกก่อน ถ้ายัง จะเจอ `VF 066` [@ds-vf] จำนวนที่วางบิลคือจำนวนส่งลบส่วนที่วางบิลไปแล้ว [@help-e56fb653] ฝ่ายบัญชีที่ออกบิลวันละหลายใบใช้ `VF04` ดึงรายการค้างทั้งหมดมาทำพร้อมกัน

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
  - "เว้นว่าง ระบบใช้ billing type จาก customizing ของใบขาย OR คือ F2 (`TVAK-FKARV`)"
  - "`VBRK-FKDAT` วันที่ลงบัญชีและวันเริ่มนับเครดิต งวดต้องเปิดอยู่"
  - "ใส่เลข delivery ไม่ใช่เลขใบขาย ถ้าใส่ 12358 มักเจอว่าไม่เกี่ยวกับการวางบิล เช่น `VF 016`"
```

Billing type ที่ใช้บ่อยคือ F2 จาก delivery, F1 จากใบขาย, F5 และ F8 เป็น pro forma, G2 ลดหนี้, L2 เพิ่มหนี้, RE ลดหนี้จากการคืนของ และ S1 ยกเลิก invoice [@help-d96fb653] พอบันทึก ระบบส่งข้อมูลเข้า FI ทันที เว้นแต่ตั้ง posting block ไว้ [@help-7269b753]

| บัญชี | มาจาก | Debit | Credit |
|---|---|---|---|
| 1120100 ลูกหนี้ 200001 | reconciliation account ใน customer master | 15,515.00 | |
| 4100100 รายได้ขายสินค้า | `VKOA` account key ERL | | 14,500.00 |
| 2140100 ภาษีขาย 7% | tax code ใน condition ภาษี | | 1,015.00 |

กำไรขั้นต้นของออเดอร์นี้ 14,500 ลบ 10,000 เท่ากับ 4,500 บาท ถ้าตัดสต็อกวันที่ 31 แต่ออก invoice วันที่ 1 ของเดือนถัดไป ต้นทุนกับรายได้จะอยู่คนละงวด บัญชีจึงไล่ `VF04` ก่อนปิดงวดทุกครั้ง

### หาบัญชีรายได้: VKOA

การหาบัญชีใช้ chart of accounts, Sales Org, กลุ่มบัญชีของลูกค้า (`KNVV-KTGRD`), กลุ่มบัญชีของวัสดุ (`MVKE-KTGRM`) และ account key จาก pricing procedure [@help-a270b653] ระบบไล่จากตารางที่เจาะจงที่สุดไปหากว้างที่สุด เจอแล้วหยุด ลำดับมาตรฐานเป็นดังนี้ [@help-68d8c353]

| ตาราง | กุญแจ (นอกจาก chart of accounts และ Sales Org) |
|---|---|
| `C001` | กลุ่มลูกค้า + กลุ่มวัสดุ + account key [@ds-c001] |
| `C002` | กลุ่มลูกค้า + account key |
| `C003` | กลุ่มวัสดุ + account key |
| `C005` | account key |
| `C004` | ไม่มีกุญแจเพิ่ม ใช้บัญชีเดียวทั้ง Sales Org |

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
  - "condition type สำหรับหาบัญชี ใช้ KOFK แทนเมื่อบรรทัดผูกกับ CO object"
  - "กลุ่มลูกค้า 01 ในประเทศ `C001-KTGRD`"
  - "กลุ่มวัสดุ 01 สินค้าซื้อมาขายไป, 03 สินค้าสำเร็จรูป `C001-KTGRM`"
  - "ERL รายได้, ERS ส่วนลด ผูกกับ condition type ใน pricing procedure"
  - "บัญชีตั้งพัก ใช้กับเงินคืนตามยอด (rebate)"
```

ถ้าหาไม่เจอ invoice ถูกบันทึกแต่ค้างด้วย `VF 051` "Document & saved (error in account determination)" [@ds-vf] เปิด `VF03` แล้วใช้ Environment > Account determination analysis > Revenue accounts ดูว่าระบบลองกุญแจชุดไหนแล้วพลาด สาเหตุหลักคือกลุ่มบัญชีของลูกค้าหรือของวัสดุว่าง [@help-a570b653] เติมกลุ่มใน invoice แล้วกดปล่อยเข้าบัญชีได้โดยไม่ต้องยกเลิก [@help-a570b653] จากนั้นกลับไปแก้ `MVKE-KTGRM` ไม่อย่างนั้นใบหน้าจะพลาดอีก ใช้ `VFX3` ดูใบที่ค้างทั้งหมด

### ส่งต่อให้บัญชีลูกหนี้

SD จบตรงนี้ ลูกค้าโอน 15,515.00 บาท ฝ่ายการเงินลง `F-28` เลือก invoice 90003471 แล้วล้างลูกหนี้ ดูยอดค้างที่ `FBL5N` เงื่อนไขชำระเงินกับ Cash discount ที่ติ๊กไว้ใน Sales: sales org. 1 มีผลตรงนี้ เพราะเป็นตัวกำหนดว่าส่วนลดจ่ายเร็วคิดจากยอดใด

## อ่านทั้งสายจาก document flow

เปิดจากเอกสารใบไหนก็ได้ในสาย (`VA03`, `VL03N`, `VF03`) แล้วกดปุ่ม Document flow เป็นจอแรกที่ควรเปิดเมื่อมีคนถามว่าออเดอร์นี้ถึงไหนแล้ว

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
  - "เอกสารวัสดุ 601 ไม่มีบรรทัดนี้แปลว่ายังไม่ตัดสต็อก"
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
- `VBFA` ดีเมื่อไม่รู้ว่าถัดไปเป็นเอกสารอะไร ใช้ `VBFA-VBTYP_N` แยก เช่น J delivery, R เอกสารวัสดุ, M invoice, N ยกเลิก invoice [@ds-vbtyp]
- เงื่อนไขราคาของเอกสารต่อด้วย `VBAK-KNUMV` หรือ `VBRK-KNUMV` ของฝั่งใครฝั่งมัน
- บรรทัด batch split ใน `LIPS` ใช้เลข item ใหม่ และชี้กลับด้วย `LIPS-UECHA` รวมยอดซ้ำง่าย
:::

::: s4 ตาราง SD ที่เปลี่ยนใน S/4HANA
- สถานะเอกสารที่ ECC เก็บใน `VBUK` (header) กับ `VBUP` (item) ย้ายไปอยู่ในตารางเอกสารเอง เช่น `VBAK`, `VBAP`, `LIKP`, `LIPS` โปรแกรมเดิมที่ join `VBUK` เพื่อดูสถานะต้องแก้
- เงื่อนไขราคาของใบขายและ invoice ที่ ECC เก็บใน `KONV` ใช้ตาราง `PRCD_ELEMENTS` แทน [@help-b0998b9d] ใบสั่งซื้อก็ใช้ตารางเดียวกัน [@help-1d6f6bea] ส่วน condition record จาก `VK11` ยังอยู่ใน `KONH` และ `KONP` [@help-bc563053]
- อ่านผ่าน CDS view เช่น `I_SALESDOCUMENT`, `I_DELIVERYDOCUMENT`, `I_BILLINGDOCUMENTBASIC` ทนกว่าการอ่านตารางตรง
:::

## รูปแบบการขายที่เปลี่ยนเส้นทาง

ทุกแบบข้างล่างเริ่มจากช่องใน material master ช่องเดียวหรือสองช่อง

| แบบ | ตั้งใน material master | Item category | ตัดสต็อก | วางบิลจาก |
|---|---|---|---|---|
| ขายจากสต็อก | NORM, strategy group 40 | TAN | `601` | delivery |
| ผลิตตามสั่ง | strategy group 20 หรือกลุ่ม 0001 | TAN หรือ TAK | `601` จากสต็อกของใบขาย | delivery |
| Third-party | BANS | TAS | ไม่มี | จำนวนที่ vendor วางบิล |
| คืนของ | ไม่ต้องตั้ง | REN | `651` หรือ `653` รับกลับ | ใบคืน |

### ผลิตตามสั่ง (make-to-order)

ตัวเปลี่ยนเส้นทางจริงคือ requirements type ที่ได้จาก strategy group ใน MRP 3 ไม่ใช่ item category อย่างเดียว ตัวอย่างของ SAP สำหรับ strategy 20 ยังใช้กลุ่ม NORM ได้ TAN และ CP เหมือนเดิม แต่ requirements type เป็น KE [@help-4424bf53] ผลที่ต่างคือ

- `MD04` แยกส่วนของแต่ละใบขายออกจากสต็อกรวม ของที่ผลิตเสร็จเข้าส่วนของใบขายนั้น [@help-4424bf53]
- สต็อกเป็น special stock `E` ผูกกับเลขใบขายและบรรทัด ใบขายอื่นหยิบไปใช้ไม่ได้จนกว่าจะโอน [@help-3c66b653]
- ตรวจสต็อกตอนทำ delivery กับสต็อกของใบขายนั้นเท่านั้น [@help-2766b653]

วัสดุที่ลูกค้าเลือกขนาด สี หรือจำนวนชั้นเองใช้ Material Type `KMAT` กับ strategy 25 ซึ่งให้ requirements type KEK [@help-9c22bf53] และกลุ่ม 0002 ใบขายจะเปิดจอให้เลือก characteristic ก่อนคิดราคา ต้องมี class และ configuration profile ครบ (บทที่ 6)

### Third-party: vendor ส่งถึงลูกค้า

ใส่ BANS ที่ Item category group วัสดุตัวนั้นจะได้ TAS ทุกครั้ง พอบันทึกใบขาย ระบบสร้าง purchase requisition ให้เอง หนึ่งบรรทัด PR ต่อหนึ่ง schedule line [@help-6f66b653] จากนั้นเดินตามบทที่ 16 โดยที่อยู่ส่งใน PO เป็นของลูกค้า ของไม่ผ่านคลังเราจึงไม่มี delivery และไม่มี `601`

TAS ในระบบมาตรฐานวางบิลลูกค้าได้หลังจาก vendor วางบิลมาแล้ว และได้เท่าจำนวนที่ vendor วางบิล [@help-8466b653] ถ้า `VF01` บอก `VF 147` "No open billing quantity has been determined" ให้ถามบัญชีเจ้าหนี้ก่อนว่า `MIRO` ลงหรือยัง สินค้าที่ปกติขายจากสต็อกแต่นาน ๆ ครั้งให้ vendor ส่ง ไม่ต้องแก้ master เปลี่ยน TAN เป็น TAS ที่บรรทัดใบขายได้ [@help-6f66b653]

### คืนของ

ลูกค้าคืน 2 PC เปิด `VA01` ด้วย order type `RE` อ้างอิง invoice 90003471 ใส่ Order reason แล้วทำ returns delivery ของที่กลับเข้ามาไปอยู่กองไหน ขึ้นกับ movement type ใน schedule line category [@help-1864bd53]

| Movement | เข้ากอง | ลงบัญชีตอนรับ |
|---|---|---|
| `651` | Blocked stock returns ไม่มีมูลค่า | ไม่ลง ลงตอนโอนเข้า unrestricted ด้วย `453` |
| `653` | Unrestricted | ลงทันที กลับด้านกับ `601` |
| `655` | Quality inspection | ลงทันที |
| `657` | Blocked | ลงทันที |

`651` ปลอดภัยที่สุดเพราะของที่ยังไม่ตรวจไม่ไปโผล่เป็นสต็อกพร้อมขาย จากนั้นออกใบลดหนี้ billing type RE ระบบมาตรฐานตั้ง billing block 08 (check credit memo) ให้ใบคืน RE [@help-ad65b653] ให้หัวหน้าขายปลดก่อนที่ `V.23` หรือในใบคืน ถ้าไม่ปลดจะเจอ `VF 064`

## ปัญหาที่เจอบ่อย

| ข้อความ | เกิดที่ | สาเหตุที่พบบ่อย | แก้อย่างไร |
|---|---|---|---|
| `V1 382` Material … is not defined for sales org. … | `VA01` | ไม่มีแถว `MVKE` ในช่องทางนี้ | `MM01` extend Sales view |
| `V1 032` Customer … is not defined for sales from … | `VA01` | ลูกค้าไม่มี sales area นี้ | extend ลูกค้าใน `BP` (ECC ใช้ `VD01`) |
| `V1 391` Material … does not exist in plant … | `VA01` | plant ที่เสนอไม่มีข้อมูลวัสดุ | extend plant หรือแก้ plant ในบรรทัด |
| `V1 320` No item category available (Table T184 …) | `VA01` | item category group ไม่เข้าคู่กับ order type | แก้ `MVKE-MTPOS` หรือ `VOV4` |
| `V1 479` Schedule line categ. … cannot be determined | `VA01` | ไม่มีคู่ item category กับ MRP type | `VOV5` |
| `V1 212` No pricing procedure could be determined | `VA01` | ลูกค้าไม่มี customer pricing procedure | customer master, `OVKK` |
| `V1 225` Taxes could not be determined correctly | `VA01` | tax classification ว่าง หรือไม่มี condition ภาษี | บทที่ 9 หัวข้อ Tax data |
| `VL 248` No schedule lines due for delivery … | `VL01N` | วันที่เลือกเร็วไป หรือยืนยันได้ 0 | ดู `VBEP-BMENG` เลื่อนวันที่เลือก |
| `VL 027` Shipping from shipping point … is not possible | `VL01N` | shipping point ไม่ตรงกับ plant ในใบขาย | ดูแท็บ Shipping ของบรรทัด |
| `VL 412` Material … does not exist in storage location … | `VL02N` | วัสดุไม่ถูกสร้างใน sloc ที่ใส่ | `MMSC` หรือเปลี่ยน sloc |
| `VL 609` Delivery has not yet been put away / picked (completely) | Post Goods Issue | ยังไม่ใส่ Picked qty หรือใส่ไม่ครบ | แท็บ Picking |
| `VL 605` The batches are not defined for delivery item … | Post Goods Issue | วัสดุคุม batch แต่ไม่ระบุ batch | batch split ใน `VL02N` |
| `VF 066` Goods issue has not been posted for the delivery | `VF01` | ยังไม่ตัดสต็อก | `VL02N` Post Goods Issue |
| `VF 096` The material tax classification is missing … | `VF01` | ค่าภาษีวัสดุว่างในใบขาย | แก้ `MLAN` แล้ว update ราคาในใบขาย |
| `VF 051` … error in account determination | หลังบันทึก | `MVKE-KTGRM` หรือ `KNVV-KTGRD` ว่าง | `VF02` เติมแล้วปล่อยเข้าบัญชี |
| `VF 305` … Item … has already been completely billed | `VF01` | วางบิลไปแล้ว | ดู document flow |

ข้อความใน V1, VL และ VF มาจาก repository ของ SAP [@ds-v1; @ds-vl; @ds-vf] ถ้าใบขายสร้าง delivery ไม่ได้โดยไม่มีข้อความชัดเจน ให้ดู log ใน `VL01N` ก่อน แล้วเช็ก Delivery block ในหัวใบขายกับการบล็อกเครดิต ECC ดูใบขายที่ติดเครดิตด้วย `VKM3` ส่วน S/4HANA ไม่มี `VKM3` แล้ว ให้ใช้ Documented Credit Decisions (`UKM_MY_DCDS`) หรือ `VKM1` แทน [@help-ab7f7d00]

::: check ทดสอบวัสดุใหม่หนึ่งรอบก่อนเปิดขายจริง
- `VA01` ได้ item category, plant, shipping point และ route ครบโดยไม่พิมพ์เอง
- แท็บ Conditions มีราคา ภาษี และ VPRS เท่ากับต้นทุนใน Accounting 1
- `MD04` เห็นความต้องการของใบขายทดสอบ
- Post Goods Issue ลงบัญชีต้นทุนขายกับสินค้าคงเหลือถูกตัว
- `VF03` ปุ่ม Accounting เปิดเอกสารบัญชีได้ และรายได้ลงบัญชีที่ตั้งใจ
:::
