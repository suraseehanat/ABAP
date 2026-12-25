# MRP 1 ถึง 4, Forecasting และ Work Scheduling

MRP (Material Requirements Planning) คือโปรแกรมที่คำนวณว่าวัสดุแต่ละตัวจะขาดเมื่อไร ต้องเติมเท่าไร เริ่มสั่งวันไหน และเติมจากที่ไหน ช่องใน view กลุ่มนี้คือค่าที่โปรแกรมเอาไปคิด ถ้ากรอกผิดช่องเดียว MRP ยังรันผ่านโดยไม่มี error แต่จะเสนอซื้อผิดจำนวนหรือผิดวัน กว่าจะรู้ก็ตอนของขาดหน้าไลน์หรือของล้นคลัง

เปิด view กลุ่มนี้จาก `MM01` หรือ `MM02` และต้องใส่ Plant เสมอ บทนี้อธิบายทีละช่องว่าระบบเอาค่าไปคิดอย่างไร หลังบันทึกวัสดุ ค่าจะมีผลเมื่อรัน MRP รอบถัดไป และดูผลได้ใน `MD04` (จอสต็อกเทียบกับความต้องการ) ส่วนวิธีรัน MRP และการแปลงแผนเป็นใบสั่งผลิตอยู่ในบทที่ 19

## เข้าใจวิธีคิดของ MRP ก่อนกรอก

MRP คิดสามขั้น

1. หาจำนวนที่ขาด โดยเอาสต็อกใน plant บวกของที่กำลังจะเข้า แล้วลบความต้องการทั้งหมด [@help-3138698562] ถ้าผลติดลบแปลว่าขาด และวันของความต้องการรายการนั้นคือวันที่ต้องมีของ [@help-46abce53]
2. ปรับจำนวนที่ขาดให้เป็นจำนวนที่จะสั่งจริง ตามกติกาที่ตั้งไว้ใน Lot size
3. ย้อนวันจากวันที่ต้องมีของ เพื่อหาว่าต้องเริ่มสั่งวันไหน

```flow
caption: MRP ของ RM-STEEL-001 ที่ต้องใช้ 1,200 KG วันที่ 21.12.2026 ขาด 200 KG แต่เสนอซื้อ 500 KG เพราะปัดตาม lot
nodes:
  - {id: st, at: [0, 0], t: สต็อกใน plant, s: "MARD 1,000 KG", k: table}
  - {id: rc, at: [0, 1], t: ของที่จะเข้า, s: "PO, PR, order = 0", k: doc}
  - {id: rq, at: [0, 2], t: ความต้องการ, s: "PIR, SO, BOM 1,200", k: pp}
  - {id: net, at: [1, 1], t: Net requirements, s: "1,000 − 1,200 KG", k: sap}
  - {id: ss, at: [1, 0], t: Safety stock, s: "EISBE กันออกก่อน = 0", k: warn}
  - {id: lot, at: [2, 1], t: Lot size, s: "EX 200 ปัดด้วย 500", k: sap}
  - {id: sch, at: [3, 1], t: Scheduling, s: "ย้อน GR 1, PDT 14", k: sap}
  - {id: pr, at: [3, 2], t: ข้อเสนอซื้อ, s: "500 KG ของถึง 18.12", k: start}
edges:
  - [st, net]
  - [rc, net]
  - [rq, net]
  - [ss, net]
  - [net, lot, ขาด 200]
  - [lot, sch, 500 KG]
  - [sch, pr]
```

ในรูป PIR คือแผนขายที่กรอกไว้ล่วงหน้า SO คือใบขาย และ BOM คือชิ้นส่วนที่ต้องใช้ตามสูตรการผลิต ส่วน GR คือเวลาตรวจรับ และ PDT (Planned Delivery Time) คือเวลารอผู้ขายส่ง

สต็อกที่ MRP นับว่ามีใช้ คือ unrestricted กับ quality inspection รวมถึงของ consignment ในสองสถานะนี้ ส่วน transfer, blocked และ restricted จะนับหรือไม่ขึ้นกับ customizing [@help-55fcbe53] ถ้า `MD04` แสดงว่ามีของแต่คลังหยิบไม่ได้ ให้ดูก่อนว่าของนั้นยังอยู่ในสถานะ quality inspection หรือไม่

## MRP 1: วางแผนด้วยวิธีไหน และสั่งครั้งละเท่าไร

ข้อมูล MRP เก็บแยกตาม plant [@help-f514c453] เหล็กตัวเดียวกันจึงใช้ MRP Type คนละแบบได้ใน plant 1000 กับ 1100 และเมื่อกรอกของ plant 1000 แล้ว ก็ยังต้องกรอกของ plant 1100 แยกอีกครั้ง

```sapgui
caption: MRP 1 ของวัตถุดิบเหล็ก วางแผนตามความต้องการจริง และปัดจำนวนขึ้นทีละ 500 KG
tcode: ""
title: "Create Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Purchase order text, MRP 1, MRP 2, MRP 3, MRP 4]
active: 1
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 36}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant}]
  - group: General Data
    rows:
      - [{l: Base Unit of Measure, v: KG, w: 4, d: Kilogram}, {l: MRP group, v: "", w: 5, f4: true, n: 1}]
      - [{l: Purchasing Group, v: "101", w: 4, f4: true}, {l: ABC Indicator, v: "A", w: 2, f4: true}]
      - [{l: Plant-sp.matl status, v: "", w: 3, f4: true, n: 2}, {l: Valid from, v: "", w: 10}]
  - group: MRP procedure
    rows:
      - [{l: MRP Type, v: PD, w: 3, f4: true, d: MRP, n: 3}]
      - [{l: Reorder Point, v: "", w: 13, n: 4}, {l: Planning time fence, v: "", w: 4}]
      - [{l: Planning cycle, v: "", w: 4, f4: true}, {l: MRP Controller, v: "001", w: 4, f4: true, n: 5}]
  - group: Lot size data
    rows:
      - [{l: Lot size, v: EX, w: 3, f4: true, d: Lot-for-lot order quantity, n: 6}]
      - [{l: Minimum Lot Size, v: "", w: 13}, {l: Maximum Lot Size, v: "", w: 13}]
      - [{l: Fixed lot size, v: "", w: 13}, {l: Maximum stock level, v: "", w: 13}]
      - [{l: Assembly scrap (%), v: "", w: 6}, {l: Takt time, v: "", w: 4}]
      - [{l: Rounding Profile, v: "", w: 5, f4: true}, {l: Rounding value, v: "500", w: 13, hot: true, n: 7}]
notes:
  - "**MRP group** ชุดค่าคุมการวางแผนที่ใช้ร่วมกันหลายวัสดุ `MARC-DISGR` ตั้งที่ `OPPR` ปล่อยว่างก็ได้"
  - "**Plant-sp.matl status** `MARC-MMSTA` สถานะที่ห้ามวางแผนทำให้ MRP ข้ามหรือเตือนวัสดุตัวนี้"
  - "**MRP Type** `MARC-DISMM` วิธีวางแผน เป็นช่องที่สำคัญที่สุดของ view นี้"
  - "**Reorder Point** `MARC-MINBE` ใช้กับ MRP Type กลุ่ม reorder point เท่านั้น"
  - "**MRP Controller** `MARC-DISPO` คนที่ต้องเปิดดูและตามแผนของวัสดุนี้"
  - "**Lot size** `MARC-DISLS` กติกาว่าเมื่อของขาดแล้วให้สั่งใบละเท่าไร"
  - "**Rounding value** `MARC-BSTRF` ปัดจำนวนขึ้นเป็นทวีคูณของเลขนี้"
```

### เลือก MRP Type จากลักษณะการใช้ของวัสดุ

รหัสในตารางนี้เป็นชุดที่มากับระบบมาตรฐาน บริษัทคุณอาจตั้งรหัสเพิ่มเอง ดูความหมายของแต่ละรหัสได้ใน `OMDQ` ซึ่งเก็บที่ตาราง `T438A` ฟิลด์ `T438A-DISVF` บอกว่ารหัสนั้นใช้วิธีวางแผนแบบไหน

| MRP Type | วิธีคิด | เหมาะกับ | ต้องกรอกคู่กัน |
|---|---|---|---|
| `ND` | ไม่วางแผน | ของที่คนตัดสินใจสั่งเอง เช่น NV-GLOVE-001 | ไม่มี |
| `PD` | MRP เต็มรูปแบบ คิดจากความต้องการล่วงหน้า | ของที่รู้ความต้องการจากแผนขายหรือ BOM เช่น เหล็ก โครง ตู้ | MRP Controller, Lot size, เวลาส่งหรือเวลาผลิต |
| `P1` ถึง `P4` | เหมือน `PD` แต่ล็อกแผนช่วงใกล้ ๆ ไม่ให้ระบบเปลี่ยนเอง | ของที่เปลี่ยนแผนกะทันหันแล้วเสียหาย | Planning time fence |
| `VB` | Reorder point กำหนดเอง | ของใช้สม่ำเสมอ มูลค่าต่ำ เช่น TG-LOCK-001 | Reorder Point |
| `VM` | Reorder point ให้ระบบคำนวณจาก forecast | ของแบบเดียวกับ `VB` ที่มีหลายพันรายการจนตั้งค่าเองไม่ไหว | Forecasting view, Service level |
| `V1`, `V2` | เหมือน `VB` และ `VM` แต่ตั้งให้รวมความต้องการภายนอก เช่น ใบขาย ได้ | ของที่ใช้สม่ำเสมอแต่มี order ใหญ่แทรกเป็นครั้งคราว | `V1` กรอกเหมือน `VB`, `V2` กรอกเหมือน `VM` |
| `VV` | Forecast-based ใช้ค่าพยากรณ์เป็นความต้องการ | ของสิ้นเปลืองที่ใช้ตามฤดูกาล | Forecasting view |
| `R1`, `R2` | Time-phased วางแผนเฉพาะวันที่กำหนด | ของจากผู้ขายที่ส่งเป็นรอบ เช่น ทุกวันพุธ | Planning cycle |
| `M0` ถึง `M4` | MPS (Master Production Scheduling) แยกรันของสำคัญก่อน MRP | สินค้าตัวหลักที่กำหนดจังหวะโรงงาน | เหมือน PD |

ก่อนเลือกควรรู้ว่าแต่ละกลุ่มคิดต่างกันอย่างไร

- **กลุ่ม PD** ดูความต้องการทุกชนิดในอนาคต ทั้งแผนขาย ใบขาย และชิ้นส่วนจาก BOM แล้วเสนอสั่งให้ของถึงทันวันที่ต้องใช้
- **กลุ่ม VB/VM** ดูแค่ว่าสต็อกบวกของที่กำลังเข้าต่ำกว่า reorder point หรือยัง [@help-5697b653] ความต้องการจาก BOM และใบขายแสดงใน `MD04` ก็จริง แต่ระบบไม่เอามาคิด [@help-b697b653]
- **V1, V2** จะรวมความต้องการภายนอกหรือไม่ ขึ้นกับช่อง Include ext. reqmts ใน `OMDQ` ว่าง = ไม่รวม, 1 = รวมทั้งช่วงวางแผน, 2 = รวมเฉพาะในช่วง replenishment lead time (ระยะเวลาเติมของ) และต้องติ๊กชนิดความต้องการที่จะให้รวมด้วย เช่น order reservation (ของที่ใบสั่งผลิตจองไว้) SAP มีตัวอย่างที่ใช้ `V1` แต่ระบบไม่เสนอซื้อ เพราะช่องนี้เว้นว่างไว้ [@help-3138697871] ก่อนใช้จึงต้องเปิดดูค่าใน `OMDQ`
- **R1** วางแผนเมื่อถึงวันตาม Planning cycle เท่านั้น ถ้าระหว่างรอบมีความต้องการเพิ่ม ระบบยังไม่คิดให้จนกว่าจะถึงรอบ [@help-6597b653]
- **Planning time fence** (`MARC-FXHOR`) คือช่วงใกล้ ๆ ที่ต้องการล็อกแผน นับเป็นวันทำงาน MRP Type แต่ละตัวมี firming type 0 ถึง 4 เป็นตัวกำหนดว่าข้อเสนอที่วันเข้ามาอยู่ในช่วงนี้จะถูกล็อกหรือไม่ และของที่ขาดในช่วงนี้จะเลื่อนไปท้ายช่วงหรือไม่เสนอเลย [@help-15adce53] ถ้าใส่ค่าไว้ทั้งที่วัสดุและที่ MRP group ระบบใช้ค่าที่วัสดุ [@help-12adce53]

::: warn เปลี่ยนเป็น ND แล้วค่าเดิมหาย
เมื่อเปลี่ยน MRP Type เป็น `ND` ระบบขึ้น `M3 073` "No materials planning: all relevant MRP fields will be reset" แล้วล้างค่าที่กรอกไว้ เช่น lot size กับ reorder point ให้จดค่าเดิมไว้ก่อนเสมอ ถ้าแค่ต้องการหยุดวางแผนชั่วคราว ใช้ Plant-sp.matl status แทน โดยเลือกรหัสที่ห้ามเฉพาะ MRP เพราะบางรหัสห้ามจัดซื้อและการผลิตไปด้วย
:::

### Reorder point คำนวณอย่างไร

Reorder point คือยอดสต็อกที่ต่ำกว่านี้แล้วต้องสั่งเติม จึงต้องเท่ากับของที่จะใช้ระหว่างรอเติม บวกกับ safety stock ซึ่งเป็นของสำรองเผื่อของมาช้าหรือใช้เร็วกว่าปกติ [@help-5697b653]

**Reorder Point = ใช้เฉลี่ยต่อวัน × ระยะเวลาเติมของ + Safety Stock**

ตัวอย่าง TG-LOCK-001 สมมติว่าใช้เฉลี่ยวันละ 10 ชิ้น

| สิ่งที่หา | วิธีคิด | ผล |
|---|---|---|
| แปลง Planned Delivery Time 18 วันปฏิทินเป็นวันทำงาน | 18 × 5 ÷ 7 | ราว 13 วันทำงาน |
| บวกเวลาตรวจรับ 1 วัน และเวลาออก PO 1 วัน | 13 + 1 + 1 | 15 วันทำงาน |
| ของที่ใช้ระหว่างรอ | 10 × 15 | 150 ชิ้น |
| เผื่อของช้าหรือใช้เร็วขึ้น 5 วัน | 10 × 5 | Safety stock 50 ชิ้น |
| Reorder point | 150 + 50 | **200 ชิ้น** |

จุดที่พลาดกันมากที่สุดคือใช้ `VB` คู่กับ lot size `EX` ซึ่งสั่งเท่าที่ขาดพอดี เพราะ `VB` ถือว่าจำนวนที่ขาดคือ reorder point ลบสต็อกที่มี [@help-b697b653] ถ้าสต็อกเหลือ 190 ระบบจะเสนอซื้อแค่ 10 ชิ้น วันรุ่งขึ้นใช้ไปอีก 10 ก็เสนออีก 10 จัดซื้อจึงได้ PR ใบเล็ก ๆ ทุกวัน ให้ใช้ `FX` (สั่งจำนวนคงที่) หรือ `HB` (เติมถึงเพดาน) แทน ทั้งสองแบบเป็น lot size ที่ SAP ระบุว่าใช้กับ reorder point ได้ [@help-5997b653]

```sapgui
caption: MRP 1 ของกุญแจล็อก ใช้ VB ต้องคู่กับ lot size ที่สั่งเป็นก้อน
tcode: ""
title: "Change Material TG-LOCK-001 (Trading goods)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Purchase order text, MRP 1, MRP 2, MRP 3, MRP 4]
active: 1
body:
  - group: MRP procedure
    rows:
      - [{l: MRP Type, v: VB, w: 3, f4: true, d: Manual reorder point planning, n: 1}]
      - [{l: Reorder Point, v: "200", w: 13, hot: true, n: 2}, {l: Planning time fence, v: "", w: 4}]
      - [{l: Planning cycle, v: "", w: 4, f4: true}, {l: MRP Controller, v: "001", w: 4, f4: true}]
  - group: Lot size data
    rows:
      - [{l: Lot size, v: FX, w: 3, f4: true, d: Fixed order quantity, n: 3}]
      - [{l: Minimum Lot Size, v: "", w: 13}, {l: Maximum Lot Size, v: "", w: 13}]
      - [{l: Fixed lot size, v: "300", w: 13, n: 4}, {l: Maximum stock level, v: "", w: 13}]
notes:
  - "ไม่กรอก Reorder Point จะเจอ `M3 439` \"Specify the reorder point for reorder point planning\""
  - "เมื่อสต็อกต่ำกว่า 200 วัสดุจะเข้าคิว MRP รอบถัดไป"
  - "`FX` สั่งจำนวนเท่าเดิมทุกครั้ง"
  - "ไม่กรอกจะเจอ `M3 289` \"The lot-sizing procedure requires a fixed lot size\""
```

ทุกครั้งที่คลังเบิกของ ระบบเทียบสต็อกกับ reorder point ให้ ถ้าต่ำกว่าจะจดวัสดุลง planning file ซึ่งเป็นรายชื่อวัสดุที่ MRP ต้องคิดรอบถัดไป ข้อเสนอซื้อจึงยังไม่เกิดทันทีที่เบิก ต้องรอ MRP รันก่อน [@help-5997b653]

### Lot size: ของขาดเท่ากัน แต่สั่งไม่เท่ากัน

Lot size กำหนดว่าเมื่อของขาดแล้ว ระบบจะเสนอสั่งใบละเท่าไร ลองดูโจทย์เดียวกันที่ตั้งค่าต่างกัน เหล็กมีสต็อก 1,000 KG และมีความต้องการสี่ครั้ง (โจทย์สมมติ ไม่เกี่ยวกับใบขาย 12345 และดูเฉพาะจำนวน ยังไม่ดูว่าสั่งทันหรือไม่)

| วันที่ใช้ | 07.12 (จันทร์) | 10.12 (พฤหัส) | 16.12 (พุธ) | 21.12 (จันทร์) |
|---|---|---|---|---|
| ต้องใช้ KG | 1,200 | 240 | 600 | 1,200 |

จำนวนที่ระบบเสนอซื้อให้ถึงในแต่ละวัน (KG)

| ค่าที่ตั้ง | 07.12 | 10.12 | 16.12 | 21.12 | รวมซื้อ | เหลือสิ้นงวด |
|---|---|---|---|---|---|---|
| `EX` อย่างเดียว | 200 | 240 | 600 | 1,200 | 2,240 (4 ใบ) | 0 |
| `EX` + Rounding value 500 | 500 | ไม่ซื้อ | 1,000 | 1,000 | 2,500 (3 ใบ) | 260 |
| `EX` + Minimum 800 | 800 | ไม่ซื้อ | 800 | 800 | 2,400 (3 ใบ) | 160 |
| `EX` + Minimum 800 + Rounding 500 | 1,000 | ไม่ซื้อ | 1,000 | 1,000 | 3,000 (3 ใบ) | 760 |
| `FX` Fixed lot size 1,000 | 1,000 | ไม่ซื้อ | 1,000 | 1,000 | 3,000 (3 ใบ) | 760 |
| `WB` รายสัปดาห์ | 440 | อยู่ในใบ 07.12 | 600 | 1,200 | 2,240 (3 ใบ) | 0 |
| `MB` รายเดือน | 2,240 | อยู่ในใบ 07.12 | อยู่ในใบ 07.12 | อยู่ในใบ 07.12 | 2,240 (1 ใบ) | 0 |

ลองไล่บรรทัดที่สอง วันที่ 07.12 ขาด 200 ระบบปัดเป็น 500 จึงเหลือ 300 วันที่ 10.12 ใช้ไป 240 เหลือ 60 พอถึงวันที่ 16.12 ขาด 540 ระบบปัดเป็น 1,000

บรรทัด Minimum 800 + Rounding 500 เป็นค่าที่พลาดกันบ่อย ผู้ขายรับขั้นต่ำแค่ 800 แต่ระบบสั่ง 1,000 ทุกครั้ง เพราะระบบคิด lot size ก่อน เผื่อ scrap แล้วจึงปัดเศษเป็นขั้นสุดท้าย [@help-f297b653]

| Lot size | ระบบทำอะไร | ใช้เมื่อ | ช่องที่ต้องกรอก |
|---|---|---|---|
| `EX` | สั่งเท่าที่ขาดพอดี ความต้องการวันเดียวกันรวมเป็นใบเดียว | ของแพง ของใหญ่ ของที่ผลิตเองตามแผน | ไม่บังคับ |
| `FX` | สั่งใบละเท่าเดิมทุกครั้ง ถ้าใบเดียวไม่พอจะออกหลายใบในวันเดียวกัน | ของที่ผู้ขายขายยกพาเลตหรือยกถัง | Fixed lot size `MARC-BSTFE` |
| `HB` | เติมให้ถึงเพดานสต็อก | ของที่เก็บในถังหรือชั้นวางที่มีพื้นที่จำกัด | Maximum stock level `MARC-MABST` |
| `TB`, `WB`, `MB` | รวมความต้องการในวัน สัปดาห์ หรือเดือนเดียวกันเป็นใบเดียว ของถึงวันแรกที่ต้องใช้ [@help-cb97b653] | ของราคาถูกแต่ค่าขนส่งต่อเที่ยวแพง | ไม่บังคับ |
| `SP`, `WI`, `DY`, `GR` | คำนวณจำนวนที่ค่าสั่งซื้อรวมกับค่าเก็บคุ้มที่สุด | บริษัทมีข้อมูลค่าสั่งซื้อและค่าเก็บจริง | LS-independent costs, Storage costs ind. |

`HB` สั่งไม่เท่ากันตามวิธีวางแผน ตัวอย่างของ SAP มีเพดาน 5,000 reorder point 2,000 สต็อก 1,000 และความต้องการรวม 4,000 [@help-c897b653]

- ไม่รวมความต้องการภายนอก สั่ง 5,000 − 1,000 = 4,000
- รวมความต้องการภายนอก สั่ง 5,000
- ตั้งเป็น variant 1 ซึ่งเติมให้เต็มเพดานหลังจ่ายความต้องการครบแล้ว สั่ง 8,000

ถ้าจะใช้ `HB` กับ `PD` ให้ทดลองด้วยข้อมูลจริงในระบบทดสอบก่อน

::: tip ช่องที่คนสับสนบ่อย
- **Rounding value** ใส่เป็นหน่วยฐาน เหล็กสั่งเป็น TO แต่ช่องนี้ต้องใส่เป็น KG ถ้าผู้ขายส่งเป็นมัดละครึ่งตันให้ใส่ 500 อย่าใส่ 0.5
- **Rounding Profile** ใช้เมื่อหน่วยที่ปัดเปลี่ยนตามจำนวน เช่น ตั้งแต่ 2 ชิ้นปัดทีละ 5 ตั้งแต่ 32 ชิ้นปัดทีละ 40 ความต้องการ 7 จึงสั่ง 10 ส่วน 74 สั่ง 80 [@help-f597b653]
- **Maximum Lot Size** จำกัดจำนวนต่อใบ [@help-dca5bb53] ถ้าขาดมากกว่านั้นระบบแบ่งเป็นหลายใบ ยอดรวมยังเท่าเดิม
:::

ถ้าอยากรู้ว่า Lot size แต่ละตัวในระบบคุณตั้งไว้อย่างไร ดูที่ `OMI4` ซึ่งเก็บในตาราง `T439A` ฟิลด์ `T439A-LOSVF` บอกว่าเป็นกลุ่ม static, period หรือ optimum และตั้งให้ช่วงสั้นกับช่วงยาวใช้วิธีต่างกันได้

### Assembly scrap

Assembly scrap (`MARC-AUSSS`) คือเปอร์เซ็นต์ของเสียของตัวที่กำลังผลิต ถ้าต้องการของดี 200 ชิ้นและใส่ 10% ระบบจะสั่งผลิต 220 ชิ้น [@help-79abce53] ใส่ช่องนี้ที่วัสดุที่ผลิต ถ้าของเสียเกิดกับชิ้นส่วนตัวเดียว ให้ใช้ Component scrap ใน MRP 4 หรือใน BOM แทน

## MRP 2: เติมจากไหน ใช้เวลาเท่าไร และสำรองไว้เท่าไร

View นี้บอก MRP ว่าวัสดุนี้ซื้อหรือผลิตเอง ใช้เวลากี่วันกว่าของจะมาถึง และต้องมีของสำรองเท่าไร

```sapgui
caption: MRP 2 ของเหล็ก ซื้อจากภายนอก รอของ 14 วันปฏิทิน ตรวจรับ 1 วันทำงาน
tcode: ""
title: "Create Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Purchase order text, MRP 1, MRP 2, MRP 3, MRP 4]
active: 2
body:
  - group: Procurement
    rows:
      - [{l: Procurement type, v: F, w: 2, f4: true, n: 1}, {l: Batch entry, v: "", w: 2, f4: true}]
      - [{l: Special procurement, v: "", w: 3, f4: true, n: 2}, {l: Prod. stor. location, v: RM01, w: 5, f4: true, n: 3}]
      - [{l: Quota arr. usage, v: "", w: 2, f4: true}, {l: Default supply area, v: "", w: 11, f4: true}]
      - [{l: Backflush, v: "", w: 2, f4: true, n: 4}, {l: Storage loc. for EP, v: RM01, w: 5, f4: true, n: 5}]
      - [{cb: false, l: Co-product}, {cb: false, l: Bulk Material}]
  - group: Scheduling
    rows:
      - [{l: In-house production, v: "", w: 4, d: days}, {l: Plnd Deliv. Time, v: "14", w: 4, d: days, hot: true, n: 6}]
      - [{l: GR Processing Time, v: "1", w: 4, d: days, n: 7}, {l: Planning calendar, v: "", w: 4, f4: true}]
      - [{l: SchedMargin key, v: "000", w: 4, f4: true, n: 8}]
  - group: Net requirements calculations
    rows:
      - [{l: Safety Stock, v: "", w: 13, n: 9}, {l: Service level (%), v: "", w: 5}]
      - [{l: Min safety stock, v: "", w: 13}, {l: Coverage profile, v: "", w: 4, f4: true}]
      - [{l: Safety time ind., v: "", w: 2, f4: true, n: 10}, {l: Safety time/act.cov., v: "", w: 3, d: days}]
      - [{l: STime period profile, v: "", w: 4, f4: true}]
notes:
  - "**Procurement type** `MARC-BESKZ` E ผลิตเอง, F ซื้อ, X ได้ทั้งสองทาง"
  - "**Special procurement** `MARC-SOBSL` กรณีพิเศษ เช่น จ้างทำ โอนข้าม plant"
  - "**Prod. stor. location** `MARC-LGPRO` คลังที่ใบสั่งผลิตจะเบิกวัสดุนี้"
  - "**Backflush** `MARC-RGEKZ` ตัดสต็อกอัตโนมัติตอนยืนยันการผลิต"
  - "**Storage loc. for EP** `MARC-LGFSB` คลังที่ระบบใส่ให้ใน PR (EP คือ external procurement)"
  - "**Plnd Deliv. Time** `MARC-PLIFZ` นับเป็น**วันปฏิทิน**"
  - "**GR Processing Time** `MARC-WEBAZ` นับเป็น**วันทำงาน**"
  - "**SchedMargin key** `MARC-FHORI` ระยะเผื่อก่อนและหลังผลิต"
  - "**Safety Stock** `MARC-EISBE` ของสำรอง ระบบกันไว้ก่อนคิดว่าของขาดเท่าไร"
  - "**Safety time ind.** `MARC-SHFLG` เผื่อด้วยเวลาแทนจำนวน"
```

### Procurement type และ Special procurement

ค่าตั้งต้นของ Procurement type มาจาก Material Type เช่น ROH ได้ F ส่วน HALB และ FERT มักได้ E หรือ X ถ้าเป็น X และไม่มี quota arrangement ระบบถือว่าผลิตเอง [@help-8d1eba53] ถ้าวัสดุที่ตั้งใจซื้อได้ planned order ให้ผลิตแทน ให้ดูว่าช่องนี้เป็น X อยู่หรือไม่ แล้วเปลี่ยนเป็น F

Special procurement ใช้เมื่อวิธีเติมของไม่ใช่การซื้อหรือผลิตปกติ รหัสตั้งแยกตาม plant ใน `OMD9` (ตาราง `T460A`) ตารางนี้คือรหัสที่พบบ่อยในระบบมาตรฐาน ให้กด F4 ดูรหัสของ plant ตัวเองก่อนใช้

| รหัส | ความหมาย | ใช้กับ Procurement type | MRP ทำต่ออย่างไร |
|---|---|---|---|
| `10` | Consignment (ของฝากขาย) | F | ออก PR แบบ consignment สต็อกยังเป็นของผู้ขาย |
| `30` | Subcontracting (จ้างทำ) | F | ออก PR จ้างทำ พร้อมรายการชิ้นส่วนที่ต้องส่งให้ผู้รับจ้าง |
| `40` | Stock transfer (โอนจาก plant อื่น) | F | ออกคำขอโอน และสร้างความต้องการที่ plant ต้นทาง |
| `50` | Phantom assembly (ชุดที่ไม่เก็บสต็อก) | E | ไม่ออกใบสั่งผลิตให้ตัวนี้ ส่งความต้องการไปที่ชิ้นส่วนเลย [@help-6cb3bb53] |
| `52` | Direct production | E | ออกใบสั่งผลิตของชิ้นส่วนผูกกับใบสั่งผลิตของตัวแม่ [@help-0706c453] |

ถ้าใส่รหัสที่ขัดกับ Procurement type ระบบขึ้น `M3 393` "With special procurement &, use procurement type F" ถ้า plant นั้นไม่มีรหัสนี้จะขึ้น `M3 392`

### เวลา: สามช่องที่นับวันคนละแบบ

ช่วงเวลาซื้อหนึ่งครั้งมีสามส่วน เวลาของฝ่ายจัดซื้อนับเป็นวันทำงาน Planned Delivery Time นับเป็นวันปฏิทิน และ GR Processing Time นับเป็นวันทำงาน [@help-e007b953] ถ้าคุณกรอก Planned Delivery Time เป็นวันทำงาน ระบบจะให้สั่งช้าไปหลายวัน

```flow
caption: ย้อนวันจากความต้องการเหล็กวันจันทร์ 21.12.2026 (ตัวอย่างไม่มีวันหยุดนักขัตฤกษ์ และตั้งเวลาฝ่ายจัดซื้อไว้ 1 วัน)
nodes:
  - {id: a, at: [0, 0], t: "พฤหัส 03.12", s: Release date ของ PR, k: start}
  - {id: b, at: [1, 0], t: "ศุกร์ 04.12", s: ส่ง PO ให้ผู้ขาย, k: doc}
  - {id: c, at: [2, 0], t: "ศุกร์ 18.12", s: Delivery date, k: sap}
  - {id: d, at: [3, 0], t: "จันทร์ 21.12", s: ของพร้อมเบิก, k: pp}
edges:
  - [a, b, จัดซื้อ 1 ทำงาน]
  - [b, c, PLIFZ 14 ปฏิทิน]
  - [c, d, WEBAZ 1 ทำงาน]
```

- เวลาของฝ่ายจัดซื้อตั้งที่ `OMDT` ซึ่งเป็นค่าของทั้ง plant ไม่มีช่องใน material master [@help-e007b953] ถ้าเปลี่ยนจะกระทบทุกวัสดุใน plant
- ปกติระบบคิดย้อนจากวันที่ต้องใช้ ถ้าวันเริ่มตกอยู่ในอดีต ระบบจะคิดเดินหน้าจากวันนี้แทน [@help-88abce53] ผลคือของถึงช้ากว่าวันที่ต้องใช้ และ `MD04` แสดง exception message (ข้อความเตือนให้ผู้วางแผนตาม)
- กลุ่ม reorder point คิดเดินหน้าตั้งแต่แรก [@help-e007b953]
- ของที่ผลิตเองใช้ In-house production time `MARC-DZEIT` เป็นวันทำงาน ส่วน opening period ใน SchedMargin key (`T436A`) ใช้หาวันที่ควรเปิดใบสั่งผลิตเท่านั้น ไม่บวกเข้าในเวลาผลิต [@help-91abce53] ดูตัวอย่างในบทที่ 19

Purchasing info record ก็มี Planned Delivery Time เช่นกัน (บทที่ 7) โดยปกติ MRP ใช้ค่าจาก material master ส่วน PO ใช้ค่าจาก info record ถ้าสองค่าไม่ตรงกัน วันที่ในแผนกับใน PO จะไม่ตรงกันทุกใบ ถ้าต้องการให้ MRP ใช้เวลาจากแหล่งซื้อ ต้องติ๊ก Sched. Info./Agmt. ในส่วน External procurement ของ MRP group [@help-9f7db653] และ MRP ต้องหาแหล่งซื้อเจอ

### Safety stock กับ Safety time

| ช่อง | เผื่อเป็น | ตัวอย่าง |
|---|---|---|
| Safety Stock `MARC-EISBE` | จำนวน เผื่อของเสียและช่วงที่ใช้มากกว่าปกติ | ตั้ง 200 KG มีสต็อก 1,000 KG แผนใช้ได้ 800 KG |
| Safety time `MARC-SHZET` | วันทำงาน เผื่อผู้ขายส่งช้า | ใส่ 2 วัน ความต้องการวันจันทร์ 21.12 ถูกคิดเป็นพฤหัส 17.12 [@help-8aaace53] |
| Coverage profile `MARC-RWPRO` | จำนวนวันที่ต้องมีของพอใช้ ปริมาณเปลี่ยนตามยอดใช้ | ใช้วันละ 15 ชิ้น ให้พอ 5 วัน = 75 ชิ้น [@help-4dacce53] |

จำนวนวันใน Safety time มีผลเมื่อใส่ Safety time ind. ด้วยเท่านั้น 1 คือเผื่อเฉพาะความต้องการจากแผนและใบขาย 2 คือเผื่อทุกความต้องการ

Safety stock มีผลต่างกันตาม MRP Type

- `PD` ถ้าตั้ง safety stock 200 แล้วสต็อกเหลือ 150 ระบบเสนอซื้อเติมให้ครบ แม้ยังไม่มีใครต้องการใช้ของ
- `VB` ระบบใช้ safety stock แค่เตือนเมื่อสต็อกต่ำกว่านั้น ไม่เอามาคิดจำนวนที่สั่ง [@help-b697b653]

::: s4 Safety stock ใน S/4HANA เลือกวิธีได้
S/4HANA มีวิธีเก็บ safety stock สามแบบ คือคงที่ เปลี่ยนตามช่วงเวลา และกำหนดเป็นจำนวนวันตามช่วงเวลา [@help-c6f52b36] ถ้าเลือกแบบเปลี่ยนตามช่วงเวลา จะใช้ Coverage profile, Safety time และ Safety time profile ร่วมไม่ได้ [@help-6a26380f]
:::

## MRP 3: แผนกับใบขายหักกันอย่างไร

บริษัทที่ผลิตเก็บสต็อกมักกรอกแผนขายไว้ล่วงหน้า พอลูกค้าสั่งจริง ยอดในใบขายต้องหักออกจากแผน ไม่อย่างนั้นระบบจะผลิตทั้งตามแผนและตามใบขาย ช่องใน view นี้คุมการหักนั้น

```sapgui
caption: MRP 3 ของตู้สำเร็จรูป strategy 40 วางแผนล่วงหน้าแล้วให้ใบขายหักแผน
tcode: ""
title: "Create Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Sales: General/Plant", MRP 1, MRP 2, MRP 3, MRP 4]
active: 3
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 36}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant}]
  - group: Forecast Requirements
    rows:
      - [{l: Period Indicator, v: M, w: 2, f4: true, n: 1}, {l: Fiscal Year Variant, v: "", w: 3, f4: true}]
      - [{l: Splitting indicator, v: "", w: 2, f4: true}]
  - group: Planning
    rows:
      - [{l: Strategy group, v: "40", w: 3, f4: true, d: Planning with final assembly, n: 2}]
      - [{l: Consumption mode, v: "2", w: 2, f4: true, n: 3}, {l: Bwd consumption per., v: "5", w: 4}]
      - [{l: Fwd consumption per., v: "5", w: 4, n: 4}, {l: Mixed MRP, v: "", w: 2, f4: true}]
      - [{l: Planning material, v: "", w: 18}, {l: Planning plant, v: "", w: 5}]
  - group: Availability check
    rows:
      - [{l: Availability check, v: "02", w: 3, f4: true, d: Individ. requirements, n: 5}]
      - [{l: Tot. repl. lead time, v: "17", w: 4, d: days, n: 6}, {cb: false, l: Cross-project}]
  - group: Plant-specific configuration
    rows:
      - [{l: Configurable material, v: "", w: 18, f4: true}, {btn: Variant}]
notes:
  - "**Period Indicator** `MARC-PERKZ` เก็บประวัติการใช้และ forecast แยกเป็นช่วง M = เดือน, W = สัปดาห์, T = วัน, P = งวดตาม Fiscal Year Variant"
  - "**Strategy group** `MARC-STRGR` ชี้ไปที่ `T461P` แล้วไป strategy ใน `T461S`"
  - "**Consumption mode** `MARC-VRMOD` ใบขายหาแผนมาหักย้อนหลังหรือไปข้างหน้า"
  - "**Bwd/Fwd consumption per.** `MARC-VINT1`, `MARC-VINT2` หาได้ไกลกี่วันทำงาน"
  - "**Availability check** `MARC-MTVFP` ช่องเดียวกับใน Sales view (บทที่ 9)"
  - "**Tot. repl. lead time** `MARC-WZEIT` เวลาเติมรวมทุกชั้นของ BOM เป็นวันทำงาน ที่นี่คือเหล็ก 12 + โครง 3 + ประกอบ 2"
```

### Strategy group

Strategy กำหนดสองเรื่อง คือแผนขาย (planned independent requirements หรือ PIR ที่กรอกใน `MD61`) ทำให้ระบบสั่งผลิตหรือไม่ และเมื่อมีใบขายเข้ามา ใบนั้นเพิ่มความต้องการหรือหักออกจากแผน แต่ละ strategy ผูกกับ requirements type สองตัว คือของฝั่งแผนกับของฝั่งขาย [@help-9c22bf53]

| Strategy | Requirements type แผน / ขาย | ระบบทำอะไร | เหมาะกับ |
|---|---|---|---|
| `10` | LSF / KSL | ผลิตตามแผนอย่างเดียว ใบขายไม่มีผลกับแผน | ของขายเร็ว หรือของที่ผลิตเก็บตามฤดูกาล |
| `20` | ไม่มี / KE | ไม่มีแผน ผลิตเมื่อมีใบขาย สต็อกผูกกับใบขายนั้น | ของสั่งทำ |
| `40` | VSF / KSV | วางแผนไว้ก่อน ใบขายเข้ามาหักแผน ถ้าขายเกินแผน ส่วนเกินเพิ่มเป็นความต้องการ | สินค้ามาตรฐาน เช่น FG-CABINET-001 |
| `50` | VSE / KEV | วางแผนชิ้นส่วนล่วงหน้า ประกอบเมื่อมีใบขาย | สินค้าที่ประกอบเร็วแต่ชิ้นส่วนรอนาน |
| `70` | แผน VSFB | วางแผนที่ตัวชิ้นส่วนเอง | โครง SF ที่ใช้ร่วมหลายรุ่น |

ถ้าไม่ใส่ Strategy group ที่วัสดุ ระบบใช้ตัวที่ผูกไว้กับ MRP group (`OPPR`) [@help-6623bf53] ถ้าไม่มีทั้งสองที่ คนกรอก `MD61` ต้องใส่ requirements type เอง

### Consumption: ให้ใบขายหักแผนได้ไกลกี่วัน

ถ้าตั้งช่องกลุ่มนี้ไม่ครบ ระบบจะผลิตเกินโดยไม่มีข้อความเตือน ตัวอย่างนี้แยกจากใบขาย 12345 แผนวันจันทร์ 14.12 มี 100 ตู้ ลูกค้าสั่ง 30 ตู้ ต้องการวันพฤหัส 17.12

| ค่าที่ตั้ง | ระบบคิดอย่างไร | ความต้องการรวม |
|---|---|---|
| Mode 2, ถอยหลัง 5 เดินหน้า 5 | หาจาก 17.12 ย้อนไป 5 วันทำงานถึง 10.12 เจอแผน 14.12 จึงหัก 30 | แผน 70 + ขาย 30 = **100** |
| ไม่ใส่ช่วงวัน | หักได้เฉพาะแผนของวันเดียวกัน [@help-5a23bf53] วันที่ 17.12 ไม่มีแผน จึงไม่หัก | แผน 100 + ขาย 30 = **130** |

Consumption mode 1 ค้นแผนย้อนหลังอย่างเดียว, 2 ย้อนหลังแล้วเดินหน้า, 3 เดินหน้าอย่างเดียว, 4 เดินหน้าแล้วย้อนหลัง ช่วงวันที่ควรใส่ขึ้นกับวันที่ลงแผน ถ้าลงแผนทุกวันจันทร์ ให้ใส่อย่างน้อย 5 วันทำงาน ถ้าลงแผนวันแรกของเดือน ให้ใส่ราว 22 วัน

::: s4 Mode ที่เพิ่มมาใน S/4HANA
นอกจาก 1 ถึง 4 แล้ว เอกสารของ S/4HANA มี Period-based consumption เพิ่ม ใบขายจะหักแผนที่อยู่ในช่วงเวลาเดียวกัน [@help-777bbb53] กด F4 ดูว่า release ของคุณมีหรือยัง
:::

### Availability check

ช่องนี้มีผลทั้งกับวันส่งที่ยืนยันให้ลูกค้า และการตรวจว่าชิ้นส่วนพอไหมตอนปล่อยใบสั่งผลิต ค่ามาตรฐานของ SAP ที่ใช้บ่อยมีสองตัว [@help-2c24bf53]

- `01` เก็บความต้องการเป็นยอดรวมรายวัน และตรวจโดยดู replenishment lead time (เวลาเติมของ) ด้วย
- `02` เก็บความต้องการแยกทีละรายการ และตรวจโดยไม่ดู lead time

การตรวจแบบดู lead time ถือว่าความต้องการที่ไกลกว่า lead time มีของเสมอ ถ้าลืมใส่ Tot. repl. lead time ระบบใช้ In-house production time แทน [@help-76adce53] ตู้ที่ต้องรอจริง 17 วันแต่ประกอบแค่ 2 วัน จึงถูกยืนยันว่าส่งได้หลังวันที่ 2

::: s4 `01` แบบยอดรวมใช้กับ MRP Live ไม่ได้
MRP Live อ่านเฉพาะความต้องการแบบแยกรายการ ต้องเลิกใช้ checking group ที่สร้างยอดรวม (total requirements) ก่อน [@help-b53c0156] วัสดุที่ย้ายมาจาก ECC จำนวนมากมักยังเป็น `01` ให้ตรวจเรื่องนี้ก่อนย้ายไป S/4HANA
:::

## MRP 4: BOM, ของเลิกใช้ และการแยกคลัง

View นี้บอก MRP ว่าจะเลือกสูตรการผลิต (BOM) ตัวไหน และจัดการอย่างไรเมื่อเลิกใช้ชิ้นส่วนหรืออยากวางแผนบางคลังแยก ถ้าเป็นของซื้อธรรมดา ส่วนใหญ่ปล่อยว่างได้

```sapgui
caption: MRP 4 ของตู้สำเร็จรูป เลือก BOM ผ่าน production version
tcode: ""
title: "Create Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Sales: General/Plant", MRP 1, MRP 2, MRP 3, MRP 4]
active: 4
body:
  - group: BOM explosion/dependent requirements
    rows:
      - [{l: Selection method, v: "2", w: 2, f4: true, n: 1}, {l: Component scrap (%), v: "", w: 6, n: 2}]
      - [{l: Individual/coll., v: "", w: 2, f4: true, n: 3}, {l: Requirements group, v: "", w: 2, f4: true}]
      - [{cb: true, l: Version indicator}, {btn: ProdVersions, n: 4}]
      - [{l: MRP dep.requirements, v: "", w: 2, f4: true, n: 5}]
  - group: Discontinued parts
    rows:
      - [{l: Discontin. ind., v: "", w: 2, f4: true, n: 6}, {l: Eff.-out date, v: "", w: 10}]
      - [{l: Follow-up matl., v: "", w: 18, f4: true}]
  - group: "Repetitive manufacturing / assembly / deployment strategy"
    rows:
      - [{cb: false, l: Repetitive Mfg}, {l: REM Profile, v: "", w: 5, f4: true, n: 7}]
      - [{l: Action control, v: "", w: 5, f4: true}, {l: Fair share rule, v: "", w: 2, f4: true}]
  - group: Storage location MRP
    rows:
      - [{l: SLoc MRP indicator, v: "", w: 2, f4: true, n: 8}, {l: "Spec.proc.type SLoc", v: "", w: 3, f4: true}]
      - [{l: Reorder Point, v: "", w: 13}, {l: Replenishment qty, v: "", w: 13}]
notes:
  - "**Selection method** `MARC-ALTSL` วิธีเลือก BOM ว่าง = ตามจำนวน, 1 ตามวันที่, 2 ตาม production version, 3 เฉพาะ production version"
  - "**Component scrap** `MARC-KAUSF` ของเสียของตัวนี้เมื่อเป็นชิ้นส่วน ถ้า BOM มีค่า ระบบใช้ค่าใน BOM"
  - "**Individual/coll.** `MARC-SBDKZ` 1 แยกความต้องการตามใบขาย, 2 รวมกัน, ว่าง ได้ทั้งสองแบบ"
  - "**ProdVersions** สร้าง production version ได้จากตรงนี้ เก็บที่ `MKAL`"
  - "**MRP dep.requirements** `MARC-AHDIS` ค่า 1 ทำให้ไม่วางแผนความต้องการจาก BOM"
  - "**Discontin. ind.** `MARC-KZAUS` กับ `MARC-AUSDT` และ `MARC-NFMAT`"
  - "**REM Profile** `MARC-SFEPR` ใช้กับการผลิตต่อเนื่อง (`MFBF`)"
  - "**SLoc MRP indicator** `MARD-DISKZ` 1 MRP ไม่นับสต็อกคลังนี้, 2 วางแผนแยกเฉพาะคลังนี้"
```

**Component scrap** ถ้าใช้คู่กับ Assembly scrap ระบบคูณทบกัน ตัวอย่างของ SAP ต้องการของดี 200 ตัวแม่เผื่อ 10% เป็น 220 ชิ้นส่วนเผื่ออีก 10% จึงต้องเตรียมชิ้นส่วน 242 [@help-7cabce53]

**Discontinued parts** ใช้เมื่อเปลี่ยนรุ่นชิ้นส่วนแต่อยากใช้ของเก่าให้หมดก่อน สมมติจะเลิกใช้กล่อง PK-CARTON-001 แล้วเปลี่ยนเป็นกล่องรุ่นใหม่ ให้เปิดวัสดุกล่องเก่า ใส่ Discontin. ind. = 1, Eff.-out date เป็นวันที่เลิก และ Follow-up matl. เป็นรหัสกล่องใหม่ ตั้งแต่วันนั้น MRP จะไม่เสนอซื้อกล่องเก่า และเมื่อสต็อกหมด ความต้องการจาก BOM จะย้ายไปที่กล่องใหม่

ทั้งสองตัวต้องวางแผนแบบ MRP และใช้หน่วยฐานเดียวกัน ระบบย้ายเฉพาะความต้องการและ reservation ที่มาจาก BOM ไม่ย้ายใบขาย [@help-2284c653] ของที่ใช้ `VB` อย่าง TG-LOCK-001 จึงใช้วิธีนี้ไม่ได้ ต้องแก้ชิ้นส่วนใน BOM เอง

**Storage location MRP** ใน ECC ใช้กันบางคลังออกจากการวางแผน เช่น คลังของเสีย หรือให้คลังหน้างานมี reorder point ของตัวเอง ค่านี้เก็บแยกตามคลังใน `MARD` จึงต้องใส่ Storage Location ในจอ Organizational Levels ด้วย ไม่อย่างนั้นกรอบนี้จะไม่ขึ้น

::: s4 วางแผนระดับ storage location ไม่มีแล้ว ใช้ MRP area แทน
MRP ใน S/4HANA วางแผนแค่ระดับ plant กับ MRP area [@help-3138698309] คลังที่เคยใส่ค่า 1 หรือ 2 ต้องจัดเป็น MRP area ก่อนย้ายระบบ จอและเอกสารบางหน้าของ S/4HANA ยังมีช่องเดิมอยู่ แต่กรอกแล้ว MRP ไม่ใช้
:::

::: s4 S/4HANA ต้องมี production version
MRP เลือก BOM ผ่าน production version (คู่ของ BOM กับ routing ที่กำหนดว่าใช้ผลิตได้) ที่ยังไม่หมดอายุเท่านั้น ถ้าไม่มีจะขึ้น exception 52 "No BOM selected" [@help-3138697806] เปลี่ยน Selection method เป็นค่าอื่นก็ไม่ช่วย ต้องสร้าง production version ก่อน วิธีสร้างทีละตัวและทีละหลายตัวอยู่ในบทที่ 19
:::

## MRP area: เมื่อ plant เดียวต้องวางแผนแยกกัน

MRP area คือส่วนของ plant ที่ MRP วางแผนแยกจากส่วนอื่น มีสามแบบ คือทั้ง plant, กลุ่ม storage location และผู้รับจ้าง storage location หนึ่งอยู่ได้ใน MRP area เดียว [@help-667ac053]

ถ้าวัสดุต้องใช้ค่าต่างจากของ plant ให้กดปุ่ม MRP areas ใน MRP 1 แล้วสร้างข้อมูลของ MRP area นั้น ค่าเก็บที่ `MDMA` เช่น `MDMA-DISMM`, `MDMA-MINBE`, `MDMA-DISLS`, `MDMA-PLIFZ`

::: warn เปิดใช้แล้วปิดไม่ได้
การเปิดใช้ MRP area มีผลกับทั้ง client และย้อนกลับไม่ได้ [@help-1c98b653] ให้ทดสอบในระบบทดสอบจนครบก่อน ถ้าคุณไม่เห็นปุ่ม MRP areas แปลว่าระบบยังไม่ได้เปิดใช้ [@help-f514c453]
:::

## Forecasting: ให้ระบบคำนวณจากประวัติการใช้

Forecast คือการให้ระบบดูประวัติการใช้แล้วคาดว่าเดือนต่อ ๆ ไปจะใช้เท่าไร ต้องกรอก view นี้เมื่อ MRP Type คำนวณจากการพยากรณ์ (`VM`, `V2`, `VV`, `R2`) ถ้าใช้ `PD` หรือ `VB` ไม่ต้องกรอก แต่จะเปิดใช้เพื่อดูตัวเลขช่วยตัดสินใจก็ได้

```sapgui
caption: Forecasting view ของแบริ่งอะไหล่ ใช้ประวัติ 24 เดือน พยากรณ์ไป 6 เดือน
tcode: ""
title: "Change Material SP-BEARING-001 (Spare parts)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [MRP 2, MRP 3, MRP 4, Forecasting, Work scheduling]
active: 3
body:
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, d: Piece}, {l: Forecast model, v: D, w: 2, f4: true, n: 1}]
      - [{l: Period Indicator, v: M, w: 2, f4: true, n: 2}, {l: Fiscal Year Variant, v: "", w: 3, f4: true}]
      - [{l: RefMatl. consumption, v: "", w: 18, f4: true, n: 3}, {l: RefPlant consumption, v: "", w: 5}]
      - [{l: Date to, v: "", w: 10}, {l: Multiplier, v: "", w: 5}]
  - group: Number of periods required
    rows:
      - [{l: Hist. periods, v: "24", w: 4, n: 4}, {l: Forecast periods, v: "6", w: 4}]
      - [{l: Periods per season, v: "12", w: 4}, {l: Initialization pds, v: "", w: 4}]
      - [{l: Fixed periods, v: "1", w: 4, n: 5}]
  - group: Control data
    rows:
      - [{l: Initialization, v: X, w: 2, f4: true}, {l: Tracking limit, v: "4.000", w: 7, n: 6}]
      - [{l: Model selection, v: "", w: 2, f4: true}, {l: Selection procedure, v: "2", w: 2, f4: true}]
      - [{cb: false, l: Reset automatically}, {cb: false, l: Param. optimization}]
      - [{l: Alpha factor, v: "0.20", w: 5, n: 7}, {l: Beta factor, v: "0.10", w: 5}]
      - [{l: Gamma factor, v: "0.30", w: 5}, {l: Delta factor, v: "0.30", w: 5}]
  - row: [{btn: Execute forecast, n: 8}, {btn: Forecast values}, {btn: Consumption vals}]
notes:
  - "**Forecast model** `PROP-PRMOD` D คงที่, T แนวโน้ม, S ฤดูกาล, X แนวโน้มกับฤดูกาล, J ให้ระบบเลือก"
  - "**Period Indicator** ต้องตรงกับช่วงที่ระบบเก็บประวัติการใช้ไว้"
  - "**RefMatl. consumption** `MARC-VRBMT` วัสดุใหม่ยังไม่มีประวัติ ใส่รหัสรุ่นเดิมเพื่อใช้ประวัติของรุ่นนั้น"
  - "**Hist. periods** `PROP-PERAN` ใช้ข้อมูลย้อนหลังกี่ช่วง"
  - "**Fixed periods** `PROP-FIMON` ช่วงแรกที่ห้ามเปลี่ยนค่าเมื่อคำนวณใหม่"
  - "**Tracking limit** `PROP-SIGGR` เกินนี้ระบบเตือนว่าโมเดลไม่เหมาะ"
  - "**Alpha, Beta, Gamma, Delta** ค่าถ่วงน้ำหนัก ยิ่งสูงยิ่งให้น้ำหนักกับข้อมูลล่าสุด"
  - "**Execute forecast** กดเพื่อคำนวณและดูผลก่อนบันทึก"
```

- เลือก Forecast model จากลักษณะการใช้ ว่าคงที่ มีแนวโน้ม ขึ้นลงตามฤดูกาล หรือมีทั้งแนวโน้มและฤดูกาล [@help-496db653]
- ค่าถ่วงน้ำหนักตั้งต้นคือ alpha 0.2, beta 0.1, gamma 0.3, delta 0.3 [@help-676db653] ดูผลจากค่าตั้งต้นก่อน แล้วค่อยปรับ
- ระบบวัดว่าโมเดลยังแม่นอยู่หรือไม่ด้วย tracking signal คือเอาผลรวมความคลาดเคลื่อนทุกงวด หารด้วย MAD (ความคลาดเคลื่อนเฉลี่ยแบบไม่คิดเครื่องหมาย) แล้วไม่สนใจว่าบวกหรือลบ ถ้าเกิน Tracking limit ซึ่งตั้งต้นที่ 4.00 ระบบจะเตือนให้ทบทวนโมเดล [@help-a66db653]
- ถ้าใช้ `VM` ระบบจะปรับ Reorder Point และ Safety Stock ตามผลที่คำนวณได้ แต่เก็บค่าเมื่อกด Save เท่านั้น [@help-c138c353] ถ้าดูผลแล้วออกโดยไม่บันทึก ค่าจะไม่เปลี่ยน
- ระบบคำนวณ safety stock จาก Service level กับความแม่นของ forecast ถ้าไม่มี safety stock เลย โอกาสที่ของจะพอใช้ระหว่างรอเติมมีราวครึ่งเดียว [@help-e56db653]

รัน forecast ทีละวัสดุด้วย `MP30` หรือทั้ง plant ด้วย `MP38` ซึ่งปกติตั้งเป็น background job ต้นงวดก่อนรัน MRP ถ้ารัน MRP แล้ววัสดุยังไม่มี forecast ระบบขึ้น `61 059` "Please carry out forecast for material & in plant &"

ประวัติการใช้มาจาก movement type ที่นับเป็น consumption (บทที่ 17) ถ้าคลังเบิกผิด movement type ค่าพยากรณ์ก็ผิดตาม

ถ้าต้องดึงข้อมูลจากตาราง ค่าตั้งของ forecast เก็บใน `PROP` และค่าพยากรณ์รายงวดเก็บใน `PROW` โดยมี `MAPR` เป็นตัวเชื่อมจากวัสดุกับ plant ถ้ากด F1 ที่ช่องในจอจะเห็นชื่อ `MPOP` ซึ่งเป็นโครงสร้างของจอ ค้นใน `SE16N` ไม่ได้ (บทที่ 22)

## Work Scheduling: ข้อมูลของฝ่ายผลิต

เปิดเฉพาะของที่ผลิตเอง (HALB, FERT) ช่องหลักของ view นี้คือเวลาผลิต ซึ่งต้องเลือกกรอกแบบใดแบบหนึ่ง คือแบบขึ้นกับจำนวนที่ผลิต หรือแบบไม่ขึ้นกับจำนวน [@help-1115c453]

```sapgui
caption: Work Scheduling ของโครงตู้ ใช้เวลาแบบขึ้นกับจำนวน (เวลาเป็นตัวเลขตัวอย่าง)
tcode: ""
title: "Create Material SF-FRAME-001 (Semifinished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [MRP 2, MRP 3, MRP 4, Forecasting, Work scheduling]
active: 4
body:
  - rows:
      - [{l: Material, v: SF-FRAME-001, w: 18, ro: true}, {v: Cabinet frame welded, w: 36}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, d: Piece}, {l: Unit of issue, v: "", w: 4, f4: true}]
      - [{l: Production unit, v: "", w: 4, f4: true}, {l: Plant-sp.matl status, v: "", w: 3, f4: true}]
      - [{l: Prodn Supervisor, v: "001", w: 4, f4: true, n: 1}, {l: "Prod.Sched.Profile", v: "000001", w: 7, f4: true, n: 2}]
      - [{l: "Prod.stor.location", v: SF01, w: 5, f4: true}, {btn: "Versions..."}]
  - group: In-house production time in days
    rows:
      - [{l: Setup time, v: "0.50", w: 6, n: 3}, {l: Interoperation, v: "0.50", w: 6}]
      - [{l: Processing time, v: "2.00", w: 6}, {l: Base quantity, v: "100", w: 13, hot: true, n: 4}]
      - [{l: In-house production, v: "", w: 4, d: days, n: 5}]
  - group: Tolerance data
    rows:
      - [{l: Underdely tolerance, v: "5.0", w: 5, d: "%"}, {l: Overdely tolerance, v: "5.0", w: 5, d: "%", n: 6}]
      - [{cb: false, l: Unlimited overdely}]
notes:
  - "**Production Supervisor** `MARC-FEVOR` ผู้คุมงานผลิต ใช้กรองใบสั่งผลิตในรายงาน"
  - "**Prod.Sched.Profile** `MARC-SFCPF` กำหนดว่าระบบทำอะไรให้อัตโนมัติตอนสร้างและปล่อยใบสั่งผลิต ตั้งใน customizing"
  - "**Setup time** `MARC-RUEZT` และ **Interoperation** `MARC-TRANZ` ไม่ขึ้นกับจำนวน"
  - "**Processing time** `MARC-BEARZ` ต่อ **Base quantity** `MARC-BASMG`"
  - "**In-house production** `MARC-DZEIT` แบบไม่ขึ้นกับจำนวน ช่องเดียวกับ MRP 2"
  - "**Overdelivery tolerance** `MARC-UEETO` รับของจากการผลิตเกินได้กี่เปอร์เซ็นต์ ส่วน `MARC-UNETO` คือขาดได้กี่เปอร์เซ็นต์"
```

| สั่งผลิต | แบบขึ้นกับจำนวน | แบบไม่ขึ้นกับจำนวน (DZEIT = 3) |
|---|---|---|
| 100 ชิ้น | 0.5 + 2 × (100 ÷ 100) + 0.5 = 3 วัน | 3 วัน |
| 200 ชิ้น | 0.5 + 2 × (200 ÷ 100) + 0.5 = 5 วัน | 3 วัน (เร็วเกินจริง) |
| 20 ชิ้น | 0.5 + 2 × (20 ÷ 100) + 0.5 = 1.4 วัน | 3 วัน (เผื่อเกิน) |

ถ้าจำนวนที่สั่งแต่ละครั้งต่างกันมาก ให้ใช้แบบขึ้นกับจำนวน ถ้าสั่งใกล้เคียงกันทุกครั้ง ใช้แบบไม่ขึ้นกับจำนวนจะดูแลง่ายกว่า MRP ใช้เวลานี้วางวันของ planned order คร่าว ๆ โดยนับเป็นวันเต็ม 1.4 วันจึงใช้สองวันทำงาน พอเป็นใบสั่งผลิต ระบบคำนวณวันใหม่จากเวลาใน routing

ถ้ากรอกแบบหนึ่งแล้วเปลี่ยนไปกรอกอีกแบบ ระบบจะล้างค่าของแบบเดิม และขึ้น `MM 171` "Lot size dependent in-house production time will be reset" หรือ `MM 172` เมื่อเปลี่ยนในทางกลับกัน ถ้ามี routing แล้ว ไม่ต้องประมาณเวลาเอง ให้สั่ง scheduling ใน `CA02` แล้วโอนเวลาที่ได้มาใส่เป็นแบบขึ้นกับจำนวน [@help-d485b653]

## แต่ละช่องใครดูแล และผิดแล้วเกิดอะไร

| ช่อง | Table-Field | เจ้าของข้อมูล | ใครใช้ต่อ | ผิดแล้วเกิดอะไร |
|---|---|---|---|---|
| MRP Type | `MARC-DISMM` | วางแผน | MRP ทุกรอบ | ไม่มีข้อเสนอเลย หรือซื้อของที่ไม่มีใครใช้ |
| MRP Controller | `MARC-DISPO` | วางแผน | MD04, MD05, planned order | แผนไปขึ้นในรายการของคนอื่น จึงไม่มีใครตาม |
| Lot size, Rounding | `MARC-DISLS`, `MARC-BSTRF` | วางแผน + จัดซื้อ | จำนวนใน PR | สั่งไม่เต็มพาเลต หรือของล้นคลัง |
| Reorder Point | `MARC-MINBE` | วางแผน | Inventory Management, MRP | ของขาดก่อนสั่ง |
| Procurement type | `MARC-BESKZ` | วางแผน + ผลิต | MRP, costing | ของที่ต้องซื้อกลับได้ planned order ให้ผลิต |
| Planned Delivery Time | `MARC-PLIFZ` | จัดซื้อ | วันที่ใน PR | ของถึงช้าทุกครั้ง |
| GR Processing Time | `MARC-WEBAZ` | คลัง + QM | วันที่ของพร้อมใช้ | แผนบอกว่าใช้ได้แล้ว แต่ของยังตรวจรับไม่เสร็จ |
| In-house production time | `MARC-DZEIT` | ผลิต | วันเริ่ม planned order | แผนบอกว่าทัน แต่ผลิตจริงไม่ทัน |
| Strategy group, Consumption | `MARC-STRGR`, `MARC-VRMOD` | วางแผน + ขาย | `MD61`, ใบขาย | ผลิตเกิน เพราะนับทั้งแผนและใบขาย |
| Availability check | `MARC-MTVFP` | ขาย + วางแผน | SD, ใบสั่งผลิต | ยืนยันวันส่งผิด |
| Tolerance การผลิต | `MARC-UEETO` | ผลิต | รับของ 101 จากใบสั่งผลิต | รับเกินไม่ได้ หรือเกินไม่จำกัด |

::: dev ดึงค่าทั้งชุดด้วย SE16N
`MARC` มีฟิลด์วางแผนเกือบทั้งหมดในแถวเดียว ค้นด้วย `WERKS` กับ `DISMM` แล้วดูคอลัมน์ `DISPO DISLS BSTRF MINBE EISBE BESKZ SOBSL PLIFZ WEBAZ DZEIT FHORI STRGR MTVFP` ควรตรวจทุกเดือนว่ามีแถวที่ `BESKZ = F` แต่ `PLIFZ = 0` หรือแถวที่ `DISMM = VB` แต่ `MINBE = 0` หรือไม่ ถ้าต้องแก้หลายวัสดุพร้อมกันใช้ `MM17` หรือ BAPI (บทที่ 24) ห้ามเขียนลง `MARC` โดยตรง
:::

ถ้าต้องกรอกค่าชุดเดียวกันให้หลายสิบวัสดุ ใช้ MRP Profile ช่วยได้ (บทที่ 5) สร้าง profile ที่ `MMD1` และแก้ที่ `MMD2` ส่วน forecast profile ใช้ `MP80` และ `MP81`

## ข้อความที่เจอบ่อยใน view กลุ่มนี้

ข้อความทั้งหมดในตารางมาจาก message class M3 [@ds-m3]

| ข้อความ | สาเหตุ | วิธีแก้ |
|---|---|---|
| `M3 069` Enter the MRP controller | MRP Type นี้มีการวางแผน แต่ยังไม่ใส่ MRP Controller | ใส่ MRP Controller ใน MRP 1 |
| `M3 071` Enter the lot size (materials planning) | ไม่ใส่ Lot size | เลือก Lot size ใน MRP 1 |
| `M3 070` Enter the scheduling margin key | ไม่ใส่ SchedMargin key | ใส่ SchedMargin key ใน MRP 2 |
| `M3 284` Planned delivery time is 0 for ext. procured material | ลืมใส่ Plnd Deliv. Time | ใส่วันใน MRP 2 ถ้ากดผ่านทั้งที่เป็น 0 แผนจะคิดว่าสั่งวันนี้ได้ของวันนี้ |
| `M3 285` In-house production time is 0 for material produced in-house | ลืมใส่เวลาผลิต | ใส่เวลาใน MRP 2 หรือ Work Scheduling |
| `M3 286` Reorder level lower than safety stock | Reorder Point ต่ำกว่า Safety Stock | คำนวณ Reorder Point ใหม่ตามสูตรในหัวข้อ MRP 1 |
| `M3 290` Lot-sizing procedure needs max. stock level to be specified | ใช้ `HB` แต่ไม่ใส่เพดานสต็อก | ใส่ Maximum stock level ใน MRP 1 |
| `M3 295` Maximum lot size may not be smaller than rounding value | Maximum Lot Size เล็กกว่า Rounding value | แก้ให้ Maximum Lot Size ไม่น้อยกว่า Rounding value |
| `M3 440` Reorder point considered only with reorder point or time-phased planning | ใส่ Reorder Point ให้วัสดุที่ใช้ `PD` | ลบ Reorder Point หรือเปลี่ยน MRP Type |
| `M3 282` MRP controller & is not defined in plant & | ใส่รหัส MRP Controller ของ plant อื่น | กด F4 แล้วเลือกรหัสของ plant นี้ |

::: check ก่อนกด Save ในกลุ่ม MRP
- MRP Type ตรงกับลักษณะการใช้ของวัสดุ แม้จะ copy มาจากวัสดุอื่นก็ตรวจซ้ำ
- ของซื้อ (F) มี Plnd Deliv. Time และ GR Processing Time ส่วนของผลิต (E) มีเวลาผลิตแบบใดแบบหนึ่ง
- ของที่ใช้ `VB` มี Reorder Point และไม่ใช้ Lot size `EX`
- Rounding value ใส่เป็นหน่วยฐาน และตรงกับจำนวนที่ผู้ขายส่งได้จริง
- FERT มี Strategy group พร้อม Consumption mode และช่วงวัน
- HALB, FERT มี production version ถ้าอยู่บน S/4HANA
:::
