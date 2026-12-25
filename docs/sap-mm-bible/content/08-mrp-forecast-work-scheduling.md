# MRP 1 ถึง 4, Forecasting และ Work Scheduling

ทุกช่องใน view กลุ่มนี้ตอบคำถามเดียวกัน คือ "ของจะหมดเมื่อไร ต้องเติมเท่าไร เริ่มวันไหน และเติมจากที่ไหน" กรอกผิดช่องเดียว MRP ยังรันผ่าน ไม่มี error แต่เสนอซื้อผิดจำนวนหรือผิดวัน กว่าจะรู้ตัวก็ตอนของขาดหน้าไลน์หรือของล้นคลัง

บทนี้อธิบายทีละช่องว่าระบบเอาค่าไปคิดอย่างไร ส่วนการรัน MRP และการเดินจากแผนไปเป็นใบสั่งผลิตอยู่ในบทที่ 19

## เข้าใจวิธีคิดของ MRP ก่อนกรอก

MRP หาจำนวนที่ขาดก่อน แล้วค่อยปรับจำนวนด้วย lot size จากนั้นจึงคำนวณวัน สูตรตั้งต้นคือสต็อกใน plant บวกของที่กำลังจะเข้า ลบความต้องการทั้งหมด [@help-3138698562] ถ้าผลติดลบคือขาด และวันที่ของชิ้นที่ทำให้ติดลบจะกลายเป็นวันที่ต้องมีของ [@help-46abce53]

```flow
caption: MRP คิดสามจังหวะ หาจำนวนที่ขาด ปรับเป็น lot แล้วย้อนวัน ตัวเลขคือ RM-STEEL-001 ที่ต้องใช้ 1,200 KG วันที่ 21.12.2026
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

สต็อกที่นับเป็น "มีใช้" คือ unrestricted กับ quality inspection รวมถึง consignment ทั้งสองสถานะ ส่วน transfer, blocked และ restricted จะนับหรือไม่ขึ้นกับ customizing [@help-55fcbe53] เจอ MD04 บอกว่ามีของแต่คลังหยิบไม่ได้ ให้ดูก่อนว่าของนั้นค้างอยู่ในสถานะ QI หรือไม่

## MRP 1: จะวางแผนด้วยวิธีไหน และครั้งละเท่าไร

ข้อมูล MRP เก็บต่อ plant [@help-f514c453] เหล็กตัวเดียวกันที่ plant 1000 กับ 1100 จึงใช้ MRP Type คนละแบบได้ และการกรอก plant 1000 ไม่ช่วยอะไรให้ plant 1100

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
  - "**MRP Type** `MARC-DISMM` วิธีวางแผน ช่องที่สำคัญที่สุดของ view นี้"
  - "**Reorder Point** `MARC-MINBE` ใช้กับ MRP Type กลุ่ม reorder point เท่านั้น"
  - "**MRP Controller** `MARC-DISPO` คนที่ต้องเปิดดูและตามแผนของวัสดุนี้"
  - "**Lot size** `MARC-DISLS` วิธีรวมจำนวนที่ขาดเป็นใบ"
  - "**Rounding value** `MARC-BSTRF` ปัดจำนวนขึ้นเป็นทวีคูณของเลขนี้"
```

### MRP Type เลือกจากพฤติกรรมของวัสดุ

ความหมายของ MRP Type ไม่ได้ฝังอยู่ในตัวอักษร แต่อยู่ในตาราง `T438A` ที่ดูและแก้ได้ใน `OMDQ` ฟิลด์ `T438A-DISVF` บอกว่า type นั้นเป็นวิธีไหน คีย์ในตารางนี้คือชุดที่เจอในระบบมาตรฐาน บริษัทคุณอาจมีของตัวเองเพิ่ม

| MRP Type | วิธีคิด | เหมาะกับ | ต้องกรอกคู่กัน |
|---|---|---|---|
| `ND` | ไม่วางแผน | ของที่สั่งเองตามใจ เช่น NV-GLOVE-001 | ไม่มี |
| `PD` | MRP เต็มรูปแบบ คิดจากความต้องการล่วงหน้า | ของที่รู้ความต้องการจากแผนขายหรือ BOM เช่น เหล็ก โครง ตู้ | MRP Controller, Lot size, เวลา |
| `P1` ถึง `P4` | เหมือน `PD` แต่ตรึงแผนระยะใกล้ | ของที่เปลี่ยนแผนกลางคันแล้วเสียหาย | Planning time fence |
| `VB` | Reorder point กำหนดเอง | ของใช้สม่ำเสมอ มูลค่าต่ำ เช่น TG-LOCK-001 | Reorder Point |
| `VM` | Reorder point ให้ระบบคำนวณจาก forecast | เหมือน VB แต่มีหลายพันรายการจนตั้งเองไม่ไหว | Forecasting view, Service level |
| `V1`, `V2` | เหมือน VB, VM แต่ตั้งให้รวมความต้องการภายนอกได้ | ของที่ใช้สม่ำเสมอแต่มี order ใหญ่แทรก | เหมือนตัวแม่ |
| `VV` | Forecast-based ใช้ค่าพยากรณ์เป็นความต้องการ | ของสิ้นเปลืองที่ใช้ตามฤดูกาล | Forecasting view |
| `R1`, `R2` | Time-phased วางแผนเฉพาะวันที่กำหนด | ผู้ขายส่งของทุกวันพุธ | Planning cycle |
| `M0` ถึง `M4` | MPS แยกรันของสำคัญก่อน | สินค้าตัวหลักที่กำหนดจังหวะโรงงาน | เหมือน PD |

เรื่องที่ต้องรู้ก่อนเลือก

- **กลุ่ม PD** ดูความต้องการทุกชนิดในอนาคต ทั้งแผนขาย ใบสั่งขาย และชิ้นส่วนจาก BOM แล้วเสนอให้ของถึงทันวัน
- **กลุ่ม VB/VM** ไม่มองอนาคต ดูแค่ว่าสต็อกบวกของที่กำลังเข้าต่ำกว่า reorder point หรือยัง [@help-5697b653] ความต้องการจาก BOM และใบสั่งขายโผล่ใน MD04 ให้เห็น แต่ไม่ถูกคิด [@help-b697b653]
- **V1, V2** จะรวมความต้องการภายนอกจริงหรือไม่ อยู่ที่ช่อง Include ext. reqmts ใน `OMDQ` ว่าง = ไม่รวม, 1 = รวมทั้งช่วงวางแผน, 2 = รวมเฉพาะในช่วง replenishment lead time และต้องเลือกชนิดความต้องการที่จะให้รวมด้วย เช่น order reservation SAP มีตัวอย่างที่ใช้ V1 แล้วไม่เสนอซื้อเพราะค่าตรงนี้ [@help-3138697871] อย่าเชื่อแค่ชื่อ key
- **R1** ไม่สนว่าระหว่างรอบมีอะไรเปลี่ยน วัสดุถูกวางแผนเมื่อถึงวันตาม Planning cycle เท่านั้น [@help-6597b653]
- **Planning time fence** `MARC-FXHOR` นับเป็นวันทำงาน ข้อเสนอที่ขยับเข้ามาในรั้วจะถูกตรึงไหม และของที่ขาดในรั้วจะถูกเลื่อนไปท้ายรั้วหรือไม่เสนอเลย ขึ้นกับ firming type 0 ถึง 4 ที่ผูกกับ MRP Type [@help-15adce53] ค่าในวัสดุชนะค่าใน MRP group [@help-12adce53]

::: warn เปลี่ยนเป็น ND แล้วค่าเดิมหาย
พอเปลี่ยน MRP Type เป็น `ND` ระบบขึ้น `M3 073` "No materials planning: all relevant MRP fields will be reset" ค่าที่กรอกไว้ เช่น lot size กับ reorder point จะถูกล้าง จดค่าเดิมไว้ก่อนเสมอ ถ้าแค่อยากหยุดวางแผนชั่วคราว ใช้ Plant-sp.matl status ที่บล็อกเฉพาะ MRP แทน เพราะสถานะเดียวกันอาจบล็อกจัดซื้อและการผลิตไปด้วย
:::

### Reorder point คำนวณอย่างไร

Reorder point ต้องครอบคลุมของที่จะใช้ไประหว่างรอเติม บวก safety stock [@help-5697b653]

**Reorder Point = ใช้เฉลี่ยต่อวัน × ระยะเวลาเติมของ + Safety Stock**

ตัวอย่าง TG-LOCK-001 สมมติว่าใช้เฉลี่ยวันละ 10 ชิ้น

| ขั้น | คิด | ผล |
|---|---|---|
| Planned delivery time 18 วันปฏิทิน | 18 × 5 ÷ 7 | ราว 13 วันทำงาน |
| บวก GR 1 วัน และเวลาออกใบสั่งซื้อ 1 วัน | 13 + 1 + 1 | 15 วันทำงาน |
| ใช้ระหว่างรอ | 10 × 15 | 150 ชิ้น |
| เผื่อของช้าหรือใช้เร็วขึ้น 5 วัน | 10 × 5 | Safety stock 50 ชิ้น |
| Reorder point | 150 + 50 | **200 ชิ้น** |

จุดที่พลาดกันมากที่สุดคือใช้ `VB` คู่กับ lot size `EX` ในวิธีนี้จำนวนที่ขาดคือ reorder point ลบสต็อกที่มี [@help-b697b653] สต็อกเหลือ 190 ระบบจึงเสนอซื้อแค่ 10 ชิ้น ออก PO ไปแล้ววันรุ่งขึ้นใช้ไปอีก 10 ก็เสนออีก 10 จัดซื้อได้ใบจิ๋วทุกวัน ให้ใช้ lot size แบบจำนวนคงที่หรือเติมถึงเพดานแทน ซึ่งเป็นสองแบบที่ SAP ระบุว่ารองรับกับ reorder point [@help-5997b653]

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
  - "สต็อกต่ำกว่า 200 เมื่อไร การเบิกครั้งนั้นจะจดชื่อวัสดุเข้าคิว MRP"
  - "`FX` สั่งเท่าเดิมทุกครั้ง"
  - "ไม่กรอกจะเจอ `M3 289` \"The lot-sizing procedure requires a fixed lot size\""
```

ฝั่งคลังทำงานร่วมกับ VB ตลอดเวลา ทุกครั้งที่เบิกของ Inventory Management เทียบสต็อกกับ reorder point และจดวัสดุลง planning file เมื่อต่ำกว่า ข้อเสนอซื้อยังไม่เกิดทันที ต้องรอ MRP รอบถัดไป [@help-5997b653]

### Lot size: จำนวนที่ขาดเท่ากัน แต่ใบสั่งไม่เท่ากัน

ดูพฤติกรรมจากโจทย์เดียวกันง่ายที่สุด เหล็กมีสต็อก 1,000 KG และมีความต้องการสี่ครั้ง (โจทย์สมมติ แยกจากใบขาย 12345 และดูเฉพาะจำนวน ยังไม่ดูว่าสั่งทันไหม)

| วันที่ใช้ | 07.12 (จันทร์) | 10.12 (พฤหัส) | 16.12 (พุธ) | 21.12 (จันทร์) |
|---|---|---|---|---|
| ต้องใช้ KG | 1,200 | 240 | 600 | 1,200 |

| ค่าที่ตั้ง | 07.12 | 10.12 | 16.12 | 21.12 | รวมซื้อ | เหลือสิ้นงวด |
|---|---|---|---|---|---|---|
| `EX` เปล่า ๆ | 200 | 240 | 600 | 1,200 | 2,240 (4 ใบ) | 0 |
| `EX` + Rounding value 500 | 500 | ไม่ซื้อ | 1,000 | 1,000 | 2,500 (3 ใบ) | 260 |
| `EX` + Minimum 800 | 800 | ไม่ซื้อ | 800 | 800 | 2,400 (3 ใบ) | 160 |
| `EX` + Minimum 800 + Rounding 500 | 1,000 | ไม่ซื้อ | 1,000 | 1,000 | 3,000 (3 ใบ) | 760 |
| `FX` Fixed lot size 1,000 | 1,000 | ไม่ซื้อ | 1,000 | 1,000 | 3,000 (3 ใบ) | 760 |
| `WB` รายสัปดาห์ | 440 | รวมแล้ว | 600 | 1,200 | 2,240 (3 ใบ) | 0 |
| `MB` รายเดือน | 2,240 | รวมแล้ว | รวมแล้ว | รวมแล้ว | 2,240 (1 ใบ) | 0 |

อ่านบรรทัดที่สอง วันที่ 07.12 ขาด 200 ปัดเป็น 500 จึงเหลือ 300 ใช้วันที่ 10.12 ไป 240 เหลือ 60 พอถึง 16.12 ขาด 540 ปัดเป็น 1,000 ส่วนบรรทัด Minimum 800 + Rounding 500 คือกับดัก ผู้ขายรับขั้นต่ำ 800 แต่ระบบปัดต่อเป็น 1,000 ทุกครั้ง เพราะคิด lot size ก่อน แล้วเผื่อ scrap แล้วจึงปัดเศษเป็นขั้นสุดท้าย [@help-f297b653]

| Lot size | ระบบทำอะไร | ใช้เมื่อ | ช่องที่ต้องกรอก |
|---|---|---|---|
| `EX` | สั่งเท่าที่ขาดพอดี ความต้องการวันเดียวกันรวมเป็นก้อนเดียว | ของแพง ของใหญ่ ของที่ผลิตเองตามแผน | ไม่บังคับ |
| `FX` | สั่งก้อนละเท่าเดิม ก้อนเดียวไม่พอก็ออกหลายใบในวันเดียวกัน | ขายยกพาเลต ยกถัง | Fixed lot size `MARC-BSTFE` |
| `HB` | เติมให้ถึงเพดานสต็อก | ถังเก็บ ชั้นวางที่มีพื้นที่จำกัด | Maximum stock level `MARC-MABST` |
| `TB`, `WB`, `MB` | รวมความต้องการในวัน สัปดาห์ หรือเดือนเดียวกัน ของถึงวันแรกที่ต้องใช้ [@help-cb97b653] | ของถูก ค่าขนส่งต่อเที่ยวแพง | ไม่บังคับ |
| `SP`, `WI`, `DY`, `GR` | หาจุดคุ้มระหว่างค่าสั่งซื้อกับค่าเก็บ | มีข้อมูลต้นทุนจริง ซึ่งโรงงานส่วนใหญ่ไม่มี | LS-independent costs, Storage costs ind. |

`HB` ให้เลขต่างกันตามวิธีวางแผน ตัวอย่างของ SAP มีเพดาน 5,000 reorder point 2,000 สต็อก 1,000 และความต้องการรวม 4,000 ถ้าไม่รวมความต้องการภายนอกจะสั่ง 5,000 − 1,000 = 4,000 ถ้ารวมจะสั่ง 5,000 และถ้าตั้งเป็น variant 1 คือให้เต็มเพดานหลังจ่ายครบ จะสั่ง 8,000 [@help-c897b653] ทดสอบด้วยข้อมูลจริงก่อนใช้ `HB` กับ PD ทุกครั้ง

::: tip ช่องที่คนสับสนบ่อย
**Rounding value** ใช้กับหน่วยฐาน เหล็กสั่งเป็น TO แต่ Rounding value ต้องคิดเป็น KG ถ้าผู้ขายส่งเป็นม้วนละครึ่งตันให้ใส่ 500 ไม่ใช่ 0.5 · **Rounding Profile** ใช้เมื่อจุดปัดเป็นขั้นบันได เช่น ตั้งแต่ 2 ชิ้นปัดทีละ 5 ตั้งแต่ 32 ชิ้นปัดทีละ 40 ความต้องการ 7 จึงสั่ง 10 ส่วน 74 สั่ง 80 [@help-f597b653] · **Maximum Lot Size** เป็นเพดานต่อใบ [@help-dca5bb53] ขาดมากกว่านั้นระบบซอยเป็นหลายใบ ยอดรวมไม่ลด
:::

วิธีคิดของแต่ละ key เก็บที่ `T439A` ดูใน `OMI4` ฟิลด์ `T439A-LOSVF` บอกว่าเป็นกลุ่ม static, period หรือ optimum และตั้งได้ว่าใช้ช่วงสั้นแบบหนึ่ง ช่วงยาวอีกแบบหนึ่ง

### Assembly scrap

`MARC-AUSSS` คือเปอร์เซ็นต์ของเสียของตัวที่กำลังผลิต ต้องการของดี 200 ชิ้น scrap 10% ระบบสั่งผลิต 220 [@help-79abce53] ใส่ที่ตัวแม่เท่านั้น ถ้าของเสียเกิดกับชิ้นส่วนตัวเดียว ใช้ Component scrap ใน MRP 4 หรือใน BOM แทน

## MRP 2: เติมจากไหน ใช้เวลาเท่าไร กันไว้เท่าไร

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
  - "**Prod. stor. location** `MARC-LGPRO` ที่ซึ่งใบสั่งผลิตจะเบิกวัสดุนี้"
  - "**Backflush** `MARC-RGEKZ` ตัดสต็อกอัตโนมัติตอนยืนยันการผลิต"
  - "**Storage loc. for EP** `MARC-LGFSB` คลังที่เติมให้ใน PR"
  - "**Plnd Deliv. Time** `MARC-PLIFZ` นับเป็น**วันปฏิทิน**"
  - "**GR Processing Time** `MARC-WEBAZ` นับเป็น**วันทำงาน**"
  - "**SchedMargin key** `MARC-FHORI` ระยะเผื่อก่อนและหลังผลิต"
  - "**Safety Stock** `MARC-EISBE` ระบบกันไว้ ไม่เอาไปจ่ายความต้องการ"
  - "**Safety time ind.** `MARC-SHFLG` เผื่อด้วยเวลาแทนจำนวน"
```

### Procurement type และ Special procurement

ค่าตั้งต้นของ Procurement type มาจาก Material Type [@help-8d1eba53] ROH ได้ F, HALB และ FERT มักได้ E หรือ X ถ้าเป็น X แล้วไม่มี quota arrangement ระบบถือว่าผลิตเอง [@help-8d1eba53] ของที่เคยซื้อได้แต่ MRP ดันออก planned order ให้ผลิต มักติดที่ตัวอักษร X ตัวนี้

Special procurement เป็น key ที่ตั้งต่อ plant ใน `OMD9` เก็บที่ `T460A` เลขที่เห็นบ่อยในระบบมาตรฐานคือชุดนี้ ให้กด F4 ดูของ plant ตัวเองก่อนใช้

| Key | ความหมาย | ใช้กับ E/F | MRP ทำต่ออย่างไร |
|---|---|---|---|
| `10` | Consignment | F | PR เป็น consignment สต็อกยังเป็นของผู้ขาย |
| `30` | Subcontracting | F | PR จ้างทำ พร้อมรายการชิ้นส่วนที่ต้องส่งให้ผู้รับจ้าง |
| `40` | Stock transfer จาก plant อื่น | F | ขอโอน และสร้างความต้องการที่ plant ต้นทาง |
| `50` | Phantom assembly | E | ข้ามตัวเอง ส่งความต้องการลงชิ้นส่วนทันที [@help-6cb3bb53] |
| `52` | Direct production | E | ออกใบสั่งผลิตของลูกตามใบแม่ [@help-0706c453] |

ถ้าใส่ key ที่ขัดกับ Procurement type ระบบเตือนด้วยข้อความอย่าง `M3 393` "With special procurement &, use procurement type F" และถ้า plant นั้นไม่มี key นี้จะเจอ `M3 392`

### เวลา: สามช่องที่นับวันคนละแบบ

นี่คือต้นเหตุของ "ระบบบอกให้สั่งช้าไปสามวัน" วันของฝ่ายจัดซื้อนับวันทำงาน Planned delivery time นับวันปฏิทิน GR processing time กลับมานับวันทำงาน [@help-e007b953]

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

- เวลาของฝ่ายจัดซื้ออยู่ที่ plant parameters (`OMDT`) ไม่ได้อยู่ใน material master [@help-e007b953] เปลี่ยนแล้วกระทบทุกวัสดุใน plant
- ปกติระบบคิดย้อนจากวันที่ต้องใช้ ถ้าวันเริ่มตกอยู่ในอดีต จะเปลี่ยนเป็นคิดเดินหน้าจากวันนี้แทน [@help-88abce53] ผลคือของถึงช้ากว่าที่ต้องใช้ และ MD04 ขึ้น exception message
- กลุ่ม reorder point คิดเดินหน้าตั้งแต่แรก [@help-e007b953]
- ของที่ผลิตเองใช้ In-house production time `MARC-DZEIT` เป็นวันทำงาน ส่วน opening period ใน SchedMargin key (`T436A`) ใช้หาแค่วันที่ควรเปิดใบ ไม่ได้บวกเข้าในเวลาผลิต [@help-91abce53] ตัวอย่างอยู่ในบทที่ 19

Planned Delivery Time เหมือนกันมีอยู่ใน purchasing info record ด้วย (บทที่ 7) โดยปกติ MRP ใช้ค่าจาก material master ส่วน PO ใช้ค่าจาก info record สองค่าที่ไม่ตรงกันทำให้แผนกับ PO จริงห่างกันเรื่อย ๆ ถ้าต้องการให้ MRP ใช้เวลาจากแหล่งซื้อ ต้องติ๊ก Sched. Info./Agmt. ในส่วน External procurement ของ MRP group [@help-9f7db653] และ MRP ต้องหาแหล่งซื้อเจอ

### Safety stock กับ Safety time

| เครื่องมือ | กันอะไร | ตัวอย่าง |
|---|---|---|
| Safety Stock `MARC-EISBE` | จำนวน กันของเสียและยอดใช้พุ่ง | กัน 200 KG สต็อก 1,000 เหลือให้แผนใช้ 800 |
| Safety time `MARC-SHZET` | วัน กันผู้ขายส่งช้า | ใส่ 2 วันทำงาน ความต้องการ 21.12 ถูกคิดเป็น 17.12 [@help-8aaace53] |
| Coverage profile `MARC-RWPRO` | จำนวนวันที่ต้องมีของพอใช้ ขยับตามยอดใช้จริง | ใช้วันละ 15 เป้า 5 วัน = 75 ชิ้น [@help-4dacce53] |

Safety time ไม่ทำงานถ้าไม่ใส่ Safety time ind. เลข 1 คือเผื่อเฉพาะความต้องการจากแผนและใบสั่งขาย เลข 2 คือเผื่อทุกความต้องการ ใน PD ที่ตั้ง safety stock 200 แล้วสต็อกเหลือ 150 ระบบจะเสนอซื้อเติม safety stock ทั้งที่ยังไม่มีใครต้องการของ ต่างจาก VB ที่ใช้ safety stock เป็นแค่ตัวเตือน จำนวนที่สั่งไม่ได้คิดจากมัน [@help-b697b653]

::: s4 Safety stock ใน S/4HANA เลือกวิธีได้
S/4HANA มีวิธีเก็บ safety stock สามแบบ คือคงที่ เปลี่ยนตามช่วงเวลา และกำหนดเป็นจำนวนวันตามช่วงเวลา [@help-c6f52b36] ถ้าเลือกแบบเปลี่ยนตามช่วงเวลา จะใช้ Coverage profile, Safety time และ Safety time profile ร่วมไม่ได้ [@help-6a26380f]
:::

## MRP 3: แผนกับใบสั่งขายหักล้างกันอย่างไร

```sapgui
caption: MRP 3 ของตู้สำเร็จรูป strategy 40 วางแผนล่วงหน้าแล้วให้ใบสั่งขายกินแผน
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
  - "**Period Indicator** `MARC-PERKZ` ช่วงของข้อมูลใช้และ forecast M เดือน, W สัปดาห์, T วัน, P งวดตาม Fiscal Year Variant"
  - "**Strategy group** `MARC-STRGR` ชี้ไปที่ `T461P` แล้วไป strategy ใน `T461S`"
  - "**Consumption mode** `MARC-VRMOD` ใบสั่งขายมองหาแผนไปทางไหน"
  - "**Bwd/Fwd consumption per.** `MARC-VINT1`, `MARC-VINT2` มองได้ไกลกี่วันทำงาน"
  - "**Availability check** `MARC-MTVFP` ช่องเดียวกับใน Sales view (บทที่ 9)"
  - "**Tot. repl. lead time** `MARC-WZEIT` เวลาเติมรวมทุกชั้นของ BOM เป็นวันทำงาน ที่นี่คือเหล็ก 12 + โครง 3 + ประกอบ 2"
```

### Strategy group

Strategy บอกสองเรื่อง คือแผนขาย (planned independent requirements หรือ PIR จาก `MD61`) สั่งผลิตได้ไหม และเมื่อมีใบสั่งขายเข้ามา ใบนั้นเพิ่มความต้องการหรือกินแผนที่มีอยู่ ตาราง `T461S` จับคู่ requirements type ของฝั่งแผนกับฝั่งขาย [@help-9c22bf53]

| Strategy | แผน / ขาย | พฤติกรรม | เหมาะกับ |
|---|---|---|---|
| `10` | LSF / KSL | ผลิตตามแผนล้วน ใบสั่งขายไม่มีผลกับแผน | ของขายเร็ว สต็อกตามฤดูกาล |
| `20` | ไม่มี / KE | ไม่มีแผน ผลิตเมื่อมีใบสั่งขาย สต็อกผูกกับใบนั้น | ของสั่งทำ |
| `40` | VSF / KSV | วางแผนไว้ก่อน ใบสั่งขายเข้ามากินแผน ถ้าขายเกินแผนก็เพิ่มความต้องการ | สินค้ามาตรฐาน เช่น FG-CABINET-001 |
| `50` | VSE / KEV | วางแผนชิ้นส่วนล่วงหน้า ประกอบเมื่อมีใบสั่งขาย | ประกอบเร็ว ชิ้นส่วนรอนาน |
| `70` | VSFB | วางแผนที่ตัวชิ้นส่วนเอง | โครง SF ที่ใช้ร่วมหลายรุ่น |

ถ้าไม่ใส่ Strategy group ที่วัสดุ ใช้ตัวที่ผูกไว้กับ MRP group (`OPPR`) ได้ [@help-6623bf53] ถ้าไม่มีทั้งสองที่ คนกรอก `MD61` ต้องใส่ requirements type เอง

### Consumption: ช่องที่ทำให้ผลิตเกินโดยไม่มีใครรู้

ดูตัวเลข (อีกสถานการณ์หนึ่ง ไม่ใช่ใบขาย 12345) แผนวันจันทร์ 14.12 จำนวน 100 ตู้ ลูกค้าสั่ง 30 ตู้ ต้องการวันพฤหัส 17.12

| ตั้งค่า | ระบบคิด | ความต้องการรวม |
|---|---|---|
| Mode 2, ถอยหลัง 5 เดินหน้า 5 | มองจาก 17.12 ถอยไป 5 วันทำงานถึง 10.12 เจอแผน 14.12 หัก 30 | แผน 70 + ขาย 30 = **100** |
| ไม่ใส่ช่วงวัน | หักได้เฉพาะแผนที่ตรงวันเดียวกัน [@help-5a23bf53] ไม่เจอ | แผน 100 + ขาย 30 = **130** |

Mode 1 มองย้อนหลังอย่างเดียว, 2 ย้อนหลังแล้วเดินหน้า, 3 เดินหน้าอย่างเดียว, 4 เดินหน้าแล้วย้อนหลัง ถ้าแผนลงเป็นวันจันทร์ของแต่ละสัปดาห์ ช่วงต้องกว้างอย่างน้อย 5 วันทำงาน ถ้าลงเป็นวันแรกของเดือนต้องกว้างราว 22 วัน

::: s4 Mode ที่เพิ่มมาใน S/4HANA
นอกจาก 1 ถึง 4 แล้ว เอกสารของ S/4HANA มี Period-based consumption เพิ่ม ใบสั่งขายกินแผนภายในช่วงเวลาเดียวกัน [@help-777bbb53] ตรวจใน F4 ว่า release ของคุณมีหรือยัง
:::

### Availability check

ช่องนี้คุมสองระบบ ทั้งวันที่ยืนยันให้ลูกค้า และการตรวจชิ้นส่วนตอนปล่อยใบสั่งผลิต ค่าที่ SAP ส่งมาให้ `01` เก็บยอดรวมรายวันและตรวจโดยดู replenishment lead time ส่วน `02` เก็บความต้องการแยกรายการและตรวจโดยไม่ดู lead time [@help-2c24bf53] แบบที่ดู lead time ถือว่าความต้องการที่ไกลกว่า lead time มีของเสมอ ถ้าลืมใส่ Tot. repl. lead time ระบบใช้ In-house production time แทน [@help-76adce53] ตู้ที่ต้องรอจริง 17 วันจึงถูกยืนยันได้ตั้งแต่วันที่ 2

::: s4 `01` แบบยอดรวมใช้กับ MRP Live ไม่ได้
MRP Live อ่านเฉพาะความต้องการแบบแยกรายการ ต้องเลิกใช้ checking group ที่สร้างยอดรวม (total requirements) ก่อน [@help-b53c0156] ของที่ย้ายมาจาก ECC มักติด `01` อยู่เต็มระบบ ใส่ไว้ในรายการตรวจก่อนขึ้น S/4HANA
:::

## MRP 4: BOM, ของเลิกใช้ และการแยกคลัง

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
  - "**Selection method** `MARC-ALTSL` ว่าง ตามจำนวน, 1 ตามวันที่, 2 ตาม production version, 3 เฉพาะ production version"
  - "**Component scrap** `MARC-KAUSF` ของเสียของตัวนี้เมื่อเป็นชิ้นส่วน ค่าใน BOM ชนะ"
  - "**Individual/coll.** `MARC-SBDKZ` 1 แยกตามใบสั่งขาย, 2 รวมกอง, ว่าง ได้ทั้งสอง"
  - "**ProdVersions** สร้าง production version ได้จากตรงนี้ เก็บที่ `MKAL`"
  - "**MRP dep.requirements** `MARC-AHDIS` ค่า 1 ทำให้ไม่วางแผนความต้องการจาก BOM"
  - "**Discontin. ind.** `MARC-KZAUS` กับ `MARC-AUSDT` และ `MARC-NFMAT`"
  - "**REM Profile** `MARC-SFEPR` ใช้กับการผลิตต่อเนื่อง (`MFBF`)"
  - "**SLoc MRP indicator** `MARD-DISKZ` 1 ไม่นับคลังนี้, 2 วางแผนแยก"
```

**Component scrap** ใช้คู่กับ Assembly scrap ได้และคูณทบกัน ตัวอย่างของ SAP ต้องการ 200 ตัวแม่เผื่อ 10% ชิ้นส่วนเผื่ออีก 10% ต้องเตรียมชิ้นส่วน 242 ไม่ใช่ 240 [@help-7cabce53]

**Discontinued parts** ใช้เมื่อเปลี่ยนรุ่นชิ้นส่วนแต่อยากใช้ของเก่าให้หมดก่อน สมมติจะเลิกใช้กล่อง PK-CARTON-001 แล้วไปใช้กล่องรุ่นใหม่ ใส่ Discontin. ind. = 1, วันที่เลิก และ Follow-up matl. ที่กล่องเก่า ตั้งแต่วันนั้น MRP ไม่เสนอซื้อตัวเก่า และเมื่อสต็อกหมด ความต้องการจาก BOM จะย้ายไปตัวใหม่ เงื่อนไขคือทั้งสองตัวต้องวางแผนแบบ MRP และหน่วยฐานต้องตรงกัน ระบบย้ายเฉพาะความต้องการจาก BOM กับ reservation ที่มาจาก BOM ไม่ย้ายใบสั่งขาย [@help-2284c653] ของที่ใช้ `VB` อย่าง TG-LOCK-001 จึงต้องเปลี่ยนผ่าน BOM เอง

**Storage location MRP** ใน ECC ใช้กันคลังบางแห่งออกจากการวางแผน เช่น คลังของเสีย หรือให้คลังหน้างานมี reorder point ของตัวเอง ค่าเก็บที่ `MARD` จึงต้องระบุ storage location ตอนเปิด view ไม่อย่างนั้นกรอบนี้ไม่ขึ้น

::: s4 วางแผนระดับ storage location ไม่มีแล้ว ใช้ MRP area แทน
MRP ใน S/4HANA วางแผนแค่ระดับ plant กับ MRP area [@help-3138698309] คลังที่เคยใส่ค่า 1 หรือ 2 ต้องจัดเป็น MRP area ก่อนย้ายระบบ จอและเอกสารบางหน้าของ S/4HANA ยังพูดถึงช่องเดิมอยู่ อย่าให้ช่องที่มองเห็นทำให้เข้าใจว่ายังทำงาน
:::

::: s4 S/4HANA ต้องมี production version
MRP เลือก BOM ผ่าน production version ที่ยังใช้ได้เท่านั้น ถ้าไม่มีจะขึ้น exception 52 "No BOM selected" [@help-3138697806] ค่าใน Selection method แบบอื่นจึงไม่ช่วย วิธีสร้างทีละตัวและทีละมากอยู่ในบทที่ 19
:::

## MRP area: เมื่อ plant เดียวต้องวางแผนหลายกอง

MRP area มีสามแบบ คือทั้ง plant, กลุ่ม storage location และผู้รับจ้าง storage location หนึ่งอยู่ได้ MRP area เดียว [@help-667ac053] วัสดุที่ต้องการค่าต่างจาก plant ให้กดปุ่ม MRP areas ใน MRP 1 แล้วสร้าง segment ข้อมูลเก็บที่ `MDMA` มี `MDMA-DISMM`, `MDMA-MINBE`, `MDMA-DISLS`, `MDMA-PLIFZ` ของตัวเอง

::: warn เปิดแล้วปิดไม่ได้
การเปิดใช้ MRP area ทำทั้ง client และย้อนกลับไม่ได้ [@help-1c98b653] ลองในเครื่องทดสอบให้จบก่อน ปุ่ม MRP areas จะมองเห็นก็ต่อเมื่อเปิดใช้แล้ว [@help-f514c453]
:::

## Forecasting: ให้ระบบคำนวณจากประวัติการใช้

view นี้จำเป็นเมื่อ MRP Type คำนวณจากการพยากรณ์ (`VM`, `V2`, `VV`, `R2`) ถ้าใช้ `PD` หรือ `VB` เปิดเมื่ออยากได้ตัวเลขช่วยตัดสินใจ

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
  - "ช่วงเวลาของข้อมูลใช้ ต้องตรงกับที่เก็บประวัติไว้"
  - "**Reference material** ของใหม่ยังไม่มีประวัติ ยืมประวัติรุ่นเดิมมาใช้ เก็บที่ `MARC-VRBMT`"
  - "**Hist. periods** `PROP-PERAN` ใช้ข้อมูลย้อนหลังกี่ช่วง"
  - "**Fixed periods** `PROP-FIMON` ช่วงแรกที่ห้ามเปลี่ยนค่าเมื่อคำนวณใหม่"
  - "**Tracking limit** `PROP-SIGGR` เกินนี้ระบบเตือนว่าโมเดลไม่เหมาะ"
  - "ค่าถ่วงน้ำหนัก ยิ่งสูงยิ่งไวต่อข้อมูลล่าสุด"
  - "กดคำนวณทันทีเพื่อดูผลก่อนบันทึก"
```

- เลือกโมเดลจากรูปร่างของการใช้ คงที่ แนวโน้ม ฤดูกาล หรือแนวโน้มบวกฤดูกาล [@help-496db653]
- ค่า default ของตัวถ่วงคือ alpha 0.2, beta 0.1, gamma 0.3, delta 0.3 [@help-676db653] อย่าปรับจนกว่าจะดูผลของค่า default แล้ว
- ระบบวัดว่าโมเดลยังแม่นอยู่ไหมด้วย tracking signal คือค่าสัมบูรณ์ของผลรวมความคลาดเคลื่อนหารด้วย MAD ค่า limit เริ่มต้น 4.00 [@help-a66db653]
- กับ `VM` ผลลัพธ์จะไปปรับ Reorder Point และ Safety Stock ให้เอง และจะเขียนลงเมื่อกดบันทึกวัสดุเท่านั้น [@help-c138c353] ดูผลแล้วออกโดยไม่ save ก็เท่ากับไม่ได้ทำ
- safety stock ที่ระบบคำนวณมาจาก service level กับความแม่นของ forecast ถ้าไม่มี safety stock เลย โอกาสมีของพอระหว่างรอเติมราวครึ่งเดียว [@help-e56db653]

รันรายตัวด้วย `MP30` รันทั้ง plant ด้วย `MP38` ปกติตั้งเป็น background job ต้นงวด ก่อน MRP พารามิเตอร์เก็บใน `PROP` โดยมี `MAPR` จับคู่วัสดุกับ plant ไปหา ส่วนค่าพยากรณ์รายงวดอยู่ใน `PROW` กด F1 ที่ช่องจะเห็นชื่อ `MPOP` ซึ่งเป็นโครงสร้างของจอ ไม่ใช่ตาราง (บทที่ 22) ประวัติการใช้มาจาก movement type ที่นับเป็น consumption (บทที่ 17) ถ้าคลังเบิกผิด movement type forecast ก็ผิดตาม ข้อความที่เจอเมื่อรัน MRP แล้วยังไม่มี forecast คือ 61 059 "Please carry out forecast for material & in plant &"

## Work Scheduling: ข้อมูลของฝ่ายผลิต

เปิดเฉพาะของที่ผลิตเอง (HALB, FERT) เวลาผลิตมีสองแบบให้เลือกใช้อย่างใดอย่างหนึ่ง คือขึ้นกับจำนวน กับไม่ขึ้นกับจำนวน [@help-1115c453]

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
  - "**Production Supervisor** `MARC-FEVOR` กลุ่มคนคุมงานผลิต ใช้คัดใบสั่งผลิตในรายงาน"
  - "**Prod.Sched.Profile** `MARC-SFCPF` คุมงานอัตโนมัติตอนสร้างและปล่อยใบสั่งผลิต ตั้งใน customizing"
  - "**Setup time** `MARC-RUEZT` และ **Interoperation** `MARC-TRANZ` ไม่ขึ้นกับจำนวน"
  - "**Processing time** `MARC-BEARZ` ต่อ **Base quantity** `MARC-BASMG`"
  - "**In-house production** `MARC-DZEIT` แบบไม่ขึ้นกับจำนวน ช่องเดียวกับ MRP 2"
  - "**Overdelivery tolerance** `MARC-UEETO` รับของจากการผลิตเกินได้กี่เปอร์เซ็นต์ `MARC-UNETO` คือฝั่งขาด"
```

| สั่งผลิต | แบบขึ้นกับจำนวน | แบบไม่ขึ้นกับจำนวน (DZEIT = 3) |
|---|---|---|
| 100 ชิ้น | 0.5 + 2 × (100 ÷ 100) + 0.5 = 3 วัน | 3 วัน |
| 200 ชิ้น | 0.5 + 2 × (200 ÷ 100) + 0.5 = 5 วัน | 3 วัน (เร็วเกินจริง) |
| 20 ชิ้น | 0.5 + 2 × (20 ÷ 100) + 0.5 = 1.4 วัน | 3 วัน (เผื่อเกิน) |

เวลาทั้งสองแบบใช้วาง planned order แบบหยาบ พอเป็น production order ระบบคิดวันจาก routing จริง MRP วางแผนเป็นวันเต็ม 1.4 วันในทางปฏิบัติจึงกินสองวันทำงาน ถ้า lot ที่สั่งขึ้นลงมากให้ใช้แบบขึ้นกับจำนวน ถ้าคงที่ใช้แบบไม่ขึ้นกับจำนวน ดูแลง่ายกว่า

กรอกสองแบบพร้อมกันไม่ได้ ใส่แบบหนึ่งแล้วระบบล้างอีกแบบ พร้อมข้อความ `MM 171` "Lot size dependent in-house production time will be reset" หรือ `MM 172` สำหรับทิศตรงข้าม ถ้ามี routing แล้ว สั่ง scheduling ใน `CA02` แล้วโอนเวลาที่ได้กลับมาเป็นเวลาแบบขึ้นกับจำนวนได้ ไม่ต้องเดาเอง [@help-d485b653]

## ช่องไหนใครเป็นเจ้าของ และไปใช้ต่อที่ไหน

| ช่อง | Table-Field | เจ้าของข้อมูล | ใครใช้ต่อ | ผิดแล้วเกิดอะไร |
|---|---|---|---|---|
| MRP Type | `MARC-DISMM` | วางแผน | MRP ทุกรอบ | ไม่มีข้อเสนอเลย หรือซื้อของที่ไม่มีใครใช้ |
| MRP Controller | `MARC-DISPO` | วางแผน | MD04, MD05, planned order | แผนไปโผล่จอคนอื่น ไม่มีใครตาม |
| Lot size, Rounding | `MARC-DISLS`, `MARC-BSTRF` | วางแผน + จัดซื้อ | จำนวนใน PR | สั่งไม่ครบพาเลต หรือของล้น |
| Reorder Point | `MARC-MINBE` | วางแผน | Inventory Management, MRP | ของขาดก่อนสั่ง |
| Procurement type | `MARC-BESKZ` | วางแผน + ผลิต | MRP, costing | ออก planned order แทน PR |
| Planned Delivery Time | `MARC-PLIFZ` | จัดซื้อ | วันที่ใน PR | ของถึงช้าทุกครั้ง |
| GR Processing Time | `MARC-WEBAZ` | คลัง + QM | วันที่พร้อมใช้ | ของถึงแล้วแต่ยังเบิกไม่ได้ |
| In-house production time | `MARC-DZEIT` | ผลิต | วันเริ่ม planned order | แผนผลิตไม่ทันจริง |
| Strategy group, Consumption | `MARC-STRGR`, `MARC-VRMOD` | วางแผน + ขาย | `MD61`, ใบสั่งขาย | ผลิตซ้ำสองรอบ |
| Availability check | `MARC-MTVFP` | ขาย + วางแผน | SD, ใบสั่งผลิต | ยืนยันวันส่งผิด |
| Tolerance การผลิต | `MARC-UEETO` | ผลิต | รับของ 101 จากใบสั่งผลิต | รับเกินไม่ได้ หรือเกินไม่จำกัด |

::: dev ดึงค่าทั้งชุดด้วย SE16N
`MARC` มีฟิลด์วางแผนเกือบทั้งหมดในแถวเดียว ค้นด้วย `WERKS` กับ `DISMM` แล้วดูคอลัมน์ `DISPO DISLS BSTRF MINBE EISBE BESKZ SOBSL PLIFZ WEBAZ DZEIT FHORI STRGR MTVFP` คำถามที่ควรถามทุกเดือนคือ แถวที่ `BESKZ = F` แต่ `PLIFZ = 0` และแถวที่ `DISMM = VB` แต่ `MINBE = 0` มีกี่แถว แก้ทีละมากใช้ `MM17` หรือ BAPI (บทที่ 24) ห้ามเขียน `MARC` ตรง
:::

ใช้ MRP Profile เมื่อต้องกรอกชุดเดิมซ้ำหลายสิบวัสดุ (บทที่ 5) สร้างและแก้ profile ที่ `MMD1` และ `MMD2` ส่วน forecast profile ใช้ `MP80` และ `MP81`

## ข้อความที่เจอบ่อยใน view กลุ่มนี้

ข้อความจริงจาก message class M3 [@ds-m3]

| ข้อความ | สาเหตุ | แก้ที่ |
|---|---|---|
| `M3 069` Enter the MRP controller | MRP Type วางแผน แต่ไม่มีคนรับผิดชอบ | MRP 1 |
| `M3 071` Enter the lot size (materials planning) | ไม่ใส่ Lot size | MRP 1 |
| `M3 070` Enter the scheduling margin key | ไม่ใส่ SchedMargin key | MRP 2 |
| `M3 284` Planned delivery time is 0 for ext. procured material | ลืมใส่ Plnd Deliv. Time | MRP 2 ถ้ากดผ่านทั้งที่เป็น 0 แผนจะคิดว่าสั่งวันนี้ได้ของวันนี้ |
| `M3 285` In-house production time is 0 for material produced in-house | ลืมเวลาผลิต | MRP 2 หรือ Work Scheduling |
| `M3 286` Reorder level lower than safety stock | Reorder Point ต่ำกว่า Safety Stock | คำนวณใหม่ตามสูตรด้านบน |
| `M3 290` Lot-sizing procedure needs max. stock level to be specified | ใช้ `HB` แต่ไม่ใส่เพดาน | MRP 1 |
| `M3 295` Maximum lot size may not be smaller than rounding value | เพดานเล็กกว่าขั้นปัด | MRP 1 |
| `M3 440` Reorder point considered only with reorder point or time-phased planning | ใส่ Reorder Point ให้ `PD` | ลบค่าออก หรือเปลี่ยน MRP Type |
| `M3 282` MRP controller & is not defined in plant & | ใช้เลขของ plant อื่น | กด F4 เลือกใหม่ |

::: check ก่อนกด Save ในกลุ่ม MRP
- MRP Type ตรงกับพฤติกรรมของวัสดุ ไม่ใช่ copy ตามเพื่อน
- F มี Plnd Deliv. Time และ GR Processing Time, E มีเวลาผลิตแบบใดแบบหนึ่ง
- กลุ่ม VB มี Reorder Point และไม่ใช้ `EX`
- Rounding value เป็นหน่วยฐาน และตรงกับขั้นต่ำที่ผู้ขายรับจริง
- FERT มี Strategy group พร้อม Consumption mode และช่วงวัน
- HALB, FERT มี production version ถ้าอยู่บน S/4HANA
:::
