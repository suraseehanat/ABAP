# MM02 แก้ไขข้อมูล

MM02 ใช้แก้ข้อมูลที่มีอยู่แล้ว ถ้า view หรือ plant ที่ต้องการยังไม่เคยสร้าง ต้องเพิ่มด้วย MM01 ก่อน (บทที่ 5) เมื่อกด Save ใน MM02 ค่าใหม่มีผลกับทุกคนที่ใช้วัสดุตัวนั้นทันที ไม่มีขั้นรออนุมัติและไม่มีปุ่ม undo ถ้าแก้ผิดต้องพิมพ์ค่าเดิมกลับเอง ค่าเดิมดูได้จากประวัติการแก้ไขใน `MM04`

## ก่อนแก้: เอกสารที่เปิดค้างอยู่จะเปลี่ยนตามไหม

เอกสารส่วนใหญ่คัดลอกค่าจาก material master ไปเก็บไว้ในตัวเองตั้งแต่ตอนสร้าง แก้ master ทีหลัง เอกสารเก่าจึงไม่เปลี่ยนตาม แต่บางค่าระบบอ่านสดตอนลงรายการ เช่น ราคามาตรฐานกับ Valuation Class ใบรับของใบถัดไปจึงใช้ค่าใหม่ทันที ก่อนแก้ให้ดูตารางนี้ว่าค่าที่จะแก้เป็นแบบไหน และต้องบอกใคร

| ค่าที่แก้ | เอกสารที่เปิดค้างอยู่ | งานใหม่หลังแก้ |
|---|---|---|
| Purchasing Group `MARC-EKGRP` | PR และ PO เดิมยังเป็นกลุ่มเดิม ต้องเข้าไปแก้ในเอกสารเอง | PR ที่ MRP สร้างรอบถัดไปใช้กลุ่มใหม่ |
| Planned Deliv. Time `MARC-PLIFZ` | วันส่งใน PO เดิมไม่เปลี่ยน | MRP รอบถัดไปใช้ค่าใหม่คำนวณวันสั่งและวันส่งของใบเสนอซื้อ |
| Valuation Class `MBEW-BKLAS` | ถ้ายังมี PO หรือใบสั่งผลิตค้างอยู่ ระบบไม่ให้แก้ | ทุกการรับจ่ายหลังแก้ลงบัญชีตามคลาสใหม่ |
| Standard Price `MBEW-STPRS` | รับของตาม PO เดิมหลังจากนี้ก็คิดราคาใหม่ | คิดราคาใหม่เช่นกัน |
| คำอธิบาย `MAKT-MAKTX` | PO และใบขาย (SO) เดิมยังเป็นข้อความที่คัดลอกไว้ตอนสร้าง | เอกสารใหม่ใช้ข้อความใหม่ |
| Item Category Group `MVKE-MTPOS` ใช้หาชนิดรายการในใบขาย | SO เดิมไม่เปลี่ยน | SO ใหม่ได้ item category ตามค่าใหม่ |
| MRP Type `MARC-DISMM` | planned order เดิมยังอยู่จนกว่า MRP จะรันรอบใหม่ | ระบบจดวัสดุลง planning file คือรายชื่อที่ MRP รอบถัดไปต้องคำนวณใหม่ |
| Gross Weight `MARA-BRGEW` | ใบส่งของ (delivery) เดิมยังเป็นน้ำหนักเดิม | delivery ใหม่ใช้น้ำหนักใหม่ |

## เดินจอ MM02

พิมพ์ `MM02` แล้วกด Enter หรือเปิดเมนู Material Master แล้วเลือก Material > Change > Immediately จอแรกไม่ถาม Industry Sector กับ Material Type เพราะกำหนดไว้แล้วตั้งแต่ตอนสร้าง ใส่เลขวัสดุแล้วกด Enter ระบบเปิดจอ Select View(s) ให้ติ๊ก view ที่จะแก้ กด Enter อีกครั้งจึงถึงจอ Organizational Levels ให้ใส่ Plant แล้วกด Enter เข้าจอข้อมูล [@help-2bc1b953] บน Fiori ให้ค้นวัสดุจากหน้ารายการแทน ([](#fig:fiori-list))

```sapgui
caption: หน้าแรกของ MM02 ใส่เลขวัสดุแล้วเลือก view เหมือน MM01
tcode: MM02
title: Change Material (Initial Screen)
apptb: [{t: "Select View(s)", n: 2}, {t: "Organizational Levels", n: 3}, "Data"]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 20, f4: true, d: Steel sheet 1.2 mm, n: 1}]
  - group: Change Number
    rows:
      - [{l: Change Number, v: "", w: 14, f4: true, n: 4}]
status: {k: S, t: ""}
notes:
  - "พิมพ์เลข หรือกด F4 ค้นด้วยคำอธิบาย ระบบใส่เลขล่าสุดที่คุณเปิดไว้ให้ก่อน จึงต้องดูให้ดีก่อนกด Enter"
  - "เลือกเฉพาะ view ที่จะแก้ เพราะระบบ lock ข้อมูลตาม view ที่เปิด เปิดเกินแล้วคนอื่นแก้ส่วนนั้นไม่ได้"
  - "ระบบแก้เฉพาะ plant ที่ใส่ plant อื่นไม่เปลี่ยนตาม"
  - "ใส่เฉพาะบริษัทที่ใช้ engineering change management (หัวข้อท้ายบท) วันที่มีผลของเลขนี้ต้องไม่เกินวันนี้"
```

ถ้า change number มีวันที่มีผลในอนาคต MM02 จะไม่รับเลขนั้น [@help-2bc1b953] ให้ตั้งเวลาแก้ล่วงหน้าด้วย `MM12` แทน

ตัวอย่างต่อไปนี้ Siam Steel Supply แจ้งว่าเวลาส่งเหล็กเพิ่มจาก 14 วันเป็น 21 วัน ช่องที่ต้องแก้คือ Planned Deliv. Time ในแท็บ MRP 2 ช่องนี้เก็บแยกตาม plant

```sapgui
caption: แก้ Planned Deliv. Time ที่ plant 1000 แล้วกด Save ช่องสีเทาแก้จากจอนี้ไม่ได้
tcode: ""
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Purchasing, MRP 1, MRP 2, MRP 3, MRP 4]
active: 2
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 34, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant, n: 1}]
  - group: Procurement
    rows:
      - [{l: Procurement type, v: F, w: 3, ro: true, n: 2}, {l: Batch entry, v: "", w: 3, f4: true}]
      - [{l: Special procurement, v: "", w: 4, f4: true}, {l: Prod. stor. location, v: RM01, w: 6, f4: true}]
  - group: Scheduling
    rows:
      - [{l: In-house production, v: "", w: 4}, {l: Planned Deliv. Time, v: "21", w: 4, d: days, hot: true, n: 3}]
      - [{l: GR Processing Time, v: "1", w: 4, d: days}, {l: SchedMargin key, v: "000", w: 4, f4: true}]
status: {k: S, t: Material RM-STEEL-001 changed, n: 4}
notes:
  - "ดู plant ในหัวจอทุกครั้งก่อนแก้ คนแก้ผิด plant บ่อยกว่าแก้ผิดช่อง"
  - "Procurement Type ของ ROH เป็นสีเทา เพราะ Material Type นี้อนุญาตให้ซื้อจากภายนอกอย่างเดียว"
  - "พิมพ์ 21 ทับ 14 เก็บที่ `MARC-PLIFZ` หน่วยเป็นวันปฏิทิน"
  - "กด Save แล้วระบบกลับไปหน้าแรก พร้อมข้อความนี้ที่แถบล่าง (`M3 801`) ถ้าขึ้น `M3 810` No changes made แปลว่าไม่มีค่าไหนเปลี่ยน"
```

หลังแก้เวลาส่งยังมีงานต่ออีกสามเรื่อง

- **Info record ยังเป็น 14 วัน** MRP ใช้ 21 วันจาก `MARC-PLIFZ` แล้ว แต่ PO ใบใหม่อ่านเวลาส่งจาก info record ก่อน (บทที่ 7) จึงยังเสนอวันส่งแบบเดิม ให้จัดซื้อเปิด `ME12` ใส่ผู้ขาย 100001 วัสดุ purchasing organization 1000 และ plant 1000 ไปที่จอ Purch. Organization Data 1 แก้ Pl. Deliv. Time (`EINE-APLFZ`) เป็น 21 แล้วกด Save แถบล่างต้องขึ้น `06 335` Purchasing info record & & & & changed ถ้าซื้อจากหลายราย ให้แก้เฉพาะรายที่ส่งช้าลง
- **PO ที่ออกไปแล้วยังเป็นวันส่งเดิม** จัดซื้อต้องเข้าไปแก้เองทีละใบ
- **MRP รอบถัดไปจะเสนอให้สั่งเร็วขึ้น 7 วัน** บางรายการจึงอาจขึ้นวันสั่งที่ผ่านมาแล้ว ให้บอกผู้วางแผนล่วงหน้า

## แก้อะไรได้ แก้อะไรไม่ได้

ตารางนี้เป็นพฤติกรรมของระบบมาตรฐาน บริษัทอาจปิดช่องเพิ่มได้อีกด้วย field selection ใน `OMS9` ซึ่งกำหนดว่าช่องไหนบังคับ ซ่อน หรือดูได้อย่างเดียว หรือด้วยสิทธิ์ของผู้ใช้ (บทที่ 25)

| กลุ่ม | ข้อมูล | เงื่อนไขและเหตุผล | ต้องทำอะไรต่อ |
|---|---|---|---|
| แก้ได้เสมอ | Description, Old material number, ข้อความทุกชนิด | ไม่มีผลกับยอดหรือบัญชี | ไม่มี |
| แก้ได้เสมอ | Purchasing Group, MRP Type, Lot Size, Safety Stock, Lead Time, Storage Bin | มีผลตั้งแต่ MRP หรือเอกสารรอบถัดไป | แจ้งผู้วางแผน จัดซื้อ หรือคลังที่ใช้ค่านั้น |
| แก้ได้ มีคำเตือน | Material Group | `M3 531` เตือนว่าจัดซื้อใช้วัสดุนี้แล้ว ยอดซื้อเก่ากับใหม่จะอยู่คนละกลุ่มในรายงาน | แก้ตอนต้นงวด และแจ้งคนทำรายงาน |
| แก้ได้ มีคำเตือน | Order Unit | `M3 532` เตือนว่าหน่วยนี้ถูกใช้แล้ว info record เดิมยังเป็นหน่วยเก่า | แก้ info record ตามด้วย `ME12` |
| มีเงื่อนไข | Base Unit of Measure | ต้องไม่มีสต็อก PR และ PO | ดูหัวข้อถัดไป |
| มีเงื่อนไข | ลบหน่วยสำรอง | `M3 342` แปลว่าหน่วยยังถูกใช้อยู่ ส่วน `MM 349` แปลว่าหน่วยนี้อยู่ใน BOM | เปลี่ยนหน่วยใน BOM หรือเอกสารที่ใช้อยู่ก่อน แล้วค่อยลบ |
| มีเงื่อนไข | Material Type | MM02 ไม่มีช่องให้แก้ | ใช้ `MMAM` ดูหัวข้อ Material Type |
| มีเงื่อนไข | Valuation Class | ถ้ามีสต็อก PO หรือใบสั่งผลิต จะขึ้น `M3 368` | ดูหัวข้อ Valuation Class |
| มีเงื่อนไข | Price Control | เปลี่ยน S เป็น V ได้ทุกเมื่อ ส่วน V เป็น S มีข้อห้าม | ดูหัวข้อ Price Control |
| มีเงื่อนไข | ราคาของวัสดุที่มีสต็อก | MM02 ไม่ให้พิมพ์ราคาทับ เพราะมูลค่าสต็อกจะเปลี่ยนโดยไม่มีเอกสารบัญชี | ใช้ `MR21` หรือ `CK24` (บทที่ 11) |
| มีเงื่อนไข | Valuation Category ใช้แยกราคาของวัสดุเดียวกันเป็นหลายราคา (split valuation) | ถ้ามีสต็อกหรือเอกสารค้าง จะขึ้น `M3 194` [@help-3363506413] | เคลียร์ก่อน ถ้าเคลียร์ไม่ได้ให้สร้างเลขใหม่ |
| มีเงื่อนไข | Batch management | ถ้ามีสต็อกในงวดนี้หรืองวดก่อน จะขึ้น `M3 530` | ดูหัวข้อ Batch |
| มีเงื่อนไข | Serial Number Profile | ถ้ามี serial number แล้ว จะลบ profile ไม่ได้ | ดูหัวข้อ Batch และ Serial |
| มีเงื่อนไข | Profit Center | ถ้ามีสต็อกในงวดนี้หรืองวดก่อน จะขึ้น `MM 335` ซึ่งปกติเป็น error และ Save ไม่ได้ [@help-3363506002] เพราะยอดสต็อกเดิมยังอยู่ที่ profit center เก่า | รอจนไม่มีสต็อกทั้งสองงวด หรือให้บัญชีบริหาร (CO) ตัดสินใจและโอนยอด แล้วให้ทีม SAP ลดเป็นคำเตือนใน `OMT4` |
| แก้ไม่ได้ | Material Number | ทุกตารางใช้เลขนี้เป็น key | สร้างเลขใหม่ แล้วทำตามย่อหน้าใต้ตารางนี้ |
| แก้ไม่ได้ | Industry Sector | เลือกได้ครั้งเดียวตอนสร้าง | สร้างเลขใหม่ ถ้าจำเป็นจริง |
| แก้ไม่ได้ | view ที่สร้างไว้ผิด Plant หรือผิด Sales Org | แถวในตารางถูกสร้างไปแล้ว ไม่มีปุ่มลบ | ใส่ deletion flag ที่ระดับนั้น (บทที่ 15) |

ถ้าพิมพ์เลขวัสดุผิดตั้งแต่ตอนสร้าง ให้ดูก่อนว่ามีใครใช้เลขนั้นไปแล้วหรือยัง โดยดูสต็อกและเอกสารค้างใน `MD04` ดู BOM ใน `CS15` และดู info record ใน `ME1M`

- **ยังไม่มีใครใช้** เปิด MM01 สร้างเลขที่ถูก ใส่เลขที่ผิดในช่อง Copy from เพื่อไม่ต้องกรอกใหม่ (บทที่ 5) ส่วนเลขที่ผิด ให้ใส่ material status ที่ห้ามทุกงาน (05 ในชุดตัวอย่างของบทที่ 15) แล้วใส่ deletion flag ใน `MM06` เพราะ flag อย่างเดียวส่วนใหญ่แค่เตือน คนยังเลือกเลขนั้นไปใช้ได้
- **มีเอกสารหรือสต็อกแล้ว** สร้างเลขที่ถูกเหมือนกัน แล้วย้ายเอกสารค้าง BOM info record และสต็อกตามเจ็ดขั้นในหัวข้อ "เจอของซ้ำแล้วทำอย่างไร" ของบทที่ 27 โดยถือว่าเลขที่ผิดคือตัวที่จะเลิก

::: tip ช่องสีเทาอาจแก้ได้ ถ้ารู้ว่าเทาเพราะอะไร
สาเหตุที่เจอบ่อยมีหกข้อ คือเปิดด้วย MM03, เป็นราคาหรือยอดที่ระบบคำนวณเอง, Material Type หรือ MRP Profile กำหนดค่าไว้, field selection ตั้งให้ดูอย่างเดียว, ไม่มีสิทธิ์แก้ช่องนั้น และมีคนสั่ง Lock material ไว้ที่ตัววัสดุ [@help-97e3b653] บทที่ 26 มีวิธีไล่ทีละข้อ ถ้าอีกคนกำลังเปิดแก้อยู่ ระบบจะขึ้นข้อความบอกชื่อคนนั้นแทน ดูหัวข้อ lock ในบทนี้
:::

## เปลี่ยน Base Unit of Measure

ก่อนเริ่มให้ถามผู้ขอว่าต้องการอะไร คำขอแบบนี้ส่วนใหญ่แค่อยากพิมพ์ PO เป็นตัน กรณีนั้นไม่ต้องเปลี่ยน Base Unit ใส่หน่วยสำรอง 1 TO = 1,000 KG ตามบทที่ 6 ก็พอ

ถ้าต้องเปลี่ยน Base Unit จริง งานจะยากขึ้นมาก เพราะสต็อกทุกตารางเก็บเป็นหน่วยนี้ และระบบไม่แปลงยอดเก่าให้ SAP วางเงื่อนไขไว้ดังนี้ [@help-8114c453]

| สิ่งที่มีอยู่ | ผล |
|---|---|
| สต็อก | ห้ามเปลี่ยน |
| PR, PO หรือ scheduling agreement ของวัสดุนี้ | ห้ามเปลี่ยน |
| มีคนกำลังสร้างหรือแก้ PO ของวัสดุนี้ | ห้ามเปลี่ยนในตอนนั้น |
| ใบขอราคา (RFQ), info record, contract | ระบบเตือน แต่เปลี่ยนต่อได้ ต้องเข้าไปตรวจอัตราแปลงหน่วยในเอกสารเหล่านั้น |

นอกจากนี้ยังติดได้ถ้ามี EAN ผูกกับหน่วยเดิม (`M3 783`) มีข้อมูลการวางพาเลต (`MM 348`) หรือเป็น configurable material คือวัสดุที่เลือกสเปกตอนสั่ง (`M3 547`) [@ds-m3; @ds-mm]

วิธีทำคือเปิด MM02 ที่ Basic Data 1 พิมพ์หน่วยใหม่ทับแล้วกด Enter ถ้าเปลี่ยนได้ ระบบขึ้น `M3 188` "You are changing the base unit of measure from & to &" ให้กด Enter ยืนยันแล้ว Save ถ้าเปลี่ยนไม่ได้จะขึ้น `M3 189` และให้กด **Display errors** เพื่อดูรายการที่ขวางอยู่

```sapgui
caption: Display errors บอกว่าติดที่อะไร ถ้อยคำในรายการต่างกันตาม release ให้ดูชนิดเอกสารกับ plant
dialog:
  title: Display Errors
  body:
    - rows:
        - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}]
        - [{l: Base Unit of Measure, v: KG, w: 4, ro: true}, {t: "->"}, {v: TO, w: 4, ro: true, hot: true}]
    - table:
        sel: false
        cols: [{h: Type, w: 6}, {h: Object, w: 22}, {h: Plant, w: 6}, {h: Detail, w: 26}]
        rows:
          - [{v: Error, n: 1}, Stock, "1000", "1,500 KG"]
          - [{v: Error, n: 2}, Purchase order, "1000", "4500001234"]
          - [Error, Purchase requisition, "1000", "10000123"]
          - [{v: Warning, n: 3}, Info record, "", Vendor 100001]
  buttons: [{t: Continue, ok: true}]
notes:
  - "ต้องเคลียร์ให้ครบทุก plant เพราะ Base Unit ใช้ร่วมกันทั้งระบบ (ระดับ client)"
  - "เงื่อนไขของ SAP คือต้องไม่มี PO ของวัสดุนี้ การติ๊ก Delivery Completed ใน PO อย่างเดียวอาจไม่พอ ให้ลองใน QAS คือระบบทดสอบก่อน"
  - "บรรทัด Warning ไม่ขวางการเปลี่ยน แต่ต้องเข้าไปตรวจอัตราแปลงหน่วยใน info record ทีหลัง"
```

```flow
caption: ตัดสินใจเรื่อง Base Unit ส่วนใหญ่จบที่ออกเลขใหม่
nodes:
  - {id: q0, at: [0, 0], t: "ต้องการแค่ซื้อหรือขาย เป็นหน่วยอื่น", k: dec}
  - {id: alt, at: [1, 0], t: "เพิ่มหน่วยสำรอง", s: "Additional Data > Units of measure", k: sap}
  - {id: q1, at: [0, 1], t: "มีสต็อก PR PO ไหม", k: dec}
  - {id: chg, at: [1, 1], t: "MM02 เปลี่ยนได้เลย", s: "ตรวจ info record ต่อ", k: sap}
  - {id: q2, at: [0, 2], t: "เคลียร์ให้เป็นศูนย์ ได้จริงไหม", k: dec}
  - {id: clr, at: [1, 2], t: "เคลียร์แล้วค่อยแก้", s: "นำสต็อกออก แก้ นำกลับ", k: proc}
  - {id: new, at: [0, 3], t: "สร้างเลขใหม่", s: "ย้ายสต็อก แล้วปิดเลขเก่า", k: warn}
edges:
  - [q0, alt, ใช่]
  - [q0, q1, ไม่ใช่]
  - [q1, chg, ไม่มี]
  - [q1, q2, มี]
  - [q2, clr, ได้]
  - [q2, new, ไม่ได้]
```

ถ้าต้องสร้างเลขใหม่ที่ใช้หน่วยต่างจากเดิม จะโอนสต็อกด้วย movement type 309 (โอนจากเลขหนึ่งไปอีกเลข) ไม่ได้ เพราะ 309 บังคับให้สองเลขใช้หน่วยเดียวกัน (`M7 182`) ต้องตัดเลขเก่าออก แล้วรับเลขใหม่เข้าเป็นหน่วยใหม่โดยใส่มูลค่าเท่าเดิม ส่วนจะใช้ movement type คู่ไหนให้บัญชีเป็นคนกำหนด เหมือนในหัวข้อ Valuation Class ข้างล่าง

## เปลี่ยน Material Type ด้วย MMAM

MM02 ไม่มีช่องให้แก้ Material Type ต้องใช้ `MMAM` หรือเมนู Material > Change material type [@help-c514c453] ตัวอย่างนี้สมมติว่า TG-LOCK-001 เปิดเป็น HAWA (สินค้าซื้อมาขายไป) แต่ตอนนี้ใช้ประกอบตู้อย่างเดียว บัญชีจึงขอเปลี่ยนเป็น ROH (วัตถุดิบ) รูปนี้คือกรณีที่เคลียร์สต็อกและเอกสารค้างหมดแล้ว

```sapgui
caption: MMAM ใส่เลขวัสดุกับ type ใหม่ กด Enter แล้วกด Execute
tcode: MMAM
title: Change Material Type
apptb: [Execute]
body:
  - rows:
      - [{l: Material, v: TG-LOCK-001, w: 18, f4: true, d: Cabinet lock set}]
      - [{l: Old material type, v: HAWA, w: 6, ro: true, d: Trading goods, n: 1}]
      - [{l: New material type, v: ROH, w: 6, f4: true, d: Raw materials, n: 2}]
status: {k: W, t: You are changing material type from HAWA to ROH, n: 3}
notes:
  - "ระบบเติม type เดิมให้หลังกด Enter"
  - "ถ้า type ใหม่ใช้ Valuation Class คนละชุดกับ type เดิม ระบบเปิดหน้าต่างให้ใส่ Valuation Class ใหม่"
  - "`M3 182` เป็นคำเตือน กด Enter ยืนยัน แล้วจะขึ้น `M3 183` Material type changed แปลว่าเปลี่ยนสำเร็จ"
```

ระบบตรวจเงื่อนไขก่อนเปลี่ยน ข้อหลัก ๆ คือ [@help-1cb0c453]

- ถ้ายังมีสต็อก reservation หรือเอกสารจัดซื้อ type ใหม่ต้องลงบัญชีสต็อกเดียวกับ type เดิม และต้องคุมปริมาณกับมูลค่าแบบเดียวกันในทุก plant ตัวอย่างข้างบน HAWA ลงบัญชี 1130400 ส่วน ROH ลงบัญชี 1130100 (เลขบัญชีตัวอย่างของเล่มนี้) ถ้า TG-LOCK-001 ยังมีสต็อกจึงเปลี่ยนไม่ได้
- ถ้า type เดิมไม่มี Price Control แต่ type ใหม่บังคับใช้ Standard Price อย่างเดียว จะเปลี่ยนไม่ได้
- ถ้าวัสดุมี batch อยู่แล้ว type ใหม่ต้องรองรับ batch
- ถ้าวัสดุมีของอยู่ในคลังที่คุมด้วย WM (มี quant หรือ transfer requirement) type ใหม่ต้องมี Warehouse Management view
- type ใหม่ต้องไม่ใช่ชนิดที่ใช้กับ configurable material เท่านั้น

หลังเปลี่ยน ระบบล้างข้อมูลของแผนกที่ type ใหม่ไม่มี และแจ้งรายชื่อช่องที่กลายเป็นช่องบังคับ ให้ไปเติมใน MM02 [@help-1cb0c453] ถ้าเปลี่ยนจาก type เดิมไปเป็น type ที่เลือกไม่ได้ จะขึ้น `MG 049` ถ้าไม่มีสิทธิ์จะขึ้น `MG 062`

::: warn ก่อนกด Execute ใน production
เก็บภาพหน้าจอทุกแท็บของวัสดุเดิมไว้ หรือ export แถวจาก `MARA`, `MARC`, `MVKE`, `MBEW` เพราะข้อมูลที่ถูกล้างไปต้องพิมพ์กลับเอง
:::

## เปลี่ยน Valuation Class ตอนที่มีสต็อก

Valuation Class บอกว่าสต็อกของวัสดุอยู่ในบัญชีไหน (บทที่ 18) ถ้าระบบยอมให้แก้ขณะที่ยังมีของ มูลค่าเดิมจะค้างอยู่ในบัญชีเก่า แต่การเบิกครั้งต่อไปจะไปลดบัญชีใหม่ ยอดจึงผิดทั้งสองบัญชี ระบบกันเรื่องนี้ไว้ด้วย `M3 368` และให้กด Display errors ดูเหตุผล SAP ระบุเงื่อนไขไว้สามข้อ [@help-3363506413]

- สต็อกต้องเป็นศูนย์ ทั้งงวดปัจจุบันและงวดก่อน
- ต้องไม่มี PO ที่ยังไม่ติด deletion flag (`MM 326`)
- ต้องไม่มีใบสั่งผลิต (`MM 327`)

วัสดุที่ใช้ทุกวันมักติดสองข้อหลัง แม้สต็อกเป็นศูนย์แล้ว SAP มีทางออกไว้ใน SAP Note 160970 ให้ทีม IT อ่านและทดสอบก่อน

สมมติบัญชีต้องการแยกเหล็กแผ่นไปอยู่บัญชี 1130110 โดยเปลี่ยน Valuation Class จาก 3000 เป็น 3001 (เลขบัญชี 1130110 และคลาส 3001 เป็นตัวอย่างที่ใช้เฉพาะหัวข้อนี้) และสมมติว่ายังไม่มีการเบิกผลิต RM-STEEL-001 จึงมี 1,500 KG มูลค่า 69,500 บาท ราคาเฉลี่ย 46.33 เท่ากันทั้งงวดนี้และงวดก่อน

```flow
caption: มูลค่าไปพักที่บัญชีคู่ของ 561/562 (หาจาก transaction key GBB-BSA) แล้วกลับเข้าบัญชีสต็อกใหม่
nodes:
  - {id: s0, at: [0, 0], t: "สต็อก 1,500 KG", s: "VC 3000 = 69,500", k: start}
  - {id: o, at: [1, 0], t: "MIGO 562 นำออก", s: "ครบทุก SLoc", k: sap}
  - {id: chg, at: [2, 0], t: "MM02 แก้ VC", s: "3000 เป็น 3001", k: sap}
  - {id: i, at: [3, 0], t: "MIGO 561 นำกลับ", s: "ใส่ยอดเงิน 69,500", k: sap}
  - {id: a1, at: [1, 1], t: "Dr GBB-BSA", s: "Cr 1130100 · 69,500", k: fi}
  - {id: a2, at: [3, 1], t: "Dr 1130110", s: "Cr GBB-BSA · 69,500", k: fi}
edges:
  - [s0, o]
  - [o, chg, สต็อก 0]
  - [chg, i]
  - [o, a1, ลงบัญชี]
  - [i, a2, ลงบัญชี]
```

ทำตามลำดับนี้

1. ตกลงวันกับบัญชี ช่วงที่ทำง่ายคือวันแรก ๆ ของงวดใหม่ ก่อนเริ่มรับจ่าย และขณะที่ยังลงย้อนงวดก่อนได้ (บทที่ 15) เพราะถ้าตัดออกด้วย Posting Date ของงวดก่อน ยอดสองงวดจะเป็นศูนย์พร้อมกัน บัญชีต้องยอมรับก่อนว่าในงบของงวดก่อน มูลค่าสต็อกก้อนนี้จะย้ายไปอยู่ในบัญชีคู่
2. เคลียร์ PO และใบสั่งผลิตที่ค้างของวัสดุนี้ แล้วหยุดการรับจ่าย ถ้าบริษัทมี plant-specific status ที่ห้ามงานคลังก็ใส่ไว้กันคนอื่นได้ แต่ต้องปลดก่อนทำข้อ 4
3. เปิด `MB52` พิมพ์ยอดแยกตาม Storage Location, stock type และ batch เก็บเป็นหลักฐาน แล้วจดมูลค่ารวมจากช่อง Total Value ใน Accounting 1 (`MBEW-SALK3`)
4. เปิด `MIGO` เลือก Goods Receipt กับ Other ใส่ Posting Date ตามข้อ 1 แล้วนำของออกให้ครบทุก Storage Location ใช้ movement type 562 กับของ unrestricted, 564 กับของที่รอตรวจ (quality inspection) และ 566 กับของ blocked ของที่อยู่กับผู้รับจ้างผลิต (subcontractor), sales order stock และ project stock ต้องเคลียร์ด้วย เสร็จแล้วเปิด `MMBE` ยอดต้องเป็นศูนย์
5. เปิด MM02 ที่ Accounting 1 แก้ Valuation Class เป็น 3001 แล้ว Save ถ้ายังขึ้น `M3 368` ให้กด Display errors ดูว่าติดยอดของงวดไหน หรือติดเอกสารใบไหน
6. นำของกลับด้วย `MIGO` ตามยอดในข้อ 3 ใช้ movement type 561, 563 และ 565 [@help-0964bd53] กับ Posting Date ของงวดปัจจุบัน ใส่ช่อง Ext. Amount in Local Currency เป็น 69,500 ถ้าเว้นว่าง ระบบจะคูณ 1,500 กับ 46.33 ได้ 69,495 แล้วเงิน 5 บาทจะค้างในบัญชีคู่
7. ให้บัญชีตรวจว่าบัญชีคู่ของ 561/562 เป็นศูนย์ และยอดรวมของบัญชีสต็อกเก่ากับใหม่เท่ากับก่อนทำ

ถ้างวดนี้รับจ่ายไปแล้ว ยอดสองงวดจะไม่เท่ากัน ต้องตัดเป็นสองรอบ [@help-3362168215] เช่น งวดก่อน 10 PC งวดนี้ 15 PC ให้ตัด 10 ด้วยวันที่ของงวดก่อน แล้วตัดอีก 5 ด้วยวันที่ของงวดนี้ ถ้างวดนี้เหลือน้อยกว่างวดก่อน ต้องรับเข้าในงวดนี้ให้ยอดเท่ากันก่อน

ถ้าลงย้อนงวดก่อนไม่ได้ ยังมีอีกสองทาง ทางแรกคือตัดของออกให้หมดในงวดนี้ ไม่รับเข้าเลยจนเลื่อนงวดด้วย `MMPV` แล้วจึงแก้ เพราะตอนนั้นยอดเป็นศูนย์ทั้งสองงวด ทางที่สองคือปิดการย้อนงวดใน `MMRV` แล้วทำข้อ 4 ถึง 6 ในงวดปัจจุบัน ทางนี้ให้ลองใน QAS ก่อนว่าระบบของคุณยังตรวจยอดงวดก่อนอยู่หรือไม่

::: warn ใช้ 201/202 แทน 562/561 ได้ แต่มีผลข้างเคียง
201 คือเบิกเข้า cost center ระบบบันทึกเป็นการใช้จริงใน consumption ที่ MRP เอาไปคิด ส่วน 202 คือยกเลิกการเบิกนั้น ถ้าทำไม่ครบในงวดเดียว หรือราคาเปลี่ยนระหว่างทาง ค่าใช้จ่ายจะค้างใน cost center และตัวเลข consumption จะผิด บางบริษัทปิด 561 หลัง go-live แล้วให้ใช้ 201/202 จึงต้องถามบัญชีก่อนว่าใช้คู่ไหน อย่าเลือกเอง
:::

::: note หลังแก้แล้ว ลงย้อนงวดก่อนไม่ได้
Valuation Class ของงวดนี้กับงวดก่อนไม่ตรงกันแล้ว ใครลงเอกสารย้อนงวดจะเจอ `M7 115` "Back-posting only poss. w. same val. class" ถ้าเปลี่ยน Price Control ก็เจอแบบเดียวกันด้วย `M7 087` [@ds-m7]
:::

**อีกทางหนึ่งคือสร้างเลขใหม่** ตั้ง Valuation Class ให้ถูกตั้งแต่ต้น แล้วโอนสต็อกจากเลขเก่าด้วย movement type 309 เหมาะเมื่อของอยู่หลายคลัง มี batch มีเอกสารค้างมาก หรือบัญชีไม่ยอมให้สต็อกของงวดก่อนเป็นศูนย์ โอนเสร็จแล้วใส่ status เลิกใช้ที่เลขเก่า ข้อเสียคือต้องทำ BOM กับ info record ใหม่ และประวัติการใช้ไม่ตามไปเลขใหม่

ส่วน S/4HANA 2025 FPS02 มีแอป Manage Valuation Class Changes ที่โอนมูลค่าให้โดยไม่ต้องนำสต็อกออก เงื่อนไขอยู่ในบทที่ 11

## เปลี่ยน Price Control

Price Control มีสองค่า S ใช้ราคามาตรฐานที่คงที่ (standard price) ส่วน V ใช้ราคาเฉลี่ยที่ระบบคำนวณใหม่เมื่อรับของหรือลงใบแจ้งหนี้ (moving average price) เปลี่ยนได้ใน MM02 แท็บ Accounting 1 โดยพิมพ์ค่าใหม่ทับ

| เปลี่ยนจาก | ทำได้เมื่อไร | ราคาหลังเปลี่ยน |
|---|---|---|
| S เป็น V | ทำได้ทุกเมื่อ | ราคามาตรฐานเดิมกลายเป็นราคาเฉลี่ยตั้งต้น |
| V เป็น S | ทำไม่ได้ในสองกรณี คือเป็นระเบียนหลัก (header) ของวัสดุ split valuation หรือมี standard price จากการคำนวณต้นทุนที่ไม่เท่ากับราคาเฉลี่ย | ราคาเฉลี่ยขณะนั้นกลายเป็นราคามาตรฐาน |

มูลค่าสต็อกรวมไม่เปลี่ยนทั้งสองทาง [@help-7f5eb653] ถ้าเปลี่ยนไม่ได้ ข้อความที่อาจเจอคือ `M3 160` (มีผลแยกองค์ประกอบต้นทุนอยู่แล้ว), `M3 185` (split valuation ใช้ได้แค่ V) และ `M3 551` (เปลี่ยน Price Control ไม่ได้)

::: s4 S/4HANA ดู Price Determination ก่อน (รวม 1605)
เมื่อใช้ Material Ledger ให้ดูช่อง Price Determination ใน Accounting 1 ก่อน ถ้าเป็น 2 (transaction-based) ใช้ได้ทั้ง S และ V ถ้าเป็น 3 (single-/multilevel) จะใช้ V ตีมูลค่างวดปัจจุบันไม่ได้ [@help-5af1d353] และเมื่อพิมพ์ V จะขึ้น `MM 066` Only price control S is possible with ML settlement control 3 ต้องเปลี่ยน Price Determination จาก 3 เป็น 2 ใน `CKMM` ก่อน แล้วค่อยเปลี่ยน Price Control
:::

## เปลี่ยน Batch management และ Serial Number

**Batch** คือการแยกสต็อกตามล็อตผลิต ติ๊กช่อง Batch management ได้เฉพาะตอนที่วัสดุไม่มีสต็อก ทั้งงวดปัจจุบันและงวดก่อน [@help-3362168215] ช่องนี้เก็บที่ `MARC-XCHPF` หรือระดับ client ที่ `MARA-XCHPF` ตามค่าใน `OMCT` ถ้ายังมีสต็อกจะขึ้น `M3 530` ให้กด Display errors ดูว่าติดที่ไหน เหตุผลคือสต็อกเดิมใน `MARD` ไม่มีเลข batch ระบบจึงไม่รู้ว่าของชิ้นไหนเป็นล็อตไหน

วิธีเคลียร์สต็อกเหมือนหัวข้อ Valuation Class แต่ตอนนำของกลับต้องใส่เลข batch ทุกบรรทัด จึงต้องให้คลังนับและติดป้ายของจริงก่อน

การเลิกใช้ batch ยากกว่าการเริ่มใช้ เพราะนอกจากสต็อกแล้ว ใบสั่งผลิต reservation และ delivery ที่เปิดค้างอาจอ้างเลข batch อยู่ ต้องปิดเอกสารเหล่านั้นก่อน

**Serial** คือการให้เลขประจำตัวของทีละชิ้น เปลี่ยนหรือลบ Serial Number Profile (`MARC-SERNP`) ได้ตราบที่ยังไม่มี serial number ของวัสดุนั้น เปิด `IQ09` ดูได้ว่ามีอยู่กี่ตัว ถ้ามีแล้วจะลบ profile ไม่ได้ (`M3 418`) และมีข้อควรรู้สามข้อ [@help-990eb753]

- ถ้าจะเลิกใช้ SAP แนะนำให้สร้าง profile ที่ไม่มี procedure แล้วใส่แทนตัวเดิม
- ถ้าเปลี่ยนไปใช้ profile อื่น serial เดิมยังใช้ค่าตั้งชุดเก่า ต้องให้ทีม IT รันโปรแกรม RISERNR9 หลัง Save
- profile ที่บังคับใส่ serial ตอนรับจ่าย ใช้กับวัสดุที่ backflush (ตัดสต็อกอัตโนมัติตอนยืนยันผลิต) ไม่ได้ จะขึ้น `M3 896`

## ตั้งเวลาแก้หรือสร้างล่วงหน้า: MM11 ถึง MM14 และ MM19

ใช้เมื่อรู้วันที่จะเปลี่ยนแน่นอน เช่น เปลี่ยน Purchasing Group วันที่ 1 มกราคม งานนี้มีสองขั้น ขั้นแรกเปิด `MM12` (เมนู Material > Change > Schedule) ใส่เลขวัสดุกับวันที่ เลือก view และ plant เหมือน MM02 พิมพ์ค่าใหม่แล้ว Save วันที่ต้องเป็นวันในอนาคต และถ้าใช้ change number ต้องไม่ก่อนวันมีผลของเลขนั้น [@help-4115c453] ขั้นที่สองคือ activate เมื่อถึงวัน

```sapgui
caption: MM12 หลังกด Save ระบบเก็บค่าใหม่ไว้เป็นแผน ข้อมูลจริงยังไม่เปลี่ยนจนกว่าจะ activate
tcode: MM12
title: Schedule Changing of Material (Initial Screen)
apptb: ["Select View(s)", "Organizational Levels", "Data"]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 20, f4: true}]
      - [{l: Date, v: "01.01.2027", w: 12, f4: true, hot: true, n: 1}]
  - group: Change Number
    rows:
      - [{l: Change Number, v: "", w: 14, f4: true}]
status: {k: S, t: Change to material RM-STEEL-001 is scheduled for 01.01.2027, n: 2}
notes:
  - "ถ้าไม่ใช่วันในอนาคต จะขึ้น `M3 814` The date is not in the future"
  - "`M3 811` แปลว่าเก็บแผนแล้ว ค่าจริงใน `MARC` ยังเป็นค่าเดิม"
```

### ดูแผนที่ตั้งไว้: MM14 และ MM19

แผนที่ยังไม่มีผลไม่ขึ้นใน MM04 ต้องดูใน `MM14` (เมนู Material > Display changes > Scheduled changes) ใส่เลขวัสดุแล้วกด Execute จะกรองเพิ่มตาม plant หรือคนที่ตั้งแผนก็ได้ [@help-4a15c453]

```sapgui
caption: MM14 แผนที่ตั้งไว้ของ RM-STEEL-001
tcode: MM14
title: "Display Changes: Material Overview"
apptb: [{t: Choose, n: 2}, Sort Ascending, Sort Descending]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}]
  - table:
      cols: [{h: Date, w: 11}, {h: Changed by, w: 12}, {h: Change number, w: 14}, {h: Transaction code, w: 16}]
      rows:
        - {c: [{v: "01.01.2027", n: 1}, MMUSER01, "", MM12], sel: true}
status: {k: S, t: ""}
notes:
  - "วันที่ที่จะให้มีผล ตามที่ใส่ใน MM12 ไม่ใช่วันที่กด Save"
  - "จอถัดไปบอกว่าแผนนี้แก้ช่องไหน จากค่าอะไรเป็นค่าอะไร ในตัวอย่างคือ Purchasing Group จาก 101 เป็น 102"
```

MM14 เปิดตามเลขวัสดุ ถ้าต้องการแผนของทุกวัสดุในครั้งเดียว ให้ IT เปิด `SE16N` ตาราง `PCDHDR` ซึ่งเก็บหัวเอกสารของแผน [@help-3363506297] ใส่ `PCDHDR-OBJECTCLAS` = MATERIAL แล้วกำหนดช่วงวันที่ใน `PCDHDR-UDATE` ชื่อช่องแปลว่าวันที่สร้างเอกสาร แต่ในเอกสารของแผนให้อ่านเป็นวันที่ที่แผนจะมีผล เพราะ MM13 เลือกแผนจากวันที่ในหัวเอกสาร [@help-4415c453]

ส่วน `MM19` แสดงข้อมูลวัสดุ ณ วันที่ที่ระบุ โดยอ่านค่าปัจจุบันประกอบกับ change document (ประวัติการแก้ไข) บางเรื่องจึงดูย้อนไม่ได้ เช่น long text, classification, consumption และ production version [@help-2c15c453]

### สั่งให้แผนมีผล: MM13

เมื่อถึงวันที่กำหนด ระบบไม่เปลี่ยนค่าให้เอง ต้องมีคนเปิด `MM13` (เมนู Material > Change > Activate) หรือตั้ง job ไว้ [@help-4415c453] คนที่ใช้ MM12 ครั้งแรกมักลืมขั้นนี้ พอถึงวันที่ 1 จึงพบว่าค่ายังไม่เปลี่ยน

```sapgui
caption: MM13 สั่งให้แผนของวันที่ 01.01.2027 มีผล
tcode: MM13
title: Activate Scheduled Changes for a Key Date
menu: [Program, Edit, Goto, System, Help]
apptb: [{t: Execute, n: 3}, Get Variant]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 20, f4: true, n: 1}, {l: to, v: "", w: 20, f4: true, short: true}]
      - [{l: Date, v: "01.01.2027", w: 12, f4: true, hot: true, n: 2}, {l: to, v: "", w: 12, f4: true, short: true}]
status: {k: S, t: ""}
notes:
  - "ถ้าเว้นว่าง ระบบทำทุกวัสดุที่มีแผนในวันนั้น"
  - "ใส่วันที่ของแผน ถ้าเว้นช่องวันที่ทั้งสองช่องว่าง ระบบทำเฉพาะแผนของวันที่กดรัน"
  - "กดแล้วข้อมูลจริงเปลี่ยนทันที ไม่มีขั้น Save ระบบสร้าง change document ใบใหม่และแจ้งว่าเปิดใช้แผนแล้ว"
```

ชื่อช่องอาจต่างจากนี้เล็กน้อยตาม release การรันหนึ่งครั้งทำแผนทุกชนิดของวันนั้น ทั้งการแก้จาก MM12 การสร้างจาก MM11 และ deletion flag ที่ตั้งไว้ใน `MM16` [@help-4415c453]

ถ้ามีแผนบ่อย ให้ Basis ตั้ง job ของโปรแกรม MMCHACTV ซึ่งเป็นโปรแกรมเดียวกับ MM13 ให้รันทุกวัน โดยใช้ variant ที่เว้นช่องวันที่ทั้งสองช่องว่างไว้ [@help-4415c453] job แบบนี้ทำเฉพาะแผนของวันที่รัน ถ้าวันที่ 1 job ไม่ทำงาน รอบวันที่ 2 จะไม่ย้อนไปทำแผนของวันที่ 1 ให้ ต้องเปิด MM13 แล้วใส่ 01.01.2027 เอง

ในระบบยังมี `MM18` ซึ่งใช้ชื่อ Activate Planned Changes เหมือนกัน MM18 เป็นจอในโปรแกรม SAPMM03M [@ds-tcode-mm18] ส่วน MM13 เป็นรายงาน จึงตั้งเป็น job ได้ [@ds-tcode-mm13] และเป็นตัวเดียวที่อยู่ในรายการ T-code ของงานนี้ที่ SAP เผยแพร่ [@help-3363506297] เล่มนี้จึงใช้ MM13 ทุกที่

### ตรวจว่าแผนมีผลแล้ว

1. เปิด MM03 ที่ plant 1000 แท็บ Purchasing ช่อง Purchasing Group ต้องเป็น 102
2. เปิด MM04 ต้องมีแถวใหม่ที่ช่อง Transaction code เป็น MM13 [@help-1525bd53] ถ้ารันเป็น job ช่องนี้อาจเป็นค่าอื่น ให้ดูวันที่แทน
3. ถ้าใช้ job ให้เปิด `SM37` ใส่ `*` ในช่อง User Name เพราะระบบใส่ชื่อเราไว้ให้ จึงไม่เห็น job ของคนอื่น ใส่ชื่อโปรแกรม MMCHACTV กับช่วงวันที่ แล้วดูว่า job ของวันนั้นจบสมบูรณ์
4. เดือนละครั้งให้ IT ดูแผนที่ตกค้างในตาราง `PCDHDR` แผนที่มีผลแล้วจะมีเลข change document ใบจริงใน `PCDHDR-ACT_CHNGNO` [@ds-pcdhdr] แถวที่วันที่ผ่านไปแล้วแต่ช่องนี้ยังว่าง คือแผนที่ยังไม่ได้ activate

```sapgui
caption: MM04 หลังรัน MM13 แถวบนคือแผนที่เพิ่งมีผล
tcode: MM04
title: Display Material Change Documents
apptb: [Choose, Sort Ascending, Sort Descending]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}]
  - table:
      cols: [{h: Date, w: 11}, {h: Time, w: 9}, {h: Changed by, w: 12}, {h: Change number, w: 14}, {h: Transaction code, w: 16}]
      rows:
        - {c: ["01.01.2027", "08:05:40", MMUSER01, "", {v: MM13, n: 1}], sel: true}
        - ["21.12.2026", "09:14:22", MMUSER01, "", MM02]
        - ["08.12.2026", "16:40:05", MMUSER01, "", MM17]
status: {k: S, t: ""}
notes:
  - "ถ้าไม่มีแถวนี้ แปลว่ายังไม่มีใครรัน MM13 หรือรันด้วยวันที่อื่น"
```

### แก้หรือถอนแผนก่อนถึงวัน

คู่มือ SAP ไม่ได้อธิบายวิธีลบแผนที่ตั้งไว้แล้ว ให้เลือกทางตามกรณี

| ต้องการ | ทำอย่างไร | ตรวจอย่างไร |
|---|---|---|
| แก้ค่าในแผน | เปิด MM12 ใส่วัสดุและวันที่เดิม พิมพ์ค่าที่ถูก แล้วกด Save ถ้าขึ้น `M3 810` No changes made แปลว่ายังไม่มีแผนใบใหม่ | MM14 น่าจะมีเอกสารของวันเดียวกันสองใบ คู่มือไม่ได้บอกว่าใบไหนมีผลทีหลัง หลัง activate จึงต้องเปิด MM03 ดูว่าได้ค่าที่ถูก ถ้าไม่ถูกให้แก้ด้วย MM02 |
| ถอนแผน และไม่มี job | ไม่ต้องรัน MM13 ให้วัสดุตัวนี้ เวลารันให้ตัวอื่นต้องระบุเลขวัสดุ อย่าเว้นว่าง | แผนยังเห็นใน MM14 จึงต้องจดไว้ให้คนที่รันแทนรู้ |
| ถอนแผน แต่มี job ทุกวัน | แจ้งทีม ABAP ก่อนถึงวัน ในระบบมี function PLANNED_CHANGES_DELETE สำหรับลบแผน [@ds-planned_changes_delete] ต้องลองใน QAS ก่อน ถ้าทำไม่ทัน ให้ปล่อยให้ job ทำ แล้วแก้กลับด้วย MM02 ในเช้าวันนั้น | แผนหายจาก MM14 หรือ MM04 มีแถวที่แก้กลับ |

### ตั้งการสร้างวัสดุล่วงหน้า: MM11

`MM11` กรอกเหมือน MM01 ทุกอย่าง แต่เพิ่มวันที่จะให้เลขนี้เริ่มใช้ได้ ตัวอย่างนี้ตั้ง RM-STEEL-002 (เลขสมมติของวัสดุที่มาแทน RM-STEEL-001 ในบทที่ 15) ให้เริ่มใช้วันที่ 1 กุมภาพันธ์ 2027

```sapgui
caption: MM11 จอแรก เหมือน MM01 แต่มีช่องวันที่
tcode: MM11
title: Schedule Creation of Material (Initial Screen)
menu: [Material, Edit, Goto, Defaults, System, Help]
apptb: ["Select View(s)", "Organizational Levels", "Data"]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-002, w: 20}]
      - [{l: Industry Sector, v: "M", w: 4, f4: true, d: Mechanical Engineering}]
      - [{l: Material Type, v: ROH, w: 6, f4: true, d: Raw materials}]
      - [{l: Date, v: "01.02.2027", w: 12, f4: true, hot: true, n: 1}]
  - group: Change Number
    rows:
      - [{l: Change Number, v: "", w: 14, f4: true, n: 2}]
  - group: Copy from...
    rows:
      - [{l: Material, v: RM-STEEL-001, w: 20, f4: true}]
status: {k: S, t: ""}
notes:
  - "ต้องเป็นวันในอนาคต"
  - "ถ้าเว้นช่องวันที่ว่างแต่ใส่ change number ระบบใช้วันมีผลของเลขนั้น"
```

1. เปิด MM11 (เมนู Material > Create (General) > Schedule) กรอกจอแรกตามรูปแล้วกด Enter [@help-36528c53]
2. เลือก view และใส่ Plant กับ Storage Location เหมือน MM01 (บทที่ 5) ถ้าใช้ Copy from ต้องใส่ plant กับ storage location ของต้นแบบทางฝั่งขวาด้วย กรอกข้อมูลทุกแท็บ แล้วกด Save
3. เปิด MM14 ใส่ RM-STEEL-002 ต้องเห็นแผนของวันที่ 01.02.2027 ตอนนี้ระบบเก็บเป็นเอกสารเท่านั้น ยังไม่มีข้อมูลวัสดุจริง [@help-ac24bd53]
4. วันที่ 1 กุมภาพันธ์ รัน MM13 ใส่วัสดุกับวันที่นี้ หรือให้ job ทำ ระบบจะสร้างข้อมูลวัสดุ โดยวันที่สร้างคือวันที่ activate [@help-ac24bd53]
5. เปิด MM03 ต้องเปิดได้และมีครบทุก view ที่กรอกไว้

ก่อน activate ยังไม่มีใครใช้เลขนี้ได้ ทั้งใน MM03, PO, BOM และช่อง Follow-up matl ของวัสดุเดิม ข้อความ `M3 305` The material & does not exist or is not activated หมายถึงกรณีนี้ การ extend วัสดุเดิมก็ตั้งล่วงหน้าแบบเดียวกันได้ [@help-e614c453]

ถ้าหลายแผนกต้องกรอกคนละ view โดยทั่วไปสร้างด้วย MM01 แล้วใส่ material status ที่ห้ามใช้งานไว้ก่อน (บทที่ 15) จะสะดวกกว่า เพราะทุกแผนกเข้าไปเติมข้อมูลของตัวเองได้ทันที

## ใครแก้อะไรเมื่อไร: MM04

ทุกครั้งที่ Save ระบบสร้าง change document หนึ่งใบ บอกว่าใครแก้ แก้เมื่อไร ด้วย T-code อะไร ค่าเก่าและค่าใหม่คืออะไร [@help-4715c453] เปิดดูได้สองทาง [@help-4a15c453]

- เปิด `MM04` ใส่เลขวัสดุ จะกรองเพิ่มตาม plant หรือชื่อคนแก้ก็ได้ แล้วกด Execute
- ถ้าเปิด MM02 หรือ MM03 อยู่แล้ว เลือกเมนู Environment > Display changes ระบบกรองตาม plant ที่เปิดอยู่ให้ แต่ไม่แสดงแผนที่ตั้งไว้ล่วงหน้า

```sapgui
caption: MM04 รายการการแก้ไขของวัสดุหนึ่งตัว ดับเบิลคลิกเพื่อดูค่าเก่าและใหม่
tcode: MM04
title: Display Material Change Documents
apptb: [{t: Choose, n: 2}, Sort Ascending, Sort Descending]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}]
  - table:
      cols: [{h: Date, w: 11}, {h: Time, w: 9}, {h: Changed by, w: 12}, {h: Change number, w: 14}, {h: Transaction code, w: 16}]
      rows:
        - {c: [{v: "21.12.2026", n: 1}, "09:14:22", MMUSER01, "", MM02], sel: true}
        - ["08.12.2026", "16:40:05", MMUSER01, "", MM17]
        - ["02.11.2026", "10:05:51", MMUSER01, "", MM01]
status: {k: S, t: ""}
notes:
  - "หนึ่งบรรทัดคือการ Save หนึ่งครั้ง ข้างในอาจมีหลายช่องที่ถูกแก้"
  - "วางเคอร์เซอร์ที่บรรทัดแล้วกดปุ่มนี้ จอถัดไปบอกชื่อช่อง plant ค่าเก่า และค่าใหม่"
```

```sapgui
caption: รายละเอียดของการแก้วันที่ 21.12.2026
title: Display Material Change Documents
apptb: [Choose]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {l: Changed by, v: MMUSER01, w: 12, ro: true}]
  - table:
      sel: false
      cols: [{h: Plant, w: 6}, {h: Field, w: 30}, {h: Old value, w: 12, r: true}, {h: New value, w: 12, r: true}]
      rows:
        - ["1000", {v: Planned Delivery Time in Days, n: 1}, "14", "21"]
status: {k: S, t: ""}
notes:
  - "ถ้าค้นจากตาราง ช่องนี้คือ `CDPOS-FNAME` = PLIFZ"
```

MM04 ดูได้ทีละวัสดุ ถ้าต้องหาว่าใครแก้ช่องเดียวกันในวัสดุหลายร้อยตัว ให้ค้นจากสองตารางนี้

```flow
caption: หัวเอกสารบอกว่าใครและเมื่อไร รายการบอกว่าช่องไหน เชื่อมกันด้วยสามฟิลด์แรก
nodes:
  - {id: sv, at: [0, 0], t: "Save ใน MM02", s: "หรือ MM17, BAPI", k: sap}
  - {id: h, at: [1, 0], t: CDHDR, s: หัวเอกสาร, fields: ["*OBJECTCLAS", "  = MATERIAL", "*OBJECTID", "  = เลขวัสดุ", "*CHANGENR", "USERNAME", "UDATE / UTIME", "TCODE"]}
  - {id: p, at: [2, 0], t: CDPOS, s: รายการ, fields: ["*OBJECTCLAS", "*OBJECTID", "*CHANGENR", "TABNAME = MARC", "FNAME = PLIFZ", "VALUE_OLD / VALUE_NEW"]}
  - {id: m, at: [3, 0], t: MM04, s: "อ่านสองตาราง", k: sap}
edges:
  - [sv, h, เขียน]
  - [h, p, "1:N"]
  - [p, m]
```

ใน `SE16N` ให้เริ่มที่ `CDHDR` ใส่ `CDHDR-OBJECTCLAS` = MATERIAL กับช่วงวันที่ แล้วนำเลขใน `CDHDR-CHANGENR` ไปค้นต่อใน `CDPOS` อย่าค้น `CDPOS` ด้วยชื่อฟิลด์ (`CDPOS-FNAME`) อย่างเดียว เพราะตารางนี้ใหญ่มาก และใน ECC เป็น cluster table ถ้าไม่ใส่ key ระบบจะค้นช้าจนหมดเวลา (timeout) ส่วนแผนที่ตั้งไว้ล่วงหน้าเก็บแยกที่ `PCDHDR` กับ `PCDPOS` [@help-3363506297]

::: s4 ช่อง T-code ใน S/4HANA มีค่าใหม่
ถ้าแก้จากแอป Fiori (บทที่ 28) ช่องนี้จะขึ้น MM02 (F1602) ถ้ามาจากระบบอื่นผ่าน OData จะขึ้น MM01/02 (ODATAV2) หรือ (ODATAV4) และถ้ามาจาก migration จะขึ้น MM02 (MIG) [@help-4715c453] รายงานตรวจสอบที่กรองแค่คำว่า MM02 จะไม่เห็นรายการเหล่านี้
:::

## ใครกำลังเปิดอยู่: lock และ SM12

เมื่อมีคนเปิดวัสดุใน MM02 ระบบจะ lock คือกันไม่ให้คนอื่นแก้ข้อมูลส่วนเดียวกันจนกว่าคนแรกจะออกจากจอ ถ้าคุณเจอ lock ให้ดูชื่อผู้ใช้ในข้อความแล้วติดต่อคนนั้นก่อน บางครั้งคือตัวคุณเองที่เปิดค้างไว้ในอีกหน้าต่าง

ระบบ lock ตาม view และระดับองค์กรที่เปิด สองคนจึงแก้วัสดุเดียวกันคนละ plant พร้อมกันได้ ถ้าไม่มีใครแก้ข้อมูลระดับ client เช่น Basic Data ข้อความบอกว่าติดที่ข้อมูลส่วนไหน [@ds-m3]

| ข้อความ | ส่วนที่ถูก lock | มักเกิดเมื่อ |
|---|---|---|
| `M3 020` Material & is locked by the user & | วัสดุทั้งตัว | อีกคนเปิด Basic Data ใน MM02 |
| `M3 023`, `M3 897` Plant data is locked by the user & | ข้อมูลระดับ plant (`MARC`) | อีกคนเปิด MRP หรือ Purchasing ของ plant เดียวกัน |
| `M3 024` Valuation data ... is locked | ข้อมูลบัญชี (`MBEW`) | กำลังรับจ่ายของ หรือกำลัง release cost estimate (ปล่อยราคามาตรฐานใหม่) |
| `M3 026` Sales data ... is locked | ข้อมูลขาย (`MVKE`) | ฝ่ายขายเปิด view ขาย |
| `MM 112` The base unit of measure ... is locked | Base Unit ของวัสดุ | มีคนกำลังแก้หน่วยของวัสดุตัวนั้น |

ถ้าต้องการเห็นทุก lock ของวัสดุ เปิด `SM12` ในจอแรกใส่ Table Name เช่น MARC และใส่เลขวัสดุคร่อมด้วย `*` ในช่อง Lock Argument ลบชื่อตัวเองออกจากช่อง User Name แล้วเรียกรายการ หลายบริษัทให้สิทธิ์ T-code นี้เฉพาะ IT

```sapgui
caption: ผลของ SM12 บอกว่าใคร lock วัสดุตัวไหน ที่ตารางไหน ตั้งแต่กี่โมง
tcode: SM12
title: Lock Entry List
apptb: [Refresh, {t: Details, n: 2}, Delete]
body:
  - table:
      cols: [{h: Cl., w: 4}, {h: User Name, w: 12}, {h: Time, w: 9}, {h: Lock mode, w: 9}, {h: Table, w: 8}, {h: Lock argument, w: 26}]
      rows:
        - {c: ["100", {v: MMUSER01, n: 1}, "09:02:11", E, MARC, "100RM-STEEL-001      1000"], sel: true}
        - ["100", MMUSER01, "09:02:11", S, MARA, "100RM-STEEL-001"]
status: {k: S, t: ""}
notes:
  - "โทรหาคนนี้ก่อน ส่วนใหญ่คือเปิด MM02 ค้างไว้แล้วลุกไปทำอย่างอื่น"
  - "Details บอก T-code และเครื่องที่กำลัง lock อยู่"
```

อย่ากด Delete เอง ปุ่มนี้เป็นงานของ Basis และใช้เมื่อแน่ใจว่า session นั้นหลุดไปแล้วเท่านั้น ถ้าลบ lock ของคนที่ยังพิมพ์อยู่ สองคนจะเขียนข้อมูลทับกัน ถ้าเจ้าของ lock ออกจากระบบไปแล้วแต่ lock ยังค้าง ให้ Basis ดู `SM13` ก่อนว่ามีการบันทึกที่ยังไม่เสร็จหรือไม่

## แก้ทีละมาก: MM17 และ MASS

`MM17` ใช้แก้วัสดุหลายตัวพร้อมกัน ส่วน `MASS` ทำงานแบบเดียวกันแต่เลือกได้ว่าจะแก้ข้อมูลชนิดไหน เช่น วัสดุหรือ info record ทั้งสองตรวจกฎเดียวกับ MM02 และสร้าง change document เหมือนกัน ตัวอย่างนี้ย้ายวัสดุทั้งกลุ่มจาก Purchasing Group 101 ไป 102 ที่ plant 1000 (102 เป็นค่าสมมติ)

```sapgui
caption: MM17 จอแรก เลือกตารางที่จะแก้ แล้วกด Execute
tcode: MM17
title: "Mass Maintenance: Industry Material Master"
apptb: [{t: Execute, n: 3}, Get Variant]
tabs: [Tables, Fields]
active: 0
body:
  - rows:
      - [{l: Variant Name, v: Z-EKGRP-1000, w: 16, f4: true, n: 2}]
  - table:
      cols: [{h: Short Description, w: 42}, {h: Table Name, w: 14}]
      rows:
        - [General Material Data, MARA]
        - [Material Descriptions, MAKT]
        - {c: [{v: Plant Data for Material, n: 1}, MARC], sel: true}
        - [Material Valuation, MBEW]
        - [Sales Data for Material, MVKE]
status: {k: S, t: ""}
notes:
  - "เลือกตารางที่เก็บช่องที่จะแก้ Purchasing Group อยู่ใน `MARC` ถ้าไม่รู้ว่าช่องอยู่ตารางไหน ดูภาคผนวก B"
  - "Variant เก็บชุดตารางและช่องไว้ใช้ซ้ำ ลดโอกาสเลือกช่องผิด"
  - "กดแล้วไปจอถัดไปซึ่งให้ใส่เงื่อนไขเลือกวัสดุ"
```

จากนั้นทำต่อดังนี้ [@help-f9dd5c58]

1. ใส่เงื่อนไขเลือกวัสดุ เช่น Plant 1000 กับ Purchasing Group 101 แล้วกด Execute ระบบแสดงรายการวัสดุ
2. กดไอคอน Select Fields เลือกช่องที่จะแก้
3. ใส่ค่าใหม่ในแถวบน เลือกบรรทัดที่จะแก้ แล้วกดไอคอน mass change ค่าใหม่จะลงไปทุกบรรทัดที่เลือก
4. ตรวจรายการ แล้วกด Save อ่าน log ให้ครบว่าตัวไหนผ่านและตัวไหนไม่ผ่าน

```sapgui
caption: ใส่ค่าใหม่แถวบน เลือกบรรทัด กดไอคอน mass change แล้วตรวจก่อน Save
title: "Mass Maintenance: Industry Material Master"
apptb: [{t: "Carry Out a Mass Change", n: 2}, Select Fields, Error Messages]
body:
  - group: New Values
    rows:
      - [{l: Purchasing Group, v: "102", w: 5, f4: true, hot: true, n: 1}]
  - table:
      cols: [{h: Material, w: 16}, {h: Plant, w: 6}, {h: Material Description, w: 26}, {h: Purch. Group, w: 12}]
      rows:
        - {c: [RM-STEEL-001, "1000", Steel sheet 1.2 mm, {v: "102", n: 3}], sel: true}
        - {c: [TG-LOCK-001, "1000", Cabinet lock set, "102"], sel: true}
        - {c: [PK-CARTON-001, "1000", Carton box cabinet, "102"], sel: true}
        - ["SP-BEARING-001", "1000", Bearing 6204, "101"]
status: {k: S, t: ""}
notes:
  - "ค่าใหม่ที่จะใส่ให้ทุกบรรทัดที่เลือก"
  - "กดแล้วค่าเปลี่ยนแค่บนจอ ยังไม่ลงฐานข้อมูลจนกว่าจะ Save"
  - "ไล่ดูทีละบรรทัดก่อน Save บรรทัดที่ไม่ได้เลือก เช่น SP-BEARING-001 ยังเป็นค่าเดิม"
```

::: warn ก่อนกด Save กับวัสดุเกินสิบตัว
- export ค่าเดิมจาก `SE16N` พร้อมเลขวัสดุและ plant เก็บไว้ ถ้าแก้ผิดจะได้โหลดค่าเดิมกลับได้
- ลองกับ 3 ถึง 5 ตัวก่อน แล้วเปิด MM03 ดูผล
- เลือกเฉพาะช่องที่จะแก้ อย่าใส่ช่องที่ไม่เกี่ยวเข้ามาในจอ
- ทำนอกเวลารับจ่าย ถ้าวัสดุตัวไหนถูก lock จะขึ้น `MK 008` หรือ `MK 007` และระบบข้ามตัวนั้น ต้องกลับมาทำซ้ำ
- ถ้าแก้ค่า MRP ของวัสดุพันตัว MRP รอบถัดไปต้องคำนวณใหม่ทั้งพันตัว จึงใช้เวลานานกว่าปกติ
- ถ้าวัสดุถูกส่งต่อไประบบอื่นด้วย IDoc (ข้อความที่ระบบส่งถึงกัน) จะมีข้อความออกไปตามจำนวนที่แก้ ให้แจ้งทีม interface ก่อน
:::

### Extend หลายร้อยตัวไป plant ใหม่

สมมติคลังบางนา (plant 1100) ต้องใช้วัสดุที่มีอยู่แล้วใน plant 1000 อีก 300 ตัว นอกจากแก้ค่าเดิมแล้ว MM17 ยังสร้างแถวใหม่ได้ด้วย [@help-8d578e53] ก่อนเริ่มต้องรู้ว่า view ที่จะเพิ่มเก็บในตารางไหน และแถวใหม่ต้องระบุ key อะไร

| view ที่จะเพิ่ม | ตาราง | key ของแถวใหม่ | ค่าที่ควรตรวจ ไม่ควรคัดลอกตาม plant เดิม |
|---|---|---|---|
| Purchasing, MRP, Work Scheduling, General Plant Data | `MARC` | Material, Plant | MRP Controller, Purchasing Group, Planned Deliv. Time |
| Storage | `MARD` | Material, Plant, Storage Location | Storage Bin |
| Accounting | `MBEW` | Material, Valuation Area (บริษัทนี้ใช้เลขเดียวกับ plant) และเว้น Valuation Type ว่าง | Valuation Class และราคา ให้บัญชียืนยันก่อน |
| Sales | `MVKE` | Material, Sales Organization, Distribution Channel | Delivering Plant |

1. เปิด MM17 แท็บ Tables เลือก `MARC` กับตารางอื่นที่ต้องเพิ่ม แท็บ Fields เลือกช่องที่จะเติมค่า แล้วกด Execute
2. ที่จอเงื่อนไข แท็บ **Data records to be changed** ติ๊ก **Do not change existing data** เพราะงานนี้ไม่ได้แก้แถวเดิม แล้วเปิดแท็บ **Data records to be created** ใส่ key ของแถวใหม่ และ plant ต้นแบบที่จะคัดลอกค่ามา ระบบมีกล่องคำอธิบายพร้อมตัวอย่างขึ้นมาช่วยในขั้นนี้ [@help-bdd7d353]

```sapgui
caption: ใส่ key ของแถวที่จะสร้างใน MARC แล้วบอกว่าคัดลอกค่าจาก plant ไหน
tcode: MM17
title: "Mass Maintenance: Industry Material Master"
apptb: [Execute, Select Fields]
tabs: [Data records to be changed, Data records to be created]
active: 1
body:
  - group: Plant Data for Material
    rows:
      - [{l: Material, v: SP-BEARING-001, w: 20, f4: true, n: 1}]
      - [{l: Plant, v: "1100", w: 6, f4: true, hot: true, n: 2}]
  - group: Reference
    rows:
      - [{l: Plant, v: "1000", w: 6, f4: true, n: 3}]
status: {k: S, t: ""}
notes:
  - "กดปุ่ม Multiple Selection ท้ายช่อง แล้ววางเลขวัสดุทั้งหมดจาก Excel"
  - "plant ใหม่ที่จะสร้างแถวให้ทุกวัสดุในช่องบน"
  - "ค่าตั้งต้นของแถวใหม่มาจาก plant นี้ ถ้าต้นแบบผิด แถวใหม่จะผิดเหมือนกันทุกตัว"
```

3. กด Execute ระบบแสดงแถวที่จะสร้าง แก้ช่องที่ plant ใหม่ใช้ค่าต่างจากเดิมด้วยไอคอน mass change แบบเดียวกับหัวข้อข้างบน
4. กด Save แล้วอ่าน log ว่าตัวไหนไม่ผ่าน รอบแรกให้ลองแค่ 3 ตัว
5. เปิด MM03 ที่ plant 1100 ดูสองสามตัว แล้วใช้ `MM50` ใส่ Maintenance status B กับ plant 1100 ต้องไม่มีวัสดุชุดนี้ค้างอยู่ แปลว่า Accounting view ครบแล้ว

ชื่อช่องของต้นแบบต่างกันได้ตาม release ถ้าตารางไหนสร้างแถวใหม่ไม่ได้ ให้ IT ดูตาราง `MASSTAB` ของ object BUS1001 ถ้า `MASSTAB-NO_NEWSEG` มีเครื่องหมาย แปลว่าเครื่องมือนี้สร้างแถวของตารางนั้นไม่ได้ [@ds-masstab] ส่วนงานหลายร้อยตัว SAP แนะนำให้เก็บเงื่อนไขเป็น variant แล้วรันใน background เพราะการรันบนจอเหมาะกับข้อมูลจำนวนน้อย [@help-8d578e53]

MM17 เหมาะเมื่อค่าเกือบทั้งหมดเหมือน plant ต้นแบบ ถ้าค่าต่างกันรายตัวและอยู่ในไฟล์ Excel ให้ใช้โปรแกรมที่เรียก BAPI_MATERIAL_SAVEDATA ส่วน S/4HANA ใช้ Migration Cockpit ได้ด้วย โดยเลือก object ชื่อ Product - extend existing record by new org levels ซึ่งเพิ่มได้เฉพาะระดับใหม่ แก้ข้อมูลที่มีอยู่แล้วไม่ได้ [@help-9c62e3f7] วิธีเหล่านี้และการโหลดจาก Excel แบบอื่นอยู่ในบทที่ 24

## Engineering change number อย่างย่อ

ถ้าบริษัทไม่ได้ใช้ engineering change management ให้เว้นช่อง Change Number ว่างไว้ ถ้าใช้ change number คือเลขใบงานที่รวมการแก้ material master, BOM และ routing ของเรื่องเดียวกันไว้ด้วยกัน พร้อมวันที่มีผล ใช้ได้กับ MM01, MM02, MM11, MM12 และ MM13 และค้นตามเลขนี้ใน MM04 ได้ [@help-1525bd53] ถ้าเว้นว่างแล้วขึ้น `MM 641` แปลว่าบริษัทบังคับใช้กับ Material Type นั้น ถ้าขึ้น `MM 642` แปลว่าบังคับที่วัสดุตัวนั้น

Revision level คือรหัสรุ่นของวัสดุ เช่น 01 แล้วเป็น 02 ใช้บอกว่าแบบหรือสเปกเปลี่ยนไปครั้งที่เท่าไร [@help-a415c453] สร้างด้วย `CC11` โดยอ้าง change number และ change number หนึ่งเลขให้ revision level กับวัสดุแต่ละตัวได้รหัสเดียว [@help-e824bd53]

## อนุมัติและทดสอบ

SAP มาตรฐานไม่มีขั้นอนุมัติใน MM02 ใครมีสิทธิ์ก็แก้ได้ทันที บริษัทจึงต้องตกลงกันเองว่าค่าไหนต้องขออนุมัติใคร ตารางนี้เป็นตัวอย่างที่ใช้เริ่มต้นได้

| ผลกระทบ | ตัวอย่างข้อมูล | ใครอนุมัติ | ต้องลองใน QAS ก่อนไหม |
|---|---|---|---|
| ทั่วไป | คำอธิบาย, Storage Bin, Purchasing Group | เจ้าของ view | ไม่ต้อง |
| กระทบแผน | MRP Type, Lead Time, Lot Size, Strategy Group | หัวหน้าวางแผน | ต้อง เมื่อแก้หลายตัว |
| กระทบเงิน | Valuation Class, Price Control, Standard Price, Profit Center | บัญชีต้นทุน | ต้องทุกครั้ง |
| กระทบโครงสร้าง | Base Unit, Material Type, Batch, Serial, Split Valuation | เจ้าของข้อมูล คลัง และบัญชีร่วมกัน | ต้องทุกครั้ง โดยใช้สำเนาข้อมูลจริง |

::: check หลังแก้เรื่องที่กระทบเงินหรือโครงสร้าง
- เปิด `MM03` แล้วเห็นค่าใหม่ครบทุก plant ที่ขอ
- เปิด `MM04` แล้วเห็นการแก้หนึ่งใบ ข้างในมีเฉพาะช่องที่ตั้งใจแก้
- ลองรับหรือเบิก 1 หน่วยใน QAS แล้วเอกสารบัญชีลงบัญชีถูกตัว
- ยอดใน `MB52` ก่อนกับหลังแก้เท่ากัน ทั้งปริมาณและมูลค่า
- ปลด material status ที่ใส่กันไว้ชั่วคราวแล้ว
:::
