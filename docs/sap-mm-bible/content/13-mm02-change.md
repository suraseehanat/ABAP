# MM02 แก้ไขข้อมูล

MM02 แก้ได้เฉพาะข้อมูลที่มีอยู่แล้ว ถ้า view หรือ plant ยังไม่เคยสร้าง ต้องไป MM01 การกด Save ใน MM02 มีผลกับทุกคนที่อ่านวัสดุตัวนั้นทันที ไม่มีขั้นรออนุมัติ และไม่มีปุ่ม undo สิ่งเดียวที่เหลือไว้ให้คือประวัติการแก้ไข

## ก่อนแก้: เอกสารที่เปิดค้างอยู่จะเปลี่ยนตามไหม

คำถามแรกก่อนเปิดจอไม่ใช่ "ช่องอยู่แท็บไหน" แต่เป็น "ใครอ่านค่านี้ และอ่านตอนไหน" เอกสารส่วนใหญ่คัดลอกค่าจาก master ไปเก็บไว้เองตอนสร้าง หลังจากนั้นแก้ master เท่าไรเอกสารเก่าก็ไม่ขยับ แต่บางค่าอ่านสดตอนลงรายการ แก้แล้วใบรับของใบถัดไปเปลี่ยนทันที

| ค่าที่แก้ | เอกสารที่เปิดค้างอยู่ | งานใหม่หลังแก้ |
|---|---|---|
| Purchasing Group `MARC-EKGRP` | PR และ PO เดิมถือค่าเดิม ต้องแก้ในเอกสาร | PR จาก MRP รอบถัดไปใช้ค่าใหม่ |
| Planned Deliv. Time `MARC-PLIFZ` | วันส่งใน PO เดิมไม่ขยับ | MRP คำนวณวันของ proposal ใหม่ |
| Valuation Class `MBEW-BKLAS` | PO หรือใบสั่งผลิตที่ค้างอยู่ทำให้แก้ไม่ผ่านตั้งแต่แรก | ทุก movement หลังแก้ลงบัญชีตามค่าใหม่ |
| Standard Price `MBEW-STPRS` | ของที่รับหลังจากนี้คิดราคาใหม่ | เหมือนกัน |
| คำอธิบาย `MAKT-MAKTX` | PO และ SO เดิมถือข้อความที่คัดลอกไว้ | เอกสารใหม่ใช้ข้อความใหม่ |
| Item Category Group `MVKE-MTPOS` | SO เดิมไม่เปลี่ยน | SO ใหม่ได้ item category ตามค่าใหม่ |
| MRP Type `MARC-DISMM` | planned order เดิมค้างไว้จนกว่า MRP จะวิ่ง | ระบบใส่ planning file entry ให้ |
| Gross Weight `MARA-BRGEW` | delivery เดิมถือน้ำหนักเดิม | delivery ใหม่ใช้ค่าใหม่ |

## เดินจอ MM02

พิมพ์ `MM02` หรือเดินเมนู Material > Change > Immediately [@help-2bc1b953] จอแรกไม่ถาม Industry Sector กับ Material Type เพราะค่าทั้งสองถูกกำหนดไปแล้ว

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
  - "พิมพ์เลข หรือกด F4 ค้นด้วยคำอธิบาย ระบบจำเลขล่าสุดที่เปิดไว้ให้ ดูให้ดีก่อนกด Enter"
  - "เลือกเฉพาะ view ที่จะแก้ เปิดน้อยยิ่งดี เพราะระบบ lock ตาม view ที่เปิด"
  - "Plant ที่ใส่คือ plant ที่จะถูกแก้ plant อื่นไม่เปลี่ยนตาม"
  - "ใส่เฉพาะบริษัทที่ใช้ engineering change management วันที่มีผลของเลขนี้ต้องไม่เกินวันนี้"
```

เงื่อนไขของวันที่ใน change number มาจากเอกสาร SAP ถ้าวันที่อยู่ในอนาคตต้องใช้การตั้งเวลาแก้แทน [@help-2bc1b953]

ตัวอย่าง: Siam Steel Supply แจ้งว่าต่อไปต้องใช้เวลาส่ง 21 วัน ไม่ใช่ 14 วัน ช่องนี้อยู่ใน MRP 2 และเก็บระดับ plant

```sapgui
caption: แก้ Planned Deliv. Time ที่ plant 1000 ช่องสีเทาคือช่องที่ MM02 ไม่ให้แก้ในสถานะตอนนี้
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
  - "Procurement Type ของ ROH ถูกล็อกโดยค่าใน Material Type ซึ่งอนุญาตแค่จัดซื้อภายนอก"
  - "จาก 14 เป็น 21 เก็บที่ `MARC-PLIFZ` หน่วยเป็นวันปฏิทิน"
  - "`M3 801` บันทึกแล้ว ถ้าไม่ได้แก้อะไรเลยจะได้ `M3 810` No changes made"
```

แก้เวลาส่งแล้วงานยังไม่จบ PO ที่ออกไปแล้วยังถือวันส่งเดิม จัดซื้อต้องไล่แก้เอง และ MRP รอบถัดไปจะเสนอซื้อเร็วขึ้น 7 วัน บางรายการจึงขึ้นว่าต้องสั่งตั้งแต่เมื่อวาน ให้บอกผู้วางแผนล่วงหน้า

## แก้อะไรได้ แก้อะไรไม่ได้

ตารางนี้เป็นพฤติกรรมของระบบมาตรฐาน บริษัทอาจปิดช่องเพิ่มผ่าน field selection (`OMS9`) หรือสิทธิ์ (บทที่ 25)

| กลุ่ม | ข้อมูล | เงื่อนไขและเหตุผล | ถ้าติด ทำอย่างไร |
|---|---|---|---|
| แก้ได้เสมอ | Description, Old material number, ข้อความทุกชนิด | ไม่มีผลกับยอดหรือบัญชี | |
| แก้ได้เสมอ | Purchasing Group, MRP Type, Lot Size, Safety Stock, Lead Time, Storage Bin | มีผลกับรอบถัดไป | แจ้งผู้วางแผน |
| แก้ได้ มีคำเตือน | Material Group | `M3 531` เตือนว่าจัดซื้อใช้วัสดุนี้แล้ว รายงานเก่าถูกแบ่งเป็นสองกลุ่ม | แก้ต้นงวด แจ้งทีมรายงาน |
| แก้ได้ มีคำเตือน | Order Unit | `M3 532` หน่วยนี้ถูกใช้แล้ว info record เดิมยังถือหน่วยเก่า | แก้ info record ตาม |
| มีเงื่อนไข | Base Unit of Measure | ต้องไม่มีสต็อก PR PO | หัวข้อถัดไป หรือออกเลขใหม่ |
| มีเงื่อนไข | ลบหน่วยสำรอง | `M3 342` หน่วยยังถูกใช้ `MM 349` ใช้อยู่ใน BOM | ถอดออกจากที่ใช้ก่อน |
| มีเงื่อนไข | Material Type | ใช้ `MMAM` เท่านั้น | หัวข้อ Material Type |
| มีเงื่อนไข | Valuation Class | มีสต็อก PO หรือใบสั่งผลิตแล้วติด `M3 368` | หัวข้อ Valuation Class |
| มีเงื่อนไข | Price Control | V เป็น S ได้ยากกว่า S เป็น V | หัวข้อ Price Control |
| มีเงื่อนไข | ราคาในสต็อก | มีสต็อกแล้ว MM02 ไม่ให้พิมพ์ราคาทับ | `MR21` หรือ `CK24` |
| มีเงื่อนไข | Valuation Category (split valuation) | `M3 194` ต้องไม่มีสต็อกและเอกสารค้าง [@help-3363506413] | ออกเลขใหม่ |
| มีเงื่อนไข | Batch management | `M3 530` ต้องไม่มีสต็อกทั้งงวดนี้และงวดก่อน | หัวข้อ Batch |
| มีเงื่อนไข | Serial Number Profile | มี serial number แล้วลบ profile ไม่ได้ | หัวข้อ Serial |
| มีเงื่อนไข | Profit Center | `MM 335` เตือนเมื่อมีสต็อก เพราะยอดคงคลังเดิมอยู่ profit center เก่า | ให้ CO ตัดสินใจและโอนยอด |
| แก้ไม่ได้ | Material Number | เป็น key ของทุกตาราง | สร้างเลขใหม่แล้วโอนสต็อก |
| แก้ไม่ได้ | Industry Sector | เลือกครั้งเดียวตอนสร้าง | สร้างเลขใหม่ ถ้าจำเป็นจริง |
| แก้ไม่ได้ | Plant หรือ Sales Org ที่สร้าง view ผิด | แถวถูกสร้างแล้ว | ใส่ deletion flag ระดับนั้น (บทที่ 15) |

::: tip ช่องเป็นสีเทาไม่ได้แปลว่าแก้ไม่ได้ตลอดไป
ช่องเทามาจากห้าสาเหตุที่ต่างกัน: เปิดผิด T-code (MM03), Material Type ปิดไว้, field selection ซ่อนหรือทำเป็น display, ไม่มีสิทธิ์ระดับ field group และมีคนอื่น lock อยู่ บทที่ 26 มีวิธีไล่ทีละข้อ
:::

## เปลี่ยน Base Unit of Measure

นี่คือคำขอที่ยากที่สุดในงาน master data เพราะตัวเลขสต็อกทุกตารางเก็บเป็นหน่วยนี้ ระบบจะไม่แปลงของเก่าให้ SAP วางเงื่อนไขไว้ดังนี้ [@help-8114c453]

| สิ่งที่มีอยู่ | ผล |
|---|---|
| สต็อก | ห้ามเปลี่ยน |
| PR, PO หรือ scheduling agreement ของวัสดุนี้ | ห้ามเปลี่ยน |
| มีคนกำลังสร้างหรือแก้ PO ของวัสดุนี้ | ห้ามเปลี่ยนในตอนนั้น |
| RFQ, info record, contract | ระบบเตือน เปลี่ยนต่อได้ ต้องตรวจอัตราแปลงหน่วยใหม่ในเอกสารเหล่านั้น |

นอกจากนี้ EAN ที่ผูกกับหน่วยเดิม (`M3 783`), ข้อมูลพาเลท (`MM 348`) และการเป็น configurable material (`M3 547`) ก็กันได้ [@ds-m3; @ds-mm]

วิธีทำ: เปิด MM02 ที่ Basic Data 1 พิมพ์หน่วยใหม่ทับ กด Enter ถ้าผ่าน ระบบถามยืนยันด้วย `M3 188` "You are changing the base unit of measure from & to &" ถ้าไม่ผ่านขึ้น `M3 189` แล้วชี้ให้กด **Display errors** ซึ่งเป็นรายการของที่ขวางอยู่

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
  - "ดูทุก plant ไม่ใช่เฉพาะ plant ที่เปิดอยู่ เพราะ Base Unit อยู่ระดับ client"
  - "เงื่อนไขของ SAP คือต้องไม่มี PO อยู่ การติ๊ก Delivery Completed อย่างเดียวอาจไม่พอ ให้ทดสอบใน QAS"
  - "คำเตือนไม่ขวาง แต่ info record จะได้อัตราแปลงใหม่ ต้องเข้าไปตรวจ"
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

ก่อนไปทางยาก ให้ถามผู้ขอก่อนว่าต้องการอะไรกันแน่ คำขอแบบนี้ส่วนใหญ่แค่อยากพิมพ์ PO เป็นตัน ใส่หน่วยสำรอง 1 TO = 1,000 KG ตามบทที่ 6 ก็จบ

ถ้าต้องสร้างเลขใหม่ที่หน่วยต่างจากเดิม โอนด้วย movement type 309 ไม่ได้ เพราะ 309 ต้องใช้หน่วยเดียวกันทั้งสองเลข (`M7 182`) ให้ตัดเลขเก่าออก แล้วรับเลขใหม่เข้าตามหน่วยใหม่ โดยใส่มูลค่าเท่าเดิม

## เปลี่ยน Material Type ด้วย MMAM

MM02 ไม่มีช่องให้แก้ Material Type ต้องใช้ `MMAM` หรือเมนู Material > Change material type [@help-c514c453] สมมติ TG-LOCK-001 เปิดเป็น HAWA เพราะเดิมซื้อมาขายต่อ ตอนนี้ใช้ประกอบตู้อย่างเดียว บัญชีจึงขอเปลี่ยนเป็น ROH

```sapgui
caption: MMAM ใส่ type ใหม่แล้วกด Enter ระบบเติม type เดิมให้ จากนั้นกด Execute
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
  - "ระบบเติมให้หลังกด Enter"
  - "ถ้า type ใหม่ใช้ account category reference คนละกลุ่ม ระบบเปิด dialog ถาม Valuation Class ใหม่"
  - "`M3 182` เป็นคำเตือน กดยืนยันแล้วจะได้ `M3 183` Material type changed"
```

เงื่อนไขหลักจาก SAP [@help-1cb0c453]

- ถ้ามีสต็อก reservation หรือเอกสารจัดซื้อ บัญชีคุมสต็อกของ type ใหม่ต้องเป็นตัวเดียวกับเดิม และวิธีเก็บปริมาณกับมูลค่าต้องเหมือนกันในทุก plant ตัวอย่างข้างบน HAWA ใช้ 1130400 ส่วน ROH ใช้ 1130100 (เลขบัญชีตัวอย่างของเล่มนี้) ถ้า TG-LOCK-001 ยังมีสต็อกจึงเปลี่ยนไม่ได้
- type เดิมไม่มี Price Control แต่ type ใหม่บังคับ Standard Price อย่างเดียว เปลี่ยนไม่ได้
- มี batch อยู่ แต่ type ใหม่ไม่รองรับ batch เปลี่ยนไม่ได้
- มี quant หรือ transfer requirement ใน WM type ใหม่ต้องเปิด WM view ได้
- type ใหม่ต้องไม่ใช่ชนิดที่ใช้กับ configurable material เท่านั้น

หลังเปลี่ยน ฟิลด์ของแผนกที่ type ใหม่ไม่มีจะถูกล้างกลับเป็นค่าว่าง และช่องบังคับใหม่ที่ยังไม่มีค่า ระบบจะแจ้งให้ไปเติมใน MM02 [@help-1cb0c453] ถ้าคู่ที่เลือกไม่ผ่านเงื่อนไขเลย จะได้ `MG 049` ถ้าไม่มีสิทธิ์จะได้ `MG 062`

::: warn ก่อนกด Execute ใน production
ถ่ายจอทุกแท็บของวัสดุเดิมไว้ หรือ export แถวจาก `MARA`, `MARC`, `MVKE`, `MBEW` ฟิลด์ที่ถูกล้างไปจะต้องพิมพ์กลับเอง
:::

## เปลี่ยน Valuation Class ตอนที่มีสต็อก

Valuation Class บอกว่าสต็อกก้อนนี้อยู่บัญชีไหน (บทที่ 18) ถ้าแก้ได้เฉย ๆ ขณะที่มียอด มูลค่าเดิมจะค้างอยู่บัญชีเก่า ส่วนการตัดออกครั้งต่อไปไปลดบัญชีใหม่ ยอดสองบัญชีจะผิดทั้งคู่ ระบบจึงกันไว้ด้วย `M3 368` แล้วให้ดูเหตุผลใน Display errors SAP ระบุสามเงื่อนไข [@help-3363506413]

- สต็อกต้องเป็นศูนย์ ทั้งงวดปัจจุบันและงวดก่อน
- ต้องไม่มี PO ที่ยังไม่ติด deletion flag (`MM 326`)
- ต้องไม่มีใบสั่งผลิต (`MM 327`)

สองข้อหลังทำให้วัสดุที่ใช้ทุกวันแก้ไม่ผ่านแม้สต็อกเป็นศูนย์แล้ว SAP มีทางออกไว้ใน SAP Note 160970 ให้ทีม IT อ่านและทดสอบก่อน

สมมติบัญชีต้องการแยกเหล็กแผ่นออกไปบัญชี 1130110 ด้วย Valuation Class 3001 แทน 3000 (เลขบัญชี 1130110 และคลาส 3001 ใช้เป็นตัวอย่างเฉพาะหัวข้อนี้) และสมมติว่ายังไม่มีการเบิกผลิต RM-STEEL-001 จึงมี 1,500 KG มูลค่า 69,500 บาท ราคาเฉลี่ย 46.33 เท่ากันทั้งสองงวด

```flow
caption: เงินวิ่งผ่านบัญชีคู่ของ 561/562 แล้วกลับเข้าบัญชีสต็อกใหม่ ยอดคู่ต้องกลับเป็นศูนย์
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

ลำดับงานจริง

1. ตกลงวันกับบัญชี ช่วงที่ทำง่ายคือวันแรก ๆ ของงวดใหม่ ขณะที่ยังลงย้อนงวดก่อนได้ (บทที่ 15) เพราะการตัดออกด้วย posting date ของงวดก่อนทำให้ยอดสองงวดเป็นศูนย์พร้อมกัน ถ้างวดใหม่มีรับจ่ายไปแล้ว ยอดสองงวดไม่เท่ากัน ต้องแบ่งตัดเป็นสองรอบ [@help-3362168215] บัญชีต้องยอมรับก่อนว่างบของงวดก่อนจะเห็นสต็อกก้อนนี้ไปค้างอยู่ในบัญชีคู่
2. หยุดการรับจ่ายของวัสดุตัวนี้ ใช้ plant-specific status ที่กัน inventory management ถ้าบริษัทตั้งไว้ แต่ต้องปลดก่อนทำข้อ 4
3. เปิด `MB52` พิมพ์ยอดแยก Storage Location, stock type, batch เก็บเป็นหลักฐาน แล้วดู `MBEW-SALK3` ของวัสดุ
4. นำออกด้วย `MIGO` แบบ Other ใส่ posting date ตามข้อ 1 movement type 562 สำหรับ unrestricted, 564 สำหรับ quality inspection, 566 สำหรับ blocked stock ของที่อยู่กับ subcontractor, sales order stock และ project stock ต้องเคลียร์ด้วย
5. เปิด MM02 ที่ Accounting 1 แก้ Valuation Class เป็น 3001 แล้ว Save ถ้ายังติด `M3 368` ให้อ่าน Display errors ว่าเป็นยอดของงวดไหน หรือเป็นเอกสารใบไหน
6. นำกลับด้วย 561, 563, 565 [@help-0964bd53] ตามยอดในข้อ 3 ใช้ posting date ของงวดปัจจุบัน ใส่ช่อง Ext. Amount in Local Currency เป็น 69,500 ถ้าไม่ใส่ ระบบคูณ 1,500 กับ 46.33 ได้ 69,495 เงิน 5 บาทจะค้างในบัญชีคู่
7. ให้บัญชีเปิดยอดบัญชีคู่ GBB-BSA ต้องเป็นศูนย์ แล้วเทียบยอดรวมสองบัญชีสต็อกก่อนกับหลัง

อีกวิธีที่ใช้กันคือปิดการย้อนงวดใน `MMRV` แล้วทำข้อ 4 ถึง 6 ในงวดปัจจุบันทั้งหมด ให้ลองใน QAS ก่อนว่าระบบของคุณยังตรวจยอดงวดก่อนอยู่หรือไม่

::: warn ใช้ 201/202 แทน 562/561 ได้ แต่มีผลข้างเคียง
201 ตัดเข้า cost center และบันทึกเป็นการใช้จริงใน consumption ของ MRP ส่วน 202 ลบกลับ ถ้าทำไม่ครบในงวดเดียว หรือราคาเปลี่ยนระหว่างทาง ค่าใช้จ่ายจะค้างใน cost center และตัวเลข consumption จะเพี้ยน บางบริษัทปิด 561 หลัง go-live แล้วบังคับใช้ 201/202 ให้ถามบัญชีก่อนว่าใช้คู่ไหน ห้ามเลือกเอง
:::

::: note หลังแก้แล้ว ย้อนลงงวดก่อนไม่ได้
Valuation Class ของงวดนี้กับงวดก่อนไม่ตรงกัน ใครลงเอกสารย้อนงวดจะเจอ `M7 115` "Back-posting only poss. w. same val. class" และถ้าเปลี่ยน Price Control จะเจอ `M7 087` แบบเดียวกัน [@ds-m7]
:::

**อีกทางหนึ่งคือออกเลขใหม่** แล้วโอนสต็อกด้วย movement type 309 (material to material) เหมาะเมื่อของเยอะหลายคลัง มี batch มีเอกสารค้างมาก หรือบัญชีไม่ยอมให้สต็อกของงวดก่อนเป็นศูนย์ วัสดุใหม่ตั้ง Valuation Class ถูกตั้งแต่ต้น ส่วนตัวเก่าใส่ status เลิกใช้ ข้อเสียคือประวัติการใช้ BOM และ info record ต้องทำใหม่ ส่วน S/4HANA 2025 FPS02 มีแอป Manage Valuation Class Changes ที่โอนมูลค่าให้โดยไม่ต้องนำสต็อกออก เงื่อนไขอยู่ในบทที่ 11

## เปลี่ยน Price Control

| จาก > เป็น | เงื่อนไข | ผล |
|---|---|---|
| S > V | ทำได้ทุกเมื่อ | standard price เดิมกลายเป็นราคาเฉลี่ยตั้งต้น |
| V > S | ห้าม ถ้าเป็นหัวรายการของ split valuation หรือ standard price มาจาก costing แล้วไม่เท่ากับราคาเฉลี่ย | ราคาเฉลี่ยขณะนั้นเป็น standard price |

ทั้งสองทางมูลค่าสต็อกรวมไม่เปลี่ยนตอนแก้ [@help-7f5eb653] ข้อความที่อาจเจอคือ `M3 160` มี cost component split อยู่แล้ว, `M3 185` split valuation ใช้ได้แค่ V และ `M3 551`

::: s4 S/4HANA ดู Price Determination ก่อน
เมื่อใช้ Material Ledger ค่า Price Determination ใน Accounting 1 เป็นตัวกำหนดว่าใช้อะไรได้ ถ้าเป็น 3 (single-/multilevel) ใช้ V เป็นราคาตีมูลค่าของงวดปัจจุบันไม่ได้ ถ้าเป็น 2 (transaction-based) ใช้ได้ทั้ง S และ V [@help-5af1d353] แก้จาก 3 เป็น 2 ใน `CKMM` ก่อน แล้วค่อยเปลี่ยน Price Control ข้อความที่เจอคือ `MM 066` Only price control S is possible with ML settlement control 3
:::

## เปลี่ยน Batch management และ Serial Number

**Batch** ติ๊ก `MARC-XCHPF` (หรือระดับ client ที่ `MARA-XCHPF` ตามค่าใน `OMCT`) ได้ตอนที่วัสดุไม่มีสต็อก ทั้งงวดปัจจุบันและงวดก่อน [@help-3362168215] ถ้ามีจะได้ `M3 530` ให้ดู Display errors เหตุผลคือสต็อกเดิมอยู่ใน `MARD` ไม่มีเลข batch ระบบไม่รู้จะแบ่งให้ batch ไหน วิธีเคลียร์ใช้ขั้นตอนเดียวกับ Valuation Class แต่ตอนนำกลับต้องใส่เลข batch ทุกบรรทัด ให้คลังนับและติดป้ายของจริงก่อน

การเอาเครื่องหมาย batch ออกยากกว่าใส่ เพราะใบสั่งผลิต reservation และ delivery ที่เปิดค้างอ้างเลข batch อยู่ ถ้าต้องทำ ให้ปิดเอกสารเหล่านั้นก่อน

**Serial** เปลี่ยนหรือลบ Serial Number Profile (`MARC-SERNP`) ได้ตราบที่ยังไม่มี serial number ของวัสดุนั้น หลังจากมีแล้วลบไม่ได้ ถ้าจะเลิกใช้ SAP แนะนำให้สร้าง profile ที่ไม่มี procedure แล้วใส่แทน ส่วนการเปลี่ยนไปใช้ profile อื่นยังทำได้ แต่ serial เดิมถือค่าตั้งชุดเก่า ต้องให้ทีม IT รันโปรแกรม RISERNR9 หลัง Save และ profile ที่บังคับใส่ serial ตอนรับจ่ายใช้กับวัสดุที่ backflush ไม่ได้ [@help-990eb753] ข้อความที่เกี่ยวข้องคือ `M3 418` กับ `M3 896` เปิด `IQ09` ดูว่ามี serial number อยู่กี่ตัว

## ตั้งเวลาแก้ล่วงหน้า: MM12, MM13, MM19

ใช้เมื่อรู้วันแน่นอน เช่น เปลี่ยน Purchasing Group วันที่ 1 มกราคม เปิด `MM12` (เมนู Material > Change > Schedule) วันที่ต้องเป็นอนาคต และถ้าใช้ change number ต้องไม่ก่อนวันมีผลของเลขนั้น [@help-4115c453]

```sapgui
caption: MM12 บันทึกค่าไว้เป็นแผน ข้อมูลจริงยังไม่เปลี่ยนจนกว่าจะ activate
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
  - "ถ้าไม่ใช่วันในอนาคต ได้ `M3 814` The date is not in the future"
  - "`M3 811` หมายถึงเก็บแผนแล้ว ค่าจริงใน `MARC` ยังเป็นค่าเดิม"
```

ระบบไม่ activate ให้เอง ต้องรัน `MM13` เอง หรือให้ Basis ตั้ง job ของโปรแกรม MMCHACTV ทุกวันด้วย variant ที่เว้นช่องวันที่ทั้งสองว่าง [@help-4415c453] คนที่ใช้ MM12 ครั้งแรกมักลืมข้อนี้ พอถึงวันที่ 1 แล้วค่าไม่เปลี่ยน

`MM14` แสดงแผนที่ค้างอยู่ `MM19` แสดงวัสดุ ณ วันที่ที่ระบุ โดยอ่านค่าปัจจุบันประกอบกับ change document บางเรื่องย้อนดูไม่ได้ เช่น long text, classification, consumption และ production version [@help-2c15c453]

## ใครแก้อะไรเมื่อไร: MM04

ทุกครั้งที่ Save ระบบสร้าง change document หนึ่งใบ บอกว่าใครแก้ เมื่อไร T-code อะไร ค่าเก่าและค่าใหม่คืออะไร [@help-4715c453] เปิดได้สองทาง คือ `MM04` หรือจากจอข้อมูลของ MM02/MM03 เลือก Environment > Display changes ทางหลังกรองตามระดับองค์กรที่เปิดอยู่ให้ และไม่แสดงแผนที่ตั้งไว้ล่วงหน้า [@help-4a15c453]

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
  - "หนึ่งบรรทัดคือการ Save หนึ่งครั้ง อาจมีหลายช่องข้างใน"
  - "เปิดรายละเอียด จอถัดไปบอกชื่อช่อง plant ค่าเก่า และค่าใหม่"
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
  - "ในตารางคือ `CDPOS-FNAME` = PLIFZ"
```

ข้อมูลชุดนี้อยู่ในสองตาราง ใช้เมื่อต้องหาว่าใครแก้ช่องเดียวกันในวัสดุหลายร้อยตัว

```flow
caption: หัวเอกสารบอกว่าใครและเมื่อไร รายการบอกว่าช่องไหน เชื่อมกันด้วยสามฟิลด์แรก
nodes:
  - {id: sv, at: [0, 0], t: "Save ใน MM02", s: "หรือ MM17, BAPI", k: sap}
  - {id: h, at: [1, 0], t: CDHDR, s: หัวเอกสาร, fields: ["*OBJECTCLAS = MATERIAL", "*OBJECTID = เลขวัสดุ", "*CHANGENR", "USERNAME", "UDATE / UTIME", "TCODE"]}
  - {id: p, at: [2, 0], t: CDPOS, s: รายการ, fields: ["*OBJECTCLAS", "*OBJECTID", "*CHANGENR", "TABNAME = MARC", "FNAME = PLIFZ", "VALUE_OLD / VALUE_NEW"]}
  - {id: m, at: [3, 0], t: MM04, s: "อ่านสองตาราง", k: sap}
edges:
  - [sv, h, เขียน]
  - [h, p, "1:N"]
  - [p, m]
```

ใน `SE16N` ให้เริ่มจาก `CDHDR` ด้วย `CDHDR-OBJECTCLAS` = MATERIAL และช่วงวันที่ แล้วนำ `CDHDR-CHANGENR` ไปค้น `CDPOS` อย่าค้น `CDPOS` ด้วย `CDPOS-FNAME` อย่างเดียว ตารางนี้ใหญ่และใน ECC เป็น cluster table การค้นโดยไม่มี key จะช้าจน timeout แผนที่ตั้งไว้ล่วงหน้าเก็บแยกที่ `PCDHDR` กับ `PCDPOS` [@help-3363506297]

::: s4 ช่อง T-code ใน S/4HANA มีค่าใหม่
การแก้จาก Fiori ขึ้นเป็น MM02 (F1602) จาก OData เป็น MM01/02 (ODATAV2) หรือ (ODATAV4) และจาก migration เป็น MM02 (MIG) [@help-4715c453] ถ้ารายงานตรวจสอบของบริษัทกรองแค่ MM02 จะตกหล่นรายการพวกนี้
:::

## ใครกำลังเปิดอยู่: lock และ SM12

ระบบ lock ตาม view และระดับองค์กรที่เปิด สองคนจึงแก้วัสดุเดียวกันคนละ plant พร้อมกันได้ ตราบที่ไม่มีใครแก้ข้อมูลระดับ client ข้อความบอกว่าชนที่ชั้นไหน [@ds-m3]

| ข้อความ | ชั้นที่ถูก lock | มักเกิดเมื่อ |
|---|---|---|
| `M3 020` Material & is locked by the user & | ทั้งตัว | อีกคนเปิด Basic Data ใน MM02 |
| `M3 023`, `M3 897` Plant data is locked by the user & | `MARC` | อีกคนเปิด MRP หรือ Purchasing ของ plant เดียวกัน |
| `M3 024` Valuation data ... is locked | `MBEW` | กำลังรับจ่ายของ หรือปล่อย cost estimate |
| `M3 026` Sales data ... is locked | `MVKE` | ฝ่ายขายเปิด view ขาย |
| `MM 112` The base unit of measure ... is locked | หน่วย | มีคนเปิดหน่วยของวัสดุ |

```sapgui
caption: SM12 ใส่ชื่อตารางและ lock argument เพื่อหาคนที่ถืออยู่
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
  - "โทรหาคนนี้ก่อน ส่วนใหญ่คือเปิด MM02 ค้างไว้แล้วไปประชุม"
  - "Details บอก T-code และเครื่องที่ถือ lock"
```

ปุ่ม Delete ใน SM12 เป็นของ Basis และใช้เมื่อแน่ใจว่า session นั้นตายแล้วเท่านั้น ลบ lock ของคนที่ยังพิมพ์อยู่ แปลว่าสองคนเขียนทับกัน ถ้า lock ค้างของ user ที่ออกจากระบบไปแล้ว ให้ดู `SM13` ก่อนว่ามี update ค้างหรือไม่

## แก้ทีละมาก: MM17 และ MASS

`MM17` คือ mass maintenance ของ material master โดยตรง ส่วน `MASS` เลือกชนิดข้อมูลได้หลายอย่าง ทั้งสองเขียน change document และตรวจกฎเดียวกับ MM02 ตัวอย่าง: ย้ายวัสดุทั้งกลุ่มจาก Purchasing Group 101 ไป 102 ที่ plant 1000 (102 เป็นค่าสมมติ)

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
  - "ใช้ความรู้ว่าช่องไหนอยู่ตารางไหน Purchasing Group อยู่ `MARC`"
  - "Variant เก็บชุดตารางและช่องไว้ใช้ซ้ำ ลดโอกาสเลือกช่องผิด"
  - "จอต่อไปให้ใส่เงื่อนไขเลือกวัสดุ plant และช่องที่ต้องการแก้"
```

จอเลือกข้อมูลให้ค้นวัสดุ จากนั้นกดไอคอน Select Fields เลือกช่องที่จะแก้ ใส่ค่าใหม่แถวบน กดไอคอน mass change ให้ค่าไหลลงทุกบรรทัด ตรวจ แล้วจึง Save [@help-f9dd5c58]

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
  - "ค่าใหม่ของทุกบรรทัดที่เลือก"
  - "กดแล้วเปลี่ยนแค่บนจอ ยังไม่ลงฐานข้อมูลจนกว่าจะ Save"
  - "ไล่ดูด้วยตา โดยเฉพาะบรรทัดที่ไม่ควรอยู่ในรายการ"
```

::: warn กฎก่อนกด Save กับข้อมูลเกินสิบตัว
- export ค่าเดิมจาก `SE16N` พร้อม key เก็บไว้ นี่คือทางถอยทางเดียว
- ลองกับ 3 ถึง 5 ตัวก่อน แล้วเปิด MM03 ดูผล
- เลือกเฉพาะช่องที่จะแก้ ช่องที่ไม่เกี่ยวอย่าใส่มาในจอ
- ทำนอกเวลารับจ่าย ถ้าวัสดุถูก lock จะได้ `MK 008` หรือ `MK 007` แล้วตัวนั้นถูกข้าม ต้องอ่าน log และทำซ้ำ
- แก้ค่า MRP พันตัว แปลว่า planning file entry พันแถว MRP รอบถัดไปจะนานกว่าปกติ
- วัสดุที่ส่งไประบบอื่นผ่าน IDoc จะมีข้อความออกตามจำนวนที่แก้ แจ้งทีม interface ก่อน
:::

การโหลดจาก Excel ด้วย LSMW, BAPI หรือ Migration Cockpit อยู่ในบทที่ 24

## Engineering change number อย่างย่อ

Change number ทำหน้าที่เป็นใบงานที่รวมการแก้ master, BOM และ routing ของเรื่องเดียวกันไว้ด้วยกัน พร้อมวันที่มีผล ใช้ได้กับ MM01, MM02, MM11, MM12 และ MM13 และ MM04 ค้นตาม change number ได้ [@help-1525bd53] ถ้าบริษัทบังคับใช้กับ Material Type นั้นจะได้ `MM 641` ถ้าบังคับที่ตัววัสดุจะได้ `MM 642` บริษัทที่ไม่ได้ใช้ ECM ให้เว้นช่องนี้ว่าง

## อนุมัติและทดสอบ

SAP มาตรฐานไม่มีขั้นอนุมัติใน MM02 ใครมีสิทธิ์ก็แก้ได้ทันที บริษัทจึงต้องแบ่งระดับเอง

| ระดับ | ตัวอย่าง | ใครอนุมัติ | ทดสอบใน QAS |
|---|---|---|---|
| ทั่วไป | คำอธิบาย, Storage Bin, Purchasing Group | เจ้าของ view | ไม่ต้อง |
| กระทบแผน | MRP Type, Lead Time, Lot Size, Strategy Group | หัวหน้าวางแผน | เมื่อแก้หลายตัว |
| กระทบเงิน | Valuation Class, Price Control, Standard Price, Profit Center | บัญชีต้นทุน | ทุกครั้ง |
| กระทบโครงสร้าง | Base Unit, Material Type, Batch, Serial, Split Valuation | เจ้าของข้อมูล คลัง และบัญชีร่วมกัน | ทุกครั้ง ใช้สำเนาข้อมูลจริง |

::: check หลังแก้เรื่องที่กระทบเงินหรือโครงสร้าง
- เปิด `MM03` ดูค่าใหม่ครบทุก plant ที่ขอ
- เปิด `MM04` เห็นการแก้หนึ่งใบ มีเฉพาะช่องที่ตั้งใจ
- รับหรือเบิก 1 หน่วยใน QAS แล้วดู accounting document ว่าลงบัญชีถูกตัว
- `MB52` ก่อนและหลังเท่ากันทั้งปริมาณและมูลค่า
- ปลด status ที่ใส่กันไว้ชั่วคราว
:::
