# วงจรชีวิตของวัสดุและงานปิดงวด

วัสดุหนึ่งตัวใช้งานได้นานหลายปี แต่ไม่ได้ใช้ได้ทุกอย่างตลอดเวลา บทนี้มีสองเรื่องที่คนมักแยกกันดูทั้งที่เกี่ยวกันมาก คือสถานะของวัสดุแต่ละตัว และงวดของทั้งบริษัท ถ้าสถานะผิด วัสดุตัวเดียวหยุด ถ้างวดผิด ทั้งโรงงานรับจ่ายของไม่ได้

## ภาพรวม: จากเปิดใช้จนถึง archive

```flow
caption: วัสดุหนึ่งตัวเดินทางเดียว ย้อนกลับได้จนกว่าจะ archive
nodes:
  - {id: n, at: [0, 0], t: "เปิดใหม่", s: "ยังกรอกไม่ครบ", k: start}
  - {id: a, at: [1, 0], t: "ใช้งาน", s: "ไม่มี status", k: proc}
  - {id: p, at: [2, 0], t: "กำลังเลิกใช้", s: "ใช้ของเก่าให้หมด", k: proc}
  - {id: b, at: [3, 0], t: "เลิกใช้", s: "status ห้ามทุกงาน", k: warn}
  - {id: f, at: [3, 1], t: "Deletion flag", s: "MM06", k: sap}
  - {id: r, at: [2, 1], t: "Archive เอกสาร", s: "PO, material doc", k: sap}
  - {id: x, at: [1, 1], t: "Archive วัสดุ", s: "SARA MM_MATNR", k: sap}
edges:
  - [n, a, ครบ]
  - [a, p, มีตัวแทน]
  - [p, b, สต็อก 0]
  - [b, f]
  - [f, r]
  - [r, x]
```

| เครื่องมือ | กันอะไร | ใครใช้ | ย้อนได้ไหม |
|---|---|---|---|
| Material status | เลือกได้ว่ากันงานไหน เตือนหรือห้าม | master data, วางแผน | ได้ ลบค่าออก |
| Deletion flag | ส่วนใหญ่แค่เตือน | master data | ได้ จนกว่าจะ archive |
| Archive | แถวหายจากตาราง | Basis กับ master data | ไม่ได้ ดูย้อนหลังได้อย่างเดียว |

## Material status

สถานะมีสี่ช่อง สองช่องเป็นของฝั่งจัดซื้อ ผลิต คลัง อีกสองช่องเป็นของฝั่งขาย ช่องระดับ plant อยู่ในจอ Purchasing, MRP, Costing, Work Scheduling และ Quality Management เปิดจอไหนก็เป็นช่องเดียวกัน [@help-3415c453]

| ช่องบนจอ | อยู่ view | ฟิลด์ | วันที่มีผล | มีผลกับ |
|---|---|---|---|---|
| X-plant matl status | Basic Data 1 | `MARA-MSTAE` | `MARA-MSTDE` | ทุก plant |
| Plant-sp.matl status | Purchasing, MRP 1, Costing | `MARC-MMSTA` | `MARC-MMSTD` | plant เดียว |
| X-distr.chain status | Sales: Sales Org. 1 | `MARA-MSTAV` | `MARA-MSTDV` | ทุก distribution chain |
| DChain-spec. status | Sales: Sales Org. 1 | `MVKE-VMSTA` | `MVKE-VMSTD` | sales org และ channel เดียว |

ระบบอ่านสองระดับร่วมกัน ถ้าระดับ plant ห้ามซื้อ และระดับ client ห้ามเคลื่อนไหวสต็อก ผลคือห้ามทั้งคู่ [@help-3415c453] ช่องวันที่มีผลใช้เตรียมล่วงหน้าได้ ใส่ status กับวันที่ 01.03.2027 ไว้วันนี้ ระบบเริ่มกันในวันนั้นเอง ไม่ต้องพึ่ง `MM12`

### ตั้งสถานะใน OMS4

สถานะไม่ได้มีความหมายในตัวเอง ความหมายอยู่ที่บรรทัดของมันใน `OMS4` (ตาราง `T141` ชื่ออยู่ `T141T`) แต่ละงานมีช่องหนึ่งช่อง ใส่ได้สามค่า ว่าง = ไม่มีข้อความ, A = เตือน, B = error [@ds-t141]

```sapgui
caption: OMS4 สถานะ 03 เตือนตอนจัดซื้อ ห้ามใส่ใน BOM ใหม่ แต่ยังเบิกของเก่าได้
tcode: OMS4
title: 'Change View "Material Status": Details'
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: [New Entries]
body:
  - rows:
      - [{l: Material Status, v: "03", w: 4, ro: true}, {v: Phase-out, w: 24, n: 1}]
  - group: Plant-Specific Material Status
    rows:
      - [{l: Purchasing msg., v: A, w: 3, f4: true, n: 2}, {l: Inventory mgmt msg., v: "", w: 3, f4: true, n: 3}]
      - [{l: BOM header msg., v: A, w: 3, f4: true}, {l: BOM item message, v: B, w: 3, f4: true, n: 4}]
      - [{l: Routing/master recipe, v: A, w: 3, f4: true}, {l: Ind. reqmt msg., v: B, w: 3, f4: true}]
      - [{l: MRP message, v: "", w: 3, f4: true, n: 5}, {l: LT planning message, v: "", w: 3, f4: true}]
      - [{l: POrder header msg., v: A, w: 3, f4: true, n: 6}, {l: PO/network item msg., v: "", w: 3, f4: true}]
      - [{l: Plant maint. message, v: "", w: 3, f4: true}, {l: QM inspection msg., v: "", w: 3, f4: true}]
      - [{l: Transfer reqmt msg., v: "", w: 3, f4: true}, {l: Transfer order message, v: "", w: 3, f4: true}]
status: {k: S, t: ""}
notes:
  - "ชื่อที่ผู้ใช้เห็นตอนกด F4 แยกตามภาษา เก็บที่ `T141T-MTSTB`"
  - "`T141-DEINK` A = คนออก PO เห็นคำเตือนแล้วไปต่อได้"
  - "`T141-DBEST` เว้นว่าง เพราะต้องเบิกสต็อกเก่าออกให้หมด"
  - "`T141-DSTLP` B = ห้ามใส่ใน BOM ใหม่"
  - "`T141-DDISP` ถ้าใส่ B MRP จะข้ามวัสดุนี้ทั้งตัว ความต้องการที่เหลือจะไม่มีใครเห็น"
  - "PO ในสองช่องนี้คือ production order เรื่องใบสั่งซื้ออยู่ที่ช่อง Purchasing msg."
```

ฝั่งขายใช้อีกตารางหนึ่งคือ `TVMS` ช่องแยกตามเอกสารขาย เช่น ใบสั่งขาย `TVMS-SPVBC`, delivery `TVMS-SPVBJ`, ใบเสนอราคา `TVMS-SPVBB`, คืนสินค้า `TVMS-SPVBH` [@ds-tvms] รหัสของสองตารางนี้ไม่เกี่ยวกัน 03 ฝั่งจัดซื้อกับ 03 ฝั่งขายคนละความหมายได้ บริษัทที่รอบคอบจะตั้งให้ตรงกันเพื่อไม่ให้คนสับสน

### ตัวอย่างชุดสถานะที่ใช้ได้จริง

ชุดนี้เป็นตัวอย่างออกแบบ ไม่ใช่ค่ามาตรฐาน ใช้ห้าตัวพอ มากกว่านี้คนจำไม่ได้แล้วจะเลือกมั่ว

| รหัส | ความหมาย | Purchasing | MRP | BOM item | Prod. order | Inventory | ขาย |
|---|---|---|---|---|---|---|---|
| 01 | เปิดใหม่ ยังไม่พร้อม | B | B | A | B | B | B |
| (ว่าง) | ใช้งานปกติ | | | | | | |
| 03 | กำลังเลิกใช้ | A | | B | A | | A |
| 04 | หยุดซื้อหยุดผลิต เบิกหรือขายให้หมด | B | B | B | B | | A |
| 05 | เลิกใช้ถาวร | B | B | B | B | B | B |
| 09 | พักชั่วคราวเพื่อแก้ข้อมูล | A | A | A | A | B | B |

ข้อความที่ผู้ใช้จะเห็นเมื่อชน status: จัดซื้อ `ME 054` หรือ `ME 053` · คลัง `M7 092` · MRP `61 130` · BOM 29 119 · ขาย V1 028 และ VL 095 (บทที่ 26 มีครบทุกตัว)

::: warn สถานะ 05 ที่ห้ามคลังด้วย ใส่ตอนสต็อกยังเหลือไม่ได้
ใส่แล้วของที่เหลือจะเบิกไม่ได้ โอนไม่ได้ ตัดทิ้งก็ไม่ได้ ต้องกลับมาถอด status ก่อน ตรวจ `MMBE` ให้เป็นศูนย์ทุก plant รวม stock in transit และของที่อยู่กับ subcontractor แล้วค่อยใส่
:::

## เลิกใช้วัสดุแบบใช้ของเก่าให้หมด

สมมติเหล็กแผ่น RM-STEEL-001 จะถูกแทนด้วย RM-STEEL-002 (เลขสมมติในหัวข้อนี้) ตั้งแต่ 1 มีนาคม 2027 เป้าหมายคือใช้ของเก่าให้หมดก่อน แล้ว MRP ย้ายความต้องการไปตัวใหม่เอง SAP เรียกว่า discontinued parts ตั้งใน MRP 4 ของวัสดุเก่า [@help-2284c653]

```sapgui
caption: MRP 4 ของวัสดุที่จะเลิกใช้ กรอกสามช่อง
tcode: ""
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [MRP 1, MRP 2, MRP 3, MRP 4, Accounting 1]
active: 3
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 34, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: Discontinued parts
    rows:
      - [{l: Discontin. ind., v: "1", w: 3, f4: true, n: 1}, {l: Eff.-out, v: "01.03.2027", w: 12, f4: true, n: 2}]
      - [{l: Follow-up matl, v: RM-STEEL-002, w: 18, f4: true, hot: true, n: 3}]
status: {k: S, t: ""}
notes:
  - "`MARC-KZAUS` ค่า 1 = เลิกใช้แบบเดี่ยวหรือเป็นตัวหลักของกลุ่ม ค่า 3 = เลิกตามตัวหลัก"
  - "`MARC-AUSDT` หลังวันนี้ MRP ไม่สร้าง proposal ให้ตัวเก่า ถ้าใส่วันที่ผ่านมาแล้วได้ `M3 605`"
  - "`MARC-NFMAT` ต้องมี Base Unit เดียวกัน ไม่อย่างนั้นได้ `M3 608` ถ้าใส่ตัวเองได้ `M3 607`"
```

สิ่งที่ MRP ทำหลังวันที่มีผล [@help-2284c653]

- ไม่สร้าง proposal ใหม่ให้ตัวเก่า เมื่อสต็อกหมดจะโอน dependent requirement ส่วนที่เหลือไปให้ตัวใหม่
- โอนเฉพาะ dependent requirement และ dependent reservation ส่วน sales order, independent requirement, manual reservation และความต้องการของ subcontracting ไม่ถูกโอน จะขึ้น exception "Uncovered requirement after effective-out date" ต้องไล่จัดการเอง
- ไม่แตะ safety stock และถ้าสต็อกต่ำกว่า safety stock ระบบยังเสนอซื้อตัวเก่าอีก ถ้าต้องการใช้ให้หมดจริง ให้ตั้ง Safety Stock เป็น 0 ในวันที่มีผล
- PO หรือ order ที่ firm แล้วและเข้าหลังวันที่มีผล ระบบขึ้น exception ให้ยกเลิก แต่ไม่ยกเลิกให้
- ถ้าแทนกันเป็นกลุ่ม ต้องใส่ discontinuation group และ follow-up group ใน BOM ด้วย

| สัปดาห์ | งาน | T-code | ใคร |
|---|---|---|---|
| 1 | สร้างตัวใหม่ครบทุก view ใส่ info record และ source list | `MM01`, `ME11` | master data, จัดซื้อ |
| 1 | หา BOM ที่ใช้ตัวเก่า ตกลงวันเปลี่ยน | `CS15` | วิศวกรรม |
| 1 | ใส่ข้อมูล discontinued ใน MRP 4 และ status 03 | `MM02` | วางแผน |
| ทุกสัปดาห์ | ดูสต็อกและ exception ของตัวเก่า | `MD04` | วางแผน |
| ใกล้หมด | ยกเลิก PO ที่ยังไม่ส่ง ปรับ Safety Stock เป็น 0 | `ME2M`, `MM02` | จัดซื้อ, วางแผน |
| สต็อก 0 | เปลี่ยนเป็น status 05 แก้ BOM ให้ชี้ตัวใหม่ถาวร | `MM02`, `CS02` | master data, วิศวกรรม |
| ครบหนึ่งปีบัญชี | ใส่ deletion flag | `MM06` | master data |

## Deletion flag: MM06

`MM06` ใส่เครื่องหมายว่าพร้อมลบ ยังไม่ลบอะไร จอแรกถามเลขวัสดุกับระดับองค์กร จอที่สองมีช่องให้ติ๊กเฉพาะระดับที่ใส่มา [@help-4f15c453]

```sapgui
caption: MM06 ติ๊กเฉพาะระดับที่เลิกใช้ ระดับสูงจะลากระดับล่างไปด้วย
tcode: MM06
title: "Flag Material for Deletion: Data Screen"
apptb: []
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, d: Steel sheet 1.2 mm}, {cb: false, l: Deletion flag, n: 1}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}, {cb: true, l: Deletion flag, n: 2}]
      - [{l: Storage location, v: RM01, w: 6, ro: true, d: Raw materials}, {cb: true, l: Deletion flag, n: 3}]
      - [{l: Sales organization, v: "", w: 6, ro: true}, {cb: false, l: Deletion flag}]
      - [{l: Warehouse Number, v: "", w: 6, ro: true}, {cb: false, l: Deletion flag}]
status: {k: S, t: Deletion flags also changed at lower levels, n: 4}
notes:
  - "ระดับ client `MARA-LVORM` ติ๊กเมื่อเลิกใช้ทุก plant"
  - "ระดับ plant `MARC-LVORM`"
  - "ระดับ storage location `MARD-LVORM` และฝั่งบัญชีคือ `MBEW-LVORM` ฝั่งขายคือ `MVKE-LVORM`"
  - "`M3 007` เตือนว่าระดับล่างเปลี่ยนตาม"
```

ถ้าเลือกไม่ถูกว่าจะปิดตัวไหน ใช้เมนู Extras > Proposal list บนจอแรก ระบบแสดงวัสดุที่ไม่มีสต็อก [@help-5215c453] ถ้าไม่มีเลยได้ `M3 009` รายการนี้ดูแค่สต็อก ไม่ได้ดูว่ายังอยู่ใน BOM หรือมี PO ค้าง ต้องเช็กเอง ตั้งล่วงหน้าใช้ `MM16` แล้วต้อง activate เหมือน `MM12` ส่วนการยกเลิกให้เข้า `MM06` แล้วเอาเครื่องหมายออก [@help-5515c453]

### ใส่ flag แล้วยังทำอะไรได้

Deletion flag ไม่ใช่กำแพง หลายจุดเป็นแค่คำเตือนและปรับชนิดข้อความได้ใน customizing

| งาน | ข้อความ | ผลที่เจอบ่อย |
|---|---|---|
| ออก PO | `ME 051` หรือ `06 850` | เตือนหรือห้าม ขึ้นกับการตั้งค่า |
| รับหรือเบิกของ | `M7 127` หรือ `M7 430` | มักเป็นคำเตือน เพราะต้องเคลียร์ของที่เหลือได้ |
| เปิด SO | V1 406 | เตือนหรือห้าม ขึ้นกับการตั้งค่า |
| สร้าง delivery | VL 406 | เตือน |
| ใส่ใน BOM | 29 122 | เตือน |

ถ้าต้องการห้ามจริง ใช้ material status 05 แล้วค่อยใส่ flag

## Archive ด้วย SARA

การลบจริงทำผ่าน `SARA` ด้วย archiving object **MM_MATNR** แบ่งเป็นสองโปรแกรม MMREO050N เขียนลงไฟล์ และ MMREO110N ลบออกจากฐานข้อมูล ทั้งคู่ตรวจก่อนว่าลบได้ไหม ข้อมูลที่ archive แล้วเปิดดูได้แต่โหลดกลับไม่ได้ [@help-0229bf53]

```sapgui
caption: SARA เลือก object แล้วทำสองขั้น Write ก่อน แล้ว Delete
tcode: SARA
title: "Archive Administration: Initial Screen"
menu: [Archiving Object, Edit, Goto, Environment, System, Help]
apptb: [Customizing, {t: Network, n: 3}, Database Tables, Information System]
body:
  - rows:
      - [{l: Object Name, v: MM_MATNR, w: 14, f4: true, d: Material master records, n: 1}]
  - group: Actions
    rows:
      - [{btn: Write, n: 2}, {btn: Delete}, {btn: Read}, {btn: Management}]
status: {k: S, t: ""}
notes:
  - "วัสดุต้องมี deletion flag ในระดับที่จะลบ ใน variant มีตัวเลือกให้ข้ามเงื่อนไขนี้ได้ อย่าใช้ เพราะอาจลบผิดตัว"
  - "สร้าง variant ให้รัน test mode ก่อนเสมอ อ่าน log ว่าตัวไหนติดอะไร"
  - "Network graphic บอกว่าต้อง archive object ไหนก่อน"
```

สิ่งที่ขวางแทบทุกครั้งคือเอกสารที่ยังอ้างวัสดุนี้ ต้อง archive ของเหล่านั้นก่อน เช่น PO ใช้ MM_EKKO, info record ใช้ MM_EINA, PR ใช้ MM_EBAN, material document ใช้ MM_MATBEL [@help-0229bf53; @help-ac80c153] ส่วน BOM, routing, ใบสั่งผลิต และใบขายเป็น object ของแผนกอื่น log จะบอกสาเหตุ เช่น ยังมี PO อยู่ ดังนั้นการลบวัสดุหนึ่งตัวจริง ๆ เป็นโครงการระดับทั้งบริษัท ในทางปฏิบัติหลายแห่งหยุดที่ status 05 กับ deletion flag แล้วทำ archive ปีละครั้ง

รัน Write แล้วให้รัน Delete ต่อกันเลย ระบบตรวจเงื่อนไขซ้ำทั้งสองรอบ ถ้าทิ้งช่วงนานแล้วมีคนใช้วัสดุในระหว่างนั้น รอบ Delete จะไม่ผ่าน [@help-3363506174]

ใน variant มีตัวเลือก Remove Deletion Flag ใช้ถอด flag ออกจากตัวที่ลบไม่ได้ [@help-c9d5a353] ให้คิดก่อนติ๊ก เพราะตัวที่ยังลบไม่ได้จะหลุดออกจากคิวรอบหน้า

::: s4 ลบเฉพาะบาง plant ใน S/4HANA
คู่มือ S/4HANA กำหนดว่าถ้าจะลบแค่บางระดับ เช่น plant เดียว ต้องมี retention rule ของ ILM object MM_MATNR ก่อน โดยอ้างวันที่แก้ไขล่าสุด และตั้งระยะเก็บเป็น 0 วัน [@help-c9d5a353] ให้ Basis ตั้งใน `IRMPOL`
:::

## งวดของ MM ทำไมมีผลกับทุกคน

FI มีงวดของตัวเอง MM ก็มีอีกชุดหนึ่ง เก็บบริษัทละหนึ่งแถวใน `MARV` เพราะสต็อก มูลค่ารวม Valuation Class, Price Control และ Price Unit เก็บแยกตามงวด [@help-e89ec353] MM ยอมให้ลงรายการได้แค่สองงวดพร้อมกัน คืองวดปัจจุบันกับงวดก่อน

| ฟิลด์ | ความหมาย | ค่าตอนนี้ (12/2026) | หลังเปิด 01/2027 |
|---|---|---|---|
| `MARV-LFMON` / `MARV-LFGJA` | งวดปัจจุบัน | 12 / 2026 | 01 / 2027 |
| `MARV-VMMON` / `MARV-VMGJA` | งวดก่อน | 11 / 2026 | 12 / 2026 |
| `MARV-VJMON` / `MARV-VJGJA` | งวดสุดท้ายของปีก่อน | 12 / 2025 | 12 / 2026 |
| `MARV-XRUEM` | ลงย้อนงวดก่อนได้ | X | X |
| `MARV-XRUEV` | ห้ามย้อนหลังทุกครั้งที่เปลี่ยนงวด | ว่าง | ว่าง |

นี่คือเหตุผลที่บริษัทใหม่สร้างวัสดุไม่ได้จนกว่าจะเปิดงวด ถ้าไม่มีแถวใน `MARV` MM01 ที่มี Accounting view ขึ้น `M3 152` หรือ `M3 482` และรับของขึ้น `M7 176` ครั้งแรกให้ผู้ดูแลเปิดผ่าน customizing "Maintain Company Codes for Materials Management" (`OMSY`) ใส่ปีบัญชีกับงวดปัจจุบัน [@help-d415c453] ทำครั้งเดียวก่อน go-live

## เปิดงวดใหม่ด้วย MMPV

`MMPV` รันโปรแกรม RMMMPERI เดือนละครั้งตอนเริ่มงวดใหม่ จะรันเองหรือตั้งเป็น background job ก็ได้ [@help-18d9464a] แม้ชื่อจะแปลว่า "ปิดงวด" แต่ให้จำว่ามันคือการ **เปิดงวดถัดไป** งวดที่ถูกปิดจริงคืองวดก่อนของก่อน

```sapgui
caption: MMPV เปิดงวด 01/2027 ใส่งวดที่จะเปิด ไม่ใช่งวดที่จะปิด
tcode: MMPV
title: Close Period for Material Master Records
menu: [Program, Edit, Goto, System, Help]
apptb: [{t: Execute, n: 5}]
body:
  - rows:
      - [{l: From company code, v: "1000", w: 6, f4: true, n: 1}]
      - [{l: To company code, v: "1000", w: 6, f4: true}]
      - [{l: Date, v: "", w: 12, f4: true}]
      - [{l: Period, v: "01", w: 4, hot: true, n: 2}]
      - [{l: Fiscal Year, v: "2027", w: 6}]
  - group: Options
    rows:
      - [{rb: true, l: Check and close period, n: 3}]
      - [{rb: false, l: Check period only}]
      - [{rb: false, l: Close period only}]
      - [{cb: false, l: Allow negative quantities in previous period, n: 4}]
      - [{cb: false, l: Allow negative values in previous period}]
status: {k: S, t: ""}
notes:
  - "ใส่เป็นช่วงได้ แต่บริษัทไหนไม่ได้อยู่งวดก่อนหน้างวดที่ใส่ บริษัทนั้นจะเลื่อนไม่ผ่าน"
  - "ใส่ Date เช่น 01.01.2027 หรือ Period กับ Fiscal Year อย่างใดอย่างหนึ่ง ใส่ผิดได้ `MM 007` ถ้างวดนั้นผ่านไปแล้วได้คำเตือน `MM 008`"
  - "ใช้ตัวเลือกแรกเสมอ ระบบตรวจก่อนแล้วค่อยเลื่อน"
  - "ไม่ติ๊ก ถ้าไม่ได้ตกลงกับบัญชี เพราะมันยอมให้งวดก่อนติดลบ"
  - "log บอกงวดใหม่ของแต่ละบริษัท อ่านให้ครบทุกบรรทัด"
```

**รันเมื่อไร** ก่อนรายการแรกของเดือนใหม่ ถ้าโรงงานทำงานกะดึก ให้ตั้ง job หลังเที่ยงคืนของวันที่ 1 ทันที ถ้าลืม คนรับของเช้าวันที่ 1 จะเจอ `M7 053` "Posting only possible in periods 2026/12 and 2026/11 in company code 1000"

**เปิดเกินหนึ่งงวด** เกิดจากพิมพ์งวดผิด หรือมี job สองตัวที่คำนวณงวดเอง งวดปัจจุบันจึงเป็น 02/2027 ทั้งที่ยังเดือนมกราคม งานเดือนมกราคมยังลงได้เพราะกลายเป็นงวดก่อน ตราบที่ `MMRV` ยังเปิดให้ย้อนงวด แต่ธันวาคมปิดไปแล้ว ลงย้อนไม่ได้อีก ไม่มีปุ่มถอย ให้แจ้งบัญชี อย่ารัน `MMPV` อีกจนถึงมีนาคม และห้ามแก้ด้วย `MMPI`

**ข้ามเดือนไม่ได้** ถ้าระบบทดสอบค้างอยู่ 10/2026 ต้องรัน 11 แล้ว 12 ทีละงวด [@help-34db1ac6]

::: warn อย่าใช้ MMPI ในระบบที่มีสต็อก
`MMPI` คือการ initialize ใหม่ ใช้ตอนเริ่มบริษัทเท่านั้น ถ้ารันตอนมีข้อมูล งวดเก่าและประวัติสต็อกจะไม่ตรงกับบัญชีแยกประเภท ย้อนไม่ได้ ถ้า Material Ledger ทำงานอยู่ ระบบกันไว้ด้วย `MM 017` ให้ Basis เอาสิทธิ์ `MMPI` และ `MMDE` ออกจากทุก role ใน production
:::

## ลงย้อนงวดก่อน: MMRV

เปลี่ยนงวดแล้วระบบเปิดให้ย้อนงวดก่อนได้เองเสมอ ถ้าต้องการปิดหรือเปิดทีหลังใช้ `MMRV` [@help-c2a92524]

```sapgui
caption: MMRV หลังเปิดงวด 01/2027 ติ๊กช่องแรกออกเมื่อบัญชีปิดธันวาคมแล้ว
tcode: MMRV
title: Allow Posting to Previous Period
menu: [Company Code, Edit, Goto, System, Help]
body:
  - rows:
      - [{l: Company Code, v: "1000", w: 6, f4: true, d: บริษัท ไทยแคบิเนต จำกัด}]
  - group: Posting periods (month/year)
    rows:
      - [{l: Current period, v: "01", w: 4, ro: true}, {v: "2027", w: 6, ro: true}]
      - [{l: Previous period, v: "12", w: 4, ro: true}, {v: "2026", w: 6, ro: true}]
      - [{l: Last period in prv.yr, v: "12", w: 4, ro: true}, {v: "2026", w: 6, ro: true}]
  - group: Backposting
    rows:
      - [{cb: true, l: Allow posting to previous per., n: 1}]
      - [{cb: false, l: Disallow backposting generally, n: 2}]
status: {k: S, t: ""}
notes:
  - "เปิดหรือปิดเฉพาะรอบนี้ เปลี่ยนงวดครั้งหน้าจะกลับเป็นเปิด"
  - "ติ๊กแล้วงวดก่อนจะปิดเองทุกครั้งที่รัน `MMPV`"
```

ลงย้อนหนึ่งใบเปลี่ยนตัวเลขสองงวด คือทั้งยอดสิ้นงวดก่อนและยอดปัจจุบัน [@help-415fb653] ผลที่คนลืมคือราคาเฉลี่ยของสองงวดอาจไม่เท่ากัน และรายงานสิ้นเดือนที่พิมพ์ไปแล้วจะไม่ตรงกับระบบ

เงื่อนไขเพิ่มของการย้อน

- Valuation Class และ Price Control ของสองงวดต้องเหมือนกัน ไม่อย่างนั้นได้ `M7 115` หรือ `M7 087` วัสดุที่เพิ่งเปลี่ยนสองค่านี้จึงย้อนไม่ได้
- รับและเบิกของย้อนได้แค่งวดก่อน ส่วนใบแจ้งหนี้ย้อนได้ถึงงวดสุดท้ายของปีก่อน [@help-415fb653] เช่น เดือนมีนาคม 2027 ยังลงใบแจ้งหนี้ของ 12/2026 ได้ ถ้า FI เปิดงวดให้
- ใบแจ้งหนี้ที่ลงปีเก่าโดยไม่มีใบรับของในปีเก่า ทำให้ GR/IR มียอดค้างข้ามปี เพราะรับของย้อนไปปีก่อนไม่ได้ [@help-4a5fb653]

## งวด MM กับงวด FI

Posting Date ใบเดียวต้องผ่านสองประตู ประตูแรกคือ `MARV` ของ MM ประตูที่สองคือ `T001B` ของ FI ที่ตั้งใน `OB52` แยกตามประเภทบัญชี

```flow
caption: วันที่เดียวตรวจสองครั้ง ข้อความบอกว่าติดประตูไหน
nodes:
  - {id: d, at: [0, 0], t: "MIGO Posting Date", s: "30.12.2026", k: start}
  - {id: m, at: [1, 0], t: "งวดใน MARV", s: "ปัจจุบันหรือก่อนหน้า", k: dec}
  - {id: f, at: [2, 0], t: "งวดใน T001B", s: "ประเภทบัญชี + และ S", k: dec}
  - {id: ok, at: [3, 0], t: "ลงได้", s: "material doc + FI doc", k: fi}
  - {id: e1, at: [1, 1], t: "M7 053", s: "ไปหาคนรัน MMPV", k: warn}
  - {id: e2, at: [2, 1], t: "F5 201", s: "ไปหาบัญชี OB52", k: warn}
edges:
  - [d, m]
  - [m, f, ผ่าน]
  - [f, ok, ผ่าน]
  - [m, e1, ไม่ผ่าน]
  - [f, e2, ไม่ผ่าน]
```

OB52 เปิดเป็นช่วงได้ แยกบัญชีได้ และจำกัดให้เฉพาะกลุ่มสิทธิ์ลงได้ [@help-be4fd753] ใช้ประโยชน์ตอนสิ้นเดือน คือปิดให้คนทั่วไปแล้วเหลือไว้ให้ทีมปิดบัญชี ส่วนฝั่ง MM ไม่มีการแยกแบบนี้ เปิดก็เปิดทุกคน

## เกิดอะไรกับตัวเลขตอนเปลี่ยนงวด

`MMPV` แก้แค่แถวใน `MARV` ไม่ได้ไล่คัดลอกสต็อกทุกตัว ของจริงเกิดตอนที่วัสดุมีการเปลี่ยนแปลงครั้งแรกในงวดใหม่ ระบบเก็บค่าของงวดก่อนไว้ในตารางประวัติก่อน แล้วค่อยแก้ค่าปัจจุบัน [@help-7480c153]

```flow
caption: แถวประวัติเกิดเมื่อมีการเปลี่ยนแปลงครั้งแรก ไม่ใช่ตอนรัน MMPV
nodes:
  - {id: p, at: [0, 0], t: MMPV, s: "งวดเป็น 01/2027", k: sap}
  - {id: v, at: [1, 0], t: MARV, s: ต่อบริษัท, fields: ["*BUKRS = 1000", "LFGJA = 2027", "LFMON = 01"]}
  - {id: g, at: [0, 1], t: "MIGO รับลูกปืน 05.01.2027", s: "+5 PC ที่ 850", k: sap}
  - {id: h, at: [1, 1], t: MBEWH, s: ค่าสิ้นงวดก่อน, fields: ["LFGJA = 2026", "LFMON = 12", "LBKUM = 12", "SALK3 = 10,200"]}
  - {id: b, at: [2, 1], t: MBEW, s: ค่าปัจจุบัน, fields: ["LFGJA = 2027", "LFMON = 01", "LBKUM = 17", "SALK3 = 14,450"]}
edges:
  - [p, v, เลื่อนงวด]
  - [g, h, 1 เก็บของเก่า]
  - [h, b, 2 บวกของใหม่]
```

| ข้อมูล | ตารางปัจจุบัน | ตารางประวัติ |
|---|---|---|
| สต็อกระดับ storage location | `MARD` | `MARDH` |
| สต็อกระดับ batch | `MCHB` | `MCHBH` |
| stock in transit, transfer ระดับ plant | `MARC` | `MARCH` |
| ปริมาณ มูลค่า ราคา Valuation Class | `MBEW` | `MBEWH` |
| ของที่อยู่กับ vendor หรือ subcontractor | `MSLB` | `MSLBH` |

ผลคือวัสดุที่ไม่มีการเคลื่อนไหวจะ **ไม่มีแถว** ของเดือนนั้น คนที่ดึง `MBEWH` ด้วยเงื่อนไข `MBEWH-LFMON` = 12 ตรง ๆ จะได้ยอดขาด วิธีอ่านคือถ้าไม่มีแถวของงวดที่ต้องการ ให้ใช้แถวงวดถัดไปที่ใกล้ที่สุด ถ้าไม่มีเลยให้ใช้ค่าปัจจุบัน [@help-3363506570] ผู้ใช้ทั่วไปไม่ต้องทำเอง ใช้ `MB5B` แทน (บทที่ 14) แถวประวัติเก่าลบได้ด้วย archiving object MM_HDEL ยกเว้นงวดปัจจุบัน สองงวดก่อนหน้า และงวดสุดท้ายของปีก่อน [@help-7480c153]

::: s4 S/4HANA
ยอดสต็อกคำนวณจาก `MATDOC` ส่วนมูลค่ามาจาก Material Ledger ตารางชื่อเดิมยังอ่านได้ แต่ห้ามเขียนตรง `MMPV` ยังต้องรันทุกเดือนเหมือนเดิม และมีแอป Close Period for Product Master ที่ตั้งเป็น job ได้ [@help-18d9464a]
:::

## เช็กลิสต์ปิดเดือน

| วัน | งาน | T-code | เจ้าของ |
|---|---|---|---|
| วันสุดท้าย | รับ เบิก ผลิต ของเดือนนี้ลงครบ เคลียร์รายการผลิตที่ค้าง | `MIGO`, `COGI` | คลัง, ผลิต |
| วันสุดท้าย | ใบนับสต็อกที่ค้าง post หรือยกเลิก | `MI07`, `MI20` | คลัง |
| คืนข้ามเดือน | บัญชีเปิดงวดใหม่ | `OB52` | บัญชี |
| วันที่ 1 หลังเที่ยงคืน | เปิดงวด MM | `MMPV` | master data หรือ IT |
| วันที่ 1 เช้า | ลองรับหรือเบิก 1 รายการด้วยวันที่ใหม่ | `MIGO` | คลัง |
| วันที่ 1 ถึง 3 | ลงใบแจ้งหนี้และรายการตกค้างย้อนงวด | `MIRO`, `MIGO` | บัญชีเจ้าหนี้, คลัง |
| วันที่ 3 | เทียบมูลค่าสต็อกกับบัญชีแยกประเภท | `MB5L` | บัญชีต้นทุน |
| วันที่ 3 | ตรวจสต็อกติดลบและราคาแปลก | `MB52`, `MB5K` | คลัง, บัญชี |
| วันที่ 3 | เคลียร์ GR/IR ที่ค้างนาน | `MB5S`, `MR11` | จัดซื้อ, บัญชี |
| วันที่ 4 | ปิดการย้อนงวด | `MMRV` | IT ตามใบขอของบัญชี |
| วันที่ 5 | ปิดงวด FI | `OB52` | บัญชี |

SAP แนะนำให้รัน MB5L และ MB5K เป็นระยะ เช่น รายเดือนหรือรายปี [@help-5863bd53] วันที่ในตารางเป็นตัวอย่าง ปรับตามปฏิทินปิดบัญชีของบริษัท

**สิ้นปีมีของเพิ่ม** งวด 01/2027 เป็นปีบัญชีใหม่ ให้ทำก่อนวันที่ 1 มกราคม: ตรวจช่วงเลขเอกสารของปีใหม่ (`OMBT` material document, `OMRJ` invoice, `FBN1` เอกสาร FI) ถ้าบริษัทตั้งช่วงเลขแยกตามปี, ต่ออายุ factory calendar ใน `SCAL` และเตรียม standard price ปีใหม่ให้พร้อมปล่อยหลังเปิดงวด เพราะวันที่ของ cost estimate ต้องตรงกับงวดปัจจุบันของ material master

::: check คืนข้ามเดือน 12/2026 ไป 01/2027
- `OB52` เปิด 01/2027 แล้ว และยังเปิด 12/2026 ให้ทีมปิดบัญชี
- `MMPV` รันหนึ่งครั้ง log ขึ้น 01/2027 ครบทุก company code
- `MMRV` ขึ้น Current 01/2027, Previous 12/2026
- เบิกทดสอบด้วยวันที่ 01.01.2027 ผ่าน และมี accounting document
- job ของเดือนถัดไปถูกตั้งไว้ และมีคนรับอีเมลเมื่อ job ล้ม
:::
