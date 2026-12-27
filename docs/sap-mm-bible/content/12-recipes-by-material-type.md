# สูตรสำเร็จตาม Material Type

บทนี้ใช้เปิดดูคู่กับหน้าจอตอนสร้างวัสดุ แต่ละหัวข้อคือ Material Type หนึ่งแบบ มีตารางบอกว่าต้องเปิด view ไหนและใส่ค่าอะไรบ้างเป็นอย่างน้อย ตามด้วยสิ่งที่ทำได้และยังทำไม่ได้หลังบันทึก จุดที่คนมักพลาด และงานที่ต้องทำต่อ วิธีกด `MM01` ทีละจออยู่ในบทที่ 5 ความหมายของแต่ละช่องอยู่ในบทที่ 6 ถึง 11 และภาคผนวก B

ในตาราง เครื่องหมาย / คั่นช่องที่อยู่ใน view เดียวกัน ค่าในคอลัมน์ขวาเรียงตามลำดับเดียวกับชื่อช่อง เลข Valuation Class เป็นค่าจากระบบมาตรฐาน ส่วนราคา เลขบัญชี cost center และเวลาผลิตเป็นตัวเลขตัวอย่าง วัสดุ OS-OIL-001, SV-INSTALL-001 และวัสดุตัวอย่างในหัวข้อสูตรย่อ สมมติเพิ่มเฉพาะในบทนี้ ยกเว้น KM-CABINET-001 กับ FX-WELD-001 ซึ่งใช้ในบทที่ 21 และบทที่ 8 ด้วย

วัสดุทุกตัวที่ MRP Type ไม่ใช่ `ND` ต้องใส่อีกสองช่องที่ตารางไม่ได้เขียนซ้ำทุกครั้ง คือ SchedMargin key ใน MRP 2 ให้ใส่ `000` ถ้าเว้นว่างจะเจอ `M3 070` "Enter the scheduling margin key" และ Availability check ใน MRP 3 ให้ใส่ `02`

## View ไหนต้องมี แยกตาม Material Type

- **ต้อง** คือต้องเปิดตั้งแต่แรก ถ้าขาด งานหลักของวัสดุนั้นจะติดหรือทำได้ไม่ครบ
- **เลือก** คือเปิดเมื่อบริษัทใช้ฟังก์ชันนั้น
- ช่องว่างคือไม่ต้องเปิด

| View | ใครกรอก | ROH | HALB | FERT | HAWA | VERP | ERSA | HIBE | UNBW | NLAG | DIEN / SERV |
|---|---|---|---|---|---|---|---|---|---|---|---|
| Basic data 1, 2 | Master data | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง |
| Classification | Master data | เลือก | เลือก | เลือก | เลือก | | เลือก | | | | |
| Sales: sales org. 1, 2 | ขาย | | | ต้อง | ต้อง | | | | | เลือก | เลือก |
| Sales: General/Plant | ขาย, จัดส่ง | | | ต้อง | ต้อง | เลือก | | | | | |
| Sales text | ขาย | | | เลือก | เลือก | | | | | เลือก | เลือก |
| Foreign trade: Export | ส่งออก | | | เลือก | เลือก | | | | | | |
| Purchasing | จัดซื้อ | ต้อง | เลือก | | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง |
| Purchase order text | จัดซื้อ | เลือก | เลือก | | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก |
| Foreign trade: Import | จัดซื้อ, นำเข้า | เลือก | เลือก | | เลือก | เลือก | เลือก | เลือก | เลือก | | |
| MRP 1 ถึง 4 | วางแผน | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | เลือก | | |
| Forecasting | วางแผน | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก | | | |
| Work scheduling | ผลิต | | ต้อง | ต้อง | | | | | | | |
| Production resources/tools | ผลิต | | | | | | | | | | |
| Plant data / stor. 1, 2 | คลัง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | เลือก | | |
| Warehouse Management 1, 2 | คลัง | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก | | |
| Quality management | QM | เลือก | เลือก | เลือก | เลือก | | เลือก | | | | |
| Accounting 1 | บัญชี | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | | | |
| Accounting 2 | บัญชี | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก | | | |
| Costing 1 | บัญชีต้นทุน | ต้อง | ต้อง | ต้อง | เลือก | ต้อง | เลือก | เลือก | | | |
| Costing 2 | บัญชีต้นทุน | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก | เลือก | | | |

แถวที่เป็นเลือกเกือบทั้งแถวมีเงื่อนไขของตัวเอง ใช้ตารางนี้ตอบว่าถึงเวลาต้องเปิดหรือยัง

| View | เปิดเมื่อ | อ่านต่อ |
|---|---|---|
| Foreign trade: Import / Export | นำเข้าหรือส่งออกวัสดุนี้ และต้องมีพิกัดศุลกากรกับประเทศกำเนิดบนเอกสาร | บทที่ 7 และ 9 |
| Purchase order text | ต้องพิมพ์สเปกเดิมลง PO ทุกใบ | บทที่ 7 |
| Sales text | ต้องการให้ข้อความเดิมขึ้นในใบขายโดยไม่ต้องพิมพ์ทุกครั้ง | บทที่ 9 |
| Forecasting | ให้ระบบคำนวณความต้องการหรือ reorder point จากประวัติการใช้ | บทที่ 8 |
| Warehouse Management 1, 2 | Storage location นี้ผูกกับ Warehouse No. และใช้ WM เดิม | บทที่ 10 |
| Quality management | ต้องตรวจคุณภาพตอนรับของหรือตอนผลิตเสร็จ | บทที่ 10 |
| Accounting 2 | บัญชีต้องเก็บราคาไว้ใช้ตีมูลค่าสต็อกตอนปิดงบ | บทที่ 11 |
| Costing 2 | บัญชีต้นทุนต้องดูต้นทุนมาตรฐานของแต่ละงวด หรือใส่ planned price | บทที่ 11 |

แถว Production resources/tools ว่างทุกช่อง เพราะในระบบมาตรฐานแท็บนี้ขึ้นเฉพาะวัสดุ type FHMI [@help-8915c453] วิธีกรอกอยู่ในหัวข้อสูตรย่อของบทนี้

ถ้าระบบของคุณไม่มี view ให้เลือกตามตาราง แปลว่าบริษัทตั้ง Material Type นั้นต่างออกไปใน `OMS2` (บทที่ 3) ให้คุยกับทีม config ก่อน อย่าเปลี่ยนไปใช้ type อื่นเพียงเพื่อให้ได้ view ที่ขาด

Material Type ที่ซื้อเข้ามามีผลทางบัญชีตอนรับของต่างกันสามแบบ ในแผนภาพ GR/IR คือบัญชีพักของที่รับแล้วแต่ยังไม่ได้ลง invoice ส่วน account assignment คือการระบุใน PO ว่าค่าใช้จ่ายลงที่ cost center หรือ order ไหน

```flow
caption: รับของด้วย MIGO 101 เหมือนกัน แต่ได้ผลสามแบบตาม Material Type
nodes:
  - {id: a1, at: [0, 0], t: "ROH, ERSA, HIBE", s: "PO ไม่ต้องใส่ account assignment", k: doc}
  - {id: a2, at: [1, 0], t: "MIGO 101", k: sap}
  - {id: a3, at: [2, 0], t: "สต็อกเพิ่ม", s: "ทั้งจำนวนและมูลค่า", k: pp}
  - {id: a4, at: [3, 0], t: "Dr สินค้าคงเหลือ", s: "Cr GR/IR 2110900", k: fi}
  - {id: b1, at: [0, 1], t: "UNBW", s: "PO ต้องมี cost center", k: doc}
  - {id: b2, at: [1, 1], t: "MIGO 101", k: sap}
  - {id: b3, at: [2, 1], t: "สต็อกเพิ่ม", s: "เฉพาะจำนวน", k: pp}
  - {id: b4, at: [3, 1], t: "Dr ค่าใช้จ่าย", s: "Cr GR/IR 2110900", k: fi}
  - {id: c1, at: [0, 2], t: "NLAG", s: "PO ต้องมี cost center", k: doc}
  - {id: c2, at: [1, 2], t: "MIGO 101", k: sap}
  - {id: c3, at: [2, 2], t: "ไม่มีสต็อก", s: "ถือว่าใช้ไปแล้ว", k: warn}
  - {id: c4, at: [3, 2], t: "Dr ค่าใช้จ่าย", s: "Cr GR/IR 2110900", k: fi}
edges:
  - [a1, a2]
  - [a2, a3]
  - [a3, a4]
  - [b1, b2]
  - [b2, b3]
  - [b3, b4]
  - [c1, c2]
  - [c2, c3]
  - [c3, c4]
```

## ROH: RM-STEEL-001

ใช้กับวัตถุดิบที่ซื้อเข้ามาผลิต ไม่ได้ขายต่อ ราคาใช้แบบ V (moving average price คือราคาเฉลี่ยของที่ซื้อเข้ามา) ซึ่ง SAP แนะนำกับวัตถุดิบและสินค้าซื้อมาขายไป [@help-d3f0d353] ไทยแคบิเนตใช้ V กับของที่ซื้อทุกตัว รวมกล่องและอะไหล่ เพื่อให้เป็นกติกาเดียวกัน

Organizational Levels: Plant `1000`, Storage Location RM01

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Steel sheet 1.2 mm / `KG` / RM01 |
| Basic data 1 | Gross, Net Weight | 1.000 / 1.000 `KG` |
| Purchasing | Order Unit / Purchasing Group | `TO` / `101` |
| MRP 1 | MRP Type / Controller / Lot size / Rounding value | `PD` / `001` / `EX` / 500 |
| MRP 2 | Procurement type / Storage loc. for EP | `F` / RM01 |
| MRP 2 | Plnd Deliv. Time / GR Processing Time | 14 / 1 |
| MRP 3 | Availability check | `02` |
| Accounting 1 | Valuation Class / Price control / Moving price / Price Unit | `3000` / `V` / 45.00 / 1 |
| Costing 1 | With Qty Structure / Material origin | ติ๊กทั้งคู่ |

**ทำได้ทันที** เปิด PR และ PO รับของเข้า RM01 ตรวจบิล ใส่ใน BOM และให้ MRP เสนอซื้อได้

**ยังทำไม่ได้** MRP ยังเลือกผู้ขายให้เองไม่ได้ จนกว่าจะมี info record หรือ source list (บทที่ 7)

**พลาดบ่อย** ใบเสนอราคาเขียน 45,000 บาทต่อตัน แล้วคนกรอกพิมพ์ 45000 ลงช่อง Moving price ทั้งที่ Price Unit เป็น 1 และ Base Unit เป็น KG ราคาจึงกลายเป็น 45,000 บาทต่อ KG ถ้าตั้งยอดยกมา (movement type 561) 1,000 KG มูลค่าสต็อกจะเป็น 45 ล้านแทนที่จะเป็น 45,000 บาท ก่อนบันทึกให้อ่านทวนว่าราคานี้เป็นราคาต่อกี่ KG

**งานต่อ** สร้าง info record ที่ `ME11` แล้วเริ่มกระบวนการซื้อในบทที่ 16

## HALB: SF-FRAME-001

ใช้กับของกึ่งสำเร็จรูปที่ผลิตเองและไม่ได้ขาย ในตัวอย่างคือโครงตู้ที่โรงงานเชื่อมเองแล้วนำไปประกอบเป็นตู้ ราคาใช้แบบ S (standard price คือราคามาตรฐานที่คงที่) เพื่อให้เห็นผลต่างการผลิตแยกออกมา HALB จะซื้อจากภายนอกก็ได้ [@help-9d7cbd53] ถ้าภายหลังจ้างข้างนอกทำ ให้เปลี่ยน Procurement type เป็น `F` (ซื้อ) หรือ `X` (ทั้งซื้อและผลิต) แล้ว extend Purchasing เพิ่ม

Organizational Levels: Plant `1000`, Storage Location SF01

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Cabinet frame welded / `PC` / SF01 |
| MRP 1 | MRP Type / Controller / Lot size | `PD` / `001` / `EX` |
| MRP 2 | Procurement type / Prod. stor. location | `E` / SF01 |
| Work scheduling | Production Supervisor / Prod.Sched.Profile | `001` / `000001` |
| Work scheduling | Setup / Processing / Interoperation / Base quantity | 0.5 / 2 / 0.5 / 100 (ผลิต 100 ตัวใช้ 3 วัน) |
| Accounting 1 | Valuation Class / Price control / Standard price | `7900` / `S` / 700.00 |
| Costing 1 | With Qty Structure / Material origin / Costing Lot Size | ติ๊กทั้งคู่ / 100 |

**ทำได้ทันที** ใส่เป็น component ใน BOM ของตู้ และให้ MRP สร้าง planned order (ใบเสนอผลิต) ได้

**ยังทำไม่ได้** ยังเปิดใบสั่งผลิตที่ใช้งานจริงไม่ได้ เพราะต้องมี BOM กับ routing (ขั้นตอนและเวลาผลิต) ก่อน ถ้าไม่มี BOM จะเจอข้อความอย่าง `CO 025` "The material has no BOM" ถ้าไม่มี routing ใบสั่งผลิตจะไม่มีเวลาและไม่มีต้นทุนค่าแรง

**พลาดบ่อย** เมื่อเลือก `S` ระบบบังคับให้ใส่ราคา (`M3 132` "With price control S, enter a standard price") คนกรอกจึงใส่ 1.00 ให้ผ่านไปก่อน แล้วไม่มีใครกลับมาคำนวณต้นทุน เมื่อผลิตเสร็จ 100 ตัว สต็อกจะมีมูลค่าแค่ 100 บาท และต้นทุนจริงเกือบ 70,000 บาทจะกลายเป็นผลต่างตอนปิดงวด ถ้ายังไม่รู้ราคา ให้ใส่ค่าประมาณที่ใกล้ความจริง แล้วนัดวันคำนวณกับบัญชีต้นทุนไว้เลย

**งานต่อ** สร้าง BOM ที่ `CS01` routing ที่ `CA01` และคำนวณต้นทุนที่ `CK11N` ตามลำดับในหัวข้อสุดท้ายของบทนี้

## FERT: FG-CABINET-001

ใช้กับสินค้าสำเร็จรูปที่ผลิตเองเพื่อขาย FERT ต้องเปิด view มากที่สุด เพราะฝ่ายขาย วางแผน ผลิต คลัง และบัญชีใช้วัสดุตัวเดียวกัน ในระบบมาตรฐาน FERT ไม่มีข้อมูลจัดซื้อ เพราะถือว่าผลิตเองเท่านั้น [@help-9d7cbd53] แต่หลายบริษัทเปิด Purchasing เพิ่มเมื่อต้องจ้างผลิตบางช่วง

Organizational Levels: Plant `1000`, Storage Location FG01, Sales Org. `1000`, Distr. Channel `10`

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Steel cabinet 2 doors / `PC` / FG01 |
| Basic data 1 | Division / Gross, Net Weight | `00` / 14.500, 13.200 `KG` |
| Sales: sales org. 1 | Delivering Plant / Tax classification | `1000` / 1 |
| Sales: sales org. 2 | Item category group / Acct assignment grp | `NORM` / `03` |
| Sales: General/Plant | Availability check / Trans. Grp / LoadingGrp | `02` / `0001` / `0002` |
| MRP 1 | MRP Type / Controller / Lot size | `PD` / `001` / `EX` |
| MRP 2 | Procurement type / Prod. stor. location | `E` / FG01 |
| MRP 3 | Strategy group / Consumption mode / Bwd, Fwd consumption | `40` / 2 / 5, 5 |
| Work scheduling | Supervisor / Profile / In-house production | `001` / `000001` / 2 วัน |
| Accounting 1 | Valuation Class / Price control / Standard price | `7920` / `S` / 1,000.00 |
| Costing 1 | With Qty Structure / Material origin / Variance Key / Costing Lot Size | ติ๊กทั้งคู่ / `000001` / 10 |

Strategy 40 คือผลิตตามแผนขายไว้ก่อน แล้วให้ใบขายมาหักออกจากแผน (consumption) จึงต้องใส่ Consumption mode และจำนวนวันที่ให้ค้นแผนย้อนหลังกับไปข้างหน้า ถ้าเว้นว่างในวัสดุ ระบบใช้ค่าจาก MRP group แทน [@help-3923bf53] ถ้าช่วงวันแคบเกินไป ใบขายจะหาแผนไม่เจอ MRP จึงสั่งผลิตทั้งตามแผนและตามใบขาย ของจะเกินโดยไม่มีข้อความเตือน

```sapgui
caption: Work scheduling ของตู้ ใส่เวลาผลิตเป็นจำนวนวันคงที่ เพราะผลิตล็อตละใกล้เคียงกัน
tcode: MM01
title: "Create Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [MRP 3, MRP 4, Work scheduling, Accounting 1, Costing 1]
active: 2
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 36}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, f4: true, d: Piece}, {l: Unit of issue, v: "", w: 4, f4: true}]
      - [{l: Production unit, v: "", w: 4, f4: true}, {l: Plant-sp.matl status, v: "", w: 3, f4: true}]
      - [{l: Prodn Supervisor, v: "001", w: 4, f4: true, n: 1}, {l: "Prod.Sched.Profile", v: "000001", w: 7, f4: true, n: 2}]
      - [{l: "Prod.stor.location", v: FG01, w: 5, f4: true, n: 3}, {btn: "Versions...", n: 4}]
  - group: In-house production time in days
    rows:
      - [{l: Setup time, v: "", w: 6}, {l: Interoperation, v: "", w: 6}]
      - [{l: Processing time, v: "", w: 6}, {l: Base quantity, v: "", w: 13}]
      - [{l: In-house production, v: "2", w: 4, d: days, n: 5}]
  - group: Tolerance data
    rows:
      - [{l: Underdely tolerance, v: "", w: 5, d: "%"}, {l: Overdely tolerance, v: "", w: 5, d: "%"}]
status: {k: S, t: ""}
notes:
  - "**Prodn Supervisor** หัวหน้างานที่ดูแลใบสั่งผลิตของวัสดุนี้ เก็บที่ `MARC-FEVOR`"
  - "**Prod.Sched.Profile** กำหนดว่าใบสั่งผลิตจะ release หรือรับเข้าคลังให้เองหรือไม่ เก็บที่ `MARC-SFCPF`"
  - "**Prod.stor.location** storage location ที่รับตู้เข้าเมื่อผลิตเสร็จ เก็บที่ `MARC-LGPRO`"
  - "**Versions** เปิดจอ production version ซึ่งจับคู่ BOM กับ routing ใน S/4HANA ต้องมี (1605 ไม่บังคับ)"
  - "**In-house production** จำนวนวันผลิตแบบคงที่ ใส่ช่องนี้เมื่อไม่กรอก Setup, Interoperation และ Processing time เก็บที่ `MARC-DZEIT`"
```

เวลาผลิตใส่ได้สองแบบ คือแบบที่เปลี่ยนตามจำนวนและแบบคงที่ [@help-1115c453] วัสดุที่ผลิตล็อตเล็กบ้างใหญ่บ้างให้ใส่แบบที่เปลี่ยนตามจำนวนเหมือน SF-FRAME-001

```sapgui
caption: Costing 1 ของตู้ ค่าใน Costing Lot Size มีผลกับต้นทุนต่อตู้
tcode: MM01
title: "Create Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Work scheduling, Accounting 1, Accounting 2, Costing 1, Costing 2]
active: 3
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 36}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, ro: true, d: Piece}, {cb: false, l: Do Not Cost}]
      - [{l: Origin group, v: "", w: 5, f4: true}, {cb: true, l: With Qty Structure, n: 1}]
      - [{l: Overhead Group, v: "", w: 11, f4: true}, {cb: true, l: Material origin, n: 2}]
      - [{l: Variance Key, v: "000001", w: 7, f4: true, n: 3}]
  - group: Quantity structure data
    rows:
      - [{l: Alternative BOM, v: "", w: 3}, {l: BOM Usage, v: "", w: 2, f4: true}]
      - [{l: Group, v: "", w: 9, f4: true}, {l: Group Counter, v: "", w: 3}]
      - [{l: Costing Lot Size, v: "10", w: 10, hot: true, n: 4}, {l: Production Version, v: "", w: 5, f4: true}]
status: {k: S, t: ""}
notes:
  - "**With Qty Structure** ให้คิดต้นทุนจาก BOM กับ routing เก็บที่ `MBEW-EKALR`"
  - "**Material origin** บันทึกเลขวัสดุไปกับต้นทุน รายงานใบสั่งผลิตจึงแยกรายวัสดุได้ เก็บที่ `MBEW-HKMAT`"
  - "**Variance Key** ถ้าเว้นว่าง จะคำนวณผลต่างตอนปิดงวดไม่ได้ เก็บที่ `MARC-AWSLS`"
  - "**Costing Lot Size** ค่า setup ของรอบผลิตถูกหารด้วยเลขนี้ (บทที่ 11) เก็บที่ `MARC-LOSGR`"
```

**ทำได้ทันที** เปิดใบขาย ให้ MRP สร้าง planned order และตั้งยอดยกมาด้วย movement type 561 ได้

**ยังทำไม่ได้** มีสามเรื่องที่ต้องรอข้อมูลอื่นก่อน

- ราคาขายจะไม่ขึ้นเองในใบขาย จนกว่าจะบันทึกราคาที่ `VK11`
- เปิดใบสั่งผลิตที่ใช้งานจริงไม่ได้ จนกว่าจะมี BOM กับ routing
- คำนวณต้นทุนให้ถูกไม่ได้ จนกว่า component ทุกตัวจะมีราคา

**พลาดบ่อย** เปิด Sales view ไว้แค่ช่องทาง 10 แล้วต่อมาทีมขายเปิดช่องทางใหม่ ใบขายจึงขึ้น `V1 382` "Material &1 is not defined for sales org.&2, distr.chan.&3, language &4" ให้ extend ช่องทางใหม่ด้วย `MM01` เพราะ `MM02` แก้ได้แค่ข้อมูลที่มีอยู่แล้ว ถ้าจะส่งของจากบางนา ก็ต้อง extend ไป plant 1100 ให้ครบทั้ง Sales: General/Plant, MRP, Plant data / stor. และ Accounting 1

**งานต่อ** กระบวนการขายอยู่ในบทที่ 20 กระบวนการผลิตอยู่ในบทที่ 19

## HAWA: TG-LOCK-001

ใช้กับของที่ซื้อมาขายไป ในตัวอย่างนี้กุญแจใช้ประกอบตู้ด้วย จึงต้องเปิดทั้ง view ฝั่งซื้อและฝั่งขาย [@help-9d7cbd53]

```sapgui
caption: Select View(s) ของ HAWA ต้องเลือกทั้งฝั่งซื้อและฝั่งขายในรอบเดียว
dialog:
  title: Select View(s)
  body:
    - table:
        cols: [{h: View, w: 40}]
        rows:
          - {c: [Basic Data 1], sel: true}
          - {c: [Basic Data 2], sel: true}
          - [Classification]
          - {c: [{v: "Sales: Sales Org. Data 1", n: 1}], sel: true}
          - {c: ["Sales: Sales Org. Data 2"], sel: true}
          - {c: [{v: "Sales: General/Plant Data", n: 2}], sel: true}
          - ["International Trade: Export"]
          - {c: [{v: Purchasing, n: 3}], sel: true}
          - [Purchase Order Text]
          - {c: [MRP 1], sel: true}
          - {c: [MRP 2], sel: true}
          - {c: [MRP 3], sel: true}
          - {c: [MRP 4], sel: true}
          - {c: [General Plant Data / Storage 1], sel: true}
          - {c: [General Plant Data / Storage 2], sel: true}
          - {c: [{v: Accounting 1, n: 4}], sel: true}
          - {c: [{v: Costing 1, n: 5}], sel: true}
    - row: [{cb: false, l: View selection only on request}]
    - row: [{cb: false, l: Create views selected}]
  buttons: [{t: Continue, ok: true}, "Organizational levels", "Data", {t: Cancel, cancel: true}]
notes:
  - "เมื่อเลือก Sales view ระบบจะถาม Sales Org. กับ Distr. Channel ในจอถัดไป"
  - "ถ้าไม่เปิดแท็บนี้จะไม่มี LoadingGrp ระบบจึงหา shipping point (จุดส่งของ) ไม่เจอ เปิดใบขายได้แต่ออกใบส่งของไม่ได้"
  - "ใช้ใส่ Purchasing Group และ Order Unit"
  - "ราคาในแท็บนี้ใช้คิดต้นทุนขาย"
  - "เลือกเพราะกุญแจเป็น component ของตู้ด้วย ถ้าซื้อมาขายไปอย่างเดียวไม่ต้องเลือก"
```

Organizational Levels: Plant `1000`, Storage Location RM01, Sales Org. `1000`, Distr. Channel `10` ถ้าจะเก็บบางส่วนไว้ขายที่ FG01 ให้เพิ่มทีหลังด้วย `MMSC` (บทที่ 10)

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Cabinet lock set / `PC` / TG01 |
| Purchasing | Order Unit / Purchasing Group | `CAR` (1 CAR = 50 PC) / `101` |
| Sales: sales org. 1 | Delivering Plant / Tax classification | `1000` / 1 |
| Sales: sales org. 2 | Item category group / Acct assignment grp | `NORM` / `01` |
| Sales: General/Plant | Availability check / Trans. Grp / LoadingGrp | `02` / `0001` / `0002` |
| MRP 1 | MRP Type / Controller / Reorder Point / Lot size / Fixed lot size | `VB` / `001` / 200 / `FX` / 300 |
| MRP 2 | Procurement type / Plnd Deliv. Time / GR Processing Time | `F` / 18 / 1 |
| Accounting 1 | Valuation Class / Price control / Moving price | `3100` / `V` / 120.00 |

**ทำได้ทันที** ซื้อ รับของ ขาย ส่งของ และใช้เป็น component ใน BOM ได้

**ยังทำไม่ได้** ถ้า item category group เป็น `NORM` จะขายแบบ third-party (ผู้ขายส่งของตรงถึงลูกค้า) ไม่ได้ ต้องตั้งเป็น `BANS` หรือเปลี่ยน item category ในใบขาย (บทที่ 20)

**พลาดบ่อย** ใช้ `VB` กับของที่เป็น component แล้วเข้าใจว่า MRP จะซื้อเผื่อใบสั่งผลิตให้ ที่จริง `VB` เอายอดคงเหลือรวมของที่กำลังเข้าไปเทียบกับ reorder point เท่านั้น [@help-5997b653] ถ้าเดือนหน้าจะผลิตตู้ 500 ใบ ระบบจะยังไม่สั่งกุญแจล่วงหน้า จนกว่ายอดจะต่ำกว่า 200 ถ้าโรงงานใช้กุญแจมากกว่าขายปลีกแล้ว ให้เปลี่ยนเป็น `PD`

**งานต่อ** ใส่ราคาซื้อที่ `ME11` และราคาขายที่ `VK11`

## VERP: PK-CARTON-001

ใช้กับวัสดุหีบห่อ กล่องกระดาษใช้ได้สองทาง ทางแรกใส่เป็น component ใน BOM ของตู้ ทางที่สองใช้เป็นกล่องของ handling unit (หน่วยบรรจุที่มีเลขติดตามของตัวเอง) ตอนส่งของ วัสดุตัวเดียวใช้ได้ทั้งสองทาง แต่กล่องของสินค้าหนึ่งตัวต้องเลือกทางเดียว

Organizational Levels: Plant `1000`, Storage Location RM01

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Carton box cabinet / `PC` / PK01 |
| Basic data 1 | Gross Weight | 1.200 `KG` |
| Purchasing | Purchasing Group | `101` |
| MRP 1, 2 | MRP Type / Controller / Lot size / Procurement type | `PD` / `001` / `EX` / `F` |
| MRP 2 | Plnd Deliv. Time / GR Processing Time | 7 / 1 |
| Accounting 1 | Valuation Class / Price control / Moving price | `3050` / `V` / 30.00 |
| Costing 1 | With Qty Structure / Material origin | ติ๊กทั้งคู่ |
| Sales: General/Plant (เมื่อใช้ handling unit) | Packaging material type / Allowed pkg weight | ตาม customizing / 25 `KG` |

แท็บ Sales: General/Plant ของ VERP มีกลุ่มช่อง Packaging material data เพิ่มมา Packaging material type (`MARA-VHART`) กำหนดวิธีออกเลข handling unit และกำหนดว่าใบส่งของจะมีบรรทัดของกล่องหรือไม่ Allowed pkg weight (`MARA-ERGEW`) คือน้ำหนักมากที่สุดที่บรรจุได้ ส่วน Gross Weight ใน Basic data 1 ใช้เป็นน้ำหนักกล่องเปล่า (tare) ของ handling unit [@help-2f8dbf53]

**ทำได้ทันที** ซื้อ รับของ และตัดเป็น component ตอนผลิตได้

**พลาดบ่อย** ใส่กล่องใน BOM ของตู้ไว้แล้ว แต่ตั้ง Packaging material type ให้สร้างบรรทัดในใบส่งของด้วย กล่องใบเดียวจึงถูกตัดสต็อกสองครั้ง คือตอนผลิตและตอนส่งของ ถ้าใส่กล่องใน BOM ให้เลือก type ที่ไม่สร้างบรรทัดในใบส่งของ

**งานต่อ** ใส่กล่องใน BOM ตามหัวข้อสุดท้ายของบทนี้ ส่วนการบรรจุตอนส่งของอยู่ในบทที่ 20

## ERSA: SP-BEARING-001

ใช้กับอะไหล่ ซึ่งใช้ไม่บ่อยแต่ขาดไม่ได้ จึงให้ระบบสั่งซื้อเมื่อยอดต่ำกว่า reorder point และเติมให้ถึงยอดสูงสุดที่กำหนด เอกสาร SAP ระบุว่า reorder point ใช้คู่กับ lot size แบบจำนวนคงที่ (`FX`) หรือแบบเติมให้ถึงยอดสูงสุด (`HB`) ได้ [@help-5997b653]

Organizational Levels: Plant `1000`, Storage Location SP01

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Bearing 6204 / `PC` / SP01 |
| Purchasing | Purchasing Group | `101` |
| MRP 1 | MRP Type / Controller / Reorder Point / Lot size / Maximum stock level | `VB` / `001` / 4 / `HB` / 10 |
| MRP 2 | Procurement type / Plnd Deliv. Time / Safety Stock | `F` / 7 / 2 |
| Plant data / stor. 1 | Storage Bin | `SP-A-04` |
| Accounting 1 | Valuation Class / Price control / Moving price | `3040` / `V` / 850.00 |

```sapgui
caption: MRP 1 ของลูกปืน VB คู่กับ HB ให้เติมกลับไปถึง 10 เมื่อเหลือต่ำกว่า 4
tcode: MM01
title: "Create Material SP-BEARING-001 (Spare parts)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Purchase order text, MRP 1, MRP 2, MRP 3, MRP 4]
active: 1
body:
  - rows:
      - [{l: Material, v: SP-BEARING-001, w: 18, ro: true}, {v: Bearing 6204, w: 36}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant}]
  - group: General Data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, ro: true, d: Piece}, {l: MRP group, v: "", w: 5, f4: true}]
      - [{l: Purchasing Group, v: "101", w: 4, f4: true}, {l: ABC Indicator, v: C, w: 2, f4: true}]
  - group: MRP procedure
    rows:
      - [{l: MRP Type, v: VB, w: 3, f4: true, d: Manual reorder point planning, n: 1}]
      - [{l: Reorder Point, v: "4", w: 13, hot: true, n: 2}, {l: Planning time fence, v: "", w: 4}]
      - [{l: Planning cycle, v: "", w: 4, f4: true}, {l: MRP Controller, v: "001", w: 4, f4: true, n: 3}]
  - group: Lot size data
    rows:
      - [{l: Lot size, v: HB, w: 3, f4: true, d: Replenish to maximum stock level, n: 4}]
      - [{l: Minimum Lot Size, v: "", w: 13}, {l: Maximum Lot Size, v: "", w: 13}]
      - [{l: Fixed lot size, v: "", w: 13}, {l: Maximum stock level, v: "10", w: 13, hot: true, n: 5}]
status: {k: S, t: ""}
notes:
  - "**MRP Type** `VB` คือสั่งเมื่อยอดต่ำกว่า reorder point ที่กรอกเอง เก็บที่ `MARC-DISMM`"
  - "**Reorder Point** ถ้าลืมกรอกจะเจอ `M3 439` \"Specify the reorder point for reorder point planning\" เก็บที่ `MARC-MINBE`"
  - "**MRP Controller** ต้องใส่เมื่อ MRP Type ไม่ใช่ ND เก็บที่ `MARC-DISPO`"
  - "**Lot size** `HB` คือสั่งเท่าที่ขาดจาก Maximum stock level เก็บที่ `MARC-DISLS`"
  - "**Maximum stock level** ใส่จำนวนที่ชั้นวางรับได้ เก็บที่ `MARC-MABST`"
```

สมมติมี 5 ชิ้น ช่างเบิก 2 ชิ้นไปซ่อม เหลือ 3 ชิ้นซึ่งต่ำกว่า 4 ระบบจะจดวัสดุนี้ไว้ให้ MRP วางแผนในรอบถัดไป [@help-5997b653] แล้ว MRP จะเสนอสั่ง 10 − 3 = 7 ชิ้น ตามสูตรของ `HB` [@help-c897b653] ถ้าใช้ `EX` แทน จะได้ PR แค่ 1 ชิ้น

**ทำได้ทันที** ซื้อ รับเข้า SP01 และเบิกเข้า cost center (movement type 201) หรือเบิกเข้า order งานซ่อม (261) ได้

**ยังทำไม่ได้** ช่างยังค้นอะไหล่จากเครื่องจักรไม่เจอ จนกว่าจะใส่อะไหล่ใน BOM ของเครื่อง (บทที่ 21) และระบบจะยังไม่เสนอซื้อเอง จนกว่าจะมีคนตั้งรอบ MRP ให้ plant นี้

**พลาดบ่อย** สร้างอะไหล่ตัวเดียวกันเป็นสามรหัสเพราะยี่ห้อต่างกัน ให้ใช้รหัสเดียวแล้วเก็บเลขของผู้ผลิตแต่ละรายเป็น MPN (manufacturer part number บทที่ 7) ส่วนอะไหล่ที่ส่งไปซ่อมแล้วนำกลับมาใช้ ต้องตกลงตั้งแต่แรกว่าจะแยกราคาของใหม่กับของซ่อม (split valuation) หรือไม่ เพราะถ้ามีสต็อกแล้ว ต้องนำสต็อกออกให้หมดก่อนจึงจะเปิดได้ (บทที่ 11)

## HIBE: วัสดุสิ้นเปลืองที่คุมสต็อก

ใช้กับวัสดุสิ้นเปลืองที่บัญชีต้องการให้แสดงมูลค่าคงเหลือในงบ ตัวอย่างคือน้ำมันหล่อลื่น OS-OIL-001 ที่ซื้อมาเก็บไว้แล้วค่อยเบิกใช้เข้า cost center ค่าใช้จ่ายจะเกิดในวันที่เบิก

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Machine oil ISO 68 / `L` / กลุ่มวัสดุโรงงาน |
| Purchasing | Order Unit / Purchasing Group | `DR` (1 DR = 200 L) / `101` |
| MRP 1, 2 | MRP Type / Controller / Reorder Point / Lot size / Fixed lot size / Procurement type | `VB` / `001` / 100 / `FX` / 200 / `F` |
| Accounting 1 | Valuation Class / Price control / Moving price | `3030` / `V` / 95.00 |

**ทำได้ทันที** ซื้อ รับของ และเบิกด้วย movement type 201 โดยใส่ cost center ได้

**ยังทำไม่ได้** ขายไม่ได้ เพราะในระบบมาตรฐาน HIBE ไม่มีข้อมูลขาย [@help-9d7cbd53]

**พลาดบ่อย** คนหยิบน้ำมันไปใช้โดยไม่เบิกในระบบ พอนับสิ้นปีของขาดไปเป็นร้อยลิตร ค่าใช้จ่ายทั้งปีจึงไปลงในเดือนเดียว ถ้าไม่มีคนเบิกในระบบจริง ให้ใช้ NLAG ซึ่งลงค่าใช้จ่ายตอนรับของเลย

HIBE เป็น component ใน BOM ได้ แต่บริษัทตั้งใน customizing ห้ามใช้เป็นตัวแม่ของ BOM ผลิตได้ เอกสาร SAP ยก HIBE เป็นตัวอย่างของกรณีนี้ [@help-4505c453]

## UNBW: NV-GLOVE-001

ใช้กับของที่ต้องนับจำนวนแต่บัญชีไม่นับเป็นสินค้าคงเหลือ ตัวอย่างคือถุงมือเซฟตี้ที่ฝ่ายความปลอดภัยอยากรู้ว่าเหลือกี่คู่

```sapgui
caption: Select View(s) ของ UNBW เลือกเฉพาะ view ที่ใช้คุมจำนวน ไม่ต้องมี Accounting
dialog:
  title: Select View(s)
  body:
    - table:
        cols: [{h: View, w: 40}]
        rows:
          - {c: [Basic Data 1], sel: true}
          - {c: [Basic Data 2], sel: true}
          - [Classification]
          - {c: [{v: Purchasing, n: 1}], sel: true}
          - [Purchase Order Text]
          - {c: [{v: MRP 1, n: 2}], sel: true}
          - [MRP 2]
          - {c: [{v: General Plant Data / Storage 1, n: 3}], sel: true}
          - [General Plant Data / Storage 2]
    - row: [{cb: false, l: View selection only on request}]
    - row: [{cb: false, l: Create views selected}]
  buttons: [{t: Continue, ok: true}, "Organizational levels", "Data", {t: Cancel, cancel: true}]
notes:
  - "ต้องเปิดเพื่อออก PO ทุกบรรทัดใน PO ต้องใส่ account assignment"
  - "ใส่ MRP Type `ND` เมื่อสั่งซื้อเองตามรอบ"
  - "ตอนถาม Organizational Levels ให้ใส่ Storage Location SP01 ซึ่งเป็นที่เก็บถุงมือ"
```

บางบริษัทเปิด Accounting 1 ให้ UNBW ด้วย เพื่อให้ระบบเสนอเลขบัญชีค่าใช้จ่ายใน PO จาก Valuation Class ถึงเปิดแล้วสต็อกก็ยังไม่มีมูลค่า เพราะ type นี้ปิดการบันทึกมูลค่าไว้ที่ `T134M-WERTU`

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Safety gloves / `PAA` / NV01 |
| Purchasing | Purchasing Group | `101` |
| MRP 1 | MRP Type | `ND` |
| Plant data / stor. 1 | Storage Bin | `SP-B-01` |

ตัวอย่างนี้ซื้อ 100 คู่ คู่ละ 35 บาท แล้วเบิก 20 คู่

| ขั้น | ต้องใส่อะไร | จำนวนในคลังหลังทำ | รายการบัญชี |
|---|---|---|---|
| PO | Account assignment `K`, cost center 1010 | 0 | ไม่มี |
| `MIGO` 101 รับของ | Storage location SP01 | 100 | Dr ค่าใช้จ่าย 3,500 / Cr GR/IR 3,500 |
| `MIGO` 201 เบิก 20 คู่ | Cost center | 80 | ไม่มี |

ค่าใช้จ่ายลงที่ cost center ตั้งแต่วันรับของ แต่จำนวนจะเข้า unrestricted stock ก่อนเสมอ ระบบไม่ตัดเป็นของใช้แล้วให้ตอนรับ [@help-cd63bd53] จึงต้องทำใบเบิกอีกครั้งเพื่อให้ยอดลด

**พลาดบ่อย** คนคลังเห็นว่าค่าใช้จ่ายลงไปแล้วจึงไม่เบิกในระบบ ยอดถุงมือในระบบเลยมากกว่าของจริงขึ้นทุกเดือน ถ้าหน้างานไม่ได้เบิกในระบบทุกครั้ง ให้ใช้ NLAG แทน

**ข้อควรระวัง** ถ้าภายหลังบัญชีอยากให้ถุงมือมีมูลค่า จะเปลี่ยน type จาก UNBW เป็น HIBE ตอนที่ยังมียอดไม่ได้ ต้องเบิกให้เป็นศูนย์ทุก plant ก่อน (บทที่ 13)

## NLAG: NS-PEN-001

ใช้กับของที่ซื้อมาแจกหรือใช้เลยโดยไม่นับสต็อก เช่น ปากกา ที่ยังสร้างรหัสให้ก็เพื่อให้สั่งซื้อซ้ำง่ายและรวมยอดซื้อได้

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Office pen / `PC` / NS01 |
| Purchasing | Purchasing Group | `101` |

เปิดแค่ Basic data กับ Purchasing ก็พอ ตอนเปิด PO ต้องใส่ account assignment ทุกครั้ง เพราะเป็นการซื้อเพื่อใช้ทันที [@help-377eb653] ถ้าลืมใส่ ระบบจะไม่ให้ผ่านตามรูปนี้

```sapgui
caption: ME21N ซื้อปากกาแล้วลืมใส่ช่อง A (ผู้ขายและราคาเป็นตัวอย่าง)
tcode: ME21N
title: Create Purchase Order
menu: [Purchase Order, Edit, Goto, Environment, System, Help]
apptb: [Document Overview On, Hold, Check, Print Preview, Messages]
body:
  - rows:
      - [{v: Standard PO, w: 16, f4: true}, {l: Vendor, v: "100001", w: 20, f4: true, d: Siam Steel Supply}]
  - group: Item Overview
    table:
      cols: [{h: Itm, w: 4, r: true}, {h: A, w: 3}, {h: I, w: 3}, {h: Material, w: 13}, {h: Short Text, w: 12}, {h: PO Quantity, w: 11, r: true}, {h: OUn, w: 4}, {h: Net Price, w: 9, r: true}, {h: Curr., w: 5}, {h: Matl Group, w: 10}, {h: Plnt, w: 5}]
      rows:
        - {c: ["10", {v: "", n: 1}, "", NS-PEN-001, Office pen, "100", PC, "8.00", THB, NS01, "1000"], sel: true}
  - group: "Item [ 10 ] NS-PEN-001, Office pen"
    rows:
      - [{l: AccAssCat, v: "", w: 3, f4: true, hot: true, n: 2}]
      - [{l: G/L Account, v: "", w: 10, f4: true, n: 3}, {l: Cost Center, v: "", w: 10, f4: true}]
status: {k: E, t: "Account assignment mandatory for material NS-PEN-001 (enter acc. ass. cat.)", n: 4}
notes:
  - "ช่อง **A** คือ account assignment category ให้ใส่ `K` เมื่อลงค่าใช้จ่ายที่ cost center"
  - "**AccAssCat** เป็นค่าเดียวกับช่อง A ใส่ที่ไหนก็ได้"
  - "**G/L Account** ระบบเสนอให้ถ้าทีม config ตั้งไว้ ไม่อย่างนั้นต้องใส่เอง"
  - "ข้อความ `ME 062` แปลว่าวัสดุนี้ต้องมี account assignment ใส่ `K` กับ cost center แล้วบันทึกใหม่"
```

ข้อความ `ME 062` [@ds-me] ขึ้นกับ UNBW ได้เหมือนกัน

**ทำได้ทันที** ซื้อ รับของ และตรวจบิลได้ รายงานซื้อแสดงยอดรวมของรหัสนี้

**ยังทำไม่ได้** ดูยอดใน `MMBE` เบิก โอน หรือนับสต็อกไม่ได้ เพราะระบบไม่ได้เก็บจำนวน ถ้าเจอ `M7 206` "Material & not managed in stock on quantity basis" ให้ตรวจ Material Type ก่อน

**พลาดบ่อย** ผู้ใช้ขอรหัส NLAG ให้ของทุกอย่างรวมทั้งของที่ซื้อครั้งเดียว ของที่ไม่ซื้อซ้ำไม่ต้องสร้างรหัส ให้เปิด PO โดยพิมพ์ Short Text กับ Material Group แทน

## DIEN และ SERV: บริการ

การซื้อบริการใน SAP ทำได้สามทาง เลือกจากตารางนี้ ในตาราง service entry sheet คือใบบันทึกว่าผู้รับเหมาทำงานไปเท่าไร

| ทาง | สร้าง master data ที่ไหน | ยืนยันว่างานเสร็จด้วย | เหมาะกับ |
|---|---|---|---|
| DIEN | material master ที่ใช้ type DIEN | `MIGO` 101 เหมือนรับของ | บริการราคาเหมาที่นับเป็นครั้ง และบริการที่ขายให้ลูกค้าด้วย เช่น ค่าติดตั้ง |
| External service | service master ที่ `AC03` และใช้ item category D ใน PO | service entry sheet ที่ `ML81N` | งานที่มีรายการย่อยและต้องอนุมัติปริมาณงานจริง |
| SERV (S/4HANA ไม่รวม 1605) | material master ที่ใช้ type SERV | service entry sheet แบบ lean ในแอป Fiori | บริการใหม่ทั้งหมดบน S/4HANA |

ตัวอย่างคือ SV-INSTALL-001 ค่าติดตั้งตู้ ซึ่งซื้อจากผู้รับเหมาและขายให้ลูกค้า

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Cabinet installation / `AU` / กลุ่มบริการ |
| Purchasing | Purchasing Group | `101` |
| Sales: sales org. 1, 2 | Tax classification / Item category group / Acct assignment grp | 1 / `DIEN` / `02` |

ทั้ง NLAG และ DIEN ระบบเสนอ item category group เป็น `DIEN` เหมือนกัน เวลาขาย ระบบจะคิดราคาให้ แต่ไม่ตรวจว่ามีของพร้อมส่งหรือไม่ [@help-198bc953]

::: s4 SERV ใน S/4HANA
บน S/4HANA เอกสาร SAP แนะนำให้ใช้ SERV แทน DIEN โดยเฉพาะเมื่อซื้อบริการแบบ lean service procurement ความต่างที่ผู้ใช้จะเจอคือ DIEN รับของด้วย goods receipt ได้ ส่วน SERV ไม่มีข้อมูลสต็อกเลย และบางช่องถูกกำหนดมาแล้วตั้งแต่ตอนสร้าง เช่น Industry standard Description [@help-9d7cbd53]

การสร้าง service entry sheet แบบ lean ทำในแอป Manage Service Entry Sheets - Lean Services และต้องมีอย่างน้อยหนึ่งบรรทัดที่เป็น product type group 2 (Service) [@help-e175f4d4] SERV ไม่ได้ใช้ `ML81N` ถ้าบริษัทยังใช้ SAP GUI เป็นหลัก ให้คุยเรื่องนี้ก่อนตัดสินใจ

ในใบสั่งซ่อมบำรุง SERV ใช้ item category N สำหรับงานที่รู้มูลค่าแน่นอน และ E สำหรับงานที่ตั้งวงเงินไว้ [@help-bf1d6d21]
:::

**พลาดบ่อย** ใช้ NLAG กับบริการเพราะเห็นว่าไม่มีสต็อกเหมือนกัน ซื้อได้จริง แต่รายงานซื้อจะแยกของกับบริการไม่ออก และต้องไล่ดูทีละบิลว่าใบไหนต้องหักภาษี ณ ที่จ่าย

## สูตรย่อของ type ที่เจอไม่บ่อย

แต่ละหัวข้อบอกแค่ค่าที่ทำให้ type นั้นทำงานต่างจากวัสดุทั่วไป ช่องอื่นกรอกตามสูตรของวัสดุที่ใกล้เคียงกันข้างบน ความหมายของแต่ละ type อยู่ในบทที่ 3

### KMAT: สินค้าที่ลูกค้าเลือกสเปกเอง

ตัวอย่างคือ KM-CABINET-001 ตู้ที่ลูกค้าเลือกสีและจำนวนชั้นตอนสั่ง สร้างรหัสเดียวแทนการสร้างครบทุกแบบ

- **Basic data 2** ช่อง Material is configurable ถูกติ๊กมาให้จาก Material Type แล้ว [@help-9d7cbd53]
- **Classification** ผูก class ชนิด 300 ที่เก็บหัวข้อให้เลือก เช่น สี และจำนวนชั้น
- **Sales: sales org. 2** ใส่ Item category group `0002` และ **MRP 3** ใส่ Strategy group `25`
- **งานต่อ** สร้าง configuration profile ที่ `CU41` และ BOM ที่รวมชิ้นส่วนของทุกแบบ ขั้นตอนเต็มอยู่ในบทที่ 21 ส่วนการเปิดใบขายอยู่ในบทที่ 20

### HERS: เลขชิ้นส่วนของผู้ผลิต

ใช้เมื่อลูกปืน SP-BEARING-001 ซื้อแทนกันได้จากผู้ผลิตหลายราย ถ้ามีผู้ผลิตรายเดียวไม่ต้องสร้าง HERS ให้กรอกเลขของผู้ผลิตในวัสดุของเราเอง (บทที่ 7)

1. เปิด `MM01` เลือก Material Type `HERS` สร้างหนึ่งตัวต่อหนึ่งเลขของผู้ผลิต เช่น MP-BEARING-01
2. ใน Purchasing ใส่ Mfr Part Number, Manufact. (เลขของผู้ผลิต) และเลขวัสดุของเราที่คุมสต็อก คือ SP-BEARING-001 (`MARA-BMATN`) [@help-6f80b653]
3. เปิด `MM02` ที่ SP-BEARING-001 ใส่ Mfr Part Profile ใน Purchasing ค่านี้กำหนดว่า PO ต้องระบุเลขของผู้ผลิตหรือไม่ และ info record ทำที่วัสดุตัวไหน [@help-6f80b653]

ของที่รับเข้ามาเก็บเป็นสต็อกของ SP-BEARING-001 เสมอ [@help-6f80b653] ถ้าไม่มีช่องเหล่านี้ให้กรอก ให้ถามทีม config ว่าเปิดใช้ manufacturer part number ไว้หรือยัง

### PIPE: น้ำ ไฟฟ้า แก๊ส ที่จ่ายผ่านท่อ

ตัวอย่างคือ UT-WATER-001 น้ำที่ไหลเข้าเครื่องล้างชิ้นงาน ไม่มีสต็อกให้นับและไม่ต้องสั่งซื้อ [@help-862abb53]

1. เปิด `MM01` เลือก Material Type `PIPE` เลือก Basic data, Purchasing และ Accounting 1 ซึ่ง SAP ให้มีเสมอสำหรับวัสดุแบบนี้ [@help-5462bd53] แล้วใส่ Plant 1000 ส่วน Base Unit ใช้หน่วยที่มิเตอร์วัด เช่น `M3` ไม่ต้องเปิด MRP
2. ใน Accounting 1 ตั้ง Price control เป็น `V` ค่าใช้จ่ายจะลงตามราคาใน pipeline info record เต็มจำนวน ราคาที่ใส่ในช่อง Moving price จึงไม่มีผล ถ้าตั้งเป็น `S` ส่วนต่างระหว่างราคาสองตัวจะไปลงบัญชี price difference [@help-5462bd53]
3. เปิด `ME11` เลือก Info category เป็น Pipeline แล้วใส่ผู้ขายกับราคา ระบบคิดมูลค่าทุกครั้งที่เบิกจากราคาใน info record นี้ [@help-862abb53]
4. เบิกที่ `MIGO` ด้วย movement type 201 เข้า cost center หรือ 261 เข้าใบสั่งผลิต โดยใส่ special stock indicator `P` [@help-5d62bd53]
5. ผู้ขายไม่ต้องส่ง invoice มา บัญชีตั้งหนี้เองเป็นงวดจากยอดที่เบิก [@help-1e6fb653] ด้วย `MRKO` เหมือนของฝากขายในบทที่ 16

### LEIH และ LEER: ภาชนะที่ต้องได้คืน

LEIH คือภาชนะของเราที่หมุนไปกับลูกค้า เช่น พาเลต PL-PALLET-001 ที่รองตู้ไปส่ง ส่วน LEER คือภาชนะเปล่าที่มีมัดจำ เช่น ลังและขวด ซึ่งผูกกับสินค้าเต็มผ่าน BOM [@help-9d7cbd53]

- **ช่องที่ขาดไม่ได้** คือ Item category group ใน Sales: sales org. 2 ให้ใส่ `LEIH` ระบบใช้ค่านี้รู้ว่าเป็นของที่ต้องคืน [@help-f265b653] ช่องอื่นกรอกตามสูตร VERP และเพิ่ม Sales: sales org. 1
- **ถ้าระบบไม่มี type LEIH** ให้ใช้ type VERP แล้วใส่ `LEIH` ในช่อง Item category group เหมือนกัน จากประสบการณ์ type LEIH มักมีมากับระบบ แต่ไม่อยู่ในรายการ type ของเอกสาร SAP ที่อ้างข้างบน
- **ตอนส่งของ** ใส่พาเลตเป็นอีกบรรทัดในใบขาย จ่ายออกแล้วยอดย้ายไปเป็น special stock ของลูกค้ารายนั้น มูลค่ายังเป็นของบริษัท [@help-f265b653]
- **ตอนได้คืน** เปิดใบขายประเภท `LA` ยอดจะกลับเข้าสต็อกของเรา ถ้าลูกค้าเก็บไว้หรือทำพัง เปิดประเภท `LN` แล้วเรียกเก็บเงินได้ [@help-f265b653] movement type ของแต่ละกรณีอยู่ในบทที่ 17

กล่องที่ใช้ครั้งเดียวทิ้งให้ใช้ VERP ตามหัวข้อ PK-CARTON-001 ส่วนขั้นตอนบรรจุตอนทำ delivery อยู่ในบทที่ 20

### FHMI: เครื่องมือช่วยผลิต

ตัวอย่างคือ FX-WELD-001 อุปกรณ์จับโครงตู้ตอนเชื่อมที่ WELD01 (jig) SAP เรียกเครื่องมือแบบนี้รวมว่า PRT (production resources/tools)

1. เปิด `MM01` เลือก Material Type `FHMI` เลือก Basic data, Purchasing และ Production resources/tools แล้วใส่ Plant 1000 ซึ่งแท็บนี้บังคับ [@help-8915c453]
2. ในแท็บ Production resources/tools ใส่ Task list usage คือใช้กับ routing ชนิดไหนได้ และ Control key คือให้ระบบเอาเครื่องมือนี้ไปคิดในงานไหนบ้าง ค่าให้เลือกขึ้นกับ customizing จอเต็มอยู่ในบทที่ 8
3. เปิด `CA02` ที่ routing ของ SF-FRAME-001 แล้วผูก FX-WELD-001 กับขั้นตอนเชื่อม ตามขั้นตอนในบทที่ 8

ตรวจ Base Unit ให้ถูกก่อนผูก เพราะผูกกับขั้นตอนงานแล้วจะเปลี่ยน Base Unit กับ Unit of issue ไม่ได้ [@help-248ac953] FHMI คุมแค่จำนวน [@help-9d7cbd53] ตอนซื้อจึงต้องใส่ account assignment เหมือน UNBW

## สร้างวัสดุของตู้ FG-CABINET-001 ทั้งชุด

ให้สร้างวัสดุที่เป็น component ก่อน แล้วค่อยสร้างตัวแม่ เพราะตอนสร้าง BOM ระบบตรวจว่า component มีข้อมูลใน plant แล้ว และการคิดต้นทุนก็เริ่มจากชั้นล่างสุด [@help-a894d753]

```flow
caption: ลำดับการสร้างทั้งชุด ตัวเลขคือขั้นในตารางถัดไป
nodes:
  - {id: buy, at: [0, 0], t: "1-3 ของซื้อ", s: "MM01", fields: ["RM-STEEL-001", "TG-LOCK-001", "PK-CARTON-001"]}
  - {id: sf, at: [1, 0], t: "4 SF-FRAME-001", s: "MM01 ราคา S ชั่วคราว", k: sap}
  - {id: fg, at: [2, 0], t: "5 FG-CABINET-001", s: "MM01 ราคา S ชั่วคราว", k: sap}
  - {id: co, at: [0, 1], t: "6-7 ค่าแรงและ work center", s: "KP26, CR01", k: fi}
  - {id: sfb, at: [1, 1], t: "8-9 BOM และ routing ของโครง", s: "CS01, CA01", k: pp}
  - {id: fgb, at: [2, 1], t: "10-12 BOM, routing และ version", s: "CS01, CA01, C223", k: pp}
  - {id: ck, at: [3, 1], t: "13-14 คิดต้นทุนและ release", s: "CK11N, CK24", k: fi}
  - {id: mrp, at: [3, 2], t: "16 ทดสอบ MRP", s: "MD02, MD04", k: start}
edges:
  - [buy, sf]
  - [sf, fg]
  - [sf, sfb]
  - [fg, fgb]
  - [co, sfb]
  - [sfb, fgb]
  - [fgb, ck]
  - [ck, mrp]
```

ในตาราง activity type คือประเภทงานที่คิดค่าแรงเป็นชั่วโมง work center คือสถานีงาน และ routing คือขั้นตอนการผลิตพร้อมเวลา

| ขั้น | ทำอะไร | T-code | ค่าสำคัญ | รู้ได้อย่างไรว่าผ่าน |
|---|---|---|---|---|
| 1 | สร้างเหล็ก | `MM01` | ตามหัวข้อ ROH | `MM03` แสดงราคา 45.00 ใน Accounting 1 |
| 2 | สร้างกุญแจ | `MM01` | ตามหัวข้อ HAWA | `MM03` มีทั้ง Sales view และ Purchasing |
| 3 | สร้างกล่อง | `MM01` | ตามหัวข้อ VERP | `MM03` แสดงราคา 30.00 ใน Accounting 1 |
| 4 | สร้างโครง | `MM01` | ตามหัวข้อ HALB ราคาชั่วคราว 700 | Procurement type ใน MRP 2 เป็น `E` |
| 5 | สร้างตู้ | `MM01` | ตามหัวข้อ FERT ราคาชั่วคราว 1,000 | Strategy group ใน MRP 3 เป็น `40` |
| 6 | เตรียม cost center, activity type และอัตราค่าแรง (บัญชีต้นทุนเป็นคนทำ) | `KS01`, `KL01`, `KP26` | แรงงาน 100 บาทต่อชั่วโมง setup 500 บาทต่อชั่วโมง | บัญชีต้นทุนยืนยันว่ามีอัตราของงวดที่จะคิดต้นทุนแล้ว |
| 7 | สร้าง work center สองแห่ง คือ WELD01 (เชื่อม) และ ASSY01 (ประกอบ) | `CR01` | ผูก cost center กับ activity type ในแท็บ Costing | เปิด `CR03` แล้วเห็นทั้งสองแห่ง |
| 8 | สร้าง BOM ของโครง | `CS01` | Usage 1, base qty 1 PC, RM-STEEL-001 12 KG | เปิด `CS03` แล้วเห็นเหล็ก 12 KG |
| 9 | สร้าง routing ของโครง | `CA01` | WELD01 ตัดและเชื่อม รวม 1.6 ชั่วโมงแรงงานต่อตัว | เปิด `CA03` แล้วเห็นขั้นตอนครบ |
| 10 | สร้าง BOM ของตู้ | `CS01` | SF-FRAME-001, TG-LOCK-001, PK-CARTON-001 อย่างละ 1 PC | `CS12` แสดงสองชั้น |
| 11 | สร้าง routing ของตู้ | `CA01` | ASSY01 setup 1 ชั่วโมงต่อล็อต ประกอบ 1 ชั่วโมงแรงงานต่อตัว | เปิด `CA03` แล้วเห็นขั้นตอนครบ |
| 12 | สร้าง production version (S/4HANA ต้องมี ส่วน 1605 ไม่บังคับ) | `C223` | version 0001 จับคู่ BOM กับ routing ทั้งโครงและตู้ | กด Consistency check แล้วขึ้นไฟเขียว |
| 13 | คิดต้นทุนตู้ | `CK11N` | Costing lot size 10 | ได้โครง 700.00 และตู้ 1,000.00 |
| 14 | Mark แล้ว release | `CK24` | งวด 12/2026 ทำทั้งโครงและตู้ | Standard price ใน Accounting 1 เป็นราคาที่คำนวณได้ |
| 15 | ใส่ราคาซื้อและราคาขาย | `ME11`, `VK11` | ราคาซื้อเหล็ก กุญแจ กล่อง และราคาขายตู้ 1,450 | เปิด PO กับใบขายแล้วราคาขึ้นเอง |
| 16 | ทดสอบตั้งแต่ใบขายถึง MRP | `VA01`, `MD02`, `MD04` | ใบขาย 10 ตู้ | ได้ผลตรงกับตารางท้ายบท |

::: s4 จุดที่ต่างใน S/4HANA
MRP เลือก BOM จาก production version จึงต้องทำขั้น 12 เสมอ [@help-d2abce53] ถ้าไม่มี ตู้ยังได้ planned order แต่จะมีข้อความเตือนของ MRP (exception) เลข 52 "No BOM selected" [@help-3138697806] และ MRP จะไม่วางแผนโครงกับเหล็กให้ วิธีแก้อยู่ในบทที่ 19 ส่วนการรัน MRP ประจำทั้ง plant ใช้ `MD01N`
:::

### ตรวจโครงสร้างด้วย CS12 ก่อนคิดต้นทุน

เมื่อจบขั้น 10 ให้เปิด `CS12` ใส่จำนวน 10 ตู้ แล้วดูว่าแสดงครบสองชั้นและจำนวนถูกต้อง ถ้า BOM ผิดจะเห็นตั้งแต่จอนี้ ไม่ต้องรอให้ต้นทุนเพี้ยนก่อน

```sapgui
caption: CS12 ของตู้ 10 ใบ ต้องได้เหล็ก 120 KG
tcode: CS12
title: "Explode BOM: Multi-Level BOM"
menu: [List, Edit, Goto, Views, Settings, System, Help]
apptb: [Header, WhereUsed, Position]
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 30, ro: true}]
      - [{l: "Plant/Usage/Alt.", v: "1000 / 1 / 01", w: 15, ro: true}, {l: Reqd Qty (PC), v: "10", w: 8, ro: true, n: 1}]
  - table:
      cols: [{h: Lv, w: 5}, {h: Item, w: 6}, {h: ICt, w: 4}, {h: Component number, w: 17}, {h: Object description, w: 24}, {h: "Comp. Qty (CUn)", w: 15, r: true}, {h: Un, w: 4}]
      rows:
        - [".1", "0010", L, SF-FRAME-001, Cabinet frame welded, "10", PC]
        - {c: [{v: "..2", n: 2}, "0010", L, RM-STEEL-001, Steel sheet 1.2 mm, {v: "120", n: 3}, KG], sel: true}
        - [".1", "0020", L, TG-LOCK-001, Cabinet lock set, "10", PC]
        - [".1", "0030", L, PK-CARTON-001, Carton box cabinet, "10", PC]
notes:
  - "**Reqd Qty** ใส่จำนวนที่คูณง่าย เช่น 10 จะเห็นตัวเลขที่ผิดได้ทันที"
  - "บรรทัด **..2** คือชั้นที่สอง ถ้าไม่มีบรรทัดนี้ แปลว่า BOM ของโครงยังไม่มี ยังไม่ active หรือสร้างไว้คนละ usage"
  - "ถ้าเห็น 120 TO แปลว่าเลือกหน่วยผิดตอนสร้าง BOM ถ้าเห็น 12 KG แปลว่า base quantity ในหัว BOM ของโครงเป็น 10 แทนที่จะเป็น 1"
```

### ถ้าทำข้ามขั้นจะเจออะไร

| ข้ามอะไร | จะเจออะไร | แก้อย่างไร |
|---|---|---|
| สร้าง BOM ก่อนสร้างวัสดุที่เป็น component | `CS01` ไม่รับ component ที่ยังไม่มีข้อมูลที่ plant 1000 และขึ้น `29 102` "Material & not maintained in plant &" | สร้างหรือ extend วัสดุนั้นใน `MM01` ก่อน |
| คิดต้นทุนก่อนมี routing | ระบบคิดได้แค่ค่าวัสดุ โครงจึงได้ 540 และใน log มี `CK 229` "No routing could be determined for material &" ถ้าบริษัทตั้งข้อความนี้เป็นแค่คำเตือนและไม่มีใครอ่าน ราคา 540 จะถูก release ไปใช้จริง | สร้าง routing แล้วคิดใหม่ |
| คิดต้นทุนก่อนมีอัตราค่าแรง | `CK 017` "No activity price exists for cost ctr & CO area & act. type &" | ให้บัญชีต้นทุนใส่อัตราของงวดนั้นใน `KP26` |
| คิดต้นทุนโดยระบบหา BOM ไม่เจอ | `CK 111` "No BOM found for material & plant & lot size &" | สร้าง BOM ถ้ามีอยู่แล้ว ให้ตรวจว่าช่วง lot size ของ BOM รวมจำนวนที่ใช้คิดหรือไม่ |

### อ่านผลของ CK11N

ที่ costing lot size 10 ยอดรวมของตู้ต้องได้ 10,000 และสถานะเป็น KA ถ้าเป็น KF แปลว่ามี error ให้อ่าน log แก้ แล้วคิดใหม่ ภาพจอผลลัพธ์อยู่ในบทที่ 18 ต้นทุนต่อตัวแยกได้ดังนี้

| | เหล็ก | งานเชื่อม | โครง | กุญแจ | กล่อง | ประกอบ | ตู้ |
|---|---|---|---|---|---|---|---|
| คิดอย่างไร | 12 KG × 45 | 1.6 ชม. × 100 | รวม | 1 × 120 | 1 × 30 | (500 ÷ 10) + (1 ชม. × 100) | รวม |
| บาทต่อตัว | 540 | 160 | **700** | 120 | 30 | 150 | **1,000** |

ระบบคำนวณจาก material master, BOM, routing, work center และอัตราของ activity type [@help-9594d753] โดยคิดจาก component ชั้นล่างสุดขึ้นมาหาตู้ ราคาของที่ซื้อมาจากลำดับที่ตั้งไว้ใน valuation variant เช่น ใช้ planned price ก่อน ถ้าไม่มีจึงใช้ moving average price [@help-caf14b53]

เมื่อผลถูกต้องแล้วให้ทำขั้น 14 การ mark ตั้งราคานี้เป็นราคาอนาคต [@help-8e96d753] ส่วนการ release ทำให้เป็น standard price ปัจจุบันและตีมูลค่าสต็อกที่มีอยู่ใหม่ ทำได้งวดละครั้งและย้อนกลับไม่ได้ [@help-9d96d753] จึงควร release ตั้งแต่วัสดุยังไม่มีสต็อก

### ทดสอบด้วยใบขาย 10 ตู้

สมมติว่าวัสดุทุกตัวไม่มีสต็อก ยกเว้นกุญแจที่มี 320 ชิ้น เปิดใบขาย 10 ตู้ใน `VA01` รัน `MD02` ที่ FG-CABINET-001 โดยกด Enter สองครั้ง (บทที่ 19) ระบบวางแผน component ทุกชั้นให้ด้วย จากนั้นเปิด `MD04` ดูทีละตัว

| วัสดุ | ความต้องการ | สิ่งที่ควรเห็นใน `MD04` | ถ้าไม่เห็น ให้ตรวจ |
|---|---|---|---|
| FG-CABINET-001 | 10 PC | planned order 10 | MRP Type และ Availability check |
| SF-FRAME-001 | 10 PC | planned order 10 | BOM ของตู้ และ production version |
| PK-CARTON-001 | 10 PC | PR หรือ planned order 10 | BOM ของตู้ |
| RM-STEEL-001 | 120 KG | PR หรือ planned order 500 KG เพราะ Rounding value เป็น 500 | BOM ของโครง และ Rounding value |
| TG-LOCK-001 | 10 PC | ไม่มีข้อเสนอซื้อ เพราะใช้ VB และยอด 320 ยังสูงกว่า 200 | ถ้ามีข้อเสนอซื้อขึ้นมา ให้ตรวจ MRP Type และ Reorder Point |

MRP วางแผนตู้ก่อน แล้วจึงวางแผนโครง กุญแจ กล่อง และเหล็กเป็นลำดับสุดท้าย ลำดับนี้มาจาก low-level code คือเลขที่บอกว่าวัสดุอยู่ชั้นไหนของ BOM (ตู้เป็น 0 โครง กุญแจ กล่องเป็น 1 เหล็กเป็น 2) เมื่อถึงคิวเหล็ก ระบบจึงรู้ความต้องการจากโครงครบแล้ว [@help-a797b653]

::: check ก่อนบอกว่าวัสดุทั้งชุดพร้อมใช้
- วัสดุทั้งห้าตัวมี view ที่ plant 1000 ครบตามตารางแรกของบท
- `CS12` ของตู้แสดงสองชั้น และได้เหล็ก 12 KG ต่อโครง
- `CK11N` ได้สถานะ KA และอ่านคำเตือนใน log ครบแล้ว
- ราคาใน Accounting 1 ของโครงและตู้มาจากการ release แล้ว ไม่ได้ค้างเป็นราคาชั่วคราวที่พิมพ์เอง
- ใบขายทดสอบขึ้นราคา 1,450 และ `MD04` ให้ผลตรงกับตารางข้างบน
- ถ้าจะส่งจากบางนา ได้ extend ตู้ไป plant 1100 ครบทั้ง Sales: General/Plant, MRP, Plant data / stor. และ Accounting 1 แล้ว
:::
