# สูตรสำเร็จตาม Material Type

เปิดบทนี้ค้างไว้ข้างจอตอนสร้างวัสดุ แต่ละหัวข้อบอกว่าเลือก view ไหน ใส่ค่าอะไรขั้นต่ำ บันทึกแล้วทำอะไรได้ ทำอะไรยังไม่ได้ และคนมักพลาดตรงไหน ความหมายละเอียดของแต่ละช่องอยู่ในบทที่ 6 ถึง 11

เลข Valuation Class เป็นค่าจากระบบมาตรฐาน ส่วนราคา เลขบัญชี cost center และเวลาผลิตเป็นตัวเลขตัวอย่าง วัสดุ OS-OIL-001 กับ SV-INSTALL-001 สมมติเพิ่มเฉพาะในบทนี้

ทุกตัวที่ MRP Type ไม่ใช่ `ND` มีอีกสองช่องที่ตารางไม่ได้เขียนซ้ำทุกครั้ง คือ SchedMargin key `000` ใน MRP 2 ถ้าว่างจะเจอ `M3 070` "Enter the scheduling margin key" กับ Availability check `02` ใน MRP 3

## View ไหนต้องมี แยกตาม Material Type

**ต้อง** = เปิดตั้งแต่แรก ขาดแล้วงานหลักของวัสดุนั้นติดหรือทำได้ไม่ครบ · **เลือก** = ใส่เมื่อบริษัทใช้ฟังก์ชันนั้น · ว่าง = ไม่ต้องเปิด

| View | ใครกรอก | ROH | HALB | FERT | HAWA | VERP | ERSA | HIBE | UNBW | NLAG | DIEN / SERV |
|---|---|---|---|---|---|---|---|---|---|---|---|
| Basic data 1, 2 | Master data | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง |
| Classification | Master data | เลือก | เลือก | เลือก | เลือก | | เลือก | | | | |
| Sales: sales org. 1, 2 | ขาย | | | ต้อง | ต้อง | | | | | เลือก | เลือก |
| Sales: General/Plant | ขาย, จัดส่ง | | | ต้อง | ต้อง | เลือก | | | | | |
| Purchasing | จัดซื้อ | ต้อง | เลือก | | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง |
| MRP 1 ถึง 4 | วางแผน | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | เลือก | | |
| Work scheduling | ผลิต | | ต้อง | ต้อง | | | | | | | |
| Plant data / stor. 1, 2 | คลัง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | เลือก | | |
| Quality management | QM | เลือก | เลือก | เลือก | เลือก | | เลือก | | | | |
| Accounting 1 | บัญชี | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | ต้อง | | | |
| Costing 1 | บัญชีต้นทุน | ต้อง | ต้อง | ต้อง | เลือก | ต้อง | เลือก | เลือก | | | |

ถ้าระบบของคุณไม่มี view ให้เลือกตามตาราง แปลว่า type นั้นถูกตั้งต่างออกไปใน `OMS2` (บทที่ 3) อย่าเปลี่ยนไปใช้ type อื่นเพียงเพื่อให้ได้ view ที่ขาด ให้คุยกับทีม config ก่อน

ความต่างที่แท้จริงของสามกลุ่มใหญ่อยู่ที่ขั้นรับของ

```flow
caption: รับของขั้นตอนเดียวกัน ได้ผลสามแบบตาม Material Type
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

วัตถุดิบซื้อเข้ามาแปรรูป ไม่ขาย บัญชีตีราคาแบบ V เพราะราคาตลาดขยับ SAP เองแนะนำ moving average price เฉพาะกับวัตถุดิบและสินค้าซื้อมาขายไป [@help-d3f0d353] ในไทยแคบิเนตใช้ V กับของซื้อทุกตัว รวมกล่องกับอะไหล่ เพื่อให้กติกาเดียวกันทั้งกลุ่ม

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

**ทำได้ทันที** เปิด PR และ PO, รับของเข้า RM01, ตรวจบิล, ใส่ใน BOM, ให้ MRP เสนอซื้อ

**ยังทำไม่ได้** MRP เลือกผู้ขายให้เองไม่ได้จนกว่าจะมี info record หรือ source list (บทที่ 7)

**พลาดบ่อย** คนกรอกถือใบเสนอราคา 45,000 ต่อตันแล้วพิมพ์ 45000 ลงช่อง Moving price ทั้งที่ Price Unit เป็น 1 KG ราคาจึงเป็น 45,000 บาทต่อ KG ถ้าของล็อตแรกเข้าด้วยยอดยกมา (movement type 561) 1,000 KG มูลค่าสต็อกจะเป็น 45 ล้านแทนที่จะเป็น 45,000 บาท ตรวจด้วยคำถามเดียว ราคานี้คือราคาของ Base Unit กี่หน่วย

**งานต่อ** Info record `ME11` แล้วเดิน Procure-to-Pay ในบทที่ 16

## HALB: SF-FRAME-001

โครงตู้เชื่อมเอง ไม่ขาย เป็น component ของตู้ ตีราคาแบบ S เพราะอยากเห็นผลต่างการผลิตแยกออกมา HALB ซื้อจากภายนอกก็ได้ [@help-9d7cbd53] ถ้าวันหนึ่งจ้างข้างนอกทำ ให้เปลี่ยน Procurement type เป็น `F` หรือ `X` แล้ว extend Purchasing เพิ่ม

Organizational Levels: Plant `1000`, Storage Location SF01

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Cabinet frame welded / `PC` / SF01 |
| MRP 1 | MRP Type / Controller / Lot size | `PD` / `001` / `EX` |
| MRP 2 | Procurement type / Prod. stor. location | `E` / SF01 |
| Work scheduling | Production Supervisor / Prod.Sched.Profile | `001` / `000001` |
| Work scheduling | Setup / Processing / Interoperation / Base quantity | 0.5 / 2 / 0.5 / 100 (ล็อต 100 ตัวใช้ 3 วัน) |
| Accounting 1 | Valuation Class / Price control / Standard price | `7900` / `S` / 700.00 |
| Costing 1 | With Qty Structure / Material origin / Costing Lot Size | ติ๊กทั้งคู่ / 100 |

**ทำได้ทันที** ใส่เป็น component ใน BOM ของตู้ และให้ MRP สร้าง planned order

**ยังทำไม่ได้** สร้างใบสั่งผลิตที่ใช้งานได้จริง ถ้าไม่มี BOM จะเจอข้อความอย่าง `CO 025` "The material has no BOM" ถ้าไม่มี routing จะไม่มีเวลาและไม่มีต้นทุนค่าแรง

**พลาดบ่อย** เลือก `S` แล้วระบบบังคับราคา (`M3 132` "With price control S, enter a standard price") คนกรอกใส่ 1.00 ให้ผ่านไปก่อน แล้วไม่มีใครคำนวณต้นทุนต่อ ผลิตเสร็จ 100 ตัว สต็อกมีมูลค่า 100 บาท ส่วนต้นทุนจริงเกือบ 70,000 ไปโผล่เป็นผลต่างตอนปิดงวด ถ้ายังไม่รู้ราคาให้ใส่ค่าประมาณที่ใกล้ความจริง แล้วลงวันนัดคำนวณกับบัญชีต้นทุนไว้เลย

**งานต่อ** BOM `CS01`, routing `CA01`, cost estimate `CK11N` ตามลำดับในหัวข้อสุดท้ายของบทนี้

## FERT: FG-CABINET-001

ตัวนี้เปิด view เยอะที่สุด เพราะแตะทั้งขาย วางแผน ผลิต คลัง และบัญชี ในรายการมาตรฐานของ SAP type FERT ไม่มีข้อมูลจัดซื้อ เพราะถือว่าผลิตเองเท่านั้น [@help-9d7cbd53] หลายบริษัทเปิด Purchasing เพิ่มเองเมื่อมีการจ้างผลิตบางช่วง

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

ค่า consumption จำเป็นกับ strategy 40 เพราะระบบใช้มันจับคู่ใบขายกับแผนผลิต ถ้าว่างในวัสดุ ระบบไปหยิบค่าจาก MRP group แทน [@help-3923bf53] ถ้าช่วงวันที่ได้มาแคบเกินไป ใบขายหาแผนไม่เจอ MRP จะผลิตทั้งตามแผนและตามใบขาย ของล้นคลังโดยไม่มี error

```sapgui
caption: Work scheduling ของตู้ ใช้เวลาแบบไม่ขึ้นกับจำนวน เพราะผลิตล็อตละใกล้เคียงกัน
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
  - "`MARC-FEVOR` ใบสั่งผลิตไปอยู่ในรายการของหัวหน้างานคนนี้"
  - "`MARC-SFCPF` กำหนดว่าใบสั่งผลิต release หรือรับเข้าเองอัตโนมัติไหม"
  - "`MARC-LGPRO` ที่รับตู้เข้าเมื่อผลิตเสร็จ"
  - "Production version จับคู่ BOM กับ routing ใน S/4HANA ขาดไม่ได้"
  - "`MARC-DZEIT` ใช้ได้เมื่อไม่กรอกสามช่องบน เลือกอย่างใดอย่างหนึ่ง"
```

เวลาผลิตเลือกได้สองแบบคือขึ้นกับจำนวนหรือไม่ขึ้นกับจำนวน [@help-1115c453] วัสดุที่ล็อตผลิตเล็กใหญ่ต่างกันมากให้ใช้แบบแรกเหมือน SF-FRAME-001

```sapgui
caption: Costing 1 ของตู้ Costing Lot Size ที่เลือกมีผลกับต้นทุนต่อตัว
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
  - "`MBEW-EKALR` ให้คิดต้นทุนจาก BOM กับ routing"
  - "`MBEW-HKMAT` เก็บเลขวัสดุไปกับต้นทุน รายงานใบสั่งผลิตจึงแยกรายวัสดุได้"
  - "`MARC-AWSLS` ถ้าว่าง คำนวณผลต่างตอนปิดงวดไม่ได้"
  - "`MARC-LOSGR` ค่า setup ของรอบผลิตถูกหารด้วยเลขนี้ (บทที่ 11)"
```

**ทำได้ทันที** เปิดใบขาย, ให้ MRP สร้าง planned order, รับเข้าคลังด้วย movement type 561 สำหรับยอดยกมา

**ยังทำไม่ได้** ขายโดยมีราคาอัตโนมัติจนกว่าจะบันทึก condition ที่ `VK11` · ผลิตจนกว่าจะมี BOM กับ routing · คำนวณต้นทุนจนกว่าลูกทุกตัวจะมีราคา

**พลาดบ่อย** ขยาย Sales ไว้แค่ช่องทาง 10 แล้วทีมขายเปิดช่องทางใหม่ ใบขายตอบ `V1 382` "Material &1 is not defined for sales org.&2, distr.chan.&3, language &4" แก้ด้วย `MM01` extend ช่องทางใหม่ ไม่ใช่ `MM02` ถ้าจะส่งจากบางนาก็เช่นกัน ต้อง extend ไป plant 1100 ให้ครบทั้ง Sales: General/Plant, MRP, Plant data / stor. และ Accounting

**งานต่อ** ขายในบทที่ 20 ผลิตในบทที่ 19

## HAWA: TG-LOCK-001

ซื้อมาขายไป และในตัวอย่างนี้ใช้ประกอบตู้ด้วย จึงต้องมีทั้งสองฝั่ง [@help-9d7cbd53]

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
  - "ทำให้ระบบถาม Sales Org. กับ Distr. Channel ในจอถัดไป"
  - "ขาดแท็บนี้จะไม่มี LoadingGrp ระบบหา shipping point ไม่เจอ รับคำสั่งซื้อได้แต่ออกใบส่งของไม่ได้"
  - "Purchasing Group และ Order Unit"
  - "ต้นทุนขายมาจากราคาในแท็บนี้"
  - "เลือกเพราะตัวนี้เป็น component ของตู้ด้วย ถ้าซื้อมาขายไปอย่างเดียวข้ามได้"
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

**ทำได้ทันที** ซื้อ รับ ขาย ส่ง และใช้เป็น component

**ยังทำไม่ได้** ขายแบบ third-party (ผู้ขายส่งตรงถึงลูกค้า) ด้วย item category group `NORM` ต้องตั้งเป็น `BANS` หรือเปลี่ยน item category ในใบขาย (บทที่ 20)

**พลาดบ่อย** ใช้ `VB` กับของที่เป็น component แล้วคาดว่า MRP จะมองเห็นใบสั่งผลิต VB ดูแค่ยอดคงเหลือกับของที่กำลังเข้าเทียบกับ reorder point [@help-5997b653] ใบสั่งผลิตตู้ 500 ตัวเดือนหน้าจึงไม่ทำให้ระบบสั่งกุญแจล่วงหน้า จะสั่งก็ต่อเมื่อสต็อกหลุด 200 ถ้าการใช้ในโรงงานเริ่มเยอะกว่าการขายปลีก ให้เปลี่ยนเป็น `PD`

**งานต่อ** ราคาซื้อ `ME11` ราคาขาย `VK11`

## VERP: PK-CARTON-001

กล่องกระดาษใช้ได้สองทาง ทางแรกเป็น component ใน BOM ของตู้ ทางที่สองเป็นวัสดุหีบห่อใน handling unit ตอนส่งของ ใช้วัสดุตัวเดียวกันได้ทั้งสองทาง แต่กล่องของสินค้าหนึ่งตัวต้องเลือกทางเดียว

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

แท็บ Sales: General/Plant ของ VERP มีกล่อง Packaging material data เพิ่มมา packaging material type คุมการออกเลข handling unit และคุมว่าจะสร้างบรรทัดในใบส่งของให้กล่องหรือไม่ น้ำหนักรวมใน Basic data 1 จะกลายเป็นน้ำหนักเปล่า (tare) ของ handling unit [@help-2f8dbf53] เก็บที่ `MARA-VHART` และ `MARA-ERGEW`

**ทำได้ทันที** ซื้อ รับ และตัดเป็น component ตอนผลิต

**พลาดบ่อย** ใส่กล่องใน BOM ของตู้แล้ว และตั้ง packaging material type ให้สร้างบรรทัดในใบส่งของด้วย กล่องใบเดียวถูกตัดสต็อกสองครั้ง ครั้งแรกตอนผลิต ครั้งที่สองตอนส่ง สต็อกกล่องในระบบจะลดเร็วกว่าของจริงเท่าตัว ถ้าใช้ BOM ให้เลือก type ที่ไม่สร้างบรรทัดใบส่งของ

**งานต่อ** BOM ในหัวข้อสุดท้าย และ packing ในบทที่ 20

## ERSA: SP-BEARING-001

อะไหล่ใช้ไม่บ่อยแต่ขาดไม่ได้ จึงวางแผนด้วย reorder point แล้วเติมให้เต็มเพดาน เอกสาร SAP ระบุว่า reorder point ใช้คู่กับ lot size แบบ fixed หรือแบบ replenish up to maximum stock level ได้ [@help-5997b653]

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
caption: MRP 1 ของลูกปืน VB คู่กับ HB คือ "ต่ำกว่า 4 เมื่อไร เติมกลับไปให้ถึง 10"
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
  - "`MARC-DISMM`"
  - "`MARC-MINBE` ลืมกรอกจะเจอ `M3 439` \"Specify the reorder point for reorder point planning\""
  - "`MARC-DISPO` บังคับเมื่อ MRP Type ไม่ใช่ ND"
  - "`MARC-DISLS`"
  - "`MARC-MABST` จำนวนที่ชั้นวางรับได้"
```

ลองเดินตัวเลข มี 5 ชิ้น ช่างเบิก 2 ชิ้นเข้างานซ่อม เหลือ 3 ต่ำกว่า 4 การเบิกครั้งนั้นจดวัสดุเข้าคิววางแผน [@help-5997b653] MRP รอบถัดไปสั่ง 10 − 3 = 7 ชิ้น ตามสูตรของ `HB` [@help-c897b653] ถ้าใช้ `EX` แทน จะได้ PR แค่ 1 ชิ้น

**ทำได้ทันที** ซื้อ รับเข้า SP01 เบิกเข้า cost center (201) หรือ order งานซ่อม (261)

**ยังทำไม่ได้** ช่างหาอะไหล่จากเครื่องจักรไม่เจอจนกว่าจะผูกใน BOM ของเครื่อง (บทที่ 21) และระบบจะไม่สั่งเองจนกว่าจะมีคนตั้งรอบ MRP ให้ plant นี้

**พลาดบ่อย** สร้างอะไหล่ตัวเดียวกันสามรหัสเพราะยี่ห้อต่างกัน ให้ใช้รหัสเดียวแล้วเก็บเลขผู้ผลิตเป็น MPN (บทที่ 7) อีกเรื่องคืออะไหล่ซ่อมคืน (ส่งไปซ่อมแล้วกลับมาใช้) ต้องคิดเรื่อง split valuation ตั้งแต่แรก เพราะเพิ่มทีหลังตอนมีสต็อกแล้วยาก (บทที่ 11)

## HIBE: วัสดุสิ้นเปลืองที่คุมสต็อก

น้ำมันหล่อลื่น OS-OIL-001 ซื้อมาเก็บแล้วเบิกใช้เข้า cost center ค่าใช้จ่ายเกิดวันที่เบิก ไม่ใช่วันที่ซื้อ ใช้ HIBE เมื่อมูลค่าคงคลังมากพอที่บัญชีอยากเห็นในงบ

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Machine oil ISO 68 / `L` / กลุ่มวัสดุโรงงาน |
| Purchasing | Order Unit / Purchasing Group | `DR` (1 DR = 200 L) / `101` |
| MRP 1, 2 | MRP Type / Controller / Reorder Point / Lot size / Fixed lot size / Procurement type | `VB` / `001` / 100 / `FX` / 200 / `F` |
| Accounting 1 | Valuation Class / Price control / Moving price | `3030` / `V` / 95.00 |

**ทำได้ทันที** ซื้อ รับ เบิกด้วย movement type 201 ใส่ cost center

**ยังทำไม่ได้** ขาย เพราะ type นี้ไม่มีข้อมูลขายในระบบมาตรฐาน [@help-9d7cbd53]

**พลาดบ่อย** คลังไม่เบิกในระบบ แค่หยิบไปใช้ สิ้นปีนับแล้วขาดเป็นร้อยลิตร ค่าใช้จ่ายทั้งปีไปกองเดือนเดียว ถ้าไม่มีคนเบิกจริงในระบบ ให้ใช้ NLAG แล้วลงค่าใช้จ่ายตอนซื้อไปเลย

HIBE เป็น component ใน BOM ได้ ส่วนการเป็นหัวของ production BOM บริษัทตั้งห้ามได้ใน customizing SAP ใช้ HIBE เป็นตัวอย่างของกรณีนี้ [@help-4505c453]

## UNBW: NV-GLOVE-001

ถุงมือเซฟตี้ ฝ่ายความปลอดภัยอยากรู้ว่าเหลือกี่คู่ แต่บัญชีไม่อยากให้เป็นสินค้าคงเหลือ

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
  - "เปิด PO ได้ แต่ทุกบรรทัดต้องมี account assignment"
  - "ใส่ MRP Type `ND` เมื่อสั่งเองตามรอบ"
  - "ใส่ Storage Location SP01 ไว้เก็บยอด"
```

บางบริษัทเปิด view Accounting ให้ UNBW ด้วย เพื่อให้ระบบเสนอเลขบัญชีค่าใช้จ่ายใน PO จาก Valuation Class สต็อกก็ยังไม่มีมูลค่าอยู่ดี เพราะ type นี้ปิด value update ไว้ที่ `T134M-WERTU`

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Safety gloves / `PAA` / NV01 |
| Purchasing | Purchasing Group | `101` |
| MRP 1 | MRP Type | `ND` |
| Plant data / stor. 1 | Storage Bin | `SP-B-01` |

เดินรายการหนึ่งรอบ ซื้อ 100 คู่ คู่ละ 35 บาท

| ขั้น | ใส่อะไร | จำนวนในคลัง | บัญชี |
|---|---|---|---|
| PO | Account assignment `K`, cost center 1010 | 0 | ไม่มี |
| MIGO 101 | SLoc SP01 | 100 | Dr ค่าใช้จ่าย 3,500 / Cr GR/IR 3,500 |
| MIGO 201 เบิก 20 คู่ | cost center | 80 | ไม่มี |

ค่าใช้จ่ายลงที่ cost center ตั้งแต่วันรับ แต่ของเข้า unrestricted stock ก่อนเสมอ ตัดเป็นการใช้ตอนรับไม่ได้ [@help-cd63bd53] จึงต้องทำใบเบิกอีกรอบเพื่อให้ยอดลด

**พลาดบ่อย** คนคลังเห็นว่าค่าใช้จ่ายลงแล้วจึงไม่เบิกในระบบ ยอดถุงมือโตขึ้นทุกเดือนจนไม่มีใครเชื่อ ถ้าไม่มีวินัยเรื่องเบิก NLAG ตรงกว่า

**ข้อควรระวัง** วันหนึ่งบัญชีอยากตีมูลค่าถุงมือ เปลี่ยน type จาก UNBW เป็น HIBE ตอนที่มียอดไม่ได้ ต้องเบิกให้เป็นศูนย์ทุก plant ก่อน (บทที่ 13)

## NLAG: NS-PEN-001

ปากกาซื้อมาแล้วแจกเลย ไม่มีใครนับ ใช้รหัสวัสดุเพื่อให้สั่งซื้อซ้ำง่ายและรวมยอดซื้อได้ ไม่ได้ใช้เพื่อคุมสต็อก

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Office pen / `PC` / NS01 |
| Purchasing | Purchasing Group | `101` |

แค่สอง view ก็ใช้งานได้ครบ ตอนเปิด PO ต้องใส่ account assignment ทุกครั้ง เพราะเป็นการซื้อเพื่อใช้ทันที [@help-377eb653]

```sapgui
caption: ME21N ซื้อปากกาแล้วลืมใส่ช่อง A ระบบไม่ให้ผ่าน (ผู้ขายและราคาเป็นตัวอย่าง)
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
  - "ช่อง A คือ account assignment category ใส่ `K` สำหรับ cost center"
  - "ช่องเดียวกันในแท็บ Account Assignment"
  - "ระบบเสนอ G/L ให้ถ้าทีม config ตั้งไว้ ไม่อย่างนั้นต้องใส่เอง"
  - "`ME 062`"
```

ข้อความนี้มาจาก message class ME [@ds-me] เจอกับ UNBW ได้เหมือนกัน

**ทำได้ทันที** ซื้อ รับ และตรวจบิล รายงานซื้อเห็นยอดรวมต่อรหัส

**ยังทำไม่ได้** ดูยอดใน `MMBE` เบิก โอน หรือนับสต็อก ไม่มียอดให้เบิกเพราะระบบไม่ได้นับจำนวน ถ้าเห็นข้อความ `M7 206` "Material & not managed in stock on quantity basis" ให้เช็ก Material Type ก่อนอย่างอื่น

**พลาดบ่อย** ผู้ใช้ขอรหัส NLAG ให้ของทุกชิ้นที่ซื้อครั้งเดียว ของที่ไม่ซื้อซ้ำไม่ต้องมีรหัส เปิด PO แบบพิมพ์ Short Text กับ Material Group ได้เลย

## DIEN และ SERV: บริการ

บริการในระบบ SAP มีสามทาง และคนมักปนกัน

| ทาง | master data | ยืนยันงานด้วย | เหมาะกับ |
|---|---|---|---|
| DIEN | material master type DIEN | `MIGO` 101 เหมือนรับของ | บริการราคาเหมาที่นับเป็นครั้ง ขายค่าติดตั้ง |
| External service | service master `AC03` และ PO item category D | `ML81N` service entry sheet | งานที่มีรายการย่อยและอนุมัติปริมาณงานจริง |
| SERV (S/4HANA) | material master type SERV | แอป Fiori สำหรับ service entry sheet แบบ lean | บริการใหม่ทั้งหมดบน S/4HANA |

ตัวอย่าง SV-INSTALL-001 ค่าติดตั้งตู้ ซื้อจากผู้รับเหมาและขายให้ลูกค้า

| View | ช่อง | ค่า |
|---|---|---|
| Basic data 1 | Description / Base Unit / Material Group | Cabinet installation / `AU` / กลุ่มบริการ |
| Purchasing | Purchasing Group | `101` |
| Sales: sales org. 1, 2 | Tax classification / Item category group / Acct assignment grp | 1 / `DIEN` / `02` |

ทั้ง NLAG และ DIEN ได้ item category group `DIEN` เป็นค่าเสนอเหมือนกัน ผลคือมีการคิดราคา แต่ไม่ตรวจ availability [@help-198bc953]

::: s4 SERV ใน S/4HANA
SAP แนะนำ SERV แทน DIEN บน S/4HANA โดยเฉพาะเมื่อใช้ lean service procurement ข้อต่างที่กระทบผู้ใช้คือ DIEN ทำ goods receipt ได้ ส่วน SERV ล็อกบางช่องไว้ตั้งแต่ตอนสร้าง เช่น Industry standard Description และไม่มีข้อมูลสต็อกเลย [@help-9d7cbd53] การสร้าง service entry sheet แบบ lean ทำในแอป Manage Service Entry Sheets - Lean Services และบรรทัดที่ลงใน service entry sheet ต้องเป็น product type group 2 (Service) อย่างน้อยหนึ่งบรรทัด [@help-e175f4d4] ถ้าบริษัทยังใช้ SAP GUI เป็นหลัก ให้คุยเรื่องนี้ก่อนตัดสินใจ เพราะ `ML81N` ไม่ใช่ช่องทางของ SERV

ในใบสั่งซ่อมบำรุง SERV ใช้ item category N สำหรับงานที่รู้มูลค่าแน่นอน และ E สำหรับงานที่ตั้งวงเงินไว้ [@help-bf1d6d21]
:::

**พลาดบ่อย** ใช้ NLAG แทนบริการเพราะ "ก็ไม่มีสต็อกเหมือนกัน" ใช้งานได้ แต่รายงานซื้อจะแยกของกับบริการไม่ออก และภาษีหัก ณ ที่จ่ายต้องไล่ดูทีละบิล

## สร้างครอบครัว FG-CABINET-001 ทั้งชุด

หลักมีข้อเดียว สร้างจากล่างขึ้นบน ตัวลูกต้องพร้อมก่อนตัวแม่ เพราะ BOM ตรวจว่าลูกมีใน plant แล้ว และการคิดต้นทุนเริ่มจากชั้นล่างสุดก่อน [@help-a894d753]

```flow
caption: ลำดับที่ไม่ต้องย้อนกลับมาแก้ ตัวเลขคือขั้นในตารางถัดไป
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

| ขั้น | ทำอะไร | T-code | ค่าสำคัญ | ตรวจว่าผ่าน |
|---|---|---|---|---|
| 1 | สร้างเหล็ก | `MM01` | ตามหัวข้อ ROH | `MM03` เห็น Accounting 1 ราคา 45.00 |
| 2 | สร้างกุญแจ | `MM01` | ตามหัวข้อ HAWA | มีทั้ง Sales และ Purchasing |
| 3 | สร้างกล่อง | `MM01` | ตามหัวข้อ VERP | ราคา 30.00 |
| 4 | สร้างโครง | `MM01` | ตามหัวข้อ HALB ราคาชั่วคราว 700 | Procurement type `E` |
| 5 | สร้างตู้ | `MM01` | ตามหัวข้อ FERT ราคาชั่วคราว 1,000 | Strategy group `40` |
| 6 | เตรียม cost center, activity type และอัตรา | `KS01`, `KL01`, `KP26` | แรงงาน 100 บาทต่อชั่วโมง setup 500 บาทต่อชั่วโมง | ฝ่ายบัญชีต้นทุนเป็นคนทำ |
| 7 | สร้าง work center | `CR01` | ผูก cost center กับ activity type ในแท็บ Costing | สถานีเชื่อม WELD01 สถานีประกอบ ASSY01 |
| 8 | BOM ของโครง | `CS01` | Usage 1, base qty 1 PC, RM-STEEL-001 12 KG | `CS03` |
| 9 | Routing ของโครง | `CA01` | WELD01 ตัดและเชื่อม รวม 1.6 ชั่วโมงแรงงานต่อตัว | `CA03` |
| 10 | BOM ของตู้ | `CS01` | SF-FRAME-001, TG-LOCK-001, PK-CARTON-001 อย่างละ 1 PC | `CS12` เห็นสองชั้น |
| 11 | Routing ของตู้ | `CA01` | ASSY01 setup 1 ชั่วโมงต่อล็อต ประกอบ 1 ชั่วโมงแรงงานต่อตัว | `CA03` |
| 12 | Production version (S/4HANA บังคับ) | `C223` | version 0001 จับคู่ BOM กับ routing ทั้งโครงและตู้ | กดตรวจ (Consistency check) แล้วไฟเขียว |
| 13 | คิดต้นทุนตู้ | `CK11N` | Costing lot size 10 | 700.00 และ 1,000.00 |
| 14 | Mark แล้ว release | `CK24` | งวด 12/2026 ทำทั้งโครงและตู้ | Accounting 1 เปลี่ยนเป็นราคาคำนวณ |
| 15 | ราคาซื้อและราคาขาย | `ME11`, `VK11` | เหล็ก กุญแจ กล่อง และราคาขาย 1,450 | เปิด PO กับใบขายแล้วราคาขึ้นเอง |
| 16 | ทดสอบทั้งสาย | `VA01`, `MD02`, `MD04` | ใบขาย 10 ตู้ | ดูตารางท้ายบท |

::: s4 จุดที่ต่างใน S/4HANA
MRP ระเบิด BOM โดยเลือกจาก production version จึงต้องมีขั้น 12 เสมอ [@help-d2abce53] ถ้าขาด ตู้ยังได้ planned order แต่ติด exception 52 "No BOM selected" [@help-3138697806] และไม่มีความต้องการไหลลงไปถึงโครงกับเหล็ก วิธีแก้อยู่ในบทที่ 19 รอบประจำทั้ง plant ใช้ `MD01N`
:::

### ตรวจโครงสร้างด้วย CS12 ก่อนคิดต้นทุน

จบขั้น 10 ให้เปิด `CS12` ใส่จำนวน 10 ตู้ แล้วไล่ดูว่าแตกครบสองชั้น จอนี้จับความผิดได้เร็วกว่าการรอดูว่าต้นทุนเพี้ยน

```sapgui
caption: CS12 ของตู้ 10 ใบ เหล็กต้องออกมา 120 KG ไม่ใช่ 12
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
  - "ใส่จำนวนที่คูณง่าย จะเห็นความผิดทันที"
  - "ชั้นสองหายไป แปลว่า BOM ของโครงยังไม่มี ไม่ active หรือคนละ usage"
  - "เห็น 120 TO แปลว่าเลือกหน่วยผิดตอนสร้าง BOM เห็น 12 KG แปลว่า base quantity ในหัว BOM ของโครงเป็น 10 แทนที่จะเป็น 1"
```

### ทำไมลำดับนี้ถึงสำคัญ

- **BOM ก่อนวัสดุไม่ได้** `CS01` ไม่รับลูกที่ยังไม่มี view ที่ plant 1000 ตอบ `29 102` "Material & not maintained in plant &"
- **Costing ก่อน routing ได้ แต่ผิด** ระบบคิดได้แค่ค่าวัสดุ โครงเหลือ 540 พร้อม `CK 229` "No routing could be determined for material &" ใน log ถ้าบริษัทตั้งข้อความนี้เป็นแค่คำเตือนและไม่มีใครอ่าน ราคา 540 จะถูก release ไปใช้จริง
- **ไม่มีอัตรา activity** เจอ `CK 017` "No activity price exists for cost ctr & CO area & act. type &" ให้บัญชีต้นทุนลง `KP26` ของงวดนั้นก่อน
- **ไม่มี BOM** เจอ `CK 111` "No BOM found for material & plant & lot size &" สาเหตุที่พบบ่อยคือ BOM มีแล้วแต่ lot size range ไม่ครอบจำนวนที่คิด

### อ่านผลของ CK11N

ข้อมูลที่การคิดต้นทุนแบบ quantity structure ต้องใช้คือ material master, BOM, routing, work center และอัตรา activity type [@help-9594d753] ระบบระเบิด BOM ลงไปจนสุดแล้วคิดย้อนขึ้นมา ราคาของของซื้อหยิบจากลำดับใน valuation variant เช่น planned price หรือ moving average price [@help-caf14b53]

จอผลลัพธ์แยกบรรทัดของตู้อยู่ในบทที่ 18 ที่ costing lot size 10 ยอดรวมต้องได้ 10,000 สถานะ KA ถ้าเป็น KF แปลว่ามี error ให้อ่าน log แล้วคิดใหม่ ต้นทุนต่อตัวแยกได้แบบนี้

| | เหล็ก | งานเชื่อม | โครง | กุญแจ | กล่อง | ประกอบ | ตู้ |
|---|---|---|---|---|---|---|---|
| คิดอย่างไร | 12 KG × 45 | 1.6 ชม. × 100 | รวม | 1 × 120 | 1 × 30 | (500 ÷ 10) + (1 ชม. × 100) | รวม |
| บาทต่อตัว | 540 | 160 | **700** | 120 | 30 | 150 | **1,000** |

Mark ทำให้ราคานี้เป็นราคาอนาคต [@help-8e96d753] แล้ว release ทำให้เป็น standard price ปัจจุบันและตีมูลค่าสต็อกที่มีอยู่ใหม่ ทำได้งวดละครั้งและย้อนกลับไม่ได้ [@help-9d96d753] วัสดุที่ยังไม่มีสต็อกจึงเป็นเวลาที่ดีที่สุดในการ release

### ทดสอบด้วยใบขาย 10 ตู้

สมมติทุกตัวไม่มีสต็อก ยกเว้นกุญแจมี 320 ชิ้น รัน `MD02` ที่ตู้แบบ multi-level แล้วเปิด `MD04` ทีละตัว ระบบวางแผนจาก low-level code ต่ำไปสูง ตู้เป็น 0 โครง กุญแจ กล่องเป็น 1 เหล็กเป็น 2 ความต้องการของชั้นบนจึงครบก่อนวางแผนชั้นล่าง [@help-a797b653]

| วัสดุ | ความต้องการ | สิ่งที่ควรเห็นใน `MD04` | ถ้าไม่เห็น ให้ตรวจ |
|---|---|---|---|
| FG-CABINET-001 | 10 PC | planned order 10 | MRP Type, Availability check |
| SF-FRAME-001 | 10 PC | planned order 10 | BOM ของตู้ และ production version |
| PK-CARTON-001 | 10 PC | PR หรือ planned order 10 | BOM ของตู้ |
| RM-STEEL-001 | 120 KG | PR หรือ planned order 500 KG เพราะ rounding value | BOM ของโครง และ Rounding value |
| TG-LOCK-001 | 10 PC | ไม่มีข้อเสนอซื้อ เพราะใช้ VB และมี 320 ยังสูงกว่า 200 | ถูกแล้ว ไม่ใช่ข้อผิดพลาด |

::: check ก่อนบอกว่าครอบครัวนี้พร้อมใช้
- วัสดุทั้งห้าตัวมี view ครบตามตารางแรก ที่ plant 1000
- `CS12` ของตู้แสดงสองชั้น จำนวนเหล็ก 12 KG ต่อโครง
- `CK11N` ได้สถานะ KA และไม่มี warning ที่ยังไม่ได้อ่าน
- ราคาใน Accounting 1 ของโครงและตู้มาจาก release ไม่ใช่ราคาชั่วคราวที่พิมพ์เอง
- ใบขายทดสอบขึ้นราคา 1,450 และ `MD04` ให้ผลตรงตารางข้างบน
- ถ้าจะส่งจากบางนา extend ตู้ไป plant 1100 ครบทั้ง Sales: General/Plant, MRP, Storage และ Accounting
:::
