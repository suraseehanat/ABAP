# โมดูลอื่นที่อ่าน Material Master

QA, ซ่อมบำรุง, คลังที่ใช้ EWM, ทีมโครงการ และฝ่ายขายที่ขายของสั่งทำ ไม่ค่อยเปิด `MM01` เอง แต่ทุกทีมใช้ค่าที่คุณกรอกไว้ ช่องเดียวที่ว่างอยู่ทำให้ inspection lot ไม่เกิด serial number ไม่ถูกถาม หรือของในโครงการถูกซื้อซ้ำ โดยไม่มี error ขึ้นตอนสร้างวัสดุ

บทนี้แยกเจ็ดเรื่อง แต่ละเรื่องบอกว่าต้องการช่องไหน งานเดินอย่างไร ข้อมูลไปอยู่ตารางไหน และจุดที่พลาดกันจริง เลข lot, batch, serial, เครื่องจักร, ใบสั่งซ่อม, WBS, warehouse, profile และเลขบัญชีเป็นค่าสมมติทั้งหมด บางเรื่องต้องสมมติให้บริษัทตัวอย่างเปิดใช้ฟังก์ชันที่บทอื่นไม่ได้เปิด จะบอกไว้ตรงนั้น

## ช่องไหนเปิดประตูให้โมดูลไหน

| เรื่อง | View | ช่องที่เปิดประตู | ถ้าไม่กรอก | เจ้าของ |
|---|---|---|---|---|
| QM ตรวจรับ | Quality management | Insp. setup (`QMAT-AKTIV`) | ของเข้า unrestricted ทันที ไม่มี inspection lot | QA |
| Batch | Plant data / stor. 1 | Batch management (`MARC-XCHPF`, `MARA-XCHPF`) | สต็อกรวมกอง ย้อนหาล็อตไม่ได้ | QA, ผลิต |
| Serial number | Plant data / stor. 2 | Serial no. profile (`MARC-SERNP`) | รู้ว่ามี 25 ตู้ แต่ไม่รู้ว่าตู้ไหน | บริการหลังการขาย |
| ซ่อมบำรุง | MRP 1, Storage, Accounting 1 | `MARC-DISMM`, `MARC-MINBE`, `MARD-LGPBE`, `MBEW-VERPR` | อะไหล่ขาด หรือใบสั่งซ่อมไม่มีต้นทุน | วิศวกรรม |
| EWM | WM Execution, WM Packaging (S/4HANA) และข้อมูลราย warehouse ในฝั่ง EWM | `MARA-WHMATGR`, `MARA-HUTYP` และ Putaway Control Indicator | ของลงจากรถแล้วระบบหา bin ให้ไม่ได้ | คลัง |
| โครงการ | MRP 4, Accounting 1 | Individual/coll. (`MARC-SBDKZ`), Proj. stk val. class (`MBEW-QKLAS`) | ว่างไว้ใช้ได้ แต่ถ้า SBDKZ เป็น 2 จะแยกสต็อกให้โครงการไม่ได้ | โครงการ, บัญชี |
| ของสั่งทำ | Basic data 1, Classification | Material is configurable (`MARA-KZKFG`) | ใบขายไม่ถามสเปก | ขาย, ออกแบบ |

## QM ของเข้าแล้วใครปล่อย

บทที่ 10 เปิด inspection type 01 ให้ TG-LOCK-001 ไว้แล้ว ตรงนี้ดูว่าเกิดอะไรต่อ ระบบเปิด inspection lot ให้เองเมื่อครบเงื่อนไข movement type เปิด QM ไว้ใน customizing วัสดุมี inspection type ที่ active สำหรับ origin 01 และ vendor ได้รับการปล่อยแล้ว [@help-2514c453] สองข้อแรกขาดไปข้อเดียว ของก็เข้าคลังแบบไม่มีการตรวจและไม่มีใครได้รับแจ้ง ส่วน vendor ที่ถูกบล็อก ต้องปล่อยเฉพาะครั้งใน quality info record ก่อนจึงรับได้

```flow
caption: กุญแจ 50 ชุดเข้ามาแล้วออกได้ทางเดียวคือ usage decision เลขบนเส้นคือ movement type ที่ระบบลงให้
gapX: 70
nodes:
  - {id: gr, at: [0, 0], t: "MIGO รับของ", s: "50 PC", k: sap}
  - {id: qi, at: [1, 0], t: "Quality inspection", s: "50 PC มูลค่า 6,000", k: warn}
  - {id: lot, at: [2, 0], t: "Inspection lot", s: "QALS origin 01", k: doc}
  - {id: res, at: [3, 0], t: "ผลตรวจ 5 PC", s: "QE51N", k: proc}
  - {id: ud, at: [3, 2], t: "Usage decision", s: "QA11", k: dec}
  - {id: un, at: [2, 1], t: "Unrestricted", s: "48 PC", k: start}
  - {id: bl, at: [2, 2], t: "Blocked", s: "2 PC", k: warn}
  - {id: sc, at: [2, 3], t: "Scrap หรือ Sample", s: "ตัดเป็นค่าใช้จ่าย", k: fi}
  - {id: use, at: [1, 1], t: "เบิกและขายได้", s: "ผลิต, SD", k: pp}
  - {id: ret, at: [1, 2], t: "คืน vendor", s: "MIGO 122", k: ext}
edges:
  - [gr, qi, "101"]
  - [qi, lot, ""]
  - [lot, res, ""]
  - [res, ud, "", {o: b, i: t}]
  - [ud, un, "321", {o: l, i: r}]
  - [ud, bl, "350", {o: l, i: r}]
  - [ud, sc, "553, 331", {o: l, i: r}]
  - [un, use, "", {o: l, i: r}]
  - [bl, ret, "", {o: l, i: r}]
```

1. คลังรับของด้วย `MIGO` 101 ตาม PO ระบบสร้าง lot ใน `QALS` และเอาของ 50 PC ไปไว้ใน quality inspection บัญชีสต็อก 1130400 เพิ่ม 6,000 บาทตั้งแต่ตอนนี้ ไม่ได้รอผลตรวจ
2. QA เปิด `QA32` เลือก plant 1000 กับ lot ที่ยังไม่มี usage decision ใช้เป็นรายการงานประจำวัน
3. ระบบผูก inspection plan ให้ แล้วคิดขนาดตัวอย่างตาม sampling procedure ใน plan ตัวอย่างนี้ตั้งไว้ 10% จึงได้ 5 PC ถ้าหา plan ไม่เจอหรือเจอหลายใบ ต้องผูกเอง [@help-2514c453]
4. คนตรวจคีย์ผลที่ `QE51N` หรือ `QE01`
5. หัวหน้า QA ตัดสินที่ `QA11` แล้วแบ่งของในแท็บ Inspection Lot Stock ระบบออก material document ให้ แยก item ตาม stock type [@help-06edba53] ได้แก่ 321 เข้า unrestricted, 350 เข้า blocked [@help-96d7c353] 553 ตัดทิ้ง และ 331 ใช้เป็นตัวอย่าง [@help-8b7b5fe7]
6. ของที่ติด blocked ให้จัดซื้อเปิดเรื่องกับ vendor แล้วคืนด้วย 122

```sapgui
caption: QA11 ปล่อย 48 ชุด กัน 2 ชุดไว้ใน blocked ช่อง To be posted ต้องเหลือศูนย์
tcode: QA11
title: "Record Usage Decision: Inspection Lot Stock"
menu: [Inspection Lot, Edit, Goto, Extras, System, Help]
apptb: [Results, Defects, Documents]
tabs: [Defects, Characteristics, Inspection Lot Stock]
active: 2
body:
  - rows:
      - [{l: Inspection Lot, v: "10000000123", w: 13, ro: true}, {l: Lot Quantity, v: "50", w: 10, ro: true, d: PC}]
      - [{l: Material, v: TG-LOCK-001, w: 18, ro: true}, {v: Cabinet lock set, w: 34, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true}, {l: Sample Size, v: "5", w: 10, ro: true, d: PC}]
  - group: Inspection lot stock
    table:
      sel: false
      cols: [{h: Proposal for posting, w: 28}, {h: Quantity, w: 12, r: true}, {h: UoM, w: 5}, {h: SLoc, w: 6}, {h: Posted, w: 12, r: true}]
      rows:
        - [{v: To unrestricted-use stock, n: 1}, "48", PC, RM01, "0"]
        - [To scrap, "", PC, RM01, "0"]
        - [To sample usage, "", PC, RM01, "0"]
        - [{v: To blocked stock, n: 2}, "2", PC, RM01, "0"]
        - [Return delivery, "", PC, RM01, "0"]
        - [{v: To be posted, n: 3}, "0", PC, "", ""]
  - group: Usage decision
    rows:
      - [{l: UD Code, v: AR, w: 5, f4: true, d: Accepted with restriction, n: 4}, {l: Quality Score, v: "90", w: 5}]
notes:
  - "กลายเป็น movement type 321 เก็บสะสมที่ `QALS-LMENGE01`"
  - "กลายเป็น 350 เก็บสะสมที่ `QALS-LMENGE04`"
  - "ยังไม่ได้ลงอีกเท่าไร `QALS-LMENGEZUB` ถ้าไม่เป็นศูนย์ ของส่วนนั้นยังค้างใน quality inspection"
  - "รหัสและคะแนนแต่ละบริษัทตั้งเอง ผูกให้รหัสเสนอการย้ายสต็อกหรือย้ายอัตโนมัติได้"
```

กด Save แล้วขึ้น `QV 116` "Usage decision for lot & & is saved" ข้อความนี้บอกว่าคำตัดสินถูกบันทึก ไม่ได้บอกว่าสต็อกย้ายครบแล้ว

รหัส usage decision ใน catalog type 3 ตั้งให้เสนอการย้ายของ และย้ายของให้เองอยู่เบื้องหลังได้ [@help-06edba53] ส่วนสถานะ batch ก็เปลี่ยนจากคำตัดสินได้เช่นกัน [@help-04feb753] ถ้า QA ตรวจของชนิดเดิมวันละหลายสิบ lot การตั้งรหัสนี้ให้ครบช่วยได้มากกว่าการอบรมซ้ำ

เมื่อ lot คุมสต็อกแล้ว QM เป็นเจ้าของของก้อนนั้นคนเดียว เอกสาร SAP ห้ามผสมสองทาง จะรับเข้าด้วยฝั่ง inventory management แล้วปล่อยด้วย QM หรือกลับกันไม่ได้ [@help-c313c453] คนคลังที่เคยลง 321 เองใน `MIGO` จึงทำไม่ได้อีก ให้ชี้ไปที่ QA แทนการขอสิทธิ์เพิ่ม

| ตาราง | ดูอะไร |
|---|---|
| `QMAT` | inspection type ที่เปิดไว้ราย plant (`QMAT-ART`, `QMAT-AKTIV`) |
| `QALS` | หัว lot `QALS-HERKUNFT` origin, `QALS-LOSMENGE` จำนวน, `QALS-MBLNR` ใบรับที่สร้าง lot |
| `QAMR` | ผลตรวจราย characteristic |
| `QAVE` | คำตัดสิน `QAVE-VCODE`, คนตัดสิน `QAVE-VNAME`, วันที่ `QAVE-VDATUM` |
| `QINF` | vendor ที่ปล่อยให้ซื้อได้ `QINF-FREI_DAT` วันที่ปล่อยถึง |

::: warn ตัดสินแล้วแต่ของยังอยู่ใน quality inspection
Usage decision กับการย้ายสต็อกเป็นสองงาน QA กดรหัสผ่านแล้วบันทึกโดยไม่ใส่จำนวน ฝ่ายผลิตเห็นว่า lot ผ่านแล้วแต่เบิกไม่ได้ ระบบบอกไว้ใน `QV 117` "Stock posting for the inspection lot is not finished" [@ds-qv] แต่คนกดผ่าน

หาก้อนที่ค้างด้วย `SE16N` ตาราง `QALS` เงื่อนไข `QALS-STAT35` = X (ตัดสินแล้ว), `QALS-STAT34` ว่าง (ย้ายของไม่ครบ) และ `QALS-LMENGEZUB` มากกว่า 0 แล้วเปิด lot นั้นใน `QA12` แท็บ Inspection Lot Stock ลงจำนวนที่เหลือ ให้รันก่อนปิดเดือนทุกงวด
:::

## Batch ตามของกลับไปถึงล็อตของ vendor

บทอื่นใช้ RM-STEEL-001 แบบไม่คุม batch ตรงนี้สมมติว่าลูกค้าขอให้ตามเหล็กได้ถึงเลข heat ของโรงเหล็ก จึงเปิด batch ไว้ตั้งแต่วันสร้างวัสดุ เหตุผลที่ต้องเปิดตั้งแต่แรกอยู่ในบทที่ 10

### เลข batch ไม่ซ้ำในขอบเขตไหน

เรื่องนี้ตั้งครั้งเดียวทั้งระบบที่ `OMCT` ก่อนมีข้อมูลจริง เพราะเปลี่ยนภายหลังต้องรันโปรแกรมแปลงข้อมูล และเมื่อขึ้นไประดับ material หรือ client แล้ว ระบบมาตรฐานถอยกลับมาระดับ plant ไม่ได้ [@help-b6fdb753]

| Batch level | เลขเดียวกันหมายถึงของเดียวกันเมื่อ | โอน batch จาก 1000 ไป 1100 | Class type |
|---|---|---|---|
| Plant | plant กับวัสดุตรงกัน | 1100 ไม่รู้จัก ต้องกรอกคุณสมบัติใหม่ | 022 |
| Material | วัสดุตรงกัน ทุก plant | คุณสมบัติตามไปด้วย | 023 |
| Client | เลขตรงกัน เพราะห้ามใช้เลขซ้ำแม้คนละวัสดุ | คุณสมบัติตามไปด้วย | 023 |

ความหมายของแต่ละระดับมาจากเอกสารเรื่อง batch level [@help-b6fdb753] ส่วน class type มาจากเอกสารเรื่องการจำแนก batch [@help-7e40bd53] บริษัทที่มีหลาย plant และโอนของกันควรอยู่ระดับ material เป็นอย่างน้อย

### จากรับของถึงเบิก

1. `CL02` สร้าง class ชนิด 023 ใส่ characteristic เช่น ความหนาและวันหมดอายุ แล้วผูกกับวัสดุใน view Classification ถ้าจะให้ระบบเลือก batch ให้ ต้องมี class [@help-7e40bd53]
2. `MIGO` 101 รับเหล็ก 500 KG แท็บ Batch ปล่อยให้ระบบออกเลข แล้วใส่เลข heat ของ vendor ในช่อง vendor batch การรับครั้งแรกสร้างทั้งข้อมูลหลักของ batch และแถวสต็อกให้เอง [@help-3506b853]
3. ถ้ามี QM lot คำตัดสินเปลี่ยนสถานะ batch เป็น restricted ได้ [@help-d964bd53]
4. เบิก 261 พิมพ์ `*` ในช่อง Batch ระบบเสนอ batch ตามกลยุทธ์ที่ตั้งไว้ [@help-f760bd53]
5. เลขที่เบิกติดอยู่ใน `MSEG-CHARG` ของใบเบิก จึงรู้ว่าใบสั่งผลิตไหนกินล็อตไหน
6. `MB56` หรือ `BMBC` ไล่ย้อนสองทาง

```sapgui
caption: MSC2N ข้อมูลหลักของ batch เหล็ก เลขของเราคู่กับเลข heat ของ vendor
tcode: MSC2N
title: Change Batch
menu: [Batch, Edit, Goto, Extras, System, Help]
apptb: [Classification, Stock Overview, Batch Where-Used List]
tabs: [Basic Data 1, Basic Data 2, Classification, Material Data, Changes]
active: 0
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 34, ro: true}]
      - [{l: Batch, v: "0000000451", w: 12, ro: true, n: 1}, {l: Plant, v: "1000", w: 6, ro: true}]
  - group: Shelf life
    rows:
      - [{l: Date of Manufacture, v: 07.12.2026, w: 11}, {l: SLED/BBD, v: "", w: 11, n: 2}]
      - [{l: Available from, v: "", w: 11}, {l: Next Inspection, v: "", w: 11}]
  - group: Status
    rows:
      - [{rb: true, l: Unrestricted, n: 3}, {rb: false, l: Restricted}]
  - group: Trading data
    rows:
      - [{l: Vendor, v: "100001", w: 11, d: Siam Steel Supply}, {l: Vendor Batch, v: H26-1207, w: 16, hot: true, n: 4}]
      - [{l: Last Goods Receipt, v: 15.12.2026, w: 11, ro: true}, {l: Country of Origin, v: TH, w: 4, f4: true}]
notes:
  - "เลขที่ระบบออกให้ เก็บที่ `MCH1-CHARG` หรือ `MCHA-CHARG` ตาม batch level"
  - "วันหมดอายุ `MCH1-VFDAT` วันผลิต `MCH1-HSDAT` เหล็กไม่คุมอายุจึงว่าง"
  - "สถานะ `MCH1-ZUSTD` เปลี่ยนเป็น Restricted แล้วยอดย้ายไปช่อง restricted-use `MCHB-CEINM` ทุก storage location"
  - "เลข heat ของโรงเหล็ก `MCH1-LICHA` ไม่กรอกตอนรับก็ตามกลับไปถึงล็อตของโรงเหล็กไม่ได้"
```

สถานะ restricted หมายถึงห้ามใช้ทั้ง batch จะมีทั้ง unrestricted และ restricted ใน batch เดียวไม่ได้ ถ้าเสียแค่บางส่วนต้องโอนส่วนนั้นไป batch ใหม่ก่อน [@help-d964bd53] และเปิดการคุมสถานะแล้วใช้กับวัสดุที่คุม batch ทุกตัว ยกเว้นรายตัวไม่ได้ [@help-04feb753]

### ให้ระบบเลือก batch ที่หมดอายุก่อน

ของสามอย่างต้องครบ class ที่มี characteristic มาตรฐาน `LOBM_VFDAT` (วันหมดอายุ) และ `LOBM_ZUSTD` (สถานะ) [@help-ddfdb753] กฎเรียงลำดับที่ `CU70` และกลยุทธ์ค้นหาที่แยกตามงาน `MBC1` สำหรับคลัง `COB1` สำหรับใบสั่งผลิต `VCH1` สำหรับการขาย ฝ่ายผลิตบอกว่าตั้ง FEFO แล้วแต่ฝ่ายขายยังหยิบของใหม่ก่อน มักเพราะตั้งแค่ `COB1`

ข้อความที่ชี้จุดผิดได้ตรงคือ `LB 023` "No batch class could be determined for material &" แปลว่าวัสดุยังไม่ผูก class และ `LB 014` "No search strategy could be found" แปลว่าไม่มีกลยุทธ์ที่ตรงกับ movement type หรือวัสดุนี้ [@ds-lb]

### เรียกคืนสินค้า

เอกสาร SAP เรียกการไล่จากสินค้าสำเร็จรูปลงไปหาวัตถุดิบว่า top-down และจากวัตถุดิบขึ้นไปหาสินค้าว่า bottom-up [@help-ab71572c] วันที่ vendor แจ้งว่า heat H26-1207 มีปัญหา คุณต้องการ bottom-up

```flow
caption: ไล่จาก heat ของ vendor ถึงลูกค้า กล่องสีเหลืองคือจุดที่โซ่ขาดถ้าวัสดุนั้นไม่คุม batch
gapX: 62
nodes:
  - {id: ven, at: [0, 0], t: "Heat H26-1207", s: "Siam Steel Supply", k: ext}
  - {id: b1, at: [1, 0], t: "Batch 0000000451", s: "RM-STEEL-001", k: sap}
  - {id: o1, at: [2, 0], t: "Order 1000788", s: "ใช้ล็อตนี้ 200 KG", k: pp}
  - {id: b2, at: [3, 0], t: "Batch ของโครง", s: "SF-FRAME-001", k: dec}
  - {id: o2, at: [3, 1], t: "Order 1000789", s: "ใช้โครง 100 PC", k: pp}
  - {id: b3, at: [2, 1], t: "Batch ของตู้", s: "FG-CABINET-001", k: dec}
  - {id: del, at: [1, 1], t: "Delivery 80004567", s: "100 PC", k: sd}
  - {id: cus, at: [0, 1], t: "ลูกค้า 200001", s: "Bangkok Office Mart", k: ext}
edges:
  - [ven, b1, "101"]
  - [b1, o1, "261"]
  - [o1, b2, "101"]
  - [b2, o2, "261", {o: b, i: t}]
  - [o2, b3, "101", {o: l, i: r}]
  - [b3, del, "601", {o: l, i: r}]
  - [del, cus, "", {o: l, i: r}]
```

Order 1000788 ใช้เหล็กทั้งหมด 1,200 KG ถ้าหยิบของเก่าก่อน จะเป็นของเดิมในคลัง 1,000 KG กับล็อตนี้ 200 KG ใบเบิกจึงมีอย่างน้อยสองบรรทัด บรรทัดละ batch ถ้าหยิบล็อตหนึ่งแต่คีย์เลขอีกล็อตหนึ่ง การไล่ย้อนจะผิดทั้งใบสั่ง

::: warn เปิด batch แค่วัตถุดิบแล้วคิดว่าตามได้
ถ้า SF-FRAME-001 ไม่คุม batch โครงจาก order 1000788 เข้าไปปนกับโครงจาก order อื่นในยอดเดียว คำถามว่าตู้ใบไหนใช้เหล็กล็อตนี้ตอบไม่ได้อีก ต้องเรียกคืนตู้ทั้งหมดที่ผลิตหลังวันนั้น ก่อนตกลงกับลูกค้าว่าตามได้ ให้ไล่ BOM ทุกชั้นว่าเปิด batch ครบหรือยัง แล้วลองรัน `MB56` กับของจริงหนึ่งล็อต
:::

| ตาราง | Key | ใช้ดู |
|---|---|---|
| `MCH1` | วัสดุ, batch | ข้อมูลหลัก เมื่อ batch level เป็น material หรือ client |
| `MCHA` | วัสดุ, plant, batch | ข้อมูลหลัก เมื่อ batch level เป็น plant ส่วนระดับอื่นอาจมีแถวราย plant อยู่ด้วย แต่ให้อ่านข้อมูลหลักจาก `MCH1` |
| `MCHB` | วัสดุ, plant, storage location, batch | ยอด `MCHB-CLABS` unrestricted, `MCHB-CINSM` quality, `MCHB-CSPEM` blocked |

## Serial number คุมทีละตู้

Batch บอกว่าของกลุ่มเดียวกัน serial number บอกว่าเป็นชิ้นนี้ สมมติบริษัทเริ่มรับประกันตู้สองปีและต้องรู้ว่าตู้ใบไหนขายให้ใครเมื่อไร

### Profile ตัดสินว่าจะถามตอนไหน

`MARC-SERNP` เก็บแค่รหัส 4 ตัว กฎทั้งหมดอยู่ใน profile ที่ `OIS2` ทีมซ่อมบำรุงมักเป็นคนดูแล ในนั้นแบ่งตามขั้นตอนงาน (procedure) ว่าขั้นไหนต้องใส่เลข

| ตัวอย่าง profile Z001 | ค่า | ผล |
|---|---|---|
| Procedure MMSL รับและจ่ายของ | 03 | บังคับใส่ทุกครั้งที่ของขยับ |
| Procedure SDLS ทำ delivery | 02 | ใส่ได้ตั้งแต่ทำ delivery ยังไม่บังคับ |
| Procedure SDCC ตรวจความครบของ delivery | 03 | ใส่ไม่ครบแล้วตัดของส่งลูกค้าไม่ได้ |
| Stock check | 2 | เลขที่ตำแหน่งไม่ตรงกับสต็อก ระบบไม่ให้ลง |

SDLS เป็น 02 คู่กับ SDCC เป็น 03 คือตัวอย่างของ SAP ที่ให้คนคลังใส่เลขเมื่อหยิบของจริง แต่ขาดไม่ได้ตอนตัดของ [@help-ed0eb753] ถ้าต้องการให้ยอดกับ serial ตรงกันจริง SAP กำหนดว่า MMSL ต้องเป็น 03 และ stock check ต้องเป็น 2 [@help-e40eb753] ตั้งหลวมกว่านี้ จำนวนเลขในทะเบียนกับยอดสต็อกจะค่อย ๆ ไม่ตรงกัน profile กำหนดราย plant และโอนของข้าม plant ได้เฉพาะเมื่อสองฝั่งใช้ profile เดียวกัน [@help-960eb753] ใส่ Z001 ที่ 1000 แล้วต้องใส่ที่ 1100 ด้วย ไม่อย่างนั้นติด `M7 174` "Serial number profiles differ" [@ds-m7]

### ชีวิตของตู้หนึ่งใบ

```flow
caption: สถานะเปลี่ยนตามเอกสารที่ลง ไม่ได้เปลี่ยนด้วยมือ แถวล่างคือตารางที่จดเหตุการณ์นั้น
gapX: 66
nodes:
  - {id: a, at: [0, 0], t: "สร้างเลข", s: "AVLB ยังไม่มีสต็อก", k: proc}
  - {id: b, at: [1, 0], t: "เข้าคลัง FG01", s: "ESTO", k: sap}
  - {id: c, at: [2, 0], t: "ผูกกับ delivery", s: "ESTO และ EDEL", k: sd}
  - {id: d, at: [3, 0], t: "อยู่กับลูกค้า", s: "ECUS", k: ext}
  - {id: ta, at: [0, 1], t: EQUI, s: "ทะเบียน", k: table, fields: ["*EQUNR", "MATNR, SERNR"]}
  - {id: tb, at: [1, 1], t: SER03, s: "material document", k: table, fields: ["*OBKNR", "MBLNR, ZEILE", "BWART"]}
  - {id: tc, at: [2, 1], t: SER01, s: "delivery", k: table, fields: ["*OBKNR", "LIEF_NR, POSNR"]}
  - {id: td, at: [3, 1], t: EQBS, s: "ตำแหน่งล่าสุด", k: table, fields: ["*EQUNR", "B_WERK, B_LAGER", "KUNNR"]}
edges:
  - [a, b, "101"]
  - [b, c, "VL02N"]
  - [c, d, "601"]
  - [a, ta, "", {o: b, i: t, dash: true}]
  - [b, tb, "", {o: b, i: t, dash: true}]
  - [c, tc, "", {o: b, i: t, dash: true}]
  - [d, td, "", {o: b, i: t, dash: true}]
```

ลำดับสถานะ AVLB, ESTO, EDEL และ ECUS ตามเอกสาร SAP ERP เรื่อง serial number ที่เดินคู่กับ delivery [@help-056db653]

1. ใส่ Serial no. profile Z001 ให้ FG-CABINET-001 ทั้ง plant 1000 และ 1100 ตอนที่ยังไม่มีสต็อก
2. ผลิตงวดแรกเสร็จ รับเข้า 10 PC จาก order 1000789 ด้วย `MIGO` 101 ระบบเปิด popup ให้ใส่ 10 เลข หรือให้ระบบออกเอง [@help-1f4fb853]
3. พิมพ์สติกเกอร์จากเลขเดียวกันไปติดตู้ก่อนย้ายเข้าชั้น
4. ทำ delivery 80004567 ใน `VL02N` ใส่เลขของตู้ที่หยิบจริง แล้วตัดของด้วย 601
5. ตู้มีปัญหา ฝ่ายบริการเปิด `IQ03` ด้วยวัสดุกับเลขบนสติกเกอร์ เห็นลูกค้า วันส่ง และเอกสารทั้งหมด

```sapgui
caption: IQ09 ตู้ห้าใบอยู่คนละที่ ดูจาก System Status กับคอลัมน์ Customer
tcode: IQ09
title: "Display Material Serial Number: Serial Number List"
menu: [Serial number, Edit, Goto, Settings, Environment, System, Help]
apptb: [Choose, Sort Asc., Sort Desc., Set Filter, Spreadsheet]
body:
  - table:
      cols: [{h: Material, w: 16}, {h: Serial Number, w: 14}, {h: Equipment, w: 11}, {h: Plnt, w: 6}, {h: SLoc, w: 6}, {h: System Status, w: 14}, {h: Customer, w: 10}]
      rows:
        - {c: [FG-CABINET-001, "26120009", "10000109", "", "", {v: ECUS, n: 1}, "200001"], sel: true}
        - [FG-CABINET-001, "26120010", "10000110", "", "", ECUS, "200001"]
        - [FG-CABINET-001, "26120011", "10000111", "1000", FG01, {v: ESTO, n: 2}, ""]
        - [FG-CABINET-001, "26120012", "10000112", "1100", FG01, ESTO, ""]
        - [FG-CABINET-001, "26120013", "10000113", "", "", {v: AVLB, n: 3}, ""]
notes:
  - "ส่งออกไปกับ delivery 80004567 แล้ว จึงไม่มี plant และ storage location"
  - "อยู่ในคลัง นับจำนวนแถวที่เป็น ESTO เทียบกับยอดใน `MMBE` ต้องเท่ากัน"
  - "มีเลขแต่ยังไม่เคยรับเข้า มักเป็นเลขที่พิมพ์สติกเกอร์ล่วงหน้า"
```

| ข้อความ | สาเหตุ |
|---|---|
| `M7 175` Maintain serial numbers for total quantity | จำนวน 10 แต่ใส่เลขไม่ครบ 10 |
| `IO 231` Stock data of serial number &1 not suitable for movement | เลขนั้นระบบบอกว่าอยู่ที่อื่น เช่น หยิบตู้ที่ยังอยู่บางนา |
| `IO 236` You have already moved serial number &1 later (&3) than posting date &2 | ลงย้อนหลังก่อนการเคลื่อนไหวล่าสุดของเลขนั้น |

ข้อความในตารางมาจาก class ในระบบ [@ds-io; @ds-m7]

::: warn ใส่ profile ตอนที่มีของอยู่แล้ว
ตู้ 25 ใบใน FG01 รับเข้ามาก่อนมี profile จึงไม่มีเลขสักใบ พอเปิดแบบบังคับ เบิกใบแรกก็ติด เพราะต้องใส่เลขที่ระบบเชื่อว่าอยู่ใน FG01 ทำตอนสต็อกเป็นศูนย์ง่ายที่สุด ถ้ารอไม่ได้ วิธีที่ใช้กันคือตัดของออก ใส่ profile แล้วรับกลับพร้อมเลข ลองในระบบทดสอบและตกลงบัญชีกับ FI ก่อนทำจริง

ทางกลับก็ปิด เมื่อมี serial number แล้วลบ profile ออกจากวัสดุไม่ได้ ต้องสร้าง profile เปล่าที่ไม่มี procedure มาใส่แทน [@help-990eb753] และถ้าเปลี่ยน profile ค่า stock check ในเลขเก่าไม่เปลี่ยนตาม ต้องรันโปรแกรม RISERNR9 [@help-990eb753]
:::

## PM อะไหล่ที่ถูกเบิกเข้าใบสั่งซ่อม

SP-BEARING-001 เป็น ERSA ค่าใน `MM01` ที่ฝ่ายซ่อมต้องพึ่งมีสี่กลุ่ม MRP 1 (VB จุดสั่ง 4 lot size `HB` สูงสุด 10) บอกว่าจะมีของไหม Storage Bin บอกว่าหยิบที่ไหน Accounting 1 บอกว่างานนี้แพงเท่าไร และ purchase order text บอกยี่ห้อที่ช่างยอมใช้ สิ่งที่ขาดบ่อยไม่ได้อยู่ใน `MM01` แต่อยู่ที่ BOM ของเครื่องจักร ถ้าไม่มีใครผูกไว้ ช่างก็ค้นอะไหล่จากเครื่องไม่เจอ แล้วไปซื้อหน้าร้าน

1. `IE01` ลงทะเบียนเครื่อง แล้ว `IB01` ผูกอะไหล่เป็น BOM ของเครื่อง BOM นี้ใช้ทั้งบอกโครงสร้างและเลือกอะไหล่ตอนวางแผนซ่อม [@help-9d71b653]
2. ผู้แจ้งเปิด notification ที่ `IW21`
3. นักวางแผนเปิดใบสั่งซ่อม `IW31` ใส่อะไหล่ในแท็บ Components item category `L` ระบบสร้าง reservation ให้ ถ้าเป็นของไม่คุมสต็อกระบบเปิด purchase requisition แทน [@help-51c8b653]
4. กด Release ก่อนหน้านี้เบิกไม่ได้ [@help-a5c9b653]
5. คลังเบิกด้วย `MIGO` Goods Issue อ้าง Order movement type 261
6. ช่างลงเวลาที่ `IW41` ปิดงานทางเทคนิค แล้วบัญชี settle ต้นทุนไปที่ cost center ด้วย `KO88`

```sapgui
caption: ใบสั่งซ่อม 4000321 จองลูกปืน 2 ตลับและจาระบีที่ต้องซื้อใหม่
tcode: IW32
title: "Change Maintenance Order 4000321: Component Overview"
menu: [Order, Edit, Goto, Extras, Environment, System, Help]
apptb: [Release, Schedule, Costs, Check Material Availability]
tabs: [HeaderData, Operations, Components, Costs, Objects, Planning]
active: 2
body:
  - rows:
      - [{l: Order, v: "4000321", w: 13, ro: true}, {v: Replace spindle bearing, w: 34}]
      - [{l: Sys.Status, v: REL MACM PRC, w: 24, ro: true, n: 1}, {l: Equipment, v: "10000045", w: 12, ro: true}]
  - table:
      cols: [{h: Item, w: 5}, {h: Component, w: 15}, {h: Description, w: 16}, {h: Reqmt Qty, w: 10, r: true}, {h: UM, w: 4}, {h: IC, w: 4}, {h: SLoc, w: 5}, {h: Plnt, w: 5}, {h: OpAc, w: 5}, {h: Withdrawn, w: 10, r: true}]
      rows:
        - {c: ["0010", {v: SP-BEARING-001, n: 2}, Bearing 6204, "2", PC, {v: L, n: 3}, SP01, "1000", "0010", {v: "0", n: 4}], sel: true}
        - ["0020", "", Grease 1 kg, "1", PC, N, "", "1000", "0010", "0"]
        - ["\u00A0", "", "", "", "", "", "", "", "", ""]
  - rows:
      - [{btn: List}, {btn: Gen. Comp.}, {btn: Purchasing}]
notes:
  - "REL คือปล่อยแล้ว ยังไม่ปล่อยจะเบิก 261 ไม่ได้"
  - "กดปุ่ม List เพื่อเลือกจาก BOM ของเครื่อง ไม่ต้องจำรหัส"
  - "L ของในคลัง สร้าง reservation ส่วน N ซื้อเข้างาน ไม่ผ่านสต็อก `RESB-POSTP`"
  - "เบิกแล้วเท่าไร `RESB-ENMNG` เทียบกับที่จอง `RESB-BDMNG`"
```

เบิก 2 ตลับ ราคา 850.00 บัญชีลง Dr 5110100 1,700 / Cr 1130600 1,700 โดยต้นทุนเกาะอยู่ที่ใบสั่งซ่อม ถ้าวัสดุยังไม่มี Accounting view ใบสั่งซ่อมจะคิดแผนต้นทุนไม่ได้และขึ้น `IW 280` "No price can be determined for material &" [@ds-iw]

| ตาราง | ใช้ดู |
|---|---|
| `EQUI`, `EQST` | เครื่องจักร และการผูกเครื่องกับ BOM |
| `AFIH` | หัวใบสั่งซ่อม `AFIH-EQUNR` เครื่อง, `AFIH-QMNUM` notification |
| `RESB` | อะไหล่ที่จอง `RESB-AUFNR`, `RESB-KZEAR` ปิดการจองแล้ว |
| `MSEG` | ของที่เบิกจริง `MSEG-AUFNR` กับ `MSEG-BWART` 261 ดูจากใบสั่งด้วย `IW3M` |

::: warn รีบ จึงเบิกเข้า cost center แทนใบสั่งซ่อม
เบิก 201 เข้า cost center 4110 ก็ได้ของเหมือนกัน แต่ใบสั่งซ่อมมีต้นทุนเป็นศูนย์ ประวัติเครื่องไม่บอกว่าเปลี่ยนลูกปืนเมื่อไร และการจอง 2 ตลับยังค้างใน `RESB` ถ้ากฎการตรวจของว่างของบริษัทนับการจองด้วย ใบสั่งซ่อมใบถัดไปจะเห็นของน้อยกว่าที่มีจริง ลูกปืนใช้ `VB` ซึ่งแสดงการจองให้เห็นแต่ไม่นำมาคิด [@help-b697b653] จึงไม่ถูกซื้อเกิน แต่อะไหล่ที่ตั้งเป็น `PD` จะถูกซื้อเพิ่มตามการจองปลอมนั้นด้วย ให้กลับด้วย 202 แล้วเบิกใหม่ด้วย 261 อ้างใบสั่ง ใบสั่งที่จบงานแล้วต้องปิดทางเทคนิค ระบบจึงล้างการจองที่เหลือให้ [@help-bac9b653]
:::

อะไหล่แพงที่ถอดมาซ่อมแล้วใช้ต่อ เช่น มอเตอร์ ใช้ใบสั่งซ่อมคืนสภาพที่ `IW81` ข้อที่ต้องรู้ตั้งแต่ตอนสร้างวัสดุคือ แยกได้ว่าตัวไหนเป็นตัวไหนต่อเมื่อคุม serial และ MRP ไม่แยกของดีกับของเสีย [@help-44cab653] เอาตัวเสียวางใน SP01 ปนกับตัวดี ระบบก็นับว่ามีพร้อมใช้ ให้แยก storage location หรือใช้ split valuation เพื่อให้มูลค่าของดีกับของรอซ่อมต่างกัน เอกสาร SAP ยกตัวอย่าง valuation type ไว้สามแบบ คือของใหม่ ซ่อมแล้ว และชำรุด [@help-41cab653]

## EWM และงานวางของในคลัง

คลังบางนา plant 1100 สมมติว่าขยายจน WM แบบเดิมในบทที่ 10 ไม่พอ จึงใช้ EWM warehouse `W100` EWM ใช้รหัสวัสดุเดียวกับ `MM01` แต่มีข้อมูลอีกชั้นราย warehouse เรียกว่า warehouse product [@help-4fc74416] สร้างวัสดุครบทุก view แล้วยังไม่พอ ต้องมีชั้นนี้ด้วย

| | WM เดิม | EWM |
|---|---|---|
| ข้อมูลวัสดุราย warehouse | `MLGN`, `MLGT` ใน WM 1, WM 2 | warehouse product ที่ `/SCWM/MAT1` |
| ใบสั่งวางและหยิบ | transfer order (`LTAK`, `LTAP`) | warehouse task |
| สร้างและยืนยัน | `LT0F`, `LT12` | สร้างจาก inbound delivery ยืนยันด้วย RF หรือจอ |
| ดูของราย bin | `LX03`, ตาราง `LQUA` | warehouse monitor `/SCWM/MON` |

ช่องที่ใช้ได้ทุก warehouse ยังมาจาก material master ได้แก่ handling unit type, warehouse product group, warehouse storage condition, handling indicator, serial number profile, quality inspection group และหน่วยที่คลังอยากใช้ [@help-4fc74416] เก็บที่ `MARA-HUTYP`, `MARA-WHMATGR`, `MARA-WHSTC`, `MARA-HNDLCODE`, `MARA-SERIAL`, `MARA-QGRP` เมื่อเปิดใช้คู่กัน ช่องที่ซ้ำกันใน `/SCWM/MAT1` จะเป็นช่องอ่านอย่างเดียว ต้องกลับมาแก้ที่ product master [@help-49eecbc2]

1. จัดซื้อหรือคลังเปิด inbound delivery ระบบส่งต่อไปที่ EWM
2. รถถึงท่า คลังลงของและบันทึกรับ ของเข้าช่องที่ยังไม่พร้อมขาย
3. EWM หา storage type จากลำดับค้นหาที่ผูกกับ Putaway Control Indicator [@help-93c9cb53] แล้วเลือก bin ตามกฎของแต่ละ storage type [@help-4acdcb53]
4. ระบบออก warehouse task บอก bin ปลายทาง จะออกเองหรือให้คนสั่งก็ได้ [@help-ffc7cb53]
5. คนขับรถยกสแกนพาเลต สแกน bin แล้วยืนยัน
6. ของถึง bin ปลายทางแล้ว ระบบมักโอนต่อจาก storage location แบบ received on dock ไป available for sale [@help-b4af313a] ฝั่ง MM จึงเห็นของสองช่วง

```sapgui
caption: ข้อมูลราย warehouse ของ FG-CABINET-001 ช่องที่ถูกลืมบ่อยคือ Putaway Control Ind.
tcode: /SCWM/MAT1
title: Maintain Warehouse Product
menu: [Product, Edit, Goto, Extras, System, Help]
apptb: [Display/Change, Check, Copy]
tabs: [Warehouse Data, Storage Type Data, Slotting, Storage, Packaging Data]
active: 0
body:
  - rows:
      - [{l: Product Number, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 34, ro: true}]
      - [{l: Warehouse Number, v: W100, w: 6, ro: true, n: 1}, {l: Entitled to Dispose, v: BP1100, w: 11, ro: true, n: 2}]
  - group: General data
    rows:
      - [{l: Process Type Determ., v: "", w: 5, f4: true}, {l: Cycle Counting Ind., v: A, w: 3, f4: true}]
  - group: Putaway
    rows:
      - [{l: Putaway Control Ind., v: PAL, w: 5, f4: true, hot: true, n: 3}, {l: Storage Section Ind., v: "", w: 5, f4: true}]
      - [{l: Bulk Storage Ind., v: "", w: 5, f4: true}]
  - group: Stock removal
    rows:
      - [{l: Stk Rmvl Ctrl Ind., v: PAL, w: 5, f4: true, n: 4}]
notes:
  - "รหัส 4 ตัวของ EWM คนละชุดกับเลข 3 ตัวของ WM เดิม"
  - "เจ้าของสต็อก ปกติคือ business partner ของ plant 1100 วัสดุตัวเดียวมีได้หลายแถว"
  - "ชี้ไปยังลำดับ storage type ที่จะลองวาง ระบบไม่บังคับกรอก จึงไม่มีอะไรเตือนตอนบันทึก"
  - "ชี้ไปยังลำดับที่จะหยิบ ตั้งต่างจากขาวางได้"
```

::: warn วัสดุใหม่หลังขึ้นระบบ
ช่วงขึ้นระบบมีคนโหลด warehouse product ให้ครบ หลังจากนั้นวัสดุใหม่ผ่าน `MM01` อย่างเดียว ของชุดแรกถึงท่าแล้วมักหาที่วางไม่ได้ ขึ้นกับว่าลำดับค้นหามีบรรทัดรับค่าว่างไว้หรือไม่ ใส่ขั้นตอนนี้ในแบบขอสร้างวัสดุ และให้คลังรันรายการวัสดุที่มี `MARC` ของ plant 1100 แต่ไม่มี warehouse product ทุกเช้า
:::

::: s4 จุดที่ต่างเมื่ออยู่บน S/4HANA
- EWM ฝังอยู่ในระบบเดียวกันได้ warehouse product จึงเป็นข้อมูลอีกชั้นของ product master ชุดเดียวกัน [@help-4fc74416] ถ้าบริษัทแยก EWM ไว้คนละเครื่อง ยังต้องส่งวัสดุข้ามระบบก่อน
- แก้ข้อมูลราย warehouse ได้ทั้งในจอ Maintain Products ของ EWM และแอป Manage Product Master [@help-4fc74416]
- วัสดุที่เก็บใน EWM ห้ามตั้ง SerializLevel (`MARA-SERLV`) เป็น 1 [@help-afafc0f8] และ EWM เก็บ serial ไว้แค่ถึงตอนตัดของออก ประวัติหลังจากนั้นดูที่ `IQ03` ฝั่ง S/4HANA [@help-afafc0f8]
:::

## Project System ของที่ซื้อมาให้โครงการเดียว

สมมติขายงานติดตั้งห้องเก็บเอกสารให้ 200001 เปิดเป็นโครงการ WBS `P-26014-02` ใช้กุญแจ TG-LOCK-001 รุ่นเดียวกับที่ขายปกติ 40 ชุด โครงการไม่ยอมให้ฝ่ายผลิตหยิบไปใช้ จึงเก็บเป็น project stock หรือ special stock `Q`

`MARC-SBDKZ` ใน MRP 4 ต้องเป็น 1 หรือว่าง ถ้าเป็น 2 ใช้ project stock ไม่ได้ [@help-b7ceb653] ส่วน `MBEW-QKLAS` ใส่เมื่อบัญชีอยากแยกบัญชีสต็อกของโครงการออกจากสต็อกปกติ [@help-6662bd53]

1. ทีมโครงการเปิดโครงการใน `CJ20N` เลือกว่า project stock มีมูลค่าหรือไม่มี เลือกได้ตอนสร้าง หลัง save แล้วเปลี่ยนไม่ได้ [@help-b7ceb653]
2. ใส่กุญแจเป็น component ของ activity ใน network item category `L` ถ้าของอยู่ได้หลายกอง ระบบถามว่าจะใช้กองไหน เลือก project stock [@help-a5ceb653]
3. network สร้าง reservation ในกองของโครงการ ส่วน purchase requisition ที่ผูกกับ WBS เกิดตามวิธีจัดหาที่เลือกไว้ที่ component [@help-a5ceb653]
4. จัดซื้อออก PO แล้วคลังรับด้วย 101 ตามปกติ ระบบใส่ `Q` ให้เองจาก PO [@help-6662bd53]
5. หน้างานเบิกด้วย 281 เข้า network [@help-8b7b5fe7] อ้าง reservation ของ network แล้วระบบใส่ `Q` กับ WBS มาให้ ถ้าคีย์เองต้องใส่เองให้ตรงกับก้อนที่จะหยิบ
6. ปิดโครงการ ของที่เหลือโอนเข้าสต็อกปกติด้วย 411 `Q` [@help-6662bd53]

```sapgui
caption: ใช้ไป 37 จาก 40 ชุด โอน 3 ชุดที่เหลือกลับเข้าสต็อกปกติด้วย 411 Q
tcode: MIGO
title: "Transfer Posting Other - MMUSER01"
menu: [Goods Receipt, Edit, Goto, Settings, System, Help]
apptb: [Show Overview, Hold, Check, Post, Help]
tabs: [Transfer Posting, Material, Quantity, Where, Partner]
active: 0
body:
  - rows:
      - [{l: "Transfer posting type", v: "411", w: 5, f4: true, n: 1}, {l: Special stock, v: Q, w: 3, f4: true, d: Project stock, hot: true, n: 2}]
  - cols2:
      - - group: From
          rows:
            - [{l: Material, v: TG-LOCK-001, w: 18, f4: true}]
            - [{l: Plant, v: "1000", w: 6, f4: true}]
            - [{l: Stor. Loc., v: RM01, w: 6, f4: true}]
            - [{l: WBS Element, v: P-26014-02, w: 13, f4: true, n: 3}]
      - - group: Dest
          rows:
            - [{l: Material, v: TG-LOCK-001, w: 18, ro: true}]
            - [{l: Plant, v: "1000", w: 6, ro: true}]
            - [{l: Stor. Loc., v: RM01, w: 6, f4: true}]
            - [{l: Special Stock, v: "", w: 3, ro: true}]
  - rows:
      - [{l: Quantity, v: "3", w: 14}, {l: Unit of Entry, v: PC, w: 5, f4: true}]
notes:
  - "411 โอนจาก special stock เป็นของทั่วไป ใช้กับ E และ K ได้ด้วย"
  - "ไม่ใส่ Q ระบบจะหาของในสต็อกปกติ"
  - "ต้องระบุเอง เพราะไม่ได้อ้าง PO หรือ order ระบบไม่รู้ว่าหมายถึงก้อนของงานไหน"
```

::: warn มีของแต่บอกว่าไม่มี
หน้า `MB52` ที่ไม่ได้ติ๊ก special stock และช่อง unrestricted ใน `MMBE` ไม่นับของ 3 ชุดนี้ ฝ่ายผลิตเห็นว่ากุญแจต่ำกว่าจุดสั่งก็ซื้อเพิ่ม ขณะที่ของโครงการที่ปิดไปแล้วนอนอยู่ในคลังเดียวกัน ก่อนปิด WBS ทุกครั้งให้เช็ก `MSPR-PRLAB` มากกว่า 0 ของ WBS นั้น แล้วโอน 411 `Q` ให้หมด
:::

| ตาราง | ใช้ดู |
|---|---|
| `PROJ`, `PRPS` | โครงการ และ WBS `PRPS-POSID` เลขที่คนอ่าน, `PRPS-PSPNR` เลขภายใน |
| `MSPR` | ยอด project stock `MSPR-PRLAB`, `MSPR-PRINS`, `MSPR-PRSPE` |
| `QBEW` | มูลค่า project stock ราย WBS `QBEW-LBKUM`, `QBEW-SALK3` |
| `RESB` | component ของ network `RESB-PSPEL` |

ใน `MSPR` กับ `MSEG` เก็บ WBS เป็นเลขภายใน จะค้นด้วย P-26014-02 ตรง ๆ ใน `SE16N` ไม่ได้ ให้หา `PRPS-PSPNR` ก่อน

## Variant configuration ของสั่งทำโดยย่อ

ลูกค้าอยากเลือกความสูง สี และจำนวนชั้นเอง แทนที่จะสร้างรหัสวัสดุทุกแบบ สร้างวัสดุตัวเดียวที่ปรับได้ ใช้ Material Type KMAT หรือติ๊ก Material is configurable ใน Basic data และ material type นั้นต้องเปิด view Classification ได้ [@help-77b8c1d8] ตัวอย่างใช้ชื่อสมมติ KM-CABINET-001

1. `CT04` สร้าง characteristic เช่น HEIGHT, COLOR, SHELVES แล้ว `CL02` รวมไว้ใน class ชนิด 300 [@help-34502649]
2. `MM01` สร้าง KM-CABINET-001 กรอกกลุ่ม item category 0002 ใน Sales: sales org. 2 (บทที่ 9 และ 20) และผูก class ใน Classification
3. `CU41` สร้าง configuration profile
4. `CS01` สร้าง super BOM ใส่ชิ้นส่วนของทุกแบบ แล้วผูกเงื่อนไขเลือกให้แต่ละชิ้น [@help-027990e5]
5. `CU50` ลองเลือกสเปกและดูว่า BOM แตกถูก ก่อนให้ฝ่ายขายใช้
6. `VA01` ขาย ระบบถามค่าก่อนคิดราคา

```sapgui
caption: VA01 ถามสเปกทันทีที่ใส่วัสดุ KM-CABINET-001
tcode: VA01
title: Characteristic Value Assignment
menu: [Value Assignment, Edit, Goto, Extras, System, Help]
apptb: [Check, Next Level, Result, BOM]
body:
  - rows:
      - [{l: Material, v: KM-CABINET-001, w: 18, ro: true}, {v: Configurable cabinet, w: 34, ro: true}]
      - [{l: Requested quantity, v: "5", w: 10, ro: true, d: PC}, {l: Requested deliv.date, v: 29.01.2027, w: 11, ro: true}]
  - table:
      sel: false
      cols: [{h: Characteristic Description, w: 30}, {h: Value, w: 22}, {h: Info, w: 14}]
      rows:
        - [Height, {v: 1850 mm, n: 1}, ""]
        - [Color, {v: White RAL 9016, n: 2}, ""]
        - [Number of shelves, "4", ""]
notes:
  - "เลือกได้เฉพาะค่าที่ class และเงื่อนไขอนุญาต"
  - "คำตอบทั้งชุดผูกกับบรรทัดใบขายผ่าน `VBAP-CUOBJ` แล้วส่งต่อไปที่ BOM ตอนผลิต"
```

::: warn เพิ่มค่าให้เลือกแต่ลืม BOM
ฝ่ายขายขอสีขาวเพิ่ม มีคนเพิ่มค่าใน `CT04` แล้วจบ ใบขายบันทึกได้ แต่ super BOM ไม่มีสีขาวที่ผูกเงื่อนไขไว้ ใบสั่งผลิตจึงออกมาโดยไม่มีสี ทุกครั้งที่เพิ่มค่า ให้รัน `CU50` แล้วเทียบ BOM ที่แตกออกมา ถ้าลืมสร้าง profile ระบบจะบอกตรง ๆ ด้วย `CU 701` "Configuration profile for material & not yet created" [@ds-cu]
:::

แบบที่ขายซ้ำบ่อยให้สร้างเป็น material variant วัสดุปกติที่กำหนดค่าไว้แล้วและเก็บสต็อกได้ [@help-34502649] ผูกกับตัวแม่ที่ `MARC-STDPD` configuration profile อยู่ใน `CUCO` class อยู่ใน `KLAH` characteristic อยู่ใน `CABN` ส่วนค่าที่ลูกค้าเลือกให้อ่านผ่าน function `VC_I_GET_CONFIGURATION` ด้วยเลขจาก `VBAP-CUOBJ` อย่าไล่ตารางเอง

::: s4 LO-VC กับ AVC
S/4HANA มีเครื่องคำนวณสองตัว ตัวเดิมคือ LO-VC ตัวใหม่คือ Advanced Variant Configuration (AVC) ซึ่งประเมินเงื่อนไขต่างจากเดิม [@help-34502649] ช่องใน `MM01` เหมือนกัน แต่โมเดลเก่าต้องตรวจก่อนย้าย เช่น variant table มีบางแบบที่ใช้ได้กับ LO-VC เท่านั้น [@help-a954e196]
:::

## อาการข้ามโมดูลที่ต้องกลับมาแก้ใน MM02

| อาการ | ดูที่ช่อง | หมายเหตุ |
|---|---|---|
| รับของแล้วไม่เกิด inspection lot | `QMAT-AKTIV` ของ type 01 | ถ้าเปิดแล้ว ให้ถาม customizing ของ movement type |
| ปิด QM ไม่ได้ `QA 148` | ของค้างใน quality inspection | เคลียร์ด้วย `QA11` ก่อน (บทที่ 10) |
| ระบบไม่ถาม batch ตอนรับ | `MARC-XCHPF` หรือ `MARA-XCHPF` ว่าง | เปิดได้เฉพาะตอนไม่มีสต็อก |
| โอนข้าม plant ติด `M7 174` | `MARC-SERNP` สองฝั่งไม่ตรงกัน | แก้ฝั่งที่ยังไม่มีสต็อก |
| ใบสั่งซ่อมคิดต้นทุนไม่ได้ `IW 280` | ไม่มี Accounting view ที่ plant นั้น | บัญชีกรอก |
| network ไม่ให้เลือก project stock | `MARC-SBDKZ` เป็น 2 | เปลี่ยนเป็นว่าง แล้วคุยกับ MRP controller |
| ของลงจากรถแล้วไม่มีงานวางของ | ไม่มี warehouse product หรือ Putaway Control Ind. ว่าง | คลังกรอกที่ `/SCWM/MAT1` |
| ใบขายไม่ถามสเปก | `MARA-KZKFG`, class ชนิด 300, profile | ครบทั้งสาม |

::: dev อ่านข้อมูลข้ามโมดูล
| งาน | ใช้ |
|---|---|
| inspection lot พร้อมคำตัดสิน | `BAPI_INSPLOT_GETDETAIL` |
| สร้าง batch | `BAPI_BATCH_CREATE` |
| ค่า characteristic ของ batch | `BAPI_OBJCL_GETDETAIL` class type 023 หรือ 022 ตาม batch level |
| serial ของ material document | `SER03-MBLNR`, `SER03-MJAHR`, `SER03-ZEILE` ได้ `SER03-OBKNR` ไปหา `OBJK-SERNR` |
| serial ของ delivery | `SER01-LIEF_NR`, `SER01-POSNR` ได้ `SER01-OBKNR` ไปหา `OBJK-SERNR` แบบเดียวกัน |

ก่อนเขียนรายงานวันหมดอายุ ถาม batch level ก่อน เพราะเลือกอ่านผิดระหว่าง `MCH1` กับ `MCHA` แล้วรายงานยังรันผ่าน แค่ข้อมูลไม่ครบ
:::
