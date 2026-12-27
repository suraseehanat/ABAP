# โมดูลอื่นที่อ่าน Material Master

QA, ซ่อมบำรุง, คลังที่ใช้ EWM, ทีมโครงการ และฝ่ายขายที่ขายของสั่งทำ ไม่ค่อยเปิด `MM01` เอง แต่ทุกทีมใช้ค่าที่คุณกรอกไว้ ถ้าลืมกรอกแค่ช่องเดียว ของที่รับเข้ามาอาจไม่มีใบงานตรวจ (inspection lot) ระบบอาจไม่ถาม serial number หรือของในโครงการถูกซื้อซ้ำ ทั้งที่ตอนสร้างวัสดุไม่มี error ขึ้นเลย

บทนี้แยกเจ็ดเรื่อง แต่ละเรื่องบอกว่าต้องการช่องไหน งานเดินอย่างไร ข้อมูลไปอยู่ตารางไหน และจุดที่พลาดกันจริง เลข lot, batch, serial, เครื่องจักร, ใบสั่งซ่อม, WBS, warehouse, profile และเลขบัญชีเป็นค่าสมมติทั้งหมด บางเรื่องต้องสมมติว่าบริษัทตัวอย่างเปิดใช้ฟังก์ชันที่บทอื่นไม่ได้เปิด จะบอกไว้ในหัวข้อนั้น

## ช่องไหนใน MM01 มีผลกับโมดูลไหน

| เรื่อง | View | ช่องที่ต้องกรอก | ถ้าไม่กรอก | เจ้าของ |
|---|---|---|---|---|
| QM ตรวจรับ | Quality management | Insp. setup (`QMAT-AKTIV`) | ของเข้า unrestricted ทันที ไม่มี inspection lot | QA |
| Batch | Plant data / stor. 1 | Batch management (`MARC-XCHPF`, `MARA-XCHPF`) | ทุกล็อตรวมเป็นยอดเดียว ย้อนหาล็อตไม่ได้ | QA, ผลิต |
| Serial number | Plant data / stor. 2 | Serial no. profile (`MARC-SERNP`) | รู้ว่ามี 25 ตู้ แต่ไม่รู้ว่าตู้ไหน | บริการหลังการขาย |
| ซ่อมบำรุง | MRP 1, Plant data / stor. 1, Accounting 1 | MRP Type (`MARC-DISMM`), Reorder Point (`MARC-MINBE`), Storage Bin (`MARD-LGPBE`), Moving price (`MBEW-VERPR`) | อะไหล่ขาด หรือใบสั่งซ่อมไม่มีต้นทุน | วิศวกรรม |
| EWM | WM Execution, WM Packaging (S/4HANA) และข้อมูลราย warehouse ในฝั่ง EWM | Warehouse product group (`MARA-WHMATGR`), handling unit type (`MARA-HUTYP`) และ Putaway Control Indicator | ของลงจากรถแล้วระบบหา bin ให้ไม่ได้ | คลัง |
| โครงการ | MRP 4, Accounting 1 | Individual/coll. (`MARC-SBDKZ`), Proj. stk val. class (`MBEW-QKLAS`) | เว้นว่างไว้ใช้ได้ แต่ถ้า Individual/coll. เป็น 2 จะแยกสต็อกให้โครงการไม่ได้ | โครงการ, บัญชี |
| ของสั่งทำ | Basic data 2, Classification | Material is configurable (`MARA-KZKFG`) | ใบขายไม่ถามสเปก | ขาย, ออกแบบ |

## QM: ของเข้าแล้วใครเป็นคนปล่อย

บทที่ 10 เปิด inspection type 01 ให้ TG-LOCK-001 ไว้แล้ว หัวข้อนี้ดูว่าเมื่อของเข้ามาจริงจะเกิดอะไรขึ้น ระบบสร้าง inspection lot (ใบงานตรวจหนึ่งใบ) ให้เองเมื่อครบสามข้อ [@help-2514c453]

- movement type ที่ใช้รับของเปิด QM ไว้ใน customizing
- วัสดุมี inspection type ที่ active สำหรับ origin 01 คือการรับของจาก PO
- ผู้ขายได้รับการปล่อยให้ส่งของแล้ว

ถ้าขาดข้อใดข้อหนึ่งในสองข้อแรก ของจะเข้าคลังโดยไม่มีการตรวจ และระบบไม่แจ้งใคร ถ้าติดข้อที่สามเพราะผู้ขายถูกบล็อก ต้องไปปล่อยเฉพาะครั้งนั้นใน quality info record ก่อน จึงจะรับของได้

```flow
caption: กุญแจ 50 ชุดออกจาก quality inspection ได้ด้วย usage decision (คำตัดสินของ QA) เท่านั้น เลขบนเส้นคือ movement type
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
  - {id: ret, at: [1, 2], t: "คืนผู้ขาย", s: "MIGO 122", k: ext}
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

1. คลังรับของด้วย `MIGO` 101 ตาม PO ระบบสร้าง lot ใน `QALS` และเอาของ 50 PC ไปไว้ใน quality inspection มูลค่าสต็อกในบัญชี 1130400 เพิ่ม 6,000 บาทตั้งแต่ตอนรับ ไม่ต้องรอผลตรวจ
2. QA เปิด `QA32` เลือก plant 1000 กับ lot ที่ยังไม่มี usage decision จะได้รายการงานที่ต้องตรวจของวันนั้น
3. ระบบผูก inspection plan (รายการจุดที่ต้องตรวจ) ให้ แล้วคิดจำนวนที่ต้องสุ่มตาม sampling procedure ใน plan ตัวอย่างนี้ตั้งไว้ 10% จึงได้ 5 PC ถ้าหา plan ไม่เจอหรือเจอหลายใบ QA ต้องผูกเอง [@help-2514c453]
4. คนตรวจคีย์ผลที่ `QE51N` หรือ `QE01`
5. หัวหน้า QA ตัดสินที่ `QA11` แล้วใส่จำนวนที่จะให้ไปแต่ละสถานะในแท็บ Inspection Lot Stock พอบันทึก ระบบออก material document ให้ แยก item ตาม stock type [@help-06edba53] คือ 321 เข้า unrestricted, 350 เข้า blocked [@help-96d7c353] 553 ตัดทิ้ง และ 331 ใช้เป็นตัวอย่าง [@help-8b7b5fe7]
6. ของที่อยู่ใน blocked จัดซื้อแจ้งผู้ขายแล้วคลังคืนของใน `MIGO` ด้วย movement type 122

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
  - "จำนวนที่ยังไม่ได้ย้าย `QALS-LMENGEZUB` ถ้าไม่เป็นศูนย์ ของส่วนนั้นยังค้างใน quality inspection"
  - "รหัสคำตัดสินและคะแนน แต่ละบริษัทตั้งเอง AR ในตัวอย่างนี้คือรับแบบมีเงื่อนไข"
```

กด Save แล้วขึ้น `QV 116` "Usage decision for lot & & is saved" ข้อความนี้ยืนยันแค่ว่าบันทึกคำตัดสินแล้ว ถ้าอยากรู้ว่าสต็อกย้ายครบหรือยัง ให้ดูว่าช่อง To be posted เหลือศูนย์

บริษัทตั้งรหัสคำตัดสิน (catalog type 3) ให้ระบบเสนอการย้ายของ หรือย้ายให้เองอยู่เบื้องหลังได้ [@help-06edba53] และให้คำตัดสินเปลี่ยนสถานะ batch ได้ด้วย [@help-04feb753] ถ้า QA ตรวจของชนิดเดิมวันละหลายสิบ lot ควรขอให้ตั้งรหัสเหล่านี้ไว้ จะได้ไม่มีใครลืมย้ายของ

ของที่มี inspection lot คุมอยู่ต้องย้ายออกผ่าน QM ทางเดียว เอกสาร SAP ระบุว่าจะรับเข้าด้วยฝั่ง inventory management แล้วปล่อยด้วย QM หรือกลับกันไม่ได้ [@help-c313c453] คนคลังที่เคยลง 321 เองใน `MIGO` จึงทำไม่ได้อีก กรณีนี้ให้แจ้ง QA ไม่ต้องขอสิทธิ์เพิ่ม

| ตาราง | ดูอะไร |
|---|---|
| `QMAT` | inspection type ที่เปิดไว้ราย plant (`QMAT-ART`, `QMAT-AKTIV`) |
| `QALS` | ข้อมูลหัวของ lot คือ `QALS-HERKUNFT` ที่มาของ lot, `QALS-LOSMENGE` จำนวน, `QALS-MBLNR` ใบรับที่ทำให้เกิด lot |
| `QAMR` | ผลตรวจราย characteristic |
| `QAVE` | คำตัดสิน `QAVE-VCODE`, คนตัดสิน `QAVE-VNAME`, วันที่ `QAVE-VDATUM` |
| `QINF` | ผู้ขายที่ปล่อยให้ซื้อได้ โดย `QINF-FREI_DAT` คือวันสุดท้ายที่ปล่อยให้ซื้อ |

::: warn ตัดสินแล้วแต่ของยังอยู่ใน quality inspection
การตัดสินกับการย้ายสต็อกเป็นสองขั้นแยกกัน ถ้า QA เลือกคำตัดสินว่าผ่านแล้วบันทึกโดยไม่ใส่จำนวน lot จะขึ้นว่าผ่าน แต่ฝ่ายผลิตยังเบิกไม่ได้ ระบบเตือนด้วย `QV 117` "Stock posting for the inspection lot is not finished" [@ds-qv] แต่หลายคนกดข้ามไปโดยไม่อ่าน

หา lot ที่ค้างได้ใน `SE16N` ตาราง `QALS` ใส่เงื่อนไข `QALS-STAT35` = X (ตัดสินแล้ว), `QALS-STAT34` ว่าง (ย้ายของไม่ครบ) และ `QALS-LMENGEZUB` มากกว่า 0 แล้วเปิด lot นั้นใน `QA12` แท็บ Inspection Lot Stock เพื่อลงจำนวนที่เหลือ ควรตรวจแบบนี้ก่อนปิดเดือนทุกงวด
:::

## Batch: ตามของกลับไปถึงล็อตของผู้ขาย

บทอื่นใช้ RM-STEEL-001 แบบไม่คุม batch หัวข้อนี้สมมติว่าลูกค้าขอให้ตามเหล็กได้ถึงเลข heat (เลขรอบหลอม) ของโรงเหล็ก จึงเปิด batch ไว้ตั้งแต่วันสร้างวัสดุ เหตุผลที่ต้องเปิดตั้งแต่แรกอยู่ในบทที่ 10

### เลข batch ไม่ซ้ำในขอบเขตไหน

ก่อนเริ่มใช้ batch บริษัทต้องเลือก batch level คือขอบเขตที่เลข batch ห้ามซ้ำ ค่านี้ตั้งครั้งเดียวทั้งระบบที่ `OMCT` และควรตั้งก่อนมีข้อมูลจริง ถ้าเปลี่ยนภายหลังต้องรันโปรแกรมแปลงข้อมูล และเมื่อขึ้นไประดับ material หรือ client แล้ว ระบบมาตรฐานถอยกลับมาระดับ plant ไม่ได้ [@help-b6fdb753]

| Batch level | เลขเดียวกันหมายถึงของเดียวกันเมื่อ | โอน batch จาก 1000 ไป 1100 | Class type |
|---|---|---|---|
| Plant | plant กับวัสดุตรงกัน | plant 1100 ยังไม่รู้จัก batch นี้ ต้องกรอกคุณสมบัติใหม่ | 022 |
| Material | วัสดุตรงกัน ทุก plant | คุณสมบัติตามไปด้วย | 023 |
| Client | เลขตรงกัน เพราะห้ามใช้เลขซ้ำแม้คนละวัสดุ | คุณสมบัติตามไปด้วย | 023 |

ความหมายของแต่ละระดับมาจากเอกสารเรื่อง batch level [@help-b6fdb753] ส่วน class type มาจากเอกสารเรื่องการจำแนก batch [@help-7e40bd53] บริษัทที่มีหลาย plant และโอนของกันควรอยู่ระดับ material เป็นอย่างน้อย

### จากรับของถึงเบิก

1. ทีม master data สร้าง class ชนิด 023 ที่ `CL02` ใส่ characteristic (คุณสมบัติ) เช่น ความหนาและวันหมดอายุ แล้วผูกกับวัสดุใน view Classification ขั้นนี้จำเป็นเมื่อจะให้ระบบเลือก batch ให้ [@help-7e40bd53]
2. คลังรับเหล็ก 500 KG ด้วย `MIGO` 101 ที่แท็บ Batch เว้นเลข batch ไว้ให้ระบบออกให้ แล้วใส่เลข heat ในช่อง vendor batch การรับครั้งแรกสร้างทั้งข้อมูลหลักของ batch และแถวสต็อกให้เอง [@help-3506b853]
3. ถ้าของต้องตรวจใน QM ด้วย คำตัดสินของ QA เปลี่ยนสถานะ batch เป็น restricted (ห้ามใช้) ได้ [@help-d964bd53]
4. ตอนเบิกด้วย 261 ให้พิมพ์ `*` ในช่อง Batch แล้วกด Enter ระบบเสนอ batch ตามกลยุทธ์ที่ตั้งไว้ [@help-f760bd53]
5. ระบบเก็บเลข batch ที่เบิกไว้ใน `MSEG-CHARG` ของใบเบิก จึงรู้ว่าใบสั่งผลิตไหนใช้เหล็กล็อตไหน
6. เมื่อต้องไล่ย้อน เปิด `MB56` หรือ `BMBC` ดูได้ทั้งจากวัตถุดิบไปหาสินค้า และจากสินค้ากลับมาหาวัตถุดิบ

```sapgui
caption: MSC2N ข้อมูลหลักของ batch เหล็ก เลขของเราคู่กับเลข heat ของผู้ขาย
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
  - "วันหมดอายุ `MCH1-VFDAT` ส่วนช่องบนคือวันผลิต `MCH1-HSDAT` เหล็กไม่คุมอายุ วันหมดอายุจึงว่าง"
  - "สถานะ `MCH1-ZUSTD` ถ้าเปลี่ยนเป็น Restricted ยอดของ batch นี้ในทุก storage location จะย้ายไปช่อง restricted-use `MCHB-CEINM`"
  - "เลข heat ของโรงเหล็ก `MCH1-LICHA` ถ้าไม่กรอกตอนรับ จะตามกลับไปถึงล็อตของโรงเหล็กไม่ได้"
```

สถานะ restricted มีผลกับของทั้ง batch จะให้ batch เดียวมีทั้งส่วนที่ใช้ได้และห้ามใช้ไม่ได้ ถ้าเสียแค่บางส่วน ต้องโอนส่วนนั้นไป batch ใหม่ก่อน [@help-d964bd53] การคุมสถานะแบบนี้เมื่อเปิดใช้แล้วมีผลกับวัสดุที่คุม batch ทุกตัว จะยกเว้นเป็นรายตัวไม่ได้ [@help-04feb753]

### ให้ระบบเลือก batch ที่หมดอายุก่อน

การเลือกแบบนี้เรียกว่า FEFO (first expired, first out) ต้องตั้งให้ครบสามอย่าง

- class ที่มี characteristic มาตรฐาน `LOBM_VFDAT` (วันหมดอายุ) และ `LOBM_ZUSTD` (สถานะ) [@help-ddfdb753]
- กฎเรียงลำดับ (sort sequence) ที่ `CU70`
- กลยุทธ์ค้นหา (search strategy) ซึ่งแยกตามงาน `MBC1` สำหรับคลัง `COB1` สำหรับใบสั่งผลิต และ `VCH1` สำหรับการขาย

ถ้าฝ่ายผลิตได้ของที่หมดอายุก่อน แต่ฝ่ายขายยังได้ของใหม่ก่อน มักเป็นเพราะตั้งกลยุทธ์ไว้แค่ `COB1`

ข้อความที่บอกจุดผิดได้ตรงคือ `LB 023` "No batch class could be determined for material &" แปลว่าวัสดุยังไม่ผูก class และ `LB 014` "No search strategy could be found" แปลว่าไม่มีกลยุทธ์ที่ตรงกับ movement type หรือวัสดุนี้ [@ds-lb]

### เรียกคืนสินค้า

เอกสาร SAP เรียกการไล่จากสินค้าสำเร็จรูปลงไปหาวัตถุดิบว่า top-down และจากวัตถุดิบขึ้นไปหาสินค้าว่า bottom-up [@help-ab71572c] ถ้าผู้ขายแจ้งว่า heat H26-1207 มีปัญหา ต้องไล่แบบ bottom-up เพื่อหาว่าเหล็กล็อตนี้ไปอยู่ในตู้ใบไหนบ้าง

```flow
caption: ไล่จาก heat ของผู้ขายถึงลูกค้า กล่องสีเหลืองคือจุดที่ไล่ต่อไม่ได้ถ้าวัสดุนั้นไม่คุม batch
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
ถ้า SF-FRAME-001 ไม่คุม batch โครงจาก order 1000788 จะรวมเป็นยอดเดียวกับโครงจาก order อื่น จึงตอบไม่ได้ว่าตู้ใบไหนใช้เหล็กล็อตนี้ และต้องเรียกคืนตู้ทั้งหมดที่ผลิตหลังวันนั้น ก่อนตกลงกับลูกค้าว่าตามได้ ให้ไล่ BOM ทุกชั้นว่าเปิด batch ครบหรือยัง แล้วลองรัน `MB56` กับของจริงหนึ่งล็อต
:::

| ตาราง | Key | ใช้ดู |
|---|---|---|
| `MCH1` | วัสดุ, batch | ข้อมูลหลัก เมื่อ batch level เป็น material หรือ client |
| `MCHA` | วัสดุ, plant, batch | ข้อมูลหลัก เมื่อ batch level เป็น plant ส่วนระดับอื่นอาจมีแถวราย plant อยู่ด้วย แต่ให้อ่านข้อมูลหลักจาก `MCH1` |
| `MCHB` | วัสดุ, plant, storage location, batch | ยอด `MCHB-CLABS` unrestricted, `MCHB-CINSM` quality, `MCHB-CSPEM` blocked |

## Serial number คุมทีละตู้

Batch ใช้แยกของเป็นล็อต ส่วน serial number ใช้แยกของทีละชิ้น หัวข้อนี้สมมติว่าบริษัทเริ่มรับประกันตู้สองปี จึงต้องรู้ว่าตู้ใบไหนขายให้ใครเมื่อไร

### Profile ตัดสินว่าจะถามตอนไหน

ช่อง Serial no. profile ในวัสดุ (`MARC-SERNP`) เก็บแค่รหัส 4 ตัว ส่วนกฎทั้งหมดตั้งไว้ใน profile ที่ `OIS2` ซึ่งทีมซ่อมบำรุงมักเป็นคนดูแล กฎแยกตามขั้นตอนงาน (procedure) ว่าขั้นไหนต้องใส่เลข

| ตัวอย่าง profile Z001 | ค่า | ผล |
|---|---|---|
| Procedure MMSL รับและจ่ายของ | 03 | บังคับใส่ทุกครั้งที่ของขยับ |
| Procedure SDLS ทำ delivery | 02 | ใส่ได้ตั้งแต่ทำ delivery ยังไม่บังคับ |
| Procedure SDCC ตรวจความครบของ delivery | 03 | ใส่ไม่ครบแล้วตัดของส่งลูกค้าไม่ได้ |
| Stock check | 2 | ถ้าทะเบียนบอกว่าตู้เลขนั้นอยู่ที่อื่น ระบบไม่ให้ลงรายการ |

การตั้ง SDLS เป็น 02 คู่กับ SDCC เป็น 03 เป็นตัวอย่างของ SAP คนคลังจะใส่เลขตอนไหนก็ได้ก่อนตัดของ แต่ถ้ายังใส่ไม่ครบจะตัดของไม่ได้ [@help-ed0eb753] ถ้าต้องการให้ยอดสต็อกกับจำนวน serial ตรงกันเสมอ SAP กำหนดว่า MMSL ต้องเป็น 03 และ stock check ต้องเป็น 2 [@help-e40eb753] ถ้าตั้งหลวมกว่านี้ จำนวนเลขในทะเบียนกับยอดสต็อกจะค่อย ๆ ไม่ตรงกัน

Profile กรอกแยกราย plant และโอนของข้าม plant ได้เฉพาะเมื่อสองฝั่งใช้ profile เดียวกัน [@help-960eb753] ถ้าใส่ Z001 ที่ plant 1000 จึงต้องใส่ที่ 1100 ด้วย ไม่อย่างนั้นจะติด `M7 174` "Serial number profiles differ" [@ds-m7]

### ตามตู้หนึ่งใบตั้งแต่ผลิตจนถึงลูกค้า

```flow
caption: ระบบเปลี่ยนสถานะของ serial number ให้เองตามเอกสารที่ลง แถวล่างคือตารางที่เก็บเหตุการณ์นั้น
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

ในรูป AVLB คือมีเลขแล้วแต่ยังไม่อยู่ในสต็อก ESTO คืออยู่ในคลัง EDEL คือผูกกับ delivery แล้ว และ ECUS คืออยู่กับลูกค้า ลำดับนี้ตรงกับเอกสาร SAP ERP เรื่อง serial number ใน delivery [@help-056db653]

1. ใส่ Serial no. profile Z001 ให้ FG-CABINET-001 ทั้ง plant 1000 และ 1100 ตอนที่ยังไม่มีสต็อก
2. เมื่อผลิตงวดแรกเสร็จ คลังรับเข้า 10 PC จาก order 1000789 ด้วย `MIGO` 101 ระบบเปิด popup ให้ใส่ 10 เลข หรือให้ระบบออกเลขให้ [@help-1f4fb853]
3. พิมพ์สติกเกอร์จากเลขชุดเดียวกันไปติดตู้ก่อนย้ายเข้าชั้น
4. ตอนส่งของ เปิด delivery 80004567 ใน `VL02N` ใส่เลขของตู้ที่หยิบจริง แล้วกด Post Goods Issue ระบบตัดของด้วย 601
5. ถ้าลูกค้าแจ้งว่าตู้มีปัญหา ฝ่ายบริการเปิด `IQ03` ใส่รหัสวัสดุกับเลขบนสติกเกอร์ จะเห็นลูกค้า วันส่ง และเอกสารที่เกี่ยวข้อง

```sapgui
caption: IQ09 แสดงว่าตู้แต่ละใบอยู่ที่ไหน ดูจาก System Status กับคอลัมน์ Customer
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
  - "ตู้ยังอยู่ในคลัง จำนวนแถวที่เป็น ESTO ต้องเท่ากับยอดใน `MMBE`"
  - "มีเลขแต่ยังไม่เคยรับเข้า มักเป็นเลขที่พิมพ์สติกเกอร์ล่วงหน้า"
```

ข้อความที่เจอบ่อยตอนใส่ serial number มีสามข้อ [@ds-io; @ds-m7]

| ข้อความ | สาเหตุ |
|---|---|
| `M7 175` Maintain serial numbers for total quantity | จำนวน 10 แต่ใส่เลขไม่ครบ 10 |
| `IO 231` Stock data of serial number &1 not suitable for movement | ในทะเบียน ตู้เลขนั้นอยู่ที่อื่น เช่น ยังอยู่ที่คลังบางนา |
| `IO 236` You have already moved serial number &1 later (&3) than posting date &2 | ใส่วันที่ลงบัญชีย้อนไปก่อนการเคลื่อนไหวล่าสุดของเลขนั้น |

::: warn ใส่ profile ตอนที่มีของอยู่แล้ว
สมมติมีตู้ 25 ใบใน FG01 ที่รับเข้ามาก่อนมี profile ทุกใบจึงไม่มีเลข พอใส่ profile ที่บังคับเลข ตู้ใบแรกก็เบิกไม่ได้ เพราะระบบถามเลขที่ลงทะเบียนว่าอยู่ใน FG01 ซึ่งยังไม่มีสักเลข ควรใส่ profile ตอนสต็อกเป็นศูนย์ ถ้ารอไม่ได้ วิธีที่ใช้กันคือตัดของออก ใส่ profile แล้วรับกลับพร้อมเลข ให้ลองในระบบทดสอบและตกลงเรื่องบัญชีกับ FI ก่อนทำจริง

เมื่อมี serial number แล้ว จะลบ profile ออกจากวัสดุไม่ได้ ต้องสร้าง profile ที่ไม่มี procedure มาใส่แทน [@help-990eb753] และถ้าเปลี่ยนเป็น profile อื่น ค่า stock check ในเลขเก่าไม่เปลี่ยนตาม ต้องรันโปรแกรม RISERNR9 [@help-990eb753]
:::

## PM: เบิกอะไหล่เข้าใบสั่งซ่อม

SP-BEARING-001 เป็นอะไหล่ (ERSA) ฝ่ายซ่อมใช้ค่าใน `MM01` สี่กลุ่ม

- MRP 1 ตั้ง VB คือสั่งซื้อเมื่อของลดถึงจุดสั่ง 4 PC และ lot size `HB` คือสั่งเติมให้ถึง 10 PC เพื่อให้มีของพร้อมใช้
- Storage Bin บอกว่าหยิบที่ไหน
- Accounting 1 ให้ราคาที่ใช้คิดต้นทุนงานซ่อม
- Purchase order text บอกยี่ห้อที่ช่างยอมใช้

นอกจาก `MM01` ต้องผูกอะไหล่ไว้กับ BOM ของเครื่องจักรด้วย ข้อนี้ลืมกันบ่อย ถ้าไม่ผูก ช่างจะค้นอะไหล่จากเครื่องไม่เจอ แล้วไปซื้อหน้าร้านแทน

1. ลงทะเบียนเครื่องที่ `IE01` แล้วผูกอะไหล่เป็น BOM ของเครื่องที่ `IB01` BOM นี้ใช้ทั้งบอกโครงสร้างเครื่องและเลือกอะไหล่ตอนวางแผนซ่อม [@help-9d71b653]
2. ผู้แจ้งเปิดใบแจ้งซ่อม (notification) ที่ `IW21`
3. นักวางแผนเปิดใบสั่งซ่อมที่ `IW31` ใส่อะไหล่ในแท็บ Components ด้วย item category `L` ระบบสร้างใบจองของ (reservation) ให้ ถ้าเป็นของไม่คุมสต็อก ระบบเปิด purchase requisition แทน [@help-51c8b653]
4. นักวางแผนกด Release ถ้ายังไม่ Release คลังจะเบิกของให้ใบนี้ไม่ได้ [@help-a5c9b653]
5. คลังเปิด `MIGO` เลือก Goods Issue อ้าง Order ใส่เลขใบสั่งซ่อม movement type 261 แล้วกด Post
6. ช่างลงเวลาที่ `IW41` นักวางแผนปิดงานทางเทคนิค (TECO) ใน `IW32` แล้วบัญชีโอนต้นทุนของใบสั่งซ่อมไปที่ cost center ด้วย `KO88` ขั้นนี้เรียกว่า settle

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
  - "REL แปลว่าใบสั่งนี้ Release แล้ว จึงเบิกด้วย 261 ได้"
  - "ถ้าจำรหัสไม่ได้ กดปุ่ม List เพื่อเลือกจาก BOM ของเครื่อง"
  - "L คือของในคลัง ระบบสร้าง reservation ส่วน N คือซื้อเข้างานโดยไม่ผ่านสต็อก `RESB-POSTP`"
  - "จำนวนที่เบิกแล้ว `RESB-ENMNG` ใช้เทียบกับจำนวนที่จอง `RESB-BDMNG`"
```

เบิก 2 ตลับ ราคาตลับละ 850.00 ระบบลงบัญชี Dr 5110100 1,700 / Cr 1130600 1,700 และเก็บต้นทุนไว้ที่ใบสั่งซ่อม ถ้าวัสดุยังไม่มี Accounting view ใบสั่งซ่อมจะคิดแผนต้นทุนไม่ได้และขึ้น `IW 280` "No price can be determined for material &" [@ds-iw]

| ตาราง | ใช้ดู |
|---|---|
| `EQUI`, `EQST` | เครื่องจักร และการผูกเครื่องกับ BOM |
| `AFIH` | หัวใบสั่งซ่อม มีเครื่อง `AFIH-EQUNR` และเลข notification `AFIH-QMNUM` |
| `RESB` | อะไหล่ที่จอง ค้นด้วยเลขใบสั่ง `RESB-AUFNR` ถ้า `RESB-KZEAR` ติ๊กไว้ แปลว่าปิดการจองแล้ว |
| `MSEG` | ของที่เบิกจริง ค้นด้วย `MSEG-AUFNR` กับ `MSEG-BWART` 261 หรือดูจากใบสั่งที่ `IW3M` |

::: warn รีบ จึงเบิกเข้า cost center แทนใบสั่งซ่อม
ถ้าเบิกด้วย 201 เข้า cost center 4110 ช่างก็ได้ของเหมือนกัน แต่ใบสั่งซ่อมจะมีต้นทุนเป็นศูนย์ ประวัติเครื่องไม่บอกว่าเปลี่ยนลูกปืนเมื่อไร และการจอง 2 ตลับยังค้างใน `RESB`

ถ้าบริษัทตั้งให้การตรวจสต็อกนับการจองด้วย ใบสั่งซ่อมใบถัดไปจะเห็นของน้อยกว่าที่มีจริง ลูกปืนใช้ MRP Type `VB` ซึ่งแสดงการจองให้เห็นแต่ไม่นำมาคิด [@help-b697b653] จึงไม่ถูกซื้อเกิน แต่อะไหล่ที่ตั้งเป็น `PD` จะถูกซื้อเพิ่มตามการจองที่ค้างอยู่

วิธีแก้คือกลับรายการด้วย 202 แล้วเบิกใหม่ด้วย 261 อ้างใบสั่งซ่อม เมื่อจบงานให้ปิดใบสั่งทางเทคนิค ระบบจะล้างการจองที่เหลือให้ [@help-bac9b653]
:::

อะไหล่แพงที่ถอดมาซ่อมแล้วใช้ต่อ เช่น มอเตอร์ ให้เปิดใบสั่งซ่อมคืนสภาพ (refurbishment order) ที่ `IW81` ตอนสร้างวัสดุแบบนี้มีสองเรื่องที่ต้องคิดไว้ก่อน เรื่องแรก ถ้าไม่คุม serial number จะแยกไม่ได้ว่ามอเตอร์ตัวไหนเป็นตัวไหน เรื่องที่สอง MRP ไม่แยกของดีกับของเสีย [@help-44cab653] ถ้าเอาตัวเสียวางใน SP01 ปนกับตัวดี ระบบจะนับว่ามีของพร้อมใช้ จึงควรแยก storage location หรือใช้ split valuation คือให้วัสดุตัวเดียวมีหลายราคาตามสภาพ เอกสาร SAP ยกตัวอย่าง valuation type ไว้สามแบบ คือของใหม่ ซ่อมแล้ว และชำรุด [@help-41cab653]

## EWM และงานวางของในคลัง

สมมติว่าคลังบางนา plant 1100 ขยายจน WM แบบเดิมในบทที่ 10 ไม่พอ จึงเปลี่ยนไปใช้ EWM (Extended Warehouse Management) warehouse `W100` ระบบนี้ใช้รหัสวัสดุเดียวกับ `MM01` แต่ต้องมีข้อมูลอีกชุดราย warehouse เรียกว่า warehouse product [@help-4fc74416] วัสดุที่สร้างครบทุก view แล้วจึงยังใช้ใน EWM ไม่ได้ จนกว่าจะมีข้อมูลชุดนี้

| | WM เดิม | EWM |
|---|---|---|
| ข้อมูลวัสดุราย warehouse | `MLGN`, `MLGT` ใน WM 1, WM 2 | warehouse product ที่ `/SCWM/MAT1` |
| ใบสั่งวางและหยิบ | transfer order (`LTAK`, `LTAP`) | warehouse task |
| สร้างและยืนยัน | `LT0F`, `LT12` | สร้างจาก inbound delivery ยืนยันด้วย RF หรือจอ |
| ดูของรายช่องเก็บ (bin) | `LX03`, ตาราง `LQUA` | warehouse monitor `/SCWM/MON` |

EWM ย้ายของเป็น handling unit คือสินค้ากับบรรจุภัณฑ์ที่ระบบนับเป็นหน่วยเดียวและมีเลขของตัวเองให้สแกน [@help-f81ab853] เช่น พาเลตหนึ่งแผ่นที่วางตู้ไว้สี่ใบ คนขับรถยกสแกนเลขของพาเลตครั้งเดียวก็ย้ายได้ทั้งสี่ใบ ถ้าสร้างตอนแพ็กใบส่งของใน `VL02N` เลขนี้เก็บที่ `VEKP-EXIDV` ขั้นตอนการแพ็กอยู่ในบทที่ 20

ช่องที่ใช้ได้ทุก warehouse ยังมาจาก material master ได้แก่ handling unit type (ชนิดของพาเลตหรือกล่อง), warehouse product group, warehouse storage condition, handling indicator, serial number profile, quality inspection group และหน่วยที่คลังอยากใช้ [@help-4fc74416] เก็บที่ `MARA-HUTYP`, `MARA-WHMATGR`, `MARA-WHSTC`, `MARA-HNDLCODE`, `MARA-SERIAL`, `MARA-QGRP` ถ้าบริษัทเปิดใช้คู่กับช่องใน `/SCWM/MAT1` ช่องที่ซ้ำกันในจอนั้นจะเปิดดูได้อย่างเดียว ต้องกลับมาแก้ที่ product master [@help-49eecbc2]

งานรับของเข้าคลังที่ใช้ EWM มีขั้นตอนดังนี้

1. จัดซื้อหรือคลังเปิด inbound delivery (ใบแจ้งของเข้า) ระบบส่งต่อไปที่ EWM
2. รถถึงท่า คลังลงของและบันทึกรับ ตอนนี้ของอยู่ในสถานะที่ยังไม่พร้อมขาย
3. EWM หา storage type คือโซนที่จะเก็บ จากลำดับค้นหาที่ผูกกับ Putaway Control Indicator [@help-93c9cb53] แล้วเลือก bin ตามกฎของแต่ละ storage type [@help-4acdcb53]
4. ระบบออก warehouse task (ใบสั่งย้ายของ) ที่บอก bin ปลายทาง ตั้งให้ออกเองหรือให้คนสั่งก็ได้ [@help-ffc7cb53]
5. คนขับรถยกสแกนพาเลต สแกน bin แล้วยืนยัน
6. เมื่อของถึง bin ปลายทาง ระบบมักโอนต่อจาก storage location แบบ received on dock ไปแบบ available for sale [@help-b4af313a] ใน `MMBE` จึงเห็นของอยู่ที่ storage location แรกก่อน แล้วค่อยย้ายไปอีกที่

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
  - "ผู้มีสิทธิ์สั่งจ่ายสต็อก ปกติคือ business partner ของ plant 1100 วัสดุตัวเดียวมีข้อมูลได้หลายชุดถ้ามีหลายราย"
  - "ชี้ไปยังลำดับ storage type ที่จะลองวาง ระบบไม่บังคับกรอก จึงไม่มีอะไรเตือนตอนบันทึก"
  - "ชี้ไปยังลำดับ storage type ที่จะหยิบ ตั้งต่างจากตอนวางได้"
```

::: warn วัสดุใหม่หลังขึ้นระบบ
ช่วงขึ้นระบบมีคนโหลด warehouse product ให้ครบ แต่วัสดุใหม่หลังจากนั้นมักสร้างแค่ใน `MM01` พอของชุดแรกถึงท่า ระบบจึงหาที่วางไม่ได้ เว้นแต่ลำดับค้นหามีบรรทัดรองรับค่าว่างไว้ ให้เพิ่มการสร้าง warehouse product เป็นขั้นหนึ่งในแบบขอสร้างวัสดุ และให้คลังออกรายงานทุกเช้า หาวัสดุที่มี `MARC` ของ plant 1100 แต่ยังไม่มี warehouse product
:::

::: s4 จุดที่ต่างเมื่ออยู่บน S/4HANA
- EWM ฝังอยู่ในระบบเดียวกันได้ warehouse product จึงเป็นข้อมูลอีกชั้นของ product master ชุดเดียวกัน [@help-4fc74416]
- **รวม 1605:** ถ้าบริษัทแยก EWM ไว้คนละเครื่อง ยังต้องส่งวัสดุข้ามระบบก่อน
- แก้ข้อมูลราย warehouse ได้ทั้งในจอ Maintain Products ของ EWM และแอป Manage Product Master [@help-4fc74416]
- วัสดุที่เก็บใน EWM ห้ามตั้ง SerializLevel (`MARA-SERLV`) เป็น 1 [@help-afafc0f8] และ EWM เก็บ serial ไว้แค่ถึงตอนตัดของออก ประวัติหลังจากนั้นดูที่ `IQ03` ฝั่ง S/4HANA [@help-afafc0f8]
:::

## Project System: ของที่ซื้อมาให้โครงการเดียว

สมมติบริษัทรับงานติดตั้งห้องเก็บเอกสารให้ลูกค้า 200001 และเปิดเป็นโครงการ งานส่วนนี้คือ WBS `P-26014-02` (WBS คือหัวข้องานย่อยในโครงการที่ใช้เก็บต้นทุน) งานนี้ใช้กุญแจ TG-LOCK-001 รุ่นเดียวกับที่ขายปกติ 40 ชุด โครงการไม่อยากให้ฝ่ายอื่นหยิบไปใช้ จึงเก็บเป็น project stock ซึ่งใน SAP คือ special stock `Q`

ช่อง Individual/coll. (`MARC-SBDKZ`) ใน MRP 4 ต้องเป็น 1 หรือว่าง ถ้าเป็น 2 จะใช้ project stock ไม่ได้ [@help-b7ceb653] ส่วน Proj. stk val. class (`MBEW-QKLAS`) ใส่เมื่อบัญชีต้องการแยกบัญชีสต็อกของโครงการออกจากสต็อกปกติ [@help-6662bd53]

1. ทีมโครงการเปิดโครงการใน `CJ20N` และเลือกว่า project stock จะมีมูลค่าหรือไม่ ข้อนี้เลือกได้ตอนสร้างเท่านั้น กด Save แล้วเปลี่ยนไม่ได้ [@help-b7ceb653]
2. ใส่กุญแจเป็น component ของ activity (งานหนึ่งขั้น) ใน network (ผังลำดับงานของโครงการ) ด้วย item category `L` ถ้าของเก็บได้หลายแบบ ระบบจะถามว่าใช้สต็อกแบบไหน ให้เลือก project stock [@help-a5ceb653]
3. ระบบสร้าง reservation ในสต็อกของโครงการ ส่วน purchase requisition ที่ผูกกับ WBS จะเกิดหรือไม่ ขึ้นกับวิธีจัดหาที่เลือกไว้ที่ component [@help-a5ceb653]
4. จัดซื้อออก PO แล้วคลังรับด้วย 101 ตามปกติ ระบบใส่ `Q` ให้เองจาก PO [@help-6662bd53]
5. หน้างานเบิกด้วย 281 เข้า network [@help-8b7b5fe7] ถ้าอ้าง reservation ของ network ระบบใส่ `Q` กับ WBS มาให้ ถ้าคีย์เองต้องใส่ `Q` กับ WBS ที่เป็นเจ้าของของให้ถูก
6. ก่อนปิดโครงการ คลังโอนของที่เหลือเข้าสต็อกปกติด้วย 411 `Q` ตามรูปข้างล่าง [@help-6662bd53]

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
  - "411 โอนจาก special stock เป็นของทั่วไป ใช้กับ E (สต็อกของใบขาย) และ K (ของฝากขายจากผู้ขาย) ได้ด้วย"
  - "ถ้าไม่ใส่ Q ระบบจะไปหาของในสต็อกปกติ"
  - "ต้องระบุ WBS เอง เพราะไม่ได้อ้าง PO หรือ order ระบบจึงไม่รู้ว่าเป็นของโครงการไหน"
```

::: warn ของโครงการเหลืออยู่ในคลัง แต่รายงานสต็อกไม่แสดง
`MB52` ที่ไม่ได้ติ๊ก special stock และช่อง unrestricted ใน `MMBE` ไม่นับของ 3 ชุดนี้ จัดซื้อเห็นว่ากุญแจต่ำกว่าจุดสั่งจึงซื้อเพิ่ม ทั้งที่ของจากโครงการที่ปิดแล้วยังวางอยู่ในคลังเดียวกัน ก่อนปิด WBS ทุกครั้ง ให้เปิดตาราง `MSPR` ดูว่า WBS นั้นยังมี `MSPR-PRLAB` มากกว่า 0 หรือไม่ ถ้ามีให้โอนออกด้วย 411 `Q` จนหมด
:::

| ตาราง | ใช้ดู |
|---|---|
| `PROJ`, `PRPS` | โครงการ และ WBS โดย `PRPS-POSID` คือเลขที่เห็นบนจอ ส่วน `PRPS-PSPNR` คือเลขภายใน |
| `MSPR` | ยอด project stock แยกเป็น `MSPR-PRLAB` unrestricted, `MSPR-PRINS` quality, `MSPR-PRSPE` blocked |
| `QBEW` | project stock ราย WBS ที่มีมูลค่า จำนวน `QBEW-LBKUM` และมูลค่า `QBEW-SALK3` |
| `RESB` | component ของ network ค้นด้วย WBS ที่ `RESB-PSPEL` |

ใน `MSPR` กับ `MSEG` เก็บ WBS เป็นเลขภายใน ถ้าค้นด้วย P-26014-02 ใน `SE16N` แล้วไม่เจอ ให้เปิด `PRPS` หาเลขภายใน `PRPS-PSPNR` ก่อน แล้วค้นด้วยเลขนั้น

## Variant configuration: ของที่ลูกค้าเลือกสเปกเอง

ถ้าลูกค้าเลือกความสูง สี และจำนวนชั้นเองได้ ไม่ต้องสร้างรหัสวัสดุครบทุกแบบ ให้สร้างวัสดุตัวเดียวที่ปรับสเปกได้ โดยใช้ Material Type KMAT หรือติ๊ก Material is configurable ใน Basic data และ material type นั้นต้องเปิด view Classification ได้ [@help-77b8c1d8] ตัวอย่างใช้ชื่อสมมติ KM-CABINET-001

1. ที่ `CT04` สร้าง characteristic (หัวข้อที่ให้เลือก) เช่น HEIGHT, COLOR, SHELVES แล้วรวมไว้ใน class ชนิด 300 ที่ `CL02` [@help-34502649]
2. ที่ `MM01` สร้าง KM-CABINET-001 กรอก Item category group 0002 ใน Sales: sales org. 2 (บทที่ 9 และ 20) และผูก class ใน view Classification
3. ที่ `CU41` สร้าง configuration profile เพื่อบอกระบบว่าวัสดุนี้ให้เลือกสเปกตอนขาย
4. ที่ `CS01` สร้าง super BOM คือ BOM ใบเดียวที่ใส่ชิ้นส่วนของทุกแบบ แล้วผูกเงื่อนไขว่าชิ้นไหนใช้เมื่อเลือกอะไร [@help-027990e5]
5. ที่ `CU50` ลองเลือกสเปก แล้วดูว่า BOM แตกออกมาถูกชิ้น ก่อนให้ฝ่ายขายใช้
6. ที่ `VA01` ใส่วัสดุแล้วกด Enter ระบบเปิดจอถามสเปกตามรูป ก่อนคิดราคา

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
สมมติฝ่ายขายขอสีขาวเพิ่ม แล้วมีคนเพิ่มค่าใน `CT04` อย่างเดียว ใบขายจะบันทึกได้ แต่ super BOM ยังไม่มีสีขาวที่ผูกเงื่อนไขไว้ ใบสั่งผลิตจึงไม่มีรายการสี ทุกครั้งที่เพิ่มค่า ให้ลองที่ `CU50` แล้วตรวจ BOM ที่แตกออกมา ส่วนการลืมสร้าง configuration profile เห็นได้ทันที เพราะระบบขึ้น `CU 701` "Configuration profile for material & not yet created" [@ds-cu]
:::

สเปกที่ขายซ้ำบ่อยให้สร้างเป็น material variant คือวัสดุปกติที่กำหนดสเปกไว้แล้วและเก็บสต็อกได้ [@help-34502649] โดยผูกกับวัสดุตัวแม่ที่ `MARC-STDPD`

ถ้าต้องเปิดตาราง configuration profile อยู่ใน `CUCO` class อยู่ใน `KLAH` และ characteristic อยู่ใน `CABN` ส่วนค่าที่ลูกค้าเลือก ให้โปรแกรมอ่านผ่าน function `VC_I_GET_CONFIGURATION` ด้วยเลขจาก `VBAP-CUOBJ` ไม่ควรไล่อ่านตารางเอง

::: s4 S/4HANA: LO-VC กับ AVC
S/4HANA มีเครื่องคำนวณสองตัว ตัวเดิมคือ LO-VC ตัวใหม่คือ Advanced Variant Configuration (AVC) ซึ่งประเมินเงื่อนไขต่างจากเดิม [@help-34502649] ช่องใน `MM01` เหมือนกัน แต่โมเดลเก่าต้องตรวจก่อนย้าย เช่น variant table มีบางแบบที่ใช้ได้กับ LO-VC เท่านั้น [@help-a954e196]
:::

## อาการข้ามโมดูลที่ต้องกลับมาแก้ใน MM02

| อาการ | ดูที่ช่อง | หมายเหตุ |
|---|---|---|
| รับของแล้วไม่เกิด inspection lot | `QMAT-AKTIV` ของ type 01 | ถ้าเปิดแล้ว ให้ถาม customizing ของ movement type |
| ปิด QM ไม่ได้ ขึ้น `QA 148` | ไม่ใช่เรื่องของช่อง มีของค้างใน quality inspection | ย้ายของออกด้วย `QA11` ก่อน (บทที่ 10) |
| ระบบไม่ถาม batch ตอนรับ | `MARC-XCHPF` หรือ `MARA-XCHPF` ว่าง | เปิดได้เฉพาะตอนไม่มีสต็อก |
| โอนข้าม plant ติด `M7 174` | `MARC-SERNP` ของสอง plant ไม่ตรงกัน | แก้ที่ plant ที่ยังไม่มีสต็อก |
| ใบสั่งซ่อมคิดต้นทุนไม่ได้ `IW 280` | ไม่มี Accounting 1 ที่ plant นั้น | ให้บัญชีเพิ่ม view และกรอกราคา |
| network ไม่ให้เลือก project stock | `MARC-SBDKZ` เป็น 2 | ตกลงกับ MRP controller ก่อน แล้วเปลี่ยนเป็นว่าง |
| ของลงจากรถแล้วไม่มีงานวางของ | ไม่มี warehouse product หรือ Putaway Control Ind. ว่าง | คลังกรอกที่ `/SCWM/MAT1` |
| ใบขายไม่ถามสเปก | `MARA-KZKFG`, class ชนิด 300, configuration profile | ต้องมีครบทั้งสามอย่าง |

::: dev อ่านข้อมูลข้ามโมดูล
| งาน | ใช้ |
|---|---|
| inspection lot พร้อมคำตัดสิน | `BAPI_INSPLOT_GETDETAIL` |
| สร้าง batch | `BAPI_BATCH_CREATE` |
| ค่า characteristic ของ batch | `BAPI_OBJCL_GETDETAIL` class type 023 หรือ 022 ตาม batch level |
| serial ของ material document | `SER03-MBLNR`, `SER03-MJAHR`, `SER03-ZEILE` ได้ `SER03-OBKNR` ไปหา `OBJK-SERNR` |
| serial ของ delivery | `SER01-LIEF_NR`, `SER01-POSNR` ได้ `SER01-OBKNR` ไปหา `OBJK-SERNR` แบบเดียวกัน |

ก่อนเขียนรายงานวันหมดอายุ ให้ถามก่อนว่าบริษัทใช้ batch level ไหน ถ้าเลือกอ่านผิดระหว่าง `MCH1` กับ `MCHA` รายงานยังรันผ่าน แต่ข้อมูลจะไม่ครบ
:::
