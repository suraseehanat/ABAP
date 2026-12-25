# Material Type, Industry Sector และเลขวัสดุ

สามช่องบนหน้าแรกของ `MM01` ตัดสินเรื่องที่แก้ทีหลังยากที่สุดในทั้งระเบียน Industry Sector เปลี่ยนไม่ได้เลยหลังบันทึก Material Type เปลี่ยนได้เฉพาะเมื่อเงื่อนไขครบ ส่วนเลขวัสดุไม่มีจอไหนให้เปลี่ยน บทนี้อธิบายว่าแต่ละช่องไปสั่งอะไรข้างหลัง และเลือกอย่างไรให้ไม่ต้องสร้างใหม่

## Material Type คุมอะไรบ้าง

Material Type คือการจัดวัสดุที่มีพฤติกรรมเหมือนกันไว้กลุ่มเดียวกัน ค่าที่เลือกเก็บที่ `MARA-MTART` จากนั้นทุกโมดูลจะย้อนไปอ่านกติกาของ type นี้ที่ตาราง `T134` ว่าให้เปิด view ไหน ใช้เลขช่วงไหน จัดซื้อได้ไหม และเมื่อรับของแล้วต้องขยับจำนวนกับมูลค่าหรือไม่ [@help-bccab853]

| สิ่งที่ถูกกำหนด | ฟิลด์ใน customizing | เห็นผลที่ไหน |
|---|---|---|
| แผนกที่กรอกข้อมูลได้ คือ view ที่โผล่ | `T134-PSTAT` | dialog Select View(s) ใน `MM01` |
| ลำดับจอ และช่องไหนบังคับ ซ่อน หรือดูอย่างเดียว | `T134-MBREF`, `T134-FLREF` | ทุกแท็บของ material master |
| ช่วงเลข internal และ external | `T134-NUMKI`, `T134-NUMKE` | ช่อง Material ใน `MM01` |
| คุมจำนวน คุมมูลค่า แยกตาม valuation area | `T134M-MENGU`, `T134M-WERTU` | รับของแล้วมีสต็อกหรือไม่ มีเอกสารบัญชีหรือไม่ |
| สั่งซื้อจากภายนอก ผลิตภายใน | `T134-BSEXT`, `T134-BSINT` | ช่อง Procurement Type ใน MRP 2 และตอนเปิด PO |
| ชุด Valuation Class ที่เลือกได้ | `T134-KKREF` | F4 ที่ Valuation Class ใน Accounting 1 |
| Price Control ที่เสนอให้ และบังคับหรือไม่ | `T134-VPRSV`, `T134-KZVPR` | ช่อง Price control ใน Accounting 1 |
| Item category group ที่เสนอให้ฝั่งขาย | `T134-VMTPO` | Sales: sales org. 2 |
| ชนิด class ที่เสนอตอนจัดประเภท | `T134-CTYPE`, `T134-CLASS` | view Classification |
| ลักษณะพิเศษ เช่น configurable, pipeline, manufacturer part | `T134-KZKFG`, `T134-KZPIP`, `T134-KZMPN` | การขายแบบ configure และการเบิก pipeline |
| Authorization group ของ type | `T134-BEGRU` | การตรวจสิทธิ์ตอนสร้างและแก้ (บทที่ 25) |

ค่า `T134-BSEXT` และ `T134-BSINT` มีสามระดับ `0` ไม่อนุญาต `1` อนุญาตแต่ขึ้น warning `2` อนุญาต [@ds-t134] ถ้า type ห้ามซื้อจากภายนอก แล้วมีคนใส่ Procurement Type `F` จะเจอ `M3 540` "No external procurement defined for this material" ในทางกลับกันถ้า type ให้ซื้ออย่างเดียวแล้วใส่ `E` จะเจอ `M3 827` "Only external procurement is defined for the material"

ฟิลด์ที่คนเข้าใจผิดบ่อยที่สุดคือ `T134-KKREF` (account category reference) มันเป็นตัวกรองว่า type นี้เลือก Valuation Class ไหนได้บ้าง ส่วนเลขบัญชีผูกกับ Valuation Class อีกทอด เอกสาร SAP บอกว่าการผูกแบบนี้ทำได้ทั้งหนึ่ง type ต่อหนึ่ง class หนึ่ง type ต่อหลาย class และหลาย type ใช้ class เดียวกัน [@help-585eb653] ถ้าใส่ class นอกชุด ระบบตอบ `M3 180` "Valuation class & not allowed for material type &"

```flow
caption: จาก Material Type ช่องเดียว ระบบเดินต่อไปหาเลขวัสดุ วิธีคุมสต็อก และบัญชี (เลขบัญชีเป็นตัวอย่าง)
nodes:
  - {id: mm, at: [0, 0], t: "MM01", s: "RM-STEEL-001 type ROH", k: sap}
  - {id: t134, at: [1, 0], t: T134, s: Material types, fields: ["*MTART = ROH", "PSTAT = view ที่ให้", "NUMKE = 02", "KKREF = 0001"]}
  - {id: t134m, at: [2, 0], t: T134M, s: Qty/Value update, fields: ["*BWKEY = 1000", "*MTART = ROH", "MENGU = X", "WERTU = X"]}
  - {id: gr, at: [3, 0], t: "MIGO รับของ", s: "ยอดกับมูลค่าเพิ่มทั้งคู่", k: doc}
  - {id: nriv, at: [1, 1], t: NRIV, s: ช่วงเลขวัสดุ, fields: ["*NRRANGENR = 02", "EXTERNIND = X"]}
  - {id: t025, at: [2, 1], t: T025, s: Valuation classes, fields: ["*BKLAS = 3000", "KKREF = 0001"]}
  - {id: acc, at: [3, 1], t: "บัญชี 1130100", s: "BSX ของ class 3000", k: fi}
edges:
  - [mm, t134, MTART]
  - [t134, t134m, "+ plant"]
  - [t134m, gr]
  - [t134, nriv, เลข]
  - [t134, t025, KKREF]
  - [t025, acc, T030]
```

::: tip ดูกติกาของ type ก่อนถามทีม config
เปิด `SE16N` ตาราง `T134M` ใส่ BWKEY = 1000 และ MTART ที่สงสัย ถ้า MENGU มี X แปลว่าคุมจำนวน ถ้า WERTU มี X แปลว่าคุมมูลค่า ใช้เวลาครึ่งนาที และตอบได้ทันทีว่าทำไมวัสดุตัวหนึ่งรับแล้วไม่มีเอกสารบัญชี
:::

## ชนิดมาตรฐานที่ต้องรู้จัก

ตารางนี้คือ type ที่เจอในบริษัทผลิตและซื้อขายทั่วไป นิยามการใช้งานมาจากรายการมาตรฐานของ SAP [@help-9d7cbd53] ส่วนเลข Valuation Class คือค่าที่มากับระบบมาตรฐาน บริษัทคุณอาจตั้งใหม่ทั้งชุด

| Type | ชื่อบนจอ | ใช้กับ | จำนวน | มูลค่า | view ที่ใช้จริง | Valuation Class |
|---|---|---|---|---|---|---|
| ROH | Raw materials | วัตถุดิบที่ซื้อแล้วเอามาแปรรูป ไม่ขาย | คุม | คุม | Basic, Purchasing, MRP, Storage, Accounting, Costing | 3000 |
| HALB | Semifinished products | ของกึ่งสำเร็จรูป ผลิตเองหรือซื้อก็ได้ | คุม | คุม | Basic, MRP, Work Scheduling, Storage, Accounting, Costing | 7900 |
| FERT | Finished products | สินค้าที่ผลิตเองแล้วขาย | คุม | คุม | Basic, Sales, MRP, Work Scheduling, Storage, Accounting, Costing | 7920 |
| HAWA | Trading goods | ซื้อมาแล้วขายไปโดยไม่แปรรูป | คุม | คุม | Basic, Sales, Purchasing, MRP, Storage, Accounting | 3100 |
| VERP | Packaging | กล่อง พาเลต วัสดุหีบห่อ | คุม | คุม | Basic, Purchasing, MRP, Storage, Accounting, Costing | 3050 |
| ERSA | Spare parts | อะไหล่ซ่อมเครื่องจักร | คุม | คุม | Basic, Purchasing, MRP, Storage, Accounting | 3040 |
| HIBE | Operating supplies | วัสดุโรงงานที่ใช้หมดไป เช่น น้ำมันหล่อลื่น | คุม | คุม | Basic, Purchasing, MRP, Storage, Accounting | 3030 |
| UNBW | Nonvaluated materials | ของที่อยากรู้ยอด แต่ไม่ลงบัญชีสินค้าคงเหลือ | คุม | ไม่คุม | Basic, Purchasing, MRP, Storage | ไม่มี |
| NLAG | Non-stock materials | ของที่ซื้อแล้วใช้เลย ไม่เข้าคลัง | ไม่คุม | ไม่คุม | Basic, Purchasing | ไม่มี |
| DIEN | Services | งานบริการที่ซื้อหรือขายเป็นรายการ | ไม่คุม | ไม่คุม | Basic, Purchasing, Sales | แล้วแต่ตั้ง |

type ที่เจอน้อยกว่า แต่ถ้าเจอแล้วไม่รู้จักจะงงหนัก

| Type | ใช้กับ | จุดสังเกต |
|---|---|---|
| KMAT | สินค้าที่ลูกค้าเลือกสเปกเอง | ช่อง Material is configurable ถูกเปิดไว้ใน customizing แล้ว [@help-9d7cbd53] |
| PIPE | น้ำ ไฟฟ้า แก๊ส ที่ไหลเข้าเครื่องโดยตรง | ไม่วางแผน เพราะถือว่ามีให้ใช้ตลอด [@help-9d7cbd53] การเบิกคือการตั้งหนี้ผู้ขายจาก pipeline info record [@help-862abb53] |
| FHMI | jig, fixture, เครื่องมือวัด | คุมแค่จำนวน มี view PRT ให้ |
| LEER | ภาชนะที่มีมัดจำ เช่น ลังและขวดเปล่า (ฝั่ง retail ใช้ LGUT) | มักผูกกับสินค้าเต็มผ่าน BOM |
| HERS | เลขชิ้นส่วนของผู้ผลิต (MPN) | ใช้เมื่อหนึ่งวัสดุของเรามีหลาย MPN ยอดคุมที่วัสดุของเราเอง [@help-6f80b653] |
| IBAU | ชุดประกอบเชิงตรรกะในงานซ่อม | มีแค่ Basic Data กับ Classification |
| INTR | ของที่มีตัวตนชั่วคราวระหว่างสองขั้นตอนผลิต | ไม่มีทั้ง Purchasing และ Sales |
| PROC | กระบวนการที่ให้ co-product หลายตัว | ไม่ใช่ของจับต้องได้ |
| PROD | product group สำหรับวางแผนระดับกลุ่ม | เป็นที่รวมสมาชิก ไม่มีสต็อก |
| CONT | กล่อง KANBAN | มีแค่ Basic Data |
| WETT | สินค้าคู่แข่ง | กรอก Basic Data ไว้วิเคราะห์ตลาด |

นิยามในตารางที่สองมาจากเอกสารชุดเดียวกัน [@help-9d7cbd53] ถ้าไปเจอ type อย่าง CH00 หรือ type ที่ขึ้นต้นด้วย Z ในระบบ ของพวกนี้ไม่ได้อยู่ในรายการมาตรฐานชุดนี้ มาจาก industry solution, ชุดข้อมูลตัวอย่าง หรือทีม config สร้างเอง ให้เปิด `T134T` ดูชื่อ และ `T134M` ดูพฤติกรรม อย่าเดาจากตัวย่อ

::: s4 บริการใน S/4HANA ใช้ SERV แทน DIEN
S/4HANA เพิ่ม type SERV สำหรับบริการ ช่องที่ไม่เกี่ยวกับบริการ เช่น Industry standard description จะแก้ไม่ได้ และไม่มีข้อมูลคลังเลย SAP แนะนำให้ใช้ SERV แทน DIEN โดยเฉพาะเมื่อใช้ lean service procurement [@help-9d7cbd53] ถ้าจะสร้าง type บริการเอง ต้องกำหนด product type group เป็น 2 (Service) [@help-bf1d6d21] รายละเอียดการกรอกอยู่ในบทที่ 12
:::

### สี่แบบที่คนเลือกผิดบ่อย

ถุงมือ ปากกา น้ำมันเครื่อง และลูกปืน ฟังดูเป็น "ของใช้" เหมือนกัน แต่ระบบคุมคนละแบบ

| คำถาม | HIBE / ERSA | UNBW | NLAG |
|---|---|---|---|
| ดูยอดใน `MMBE` ได้ไหม | ได้ | ได้ | ไม่ได้ |
| รับของแล้วบัญชีสินค้าคงเหลือเพิ่มไหม | เพิ่ม | ไม่เพิ่ม | ไม่เพิ่ม |
| ค่าใช้จ่ายเกิดเมื่อไร | ตอนเบิก | ตอนรับ ตาม account assignment ใน PO | ตอนรับ ตาม account assignment ใน PO |
| PO ต้องมี account assignment ไหม | ไม่ต้อง | ต้องมี | ต้องมี |
| เบิกจากคลังไหม | เบิก | เบิก แต่ไม่มีเอกสารบัญชี | ไม่มีการเบิก |
| นับสต็อกประจำปีไหม | นับ | นับได้ | ไม่มีอะไรให้นับ |

แถวของ UNBW มีจุดที่หลายคนไม่รู้ PO ต้องใส่ account assignment แต่ของยังเข้า unrestricted stock ก่อนเสมอ จะรับแล้วตัดเป็นการใช้ทันทีไม่ได้ ต้องเบิกออกอีกครั้ง [@help-cd63bd53]

```flow
caption: เลือก Material Type ด้วยคำถามห้าข้อ ถามตามลำดับ ข้อแรกที่ตอบได้คือคำตอบ
nodes:
  - {id: q0, at: [0, 0], t: "เป็นบริการ ไม่มีตัวของใช่ไหม", k: dec}
  - {id: svc, at: [1, 0], t: "SERV", s: "ECC ใช้ DIEN", k: doc}
  - {id: q1, at: [0, 1], t: "ต้องรู้ยอดคงเหลือในคลังไหม", k: dec}
  - {id: nlag, at: [1, 1], t: "NLAG", s: "ซื้อแล้วใช้เลย", k: doc}
  - {id: q2, at: [0, 2], t: "ยอดนั้นต้องมีมูลค่าในบัญชีไหม", k: dec}
  - {id: unbw, at: [1, 2], t: "UNBW", s: "รู้ยอด ไม่ลงบัญชี", k: doc}
  - {id: q3, at: [0, 3], t: "ผลิตเองใช่ไหม", k: dec}
  - {id: q4, at: [1, 3], t: "ขายออกนอกบริษัทไหม", k: dec}
  - {id: fert, at: [2, 3], t: "FERT", s: "ผลิตแล้วขาย", k: pp}
  - {id: q5, at: [0, 4], t: "ซื้อมาทำอะไร", k: dec}
  - {id: buy, at: [1, 4], t: "ของซื้อ", s: "เลือกตามการใช้", fields: ["HAWA  ขายต่อ", "ROH  เข้าสูตรผลิต", "VERP  บรรจุหีบห่อ", "ERSA  ซ่อมเครื่อง", "HIBE  ใช้ในโรงงาน"]}
  - {id: halb, at: [2, 4], t: "HALB", s: "ใช้ผลิตต่อ", k: pp}
edges:
  - [q0, svc, ใช่]
  - [q0, q1, ไม่ใช่]
  - [q1, nlag, ไม่ต้อง]
  - [q1, q2, ต้องรู้]
  - [q2, unbw, ไม่ต้อง]
  - [q2, q3, ต้องมี]
  - [q3, q4, ใช่]
  - [q3, q5, ซื้อ]
  - [q4, fert, ขาย]
  - [q4, halb, ไม่ขาย]
  - [q5, buy]
```

ของชิ้นเดียวที่ใช้สองทาง ให้เลือก type ที่เปิด view ได้ครบทั้งสองทาง ตัวอย่างคือ TG-LOCK-001 ใช้ประกอบตู้ FG-CABINET-001 และขายเป็นอะไหล่ให้ลูกค้าด้วย ถ้าสร้างเป็น ROH ระบบมาตรฐานจะไม่มี Sales view ให้ จึงใช้ HAWA ซึ่งมีทั้ง Purchasing และ Sales การใช้ HAWA เป็น component ใน BOM ทำได้ตามปกติ

## ตั้งค่า Material Type ใน OMS2

งานนี้เป็นของทีม config แต่คนทำ master data ควรอ่านจอนี้เป็น เพราะคำตอบของคำถามว่า "ทำไม view นี้ไม่ขึ้น" อยู่ที่นี่ เข้าได้จาก `OMS2` หรือเดิน IMG: Logistics - General > Material Master > Basic Settings > Material Types > Define Attributes of Material Types [@help-69f1d353]

```sapgui
caption: OMS2 รายละเอียดของ ROH กล่องล่างซ้ายคือที่มาของรายการใน Select View(s)
tcode: OMS2
title: 'Change View "Material types": Details'
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: [New Entries]
body:
  - rows:
      - [{l: Material Type, v: ROH, w: 5, ro: true}, {v: Raw materials, w: 26}]
  - group: General data
    rows:
      - [{l: Field reference, v: ROH, w: 5, f4: true, n: 1}, {l: X-plant matl status, v: "", w: 3, f4: true}]
      - [{l: "SRef: material type", v: ROH, w: 5, f4: true}, {l: Item category group, v: "", w: 5, f4: true}]
      - [{l: Authorization group, v: "", w: 5}, {cb: true, l: With Qty Structure}]
      - [{cb: false, l: External no. assignment w/o check, n: 2}]
  - cols2:
      - - group: Special material types
          rows:
            - [{cb: false, l: Material is configurable}]
            - [{cb: false, l: Material f. process}]
            - [{cb: false, l: Pipeline mandatory}]
            - [{cb: false, l: Manufacturer part}]
        - group: User departments
          table:
            cols: [{h: Status description, w: 26}]
            rows:
              - {c: [{v: Accounting, n: 3}], sel: true}
              - {c: [Classification], sel: true}
              - {c: [Costing], sel: true}
              - {c: [MRP], sel: true}
              - {c: [Purchasing], sel: true}
              - [Sales]
      - - group: Internal/external purchase orders
          rows:
            - [{l: Ext. purchase orders, v: "2", w: 2, f4: true, n: 4}]
            - [{l: Int. purchase orders, v: "0", w: 2, f4: true}]
        - group: Classification
          rows:
            - [{l: Class type, v: "", w: 4, f4: true}]
            - [{l: Class, v: "", w: 14, f4: true}]
        - group: Valuation
          rows:
            - [{l: Price control, v: V, w: 2, f4: true, n: 5}]
            - [{l: Acct cat. reference, v: "0001", w: 5, f4: true, hot: true, n: 6}]
            - [{cb: false, l: Price ctrl mandatory}]
notes:
  - "กลุ่มกติกาว่าช่องไหนบังคับ ซ่อน หรือดูอย่างเดียว `T134-FLREF` ใช้คู่กับ Industry Sector"
  - "ติ๊กแล้วระบบไม่ตรวจว่าเลขที่ผู้ใช้พิมพ์อยู่ในช่วง external หรือไม่ `T134-ENVOP`"
  - "แผนกที่เลือกไว้เท่านั้นที่ขึ้นใน Select View(s) เก็บเป็นตัวอักษรเรียงกันใน `T134-PSTAT` ไม่มี Sales จึงไม่มี view ขาย"
  - "`2` คือซื้อจากภายนอกได้ ส่วน `0` ที่ช่องล่างคือผลิตเองไม่ได้"
  - "ค่าเสนอในช่อง Price control ของ Accounting 1 ถ้าติ๊ก Price ctrl mandatory ผู้ใช้จะแก้ไม่ได้"
  - "ตัวกรอง Valuation Class ที่เลือกได้ `T134-KKREF`"
```

ค่าบนจอเป็นตัวอย่างที่ใกล้ระบบมาตรฐาน และรายการ User departments แสดงแค่บางแผนก ก่อนอ้างอิงให้เปิดดูในระบบของคุณเอง

บรรทัด **Quantity/value updating** ใน tree ด้านซ้ายคือครึ่งหลังของการตั้งค่า และเป็นจุดที่ลืมบ่อยเมื่อเปิด plant ใหม่ เพราะแต่ละแถวผูกกับ valuation area

```sapgui
caption: Quantity/value updating ของ valuation area 1000 แถวเดียวกำหนดว่ารับของแล้วเกิดอะไร
tcode: OMS2
title: 'Change View "Quantity/value updating": Overview'
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: [New Entries]
body:
  - text: Dialog Structure
  - tree: ["Material types", {t: "Quantity/value updating", i: 1, n: 1}]
  - table:
      cols: [{h: Val. area, w: 9}, {h: Matl type, w: 9}, {h: Qty updating, w: 12}, {h: Value update, w: 12}, {h: Pipe.mand., w: 10}, {h: PipeAllowd, w: 10}]
      rows:
        - ["1000", ERSA, {cb: true}, {cb: true}, {cb: false}, {cb: false}]
        - ["1000", FERT, {cb: true}, {cb: true}, {cb: false}, {cb: false}]
        - ["1000", NLAG, {cb: false}, {cb: false}, {cb: false}, {cb: false}]
        - ["1000", PIPE, {cb: false}, {cb: false}, {cb: true}, {cb: false}]
        - {c: [{v: "1000", n: 2}, ROH, {cb: true}, {cb: true}, {cb: false}, {cb: false}], sel: true}
        - ["1000", {v: UNBW, n: 3}, {cb: true}, {cb: false}, {cb: false}, {cb: false}]
notes:
  - "เลือก type ก่อน แล้วดับเบิลคลิกบรรทัดนี้ (บนจอจริง tree อยู่ฝั่งซ้าย)"
  - "`T134M-BWKEY` เมื่อ valuation area = plant จะมีหนึ่งแถวต่อ plant ต่อ type"
  - "UNBW ติ๊กแค่จำนวน จึงมียอดแต่ไม่มีมูลค่า"
```

| Qty | Value | ผลเมื่อรับของเข้าคลัง | type ที่เป็นแบบนี้ |
|---|---|---|---|
| ติ๊ก | ติ๊ก | มี material document และ accounting document ยอดกับมูลค่าเพิ่ม | ROH, HALB, FERT, HAWA, VERP, ERSA, HIBE |
| ติ๊ก | ไม่ติ๊ก | มี material document ยอดเพิ่ม แต่บัญชีสินค้าคงเหลือไม่ขยับ | UNBW |
| ไม่ติ๊ก | ไม่ติ๊ก | ไม่มียอดคงเหลือ รับได้เฉพาะแบบมี account assignment | NLAG, DIEN |

กับดักของการตั้งค่านี้มีสองข้อ

- เปิด plant ใหม่แล้วไม่มีแถวของ type นั้น ผู้ใช้จะเจอ `M3 123` "Plant &: material type & not maintained here" หรือ `M3 375` "Combination of plant & and material type & does not exist"
- เปลี่ยนเครื่องหมายหลังมีสต็อกแล้ว ระบบเตือนด้วย `MM 091` "Changing the quantity/value update may cause inconsistencies" ข้อความนี้ต้องหยุดอ่าน อย่ากด Enter ผ่าน เพราะยอดกับมูลค่าที่ค้างอยู่จะไม่มีใครปรับให้

ถ้าต้องการ type ใหม่ ให้คัดลอกจาก type ที่ใกล้ที่สุด ระบบเองก็แนะนำแบบนั้นใน `MM 321` "Copy an existing material type" ถ้าระบบถามว่าจะคัดลอกรายการที่ขึ้นต่อกันด้วยไหม ให้เลือกคัดลอกทั้งหมด แถวใน Quantity/value updating จะตามมา แล้วเปิดดูอีกรอบว่าครบทุก valuation area สร้างเปล่า ๆ จาก New Entries มักลืมส่วนนี้

## Industry Sector

Industry Sector บอกว่าวัสดุนี้อยู่ในธุรกิจแบบไหน เก็บที่ `MARA-MBRSH` ค่าที่มากับระบบคือ `A` Plant engineering, `C` Chemical industry, `M` Mechanical engineering, `P` Pharmaceuticals และชุดสำหรับ retail [@help-9a7cbd53]

หน้าที่ของมันมีสองอย่าง คือร่วมกับ Material Type กำหนดว่าจอไหนขึ้นตามลำดับไหน และช่องไหนขึ้นบนจอ [@help-9a7cbd53; @help-dc14c453] ใน `T137` จะเห็นสองฟิลด์ที่ทำงานนี้คือ `T137-BBREF` (screen reference) และ `T137-FLREF` (field reference) มันไม่มีผลกับบัญชีและไม่มีผลกับ MRP

ข้อที่ต้องจำคือบันทึกแล้วเปลี่ยนไม่ได้ [@help-9a7cbd53] คำแนะนำสำหรับบริษัทที่มีธุรกิจเดียวคือใช้ค่าเดียวทั้งบริษัท บริษัทไทยแคบิเนตใช้ `M` กับทุกวัสดุ แล้วตั้งเป็นค่าเริ่มต้นที่เมนู Defaults ของ `MM01` ผู้ใช้จะได้ไม่ต้องเลือกเอง

::: case ฟิลด์หายเพราะเลือก Industry Sector ไม่เหมือนกัน
อาการ: วัสดุสองตัว type ROH เหมือนกัน ตัวหนึ่งมีช่องหนึ่งบน Purchasing อีกตัวไม่มี
สาเหตุ: ตัวหนึ่งสร้างด้วย `M` อีกตัวสร้างด้วย `C` และทีม config ตั้ง field selection ไว้ต่างกัน
วิธีดู: เทียบ `MARA-MBRSH` ของสองตัวใน `SE16N` แล้วเปิด `OMS3` ดู field reference ของแต่ละ sector
ทางแก้: แก้กติกาฟิลด์ใน `OMS9` ให้เท่ากัน เพราะเปลี่ยน sector ของวัสดุที่สร้างแล้วไม่ได้
:::

ข้อความที่เกี่ยวกับสองช่องนี้บนหน้าแรก [@ds-m3]

| ข้อความ | เกิดเมื่อ |
|---|---|
| `M3 098` Enter a material type | ปล่อย Material Type ว่างตอนสร้างใหม่ |
| `M3 104` The material type & does not exist | พิมพ์ type ผิด |
| `M3 099` Enter an industry sector | ปล่อย Industry Sector ว่าง |
| `M3 106` The industry sector & does not exist | พิมพ์ sector ผิด |
| `M3 147` No view & for industry sector ref. & and mat. type ref. & | ทีม config ตั้ง screen sequence (`OMT3B`) หรือเงื่อนไขที่เลือก sequence (`OMT3E`) ไม่ครบสำหรับคู่นี้ |
| `M3 851` No authorization for material type & | ไม่มีสิทธิ์กับ type นี้ ดูบทที่ 25 |

## เลขวัสดุ

### Internal กับ External

เลขวัสดุออกได้สองทาง External คือผู้สร้างพิมพ์เอง เหมาะกับเลขที่มีความหมาย Internal คือปล่อยว่างแล้วระบบออกเลขถัดไปให้ ระบบมาตรฐานให้หนึ่ง type (หรือกลุ่มของ type) มีช่วง internal ได้หนึ่งช่วงและ external ได้หนึ่งช่วง [@help-977cbd53] type เดียวจึงเปิดทั้งสองทางพร้อมกันได้ ถ้าผู้ใช้พิมพ์เลขก็เป็น external ถ้าปล่อยว่างก็เป็น internal

ช่วงเลขตั้งที่ `MMNR` เก็บใน `NRIV` แล้วเลขของช่วง (01, 02) ถูกเขียนกลับไปที่ `T134-NUMKI` และ `T134-NUMKE` ของ type นั้น

```sapgui
caption: MMNR ช่วงเลขสองช่วงที่บริษัทตัวอย่างใช้ หน้าตาจอต่างกันเล็กน้อยตาม release
tcode: MMNR
title: Define Material Master Number Ranges
menu: [Interval, Edit, Goto, System, Help]
apptb: [Insert Line, Groups]
body:
  - rows:
      - [{l: Number Range Object, v: Material number, w: 24, ro: true}]
  - table:
      cols: [{h: "No", w: 4}, {h: From No., w: 20}, {h: To Number, w: 20}, {h: NR Status, w: 12, r: true}, {h: Ext, w: 5}]
      rows:
        - [{v: "01", n: 1}, "000000000010000000", "000000000019999999", {v: "10000245", n: 2}, {cb: false}]
        - ["02", "A", "ZZZZZZZZZZZZZZZZZZ", "0", {cb: true, n: 3}]
notes:
  - "เลขของช่วง `NRIV-NRRANGENR` คือค่าที่ไปอยู่ใน `T134`"
  - "เลขล่าสุดที่ออกไปแล้ว `NRIV-NRLEVEL` ช่วง external เป็น 0 เสมอ"
  - "ติ๊กแล้วเป็นช่วง external `NRIV-EXTERNIND` รหัส RM-STEEL-001 ผ่านเพราะเริ่มด้วยตัวอักษรและอยู่ระหว่าง A ถึง ZZZ"
```

วัสดุตัวอย่างทั้ง 8 ตัวในเล่มนี้ใช้ช่วง 02 เพราะเป็นเลขมีความหมาย ช่วง 01 มีไว้สำหรับของจุกจิกที่สร้างบ่อยและไม่มีใครจำรหัส ผู้สร้างปล่อยช่องว่างแล้วให้ระบบไล่เลข

ข้อความที่เจอเมื่อเลขไม่เข้ากับช่วง [@ds-m3]

| ข้อความ | สาเหตุ | ทางออก |
|---|---|---|
| `M3 317` No external number assignment possible for mat. type & | type นี้ไม่มีช่วง external | ลบเลขออก ให้ระบบออกเลข |
| `M3 319` Internal number assignment is not possible for the material type & | type นี้ไม่มีช่วง internal | พิมพ์เลขเอง |
| `M3 318` Number & not defined for material type & | พิมพ์เลขนอกช่วงที่กำหนด เช่น `90001` ทั้งที่ช่วง external เริ่มที่ A | ใช้เลขตามมาตรฐาน หรือให้ทีม config ขยายช่วง |
| `M3 565` With this material type, ext. material no. must not contain only numbers | type นี้ไม่ให้เลข external ที่เป็นตัวเลขล้วน | เติมตัวอักษร |
| `M3 564` The material number contains special characters that are not allowed | มีอักขระต้องห้ามในเลข | ใช้ A-Z, 0-9 และขีดกลาง |
| `M3 320` Very few numbers left | ช่วง internal ใกล้หมด เป็นคำเตือน | แจ้งทีม config วันนี้ ไม่ใช่วันที่หมด |
| `M3 322` Assigned number & is the last available number | ใช้เลขสุดท้ายไปแล้ว ตัวถัดไปสร้างไม่ได้ | ขยาย To Number หรือเปิดช่วงใหม่ |

::: warn อย่าติ๊ก External no. assignment w/o check เพื่อแก้ปัญหาเฉพาะหน้า
ช่องนี้ปิดการตรวจช่วงเลขของทั้ง type ผู้ใช้พิมพ์อะไรก็ผ่าน รวมถึงเลขที่จะไปชนช่วง internal ในอนาคต ถ้าต้องการช่วงกว้างขึ้น ให้ขยายช่วงใน `MMNR`
:::

บางบริษัทต้องการเลขที่มีกติกามากกว่าช่วง เช่น ต่อ check digit ท้ายเลข หรือให้โปรแกรมคิดเลข internal เอง SAP เตรียม enhancement MGA00002 ไว้สำหรับงานนี้ และ MGA00003 สำหรับปรับการแสดงผลของเลขโดยที่เลขใน database ไม่เปลี่ยน [@help-977cbd53]

### เลขที่มีความหมายดีไหม

รหัสอย่าง RM-STEEL-001 อ่านง่ายและคนหน้างานชอบ ปัญหาเกิดเมื่อความหมายเปลี่ยน เช่น เริ่มซื้อโครงตู้ SF-FRAME-001 จากภายนอกแล้ว แต่รหัสยังบอกว่าเป็นของกึ่งสำเร็จรูปที่ผลิตเอง หลักที่ใช้ได้จริงคือใส่ความหมายเฉพาะสิ่งที่ไม่เปลี่ยนตลอดชีวิตของวัสดุ แล้วเอาคุณสมบัติที่เหลือไปไว้ใน Material Group, Product Hierarchy หรือ Classification ซึ่งแก้ได้ บทที่ 27 คุยเรื่องมาตรฐานชื่อและรหัสต่อ

### OMSL ความยาวและรูปแบบการแสดงผล

`OMSL` มีหนึ่งจอต่อหนึ่ง client ค่าทั้งหมดอยู่ในตาราง `TMCNV`

```sapgui
caption: OMSL ตั้งครั้งเดียวตอนเริ่มระบบ แก้ทีหลังแล้วรหัสเดิมเพี้ยน
tcode: OMSL
title: Define Output Format of Material Numbers
menu: [Table View, Edit, Goto, Utilities, System, Help]
body:
  - group: Material number conversion
    rows:
      - [{l: Material no. length, v: "18", w: 4, n: 1}]
      - [{l: Mat. no. template, v: "", w: 20, n: 2}]
      - [{cb: false, l: Lexicographical, n: 3}]
      - [{cb: false, l: Leading zeros, n: 4}]
notes:
  - "ความยาวที่ผู้ใช้พิมพ์ได้ `TMCNV-LMATNR` ใน ECC สูงสุด 18"
  - "รูปแบบแทรกอักขระตอนแสดงผล เช่น ขีดกลาง `TMCNV-MASKE`"
  - "วิธีเก็บเลขที่เป็นตัวเลขล้วน `TMCNV-LEXFLAG`"
  - "แสดงเลขศูนย์นำหน้าหรือไม่ `TMCNV-FLAG0`"
```

ช่อง Lexicographical คือช่องที่อันตรายที่สุดในจอนี้ ปกติไม่ติ๊ก รหัสที่เป็นตัวเลขล้วนจะถูกเติมศูนย์ข้างหน้าจนเต็มความยาวแล้วเก็บชิดขวา รหัสที่มีตัวอักษรเก็บชิดซ้ายตามที่พิมพ์ [@help-b0c95d1d]

| พิมพ์บนจอ | เก็บใน `MARA-MATNR` เมื่อไม่ติ๊ก | เก็บเมื่อติ๊ก (เลข external) |
|---|---|---|
| `123` | `000000000000000123` | `123` |
| `0123` | `000000000000000123` คือวัสดุเดียวกับแถวบน | `0123` คนละวัสดุ |
| `1A3` | `1A3` | `1A3` |

เปลี่ยนช่องนี้ได้เฉพาะตอนที่ยังไม่มีเลขวัสดุที่เป็นตัวเลขล้วนในระบบ ไม่อย่างนั้นระบบอ่านเลขเดิมไม่ออก [@help-b0c95d1d]

::: dev เลขศูนย์นำหน้าในโปรแกรม
domain MATNR มี conversion exit MATN1 จอ SAP GUI แปลงให้เอง แต่โปรแกรมที่อ่านจาก Excel หรือรับค่าผ่าน RFC ต้องเรียก `CONVERSION_EXIT_MATN1_INPUT` ก่อน SELECT เสมอ ไม่อย่างนั้นค่า `10000245` จะหาไม่เจอ เพราะใน database เก็บเป็น `000000000010000245`
:::

::: s4 เลขวัสดุ 40 ตัวใน S/4HANA
ฟิลด์ MATNR ใน S/4HANA รองรับ 40 ตัว แต่ค่าเริ่มต้นยังทำงานที่ 18 ตัว ต้องเปิดใช้เองที่ IMG: Cross-Application Components > General Application Functions > Field length Extension > Activate extended fields แล้วค่อยตั้งความยาวที่ Define Output Format of Material Numbers [@help-8aecfa1e]

ก่อนเปิดต้องไล่ดู interface ทุกตัว ตอนที่ยังไม่เปิด ระบบใช้ฟิลด์สั้นกับการสื่อสารภายนอกทั้งหมด [@help-8aecfa1e] หลังเปิดแล้ว BAPI และ IDoc ใช้ฟิลด์ยาวแทน ตัวอย่างที่ SAP ยกในเอกสารฝั่ง Oil & Gas คือ MATERIAL_LONG [@help-c7eddd70] ระบบปลายทางที่ยังอ่านฟิลด์เดิมอยู่จึงต้องแก้ก่อนวันเปิดใช้

ใน `OMSL` ของ S/4HANA มีปุ่ม Reindex เพิ่มมา ใช้หลัง upgrade หรือหลังใส่ BADI_MATN1 เพื่อเติมค่าให้ฟิลด์ MATNR_EXTERNAL ถ้าไม่กด การค้นหาวัสดุจาก Fiori จะได้ผลไม่ครบ [@help-191f8ceb]
:::

## Material Group และ External Material Group

Material Group (`MARA-MATKL` ยาว 9 ตัว) เป็นคนละเรื่องกับ Material Type อย่าสับสน Material Type บอกว่าระบบคุมวัสดุอย่างไร ส่วน Material Group บอกว่ามันเป็นของประเภทไหนในมุมจัดซื้อ หนึ่ง type มีได้หลายสิบกลุ่ม และหนึ่งกลุ่มมีได้หลาย type

สิ่งที่ใช้ Material Group ต่อ

- รายงานวิเคราะห์ยอดซื้อ และการกำหนด release strategy ของ PR กับ PO (บทที่ 7 และ 16)
- PO ที่ซื้อโดยไม่มีเลขวัสดุ ช่อง Material Group เป็นช่องบังคับ และเป็นตัวหา Valuation Class แทนวัสดุ เมื่อทีม config ผูกไว้ที่ `OMQW` ค่าที่ผูกอยู่ใน `T023-BKLAS` [@ds-t023]
- Info record ของสิ่งที่ซื้อโดยไม่มีเลขวัสดุ ต้องสร้างที่กลุ่มวัสดุแทน [@help-5a7fb653] และ value contract ที่ครอบทั้งกลุ่มด้วย item category `W` [@help-187fb653]
- สิทธิ์ ผ่าน authorization group ของกลุ่ม
- หน่วยน้ำหนักที่เสนอให้ Sales view ดึงจาก Material Group ก่อน ถ้ากลุ่มไม่ได้กำหนด ใช้หน่วย SI คือ kg [@help-1d15c453]

```sapgui
caption: OMSF ตั้งชื่อกลุ่มวัสดุ ช่อง DUW คือหน่วยน้ำหนักที่จะไปเสนอใน material master
tcode: OMSF
title: 'Change View "Material Groups": Overview'
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: [New Entries]
body:
  - table:
      cols: [{h: Matl Group, w: 10}, {h: Material Group Desc., w: 22}, {h: AGrp, w: 6}, {h: DUW, w: 5}, {h: Description 2 for the material group, w: 36}]
      rows:
        - [{v: FG01, n: 1}, Steel cabinets, "", KG, Finished steel cabinets]
        - [NS01, Office supplies, "", "", Office supplies expensed on receipt]
        - [NV01, Safety equipment, "", "", Safety equipment non-valuated]
        - [PK01, Packaging, "", KG, Cartons and packing material]
        - {c: [RM01, Steel sheets, {v: MRM1, n: 2}, {v: KG, n: 3}, Cold rolled steel sheets], sel: true}
        - [SF01, Welded frames, "", KG, In-house welded assemblies]
        - [SP01, Machine spares, "", KG, Bearings and machine spares]
        - [TG01, Locks and fittings, "", KG, Purchased locks and fittings]
notes:
  - "`T023-MATKL` ยาว 9 ตัว ชื่ออยู่ที่ `T023T-WGBEZ` แยกตามภาษา"
  - "Authorization group `T023-BEGRU` ใช้จำกัดคนที่แก้วัสดุในกลุ่มนี้ (`MRM1` เป็นค่าตัวอย่าง)"
  - "Default unit of weight `T023-GEWEI`"
```

External Material Group (`MARA-EXTWG` ยาว 18 ตัว ค่าอยู่ใน `TWEW`) ใช้เก็บรหัสกลุ่มขององค์กรภายนอก เช่น UNSPSC หรือรหัสกลุ่มของบริษัทวิจัยตลาด ระบบมาตรฐานไม่มีตรรกะอะไรผูกกับช่องนี้ จึงเหมาะกับการเก็บรหัสอ้างอิงโดยไม่ต้องเพิ่มฟิลด์เอง

| เกณฑ์ | Material Group | External Material Group | Product Hierarchy |
|---|---|---|---|
| เจ้าของ | จัดซื้อ | master data | ฝ่ายขาย |
| ฟิลด์ | `MARA-MATKL` | `MARA-EXTWG` | `MARA-PRDHA` |
| เป็นลำดับชั้นไหม | ไม่ | ไม่ | เป็น สูงสุด 18 ตัว |
| ผลข้างเคียงเมื่อแก้ | มีคำเตือน `M3 531` ถ้าจัดซื้อใช้วัสดุแล้ว | ไม่มี | รายงานขายเปลี่ยนกลุ่ม |

`M3 531` "You are changing material group, but material already used by purchasing" เป็นคำเตือน กดผ่านได้ แต่ PO ใบเก่ายังถือกลุ่มเดิม ตัวเลขในรายงานซื้อปีนี้กับปีที่แล้วจึงเทียบกันไม่ได้ทันที ให้เลือกวันเปลี่ยนเป็นต้นปีบัญชีถ้าทำได้

## เลือกผิดแล้วแก้อย่างไร

ถ้าจำเป็นต้องเปลี่ยน Material Type ให้ใช้ `MMAM` ระบบจะตรวจว่ามีสต็อก reservation หรือเอกสารซื้อค้างหรือไม่ ถ้ามี type ใหม่ต้องชี้บัญชีสินค้าคงเหลือเดิม และต้องมีการคุมจำนวนกับมูลค่าเหมือนกันทุก plant [@help-1cb0c453] แปลเป็นภาษาหน้างานคือ ROH เป็น HALB เปลี่ยนได้เมื่อบัญชีไม่ขยับ ส่วน UNBW เป็น HIBE ทำไม่ได้ตราบใดที่ยังมียอด ขั้นตอนเต็มอยู่ในบทที่ 13

::: check ก่อนกด Enter บนหน้าแรกของ MM01
- ตอบคำถามในแผนภาพเลือก type ได้ครบทุกข้อ โดยเฉพาะข้อ "ต้องมีมูลค่าไหม" ให้บัญชีเป็นคนตอบ
- Industry Sector ตรงกับค่าเดียวที่บริษัทใช้
- เลขวัสดุอยู่ในช่วง ไม่มีอักขระพิเศษ และค้นแล้วว่าไม่ซ้ำ
- Material Group มีอยู่จริง ไม่ใช่กลุ่ม "อื่น ๆ" ที่ทุกคนเลือกเวลาคิดไม่ออก
:::
