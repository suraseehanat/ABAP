# Material Type, Industry Sector และเลขวัสดุ

สามช่องบนหน้าแรกของ `MM01` เป็นช่องที่แก้ทีหลังยากที่สุด Industry Sector เปลี่ยนไม่ได้เลยหลังบันทึก Material Type เปลี่ยนได้เฉพาะเมื่อเงื่อนไขครบ ส่วนเลขวัสดุไม่มีจอไหนให้เปลี่ยน บทนี้อธิบายว่าแต่ละช่องมีผลกับอะไร และเลือกอย่างไรให้ไม่ต้องสร้างใหม่ ถ้าตอนนี้แค่ต้องการเลือก type ให้วัสดุที่กำลังจะสร้าง ข้ามไปที่หัวข้อ "เลือก Material Type" ได้เลย

## Material Type คุมอะไรบ้าง

Material Type คือประเภทของวัสดุ วัสดุที่ระบบต้องดูแลแบบเดียวกันจะใช้ type เดียวกัน เช่น วัตถุดิบเป็น ROH ค่าที่เลือกเก็บที่ `MARA-MTART` ส่วนกติกาของแต่ละ type ทีม config (ทีมตั้งค่าระบบ) ตั้งไว้ในตาราง `T134` ว่าเปิด view ไหนได้ ใช้เลขช่วงไหน จัดซื้อได้ไหม และเมื่อรับของแล้วต้องเพิ่มจำนวนกับมูลค่าสต็อกหรือไม่ [@help-bccab853]

| Material Type กำหนดอะไร | ฟิลด์ใน customizing | เห็นผลที่ไหน |
|---|---|---|
| แผนกไหนกรอกข้อมูลได้ ซึ่งก็คือ view ที่ขึ้นให้เลือก | `T134-PSTAT` | dialog Select View(s) ใน `MM01` |
| ลำดับจอ และช่องไหนบังคับ ซ่อน หรือดูอย่างเดียว | `T134-MBREF`, `T134-FLREF` | ทุกแท็บของ material master |
| ช่วงเลข internal (ระบบออกเลขให้) และ external (ผู้ใช้พิมพ์เลขเอง) | `T134-NUMKI`, `T134-NUMKE` | ช่อง Material ใน `MM01` |
| เก็บจำนวนและมูลค่าสต็อกหรือไม่ ตั้งแยกตาม valuation area (ปกติคือ plant) | `T134M-MENGU`, `T134M-WERTU` | รับของแล้วมีสต็อกหรือไม่ มีเอกสารบัญชีหรือไม่ |
| ซื้อจากภายนอกได้ไหม ผลิตเองได้ไหม | `T134-BSEXT`, `T134-BSINT` | ช่อง Procurement Type ใน MRP 2 และตอนเปิด PO |
| เลือก Valuation Class ไหนได้บ้าง | `T134-KKREF` | F4 ที่ Valuation Class ใน Accounting 1 |
| Price Control ที่ระบบเสนอ และเปลี่ยนได้หรือไม่ | `T134-VPRSV`, `T134-KZVPR` | ช่อง Price control ใน Accounting 1 |
| Item category group ที่ระบบเสนอให้ฝ่ายขาย | `T134-VMTPO` | Sales: sales org. 2 |
| Class type และ class ที่ระบบเสนอตอนจัดกลุ่มวัสดุ | `T134-CTYPE`, `T134-CLASS` | view Classification |
| ลักษณะพิเศษ คือ สินค้าที่ลูกค้าเลือกสเปก (configurable), ของที่จ่ายผ่านท่อ (pipeline), เลขชิ้นส่วนของผู้ผลิต (manufacturer part) | `T134-KZKFG`, `T134-KZPIP`, `T134-KZMPN` | การขายแบบ configure และการเบิก pipeline |
| Authorization group หรือกลุ่มสิทธิ์ของ type | `T134-BEGRU` | การตรวจสิทธิ์ตอนสร้างและแก้ (บทที่ 25) |

`T134-BSEXT` (ซื้อจากภายนอก) และ `T134-BSINT` (ผลิตเอง) มีสามค่า คือ `0` ไม่อนุญาต `1` อนุญาตแต่ขึ้นคำเตือน และ `2` อนุญาต [@ds-t134] ถ้า type ไม่ให้ซื้อจากภายนอก แล้วมีคนใส่ Procurement Type `F` (ซื้อ) จะเจอ `M3 540` "No external procurement defined for this material" ถ้า type ให้ซื้ออย่างเดียว แล้วใส่ `E` (ผลิตเอง) จะเจอ `M3 827` "Only external procurement is defined for the material"

ช่องที่คนเข้าใจผิดบ่อยที่สุดคือ `T134-KKREF` (account category reference) ช่องนี้ไม่ได้เก็บเลขบัญชี แต่กรองว่า type นี้เลือก Valuation Class ไหนได้บ้าง ส่วน Valuation Class คือกลุ่มที่ระบบใช้หาบัญชีสต็อกอีกทอดหนึ่ง โดยดูจากตาราง `T030` (บทที่ 18) การผูกทำได้ทั้งหนึ่ง type ต่อหนึ่ง class หนึ่ง type ต่อหลาย class และหลาย type ใช้ class เดียวกัน [@help-585eb653] ถ้าใส่ class ที่ type นี้ใช้ไม่ได้ ระบบขึ้น `M3 180` "Valuation class & not allowed for material type &"

```flow
caption: จาก Material Type ช่องเดียว ระบบหาช่วงเลขวัสดุ วิธีคุมสต็อก และบัญชีได้ (เลขบัญชีเป็นตัวอย่าง)
nodes:
  - {id: mm, at: [0, 0], t: "MM01", s: "RM-STEEL-001 type ROH", k: sap}
  - {id: t134, at: [1, 0], t: T134, s: Material types, fields: ["*MTART = ROH", "PSTAT = view ที่ให้", "NUMKE = 02", "KKREF = 0001"]}
  - {id: t134m, at: [2, 0], t: T134M, s: Qty/Value update, fields: ["*BWKEY = 1000", "*MTART = ROH", "MENGU = X", "WERTU = X"]}
  - {id: gr, at: [3, 0], t: "MIGO รับของ", s: "ยอดกับมูลค่าเพิ่มทั้งคู่", k: doc}
  - {id: nriv, at: [1, 1], t: NRIV, s: ช่วงเลขวัสดุ, fields: ["*NRRANGENR = 02", "EXTERNIND = X"]}
  - {id: t025, at: [2, 1], t: T025, s: Valuation classes, fields: ["*BKLAS = 3000", "KKREF = 0001"]}
  - {id: acc, at: [3, 1], t: "บัญชี 1130100", s: "สต็อกของ class 3000", k: fi}
edges:
  - [mm, t134, MTART]
  - [t134, t134m, "+ plant"]
  - [t134m, gr]
  - [t134, nriv, เลข]
  - [t134, t025, KKREF]
  - [t025, acc, T030]
```

::: tip ดูกติกาของ type เองก่อนถามทีม config
เปิด `SE16N` ใส่ตาราง `T134M` ใส่ BWKEY = 1000 และใส่ type ที่สงสัยในช่อง MTART แล้วกด F8 ถ้า MENGU มี X แปลว่าคุมจำนวน ถ้า WERTU มี X แปลว่าคุมมูลค่า ถ้าวัสดุตัวหนึ่งรับของแล้วไม่มีเอกสารบัญชี ให้ตรวจช่อง WERTU เป็นอย่างแรก
:::

## เลือก Material Type

ตอบคำถามในแผนภาพนี้จากบนลงล่าง ตามลูกศรไปจนถึงกล่องที่เป็นชื่อ type แล้วเทียบกับตารางชนิดมาตรฐานข้างล่าง

```flow
caption: เลือก Material Type โดยตอบคำถามจากบนลงล่าง ไม่เกินห้าข้อก็ถึงคำตอบ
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

ของชิ้นเดียวที่ใช้สองทาง ให้เลือก type ที่เปิด view ได้ครบทั้งสองทาง ตัวอย่างคือ TG-LOCK-001 ใช้ประกอบตู้ FG-CABINET-001 และขายเป็นอะไหล่ให้ลูกค้าด้วย ถ้าสร้างเป็น ROH ระบบมาตรฐานจะไม่มี Sales view ให้ จึงใช้ HAWA ซึ่งมีทั้ง Purchasing และ Sales และยังใช้เป็นชิ้นส่วนใน BOM ได้ตามปกติ

### ชนิดมาตรฐานที่เจอบ่อย

ตารางนี้คือ type ที่เจอในบริษัทผลิตและซื้อขายทั่วไป ความหมายมาจากรายการมาตรฐานของ SAP [@help-9d7cbd53] ส่วนเลข Valuation Class คือค่าที่มากับระบบมาตรฐาน บริษัทคุณอาจตั้งใหม่ทั้งชุด

| Type | ชื่อบนจอ | ใช้กับ | จำนวนสต็อก | มูลค่าสต็อก | view ที่มักใช้ | Valuation Class |
|---|---|---|---|---|---|---|
| ROH | Raw materials | วัตถุดิบที่ซื้อแล้วเอามาแปรรูป ไม่ขาย | คุม | คุม | Basic, Purchasing, MRP, Storage, Accounting, Costing | 3000 |
| HALB | Semifinished products | ของกึ่งสำเร็จรูป ผลิตเองหรือซื้อก็ได้ | คุม | คุม | Basic, MRP, Work Scheduling, Storage, Accounting, Costing | 7900 |
| FERT | Finished products | สินค้าที่ผลิตเองแล้วขาย | คุม | คุม | Basic, Sales, MRP, Work Scheduling, Storage, Accounting, Costing | 7920 |
| HAWA | Trading goods | ซื้อมาแล้วขายไปโดยไม่แปรรูป | คุม | คุม | Basic, Sales, Purchasing, MRP, Storage, Accounting | 3100 |
| VERP | Packaging | กล่อง พาเลต วัสดุหีบห่อ | คุม | คุม | Basic, Purchasing, MRP, Storage, Accounting, Costing | 3050 |
| ERSA | Spare parts | อะไหล่ซ่อมเครื่องจักร | คุม | คุม | Basic, Purchasing, MRP, Storage, Accounting | 3040 |
| HIBE | Operating supplies | วัสดุโรงงานที่ใช้หมดไป เช่น น้ำมันหล่อลื่น | คุม | คุม | Basic, Purchasing, MRP, Storage, Accounting | 3030 |
| UNBW | Nonvaluated materials | ของที่อยากรู้ยอดคงเหลือ แต่ไม่ลงบัญชีสินค้าคงเหลือ | คุม | ไม่คุม | Basic, Purchasing, MRP, Storage | ไม่มี |
| NLAG | Non-stock materials | ของที่ซื้อแล้วใช้เลย ไม่เข้าคลัง | ไม่คุม | ไม่คุม | Basic, Purchasing | ไม่มี |
| DIEN | Services | งานบริการที่ซื้อหรือขายเป็นรายการ | ไม่คุม | ไม่คุม | Basic, Purchasing, Sales | ขึ้นกับบริษัท |

ตารางต่อไปคือ type ที่เจอน้อยกว่า ใช้เปิดดูเมื่อเจอในระบบแล้วไม่รู้ว่าคืออะไร

| Type | ใช้กับ | จุดสังเกต |
|---|---|---|
| KMAT | สินค้าที่ลูกค้าเลือกสเปกเอง | ช่อง Material is configurable ถูกติ๊กไว้ใน customizing แล้ว [@help-9d7cbd53] |
| PIPE | น้ำ ไฟฟ้า แก๊ส ที่ไหลเข้าเครื่องโดยตรง | ไม่ต้องวางแผน เพราะถือว่ามีให้ใช้ตลอด [@help-9d7cbd53] เบิกเมื่อไรก็เป็นหนี้ผู้ขายเมื่อนั้น โดยอ้างข้อมูลจาก pipeline info record [@help-862abb53] |
| FHMI | อุปกรณ์ช่วยผลิต เช่น jig, fixture, เครื่องมือวัด | คุมแค่จำนวน และมี view ของตัวเองชื่อ Production Resources/Tools |
| LEER | ภาชนะที่มีมัดจำ เช่น ลังและขวดเปล่า (ฝั่ง retail ใช้ LGUT) | มักผูกกับสินค้าที่บรรจุเต็มผ่าน BOM |
| HERS | เลขชิ้นส่วนของผู้ผลิต (MPN) | ใช้เมื่อวัสดุหนึ่งตัวของเรามีหลาย MPN สต็อกยังเก็บที่เลขวัสดุของเราเอง [@help-6f80b653] |
| IBAU | ชุดประกอบที่งานซ่อมใช้แบ่งเครื่องจักรเป็นส่วน ๆ เช่น เครื่องยนต์ ชุดเกียร์ | มีแค่ Basic Data กับ Classification |
| INTR | ของที่มีอยู่ชั่วคราวระหว่างสองขั้นตอนการผลิต | ไม่มีทั้ง Purchasing และ Sales |
| PROC | กระบวนการที่ผลิตครั้งเดียวได้ผลผลิตหลายตัว (co-product) | เป็นชื่อของกระบวนการ ไม่ใช่ของที่จับต้องได้ |
| PROD | product group สำหรับวางแผนรวมทั้งกลุ่ม | ใช้รวมวัสดุสมาชิกไว้ด้วยกัน ตัวเองไม่มีสต็อก |
| CONT | กล่อง KANBAN (กล่องหมุนเวียนที่ใช้เรียกเติมของ) | มีแค่ Basic Data |
| WETT | สินค้าคู่แข่ง | กรอกแค่ Basic Data ไว้ใช้วิเคราะห์ตลาด |

ความหมายในตารางนี้มาจากเอกสารชุดเดียวกัน [@help-9d7cbd53] ถ้าเจอ type อื่น เช่น CH00 หรือที่ขึ้นต้นด้วย Z แปลว่าไม่ได้มาจากรายการมาตรฐานชุดนี้ อาจมาจาก industry solution (ชุดโปรแกรมเฉพาะอุตสาหกรรม), ชุดข้อมูลตัวอย่าง หรือทีม config สร้างเอง ให้เปิดตาราง `T134T` เพื่อดูชื่อ และ `T134M` เพื่อดูว่าคุมจำนวนกับมูลค่าหรือไม่ อย่าเดาจากตัวย่อ

::: s4 บริการใน S/4HANA ใช้ SERV แทน DIEN
S/4HANA เพิ่ม type SERV สำหรับบริการ ช่องที่ไม่เกี่ยวกับบริการ เช่น Industry standard description จะแก้ไม่ได้ และไม่มีข้อมูลคลังเลย SAP แนะนำให้ใช้ SERV แทน DIEN โดยเฉพาะเมื่อใช้ lean service procurement (การซื้อบริการแบบขั้นตอนสั้น) [@help-9d7cbd53] ถ้าจะสร้าง type บริการเอง ต้องกำหนด product type group เป็น 2 (Service) [@help-bf1d6d21] วิธีกรอกอยู่ในบทที่ 12
:::

### สี่แบบที่คนเลือกผิดบ่อย

น้ำมันเครื่อง ลูกปืน ถุงมือ และปากกา ฟังดูเป็น "ของใช้" เหมือนกัน แต่ระบบคุมคนละแบบ น้ำมันเครื่องเป็น HIBE ลูกปืนเป็น ERSA ถุงมือเป็น UNBW และปากกาเป็น NLAG

| คำถาม | HIBE / ERSA | UNBW | NLAG |
|---|---|---|---|
| ดูยอดใน `MMBE` ได้ไหม | ได้ | ได้ | ไม่ได้ |
| รับของแล้วบัญชีสินค้าคงเหลือเพิ่มไหม | เพิ่ม | ไม่เพิ่ม | ไม่เพิ่ม |
| PO ต้องมี account assignment ไหม | ไม่ต้อง | ต้องมี | ต้องมี |
| ลงเป็นค่าใช้จ่ายเมื่อไร | ตอนเบิก | ตอนรับ ตาม account assignment ใน PO | ตอนรับ ตาม account assignment ใน PO |
| ต้องเบิกจากคลังไหม | ต้องเบิก | ต้องเบิก แต่ไม่มีเอกสารบัญชี | ไม่ต้อง เพราะไม่ได้เข้าคลัง |
| นับสต็อกประจำปีไหม | นับ | นับได้ | ไม่นับ เพราะไม่มีสต็อก |

Account assignment คือช่องใน PO ที่บอกว่าค่าใช้จ่ายลงที่ cost center หรือบัญชีไหน UNBW มีเรื่องที่ต้องระวังคือ แม้ PO มี account assignment ของก็ยังเข้าสต็อกที่พร้อมใช้ (unrestricted stock) ก่อนเสมอ ระบบไม่ตัดเป็นการใช้ให้ทันที คลังต้องเบิกออกอีกครั้ง [@help-cd63bd53]

## ตั้งค่า Material Type ใน OMS2

งานนี้เป็นของทีม config แต่คนทำ master data ควรอ่านจอนี้เป็น เพราะใช้ตอบได้ว่าทำไม view บางตัวไม่ขึ้นให้เลือก เข้าได้จาก `OMS2` หรือเดินเมนูตั้งค่า (IMG): Logistics - General > Material Master > Basic Settings > Material Types > Define Attributes of Material Types [@help-69f1d353]

```sapgui
caption: OMS2 รายละเอียดของ ROH กรอบ User departments คือที่มาของรายการใน Select View(s)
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
  - "กลุ่มกติกาว่าช่องไหนบังคับ ซ่อน หรือดูอย่างเดียว `T134-FLREF` ระบบใช้คู่กับ Industry Sector"
  - "ถ้าติ๊ก ระบบจะไม่ตรวจว่าเลขที่ผู้ใช้พิมพ์อยู่ในช่วง external หรือไม่ `T134-ENVOP`"
  - "เฉพาะแผนกที่ติ๊กไว้จะขึ้นใน Select View(s) ในรูปไม่ได้ติ๊ก Sales วัสดุ ROH จึงไม่มี Sales view ระบบเก็บเป็นตัวอักษรเรียงกันใน `T134-PSTAT`"
  - "`2` คือซื้อจากภายนอกได้ ส่วน `0` ที่ช่องล่างคือผลิตเองไม่ได้"
  - "ค่าที่ระบบเสนอในช่อง Price control ของ Accounting 1 ถ้าติ๊ก Price ctrl mandatory ผู้ใช้จะแก้ไม่ได้"
  - "กำหนดว่าเลือก Valuation Class ไหนได้บ้าง `T134-KKREF`"
```

ค่าบนจอเป็นตัวอย่างที่ใกล้เคียงระบบมาตรฐาน และรายการ User departments แสดงแค่บางแผนก ให้เปิดดูในระบบของคุณเองก่อนนำไปอ้างอิง

การตั้งค่ายังมีอีกครึ่งหนึ่งที่บรรทัด **Quantity/value updating** ใน tree ด้านซ้าย ตรงนี้ลืมกันบ่อยเมื่อเปิด plant ใหม่ เพราะต้องมีแถวแยกของแต่ละ valuation area

```sapgui
caption: Quantity/value updating ของ valuation area 1000 หนึ่งแถวกำหนดว่ารับของ type นั้นแล้วเกิดอะไร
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
  - "`T134M-BWKEY` คือ valuation area เมื่อเท่ากับ plant จะมีหนึ่งแถวต่อ plant ต่อ type"
  - "UNBW ติ๊กแค่ช่องจำนวน จึงมียอดแต่ไม่มีมูลค่า"
```

| Qty updating | Value update | ผลเมื่อรับของเข้าคลัง | type ที่เป็นแบบนี้ |
|---|---|---|---|
| ติ๊ก | ติ๊ก | มีทั้ง material document และเอกสารบัญชี จำนวนกับมูลค่าสต็อกเพิ่ม | ROH, HALB, FERT, HAWA, VERP, ERSA, HIBE |
| ติ๊ก | ไม่ติ๊ก | มี material document จำนวนสต็อกเพิ่ม แต่บัญชีสินค้าคงเหลือไม่เปลี่ยน | UNBW |
| ไม่ติ๊ก | ไม่ติ๊ก | ไม่มีสต็อก รับได้เฉพาะ PO ที่มี account assignment | NLAG, DIEN |

การตั้งค่านี้พลาดกันบ่อยสองเรื่อง

- เปิด plant ใหม่แล้วลืมเพิ่มแถวของ type นั้น ผู้ใช้จะเจอ `M3 123` "Plant &: material type & not maintained here" หรือ `M3 375` "Combination of plant & and material type & does not exist"
- เปลี่ยนเครื่องหมายหลังมีสต็อกแล้ว ระบบจะเตือนด้วย `MM 091` "Changing the quantity/value update may cause inconsistencies" เมื่อเจอข้อความนี้ให้หยุด อย่ากด Enter ผ่าน เพราะจำนวนกับมูลค่าที่ค้างอยู่จะไม่มีใครปรับให้

ถ้าต้องการ type ใหม่ ให้คัดลอกจาก type ที่ใกล้เคียงที่สุด ระบบก็แนะนำแบบเดียวกันใน `MM 321` "Copy an existing material type" ถ้าระบบถามว่าจะคัดลอกรายการที่ผูกอยู่ด้วยไหม ให้เลือกคัดลอกทั้งหมด แถวใน Quantity/value updating จะตามมาด้วย จากนั้นตรวจอีกรอบว่าครบทุก valuation area ถ้าสร้างเปล่าจาก New Entries มักลืมส่วนนี้

## Industry Sector

Industry Sector บอกว่าวัสดุนี้ใช้ในธุรกิจแบบไหน เก็บที่ `MARA-MBRSH` ค่าที่มากับระบบคือ `A` Plant engineering, `C` Chemical industry, `M` Mechanical engineering, `P` Pharmaceuticals และชุดสำหรับ retail [@help-9a7cbd53]

ถ้าบริษัทมีธุรกิจเดียว ให้ใช้ค่าเดียวทั้งบริษัท เพราะบันทึกแล้วเปลี่ยนไม่ได้ [@help-9a7cbd53] บริษัทไทยแคบิเนตใช้ `M` กับทุกวัสดุ และตั้งเป็นค่าเริ่มต้นที่เมนู Defaults ของ `MM01` ผู้ใช้จึงไม่ต้องเลือกเอง

ช่องนี้มีผลสองอย่าง คือกำหนดลำดับจอ และกำหนดว่าช่องไหนขึ้นบนจอ โดยใช้ร่วมกับ Material Type [@help-9a7cbd53; @help-dc14c453] สองเรื่องนี้เก็บใน `T137-BBREF` (screen reference) และ `T137-FLREF` (field reference) แต่ไม่มีผลกับบัญชีหรือ MRP

::: case ช่องหายเพราะเลือก Industry Sector ไม่เหมือนกัน
- **อาการ** วัสดุสองตัวเป็น type ROH เหมือนกัน แต่บน Purchasing ตัวหนึ่งมีช่องที่อีกตัวไม่มี
- **สาเหตุ** ตัวหนึ่งสร้างด้วย `M` อีกตัวสร้างด้วย `C` และทีม config ตั้งไว้ให้สอง sector เห็นช่องไม่เหมือนกัน
- **วิธีดู** เทียบ `MARA-MBRSH` ของสองตัวใน `SE16N` แล้วเปิด `OMS3` ดู field reference ของแต่ละ sector
- **ทางแก้** ให้ทีม config แก้กติกาช่องใน `OMS9` ให้เหมือนกัน เพราะเปลี่ยน sector ของวัสดุที่สร้างแล้วไม่ได้
:::

ข้อความบนหน้าแรกที่เกี่ยวกับ Material Type และ Industry Sector [@ds-m3]

| ข้อความ | เกิดเมื่อ | ทำอย่างไร |
|---|---|---|
| `M3 098` Enter a material type | ปล่อย Material Type ว่างตอนสร้างใหม่ | เลือก type |
| `M3 104` The material type & does not exist | พิมพ์ type ผิด | กด F4 แล้วเลือกจากรายการ |
| `M3 099` Enter an industry sector | ปล่อย Industry Sector ว่าง | เลือกค่าที่บริษัทใช้ |
| `M3 106` The industry sector & does not exist | พิมพ์ sector ผิด | กด F4 แล้วเลือกจากรายการ |
| `M3 147` No view & for industry sector ref. & and mat. type ref. & | ทีม config ตั้งลำดับจอ (`OMT3B`) หรือเงื่อนไขที่ใช้เลือกลำดับจอ (`OMT3E`) ไม่ครบสำหรับคู่นี้ | แจ้งทีม config พร้อม type และ sector ที่ใช้ |
| `M3 851` No authorization for material type & | ไม่มีสิทธิ์กับ type นี้ | ขอสิทธิ์ตามบทที่ 25 |

## เลขวัสดุ

### Internal กับ External

เลขวัสดุได้มาสองทาง แบบ **external** ผู้สร้างพิมพ์เลขเอง เหมาะกับเลขที่มีความหมาย แบบ **internal** ผู้สร้างปล่อยช่องว่าง แล้วระบบออกเลขถัดไปให้ ในระบบมาตรฐาน หนึ่ง type (หรือกลุ่มของ type) มีช่วง internal ได้หนึ่งช่วงและ external ได้หนึ่งช่วง [@help-977cbd53] type เดียวจึงเปิดทั้งสองแบบพร้อมกันได้ ถ้าไม่รู้ว่า type ของคุณใช้แบบไหน ให้ปล่อยช่องว่างแล้วกด Enter ถ้าขึ้น `M3 319` แปลว่าต้องพิมพ์เลขเอง

ทีม config ตั้งช่วงเลขที่ `MMNR` ช่วงเลขเก็บใน `NRIV` ส่วนรหัสของช่วง (01, 02) ถูกเขียนกลับไปที่ `T134-NUMKI` และ `T134-NUMKE` ของ type นั้น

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
  - "รหัสของช่วง `NRIV-NRRANGENR` คือค่าที่ไปอยู่ใน `T134`"
  - "เลขล่าสุดที่ออกไปแล้ว `NRIV-NRLEVEL` ช่วง external เป็น 0 เสมอ"
  - "ถ้าติ๊กจะเป็นช่วง external `NRIV-EXTERNIND` รหัส RM-STEEL-001 ใช้ได้เพราะเริ่มด้วยตัวอักษรและอยู่ระหว่าง A ถึง ZZZ"
```

วัสดุตัวอย่างทั้ง 8 ตัวในเล่มนี้ใช้ช่วง 02 เพราะเป็นเลขที่มีความหมาย ส่วนช่วง 01 มีไว้สำหรับของเล็กน้อยที่สร้างบ่อยและไม่มีใครต้องจำรหัส

ข้อความที่เจอเมื่อเลขไม่เข้ากับช่วง [@ds-m3]

| ข้อความ | สาเหตุ | ทางออก |
|---|---|---|
| `M3 317` No external number assignment possible for mat. type & | type นี้ไม่มีช่วง external | ลบเลขออก แล้วให้ระบบออกเลข |
| `M3 319` Internal number assignment is not possible for the material type & | type นี้ไม่มีช่วง internal | พิมพ์เลขเอง |
| `M3 318` Number & not defined for material type & | พิมพ์เลขนอกช่วงที่กำหนด เช่น `90001` ทั้งที่ช่วง external เริ่มที่ A | ใช้เลขตามมาตรฐาน หรือให้ทีม config ขยายช่วง |
| `M3 565` With this material type, ext. material no. must not contain only numbers | type นี้ไม่ให้เลข external เป็นตัวเลขล้วน | เติมตัวอักษร |
| `M3 564` The material number contains special characters that are not allowed | เลขมีอักขระที่ห้ามใช้ | ใช้ A-Z, 0-9 และขีดกลาง |
| `M3 320` Very few numbers left | ช่วง internal ใกล้หมด เป็นแค่คำเตือน | แจ้งทีม config ให้ขยายช่วงก่อนเลขหมด |
| `M3 322` Assigned number & is the last available number | ใช้เลขสุดท้ายไปแล้ว ตัวถัดไปจะสร้างไม่ได้ | ให้ทีม config ขยาย To Number หรือเปิดช่วงใหม่ |

::: warn อย่าติ๊ก External no. assignment w/o check เพื่อแก้ปัญหาเฉพาะหน้า
ช่องนี้ปิดการตรวจช่วงเลขของทั้ง type ผู้ใช้พิมพ์อะไรก็ผ่าน รวมถึงเลขที่จะไปชนกับช่วง internal ในอนาคต ถ้าต้องการช่วงกว้างขึ้น ให้ขยายช่วงใน `MMNR` แทน
:::

ถ้าบริษัทต้องการกติกาที่มากกว่าช่วงเลข เช่น ต่อ check digit (ตัวเลขตรวจสอบ) ท้ายเลข หรือให้โปรแกรมคิดเลข internal เอง SAP มี enhancement (จุดที่ให้เขียนโปรแกรมเพิ่มได้) ชื่อ MGA00002 ไว้ให้ และมี MGA00003 สำหรับปรับการแสดงผลของเลขโดยที่เลขในฐานข้อมูลไม่เปลี่ยน [@help-977cbd53]

### ควรใช้เลขที่มีความหมายไหม

รหัสอย่าง RM-STEEL-001 อ่านง่ายและคนหน้างานชอบ แต่จะมีปัญหาเมื่อความหมายเปลี่ยน เช่น บริษัทเริ่มซื้อโครงตู้ SF-FRAME-001 จากภายนอก แต่รหัสยังบอกว่าเป็นของกึ่งสำเร็จรูปที่ผลิตเอง ถ้าจะใช้เลขแบบนี้ ให้ใส่เฉพาะสิ่งที่ไม่เปลี่ยนตลอดอายุของวัสดุ แล้วเอาคุณสมบัติที่เหลือไปไว้ใน Material Group, Product Hierarchy หรือ Classification ซึ่งแก้ได้ บทที่ 27 อธิบายเรื่องมาตรฐานชื่อและรหัสต่อ

### OMSL ความยาวและรูปแบบการแสดงผล

`OMSL` กำหนดว่าเลขวัสดุยาวได้กี่ตัวและแสดงบนจออย่างไร ทีม config ตั้งค่านี้ชุดเดียวต่อหนึ่ง client และเก็บในตาราง `TMCNV`

```sapgui
caption: OMSL ตั้งครั้งเดียวตอนเริ่มใช้ระบบ ถ้าแก้ทีหลัง เลขวัสดุเดิมอาจอ่านไม่ได้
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

ช่องที่ต้องระวังที่สุดคือ Lexicographical ปกติจะไม่ติ๊ก เมื่อไม่ติ๊ก เลขวัสดุที่เป็นตัวเลขล้วนจะถูกเติมศูนย์ข้างหน้าจนเต็มความยาวก่อนเก็บ ส่วนเลขที่มีตัวอักษรเก็บชิดซ้ายตามที่พิมพ์ [@help-b0c95d1d]

| พิมพ์บนจอ | เก็บใน `MARA-MATNR` เมื่อไม่ติ๊ก | เก็บเมื่อติ๊ก (เลข external) |
|---|---|---|
| `123` | `000000000000000123` | `123` |
| `0123` | `000000000000000123` คือวัสดุเดียวกับแถวบน | `0123` ถือเป็นวัสดุคนละตัวกับ `123` |
| `1A3` | `1A3` | `1A3` |

ช่องนี้เปลี่ยนได้เฉพาะตอนที่ยังไม่มีเลขวัสดุที่เป็นตัวเลขล้วนในระบบ ไม่อย่างนั้นระบบจะอ่านเลขเดิมไม่ออก [@help-b0c95d1d]

::: dev เลขศูนย์นำหน้าในโปรแกรม
domain MATNR มี conversion exit MATN1 ซึ่งแปลงเลขระหว่างจอกับฐานข้อมูล จอ SAP GUI เรียกให้เอง แต่โปรแกรมที่อ่านจาก Excel หรือรับค่าผ่าน RFC ต้องเรียก `CONVERSION_EXIT_MATN1_INPUT` ก่อน SELECT เสมอ ไม่อย่างนั้นจะหา `10000245` ไม่เจอ เพราะในฐานข้อมูลเก็บเป็น `000000000010000245`
:::

::: s4 เลขวัสดุ 40 ตัวใน S/4HANA
ฟิลด์ MATNR ใน S/4HANA รองรับ 40 ตัว แต่ค่าเริ่มต้นยังใช้ 18 ตัว ถ้าต้องการใช้ 40 ตัว ต้องเปิดเองที่ IMG: Cross-Application Components > General Application Functions > Field length Extension > Activate extended fields แล้วค่อยตั้งความยาวที่ Define Output Format of Material Numbers [@help-8aecfa1e]

ก่อนเปิดต้องตรวจ interface (จุดรับส่งข้อมูลกับระบบอื่น) ทุกตัว ตอนที่ยังไม่เปิด ระบบใช้ฟิลด์สั้นกับการสื่อสารภายนอกทั้งหมด [@help-8aecfa1e] หลังเปิดแล้ว BAPI และ IDoc ใช้ฟิลด์ยาวแทน เช่น MATERIAL_LONG ที่ SAP ยกตัวอย่างไว้ในเอกสารฝั่ง Oil & Gas [@help-c7eddd70] ระบบปลายทางที่ยังอ่านฟิลด์เดิมอยู่จึงต้องแก้ให้เสร็จก่อนวันเปิดใช้

ใน `OMSL` ของ S/4HANA มีปุ่ม Reindex เพิ่มมา ให้กดหลัง upgrade หรือหลังใส่ BADI_MATN1 เพื่อเติมค่าให้ฟิลด์ MATNR_EXTERNAL ถ้าไม่กด การค้นหาวัสดุจาก Fiori จะได้ผลไม่ครบ [@help-191f8ceb]
:::

## Material Group และ External Material Group

Material Group (`MARA-MATKL` ยาว 9 ตัว) บอกว่าวัสดุเป็นของกลุ่มไหนในมุมของจัดซื้อ เช่น เหล็กแผ่น หรือกุญแจ ต่างจาก Material Type ที่บอกว่าระบบต้องคุมวัสดุอย่างไร วัสดุ type เดียวกันอยู่คนละกลุ่มได้ และวัสดุในกลุ่มเดียวกันเป็นคนละ type ได้

ค่าใน Material Group ถูกใช้ต่อในเรื่องเหล่านี้

- **รายงานและการอนุมัติ** ใช้วิเคราะห์ยอดซื้อ และใช้กำหนด release strategy (เส้นทางอนุมัติ) ของ PR กับ PO (บทที่ 7 และ 16)
- **PO ที่ซื้อโดยไม่มีเลขวัสดุ** ต้องกรอก Material Group และระบบใช้ค่านี้หา Valuation Class แทนวัสดุ ถ้าทีม config ผูกไว้ที่ `OMQW` ค่าที่ผูกอยู่ใน `T023-BKLAS` [@ds-t023]
- **Info record และสัญญา** ถ้าซื้อโดยไม่มีเลขวัสดุ ต้องสร้าง info record ที่ Material Group แทน [@help-5a7fb653] ส่วน value contract (สัญญาที่คุมยอดเงินรวม) ครอบทั้งกลุ่มได้ด้วย item category `W` [@help-187fb653]
- **สิทธิ์** จำกัดคนที่แก้วัสดุได้ด้วย authorization group ของกลุ่ม
- **หน่วยน้ำหนัก** Sales view เสนอหน่วยน้ำหนักจาก Material Group ก่อน ถ้ากลุ่มไม่ได้กำหนดไว้ จะใช้หน่วย SI คือ kg [@help-1d15c453]

```sapgui
caption: OMSF ตั้งชื่อกลุ่มวัสดุ ช่อง DUW คือหน่วยน้ำหนักที่ระบบจะเสนอใน material master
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
  - "รหัสกลุ่ม `T023-MATKL` ยาว 9 ตัว ชื่ออยู่ที่ `T023T-WGBEZ` แยกตามภาษา"
  - "AGrp คือ authorization group `T023-BEGRU` ใช้จำกัดคนที่แก้วัสดุในกลุ่มนี้ (`MRM1` เป็นค่าตัวอย่าง)"
  - "DUW คือ default unit of weight `T023-GEWEI`"
```

External Material Group (`MARA-EXTWG` ยาว 18 ตัว รายการค่าอยู่ใน `TWEW`) ใช้เก็บรหัสกลุ่มขององค์กรภายนอก เช่น UNSPSC หรือรหัสของบริษัทวิจัยตลาด ระบบมาตรฐานไม่ได้เอาช่องนี้ไปคำนวณหรือตัดสินอะไร จึงเหมาะกับการเก็บรหัสอ้างอิงโดยไม่ต้องเพิ่มฟิลด์เอง

| เรื่องที่เทียบ | Material Group | External Material Group | Product Hierarchy |
|---|---|---|---|
| ใครมักดูแล | จัดซื้อ | master data | ฝ่ายขาย |
| ฟิลด์ | `MARA-MATKL` | `MARA-EXTWG` | `MARA-PRDHA` |
| เป็นลำดับชั้นไหม | ไม่เป็น | ไม่เป็น | เป็น รหัสยาวสูงสุด 18 ตัว |
| ผลข้างเคียงเมื่อแก้ | ขึ้นคำเตือน `M3 531` ถ้าจัดซื้อใช้วัสดุแล้ว | ไม่มี | ยอดในรายงานขายย้ายไปอยู่กลุ่มใหม่ |

`M3 531` "You are changing material group, but material already used by purchasing" เป็นคำเตือนที่กดผ่านได้ แต่ PO ใบเก่ายังใช้กลุ่มเดิม ยอดซื้อตามกลุ่มก่อนและหลังวันเปลี่ยนจึงเทียบกันตรง ๆ ไม่ได้ ถ้าทำได้ให้เปลี่ยนตอนต้นปีบัญชี

### ไม่มีกลุ่มที่ตรง ต้องขอเพิ่มอย่างไร

Material Group กับ Purchasing Group เป็นค่าที่ตั้งใน customizing ผู้ใช้จึงพิมพ์รหัสใหม่ลงใน `MM01` เองไม่ได้ ก่อนขอให้กด F4 ที่ช่องแล้วค้นด้วยคำอธิบาย และเปิดวัสดุที่คล้ายกันใน `MM03` ดูว่าใช้รหัสอะไร โดยทั่วไปมักพบว่ามีกลุ่มเดิมที่ใช้ได้อยู่แล้ว

ตัวอย่างต่อไปนี้สมมติว่าโรงงานเริ่มซื้อสีพ่นตู้มาใช้เอง และยังไม่มีกลุ่มของสี

1. ถามเจ้าของค่าก่อนว่าควรเปิดรหัสใหม่หรือไม่ โดยทั่วไปคือหัวหน้าจัดซื้อ ส่วน Material Group ควรให้ทีม master data เห็นชอบด้วย
2. ส่งคำขอถึงทีมที่ดูแล config ของ MM ผ่านช่องทางขอเปลี่ยนระบบของบริษัท ใส่ข้อมูลให้ครบตามตารางข้างล่าง ความยาวของช่องเป็นไปตามตาราง `T023`, `T023T` และ `T024` [@ds-t023; @ds-t023t; @ds-t024]
3. ทีม config สร้าง Material Group ที่ `OMSF` หรือ Purchasing Group ที่ `OME4` ในระบบพัฒนา แล้วย้ายเข้าระบบจริง โดยทั่วไปจึงไม่ได้ใช้ในวันที่ขอ
4. เมื่อได้รับแจ้งว่าเสร็จ เปิด `MM01` กด F4 ที่ช่องนั้น ถ้าเห็นรหัสใหม่ก็กรอกและสร้างวัสดุต่อได้

| สิ่งที่ต้องส่ง | Material Group | Purchasing Group |
|---|---|---|
| รหัสที่เสนอ | ยาวไม่เกิน 9 ตัว ตามแบบของกลุ่มที่มีอยู่ เช่น PT01 | ยาวไม่เกิน 3 ตัว เช่น 103 |
| ชื่อ | ไม่เกิน 20 ตัวอักษร เช่น Paints and coatings และคำอธิบายยาวไม่เกิน 60 ตัว | ชื่อผู้ซื้อหรือชื่อทีม ไม่เกิน 18 ตัวอักษร (`T024-EKNAM`) |
| ค่าที่ผูกไปด้วย | หน่วยน้ำหนักตั้งต้น, authorization group ถ้าจำกัดคนแก้ และ Valuation Class ถ้าจะให้เปิด PO โดยไม่มีเลขวัสดุ | เบอร์โทรและแฟกซ์ของผู้ซื้อ |
| เหตุผล | รายชื่อวัสดุที่จะอยู่ในกลุ่มนี้ และกลุ่มเดิมที่ใกล้ที่สุดพร้อมเหตุผลที่ใช้ไม่ได้ | วัสดุหรือผู้ขายที่จะย้ายมาให้ผู้ซื้อคนนี้ดูแล และวันที่เริ่ม |
| ใครต้องรู้ด้วย | คนดูแลเส้นทางอนุมัติ PR กับ PO, สิทธิ์ และรายงานซื้อ ถ้าอ้าง Material Group อยู่ | คนดูแลเส้นทางอนุมัติและสิทธิ์ ถ้าอ้าง Purchasing Group อยู่ |

ถ้างานรอไม่ได้ ให้เจ้าของค่าเลือกกลุ่มที่ใกล้ที่สุดให้ใช้ไปก่อน แล้วจดรหัสวัสดุไว้กลับมาแก้ที่ `MM02` เมื่อกลุ่มใหม่พร้อม ถ้าวัสดุถูกซื้อไปแล้ว ตอนแก้ Material Group จะเจอคำเตือน `M3 531` ที่อธิบายไว้ข้างบน

## เลือกผิดแล้วแก้อย่างไร

ถ้าจำเป็นต้องเปลี่ยน Material Type ให้ใช้ `MMAM` ระบบจะตรวจว่ามีสต็อก reservation (การจองของ) หรือเอกสารซื้อค้างหรือไม่ ถ้ามีอย่างใดอย่างหนึ่ง type ใหม่ต้องใช้บัญชีสินค้าคงเหลือเดิม และต้องคุมจำนวนกับมูลค่าเหมือนเดิมในทุก plant [@help-1cb0c453] เช่น เปลี่ยน ROH เป็น HALB ได้ถ้าทั้งสองใช้บัญชีเดียวกัน แต่เปลี่ยน UNBW เป็น HIBE ไม่ได้ตราบใดที่ยังมีสต็อก เพราะ UNBW ไม่คุมมูลค่าแต่ HIBE คุม ขั้นตอนเต็มอยู่ในบทที่ 13

ส่วน Industry Sector กับเลขวัสดุไม่มีทางแก้ ต้องสร้างรหัสใหม่ แล้วเลิกใช้รหัสเดิมตามบทที่ 15

::: check ก่อนกด Enter บนหน้าแรกของ MM01
- ตอบคำถามในแผนภาพเลือก type ได้ครบ โดยให้บัญชีเป็นคนตอบข้อ "ยอดนั้นต้องมีมูลค่าในบัญชีไหม"
- Industry Sector ตรงกับค่าที่บริษัทใช้
- เลขวัสดุอยู่ในช่วง ไม่มีอักขระพิเศษ และค้นแล้วว่าไม่ซ้ำ
- Material Group มีอยู่จริงและตรงกับของ อย่าเลือกกลุ่ม "อื่น ๆ" เพียงเพราะหากลุ่มที่ตรงไม่เจอ ให้ขอเพิ่มตามขั้นตอนในบทนี้
:::
