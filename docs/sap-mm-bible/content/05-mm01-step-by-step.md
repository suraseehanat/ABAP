# MM01 ทีละขั้น

MM01 ทำงานสองอย่างด้วยหน้าจอเดียวกัน อย่างแรกคือสร้างวัสดุใหม่ อย่างที่สองคือ **extend** หรือเพิ่ม view, plant, storage location ให้วัสดุที่มีอยู่แล้ว ระบบแยกสองกรณีนี้จากช่อง Material ช่องเดียว ถ้าเลขที่ใส่มีอยู่แล้ว MM01 จะกลายเป็นการ extend ทันที

บทนี้เดินตั้งแต่เปิด T-code จนได้ข้อความ "created" โดยใช้วัตถุดิบ RM-STEEL-001 เป็นตัวอย่าง ส่วนความหมายของช่องที่ใช้ประจำในแต่ละ view อยู่ในบทที่ 6 ถึง 11 และช่องที่ใช้ไม่บ่อยรวมไว้ในภาคผนวก B ถ้าบริษัทคุณสร้างวัสดุบน Fiori ให้ดู [](#fig:fiori-create) และ [](#fig:fiori-product) คู่กันไป

## เตรียมอะไรก่อนพิมพ์ MM01

เอกสาร SAP ให้ตรวจสองเรื่องก่อนสร้าง คือวัสดุตัวนี้ต้องยังไม่มีในระบบ และมีวัสดุคล้ายกันให้ใช้เป็นต้นแบบหรือไม่ [@help-36528c53] ในหน้างานควรถือข้อมูลชุดนี้ไว้ในมือก่อนเปิดจอ เพราะ MM01 ไม่มีปุ่มพักงานไว้ทำต่อ

| ต้องรู้ | ใครเป็นคนตอบ | ถ้าไม่รู้แล้วเดา |
|---|---|---|
| Material Type | ทีม master data ร่วมกับบัญชี | ได้ view ผิดชุด และเปลี่ยนทีหลังยาก (บทที่ 13) |
| Base Unit of Measure | คลังกับฝ่ายผลิต | เปลี่ยนไม่ได้เมื่อมีสต็อก หรือมี PR, PO, scheduling agreement ค้างอยู่ [@help-8114c453] |
| Plant และ Storage Location ที่จะใช้ | คลัง | ต้องกลับมา extend ใหม่ |
| Material Group | จัดซื้อ | รายงานวิเคราะห์การซื้อเพี้ยน |
| Valuation Class, Price Control, ราคา | บัญชีต้นทุน | ลงบัญชีผิดตั้งแต่ใบรับของใบแรก |
| MRP Type, Procurement Type | วางแผน | MRP ไม่เสนอซื้อ |
| Planned Delivery Time | จัดซื้อ | MRP เสนอผิดวัน |

::: tip ค้นก่อนสร้างทุกครั้ง
เปิด `MM03` กด F4 ที่ช่อง Material แล้วค้นด้วยคำอธิบาย เช่น `*steel*1.2*` ใช้เวลาไม่ถึงนาที ถูกกว่าการตามรวมรหัสซ้ำหลังมีสต็อกสองกอง
:::

## ขั้นที่ 1 Initial Screen

พิมพ์ `MM01` ในช่องคำสั่งแล้วกด Enter หรือเดินเมนู Logistics > Materials Management > Material Master > Material > Create (General) > Immediately

```sapgui
caption: หน้าแรกของ MM01 กรอกสามช่องแล้วกด Enter
tcode: MM01
title: Create Material (Initial Screen)
menu: [Material, Edit, Goto, Defaults, System, Help]
apptb: [{t: "Select View(s)", n: 5}, "Organizational Levels", "Data"]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 20, n: 1}]
      - [{l: Industry Sector, v: "M", w: 4, f4: true, d: Mechanical Engineering, n: 2}]
      - [{l: Material Type, v: ROH, w: 6, f4: true, d: Raw materials, n: 3}]
  - group: Change Number
    rows:
      - [{l: Change Number, v: "", w: 14, f4: true}]
  - group: Copy from...
    rows:
      - [{l: Material, v: "", w: 20, f4: true, n: 4}]
status: {k: S, t: ""}
notes:
  - "**Material** ใส่เองเมื่อ Material Type ใช้เลขแบบ external ถ้าเป็น internal ให้ปล่อยว่าง ระบบออกเลขให้เมื่อเปิดจอข้อมูล เห็นเลขได้ก่อนกด Save [@help-977cbd53]"
  - "**Industry Sector** กำหนดลำดับจอและฟิลด์ที่โผล่ บันทึกแล้วเปลี่ยนไม่ได้ [@help-9a7cbd53] เก็บที่ `MARA-MBRSH`"
  - "**Material Type** กำหนด view ที่เปิดได้ ช่วงเลข และวิธีคุมสต็อก เก็บที่ `MARA-MTART`"
  - "**Copy from** ดึงค่าจากวัสดุต้นแบบมาเป็นค่าตั้งต้น"
  - "ปุ่มลัดไปเลือก view โดยไม่ต้องกด Enter"
```

ข้อความที่เจอบ่อยบนจอนี้ พร้อมข้อความจริงจาก message class M3 [@ds-m3]

| ข้อความ | แปลว่า | ทำอย่างไร |
|---|---|---|
| `M3 317` No external number assignment possible for mat. type & | พิมพ์เลขเอง แต่ Material Type นี้ให้ระบบออกเลข | ลบเลขออกแล้วกด Enter |
| `M3 319` Internal number assignment is not possible for the material type & | ปล่อยว่าง แต่ Material Type นี้ต้องใส่เลขเอง | ใส่เลขตามมาตรฐานบริษัท |
| `M3 364` The material already exists and will be extended | มีเลขนี้อยู่แล้ว ระบบกำลังพาไป extend ข้อความนี้ขึ้นตอนจอข้อมูลแรกเปิด | ถ้าตั้งใจสร้างใหม่ ให้ถอยออกทันที |
| `M3 310` Material type & copied from master record | Material Type ที่พิมพ์ถูกแทนด้วยของเดิม | ปกติเมื่อ extend ให้กด Enter ผ่าน ถ้าตั้งใจสร้างใหม่ แปลว่าเลขนี้มีคนใช้แล้ว |

## ขั้นที่ 2 Select View(s)

กด Enter แล้วระบบเปิดรายการ view ให้เลือก view หนึ่งคือข้อมูลของหนึ่งแผนก รายการนี้ถูกกำหนดจาก Material Type ใน customizing [@help-36528c53] วัตถุดิบ ROH ในระบบมาตรฐานจึงไม่มี Sales view ให้เลือก เพราะตั้งใจว่าไม่ได้ขาย [@help-dc14c453]

```sapgui
caption: เลือก view สำหรับวัตถุดิบที่ซื้อเข้า คุมสต็อก และวางแผนด้วย MRP
dialog:
  title: Select View(s)
  body:
    - table:
        cols: [{h: View, w: 40}]
        rows:
          - {c: [{v: Basic Data 1, n: 1}], sel: true}
          - {c: [Basic Data 2], sel: true}
          - [Classification]
          - {c: [{v: Purchasing, n: 2}], sel: true}
          - {c: [Purchase Order Text], sel: true}
          - {c: [{v: MRP 1, n: 3}], sel: true}
          - {c: [MRP 2], sel: true}
          - {c: [MRP 3], sel: true}
          - {c: [MRP 4], sel: true}
          - {c: [General Plant Data / Storage 1], sel: true}
          - {c: [General Plant Data / Storage 2], sel: true}
          - {c: [{v: Accounting 1, n: 4}], sel: true}
          - {c: [Accounting 2], sel: true}
          - {c: [Costing 1], sel: true}
    - row: [{cb: false, l: View selection only on request, n: 5}]
    - row: [{cb: false, l: Create views selected, n: 6}]
  buttons: [{t: Continue, ok: true}, "Organizational levels", "Data", "Default setting", {t: Cancel, cancel: true}]
notes:
  - "Basic Data เลือกทุกครั้งที่สร้างใหม่"
  - "ไม่มี Purchasing view จะขาด Purchasing Group และค่า tolerance ที่ PO ดึงไปใช้"
  - "MRP เลือกเมื่อต้องการให้ระบบวางแผน ถ้าไม่วางแผนให้ใส่ MRP Type `ND`"
  - "Accounting 1 ขาดไม่ได้เมื่อจะรับของเข้าสต็อกที่มีมูลค่า"
  - "ติ๊กแล้วจอนี้จะไม่เด้งเองอีก ต้องกดปุ่ม Select View(s) เรียก"
  - "ติ๊กแล้วระบบสร้างข้อมูลของทุก view ที่เลือก แม้คุณไม่ได้เปิดเข้าไปกรอก"
```

คลิกช่องหน้าบรรทัดเพื่อเลือก view ทีละบรรทัด ครบแล้วกด Continue เลือกเฉพาะ view ที่จะใช้จริง view ที่เลือกเกินมามักมีช่องบังคับที่ไม่มีใครรู้คำตอบ แล้วทุกคนก็ใส่ค่ามั่วเพื่อให้ผ่าน

## ขั้นที่ 3 Organizational Levels

ข้อมูลแต่ละ view เก็บคนละระดับ ระบบจึงถามต่อว่าจะบันทึกให้ plant ไหน storage location ไหน ช่องที่ขึ้นมาขึ้นกับ view ที่เพิ่งเลือก กรอกแล้วกด Continue เพื่อเข้าจอข้อมูล

```sapgui
caption: ระบุระดับองค์กรให้ตรงกับ view ที่เลือก
dialog:
  title: Organizational Levels
  body:
    - group: Organizational levels
      rows:
        - [{l: Plant, v: "1000", w: 6, f4: true, d: Rayong Plant, n: 1}]
        - [{l: Stor. Location, v: RM01, w: 6, f4: true, d: Raw materials, n: 2}]
    - group: Profiles
      rows:
        - [{l: MRP Profile, v: "", w: 6, f4: true, n: 3}]
        - [{l: Forecast Prof., v: "", w: 6, f4: true}]
    - row: [{cb: false, l: Org. levels/profiles only on request}]
  buttons: [{t: Continue, ok: true}, "Select View(s)", "Default setting", {t: Cancel, cancel: true}]
notes:
  - "Plant มีผลกับ Purchasing, MRP, Storage, Accounting และ Costing ข้อมูลของ plant 1000 ไม่ข้ามไป plant 1100 เอง"
  - "ใส่ Storage Location เพื่อสร้างแถวใน `MARD` ถ้าไม่ใส่ ฟิลด์ระดับ storage location เช่น Storage Bin จะถูกซ่อน"
  - "Profile เก็บค่า MRP ที่ใช้ซ้ำไว้เป็นชุด ค่าที่ตั้งเป็น fixed แก้บนจอไม่ได้ ค่าที่เป็น default แก้ได้"
```

พฤติกรรมของช่องระดับ storage location และของ profile เป็นไปตามเอกสาร SAP [@help-dc14c453; @help-ca14c453] ตารางนี้ใช้ดูว่า view ไหนต้องการระดับไหน [@help-b714c453]

| กลุ่ม view | Plant | Stor. Loc. | Sales Org / Distr. Channel | Warehouse No. / Storage Type | ตารางหลัก |
|---|---|---|---|---|---|
| Basic Data | ไม่ใช้ | ไม่ใช้ | ไม่ใช้ | ไม่ใช้ | `MARA`, `MAKT`, `MARM` |
| Classification | ไม่ใช้ | ไม่ใช้ | ไม่ใช้ | ไม่ใช้ | `KSSK`, `AUSP` |
| Purchasing, Purchase Order Text | ไม่บังคับ | ไม่ใช้ | ไม่ใช้ | ไม่ใช้ | `MARA`, `MARC` |
| MRP | ต้องใส่ | ไม่บังคับ | ไม่ใช้ | ไม่ใช้ | `MARC`, `MARD` |
| Work Scheduling, Quality | ต้องใส่ | ไม่ใช้ | ไม่ใช้ | ไม่ใช้ | `MARC` |
| General Plant Data / Storage | ไม่บังคับ | ใส่เมื่อต้องการ bin | ไม่ใช้ | ไม่ใช้ | `MARA`, `MARC`, `MARD` |
| Sales: Sales Org. Data | ไม่บังคับ | ไม่ใช้ | ต้องใส่ | ไม่ใช้ | `MVKE`, `MLAN` |
| Sales: General/Plant Data | ไม่บังคับ | ไม่ใช้ | ไม่บังคับ | ไม่ใช้ | `MARA`, `MARC` |
| Warehouse Management | ไม่บังคับ | ไม่ใช้ | ไม่ใช้ | ต้องใส่ Warehouse No. | `MLGN`, `MLGT` |
| Accounting, Costing | ต้องใส่ | ไม่ใช้ | ไม่ใช้ | ไม่ใช้ | `MBEW`, `MARC` |

"ไม่บังคับ" แปลว่าเข้าจอได้ แต่ช่องของระดับที่ไม่ได้ใส่จะไม่ขึ้นมาให้กรอก เช่น เปิด Purchasing โดยไม่ใส่ plant จะไม่มีช่อง Purchasing Group ตอนสร้างวัสดุใหม่จึงควรใส่ plant ทุกครั้ง

## ขั้นที่ 4 กรอกข้อมูลทีละแท็บ

จอข้อมูลเปิดที่ view แรกที่เลือก กด Enter เพื่อไป view ถัดไป ระบบเดินตามลำดับที่ตั้งไว้และข้าม view ที่ไม่ได้เลือก [@help-dc14c453] คลิกแท็บเองก็ได้ แท็บที่ไม่ได้เลือกไว้ตอนแรกก็เปิดได้ ถ้ามีสิทธิ์และ Material Type อนุญาต [@help-36528c53]

```sapgui
caption: Basic data 1 ขั้นต่ำต้องกรอกสามช่อง คือคำอธิบาย Base Unit of Measure และ Material Group
tcode: ""
title: "Create Material RM-STEEL-001 (Raw materials)"
apptb: [{t: Additional Data, n: 4}, Organizational Levels, Check Screen Data]
tabs: [Basic data 1, Basic data 2, Purchasing, Purchase order text, MRP 1]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 40, n: 1}]
  - group: General Data
    rows:
      - [{l: Base Unit of Measure, v: KG, w: 4, f4: true, d: Kilogram, n: 2}, {l: Material Group, v: RM01, w: 9, f4: true, n: 3}]
      - [{l: Old material number, v: "", w: 18}, {l: Division, v: "", w: 4, f4: true}]
      - [{l: X-plant matl status, v: "", w: 3, f4: true}, {l: Valid from, v: "", w: 10}]
  - group: Dimensions/EANs
    rows:
      - [{l: Gross Weight, v: "1.000", w: 12}, {l: Weight unit, v: KG, w: 4, f4: true}]
      - [{l: Net Weight, v: "1.000", w: 12}]
status: {k: S, t: ""}
notes:
  - "คำอธิบาย ยาวไม่เกิน 40 ตัวอักษร เก็บแยกตามภาษาที่ `MAKT-MAKTX`"
  - "หน่วยที่ระบบใช้เก็บสต็อก `MARA-MEINS`"
  - "กลุ่มวัสดุ `MARA-MATKL` ใช้วิเคราะห์การซื้อ และใช้กับสิทธิ์ได้"
  - "เปิดจอเสริม: คำอธิบายหลายภาษา หน่วยอื่น EAN และข้อความ"
```

คำอธิบายกับ Base Unit เป็นข้อมูลบังคับและใช้ร่วมกันทุกแผนก SAP แนะนำให้ตกลงกับผู้ใช้คนอื่นก่อนใส่ [@help-36528c53] Material Group ปกติก็บังคับ ปล่อยว่างจะเจอ `M3 566` "Enter a material group" ช่องไหนบังคับบ้าง บริษัทปรับได้ที่ `OMS9`

เมื่อเดินถึงแท็บสุดท้ายระบบขึ้น `M3 360` "Last screen reached; save your data" บางระบบเปิด dialog ถามว่าจะบันทึกหรือไม่ ให้ตอบ Yes [@help-1f8bc953]

::: note ค่าขั้นต่ำของ RM-STEEL-001 ที่ทำให้ซื้อ รับ และลงบัญชีได้
Basic: Description, Base Unit `KG`, Material Group `RM01` · Purchasing: Order Unit `TO`, Purchasing Group `101` · MRP: Type `PD`, Controller `001`, Lot Size `EX`, Procurement Type `F`, Planned Delivery Time 14, SchedMargin key `000`, Availability check `02` · Accounting 1: Valuation Class `3000`, Price Control `V`, Price 45.00 ต่อ 1 KG
:::

## ขั้นที่ 5 บันทึกและอ่านผล

กดไอคอน Save หรือ Ctrl+S ถ้าขาดช่องบังคับ ระบบพากลับไปที่ช่องนั้นพร้อมข้อความสีแดงที่แถบล่าง ถ้าครบจะกลับไปหน้าแรกพร้อมข้อความว่าสร้างแล้ว

```sapgui
caption: บันทึกสำเร็จ แถบล่างบอกเลขวัสดุ
tcode: ""
title: Create Material (Initial Screen)
menu: [Material, Edit, Goto, Defaults, System, Help]
apptb: ["Select View(s)", "Organizational Levels", "Data"]
body:
  - rows:
      - [{l: Material, v: "", w: 20}]
      - [{l: Industry Sector, v: "M", w: 4, f4: true, d: Mechanical Engineering}]
      - [{l: Material Type, v: ROH, w: 6, f4: true, d: Raw materials}]
status: {k: S, t: Material RM-STEEL-001 created, n: 1}
notes:
  - "ถ้าใช้เลขแบบ internal ให้จดเลขจากบรรทัดนี้ ใครเปิดจอข้อมูลแล้วออกโดยไม่บันทึก เลขที่ออกไปแล้วมักถูกข้าม เลขวัสดุจึงกระโดดได้"
```

การกด Save ครั้งเดียวเขียนหลายตารางพร้อมกันตาม view ที่เลือก

```flow
caption: หนึ่งครั้งที่กด Save แตกเป็นข้อมูลหลายระดับ เส้นทึบคือเขียนเสมอเมื่อมี view นั้น
nodes:
  - {id: save, at: [0, 1], t: "กด Save ใน MM01", s: "RM-STEEL-001", k: sap}
  - {id: mara, at: [1, 0], t: MARA, s: ทั้ง client, fields: ["*MATNR", "MTART = ROH", "MEINS = KG"]}
  - {id: marc, at: [1, 1], t: MARC, s: ระดับ plant, fields: ["*MATNR", "*WERKS = 1000", "DISMM = PD"]}
  - {id: mbew, at: [1, 2], t: MBEW, s: ระดับ valuation area, fields: ["*MATNR", "*BWKEY = 1000", "BKLAS = 3000"]}
  - {id: makt, at: [2, 0], t: MAKT, s: ต่อภาษา, fields: ["*MATNR", "*SPRAS = EN", "MAKTX"]}
  - {id: mard, at: [2, 1], t: MARD, s: ระดับ storage loc., fields: ["*MATNR", "*WERKS", "*LGORT = RM01"]}
  - {id: cd, at: [2, 2], t: CDHDR / CDPOS, s: change document, fields: ["OBJECTCLAS = MATERIAL", "TCODE = MM01"]}
edges:
  - [save, mara, Basic]
  - [save, marc, "MRP, จัดซื้อ"]
  - [save, mbew, Accounting]
  - [mara, makt]
  - [marc, mard]
  - [mbew, cd, "", {dash: true}]
```

## Copy from: สร้างจากวัสดุต้นแบบ

ใส่วัสดุต้นแบบในช่อง Copy from แล้วจอ Organizational Levels จะมีสองคอลัมน์ ฝั่งซ้ายคือระดับของวัสดุใหม่ ฝั่งขวาคือระดับของต้นแบบ ถ้าไม่กรอกฝั่งขวา ระบบคัดลอกให้เฉพาะข้อมูลระดับ client [@help-36528c53] นี่คือเหตุผลที่หลายคนบ่นว่า copy แล้ว MRP ไม่ตามมา

```sapgui
caption: ต้องกรอก plant ของต้นแบบด้วย ไม่อย่างนั้นข้อมูล plant ไม่ถูกคัดลอก
dialog:
  title: Organizational Levels
  body:
    - cols2:
        - - group: Organizational levels
            rows:
              - [{l: Plant, v: "1100", w: 6, f4: true}]
              - [{l: Stor. Location, v: FG01, w: 6, f4: true}]
        - - group: Copy from
            rows:
              - [{l: Plant, v: "1000", w: 6, f4: true, hot: true, n: 1}]
              - [{l: Stor. Location, v: FG01, w: 6, f4: true}]
  buttons: [{t: Continue, ok: true}, "Select View(s)", {t: Cancel, cancel: true}]
notes:
  - "ช่องที่คนลืมบ่อยที่สุดใน MM01"
```

::: warn คัดลอกมาแล้วต้องไล่ดูทุกแท็บ
ค่าที่คัดลอกมาเป็นแค่ค่าตั้งต้น ที่ต้องเปลี่ยนเกือบทุกครั้งคือ Description, น้ำหนัก, EAN, Old material number, ราคาใน Accounting 1 และ Storage Bin
:::

## Extend: เพิ่ม plant หรือ view ให้วัสดุเดิม

สมมติ RM-STEEL-001 มีที่ plant 1000 แล้ว และต้องการใช้ที่ plant 1100 ด้วย ให้เปิด MM01 (ไม่ใช่ MM02) ใส่เลขเดิม ไม่ต้องใส่ Industry Sector กับ Material Type เพราะระบบดึงจากข้อมูลเดิม [@help-e614c453] เลือก view ที่ต้องการเพิ่ม แล้วใส่ Plant 1100 กรอกข้อมูลและกด Save เหมือนสร้างใหม่ จากนั้นเปิด `MM03` ใส่ Plant 1100 เพื่อตรวจว่า view ที่เพิ่มมีข้อมูลครบ

ข้อมูลร่วมที่คนอื่นกรอกไว้แล้ว เช่น คำอธิบายและ Base Unit จะแสดงแต่แก้ไม่ได้จากจอนี้ [@help-e614c453] ถ้าต้องแก้ให้ไปที่ MM02

```flow
caption: เลือก T-code จากคำถามสองข้อ
nodes:
  - {id: q1, at: [0, 0], t: "มีเลขวัสดุนี้ในระบบแล้วหรือยัง", k: dec}
  - {id: new, at: [1, 0], t: "MM01 สร้างใหม่", s: "ใส่ Industry Sector + Type", k: sap}
  - {id: q2, at: [0, 1], t: "view หรือ plant ที่ต้องการมีข้อมูลแล้วหรือยัง", k: dec}
  - {id: ext, at: [1, 1], t: "MM01 extend", s: "ใส่เลขเดิม เลือก view ที่ขาด", k: sap}
  - {id: chg, at: [0, 2], t: "MM02 แก้ไข", k: doc}
edges:
  - [q1, new, ยังไม่มี]
  - [q1, q2, มีแล้ว]
  - [q2, ext, ยังไม่มี]
  - [q2, chg, มีแล้ว]
```

### ทำทีละขั้น: เหล็กแผ่นไป plant 1100

ปกติ RM-STEEL-001 มีที่ plant 1000 ที่เดียว ตัวอย่างนี้สมมติว่าคลังบางนา (plant 1100) ต้องเก็บเหล็กแผ่นไว้เองด้วย ก่อนเริ่มให้ตรวจว่า plant ปลายทางตั้งค่าไว้ครบ ตามรายการตรวจท้ายบทที่ 2 ถ้าทำบน Fiori ขั้นตอนต่างออกไป ให้ดู [](#fig:fiori-plants) ถึง [](#fig:fiori-valuation)

ตัวอย่างนี้ใส่เลขเดียวกันทั้งช่อง Material และช่อง Copy from เพื่อดึงค่าของ plant 1000 มาเป็นค่าตั้งต้น วิธีนี้ใช้กันทั่วไปในหน้างาน แต่คู่มือ SAP อธิบายช่อง Copy from ไว้เฉพาะตอนสร้างวัสดุใหม่จากวัสดุต้นแบบ [@help-36528c53] จึงควรดูในข้อ 4 ข้างล่างว่าค่ามาจริง ถ้าไม่ใส่ Copy from ก็ extend ได้เหมือนกัน แต่ต้องกรอกช่องระดับ plant เองทั้งหมด

1. เปิด `MM01` ใส่ RM-STEEL-001 ในช่อง Material และช่อง Copy from เว้น Industry Sector กับ Material Type แล้วกด Enter ระบบขึ้นข้อความ "Material type … and industry … copied from master record" เพื่อบอกว่าดึงสองค่านี้จากวัสดุเดิม ให้กด Enter อีกครั้ง [@help-e614c453; @ds-m3]
2. ที่จอ Select View(s) เลือก Purchasing, MRP 1 ถึง 4, General Plant Data / Storage 1 กับ 2, Accounting 1 และ Costing 1 แล้วกดปุ่ม Organizational levels
3. ใส่ระดับของ plant ใหม่ทางซ้าย และระดับของต้นแบบทางขวาตามรูป แล้วกด Continue

```sapgui
caption: Extend RM-STEEL-001 ไป plant 1100 โดยคัดลอกค่าจาก plant 1000 ของวัสดุตัวเดียวกัน
dialog:
  title: Organizational Levels
  body:
    - cols2:
        - - group: Organizational levels
            rows:
              - [{l: Plant, v: "1100", w: 6, f4: true, hot: true, n: 1}]
              - [{l: Stor. Location, v: FG01, w: 6, f4: true, n: 2}]
        - - group: Copy from
            rows:
              - [{l: Plant, v: "1000", w: 6, f4: true, hot: true, n: 3}]
              - [{l: Stor. Location, v: RM01, w: 6, f4: true, n: 4}]
  buttons: [{t: Continue, ok: true}, "Select View(s)", {t: Cancel, cancel: true}]
notes:
  - "Plant ปลายทาง ที่วัสดุนี้ยังไม่มีข้อมูล"
  - "ต้องเป็น storage location ที่มีอยู่ใน plant 1100 ซึ่งมีแค่ FG01 ถ้าใส่ RM01 จะเจอ `M3 103` \"Storage location & does not exist in plant &\""
  - "Plant ต้นแบบ ถ้าเว้นว่าง ค่าระดับ plant จะไม่ถูกคัดลอก"
  - "Storage location ของต้นแบบ ใช้ดึงค่าระดับนี้มา เช่น Storage Bin"
```

4. จอข้อมูลแรกเปิดพร้อมข้อความ `M3 364` "The material already exists and will be extended" ซึ่งถูกต้องสำหรับงานนี้ [@help-e614c453] กด Enter ไล่ดูทีละแท็บ แล้วแก้ค่าที่เป็นของ plant 1000 ตามตารางถัดไป ถ้าช่องระดับ plant ว่างทั้งหมด แปลว่าค่าไม่ถูกคัดลอก ให้ย้อนไปดูว่าใส่ Plant ฝั่ง Copy from แล้วหรือยัง
5. กด Save แถบล่างขึ้น "Material RM-STEEL-001 created" แม้เป็นการ extend [@help-1f8bc953]
6. เปิด `SE16N` ตาราง `MARC` ใส่เลขวัสดุกับ plant 1100 แล้วดูช่อง `MARC-PSTAT` ต้องมี E, D, L, B และ G ครบ ตัวที่หายไปคือ view ที่ยังไม่ได้สร้าง ถ้าไม่มีสิทธิ์ใช้ `SE16N` ให้เปิด `MM03` ใส่ plant 1100 แล้วไล่ดูว่าทุกแท็บที่เลือกไว้เปิดได้

ค่าที่คัดลอกมาเป็นค่าของระยอง เจ้าของข้อมูลแต่ละช่องต้องยืนยันหรือเปลี่ยนให้ตรงกับบางนา

| ช่อง | ค่าที่คัดลอกมาจาก 1000 | ค่าที่ควรใส่ให้ 1100 |
|---|---|---|
| Purchasing Group | 101 | ใช้ 101 ต่อได้ถ้าผู้ซื้อคนเดิมดูแล plant นี้ด้วย |
| MRP Controller | 001 | รหัสผู้วางแผนของ plant 1100 ซึ่งตั้งแยกจาก plant 1000 |
| Special procurement | ว่าง | ปล่อยว่างถ้าซื้อจากผู้ขาย ถ้าให้ระยองส่งมาเติม ให้ใส่รหัสที่ตั้งไว้ว่าโอนจาก plant 1000 (บทที่ 8) |
| Planned Delivery Time | 14 | 14 ถ้าซื้อจากผู้ขาย หรือจำนวนวันขนส่งถ้าโอนมาจากระยอง |
| Prod. stor. location และ Storage loc. for EP | RM01 | FG01 หรือปล่อยว่าง เพราะ plant 1100 ไม่มี RM01 |
| Storage Bin | ตำแหน่งในคลังระยอง | ตำแหน่งที่วางจริงในคลังบางนา |
| Valuation Class กับราคา | `3000` และราคาของ plant 1000 ในวันที่คัดลอก เช่น 45.00 | บัญชีเป็นคนยืนยันราคาตั้งต้นของ plant นี้ |

ตัวอย่างค่าที่กรอกเสร็จแล้วของสอง plant เทียบกันทีละช่อง ดูได้จากตารางของ FG-CABINET-001 ในบทที่ 2

### Plant ที่เป็นคลังกระจายสินค้าต้องใช้ view ไหน

Plant 1100 เก็บและส่งของอย่างเดียว ไม่ได้ผลิต จึงไม่ต้องเปิดทุก view ที่ plant 1000 มี

| View | เปิดที่ 1100 ไหม | เหตุผล |
|---|---|---|
| Purchasing, MRP 1 ถึง 4 | เปิด | ใช้เติมของเข้าคลัง ทั้งแบบซื้อและแบบโอนจาก plant 1000 |
| General Plant Data / Storage 1, 2 | เปิด | ใส่ที่เก็บและ Storage Bin ของคลังนี้ |
| Accounting 1, Costing 1 | เปิด | Plant นี้มีราคาและมูลค่าสต็อกของตัวเอง ถ้าลืม Accounting 1 การรับและการโอนของเข้าจะหยุดที่ `M7 090` (บทที่ 26) |
| Sales: General/Plant | เปิดเฉพาะของที่ส่งให้ลูกค้าจากคลังนี้ | เช่น FG-CABINET-001 ส่วนเหล็กแผ่นไม่ได้ขายจึงไม่ต้องเปิด |
| Quality, Warehouse Management | เปิดเมื่อคลังนี้ใช้ | ใช้เมื่อคลังมีการตรวจรับ หรือมี Warehouse No. ของตัวเอง |
| Work Scheduling, Production Resources/Tools | ไม่ต้อง | ไม่มีการผลิตที่นี่ |

บริษัทกำหนดได้ที่ `OMSA` ว่าแต่ละ plant เปิด view ใดได้บ้าง (บทที่ 23) ถ้าใส่ plant 1100 แล้วบางแท็บไม่ขึ้น ทั้งที่ plant 1000 มี ให้ถามทีม config เรื่องนี้ก่อน

### จะเพิ่มอะไร ใช้ T-code ไหน

```flow
caption: งานเพิ่มข้อมูลให้วัสดุเดิมแต่ละแบบ เริ่มที่ T-code ไหนและอ่านต่อที่บทใด
colW: 214
gapX: 60
nodes:
  - {id: a1, at: [0, 0], t: "Plant ใหม่", s: "เช่น คลังบางนา", k: start}
  - {id: a2, at: [1, 0], t: "MM01", s: "view ระดับ plant และ Accounting 1", k: sap}
  - {id: a3, at: [2, 0], t: "บทนี้ และบทที่ 2", k: doc}
  - {id: b1, at: [0, 1], t: "Storage location ใหม่", s: "ใน plant ที่มีข้อมูลแล้ว", k: start}
  - {id: b2, at: [1, 1], t: "MMSC", s: "ใส่ได้หลายแห่งพร้อมกัน", k: sap}
  - {id: b3, at: [2, 1], t: "บทที่ 10", k: doc}
  - {id: c1, at: [0, 2], t: "Sales Org หรือช่องทางขายใหม่", s: "เช่น ช่องทาง 20", k: start}
  - {id: c2, at: [1, 2], t: "MM01", s: "Sales: sales org. 1, 2", k: sap}
  - {id: c3, at: [2, 2], t: "บทที่ 9", k: doc}
  - {id: d1, at: [0, 3], t: "View ที่ยังขาด", s: "ใน plant ที่มีข้อมูลแล้ว", k: start}
  - {id: d2, at: [1, 3], t: "MM50 หรือ MM01", s: "เลือกเฉพาะ view ที่ขาด", k: sap}
  - {id: d3, at: [2, 3], t: "ย่อหน้าถัดไป", k: doc}
edges:
  - [a1, a2]
  - [a2, a3]
  - [b1, b2]
  - [b2, b3]
  - [c1, c2]
  - [c2, c3]
  - [d1, d2]
  - [d2, d3]
```

ถ้าไม่แน่ใจว่าวัสดุตัวไหนยังขาด view ใด ใช้ `MM50` (เมนู Other > Extend material view(s)) ระบบแสดงรายการตาม maintenance status ให้เลือกแล้วเข้าไปกรอกต่อได้ทันที [@help-e914c453] รหัส maintenance status ของแต่ละแผนกอยู่ในตารางถัดไป

## View ทั้งหมดของ MM01 และรหัสของแต่ละแผนก

ตารางนี้รวม view มาตรฐานของ MM01 ไว้ครบ ช่องรหัสคือ maintenance status ที่ `MM50` ใช้ค้น และเป็นตัวอักษรที่เห็นใน `MARA-PSTAT` กับ `MARC-PSTAT` เมื่อดูตาราง [@help-b414c453] ช่องระดับบอกว่าข้อมูลเก็บแยกตามอะไร ส่วนระดับไหนบังคับใส่ให้ดูตารางในขั้นที่ 3

| View | รหัส | ระดับ | ตารางหลัก | ใครมักกรอก | อ่านต่อ |
|---|---|---|---|---|---|
| Basic data 1, 2 | K | Client | `MARA`, `MAKT`, `MARM` | ทีม master data | บทที่ 6 |
| Classification | C | Client | `KSSK`, `AUSP` | ทีม master data | บทที่ 6 |
| Sales: sales org. 1, 2 | V | Sales Org. กับ Distr. Channel | `MVKE`, `MLAN` | ขาย | บทที่ 9 |
| Sales: General/Plant | V | Plant | `MARA`, `MARC` | ขาย, จัดส่ง | บทที่ 9 |
| Foreign trade: Export | ดู `T133A` | Plant | `MARC` | ส่งออก | บทที่ 9 |
| Sales text | V | Sales Org. กับ Distr. Channel | `STXH`, `STXL` | ขาย | บทที่ 9 |
| Purchasing | E | Plant | `MARA`, `MARC` | จัดซื้อ | บทที่ 7 |
| Foreign trade: Import | ดู `T133A` | Plant | `MARC` | จัดซื้อ, นำเข้า | บทที่ 7 |
| Purchase order text | E | Client | `STXH`, `STXL` | จัดซื้อ | บทที่ 7 |
| MRP 1 ถึง 4 | D | Plant, บางช่องราย Stor. Loc. | `MARC`, `MARD` | วางแผน | บทที่ 8 |
| Forecasting | P | Plant | `MAPR`, `PROP` | วางแผน | บทที่ 8 |
| Work scheduling | A | Plant | `MARC` | ผลิต | บทที่ 8 |
| Production resources/tools | F | Plant | `CRVM_A`, `CRFH` | ผลิต | บทที่ 8, 12 |
| General Plant Data / Storage 1, 2 | L | Plant กับ Stor. Loc. | `MARA`, `MARC`, `MARD` | คลัง | บทที่ 10 |
| Warehouse Management 1, 2 | S | Warehouse No. กับ Storage Type | `MLGN`, `MLGT` | คลัง | บทที่ 10 |
| Quality management | Q | Plant | `MARC`, `QMAT` | QC | บทที่ 10 |
| Accounting 1, 2 | B | Valuation area (ปกติคือ plant) | `MBEW` | บัญชี | บทที่ 11 |
| Costing 1, 2 | G | Plant | `MARC`, `MBEW` | บัญชีต้นทุน | บทที่ 11 |
| Plant stock | X | Plant | `MARC`, `MARD` | ดูอย่างเดียว | บทที่ 10 |
| Storage location stock | Z | Stor. Loc. | `MARD` | ดูอย่างเดียว | บทที่ 10 |

มีสี่เรื่องที่ควรรู้เพิ่มเมื่อใช้ตารางนี้

- รหัส X กับ Z ระบบใส่ให้เอง ไม่มีใครกรอก [@help-b414c453] สองแท็บนี้มีไว้ดูยอดสต็อก และเลือกได้หลังจากสร้างวัสดุแล้ว [@help-979ebe53]
- แท็บ Foreign trade ไม่มีรหัสของตัวเองในรายการของ SAP จากประสบการณ์ ระบบมาตรฐานมักให้แท็บ Export ใช้รหัส V ของฝ่ายขาย และแท็บ Import ใช้รหัส E ของจัดซื้อ ตรวจค่าในระบบของคุณได้ที่ช่อง PSTAT ในตาราง `T133A` [@help-3363506165] บน S/4HANA สองแท็บนี้ใช้ชื่อ International Trade [@help-02eb32d1] ส่วน 1605 ยังชื่อ Foreign trade เหมือนเดิม
- Purchase order text ใช้ข้อความเดียวกันทุก plant [@help-6915c453] ส่วน Sales text แยกตามช่องทางขาย [@help-2015c453]
- Production resources/tools ขึ้นให้เลือกเฉพาะวัสดุ type FHMI ในระบบมาตรฐาน [@help-8915c453]

ไม่มีวัสดุตัวไหนต้องเปิดครบทุก view ตารางต้นบทที่ 12 บอกว่า Material Type แต่ละแบบต้องมี view ใดบ้าง

::: s4 แท็บที่ S/4HANA เพิ่มให้เมื่อเปิดใช้ฟังก์ชันเสริม
| แท็บ | ใช้กับ | ข้ามได้เมื่อ |
|---|---|---|
| Advanced Planning | PP/DS ซึ่งเป็นการวางแผนผลิตแบบละเอียดถึงเครื่องและเวลา ติ๊กช่อง Advanced Planning เพื่อให้ PP/DS วางแผนวัสดุนี้ได้ [@help-14776058] | โรงงานวางแผนด้วย MRP อย่างเดียว |
| Ext. SPP Basic Data, Extended SPP | extended service parts planning คือการวางแผนอะไหล่สำหรับงานบริการหลังการขาย [@help-6708fadd] | บริษัทไม่ได้ใช้ eSPP |
| WM Execution, WM Packaging | คลังที่ใช้ EWM เช่น กำหนดชนิดของพาเลตหรือกล่องที่ใช้เก็บ [@help-0cdab7fd] | คลังไม่ได้ใช้ EWM (บทที่ 21) |

อย่าติ๊ก Advanced Planning เพื่อทดลอง เพราะตราบใดที่ยังติ๊กอยู่ MRP ปกติจะไม่วางแผนวัสดุนี้ ต้องวางแผนด้วย PP/DS แทน และจะเอาเครื่องหมายออกได้ก็ต่อเมื่อไม่มีเอกสารวางแผนของ PP/DS อ้างถึงวัสดุแล้ว [@help-fac08b40]
:::

## ตั้งค่าเริ่มต้นให้เร็วขึ้น

คนที่สร้างวัสดุวันละหลายสิบตัวควรตั้งค่าที่เมนู **Defaults** บนหน้าแรก เลือกได้สามอย่างคือ Industry sector, Views และ Organizational levels [@help-5b15c453] แต่ละจอมีช่องให้ติ๊กซ่อน dialog ได้ด้วย ถ้าติ๊กแล้ววันหนึ่งสงสัยว่าจอ Select View(s) หายไปไหน ให้กลับมาเอาเครื่องหมายออกที่เมนูเดิม

::: check ก่อนกด Save
- คำอธิบายตรงตามมาตรฐานชื่อ ไม่มีช่องว่างเกิน ไม่มีคำย่อที่คนอื่นอ่านไม่ออก
- Base Unit เป็นหน่วยที่คลังนับจริง
- Plant ในหัวแท็บตรงกับที่ตั้งใจ
- Accounting 1 มี Valuation Class และราคา พร้อม Price Unit ที่ถูกต้อง
- แท็บที่เลือกไว้ถูกเปิดดูครบ
:::
