# MM01 ทีละขั้น

MM01 ทำงานสองอย่างด้วยหน้าจอเดียวกัน อย่างแรกคือสร้างวัสดุใหม่ อย่างที่สองคือ **extend** หรือเพิ่ม view, plant, storage location ให้วัสดุที่มีอยู่แล้ว ระบบแยกสองกรณีนี้จากช่อง Material ช่องเดียว ถ้าเลขที่ใส่มีอยู่แล้ว MM01 จะกลายเป็นการ extend ทันที

บทนี้เดินตั้งแต่เปิด T-code จนได้ข้อความ "created" โดยใช้วัตถุดิบ RM-STEEL-001 เป็นตัวอย่าง ส่วนความหมายของทุกช่องในแต่ละ view อยู่ในบทที่ 6 ถึง 11

## เตรียมอะไรก่อนพิมพ์ MM01

เอกสาร SAP ให้ตรวจสองเรื่องก่อนสร้าง คือวัสดุตัวนี้ต้องยังไม่มีในระบบ และมีวัสดุคล้ายกันให้ใช้เป็นต้นแบบหรือไม่ [@help-36528c53] ในหน้างานควรถือข้อมูลชุดนี้ไว้ในมือก่อนเปิดจอ เพราะ MM01 ไม่มีปุ่มพักงานไว้ทำต่อ

| ต้องรู้ | ใครเป็นคนตอบ | ถ้าไม่รู้แล้วเดา |
|---|---|---|
| Material Type | ทีม master data ร่วมกับบัญชี | ได้ view ผิดชุด และเปลี่ยนทีหลังยาก (บทที่ 13) |
| Base Unit of Measure | คลังกับฝ่ายผลิต | เปลี่ยนไม่ได้เมื่อมีสต็อก หรือมี PR, PO, scheduling agreement ค้างอยู่ [@help-8114c453] |
| Plant และ Storage Location ที่จะใช้ | คลัง | ต้องกลับมา extend ใหม่ |
| Material Group | จัดซื้อ | รายงานวิเคราะห์การซื้อเพี้ยน |
| Valuation Class, Price Control, ราคา | บัญชีต้นทุน | ลงบัญชีผิดตั้งแต่ใบรับของใบแรก |
| MRP Type, Procurement Type, Lead Time | วางแผน | MRP ไม่เสนอซื้อ หรือเสนอผิดวัน |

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
| `M3 364` The material already exists and will be extended | มีเลขนี้อยู่แล้ว ระบบกำลังพาไป extend | ถ้าตั้งใจสร้างใหม่ ให้ถอยออกทันที |
| `M3 310` Material type & copied from master record | Material Type ที่พิมพ์ถูกแทนด้วยของเดิม | ปกติเมื่อ extend |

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

เมื่อเดินถึงแท็บสุดท้ายระบบขึ้น `M3 360` "Last screen reached; save your data"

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
  - [save, marc, "MRP, Purch."]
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

ถ้าไม่แน่ใจว่าวัสดุตัวไหนยังขาด view ใด ใช้ `MM50` (เมนู Other > Extend material view(s)) ระบบแสดงรายการตาม maintenance status ให้เลือกแล้วเข้าไปกรอกต่อได้ทันที [@help-e914c453]

| รหัส | แผนก | รหัส | แผนก |
|---|---|---|---|
| K | Basic Data | A | Work Scheduling |
| C | Classification | L | Storage |
| V | Sales | S | Warehouse Management |
| E | Purchasing | Q | Quality Management |
| D | MRP | B | Accounting |
| P | Forecasting | G | Costing |

รหัสเหล่านี้คือสิ่งที่เห็นใน `MARA-PSTAT` และ `MARC-PSTAT` เมื่อดูตาราง ยังมี F ของ Production Resources/Tools (วัสดุ type FHMI) ส่วน X (plant stock) กับ Z (storage location stock) ระบบใส่ให้เอง [@help-b414c453]

## ตั้งค่าเริ่มต้นให้เร็วขึ้น

คนที่สร้างวัสดุวันละหลายสิบตัวควรตั้งค่าที่เมนู **Defaults** บนหน้าแรก เลือกได้สามอย่างคือ Industry sector, Views และ Organizational levels [@help-5b15c453] แต่ละจอมีช่องให้ติ๊กซ่อน dialog ได้ด้วย ถ้าติ๊กแล้ววันหนึ่งสงสัยว่าจอ Select View(s) หายไปไหน ให้กลับมาเอาเครื่องหมายออกที่เมนูเดิม

::: check ก่อนกด Save
- คำอธิบายตรงตามมาตรฐานชื่อ ไม่มีช่องว่างเกิน ไม่มีคำย่อที่คนอื่นอ่านไม่ออก
- Base Unit เป็นหน่วยที่คลังนับจริง
- Plant ในหัวแท็บตรงกับที่ตั้งใจ
- Accounting 1 มี Valuation Class และราคา พร้อม Price Unit ที่ถูกต้อง
- แท็บที่เลือกไว้ถูกเปิดดูครบ
:::
