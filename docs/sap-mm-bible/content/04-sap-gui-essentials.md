# SAP GUI ที่ต้องคล่องก่อนแตะ Material Master

คนที่ทำ Material Master ได้เร็วคือคนที่ถามระบบเป็น ช่องนี้คืออะไรกด F1 ใส่อะไรได้บ้างกด F4 ทำไมไม่ผ่านอ่านแถบล่าง สามอย่างนี้ใช้ได้กับทุกช่องของ `MM01`, `MM02`, `MM03`

ลองทำตามทุกหัวข้อด้วย `MM03` ก่อน เพราะเป็นจอดูอย่างเดียว กดผิดแค่ไหนก็ไม่กระทบข้อมูล

## ส่วนประกอบของหน้าต่าง

```sapgui
caption: จอแก้ไขวัสดุหนึ่งจอมีทุกส่วนที่ต้องรู้จัก
tcode: /oMMBE
tcodeN: 1
saveN: 2
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [{t: Additional Data, n: 3}, Organizational Levels, Check Screen Data]
tabs: [Basic data 1, Basic data 2, Purchasing, Purchase order text, MRP 1]
active: 2
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true, n: 4}, {v: Steel sheet 1.2 mm, w: 40, ro: true}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant, n: 5}]
  - group: General Data
    rows:
      - [{l: Base Unit of Measure, v: KG, w: 4, ro: true, d: Kilogram, n: 6}, {l: Order Unit, v: TO, w: 4, f4: true}]
      - [{l: Purchasing Group, v: "", w: 5, req: true, f4: true, n: 7}, {l: Material Group, v: RM01, w: 9, f4: true, n: 8}]
      - [{l: Plant-sp.matl status, v: "", w: 3, f4: true}, {l: Valid from, v: "", w: 10}]
status: {k: E, t: Fill in all required entry fields, n: 9}
notes:
  - "**Command field** พิมพ์ T-code หรือคำสั่งที่นี่ ในรูปกำลังจะเปิด MMBE ในหน้าต่างใหม่"
  - "**Standard toolbar** ไอคอนชุดเดียวกันทุกจอ แผ่นดิสก์คือ Save"
  - "**Application toolbar** ปุ่มเฉพาะของจอนี้ เปลี่ยนไปตาม T-code"
  - "หัวจอบอกว่ากำลังทำวัสดุตัวไหน"
  - "และ plant ไหน อ่านสองบรรทัดนี้ก่อนแก้ทุกครั้ง"
  - "ช่องเทา อ่านอย่างเดียว"
  - "ช่องว่างที่มีเครื่องหมายถูก คือช่องบังคับ"
  - "ปุ่มกลมท้ายช่องคือ F4 หลายช่องจะโผล่ก็ต่อเมื่อเคอร์เซอร์อยู่ในช่องนั้น"
  - "**Status bar** ข้อความตอบกลับของระบบอยู่มุมล่างซ้าย คนใหม่มักไม่มองตรงนี้"
```

| ส่วน | ใช้ทำอะไรในงานวัสดุ |
|---|---|
| Menu bar | ทางเข้าของงานที่ไม่มีปุ่ม เช่น Environment > Display Changes หรือ System > User Profile > Own Data |
| Title bar | บอกโหมด อ่านคำแรก Create, Change หรือ Display ก่อนพิมพ์อะไรลงไป |
| Tabs | หนึ่งแท็บคือหนึ่ง view ลูกศรท้ายแถวแท็บใช้เลื่อนและเปิดรายชื่อแท็บทั้งหมด |
| Status bar ขวา | บอกระบบ client และเลข session เช่น S4D (1) 100 ตัวเลขในวงเล็บคือ session ที่กำลังใช้ |

ดูชื่อระบบกับ client ก่อนกด Save ทุกครั้งที่เปิดหลายระบบพร้อมกัน คนที่ทดสอบใน quality แล้วบันทึกผิดหน้าต่างเข้า production มีทุกโครงการ บางบริษัทตั้งสีหน้าต่างของ production ให้ต่างไปเลย

::: s4 หน้าตาเปลี่ยน แต่ปุ่มลัดเดิม
SAP GUI ที่ใช้ theme ตระกูล Belize ขึ้นไปย้ายข้อมูลระบบไปมุมขวาบน ย้าย Save ไปอยู่แถบล่าง และยุบปุ่มกับเมนูหลายตัวเข้าปุ่ม More [@help-4d4283cb; @help-6039e457] ฟังก์ชันไม่หายไปไหนและปุ่มลัดบนแป้นพิมพ์ใช้ได้เหมือนเดิม ถ้าหาช่องคำสั่งไม่เจอ ให้เปิดที่ More > GUI Actions and Settings > Show OK Code Field [@help-6039e457] ภาพในเล่มนี้วาดตาม theme แบบเก่าเพราะเห็นทุกส่วนพร้อมกัน
:::

## เข้าโปรแกรมให้เร็ว

หน้าแรกหลัง logon คือ SAP Easy Access ข้างล่างคือกิ่งของเมนูที่ใช้ทั้งเล่ม

```sapgui
caption: เส้นทางของ MM01, MM02, MM03 ใน SAP menu เมื่อเปิดให้แสดงชื่อ T-code
tcode: ""
title: SAP Easy Access
menu: [Menu, Edit, Favorites, Extras, System, Help]
apptb: [Other menu, Create role, Assign Users, Documentation]
body:
  - tree:
      - {t: Favorites, n: 1}
      - {t: "MM03 - Display Material", i: 1, leaf: true}
      - {t: "MMBE - Stock Overview", i: 1, leaf: true}
      - {t: SAP menu}
      - {t: Logistics, i: 1}
      - {t: Materials Management, i: 2}
      - {t: Material Master, i: 3}
      - {t: Material, i: 4}
      - {t: Create (General), i: 5}
      - {t: "MM01 - Immediately", i: 6, leaf: true, n: 2}
      - {t: Change, i: 5}
      - {t: "MM02 - Immediately", i: 6, leaf: true}
      - {t: Display, i: 5}
      - {t: "MM03 - Display Current", i: 6, leaf: true}
status: {k: S, t: ""}
notes:
  - "ลาก T-code จากเมนูมาวางใน Favorites หรือใช้เมนู Favorites เพื่อเพิ่ม ย้าย เปลี่ยนชื่อ และจัดโฟลเดอร์"
  - "ถ้าเห็นแต่คำว่า Immediately ไม่มี MM01 นำหน้า ให้เปิด Extras > Settings > Display technical names"
```

โฟลเดอร์ Favorites จัดเองได้ ทั้งเพิ่มโฟลเดอร์ ย้าย เปลี่ยนชื่อ และลบ [@help-f63fe5ab] แนะนำให้แยกโฟลเดอร์ตามงาน เช่น ดูข้อมูล กับ แก้ข้อมูล จะได้ไม่เผลอเปิด `MM02` ตอนที่ตั้งใจแค่ดู

### คำสั่งในช่อง command field

พิมพ์ `MM02` เฉย ๆ จากหน้า Easy Access ได้ แต่ถ้าอยู่ในโปรแกรมอื่นแล้ว ต้องมี `/n` หรือ `/o` นำหน้า

| พิมพ์ | ผล | ใช้เมื่อ |
|---|---|---|
| `/nMM02` | ปิดงานที่เปิดอยู่แล้วเปิด MM02 ในหน้าต่างเดิม | เปลี่ยนงาน |
| `/oMMBE` | เปิด MMBE ใน session ใหม่ งานเดิมยังอยู่ | ดูสต็อกโดยไม่ทิ้งงานที่กรอกค้าง |
| `/n` | จบโปรแกรมปัจจุบัน | ถอยออกโดยไม่บันทึก |
| `/o` | เปิดรายการ session ทั้งหมด | หาหน้าต่างที่หลง |
| `/i` และ `/i3` | ปิด session นี้ และปิด session ที่ 3 | เก็บกวาด |
| `/nend` | ออกจากระบบ โดยถามยืนยันก่อน | เลิกงาน |
| `/nex` | ออกจากระบบทันที ไม่ถาม | เมื่อแน่ใจว่าไม่มีอะไรค้าง |

พฤติกรรมทั้งหมดในตารางตรงกับคู่มือ SAP GUI [@help-d1a51615] จุดอันตรายคือ `/n` กับ `/nex` ข้อมูลที่ยังไม่ Save หายหมด และไม่มีถังขยะให้กู้

ไม่รู้ T-code ก็พิมพ์คำค้นได้ กด Ctrl+Shift+Q หรือเปิด Enhanced Search แล้วพิมพ์บางส่วนของชื่อ เช่น `materials list` ระบบเสนอ T-code ให้ไม่เกินสิบรายการ [@help-da4df0d8] ฟังก์ชันนี้ต้องใช้กับระบบ SAP_BASIS 7.55 ขึ้นไป และ SAP GUI 8.10 เปิดไว้ให้ตั้งแต่แรก [@help-da4df0d8]

## Session และการล็อก

หน้าต่างหนึ่งคือหนึ่ง session งานวัสดุแทบทุกงานควรเปิดอย่างน้อยสอง session ตัวอย่างเช่น `MM01` ในหน้าต่างแรก และ `MM03` ของวัสดุคล้ายกันในหน้าต่างที่สองเพื่อเทียบค่า เปิด session ใหม่ได้สามทาง คือ `/o` ตามด้วย T-code, Ctrl+N หรือเมนู System > New GUI Window (รุ่นเก่าชื่อ Create Session) [@help-bf6cafb0]

จำนวนสูงสุดผู้ดูแลระบบเป็นคนตั้งที่ parameter `rdisp/max_alt_modes` ค่าตั้งต้นเดิมคือ 6 และเพิ่มเป็น 16 ตั้งแต่ ABAP release 7.55 [@help-abennews755] เปิดเกินแล้วระบบขึ้น "Maximum number of sessions reached"

::: warn ปิดหน้าต่างหนึ่งจากหลายหน้าต่าง ระบบไม่ถามให้บันทึก
คำถามว่าจะบันทึกไหมขึ้นเฉพาะตอนปิด session สุดท้าย ถ้าเปิดไว้สามหน้าต่างแล้วกดกากบาทปิดหน้าต่างที่กรอกค้างอยู่ ข้อมูลหายเงียบ ๆ [@help-bf6cafb0]
:::

ข้อมูลชุดเดียวกันมีคนแก้ได้ทีละคน และได้แค่ session เดียว [@help-bf6cafb0] เปิด `MM02` วัสดุตัวเดียวกันสองหน้าต่าง หน้าต่างหลังจะโดนล็อกด้วยชื่อของคุณเอง ระบบเก็บรายการล็อกไว้ในตารางล็อกกลาง และดูได้ด้วย `SM12` [@abap-saplock]

```sapgui
caption: เปิด MM02 แล้วโดนล็อก ชื่อผู้ถือล็อกอยู่ในข้อความ
tcode: ""
title: Change Material (Initial Screen)
apptb: ["Select View(s)", Organizational Levels, Data]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 20, f4: true, hot: true}]
  - group: Change Number
    rows:
      - [{l: Change Number, v: "", w: 14, f4: true}]
status: {k: E, t: Material RM-STEEL-001 is locked by the user MMUSER02, n: 1}
sys: "S4D (2) 100"
notes:
  - "โทรหา MMUSER02 ก่อน ถ้าเป็นชื่อตัวเอง ให้หาหน้าต่างที่เปิดค้างด้วย `/o`"
```

ข้อความบอกว่าติดชั้นไหน อ่านให้ละเอียดแล้วจะรู้ว่าต้องรอหรือเลี่ยงได้ [@ds-m3]

| ข้อความ | แปลว่า | ทำอย่างไร |
|---|---|---|
| `M3 020` Material & is locked by the user & | วัสดุทั้งตัวถูกจับ | รอ หรือขอให้เจ้าของล็อกออก |
| `M3 897` The plant data of the material & is locked by the user & (ฝั่งโพสต์สต็อกใช้ `M3 023` ความหมายเดียวกัน) | มีคนแก้ข้อมูลระดับ plant เช่น MRP | view ที่ไม่แตะข้อมูลของ plant นี้มักเปิดได้ ลองเลือกเฉพาะ view นั้น |
| `M3 024` Valuation data for material & is locked by the user & | บัญชีเปิดแก้ค้างไว้ หรือมีคนโพสต์สต็อกอยู่ คลังเจอข้อความนี้ตอนโพสต์ `MIGO` ด้วย | รอสั้น ๆ แล้วลองใหม่ |
| `M3 026` Sales data for material & is locked by the user & | ฝ่ายขายกำลังแก้ `MVKE` | แก้ view อื่นก่อน |

ถ้าเครื่องค้างหรือเน็ตหลุดตอนกำลังแก้ ล็อกอาจค้างอยู่ทั้งที่ไม่มีใครใช้ ให้ผู้ดูแลระบบตรวจที่ `SM12` และเป็นคนลบ อย่าขอสิทธิ์ลบล็อกมาทำเอง เพราะถ้าเจ้าของยังทำงานอยู่ การลบล็อกทำให้ข้อมูลสองชุดทับกันได้

## F1: ถามระบบว่าช่องนี้คืออะไร

วางเคอร์เซอร์ในช่องแล้วกด F1 ระบบเปิดคำอธิบายของช่องนั้น เนื้อหามาจากเอกสารของ data element ที่ผูกกับช่อง [@abap-fieldhelp] ใต้คำอธิบายมีปุ่ม **Technical Information** ปุ่มนี้คือสิ่งที่คนทำ master data กับคนเขียนโปรแกรมใช้คุยกันให้ตรงกัน

```sapgui
caption: Technical Information ของช่อง Material Group ใน Basic data 1 เลขจอเป็นตัวอย่าง อาจต่างไปตาม release
dialog:
  title: Technical Information
  body:
    - group: Screen Data
      rows:
        - [{l: Program Name, v: SAPLMGD1, w: 30, ro: true}]
        - [{l: Screen Number, v: "2001", w: 6, ro: true}]
    - group: Field Data
      rows:
        - [{l: Table Name, v: MARA, w: 30, ro: true, n: 1}]
        - [{l: Table Category, v: Transparent Table, w: 30, ro: true, n: 2}]
        - [{l: Field Name, v: MATKL, w: 30, ro: true, n: 3}]
        - [{l: Data Element, v: MATKL, w: 30, ro: true}]
        - [{l: Parameter ID, v: MKL, w: 20, ro: true, n: 4}]
    - group: Field Description for Batch Input
      rows:
        - [{l: Screen Field, v: MARA-MATKL, w: 30, ro: true, n: 5}]
  buttons: [{t: Continue, ok: true}, {t: Cancel, cancel: true}]
notes:
  - "ชื่อตารางหรือชื่อ structure"
  - "ดูบรรทัดนี้ก่อนเชื่อบรรทัดบน **Transparent Table** คือตารางจริง **Structure** คือที่พักข้อมูลบนจอ ไม่มีข้อมูลเก็บอยู่"
  - "ชื่อฟิลด์ ต่อกับชื่อตารางได้ `MARA-MATKL`"
  - "รหัสที่ใช้ตั้งค่าตั้งต้นใน `SU3`"
  - "ชื่อช่องบนจอ ใช้ตอนทำ batch input"
```

### เมื่อ F1 บอกชื่อ structure ไม่ใช่ตาราง

จอข้อมูลของ Material Master ส่วนใหญ่ผูกกับตารางจริง แต่จอเริ่มต้นและจอของเอกสารอื่นผูกกับ structure คนที่เอาชื่อ structure ไปเปิดใน `SE16N` จะไม่เจออะไร

| คุณกด F1 ที่ | F1 บอกว่า | ค่าจริงอยู่ที่ |
|---|---|---|
| ช่อง Plant ในจอ Organizational Levels ของ MM01 | `RMMG1-WERKS` | `MARC-WERKS` |
| ช่อง Material ในรายการของ `ME21N` | `MEPO1211-EMATN` | `EKPO-EMATN` |
| ช่อง Material ในรายการของ `MIGO` | `GOITEM-MATNR` | `MSEG-MATNR` |

วิธีหาตารางจริงมีสามทาง เรียงจากง่ายไปยาก

1. ดูชื่อฟิลด์ ชื่อมักเหมือนกัน แล้วเทียบกับตารางของ view นั้นในบทที่ 2 ถ้าเป็นข้อมูลระดับ plant ก็เริ่มที่ `MARC`
2. ในระบบทดสอบ แก้ค่าช่องนั้นหนึ่งครั้งด้วย `MM02` แล้วเปิด `MM04` ระบบบอกว่าฟิลด์ไหนเปลี่ยนจากอะไรเป็นอะไร ชื่อตารางกับฟิลด์อยู่ที่ `CDPOS-TABNAME` และ `CDPOS-FNAME`
3. ดับเบิลคลิก Data Element ใน Technical Information แล้วสั่ง Where-Used List เลือกเฉพาะ table fields

::: dev ช่องที่ไม่มีวันเจอในตาราง
บางช่องระบบคำนวณตอนแสดง เช่น ยอดรวมบนแท็บ Plant Stock ที่บวกมาจากหลาย storage location ข้อ 2 จะไม่มีอะไรให้ดูเพราะแก้เองไม่ได้ [@help-979ebe53] ให้หาจากโปรแกรมที่แสดงผล หรือใช้ CDS view ที่ SAP ปล่อยให้ใช้แทน
:::

## F4: ค้นค่าโดยไม่ต้องจำรหัส

กด F4 ที่ช่อง Material แล้วระบบไม่ได้เปิดจอค้นหาจอเดียว search help ของช่องนี้คือ `S_MAT1` ซึ่งรวมหลายวิธีค้นไว้ด้วยกัน แต่ละวิธีคือหนึ่งแท็บ [@ds-s_mat1]

| แท็บที่ใช้บ่อย | ค้นด้วย | เหมาะกับ |
|---|---|---|
| Material by description | คำอธิบาย ภาษา | หาของที่จำชื่อได้ |
| Material by material type | Material Type คำอธิบาย | หาเฉพาะวัตถุดิบ หรือเฉพาะอะไหล่ |
| Plant material by description | Plant คำอธิบาย | หาเฉพาะของที่ plant นี้เปิดใช้แล้ว |
| Material by old material number | เลขระบบเก่า | งานย้ายข้อมูล |
| Material by vendor's material number | เลขของผู้ขาย | อ่านจากใบเสนอราคา |

ปกติแท็บที่ระบบเปิดก่อนคือแท็บที่ใช้ครั้งล่าสุด ถ้าค้นแล้วไม่เจอของที่มั่นใจว่ามี ให้ดูก่อนว่าอยู่แท็บไหน แท็บ Plant material จะไม่แสดงวัสดุที่ยังไม่ได้ extend ให้ plant นั้น ซึ่งเป็นคนละเรื่องกับไม่มีในระบบ

```sapgui
caption: "ค้นด้วย `*steel*` ในแท็บ Material by description"
dialog:
  title: "Material Number (1)   2 Entries found"
  body:
    - rows:
        - [{l: Material description, v: "*STEEL*", w: 30, n: 1}]
        - [{l: Language, v: EN, w: 4}]
        - [{l: Maximum No. of Hits, v: "500", w: 6, n: 2}]
    - table:
        cols: [{h: Material description, w: 40}, {h: Language, w: 9}, {h: Material, w: 18}]
        rows:
          - {c: [{v: STEEL CABINET 2 DOORS, n: 3}, EN, FG-CABINET-001], sel: true}
          - [STEEL SHEET 1.2 MM, EN, RM-STEEL-001]
  buttons: [{t: Copy, ok: true}, {t: Cancel, cancel: true}]
notes:
  - "`*` แทนอักขระกี่ตัวก็ได้ `+` แทนหนึ่งตัว"
  - "ครบ 500 แล้วระบบหยุด ของที่หาอาจอยู่นอกรายการ ให้แคบเงื่อนไขก่อนเพิ่มตัวเลข"
  - "คำอธิบายขึ้นเป็นตัวใหญ่ล้วน เพราะ search help อ่าน `MAKT-MAKTG` ไม่ใช่ `MAKT-MAKTX`"
```

`MAKT-MAKTG` คือคำอธิบายที่ระบบแปลงเป็นตัวใหญ่ไว้ให้ค้น ค้นด้วยตัวเล็กหรือตัวใหญ่จึงได้ผลเท่ากัน แต่ช่องว่างกับเครื่องหมายต้องตรง วัสดุที่ตั้งชื่อว่า `Steel sheet 1.2mm` จะไม่ขึ้นเมื่อค้น `*1.2 mm*` นี่คือสาเหตุที่รหัสซ้ำเกิดจากช่องว่างตัวเดียว

| พิมพ์ | ได้ |
|---|---|
| `*steel*` | ทุกตัวที่มีคำว่า steel ไม่ว่าอยู่ตรงไหน |
| `steel*` | เฉพาะที่ขึ้นต้นด้วย steel ค้นเร็วกว่าเพราะไม่ต้องไล่ทั้งตาราง |
| `*steel*1.2*` | มีทั้งสองคำ เรียงตามลำดับ |
| `RM-STEEL-00+` ในช่อง Material | RM-STEEL-001, RM-STEEL-002 และตัวอื่นที่ต่างกันแค่ตัวท้าย |

ปรับจำนวนบรรทัดสูงสุดและความกว้างของรายการผลลัพธ์ให้เป็นค่าส่วนตัวได้ [@help-302d0c38] คนที่ค้นด้วยวิธีเดิมทุกวันใช้ hot key ได้ด้วย คือพิมพ์เครื่องหมายเท่ากับ ตามด้วย hot key ของ search help จุด และเงื่อนไข ลงในช่องโดยตรง ระบบข้ามจอเงื่อนไขไปที่ผลลัพธ์ ถ้าเจอรายการเดียวก็ใส่ค่าให้เลย [@help-cf21ee79]

::: tip F4 ว่างเปล่าก็มีความหมาย
F4 ที่ช่อง Storage Location แสดงเฉพาะที่เก็บของ plant ในหัวจอ ถ้าว่าง แปลว่าใส่ plant ผิด หรือ plant นั้นยังไม่ได้ตั้งที่เก็บใน customizing อย่าฝืนพิมพ์รหัสเอง
:::

## Enter, F8 และ Save ทำคนละเรื่อง

| ปุ่ม | ระบบทำอะไร | ข้อมูลลงฐานข้อมูลหรือยัง |
|---|---|---|
| Enter | ตรวจค่าบนจอ เติมชื่อเต็มหลังรหัส แล้วไปจอถัดไปถ้าผ่าน | ยัง |
| F8 | สั่งรายงานให้ทำงาน เช่น `MM60`, `MB52` | ไม่เกี่ยว รายงานแค่อ่าน |
| Ctrl+S | ตรวจทุก view แล้วเขียนลงตาราง | ลงแล้ว |

Enter ใน MM01 จึงกดได้เรื่อย ๆ เพื่อให้ระบบตรวจ จนถึง view สุดท้ายที่เลือกไว้ ตรงนั้นระบบจะขึ้นถามว่าจบแล้วบันทึกเลยไหม ถ้ายังไม่พร้อมให้ตอบ No นิสัยที่ควรมีคือกรอกรหัสหนึ่งช่องแล้วกด Enter ดูว่าคำอธิบายหลังช่องตรงกับที่คิดไหม ใส่ Purchasing Group `101` แล้วขึ้นชื่อคนอื่นแปลว่าจำรหัสผิด ซึ่งระบบไม่มีวันเตือน เพราะรหัสนั้นมีอยู่จริง

## ช่องบังคับ ช่องเทา และช่องที่หายไป

ช่องเดียวกันอาจบังคับในวัสดุหนึ่งแต่เทาในอีกวัสดุหนึ่ง ระบบตัดสินจาก Material Type, Industry Sector และระดับองค์กรที่ใส่ [@help-dc14c453] รวมกับ plant, T-code และ customizing ของบริษัท (รายละเอียดอยู่ในบทที่ 23)

| อาการ | สาเหตุที่เจอบ่อย | ตรวจอย่างไร |
|---|---|---|
| ช่องเทาทั้งจอ | อยู่ใน MM03 หรือสิทธิ์แก้ไม่ครอบคลุม view นี้ | ดูคำแรกบน title แล้วเรียก `SU53` |
| เทาเฉพาะคำอธิบายกับ Base Unit ตอน extend | เป็นข้อมูลร่วมที่แผนกอื่นกรอกแล้ว | แก้ด้วย `MM02` |
| เทาเฉพาะช่องราคาหรือยอดสต็อก | ระบบเป็นคนคำนวณ | เปลี่ยนด้วยเอกสาร ไม่ใช่ด้วย MM02 |
| ช่องที่เคยเห็นหายไป | ไม่ได้ใส่ระดับองค์กรที่ฟิลด์นั้นอยู่ | กดปุ่ม Organizational Levels แล้วใส่ให้ครบ |
| เครื่องหมายถูกในช่องที่ไม่รู้คำตอบ | เลือก view เกิน หรือ customizing บังคับ | ถามเจ้าของ view อย่าใส่ค่ามั่ว |

## อ่านข้อความของระบบให้เป็น

ทุกข้อความมีชนิดหนึ่งตัวอักษรกำกับ ชนิดเป็นตัวบอกว่าไปต่อได้หรือไม่ [@abap-messagetypes]

| ชนิด | ความหมาย | งานเดินต่อไหม | ตัวอย่างจริง |
|---|---|---|---|
| S Status | สำเร็จหรือแจ้งผล | เดินต่อ | `M3 801` Material & changed |
| I Information | แจ้งให้ทราบในหน้าต่างเล็ก | กด Enter แล้วเดินต่อ | ขึ้นกับโปรแกรมที่เรียก |
| W Warning | เตือน | กด Enter อีกครั้งเพื่อยืนยัน | ค่าผิดปกติแต่ไม่ผิดกฎ |
| E Error | ผิด ต้องแก้ | หยุดจนกว่าจะแก้ | `M3 102` Plant & does not exist |
| A Termination | โปรแกรมหยุด | งานถูกยกเลิก เริ่มใหม่ | มักเกิดจากการตั้งค่าหรือระบบ |

ข้อความเดียวกันอาจเป็น W ในระบบหนึ่งและ E ในอีกระบบ เพราะโปรแกรมและ customizing กำหนดชนิดได้ ฝั่ง inventory management มีจอให้ตั้งคือ `OMCQ` ข้อความ W จึงไม่ได้แปลว่าไม่สำคัญ คนที่กด Enter รัวคือคนที่ไม่เคยอ่านว่าระบบเตือนเรื่องราคาไปแล้ว

อ่านข้อความเต็มได้โดยคลิกที่ข้อความบนแถบล่าง หรือกดปุ่ม Help ถ้าข้อความขึ้นเป็นหน้าต่าง [@abap-messagedialog] ในหน้าต่างนั้นมีบรรทัด Message No. เช่น M3351 แยกอ่านเป็น message class M3 เลข 351 ซึ่งคือ `M3 351` Material & not maintained in plant &

::: tip แจ้งปัญหาให้ได้คำตอบในครั้งเดียว
ส่งสี่อย่าง คือเลขข้อความ T-code เลขวัสดุ และ plant ข้อความว่า "MM02, RM-STEEL-001, plant 1100, M3 351" มีข้อมูลพอให้แก้ได้ทันที ส่วนภาพถ่ายหน้าจอเอียง ๆ พร้อมคำว่าเข้าไม่ได้ ไม่มีใครช่วยได้
:::

ข้อความวิ่งหายเร็วจนอ่านไม่ทัน ตั้งใน Options ของ SAP GUI หมวด Notifications ให้ข้อความ warning หรือ error ขึ้นเป็นหน้าต่างแทนแถบล่างได้ [@help-826a42f2]

## ค่าตั้งต้นส่วนตัวใน SU3

ถ้าทำงานอยู่ plant เดียวทั้งวัน ไม่ควรต้องพิมพ์ 1000 วันละร้อยครั้ง เปิด `SU3` หรือเมนู System > User Profile > Own Data แล้วไปแท็บ Parameters ใส่ Parameter ID กับค่า ช่องที่ผูกกับ parameter นั้นจะขึ้นค่ามาให้เอง [@help-526711df]

```sapgui
caption: ค่าตั้งต้นของคนที่ดูแลวัตถุดิบ plant 1000
tcode: SU3
title: Maintain User Profile
menu: [User, Edit, Goto, System, Help]
apptb: [Password]
tabs: [Address, Defaults, Parameters]
active: 2
body:
  - rows:
      - [{l: User, v: MMUSER01, w: 14, ro: true}]
  - table:
      cols: [{h: Parameter ID, w: 16}, {h: Parameter value, w: 18}, {h: Short Description, w: 40}]
      rows:
        - [{v: WRK, n: 1}, "1000", Plant]
        - [LAG, RM01, Storage location]
        - [EKO, "1000", Purchasing organization]
        - [EKG, "101", Purchasing group]
        - [{v: MTA, n: 2}, ROH, Material type]
        - [MTP, M, Industry sector]
status: {k: S, t: ""}
notes:
  - "ค่านี้ตามไปทุกโปรแกรมที่ช่อง plant อ่าน parameter WRK ไม่ใช่แค่ MM01"
  - "ช่วยแท็บค้นหา Material by material type ด้วย เพราะ search help อ่าน MTA เป็นค่าเริ่ม"
```

ข้อมูลใน SU3 เก็บที่ `USR05-PARID` กับ `USR05-PARVA` ชื่อ parameter ที่มีทั้งหมดกด F4 ดูได้ รายการมาจากตาราง `TPARA` ตัวที่ใช้กับงานวัสดุมีดังนี้ ส่วน MAT ไม่ควรใส่ค่าไว้ ปล่อยให้ระบบจำวัสดุตัวล่าสุดเองดีกว่า

| Parameter | ช่อง | Parameter | ช่อง |
|---|---|---|---|
| MAT | Material | VKO | Sales Organization |
| WRK | Plant | VTW | Distribution Channel |
| LAG | Storage Location | SPA | Division |
| EKO | Purchasing Organization | LGN | Warehouse Number |
| EKG | Purchasing Group | LGT | Storage Type |
| MTA | Material Type | BWK | Valuation Area |
| MTP | Industry Sector | BUK | Company Code |
| MKL | Material Group | DGR | MRP Controller |

ระหว่างทำงาน ระบบใช้ช่องความจำชุดเดียวกันนี้ส่งค่าข้ามโปรแกรม พิมพ์ RM-STEEL-001 ใน MM03 แล้วเปิด `MMBE` ช่อง Material ก็มีค่ารออยู่ เพราะค่าที่ใส่ในช่องหนึ่งถูกจำไว้ใน user memory [@abap-spagpa] ไม่ใช่ทุกช่องที่อ่านหรือเขียนความจำนี้ ขึ้นกับว่าผู้พัฒนาเปิดไว้หรือไม่ ช่องที่ไม่มี Parameter ID ใน F1 เช่น Valuation Class (`MBEW-BKLAS`) ตั้งค่าตั้งต้นด้วย SU3 ไม่ได้

::: warn ค่าตั้งต้นคือที่มาของ plant ผิด
คนที่ตั้ง WRK เป็น 1000 แล้ววันหนึ่งต้องแก้ข้อมูลของ plant 1100 ด้วย MM02 มักกด Enter ผ่านจอ Organizational Levels โดยไม่ทันเห็นว่าช่อง Plant ถูกเติม 1000 ไว้แล้ว ระบบไม่เตือน เพราะข้อมูลของ 1000 มีอยู่จริง ถ้าดูแลหลาย plant ให้เว้น WRK ว่างไว้ การพิมพ์สี่ตัวเลขถูกกว่าการแก้ข้อมูลที่ลงผิด plant
:::

## เลือกหลายตัว เก็บเงื่อนไข และส่งออก Excel

หน้าเงื่อนไขของรายงานอย่าง `MM60` มีปุ่มลูกศรท้ายช่อง กดแล้วได้จอเลือกหลายค่า

```sapgui
caption: ดึงรายการวัสดุเฉพาะที่ต้องการ โดยวางจาก Excel ครั้งเดียว
dialog:
  title: Multiple Selection for Material
  body:
    - row: [{btn: "Select Single Values (3)", n: 1}, {btn: Select Ranges}, {btn: Exclude Single Values, n: 2}, {btn: Exclude Ranges}]
    - table:
        cols: [{h: Single value, w: 30}]
        rows:
          - [RM-STEEL-001]
          - [TG-LOCK-001]
          - [PK-CARTON-001]
  buttons: [{t: Copy, ok: true}, Upload from Clipboard, Delete Selection Line, {t: Cancel, cancel: true}]
notes:
  - "คัดลอกคอลัมน์รหัสจาก Excel แล้วกด Upload from Clipboard (Shift+F12) ระบบวางให้หนึ่งบรรทัดต่อหนึ่งค่า"
  - "แท็บกลุ่ม Exclude ใช้ตัดของที่ไม่เอา เช่น ทุกตัวยกเว้น NS-PEN-001"
```

เงื่อนไขที่ใช้ซ้ำให้เก็บเป็น **variant** ด้วย Save บนจอเงื่อนไข ครั้งหน้าเรียก Get Variant แทนการกรอกใหม่ ตั้งชื่อให้คนอื่นอ่านออก เช่น `RM_P1000`

ผลลัพธ์ที่เป็นตารางแบบ ALV จัดคอลัมน์ เรียง และกรองได้ แล้วเก็บเป็น **layout** ชื่อ layout ที่ขึ้นต้นด้วย `/` ทุกคนเห็นร่วมกัน ชื่อที่ขึ้นต้นด้วยตัวอักษรเป็นของส่วนตัว [@help-4d620265] ส่งออกได้จาก List > Export > Spreadsheet [@help-4d6200a8]

::: warn Excel กินเลขศูนย์ข้างหน้า
รหัสวัสดุที่เป็นตัวเลขล้วน เช่น 000000000010000123 เมื่อเปิดใน Excel จะเหลือ 10000123 หรือกลายเป็นเลขยกกำลัง ตั้งคอลัมน์เป็น Text ก่อนวางกลับเข้า SAP หรือก่อนทำไฟล์อัปโหลด
:::

ครั้งแรกที่ส่งออก ระบบถามรูปแบบไฟล์ ถ้าติ๊ก Always Use Selected Format แล้วเลือกผิด ระบบจะไม่ถามอีก รายงานที่เป็นตารางแบบ grid ให้คลิกขวาในตารางแล้วเลือก Spreadsheet ส่วนรายงานแบบ list ให้พิมพ์ `&reset_excel` ในช่องคำสั่งแล้วกด Enter หน้าต่างถามรูปแบบจะกลับมา [@help-4d6200a8]

## ปุ่มลัดที่ใช้จริง

| ปุ่ม | ทำอะไร | ปุ่ม | ทำอะไร |
|---|---|---|---|
| Ctrl+/ | ไปช่องคำสั่ง | Ctrl+S | Save |
| Enter | ตรวจและไปต่อ | F3 | Back ถอยหนึ่งจอ |
| F1 | คำอธิบายช่อง | Shift+F3 | Exit ออกจากโปรแกรม |
| F4 | ค้นค่า | F12 หรือ Esc | Cancel |
| F8 | Execute รายงาน | Ctrl+N | เปิด session ใหม่ |
| F2 | เท่ากับดับเบิลคลิก | Ctrl+Tab | ไปกรอบกลุ่มถัดไป |
| Ctrl+Y | ลากเลือกหลายช่องเพื่อคัดลอก | Alt+ลูกศรลง | ดูค่าที่เคยพิมพ์ในช่องนี้ |
| Shift+F12 | วางจาก clipboard ในจอเลือกหลายค่า | Shift+Space | เลือกทั้งแถวในตาราง |

ปุ่มระดับหน้าต่าง, Ctrl+Y และ Shift+Space มาจากคู่มือ SAP GUI for Windows [@help-fdedfbcc; @help-8a4acb58; @help-58ef6253] ส่วนปุ่ม F ตัวอื่นขึ้นกับแต่ละโปรแกรม คลิกขวาที่พื้นที่ว่างของจอเพื่อดูว่าจอนั้นผูกปุ่มไหนกับอะไรไว้

Alt+ลูกศรลงเปิดประวัติค่าที่เคยพิมพ์ [@help-a1bb15c3] ซึ่งเก็บอยู่ในเครื่องของคุณ [@help-2b6697d3] ค่าในนั้นอาจเก่าไปแล้ว เช่น วัสดุที่ตั้ง deletion flag ไปแล้วก็ยังโผล่ขึ้นมา

::: check ซ้อมมือก่อนเข้าบทที่ 5
- เปิด `MM03` แล้วค้น RM-STEEL-001 จากคำอธิบาย ไม่ใช่จากรหัส
- หาตารางกับฟิลด์ของช่อง Purchasing Group ด้วย F1 คำตอบคือ `MARC-EKGRP`
- เปิด `MMBE` ของวัสดุเดียวกันใน session ที่สองโดยไม่ปิดจอแรก
- ใส่ plant ที่ไม่มีจริงในจอ Organizational Levels แล้วอ่านเลขข้อความให้ได้ ส่วนใหญ่จะเจอ `M3 102`
- ตั้ง parameter EKG เป็น 101 แล้วดูว่าช่องไหนขึ้นค่าเองบ้าง
:::
