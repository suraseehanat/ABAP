# รูปแบบไฟล์และบล็อก

อ่านไฟล์นี้ก่อนเขียนจอหรือแผนภาพ ตัวสร้างไม่รับ key ที่ไม่รู้จักในหลายบล็อก และจะบอกบรรทัดที่ผิด

- [ไฟล์ของเล่ม](#ไฟล์ของเล่ม)
- [ข้อความ อ้างอิง และลิงก์](#ข้อความ-อ้างอิง-และลิงก์)
- [จอ SAP GUI](#จอ-sap-gui)
- [จอ Fiori](#จอ-fiori)
- [แผนภาพ](#แผนภาพ)
- [ภาพถ่ายจากระบบที่รันจริง](#ภาพถ่ายจากระบบที่รันจริง)
- [ดัชนีท้ายเล่ม](#ดัชนีท้ายเล่ม)
- [คำสั่ง](#คำสั่ง)

## ไฟล์ของเล่ม

```
content/book.yaml            ชื่อเล่ม ปก ภาค
content/NN-ชื่อ.md            หนึ่งไฟล์ต่อหนึ่งบท 00 = ก่อนเริ่ม, 01–79 = บท, 80 ขึ้นไป = ภาคผนวก A, B, ...
content/sources/NN.yaml      แหล่งอ้างอิงของบทนั้น
tools/CANON.md               ข้อมูลกลาง
tools/allow.txt              ชื่อที่คนตรวจแล้ว
tools/terms.json             ชื่อของรหัสทุกตัว สร้างด้วย make_terms.py
```

บทขึ้นต้นด้วย `# ชื่อบท` บรรทัดเดียว ใช้ `##` เป็นหัวข้อหลัก `###` เป็นหัวข้อย่อย เลขบท เลขหัวข้อ และเลขรูป ระบบใส่ให้ ห้ามพิมพ์เอง

## ข้อความ อ้างอิง และลิงก์

- รหัสทุกตัวอยู่ใน backtick: T-code `QA32`, ฟิลด์ `MARA-MTART`, ข้อความ `M3 351` ตัวตรวจอ่านเฉพาะรหัสที่อยู่ใน backtick
- ข้อความจากระบบเขียนตามจริง ในตารางเขียน `` `QE 463` You must enter ... `` ในประโยคเขียน `` `QV 116` "Usage decision for ..." `` ตัวตรวจเทียบข้อความให้ทั้งสองแบบ
  เครื่องหมาย & ในข้อความคือที่ที่ระบบใส่ค่าจริง บอกคนอ่านหนึ่งครั้งก่อนตารางแรกของบท
- `[@key]` วางหลังข้อความที่อ้าง หลายแหล่งเขียน `[@a; @b]` ประกาศ key ใน `content/sources/NN.yaml`

```
help-5cd8c353: {title: "SAP Help, Materials Management: ชื่อหน้า", url: "https://help.sap.com/docs/.../<loio>.html", via: help.sap.com}
ds-marc: {title: "ABAP Dictionary: MARC", url: "https://www.sapdatasheet.org/abap/tabl/marc.html", via: sapdatasheet.org}
```

key ของ SAP Help คือ `help-` กับ 8 ตัวแรกของ loio (ถ้าชนกันให้เพิ่มตัวอักษร) ของ sapdatasheet คือ `ds-` กับชื่อ object ตัวเล็ก หน้าเดียวกันจึงได้ key เดียวกันทุกบท

- โค้ดที่ตัดมาจากไฟล์ ใส่ชื่อไฟล์ต่อท้ายภาษา เช่น ```` ```abap app/src/zcl_x.clas.abap ```` ระบบพิมพ์ชื่อไฟล์ไว้เหนือโค้ด
- กล่อง: `::: tip หัวข้อ` ปิดด้วย `:::` ชนิดที่มีคือ tip, warn, note, s4 (จุดที่ S/4HANA ต่าง), case (ตัวอย่างเหตุการณ์), check (เช็กลิสต์), dev (มุม ABAP)
- ลิงก์ไปรูป: ใส่ `id: ชื่อ` ในบล็อกของรูป แล้วเขียน `[](#fig:ชื่อ)` จากบทไหนก็ได้ ระบบเติม "รูปที่ N-N" ให้
- ค่าใน YAML ที่มี `:` `#` `{` `[` หรือเลขที่ขึ้นต้นด้วย 0 เช่น "0010", "1000", "02.2026" ต้องครอบด้วย "..."

## จอ SAP GUI

```sapgui
caption: คำบรรยายรูป (จำเป็น)
tcode: MM01                     # ค่าในช่องคำสั่ง
title: Create Material (Initial Screen)
menu: [Material, Edit, Goto, Environment, System, Help]   # ไม่ใส่ = menu ใน book.yaml
apptb: ["Select View(s)", {t: "Organizational Levels", n: 2}]
head:                            # ช่องที่อยู่เหนือแท็บ เช่น หัวใบขาย เขียนแบบเดียวกับ body
  - rows: [[{l: Material, v: RM-1000, w: 18}]]
tabs: [Basic data 1, {t: Basic data 2, n: 4}]     # เมื่อจอมีแท็บ ไม่เกิน 6
active: 0
body:
  - rows:                                # แถวลอย
      - [{l: Material, v: RM-1000, w: 18, ro: true}, {v: "Steel plate", w: 40, n: 1}]
  - group: General Data                  # กรอบกลุ่ม ข้างในใส่ rows, table, tree, text, cols2 ได้
    rows:
      - [{l: Base Unit of Measure, v: KG, w: 4, f4: true, d: Kilogram}, {l: Material Group, req: true, w: 9, f4: true}]
      - [{cb: true, l: Batch management}, {rb: true, l: Standard price}, {btn: Details}, {t: ข้อความลอย}]
  - table: {sel: false, cols: [Plant, {h: Stock, r: true, w: 12}], rows: [["1000", "250"], {c: ["1100", {v: "0", n: 3}], sel: true}]}
  - tree: [Logistics, {t: Materials Management, i: 1}, {t: "MM01 - Create", i: 2, leaf: true}]
  - text: ข้อความบรรทัดเดียว
dialog: {title: Organizational Levels, body: [], buttons: [{t: Continue, ok: true}, {t: Cancel, cancel: true}]}
status: {k: S, t: "Material RM-1000 created"}      # k = S, W, E, I
notes: ["คำอธิบายเลข 1", "คำอธิบายเลข 2", "คำอธิบายเลข 3"]
```

- ช่อง: `l` ป้าย, `v` ค่า, `w` ความกว้างเป็นตัวอักษร, `f4` ปุ่มค้นหา, `req` ว่างแต่บังคับ, `ro` อ่านอย่างเดียว, `d` คำอธิบายหลังช่อง, `hot` เน้น, `n` เลขกำกับ, `short: true` ป้ายไม่จัดคอลัมน์
- ตาราง: `sel: false` = ไม่มีช่องเลือกหน้าแถว, คอลัมน์ `{h, w, r: true ชิดขวา, n: เลขกำกับที่หัวคอลัมน์}`, แถวที่ถูกเลือก `{c: [...], sel: true}`
- แถวหนึ่งมีช่องที่มีป้ายไม่เกิน 2 ช่อง และรวมไม่เกินราว 85 ตัวอักษร (ป้ายกิน 22) ไม่เช่นนั้นจะล้นกระดาษ
- เลขกำกับ `n` ต้องมีคำอธิบายครบตามลำดับใน `notes` ระบบตรวจให้ เลขกำกับอื่น: `tcodeN` ที่ช่องคำสั่ง, `saveN` ที่ปุ่ม Save
- มีแต่ popup ให้ใส่เฉพาะ `caption` กับ `dialog` ถ้า popup มีหลายแท็บ ใส่ `tabs` กับ `active` ใน `dialog` ได้ เช่น กล่อง Create with Reference

## จอ Fiori

```fiori
id: product-page
caption: คำบรรยายรูป (จำเป็น)
app: Manage Product Master Data      # เลขกำกับของแถบบน: homeN, appN, findN, bellN, userN
spaces: [My Home, Purchasing]        # เฉพาะหน้าแรก, space: แท็บที่เลือก, spaceN
variant: {t: Standard, n: 1}         # หน้ารายการ
filters: [{l: Editing Status, v: All, sel: true}]     # มีปุ่ม Go กับ Adapt Filters ให้เอง เปลี่ยนด้วย filterActions
header: {title: ..., sub: ..., image: true, status: {t: Draft, k: W}, actions: [Check, {t: Edit, n: 2}], facts: [{l: Product Type, v: ROH, k: S}]}
tabs: [General Information, {t: Plants, n: 3}]
active: 1
body:
  - section: MRP Data                # แล้วตามด้วยอย่างน้อยหนึ่งอย่าง: form, table, chart, text, items, tiles, cols2, body
    group: ชื่อกลุ่มในกรอบ
    form: [{l: MRP Type, v: PD, vh: true, w: 6, d: MRP}]
    cols: 3
  - table: {title: "Plants (2)", actions: [Create, {icon: gear}, {icon: sheet}], sel: true, nav: true, cols: [Plant, {h: Stock, r: true}], rows: [[{v: Rayong Plant, s: "1000", link: true}, "250"], {c: [{v: Bangna, s: "1100"}, "0"], on: true, n: 4}]}
  - chart: {title: ..., points: [["12.2026", 1500]], line: 500, lineLabel: Safety stock, unit: KG}   # curve: true = เส้น
  # กราฟควบคุม: curve: true, min: 2011.4 (แกนเริ่มที่ไหน), lines: [[2012.46, Upper limit], [2011.99, Centre line]], vals: false (ไม่พิมพ์เลขที่จุด)
  - strip: {k: W, t: ข้อความในแถบ}
  - tiles: [{t: ชื่อแอป, s: คำรอง, num: 8, unit: Products}]
dialog: {title: ..., body: [], buttons: [{t: OK, e: true}, Cancel]}      # มีแต่ dialog ก็ได้ ไม่ต้องใส่ app
popover: {title: Messages, body: [{items: [{k: E, t: ข้อความ, s: ช่องที่ผิด}]}], buttons: [Close]}
footer: {left: [{t: "1", k: E, line: true}], t: Draft updated, buttons: [{t: Save, e: true}, Discard Draft]}
notes: ["คำอธิบายเลข 1", "คำอธิบายเลข 2", "คำอธิบายเลข 3", "คำอธิบายเลข 4"]
```

- ช่อง: `l`, `v`, `w`, `vh` ปุ่มค้นหา, `sel` รายการให้เลือก, `date` ปฏิทิน, `req` ดอกจัน, `ro`, `cb` ช่องติ๊ก, `d`, `hot`, `err` ข้อความใต้ช่องที่ผิด, `n`
- เซลล์ในตาราง: ข้อความ หรือ `{v, s: บรรทัดรอง, k: S/W/E/I, link: true, n}` หรือช่องกรอก `{in: ค่า, w, vh}` หรือแถบสี `{bar: [{w: 40, k: S}, {w: 60, k: E}]}` (w เป็น %) หรือปุ่ม `{b: ชื่อปุ่ม, n}`
- เลขกำกับแต่ละเลขต้องมีในรูปครั้งเดียว และครบตาม `notes`

## แผนภาพ

```flow
caption: คำบรรยาย (จำเป็น)
nodes:      # at: [คอลัมน์, แถว] เริ่มที่ 0
  - {id: a, at: [0, 0], t: MM01, s: คำอธิบายรอง, k: sap}
  - {id: m, at: [1, 0], t: MARA, s: General data, fields: ["*MATNR Material", "MTART Type"]}   # * = key
edges:      # [จาก, ไป, ป้าย, {o: ด้านออก r/l/t/b, i: ด้านเข้า, dash: true}]
  - [a, m, เขียนลง]
```

- `k`: proc, sap, start, doc, fi, pp, sd, warn, dec, table, ext
- ไม่เกิน 4 คอลัมน์ กว้างรวมไม่เกิน 880 px ความกว้าง = คอลัมน์ × `colW` (152) + ช่องว่าง × `gapX` (48 หรือ 96 เมื่อมีป้ายบนเส้น, 84 เมื่อเกิน 3 คอลัมน์) ปรับ `colW`, `gapX`, `gapY` ได้ที่ระดับบนของบล็อก และให้กล่องกว้างหลายช่องด้วย `span`
- ป้ายบนเส้น 1–3 คำ เส้นห้ามผ่านกล่องอื่น ถ้าสองเส้นออกจากกล่องเดียวกัน ให้ออกคนละด้านด้วย `o:` ไม่เช่นนั้นป้ายจะทับกัน

## ภาพถ่ายจากระบบที่รันจริง

ใช้เมื่อมีแอปให้รันและถ่ายได้จริง เช่น จอของ AMS ห้ามใช้กับจอที่วาดเอง และห้ามใช้ภาพจากระบบของผู้ใช้ เพราะ repo เป็นสาธารณะ วาง PNG ไว้ใน `content/shots/`

```shot
id: scan
caption: คำบรรยาย (จำเป็น)
tag: ภาพจากแอปตัวอย่าง ข้อมูลสมมติ      # ไม่ใส่ = "ภาพจากแอปที่รันจริง"
images:
  - {file: scan.png, alt: "บอกว่าในภาพเห็นอะไร (จำเป็น)", t: ข้อความใต้ภาพ, w: 230, marks: [{x: 50, y: 20, n: 1}]}
notes: ["คำอธิบายเลข 1"]
```

- `x`, `y` คือตำแหน่งของเลขกำกับเป็น % จากมุมซ้ายบน `w` คือความกว้างเป็น px ภาพโทรศัพท์วางเรียงกันได้ 3 ภาพที่ 230

## ดัชนีท้ายเล่ม

รหัสใน backtick เข้าดัชนีเอง ใส่บล็อกนี้ในภาคผนวกท้ายสุด แยกตามชนิด messages, tcodes, tables, fields

```index
tcodes
```

## คำสั่ง

รันในโฟลเดอร์ `tools/` ของเล่ม `NN` คือเลขไฟล์บท `DIR` คือโฟลเดอร์ชั่วคราว

| คำสั่ง | ใช้เมื่อ |
|---|---|
| `python3 make_terms.py` | พูดถึงรหัสใหม่ในบท |
| `node build.js --check --only NN` | ตรวจบล็อก citation และเลขข้อความ เร็วที่สุด |
| `python3 check_facts.py NN` | เทียบรหัสและข้อความกับ ABAP repository |
| `node build.js --only NN --no-pdf --out DIR` แล้ว `node check_layout.js DIR/index.html DIR/fig` | ตรวจจอที่ล้นหรือค่าที่โดนตัด และเซฟ PNG ของทุกรูป |
| `node build.js` | สร้าง HTML กับ PDF ทั้งเล่มใน `dist/` |
| `python3 floats.py DIR` | ก่อนสร้าง PDF ที่จะส่ง ใช้ได้ตั้งแต่บทเดียว ขยับรูปที่ทำให้หน้า PDF เหลือช่องว่างมาก แล้ว build ใหม่ รูปจะไม่ข้ามย่อหน้าที่มีคำว่า จอนี้ รูปนี้ ข้างบน หรือด้านบน ถ้ายังเหลือช่องว่างให้ดูว่าย่อหน้าถัดไปมีคำเหล่านี้ไหม |
