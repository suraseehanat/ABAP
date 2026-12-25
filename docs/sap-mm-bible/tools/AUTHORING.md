# คู่มือผู้เขียน (authoring rules)

เนื้อหาอยู่ใน `content/NN-ชื่อ.md` ไฟล์ละหนึ่งบท ขึ้นต้นด้วย `# ชื่อบท` เพียงบรรทัดเดียว แล้วใช้ `##` เป็นหัวข้อหลัก `###` เป็นหัวข้อย่อย
(เลขบท เลขหัวข้อ และเลขรูป ระบบใส่ให้ ห้ามพิมพ์เอง) ไฟล์ 80 ขึ้นไปเป็นภาคผนวก

## ภาษา
- เขียนไทยเป็นธรรมชาติ เหมือนรุ่นพี่ที่ทำ SAP มานานอธิบายให้รุ่นน้องฟัง ประโยคสั้น ตรง ไม่แปลตรงตัวจากอังกฤษ
- ศัพท์ SAP คงภาษาอังกฤษตามที่เห็นบนจอ (Material Type, Valuation Class) อธิบายไทยครั้งแรกที่ใช้
- ชื่อตาราง-ฟิลด์ใช้ `MARA-MTART` T-code ใช้ `MM01`
- ไม่ใช้ emoji ไม่ใช้คำโฆษณา ไม่เกริ่นยาว ไม่สรุปซ้ำท้ายหัวข้อ
- ใช้คำเดียวกันทั้งเล่ม: ใบขาย (sales order), ใบขอซื้อ (PR), ผู้ขาย (vendor), แตก BOM, หักแผน, พาเลต, `Sales: sales org. 1` ส่วนชื่อช่องบนจอคงตามจอ
- สิ่งที่ขึ้นกับการตั้งค่าของแต่ละบริษัท ให้บอกตรง ๆ ว่าขึ้นกับ customizing และชี้ T-code/IMG ที่ใช้ดู

## อ้างอิง
ใส่ `[@key]` หลังข้อความที่ยืนยันจากเอกสารที่เปิดอ่านจริงแล้วเท่านั้น ห้ามแต่งแหล่งอ้างอิง ประกาศ key ใน `content/sources/NN.yaml` (NN = เลขไฟล์บท)
```
help-5cd8c353: {title: "SAP Help: Materials (LO-MD-MM)", url: "https://help.sap.com/docs/...html", via: sap-docs MCP}
ds-marc: {title: "ABAP Dictionary: MARC", url: "https://www.sapdatasheet.org/abap/tabl/marc.html", via: sapdatasheet.org}
```
key ของ SAP Help = `help-` + 8 ตัวแรกของ loio (ถ้าชนกันให้เพิ่มตัวอักษร) และของ sapdatasheet = `ds-` + ชื่อ object ตัวเล็ก เอกสารเดียวกันจึงได้ key เดียวกันทุกบท

## ตรวจข้อเท็จจริงก่อนส่ง
- `python3 tools/sapdocs.py search "..."` แล้ว `fetch ID` ค้นเอกสาร SAP ผ่าน sap-docs MCP (ค้นเป็นภาษาอังกฤษ)
- `python3 tools/sapds.py tabl MARC` โครงสร้างตารางจริง, `msag M3 351` ข้อความ error จริง, `tran MMPV`, `func BAPI_MATERIAL_SAVEDATA`
- `python3 tools/check_facts.py NN` เทียบ `TABLE-FIELD` T-code และเลขข้อความทั้งบทกับ repository
- `node tools/build.js --check --only NN` ตรวจไวยากรณ์บล็อกหน้าจอ แผนภาพ และ citation

## กล่องข้อความ
`::: tip หัวข้อ` … `:::` ชนิดที่มี: tip, warn, note, s4, case, check, dev

## หน้าจอจำลอง
```sapgui
caption: คำบรรยายรูป (จำเป็น)
tcode: MM01                    # ค่าที่อยู่ในช่องคำสั่ง
title: Create Material (Initial Screen)
menu: [Material, Edit, Goto, Environment, System, Help]   # ไม่ใส่ = ชุดนี้
apptb: ["Select View(s)", {t: "Organizational Levels", n: 2}]
tabs: [Basic data 1, Basic data 2]     # ใส่เมื่อเป็นหน้าจอ view ไม่เกิน 6 แท็บ
active: 0
body:
  - rows:                               # แถวลอย ๆ
      - [{l: Material, v: RM-1000, w: 18, ro: true}, {v: "Steel plate", w: 40, n: 1}]
  - group: General Data                 # กรอบกลุ่ม
    rows:
      - [{l: Base Unit of Measure, v: KG, w: 4, f4: true, d: Kilogram}, {l: Material Group, req: true, w: 9, f4: true}]
      - [{cb: true, l: Batch management}, {rb: true, l: Standard price}, {btn: Details}, {t: ข้อความลอย}]
  - table: {cols: [Plant, {h: Stock, r: true, w: 12}], rows: [["1000", "250"], {c: ["1100", "0"], sel: true}]}
  - tree: [Logistics, {t: Materials Management, i: 1}, {t: "MM01 - Create", i: 2, leaf: true, n: 1}]
  - text: ข้อความบรรทัดเดียว
dialog: {title: Organizational Levels, body: [...], buttons: [{t: Continue, ok: true}, {t: Cancel, cancel: true}]}
status: {k: S, t: "Material RM-1000 created"}     # k = S, W, E, I
notes: ["คำอธิบายเลข 1", "คำอธิบายเลข 2"]            # ลำดับตรงกับ n: 1, 2, ...
```
- field: `l` ป้าย, `v` ค่า, `w` ความกว้างเป็นตัวอักษร, `f4` มีปุ่มค้นหา, `req` ว่างแต่บังคับ, `ro` อ่านอย่างเดียว, `d` คำอธิบายหลังช่อง, `hot` เน้น, `n` เลขกำกับ, `short: true` ป้ายไม่จัดคอลัมน์
- แถวหนึ่งไม่ควรเกิน 2 field ที่มีป้าย และรวมกันไม่เกินราว 85 ตัวอักษร (ป้ายกิน 22 ตัวอักษร) ไม่เช่นนั้นจะล้นกรอบ
- มีแต่ popup ก็ใส่เฉพาะ `caption` กับ `dialog`
- ค่าที่มี `:` `#` `{` `[` หรือเลขขึ้นต้นด้วย 0 ต้องครอบด้วย "..."

## หน้าจอ Fiori จำลอง
```fiori
id: product-page               # ชื่อรูป ไม่บังคับ ใช้ลิงก์จากบทไหนก็ได้ด้วย [](#fig:product-page) ระบบเติมคำว่า รูปที่ N-N ให้
caption: คำบรรยายรูป (จำเป็น)
app: Manage Product Master Data   # ชื่อบนแถบบนสุด เลขกำกับของแถบนี้: homeN, appN, findN, bellN, userN
spaces: [My Home, Purchasing]     # เฉพาะหน้าแรก, space: แท็บที่เลือก, spaceN
variant: {t: Standard, n: 1}      # หน้ารายการ
filters: [{l: Editing Status, v: All, sel: true}]    # มีปุ่ม Go กับ Adapt Filters ให้เอง เปลี่ยนได้ด้วย filterActions
header: {title: ..., sub: ..., image: true, status: {t: Draft, k: W}, actions: [Check, {t: Edit, n: 2}], facts: [{l: Product Type, v: ROH, k: S}]}
tabs: [General Information, {t: Plants, n: 3}]
active: 1
body:
  - section: MRP Data             # หัวข้อ แล้วตามด้วยเนื้อหาอย่างน้อยหนึ่งอย่าง: form, table, chart, text, items, tiles, cols2, body
    group: ชื่อกลุ่มในกรอบ
    form: [{l: MRP Type, v: PD, vh: true, w: 6, d: MRP}]
    cols: 3                       # จำนวนช่องต่อแถว
  - table: {title: "Plants (2)", actions: [Create, {icon: gear}, {icon: sheet}], sel: true, nav: true, cols: [Plant, {h: Stock, r: true}], rows: [[{v: Rayong Plant, s: "1000", link: true}, "250"], {c: [...], on: true, n: 4}]}
  - chart: {title: ..., points: [["12.2026", 1500]], line: 500, lineLabel: Safety stock, unit: KG}   # curve: true = กราฟเส้น (ค่าตั้งต้นเป็นแท่ง)
  - strip: {k: W, t: ข้อความในแถบ}
  - tiles: [{t: ชื่อแอป, s: คำรอง, num: 8, unit: Products}]
dialog: {title: ..., body: [...], buttons: [{t: OK, e: true}, Cancel]}     # มีแต่ dialog ก็ได้ ไม่ต้องใส่ app
popover: {title: Messages, body: [{items: [{k: E, t: ข้อความ, s: ช่องที่ผิด}]}], buttons: [Close]}
footer: {left: [{t: "1", k: E, line: true}], t: Draft updated, buttons: [{t: Save, e: true}, Discard Draft]}
notes: ["คำอธิบายเลข 1"]
```
- field: `l` ป้าย, `v` ค่า, `w` ความกว้าง, `vh` ปุ่มค้นหา, `sel` รายการให้เลือก, `date` ปฏิทิน, `req` ดอกจัน, `ro` อ่านอย่างเดียว, `cb` ช่องติ๊ก, `d` คำอธิบาย, `hot` เน้น, `err` ข้อความใต้ช่องที่ผิด, `n` เลขกำกับ
- cell ในตาราง: ข้อความ หรือ `{v, s: บรรทัดรอง, k: S/W/E/I สีสถานะ, link: true, n}` หรือ `{in: ค่า, w, vh}` ช่องกรอก หรือ `{bar: [{w: 40, k: S}, {w: 60, k: E}]}` แถบสี (w เป็น %) หรือ `{b: ชื่อปุ่ม, n}` ปุ่มในแถว
- เลขกำกับทุกเลขต้องมีในรูปครั้งเดียว และจำนวนต้องตรงกับ notes ระบบตรวจให้ · ค่าอย่าง "02.2026" หรือ "1000" ต้องครอบด้วย "..."
- ชื่อปุ่ม แท็บ คอลัมน์ ใช้คำจริงจากเอกสารเท่านั้น ถ้าเอกสารไม่บอก ให้เว้นไว้ ไม่ต้องเดา

## แผนภาพ
```flow
caption: คำบรรยาย (จำเป็น)
nodes:   # at: [คอลัมน์, แถว] เริ่มที่ 0 ใช้ไม่เกิน 4 คอลัมน์ กว้างรวมไม่เกิน 880 px
  - {id: a, at: [0, 0], t: "MM01", s: "คำอธิบายรอง", k: sap}
  - {id: m, at: [1, 0], t: MARA, s: General data, fields: ["*MATNR Material", "MTART Type"]}   # * = key
edges:   # [จาก, ไป, ป้าย, {o: ด้านออก r/l/t/b, i: ด้านเข้า, dash: true}]
  - [a, m, เขียนลง]
```
k: proc, sap, start, doc, fi, pp, sd, warn, dec, table, ext — ป้ายบนเส้นสั้น 1–3 คำ เส้นห้ามลากทับกล่องอื่น

## ดัชนีท้ายเล่ม
รหัสในเครื่องหมาย `...` (T-code, ตาราง, `TABLE-FIELD`, `M3 351`) เข้าดัชนีในภาคผนวก F เอง ถ้าพูดถึงรหัสใหม่ให้รัน `python3 tools/make_terms.py` เพื่อเติมชื่อใน `terms.json`

## ตรวจหน้าตาก่อนส่ง
`node tools/build.js --only NN --no-pdf --out DIR` แล้ว `node tools/check_layout.js DIR/index.html DIR/fig`
จะบอกจอที่ล้นหน้ากระดาษ ค่าที่โดนตัด และเซฟ PNG ของทุกรูปไว้ให้เปิดดู (DIR = โฟลเดอร์ชั่วคราวใน scratchpad)
