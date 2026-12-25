# Sales Views

วัสดุที่ไม่มี Sales view ขายไม่ได้ ใบสั่งขายจะหยุดที่ `V1 382` ตั้งแต่บรรทัดแรก [@ds-v1] ข้อมูลฝั่งขายมีห้าแท็บ แต่เก็บคนละระดับและคนละตาราง คนที่กรอกมักเข้าใจว่าทุกแท็บผูกกับ Sales Org แล้วแปลกใจที่แก้ให้ช่องทางหนึ่งแต่อีกช่องทางเปลี่ยนตาม

บทนี้กรอก FG-CABINET-001 (ตู้เหล็ก 2 บาน) ให้ขายได้จาก Sales Org 1000 ช่องทาง 10 แล้วเพิ่มช่องทางที่สอง ส่วนใบสั่งขายหยิบค่าเหล่านี้ไปทำอะไรต่อจนถึงใบแจ้งหนี้อยู่ในบทที่ 20 รหัสกลุ่มต่าง ๆ บนจอเป็นค่าสมมติของบริษัทตัวอย่าง ระบบของคุณตั้งไว้อีกแบบได้

## ห้าแท็บ สี่ระดับข้อมูล

SAP แยกข้อมูลขายเป็นสองชั้น ชั้นแรกผูกกับ Sales Org และ Distribution Channel เช่น Delivering Plant, Sales unit, จำนวนขั้นต่ำ ชั้นที่สองผูกกับ plant [@help-078bc953] รวมกับข้อมูลระดับ client และระดับประเทศแล้ว แต่ละแท็บจึงเขียนลงหลายตาราง

| แท็บ | ต้องระบุ | เขียนลงตาราง | ใครควรเป็นเจ้าของ |
|---|---|---|---|
| Sales: sales org. 1 | Sales Org., Distr. Channel | `MVKE` และตารางภาษี `MLAN` | ฝ่ายขาย ภาษีให้บัญชียืนยัน |
| Sales: sales org. 2 | Sales Org., Distr. Channel | `MVKE` | ฝ่ายขาย ร่วมกับบัญชีรายได้ |
| Sales: General/Plant | Plant | `MARC` และบางช่องของ `MARA` | จัดส่ง ร่วมกับวางแผน |
| Foreign trade: Export | Plant | `MARC` | ฝ่ายส่งออก |
| Sales text | Sales Org., Distr. Channel | ข้อความ (long text) | ฝ่ายขาย |

เมื่อเลือกแท็บชุดนี้ใน `MM01` จอ Organizational Levels จะถาม Sales Org กับ Distribution Channel เพิ่ม คู่นี้เรียกรวมกันว่า distribution chain

```sapgui
caption: ระดับองค์กรที่ต้องใส่เมื่อเลือก Sales view ครบทุกแท็บ
dialog:
  title: Organizational Levels
  body:
    - group: Organizational levels
      rows:
        - [{l: Plant, v: "1000", w: 6, f4: true, d: Rayong Plant, n: 1}]
        - [{l: Sales Org., v: "1000", w: 6, f4: true, d: Thai Cabinet Sales, n: 2}]
        - [{l: Distr. Channel, v: "10", w: 4, f4: true, d: Wholesale, n: 3}]
    - row: [{cb: false, l: Org. levels/profiles only on request}]
  buttons: [{t: Continue, ok: true}, "Select View(s)", "Default setting", {t: Cancel, cancel: true}]
notes:
  - "ใช้กับ Sales: General/Plant และ Foreign trade: Export ถ้าเว้นว่าง สองแท็บนี้เก็บค่าระดับ plant ไม่ได้"
  - "ใช้เป็น key ของ `MVKE` ฟิลด์ `MVKE-VKORG`"
  - "`MVKE-VTWEG` ราคาและจำนวนขั้นต่ำต่างกันได้ในแต่ละช่องทาง ถ้าช่องทางนี้ใช้ master data ร่วมกับช่องทางอื่น ให้ใส่ช่องทางหลัก (ดูหัวข้อ common distribution channel)"
```

ข้อมูลขายในสถานะ maintenance ใช้รหัส `V` [@help-0a8bc953] ถ้าอยากรู้ว่าวัสดุตัวไหนยังไม่มี Sales view ใช้ `MM50` แล้วเลือกรหัส V

::: note Division ไม่ถูกถามที่จอนี้
Sales area ในใบสั่งขายประกอบด้วย Sales Org, Distribution Channel และ Division แต่ material master ถามแค่สองอย่างแรก เพราะวัสดุหนึ่งตัวมีได้ Division เดียว เก็บที่ `MARA-SPART` ใช้ร่วมกันทั้ง client
:::

## Sales: sales org. 1

แท็บนี้ตอบสามคำถาม ขายหน่วยอะไร ส่งจาก plant ไหน และเสียภาษีอย่างไร

```sapgui
caption: "Sales: sales org. 1 ของ FG-CABINET-001 ช่องทาง 10"
tcode: ""
title: "Create Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Sales: sales org. 1", "Sales: sales org. 2", "Sales: General/Plant", "Foreign trade: Export", "Sales text"]
active: 0
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 36}]
      - [{l: Sales Org., v: "1000", w: 5, ro: true, d: Thai Cabinet Sales}]
      - [{l: Distr. Chl, v: "10", w: 5, ro: true, d: Wholesale}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, ro: true, d: Piece}, {l: Division, v: "00", w: 4, f4: true, n: 1}]
      - [{l: Sales unit, v: "", w: 4, f4: true, n: 2}, {cb: false, l: Sales unit not var.}]
      - [{l: X-distr.chain status, v: "", w: 4, f4: true}, {l: Valid from, v: "", w: 11}]
      - [{l: DChain-spec. status, v: "", w: 4, f4: true, n: 3}, {l: Valid from, v: "", w: 11}]
      - [{l: Delivering Plant, v: "1000", w: 6, f4: true, d: Rayong Plant, n: 4}]
      - [{l: Material Group, v: FG01, w: 9, f4: true}]
      - [{cb: true, l: Cash discount, n: 5}, {btn: Conditions, n: 6}]
  - group: Tax data
    body:
      - table:
          cols: [{h: Country, w: 8}, {h: "", w: 12}, {h: Tax category, w: 13}, {h: "", w: 14}, {h: Tax classification, w: 18}, {h: "", w: 12}]
          rows:
            - [TH, Thailand, MWST, Output Tax, {v: "1", n: 7}, Full tax]
  - group: Quantity stipulations
    rows:
      - [{l: Min. order qty, v: "5", w: 10, d: PC, n: 8}, {l: Min. dely qty, v: "", w: 10, d: PC}]
      - [{l: Delivery unit, v: "5", w: 10, n: 9}, {v: PC, w: 4, f4: true}, {l: Rounding Profile, v: "", w: 5, f4: true}]
status: {k: S, t: ""}
notes:
  - "`MARA-SPART` ค่าเดียวทั้ง client เปลี่ยนแล้วกระทบทุก Sales Org"
  - "หน่วยที่เสนอในใบสั่งขาย เว้นว่างเท่ากับใช้ Base Unit เก็บที่ `MVKE-VRKME`"
  - "ใส่สถานะเพื่อหยุดขายเฉพาะช่องทางนี้ `MVKE-VMSTA` ส่วน X-distr.chain status `MARA-MSTAV` หยุดทุกช่องทาง"
  - "plant ที่ระบบเสนอให้ส่งของ `MVKE-DWERK`"
  - "ติ๊กไว้ วัสดุนี้อยู่ในฐานส่วนลดเงินสด `MVKE-SKTOF`"
  - "ทางลัดไปบันทึกราคาขาย ราคาไม่ได้เก็บใน view นี้"
  - "Tax classification เก็บที่ `MLAN` ผูกกับประเทศ ไม่ใช่ Sales Org"
  - "`MVKE-AUMNG` สั่งน้อยกว่านี้ระบบแค่เตือน"
  - "`MVKE-SCMNG` กับหน่วย `MVKE-SCHME` ส่งได้เป็นจำนวนเท่าของค่านี้"
```

### หน่วยขายและจำนวนขั้นต่ำ

Sales unit ใส่เฉพาะเมื่อขายคนละหน่วยกับที่คลังนับ เช่น นับเป็น PC แต่ขายเป็น SET ระบบจะเปิดกล่องให้ใส่อัตราแปลงกับ Base Unit ทันที [@help-138bc953] อัตรานั้นเก็บที่ `MARM` ใช้ร่วมกันทั้งบริษัท ค่าที่ใส่เป็นแค่ค่าเสนอ คนคีย์ใบขายเปลี่ยนเป็นหน่วยอื่นที่มีอัตราแปลงได้ [@help-138bc953] เว้นแต่ติ๊ก Sales unit not var. (`MVKE-VAVME`)

ช่องกลุ่ม Quantity stipulations มีแรงบังคับไม่เท่ากัน

| ช่อง | ตัวอย่าง | ระบบทำอะไร |
|---|---|---|
| Min. order qty `MVKE-AUMNG` | 5 PC ลูกค้าสั่ง 3 | ขึ้น `V1 001` เป็นคำเตือน บันทึกใบขายต่อได้ [@help-138bc953; @ds-v1] ค่านี้นับเป็น Base Unit แม้ Sales unit เป็นหน่วยอื่น [@ds-mvke] |
| Min. dely qty `MVKE-LFMNG` | 5 PC จัดส่ง 3 | เตือนตอนทำ delivery `VL 362` [@help-138bc953; @ds-vl] |
| Delivery unit `MVKE-SCMNG` | 5 PC | ส่งได้ 5, 10, 15 ส่ง 12 ไม่ได้ [@help-138bc953] ใบขายขึ้น `V1 002` ตอนทำ delivery ขึ้น `VL 365` [@ds-v1; @ds-vl] |
| Rounding Profile `MVKE-RDPRF` | ปัดเป็นชั้นหรือพาเลท | ปัดจำนวนในใบขายตาม profile ที่ตั้งไว้ |

ถ้าใส่ Min. dely qty มากกว่า Min. order qty ระบบเตือน `M3 484` [@ds-m3] เพราะลูกค้าสั่งครบขั้นต่ำแล้วยังส่งไม่ได้

::: warn อย่าหวังให้ Min. order qty กันออเดอร์เล็ก
ข้อความนี้เป็นคำเตือน คนคีย์กด Enter ผ่านได้ บริษัทที่ห้ามจริงต้องใช้วิธีอื่น เช่น user exit หรือคิดค่าธรรมเนียมออเดอร์เล็กผ่าน pricing
:::

### Delivering Plant: ระบบมองสามที่

เมื่อคีย์บรรทัดในใบสั่งขาย ระบบเสนอ plant จากสามแหล่งตามลำดับนี้ [@help-168bc953; @help-b964b653]

1. Customer-material info record (`VD51`, `KNMT-WERKS`)
2. Customer master ของ ship-to (`KNVV-VWERK`) ใช้เมื่อวัสดุมีข้อมูลที่ plant นั้น
3. Material master (`MVKE-DWERK`)

ช่องนี้จึงเป็นค่าสำรองตัวสุดท้าย ถ้าลูกค้า 200001 ผูกไว้กับคลังบางนา plant 1100 และ FG-CABINET-001 มีข้อมูลที่ 1100 ใบขายจะส่งจาก 1100 แม้ช่องนี้เขียน 1000 ถ้าไม่มีทั้งสามที่ คนคีย์ต้องใส่ plant เองทุกบรรทัด

ค่าที่ใส่ได้ถูกจำกัดด้วยตาราง `TVKWZ` ซึ่งบอกว่า Sales Org กับช่องทางนี้ขายจาก plant ใดได้บ้าง [@ds-tvkwz] ดูและตั้งที่ `OVX6` ถ้าวัสดุยังไม่ถูกสร้างที่ plant ที่ใส่ ระบบแจ้ง `M3 619` [@ds-m3] ให้ extend วัสดุไป plant นั้นก่อน (บทที่ 5) หรือสร้างพร้อมกันในรอบเดียว

### Tax data: VAT ของไทย

แถวในตาราง Tax data ไม่ได้เกิดจากการพิมพ์ ระบบขึ้นให้ตามประเทศของ company code ที่ Sales Org สังกัด และประเทศของทุก plant ที่ Sales Org ใช้ส่งของ [@help-536bd053] บริษัทตัวอย่างมี plant ในไทยทั้งสองแห่งจึงมีแถวเดียวคือ TH ถ้าวันหนึ่งเปิดคลังที่สิงคโปร์ จอนี้จะมีแถว SG เพิ่ม และวัสดุเก่าทุกตัวต้องกลับมาใส่ tax classification ของ SG

ระบบหาอัตราภาษีจากสามอย่าง คือเป็นการขายในประเทศหรือข้ามประเทศ, tax classification ของลูกค้า และของวัสดุ [@help-ce8dc953]

```flow
caption: รหัส 1 ในจอ Tax data ยังไม่ใช่ 7% ต้องไปจับคู่กับลูกค้าและ condition record ก่อน
nodes:
  - {id: org, at: [0, 0], t: "Plant ที่ส่งของ", s: "ประเทศต้นทาง TH", k: proc}
  - {id: mlan, at: [0, 1], t: MLAN, s: วัสดุต่อประเทศ, fields: ["*MATNR", "*ALAND = TH", "TAXM1 = 1"]}
  - {id: knvi, at: [0, 2], t: KNVI, s: ลูกค้าต่อประเทศ, fields: ["*KUNNR", "*ALAND = TH", "*TATYP", "TAXKD = 1"]}
  - {id: rec, at: [1, 1], t: "Condition record ภาษี", s: "TH + ลูกค้า 1 + วัสดุ 1", k: sd}
  - {id: res, at: [2, 1], t: "7% + tax code", s: "ลงในราคาของบรรทัด", k: fi}
edges:
  - [org, rec, ประเทศ]
  - [mlan, rec, วัสดุ]
  - [knvi, rec, ลูกค้า]
  - [rec, res, อัตรา]
```

ชื่อ Tax category บนจอปกติคือชื่อเดียวกับ condition type ภาษีในระบบขาย เช่น `MWST` [@help-b479d053] แต่ระบบที่ตั้งจาก template ของไทยอาจใช้ชื่ออื่น ส่วนรหัส classification บริษัทกำหนดเอง ค่าตัวอย่างของ SAP คือ 1 เสียภาษีและ 0 ไม่เสีย [@help-d9bdd153] อย่าเดา ให้ตรวจตามลำดับนี้

1. `OVK1` ดูว่าประเทศ TH ใช้ tax category อะไรบ้างและเรียงลำดับอย่างไร เก็บที่ `TSTL` [@help-536bd053; @ds-tstl] ลำดับนี้คือเลขท้ายฟิลด์ category ลำดับที่ 1 อยู่ใน `MLAN-TAXM1` ลำดับที่ 2 อยู่ใน `MLAN-TAXM2`
2. `OVK4` ดูรหัส classification ของวัสดุที่ใช้ได้กับ category นั้น เก็บที่ `TSKM` [@help-d9bdd153; @ds-tskm]
3. `OVK3` ดูรหัสฝั่งลูกค้า เก็บที่ `TSKD` [@help-d9bdd153] แล้วเปิด customer master ดูว่าลูกค้าใช้รหัสอะไร
4. `VK13` ใส่ชื่อ category เป็น condition type ดูว่าคู่ TH + 1 + 1 มีอัตราเท่าไรและใช้ tax code ใด ตัวอย่าง tax code ของไทยที่ SAP ให้มา เช่น O1 ภาษีขาย 7%, O0 ภาษีขาย 0% [@help-ec83d053]
5. เปิดใบขายทดสอบ เข้า Conditions ของบรรทัด ดูว่าแถวภาษีขึ้นจริง

::: warn แก้ภาษีช่องทางเดียว แต่เปลี่ยนทุกช่องทาง
`MLAN` มี key แค่ `MLAN-MATNR` กับ `MLAN-ALAND` ไม่มี Sales Org และไม่มี Distribution Channel [@ds-mlan] ถ้าฝ่ายขายช่องทาง 20 เปลี่ยน classification เป็น 0 ใบขายใหม่ของช่องทาง 10 จะไม่คิด VAT ด้วย ให้บัญชีภาษีเป็นคนอนุมัติช่องนี้เสมอ
:::

ลืมใส่ tax classification ตอนสร้าง ระบบทวงด้วย `M3 015` "Maintain the tax classifications" ใส่รหัสที่ไม่มีใน `TSKM` จะเจอ `M3 014` [@ds-m3] ส่วน Tax ind. f. material (`MLAN-TAXIM`) เป็นของฝั่งจัดซื้อ อยู่ในบทที่ 7

### ราคาขายไม่ได้อยู่ใน Sales view

ผู้ใช้ใหม่มักหาช่องใส่ราคา 1,450.00 บาทในแท็บนี้แล้วไม่เจอ ราคาเก็บเป็น condition record แยกจาก material master กดปุ่ม **Conditions** ตอนสร้างหรือแก้วัสดุเพื่อไปบันทึกราคาได้เลย [@help-1d15c453] หรือให้ฝ่ายขายทำเองที่ `VK11` (บทที่ 20) ข้อดีของการแยกคือราคามีวันเริ่มวันสิ้นสุดและต่างกันตามลูกค้าได้

## Sales: sales org. 2

แท็บนี้มีแต่รหัสกลุ่ม ดูเหมือนข้อมูลสถิติ แต่สองช่องในนี้ตัดสินว่าใบขายทำงานอย่างไรและรายได้ลงบัญชีไหน

```sapgui
caption: "Sales: sales org. 2 ช่องที่มีผลที่สุดคือ Item category group กับ Acct assignment grp"
tcode: ""
title: "Create Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Sales: sales org. 1", "Sales: sales org. 2", "Sales: General/Plant", "Foreign trade: Export", "Sales text"]
active: 1
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 36}]
      - [{l: Sales Org., v: "1000", w: 5, ro: true, d: Thai Cabinet Sales}]
      - [{l: Distr. Chl, v: "10", w: 5, ro: true, d: Wholesale}]
  - group: Grouping terms
    rows:
      - [{l: Matl statistics grp, v: "1", w: 4, f4: true}, {l: Material pricing grp, v: "01", w: 4, f4: true, n: 1}]
      - [{l: Volume rebate group, v: "01", w: 4, f4: true, n: 2}, {l: Acct assignment grp, v: "03", w: 4, f4: true, d: Finished goods, n: 3}]
      - [{l: Gen. item cat. grp, v: NORM, w: 6, f4: true, d: Standard item, n: 4}, {l: Item category group, v: NORM, w: 6, f4: true, d: Standard item, n: 5}]
      - [{l: Pricing Ref. Matl, v: "", w: 18, f4: true, n: 6}]
      - [{l: Product hierarchy, v: "000010000100000001", w: 20, f4: true, n: 7}]
      - [{l: Commission group, v: "", w: 4, f4: true}]
  - group: Material groups
    rows:
      - [{l: Material group 1, v: A01, w: 5, f4: true, d: 2-door series, n: 8}, {l: Material group 2, v: "", w: 5, f4: true}]
      - [{l: Material group 3, v: "", w: 5, f4: true}, {l: Material group 4, v: "", w: 5, f4: true}]
      - [{l: Material group 5, v: "", w: 5, f4: true}]
  - group: Product attributes
    rows:
      - [{cb: false, l: Product attribute 1, n: 9}, {cb: false, l: Product attribute 2}, {cb: false, l: Product attribute 3}]
      - [{cb: false, l: Product attribute 4}, {cb: false, l: Product attribute 5}, {cb: false, l: Product attribute 6}]
      - [{cb: false, l: Product attribute 7}, {cb: false, l: Product attribute 8}, {cb: false, l: Product attribute 9}]
      - [{cb: false, l: Product attribute 10}]
status: {k: S, t: ""}
notes:
  - "`MVKE-KONDM` ใช้ตั้งราคาหรือส่วนลดทีเดียวทั้งกลุ่ม"
  - "`MVKE-BONUS` ใช้คำนวณเงินคืนตามยอดซื้อ"
  - "`MVKE-KTGRM` ใช้หาบัญชีรายได้ตอนออก invoice"
  - "`MARA-MTPOS_MARA` ค่าระดับ client ใช้เป็นค่าเสนอให้ช่องขวา"
  - "`MVKE-MTPOS` ค่าที่ใบสั่งขายใช้จริง"
  - "`MVKE-PMATN` ใส่วัสดุอื่นเพื่อใช้ราคาของตัวนั้น เหมาะกับสินค้าที่ต่างกันแค่สี"
  - "`MVKE-PRODH` ลำดับชั้นสินค้า ใช้ในราคา รายงาน และกำไรขาดทุน"
  - "`MVKE-MVGR1` ถึง `MVKE-MVGR5` กลุ่มอิสระ บริษัทกำหนดความหมายเอง"
  - "`MVKE-PRAT1` เป็นต้นไป รวมสิบช่อง ใช้กันสินค้าที่ลูกค้าไม่รับ จับคู่กับ attribute ใน customer master"
```

### Item category group: สวิตช์เปลี่ยนวิธีขาย

Item category group ถูกใช้ร่วมกับประเภทใบขายเพื่อหา item category ซึ่งเป็นตัวบอกว่าบรรทัดนี้คิดราคาไหม ตัดสต็อกไหม และออก invoice จากอะไร [@help-198bc953; @help-dc89c953] วัสดุ NLAG และบริการได้ค่า DIEN เป็นค่าเสนอ เพราะคิดราคาแต่ไม่ตรวจสต็อก [@help-198bc953]

| ค่า | ใช้กับ | Item category ที่ได้ในใบขาย OR |
|---|---|---|
| NORM | สินค้าปกติ ส่งจากสต็อก | TAN |
| DIEN / LEIS | บริการ | TAD หรือ TAX แล้วแต่ตั้งไว้ |
| BANC | สั่งซื้อเฉพาะรายใบขาย | TAB |
| BANS | Third-party ให้ vendor ส่งถึงลูกค้า | TAS |
| LEIH | บรรจุภัณฑ์ที่ลูกค้าต้องคืน เช่น พาเลท [@help-f265b653] | TAL |
| 0001 | ผลิตตามสั่ง (make-to-order) | TAK |
| 0002 | วัสดุที่ปรับแต่งได้ (KMAT) | TAC |
| ERLA / LUMF | ชุดสินค้าที่มี sales BOM คิดราคาและส่งของที่ตัวชุด / ที่ชิ้นย่อย [@help-5d66b653] | TAQ / TAP ที่ตัวชุด |

ค่า TAN, TAS, TAB, TAC และ TAL ตรงกับเอกสาร SAP [@help-c864b653; @help-6f66b653; @help-5166b653; @help-3b1db853; @help-018cbf53] ที่เหลือเป็นค่าที่มักพบในระบบที่ไม่ได้แก้ customizing ตรวจของจริงที่ `VOV4` บรรจุภัณฑ์ที่ใช้แล้วหมดไปใช้กลุ่ม VERP ไม่ใช่ LEIH ระบบหา item category ให้ตอนสร้าง delivery เช่น HUPM [@help-018cbf53]

ช่องนี้อยู่ระดับ distribution chain สินค้าตัวเดียวจึงส่งจากสต็อกในช่องทาง 10 และเป็น third-party ในช่องทาง 20 ได้ ระบบอ่าน `MVKE-MTPOS` เป็นหลัก ส่วน Gen. item cat. grp ใน `MARA` เป็นค่าเสนอตอนเปิด view ใหม่ แก้ตัว general ภายหลังไม่ไล่ไปแก้แถว `MVKE` ที่มีอยู่แล้ว

### Account assignment group: รายได้ลงบัญชีไหน

ตอนปล่อย invoice ไปบัญชี ระบบหา G/L รายได้จาก chart of accounts, Sales Org, กลุ่มบัญชีของลูกค้า, กลุ่มบัญชีของวัสดุ และ account key [@help-a270b653] FG-CABINET-001 ใช้ 03 สินค้าสำเร็จรูป ส่วน TG-LOCK-001 ที่ซื้อมาขายไปใช้ 01 บัญชีจึงแยกรายได้จากการผลิตกับรายได้ซื้อมาขายไปได้โดยไม่ต้องให้ใครคีย์บัญชี

ถ้าเว้นว่าง invoice ยังสร้างได้ แต่การหาบัญชีอาจล้มและค้างอยู่ ไม่ไปถึง FI [@help-a570b653] เว้นแต่บริษัทตั้งบัญชีสำรองที่ไม่ดูกลุ่มวัสดุไว้ ซึ่งแย่กว่าในอีกแบบ เพราะรายได้ลงผิดบัญชีโดยไม่มีใครรู้ ปัญหาจึงไปโผล่ที่คนออกบิลตอนสิ้นเดือน ไม่ใช่ที่คนสร้างวัสดุ และค่าใน invoice เป็นค่าที่ก๊อปมาแล้ว แก้ master ทีหลังไม่ทำให้เอกสารเก่าถูกต้องเอง ให้ตั้งช่องนี้เป็นบังคับผ่าน field selection (บทที่ 23) รายชื่อกลุ่มอยู่ใน `TVKM`

### Product hierarchy และกลุ่มอื่น

Product hierarchy ยาวได้ 18 ตัว แบ่งเป็นสามชั้น ตัวอย่างใน SAP Help แบ่ง 5, 5 และ 8 ตัว [@help-108bc953] ค่าบนจอ `000010000100000001` อ่านได้ว่า

| ชั้น | รหัสสะสม | ความหมายในบริษัทตัวอย่าง |
|---|---|---|
| 1 | 00001 | เฟอร์นิเจอร์เหล็ก |
| 2 | 00001 00001 | ตู้เหล็ก |
| 3 | 00001 00001 00000001 | ตู้ 2 บาน |

ค่าทั้งหมดเก็บใน `T179` ฟิลด์ `T179-STUFE` บอกว่าเป็นชั้นที่เท่าไร [@ds-t179] ต้องสร้างรหัสที่ `OVSV` หรือให้ทีม customizing สร้างก่อน จึงจะเลือกบนจอได้ รหัสที่ไม่มีจะขึ้น `MM 183` [@ds-mm]

มีช่อง Product hierarchy สองที่ ที่ Basic data 1 (`MARA-PRDHA`) กับแท็บนี้ (`MVKE-PRODH`) ระบบเสนอค่าจากตัวแรกให้ตัวที่สอง (`M3 416`) แต่ใบขายใช้ตัวที่สอง เมื่อย้ายกลุ่มสินค้าที่ Basic data 1 แล้วเจอ `M3 415` แปลว่าต้องไล่ตรวจค่าของทุก Sales Org เอง [@ds-m3] รายงานยอดขายที่ตัวเลขสองฉบับไม่ตรงกันมักมาจากจุดนี้

| ช่อง | ใช้ทำอะไร | ถ้าไม่ใส่ |
|---|---|---|
| Material pricing grp `MVKE-KONDM` | key ในตารางราคา ลดราคาทั้งกลุ่มด้วยแถวเดียว ค่าอยู่ใน `T178` | ใช้ส่วนลดระดับกลุ่มไม่ได้ |
| Volume rebate group `MVKE-BONUS` | จัดกลุ่มสินค้าที่ร่วมโปรแกรมเงินคืน ค่าอยู่ใน `TVBO` | สินค้าไม่เข้าเงื่อนไขที่ตั้งตามกลุ่ม |
| Matl statistics grp `MVKE-VERSG` | เลือกว่าจะส่งยอดเข้า LIS หรือไม่ [@help-009ccf53] | รายงานกลุ่ม MCxx ไม่มียอดของวัสดุนี้ |
| Commission group `MVKE-PROVG` | key สำหรับค่าคอมมิชชัน | ไม่มีผลถ้าไม่ใช้ค่าคอมมิชชันใน SD |

::: s4 เงินคืนตามยอดซื้อใช้ condition contract
S/4HANA จัดการเงินคืนลูกค้าด้วย Condition Contract Management [@help-4ed7c600] ช่อง Volume rebate group ยังอยู่บนจอ แต่ก่อนให้ผู้ใช้กรอก ให้ถามทีมขายว่า condition contract ของบริษัทใช้กลุ่มนี้เป็นเงื่อนไขหรือไม่
:::

## Sales: General/Plant

แท็บนี้ผูกกับ plant ไม่ผูกกับช่องทางขาย และบางช่องใช้ร่วมกันทั้ง client หน่วยน้ำหนักกับ Transportation group ไม่ต้องใส่ plant ก็กรอกได้ [@help-1d15c453]

```sapgui
caption: "Sales: General/Plant ข้อมูลที่ฝ่ายจัดส่งใช้"
tcode: ""
title: "Create Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Sales: sales org. 1", "Sales: sales org. 2", "Sales: General/Plant", "Foreign trade: Export", "Sales text"]
active: 2
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 36}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, ro: true, d: Piece}, {l: Gross Weight, v: "14.500", w: 10, d: KG, n: 1}]
      - [{l: Availability check, v: "02", w: 4, f4: true, d: Individ. requirements, n: 2}, {l: Net Weight, v: "13.200", w: 10}]
      - [{cb: false, l: Batch management, n: 3}, {cb: false, l: Appr.batch rec. req.}]
      - [{l: Material freight grp, v: "", w: 9, f4: true}]
  - group: Shipping data (times in days)
    rows:
      - [{l: Trans. Grp, v: "0001", w: 5, f4: true, d: On pallets, n: 4}, {l: LoadingGrp, v: "0002", w: 5, f4: true, d: Forklift, n: 5}]
      - [{l: Setup time, v: "", w: 5}, {l: Proc. time, v: "", w: 5}]
      - [{l: Base qty, v: "", w: 10, d: PC}]
  - group: Packaging material data
    rows:
      - [{l: Matl Grp Pack.Matls, v: "", w: 5, f4: true}]
  - group: General plant parameters
    rows:
      - [{cb: false, l: Neg. stocks, n: 6}, {l: Profit Center, v: "1000", w: 11, f4: true, n: 7}]
      - [{l: SerialNoProfile, v: "", w: 5, f4: true, n: 8}, {l: SerializLevel, v: "", w: 2, f4: true}]
status: {k: S, t: ""}
notes:
  - "`MARA-BRGEW` น้ำหนักรวมหีบห่อ ใช้รวมน้ำหนักใบส่งของและค่าขนส่ง"
  - "`MARC-MTVFP` ไม่มีค่านี้ ใบขายตรวจสต็อกไม่ได้"
  - "เป็นช่องเดียวกับแท็บ Purchasing และ Storage เปิดแล้วถอยยาก ดูบทที่ 21"
  - "`MARA-TRAGR` ใช้หา route เป็นค่าระดับ client"
  - "`MARC-LADGR` ใช้หา shipping point ถ้าว่างมักหาไม่เจอ"
  - "`MARC-XMCNG` ยอมให้สต็อกติดลบ ปกติไม่เปิดกับสินค้าขาย ดูบทที่ 17"
  - "`MARC-PRCTR` ไหลไปถึงบรรทัดใบขาย ใบส่งของ และบัญชี"
  - "`MARC-SERNP` คุม serial number รายตัว"
```

### Availability check

ค่านี้เรียกว่า checking group ระบบจับคู่กับ checking rule ของงานที่กำลังทำ (ใบขายหรือ delivery) เพื่อเลือกว่านับสต็อกและรายการรับจ่ายใดบ้าง [@help-3c7bbb53] ในระบบมาตรฐานมีค่าที่เจอบ่อยสามค่า

| ค่า | ความหมาย | ผลในใบขาย |
|---|---|---|
| 01 | Daily requirements | ตรวจสต็อก ส่งความต้องการแบบรวมยอดต่อวัน `MD04` ไม่บอกเลขใบขาย [@help-31386978] |
| 02 | Individual requirements | ตรวจสต็อก ส่งความต้องการแยกรายใบ เห็นเลขใบขายใน `MD04` [@help-31386978] |
| KP | No check | ไม่ตรวจ ยืนยันเต็มจำนวนเสมอ |

สินค้าสำเร็จรูปควรใช้ 02 เพื่อให้คนวางแผนไล่ได้ว่าความต้องการมาจากลูกค้ารายใด และเพราะ MRP Live ใน S/4HANA ใช้กับกลุ่มที่สร้างยอดรวมไม่ได้ [@help-b53c0156] ค่าอยู่ใน `TMVF` ขอบเขตการตรวจตั้งที่ `OVZ9` ช่องนี้เป็นช่องเดียวกับที่แท็บ MRP 3 ถ้าฝ่ายวางแผนเปลี่ยน ฝ่ายขายจะเห็นวันยืนยันส่งเปลี่ยนตาม (บทที่ 8)

### Transportation group และ Loading group

สองช่องนี้ชื่อคล้ายกันแต่ใช้หาคนละอย่าง

| | Trans. Grp | LoadingGrp |
|---|---|---|
| คำถาม | รถแบบไหนขนได้ | ขึ้นของด้วยอะไร |
| ระดับ | client `MARA-TRAGR` | plant `MARC-LADGR` |
| ใช้หา | Route ร่วมกับประเทศและโซนต้นทาง ปลายทาง และ shipping condition [@help-601bbf53] | Shipping point ร่วมกับ plant และ shipping condition [@help-8fd7e5ec] |
| ถ้าว่าง | หา route ไม่ได้ ใบขายส่วนใหญ่ยังเดินต่อ | หา shipping point ไม่ได้ ทำ delivery ไม่ได้จนกว่าจะใส่ในใบขายเอง |

Setup time, Proc. time และ Base qty เป็นข้อมูลสำหรับวางแผนกำลังงานของแผนกจัดส่ง [@ds-marc] ไม่ใช่ตัวที่เลื่อนวันส่งในใบขาย เวลาหยิบและเวลาขึ้นของที่ใช้คำนวณวันส่งมาจาก shipping point, route, กลุ่มน้ำหนัก และ Loading group [@help-9dbdba53] บริษัทส่วนใหญ่จึงเว้นสามช่องนี้ว่าง

### น้ำหนัก, Serial number, Profit Center

Weight unit ต้องมีเมื่อเปิดแท็บนี้ ระบบก๊อปไปใบขายและแก้ในใบขายไม่ได้ [@help-1d15c453] ใบขาย 10 PC จึงมีน้ำหนักรวม 145 KG ถ้าคนกรอกคิดเป็นกรัมแล้วใส่ 14,500 โดยหน่วยยังเป็น KG ใบส่งของจะหนัก 145 ตัน และฝ่ายขนส่งจองรถผิดคัน

Serial number profile ใช้ได้เฉพาะวัสดุที่ Base Unit นับเป็นชิ้น (`M3 419`) [@ds-m3] profile บอกว่าต้องระบุ serial ตอนใด เช่น ตอนส่งของ ค่าอยู่ใน `T377P` ตั้งที่ `OIS2` วิธีใช้อยู่บทที่ 21

Profit Center ในช่องนี้เป็นฟิลด์เดียวกับที่ Costing 1 และ General Plant Data / Storage 2 ใครกรอกที่แท็บไหนก็เปลี่ยนที่เดียวกัน เอกสารที่ออกไปแล้วไม่เปลี่ยนตาม

## Foreign trade: Export

ใช้เมื่อส่งออกหรือต้องรายงานพิกัดศุลกากร ขายในประเทศล้วนไม่ต้องเปิดแท็บนี้

```sapgui
caption: "Foreign trade: Export ของ ECC ถ้าส่งตู้เหล็กไปลาว (พิกัดเป็นตัวอย่าง ให้ฝ่ายศุลกากรยืนยัน)"
tcode: ""
title: "Create Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Sales: sales org. 1", "Sales: sales org. 2", "Sales: General/Plant", "Foreign trade: Export", "Sales text"]
active: 3
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 36}]
      - [{l: Plant, v: "1000", w: 5, ro: true, d: Rayong Plant}]
  - group: Foreign trade data
    rows:
      - [{l: Comm./imp. code no., v: "94031000", w: 18, f4: true, d: "Metal furniture, office", n: 1}]
      - [{l: "CAS number (pharm.)", v: "", w: 16, f4: true}, {l: PRODCOM no., v: "", w: 10, f4: true}]
      - [{l: Control code, v: "", w: 16, f4: true}]
  - group: Origin / EU market organization / preferences
    rows:
      - [{l: Country of origin, v: TH, w: 4, f4: true, d: Thailand, n: 2}, {l: Region of origin, v: "", w: 4, f4: true}]
      - [{l: CAP prod. group, v: "", w: 11, f4: true}]
  - group: Legal control
    rows:
      - [{l: Exemption certificate, v: "", w: 2, f4: true}, {cb: false, l: Military goods, n: 3}]
status: {k: S, t: ""}
notes:
  - "`MARC-STAWN` ใน ECC ตรวจกับตาราง `T604` ตามประเทศของ plant"
  - "`MARC-HERKL` ประเทศที่ผลิต ไม่ใช่ประเทศที่ส่งออก สินค้าซื้อมาขายไปต้องถามจัดซื้อ"
  - "`MARC-ITARK` สินค้าควบคุมทางทหาร"
```

ข้อมูลเก็บระดับ plant เพราะพิกัดขึ้นกับประเทศของ plant รหัสที่ไม่มีในประเทศนั้นจะขึ้น `M3 579` [@ds-m3] Country of origin กับ Comm. code เป็นชุดเดียวกับแท็บ Foreign trade: Import ของจัดซื้อ [@help-2c07b853] ใครกรอกก่อน อีกฝ่ายก็เห็น

::: s4 แท็บเปลี่ยนชื่อ และพิกัดมีวันที่มีผล
S/4HANA ใช้คำว่า International Trade บนแท็บของ `MM02` และ `MM03` [@help-3b67d0f4] การกำหนด commodity code ทำแบบมีช่วงวันที่ผ่านแอป Classify Products - Commodity Codes และผูกตาม numbering scheme ของประเทศ [@help-0b1ba157] โปรแกรมเดิมที่อ่าน `MARC-STAWN` ตรง ๆ ต้องตรวจใหม่ก่อนใช้
:::

## Sales text

ข้อความขายเก็บต่อ distribution chain และต่อภาษา ระบบก๊อปลงเอกสารขายให้เอง แล้วแก้เฉพาะใบได้ [@help-2015c453] ใช้กับข้อความที่ลูกค้าต้องเห็น เช่น ขนาดหรือเงื่อนไขรับประกัน

```sapgui
caption: Sales text แยกภาษา ลูกค้าต่างชาติได้ข้อความตามภาษาของลูกค้า
tcode: ""
title: "Create Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Sales: sales org. 1", "Sales: sales org. 2", "Sales: General/Plant", "Foreign trade: Export", "Sales text"]
active: 4
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 36}]
      - [{l: Sales Org., v: "1000", w: 5, ro: true, d: Thai Cabinet Sales}]
      - [{l: Distr. Chl, v: "10", w: 5, ro: true, d: Wholesale}]
  - table:
      cols: [{h: Language, w: 12}, {h: Sales text, w: 66}]
      rows:
        - {c: [{v: English, n: 1}, "Steel cabinet, 2 doors, powder coated, 3 shelves."], sel: true}
        - [Thai, "ตู้เหล็ก 2 บาน พ่นสีฝุ่น มีชั้นวาง 3 ชั้น"]
status: {k: S, t: ""}
notes:
  - "หนึ่งภาษามีได้หนึ่งข้อความต่อ distribution chain"
```

ข้อความจะไปพิมพ์บนใบเสนอราคาหรือ invoice หรือไม่ ขึ้นกับ text determination และแบบฟอร์ม ตั้งฝั่ง SD ถ้ากรอกครบแล้วไม่พิมพ์ ให้ดูที่ใบขายก่อนว่าข้อความมาถึงบรรทัดหรือยัง ถ้ามาแล้วปัญหาอยู่ที่แบบฟอร์ม

ถ้าโหลดข้อความจำนวนมาก จำไว้ว่าจอนี้ไม่รองรับ batch input ในรูปแบบปกติ [@help-2015c453] ให้ใช้ BAPI หรือฟังก์ชัน `SAVE_TEXT` ตามบทที่ 24

## ขยายไปช่องทางที่สอง

บริษัทเริ่มขายผ่านโมเดิร์นเทรด เปิดช่องทาง 20 (สมมติ) สั่งขั้นต่ำ 20 PC เปิด `MM01` ใส่ FG-CABINET-001 เลือกเฉพาะ Sales: sales org. 1, Sales: sales org. 2 และ Sales text ไม่ต้องเลือก General/Plant เพราะข้อมูลระดับ plant ใช้ร่วมกันอยู่แล้ว

```sapgui
caption: Extend ไปช่องทาง 20 โดยคัดลอกจากช่องทาง 10 ของวัสดุตัวเดียวกัน
dialog:
  title: Organizational Levels
  body:
    - cols2:
        - - group: Organizational levels
            rows:
              - [{l: Sales Org., v: "1000", w: 6, f4: true}]
              - [{l: Distr. Channel, v: "20", w: 4, f4: true, hot: true, n: 1}]
        - - group: Copy from
            rows:
              - [{l: Sales Org., v: "1000", w: 6, f4: true}]
              - [{l: Distr. Channel, v: "10", w: 4, f4: true, n: 2}]
  buttons: [{t: Continue, ok: true}, "Select View(s)", {t: Cancel, cancel: true}]
notes:
  - "ระดับใหม่ที่ยังไม่มีแถวใน `MVKE`"
  - "คอลัมน์นี้ขึ้นเมื่อใส่ FG-CABINET-001 ในช่อง Copy from ของหน้าแรกด้วย"
```

ค่าที่ได้มาจากช่องทาง 10 ทั้งหมด ให้แก้ Min. order qty เป็น 20 แล้วบันทึก ผลคือ `MVKE` มีสองแถว

| `MVKE-VKORG` | `MVKE-VTWEG` | `MVKE-DWERK` | `MVKE-AUMNG` | `MVKE-MTPOS` | `MVKE-KTGRM` |
|---|---|---|---|---|---|
| 1000 | 10 | 1000 | 5 | NORM | 03 |
| 1000 | 20 | 1000 | 20 | NORM | 03 |

ยังขาดอีกสองอย่างก่อนขายได้จริง คือราคาของช่องทาง 20 และ customer master ในช่องทาง 20 ถ้า Sales Org กับช่องทางยังไม่ถูกเปิดใน customizing `MM01` จะแจ้ง `M3 460` [@ds-m3]

### Common distribution channel: ไม่ต้อง extend ก็ได้

ถ้าหลายช่องทางใช้ข้อมูลเหมือนกันหมด ให้ชี้ทุกช่องทางไปที่ช่องทางเดียวแล้วดูแลที่เดียว SAP เรียกว่า common distribution channel ใช้ได้กับ customer, material master และราคา [@help-8b6fbd53] ตั้งที่ `VOR1` เก็บใน `TVKOV` แยกสองช่อง [@ds-tvkov]

```flow
caption: ช่องทาง 30 ไม่มีแถวใน MVKE ของตัวเอง ใบขายอ่านแถวของช่องทาง 10
nodes:
  - {id: s10, at: [0, 0], t: "ใบขาย ช่องทาง 10", k: sd}
  - {id: s30, at: [0, 1], t: "ใบขาย ช่องทาง 30", k: sd}
  - {id: s20, at: [0, 2], t: "ใบขาย ช่องทาง 20", k: sd}
  - {id: map, at: [1, 1], t: TVKOV, s: "VOR1", fields: ["*VTWEG = 30", "VTWKU = 10 master", "VTWKO = 10 ราคา"]}
  - {id: m10, at: [2, 0], t: "MVKE ช่องทาง 10", s: "AUMNG = 5", k: table}
  - {id: m20, at: [2, 2], t: "MVKE ช่องทาง 20", s: "AUMNG = 20", k: table}
edges:
  - [s10, m10, อ่านตรง]
  - [s30, map]
  - [map, m10, อ่านแทน, {o: r, i: b}]
  - [s20, m20, อ่านตรง]
```

`TVKOV-VTWKU` คือช่องทางอ้างอิงของ customer และ material master ส่วน `TVKOV-VTWKO` คือช่องทางอ้างอิงของราคา แยกกันได้ บริษัทที่สินค้าเหมือนกันแต่ราคาต่างกันจึงตั้ง VTWKU ร่วม แต่ปล่อย VTWKO ของแต่ละช่องทางเป็นตัวเอง Division ทำแบบเดียวกันได้ที่ `VOR2`

::: warn ตั้ง common channel ตั้งแต่ต้น
เปลี่ยนการชี้หลังมีข้อมูลแล้ว แถวเดิมใน `MVKE` ของช่องทางนั้นจะไม่ถูกอ่านอีก แต่ยังอยู่ในตาราง คนเปิด `SE16N` แล้วเห็นค่าเก่าจะเข้าใจผิดว่าระบบใช้ค่านั้น
:::

## หยุดขายโดยไม่ลบวัสดุ

มีสองช่องที่ใช้หยุดขาย X-distr.chain status (`MARA-MSTAV`) มีผลทุกช่องทาง DChain-spec. status (`MVKE-VMSTA`) มีผลช่องทางเดียว ระบบดูทั้งสองพร้อมวันที่เริ่มมีผล [@help-3415c453] รหัสสถานะแต่ละตัวกำหนดแยกตามชนิดเอกสารว่าจะห้ามหรือแค่เตือน เช่น ใบเสนอราคา ใบสั่งขาย ใบคืน และ delivery แต่ไม่มีช่องสำหรับ invoice [@help-258bc953; @ds-tvms] ความหมายของรหัสอยู่ใน `TVMS`

ใช้สถานะที่ห้ามใบขายใหม่แต่ไม่ห้าม delivery จะปิดการขายโดยออเดอร์ค้างยังส่งและออกบิลต่อจนจบ ส่วน deletion flag ระดับ distribution chain แรงกว่า ระบบจะฟ้องเมื่อใส่วัสดุในใบขายหรือ delivery [@help-228bc953] เรื่องสถานะระดับอื่นอยู่บทที่ 15

## อาการที่เจอบ่อยจาก Sales view

| ข้อความ | สาเหตุใน material master | แก้ที่ |
|---|---|---|
| `V1 382` Material … is not defined for sales org. … | ไม่มีแถว `MVKE` ของช่องทางที่อ่านจริง (ดู `TVKOV-VTWKU`) | `MM01` extend Sales view |
| `V1 391` Material … does not exist in plant … | มี Sales view แต่ไม่มีข้อมูล plant ที่จะส่ง | `MM01` extend plant หรือแก้ Delivering Plant |
| `V1 384` Sales unit … is not defined for item … | ไม่มีอัตราแปลงของหน่วยที่คีย์ | Additional data > Units of measure |
| `V1 320` No item category available (Table T184 …) | Item category group ไม่เข้าคู่กับประเภทใบขาย | แก้ `MVKE-MTPOS` หรือ `VOV4` |
| `V1 192` Serial number profile is missing … | บรรทัดต้องใช้ serial แต่ `MARC-SERNP` ว่าง | `MM02` General/Plant |
| `V1 406` Material … is marked for deletion | ติด deletion flag | `MM06` เอาออกถ้าตั้งใจขายต่อ |

ข้อความทั้งหมดมาจาก message class V1 [@ds-v1] แก้ master แล้วบรรทัดที่คีย์ไว้ก่อนอาจยังถือค่าเดิม ให้ลบบรรทัดแล้วคีย์ใหม่ หรือสั่งคำนวณราคาใหม่ในใบขาย

::: check ก่อนส่งมอบวัสดุให้ฝ่ายขาย
- Item category group ตรงกับวิธีขาย ไม่ใช่ค่าที่ติดมากับต้นแบบ
- Tax classification ครบทุกประเทศที่ขึ้นบนจอ และบัญชียืนยันแล้ว
- Acct assignment grp ไม่ว่าง
- Loading group และ Availability check มีค่าในทุก plant ที่ส่งของ
- มีราคาใน `VK13` ของช่องทางเดียวกัน และวันที่ยังไม่หมดอายุ
- ลองสร้างใบขายใน `VA01` จนถึง Conditions แล้วออกโดยไม่บันทึก
:::
