# Sales Views

ถ้าวัสดุยังไม่มี Sales view ฝ่ายขายจะคีย์วัสดุนั้นลงใบขายไม่ได้ ระบบขึ้น `V1 382` ทันทีที่ใส่เลขวัสดุ [@ds-v1] ข้อมูลฝั่งขายมีห้าแท็บและเก็บคนละระดับ บางช่องมีผลกับช่องทางขายเดียว บางช่องมีผลกับทุกช่องทาง ก่อนแก้ค่าจึงต้องรู้ว่าช่องนั้นอยู่ระดับไหน

บทนี้กรอก Sales view ของ FG-CABINET-001 (ตู้เหล็ก 2 บาน) ให้ขายได้จาก Sales Org 1000 ช่องทาง 10 แล้วเพิ่มช่องทางที่สอง ส่วนใบขายเอาค่าเหล่านี้ไปใช้อย่างไรจนถึงใบแจ้งหนี้ อ่านต่อได้ในบทที่ 20 รหัสกลุ่มต่าง ๆ บนจอเป็นค่าของบริษัทตัวอย่าง ระบบของคุณอาจใช้รหัสอื่น

## ห้าแท็บ สี่ระดับข้อมูล

SAP แยกข้อมูลขายเป็นสองชั้น ชั้นแรกผูกกับ Sales Org และ Distribution Channel เช่น Delivering Plant, Sales unit และจำนวนสั่งขั้นต่ำ ชั้นที่สองผูกกับ plant [@help-078bc953] นอกจากสองชั้นนี้ยังมีบางช่องที่ใช้ร่วมกันทั้ง client และมีรหัสภาษีที่แยกตามประเทศ แท็บเดียวจึงบันทึกลงหลายตาราง

| แท็บ | ระดับที่ต้องระบุ | บันทึกลงตาราง | ใครควรกรอก |
|---|---|---|---|
| Sales: sales org. 1 | Sales Org., Distr. Channel | `MVKE`, ตารางภาษี `MLAN` และบางช่องของ `MARA` | ฝ่ายขาย ส่วนภาษีให้บัญชียืนยัน |
| Sales: sales org. 2 | Sales Org., Distr. Channel | `MVKE` และช่อง Gen. item cat. grp ใน `MARA` | ฝ่ายขาย ร่วมกับบัญชีรายได้ |
| Sales: General/Plant | Plant | `MARC` และบางช่องของ `MARA` | ฝ่ายจัดส่ง ร่วมกับฝ่ายวางแผน |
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
  - "ใช้กับแท็บ Sales: General/Plant และ Foreign trade: Export ถ้าเว้นว่าง ช่องระดับ plant ในสองแท็บนี้จะไม่ขึ้นให้กรอก"
  - "หน่วยงานขาย เก็บที่ `MVKE-VKORG`"
  - "ช่องทางขาย เก็บที่ `MVKE-VTWEG` แต่ละช่องทางตั้งราคาและจำนวนขั้นต่ำต่างกันได้ ถ้าช่องทางนี้ใช้ master data ร่วมกับช่องทางอื่น ให้ใส่ช่องทางหลัก (ดูหัวข้อ Common distribution channel)"
```

ถ้าอยากรู้ว่าวัสดุตัวไหนยังไม่มี Sales view ให้เปิด `MM50` แล้วเลือกรหัส `V` ซึ่งเป็น maintenance status ของข้อมูลขาย [@help-0a8bc953]

::: note จอนี้ไม่ถาม Division
Sales area ในใบขายประกอบด้วย Sales Org, Distribution Channel และ Division แต่ material master ถามแค่สองอย่างแรก เพราะวัสดุหนึ่งตัวมี Division ได้ค่าเดียว ค่านี้เก็บที่ `MARA-SPART` และใช้ร่วมกันทั้ง client
:::

## Sales: sales org. 1

แท็บนี้กำหนดหน่วยที่ขาย plant ที่ส่งของ รหัสภาษี และจำนวนสั่งขั้นต่ำ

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
  - "**Division** มีค่าเดียวทั้ง client เปลี่ยนแล้วกระทบทุก Sales Org เก็บที่ `MARA-SPART`"
  - "**Sales unit** หน่วยที่ระบบเสนอในใบขาย ถ้าเว้นว่างระบบใช้ Base Unit เก็บที่ `MVKE-VRKME`"
  - "**DChain-spec. status** ใส่เมื่อต้องการหยุดขายเฉพาะช่องทางนี้ เก็บที่ `MVKE-VMSTA` ส่วน X-distr.chain status (`MARA-MSTAV`) หยุดขายทุกช่องทาง"
  - "**Delivering Plant** plant ที่ระบบเสนอให้ส่งของ เก็บที่ `MVKE-DWERK`"
  - "**Cash discount** ติ๊กเมื่อยอดขายวัสดุนี้นำไปคิดส่วนลดเงินสดได้ เก็บที่ `MVKE-SKTOF`"
  - "**Conditions** ปุ่มลัดไปบันทึกราคาขาย ตัวราคาไม่ได้เก็บใน view นี้"
  - "**Tax classification** เก็บที่ `MLAN` แยกตามประเทศ ไม่ได้แยกตาม Sales Org"
  - "**Min. order qty** ถ้าลูกค้าสั่งน้อยกว่านี้ระบบจะเตือน เก็บที่ `MVKE-AUMNG`"
  - "**Delivery unit** ส่งได้เป็นจำนวนเท่าของค่านี้ เก็บที่ `MVKE-SCMNG` คู่กับหน่วย `MVKE-SCHME`"
```

### หน่วยขายและจำนวนขั้นต่ำ

ใส่ Sales unit เฉพาะเมื่อฝ่ายขายใช้คนละหน่วยกับที่คลังนับ เช่น คลังนับเป็น PC แต่ขายเป็น SET ถ้ายังไม่เคยมีหน่วยนั้น ระบบจะเปิดกล่องให้ใส่อัตราแปลงเทียบกับ Base Unit [@help-138bc953] อัตรานี้เก็บที่ `MARM` และใช้ร่วมกันทั้ง client

หน่วยที่ใส่ไว้เป็นแค่ค่าเสนอ คนคีย์ใบขายเปลี่ยนเป็นหน่วยอื่นที่มีอัตราแปลงแล้วได้ [@help-138bc953] ถ้าไม่ต้องการให้เปลี่ยน ให้ติ๊ก Sales unit not var. (`MVKE-VAVME`)

ช่องในกลุ่ม Quantity stipulations ส่วนใหญ่ทำได้แค่เตือน ไม่ได้ห้าม

| ช่อง | ตัวอย่าง | ระบบทำอะไร |
|---|---|---|
| Min. order qty `MVKE-AUMNG` | ใส่ 5 PC แล้วลูกค้าสั่ง 3 PC | ขึ้นคำเตือน `V1 001` แต่บันทึกใบขายต่อได้ [@help-138bc953; @ds-v1] ค่านี้นับเป็น Base Unit แม้ Sales unit เป็นหน่วยอื่น [@ds-mvke] |
| Min. dely qty `MVKE-LFMNG` | ใส่ 5 PC แล้วจัดส่ง 3 PC | ขึ้นคำเตือน `VL 362` ตอนทำ delivery แต่ทำต่อได้ [@help-138bc953; @ds-vl] |
| Delivery unit `MVKE-SCMNG` | ใส่ 5 PC | ส่งได้ทีละ 5, 10 หรือ 15 PC แต่ส่ง 12 PC ไม่ได้ [@help-138bc953] ใบขายขึ้น `V1 002` และตอนทำ delivery ขึ้น `VL 365` [@ds-v1; @ds-vl] |
| Rounding Profile `MVKE-RDPRF` | ขายเต็มชั้นหรือเต็มพาเลต | ปัดจำนวนในใบขายตาม profile ที่ตั้งไว้ |

ถ้าใส่ Min. dely qty มากกว่า Min. order qty ระบบเตือน `M3 484` [@ds-m3] เพราะลูกค้าที่สั่งพอดีขั้นต่ำจะส่งของให้ไม่ได้

::: warn Min. order qty ห้ามออเดอร์เล็กไม่ได้
ระบบแค่เตือน คนคีย์กด Enter ผ่านได้ ถ้าบริษัทต้องการห้ามจริง ต้องให้ทีม SD ทำเพิ่ม เช่น เขียน user exit (โค้ดเสริมที่บริษัทใส่เอง) หรือตั้งค่าธรรมเนียมออเดอร์เล็กใน pricing
:::

### Delivering Plant: ระบบหาจากสามที่

เมื่อคีย์บรรทัดในใบขาย ระบบหา plant จากสามแหล่งตามลำดับนี้ เจอที่ไหนก่อนก็เสนอค่านั้น [@help-168bc953; @help-b964b653]

1. Customer-material info record คือข้อมูลที่ตกลงกับลูกค้ารายนั้นสำหรับวัสดุตัวนั้น (`VD51`, `KNMT-WERKS` วิธีสร้างอยู่ในหัวข้อถัดไป)
2. Customer master ของ ship-to (`KNVV-VWERK`) ใช้เมื่อวัสดุมีข้อมูลที่ plant นั้น
3. Material master (`MVKE-DWERK`)

Delivering Plant ในแท็บนี้จึงถูกใช้เป็นลำดับสุดท้าย สมมติลูกค้า 200001 ผูกไว้กับ plant 1100 คลังบางนา และ FG-CABINET-001 มีข้อมูลที่ 1100 ใบขายจะส่งจาก 1100 แม้ช่องนี้ใส่ 1000 ไว้ ถ้าทั้งสามที่ไม่มีค่า คนคีย์ต้องใส่ plant เองทุกบรรทัด

plant ที่ใส่ได้ต้องอยู่ในตาราง `TVKWZ` ซึ่งกำหนดว่า Sales Org กับช่องทางนี้ขายจาก plant ใดได้บ้าง [@ds-tvkwz] ดูและตั้งได้ที่ `OVX6` ถ้าวัสดุยังไม่มีข้อมูลที่ plant นั้น ระบบขึ้น `M3 619` [@ds-m3] ให้ extend วัสดุไป plant นั้นก่อน (บทที่ 5) หรือสร้างพร้อมกันในรอบเดียว

### ข้อมูลเฉพาะลูกค้าต่อวัสดุ: VD51

ลูกค้ารายใหญ่มักเรียกสินค้าด้วยรหัสของเขาเอง ให้เก็บรหัสนั้นไว้ใน customer-material info record คนคีย์ใบขายจะพิมพ์รหัสของลูกค้าได้เลย แล้วระบบหาวัสดุของเราให้ [@help-3c8bc953] ข้อมูลนี้แยกตามลูกค้า Sales Org และ Distribution Channel [@help-3f8bc953] สมมติ 200001 เรียกตู้นี้ว่า OFM-CAB-02 (รหัสตัวอย่าง)

1. เปิด `VD51` ใส่ Customer `200001`, Sales Organization `1000`, Distribution Channel `10` แล้วกด Enter
2. ในจอ Overview ใส่ Material `FG-CABINET-001` และ Customer material `OFM-CAB-02` แล้วกด Enter ระบบเติมคำอธิบายของเราให้
3. เลือกบรรทัด แล้วกดไอคอนดูรายละเอียดเพื่อเปิด Item Screen กรอกช่องในตารางข้างล่างเฉพาะที่ตกลงกับลูกค้าไว้ ถ้าเว้นช่อง Plant ว่าง ระบบจะหา plant จากลูกค้าและวัสดุตามลำดับข้างบน
4. กลับมาที่จอ Overview ถ้ามีข้อความที่ต้องไปกับสินค้านี้ทุกครั้ง ใส่ที่เมนู Goto > Texts [@help-3f8bc953] แล้วกด Save
5. ทดสอบใน `VA01` ใส่ Sold-To Party 200001 แล้วใส่ OFM-CAB-02 แทนรหัสของเราที่แท็บ Ordering party ต้องได้ FG-CABINET-001 และได้ plant ตามที่ตั้งไว้ ถ้าถูกแล้วออกจากจอโดยไม่ต้อง Save

| ช่อง | เก็บที่ | ใช้ทำอะไร |
|---|---|---|
| Customer material | `KNMT-KDMAT` | รหัสที่ลูกค้าใช้เรียกวัสดุ |
| Customer description | `KNMT-POSTX` | ชื่อที่ลูกค้าใช้ |
| Plant | `KNMT-WERKS` | plant ที่ส่งให้ลูกค้ารายนี้ ใช้ก่อนค่าจากลูกค้าและวัสดุ เช่น 1100 ถ้าจะส่งจากบางนาเสมอ |
| Delivery priority | `KNMT-LPRIO` | ลำดับความสำคัญในการส่ง |
| Minimum delivery qty | `KNMT-MINLF` | จำนวนน้อยที่สุดต่อหนึ่ง delivery |
| Part.dlv./item, Max.part.deliveries | `KNMT-KZTLF`, `KNMT-ANTLF` | ยอมให้แบ่งส่งหรือไม่ และได้กี่ครั้ง |
| Underdel. Tolerance, Overdeliv. Tolerance | `KNMT-UNTTO`, `KNMT-UEBTO` | ส่งขาดหรือเกินได้กี่เปอร์เซ็นต์ |

ดูรายการทั้งหมดได้ที่ `VD59` ดูทีละลูกค้าที่ `VD53` และแก้ที่ `VD51` โดยใส่ลูกค้า Sales Org และ Distribution Channel ชุดเดิม

### Tax data: VAT ของไทย

ให้ใส่ Tax classification ให้ครบทุกแถวที่ขึ้นมา ค่าตัวอย่างของ SAP คือ 1 เสียภาษี และ 0 ไม่เสียภาษี [@help-d9bdd153] แต่บริษัทกำหนดรหัสเองได้ ถ้าไม่แน่ใจให้เปิด `MM03` ดูวัสดุกลุ่มเดียวกัน หรือถามบัญชีภาษี

คุณไม่ต้องเพิ่มแถวเอง ระบบขึ้นแถวให้ตามประเทศของ company code ที่ Sales Org สังกัด และประเทศของทุก plant ที่ Sales Org ใช้ส่งของ [@help-536bd053] บริษัทตัวอย่างมี plant ในไทยทั้งสองแห่งจึงมีแถวเดียวคือ TH ถ้าวันหนึ่งเปิดคลังที่สิงคโปร์ จอนี้จะมีแถว SG เพิ่ม และต้องกลับมาใส่ tax classification ของ SG ให้วัสดุเก่าทุกตัว

รหัส 1 ยังไม่ใช่อัตรา 7% ตอนขาย ระบบหาอัตราภาษีจากสามอย่าง คือเป็นการขายในประเทศหรือข้ามประเทศ tax classification ของลูกค้า และ tax classification ของวัสดุ [@help-ce8dc953] แล้วเอาทั้งสามไปค้น condition record ซึ่งเป็นแถวที่เก็บอัตราไว้

```flow
caption: ระบบเอารหัสภาษีของวัสดุและของลูกค้าไปจับคู่ใน condition record จึงได้อัตรา 7%
nodes:
  - {id: org, at: [0, 0], t: "Plant ที่ส่งของ", s: "ประเทศต้นทาง TH", k: proc}
  - {id: mlan, at: [0, 1], t: MLAN, s: วัสดุต่อประเทศ, fields: ["*MATNR", "*ALAND = TH", "TAXM1 = 1"]}
  - {id: knvi, at: [0, 2], t: KNVI, s: ลูกค้าต่อประเทศ, fields: ["*KUNNR", "*ALAND = TH", "*TATYP", "TAXKD = 1"]}
  - {id: rec, at: [1, 1], t: "Condition record", s: "TH + ลูกค้า + วัสดุ", k: sd}
  - {id: res, at: [2, 1], t: "7% + tax code", s: "ลงในราคาของบรรทัด", k: fi}
edges:
  - [org, rec, ประเทศ]
  - [mlan, rec, วัสดุ]
  - [knvi, rec, ลูกค้า]
  - [rec, res, อัตรา]
```

ถ้าลืมใส่ tax classification ตอนสร้าง ระบบขึ้น `M3 015` "Maintain the tax classifications" ถ้าใส่รหัสที่ไม่มีใน `TSKM` จะเจอ `M3 014` [@ds-m3] ส่วน Tax ind. f. material (`MLAN-TAXIM`) เป็นช่องของฝั่งจัดซื้อ อยู่ในบทที่ 7

::: warn แก้ภาษีในช่องทางเดียว ช่องทางอื่นเปลี่ยนตาม
ตาราง `MLAN` แยกข้อมูลตามวัสดุ (`MLAN-MATNR`) กับประเทศ (`MLAN-ALAND`) เท่านั้น ไม่ได้แยกตาม Sales Org หรือ Distribution Channel [@ds-mlan] ถ้าฝ่ายขายช่องทาง 20 เปลี่ยน classification เป็น 0 ใบขายใหม่ของช่องทาง 10 จะไม่คิด VAT ด้วย ให้บัญชีภาษีเป็นคนอนุมัติช่องนี้เสมอ
:::

ถ้าสงสัยว่ารหัสที่ใส่จะได้อัตราถูกหรือไม่ ให้ไล่ตรวจตามลำดับนี้ ชื่อ Tax category บนจอปกติเป็นชื่อเดียวกับ condition type ภาษีในระบบขาย เช่น `MWST` [@help-b479d053] แต่ระบบที่ตั้งจาก template ของไทยอาจใช้ชื่ออื่น

1. `OVK1` ดูว่าประเทศ TH ใช้ tax category อะไรบ้างและอยู่ลำดับที่เท่าไร เก็บที่ `TSTL` [@help-536bd053; @ds-tstl] ลำดับที่ 1 เก็บรหัสไว้ใน `MLAN-TAXM1` ลำดับที่ 2 เก็บใน `MLAN-TAXM2`
2. `OVK4` ดูรหัส classification ของวัสดุที่ใช้ได้กับ category นั้น เก็บที่ `TSKM` [@help-d9bdd153; @ds-tskm]
3. `OVK3` ดูรหัสฝั่งลูกค้า เก็บที่ `TSKD` [@help-d9bdd153] แล้วเปิด customer master ดูว่าลูกค้าใช้รหัสอะไร
4. `VK13` ใส่ชื่อ category ในช่อง condition type แล้วดูว่าแถวที่เป็น TH ลูกค้า 1 วัสดุ 1 มีอัตราเท่าไรและใช้ tax code ใด ตัวอย่าง tax code ของไทยที่ SAP ให้มาคือ O1 ภาษีขาย 7% และ O0 ภาษีขาย 0% [@help-ec83d053]
5. `VA01` เปิดใบขายทดสอบ เข้าแท็บ Conditions ของบรรทัด แล้วดูว่ามีแถวภาษีขึ้นมา

### ราคาขายไม่ได้อยู่ใน Sales view

ผู้ใช้ใหม่มักหาช่องใส่ราคา 1,450.00 บาทในแท็บนี้แล้วไม่เจอ ราคาเก็บเป็น condition record แยกจาก material master กดปุ่ม **Conditions** ตอนสร้างหรือแก้วัสดุเพื่อไปบันทึกราคาได้เลย [@help-1d15c453] หรือให้ฝ่ายขายทำเองที่ `VK11` (บทที่ 20) ราคาที่แยกออกมาแบบนี้กำหนดวันเริ่มและวันสิ้นสุดได้ และตั้งให้ต่างกันตามลูกค้าได้

## Sales: sales org. 2

แท็บนี้มีแต่รหัสกลุ่ม ช่องที่ต้องใส่ให้ถูกมีสองช่อง คือ Item category group ซึ่งกำหนดว่าขายแบบไหน เช่น ส่งจากสต็อกหรือให้ผู้ขายส่งแทน และ Acct assignment grp ซึ่งกำหนดว่ารายได้ลงบัญชีไหน ช่องที่เหลือใช้กับราคาและรายงาน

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
      - [{l: Gen. item cat. grp, v: NORM, w: 6, f4: true, d: Standard item, n: 4}]
      - [{l: Item category group, v: NORM, w: 6, f4: true, d: Standard item, n: 5}]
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
  - "**Material pricing grp** ใช้ตั้งราคาหรือส่วนลดครั้งเดียวให้มีผลทั้งกลุ่ม เก็บที่ `MVKE-KONDM`"
  - "**Volume rebate group** ใช้คำนวณเงินคืนลูกค้าตามยอดซื้อ เก็บที่ `MVKE-BONUS`"
  - "**Acct assignment grp** ใช้หาบัญชีรายได้ตอนออก invoice เก็บที่ `MVKE-KTGRM`"
  - "**Gen. item cat. grp** ค่าระดับ client ระบบใช้เป็นค่าเสนอให้ช่อง Item category group เก็บที่ `MARA-MTPOS_MARA`"
  - "**Item category group** ค่าที่ใบขายใช้จริง เก็บที่ `MVKE-MTPOS`"
  - "**Pricing Ref. Matl** ใส่วัสดุอื่นเพื่อใช้ราคาของตัวนั้น เหมาะกับสินค้าที่ต่างกันแค่สี เก็บที่ `MVKE-PMATN`"
  - "**Product hierarchy** รหัสหมวดสินค้าเป็นชั้น ใช้ในราคา รายงาน และการวิเคราะห์กำไร เก็บที่ `MVKE-PRODH`"
  - "**Material group 1 ถึง 5** บริษัทกำหนดความหมายเอง เก็บที่ `MVKE-MVGR1` ถึง `MVKE-MVGR5`"
  - "**Product attribute** มีสิบช่อง ใช้จับคู่กับ attribute ใน customer master เพื่อกันไม่ให้ขายสินค้าที่ลูกค้ารายนั้นไม่รับ เริ่มที่ `MVKE-PRAT1`"
```

### Item category group กำหนดวิธีขาย

สินค้าปกติที่ส่งจากสต็อกใส่ NORM ส่วนวัสดุ NLAG และบริการ ระบบเสนอ DIEN ให้ เพราะต้องคิดราคาแต่ไม่ต้องตรวจสต็อก [@help-198bc953] ใบขายเอาค่านี้ไปรวมกับประเภทใบขาย เช่น OR ใบขายมาตรฐาน เพื่อหา **item category** ของบรรทัด ซึ่งบอกว่าบรรทัดนั้นคิดราคาหรือไม่ ตัดสต็อกหรือไม่ และออก invoice จากเอกสารใด [@help-198bc953; @help-dc89c953]

| ค่า | ใช้กับ | Item category ในใบขาย OR |
|---|---|---|
| NORM | สินค้าปกติ ส่งจากสต็อก | TAN |
| DIEN / LEIS | บริการ | TAD หรือ TAX แล้วแต่ตั้งไว้ |
| BANC | ของที่ซื้อเข้ามาเพื่อใบขายใบนั้นโดยเฉพาะ (individual purchase order) | TAB |
| BANS | ของที่ให้ผู้ขายส่งตรงถึงลูกค้า (third-party) | TAS |
| LEIH | บรรจุภัณฑ์ที่ลูกค้าต้องคืน เช่น พาเลต [@help-f265b653] | TAL |
| 0001 | ผลิตตามสั่ง (make-to-order) | TAK |
| 0002 | วัสดุที่ลูกค้าเลือกสเปกได้ (KMAT) | TAC |
| ERLA | ชุดสินค้าที่มี sales BOM คิดราคาและส่งของที่ตัวชุด [@help-5d66b653] | TAQ ที่บรรทัดตัวชุด |
| LUMF | ชุดสินค้าที่มี sales BOM คิดราคาและส่งของที่ชิ้นย่อย [@help-5d66b653] | TAP ที่บรรทัดตัวชุด |

ค่า TAN, TAS, TAB, TAC และ TAL ตรงกับเอกสาร SAP [@help-c864b653; @help-6f66b653; @help-5166b653; @help-3b1db853; @help-018cbf53] ค่าที่เหลือเป็นค่าที่มักพบในระบบที่ไม่ได้แก้ customizing ให้ตรวจค่าจริงของบริษัทที่ `VOV4` ส่วนบรรจุภัณฑ์ที่ใช้แล้วหมดไป เช่น กล่องกระดาษ ให้ใช้กลุ่ม VERP อย่าใช้ LEIH ระบบจะหา item category ให้ตอนสร้าง delivery เช่น HUPM [@help-018cbf53]

ช่องนี้ตั้งแยกกันในแต่ละช่องทางขาย สินค้าตัวเดียวกันจึงส่งจากสต็อกในช่องทาง 10 และให้ผู้ขายส่งตรงในช่องทาง 20 ได้ ใบขายอ่านค่าจาก `MVKE-MTPOS` ส่วน Gen. item cat. grp เป็นแค่ค่าเสนอตอนเปิด Sales view ใหม่ ถ้าแก้ช่อง Gen. item cat. grp ภายหลัง ค่าในช่องทางที่สร้างไว้แล้วจะไม่เปลี่ยนตาม

### Account assignment group: รายได้ลงบัญชีไหน

FG-CABINET-001 ใช้ 03 สินค้าสำเร็จรูป ส่วน TG-LOCK-001 ที่ซื้อมาขายไปใช้ 01 รายได้สองประเภทนี้จึงแยกบัญชีกันได้เองโดยไม่ต้องมีใครคีย์เลขบัญชี ตอนส่ง invoice เข้าบัญชี ระบบหา G/L รายได้จาก chart of accounts, Sales Org, กลุ่มบัญชีของลูกค้า, กลุ่มบัญชีของวัสดุ และ account key [@help-a270b653]

ถ้าเว้นว่าง ยังออก invoice ได้ แต่ระบบอาจหาบัญชีรายได้ไม่เจอ invoice ใบนั้นจึงค้างอยู่และไม่เข้า FI [@help-a570b653] ถ้าบริษัทตั้งบัญชีสำรองที่ไม่ดูกลุ่มวัสดุไว้ invoice จะผ่าน แต่รายได้อาจลงผิดบัญชีโดยไม่มีข้อความเตือน การแก้ material master ทีหลังไม่ช่วย invoice เก่า เพราะ invoice คัดลอกค่าไปตั้งแต่ตอนสร้างแล้ว ทางป้องกันคือให้ทีม customizing ตั้งช่องนี้เป็นช่องบังคับ (บทที่ 23) ดูรายชื่อกลุ่มได้ในตาราง `TVKM`

### Product hierarchy และกลุ่มอื่น

Product hierarchy เป็นรหัสที่บอกว่าสินค้าอยู่หมวดไหน ยาวได้ 18 ตัว ตัวอย่างใน SAP Help แบ่งเป็นสามชั้น ชั้นละ 5, 5 และ 8 ตัว [@help-108bc953] ค่าบนจอ `000010000100000001` จึงอ่านได้แบบนี้

| ชั้น | รหัสสะสม | ความหมายในบริษัทตัวอย่าง |
|---|---|---|
| 1 | 00001 | เฟอร์นิเจอร์เหล็ก |
| 2 | 00001 00001 | ตู้เหล็ก |
| 3 | 00001 00001 00000001 | ตู้ 2 บาน |

รหัสทั้งหมดเก็บในตาราง `T179` โดย `T179-STUFE` บอกว่าเป็นชั้นที่เท่าไร [@ds-t179] ต้องสร้างรหัสที่ `OVSV` หรือให้ทีม customizing สร้างก่อน จึงจะเลือกบนจอได้ ถ้าพิมพ์รหัสที่ไม่มี ระบบขึ้น `MM 183` [@ds-mm]

ช่อง Product hierarchy มีสองที่ คือที่ Basic data 1 (`MARA-PRDHA`) กับที่แท็บนี้ (`MVKE-PRODH`) ระบบเสนอค่าจากช่องแรกให้ช่องที่สอง (`M3 416`) แต่ใบขายใช้ค่าจากช่องที่สอง ถ้าย้ายหมวดสินค้าที่ Basic data 1 ระบบจะขึ้น `M3 415` ให้ไปตรวจค่าของทุก Sales Org เอง [@ds-m3] เมื่อรายงานยอดขายสองฉบับแยกหมวดสินค้าไม่ตรงกัน ให้ตรวจสองช่องนี้ก่อน

| ช่อง | ใช้ทำอะไร | ถ้าไม่ใส่ |
|---|---|---|
| Material pricing grp `MVKE-KONDM` | ตั้งส่วนลดหรือราคาแถวเดียวให้มีผลทั้งกลุ่ม รหัสกลุ่มอยู่ใน `T178` | ส่วนลดที่ตั้งตามกลุ่มไม่มีผลกับวัสดุนี้ |
| Volume rebate group `MVKE-BONUS` | จัดกลุ่มสินค้าที่ร่วมโปรแกรมเงินคืน รหัสกลุ่มอยู่ใน `TVBO` | วัสดุนี้ไม่ถูกนับในเงินคืนที่ตั้งตามกลุ่ม |
| Matl statistics grp `MVKE-VERSG` | กำหนดว่าจะส่งยอดเข้า LIS ซึ่งเป็นระบบสถิติเดิมของ SAP หรือไม่ [@help-009ccf53] | รายงาน LIS (T-code ขึ้นต้นด้วย MC) ไม่มียอดของวัสดุนี้ |
| Commission group `MVKE-PROVG` | ใช้เป็นเงื่อนไขคำนวณค่าคอมมิชชัน | ไม่มีผล ถ้าบริษัทไม่ได้คิดค่าคอมมิชชันใน SD |

::: s4 S/4HANA: เงินคืนตามยอดซื้อใช้ condition contract
S/4HANA คำนวณเงินคืนลูกค้าด้วย Condition Contract Management [@help-4ed7c600] ช่อง Volume rebate group ยังอยู่บนจอ แต่ก่อนให้ผู้ใช้กรอก ควรถามทีมขายว่า condition contract ของบริษัทใช้กลุ่มนี้เป็นเงื่อนไขหรือไม่
:::

## Sales: General/Plant

แท็บนี้เก็บค่าแยกตาม plant ไม่ได้แยกตามช่องทางขาย ส่วนน้ำหนักกับ Transportation group ใช้ร่วมกันทั้ง client จึงกรอกได้แม้ไม่ใส่ plant [@help-1d15c453]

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
  - "**Gross Weight** น้ำหนักรวมหีบห่อต่อ 1 Base Unit ใช้คิดน้ำหนักใบส่งของและค่าขนส่ง เก็บที่ `MARA-BRGEW`"
  - "**Availability check** ถ้าว่าง ใบขายจะตรวจสต็อกไม่ได้ เก็บที่ `MARC-MTVFP`"
  - "**Batch management** เป็นช่องเดียวกับในแท็บ Purchasing และ Plant data / stor. 1 เปิดใช้แล้วปิดยาก ดูบทที่ 10 และ 21"
  - "**Trans. Grp** ใช้หา route มีค่าเดียวทั้ง client เก็บที่ `MARA-TRAGR`"
  - "**LoadingGrp** ใช้หา shipping point ถ้าว่างระบบมักหาไม่เจอ เก็บที่ `MARC-LADGR`"
  - "**Neg. stocks** ยอมให้สต็อกติดลบ ปกติไม่เปิดกับสินค้าขาย เก็บที่ `MARC-XMCNG` ดูบทที่ 10"
  - "**Profit Center** ใบขาย ใบส่งของ และรายการบัญชีดึงค่านี้ไปใช้ เก็บที่ `MARC-PRCTR`"
  - "**SerialNoProfile** ใส่เมื่อต้องคุมเลข serial รายชิ้น เก็บที่ `MARC-SERNP`"
```

### Availability check

ช่องนี้กำหนดว่าตอนคีย์ใบขาย ระบบจะตรวจหรือไม่ว่ามีของพอส่ง สินค้าสำเร็จรูปควรใช้ 02 เพราะคนวางแผนจะเห็นว่าความต้องการมาจากใบขายใบไหน อีกเหตุผลคือ MRP Live ใน S/4HANA รวม 1605 ไม่รองรับค่าที่รวมยอดอย่าง 01 [@help-b53c0156; @help-1d4ee551-1605]

| ค่า | ความหมาย | ผลในใบขาย |
|---|---|---|
| 01 | Daily requirements | ตรวจสต็อกโดยดู replenishment lead time ด้วย และส่งความต้องการให้ MRP เป็นยอดรวมต่อวัน `MD04` จึงไม่บอกเลขใบขาย [@help-31386978; @help-2c24bf53] |
| 02 | Individual requirements | ตรวจสต็อกโดยไม่ดู replenishment lead time และส่งความต้องการแยกทีละใบ `MD04` จึงแสดงเลขใบขาย [@help-31386978; @help-2c24bf53] |
| KP | No check | ไม่ตรวจสต็อก ยืนยันเต็มจำนวนเสมอ |

Replenishment lead time คือเวลาที่ใช้ผลิตหรือซื้อของมาเติม ค่ามาตรฐานของ 01 ดูเวลานี้ จึงตรวจของถึงแค่วันสุดท้ายของช่วงเติมของ ใบขายที่ขอไกลกว่านั้นได้รับการยืนยันแม้ยังไม่มีของ เพราะระบบถือว่าเติมทัน [@help-5a63b753] ของที่ผลิตเองใช้ Tot. repl. lead time ในแท็บ MRP 3 (`MARC-WZEIT`) ถ้าเว้นว่าง ระบบใช้ In-house production time แทน [@help-76adce53] ซึ่งมักสั้นกว่าจริงและทำให้ยืนยันเร็วเกินไป ส่วนของที่ซื้อใช้เวลาจัดซื้อ เวลาส่งของ และเวลาตรวจรับ [@help-5a63b753]

ค่า 01, 02 และ KP มีชื่อใน customizing ว่า checking group เก็บใน `TMVF` ระบบเอาไปจับคู่กับ checking rule ของงานที่กำลังทำ (ใบขายหรือ delivery) เพื่อเลือกว่าจะนับสต็อกและรายการรับจ่ายใดบ้าง และจะดู replenishment lead time หรือไม่ [@help-3c7bbb53] ค่าของแต่ละคู่ดูและแก้ได้ที่ `OVZ9` บริษัทจึงตั้งให้ 01 กับ 02 ทำงานต่างจากตารางข้างบนได้ ช่องนี้เป็นช่องเดียวกับในแท็บ MRP 3 ถ้าฝ่ายวางแผนเปลี่ยนค่า วันยืนยันส่งที่ฝ่ายขายเห็นก็เปลี่ยนตาม (บทที่ 8)

### Transportation group และ Loading group

สองช่องนี้ชื่อคล้ายกันแต่ใช้หาคนละอย่าง Trans. Grp ใช้หา route คือเส้นทางขนส่งพร้อมเวลาเดินทาง ส่วน LoadingGrp ใช้หา shipping point คือจุดที่จัดของและส่งของออก

| หัวข้อ | Trans. Grp | LoadingGrp |
|---|---|---|
| ค่าในตัวอย่าง | 0001 ของวางบนพาเลต | 0002 ขึ้นของด้วยรถ forklift |
| เก็บที่ | `MARA-TRAGR` ค่าเดียวทั้ง client | `MARC-LADGR` แยกตาม plant |
| ใช้หาอะไร ร่วมกับอะไร | หา route ร่วมกับประเทศและโซนของต้นทางกับปลายทาง และ shipping condition [@help-601bbf53] | หา shipping point ร่วมกับ plant และ shipping condition [@help-8fd7e5ec] |
| ถ้าเว้นว่าง | หา route ไม่ได้ แต่ใบขายส่วนใหญ่ยังทำต่อได้ | หา shipping point ไม่ได้ ทำ delivery ไม่ได้จนกว่าจะใส่เองในใบขาย |

Setup time, Proc. time และ Base qty ใช้วางแผนกำลังคนของแผนกจัดส่ง [@ds-marc] บริษัทส่วนใหญ่เว้นสามช่องนี้ว่าง เพราะไม่มีผลกับวันส่งในใบขาย เวลาหยิบและเวลาขึ้นของที่ใช้คำนวณวันส่งมาจาก shipping point, route, กลุ่มน้ำหนัก และ Loading group [@help-9dbdba53]

### น้ำหนัก, Serial number, Profit Center

Weight unit เป็นช่องบังคับของแท็บนี้ เพราะระบบคัดลอกไปลงใบขายและแก้ในใบขายไม่ได้ [@help-1d15c453] ตู้หนักตัวละ 14.5 KG ใบขาย 10 PC จึงหนักรวม 145 KG ถ้าคนกรอกคิดเป็นกรัมแล้วใส่ 14,500 โดยหน่วยยังเป็น KG ใบส่งของจะหนัก 145 ตัน และฝ่ายขนส่งจะจองรถผิดขนาด

SerialNoProfile ใช้ได้เฉพาะวัสดุที่ Base Unit นับเป็นชิ้น ไม่อย่างนั้นระบบขึ้น `M3 419` [@ds-m3] profile กำหนดว่าต้องใส่เลข serial ในขั้นตอนใด เช่น ตอนส่งของ รายการ profile อยู่ใน `T377P` และตั้งที่ `OIS2` วิธีใช้อยู่ในบทที่ 21

Profit Center ช่องนี้เป็นฟิลด์เดียวกับใน Costing 1 และ General Plant Data / Storage 2 แก้ที่แท็บไหนก็เปลี่ยนพร้อมกันทุกแท็บ แต่เอกสารที่ออกไปแล้วไม่เปลี่ยนตาม

## Foreign trade: Export

เปิดแท็บนี้เมื่อส่งออกหรือต้องรายงานพิกัดศุลกากร ถ้าขายในประเทศอย่างเดียวไม่ต้องเปิด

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
  - "**Comm./imp. code no.** พิกัดศุลกากร ใน ECC ระบบตรวจกับตาราง `T604` ตามประเทศของ plant เก็บที่ `MARC-STAWN`"
  - "**Country of origin** ใส่ประเทศที่ผลิต อย่าใส่ประเทศที่ส่งออก ถ้าเป็นสินค้าซื้อมาขายไปให้ถามจัดซื้อ เก็บที่ `MARC-HERKL`"
  - "**Military goods** ติ๊กเมื่อเป็นสินค้าควบคุมทางทหาร เก็บที่ `MARC-ITARK`"
```

ข้อมูลแท็บนี้แยกตาม plant เพราะพิกัดขึ้นกับประเทศของ plant ถ้าใส่รหัสที่ไม่มีในประเทศนั้น ระบบขึ้น `M3 579` [@ds-m3] ช่อง Country of origin กับ Comm./imp. code no. เป็นช่องเดียวกับในแท็บ Foreign trade: Import ของจัดซื้อ [@help-2c07b853] ถ้าจัดซื้อกรอกไว้แล้ว ค่าจะขึ้นมาที่นี่ด้วย

::: s4 S/4HANA: แท็บเปลี่ยนชื่อ และพิกัดมีวันที่มีผล
แท็บนี้ใน S/4HANA ชื่อ International Trade [@help-3b67d0f4] ส่วนพิกัดใส่ผ่านแอป Classify Products - Commodity Codes ซึ่งระบุช่วงวันที่มีผลได้ และใช้ชุดรหัส (numbering scheme) ของแต่ละประเทศ [@help-0b1ba157] โปรแกรมเดิมที่อ่าน `MARC-STAWN` ตรง ๆ ต้องตรวจใหม่ก่อนใช้
:::

## Sales text

ใช้แท็บนี้กับข้อความที่ลูกค้าต้องเห็น เช่น ขนาดหรือเงื่อนไขรับประกัน ให้เลือกภาษาก่อนแล้วพิมพ์ข้อความของภาษานั้น ระบบคัดลอกข้อความไปลงเอกสารขายให้เอง และคนขายแก้เฉพาะใบได้ [@help-2015c453]

```sapgui
caption: Sales text เก็บแยกตามภาษา ลูกค้าต่างชาติจะได้ข้อความตามภาษาของลูกค้า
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
  - "แต่ละช่องทางขายมีข้อความได้หนึ่งชุดต่อหนึ่งภาษา"
```

ข้อความจะพิมพ์บนใบเสนอราคาหรือ invoice หรือไม่ ขึ้นกับการตั้งค่า text determination และแบบฟอร์มของฝั่ง SD ถ้ากรอกครบแล้วไม่พิมพ์ ให้เปิดใบขายดูก่อนว่าข้อความมาถึงบรรทัดหรือยัง ถ้ามาแล้ว ปัญหาอยู่ที่แบบฟอร์ม

ถ้าต้องโหลดข้อความจำนวนมาก จอนี้ใช้ batch input แบบปกติไม่ได้ [@help-2015c453] ให้ใช้ BAPI หรือฟังก์ชัน `SAVE_TEXT` ตามบทที่ 24

## ขยายไปช่องทางที่สอง

สมมติบริษัทเริ่มขายผ่านโมเดิร์นเทรด จึงเปิดช่องทาง 20 ที่ลูกค้าต้องสั่งอย่างน้อย 20 PC

1. เปิด `MM01` ใส่ FG-CABINET-001 ทั้งในช่อง Material และช่อง Copy from แล้วกด Enter
2. เลือกเฉพาะ Sales: sales org. 1, Sales: sales org. 2 และ Sales text ไม่ต้องเลือก Sales: General/Plant เพราะข้อมูลระดับ plant ใช้ร่วมกันอยู่แล้ว
3. ที่จอ Organizational Levels ใส่ช่องทาง 20 ฝั่งซ้าย และช่องทาง 10 ฝั่ง Copy from
4. ตรวจค่าที่คัดลอกมาทุกแท็บ แก้ Min. order qty เป็น 20 แล้ว Save แถบล่างจะขึ้น "Material FG-CABINET-001 created" แม้เป็นการ extend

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
  - "ช่องทางใหม่ที่กำลังจะสร้าง"
  - "ช่องทางต้นแบบ คอลัมน์นี้ขึ้นมาเมื่อใส่วัสดุในช่อง Copy from ของหน้าแรกแล้ว"
```

บันทึกแล้ว `MVKE` มีสองแถว ต่างกันที่จำนวนขั้นต่ำ

| `MVKE-VKORG` | `MVKE-VTWEG` | `MVKE-DWERK` | `MVKE-AUMNG` | `MVKE-MTPOS` | `MVKE-KTGRM` |
|---|---|---|---|---|---|
| 1000 | 10 | 1000 | 5 | NORM | 03 |
| 1000 | 20 | 1000 | 20 | NORM | 03 |

ก่อนขายได้จริงยังต้องมีอีกสองอย่าง คือราคาของช่องทาง 20 (`VK11`) และ customer master ในช่องทาง 20 ถ้า Sales Org กับช่องทางคู่นี้ยังไม่ได้เปิดใน customizing `MM01` จะขึ้น `M3 460` [@ds-m3]

### Common distribution channel: ไม่ต้อง extend ก็ได้

ถ้าหลายช่องทางใช้ข้อมูลเหมือนกันหมด ไม่ต้อง extend ทีละช่องทาง ให้ทีม SD ตั้งให้ทุกช่องทางไปอ่านข้อมูลของช่องทางเดียว SAP เรียกว่า common distribution channel ใช้ได้กับ customer master, material master และราคา [@help-8b6fbd53] ตั้งที่ `VOR1` และเก็บใน `TVKOV` [@ds-tvkov]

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

ช่องทางอ้างอิงตั้งแยกกันได้สองช่อง `TVKOV-VTWKU` ใช้กับ customer และ material master ส่วน `TVKOV-VTWKO` ใช้กับราคา ถ้าสินค้าใช้ข้อมูลร่วมกันแต่ราคาต่างกัน ให้ตั้ง VTWKU ไปที่ช่องทางร่วม และตั้ง VTWKO เป็นช่องทางของตัวเอง ส่วน Division ทำแบบเดียวกันได้ที่ `VOR2`

::: warn ตั้ง common distribution channel ก่อนเริ่มสร้างข้อมูล
ถ้ามาเปลี่ยนช่องทางอ้างอิงหลังมีข้อมูลแล้ว ระบบจะไม่อ่านแถวเดิมใน `MVKE` ของช่องทางนั้นอีก แต่แถวยังอยู่ในตาราง คนที่เปิด `SE16N` จะเข้าใจผิดว่าระบบยังใช้ค่านั้น
:::

## หยุดขายโดยไม่ลบวัสดุ

ใช้ `MM02` ใส่รหัสสถานะพร้อมวันที่เริ่มมีผล ในแท็บ Sales: sales org. 1 ถ้าจะหยุดขายทุกช่องทาง ใส่ที่ X-distr.chain status (`MARA-MSTAV`) ถ้าจะหยุดช่องทางเดียว ใส่ที่ DChain-spec. status (`MVKE-VMSTA`) ระบบดูทั้งสองช่อง [@help-3415c453]

ถ้าอยากหยุดรับออเดอร์ใหม่แต่ยังส่งของและออกบิลให้ออเดอร์ค้างจนจบ ให้เลือกรหัสที่ห้ามใบขายแต่ไม่ห้าม delivery เพราะรหัสสถานะแต่ละตัวกำหนดแยกตามชนิดเอกสารว่าจะห้ามหรือแค่เตือน เช่น ใบเสนอราคา ใบขาย ใบคืน และ delivery แต่ไม่มีช่องสำหรับ invoice [@help-258bc953; @ds-tvms] ความหมายของแต่ละรหัสอยู่ใน `TVMS`

อย่าใช้ deletion flag ระดับ distribution chain (`MM06`) แทนสถานะ เอกสาร SAP ระบุว่าข้อความตอนใส่วัสดุในใบขายหรือ delivery เป็น error ที่ทำงานต่อไม่ได้ [@help-228bc953] แต่จากประสบการณ์ หลายระบบให้ `V1 406` ในใบขายและ `VL 406` ใน delivery เป็นแค่คำเตือนที่กดผ่านได้ จึงต้องทดสอบในระบบของคุณก่อน ถ้าต้องการหยุดขายแน่นอน ให้ใส่สถานะที่ห้ามขาย แล้วค่อยใส่ deletion flag เมื่อจะเตรียมลบวัสดุ (บทที่ 15)

## อาการที่เจอบ่อยจาก Sales view

| ข้อความ | สาเหตุใน material master | แก้ที่ |
|---|---|---|
| `V1 382` Material … is not defined for sales org. … | วัสดุยังไม่มี Sales view ของช่องทางนี้ ถ้าบริษัทใช้ common distribution channel ให้ดูช่องทางอ้างอิงใน `TVKOV-VTWKU` | `MM01` extend Sales view |
| `V1 391` Material … does not exist in plant … | มี Sales view แต่วัสดุไม่มีข้อมูลที่ plant ที่จะส่งของ | `MM01` extend plant หรือแก้ Delivering Plant |
| `V1 384` Sales unit … is not defined for item … | หน่วยที่คีย์ในใบขายไม่มีอัตราแปลง | `MM02` ปุ่ม Additional Data แท็บ Units of measure |
| `V1 320` No item category available (Table T184 …) | Item category group ใช้กับประเภทใบขายนี้ไม่ได้ | แก้ Item category group ใน `MM02` หรือให้ทีม SD เพิ่มคู่ใน `VOV4` |
| `V1 192` Serial number profile is missing … | บรรทัดนี้ต้องใส่ serial แต่ช่อง SerialNoProfile ว่าง | `MM02` แท็บ Sales: General/Plant |
| `V1 406` Material … is marked for deletion | วัสดุติด deletion flag | `MM06` เอาเครื่องหมายออก ถ้าตั้งใจขายต่อ |

ข้อความทั้งหมดมาจาก message class V1 [@ds-v1] หลังแก้ master แล้ว บรรทัดที่คีย์ไว้ก่อนหน้าอาจยังใช้ค่าเดิม ให้ลบบรรทัดแล้วคีย์ใหม่ หรือสั่งคำนวณราคาใหม่ในใบขาย

::: check ก่อนส่งมอบวัสดุให้ฝ่ายขาย
- Item category group ตรงกับวิธีขายของวัสดุนี้ ไม่ได้ติดมากับต้นแบบ
- Tax classification ครบทุกประเทศที่ขึ้นบนจอ และบัญชียืนยันแล้ว
- Acct assignment grp ไม่ว่าง
- Loading group และ Availability check มีค่าในทุก plant ที่ส่งของ
- มีราคาใน `VK13` ของช่องทางเดียวกัน และวันที่ยังไม่หมดอายุ
- ลองสร้างใบขายใน `VA01` จนถึง Conditions แล้วออกโดยไม่บันทึก
:::
