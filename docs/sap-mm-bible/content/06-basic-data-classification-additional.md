# Basic Data, Classification และ Additional Data

สามส่วนนี้เก็บข้อมูลที่ใช้ร่วมกันทั้ง client แก้ช่องเดียวแล้วเปลี่ยนให้ทุก plant ทุก Sales Org พร้อมกัน จอจึงไม่ถาม Organizational Levels ก่อนเข้า [@help-ec14c453] เจ้าของควรเป็นทีม master data เพียงทีมเดียว แผนกอื่นขอแก้ได้ แต่ไม่ควรแก้เอง

น้ำหนัก ขนาด EAN และรหัสสถานะที่ใช้ในบทนี้เป็นค่าสมมติ

## Basic data 1

```sapgui
caption: Basic data 1 ของ FG-CABINET-001 กรอกครบแบบที่ใช้งานจริง
tcode: ""
title: "Change Material FG-CABINET-001 (Finished products)"
apptb: [{t: Additional Data, n: 9}, Organizational Levels, Check Screen Data]
tabs: [Basic data 1, Basic data 2, Classification, "Sales: sales org. 1", MRP 1]
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 40}]
  - group: General Data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, f4: true, d: Piece, n: 1}, {l: Material Group, v: FG01, w: 9, f4: true}]
      - [{l: Old material number, v: CAB-2D-900, w: 18, n: 2}, {l: Ext. Matl Group, v: "", w: 16, f4: true}]
      - [{l: Division, v: "00", w: 4, f4: true, n: 3}, {l: Lab/Office, v: "", w: 4, f4: true}]
      - [{l: Product allocation, v: "", w: 12, f4: true}, {l: Prod.hierarchy, v: "000010000100000001", w: 21, f4: true, n: 4}]
      - [{l: X-plant matl status, v: "", w: 3, f4: true, n: 5}, {l: Valid from, v: "", w: 10}]
      - [{cb: false, l: Assign effect. vals}, {l: GenItemCatGroup, v: NORM, w: 5, f4: true, d: Standard item, n: 6}]
  - group: Material authorization group
    rows:
      - [{l: Authorization Group, v: "", w: 5}]
  - group: Dimensions/EANs
    rows:
      - [{l: Gross Weight, v: "14.500", w: 12, n: 7}, {l: Weight unit, v: KG, w: 4, f4: true}]
      - [{l: Net Weight, v: "13.200", w: 12}]
      - [{l: Volume, v: "0.666", w: 12}, {l: Volume unit, v: M3, w: 4, f4: true}]
      - [{l: Size/dimensions, v: 900 x 400 x 1850 mm, w: 32}]
      - [{l: EAN/UPC, v: "9520000000011", w: 18, n: 8}, {l: EAN Category, v: HE, w: 3, f4: true}]
  - group: Packaging material data
    rows:
      - [{l: Matl Grp Pack.Matls, v: "", w: 5, f4: true}]
      - [{l: Ref. mat. for pckg, v: "", w: 18, f4: true}]
  - group: Basic Data Texts
    rows:
      - [{l: Languages Maintained, v: "1", w: 3, ro: true}, {btn: Basic Data Text}, {l: Language, v: English, w: 14, ro: true}]
status: {k: S, t: ""}
notes:
  - "`MARA-MEINS` หน่วยเก็บสต็อก เปลี่ยนแทบไม่ได้หลังเริ่มใช้"
  - "`MARA-BISMT` รหัสระบบเก่า ใช้ค้นจาก F4 ได้ ระบบไม่ตรวจว่าซ้ำ"
  - "`MARA-SPART` หนึ่งวัสดุมีได้ Division เดียวทั้ง client"
  - "`MARA-PRDHA` เสนอต่อไปให้ Sales view"
  - "`MARA-MSTAE` หยุดใช้วัสดุทุก plant พร้อมกัน"
  - "`MARA-MTPOS_MARA` เป็นค่าเสนอให้ Item category group ใน Sales: sales org. 2"
  - "`MARA-BRGEW` น้ำหนักของ 1 Base Unit ไม่ใช่ของหนึ่งกล่องหรือหนึ่งพาเลต"
  - "`MARA-EAN11` ผูกกับ Base Unit เท่านั้น EAN ของกล่องอยู่ใน Additional Data"
  - "เปิดจอเสริมได้จากทุกแท็บ"
```

### General Data

| ช่อง | เก็บที่ | กรอกอย่างไร | ใครใช้ต่อ |
|---|---|---|---|
| Base Unit of Measure | `MARA-MEINS` | หน่วยที่ละเอียดที่สุดที่ต้องนับ | ทุกโมดูล ยอดและราคาทุกตัวอิงหน่วยนี้ |
| Material Group | `MARA-MATKL` | บังคับ ดูบทที่ 3 | จัดซื้อ รายงาน release strategy |
| Old material number | `MARA-BISMT` | รหัสจากระบบเดิม ยาว 18 ตัว | คนหน้างานที่ยังจำรหัสเก่า และงาน migration |
| Ext. Matl Group | `MARA-EXTWG` | รหัสกลุ่มภายนอก เช่น UNSPSC | รายงานวิเคราะห์ |
| Division | `MARA-SPART` | สายผลิตภัณฑ์ | SD ดึงไปใส่บรรทัดใบขาย กระทบ sales area |
| Lab/Office | `MARA-LABOR` | แผนกออกแบบที่รับผิดชอบ | ฝ่ายวิศวกรรม ค้นหา BOM |
| Product allocation | `MARA-KOSCH` | ใส่เมื่อจำกัดโควตาขายต่อช่วงเวลา | availability check ฝั่งขาย |
| Prod.hierarchy | `MARA-PRDHA` | รหัส 3 ระดับ แบบ 5+5+8 ตัวในระบบมาตรฐาน [@ds-prodhs] | ราคาขาย รายงานกำไร |
| X-plant matl status, Valid from | `MARA-MSTAE`, `MARA-MSTDE` | เว้นว่างเมื่อใช้งานปกติ | ทุกโมดูล ดูหัวข้อ Cross-plant material status |
| Assign effect. vals | `MARA-KZEFF` | ใช้กับ effectivity ใน change management | วิศวกรรม |
| GenItemCatGroup | `MARA-MTPOS_MARA` | `NORM` สำหรับของขายทั่วไป | เสนอให้ `MVKE-MTPOS` ตอนสร้าง Sales view |

คำอธิบายวัสดุยาว 40 ตัวอักษร อยู่ในหัวจอไม่ได้อยู่ในกล่อง เก็บที่ `MAKT-MAKTX` และระบบเก็บสำเนาตัวพิมพ์ใหญ่ไว้ที่ `MAKT-MAKTG` ให้ F4 ใช้ค้น คำอธิบายแก้ได้จากทุกจอโดยคนที่มีสิทธิ์แก้ข้อมูลระดับ client และมีได้หนึ่งข้อความต่อหนึ่งภาษา [@help-7515c453] ให้ตกลงมาตรฐานก่อนว่าเรียงอะไรก่อนหลัง เช่น ชนิด ขนาด วัสดุ แล้วใช้ลำดับเดียวกันทุกตัว การค้นด้วย `*bearing*6204*` จึงได้ผลทุกครั้ง

::: warn Prod.hierarchy กับ Division ไม่ใช่ช่องตกแต่ง
สองช่องนี้มักถูกปล่อยว่างตอนสร้างแล้วกลับมาเติมหลังขายไปแล้ว เอกสารเก่าไม่ถูกปรับย้อนหลัง รายงานกำไรตามกลุ่มสินค้าของปีนั้นจึงแหว่งไปตลอด ถ้าเป็นสินค้าขาย ให้ฝ่ายขายใส่ก่อนเปิดใบขายใบแรก
:::

### Dimensions/EANs

| ช่อง | เก็บที่ | กฎ |
|---|---|---|
| Gross Weight | `MARA-BRGEW` | น้ำหนักรวมหีบห่อของ 1 Base Unit |
| Net Weight | `MARA-NTGEW` | ต้องไม่มากกว่า Gross ไม่อย่างนั้นขึ้น `M3 176` "The net weight is greater than the gross weight" |
| Weight unit | `MARA-GEWEI` | ใช้ร่วมกันทั้ง Gross และ Net |
| Volume, Volume unit | `MARA-VOLUM`, `MARA-VOLEH` | ใช้คำนวณพื้นที่รถและคลัง |
| Size/dimensions | `MARA-GROES` | ข้อความอิสระ 32 ตัว ระบบไม่เอาไปคำนวณ |
| EAN/UPC, EAN Category | `MARA-EAN11`, `MARA-NUMTP` | ดูหัวข้อ EAN และ GTIN |

น้ำหนักเป็นค่าที่ถูกคัดลอกไปใบขาย ใบส่งของ และค่าขนส่ง ถ้า Sales: General/Plant ถูกเลือกไว้ หน่วยน้ำหนักจะเป็นช่องบังคับ [@help-1d15c453] ขนาดกว้าง ยาว สูงที่ระบบใช้คำนวณจริงไม่ได้อยู่บนจอนี้ อยู่ใน Additional Data > Units of measure แยกตามหน่วย

### Packaging material data

กล่องนี้มีไว้จับคู่สินค้ากับบรรจุภัณฑ์ตอน packing ใน SD

- **Matl Grp Pack.Matls** (`MARA-MAGRV` ค่าอยู่ใน `TVEGR`) บอกว่าสินค้าตัวนี้ใช้บรรจุภัณฑ์กลุ่มไหนได้ แล้วระบบเทียบกับชนิดบรรจุภัณฑ์ของวัสดุ VERP
- **Ref. mat. for pckg** (`MARA-RMATP`) ชี้ไปที่วัสดุที่แพ็กแบบเดียวกัน จะได้ไม่ต้องทำ packing instruction ซ้ำทุกตัว

ถ้าบริษัทไม่ใช้ packing หรือ handling unit ให้เว้นว่างทั้งสองช่อง

## Basic data 2

แท็บนี้คนข้ามบ่อย สองช่องแรกใช้เขียนสเปกสั้น ๆ ให้ฝ่ายผลิตและคนตรวจรับ จะพิมพ์ลงใบรับของหรือเอกสารผลิตด้วยหรือไม่ ขึ้นกับแบบฟอร์มของบริษัท

```sapgui
caption: Basic data 2 ของ RM-STEEL-001 ข้อมูลด้านวิศวกรรมและความปลอดภัย
tcode: ""
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Basic data 1, Basic data 2, Classification, Purchasing, MRP 1]
active: 1
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 40}]
  - group: Other Data
    rows:
      - [{l: Prod./insp. memo, v: CR-SHEET-12, w: 18, n: 1}, {l: Ind. Std Desc., v: SPCC, w: 18, n: 2}]
      - [{l: Page Format, v: "", w: 4, f4: true}, {cb: false, l: CAD Indicator}]
      - [{l: Basic material, v: Cold rolled steel, w: 48, f4: true, n: 3}]
  - group: Environment
    rows:
      - [{l: DG indicator profile, v: "", w: 4, f4: true, n: 4}, {cb: false, l: Environmentally rlvt}]
      - [{cb: false, l: In bulk/liquid}, {cb: false, l: Highly viscous}]
  - group: Design documents assigned
    rows:
      - [{cb: true, l: No link, n: 5}]
  - group: Design Drawing
    rows:
      - [{l: Document, v: "", w: 22}, {l: Document type, v: "", w: 4}]
      - [{l: Doc.vers., v: "", w: 3}, {l: Page number, v: "", w: 4}]
      - [{l: Doc.ch.no., v: "", w: 7}, {l: Page format, v: "", w: 5}]
      - [{l: No. sheets, v: "", w: 4}]
  - group: Client-specific configuration
    rows:
      - [{l: Cross-plant CM, v: "", w: 18, f4: true}, {cb: false, l: Material is configurable, n: 6}]
      - [{cb: false, l: Variant}, {btn: Configure variant}]
status: {k: S, t: ""}
notes:
  - "`MARA-FERTH` บันทึกสั้นสำหรับผลิตและตรวจรับ เช่น เลขที่สเปก"
  - "`MARA-NORMT` มาตรฐานอุตสาหกรรม เช่น JIS หรือ DIN"
  - "`MARA-WRKST` ชนิดเนื้อวัสดุ"
  - "`MARA-PROFL` profile สินค้าอันตราย ใช้กับโมดูล EHS และเอกสารขนส่ง"
  - "ยังไม่มีเอกสารชนิดมาตรฐานผูกอยู่ใน DMS"
  - "`MARA-KZKFG` เปิดเมื่อเป็นสินค้าที่ configure ได้ type KMAT เปิดให้แล้ว"
```

Basic material ตรวจกับ check table ได้ แต่ระบบจะเตือน ห้าม หรือปล่อยผ่านเมื่อค่าไม่อยู่ในตาราง ขึ้นกับการตั้งค่าใน Define Basic Materials [@help-ec14c453] ถ้าอยากใช้ช่องนี้ค้นหา ต้องเปิดการตรวจ ไม่อย่างนั้นจะได้ "Steel", "STEEL SHEET" และ "เหล็ก" ปนกัน

กล่อง **Design documents assigned** กับ **Design Drawing** เป็นทางเลือกของเรื่องเดียวกัน บริษัทที่ใช้ Document Management System ผูกแบบผ่าน Additional Data > Document data แล้วกล่องแรกแสดงผลให้ ถ้ามีเอกสารชนิดมาตรฐานหนึ่งฉบับจะแสดงรายละเอียด ถ้ามีหลายฉบับจะติ๊ก Several links ถ้าไม่มีเลยจะติ๊ก No link บริษัทที่ไม่ใช้ DMS พิมพ์เลขแบบลงกล่อง Design Drawing ตรง ๆ [@help-8c15c453] ข้อมูลไปอยู่ที่ `MARA-ZEINR`, `MARA-ZEIAR`, `MARA-ZEIVR` ซึ่งเป็นแค่ข้อความ คลิกเปิดไฟล์ไม่ได้

## Cross-plant material status

ช่อง X-plant matl status หยุดวัสดุทุก plant ด้วยค่าเดียว ส่วน Plant-sp.matl status (`MARC-MMSTA`) ในแท็บ Purchasing, MRP, Work Scheduling และอื่น ๆ หยุดเฉพาะ plant นั้น ระบบพิจารณาสองค่าร่วมกันเสมอ ถ้า plant ห้ามซื้อ และ client ห้ามเบิก วัสดุนั้นใน plant นั้นก็ถูกห้ามทั้งสองเรื่อง [@help-3415c453]

รหัสสถานะตั้งที่ `OMS4` เก็บใน `T141` แต่ละรหัสมีช่องต่อหนึ่งงาน [@ds-t141] ว่างคือปล่อยผ่าน `A` คือเตือน `B` คือห้าม [@ds-fedia] ยกเว้น Material cost estimate ที่มีรหัสของตัวเอง ว่าง `A` `B` ยังคิดต้นทุนให้ ถ้าไม่ให้คิดต้องใส่ `C` (เตือนเมื่อเป็น component) หรือ `D` (error เมื่อเป็น component) [@ds-ck_derzk] ตัวอย่างสามสถานะที่ใช้ได้จริงกับบริษัทขนาดกลาง

| งานที่ตรวจ | ฟิลด์ | Z1 รออนุมัติ | Z2 เลิกซื้อ ใช้ให้หมด | Z3 เลิกใช้ |
|---|---|---|---|---|
| Purchasing | `T141-DEINK` | B | B | B |
| Inventory management | `T141-DBEST` | B | ว่าง | B |
| MRP | `T141-DDISP` | B | A | B |
| BOM header | `T141-DSTLK` | A | A | B |
| BOM item | `T141-DSTLP` | A | A | B |
| Routing/master recipe | `T141-DAPLA` | A | A | B |
| Production order header | `T141-DFAKO` | B | A | B |
| Material cost estimate | `T141-DERZK` | ว่าง | ว่าง | D |

หลังใส่ Z2 ให้ PK-CARTON-001 ผู้ซื้อที่เปิด PO จะเจอ `ME 053` "Status "&" of material & does not allow external procurement" ถ้าห้ามที่ระดับ plant จะเป็น `ME 054` "Material &1 has status "&3" in plant &2" คลังยังเบิกของที่เหลือได้เพราะช่อง Inventory management ว่าง

- ใส่วันที่ใน **Valid from** ล่วงหน้าได้ แต่ต้องมีสถานะคู่กัน ใส่วันที่อย่างเดียวเจอ `M3 134`
- ถ้าต้องการหยุดขาย ช่องนี้ไม่พอ ฝั่งขายมีสถานะของตัวเองในแท็บ Sales: sales org. 1 (บทที่ 9)
- สถานะนี้ไม่ใช่การลบ วัสดุยังค้นเจอและ extend ได้ ส่วน deletion flag อยู่บทที่ 15

::: case ใส่ Z3 ก่อนเคลียร์สต็อก
อาการ: สถานะ Z3 ห้ามทุกอย่าง แล้วคลังพบว่ายังเหลือ 40 ชิ้น เบิกทิ้งไม่ได้ โอนไม่ได้ นับสต็อกแล้วปรับยอดไม่ได้
ทางออก: ถอยเป็น Z2 ก่อน เคลียร์ยอดเป็นศูนย์ทุก plant แล้วค่อยใส่ Z3 ก่อนเปลี่ยนให้ดู `MMBE` กับ `MD04` ทุก plant ทุกครั้ง
:::

## Additional Data

ปุ่ม **Additional Data** กดได้จากทุก view [@help-c215c453] ข้างในเป็นแท็บอีกชุดหนึ่ง ข้อมูลเป็นระดับ client เกือบทั้งหมด ยกเว้น Consumption ที่เป็นระดับ plant

| แท็บ | เก็บอะไร | ตาราง |
|---|---|---|
| Descriptions | คำอธิบายหลายภาษา | `MAKT` |
| Units of measure | หน่วยอื่น ตัวคูณ EAN ขนาดและน้ำหนักต่อหน่วย | `MARM` |
| Additional EANs | EAN มากกว่าหนึ่งตัวต่อหน่วย | `MEAN` |
| Document data | เอกสารใน DMS ที่ผูกไว้ | `DRAD` |
| Basic data text | ข้อความอธิบายยาว | `STXH`, `STXL` |
| Inspection text | วิธีตรวจรับ | `STXH`, `STXL` |
| Internal comment | บันทึกภายใน | `STXH`, `STXL` |
| Consumption | ยอดใช้ย้อนหลังต่อเดือน | `MVER` |

แท็บ Descriptions มีสองคอลัมน์คือภาษาและข้อความ บริษัทไทยควรใส่อย่างน้อย EN กับ TH ถ้าผู้ใช้ login ภาษาไทยแต่ไม่มีแถว TH ชื่อวัสดุจะว่างในหลายรายงาน แถวซ้ำภาษาเดิมขึ้น `M3 321` และต้องเหลืออย่างน้อยหนึ่งแถว (`M3 325`) ส่วนแท็บ Consumption อยู่บทที่ 8

## Units of measure: หน่วยและตัวคูณ

### Base Unit มาก่อน

ระบบแปลงทุกจำนวนที่คีย์ด้วยหน่วยอื่นกลับเป็น Base Unit แล้วค่อยเก็บ SAP ให้หลักไว้สองข้อ Base Unit ต้องละเอียดที่สุดเท่าที่ต้องใช้ และการแปลงจากหน่วยอื่นต้องได้ทศนิยมที่ลงตัว ไม่ใช่ทศนิยมซ้ำ [@help-a07cbd53]

ลองกับเหล็กแผ่น RM-STEEL-001 ฟิลด์จำนวนของ SAP มีทศนิยม 3 ตำแหน่ง ถ้าตั้ง Base Unit เป็น TO แล้วเบิกเศษเหล็ก 1.2 KG ค่าคือ 0.0012 TO เก็บไม่ได้ จะถูกปัดเป็น 0.001 หายไป 0.2 KG ทุกครั้งที่เบิก ตั้งเป็น KG แล้วซื้อเป็น TO จึงถูกต้องกว่า

| หน่วยอื่นที่ระบบรองรับ | เก็บที่ | ใช้ตอนไหน |
|---|---|---|
| Order Unit | `MARA-BSTME` | PR, PO, รับของ |
| Sales unit | `MVKE-VRKME` | ใบขาย |
| Unit of issue | `MARC-AUSME` | เบิกจากคลัง |
| WM unit | `MLGN-LVSME` | คลังที่ใช้ WM |

ทุกหน่วยในตารางนี้ต้องมีตัวคูณใน `MARM` หรือเป็นหน่วยที่แปลงกันได้เองจากตารางกลาง

### ตัวอย่างที่ 1 KG กับ TO

```sapgui
caption: Units of measure ของ RM-STEEL-001 อ่านจากซ้ายไปขวาว่า 1 TO = 1,000 KG
tcode: ""
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [Main Data, Organizational Levels, Check Screen Data]
tabs: [Descriptions, Units of measure, Additional EANs, Document data, Basic data text]
active: 1
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 40, ro: true}]
      - [{l: Units of measure grp, v: "", w: 5, f4: true, n: 1}]
  - table:
      cols: [{h: X, w: 6, r: true}, {h: AUn, w: 6}, {h: Measuremt unit text, w: 17}, {h: "<=>", w: 4}, {h: "Y", w: 7, r: true}, {h: BUn, w: 5}, {h: EAN/UPC, w: 14}, {h: Ct, w: 4}, {h: Gross Weight, w: 10, r: true}]
      rows:
        - [{v: "1", n: 2}, KG, Kilogram, "<=>", "1", KG, "", "", "1.000"]
        - {c: [{v: "1", n: 3}, TO, Tonne, "<=>", {v: "1000", n: 4}, KG, "", "", "1,000.000"], sel: true}
        - ["", "", "", "<=>", "", KG, "", "", ""]
status: {k: S, t: ""}
notes:
  - "กลุ่มหน่วยสำเร็จรูป ใส่รหัสเดียวได้ทั้งชุด (ตั้งที่ `OMS1`)"
  - "แถวของ Base Unit ระบบสร้างให้ เป็น 1 ต่อ 1 แก้ไม่ได้ (`M3 397`)"
  - "`MARM-UMREN` ตัวหาร"
  - "`MARM-UMREZ` ตัวคูณ"
```

สูตรที่ระบบใช้มีบรรทัดเดียว

**จำนวนใน Base Unit = จำนวนในหน่วยอื่น × `MARM-UMREZ` ÷ `MARM-UMREN`**

| ขั้น | ผู้ใช้เห็น | ระบบเก็บ |
|---|---|---|
| PO 4500001234 | 0.5 TO ราคา 48,000 ต่อ TO | มูลค่า 24,000 บาท |
| `MIGO` รับของ | 0.5 TO หรือ 500 KG | 0.5 × 1000 ÷ 1 = 500 KG |
| ราคาต่อหน่วย | 48,000 ÷ 1,000 | 48.00 ต่อ KG |
| เบิกผลิตโครงตู้ 1 ตัว | 12 KG | 12 KG |

KG กับ TO เป็นหน่วยมวลเหมือนกัน ระบบรู้ตัวคูณจากตารางกลาง `T006` อยู่แล้ว พิมพ์แค่ TO แล้วกด Enter ตัวเลข 1 กับ 1000 จะขึ้นเอง หน่วยที่ไม่อยู่ในตารางกลางเท่านั้นที่ต้องบอกตัวคูณใน material master [@help-a07cbd53]

### ตัวอย่างที่ 2 ชิ้น กล่อง พาเลต

TG-LOCK-001 นับเป็น PC ผู้ขายส่งเป็นกล่อง กล่องละ 50 ชิ้น หนึ่งพาเลตวาง 40 กล่อง ตัวคูณแบบนี้ไม่มีในตารางกลาง ต้องกรอกเอง

```sapgui
caption: "TG-LOCK-001 พาเลตต้องแปลงเป็น PC โดยตรง: 40 กล่อง × 50 ชิ้น = 2,000"
tcode: ""
title: "Change Material TG-LOCK-001 (Trading Goods)"
apptb: [Main Data, Organizational Levels, Check Screen Data]
tabs: [Descriptions, Units of measure, Additional EANs, Document data, Basic data text]
active: 1
body:
  - rows:
      - [{l: Material, v: TG-LOCK-001, w: 18, ro: true}, {v: Cabinet lock set, w: 40, ro: true}]
      - [{l: Units of measure grp, v: "", w: 5, f4: true}]
  - table:
      cols: [{h: X, w: 5, r: true}, {h: AUn, w: 6}, {h: Measuremt unit text, w: 17}, {h: "<=>", w: 4}, {h: "Y", w: 7, r: true}, {h: BUn, w: 5}, {h: EAN/UPC, w: 16}, {h: Ct, w: 4}, {h: Gross Weight, w: 10, r: true}]
      rows:
        - ["1", PC, Piece, "<=>", "1", PC, {v: "9520000000028", n: 1}, HE, "0.250"]
        - {c: ["1", CAR, Carton, "<=>", {v: "50", n: 2}, PC, {v: "9520000000035", n: 3}, HE, "13.000"], sel: true}
        - ["1", PAL, Pallet, "<=>", {v: "2000", n: 4}, PC, "", "", {v: "545.000", n: 5}]
status: {k: S, t: ""}
notes:
  - "EAN ของชิ้น เป็นตัวเดียวกับช่อง EAN/UPC ใน Basic data 1"
  - "50 ชิ้นต่อกล่อง"
  - "EAN ของกล่องต้องเป็นคนละเลขกับของชิ้น"
  - "ช่อง Y อิง Base Unit เสมอ ใส่ 40 จะผิด"
  - "น้ำหนักของทั้งพาเลตรวมไม้พาเลต ไม่ใช่ 40 เท่าของกล่องพอดี"
```

สั่ง 2 PAL ระบบแปลงเป็น 2 × 2000 ÷ 1 = 4,000 PC ที่ราคา 120.00 ต่อชิ้นเป็นเงิน 480,000 บาท ถ้าคนกรอกเผลอใส่ Y = 40 เพราะคิดว่าหนึ่งพาเลตมี 40 กล่อง ระบบจะรับของเข้าแค่ 80 ชิ้น ถ้า PO ตั้งราคาต่อพาเลต มูลค่ายังเป็น 480,000 เท่าเดิม ของล็อตนี้จึงเข้าคลังในราคาชิ้นละ 6,000 บาท

```flow
caption: เอกสารคนละหน่วยผ่านตัวคูณใน MARM ก่อนถึงสต็อก ยอดคลังจึงเป็น Base Unit เสมอ
nodes:
  - {id: po, at: [0, 0], t: "PO 0.5 TO", s: "RM-STEEL-001 24,000 บาท", k: doc}
  - {id: m1, at: [1, 0], t: MARM, s: RM-STEEL-001, fields: ["*MEINH = TO", "UMREZ = 1000", "UMREN = 1"]}
  - {id: s1, at: [2, 0], t: "MARD +500 KG", s: "0.5 x 1000 / 1", k: sap}
  - {id: v1, at: [3, 0], t: "MBEW +24,000", s: "48.00 ต่อ KG", k: fi}
  - {id: so, at: [0, 1], t: "ใบขาย 2 CAR", s: "TG-LOCK-001", k: sd}
  - {id: m2, at: [1, 1], t: MARM, s: TG-LOCK-001, fields: ["*MEINH = CAR", "UMREZ = 50", "UMREN = 1"]}
  - {id: s2, at: [2, 1], t: "MARD -100 PC", s: "2 x 50 / 1", k: sap}
  - {id: v2, at: [3, 1], t: "MBEW -12,000", s: "120.00 ต่อ PC", k: fi}
edges:
  - [po, m1, รับของ]
  - [m1, s1]
  - [s1, v1]
  - [so, m2, ส่งของ]
  - [m2, s2]
  - [s2, v2]
```

ข้อความที่เจอบนแท็บนี้ [@ds-m3]

| ข้อความ | ความหมายและทางออก |
|---|---|
| `M3 333` Specify the conversion factors for the unit of measure & | หน่วยไม่มีในตารางกลาง กรอก X กับ Y เอง |
| `M3 332` The alternative unit of measure is the same as the base unit of measure | ใส่ Base Unit ซ้ำเป็นหน่วยอื่น ลบแถวนั้น |
| `M3 331` Unit of measure & already exists | มีแถวของหน่วยนี้แล้ว |
| `M3 342` Unit of measure & is still used (deletion not possible) | หน่วยยังถูกใช้เป็น Order Unit, Sales unit หรือ Unit of issue เอาออกจาก view นั้นก่อน |
| `M3 717` Field overflow when converting alternative unit of measure & | ตัวคูณทำให้จำนวนเกินความยาวฟิลด์ X กับ Y เก็บได้ช่องละ 5 หลัก ให้ทอนเศษส่วน |
| `M3 337` Conversion factors for alt. units already exist; make sure you check them | เปลี่ยน Base Unit แล้วตัวคูณเดิมยังอยู่ ต้องตรวจทุกแถว |

ตัวคูณที่มีเศษให้ใช้ X กับ Y คู่กัน เช่น เหล็กเส้น 3 ท่อนหนัก 40 KG ใส่ X = 3, Y = 40 ดีกว่าใส่ 13.333 ซึ่งช่องนี้ไม่รับทศนิยม

### เปลี่ยน Base Unit ทีหลัง

ทำได้เมื่อไม่มีสต็อก และไม่มี PR, PO หรือ scheduling agreement ของวัสดุนั้น [@help-8114c453] ถ้าติด ระบบตอบ `M3 189` "The base unit of measure cannot be changed; choose "Display errors"" กดปุ่ม Display errors แล้วจะเห็นเหตุผลเป็นรายการ วัสดุที่มี EAN ผูกอยู่ก็ติดเช่นกัน (`M3 783`) วิธีจัดการทั้งหมดอยู่บทที่ 13

::: dev หน่วยใน database ไม่ใช่ตัวที่เห็นบนจอ
หน่วยมีรหัสภายในกับรหัสแสดงผลแยกกัน ผูกกับภาษา ตัวอย่างในระบบมาตรฐาน PC เก็บเป็น `ST` และ CAR เก็บเป็น `KAR` รหัสแสดงผลอยู่ที่ `T006A-MSEH3` การแปลงทำผ่าน conversion exit CUNIT ค้น `MARA-MEINS` = 'PC' ใน SQL จึงไม่เจอ ให้แปลงก่อนด้วย `CONVERSION_EXIT_CUNIT_INPUT`
ถ้าต้องแปลงจำนวนในโปรแกรม ใช้ `MD_CONVERT_MATERIAL_UNIT` อย่าคูณเองจาก `MARM` เพราะจะพลาดหน่วยที่ใช้ตัวคูณจากตารางกลาง
:::

## EAN และ GTIN

EAN กับ GTIN เป็นคำเรียกของสิ่งเดียวกัน [@help-4587c153] บนจอ SAP GUI ยังเขียนว่า EAN/UPC หนึ่งเลขผูกกับหนึ่งวัสดุและหนึ่งหน่วย ชิ้นกับกล่องจึงต้องคนละเลข

EAN 13 หลักมีสามส่วน คือ prefix สามหลักแรก เลขสินค้าจนถึงหลักที่ 12 และ check digit หลักสุดท้าย [@help-9215c453] คำนวณ check digit ของ FG-CABINET-001 ด้วยมือได้แบบนี้

| ขั้น | ค่า |
|---|---|
| 12 หลักแรก | 9 5 2 0 0 0 0 0 0 0 0 1 |
| คูณสลับ 1, 3, 1, 3 จนครบ | 9×1 + 5×3 + 2×1 + 1×3 = 29 |
| เลขที่ต้องเติมให้ลงท้ายศูนย์ | 30 − 29 = 1 |
| EAN | 9520000000011 |

(prefix 952 เป็นชุดที่ GS1 กันไว้สำหรับทำตัวอย่าง อย่าเอาไปใช้จริง)

EAN Category (`MARA-NUMTP` ตั้งค่าใน `TNTP`) บอกระบบสองเรื่อง คือเลขนี้ออกโดยใคร และใช้สูตร check digit แบบไหน [@help-9215c453]

- **ผู้ผลิตกำหนดมา** พิมพ์เลขลงช่อง EAN/UPC ระบบหา category ให้เอง
- **ให้ระบบออกเลข** ใส่แค่ category แล้วกด Enter ระบบออกเลขให้ [@help-9515c453]

หน่วยเดียวมีหลาย EAN ได้ เช่น ผู้ผลิตเปลี่ยนบาร์โค้ดแต่ของเก่ายังอยู่บนชั้น ให้เพิ่มที่แท็บ Additional EANs แล้วติ๊ก Main EAN หนึ่งตัวต่อหนึ่งหน่วย (`MEAN-HPEAN`) ตัวหลักจะถูกคัดลอกไปที่แท็บ Units of measure และตัวบ่งชี้ A จะบอกว่ายังมีตัวอื่นซ่อนอยู่ [@help-9815c453]

`M3 348` "The EAN & is already used for the material &" แปลว่าเลขนี้มีเจ้าของแล้ว ให้หาสาเหตุก่อน ส่วนใหญ่คือสร้างวัสดุซ้ำ ระบบยอมให้ลดข้อความนี้เป็น warning ได้ใน customizing [@help-9b15c453] แต่พอยิงบาร์โค้ดแล้วเจอสองวัสดุ เครื่องอ่านจะเลือกให้ไม่ได้ ถ้าไม่มีเหตุผลหนัก ๆ อย่าเปิด

## Classification

Classification ใช้เก็บคุณสมบัติที่ material master ไม่มีช่องให้ เช่น ความหนา เกรดเหล็ก ชนิดผิวเคลือบ แล้วค้นวัสดุจากคุณสมบัตินั้นได้ ก่อนจะค้นได้ต้องทำสามขั้น สร้าง characteristic สร้าง class แล้วผูกวัสดุเข้ากับ class [@help-d5cfb853]

| ขั้น | T-code | ใครทำ | ตัวอย่าง |
|---|---|---|---|
| 1 สร้าง characteristic | `CT04` | ทีม master data | THICKNESS_MM, STEEL_GRADE, COATING |
| 2 สร้าง class ใน class type 001 | `CL02` | ทีม master data | SHEET_STEEL รวมสาม characteristic ข้างบน |
| 3 ผูกวัสดุและใส่ค่า | `MM01`/`MM02` view Classification หรือ `CL20N` ทีละวัสดุ, `CL24N` ทีละ class | ผู้สร้างวัสดุ | RM-STEEL-001 = 1.2 / SPCC / None |
| 4 ค้นหา | `CL30N` | ทุกคน | เหล็กหนา 1.0 ถึง 1.5 mm |

Class type บอกว่ากำลังจัดประเภทอะไร `001` คือวัสดุ `023` และ `022` คือ batch `300` คือ variant [@help-ffae53fc] วัสดุตัวเดียวอยู่ได้หลาย class และหลาย class type

### CT04 สร้าง characteristic

```sapgui
caption: CT04 characteristic ความหนา แบบตัวเลขมีหน่วย
tcode: CT04
title: Characteristics
menu: [Characteristic, Edit, Goto, Extras, Environment, System, Help]
tabs: [Basic data, Descriptions, Values, Addnl data, Restrictions]
body:
  - rows:
      - [{l: Characteristic, v: THICKNESS_MM, w: 30, f4: true}]
      - [{l: Change Number, v: "", w: 12, f4: true}]
  - group: Basic data
    rows:
      - [{l: Description, v: Sheet thickness, w: 30}]
      - [{l: Chars Group, v: "", w: 10, f4: true}]
      - [{l: Status, v: Released, w: 12, f4: true, n: 1}]
  - cols2:
      - - group: Format
          rows:
            - [{l: Data Type, v: Numeric Format, w: 16, f4: true, n: 2}]
            - [{l: Number of Chars, v: "4", w: 4}]
            - [{l: Decimal Places, v: "2", w: 3}]
            - [{l: Unit of Measure, v: MM, w: 5, f4: true}]
            - [{cb: false, l: Negative Vals Allowed}]
      - - group: Value assignment
          rows:
            - [{rb: true, l: Single-value, n: 3}]
            - [{rb: false, l: Multiple Values}]
            - [{cb: false, l: Interval vals allowed}]
            - [{cb: true, l: Entry Required, n: 4}]
status: {k: S, t: ""}
notes:
  - "ต้องเป็น Released จึงใช้ได้ ไม่อย่างนั้นเจอ `CL 053` \"Characteristic & not released\""
  - "`CABN-ATFOR` ความหนาต้องเป็นตัวเลข ถ้าตั้งเป็นตัวอักษรจะค้นแบบช่วงไม่ได้"
  - "`CABN-ATEIN` เหล็กหนึ่งแผ่นมีความหนาเดียว"
  - "`CABN-ATERF` ไม่ใส่ค่าแล้ว classification จะเป็นสถานะ Incomplete"
```

ค่าที่ให้เลือกใส่ในแท็บ **Values** ถ้าติ๊ก Additional Values (`CABN-ATSON`) ผู้ใช้พิมพ์ค่านอกรายการได้ [@help-765dcf53] เกรดเหล็กไม่ควรเปิด เพราะจะได้ "SPCC", "spcc-sd" และ "SPCC " สามค่าที่ค้นไม่เจอกัน

ถ้าคุณสมบัตินั้นมีช่องใน material master อยู่แล้ว อย่าสร้าง characteristic ให้กรอกซ้ำ ทำเป็น reference characteristic ที่ชี้ไปฟิลด์เดิมแทน เช่น Basic material หรือ Volume ใน `MARA` แล้วใช้ค้นหาได้เหมือนกัน [@help-ffd4e453] ตั้งในแท็บ Addnl data

### ใส่ค่าให้วัสดุ

```sapgui
caption: view Classification ของ RM-STEEL-001 ใน class type 001
tcode: ""
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [Change class type, Additional Data]
tabs: [Basic data 1, Basic data 2, Classification, Purchasing, MRP 1]
active: 2
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 40, ro: true}]
      - [{l: Class Type, v: "001", w: 4, ro: true, d: Material Class, n: 1}]
  - group: Assignments
    table:
      cols: [{h: Class, w: 18}, {h: Description, w: 28}, {h: Status, w: 8}, {h: Std class, w: 9}, {h: Itm, w: 5, r: true}]
      rows:
        - {c: [{v: SHEET_STEEL, n: 2}, Sheet steel, {v: "1", n: 3}, {cb: true}, "10"], sel: true}
  - group: Values for Class SHEET_STEEL
    table:
      cols: [{h: Characteristic Description, w: 32}, {h: Value, w: 30}]
      rows:
        - [Sheet thickness, {v: 1.20 MM, n: 4}]
        - [Steel grade, SPCC]
        - [Coating, None]
status: {k: S, t: ""}
notes:
  - "ถ้า Material Type มีหลาย class type ระบบถามก่อนเข้า เปลี่ยนได้จากปุ่มบนสุด"
  - "`KLAH-CLASS`"
  - "สถานะของการผูก `KSSK-STATU` ในระบบมาตรฐาน 1 = Released"
  - "`AUSP-ATFLV` เก็บค่าตัวเลข ค่าตัวอักษรเก็บที่ `AUSP-ATWRT`"
```

สถานะมีสามแบบที่ต้องเข้าใจ Released คือใส่ค่าบังคับครบ Incomplete คือยังขาดค่าบังคับ ระบบตั้งให้เอง Locked คือคนตั้งให้ตรวจใหม่ [@help-1804e153] วัสดุที่เป็น Incomplete หรือ Locked ไม่ขึ้นในผลค้นหาโดยค่าเริ่มต้น เว้นแต่ผู้ใช้เปิดใน user settings เอง [@help-83d5e453] นี่คือคำตอบของคำถามว่า "ใส่ class แล้วทำไมค้นไม่เจอ"

ถ้ากดเข้า Classification แล้วเจอ `M3 399` "Classification not defined for material type & of this material" แปลว่า type นั้นไม่ได้เปิดแผนก Classification ไว้ใน `OMS2`

### CL30N ค้นหา

```sapgui
caption: CL30N หาเหล็กหนา 1.0 ถึง 1.5 mm ที่มีอยู่แล้ว ก่อนตัดสินใจสร้างรหัสใหม่
tcode: CL30N
title: Find Objects in Classes
menu: [Find Objects, Edit, Goto, Extras, Environment, System, Help]
apptb: [Find in initial class, Find in subtree]
body:
  - rows:
      - [{l: Class, v: SHEET_STEEL, w: 18, f4: true, d: Sheet steel}, {l: Class Type, v: "001", w: 4, f4: true}]
  - group: Characteristic values
    table:
      cols: [{h: Characteristic Description, w: 32}, {h: Value, w: 30}]
      rows:
        - {c: [Sheet thickness, {v: 1.00 - 1.50 MM, n: 1}], sel: true}
        - [Steel grade, SPCC]
        - [Coating, ""]
  - group: Search result
    table:
      cols: [{h: Object, w: 18}, {h: Description, w: 24}, {h: Status, w: 10}, {h: Sheet thickness, w: 15}, {h: Steel grade, w: 12}]
      rows:
        - [{v: RM-STEEL-001, n: 2}, Steel sheet 1.2 mm, Released, 1.20 MM, SPCC]
status: {k: S, t: "1 object found"}
notes:
  - "ใส่เป็นช่วงได้เพราะ characteristic เป็นตัวเลข ช่องที่เว้นว่างแปลว่าไม่กรอง"
  - "ดับเบิลคลิกเพื่อเปิด material master"
```

ผลค้นหาจำกัดไว้ที่ 100 รายการในค่าเริ่มต้น [@help-83d5e453] ถ้าได้ครบ 100 พอดีให้สงสัยว่ายังมีอีก แล้วเพิ่ม Maximum hits ใน user settings

### ตารางข้างหลัง

```flow
caption: เดินจากเลขวัสดุไปถึงค่า 1.2 ผ่านเลขภายในสองตัว CLINT และ ATINN
nodes:
  - {id: mara, at: [0, 0], t: MARA, s: วัสดุ, fields: ["*MATNR", "RM-STEEL-001"]}
  - {id: kssk, at: [1, 0], t: KSSK, s: วัสดุอยู่ class ไหน, fields: ["*OBJEK = MATNR", "*KLART = 001", "*CLINT", "STATU = 1"]}
  - {id: klah, at: [2, 0], t: KLAH, s: class, fields: ["*CLINT", "KLART = 001", "CLASS SHEET_STEEL"]}
  - {id: ksml, at: [3, 0], t: KSML, s: class มีอะไรบ้าง, fields: ["*CLINT", "*POSNR", "IMERK = ATINN"]}
  - {id: ausp, at: [1, 1], t: AUSP, s: ค่าของวัสดุ, fields: ["*OBJEK = MATNR", "*ATINN", "*KLART = 001", "ATFLV = 1.2"]}
  - {id: cabn, at: [3, 1], t: CABN, s: characteristic, fields: ["*ATINN", "ATNAM", "ATFOR = NUM"]}
edges:
  - [mara, kssk, OBJEK]
  - [kssk, klah, CLINT]
  - [klah, ksml, CLINT]
  - [ksml, cabn, ATINN]
  - [mara, ausp, OBJEK]
  - [ausp, cabn, ATINN]
```

::: dev OBJEK ไม่ได้เป็นเลขวัสดุเสมอไป
ถ้า class type นั้นตั้งให้จัดประเภท object ได้หลายชนิด (`TCLA-MULTOBJ`) ช่อง `KSSK-OBJEK` และ `AUSP-OBJEK` จะเก็บเลขภายในแทน ต้องไปหาเลขวัสดุที่ `INOB` ด้วย `INOB-CUOBJ` เช็กก่อนเขียน JOIN ทุกครั้ง ส่วน `CABN` และ `KSML` ใช้ `ATINN` ซึ่งเป็นเลขภายในที่ต่างกันในแต่ละระบบ ห้าม hard code
:::

::: s4 ช่องเดียวกัน คนละชื่อบน Fiori
ใน S/4HANA จอ SAP GUI ยังใช้ชื่อเดิม แต่แอป Fiori เรียกว่า Product แทน Material หัวแอปแสดง Product type, Product group, Base unit of measure, GTIN และ GTIN category [@help-3643f856] คือ Material Type, Material Group, Base Unit of Measure, EAN/UPC และ EAN Category บนจอ GUI ฟิลด์ใน `MARA` เป็นตัวเดียวกัน แก้จากฝั่งไหนก็เห็นทั้งสองฝั่ง เวลาทำคู่มือให้ผู้ใช้สองกลุ่มควรใส่ชื่อคู่กัน
:::

## ข้อความยาว

ข้อความสามชนิดใน Additional Data เก็บได้ทุกภาษา ภาษาละหนึ่งข้อความ และใช้ร่วมทุก plant [@help-7215c453] ข้อความอีกสามชนิดอยู่ใน view ของแผนก รหัสที่ใช้เก็บในตารางนี้มาจากเอกสาร migration ของ SAP [@help-6a317abf]

| ข้อความ | กรอกที่ | TDOBJECT | TDID | ไปโผล่ที่ |
|---|---|---|---|---|
| Basic data text | Additional Data | MATERIAL | GRUN | ใช้อ่านภายใน |
| Inspection text | Additional Data | MATERIAL | PRUE | เอกสารตรวจรับ |
| Internal comment | Additional Data | MATERIAL | IVER | ใช้อ่านภายใน |
| Purchase order text | view Purchase order text | MATERIAL | BEST | พิมพ์ลง PO (บทที่ 7) |
| Sales text | view Sales text | MVKE | 0001 | ใบขายและใบส่งของ (บทที่ 9) |
| MRP text | MRP | MDTXT | LTXT | จอของผู้วางแผน |

สามชนิดแรกใช้ batch input (LSMW, SHDB) ตรง ๆ ไม่ได้ เพราะช่องเป็น text editor ต้องเปลี่ยน subscreen ใน customizing ก่อน [@help-7215c453] หรือใช้ BAPI ซึ่งง่ายกว่า (บทที่ 24)

::: dev อ่านข้อความด้วย READ_TEXT
หัวข้อความอยู่ใน `STXH-TDOBJECT`, `STXH-TDNAME`, `STXH-TDID`, `STXH-TDSPRAS` ส่วนเนื้อใน `STXL` ถูกบีบอัด อ่านด้วย `SE16N` ไม่ออก ต้องเรียก `READ_TEXT` โดยส่ง ID = GRUN, OBJECT = MATERIAL และ NAME เป็นเลขวัสดุรูปแบบภายใน ถ้าอยากรู้แค่ว่าวัสดุตัวไหนมีข้อความบ้าง SELECT จาก `STXH` ก็พอ เร็วกว่ามาก
:::

::: check ก่อนส่งวัสดุให้แผนกอื่นเติมต่อ
- Base Unit เป็นหน่วยเล็กที่สุดที่ต้องนับ และทุกหน่วยอื่นลองคำนวณกลับแล้วตรงกับของจริง
- น้ำหนักเป็นของ 1 Base Unit และ Net ไม่มากกว่า Gross
- EAN ของชิ้นกับกล่องคนละเลข check digit ถูก
- Description มีครบทุกภาษาที่บริษัทใช้ และเรียงคำตามมาตรฐานเดียวกัน
- Classification เป็น Released ถ้าบริษัทใช้การค้นด้วยคุณสมบัติ
:::
