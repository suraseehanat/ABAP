# Basic Data, Classification และ Additional Data

ข้อมูลใน Basic Data, Classification และ Additional Data ใช้ร่วมกันทั้ง client แก้ช่องเดียวก็มีผลกับทุก plant และทุก Sales Org พร้อมกัน ถ้าเลือกเฉพาะ view กลุ่มนี้ ระบบจึงไม่ถาม Organizational Levels ก่อนเข้าจอ [@help-ec14c453] บริษัทควรให้ทีม master data เป็นเจ้าของเพียงทีมเดียว แผนกอื่นแจ้งให้แก้ได้ แต่ไม่ควรแก้เอง

จอส่วนใหญ่ในบทนี้มาจาก `MM02` ซึ่งใช้แก้วัสดุที่สร้างไว้แล้ว ถ้าเปิดจาก `MM01` จะเห็นช่องชุดเดียวกัน ต่างกันที่หัวจอขึ้นว่า Create Material น้ำหนัก ขนาด EAN และรหัสสถานะที่ใช้เป็นค่าสมมติ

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
| Base Unit of Measure | `MARA-MEINS` | หน่วยที่ละเอียดที่สุดที่ต้องนับ | ทุกโมดูล เพราะยอดและราคาทุกตัวอิงหน่วยนี้ |
| Material Group | `MARA-MATKL` | ปกติเป็นช่องบังคับ วิธีแบ่งกลุ่มอยู่บทที่ 3 | จัดซื้อใช้ทำรายงาน และใช้กำหนดว่าใครต้องอนุมัติ PR กับ PO (release strategy) |
| Old material number | `MARA-BISMT` | รหัสจากระบบเดิม ยาวไม่เกิน 18 ตัว | คนหน้างานที่ยังจำรหัสเก่า และทีมย้ายข้อมูลจากระบบเดิม |
| Ext. Matl Group | `MARA-EXTWG` | รหัสกลุ่มที่องค์กรภายนอกกำหนด เช่น UNSPSC | รายงานที่ต้องจัดกลุ่มตามรหัสสากล |
| Division | `MARA-SPART` | สายผลิตภัณฑ์ | SD ดึงไปใส่ในบรรทัดใบขาย และเป็นส่วนหนึ่งของ sales area |
| Lab/Office | `MARA-LABOR` | แผนกออกแบบที่รับผิดชอบ | ฝ่ายวิศวกรรม ใช้ค้นหา BOM (สูตรส่วนประกอบ) |
| Product allocation | `MARA-KOSCH` | ใส่เมื่อจำกัดโควตาขายต่อช่วงเวลา | การตรวจว่ามีของพอขายไหม (availability check) ในใบขาย |
| Prod.hierarchy | `MARA-PRDHA` | รหัส 3 ระดับ แบบ 5+5+8 ตัวในระบบมาตรฐาน [@ds-prodhs] | การตั้งราคาขาย และรายงานกำไร |
| X-plant matl status, Valid from | `MARA-MSTAE`, `MARA-MSTDE` | เว้นว่างเมื่อใช้งานปกติ | ทุกโมดูล ดูหัวข้อ Cross-plant material status |
| Assign effect. vals | `MARA-KZEFF` | ปกติเว้นว่าง ใช้เมื่อคุมการเปลี่ยนแบบด้วย effectivity คือเงื่อนไขว่าแบบใหม่เริ่มมีผลเมื่อไร | ฝ่ายวิศวกรรม |
| GenItemCatGroup | `MARA-MTPOS_MARA` | `NORM` สำหรับของขายทั่วไป | ระบบเสนอค่านี้ให้ `MVKE-MTPOS` ตอนสร้าง Sales view |

ช่องคำอธิบายวัสดุอยู่ที่หัวจอ ใส่ได้ 40 ตัวอักษร เก็บที่ `MAKT-MAKTX` และระบบเก็บสำเนาตัวพิมพ์ใหญ่ไว้ที่ `MAKT-MAKTG` ให้ F4 ใช้ค้น แต่ละภาษามีได้หนึ่งข้อความ คนที่มีสิทธิ์แก้ข้อมูลระดับ client แก้ได้จากทุกจอ [@help-7515c453] ควรตกลงกันก่อนว่าจะเรียงคำอย่างไร เช่น ชนิด ขนาด วัสดุ แล้วใช้ลำดับเดียวกันทุกตัว เวลาค้นด้วย `*bearing*6204*` จะได้เจอทุกครั้ง

::: warn ใส่ Prod.hierarchy กับ Division ก่อนขายครั้งแรก
หลายบริษัทปล่อยสองช่องนี้ว่างตอนสร้าง แล้วกลับมาเติมหลังขายไปแล้ว ระบบไม่ปรับเอกสารเก่าย้อนหลัง รายงานกำไรของปีนั้นจึงมียอดที่แยกกลุ่มสินค้าไม่ได้ ถ้าเป็นสินค้าขาย ให้ฝ่ายขายใส่ค่าก่อนเปิดใบขายใบแรก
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

ระบบคัดลอกน้ำหนักไปใช้ในใบขาย ใบส่งของ และการคิดค่าขนส่ง ถ้าเลือก view Sales: General/Plant ไว้ด้วย หน่วยน้ำหนักจะเป็นช่องบังคับ [@help-1d15c453] ส่วนความกว้าง ยาว สูงที่ระบบเอาไปคำนวณ ต้องกรอกใน Additional Data > Units of measure โดยแยกตามหน่วย

### Packaging material data

กล่องนี้ใช้จับคู่สินค้ากับบรรจุภัณฑ์ในขั้นตอนแพ็กของ (packing) ของ SD

- **Matl Grp Pack.Matls** (`MARA-MAGRV` ค่าอยู่ใน `TVEGR`) บอกว่าสินค้าตัวนี้ใช้บรรจุภัณฑ์กลุ่มไหนได้ แล้วระบบเทียบกับชนิดบรรจุภัณฑ์ของวัสดุ VERP
- **Ref. mat. for pckg** (`MARA-RMATP`) ชี้ไปที่วัสดุที่แพ็กแบบเดียวกัน จะได้ไม่ต้องสร้างวิธีแพ็ก (packing instruction) ซ้ำทุกตัว

ถ้าบริษัทไม่ได้บันทึกการแพ็กใน SAP และไม่ใช้ handling unit (หีบห่อหรือพาเลตที่มีเลขกำกับ) ให้เว้นว่างทั้งสองช่อง

## Basic data 2

หลายคนข้ามแท็บนี้ ทั้งที่สองช่องแรกใช้เขียนสเปกสั้น ๆ ให้ฝ่ายผลิตและคนตรวจรับได้ ส่วนจะพิมพ์ลงใบรับของหรือเอกสารผลิตด้วยหรือไม่ ขึ้นกับแบบฟอร์มของบริษัท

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
  - "`MARA-PROFL` profile สินค้าอันตราย ใช้กับโมดูล EHS (สิ่งแวดล้อมและความปลอดภัย) และเอกสารขนส่ง"
  - "ยังไม่มีเอกสารชนิดมาตรฐานใน DMS (ระบบเก็บเอกสารของ SAP) ผูกกับวัสดุนี้"
  - "`MARA-KZKFG` ติ๊กเมื่อลูกค้าเลือกสเปกของสินค้าเองได้ ถ้าเป็น type KMAT ระบบติ๊กให้แล้ว"
```

ช่อง Basic material ให้ระบบตรวจกับรายการค่าที่บริษัทกำหนดไว้ได้ เมื่อมีคนพิมพ์ค่านอกรายการ ระบบจะเตือน ห้าม หรือปล่อยผ่าน ขึ้นกับการตั้งค่าใน Define Basic Materials [@help-ec14c453] ถ้าจะใช้ช่องนี้ค้นหาวัสดุ ต้องเปิดการตรวจ ไม่อย่างนั้นจะมีทั้ง "Steel", "STEEL SHEET" และ "เหล็ก" ปนกัน

กล่อง **Design documents assigned** กับ **Design Drawing** ใช้บอกเลขแบบเหมือนกัน แต่ละบริษัทเลือกใช้กล่องเดียว [@help-8c15c453]

- บริษัทที่ใช้ Document Management System (DMS) ผูกแบบที่ Additional Data > Document data แล้วกล่องแรกจะแสดงผลให้เอง ถ้ามีเอกสารชนิดมาตรฐานหนึ่งฉบับจะเห็นรายละเอียดของฉบับนั้น ถ้ามีหลายฉบับระบบติ๊ก Several links ถ้าไม่มีเอกสารชนิดมาตรฐานเลยระบบติ๊ก No link
- บริษัทที่ไม่ใช้ DMS พิมพ์เลขแบบลงกล่อง Design Drawing ได้เลย ข้อมูลเก็บที่ `MARA-ZEINR`, `MARA-ZEIAR`, `MARA-ZEIVR` เป็นข้อความธรรมดา คลิกเปิดไฟล์ไม่ได้

## Cross-plant material status

ช่อง X-plant matl status ใน Basic data 1 ใช้หยุดวัสดุทุก plant พร้อมกัน ส่วน Plant-sp.matl status (`MARC-MMSTA`) ในแท็บ Purchasing, MRP, Work Scheduling และแท็บอื่นที่เก็บข้อมูลระดับ plant ใช้หยุดเฉพาะ plant นั้น ระบบดูสองค่านี้ร่วมกันเสมอ เช่น ถ้าสถานะของ plant ห้ามซื้อ และสถานะทั้ง client ห้ามเบิก วัสดุใน plant นั้นจะทั้งซื้อและเบิกไม่ได้ [@help-3415c453]

รหัสสถานะตั้งที่ `OMS4` เก็บใน `T141` หนึ่งรหัสกำหนดผลแยกไว้สำหรับแต่ละงาน เช่น จัดซื้อ เบิกของ และ MRP [@ds-t141] ถ้าเว้นว่างคือปล่อยผ่าน `A` คือเตือน `B` คือห้าม [@ds-fedia] ยกเว้น Material cost estimate (การคิดต้นทุน) ที่ใช้รหัสอีกชุด ค่าว่าง `A` และ `B` ยังคิดต้นทุนให้ ถ้าไม่ให้คิดต้องใส่ `C` ซึ่งเตือนเมื่อวัสดุเป็นชิ้นส่วนของตัวอื่น หรือ `D` ซึ่งขึ้น error ในกรณีเดียวกัน [@ds-ck_derzk]

หนังสือเล่มนี้ใช้ชุดตัวอย่างห้ารหัสเดียวกันทุกบท ตารางเต็มว่ารหัสไหนเตือนหรือห้ามงานอะไรอยู่ในบทที่ 15 ส่วนตารางนี้ช่วยเลือกว่าจะใส่รหัสไหนที่ Basic data 1

| รหัส | ความหมาย | ใส่ที่ X-plant matl status เมื่อ | จัดซื้อ | เบิกหรือโอน |
|---|---|---|---|---|
| 01 | เปิดใหม่ ยังไม่พร้อม | สร้าง Basic data แล้ว แต่แผนกอื่นยังเติมข้อมูลไม่ครบ | ห้าม | ห้าม |
| 03 | กำลังเลิกใช้ | มีตัวใหม่มาแทนแล้ว แต่ยังต้องใช้ตัวเก่าอีกระยะ | เตือน | ได้ |
| 04 | หยุดซื้อหยุดผลิต เบิกหรือขายให้หมด | เลิกสั่งแล้ว เหลือแต่ของในคลัง | ห้าม | ได้ |
| 05 | เลิกใช้ถาวร | ยอดเป็นศูนย์ทุก plant แล้ว | ห้าม | ห้าม |
| 09 | พักชั่วคราวเพื่อแก้ข้อมูล | ต้องให้สต็อกนิ่งระหว่างที่แก้ข้อมูล | เตือน | ห้าม |

ถ้าเปิดตาราง `T141` ดูเอง ช่องของแต่ละงานคือ `T141-DEINK` จัดซื้อ, `T141-DBEST` คลัง, `T141-DDISP` MRP, `T141-DSTLP` ชิ้นส่วนใน BOM, `T141-DFAKO` ใบสั่งผลิต และ `T141-DERZK` การคิดต้นทุน

สมมติเปิด `MM02` ใส่ 04 ที่ X-plant matl status ของ PK-CARTON-001 แล้วบันทึก ผู้ซื้อที่เปิด PO จะเจอ `ME 053` "Status "&" of material & does not allow external procurement" ถ้าใส่ที่ระดับ plant ข้อความจะเป็น `ME 054` "Material &1 has status "&3" in plant &2" ส่วนคลังยังเบิกของที่เหลือได้ เพราะ 04 เว้นช่องของงานคลังไว้ว่าง

- ใส่วันที่ใน **Valid from** ล่วงหน้าได้ แต่ต้องใส่สถานะคู่กันด้วย ถ้าใส่วันที่อย่างเดียวระบบขึ้น `M3 134`
- ถ้าต้องการหยุดขาย ช่องนี้ไม่พอ ฝั่งขายมีสถานะของตัวเองในแท็บ Sales: sales org. 1 (บทที่ 9)
- การใส่สถานะไม่ได้ลบวัสดุ วัสดุยังค้นเจอและ extend ได้ ส่วน deletion flag (เครื่องหมายว่าเตรียมลบ) อยู่บทที่ 15

::: case ใส่สถานะ 05 ก่อนเคลียร์สต็อก
อาการ: ใส่ 05 ซึ่งห้ามทุกงานไปแล้ว คลังเพิ่งพบว่ายังเหลือของ 40 ชิ้น จึงเบิกทิ้งไม่ได้ โอนไม่ได้ และปรับยอดหลังนับสต็อกก็ไม่ได้
ทางออก: เปลี่ยนกลับเป็น 04 เคลียร์ยอดให้เป็นศูนย์ทุก plant แล้วค่อยใส่ 05 อีกครั้ง ก่อนเปลี่ยนสถานะทุกครั้งให้ดูสต็อกใน `MMBE` และรายการที่ยังค้างใน `MD04` ให้ครบทุก plant
:::

## Additional Data

ปุ่ม **Additional Data** กดได้จากทุก view [@help-c215c453] กดแล้วระบบเปิดแท็บอีกชุดหนึ่งขึ้นมาแทน เมื่อกรอกเสร็จให้กด **Main Data** เพื่อกลับไป view เดิม ข้อมูลในนี้เป็นระดับ client เกือบทั้งหมด ยกเว้น Consumption ที่เป็นระดับ plant

| แท็บ | เก็บอะไร | ตาราง |
|---|---|---|
| Descriptions | คำอธิบายหลายภาษา | `MAKT` |
| Units of measure | หน่วยอื่น ตัวคูณ EAN ขนาดและน้ำหนักต่อหน่วย | `MARM` |
| Additional EANs | EAN มากกว่าหนึ่งตัวต่อหน่วย | `MEAN` |
| Document data | เอกสารใน DMS ที่ผูกไว้ | `DRAD` |
| Basic data text | ข้อความอธิบายยาว | `STXH`, `STXL` |
| Inspection text | วิธีตรวจรับ | `STXH`, `STXL` |
| Internal comment | บันทึกภายใน | `STXH`, `STXL` |
| Consumption | ยอดใช้ย้อนหลังทีละงวดของแต่ละ plant | `MVER` |

แท็บ Descriptions มีสองคอลัมน์ คือภาษาและข้อความ บริษัทไทยควรใส่อย่างน้อย EN กับ TH เพราะถ้าผู้ใช้ login ภาษาไทยแต่วัสดุไม่มีแถว TH ชื่อวัสดุจะว่างในหลายรายงาน ถ้าใส่ภาษาซ้ำระบบขึ้น `M3 321` และถ้าลบจนไม่เหลือสักแถวจะขึ้น `M3 325`

แท็บ Consumption เปิดดูได้เมื่อกด Additional Data จาก view ที่เก็บข้อมูลระดับ plant เช่น MRP 1 [@help-0215c453] ถ้าเข้ามาโดยยังไม่ได้ระบุ plant ระบบขึ้น `M3 267` "Consumption values only maintainable if plant specified" จอแสดงยอดใช้ทีละงวดและมีปุ่มสลับระหว่างสองชุด คือ Total consumption (ยอดใช้ทั้งหมด) กับ Unplanned consumption (ยอดที่เบิกโดยไม่ได้จองไว้ หรือเบิกเกินที่จอง) ถ้าวัสดุวางแผนด้วย MRP ไม่ว่าจะเป็น `PD`, `VB` หรือ `VM` ระบบบวกยอดให้เองทุกครั้งที่เบิกใช้ [@help-8964bd53; @help-c438c353] งวดไหนผิดปกติ ให้ใส่ยอดที่ต้องการให้ forecast ครั้งถัดไปใช้ลงในช่อง Corrected value ยอดเดิมที่ระบบบันทึกไว้ยังแสดงอยู่ข้างกัน [@help-ff14c453] รูปจอ วิธีกรอกยอดเก่าให้วัสดุใหม่ และการเอายอดไปพยากรณ์ อยู่ในหัวข้อ Forecasting ของบทที่ 8

## Units of measure: หน่วยและตัวคูณ

### เลือก Base Unit ให้ละเอียดพอ

เมื่อคีย์จำนวนเป็นหน่วยอื่น ระบบแปลงเป็น Base Unit ก่อนเก็บเสมอ SAP ให้หลักในการเลือกไว้สองข้อ คือ Base Unit ต้องเป็นหน่วยที่ละเอียดที่สุดเท่าที่ต้องใช้ และเมื่อแปลงจากหน่วยอื่นต้องได้ทศนิยมที่ลงตัว ไม่ใช่ทศนิยมซ้ำไม่รู้จบ [@help-a07cbd53]

ดูตัวอย่างจากเหล็กแผ่น RM-STEEL-001 ช่องจำนวนของ SAP เก็บทศนิยมได้ 3 ตำแหน่ง ถ้าตั้ง Base Unit เป็น TO แล้วเบิกเศษเหล็ก 1.2 KG ค่าที่ต้องเก็บคือ 0.0012 TO ระบบเก็บไม่ได้จึงปัดเหลือ 0.001 TO สต็อกในระบบจะผิดไป 0.2 KG ทุกครั้งที่เบิก วิธีที่ถูกคือตั้ง Base Unit เป็น KG แล้วสั่งซื้อเป็น TO

| หน่วยของแต่ละงาน | เก็บที่ | ใช้ตอนไหน |
|---|---|---|
| Order Unit | `MARA-BSTME` | PR, PO, รับของ |
| Sales unit | `MVKE-VRKME` | ใบขาย |
| Unit of issue | `MARC-AUSME` | เบิกจากคลัง |
| WM unit | `MLGN-LVSME` | คลังที่ใช้ WM |

หน่วยที่ใส่ในช่องเหล่านี้ต้องแปลงกลับเป็น Base Unit ได้ จึงต้องมีตัวคูณใน `MARM` หรือเป็นหน่วยมาตรฐานที่ระบบรู้ตัวคูณจากตารางกลาง `T006` อยู่แล้ว

### ตัวอย่างที่ 1 KG กับ TO

เปิด Additional Data ไปที่แท็บ Units of measure พิมพ์ TO ในช่อง AUn (หน่วยอื่น) ของแถวว่าง แล้วกด Enter ระบบเติมเลข 1 กับ 1000 ให้เอง เพราะ KG กับ TO เป็นหน่วยมวลเหมือนกันและมีตัวคูณอยู่ใน `T006` แล้ว ผู้ใช้ต้องกรอกตัวคูณใน material master เองเฉพาะหน่วยที่ไม่มีในตารางกลาง [@help-a07cbd53]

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
  - "ช่อง X คือจำนวนในหน่วยอื่น เก็บที่ `MARM-UMREN` ใช้เป็นตัวหาร"
  - "ช่อง Y คือจำนวนใน Base Unit เก็บที่ `MARM-UMREZ` ใช้เป็นตัวคูณ"
```

ทุกเอกสารแปลงหน่วยด้วยสูตรเดียวกัน

**จำนวนใน Base Unit = จำนวนในหน่วยอื่น × `MARM-UMREZ` ÷ `MARM-UMREN`**

| ขั้น | จำนวนที่ผู้ใช้คีย์หรือเห็น | ค่าที่ระบบคิดและเก็บ |
|---|---|---|
| PO 4500001234 | 0.5 TO ราคา 48,000 ต่อ TO | มูลค่า 24,000 บาท |
| รับของด้วย `MIGO` | 0.5 TO หรือ 500 KG | 0.5 × 1000 ÷ 1 = 500 KG |
| ราคาต่อหน่วย | 48,000 ต่อ TO | 48,000 ÷ 1,000 = 48.00 ต่อ KG |
| เบิกผลิตโครงตู้ 1 ตัว | 12 KG | 12 KG |

### ตัวอย่างที่ 2 ชิ้น กล่อง พาเลต

TG-LOCK-001 นับเป็น PC แต่ผู้ขายส่งเป็นกล่อง กล่องละ 50 ชิ้น และหนึ่งพาเลตวางได้ 40 กล่อง ตัวคูณแบบนี้ไม่มีในตารางกลาง คนสร้างวัสดุต้องกรอกช่อง X และ Y เอง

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
  - "ช่อง Y นับเป็น Base Unit เสมอ จึงต้องใส่ 2000 ชิ้น ถ้าใส่ 40 กล่องจะผิด"
  - "น้ำหนักของทั้งพาเลต รวมน้ำหนักไม้พาเลตด้วย จึงมากกว่า 40 เท่าของกล่อง"
```

เมื่อสั่ง 2 PAL ระบบแปลงเป็น 2 × 2000 ÷ 1 = 4,000 PC คิดที่ชิ้นละ 120.00 เป็นเงิน 480,000 บาท ถ้าคนกรอกเผลอใส่ Y = 40 เพราะคิดว่าหนึ่งพาเลตมี 40 กล่อง ระบบจะรับของเข้าแค่ 80 ชิ้น และถ้า PO ตั้งราคาต่อพาเลตไว้ มูลค่ายังเป็น 480,000 บาทเท่าเดิม ของล็อตนี้จึงเข้าสต็อกในราคาชิ้นละ 6,000 บาท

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
| `M3 333` Specify the conversion factors for the unit of measure & | หน่วยนี้ไม่มีในตารางกลาง ให้กรอก X กับ Y เอง |
| `M3 332` The alternative unit of measure is the same as the base unit of measure | ใส่ Base Unit ซ้ำในช่องหน่วยอื่น ให้ลบแถวนั้น |
| `M3 331` Unit of measure & already exists | มีแถวของหน่วยนี้อยู่แล้ว ให้แก้ที่แถวเดิม |
| `M3 342` Unit of measure & is still used (deletion not possible) | หน่วยนี้ยังถูกใช้เป็น Order Unit, Sales unit หรือ Unit of issue ให้เอาออกจาก view นั้นก่อน |
| `M3 717` Field overflow when converting alternative unit of measure & | แปลงแล้วตัวเลขยาวเกินช่องที่เก็บ ช่อง X กับ Y ใส่ได้ช่องละ 5 หลัก ให้ทอนเศษส่วนให้เล็กลง |
| `M3 337` Conversion factors for alt. units already exist; make sure you check them | เปลี่ยน Base Unit แล้วแต่ตัวคูณเดิมยังอยู่ ต้องตรวจทุกแถว |

ช่อง X กับ Y ไม่รับทศนิยม ถ้าตัวคูณไม่ลงตัวให้ใส่เป็นเศษส่วน เช่น เหล็กเส้น 3 ท่อนหนัก 40 KG ให้ใส่ X = 3 และ Y = 40 แทนการปัดเป็นท่อนละ 13.333 KG

### เปลี่ยน Base Unit ทีหลัง

เปลี่ยนได้เมื่อไม่มีสต็อก และไม่มี PR, PO หรือ scheduling agreement ของวัสดุนั้น [@help-8114c453] ถ้ายังมีอยู่ ระบบขึ้น `M3 189` "The base unit of measure cannot be changed; choose "Display errors"" ให้กดปุ่ม Display errors เพื่อดูว่าติดอะไรบ้าง วัสดุที่มี EAN ผูกอยู่ก็เปลี่ยนไม่ได้เช่นกัน (`M3 783`) วิธีแก้ทีละกรณีอยู่บทที่ 13

::: dev รหัสหน่วยใน database ต่างจากที่เห็นบนจอ
หน่วยหนึ่งมีรหัสภายในตัวเดียว ส่วนรหัสที่แสดงบนจอเปลี่ยนตามภาษา ในระบบมาตรฐาน PC เก็บเป็น `ST` และ CAR เก็บเป็น `KAR` รหัสแสดงผลอยู่ที่ `T006A-MSEH3` การแปลงทำผ่าน conversion exit CUNIT ถ้าค้น `MARA-MEINS` = 'PC' ใน SQL จะไม่เจอ ให้แปลงก่อนด้วย `CONVERSION_EXIT_CUNIT_INPUT`
ถ้าต้องแปลงจำนวนในโปรแกรม ใช้ `MD_CONVERT_MATERIAL_UNIT` อย่าอ่าน `MARM` มาคูณเอง เพราะหน่วยที่ใช้ตัวคูณจากตารางกลางอาจไม่มีแถวใน `MARM`
:::

## EAN และ GTIN

EAN คือเลขใต้บาร์โค้ดของสินค้า เอกสารบางฉบับเรียกว่า GTIN ซึ่งหมายถึงเลขเดียวกัน [@help-4587c153] บนจอ SAP GUI ใช้คำว่า EAN/UPC หนึ่งเลขผูกกับวัสดุเดียวและหน่วยเดียว ชิ้นกับกล่องจึงต้องใช้คนละเลข

EAN 13 หลักมีสามส่วน คือ prefix สามหลักแรก เลขสินค้าจนถึงหลักที่ 12 และ check digit หลักสุดท้าย [@help-9215c453] ตารางนี้คำนวณ check digit ของ FG-CABINET-001 ด้วยมือให้ดู

| ขั้น | ค่า |
|---|---|
| 12 หลักแรก | 9 5 2 0 0 0 0 0 0 0 0 1 |
| คูณสลับ 1, 3, 1, 3 จนครบ | 9×1 + 5×3 + 2×1 + 1×3 = 29 |
| เลขที่ต้องเติมให้ลงท้ายศูนย์ | 30 − 29 = 1 |
| EAN | 9520000000011 |

prefix 952 เป็นชุดที่ GS1 กันไว้สำหรับทำตัวอย่าง อย่าเอาไปใช้จริง

EAN Category (`MARA-NUMTP` ตั้งค่าใน `TNTP`) บอกระบบสองเรื่อง คือเลขนี้ออกโดยใคร และใช้สูตร check digit แบบไหน [@help-9215c453] วิธีกรอกมีสองแบบ [@help-9515c453]

- **ผู้ผลิตกำหนดเลขมาแล้ว** ให้พิมพ์เลขลงช่อง EAN/UPC แล้วกด Enter ระบบหา category ให้เอง
- **บริษัทเราออกเลขเอง** ให้ใส่แค่ category แล้วกด Enter ระบบออกเลขให้

หน่วยเดียวมีหลาย EAN ได้ เช่น ผู้ผลิตเปลี่ยนบาร์โค้ดแล้ว แต่ของรุ่นเก่ายังอยู่บนชั้น ให้เพิ่มเลขที่แท็บ Additional EANs แล้วติ๊ก Main EAN (`MEAN-HPEAN`) หนึ่งเลขต่อหนึ่งหน่วย ระบบคัดลอกเลขหลักไปที่แท็บ Units of measure และขึ้นเครื่องหมาย A ให้รู้ว่าหน่วยนี้มีเลขอื่นอีก [@help-9815c453]

ถ้าเจอ `M3 348` "The EAN & is already used for the material &" แปลว่าเลขนี้ผูกกับวัสดุอื่นอยู่แล้ว ให้หาสาเหตุก่อน ส่วนใหญ่เกิดจากสร้างวัสดุซ้ำ customizing ปรับข้อความนี้เป็นแค่ warning ได้ [@help-9b15c453] แต่ไม่ควรทำถ้าไม่จำเป็น เพราะเมื่อยิงบาร์โค้ดหนึ่งครั้งจะเจอสองวัสดุ แล้วคนหน้างานต้องเดาเองว่าเป็นตัวไหน

## Classification

Classification ใช้เก็บคุณสมบัติที่ material master ไม่มีช่องให้ เช่น ความหนา เกรดเหล็ก ชนิดผิวเคลือบ แล้วค้นวัสดุจากคุณสมบัตินั้นได้ คุณสมบัติหนึ่งข้อเรียกว่า **characteristic** ส่วน **class** คือกลุ่มที่รวม characteristic ที่ใช้ด้วยกันไว้ ก่อนจะค้นได้ต้องสร้าง characteristic สร้าง class แล้วผูกวัสดุเข้ากับ class ตามลำดับ [@help-d5cfb853]

| ขั้น | T-code | ใครทำ | ตัวอย่าง |
|---|---|---|---|
| 1 สร้าง characteristic | `CT04` | ทีม master data | THICKNESS_MM, STEEL_GRADE, COATING |
| 2 สร้าง class ใน class type 001 | `CL02` | ทีม master data | SHEET_STEEL รวมสาม characteristic ข้างบน |
| 3 ผูกวัสดุและใส่ค่า | `MM01`/`MM02` view Classification หรือ `CL20N` ทีละวัสดุ, `CL24N` ทีละ class | ผู้สร้างวัสดุ | RM-STEEL-001 = 1.2 / SPCC / None |
| 4 ค้นหา | `CL30N` | ทุกคน | เหล็กหนา 1.0 ถึง 1.5 mm |

Class type บอกว่ากำลังจัดประเภทอะไร `001` คือวัสดุ `022` กับ `023` คือ batch และ `300` คือ variant (สินค้าที่ลูกค้าเลือกสเปกเอง) [@help-ffae53fc] วัสดุตัวเดียวอยู่ได้หลาย class และหลาย class type

### CT04 สร้าง characteristic

เปิด `CT04` ใส่ชื่อ characteristic กดไอคอน Create แล้วกรอกแท็บ Basic data ตามรูป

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
  - "`CABN-ATERF` ถ้าไม่ใส่ค่า การผูกวัสดุกับ class จะมีสถานะเป็น Incomplete"
```

ถ้าต้องการให้ผู้ใช้เลือกค่าจากรายการ ให้พิมพ์รายการนั้นในแท็บ **Values** ถ้าติ๊ก Additional Values (`CABN-ATSON`) ผู้ใช้จะพิมพ์ค่านอกรายการได้ [@help-765dcf53] เกรดเหล็กไม่ควรเปิดช่องนี้ เพราะจะมีทั้ง "SPCC", "spcc-sd" และ "SPCC sd" ปนกันจนค้นได้ไม่ครบ

ถ้าคุณสมบัตินั้นมีช่องใน material master อยู่แล้ว เช่น Basic material หรือ Volume ใน `MARA` อย่าสร้าง characteristic ให้คนกรอกซ้ำ ให้สร้างเป็น reference characteristic คือ characteristic ที่ชี้ไปยังฟิลด์เดิม แล้วใช้ค้นหาได้เหมือนกัน [@help-ffd4e453] ตั้งได้ในแท็บ Addnl data

### CL02 รวม characteristic เป็น class

1. เปิด `CL02` ใส่ Class เป็น SHEET_STEEL และ Class type เป็น 001 แล้วกด Create
2. แท็บ Basic data ใส่คำอธิบาย และเลือก Status เป็น Released [@help-890f379f]
3. แท็บ **Char.** ใส่ THICKNESS_MM, STEEL_GRADE และ COATING ทีละแถวในคอลัมน์ Characteristic Name แล้วบันทึก [@help-2391b4c9]

### ใส่ค่าให้วัสดุ

เปิดวัสดุที่ view Classification แล้วเลือก class type 001 พิมพ์ SHEET_STEEL ในกรอบ Assignments แล้วกด Enter ช่องของ characteristic ทั้งสามจะขึ้นในกรอบล่าง ใส่ค่าให้ครบแล้วบันทึก [@help-771c9b38]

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
  - "ถ้า Material Type ใช้ได้หลาย class type ระบบถามก่อนเปิดจอ เปลี่ยนทีหลังได้จากปุ่ม Change class type"
  - "ชื่อ class ที่ผูก เก็บที่ `KLAH-CLASS`"
  - "สถานะของการผูก `KSSK-STATU` ในระบบมาตรฐาน 1 = Released"
  - "`AUSP-ATFLV` เก็บค่าตัวเลข ค่าตัวอักษรเก็บที่ `AUSP-ATWRT`"
```

ถ้าใส่ class แล้วแต่ค้นวัสดุไม่เจอ ให้ดูคอลัมน์ Status ก่อน เพราะค่าเริ่มต้นของการค้นหาแสดงเฉพาะวัสดุที่เป็น Released ผู้ใช้ต้องเปิดใน user settings เองจึงจะเห็นสถานะอื่น [@help-83d5e453] สถานะมีสามแบบ [@help-1804e153]

- **Released** ใส่ค่าบังคับครบแล้ว
- **Incomplete** ยังขาดค่าบังคับ ระบบตั้งสถานะนี้ให้เอง
- **Locked** มีคนล็อกไว้เพื่อให้ตรวจใหม่

ถ้ากดเข้า Classification แล้วเจอ `M3 399` "Classification not defined for material type & of this material" แปลว่า Material Type นั้นยังไม่ได้เปิด view Classification ไว้ใน `OMS2`

### CL30N ค้นหา

เปิด `CL30N` ใส่ class กับ class type แล้วกด Enter ใส่ค่าที่ต้องการหาในช่องของแต่ละ characteristic แล้วกด Find in initial class [@help-0d90ce53]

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

ค่าเริ่มต้นของระบบแสดงผลไม่เกิน 100 รายการ [@help-83d5e453] ถ้าได้ 100 รายการพอดี อาจยังมีวัสดุที่ไม่ได้แสดง ให้เพิ่ม Maximum hits ใน user settings แล้วค้นใหม่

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
ถ้า class type นั้นตั้งให้จัดประเภท object ได้หลายชนิด (`TCLA-MULTOBJ`) ช่อง `KSSK-OBJEK` และ `AUSP-OBJEK` จะเก็บเลขภายในแทน ต้องเอาเลขนั้นไปหาเลขวัสดุใน `INOB` ผ่าน `INOB-CUOBJ` ให้ตรวจเรื่องนี้ก่อนเขียน JOIN ทุกครั้ง ส่วน `CABN` และ `KSML` ใช้ `ATINN` ซึ่งเป็นเลขภายในที่แต่ละระบบไม่ตรงกัน ห้าม hard code
:::

::: s4 S/4HANA: ช่องเดียวกันแต่ Fiori ใช้คนละชื่อ
ใน S/4HANA จอ SAP GUI ยังใช้ชื่อเดิม แต่แอป Fiori เรียก Material ว่า Product หัวแอปจึงแสดง Product type, Product group, Base unit of measure, GTIN และ GTIN category [@help-3643f856] ซึ่งตรงกับ Material Type, Material Group, Base Unit of Measure, EAN/UPC และ EAN Category บนจอ GUI ทั้งสองฝั่งใช้ฟิลด์เดียวกันใน `MARA` แก้จากฝั่งไหนก็เห็นเหมือนกัน ถ้าบริษัทมีผู้ใช้ทั้งสองแบบ ให้ใส่ชื่อคู่กันไว้ในคู่มือ ภาพจอของแอปอยู่ในบทที่ 28
:::

## ข้อความยาว

Additional Data มีข้อความยาวสามชนิด แต่ละชนิดเก็บได้ทุกภาษา ภาษาละหนึ่งข้อความ และใช้ร่วมกันทุก plant [@help-7215c453] ข้อความอีกสามชนิดอยู่ใน view ของแผนก คอลัมน์ TDOBJECT กับ TDID คือรหัสที่โปรแกรมใช้อ่านข้อความ มาจากเอกสาร migration ของ SAP [@help-6a317abf] ผู้ใช้ทั่วไปข้ามสองคอลัมน์นี้ได้

| ข้อความ | กรอกที่ | TDOBJECT | TDID | ใช้ที่ไหน |
|---|---|---|---|---|
| Basic data text | Additional Data | MATERIAL | GRUN | อ่านกันภายในบริษัท |
| Inspection text | Additional Data | MATERIAL | PRUE | เอกสารตรวจรับ |
| Internal comment | Additional Data | MATERIAL | IVER | อ่านกันภายในบริษัท |
| Purchase order text | view Purchase order text | MATERIAL | BEST | พิมพ์ลง PO (บทที่ 7) |
| Sales text | view Sales text | MVKE | 0001 | ใบขายและใบส่งของ (บทที่ 9) |
| MRP text (Material memo) | view กลุ่ม MRP หรือ `MD04` (บทที่ 8) | MDTXT | LTXT | ผู้วางแผนใช้อ่าน |

ถ้าต้องนำเข้าข้อความสามชนิดแรกทีละมาก จะใช้ batch input (LSMW, SHDB) ทันทีไม่ได้ เพราะช่องเป็น text editor ต้องเปลี่ยน subscreen ใน customizing ก่อน [@help-7215c453] ใช้ BAPI ง่ายกว่า (บทที่ 24)

::: dev อ่านข้อความด้วย READ_TEXT
หัวข้อความอยู่ใน `STXH-TDOBJECT`, `STXH-TDNAME`, `STXH-TDID`, `STXH-TDSPRAS` ส่วนเนื้อข้อความใน `STXL` ถูกบีบอัดไว้ เปิดดูด้วย `SE16N` ไม่รู้เรื่อง ต้องเรียก `READ_TEXT` โดยส่ง ID = GRUN, OBJECT = MATERIAL และ NAME เป็นเลขวัสดุรูปแบบภายใน ถ้าต้องการรู้แค่ว่าวัสดุตัวไหนมีข้อความบ้าง ให้ SELECT จาก `STXH` จะเร็วกว่ามาก
:::

::: check ก่อนส่งวัสดุให้แผนกอื่นเติมต่อ
- Base Unit เป็นหน่วยเล็กที่สุดที่ต้องนับ และลองแปลงหน่วยอื่นกลับแล้วตรงกับของจริงทุกหน่วย
- น้ำหนักเป็นของ 1 Base Unit และ Net ไม่มากกว่า Gross
- EAN ของชิ้นกับของกล่องเป็นคนละเลข และ check digit ถูกต้อง
- Description มีครบทุกภาษาที่บริษัทใช้ และเรียงคำตามมาตรฐานเดียวกัน
- Classification เป็น Released ถ้าบริษัทใช้การค้นด้วยคุณสมบัติ
:::
