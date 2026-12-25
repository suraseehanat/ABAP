# พจนานุกรมฟิลด์ตามแท็บ

ภาคผนวกนี้มีไว้เปิดหา เรียงตามแท็บใน MM01 ใช้สองทาง คือเห็นช่องบนจอแล้วอยากรู้ว่าเก็บที่ฟิลด์ไหน หรือเห็นชื่อฟิลด์ในรายงานแล้วอยากรู้ว่ามาจากช่องไหน ฉบับอิเล็กทรอนิกส์ให้กดค้นด้วยชื่อฟิลด์ได้เลย

ชนิดและความยาวทุกแถวดึงจาก ABAP Dictionary ของ ECC [@ds-marc; @ds-mara; @ds-mbew; @ds-mvke; @ds-mard] ถ้าระบบของคุณเป็นรุ่นอื่นหรือลง add-on ให้เช็กซ้ำใน `SE11` ตามรูปข้างล่าง ส่วนป้ายบนจออาจสั้นยาวหรือใช้ตัวใหญ่ตัวเล็กต่างกันตาม release และตามขนาดช่อง

## อ่านตารางอย่างไร

| ชนิด | หมายถึง | ข้อควรรู้ |
|---|---|---|
| CHAR | ตัวอักษร | ช่องติ๊กคือ CHAR 1 ค่า X คือติ๊ก ว่างคือไม่ติ๊ก |
| NUMC | ตัวเลขที่เก็บเป็นข้อความ | มีศูนย์นำหน้าเสมอ |
| DEC | ตัวเลขมีทศนิยม | DEC 3 คือใส่ได้ไม่เกิน 999 |
| QUAN 13,3 | จำนวน | รวม 13 หลัก เป็นทศนิยม 3 หลัก เศษที่เล็กกว่า 0.001 จึงถูกปัดหาย |
| CURR 11,2 | จำนวนเงิน | ทศนิยมจริงขึ้นกับสกุลเงิน เงินเยนที่อ่านตรงจากตารางจะดูน้อยไป 100 เท่า |
| UNIT | หน่วยนับ | เก็บรหัสภายใน เช่นจอแสดง PC แต่ในตารางเป็น ST |
| DATS | วันที่ | เก็บแบบ YYYYMMDD |
| LANG | รหัสภาษา | จอแสดง EN แต่ในตารางเก็บตัวเดียวเป็น E |
| FLTP, INT2 | เลขทศนิยมลอย และจำนวนเต็ม | เจอน้อย |

```sapgui
caption: เช็กชนิดและความยาวในระบบของตัวเอง ด้วย SE11 แท็บ Fields
tcode: SE11
title: "Dictionary: Display Table"
menu: [Table, Edit, Goto, Utilities, Extras, Environment, System, Help]
apptb: [Technical Settings, "Append Structure...", {t: Contents, n: 1}]
tabs: [Attributes, Delivery and Maintenance, Fields, Entry help/check, Currency/Quantity Fields]
active: 2
body:
  - rows:
      - [{l: Transp. Table, v: MARC, w: 18, ro: true}, {v: Active, w: 10, ro: true}]
      - [{l: Short Description, v: Plant Data for Material, w: 40, ro: true}]
  - table:
      sel: false
      cols: [{h: Field, w: 10}, {h: Key, w: 5}, {h: Data element, w: 14}, {h: Data Type, w: 10}, {h: Length, w: 7, r: true}, {h: Decimals, w: 8, r: true}, {h: Short Description, w: 30}]
      rows:
        - [MANDT, {cb: true}, MANDT, CLNT, "3", "0", Client]
        - [MATNR, {cb: true}, MATNR, CHAR, {v: "18", n: 2}, "0", Material Number]
        - [WERKS, {cb: true}, WERKS_D, CHAR, "4", "0", Plant]
        - [PSTAT, {cb: false}, PSTAT_D, CHAR, "15", "0", Maintenance status]
        - [DISMM, {cb: false}, {v: DISMM, n: 3}, CHAR, "2", "0", MRP Type]
        - [PLIFZ, {cb: false}, PLIFZ, DEC, "3", "0", Planned delivery time in days]
        - [EISBE, {cb: false}, EISBE, QUAN, "13", "3", Safety stock]
notes:
  - "กดดูข้อมูลจริงในตาราง ต้องมีสิทธิ์แบบเดียวกับ `SE16N`"
  - "ใน S/4HANA บรรทัดนี้เป็น 40 โปรแกรมที่ตัดเลขวัสดุไว้ 18 ตัวจึงต้องตรวจทุกตัว"
  - "ดับเบิลคลิกเพื่อดูคำอธิบายฟิลด์ เหมือนที่เห็นตอนกด F1 บนจอ"
```

ทางลัดจากหน้าจอคือยืนที่ช่องแล้วกด F1 ตามด้วย Technical Information (บทที่ 4) บางช่องจอแสดงชื่อโครงสร้างของหน้าจอ ไม่ใช่ตารางจริง ถ้าเอาชื่อนั้นไปค้นใน SE16N แล้วไม่เจอ ให้มาหาในตารางข้างล่างแทน

::: s4 ของที่ต่างใน S/4HANA
`MARA-MATNR` ยาว 40 แต่ค่าเริ่มต้นยังทำงานที่ 18 ตัวจนกว่าบริษัทจะเปิดใช้ [@help-8aecfa1e] ฟิลด์จำนวนสต็อกใน `MARD` กับ `MARC` ยังอยู่ชื่อเดิม แต่คำนวณให้ตอนอ่าน (บทที่ 22)
:::

ช่องที่ขึ้นหลายแท็บ เช่น Plant-sp.matl status หรือ Base Unit of Measure ลงไว้ที่แท็บที่เจ้าของข้อมูลกรอก แก้จากแท็บไหนก็เป็นค่าเดียวกัน ช่องของ add-on และของ retail ไม่ได้ลงไว้ ส่วนค่า classification กับข้อความยาวอยู่ในตารางกลาง ดูบทที่ 22

## หัวจอและรหัสระดับองค์กร

ช่องกลุ่มนี้กรอกตอนเปิด MM01 เกือบทั้งหมดกลายเป็นคีย์ของแถวข้อมูล พิมพ์ผิดแก้ไม่ได้ ต้องสร้างแถวใหม่ มีแค่ Industry sector กับ Material Type ที่เป็นฟิลด์ธรรมดาใน `MARA`

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Material | `MARA-MATNR` | CHAR 18 | เลขวัสดุ คีย์ของทุกตาราง | ปล่อยว่างได้ถ้าใช้เลขรันภายใน (บทที่ 3) |
| Industry sector | `MARA-MBRSH` | CHAR 1 | กลุ่มอุตสาหกรรม | คุมหน้าตาจอ เปลี่ยนทีหลังไม่ได้ |
| Material Type | `MARA-MTART` | CHAR 4 | ชนิดวัสดุ | คุม view, การลงปริมาณและมูลค่า, valuation class ที่เลือกได้ เปลี่ยนด้วย `MMAM` |
| Plant | `MARC-WERKS` | CHAR 4 | โรงงานหรือคลัง | บังคับกับ MRP, Work Scheduling, Quality, Accounting, Costing ส่วน view อื่นเว้นได้ แต่ช่องระดับ plant จะไม่ขึ้น |
| Storage location | `MARD-LGORT` | CHAR 4 | ที่เก็บใน plant | ไม่ใส่ก็สร้าง view ได้ แต่จะไม่มีแถวใน `MARD` |
| Sales Org. | `MVKE-VKORG` | CHAR 4 | หน่วยงานขาย | คู่กับ Distr. Channel เสมอ |
| Distr. Channel | `MVKE-VTWEG` | CHAR 2 | ช่องทางขาย | บางระบบใช้ข้อมูลร่วมกันหลายช่องทาง (บทที่ 9) |
| Valuation area | `MBEW-BWKEY` | CHAR 4 | ระดับที่คุมมูลค่า | เท่ากับ plant ในระบบส่วนใหญ่ รวมทั้งในเล่มนี้ |
| Valuation type | `MBEW-BWTAR` | CHAR 10 | ชุดราคาย่อยเมื่อใช้ split valuation | ว่างคือแถวหลัก |
| Warehouse No. | `MLGN-LGNUM` | CHAR 3 | เลข warehouse | เห็นเมื่อใช้ WM |
| Storage type | `MLGT-LGTYP` | CHAR 3 | ประเภทพื้นที่ใน warehouse | ใส่เมื่อต้องการค่าเฉพาะ storage type |

## Basic data 1

ทั้งแท็บใช้ร่วมกันทุก plant แก้ที่นี่ที่เดียวกระทบทั้งบริษัท

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Material description | `MAKT-MAKTX` | CHAR 40 | ชื่อวัสดุ แยกตามภาษา | สำเนาตัวใหญ่เก็บใน `MAKT-MAKTG` ใช้ค้นหา |
| Base Unit of Measure | `MARA-MEINS` | UNIT 3 | หน่วยที่ใช้คุมสต็อก | มีสต็อกหรือเอกสารแล้วเปลี่ยนยากมาก (บทที่ 13) |
| Material Group | `MARA-MATKL` | CHAR 9 | กลุ่มวัสดุสำหรับจัดซื้อและรายงาน | ตาราง `T023` ตั้งที่ `OMSF` |
| Old material number | `MARA-BISMT` | CHAR 18 | เลขเดิมจากระบบเก่า | ค้นได้ใน F4 ระบบไม่เช็กซ้ำ |
| Ext. Matl Group | `MARA-EXTWG` | CHAR 18 | กลุ่มวัสดุตามมาตรฐานภายนอก | ใช้เป็นตัวกรองรายงาน |
| Division | `MARA-SPART` | CHAR 2 | สายผลิตภัณฑ์ | ใช้หา sales area และ business area ใน SD ตั้งที่ `OVXB` |
| Lab/Office | `MARA-LABOR` | CHAR 3 | ห้องแล็บหรือฝ่ายออกแบบที่ดูแล | ใช้เป็นข้อมูลอ้างอิง |
| Product allocation | `MARA-KOSCH` | CHAR 18 | ขั้นตอนแบ่งโควตาสินค้าขาย | ใช้เมื่อเปิด product allocation ใน SD |
| Prod.hierarchy | `MARA-PRDHA` | CHAR 18 | ลำดับชั้นสินค้า | เป็นค่าตั้งต้นให้ช่องเดียวกันใน Sales Org 2 |
| X-plant matl status | `MARA-MSTAE` | CHAR 2 | สถานะวัสดุทุก plant | ตั้งค่าบล็อกที่ `OMS4` ระบบตรวจทั้งช่องนี้และช่องระดับ plant |
| Valid from | `MARA-MSTDE` | DATS 8 | วันที่สถานะเริ่มมีผล | ว่างคือมีผลทันที |
| Assign effect. vals | `MARA-KZEFF` | CHAR 1 | ใส่ค่า effectivity เองได้ตอนแตก BOM | แทนวันที่ปกติ หรือเลือกเปิดปิด change number ทีละเลข |
| GenItemCatGroup | `MARA-MTPOS_MARA` | CHAR 4 | item category group กลาง | ค่าตั้งต้นมาจาก Material Type |
| Authorization Group | `MARA-BEGRU` | CHAR 4 | กลุ่มสิทธิ์ของวัสดุ | ตรวจผ่าน M_MATE_MAT (บทที่ 25) |
| Gross Weight | `MARA-BRGEW` | QUAN 13,3 | น้ำหนักรวมบรรจุภัณฑ์ | ใช้คำนวณน้ำหนักใบส่งของ |
| Net Weight | `MARA-NTGEW` | QUAN 13,3 | น้ำหนักสุทธิ | ต้องไม่เกิน gross weight |
| Weight unit | `MARA-GEWEI` | UNIT 3 | หน่วยน้ำหนัก | ใช้ทั้ง gross และ net |
| Volume | `MARA-VOLUM` | QUAN 13,3 | ปริมาตรต่อหน่วยฐาน | ใช้จัดรถและคำนวณพื้นที่ |
| Volume unit | `MARA-VOLEH` | UNIT 3 | หน่วยปริมาตร | กรอกคู่กับ Volume |
| Size/dimensions | `MARA-GROES` | CHAR 32 | ขนาด เป็นข้อความ | ระบบไม่เอาไปคำนวณ |
| EAN/UPC | `MARA-EAN11` | CHAR 18 | บาร์โค้ดของหน่วยฐาน | เก็บซ้ำใน `MEAN` และ `MARM` |
| EAN Category | `MARA-NUMTP` | CHAR 2 | ชนิดบาร์โค้ด | กำหนดช่วงเลขและ check digit |
| Matl Grp Pack.Matls | `MARA-MAGRV` | CHAR 4 | กลุ่มวัสดุสำหรับหาบรรจุภัณฑ์ | ใช้ตอนแพ็กของใน delivery |
| Ref. mat. for pckg | `MARA-RMATP` | CHAR 18 | วัสดุต้นแบบของวิธีแพ็ก | ใช้ packing instruction ร่วมกับตัวนั้น |

## Basic data 2

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Prod./insp. memo | `MARA-FERTH` | CHAR 18 | เลขเอกสารการผลิตหรือตรวจ | ข้อความอิสระ |
| Ind. Std Desc. | `MARA-NORMT` | CHAR 18 | รหัสมาตรฐาน เช่น JIS, ISO | ข้อมูลอ้างอิง F4 ของวัสดุไม่มีทางค้นด้วยช่องนี้ |
| Basic material | `MARA-WRKST` | CHAR 48 | วัสดุพื้นฐาน เช่น เหล็ก, PP | ตั้งรายการที่อนุญาตได้ที่ `OMT6` |
| CAD Indicator | `MARA-CADKZ` | CHAR 1 | สร้างหรือคุมจากระบบ CAD | X = ใช่ |
| DG indicator profile | `MARA-PROFL` | CHAR 3 | โปรไฟล์สินค้าอันตราย | ใช้กับ EHS และการขนส่ง |
| Environmentally rlvt | `MARA-KZUMW` | CHAR 1 | เกี่ยวกับสิ่งแวดล้อม | ใช้สั่งพิมพ์ safety data sheet ตอนส่งของ |
| In bulk/liquid | `MARA-ILOOS` | CHAR 1 | ของเทกองหรือของเหลว | ใช้กับเอกสารสินค้าอันตราย |
| Highly viscous | `MARA-IHIVI` | CHAR 1 | ของหนืด | ใช้กับเอกสารสินค้าอันตราย |
| Document | `MARA-ZEINR` | CHAR 22 | เลขเอกสารหรือแบบ ที่ไม่ได้อยู่ใน DMS | แบบใน DMS ผูกผ่าน Document data แทน |
| Document type | `MARA-ZEIAR` | CHAR 3 | ชนิดเอกสาร | ข้อความอ้างอิง |
| Doc.vers. | `MARA-ZEIVR` | CHAR 2 | เวอร์ชันของแบบ | ข้อความอ้างอิง |
| Page number | `MARA-BLATT` | CHAR 3 | หน้าที่ | ข้อความอ้างอิง |
| No. sheets | `MARA-BLANZ` | NUMC 3 | จำนวนแผ่น | ตัวเลข 3 หลัก |
| Doc.ch.no. | `MARA-AESZN` | CHAR 6 | เลขที่แก้แบบ | ไม่ใช่ change number ของ ECM |
| Page format | `MARA-ZEIFO` | CHAR 4 | ขนาดกระดาษของแบบ | เช่น A3 |
| Cross-plant CM | `MARA-SATNR` | CHAR 18 | วัสดุ configurable ต้นแบบ | ใช้กับ variant ของวัสดุ |
| Material is configurable | `MARA-KZKFG` | CHAR 1 | วัสดุนี้เลือก option ได้ | Material Type KMAT ตั้งมาให้ |

## Packaging data

กลุ่มนี้เห็นเมื่อเป็น packaging material เช่น PK-CARTON-001 (VERP) วัสดุอื่นระบบมาตรฐานซ่อนไว้

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Shipping matl type | `MARA-VHART` | CHAR 4 | ชนิดบรรจุภัณฑ์ | คุมว่าใช้แพ็กอะไรได้ |
| Allowed pkg weight | `MARA-ERGEW` | QUAN 13,3 | น้ำหนักบรรจุสูงสุด | เกินแล้วแพ็กไม่ได้ หน่วยอยู่ที่ `MARA-ERGEI` |
| Allowed pkg volume | `MARA-ERVOL` | QUAN 13,3 | ปริมาตรบรรจุสูงสุด | เกินแล้วแพ็กไม่ได้ หน่วยอยู่ที่ `MARA-ERVOE` |
| Excess wt tolerance | `MARA-GEWTO` | DEC 3,1 | ยอมให้หนักเกินกี่เปอร์เซ็นต์ | ใช้ร่วมกับน้ำหนักบรรจุสูงสุด |
| Excess volume tol. | `MARA-VOLTO` | DEC 3,1 | ยอมให้ปริมาตรเกินกี่เปอร์เซ็นต์ | ใช้ร่วมกับปริมาตรบรรจุสูงสุด |
| Filling level | `MARA-FUELG` | DEC 3 | บรรจุได้เต็มแค่ไหน เป็นเปอร์เซ็นต์ | ข้อมูลอ้างอิง ระบบไม่เอาไปคำนวณ |
| Stackability factor | `MARA-STFAK` | INT2 5 | ซ้อนได้กี่ชั้น | ข้อมูลอ้างอิง ระบบไม่เอาไปคำนวณ |
| Closed | `MARA-KZGVH` | CHAR 1 | กล่องปิด ปริมาตรคงที่ | ไม่ติ๊กคือปริมาตรรวมบวกตามของที่ใส่ |

## Additional data

เปิดด้วยปุ่ม Additional data ไม่ใช่แท็บปกติ หนึ่งวัสดุมีได้หลายแถวในทุกตารางกลุ่มนี้

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Language | `MAKT-SPRAS` | LANG 1 | ภาษาของคำอธิบาย | ไม่มีภาษาไหน จอภาษานั้นจะขึ้นชื่อว่าง |
| Alternative unit (AUn) | `MARM-MEINH` | UNIT 3 | หน่วยทางเลือก | หน่วยฐานมีแถวของตัวเอง 1 ต่อ 1 เสมอ |
| X | `MARM-UMREN` | DEC 5 | ตัวหาร จำนวนในหน่วยทางเลือก | 1 PAL = 10 PC ใส่ 1 ที่นี่ |
| Y | `MARM-UMREZ` | DEC 5 | ตัวคูณ จำนวนในหน่วยฐาน | 1 PAL = 10 PC ใส่ 10 ที่นี่ |
| Length | `MARM-LAENG` | QUAN 13,3 | ความยาวของหน่วยนั้น | ใช้จัดพาเลตและวางของใน EWM |
| Width | `MARM-BREIT` | QUAN 13,3 | ความกว้างของหน่วยนั้น | คู่กับ Unit of dimension |
| Height | `MARM-HOEHE` | QUAN 13,3 | ความสูงของหน่วยนั้น | คู่กับ Unit of dimension |
| Unit of dimension | `MARM-MEABM` | UNIT 3 | หน่วยของความยาว | เช่น MM, CM |
| Volume ของหน่วย | `MARM-VOLUM` | QUAN 13,3 | ปริมาตรของหน่วยทางเลือก | หน่วยปริมาตรอยู่ที่ `MARM-VOLEH` |
| Gross weight ของหน่วย | `MARM-BRGEW` | QUAN 13,3 | น้ำหนักของหน่วยทางเลือก | แถวหน่วยฐานตรงกับ `MARA-BRGEW` หน่วยน้ำหนักอยู่ที่ `MARM-GEWEI` |
| Lower-Level UoM | `MARM-MESUB` | UNIT 3 | หน่วยชั้นถัดลงไปในลำดับการแพ็ก | เช่น PAL ประกอบด้วย CAR |
| EAN/UPC ของหน่วย | `MEAN-EAN11` | CHAR 18 | บาร์โค้ดหลายตัวต่อหน่วย | ใส่ได้ไม่จำกัดตัว |
| Main EAN | `MEAN-HPEAN` | CHAR 1 | บาร์โค้ดหลัก | หนึ่งตัวต่อหน่วย ตัวนี้ถูกเก็บใน `MARA` หรือ `MARM` |
| Total consumption | `MVER-GSV01` | QUAN 13,3 | ยอดใช้รวมของงวด 1 แยกตาม plant | ระบบบวกจากการเบิก มีถึง `MVER-GSV13` |
| Corr.total consump. | `MVER-MGV01` | QUAN 13,3 | ยอดใช้ที่คนแก้ไว้ งวด 1 | forecast คิดจากช่องนี้ |
| Unplnd consumption | `MVER-UNV01` | QUAN 13,3 | ยอดเบิกที่ไม่มี reservation งวด 1 | ใช้ดูว่าเบิกนอกแผนมากแค่ไหน |

## Sales: Sales Org. Data 1

ช่องที่ขึ้นต้น MVKE เป็นของคู่ Sales Org กับ Distr. Channel ช่อง MLAN เป็นของประเทศ

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Sales unit | `MVKE-VRKME` | UNIT 3 | หน่วยขาย | ว่างคือใช้หน่วยฐาน |
| Sales unit not var. | `MVKE-VAVME` | CHAR 1 | ห้ามขายหน่วยอื่น | X = ล็อกหน่วยขาย |
| Unit of Measure Grp | `MVKE-MEGRU` | CHAR 4 | กลุ่มหน่วยที่ใช้ปัดเศษ | ใช้คู่ Rounding profile |
| X-distr.chain status | `MARA-MSTAV` | CHAR 2 | สถานะการขายทุกช่องทาง | ตาราง `TVMS` |
| Valid from | `MARA-MSTDV` | DATS 8 | วันที่สถานะขายกลางเริ่มมีผล | ว่างคือทันที |
| DChain-spec. status | `MVKE-VMSTA` | CHAR 2 | สถานะการขายเฉพาะช่องทาง | ใช้หยุดขายทีละช่องทาง |
| Valid from | `MVKE-VMSTD` | DATS 8 | วันที่สถานะเฉพาะช่องทางเริ่มมีผล | ว่างคือทันที |
| Delivering Plant | `MVKE-DWERK` | CHAR 4 | plant ที่ส่งของเป็นค่าตั้งต้น | ใช้เมื่อ customer-material info กับ ship-to ไม่ได้ระบุ plant |
| Cash discount | `MVKE-SKTOF` | CHAR 1 | รายการนี้ได้ส่วนลดเงินสด | X = ได้ |
| Tax classification | `MLAN-TAXM1` | CHAR 1 | รหัสภาษีขายตามประเทศ | มีได้ถึง `MLAN-TAXM9` ตามจำนวนภาษีของประเทศ ค่าตั้งที่ `OVK4` |
| Country | `MLAN-ALAND` | CHAR 3 | ประเทศต้นทางของภาษี | ระบบเพิ่มแถวให้ตามประเทศของ plant |
| Min. order qty | `MVKE-AUMNG` | QUAN 13,3 | สั่งขั้นต่ำ ในหน่วยฐาน | ต่ำกว่านี้ sales order เตือน |
| Min. dely qty | `MVKE-LFMNG` | QUAN 13,3 | ส่งขั้นต่ำต่อครั้ง ในหน่วยฐาน | ตรวจตอนสร้าง delivery |
| Delivery unit | `MVKE-SCMNG` | QUAN 13,3 | ส่งเป็นทวีคูณของจำนวนนี้ | หน่วยอยู่ที่ `MVKE-SCHME` |
| Rounding Profile | `MVKE-RDPRF` | CHAR 4 | โปรไฟล์ปัดจำนวนขาย | ตั้งค่าใน customizing |

## Sales: Sales Org. Data 2

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Matl statistics grp | `MVKE-VERSG` | CHAR 1 | กลุ่มสถิติการขาย | ว่างแล้วรายงาน SIS ไม่เก็บยอด |
| Volume rebate group | `MVKE-BONUS` | CHAR 2 | กลุ่มคิดส่วนลดสะสม | ใช้ใน rebate agreement ของ ECC ส่วน S/4HANA ใช้ condition contract (บทที่ 9) |
| Commission group | `MVKE-PROVG` | CHAR 2 | กลุ่มค่าคอมมิชชัน | ใช้ในเงื่อนไขราคา |
| Pricing Ref. Matl | `MVKE-PMATN` | CHAR 18 | ใช้ราคาของวัสดุอื่น | ไม่ต้องตั้งราคาตัวเอง |
| Material pricing grp | `MVKE-KONDM` | CHAR 2 | กลุ่มราคา | ตั้งส่วนลดทีเดียวทั้งกลุ่ม |
| Acct assignment grp | `MVKE-KTGRM` | CHAR 2 | กลุ่มบัญชีรายได้ | ตัวหลักของ `VKOA` ว่างแล้วใบแจ้งหนี้อาจค้างไม่เข้า FI |
| Item category group | `MVKE-MTPOS` | CHAR 4 | กลุ่มที่ใช้หา item category | NORM = ขายจากสต็อก |
| Product hierarchy | `MVKE-PRODH` | CHAR 18 | ลำดับชั้นสินค้าฝั่งขาย | ใช้ในราคาและ CO-PA |
| Material group 1 | `MVKE-MVGR1` | CHAR 3 | กลุ่มอิสระของฝ่ายขาย ช่อง 1 | ช่อง 2 ถึง 5 คือ `MVKE-MVGR2` ถึง `MVKE-MVGR5` |
| Product attribute 1 | `MVKE-PRAT1` | CHAR 1 | คุณสมบัติสินค้า ช่อง 1 | ใบขายเทียบกับที่ ship-to รับได้ มีสิบช่อง ช่องสุดท้ายคือ `MVKE-PRATA` |

## Sales: General/Plant และ Foreign Trade

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Trans. Grp | `MARA-TRAGR` | CHAR 4 | กลุ่มขนส่ง | ใช้หาเส้นทาง (route) |
| LoadingGrp | `MARC-LADGR` | CHAR 4 | กลุ่มการขึ้นของ | ว่างแล้วหา shipping point ไม่เจอ |
| Replacement part | `MARC-ATPKZ` | CHAR 1 | เป็นอะไหล่ทดแทนไหม | ว่าง ไม่ใช่, A เป็นได้, B เป็นเสมอ ใช้กับ VAT ของชิ้นส่วนเก่าตอนออกใบแจ้งหนี้ |
| Setup time (shipping) | `MARC-VRVEZ` | DEC 5,2 | เวลาเตรียมขึ้นของ เป็นวัน | ใช้วางแผนกำลังงานฝ่ายจัดส่ง ไม่เลื่อนวันส่งในใบขาย (บทที่ 9) |
| Processing time (shipping) | `MARC-VBEAZ` | DEC 5,2 | เวลาขึ้นของต่อ base quantity เป็นวัน | ใช้คู่ช่องถัดไป |
| Base quantity (shipping) | `MARC-VBAMG` | QUAN 13,3 | จำนวนฐานของเวลาข้างบน | ใช้คู่ช่องบน |
| Comm./imp. code no. | `MARC-STAWN` | CHAR 17 | พิกัดศุลกากร | ใน S/4HANA ย้ายไปจัดการฝั่ง international trade (บทที่ 7) |
| Commodity code unit | `MARC-EXPME` | UNIT 3 | หน่วยที่ใช้ในพิกัด | แสดงตามพิกัดที่เลือก |
| Export/import group | `MARC-MTVER` | CHAR 4 | กลุ่มวัสดุนำเข้าส่งออก | ใช้หา procedure ใน customizing |
| CAS number (pharm.) | `MARC-CASNR` | CHAR 15 | เลข CAS ของยาที่ยกเว้นอากร | อ้างรายการของ WHO |
| PRODCOM no. | `MARC-GPNUM` | CHAR 9 | เลขสถิติการผลิตของสหภาพยุโรป | ไม่ค่อยใช้ในไทย |
| Control code | `MARC-STEUC` | CHAR 16 | รหัสคุมภาษีของบางประเทศ | เช่นรหัส HSN ของอินเดีย |
| Country of origin | `MARC-HERKL` | CHAR 3 | ประเทศแหล่งกำเนิด | ใช้กับใบรับรองถิ่นกำเนิด |
| Region of origin | `MARC-HERKR` | CHAR 3 | รัฐหรือภูมิภาคแหล่งกำเนิด | กรอกคู่กับประเทศ |
| CAP prod. group | `MARC-MOGRU` | CHAR 6 | กลุ่มสินค้าเกษตรของ EU | นอก EU ไม่ใช้ |
| CAP product list no. | `MARC-MOWNR` | CHAR 12 | เลขรายการสินค้าเกษตรของ EU | นอก EU ไม่ใช้ |
| Preference status | `MARC-PREFE` | CHAR 1 | ผลตรวจสิทธิ์ภาษีพิเศษ | A ยังไม่ตรวจ, C ได้, D ไม่ได้ |
| Vendor decl. status | `MARC-PRENE` | CHAR 1 | มีคำรับรองจากผู้ขายไหม | A ยังไม่ตรวจ, B ผ่าน, C มีคำรับรองระยะยาว, D ไม่ผ่าน |
| Vendor decl. date | `MARC-PRENG` | DATS 8 | วันหมดอายุคำรับรองของผู้ขาย | กรอกคู่กับช่องบน |
| Exemption certificate | `MARC-PRENC` | CHAR 1 | สถานะใบยกเว้นของสินค้าควบคุม | A ยื่นขอ, B อนุมัติ, C ไม่อนุมัติ |
| Exemption cert. no. | `MARC-PRENO` | CHAR 8 | เลขที่ใบยกเว้น | กรอกคู่กับวันออกใบ |
| Iss.date of ex.cert. | `MARC-PREND` | DATS 8 | วันออกใบยกเว้น | กรอกคู่กับเลขที่ใบ |
| Military goods | `MARC-ITARK` | CHAR 1 | สินค้าทางทหาร | X = ใช่ เป็นข้อมูลอ้างอิง |

## Purchasing

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Order Unit | `MARA-BSTME` | UNIT 3 | หน่วยสั่งซื้อ | ว่างคือซื้อเป็นหน่วยฐาน ใช้ทุก plant |
| Var. OUn | `MARA-VABME` | CHAR 1 | ให้แต่ละผู้ขายใช้หน่วยต่างกันได้ | 1 เปิด, 2 เปิดและมีราคาแยก |
| Purchasing Group | `MARC-EKGRP` | CHAR 3 | ผู้จัดซื้อที่ดูแล | ไหลลง PR และ PO ตั้งที่ `OME4` |
| Plant-sp.matl status | `MARC-MMSTA` | CHAR 2 | สถานะวัสดุเฉพาะ plant | บล็อก PO, รับของ, MRP ตามที่ตั้งใน `OMS4` |
| Valid from | `MARC-MMSTD` | DATS 8 | วันที่สถานะ plant เริ่มมีผล | ว่างคือทันที |
| Tax ind. f. material | `MLAN-TAXIM` | CHAR 1 | รหัสภาษีซื้อของวัสดุ | ใช้หา tax code ใน PO |
| Qual.f.FreeGoodsDis. | `MARA-NRFHG` | CHAR 1 | ใช้ส่วนลดแบบของแถมได้ | 1 ทั้งซื้อและขาย, 2 เฉพาะซื้อ, 3 เฉพาะขาย |
| Material freight grp | `MARC-MFRGR` | CHAR 8 | กลุ่มค่าขนส่ง | ใช้คำนวณค่าขนส่ง |
| Autom. PO | `MARC-KAUTB` | CHAR 1 | ให้ `ME59N` แปลง PR เป็น PO ได้ | ต้องเปิดที่ผู้ขายด้วย |
| Batch management | `MARC-XCHPF` | CHAR 1 | คุม batch | ถ้าคุมระดับวัสดุทั้งบริษัท ค่าอยู่ที่ `MARA-XCHPF` |
| OB Management | `MARC-UCHKZ` | CHAR 1 | เปิด original batch ได้ไหม | 1 = ได้, ว่าง = ไม่ได้ |
| OB Ref. Material | `MARC-UCMAT` | CHAR 18 | เลขวัสดุที่ใช้เปิด original batch | ว่างคือเปิดใต้เลขเดิม ถ้าใส่ต้องเป็นวัสดุที่ไม่คุมมูลค่า |
| Purchasing value key | `MARA-EKWSL` | CHAR 4 | ชุดค่าทวงของและ tolerance | ช่อง `T405` ข้างล่างเป็นค่าที่รหัสนี้พามา แก้ใน MM01 ไม่ได้ [@ds-t405] |
| 1st Rem./Exped. | `T405-MAHN1` | DEC 3 | วันทวงครั้งที่ 1 | ติดลบคือทวงก่อนครบกำหนด |
| 2nd Reminder/Exped. | `T405-MAHN2` | DEC 3 | วันทวงครั้งที่ 2 | นับจากวันส่งของ |
| 3rd Reminder/Exped. | `T405-MAHN3` | DEC 3 | วันทวงครั้งที่ 3 | นับจากวันส่งของ |
| Underdel. Tolerance | `T405-UNTTO` | DEC 3,1 | รับขาดได้กี่เปอร์เซ็นต์ | ภายในนี้ถือว่ารับครบได้ |
| Overdeliv. Tolerance | `T405-UEBTO` | DEC 3,1 | รับเกินได้กี่เปอร์เซ็นต์ | เกินแล้ว `MIGO` ไม่ให้ลง |
| Unltd Overdelivery | `T405-UEBTK` | CHAR 1 | รับเกินได้ไม่จำกัด | X = ไม่ตรวจยอดเกิน |
| Min. Del. Qty in % | `T405-WEPRZ` | DEC 3,1 | ต้องส่งอย่างน้อยกี่เปอร์เซ็นต์จึงนับคะแนนผู้ขาย | ใช้ใน vendor evaluation |
| StdValueDelivDateVar | `T405-WELFZ` | NUMC 3 | ส่งช้ากี่วันนับเป็นคลาดเคลื่อน 100% | ใช้ใน vendor evaluation |
| Shipping Instr. | `T405-EVERS` | CHAR 2 | คำสั่งเรื่องบรรจุและขนส่ง | พิมพ์ใน PO |
| Acknowledgment Reqd | `T405-KZABS` | CHAR 1 | ผู้ขายต้องตอบรับ PO | X = ต้อง |
| Post to insp. stock | `MARC-INSMK` | CHAR 1 | รับเข้าเป็น quality inspection | เป็นค่าตั้งต้นใน PO |
| Critical Part | `MARC-KZKRI` | CHAR 1 | ชิ้นส่วนวิกฤต | นับเต็มจำนวนเสมอใน inventory sampling |
| Quota arr. usage | `MARC-USEQU` | CHAR 1 | เอกสารชนิดไหนนับเข้า quota | ต้องมีก่อนใช้ `MEQ1` |
| Source list | `MARC-KORDB` | CHAR 1 | ต้องมีผู้ขายใน source list ก่อนซื้อ | ติ๊กแล้ว PO จะซื้อนอกรายชื่อไม่ได้ |
| JIT Sched. Indicator | `MARC-FABKZ` | CHAR 1 | สร้าง JIT schedule ใน scheduling agreement | 1 = สร้างให้อัตโนมัติ |
| Mfr Part Profile | `MARA-MPROF` | CHAR 4 | โปรไฟล์ชิ้นส่วนผู้ผลิต | ใช้เมื่อเปิด MPN |
| Mfr Part Number | `MARA-MFRPN` | CHAR 40 | เลขชิ้นส่วนของผู้ผลิต | ใส่คู่กับผู้ผลิต |
| Manufact. | `MARA-MFRNR` | CHAR 10 | ผู้ผลิต | เป็นเลขผู้ขายที่เปิดบทบาทผู้ผลิต |

## MRP 1

MRP 1 ถึง MRP 4 เก็บใน MARC เกือบทั้งหมด จึงตั้งต่างกันได้ทุก plant

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| MRP profile | `MARC-DISPR` | CHAR 4 | แม่แบบค่า MRP | ดูแลที่ `MMD1` |
| MRP group | `MARC-DISGR` | CHAR 4 | กลุ่มวัสดุที่ใช้ค่าวางแผนชุดเดียวกัน | ตั้งที่ `OPPR` ว่างคือใช้ค่าของ plant |
| ABC Indicator | `MARC-MAABC` | CHAR 1 | ชั้นความสำคัญ A, B, C | ใช้กรองรายงาน ไม่เปลี่ยนผล MRP |
| MRP Type | `MARC-DISMM` | CHAR 2 | วิธีวางแผน | PD, VB, ND และอื่น ๆ ตั้งที่ `OMDQ` |
| Reorder Point | `MARC-MINBE` | QUAN 13,3 | จุดสั่งซื้อ | ใช้เมื่อ MRP Type เป็นกลุ่ม reorder point |
| Planning time fence | `MARC-FXHOR` | NUMC 3 | จำนวนวันทำการที่ MRP ไม่ขยับข้อเสนอ | มีผลกับ MRP Type ที่เปิด firming เช่น P1 |
| Planning cycle | `MARC-LFRHY` | CHAR 3 | วางแผนตามรอบ | ใช้กับ time-phased planning |
| MRP Controller | `MARC-DISPO` | CHAR 3 | ผู้วางแผน | ตั้งที่ `OMD0` |
| Lot size | `MARC-DISLS` | CHAR 2 | วิธีคิดจำนวนต่อครั้ง | EX, FX, HB, WB และอื่น ๆ ตั้งที่ `OMI4` |
| Minimum Lot Size | `MARC-BSTMI` | QUAN 13,3 | จำนวนน้อยสุดต่อข้อเสนอ | ต่ำกว่านี้ถูกปัดขึ้น |
| Maximum Lot Size | `MARC-BSTMA` | QUAN 13,3 | จำนวนมากสุดต่อข้อเสนอ | เกินแล้วแตกเป็นหลายใบ |
| Fixed lot size | `MARC-BSTFE` | QUAN 13,3 | จำนวนคงที่ต่อใบ | ใช้คู่ lot size FX |
| Maximum stock level | `MARC-MABST` | QUAN 13,3 | เติมถึงระดับนี้ | ใช้คู่ lot size HB |
| Ordering costs | `MARC-LOSFX` | CURR 11,2 | ค่าสั่งต่อครั้ง | ใช้ใน lot size แบบหาจุดคุ้ม |
| Storage costs ind. | `MARC-LAGPR` | CHAR 1 | รหัสต้นทุนเก็บรักษา | ใช้คู่กับช่องบน |
| Assembly scrap (%) | `MARC-AUSSS` | DEC 5,2 | ของเสียของตัวที่ผลิต | MRP เพิ่มจำนวนผลิตให้ |
| Takt time | `MARC-TAKZT` | DEC 3 | จังหวะการส่งแต่ละใบ เป็นวันทำการ | ใช้เมื่อแตกหลายใบใน lot เดียว |
| Rounding Profile | `MARC-RDPRF` | CHAR 4 | โปรไฟล์ปัดเศษ | ใช้แทน Rounding value ได้ |
| Rounding value | `MARC-BSTRF` | QUAN 13,3 | ปัดเป็นทวีคูณ | 500 KG คือสั่งทีละ 500 |
| Unit of Measure Grp | `MARC-MEGRU` | CHAR 4 | กลุ่มหน่วยสำหรับปัดเศษ | ใช้คู่ Rounding profile |

## MRP 2

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Procurement type | `MARC-BESKZ` | CHAR 1 | ผลิตเองหรือซื้อ | E ผลิต, F ซื้อ, X ได้ทั้งคู่ |
| Special procurement | `MARC-SOBSL` | CHAR 2 | วิธีจัดหาแบบพิเศษ | เช่นจ้างผลิต โอนจาก plant อื่น phantom |
| Batch entry | `MARC-KZECH` | CHAR 1 | ระบุ batch ของชิ้นส่วนตอนไหน | 1 ก่อนปล่อย order, 3 หาอัตโนมัติ, ว่าง ตอนเบิก |
| Quota arr. usage | `MARC-USEQU` | CHAR 1 | เหมือนในแท็บ Purchasing | แก้ที่ไหนก็ได้ ช่องเดียวกัน |
| Prod. stor. location | `MARC-LGPRO` | CHAR 4 | ที่เก็บที่เบิกไปผลิต | ใช้เป็นค่าตั้งต้นของ component และ backflush |
| Default supply area | `MARC-VSPVB` | CHAR 10 | จุดส่งของหน้างาน | ใช้กับ Kanban และ WM |
| Storage loc. for EP | `MARC-LGFSB` | CHAR 4 | ที่เก็บสำหรับของที่ซื้อ | ค่าตั้งต้นใน planned order และ PR |
| Backflush | `MARC-RGEKZ` | CHAR 1 | ตัดสต็อกตอนยืนยันการผลิต | 1 เสมอ, 2 ให้ work center ตัดสิน |
| Bulk Material | `MARC-SCHGT` | CHAR 1 | ของสิ้นเปลืองข้างไลน์ | ไม่เบิกตาม order ไม่คิดใน MRP |
| Co-product | `MARC-KZKUP` | CHAR 1 | เป็นผลิตภัณฑ์ร่วมได้ | ต้องติ๊กก่อนใส่ใน BOM แบบ co-product |
| Stock determ. group | `MARC-EPRIO` | CHAR 4 | กลุ่มกติกาเลือกสต็อก | ใช้คู่กับ rule ใน customizing |
| In-house production | `MARC-DZEIT` | DEC 3 | เวลาผลิตเอง เป็นวันทำการ | ไม่ขึ้นกับจำนวน |
| Plnd Deliv. Time | `MARC-PLIFZ` | DEC 3 | เวลาส่งของจากผู้ขาย เป็นวันปฏิทิน | MRP ใช้นับถอยหลังหาวันสั่ง |
| GR Processing Time | `MARC-WEBAZ` | DEC 3 | เวลาตรวจรับ เป็นวันทำการ | บวกหลังวันส่งของ |
| Planning calendar | `MARC-MRPPP` | CHAR 3 | ปฏิทินวันสั่งหรือรับ | ใช้กับ lot size แบบงวด ตั้งที่ `MD25` |
| SchedMargin key | `MARC-FHORI` | CHAR 3 | ชุดเวลาเผื่อก่อนเปิดใบและก่อนหลังผลิต | มีผลตอน scheduling |
| Safety Stock | `MARC-EISBE` | QUAN 13,3 | สต็อกกันชน | MRP เติมให้ไม่ต่ำกว่านี้ |
| Service level (%) | `MARC-LGRAD` | DEC 3,1 | ระดับบริการเป้าหมาย | ใช้คำนวณ safety stock อัตโนมัติ |
| Min safety stock | `MARC-EISLO` | QUAN 13,3 | พื้นของ safety stock | ระบบคำนวณแล้วไม่ต่ำกว่านี้ |
| Coverage profile | `MARC-RWPRO` | CHAR 3 | เผื่อสต็อกเป็นจำนวนวัน | ตั้งที่ `OMIA` |
| Safety time ind. | `MARC-SHFLG` | CHAR 1 | ใช้เวลาเผื่อกับความต้องการแบบไหน | 1 เฉพาะความต้องการอิสระ, 2 ทั้งหมด |
| Safety time/act.cov. | `MARC-SHZET` | NUMC 2 | เผื่อกี่วันทำการ | ดึงความต้องการให้เร็วขึ้น |
| STime period profile | `MARC-SHPRO` | CHAR 3 | เวลาเผื่อที่ต่างกันตามฤดู | ตั้งใน customizing |

## MRP 3

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Period Indicator | `MARC-PERKZ` | CHAR 1 | ช่วงของยอดใช้และ forecast | M เดือน, W สัปดาห์, T วัน, P ตามปฏิทินบัญชี |
| Fiscal Year Variant | `MARC-PERIV` | CHAR 2 | รูปแบบงวดบัญชี | ใส่เมื่อ Period Indicator เป็น P |
| Splitting indicator | `MARC-AUFTL` | CHAR 1 | แตก forecast รายเดือนเป็นสัปดาห์หรือวัน | ตั้งใน customizing ต่อ plant |
| Strategy group | `MARC-STRGR` | CHAR 2 | กลุ่มกลยุทธ์วางแผน | 40 ผลิตตามแผนแล้วให้ sales order หักแผน ตั้งที่ `OPPT` |
| Consumption mode | `MARC-VRMOD` | CHAR 1 | หักแผนย้อนหลังหรือไปข้างหน้า | 1 หลัง, 2 หลังแล้วหน้า, 3 หน้า, 4 หน้าแล้วหลัง |
| Bwd consumption per. | `MARC-VINT1` | NUMC 3 | หักย้อนได้กี่วันทำการ | ใช้คู่ mode 1, 2, 4 |
| Fwd consumption per. | `MARC-VINT2` | NUMC 3 | หักไปข้างหน้าได้กี่วันทำการ | ใช้คู่ mode 2, 3, 4 |
| Mixed MRP | `MARC-MISKZ` | CHAR 1 | วางแผนที่ชิ้นประกอบย่อย | 1 มี final assembly, 2 gross, 3 ไม่มี final assembly |
| Planning material | `MPGD-PRGRP` | CHAR 18 | วัสดุตัวแทนที่ใช้วางแผน | ใช้กับกลยุทธ์แบบ planning material ในตารางจริงดูที่ `PGMI` |
| Planning plant | `MPGD-PRWRK` | CHAR 4 | plant ของวัสดุตัวแทน | กรอกคู่กับช่องบน |
| Conv. factor | `MPGD-UMREF` | CHAR 10 | แปลงหน่วยไปหาวัสดุตัวแทน | ใช้เมื่อหน่วยฐานต่างกัน |
| Availability check | `MARC-MTVFP` | CHAR 2 | วิธีตรวจของว่าง | 02 รายตัว, KP ไม่ตรวจ ตั้งที่ `OVZ2` กับ `OVZ9` |
| Tot. repl. lead time | `MARC-WZEIT` | DEC 3 | เวลารวมทั้งโครงสร้าง เป็นวันทำการ | ATP ใช้ตอบวันส่ง ถ้าว่างใช้เวลาของตัวมันเอง |
| Cross-project | `MARC-KZPSP` | CHAR 1 | ดูของข้ามโครงการ | 1 = รวมสต็อก plant กับทุกโครงการ |
| Configurable material | `MARC-STDPD` | CHAR 18 | วัสดุ KMAT ที่ตัวนี้เป็น variant | ใส่ค่า option ผ่านปุ่มข้าง ๆ |

## MRP 4

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Selection method | `MARC-ALTSL` | CHAR 1 | เลือก BOM อย่างไร | ว่าง ตามจำนวน, 1 วันที่, 2 และ 3 ตาม production version |
| Component scrap (%) | `MARC-KAUSF` | DEC 5,2 | ของเสียเมื่อเป็นชิ้นส่วน | MRP เพิ่มความต้องการของตัวนี้ |
| Requirements group | `MARC-KZBED` | CHAR 1 | รวมความต้องการจาก BOM เป็นยอดรายวันบนจอ MRP | T = รวมวันละบรรทัด, ว่าง = แยกทุกรายการ, 0 ใช้กับ repetitive manufacturing |
| Individual/coll. | `MARC-SBDKZ` | CHAR 1 | วางแผนแยกตามงานหรือรวม | 1 แยก, 2 รวม, ว่าง ได้ทั้งคู่ |
| MRP dep.requirements | `MARC-AHDIS` | CHAR 1 | ความต้องการจาก BOM มีผลไหม | 1 = ไม่เอามาวางแผน |
| Version indicator | `MARC-VERKZ` | CHAR 1 | มี production version แล้ว | ระบบติ๊กให้ตอนสร้าง version |
| Discontin. ind. | `MARC-KZAUS` | CHAR 1 | กำลังเลิกใช้ | 1 ตัวเดี่ยวหรือขนาน, 3 เลิกตามตัวอื่น |
| Eff.-out date | `MARC-AUSDT` | DATS 8 | วันที่เริ่มใช้สต็อกเก่าให้หมด | พอสต็อกหมด ความต้องการจาก BOM ที่เหลือย้ายไปวัสดุที่มาแทน |
| Follow-up matl. | `MARC-NFMAT` | CHAR 18 | วัสดุที่มาแทน | หน่วยฐานต้องตรงกัน และทั้งสองตัวต้องวางแผนด้วย MRP |
| Repetitive Mfg | `MARC-SAUFT` | CHAR 1 | ผลิตแบบต่อเนื่อง | ใช้คู่ REM Profile |
| REM Profile | `MARC-SFEPR` | CHAR 4 | โปรไฟล์ repetitive manufacturing | คุมการยืนยันและ backflush |
| Action control | `MARC-MDACH` | CHAR 2 | ลำดับงานที่ทำกับ planned order | ตั้งใน customizing |
| SLoc MRP indicator | `MARD-DISKZ` | CHAR 1 | ที่เก็บนี้อยู่ในแผนไหม | 1 ไม่นับ, 2 วางแผนแยก, ว่าง รวมกับ plant |
| Spec.proc.type SLoc | `MARD-LSOBS` | CHAR 2 | วิธีเติมของที่เก็บนี้ | ใช้คู่ค่า 2 ของช่องบน |
| Reorder Point ของ SLoc | `MARD-LMINB` | QUAN 13,3 | จุดเติมของที่เก็บนี้ | ใช้คู่ค่า 2 |
| Replenishment qty | `MARD-LBSTF` | QUAN 13,3 | จำนวนเติมต่อครั้งของที่เก็บนี้ | ใช้คู่ค่า 2 |
| Fair share rule | `MARC-DPLFS` | CHAR 2 | ของไม่พอแล้วแบ่งให้คลังปลายทางอย่างไร | A ตามสัดส่วนที่ขอ, B ให้ถึงเป้าเป็นเปอร์เซ็นต์เท่ากัน ใช้กับ DRP |
| Push distribution | `MARC-DPLPU` | CHAR 1 | ของเหลือแล้วดันออกไปปลายทางไหม | ว่าง pull, P pull/push, X push ใช้กับ DRP |
| Deployment horizon | `MARC-DPLHO` | DEC 3 | แบ่งของที่จะมีภายในกี่วัน | ของที่ผลิตหลังช่วงนี้ไม่เอามาแบ่ง |

::: s4 สองเรื่องที่ต่างใน S/4HANA
MRP ต้องมี production version ที่ใช้ได้จึงจะเลือก BOM ได้ [@help-3138697806] จึงไม่ดูค่าในช่อง Selection method แล้ว และวางแผนแค่ระดับ plant กับ MRP area [@help-3138698309] ช่องที่ขึ้นต้น `MARD` ในตารางข้างบนจึงใช้กับ ECC เท่านั้น (บทที่ 8)
:::

## Forecasting

ชื่อ MPOP คือโครงสร้างของหน้าจอ [@ds-mpop] เปิดใน SE16N ไม่ได้ ค่าจริงอยู่ใน `PROP` หาเลขชี้จาก `MAPR-PNUM1` ก่อน (บทที่ 22) ใส่ Period Indicator ใน MRP 3 ก่อน แล้ว MRP Type เป็นตัวบอกว่าผล forecast เข้า MRP หรือไม่

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Forecast model | `MPOP-PRMOD` | CHAR 1 | แบบจำลอง | D คงที่, T แนวโน้ม, S ฤดูกาล, X แนวโน้มกับฤดูกาล, G ค่าเฉลี่ยเคลื่อนที่, J ให้ระบบเลือก |
| Last forecast | `MPOP-PRDAT` | DATS 8 | วันที่พยากรณ์ล่าสุด | ระบบเขียน |
| RefMatl. consumption | `MARC-VRBMT` | CHAR 18 | ยืมประวัติการใช้ของวัสดุอื่น | ใช้กับวัสดุใหม่ |
| RefPlant consumption | `MARC-VRBWK` | CHAR 4 | plant ของวัสดุอ้างอิง | ว่างคือ plant เดียวกัน |
| Date to | `MARC-VRBDT` | DATS 8 | ยืมประวัติถึงวันไหน | หลังวันนี้ใช้ของตัวเอง |
| Multiplier | `MARC-VRBFK` | DEC 4,2 | คูณประวัติที่ยืมมา | 0.50 คือเอาครึ่งเดียว |
| Hist. periods | `MPOP-PERAN` | DEC 3 | ใช้ประวัติกี่งวด | มากไปแล้วตามของจริงไม่ทัน |
| Forecast periods | `MPOP-ANZPR` | DEC 3 | พยากรณ์ล่วงหน้ากี่งวด | ความต้องการเข้า MRP ตามนี้ |
| Initialization pds | `MPOP-PERIN` | DEC 3 | ใช้กี่งวดตั้งค่าเริ่มต้น | ใช้เมื่อให้ระบบ initialize |
| Periods per season | `MPOP-PERIO` | DEC 3 | หนึ่งฤดูมีกี่งวด | รายเดือนใส่ 12 |
| Fixed periods | `MPOP-FIMON` | DEC 3 | ล็อกผลกี่งวดแรก | รันใหม่ตัวเลขช่วงนี้ไม่เปลี่ยน |
| Initialization | `MPOP-KZINI` | CHAR 1 | ตั้งค่าเริ่มต้นโดยใคร | X ระบบ, M เอง |
| Tracking limit | `MPOP-SIGGR` | DEC 5,3 | เกินเท่าไรให้เตือน | เตือนว่าแบบจำลองไม่เข้ากับของจริงแล้ว |
| Reset automatically | `MARC-AUTRU` | CHAR 1 | ให้ปรับแบบจำลองใหม่เมื่อเกิน limit | X = ปรับเอง |
| Correction factors | `MARC-KZKFK` | CHAR 1 | คูณตัวปรับรายงวดเข้าไปในผล forecast | X = ใช้ตัวปรับที่ตั้งใน customizing |
| Model selection | `MPOP-MODAW` | CHAR 1 | ให้ระบบหาอะไร | T แนวโน้ม, S ฤดูกาล, A ทั้งคู่ |
| Selection procedure | `MPOP-MODAV` | CHAR 1 | วิธีเลือกแบบจำลอง | 1 significance test, 2 ลองทุกแบบแล้วเทียบ |
| Param. optimization | `MPOP-KZPAR` | CHAR 1 | ให้ระบบหาค่า alpha, beta | X = หา ใช้เวลารันนานขึ้น |
| Optimization level | `MPOP-OPGRA` | CHAR 1 | ละเอียดแค่ไหน | F ละเอียด, M กลาง, G หยาบ |
| Weighting group | `MPOP-GEWGR` | CHAR 2 | ชุดน้ำหนักของแต่ละงวด | ใช้กับแบบ W |
| Alpha factor | `MPOP-ALPHA` | DEC 3,2 | ปรับค่าพื้นไวแค่ไหน | สูงคือไวต่อเดือนล่าสุด ว่างใช้ 0.20 |
| Beta factor | `MPOP-BETA1` | DEC 3,2 | ปรับแนวโน้ม | ใช้กับ T และ X ว่างใช้ 0.10 |
| Gamma factor | `MPOP-GAMMA` | DEC 3,2 | ปรับดัชนีฤดูกาล | ใช้กับ S และ X ว่างใช้ 0.30 |
| Delta factor | `MPOP-DELTA` | DEC 3,2 | ปรับค่า MAD | มีผลกับ tracking limit ว่างใช้ 0.30 |

## Work Scheduling และ PRT

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Production unit | `MARC-FRTME` | UNIT 3 | หน่วยที่ใช้ในใบสั่งผลิต | ว่างคือหน่วยฐาน |
| Prodn Supervisor | `MARC-FEVOR` | CHAR 3 | ผู้ควบคุมการผลิต | ใช้กรองงานและหา profile |
| Prod.Sched.Profile | `MARC-SFCPF` | CHAR 6 | โปรไฟล์การเปิดใบผลิต | release, พิมพ์, รับเข้าอัตโนมัติได้ ตั้งที่ `OPKP` |
| Unltd overdelivery | `MARC-UEETK` | CHAR 1 | รับผลิตเกินไม่จำกัด | X = ไม่ตรวจ |
| Overdely tolerance | `MARC-UEETO` | DEC 3,1 | รับผลิตเกินได้กี่เปอร์เซ็นต์ | ค่าตั้งต้นในใบสั่งผลิต |
| Underdely tolerance | `MARC-UNETO` | DEC 3,1 | รับผลิตขาดได้กี่เปอร์เซ็นต์ | ค่าตั้งต้นในใบสั่งผลิต |
| Setup time | `MARC-RUEZT` | DEC 5,2 | เวลาตั้งเครื่อง เป็นวัน | ใช้คำนวณวันผลิตแบบขึ้นกับจำนวน |
| Interoperation | `MARC-TRANZ` | DEC 5,2 | เวลารอระหว่างขั้น เป็นวัน | ใช้คู่ช่องบน |
| Processing time | `MARC-BEARZ` | DEC 5,2 | เวลาทำต่อ base quantity เป็นวัน | ใช้คู่ Base quantity |
| Base quantity | `MARC-BASMG` | QUAN 13,3 | จำนวนฐานของเวลาข้างบน | กรอกคู่กับ processing time เสมอ |
| Matl Grouping | `MARC-MATGR` | CHAR 20 | กลุ่มวัสดุที่ตั้งเครื่องเหมือนกัน | ใช้ในตาราง transition matrix ที่บอกเวลาเปลี่ยนรุ่น |
| Overall profile | `MARC-OCMPF` | CHAR 6 | โปรไฟล์จัดการการแก้ order | ใช้กับ order change management |
| Task list usage (PRT) | `MFHM-PLANV` | CHAR 3 | ใช้เครื่องมือนี้ใน task list แบบไหน | เฉพาะวัสดุ FHMI ในตารางจริงดูที่ `CRFH` |
| Control key (PRT) | `MFHM-STEUF` | CHAR 4 | คุมว่าเครื่องมือเข้าการคำนวณขั้นไหน | เฉพาะวัสดุ FHMI |
| Grouping key 1 (PRT) | `MFHM-FGRU1` | CHAR 4 | กลุ่มเครื่องมือ | ใช้ค้นหา |
| Load records (PRT) | `MFHM-KZKBL` | CHAR 1 | เขียนความต้องการเครื่องมือตอน scheduling | X = เขียน |
| Quantity formula (PRT) | `MFHM-MGFORM` | CHAR 6 | สูตรหาจำนวนเครื่องมือ | ไหลไปที่ routing และใบสั่งผลิต |
| Usage value formula (PRT) | `MFHM-EWFORM` | CHAR 6 | สูตรหาปริมาณการใช้เครื่องมือ | ไหลไปที่ routing และใบสั่งผลิต |
| Standard text key (PRT) | `MFHM-KTSCH` | CHAR 7 | ข้อความมาตรฐานของเครื่องมือ | เช่นวิธีใช้หรือข้อควรระวัง |

## Plant data / Storage 1

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Unit of issue | `MARC-AUSME` | UNIT 3 | หน่วยเบิก | ว่างคือหน่วยฐาน |
| Storage Bin | `MARD-LGPBE` | CHAR 10 | ช่องเก็บ เป็นข้อความ | พิมพ์ในใบนับและใบเบิก ไม่ใช่ bin ของ WM |
| Picking Area | `MARD-LWMKB` | CHAR 3 | พื้นที่หยิบของ lean WM | ใช้จัดกลุ่มงานหยิบ |
| Temp. conditions | `MARA-TEMPB` | CHAR 2 | เงื่อนไขอุณหภูมิ | ตั้งที่ `OMS7` |
| Storage conditions | `MARA-RAUBE` | CHAR 2 | เงื่อนไขการเก็บ | ใช้หาที่หยิบของใน delivery ได้ ตั้งที่ `OMS6` |
| Container reqmts | `MARA-BEHVO` | CHAR 2 | ภาชนะที่ต้องใช้ | ตั้งที่ `OMS8` |
| Haz. material number | `MARA-STOFF` | CHAR 18 | เลขวัตถุอันตราย | ต้องมีข้อมูลวัตถุอันตรายก่อน |
| CC phys. inv. ind. | `MARC-ABCIN` | CHAR 1 | กลุ่มนับแบบ cycle counting | A, B, C กำหนดว่านับปีละกี่ครั้ง |
| CC fixed | `MARC-CCFIX` | CHAR 1 | ห้าม `MIBC` เปลี่ยนกลุ่มนับ | X = ล็อก |
| Number of GR slips | `MARA-WESCH` | QUAN 13,3 | จำนวนต่อพาเลต ใช้หารหาจำนวนใบ GR | รับ 100 ใส่ 25 พิมพ์ 4 ใบ ว่างคือใบเดียว [@help-1861bd53] |
| Label type | `MARA-ETIAR` | CHAR 2 | ชนิดฉลาก | ใช้คู่ Label form |
| Label form | `MARA-ETIFO` | CHAR 2 | แบบฟอร์มฉลาก | พิมพ์ตอนรับของ |
| Appr.batch rec. req. | `MARA-XGCHP` | CHAR 1 | ต้องมี batch record อนุมัติก่อน | ใช้กับ PP-PI |
| Max. storage period | `MARC-MAXLZ` | DEC 5 | เก็บได้นานสุด | ใช้ในรายงาน ไม่บล็อกการเบิก |
| Time unit | `MARC-LZEIH` | UNIT 3 | หน่วยของช่องบน | เช่นวันหรือเดือน |
| Min. Rem. Shelf Life | `MARA-MHDRZ` | DEC 4 | อายุที่ต้องเหลือตอนรับ | น้อยกว่านี้ `MIGO` ทักหรือบล็อก |
| Total shelf life | `MARA-MHDHB` | DEC 4 | อายุทั้งหมดนับจากวันผลิต | ใช้คำนวณวันหมดอายุ |
| Period Ind. for SLED | `MARA-IPRKZ` | CHAR 1 | หน่วยของอายุ | ว่าง วัน, 1 สัปดาห์, 2 เดือน, 3 ปี |
| Rounding rule SLED | `MARA-RDMHD` | CHAR 1 | ปัดวันหมดอายุ | - ต้นงวด, + ปลายงวด, ว่าง ไม่ปัด |
| Storage percentage | `MARA-MHDLP` | DEC 3 | ร้อยละของอายุขั้นต่ำที่ต้องเหลือก่อนส่งไป plant อื่น | คิดจากช่อง Min. Rem. Shelf Life ใช้ตอนคลังกลางส่งสาขา |
| Expiration Date (ชนิด) | `MARA-SLED_BBD` | CHAR 1 | วันที่ที่ป้อนเป็นแบบไหน | B วันสิ้นอายุ, E shelf life expiration date |

## Plant data / Storage 2

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Neg. stocks in plant | `MARC-XMCNG` | CHAR 1 | ยอมให้สต็อกติดลบ | ต้องเปิดที่ `OMJ1` ระดับ valuation area และ storage location ด้วย |
| Log. handling group | `MARC-LOGGR` | CHAR 4 | กลุ่มภาระงานคลัง | ใช้ประมาณแรงงาน |
| Distr. profile | `MARC-FPRFM` | CHAR 3 | วิธีกระจายของใน plant | ใช้กับธุรกิจกระจายสินค้า |
| Serial no. profile | `MARC-SERNP` | CHAR 4 | วิธีคุม serial number | ตั้งที่ `OIS2` |
| SerializLevel | `MARA-SERLV` | CHAR 1 | ระดับความเฉพาะของ serial | ว่าง คู่กับเลขวัสดุ, 1 ไม่ซ้ำทั้ง client |
| Profit Center | `MARC-PRCTR` | CHAR 10 | หน่วยกำไร | ไหลลงเอกสารบัญชีของสต็อก |

## Warehouse Management 1 และ 2

เห็นเมื่อ plant ผูกกับ warehouse number ใน WM [@ds-mlgn] ส่วน EWM เก็บข้อมูลเพิ่มที่อื่น (บทที่ 21)

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| WM unit | `MLGN-LVSME` | UNIT 3 | หน่วยที่ WM ใช้ | ว่างคือหน่วยฐาน |
| Capacity usage | `MLGN-MKAPV` | DEC 11,3 | ใช้ความจุของ bin เท่าไร | ใช้เมื่อเปิดตรวจความจุ |
| Unit of cap. usage | `MLGN-BEZME` | UNIT 3 | หน่วยของช่องบน | กรอกคู่กัน |
| Proposed UoM | `MLGN-VOMEM` | CHAR 1 | หน่วยที่เสนอในคลัง | เช่นหน่วยเบิกหรือหน่วยสั่ง |
| Picking storage type | `MLGN-PLKPT` | CHAR 3 | storage type ที่หยิบ | ใช้วางแผนกำลังงานคลัง ไม่มีผลกับ transfer order |
| Stock removal | `MLGN-LTKZA` | CHAR 3 | ตัวชี้การหยิบออก | กำหนดว่าไปหยิบที่ storage type ไหนก่อนหลัง |
| Stock placement | `MLGN-LTKZE` | CHAR 3 | ตัวชี้การเก็บเข้า | กำหนดว่าเอาไปวางที่ storage type ไหนก่อนหลัง |
| Storage Section Ind. | `MLGN-LGBKZ` | CHAR 3 | โซนใน storage type | เช่นของเร็ว ของช้า |
| Bulk storage | `MLGN-BLOCK` | CHAR 2 | วิธีกองพื้น | ใช้กับ bulk storage |
| Special movement | `MLGN-BSSKZ` | CHAR 1 | แยกเส้นทางพิเศษใน WM | WM เลือก movement type และ interim storage type อีกชุดให้ |
| Message to IM | `MLGN-KZMBF` | CHAR 1 | ส่งข้อมูล WM กลับให้ IM ทันที | ใช้เมื่อ WM แยกอยู่อีกระบบ (decentralized) |
| 2-step picking | `MLGN-L2SKR` | CHAR 1 | หยิบสองขั้น | 2 = ใช้, ว่าง = ไม่ใช้ |
| Allow addn to stock | `MLGN-KZZUL` | CHAR 1 | เติมใน bin ที่มีของแล้วได้ | X = ได้ |
| LE quantity 1 | `MLGN-LHMG1` | QUAN 13,3 | จำนวนต่อพาเลต ชุดที่ 1 | มีสามชุดถึง `MLGN-LHMG3` หน่วยอยู่ที่ `MLGN-LHME1` |
| SUT 1 | `MLGN-LETY1` | CHAR 3 | ชนิดพาเลตของชุดที่ 1 | คู่กับช่องบน |
| Storage Bin (WM) | `MLGT-LGPLA` | CHAR 10 | bin ประจำ | ใช้กับ fixed bin |
| Picking Area (WM) | `MLGT-KOBER` | CHAR 3 | พื้นที่หยิบ | แบ่งงานในรอบหยิบ |
| Maximum bin quantity | `MLGT-LPMAX` | QUAN 13,3 | เต็ม bin เท่านี้ | ใช้ตรวจความจุ bin และคำนวณเติม |
| Minimum bin quantity | `MLGT-LPMIN` | QUAN 13,3 | ต่ำกว่านี้ให้เติม | ใช้กับ replenishment |
| Control quantity | `MLGT-MAMNG` | QUAN 13,3 | เกินเท่านี้ไปหยิบอีก storage type | ใช้กับกลยุทธ์ large/small |
| Replenishment qty (WM) | `MLGT-NSMNG` | QUAN 13,3 | เติมครั้งละเท่าไร | เท่ากับหนึ่งพาเลตโดยทั่วไป |
| Rounding qty | `MLGT-RDMNG` | QUAN 13,3 | ปัดจำนวนหยิบลง | ใช้กับกลยุทธ์ large/small |

## WM Execution และ WM Packaging

สองแท็บนี้เห็นใน S/4HANA ใช้กับ EWM เก็บใน MARA ทั้งหมด ค่าเดียวจึงใช้ทุก warehouse [@help-6d2e8142; @help-4fc74416] ค่าที่ต่างกันราย warehouse อยู่ใน `/SCWM/MAT1` (บทที่ 21)

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| WH Material Group | `MARA-WHMATGR` | CHAR 4 | กลุ่มวัสดุในมุมของคลัง | ใช้ตั้งกติกาวางและหยิบ คนละช่องกับ Material Group |
| WH Storage Condition | `MARA-WHSTC` | CHAR 2 | เงื่อนไขการเก็บของ EWM | คนละช่องกับ `MARA-RAUBE` |
| Handling Indicator | `MARA-HNDLCODE` | CHAR 4 | วิธีจับของในคลัง | เช่นของแตกง่ายที่ต้องเก็บโซนเฉพาะ |
| Serial No. Profile | `MARA-SERIAL` | CHAR 4 | โปรไฟล์ serial ของ EWM | ฝั่ง IM ใช้ `MARC-SERNP` |
| Quality Inspec. Grp | `MARA-QGRP` | CHAR 4 | กลุ่มการตรวจของ EWM | ใช้หากติกาการตรวจในคลัง |
| Quarant. Per. | `MARA-QQTIME` | QUAN 3 | ต้องกักของไว้นานเท่าไร | หน่วยเวลาอยู่ที่ `MARA-QQTIMEUOM` |
| Rel. for HS | `MARA-HAZMAT` | CHAR 1 | มีข้อมูลสารอันตราย | X = ระบบไปอ่านข้อมูลสารอันตรายก่อนเลือกที่เก็บ |
| Pilferable | `MARA-PILFERABLE` | CHAR 1 | ของที่ถูกหยิบฉวยง่าย | X = ควรเก็บในโซนที่ล็อกได้ |
| Standard HU Type | `MARA-HUTYP_DFLT` | CHAR 4 | ชนิด handling unit ตั้งต้น | ใช้กับ HU ที่ใส่ของคละกันและไม่มี packing instruction |
| Handling Unit Type | `MARA-HUTYP` | CHAR 4 | ชนิด handling unit ของวัสดุบรรจุภัณฑ์ | EWM ใช้แทน storage unit type ของ WM |
| Varb. Tare Weight | `MARA-TARE_VAR` | CHAR 1 | น้ำหนักภาชนะไม่คงที่ | X = น้ำหนักรวมเปลี่ยน ระบบปรับที่น้ำหนักภาชนะ |
| Maximum Capacity | `MARA-MAXC` | DEC 15,3 | ความจุสูงสุดของบรรจุภัณฑ์ | ใช้ตรวจตอนแพ็ก |
| Overcapacity Toler. | `MARA-MAXC_TOL` | DEC 3,1 | ยอมให้เกินความจุกี่เปอร์เซ็นต์ | บวกเพิ่มจากช่องบน |
| Max. Pack. Length | `MARA-MAXL` | QUAN 15,3 | แพ็กได้ยาวสุดเท่าไร | กว้าง `MARA-MAXB` สูง `MARA-MAXH` หน่วย `MARA-MAXDIM_UOM` |

## Quality Management

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Insp. setup | `MARC-QMATV` | CHAR 1 | มีการตั้งวิธีตรวจแล้ว | ระบบติ๊กให้ รายละเอียดอยู่ใน `QMAT` |
| Inspection type | `QMAT-ART` | CHAR 8 | ชนิดการตรวจ | 01 ตรวจรับจากการซื้อ, 04 ตรวจรับจากผลิต |
| Active (insp. type) | `QMAT-AKTIV` | CHAR 1 | ชนิดการตรวจนี้ใช้งาน | ไม่ติ๊กคือไม่เกิด inspection lot |
| Post to insp. stock (QM) | `QMAT-INSMK` | CHAR 1 | รับเข้าเป็น quality inspection | ถ้าใช้ QM ให้ตั้งที่นี่ ไม่ใช่ที่แท็บ Purchasing |
| QM material auth. | `MARC-QMATA` | CHAR 6 | กลุ่มสิทธิ์งาน QM | ตรวจสิทธิ์รายวัสดุ |
| Documentation reqd | `MARC-KZDKZ` | CHAR 1 | เก็บประวัติการแก้ผลตรวจ | X = แก้ inspection lot หรือ usage decision แล้วมี change document |
| Inspection interval | `MARC-PRFRQ` | DEC 5 | ตรวจซ้ำทุกกี่วัน | ระบบใส่วันตรวจครั้งถัดไปให้ตอนสร้าง batch |
| QM procurement active | `MARA-QMPUR` | CHAR 1 | คุมการซื้อด้วย QM ทุก plant | เปิดแล้วต้องกรอก QM Control Key |
| QM Control Key | `MARC-SSQSS` | CHAR 8 | เงื่อนไข QM ตอนซื้อ | เช่นต้องมี release หรือ certificate |
| Certificate type | `MARC-QZGTP` | CHAR 4 | ชนิดใบรับรองที่ต้องได้ | ถามตอนรับของ |
| Target QM system | `MARC-QSSYS` | CHAR 4 | ระบบคุณภาพที่ผู้ขายต้องมี | ผู้ขายไม่ถึงเกณฑ์ เปิด PO ไม่ได้ ส่วน RFQ แค่เตือน |
| Catalog Profile | `MARA-RBNRM` | CHAR 9 | ชุดรหัสของเสียที่ให้เลือก | ระบบเสนอชุดนี้ตอนเปิด quality notification ของวัสดุ [@help-256db653] |

## Accounting 1 และ 2

คีย์คือวัสดุ, valuation area และ valuation type ไม่มีฟิลด์ plant ในตาราง

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Valuation Category | `MBEW-BWTTY` | CHAR 1 | แบบของ split valuation | ว่างคือราคาเดียว |
| Valuation Class | `MBEW-BKLAS` | CHAR 4 | กลุ่มบัญชีสต็อก | ใช้หาบัญชีใน `OBYC` |
| VC: Sales order stk | `MBEW-EKLAS` | CHAR 4 | valuation class ของสต็อก sales order | ว่างคือใช้ค่าหลัก |
| Proj. stk val. class | `MBEW-QKLAS` | CHAR 4 | valuation class ของสต็อกโครงการ | ว่างคือใช้ค่าหลัก |
| Price control | `MBEW-VPRSV` | CHAR 1 | คุมราคาแบบไหน | S ราคามาตรฐาน, V ราคาเฉลี่ย |
| Price Unit | `MBEW-PEINH` | DEC 5 | ราคาต่อกี่หน่วย | ใส่ 1000 แทน 1 ราคาต่างพันเท่า |
| Moving price | `MBEW-VERPR` | CURR 11,2 | ราคาเฉลี่ย | V ใช้ตีมูลค่า, S ใช้เทียบเฉย ๆ |
| Standard price | `MBEW-STPRS` | CURR 11,2 | ราคามาตรฐาน | S ใช้ตีมูลค่า เปลี่ยนด้วย `MR21` หรือ `CK24` |
| Current period | `MBEW-LFMON` | NUMC 2 | งวดปัจจุบันของแถวมูลค่า | อ่านอย่างเดียว ปีอยู่ที่ `MBEW-LFGJA` |
| Total Stock | `MBEW-LBKUM` | QUAN 13,3 | จำนวนที่คุมมูลค่า | อ่านอย่างเดียว |
| Total Value | `MBEW-SALK3` | CURR 13,2 | มูลค่ารวม | อ่านอย่างเดียว |
| Price determ. | `MBEW-MLAST` | CHAR 1 | วิธีหาราคาใน material ledger | 2 ตามรายการ, 3 single/multilevel |
| ML act. | `MBEW-MLMAA` | CHAR 1 | เปิด material ledger | S/4HANA เปิดเสมอ |
| Future price | `MBEW-ZKPRS` | CURR 11,2 | ราคาที่จะใช้ต่อไป | ต้องสั่ง release ก่อนจึงมีผล |
| Valid from | `MBEW-ZKDAT` | DATS 8 | วันที่ราคาข้างบนใช้ได้ | คู่กับช่องบน |
| Previous price | `MBEW-STPRV` | CURR 11,2 | ราคาก่อนหน้า | ระบบเขียนตอนเปลี่ยนราคา |
| Last price change | `MBEW-LAEPR` | DATS 8 | วันที่เปลี่ยนราคาล่าสุด | ระบบเขียน |
| Tax price 1 | `MBEW-BWPRS` | CURR 11,2 | ราคาตามกฎหมายภาษี ระดับ 1 | ระดับ 2 `MBEW-BWPS1` ระดับ 3 `MBEW-VJBWS` |
| Commercial price 1 | `MBEW-BWPRH` | CURR 11,2 | ราคาตามหลักบัญชี ระดับ 1 | ระดับ 2 `MBEW-BWPH1` ระดับ 3 `MBEW-VJBWH` |
| Price unit (Accounting 2) | `MBEW-BWPEI` | DEC 5 | ราคาภาษีและราคาบัญชีต่อกี่หน่วย | แยกจาก `MBEW-PEINH` |
| Devaluation ind. | `MBEW-ABWKZ` | NUMC 2 | ตัวนับของเคลื่อนไหวช้า | `MRN2` บวก 1 ทุกครั้งที่ยังช้า ล้างเป็น 0 เมื่อกลับมาเร็ว |
| LIFO/FIFO-relevant | `MBEW-XLIFO` | CHAR 1 | เข้าการตีราคาแบบ LIFO/FIFO | X = เข้า |
| LIFO pool | `MBEW-MYPOL` | CHAR 4 | กลุ่มที่ตีราคาร่วมกัน | ใช้กับ LIFO |

## Costing 1 และ 2

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Do Not Cost | `MARC-NCOST` | CHAR 1 | ห้ามคิดต้นทุน | X = `CK11N` ข้ามตัวนี้ |
| With Qty Structure | `MBEW-EKALR` | CHAR 1 | คิดต้นทุนจาก BOM และ routing | ติ๊กถ้าปกติคิดด้วยวิธีนี้ รวมถึงวัตถุดิบ จะรันเร็วขึ้น |
| Material origin | `MBEW-HKMAT` | CHAR 1 | เก็บเลขวัสดุในรายการ CO | ติ๊กแล้วดูต้นทุนรายวัสดุใน order ได้ |
| Origin group | `MBEW-HRKFT` | CHAR 4 | แบ่ง cost element ย่อย | ใช้คิด overhead ต่างอัตรา |
| Overhead Group | `MBEW-KOSGR` | CHAR 10 | กลุ่ม overhead | ใช้กับ costing sheet |
| Variance Key | `MARC-AWSLS` | CHAR 6 | วิธีแยกผลต่างการผลิต | ว่างแล้วคิด variance ไม่ได้ |
| Costing Lot Size | `MARC-LOSGR` | QUAN 13,3 | จำนวนฐานที่ใช้คิดต้นทุน | น้อยไปค่าตั้งเครื่องต่อชิ้นจะสูงเกินจริง |
| SpecProcurem Costing | `MARC-SOBSK` | CHAR 2 | วิธีจัดหาเฉพาะตอนคิดต้นทุน | ว่างคือใช้ค่าใน MRP 2 |
| BOM Usage | `MARC-STLAN` | CHAR 1 | ใช้ BOM แบบไหน | 1 ผลิต |
| Alternative BOM | `MARC-STLAL` | CHAR 2 | ทางเลือกที่เท่าไร | 01 โดยทั่วไป |
| Group | `MARC-PLNNR` | CHAR 8 | กลุ่ม routing | คู่กับ Group Counter |
| Group Counter | `MARC-APLAL` | CHAR 2 | ลำดับใน routing group | 01 โดยทั่วไป |
| Task List Type | `MARC-PLNTY` | CHAR 1 | ชนิด task list | N คือ routing |
| Production Version | `MARC-FVIDK` | CHAR 4 | version ที่ใช้คิดต้นทุน | ใส่แล้วใช้ BOM กับ routing จาก version |
| Fixed price | `MARC-FXPRU` | CHAR 1 | co-product ตีราคาคงที่ | X = คงที่ |
| Planned price 1 | `MBEW-ZPLP1` | CURR 11,2 | ราคาแผนที่คนกรอก ช่อง 1 | ช่อง 2 และ 3 คือ `MBEW-ZPLP2`, `MBEW-ZPLP3` |
| Planned price date 1 | `MBEW-ZPLD1` | DATS 8 | วันที่ราคาแผน 1 เริ่มใช้ | ช่อง 2 และ 3 คือ `MBEW-ZPLD2`, `MBEW-ZPLD3` |
| Future planned price | `MBEW-ZPLPR` | CURR 11,2 | ผลจาก cost estimate ที่ mark แล้ว | พอ release จะย้ายไปช่องล่าง งวดอยู่ที่ `MBEW-PPRDZ` ปีที่ `MBEW-PDATZ` |
| Planned price (current) | `MBEW-LPLPR` | CURR 11,2 | ผลจาก cost estimate ที่ release แล้ว | `CK24` เขียนให้ |
| Planned price (previous) | `MBEW-VPLPR` | CURR 11,2 | ราคาแผนงวดก่อน | ระบบย้ายมาให้ |

## ช่องที่ระบบเขียนเอง

ไม่มีให้กรอกบนจอ แต่เจอบ่อยเวลาเปิดตารางหรือเขียนรายงาน

| ช่องบนจอ | ฟิลด์ | ชนิด ความยาว | ความหมาย | ผล หรือค่าที่ใช้ |
|---|---|---|---|---|
| Created on | `MARA-ERSDA` | DATS 8 | วันที่สร้าง | ใช้หาวัสดุใหม่ของเดือน |
| Created by | `MARA-ERNAM` | CHAR 12 | คนสร้าง | user ID |
| Last change | `MARA-LAEDA` | DATS 8 | วันที่แก้ล่าสุด | ไม่บอกว่าแก้ช่องไหน |
| Changed by | `MARA-AENAM` | CHAR 12 | คนแก้ล่าสุด | ประวัติรายช่องอยู่ใน `MM04` |
| Complete status | `MARA-VPSTA` | CHAR 15 | view ทั้งหมดที่มีในทุกระดับ | รวมทุก plant ไว้ช่องเดียว รหัสอยู่ในบทที่ 5 [@help-b414c453] |
| Maintenance status | `MARA-PSTAT` | CHAR 15 | view ระดับ client ที่มี | ระดับ plant อยู่ที่ `MARC-PSTAT` |
| DF at client level | `MARA-LVORM` | CHAR 1 | ธงรอลบทั้งบริษัท | ตั้งด้วย `MM06` ยังมีธงที่ `MARC`, `MARD`, `MVKE`, `MBEW` |
| Low-level code | `MARA-DISST` | CHAR 3 | ชั้นล่างสุดที่อยู่ใน BOM | MRP ใช้เรียงลำดับ |
| Unrestricted | `MARD-LABST` | QUAN 13,3 | สต็อกใช้ได้ | S/4HANA คำนวณให้ตอนอ่าน (บทที่ 22) |
| In quality insp. | `MARD-INSME` | QUAN 13,3 | สต็อกรอตรวจ | หน่วยฐานเสมอ |
| Blocked | `MARD-SPEME` | QUAN 13,3 | สต็อกกันไว้ | หน่วยฐานเสมอ |
| Restricted-Use Stock | `MARD-EINME` | QUAN 13,3 | สต็อกของ batch ที่ติดสถานะ restricted | ปกติ MRP นับเป็นของใช้ได้ |
| Returns | `MARD-RETME` | QUAN 13,3 | ของที่ลูกค้าคืน รอตรวจ | ยังไม่คุมมูลค่า |
| Stock in transfer (SLoc) | `MARD-UMLME` | QUAN 13,3 | ของระหว่างโอนข้ามที่เก็บใน plant เดียวกัน | นับไว้ที่ฝั่งรับ |
| Stock in transfer | `MARC-UMLMC` | QUAN 13,3 | ของระหว่างโอนข้าม plant | อยู่ระดับ plant ไม่มี storage location |
| Stock in transit | `MARC-TRAME` | QUAN 13,3 | ของระหว่างทางจาก STO | อยู่ระดับ plant |
| Current period (stock) | `MARD-LFMON` | NUMC 2 | งวดของแถวสต็อก | ปีอยู่ที่ `MARD-LFGJA` |
