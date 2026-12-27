# พจนานุกรมฟิลด์ตามแท็บ

ภาคผนวกนี้รวมช่องของ material master เรียงตามแท็บใน MM01 เปิดหาได้สองทาง

- เห็นช่องบนจอแล้วอยากรู้ว่าค่าเก็บที่ฟิลด์ไหน ให้ไปที่หัวข้อชื่อเดียวกับแท็บ แถวเรียงตามลำดับบนจอ
- เห็นชื่อฟิลด์ในรายงานแล้วอยากรู้ว่ามาจากช่องไหน ให้กดค้นชื่อฟิลด์ในไฟล์ (Ctrl+F) ถ้าอ่านจากกระดาษ ให้ดูชื่อตารางที่อยู่หน้าขีด แล้วเทียบกับตาราง "รู้ชื่อตารางแล้วไปดูหัวข้อไหน" ข้างล่าง

ชนิดและความยาวทุกแถวดึงจาก ABAP Dictionary ของ ECC [@ds-marc; @ds-mara; @ds-mbew; @ds-mvke; @ds-mard] ถ้าระบบของคุณเป็นรุ่นอื่นหรือลง add-on ให้เช็กซ้ำใน `SE11` ตามรูปข้างล่าง คำว่า S/4HANA ในภาคผนวกนี้ไม่รวม S/4HANA Finance 1605 ระบบนั้นให้อ่านตามฝั่ง ECC

ชื่อช่องบนจอของคุณอาจสั้นยาวต่างจากในตารางนี้เล็กน้อย เพราะแต่ละ release และแต่ละจอใช้คำย่อไม่เท่ากัน ส่วนคำในวงเล็บท้ายชื่อช่อง เช่น Volume (หน่วยทางเลือก) เล่มนี้เติมให้เอง เพื่อแยกช่องที่ชื่อซ้ำกัน

## รู้ชื่อตารางแล้วไปดูหัวข้อไหน

| ชื่อหน้าขีด | เก็บข้อมูลของอะไร | หัวข้อที่ต้องดู |
|---|---|---|
| `MARA` | วัสดุ ค่าเดียวใช้ทุก plant | Basic data 1, Basic data 2, Packaging data, WM Execution และ WM Packaging บางช่องอยู่ในแท็บ Sales, Purchasing, Storage, Quality |
| `MARC` | วัสดุในแต่ละ plant | MRP 1 ถึง 4, Work Scheduling, Purchasing, Sales: General/Plant, Storage, Quality, Costing |
| `MARD` | วัสดุในแต่ละ storage location | Storage 1, MRP 4 ส่วนยอดสต็อกอยู่หัวข้อสุดท้าย |
| `MVKE` | วัสดุในแต่ละช่องทางขาย | Sales Org. Data 1 และ 2 |
| `MBEW` | ราคาและมูลค่าสต็อก | Accounting, Costing |
| `MAKT`, `MARM`, `MEAN`, `MVER` | ชื่อวัสดุ หน่วยทางเลือก บาร์โค้ด ยอดใช้รายงวด | Additional data ส่วนชื่อวัสดุอยู่ใน Basic data 1 |
| `MLAN` | รหัสภาษีรายประเทศ | Sales Org. Data 1, Purchasing |
| `MLGN`, `MLGT` | วัสดุในแต่ละ warehouse และแต่ละ storage type | Warehouse Management |
| `T405` | ชุดค่าทวงของที่ใช้ร่วมกันหลายวัสดุ | Purchasing |
| `QMAT` | ชนิดการตรวจคุณภาพ | Quality Management |
| `MDMA` | ค่า MRP ของวัสดุในแต่ละ MRP area | ค่าราย MRP area |
| `MCH1`, `MCHA` | ข้อมูลหลักของแต่ละ batch | ข้อมูลหลักของ batch |
| MPOP, MPGD, MFHM | โครงสร้างของหน้าจอ เปิดใน SE16N ไม่ได้ (บทที่ 22) | Forecasting, MRP 3, Work Scheduling และ PRT |

## อ่านตารางอย่างไร

| ชนิด | หมายถึง | ข้อควรรู้ |
|---|---|---|
| CHAR | ตัวอักษร | ช่องติ๊กคือ CHAR 1 ค่า X คือติ๊ก ว่างคือไม่ติ๊ก |
| NUMC | ตัวเลขที่เก็บเป็นข้อความ | มีศูนย์นำหน้าเสมอ เช่น 5 เก็บเป็น 005 |
| DEC | ตัวเลข มีหรือไม่มีทศนิยมก็ได้ | DEC 3 ใส่ได้ไม่เกิน 999 ส่วน DEC 5,2 ใส่ได้ไม่เกิน 999.99 |
| QUAN 13,3 | จำนวน | รวม 13 หลัก ในนั้นเป็นทศนิยม 3 หลัก เศษที่เล็กกว่า 0.001 จึงเก็บไม่ได้ |
| CURR 11,2 | จำนวนเงิน | ทศนิยมจริงขึ้นกับสกุลเงิน เงินเยนที่อ่านตรงจากตารางจะดูน้อยไป 100 เท่า |
| UNIT | หน่วยนับ | ตารางเก็บรหัสภายใน เช่น จอแสดง PC แต่ในตารางเป็น ST |
| DATS | วันที่ | เก็บแบบ YYYYMMDD |
| LANG | รหัสภาษา | ตารางเก็บตัวเดียว เช่น จอแสดง EN แต่ในตารางเป็น E |
| INT2 | จำนวนเต็ม | ในภาคผนวกนี้มีช่องเดียว คือ Stackability factor |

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
  - "ใน S/4HANA บรรทัดนี้เป็น 40 โปรแกรมเก่าที่เผื่อเลขวัสดุไว้แค่ 18 ตัวจึงต้องตรวจทุกโปรแกรม"
  - "ดับเบิลคลิกเพื่อดูคำอธิบายฟิลด์ เหมือนที่เห็นตอนกด F1 บนจอ"
```

ถ้าเปิดจอ MM01 อยู่ ดูชื่อฟิลด์ได้เร็วกว่า ให้คลิกที่ช่องแล้วกด F1 ตามด้วยปุ่ม Technical Information (บทที่ 4) บางช่องจะแสดงชื่อโครงสร้างของหน้าจอแทนชื่อตารางจริง ถ้าเอาชื่อนั้นไปเปิดใน SE16N แล้วไม่เจอ ให้หาชื่อช่องในตารางของภาคผนวกนี้แทน

::: s4 สิ่งที่ต่างใน S/4HANA
`MARA-MATNR` ยาว 40 แต่ระบบยังรับเลขวัสดุแค่ 18 ตัว จนกว่าบริษัทจะเปิดใช้เลขยาว [@help-8aecfa1e] ฟิลด์จำนวนสต็อกใน `MARD` กับ `MARC` ยังชื่อเดิม แต่ระบบคำนวณค่าให้ตอนเปิดดู ไม่ได้เก็บไว้ในตารางแล้ว (บทที่ 22)
:::

ช่องที่ขึ้นหลายแท็บ เช่น Plant-sp.matl status หรือ Base Unit of Measure เก็บที่เดียว แก้จากแท็บไหนก็เป็นค่าเดียวกัน ภาคผนวกนี้จึงใส่ไว้แค่ในแท็บของแผนกที่เป็นคนกรอก ถ้าหาในแท็บที่เปิดอยู่ไม่เจอ ให้ค้นด้วยชื่อช่อง ภาคผนวกนี้ไม่มีช่องของ add-on และของระบบ retail ส่วนค่า classification กับข้อความยาวเก็บในตารางกลางของระบบ ดูบทที่ 22

## หัวจอและรหัสระดับองค์กร

ช่องกลุ่มนี้กรอกตอนเปิด MM01 เกือบทุกช่องเป็นคีย์ คือค่าที่ระบบใช้แยกแถวข้อมูลออกจากกัน ถ้าพิมพ์ผิดแล้วบันทึกไป จะกลับมาแก้ไม่ได้ ต้องสร้างใหม่ด้วยค่าที่ถูก มีแค่ Industry sector กับ Material Type ที่ไม่ใช่คีย์

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Material | `MARA-MATNR` | CHAR 18 | เลขวัสดุ เป็นคีย์ของทุกตาราง | เว้นว่างได้ถ้าให้ระบบรันเลขให้ (บทที่ 3) |
| Industry sector | `MARA-MBRSH` | CHAR 1 | กลุ่มอุตสาหกรรม | กำหนดว่าจอแสดงช่องไหน เปลี่ยนทีหลังไม่ได้ |
| Material Type | `MARA-MTART` | CHAR 4 | ชนิดวัสดุ | กำหนด view ที่เปิดได้ การคุมจำนวนและมูลค่า และ valuation class ที่เลือกได้ เปลี่ยนด้วย `MMAM` |
| Plant | `MARC-WERKS` | CHAR 4 | โรงงานหรือคลัง | ต้องใส่เมื่อเปิด MRP, Work Scheduling, Quality, Accounting, Costing ส่วน view อื่นเว้นได้ แต่ช่องระดับ plant จะไม่ขึ้น |
| Storage location | `MARD-LGORT` | CHAR 4 | ที่เก็บของใน plant | เว้นว่างก็สร้าง view ได้ แต่จะไม่มีแถวใน `MARD` |
| Sales Org. | `MVKE-VKORG` | CHAR 4 | หน่วยงานขาย | ต้องใส่คู่กับ Distr. Channel เสมอ |
| Distr. Channel | `MVKE-VTWEG` | CHAR 2 | ช่องทางขาย | บางบริษัทตั้งให้หลายช่องทางใช้ข้อมูลชุดเดียวกัน (บทที่ 9) |
| Valuation area | `MBEW-BWKEY` | CHAR 4 | ระดับที่คุมมูลค่าสต็อก | เป็นรหัสเดียวกับ plant ในระบบส่วนใหญ่ รวมทั้งในเล่มนี้ |
| Valuation type | `MBEW-BWTAR` | CHAR 10 | รหัสของแต่ละราคา เมื่อวัสดุตัวเดียวมีหลายราคา (split valuation) | แถวที่ช่องนี้ว่างคือแถวหลัก |
| Warehouse No. | `MLGN-LGNUM` | CHAR 3 | เลข warehouse | ช่องนี้ขึ้นเมื่อบริษัทใช้ WM |
| Storage type | `MLGT-LGTYP` | CHAR 3 | ประเภทพื้นที่ใน warehouse | ใส่เมื่อจะกรอกค่าเฉพาะพื้นที่นั้น เช่น bin ประจำ |

## Basic data 1

ทุกช่องในแท็บนี้ใช้ร่วมกันทุก plant แก้ครั้งเดียวมีผลทั้งบริษัท

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Material description | `MAKT-MAKTX` | CHAR 40 | ชื่อวัสดุ แยกตามภาษา | ระบบเก็บสำเนาตัวพิมพ์ใหญ่ไว้ที่ `MAKT-MAKTG` ใช้ตอนค้นหา |
| Base Unit of Measure | `MARA-MEINS` | UNIT 3 | หน่วยที่ใช้คุมสต็อก | มีสต็อกหรือเอกสารแล้วเปลี่ยนยากมาก (บทที่ 13) |
| Material Group | `MARA-MATKL` | CHAR 9 | กลุ่มวัสดุ ใช้ในงานจัดซื้อและรายงาน | รายการที่เลือกได้อยู่ในตาราง `T023` ตั้งที่ `OMSF` |
| Old material number | `MARA-BISMT` | CHAR 18 | เลขเดิมจากระบบเก่า | ใช้ค้นใน F4 ได้ ระบบไม่ตรวจว่าซ้ำ |
| Ext. Matl Group | `MARA-EXTWG` | CHAR 18 | กลุ่มวัสดุตามมาตรฐานภายนอก | ใช้กรองรายงาน |
| Division | `MARA-SPART` | CHAR 2 | สายผลิตภัณฑ์ | งานขายใช้หา sales area และ business area ตั้งที่ `OVXB` |
| Lab/Office | `MARA-LABOR` | CHAR 3 | ห้องแล็บหรือฝ่ายออกแบบที่ดูแล | จดไว้อ้างอิง ระบบไม่เอาไปใช้ |
| Product allocation | `MARA-KOSCH` | CHAR 18 | วิธีแบ่งโควตาสินค้าให้ลูกค้า | มีผลเมื่อเปิด product allocation ในงานขาย |
| Prod.hierarchy | `MARA-PRDHA` | CHAR 18 | ลำดับชั้นสินค้า | เป็นค่าตั้งต้นให้ช่อง Product hierarchy ใน Sales Org. Data 2 |
| X-plant matl status | `MARA-MSTAE` | CHAR 2 | สถานะวัสดุ มีผลทุก plant | แต่ละสถานะห้ามงานอะไร ตั้งที่ `OMS4` ระบบตรวจคู่กับสถานะราย plant (`MARC-MMSTA`) |
| Valid from | `MARA-MSTDE` | DATS 8 | วันที่ X-plant matl status เริ่มมีผล | เว้นว่างคือมีผลทันที |
| Assign effect. vals | `MARA-KZEFF` | CHAR 1 | ใส่เงื่อนไขเองได้ตอนแตก BOM ว่าจะใช้แบบเก่าหรือแบบใหม่ (effectivity) | ใช้เมื่อฝ่ายวิศวกรรมคุมการแก้แบบด้วย change number |
| GenItemCatGroup | `MARA-MTPOS_MARA` | CHAR 4 | กลุ่มที่ใช้หา item category ในใบขาย ค่ากลาง | ระบบเสนอค่านี้ให้ช่อง Item category group ตอนสร้าง Sales view |
| Authorization Group | `MARA-BEGRU` | CHAR 4 | กลุ่มสิทธิ์ของวัสดุ | ใครแก้วัสดุกลุ่มไหนได้ ตรวจด้วย authorization object M_MATE_MAT (บทที่ 25) |
| Gross Weight | `MARA-BRGEW` | QUAN 13,3 | น้ำหนักรวมบรรจุภัณฑ์ | ใช้คำนวณน้ำหนักของใบส่งของ |
| Net Weight | `MARA-NTGEW` | QUAN 13,3 | น้ำหนักสุทธิ ไม่รวมบรรจุภัณฑ์ | ต้องไม่เกิน Gross Weight |
| Weight unit | `MARA-GEWEI` | UNIT 3 | หน่วยน้ำหนัก | ใช้กับทั้ง Gross Weight และ Net Weight |
| Volume | `MARA-VOLUM` | QUAN 13,3 | ปริมาตรต่อหน่วยฐาน | ใช้จัดรถและคำนวณพื้นที่ |
| Volume unit | `MARA-VOLEH` | UNIT 3 | หน่วยปริมาตร | กรอกคู่กับ Volume |
| Size/dimensions | `MARA-GROES` | CHAR 32 | ขนาด พิมพ์เป็นข้อความ | ระบบไม่เอาไปคำนวณ |
| EAN/UPC | `MARA-EAN11` | CHAR 18 | บาร์โค้ดของหน่วยฐาน | เก็บซ้ำใน `MEAN` และ `MARM` |
| EAN Category | `MARA-NUMTP` | CHAR 2 | ชนิดบาร์โค้ด | กำหนดช่วงเลขและวิธีตรวจ check digit (หลักสุดท้าย) |
| Matl Grp Pack.Matls | `MARA-MAGRV` | CHAR 4 | กลุ่มที่บอกว่าวัสดุนี้ใส่บรรจุภัณฑ์แบบไหนได้ | ใช้ตอนแพ็กของในใบส่งของ |
| Ref. mat. for pckg | `MARA-RMATP` | CHAR 18 | วัสดุที่มีวิธีแพ็กเหมือนกัน | ระบบใช้ packing instruction ของวัสดุนั้นแทน |

## Basic data 2

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Prod./insp. memo | `MARA-FERTH` | CHAR 18 | เลขเอกสารการผลิตหรือการตรวจ | พิมพ์ข้อความอะไรก็ได้ |
| Ind. Std Desc. | `MARA-NORMT` | CHAR 18 | รหัสมาตรฐาน เช่น JIS, ISO | จดไว้อ้างอิง ใช้ค้นวัสดุใน F4 ไม่ได้ |
| Basic material | `MARA-WRKST` | CHAR 48 | วัสดุพื้นฐาน เช่น เหล็ก, PP | กำหนดรายการที่เลือกได้ที่ `OMT6` |
| CAD Indicator | `MARA-CADKZ` | CHAR 1 | วัสดุนี้สร้างหรือคุมจากระบบเขียนแบบ (CAD) | X = ใช่ |
| DG indicator profile | `MARA-PROFL` | CHAR 3 | กลุ่มกติกาสินค้าอันตราย (dangerous goods) | ใช้กับงาน EHS (ความปลอดภัยและสิ่งแวดล้อม) และการขนส่ง |
| Environmentally rlvt | `MARA-KZUMW` | CHAR 1 | วัสดุมีผลต่อสิ่งแวดล้อม | ใช้สั่งพิมพ์เอกสารความปลอดภัย (safety data sheet) ตอนส่งของ |
| In bulk/liquid | `MARA-ILOOS` | CHAR 1 | ของเทกองหรือของเหลว | ใช้กับเอกสารสินค้าอันตราย |
| Highly viscous | `MARA-IHIVI` | CHAR 1 | ของหนืด | ใช้กับเอกสารสินค้าอันตราย |
| Document | `MARA-ZEINR` | CHAR 22 | เลขแบบหรือเอกสาร สำหรับบริษัทที่ไม่ใช้ DMS (ระบบเก็บเอกสารของ SAP) | ถ้าใช้ DMS ให้ผูกแบบที่ Additional data > Document data แทน |
| Document type | `MARA-ZEIAR` | CHAR 3 | ชนิดของแบบหรือเอกสาร | ข้อความอ้างอิง |
| Doc.vers. | `MARA-ZEIVR` | CHAR 2 | เวอร์ชันของแบบ | ข้อความอ้างอิง |
| Page number | `MARA-BLATT` | CHAR 3 | แบบอยู่หน้าไหนของเอกสาร | ข้อความอ้างอิง |
| No. sheets | `MARA-BLANZ` | NUMC 3 | แบบชุดนี้มีกี่แผ่น | ใส่ได้ไม่เกิน 999 |
| Doc.ch.no. | `MARA-AESZN` | CHAR 6 | เลขที่ใบแก้แบบ | เป็นข้อความอ้างอิง คนละเลขกับ change number ของงานวิศวกรรม (ECM) |
| Page format | `MARA-ZEIFO` | CHAR 4 | ขนาดกระดาษของแบบ | เช่น A3 |
| Cross-plant CM | `MARA-SATNR` | CHAR 18 | วัสดุต้นแบบที่เลือกสเปกได้ (configurable material) | ใช้เมื่อวัสดุนี้เป็นตัวย่อย (variant) ของต้นแบบนั้น |
| Material is configurable | `MARA-KZKFG` | CHAR 1 | วัสดุนี้ให้ลูกค้าเลือกสเปกได้ | Material Type KMAT ติ๊กมาให้ |

## Packaging data

ช่องกลุ่มนี้ขึ้นเมื่อวัสดุเป็นบรรจุภัณฑ์ เช่น PK-CARTON-001 (Material Type VERP) วัสดุชนิดอื่นระบบมาตรฐานซ่อนไว้

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Shipping matl type | `MARA-VHART` | CHAR 4 | ชนิดบรรจุภัณฑ์ | กำหนดว่าใช้แพ็กวัสดุกลุ่มไหนได้ |
| Allowed pkg weight | `MARA-ERGEW` | QUAN 13,3 | รับน้ำหนักของข้างในได้มากสุด | เกินแล้วระบบไม่ให้แพ็ก หน่วยอยู่ที่ `MARA-ERGEI` |
| Allowed pkg volume | `MARA-ERVOL` | QUAN 13,3 | รับปริมาตรของข้างในได้มากสุด | เกินแล้วระบบไม่ให้แพ็ก หน่วยอยู่ที่ `MARA-ERVOE` |
| Excess wt tolerance | `MARA-GEWTO` | DEC 3,1 | ยอมให้หนักเกินกี่เปอร์เซ็นต์ | คิดจากช่อง Allowed pkg weight |
| Excess volume tol. | `MARA-VOLTO` | DEC 3,1 | ยอมให้ปริมาตรเกินกี่เปอร์เซ็นต์ | คิดจากช่อง Allowed pkg volume |
| Filling level | `MARA-FUELG` | DEC 3 | บรรจุได้เต็มแค่ไหน (%) | ข้อมูลอ้างอิง ระบบไม่เอาไปคำนวณ |
| Stackability factor | `MARA-STFAK` | INT2 5 | ซ้อนได้กี่ชั้น | ข้อมูลอ้างอิง ระบบไม่เอาไปคำนวณ |
| Closed | `MARA-KZGVH` | CHAR 1 | กล่องปิด ปริมาตรคงที่ | ถ้าไม่ติ๊ก ระบบเอาปริมาตรของข้างในมาบวกเพิ่ม |

## Additional data

ช่องกลุ่มนี้อยู่หลังปุ่ม Additional data วัสดุหนึ่งตัวกรอกได้หลายแถว เช่น หลายภาษา หลายหน่วย หลายบาร์โค้ด

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Language | `MAKT-SPRAS` | LANG 1 | ภาษาของชื่อวัสดุ | ถ้าไม่ได้ใส่ชื่อในภาษาใด คนที่ logon ภาษานั้นจะเห็นชื่อว่าง |
| Alternative unit (AUn) | `MARM-MEINH` | UNIT 3 | หน่วยทางเลือก เช่น PAL, CAR | หน่วยฐานก็มีแถวของตัวเอง เป็น 1 ต่อ 1 เสมอ |
| X (จำนวนหน่วยทางเลือก) | `MARM-UMREN` | DEC 5 | เลขฝั่งหน่วยทางเลือก เป็นตัวหาร | ถ้า 1 PAL = 10 PC ให้ใส่ 1 |
| Y (จำนวนหน่วยฐาน) | `MARM-UMREZ` | DEC 5 | เลขฝั่งหน่วยฐาน เป็นตัวคูณ | ถ้า 1 PAL = 10 PC ให้ใส่ 10 |
| Length | `MARM-LAENG` | QUAN 13,3 | ความยาวของหน่วยทางเลือก | ใช้จัดพาเลตและวางของใน EWM |
| Width | `MARM-BREIT` | QUAN 13,3 | ความกว้างของหน่วยทางเลือก | หน่วยอยู่ที่ช่อง Unit of dimension |
| Height | `MARM-HOEHE` | QUAN 13,3 | ความสูงของหน่วยทางเลือก | หน่วยอยู่ที่ช่อง Unit of dimension |
| Unit of dimension | `MARM-MEABM` | UNIT 3 | หน่วยของความยาว กว้าง และสูง | เช่น MM, CM |
| Volume (หน่วยทางเลือก) | `MARM-VOLUM` | QUAN 13,3 | ปริมาตรของหน่วยทางเลือก | หน่วยปริมาตรอยู่ที่ `MARM-VOLEH` |
| Gross weight (หน่วยทางเลือก) | `MARM-BRGEW` | QUAN 13,3 | น้ำหนักรวมของหน่วยทางเลือก | แถวของหน่วยฐานเท่ากับ `MARA-BRGEW` หน่วยน้ำหนักอยู่ที่ `MARM-GEWEI` |
| Lower-Level UoM | `MARM-MESUB` | UNIT 3 | หน่วยที่เล็กลงไปหนึ่งชั้นในการแพ็ก | เช่น แถว PAL ใส่ CAR เพราะพาเลตประกอบด้วยลัง |
| EAN/UPC (หน่วยทางเลือก) | `MEAN-EAN11` | CHAR 18 | บาร์โค้ดของแต่ละหน่วย | หน่วยเดียวใส่ได้หลายบาร์โค้ด |
| Main EAN | `MEAN-HPEAN` | CHAR 1 | บาร์โค้ดหลักของหน่วยนั้น | เลือกได้ตัวเดียวต่อหน่วย ตัวที่เลือกจะไปอยู่ใน `MARA` หรือ `MARM` |
| Total consumption | `MVER-GSV01` | QUAN 13,3 | ยอดใช้รวมของงวดที่ 1 ในแต่ละ plant | ระบบบวกให้จากการเบิก งวดอื่นเรียงไปถึง `MVER-GSV13` |
| Corr.total consump. | `MVER-MGV01` | QUAN 13,3 | ยอดใช้ของงวดที่ 1 หลังจากคนแก้ตัวเลขแล้ว | forecast คิดจากช่องนี้ |
| Unplnd consumption | `MVER-UNV01` | QUAN 13,3 | ยอดเบิกที่ไม่ได้จองไว้ก่อน (ไม่มี reservation) และส่วนที่เบิกเกินยอดจอง ของงวดที่ 1 | ใช้ดูว่าเบิกนอกแผนมากแค่ไหน |

## Sales: Sales Org. Data 1

ฟิลด์ที่ขึ้นต้นด้วย MVKE กรอกแยกตามคู่ Sales Org. กับ Distr. Channel ฟิลด์ที่ขึ้นต้นด้วย MLAN กรอกแยกตามประเทศ

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Sales unit | `MVKE-VRKME` | UNIT 3 | หน่วยขาย | เว้นว่างคือใช้หน่วยฐาน |
| Sales unit not var. | `MVKE-VAVME` | CHAR 1 | ห้ามขายเป็นหน่วยอื่น | X = ใบขายเปลี่ยนหน่วยไม่ได้ |
| Unit of Measure Grp | `MVKE-MEGRU` | CHAR 4 | กลุ่มหน่วยที่ใช้ตอนปัดจำนวนขาย | ใช้คู่กับช่อง Rounding Profile |
| X-distr.chain status | `MARA-MSTAV` | CHAR 2 | สถานะการขาย มีผลทุกช่องทาง | รายการสถานะอยู่ในตาราง `TVMS` |
| Valid from | `MARA-MSTDV` | DATS 8 | วันที่ X-distr.chain status เริ่มมีผล | เว้นว่างคือมีผลทันที |
| DChain-spec. status | `MVKE-VMSTA` | CHAR 2 | สถานะการขายเฉพาะช่องทางขายนี้ | ใช้หยุดขายทีละช่องทาง |
| Valid from | `MVKE-VMSTD` | DATS 8 | วันที่ DChain-spec. status เริ่มมีผล | เว้นว่างคือมีผลทันที |
| Delivering Plant | `MVKE-DWERK` | CHAR 4 | plant ที่ใช้ส่งของ ถ้าไม่มีใครระบุเป็นอย่างอื่น | ถ้า customer-material info หรือผู้รับของ (ship-to) ระบุ plant ไว้ ระบบใช้ค่านั้นก่อน |
| Cash discount | `MVKE-SKTOF` | CHAR 1 | รายการนี้ได้ส่วนลดเมื่อลูกค้าจ่ายเร็ว | X = ได้ |
| Tax classification | `MLAN-TAXM1` | CHAR 1 | รหัสภาษีขายตามประเทศ | ถ้าประเทศมีภาษีหลายตัว ช่องถัดไปเรียงถึง `MLAN-TAXM9` ค่าที่เลือกได้ตั้งที่ `OVK4` |
| Country | `MLAN-ALAND` | CHAR 3 | ประเทศที่ส่งของออก ใช้คู่กับรหัสภาษี | ระบบเพิ่มแถวให้ตามประเทศของ plant |
| Min. order qty | `MVKE-AUMNG` | QUAN 13,3 | จำนวนสั่งขั้นต่ำ เป็นหน่วยฐาน | ถ้าสั่งต่ำกว่านี้ ใบขายจะเตือน |
| Min. dely qty | `MVKE-LFMNG` | QUAN 13,3 | จำนวนส่งขั้นต่ำต่อครั้ง เป็นหน่วยฐาน | ตรวจตอนสร้างใบส่งของ |
| Delivery unit | `MVKE-SCMNG` | QUAN 13,3 | ส่งเป็นทวีคูณของจำนวนนี้ | หน่วยของจำนวนนี้อยู่ที่ `MVKE-SCHME` |
| Rounding Profile | `MVKE-RDPRF` | CHAR 4 | กติกาปัดจำนวนในใบขาย | รายการที่เลือกได้ตั้งใน customizing |

## Sales: Sales Org. Data 2

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Matl statistics grp | `MVKE-VERSG` | CHAR 1 | กลุ่มสถิติการขาย | ถ้าเว้นว่าง รายงานสถิติขาย (SIS) จะไม่มียอดของวัสดุนี้ |
| Volume rebate group | `MVKE-BONUS` | CHAR 2 | กลุ่มที่ใช้คิดส่วนลดสะสมปลายงวด (rebate) | ECC ใช้ใน rebate agreement ส่วน S/4HANA ใช้ condition contract (บทที่ 9) |
| Commission group | `MVKE-PROVG` | CHAR 2 | กลุ่มค่าคอมมิชชัน | ใช้ในเงื่อนไขราคา |
| Pricing Ref. Matl | `MVKE-PMATN` | CHAR 18 | ใช้ราคาขายของวัสดุตัวนี้แทน | ใส่แล้วไม่ต้องตั้งราคาให้วัสดุใหม่ |
| Material pricing grp | `MVKE-KONDM` | CHAR 2 | กลุ่มที่ตั้งราคาหรือส่วนลดร่วมกัน | ตั้งส่วนลดครั้งเดียวได้ทั้งกลุ่ม |
| Acct assignment grp | `MVKE-KTGRM` | CHAR 2 | กลุ่มบัญชีรายได้ | `VKOA` ใช้หาบัญชีรายได้ ถ้าเว้นว่าง ใบแจ้งหนี้อาจค้าง ลงบัญชีไม่ได้ |
| Item category group | `MVKE-MTPOS` | CHAR 4 | กลุ่มที่ใช้หา item category (ชนิดของบรรทัดในใบขาย) | NORM = ขายจากสต็อก |
| Product hierarchy | `MVKE-PRODH` | CHAR 18 | ลำดับชั้นสินค้าฝั่งขาย | ใช้ตั้งราคา และใช้ในรายงานกำไร CO-PA |
| Material group 1 | `MVKE-MVGR1` | CHAR 3 | กลุ่มที่ฝ่ายขายกำหนดความหมายเอง ช่องที่ 1 | ช่องที่ 2 ถึง 5 คือ `MVKE-MVGR2` ถึง `MVKE-MVGR5` |
| Product attribute 1 | `MVKE-PRAT1` | CHAR 1 | คุณสมบัติของสินค้า ช่องที่ 1 | ใบขายเทียบกับคุณสมบัติที่ผู้รับของรับได้ มีสิบช่อง ช่องสุดท้ายคือ `MVKE-PRATA` |

## Sales: General/Plant และ Foreign Trade

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Trans. Grp | `MARA-TRAGR` | CHAR 4 | กลุ่มวัสดุที่ขนส่งแบบเดียวกัน | ใช้หาเส้นทางส่งของ (route) |
| LoadingGrp | `MARC-LADGR` | CHAR 4 | กลุ่มวัสดุที่ใช้วิธีขึ้นของแบบเดียวกัน เช่น ใช้เครน | ถ้าเว้นว่าง ระบบหา shipping point (จุดจ่ายของ) ไม่เจอ |
| Replacement part | `MARC-ATPKZ` | CHAR 1 | เป็นอะไหล่ทดแทนหรือไม่ | ว่าง ไม่ใช่ · A ใช่ในบางกรณี · B ใช่เสมอ ใช้คิด VAT ของชิ้นส่วนเก่าตอนออกใบแจ้งหนี้ |
| Setup time (shipping) | `MARC-VRVEZ` | DEC 5,2 | เวลาเตรียมขึ้นของ (วัน) | ใช้วางแผนกำลังคนฝ่ายจัดส่ง ไม่ทำให้วันส่งในใบขายเลื่อน (บทที่ 9) |
| Processing time (shipping) | `MARC-VBEAZ` | DEC 5,2 | เวลาขึ้นของต่อจำนวนใน Base quantity (shipping) เป็นวัน | ต้องกรอกคู่กับ `MARC-VBAMG` |
| Base quantity (shipping) | `MARC-VBAMG` | QUAN 13,3 | จำนวนของที่ใช้เวลาเท่า Processing time (shipping) | ต้องกรอกคู่กับ `MARC-VBEAZ` |
| Comm./imp. code no. | `MARC-STAWN` | CHAR 17 | พิกัดศุลกากร | S/4HANA เก็บไว้ในข้อมูลฝั่ง international trade แทน (บทที่ 7) |
| Commodity code unit | `MARC-EXPME` | UNIT 3 | หน่วยนับที่พิกัดศุลกากรกำหนด | ระบบแสดงให้ตามพิกัดที่เลือก |
| Export/import group | `MARC-MTVER` | CHAR 4 | กลุ่มวัสดุสำหรับงานนำเข้าส่งออก | ใช้หา procedure (ประเภทการนำเข้าส่งออก) ตามที่ตั้งใน customizing |
| CAS number (pharm.) | `MARC-CASNR` | CHAR 15 | เลข CAS ของยาที่ยกเว้นอากร | เลขตามรายการของ WHO |
| PRODCOM no. | `MARC-GPNUM` | CHAR 9 | เลขสถิติการผลิตของสหภาพยุโรป | บริษัทในไทยแทบไม่ใช้ |
| Control code | `MARC-STEUC` | CHAR 16 | รหัสที่บางประเทศใช้คิดภาษี | เช่น รหัส HSN ของอินเดีย |
| Country of origin | `MARC-HERKL` | CHAR 3 | ประเทศแหล่งกำเนิด | ใช้กับใบรับรองถิ่นกำเนิด |
| Region of origin | `MARC-HERKR` | CHAR 3 | รัฐหรือภูมิภาคแหล่งกำเนิด | กรอกคู่กับ Country of origin |
| CAP prod. group | `MARC-MOGRU` | CHAR 6 | กลุ่มสินค้าเกษตรของสหภาพยุโรป | บริษัทนอก EU ไม่ต้องกรอก |
| CAP product list no. | `MARC-MOWNR` | CHAR 12 | เลขรายการสินค้าเกษตรของสหภาพยุโรป | บริษัทนอก EU ไม่ต้องกรอก |
| Preference status | `MARC-PREFE` | CHAR 1 | ผลตรวจว่าใช้สิทธิ์ลดภาษีศุลกากรได้หรือไม่ | A ยังไม่ตรวจ · C ใช้ได้ · D ใช้ไม่ได้ |
| Vendor decl. status | `MARC-PRENE` | CHAR 1 | ผู้ขายส่งคำรับรองแหล่งกำเนิดมาแล้วหรือยัง | A ยังไม่ตรวจ · B ตรวจแล้วผ่าน · C มีคำรับรองระยะยาว · D ตรวจแล้วไม่ผ่าน |
| Vendor decl. date | `MARC-PRENG` | DATS 8 | วันหมดอายุคำรับรองของผู้ขาย | กรอกคู่กับ Vendor decl. status |
| Exemption certificate | `MARC-PRENC` | CHAR 1 | สถานะใบยกเว้นของสินค้าควบคุม | A ยื่นขอแล้ว · B อนุมัติ · C ไม่อนุมัติ · ว่าง ไม่เกี่ยวข้อง |
| Exemption cert. no. | `MARC-PRENO` | CHAR 8 | เลขที่ใบยกเว้น | กรอกคู่กับ Iss.date of ex.cert. |
| Iss.date of ex.cert. | `MARC-PREND` | DATS 8 | วันออกใบยกเว้น | กรอกคู่กับ Exemption cert. no. |
| Military goods | `MARC-ITARK` | CHAR 1 | สินค้าทางทหาร | X = ใช่ จดไว้อ้างอิง |

## Purchasing

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Order Unit | `MARA-BSTME` | UNIT 3 | หน่วยสั่งซื้อ | เว้นว่างคือซื้อเป็นหน่วยฐาน ค่านี้ใช้ทุก plant |
| Var. OUn | `MARA-VABME` | CHAR 1 | ให้ผู้ขายแต่ละรายใช้หน่วยสั่งซื้อต่างกันได้ | 1 ได้ · 2 ได้ และแต่ละหน่วยมีราคาของตัวเอง · ว่าง ไม่ได้ |
| Purchasing Group | `MARC-EKGRP` | CHAR 3 | ผู้จัดซื้อที่ดูแล | ระบบใส่ให้ใน PR และ PO ตั้งที่ `OME4` |
| Plant-sp.matl status | `MARC-MMSTA` | CHAR 2 | สถานะวัสดุเฉพาะ plant | ห้ามออก PO รับของ หรือรัน MRP ตามที่ตั้งใน `OMS4` |
| Valid from | `MARC-MMSTD` | DATS 8 | วันที่ Plant-sp.matl status เริ่มมีผล | เว้นว่างคือมีผลทันที |
| Tax ind. f. material | `MLAN-TAXIM` | CHAR 1 | รหัสภาษีซื้อของวัสดุ | ใช้หา tax code ใน PO |
| Qual.f.FreeGoodsDis. | `MARA-NRFHG` | CHAR 1 | ใช้ส่วนลดแบบของแถมได้ | 1 ทั้งซื้อและขาย · 2 เฉพาะซื้อ · 3 เฉพาะขาย · ว่าง ไม่ได้ |
| Material freight grp | `MARC-MFRGR` | CHAR 8 | กลุ่มวัสดุสำหรับคิดค่าขนส่ง | ใช้หาค่าขนส่งในเอกสารขนส่ง |
| Autom. PO | `MARC-KAUTB` | CHAR 1 | ให้ `ME59N` แปลง PR เป็น PO ได้ | ต้องติ๊ก Autom. PO ใน vendor master ด้วย |
| Batch management | `MARC-XCHPF` | CHAR 1 | คุมสต็อกแยกเป็น batch (ล็อต) | ถ้าบริษัทคุม batch ที่ระดับวัสดุ ค่าอยู่ที่ `MARA-XCHPF` |
| OB Management | `MARC-UCHKZ` | CHAR 1 | ให้เปิด original batch (batch ต้นทาง) ได้หรือไม่ | 1 = ได้ · ว่าง = ไม่ได้ |
| OB Ref. Material | `MARC-UCMAT` | CHAR 18 | เลขวัสดุที่ใช้เปิด original batch | เว้นว่างคือเปิดใต้เลขวัสดุเดิม ถ้าใส่ต้องเป็นวัสดุที่ไม่คุมมูลค่า |
| Purchasing value key | `MARA-EKWSL` | CHAR 4 | รหัสของชุดค่าทวงของและ tolerance | แถวที่ขึ้นต้น `T405` ในหัวข้อนี้เป็นค่าที่มากับรหัสนี้ แก้ใน MM01 ไม่ได้ [@ds-t405] |
| 1st Rem./Exped. | `T405-MAHN1` | DEC 3 | ทวงของครั้งที่ 1 ห่างจากวันส่งของกี่วัน | ค่าติดลบคือทวงก่อนถึงวันส่ง |
| 2nd Reminder/Exped. | `T405-MAHN2` | DEC 3 | ทวงของครั้งที่ 2 ห่างจากวันส่งของกี่วัน | ค่าติดลบคือทวงก่อนถึงวันส่ง |
| 3rd Reminder/Exped. | `T405-MAHN3` | DEC 3 | ทวงของครั้งที่ 3 ห่างจากวันส่งของกี่วัน | ค่าติดลบคือทวงก่อนถึงวันส่ง |
| Underdel. Tolerance | `T405-UNTTO` | DEC 3,1 | รับขาดได้กี่เปอร์เซ็นต์ | ถ้าขาดไม่เกินนี้ ระบบถือว่ารับครบได้ |
| Overdeliv. Tolerance | `T405-UEBTO` | DEC 3,1 | รับเกินได้กี่เปอร์เซ็นต์ | ถ้าเกินกว่านี้ `MIGO` ไม่ให้บันทึก |
| Unltd Overdelivery | `T405-UEBTK` | CHAR 1 | รับเกินได้ไม่จำกัด | X = ไม่ตรวจยอดเกิน |
| Min. Del. Qty in % | `T405-WEPRZ` | DEC 3,1 | ต้องส่งอย่างน้อยกี่เปอร์เซ็นต์ ระบบจึงนับคะแนนการส่งตรงเวลา | ใช้ให้คะแนนผู้ขาย (vendor evaluation) |
| StdValueDelivDateVar | `T405-WELFZ` | NUMC 3 | ส่งคลาดกี่วันจึงนับว่าคลาด 100% | ใช้ให้คะแนนผู้ขาย (vendor evaluation) |
| Shipping Instr. | `T405-EVERS` | CHAR 2 | คำสั่งเรื่องบรรจุและขนส่ง | พิมพ์ใน PO |
| Acknowledgment Reqd | `T405-KZABS` | CHAR 1 | ผู้ขายต้องส่งใบตอบรับ PO | X = ต้องส่ง |
| Post to insp. stock | `MARC-INSMK` | CHAR 1 | รับของเข้าเป็นสต็อกรอตรวจ (quality inspection) | เป็นค่าตั้งต้นในบรรทัด PO |
| Critical Part | `MARC-KZKRI` | CHAR 1 | ชิ้นส่วนวิกฤต | ถ้าตรวจนับแบบสุ่มตัวอย่าง (inventory sampling) วัสดุนี้ต้องนับจริงเสมอ |
| Quota arr. usage | `MARC-USEQU` | CHAR 1 | เอกสารชนิดไหนนับรวมในสัดส่วนการซื้อ (quota arrangement) | ต้องใส่ก่อนจึงจะใช้ `MEQ1` ได้ |
| Source list | `MARC-KORDB` | CHAR 1 | ซื้อได้เฉพาะผู้ขายที่อยู่ใน source list | ถ้าติ๊กแล้วยังไม่ทำ source list จะเปิด PO ไม่ได้ |
| JIT Sched. Indicator | `MARC-FABKZ` | CHAR 1 | ให้ scheduling agreement มีกำหนดส่งแบบ JIT (บอกวันและเวลาละเอียดกว่าปกติ) | 1 = สร้างให้อัตโนมัติ |
| Mfr Part Profile | `MARA-MPROF` | CHAR 4 | กติกาการใช้เลขชิ้นส่วนของผู้ผลิต | ใช้เมื่อบริษัทเปิดใช้ MPN (manufacturer part number) |
| Mfr Part Number | `MARA-MFRPN` | CHAR 40 | เลขชิ้นส่วนของผู้ผลิต | กรอกคู่กับช่อง Manufact. |
| Manufact. | `MARA-MFRNR` | CHAR 10 | ผู้ผลิต | ใส่เลขผู้ขายที่ตั้งบทบาทเป็นผู้ผลิตไว้ |

## MRP 1

ช่องใน MRP 1 ถึง MRP 4 เก็บใน MARC เกือบทั้งหมด วัสดุตัวเดียวกันจึงตั้งค่าต่างกันได้ในแต่ละ plant

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| MRP profile | `MARC-DISPR` | CHAR 4 | ชุดค่า MRP สำเร็จรูป | สร้างที่ `MMD1` |
| MRP group | `MARC-DISGR` | CHAR 4 | กลุ่มวัสดุที่ใช้ค่าวางแผนชุดเดียวกัน | ตั้งที่ `OPPR` เว้นว่างคือใช้ค่ากลางของ plant |
| ABC Indicator | `MARC-MAABC` | CHAR 1 | ชั้นความสำคัญ A, B, C | ใช้กรองรายงาน ไม่เปลี่ยนผล MRP |
| MRP Type | `MARC-DISMM` | CHAR 2 | วิธีวางแผนของวัสดุ | เช่น PD ตาม MRP, VB ตามจุดสั่งซื้อ, ND ไม่วางแผน ตั้งที่ `OMDQ` |
| Reorder Point | `MARC-MINBE` | QUAN 13,3 | จุดสั่งซื้อ คือสต็อกเหลือเท่านี้ให้สั่งเพิ่ม | ใช้เมื่อ MRP Type เป็นแบบจุดสั่งซื้อ เช่น VB |
| Planning time fence | `MARC-FXHOR` | NUMC 3 | กี่วันทำการนับจากวันนี้ที่ห้าม MRP เปลี่ยนแผนเอง | มีผลกับ MRP Type ที่ล็อกแผนได้ (firming) เช่น P1 |
| Planning cycle | `MARC-LFRHY` | CHAR 3 | วางแผนเฉพาะวันที่กำหนด เช่น ทุกวันจันทร์ | ใช้กับ MRP Type แบบตามรอบ (time-phased) |
| MRP Controller | `MARC-DISPO` | CHAR 3 | รหัสผู้วางแผนที่ดูแลวัสดุนี้ | ตั้งที่ `OMD0` |
| Lot size | `MARC-DISLS` | CHAR 2 | วิธีคิดว่าจะสั่งหรือผลิตครั้งละเท่าไร | เช่น EX พอดีที่ขาด, FX จำนวนคงที่, HB เติมให้เต็ม, WB รวมรายสัปดาห์ ตั้งที่ `OMI4` |
| Minimum Lot Size | `MARC-BSTMI` | QUAN 13,3 | จำนวนน้อยสุดต่อหนึ่งใบที่ MRP เสนอ | ถ้าต้องการน้อยกว่านี้ ระบบปัดขึ้นให้ |
| Maximum Lot Size | `MARC-BSTMA` | QUAN 13,3 | จำนวนมากสุดต่อหนึ่งใบที่ MRP เสนอ | ถ้าต้องการมากกว่านี้ ระบบแตกเป็นหลายใบ |
| Fixed lot size | `MARC-BSTFE` | QUAN 13,3 | จำนวนคงที่ต่อหนึ่งใบ | ใช้เมื่อ Lot size เป็น FX |
| Maximum stock level | `MARC-MABST` | QUAN 13,3 | เติมสต็อกให้ถึงระดับนี้ | ใช้เมื่อ Lot size เป็น HB |
| Ordering costs | `MARC-LOSFX` | CURR 11,2 | ค่าใช้จ่ายในการสั่งซื้อหนึ่งครั้ง | ใช้กับ Lot size แบบที่ระบบหาจำนวนที่ต้นทุนต่ำสุดให้ |
| Storage costs ind. | `MARC-LAGPR` | CHAR 1 | รหัสที่บอกอัตราต้นทุนการเก็บของ | ใช้คู่กับช่อง Ordering costs |
| Assembly scrap (%) | `MARC-AUSSS` | DEC 5,2 | ของเสียที่คาดไว้ เมื่อผลิตวัสดุตัวนี้ | MRP สั่งผลิตเผื่อให้ตามเปอร์เซ็นต์นี้ |
| Takt time | `MARC-TAKZT` | DEC 3 | เมื่อแบ่งผลิตหลายใบ แต่ละใบผลิตเหลื่อมกันกี่วันทำการ | ใช้กับ Lot size แบบแบ่งและเหลื่อมเวลา เช่น FS |
| Rounding Profile | `MARC-RDPRF` | CHAR 4 | กติกาปัดจำนวนแบบหลายขั้น | ใช้แทนช่อง Rounding value |
| Rounding value | `MARC-BSTRF` | QUAN 13,3 | ปัดจำนวนขึ้นเป็นทวีคูณของค่านี้ | ใส่ 500 แปลว่าสั่งทีละ 500, 1,000, 1,500 |
| Unit of Measure Grp | `MARC-MEGRU` | CHAR 4 | กลุ่มหน่วยที่ใช้ตอนปัดจำนวน | ใช้คู่กับช่อง Rounding Profile |

## MRP 2

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Procurement type | `MARC-BESKZ` | CHAR 1 | ผลิตเองหรือซื้อ | E ผลิตเอง · F ซื้อ · X ได้ทั้งคู่ |
| Special procurement | `MARC-SOBSL` | CHAR 2 | วิธีจัดหาแบบพิเศษ | เช่น จ้างผลิต โอนจาก plant อื่น หรือชิ้นส่วนที่ไม่เก็บสต็อก (phantom) |
| Batch entry | `MARC-KZECH` | CHAR 1 | ต้องระบุ batch ของชิ้นส่วนตอนไหน | ว่าง ตอนเบิก · 1 เลือกเองก่อนปล่อยใบสั่งผลิต · 2 ไม่ต้องระบุในใบสั่งผลิต · 3 ระบบหาให้ตอนปล่อยใบสั่งผลิต |
| Quota arr. usage | `MARC-USEQU` | CHAR 1 | เอกสารชนิดไหนนับรวมในสัดส่วนการซื้อ (quota arrangement) | ช่องเดียวกับในแท็บ Purchasing แก้ที่ไหนก็ได้ |
| Prod. stor. location | `MARC-LGPRO` | CHAR 4 | ที่เก็บที่จ่ายวัสดุนี้ให้สายผลิต | เป็นค่าตั้งต้นเมื่อวัสดุนี้เป็นชิ้นส่วนในใบสั่งผลิต |
| Default supply area | `MARC-VSPVB` | CHAR 10 | จุดวางชิ้นส่วนข้างสายผลิต | ใช้กับงาน Kanban และ WM |
| Storage loc. for EP | `MARC-LGFSB` | CHAR 4 | ที่เก็บที่รับของซื้อเข้า | เป็นค่าตั้งต้นใน planned order และ PR |
| Backflush | `MARC-RGEKZ` | CHAR 1 | ตัดสต็อกชิ้นส่วนให้เองตอนยืนยันการผลิต (backflush) | 1 ตัดให้เสมอ · 2 แล้วแต่ work center กำหนด |
| Bulk Material | `MARC-SCHGT` | CHAR 1 | ของใช้สิ้นเปลืองที่วางไว้ข้างสายผลิต เช่น น็อต กาว | ไม่ต้องเบิกเข้าใบสั่งผลิต และ MRP ไม่คิดความต้องการจาก BOM ให้ |
| Co-product | `MARC-KZKUP` | CHAR 1 | เป็นสินค้าที่ออกมาพร้อมสินค้าอื่นในการผลิตครั้งเดียวได้ | ต้องติ๊กก่อน จึงจะใส่ใน BOM แบบ co-product ได้ |
| Stock determ. group | `MARC-EPRIO` | CHAR 4 | กลุ่มกติกาที่บอกว่าให้หยิบสต็อกชนิดไหนก่อน | ใช้คู่กับ stock determination rule ที่ตั้งใน customizing |
| In-house production | `MARC-DZEIT` | DEC 3 | เวลาผลิตเอง (วันทำการ) | ใช้ค่าเดียวกันไม่ว่าจะผลิตกี่ชิ้น |
| Plnd Deliv. Time | `MARC-PLIFZ` | DEC 3 | เวลาที่ผู้ขายใช้ส่งของ (วันปฏิทิน) | MRP นับถอยหลังหาวันที่ต้องสั่ง |
| GR Processing Time | `MARC-WEBAZ` | DEC 3 | เวลาตรวจรับของ (วันทำการ) | นับต่อจากวันส่งของ จนถึงวันที่เอาของไปใช้ได้ |
| Planning calendar | `MARC-MRPPP` | CHAR 3 | ปฏิทินวันสั่งซื้อหรือวันรับของ | ใช้กับ Lot size แบบรวมตามปฏิทิน ตั้งที่ `MD25` |
| SchedMargin key | `MARC-FHORI` | CHAR 3 | ชุดวันเผื่อก่อนเปิดใบสั่ง ก่อนเริ่มผลิต และหลังผลิตเสร็จ | ใช้ตอนระบบคำนวณวันเริ่มและวันเสร็จ |
| Safety Stock | `MARC-EISBE` | QUAN 13,3 | สต็อกที่กันไว้กันของขาด | MRP เสนอเติมให้สต็อกไม่ต่ำกว่านี้ |
| Service level (%) | `MARC-LGRAD` | DEC 3,1 | อยากให้สต็อกพอกับความต้องการกี่เปอร์เซ็นต์ | ใช้เมื่อให้ระบบคำนวณ Safety Stock เอง |
| Min safety stock | `MARC-EISLO` | QUAN 13,3 | ค่าต่ำสุดของ Safety Stock | ใช้เมื่อให้ระบบคำนวณ Safety Stock เอง ผลจะไม่ต่ำกว่านี้ |
| Coverage profile | `MARC-RWPRO` | CHAR 3 | กติกาเผื่อสต็อกให้พอใช้กี่วัน | ตั้งที่ `OMIA` |
| Safety time ind. | `MARC-SHFLG` | CHAR 1 | ให้เผื่อเวลากับความต้องการแบบไหน | 1 เฉพาะจากการขายและแผนขาย · 2 ทั้งหมดรวมถึงจาก BOM · ว่าง ไม่เผื่อ |
| Safety time/act.cov. | `MARC-SHZET` | NUMC 2 | อยากให้ของพร้อมก่อนวันใช้กี่วันทำการ | ใช้คู่กับช่อง Safety time ind. |
| STime period profile | `MARC-SHPRO` | CHAR 3 | เวลาเผื่อที่ต่างกันในแต่ละช่วงของปี | รายการที่เลือกได้ตั้งใน customizing |

## MRP 3

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Period Indicator | `MARC-PERKZ` | CHAR 1 | ยอดใช้และ forecast นับเป็นรายอะไร | M เดือน · W สัปดาห์ · T วัน · P ตามงวดบัญชี |
| Fiscal Year Variant | `MARC-PERIV` | CHAR 2 | รูปแบบงวดบัญชี | ใส่เฉพาะเมื่อ Period Indicator เป็น P |
| Splitting indicator | `MARC-AUFTL` | CHAR 1 | ให้แบ่ง forecast รายเดือนเป็นรายสัปดาห์หรือรายวัน | แบ่งอย่างไรตั้งใน customizing ของแต่ละ plant |
| Strategy group | `MARC-STRGR` | CHAR 2 | ผลิตตามแผนหรือตามใบขาย | เช่น 40 ผลิตตามแผน แล้วให้ใบขายหักแผน ตั้งที่ `OPPT` |
| Consumption mode | `MARC-VRMOD` | CHAR 1 | ใบขายหักแผนขายของช่วงก่อนหรือหลังวันของมัน | 1 ย้อนหลัง · 2 ย้อนหลังก่อนแล้วไปข้างหน้า · 3 ไปข้างหน้า · 4 ไปข้างหน้าก่อนแล้วย้อนหลัง |
| Bwd consumption per. | `MARC-VINT1` | NUMC 3 | หักแผนย้อนหลังได้กี่วันทำการ | ใช้เมื่อ Consumption mode เป็น 1, 2, 4 |
| Fwd consumption per. | `MARC-VINT2` | NUMC 3 | หักแผนไปข้างหน้าได้กี่วันทำการ | ใช้เมื่อ Consumption mode เป็น 2, 3, 4 |
| Mixed MRP | `MARC-MISKZ` | CHAR 1 | วิธีวางแผนพิเศษ เช่น วางแผนที่ชิ้นประกอบย่อย | 1 ชิ้นประกอบย่อย แบบมี final assembly · 2 ไม่เอาสต็อกในคลังมาหัก (gross) · 3 ชิ้นประกอบย่อย แบบไม่มี final assembly |
| Planning material | `MPGD-PRGRP` | CHAR 18 | วัสดุตัวแทนที่ใช้ใส่แผนขายแทนวัสดุนี้ | ใช้กับ Strategy group แบบ planning material ค่าจริงอยู่ในตาราง `PGMI` |
| Planning plant | `MPGD-PRWRK` | CHAR 4 | plant ของวัสดุใน Planning material | กรอกคู่กับ Planning material |
| Conv. factor | `MPGD-UMREF` | CHAR 10 | ตัวแปลงหน่วยไปเป็นหน่วยของ Planning material | กรอกเมื่อหน่วยฐานของสองวัสดุต่างกัน |
| Availability check | `MARC-MTVFP` | CHAR 2 | วิธีตรวจว่ามีของพอไหม | 02 ตรวจทีละใบ · KP ไม่ตรวจ ตั้งที่ `OVZ2` กับ `OVZ9` |
| Tot. repl. lead time | `MARC-WZEIT` | DEC 3 | เวลาจัดหารวมทุกชั้นของ BOM (วันทำการ) | ใช้ตอบวันส่งลูกค้าเมื่อของไม่พอ เว้นว่างคือนับแค่เวลาของวัสดุตัวนี้ |
| Cross-project | `MARC-KZPSP` | CHAR 1 | ตอนเช็กของ ให้ดูสต็อกข้ามโครงการหรือไม่ | 1 = ดูทั้งสต็อกของ plant และของทุกโครงการ · ว่าง = ดูเฉพาะของโครงการนั้น |
| Configurable material | `MARC-STDPD` | CHAR 18 | วัสดุต้นแบบ (KMAT) ของวัสดุตัวนี้ | ใส่สเปกที่เลือกแล้วผ่านปุ่มข้างช่องนี้ |

## MRP 4

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Selection method | `MARC-ALTSL` | CHAR 1 | เลือก BOM ด้วยอะไร เมื่อมีหลายสูตร | ว่าง ตามจำนวนที่ผลิต · 1 ตามวันที่ · 2 ตาม production version · 3 ตาม production version เท่านั้น |
| Component scrap (%) | `MARC-KAUSF` | DEC 5,2 | ของเสียที่คาดไว้ เมื่อเอาวัสดุนี้ไปใช้เป็นชิ้นส่วน | MRP คิดความต้องการของวัสดุนี้เผื่อให้ |
| Requirements group | `MARC-KZBED` | CHAR 1 | รวมความต้องการจาก BOM เป็นยอดรายวัน บนจอ `MD04` | T รวมวันละบรรทัด · ว่าง แสดงแยกทุกรายการ · 0 ใช้กับการผลิตต่อเนื่อง |
| Individual/coll. | `MARC-SBDKZ` | CHAR 1 | วางแผนแยกตามใบขาย หรือรวมเป็นยอดเดียว | 1 แยก · 2 รวม · ว่าง ได้ทั้งคู่ |
| MRP dep.requirements | `MARC-AHDIS` | CHAR 1 | ให้ MRP คิดความต้องการที่มาจาก BOM หรือไม่ | 1 = ไม่คิด |
| Version indicator | `MARC-VERKZ` | CHAR 1 | มี production version แล้ว | ระบบติ๊กให้เมื่อสร้าง production version |
| Discontin. ind. | `MARC-KZAUS` | CHAR 1 | วัสดุนี้กำลังเลิกใช้ | 1 เลิกใช้เอง ตัวเดียวหรือหลายตัวพร้อมกัน · 3 เลิกตามวัสดุอื่น |
| Eff.-out date | `MARC-AUSDT` | DATS 8 | วันที่เริ่มใช้สต็อกเก่าให้หมด | พอสต็อกเก่าหมด ความต้องการจาก BOM ที่เหลือย้ายไปวัสดุในช่อง Follow-up matl. |
| Follow-up matl. | `MARC-NFMAT` | CHAR 18 | วัสดุที่มาแทน | หน่วยฐานต้องตรงกัน และทั้งสองตัวต้องวางแผนด้วย MRP |
| Repetitive Mfg | `MARC-SAUFT` | CHAR 1 | ผลิตแบบต่อเนื่องได้ (repetitive manufacturing) | ใช้คู่กับช่อง REM Profile |
| REM Profile | `MARC-SFEPR` | CHAR 4 | กติกาของการผลิตแบบต่อเนื่อง | กำหนดวิธีบันทึกผลผลิตและตัดชิ้นส่วน |
| Action control | `MARC-MDACH` | CHAR 2 | ลำดับงานที่ทำกับ planned order เช่น ตรวจชิ้นส่วน แล้วพิมพ์ | รายการที่เลือกได้ตั้งใน customizing |
| SLoc MRP indicator | `MARD-DISKZ` | CHAR 1 | MRP นับสต็อกใน storage location นี้หรือไม่ | 1 ไม่นับ · 2 วางแผนแยกต่างหาก · ว่าง รวมกับ plant |
| Spec.proc.type SLoc | `MARD-LSOBS` | CHAR 2 | วิธีเติมของให้ storage location นี้ | ใช้เมื่อ SLoc MRP indicator เป็น 2 |
| Reorder Point (SLoc) | `MARD-LMINB` | QUAN 13,3 | สต็อกใน storage location นี้เหลือเท่านี้ให้เติม | ใช้เมื่อ SLoc MRP indicator เป็น 2 |
| Replenishment qty | `MARD-LBSTF` | QUAN 13,3 | จำนวนที่เติมให้ storage location นี้ต่อครั้ง | ใช้เมื่อ SLoc MRP indicator เป็น 2 |
| Fair share rule | `MARC-DPLFS` | CHAR 2 | ถ้าของไม่พอ จะแบ่งให้คลังปลายทางอย่างไร | A ตามสัดส่วนที่ขอ · B ให้ทุกที่ถึงเป้าเป็นเปอร์เซ็นต์ใกล้เคียงกัน ใช้กับการวางแผนกระจายสินค้า (DRP) |
| Push distribution | `MARC-DPLPU` | CHAR 1 | ถ้าของเหลือ จะส่งออกไปคลังปลายทางก่อนถูกขอหรือไม่ | ว่าง รอให้ขอ (pull) · P ผสม (pull/push) · X ส่งเลย (push) ใช้กับ DRP |
| Deployment horizon | `MARC-DPLHO` | DEC 3 | เอาของที่จะมีภายในกี่วันมาแบ่งให้คลังปลายทาง | ของที่จะมีหลังจากนั้นไม่เอามาแบ่ง ใช้กับ DRP |

::: s4 สองเรื่องที่ต่างใน S/4HANA
- MRP เลือก BOM จาก production version ที่ใช้ได้เท่านั้น [@help-3138697806] ช่อง Selection method จึงไม่มีผลแล้ว
- MRP วางแผนได้แค่ระดับ plant กับ MRP area [@help-3138698309] ฟิลด์ที่ขึ้นต้น `MARD` ในหัวข้อ MRP 4 จึงใช้กับ ECC เท่านั้น (บทที่ 8)
:::

## ค่าราย MRP area

ถ้าบริษัทเปิดใช้ MRP area (พื้นที่วางแผนที่เล็กกว่า plant เช่น storage location เดียว) วัสดุหนึ่งตัวมีค่า MRP แยกของแต่ละ area ได้ กรอกโดยกดปุ่ม MRP areas ในแท็บ MRP 1 แล้วสร้างข้อมูลของ area นั้น จะคัดลอกค่าจากระดับ plant มาแก้ก็ได้ [@help-6c7ac053] ค่าเก็บใน `MDMA` หนึ่งแถวต่อหนึ่ง area [@ds-mdma] วิธีใช้อยู่ในบทที่ 8

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| MRP area | `MDMA-BERID` | CHAR 10 | รหัสของพื้นที่วางแผน | เป็นคีย์คู่กับเลขวัสดุ ตัว plant เก็บที่ `MDMA-WERKS` |
| MRP group | `MDMA-DISGR` | CHAR 4 | กลุ่มวัสดุที่ใช้ค่าวางแผนชุดเดียวกัน | ใส่แล้ว MRP ของ area นี้ใช้ค่าส่วนใหญ่จากกลุ่มนี้ [@help-2b98b653] |
| MRP Type | `MDMA-DISMM` | CHAR 2 | วิธีวางแผนใน area นี้ | ต่างจากของ plant ได้ เช่น plant เป็น PD แต่ area เป็น VB |
| MRP Controller | `MDMA-DISPO` | CHAR 3 | ผู้วางแผนที่ดูแลวัสดุใน area นี้ | ใช้รหัสชุดเดียวกับระดับ plant |
| Reorder Point | `MDMA-MINBE` | QUAN 13,3 | จุดสั่งซื้อของ area นี้ | เทียบกับสต็อกใน area นี้เท่านั้น |
| Lot size | `MDMA-DISLS` | CHAR 2 | วิธีคิดว่าจะเสนอครั้งละเท่าไร | จำนวนต่ำสุด สูงสุด และคงที่ อยู่ที่ `MDMA-BSTMI`, `MDMA-BSTMA`, `MDMA-BSTFE` |
| Rounding value | `MDMA-BSTRF` | QUAN 13,3 | ปัดจำนวนขึ้นเป็นทวีคูณของค่านี้ | แบบหลายขั้นใช้ Rounding Profile `MDMA-RDPRF` |
| Maximum stock level | `MDMA-MABST` | QUAN 13,3 | เติมสต็อกให้ถึงระดับนี้ | ใช้เมื่อ Lot size เป็น HB |
| Special procurement | `MDMA-SOBSL` | CHAR 2 | วิธีจัดหาของมาเข้า area นี้ | เช่น โอนมาจาก plant ค่าที่เกี่ยวกับการแตก BOM เช่น phantom ไม่มีผลที่ระดับนี้ [@help-2b98b653] |
| Storage loc. for EP | `MDMA-LGFSB` | CHAR 4 | ที่เก็บที่รับของเข้า area นี้ | ต้องเป็น storage location ที่อยู่ใน area นี้ [@help-2b98b653] |
| Plnd Deliv. Time | `MDMA-PLIFZ` | DEC 3 | เวลาที่ใช้ส่งของมาถึง area นี้ | มีผลเมื่อ `MDMA-PLIFZX` (CHAR 1) เป็น X ถ้าว่าง ระบบใช้เวลาของ plant [@ds-mdma] |
| Safety Stock | `MDMA-EISBE` | QUAN 13,3 | สต็อกที่กันไว้ใน area นี้ | แยกจาก Safety Stock ของ plant |
| Coverage profile | `MDMA-RWPRO` | CHAR 3 | กติกาเผื่อสต็อกให้พอใช้กี่วัน | ใช้ profile ชุดเดียวกับระดับ plant |
| Deletion Indicator | `MDMA-LOEKZ` | CHAR 1 | เครื่องหมายขอลบข้อมูลของ area นี้ | ลบได้ตราบที่ยังไม่มีการลงรายการใน area นั้น [@help-6c7ac053] |

## Forecasting

ก่อนกรอกแท็บนี้ให้ใส่ Period Indicator ใน MRP 3 ส่วนผล forecast จะเข้าไปใน MRP หรือไม่ ขึ้นกับ MRP Type

MPOP เป็นโครงสร้างของหน้าจอ [@ds-mpop] เปิดใน SE16N ไม่ได้ ถ้าจะดูค่าจริง ให้เปิด `MAPR` เอาเลขจาก `MAPR-PNUM1` ไปค้นต่อใน `PROP` (บทที่ 22)

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Forecast model | `MPOP-PRMOD` | CHAR 1 | รูปแบบของยอดใช้ที่ใช้พยากรณ์ | D คงที่ · T แนวโน้ม · S ฤดูกาล · X แนวโน้มกับฤดูกาล · G ค่าเฉลี่ยเคลื่อนที่ · W ค่าเฉลี่ยเคลื่อนที่แบบให้น้ำหนัก · J ให้ระบบเลือก |
| Last forecast | `MPOP-PRDAT` | DATS 8 | วันที่รัน forecast ล่าสุด | ระบบเขียนให้ |
| RefMatl. consumption | `MARC-VRBMT` | CHAR 18 | ใช้ประวัติการใช้ของวัสดุตัวนี้แทน | ใส่ให้วัสดุใหม่ที่ยังไม่มีประวัติของตัวเอง |
| RefPlant consumption | `MARC-VRBWK` | CHAR 4 | plant ของวัสดุใน RefMatl. consumption | เว้นว่างคือ plant เดียวกัน |
| Date to | `MARC-VRBDT` | DATS 8 | ใช้ประวัติของวัสดุอื่นถึงวันไหน | หลังวันนี้ใช้ประวัติของวัสดุเอง |
| Multiplier | `MARC-VRBFK` | DEC 4,2 | เอาประวัติของวัสดุอื่นมาคูณเท่าไร | ใส่ 0.50 คือใช้ครึ่งเดียว |
| Hist. periods | `MPOP-PERAN` | DEC 3 | ใช้ประวัติย้อนหลังกี่งวด | ใส่มากไป ผลจะตามยอดใช้ที่เพิ่งเปลี่ยนไม่ทัน |
| Forecast periods | `MPOP-ANZPR` | DEC 3 | พยากรณ์ล่วงหน้ากี่งวด | MRP เห็นความต้องการล่วงหน้าเท่าจำนวนงวดนี้ |
| Initialization pds | `MPOP-PERIN` | DEC 3 | ใช้ประวัติกี่งวดคำนวณค่าเริ่มต้น | ใช้เมื่อช่อง Initialization เป็น X |
| Periods per season | `MPOP-PERIO` | DEC 3 | หนึ่งรอบฤดูกาลมีกี่งวด | ถ้าเก็บยอดรายเดือนและครบรอบทุกปี ใส่ 12 |
| Fixed periods | `MPOP-FIMON` | DEC 3 | ล็อกผล forecast กี่งวดแรก | รัน forecast ใหม่แล้วตัวเลขช่วงนี้ไม่เปลี่ยน |
| Initialization | `MPOP-KZINI` | CHAR 1 | ใครกำหนดค่าเริ่มต้นของแบบจำลอง | X ระบบคำนวณให้ · M คนกรอกเอง |
| Tracking limit | `MPOP-SIGGR` | DEC 5,3 | forecast คลาดเคลื่อนเกินเท่าไรให้ระบบเตือน | ถ้าเตือน แปลว่าควรเลือก Forecast model ใหม่ |
| Reset automatically | `MARC-AUTRU` | CHAR 1 | ให้ระบบเลือก Forecast model ใหม่เองเมื่อเกิน Tracking limit | X = ให้เลือกเอง |
| Correction factors | `MARC-KZKFK` | CHAR 1 | เอาตัวปรับรายงวดมาคูณผล forecast | X = ใช้ตัวปรับที่ตั้งใน customizing |
| Model selection | `MPOP-MODAW` | CHAR 1 | ให้ระบบตรวจหารูปแบบไหนในยอดใช้ | T แนวโน้ม · S ฤดูกาล · A ทั้งคู่ |
| Selection procedure | `MPOP-MODAV` | CHAR 1 | ให้ระบบเลือก Forecast model ด้วยวิธีไหน | 1 ทดสอบทางสถิติ (เร็วกว่า) · 2 ลองทุกแบบแล้วเอาตัวที่คลาดน้อยสุด |
| Param. optimization | `MPOP-KZPAR` | CHAR 1 | ให้ระบบหาค่า alpha และ beta ที่เหมาะให้ | X = ให้หา จะใช้เวลารันนานขึ้น |
| Optimization level | `MPOP-OPGRA` | CHAR 1 | ให้หาค่า alpha และ beta ละเอียดแค่ไหน | F ละเอียด · M กลาง · G หยาบ |
| Weighting group | `MPOP-GEWGR` | CHAR 2 | ชุดน้ำหนักที่ให้แต่ละงวด | ใช้เมื่อ Forecast model เป็น W |
| Alpha factor | `MPOP-ALPHA` | DEC 3,2 | ให้ค่าพื้นตามยอดใช้ล่าสุดเร็วแค่ไหน | ค่าสูงคือตามเดือนล่าสุดเร็ว เว้นว่างระบบใช้ 0.20 |
| Beta factor | `MPOP-BETA1` | DEC 3,2 | ให้แนวโน้มปรับตัวเร็วแค่ไหน | ใช้เมื่อ Forecast model เป็น T หรือ X เว้นว่างระบบใช้ 0.10 |
| Gamma factor | `MPOP-GAMMA` | DEC 3,2 | ให้ดัชนีฤดูกาลปรับตัวเร็วแค่ไหน | ใช้เมื่อ Forecast model เป็น S หรือ X เว้นว่างระบบใช้ 0.30 |
| Delta factor | `MPOP-DELTA` | DEC 3,2 | ให้ค่าความคลาดเคลื่อนเฉลี่ย (MAD) ปรับตัวเร็วแค่ไหน | มีผลกับ Tracking limit เว้นว่างระบบใช้ 0.30 |

## Work Scheduling และ PRT

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Production unit | `MARC-FRTME` | UNIT 3 | หน่วยที่ใช้ในใบสั่งผลิต | เว้นว่างคือใช้หน่วยฐาน |
| Prodn Supervisor | `MARC-FEVOR` | CHAR 3 | ผู้ควบคุมการผลิต | ใช้กรองรายการใบสั่งผลิต และช่วยระบบหา Prod.Sched.Profile |
| Prod.Sched.Profile | `MARC-SFCPF` | CHAR 6 | งานที่ให้ระบบทำเองตอนสร้างและปล่อยใบสั่งผลิต | เช่น ปล่อยใบสั่ง พิมพ์ หรือรับเข้าให้อัตโนมัติ ตั้งที่ `OPKP` |
| Unltd overdelivery | `MARC-UEETK` | CHAR 1 | รับของผลิตเกินได้ไม่จำกัด | X = ไม่ตรวจยอดเกิน |
| Overdely tolerance | `MARC-UEETO` | DEC 3,1 | รับของผลิตเกินได้กี่เปอร์เซ็นต์ | เป็นค่าตั้งต้นในใบสั่งผลิต |
| Underdely tolerance | `MARC-UNETO` | DEC 3,1 | รับของผลิตขาดได้กี่เปอร์เซ็นต์ | เป็นค่าตั้งต้นในใบสั่งผลิต |
| Setup time | `MARC-RUEZT` | DEC 5,2 | เวลาตั้งเครื่อง (วัน) | ใช้เมื่ออยากให้เวลาผลิตขึ้นกับจำนวน แทนช่อง In-house production |
| Interoperation | `MARC-TRANZ` | DEC 5,2 | เวลารอระหว่างขั้นตอนการผลิต (วัน) | ใช้คู่กับ Setup time และ Processing time |
| Processing time | `MARC-BEARZ` | DEC 5,2 | เวลาทำต่อจำนวนใน Base quantity (วัน) | ต้องกรอกคู่กับ Base quantity |
| Base quantity | `MARC-BASMG` | QUAN 13,3 | จำนวนที่ผลิตได้ในเวลาเท่า Processing time | ต้องกรอกคู่กับ Processing time |
| Matl Grouping | `MARC-MATGR` | CHAR 20 | กลุ่มวัสดุที่ตั้งเครื่องแบบเดียวกัน | ใช้ในตารางเวลาเปลี่ยนรุ่น (transition matrix) |
| Overall profile | `MARC-OCMPF` | CHAR 6 | กติกาเมื่อมีการแก้แบบหลังเปิดใบสั่งผลิตแล้ว | ใช้กับ order change management |
| Task list usage (PRT) | `MFHM-PLANV` | CHAR 3 | เครื่องมือนี้ใช้ในขั้นตอนงานชนิดไหนได้ | เฉพาะวัสดุ FHMI ค่าจริงอยู่ในตาราง `CRFH` |
| Control key (PRT) | `MFHM-STEUF` | CHAR 4 | เครื่องมือนี้ถูกนำไปคิดในงานไหนบ้าง เช่น จัดตาราง พิมพ์ | เฉพาะวัสดุ FHMI |
| Grouping key 1 (PRT) | `MFHM-FGRU1` | CHAR 4 | กลุ่มเครื่องมือ | ใช้ค้นหาเครื่องมือ |
| Load records (PRT) | `MFHM-KZKBL` | CHAR 1 | บันทึกความต้องการใช้เครื่องมือตอนจัดตารางผลิต | X = บันทึก |
| Quantity formula (PRT) | `MFHM-MGFORM` | CHAR 6 | สูตรคิดว่าต้องใช้เครื่องมือกี่ชิ้น | เป็นค่าตั้งต้นใน routing และใบสั่งผลิต |
| Usage value formula (PRT) | `MFHM-EWFORM` | CHAR 6 | สูตรคิดว่าใช้เครื่องมือไปมากแค่ไหน | เป็นค่าตั้งต้นใน routing และใบสั่งผลิต |
| Standard text key (PRT) | `MFHM-KTSCH` | CHAR 7 | ข้อความมาตรฐานของเครื่องมือ | เช่น วิธีใช้หรือข้อควรระวัง |

## Plant data / Storage 1

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Unit of issue | `MARC-AUSME` | UNIT 3 | หน่วยเบิก | เว้นว่างคือใช้หน่วยฐาน |
| Storage Bin | `MARD-LGPBE` | CHAR 10 | ชั้นวางหรือช่องเก็บ พิมพ์เป็นข้อความ | พิมพ์ออกในใบตรวจนับและใบเบิก เป็นคนละช่องกับ bin ของ WM |
| Picking Area | `MARD-LWMKB` | CHAR 3 | พื้นที่หยิบของใน lean WM (WM แบบย่อ) | ใช้จัดกลุ่มงานหยิบ |
| Temp. conditions | `MARA-TEMPB` | CHAR 2 | เงื่อนไขอุณหภูมิ | ตั้งที่ `OMS7` |
| Storage conditions | `MARA-RAUBE` | CHAR 2 | เงื่อนไขการเก็บ | ใช้หา storage location ที่หยิบของในใบส่งของได้ ตั้งที่ `OMS6` |
| Container reqmts | `MARA-BEHVO` | CHAR 2 | ภาชนะที่ต้องใช้ | ตั้งที่ `OMS8` |
| Haz. material number | `MARA-STOFF` | CHAR 18 | เลขวัตถุอันตราย | ต้องสร้างข้อมูลวัตถุอันตรายไว้ก่อน จึงจะเลือกได้ |
| CC phys. inv. ind. | `MARC-ABCIN` | CHAR 1 | กลุ่มที่บอกว่าต้องนับปีละกี่ครั้ง (cycle counting) | A ถึง D กลุ่ม A นับบ่อยที่สุด |
| CC fixed | `MARC-CCFIX` | CHAR 1 | ห้าม `MIBC` เปลี่ยน CC phys. inv. ind. ของวัสดุนี้ | X = ล็อก |
| Number of GR slips | `MARA-WESCH` | QUAN 13,3 | จำนวนของต่อใบรับหนึ่งใบ เช่น จำนวนต่อพาเลต | รับ 100 ใส่ 25 ได้ 4 ใบ เว้นว่างได้ใบเดียว [@help-1861bd53] |
| Label type | `MARA-ETIAR` | CHAR 2 | ชนิดฉลาก | ใช้คู่กับช่อง Label form |
| Label form | `MARA-ETIFO` | CHAR 2 | แบบฟอร์มฉลาก | พิมพ์ตอนรับของ |
| Appr.batch rec. req. | `MARA-XGCHP` | CHAR 1 | ต้องอนุมัติบันทึกการผลิตของ batch ก่อน จึงใช้ batch นั้นได้ | ใช้กับการผลิตแบบ process (PP-PI) |
| Max. storage period | `MARC-MAXLZ` | DEC 5 | เก็บได้นานที่สุดเท่าไร | ใช้ในรายงานเท่านั้น ระบบไม่ห้ามเบิก |
| Time unit | `MARC-LZEIH` | UNIT 3 | หน่วยเวลาของ Max. storage period | เช่น วัน หรือเดือน |
| Min. Rem. Shelf Life | `MARA-MHDRZ` | DEC 4 | ของต้องเหลืออายุอย่างน้อยเท่าไรในวันรับ | ถ้าเหลือน้อยกว่านี้ `MIGO` จะเตือนหรือไม่ให้รับ |
| Total shelf life | `MARA-MHDHB` | DEC 4 | อายุทั้งหมดนับจากวันผลิต | ใช้คำนวณวันหมดอายุ |
| Period Ind. for SLED | `MARA-IPRKZ` | CHAR 1 | หน่วยของ Min. Rem. Shelf Life และ Total shelf life | ว่าง วัน · 1 สัปดาห์ · 2 เดือน · 3 ปี |
| Rounding rule SLED | `MARA-RDMHD` | CHAR 1 | ปัดวันหมดอายุไปต้นงวดหรือปลายงวด | - ต้นงวด · + ปลายงวด · ว่าง ไม่ปัด |
| Storage percentage | `MARA-MHDLP` | DEC 3 | ของต้องเหลืออายุกี่เปอร์เซ็นต์ ตอนคลังกลางส่งไป plant อื่น | คิดจากช่อง Min. Rem. Shelf Life |
| Expiration Date | `MARA-SLED_BBD` | CHAR 1 | วันที่ที่กรอกตอนรับของเรียกว่าอะไร | B = Expiration Date · E = Shelf Life Expiration Date |

## Plant data / Storage 2

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Neg. stocks in plant | `MARC-XMCNG` | CHAR 1 | ยอมให้สต็อกของวัสดุนี้ติดลบ | ต้องเปิดที่ `OMJ1` ทั้งระดับ valuation area และ storage location ด้วย |
| Log. handling group | `MARC-LOGGR` | CHAR 4 | กลุ่มวัสดุที่ใช้แรงงานในคลังเท่า ๆ กัน | ใช้ประมาณแรงงาน |
| Distr. profile | `MARC-FPRFM` | CHAR 3 | วิธีกระจายของที่รับเข้ามาภายใน plant | ใช้กับธุรกิจกระจายสินค้า |
| Serial no. profile | `MARC-SERNP` | CHAR 4 | กติกาว่าต้องใส่ serial number ตอนไหน | ตั้งที่ `OIS2` |
| SerializLevel | `MARA-SERLV` | CHAR 1 | เลข serial ห้ามซ้ำในระดับไหน | ว่าง ห้ามซ้ำในวัสดุเดียวกัน · 1 ห้ามซ้ำทั้ง client |
| Profit Center | `MARC-PRCTR` | CHAR 10 | หน่วยงานที่รับผลกำไรของวัสดุนี้ (profit center) | ระบบใส่ให้ในเอกสารบัญชีของสต็อก |

## Warehouse Management 1 และ 2

แท็บนี้ขึ้นเมื่อ plant ผูกกับ warehouse number ของ WM [@ds-mlgn] ถ้าบริษัทใช้ EWM ข้อมูลราย warehouse เก็บอีกที่หนึ่ง (บทที่ 21)

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| WM unit | `MLGN-LVSME` | UNIT 3 | หน่วยที่ WM ใช้ | เว้นว่างคือใช้หน่วยฐาน |
| Capacity usage | `MLGN-MKAPV` | DEC 11,3 | ของหนึ่งหน่วยกินความจุของ bin เท่าไร | ใช้เมื่อ WM เปิดตรวจความจุ |
| Unit of cap. usage | `MLGN-BEZME` | UNIT 3 | หน่วยนับที่ใช้คิด Capacity usage | กรอกคู่กับ Capacity usage |
| Proposed UoM | `MLGN-VOMEM` | CHAR 1 | หน่วยที่ WM เสนอให้ตอนทำรายการ | เช่น หน่วยเบิก หรือหน่วยสั่งซื้อ |
| Picking storage type | `MLGN-PLKPT` | CHAR 3 | storage type ที่ใช้หยิบของ | ใช้วางแผนกำลังคนในคลังเท่านั้น ไม่มีผลกับ transfer order |
| Stock removal | `MLGN-LTKZA` | CHAR 3 | รหัสที่บอกว่าให้ไปหยิบจาก storage type ไหนก่อน | ลำดับตั้งใน customizing ของ WM |
| Stock placement | `MLGN-LTKZE` | CHAR 3 | รหัสที่บอกว่าให้เอาไปเก็บที่ storage type ไหนก่อน | ลำดับตั้งใน customizing ของ WM |
| Storage Section Ind. | `MLGN-LGBKZ` | CHAR 3 | โซนย่อยใน storage type ที่ให้เก็บ | เช่น โซนของที่เบิกบ่อย โซนของที่เบิกนาน ๆ ครั้ง |
| Bulk storage | `MLGN-BLOCK` | CHAR 2 | วิธีวางกองพื้น | ใช้กับ storage type แบบ bulk storage |
| Special movement | `MLGN-BSSKZ` | CHAR 1 | ให้วัสดุนี้ใช้เส้นทางพิเศษใน WM | WM จะเลือก movement type และจุดพัก (interim storage type) อีกชุดให้ |
| Message to IM | `MLGN-KZMBF` | CHAR 1 | ส่งยอดที่เปลี่ยนใน WM กลับไปสต็อกฝั่ง IM (inventory management) ทันที | ใช้เมื่อ WM แยกอยู่อีกระบบ (decentralized) |
| 2-step picking | `MLGN-L2SKR` | CHAR 1 | หยิบสองขั้น คือหยิบรวมก่อน แล้วค่อยแยกตามใบส่งของ | 2 = ใช้ · ว่าง = ไม่ใช้ |
| Allow addn to stock | `MLGN-KZZUL` | CHAR 1 | วางเพิ่มใน bin ที่มีวัสดุนี้อยู่แล้วได้ | X = ได้ |
| LE quantity 1 | `MLGN-LHMG1` | QUAN 13,3 | จำนวนต่อพาเลต แบบที่ 1 | มีสามแบบ ถึง `MLGN-LHMG3` หน่วยของแบบที่ 1 อยู่ที่ `MLGN-LHME1` |
| SUT 1 | `MLGN-LETY1` | CHAR 3 | ชนิดพาเลต (storage unit type) ของแบบที่ 1 | ใช้คู่กับ LE quantity 1 |
| Storage Bin (WM) | `MLGT-LGPLA` | CHAR 10 | bin ประจำของวัสดุ | ใช้กับ storage type แบบ fixed bin |
| Picking Area (WM) | `MLGT-KOBER` | CHAR 3 | พื้นที่หยิบใน storage type | ใช้แบ่งงานให้คนหยิบ |
| Maximum bin quantity | `MLGT-LPMAX` | QUAN 13,3 | วางใน bin ได้มากสุดเท่าไร | ใช้ตรวจว่า bin เต็ม และคิดจำนวนที่ต้องเติม |
| Minimum bin quantity | `MLGT-LPMIN` | QUAN 13,3 | ของใน bin เหลือต่ำกว่านี้ให้เติม | ใช้กับการเติม bin ประจำ (`LP21`) |
| Control quantity | `MLGT-MAMNG` | QUAN 13,3 | ถ้าหยิบเกินจำนวนนี้ ให้ไปหยิบที่ storage type อื่น | ใช้กับวิธีหยิบแบบแยกจำนวนมากกับน้อย (large/small quantities) |
| Replenishment qty (WM) | `MLGT-NSMNG` | QUAN 13,3 | เติม bin ครั้งละเท่าไร | โดยทั่วไปเท่ากับหนึ่งพาเลต |
| Rounding qty | `MLGT-RDMNG` | QUAN 13,3 | ปัดจำนวนหยิบลงเป็นทวีคูณของค่านี้ | ใช้กับวิธีหยิบแบบแยกจำนวนมากกับน้อย (large/small quantities) |

## WM Execution และ WM Packaging

สองแท็บนี้มีใน S/4HANA และใช้กับ EWM ทุกช่องเก็บใน MARA ค่าเดียวจึงใช้กับทุก warehouse [@help-6d2e8142; @help-4fc74416] ค่าที่ต่างกันราย warehouse อยู่ใน `/SCWM/MAT1` (บทที่ 21)

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| WH Material Group | `MARA-WHMATGR` | CHAR 4 | กลุ่มวัสดุที่คลังแบ่งเอง | ใช้ตั้งกติกาการเก็บและหยิบ เป็นคนละช่องกับ Material Group |
| WH Storage Condition | `MARA-WHSTC` | CHAR 2 | เงื่อนไขการเก็บของ EWM | เป็นคนละช่องกับ Storage conditions ของ IM (`MARA-RAUBE`) |
| Handling Indicator | `MARA-HNDLCODE` | CHAR 4 | วิธียกหรือจับของในคลัง | เช่น ของแตกง่ายที่ต้องเก็บโซนเฉพาะ |
| Serial No. Profile | `MARA-SERIAL` | CHAR 4 | กติกา serial number ของ EWM | IM ใช้อีกช่องหนึ่ง คือ `MARC-SERNP` |
| Quality Inspec. Grp | `MARA-QGRP` | CHAR 4 | กลุ่มวัสดุที่ตรวจคุณภาพแบบเดียวกันใน EWM | ใช้หากติกาการตรวจในคลัง |
| Quarant. Per. | `MARA-QQTIME` | QUAN 3 | ต้องกักของไว้นานเท่าไร | หน่วยเวลาอยู่ที่ `MARA-QQTIMEUOM` |
| Rel. for HS | `MARA-HAZMAT` | CHAR 1 | มีข้อมูลสารอันตราย | X = ระบบไปอ่านข้อมูลสารอันตรายก่อนเลือกที่เก็บ |
| Pilferable | `MARA-PILFERABLE` | CHAR 1 | ของที่ถูกหยิบฉวยง่าย | X = ควรเก็บในโซนที่ล็อกได้ |
| Standard HU Type | `MARA-HUTYP_DFLT` | CHAR 4 | ชนิด handling unit (หน่วยบรรจุ) ที่ใช้ถ้าไม่ระบุ | ใช้กับ handling unit ที่ใส่ของคละกันและไม่มี packing instruction |
| Handling Unit Type | `MARA-HUTYP` | CHAR 4 | ชนิด handling unit ของบรรจุภัณฑ์ตัวนี้ | EWM ใช้แทน storage unit type ของ WM |
| Varb. Tare Weight | `MARA-TARE_VAR` | CHAR 1 | น้ำหนักของบรรจุภัณฑ์เองไม่คงที่ | X = ถ้าน้ำหนักรวมเปลี่ยน ระบบปรับที่น้ำหนักบรรจุภัณฑ์ |
| Maximum Capacity | `MARA-MAXC` | DEC 15,3 | ความจุสูงสุดของบรรจุภัณฑ์ | ใช้ตรวจตอนแพ็ก |
| Overcapacity Toler. | `MARA-MAXC_TOL` | DEC 3,1 | ยอมให้เกิน Maximum Capacity กี่เปอร์เซ็นต์ | ใช้ตรวจตอนแพ็ก |
| Max. Pack. Length | `MARA-MAXL` | QUAN 15,3 | ใส่ของยาวได้มากสุดเท่าไร | ความกว้าง `MARA-MAXB` ความสูง `MARA-MAXH` หน่วย `MARA-MAXDIM_UOM` |

## Quality Management

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Insp. setup | `MARC-QMATV` | CHAR 1 | วัสดุนี้ตั้งวิธีตรวจคุณภาพไว้แล้ว | ระบบติ๊กให้ รายละเอียดอยู่ในตาราง `QMAT` |
| Inspection type | `QMAT-ART` | CHAR 8 | ชนิดการตรวจ | 01 ตรวจตอนรับของที่ซื้อ · 04 ตรวจตอนรับของที่ผลิต |
| Active (insp. type) | `QMAT-AKTIV` | CHAR 1 | เปิดใช้ชนิดการตรวจนี้ | ถ้าไม่ติ๊ก ระบบไม่สร้าง inspection lot (งานตรวจ) |
| Post to insp. stock (QM) | `QMAT-INSMK` | CHAR 1 | รับของเข้าเป็นสต็อกรอตรวจ (quality inspection) | ถ้าใช้ QM ให้ตั้งที่ช่องนี้ แทนช่องชื่อเดียวกันในแท็บ Purchasing |
| QM material auth. | `MARC-QMATA` | CHAR 6 | กลุ่มสิทธิ์ของงาน QM | ใช้กำหนดว่าใครทำงาน QM กับวัสดุนี้ได้ |
| Documentation reqd | `MARC-KZDKZ` | CHAR 1 | เก็บประวัติการแก้ผลตรวจ | X = ถ้าแก้ inspection lot หรือ usage decision ระบบจดไว้ว่าใครแก้อะไร |
| Inspection interval | `MARC-PRFRQ` | DEC 5 | ตรวจซ้ำทุกกี่วันระหว่างเก็บ | ระบบคิดวันตรวจครั้งถัดไปให้ตอนสร้าง batch |
| QM procurement active | `MARA-QMPUR` | CHAR 1 | ให้ QM ควบคุมการซื้อวัสดุนี้ มีผลทุก plant | ถ้าติ๊กแล้วต้องกรอกช่อง QM Control Key ด้วย |
| QM Control Key | `MARC-SSQSS` | CHAR 8 | เงื่อนไขคุณภาพที่ต้องผ่านก่อนซื้อหรือรับของ | เช่น ผู้ขายต้องได้รับอนุมัติ หรือต้องส่งใบรับรอง |
| Certificate type | `MARC-QZGTP` | CHAR 4 | ชนิดใบรับรองที่ผู้ขายต้องส่ง | ระบบถามตอนรับของ |
| Target QM system | `MARC-QSSYS` | CHAR 4 | ระบบคุณภาพที่ผู้ขายต้องมี | ผู้ขายที่ไม่ถึงเกณฑ์จะเปิด PO ไม่ได้ ส่วนใบขอราคา (RFQ) แค่เตือน |
| Catalog Profile | `MARA-RBNRM` | CHAR 9 | ชุดรหัสอาการเสียที่ให้เลือก | ระบบเสนอชุดนี้ตอนแจ้งปัญหาคุณภาพ (quality notification) ของวัสดุ [@help-256db653] |

## Accounting 1 และ 2

ตาราง `MBEW` ไม่มีฟิลด์ plant ให้ค้นด้วย Valuation area (`MBEW-BWKEY`) ซึ่งในระบบส่วนใหญ่ใช้รหัสเดียวกับ plant

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Valuation Category | `MBEW-BWTTY` | CHAR 1 | เกณฑ์ที่ใช้แยกราคา เมื่อวัสดุตัวเดียวมีหลายราคา (split valuation) | เว้นว่างคือใช้ราคาเดียว |
| Valuation Class | `MBEW-BKLAS` | CHAR 4 | กลุ่มที่บอกว่าสต็อกลงบัญชีไหน | `OBYC` ใช้หาบัญชีสต็อก |
| VC: Sales order stk | `MBEW-EKLAS` | CHAR 4 | Valuation Class ของสต็อกที่ผูกกับใบขาย | เว้นว่างคือใช้ค่าจากช่อง Valuation Class |
| Proj. stk val. class | `MBEW-QKLAS` | CHAR 4 | Valuation Class ของสต็อกที่ผูกกับโครงการ | เว้นว่างคือใช้ค่าจากช่อง Valuation Class |
| Price control | `MBEW-VPRSV` | CHAR 1 | ตีมูลค่าสต็อกด้วยราคาแบบไหน | S ราคามาตรฐาน · V ราคาเฉลี่ยถ่วงน้ำหนัก (moving average) |
| Price Unit | `MBEW-PEINH` | DEC 5 | ราคาที่กรอกเป็นราคาต่อกี่หน่วย | ใส่ผิดจาก 1 เป็น 1000 มูลค่าจะผิดไปพันเท่า |
| Moving price | `MBEW-VERPR` | CURR 11,2 | ราคาเฉลี่ยถ่วงน้ำหนัก | ถ้า Price control เป็น V ใช้ตีมูลค่าสต็อก ถ้าเป็น S มีไว้เทียบเท่านั้น |
| Standard price | `MBEW-STPRS` | CURR 11,2 | ราคามาตรฐาน | ถ้า Price control เป็น S ใช้ตีมูลค่าสต็อก เปลี่ยนด้วย `MR21` หรือ `CK24` |
| Current period | `MBEW-LFMON` | NUMC 2 | งวด (เดือน) ของแถวนี้ใน `MBEW` | แก้ไม่ได้ ปีอยู่ที่ `MBEW-LFGJA` |
| Total Stock | `MBEW-LBKUM` | QUAN 13,3 | จำนวนสต็อกที่มีมูลค่า | แก้ไม่ได้ ระบบคำนวณให้ |
| Total Value | `MBEW-SALK3` | CURR 13,2 | มูลค่าสต็อกรวม | แก้ไม่ได้ ระบบคำนวณให้ |
| Price determ. | `MBEW-MLAST` | CHAR 1 | วิธีหาราคาใน material ledger | 2 คิดราคาทีละรายการ · 3 คิดราคาจริงรายงวด (actual costing) |
| ML act. | `MBEW-MLMAA` | CHAR 1 | วัสดุนี้ใช้ material ledger | S/4HANA เปิดเสมอ ปิดไม่ได้ · 1605 แล้วแต่บริษัทเปิดใช้ |
| Future price | `MBEW-ZKPRS` | CURR 11,2 | ราคาที่จะเปลี่ยนไปใช้ | มีผลเมื่อ release ด้วย `CKME` บางบริษัทตั้งให้ระบบ release เอง |
| Valid from | `MBEW-ZKDAT` | DATS 8 | วันที่ Future price เริ่มใช้ได้ | กรอกคู่กับ Future price |
| Previous price | `MBEW-STPRV` | CURR 11,2 | ราคาก่อนเปลี่ยนครั้งล่าสุด | ระบบเขียนให้ตอนเปลี่ยนราคา |
| Last price change | `MBEW-LAEPR` | DATS 8 | วันที่เปลี่ยนราคาล่าสุด | ระบบเขียนให้ |
| Tax price 1 | `MBEW-BWPRS` | CURR 11,2 | ราคาที่ใช้ปิดงบตามกฎหมายภาษี ระดับที่ 1 | ระดับที่ 2 `MBEW-BWPS1` ระดับที่ 3 `MBEW-VJBWS` |
| Commercial price 1 | `MBEW-BWPRH` | CURR 11,2 | ราคาที่ใช้ปิดงบตามหลักบัญชี ระดับที่ 1 | ระดับที่ 2 `MBEW-BWPH1` ระดับที่ 3 `MBEW-VJBWH` |
| Price unit (Accounting 2) | `MBEW-BWPEI` | DEC 5 | Tax price และ Commercial price เป็นราคาต่อกี่หน่วย | เป็นคนละช่องกับ Price Unit ใน Accounting 1 |
| Devaluation ind. | `MBEW-ABWKZ` | NUMC 2 | นับว่าวัสดุเคลื่อนไหวช้าต่อเนื่องมากี่รอบ | `MRN2` บวก 1 ทุกครั้งที่ยังช้า และตั้งกลับเป็น 0 เมื่อกลับมาเคลื่อนไหวปกติ |
| LIFO/FIFO-relevant | `MBEW-XLIFO` | CHAR 1 | ให้ตีราคาวัสดุนี้แบบ LIFO หรือ FIFO | X = ให้ตี |
| LIFO pool | `MBEW-MYPOL` | CHAR 4 | กลุ่มวัสดุที่ตีราคาแบบ LIFO ร่วมกัน | กรอกเมื่อติ๊กช่อง LIFO/FIFO-relevant |

## Costing 1 และ 2

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Do Not Cost | `MARC-NCOST` | CHAR 1 | ไม่ต้องคำนวณต้นทุนวัสดุนี้ | X = `CK11N` ข้ามวัสดุนี้ |
| With Qty Structure | `MBEW-EKALR` | CHAR 1 | คำนวณต้นทุนจาก BOM และ routing | ให้ติ๊กทุกตัวที่ปกติคิดต้นทุนด้วยวิธีนี้ รวมถึงวัตถุดิบ จะรันเร็วขึ้น |
| Material origin | `MBEW-HKMAT` | CHAR 1 | เก็บเลขวัสดุไว้ในรายการต้นทุนด้วย | ติ๊กแล้วรายงานใบสั่งผลิตแยกต้นทุนรายวัสดุได้ |
| Origin group | `MBEW-HRKFT` | CHAR 4 | แยกต้นทุนวัสดุใน cost element เดียวกันออกเป็นกลุ่มย่อย | ใช้คิดค่าโสหุ้ย (overhead) คนละอัตรา |
| Overhead Group | `MBEW-KOSGR` | CHAR 10 | กลุ่มวัสดุที่คิดค่าโสหุ้ยอัตราเดียวกัน | ใช้ใน costing sheet (สูตรคิดค่าโสหุ้ย) |
| Variance Key | `MARC-AWSLS` | CHAR 6 | วิธีแยกผลต่างระหว่างต้นทุนจริงกับมาตรฐาน | ถ้าเว้นว่าง คำนวณผลต่าง (variance) ของใบสั่งผลิตไม่ได้ |
| Costing Lot Size | `MARC-LOSGR` | QUAN 13,3 | คิดต้นทุนจากการผลิตครั้งละกี่หน่วย | ใส่น้อยไป ค่าตั้งเครื่องต่อชิ้นจะสูงเกินจริง |
| SpecProcurem Costing | `MARC-SOBSK` | CHAR 2 | วิธีจัดหาที่ใช้ตอนคิดต้นทุนอย่างเดียว | เว้นว่างคือใช้ค่าจาก Special procurement ใน MRP 2 |
| BOM Usage | `MARC-STLAN` | CHAR 1 | คิดต้นทุนจาก BOM ชนิดไหน | 1 = BOM สำหรับการผลิต |
| Alternative BOM | `MARC-STLAL` | CHAR 2 | คิดต้นทุนจาก BOM ทางเลือกที่เท่าไร | โดยทั่วไปใช้ 01 |
| Group | `MARC-PLNNR` | CHAR 8 | กลุ่มของ routing ที่ใช้คิดต้นทุน | กรอกคู่กับ Group Counter |
| Group Counter | `MARC-APLAL` | CHAR 2 | routing ลำดับที่เท่าไรในกลุ่ม | โดยทั่วไปใช้ 01 |
| Task List Type | `MARC-PLNTY` | CHAR 1 | ชนิดของขั้นตอนการผลิต (task list) | N = routing |
| Production Version | `MARC-FVIDK` | CHAR 4 | production version ที่ใช้คิดต้นทุน | ใส่แล้วระบบใช้ BOM กับ routing ของ version นี้ |
| Fixed price | `MARC-FXPRU` | CHAR 1 | ให้ co-product ใช้ราคาคงที่ตอนคิดต้นทุน | X = ใช้ราคาคงที่ |
| Planned price 1 | `MBEW-ZPLP1` | CURR 11,2 | ราคาวางแผนที่คนกรอก ช่องที่ 1 | ช่องที่ 2 และ 3 คือ `MBEW-ZPLP2`, `MBEW-ZPLP3` |
| Planned price date 1 | `MBEW-ZPLD1` | DATS 8 | วันที่ Planned price 1 เริ่มใช้ | ช่องที่ 2 และ 3 คือ `MBEW-ZPLD2`, `MBEW-ZPLD3` |
| Planned price (future) | `MBEW-ZPLPR` | CURR 11,2 | ต้นทุนที่คำนวณแล้วและ mark ไว้ รอใช้งวดหน้า | พอ release ระบบย้ายไปช่อง Planned price (current) งวดอยู่ที่ `MBEW-PPRDZ` ปีอยู่ที่ `MBEW-PDATZ` |
| Planned price (current) | `MBEW-LPLPR` | CURR 11,2 | ต้นทุนที่ release แล้ว ใช้อยู่ตอนนี้ | `CK24` เขียนให้ |
| Planned price (previous) | `MBEW-VPLPR` | CURR 11,2 | ต้นทุนที่ใช้ก่อนหน้านี้ | ระบบย้ายมาจากช่อง Planned price (current) |

## ข้อมูลหลักของ batch

ช่องกลุ่มนี้ไม่ได้อยู่ใน MM01 แต่ละ batch มีข้อมูลหลักของตัวเอง สร้างให้ตอนรับของหรือสร้างเองที่ `MSC1N` แก้ที่ `MSC2N` และดูที่ `MSC3N` ชื่อช่องในตารางนี้ตรงกับจอ `MSC2N` ในบทที่ 21

ตาราง `MCH1` เก็บหนึ่งแถวต่อวัสดุกับ batch ใช้เมื่อเลข batch ห้ามซ้ำที่ระดับวัสดุหรือทั้ง client ส่วน `MCHA` มี plant เป็นคีย์เพิ่ม ใช้เมื่อเลข batch ห้ามซ้ำแค่ใน plant ชื่อฟิลด์ในสองตารางเหมือนกันเกือบหมด ถ้าบริษัทคุมที่ระดับ plant ให้เปลี่ยนคำหน้าขีดเป็น `MCHA` [@ds-mch1; @ds-mcha]

| ช่องบนจอ | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Batch | `MCH1-CHARG` | CHAR 10 | เลข batch | เป็นคีย์คู่กับเลขวัสดุ `MCHA` เพิ่ม `MCHA-WERKS` |
| Date of Manufacture | `MCH1-HSDAT` | DATS 8 | วันที่ผลิต | ถ้าระบบตรวจวันหมดอายุ ต้องใส่วันผลิตหรือวันหมดอายุตอนรับของ [@help-c763bd53] |
| SLED/BBD | `MCH1-VFDAT` | DATS 8 | วันหมดอายุ หรือวันที่ควรใช้ก่อน | `MB5M` และการเลือก batch ที่หมดอายุก่อนอ่านค่านี้ |
| Available from | `MCH1-VERAB` | DATS 8 | วันที่ batch นี้เริ่มใช้ได้ | เว้นว่างได้ |
| Next Inspection | `MCH1-QNDAT` | DATS 8 | วันที่ต้องตรวจคุณภาพซ้ำ | ใช้กับวัสดุที่ตรวจซ้ำเป็นรอบใน QM |
| Batch Restricted | `MCH1-ZUSTD` | CHAR 1 | batch นี้ใช้ได้แบบมีข้อจำกัด | X = restricted ยอดของ batch ย้ายไปช่อง restricted-use ทุก storage location |
| Last status change | `MCH1-ZAEDT` | DATS 8 | วันที่เปลี่ยนสถานะครั้งล่าสุด | ระบบเขียนให้ |
| Vendor | `MCH1-LIFNR` | CHAR 10 | ผู้ขายที่ส่งล็อตนี้ | ใช้คู่กับ Vendor Batch ตอนไล่ย้อน |
| Vendor Batch | `MCH1-LICHA` | CHAR 15 | เลขล็อตของผู้ขาย เช่น เลข heat ของเหล็ก | ใช้ไล่กลับไปหาผู้ขายเมื่อของมีปัญหา |
| Last Goods Receipt | `MCH1-LWEDT` | DATS 8 | วันที่รับของเข้า batch นี้ครั้งล่าสุด | ระบบเขียนให้ |
| Country of Origin | `MCH1-HERKL` | CHAR 3 | ประเทศที่ผลิต | เลือกจากรายชื่อประเทศใน `T005` |
| Valuation type | `MCHA-BWTAR` | CHAR 10 | ราคาที่ batch นี้ใช้ เมื่อวัสดุมีหลายราคา | มีเฉพาะใน `MCHA` |
| Created on | `MCH1-ERSDA` | DATS 8 | วันที่สร้าง batch | คนสร้างอยู่ที่ `MCH1-ERNAM` |
| Deletion flag | `MCH1-LVORM` | CHAR 1 | เครื่องหมายขอลบของ batch | ใน `MCHA` คือขอลบเฉพาะ plant นั้น |

ยอดคงเหลือของแต่ละ batch ไม่ได้อยู่ในสองตารางนี้ แต่อยู่ที่ `MCHB` ซึ่งแยกตาม storage location (บทที่ 21)

## ช่องที่ระบบเขียนเอง

ช่องกลุ่มนี้กรอกใน MM01 หรือ MM02 ไม่ได้ ระบบเขียนให้ตอนบันทึกหรือตอนของเคลื่อนไหว จะเจอบ่อยเวลาเปิดตารางหรือทำรายงาน

| ชื่อช่อง | ฟิลด์ | ชนิดและความยาว | ความหมาย | ผลหรือค่าที่ใช้ |
|---|---|---|---|---|
| Created on | `MARA-ERSDA` | DATS 8 | วันที่สร้างวัสดุ | ใช้หาวัสดุที่สร้างใหม่ในแต่ละเดือน |
| Created by | `MARA-ERNAM` | CHAR 12 | คนที่สร้างวัสดุ | เก็บเป็น user ID |
| Last change | `MARA-LAEDA` | DATS 8 | วันที่แก้ล่าสุด | ไม่บอกว่าแก้ช่องไหน ให้ดูที่ `MM04` |
| Changed by | `MARA-AENAM` | CHAR 12 | คนแก้ล่าสุด | เก็บเป็น user ID ประวัติรายช่องอยู่ใน `MM04` |
| Complete status | `MARA-VPSTA` | CHAR 15 | วัสดุนี้มี view อะไรแล้วบ้าง รวมทุก plant | เก็บเป็นตัวอักษรหนึ่งตัวต่อหนึ่ง view ดูรหัสในบทที่ 5 [@help-b414c453] |
| Maintenance status | `MARA-PSTAT` | CHAR 15 | วัสดุนี้มี view ระดับบริษัทอะไรแล้วบ้าง | ของแต่ละ plant อยู่ที่ `MARC-PSTAT` |
| DF at client level | `MARA-LVORM` | CHAR 1 | deletion flag (เครื่องหมายขอลบ) ของทั้งบริษัท | ตั้งด้วย `MM06` ฟิลด์ชื่อเดียวกันใน `MARC`, `MARD`, `MVKE`, `MBEW` คือระดับย่อย |
| Low-level code | `MARA-DISST` | CHAR 3 | ชั้นที่ลึกที่สุดที่วัสดุนี้อยู่ใน BOM (low-level code) | MRP ใช้เรียงว่าต้องวางแผนตัวไหนก่อน |
| Unrestricted | `MARD-LABST` | QUAN 13,3 | สต็อกที่ใช้ได้เลย | เก็บเป็นหน่วยฐาน S/4HANA คำนวณให้ตอนเปิดดู (บทที่ 22) |
| In quality insp. | `MARD-INSME` | QUAN 13,3 | สต็อกรอตรวจคุณภาพ | เก็บเป็นหน่วยฐาน |
| Blocked | `MARD-SPEME` | QUAN 13,3 | สต็อกที่ถูกบล็อกไว้ ห้ามใช้ | เก็บเป็นหน่วยฐาน |
| Restricted-Use Stock | `MARD-EINME` | QUAN 13,3 | สต็อกของ batch ที่ใช้ได้แบบมีข้อจำกัด (restricted) | ปกติ MRP นับเป็นของใช้ได้ |
| Returns | `MARD-RETME` | QUAN 13,3 | ของที่ลูกค้าคืนมา รอตรวจ | ยังไม่นับมูลค่า |
| Stock in transfer (SLoc) | `MARD-UMLME` | QUAN 13,3 | ของระหว่างโอนข้าม storage location ใน plant เดียวกัน | นับไว้ที่ storage location ฝั่งรับ |
| Stock in transfer (plant) | `MARC-UMLMC` | QUAN 13,3 | ของระหว่างโอนข้าม plant | เก็บระดับ plant ไม่บอก storage location |
| Stock in transit | `MARC-TRAME` | QUAN 13,3 | ของระหว่างทางจาก stock transport order (STO) | เก็บระดับ plant ไม่บอก storage location |
| Current period (stock) | `MARD-LFMON` | NUMC 2 | งวด (เดือน) ของแถวนี้ใน `MARD` | ปีอยู่ที่ `MARD-LFGJA` |
