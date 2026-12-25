# ตารางและความสัมพันธ์

บทนี้สำหรับคนที่ต้องดึงข้อมูลออกมาตอบคำถามเอง ทั้ง key user ที่ใช้ `SE16N` และคนเขียนรายงาน เป้าหมายคือรู้ว่าคำถามหนึ่งต้องเปิดตารางไหน ต่อด้วยฟิลด์อะไร และตัวเลขแบบไหนที่อ่านแล้วเชื่อไม่ได้

รายชื่อฟิลด์ทีละช่องอยู่ภาคผนวก B ที่นี่ดูระดับตาราง

## ครอบครัวหลักเจ็ดตาราง

วัสดุหนึ่งตัวไม่ได้เป็นแถวเดียว แต่เป็นชุดของแถวที่กระจายตามระดับองค์กร [@help-3363506132] ทุกตารางขึ้นต้นคีย์ด้วย MATNR แล้วตามด้วยรหัสของระดับนั้น

```flow
caption: ตารางหลัก บรรทัดสีน้ำเงินคือคีย์ จะไปถึงราคาต้องแปลง plant เป็น valuation area ที่ T001W ก่อน (MARM อยู่รูปถัดไป)
colW: 170
gapX: 84
gapY: 34
nodes:
  - {id: mara, at: [0, 1], t: MARA, s: "ทั่วไป หนึ่งแถวต่อวัสดุ", k: table, fields: ["*MATNR Material", "MTART Material type", "MATKL Material group", "MEINS Base unit"]}
  - {id: makt, at: [1, 0], t: MAKT, s: "คำอธิบาย", k: table, fields: ["*MATNR", "*SPRAS Language", "MAKTX Description"]}
  - {id: mvke, at: [1, 1], t: MVKE, s: "ต่อช่องทางขาย", k: table, fields: ["*MATNR", "*VKORG Sales org.", "*VTWEG Distr. chan.", "MTPOS Item cat. grp"]}
  - {id: marc, at: [1, 2], t: MARC, s: "ต่อ plant", k: table, fields: ["*MATNR", "*WERKS Plant", "EKGRP Purch. group", "DISMM MRP type"]}
  - {id: mard, at: [2, 2], t: MARD, s: "ต่อที่เก็บ", k: table, fields: ["*MATNR", "*WERKS", "*LGORT Stor. loc.", "LABST Unrestricted"]}
  - {id: t001w, at: [2, 3], t: T001W, s: "ทะเบียน plant", k: ext, fields: ["*WERKS Plant", "BWKEY Valuation area"]}
  - {id: mbew, at: [3, 3], t: MBEW, s: "ราคาและมูลค่า", k: table, fields: ["*MATNR", "*BWKEY Val. area", "*BWTAR Val. type", "BKLAS Val. class", "VPRSV Price control"]}
edges:
  - [mara, makt, "1 : N", {o: t, i: l}]
  - [mara, mvke, "1 : N"]
  - [mara, marc, "1 : N", {o: b, i: l}]
  - [marc, mard, "1 : N"]
  - [marc, t001w, WERKS, {o: b, i: l}]
  - [t001w, mbew, BWKEY]
```

| ตาราง | คีย์ | เก็บอะไร | รหัส view | แถวเกิดเมื่อ | จำนวนแถวโดยคร่าว |
|---|---|---|---|---|---|
| `MARA` | MATNR | ข้อมูลที่ใช้ร่วมกันทั้งบริษัท | K, C และบางช่องของ E, V, L, Q | สร้างวัสดุ | เท่าจำนวนวัสดุ |
| `MAKT` | MATNR, SPRAS | คำอธิบายต่อภาษา | K | กรอกคำอธิบายภาษานั้น | วัสดุ x ภาษา |
| `MARC` | MATNR, WERKS | จัดซื้อ MRP คลัง คุณภาพ ราย plant | E, D, P, A, L, Q, V, B, G | เปิด view ระดับ plant ตัวแรก | วัสดุ x plant ที่ใช้ |
| `MARD` | MATNR, WERKS, LGORT | ที่เก็บ ช่องเก็บ และยอดสต็อก | L, D | ใส่ SLoc ตอนเปิด view, ใช้ `MMSC` หรือรับของครั้งแรก ถ้าเปิดให้สร้างอัตโนมัติทั้งที่ plant และ movement type [@help-f362bd53] | วัสดุ x SLoc ที่ใช้ |
| `MVKE` | MATNR, VKORG, VTWEG | ข้อมูลขาย | V | เปิด Sales view | วัสดุที่ขาย x ช่องทาง |
| `MBEW` | MATNR, BWKEY, BWTAR | วิธีคุมราคา ราคา จำนวนและมูลค่ารวม | B, G | เปิด Accounting หรือ Costing view | วัสดุที่คุมมูลค่า x plant |
| `MARM` | MATNR, MEINH | หน่วยทางเลือกและตัวคูณ | K | กรอก Units of measure หรือใส่ Order Unit ที่ยังไม่มีตัวคูณ | วัสดุ x หน่วย |

จำนวนแถวไว้ประมาณก่อนกดดึงข้อมูล ตัวอย่าง FG-CABINET-001 อยู่ plant 1000 กับ 1100 มีที่เก็บ FG01 ทั้งสองแห่ง ขายช่องทางเดียว มีคำอธิบายสองภาษา และมีหน่วยพาเลตเพิ่ม รวมแล้วเกิด MARA 1, MAKT 2, MARC 2, MARD 2, MVKE 1, MBEW 2, MARM 2 เท่ากับ 12 แถว วัสดุ 20,000 ตัวแบบนี้คือราว 240,000 แถว ยังเล็กมากเมื่อเทียบกับเอกสารเคลื่อนไหว

::: warn MARM มีแถวของหน่วยฐานเสมอ
FG-CABINET-001 มีแถว PC ใน `MARM` ที่ตัวคูณเป็น 1 ต่อ 1 ถ้าต่อ MARA กับ MARM โดยไม่กรองหน่วย รายงานจะได้สองบรรทัดต่อวัสดุ และยอดรวมเพิ่มเป็นสองเท่า
:::

## ตารางบริวาร

กลุ่มนี้เกิดเมื่อใช้ฟังก์ชันนั้นจริง ไม่มีแถวไม่ได้แปลว่าผิด

```flow
caption: ตารางที่ห้อยกับ MARA และ MARC บาร์โค้ดผูกกับหน่วย ไม่ได้ผูกกับวัสดุตรง ๆ
colW: 190
gapX: 96
nodes:
  - {id: mara, at: [0, 1], t: MARA, s: "ทั้งบริษัท", k: table, fields: ["*MATNR"]}
  - {id: marm, at: [1, 0], t: MARM, s: "หน่วยทางเลือก", k: table, fields: ["*MATNR", "*MEINH Unit", "UMREZ / UMREN"]}
  - {id: mean, at: [2, 0], t: MEAN, s: "บาร์โค้ดหลายตัว", k: table, fields: ["*MATNR, MEINH", "*LFNUM No.", "EAN11 EAN/UPC"]}
  - {id: mlan, at: [1, 1], t: MLAN, s: "ภาษี", k: table, fields: ["*MATNR", "*ALAND Country", "TAXM1 Tax class. mat."]}
  - {id: mlgn, at: [1, 2], t: MLGN, s: "ต่อ warehouse", k: table, fields: ["*MATNR", "*LGNUM Whse no."]}
  - {id: mlgt, at: [2, 2], t: MLGT, s: "ต่อ storage type", k: table, fields: ["*MATNR, LGNUM", "*LGTYP Stor. type"]}
  - {id: marc, at: [0, 3], t: MARC, s: "ต่อ plant", k: table, fields: ["*MATNR", "*WERKS"]}
  - {id: mkal, at: [1, 3], t: MKAL, s: "Production version", k: table, fields: ["*MATNR, WERKS", "*VERID Version"]}
  - {id: mapr, at: [1, 4], t: MAPR, s: "ตัวชี้ forecast", k: table, fields: ["*MATNR, WERKS", "PNUM1 Pointer"]}
  - {id: prop, at: [2, 4], t: PROP, s: "ค่า forecast", k: table, fields: ["*PNUM1 Pointer", "*HSNUM, VERSP", "PRMOD Model"]}
edges:
  - [mara, marm, "1 : N", {o: t, i: l}]
  - [marm, mean, "1 : N"]
  - [mara, mlan, "1 : N"]
  - [mara, mlgn, "1 : N", {o: b, i: l}]
  - [mlgn, mlgt, "1 : N"]
  - [marc, mkal, "1 : N"]
  - [marc, mapr, "1 : 1", {o: b, i: l}]
  - [mapr, prop, PNUM1]
```

| ตาราง | คีย์ต่อจาก MATNR | ใช้ทำอะไร |
|---|---|---|
| `MLEA` | MEINH, LIFNR, LFNUM | บาร์โค้ดที่ผู้ขายแต่ละรายพิมพ์มา |
| `MAEX` | ALAND, GEGRU | รหัสควบคุมการส่งออกต่อประเทศ |
| `MAPE` | WERKS, GZOLX | สิทธิ์ภาษีพิเศษต่อเขต |
| `QMAT` | WERKS, ART | ชนิดการตรวจที่เปิดใช้ต่อ plant |
| `MDMA` | BERID | ค่า MRP แยกตาม MRP area ทับค่าใน MARC |
| `MVER` | WERKS, GJAHR, PERKZ, ZAHLR | ยอดใช้รายงวด หนึ่งแถวเก็บ 13 งวด |
| `MCH1`, `MCHA` | CHARG หรือ WERKS, CHARG | ข้อมูล batch ใช้ MCH1 เมื่อคุม batch ระดับวัสดุขึ้นไป (บทที่ 21) |
| `CKMLHD` | ใช้ KALNR เป็นคีย์แทน | หัวของ material ledger ต่อด้วย `MBEW-KALN1` |

::: note MPOP, MPGD และ MFHM เปิดด้วย SE16N ไม่ได้
กด F1 ที่ช่องในแท็บ Forecasting จะเห็นชื่อ `MPOP-PRMOD` แต่ `MPOP` เป็นโครงสร้างของหน้าจอ ไม่ใช่ตาราง [@ds-mpop] ข้อมูลจริงอยู่ใน `PROP` ซึ่งต้องหาเลขชี้ `MAPR-PNUM1` ก่อน [@ds-mapr] ช่อง Planning material (`MPGD-PRGRP`) เป็นแบบเดียวกัน ของจริงอยู่ใน `PGMI` ส่วนเครื่องมือ (`MFHM`) อยู่ใน `CRFH` และผูกกับวัสดุผ่าน `CRVM_A`
:::

ผัง classification (KSSK, AUSP, CABN) อยู่บทที่ 6

## ตารางที่ไม่ได้ผูกด้วย MATNR ตรง ๆ

ประวัติการแก้ ข้อความยาว และ class ใช้ตารางกลางร่วมกับ object อื่นทั้งระบบ เลขวัสดุจึงถูกเก็บเป็นข้อความในช่องชื่ออื่น

```flow
caption: สามเรื่องที่ต้องหาเลขวัสดุในช่องที่ไม่ได้ชื่อ MATNR
colW: 210
gapX: 90
nodes:
  - {id: mara, at: [0, 1], t: MARA, s: "RM-STEEL-001", k: table, fields: ["*MATNR"]}
  - {id: cdhdr, at: [1, 0], t: CDHDR, s: "หัวการแก้ ใคร เมื่อไร", k: table, fields: ["*OBJECTCLAS = MATERIAL", "*OBJECTID = MATNR", "*CHANGENR Doc. no."]}
  - {id: cdpos, at: [2, 0], t: CDPOS, s: "ช่องไหน จากอะไรเป็นอะไร", k: table, fields: ["*OBJECTCLAS, OBJECTID", "*CHANGENR", "*TABNAME เช่น MARC", "*TABKEY client+MATNR+WERKS", "*FNAME เช่น DISMM", "VALUE_OLD / VALUE_NEW"]}
  - {id: stxh, at: [1, 1], t: STXH, s: "หัวข้อความ", k: table, fields: ["*TDOBJECT MATERIAL, MVKE", "*TDNAME = MATNR ...", "*TDID เช่น BEST, GRUN", "*TDSPRAS Language"]}
  - {id: stxl, at: [2, 1], t: STXL, s: "เนื้อความ ถูกบีบอัด", k: table, fields: ["*คีย์เดียวกับ STXH", "*RELID, SRTF2", "CLUSTD ข้อมูลดิบ"]}
  - {id: kssk, at: [1, 2], t: KSSK, s: "วัสดุอยู่ class ไหน", k: table, fields: ["*OBJEK = MATNR", "*KLART 001, 023", "*CLINT Class"]}
  - {id: ausp, at: [2, 2], t: AUSP, s: "ค่าของ characteristic", k: table, fields: ["*OBJEK, KLART", "*ATINN Charact.", "ATWRT Value"]}
edges:
  - [mara, cdhdr, OBJECTID, {o: t, i: l}]
  - [cdhdr, cdpos, "1 : N"]
  - [mara, stxh, TDNAME]
  - [stxh, stxl, "1 : N"]
  - [mara, kssk, OBJEK, {o: b, i: l}]
  - [kssk, ausp, "OBJEK KLART"]
```

::: warn เลขวัสดุที่เป็นตัวเลขล้วนต้องเติมศูนย์เอง
ช่อง `CDHDR-OBJECTID`, `STXH-TDNAME` และ `KSSK-OBJEK` เป็นช่องข้อความทั่วไป `SE16N` จึงไม่เติมศูนย์ข้างหน้าให้เหมือนช่อง MATNR วัสดุ 1234 ต้องพิมพ์ให้ครบ 18 หลักเป็น 000000000000001234 ไม่อย่างนั้นจะไม่เจอแถวทั้งที่มีข้อมูล เลขที่มีตัวอักษรอย่าง RM-STEEL-001 พิมพ์ตามปกติ
:::

**ประวัติการแก้** ทุกการแก้ปกติถูกเก็บให้เอง การแก้ในครั้งเดียวกันรวมเป็นใบเดียว และบอกค่าก่อนกับหลัง [@help-4715c453] ถ้าจะค้นใน `CDPOS` ให้ใส่ OBJECTCLAS กับ OBJECTID เสมอ ใส่แค่ TABNAME ระบบต้องไล่ทั้งตารางซึ่งเป็นตารางที่ใหญ่ที่สุดตัวหนึ่งของระบบ `CDPOS-TABKEY` บอกว่าเป็นแถวไหน เช่น client 100 ตามด้วยเลขวัสดุที่เติมช่องว่างจนเต็มความยาว แล้วจึงเป็น plant 1000 ส่วน `CDPOS-FNAME` บอกว่าช่องไหน ใน ECC `CDPOS` เป็น cluster table [@ds-cdpos] เอาไป join ใน `SQVI` หรือ ABAP SQL ไม่ได้ ต้องหาเลข CHANGENR จาก `CDHDR` ก่อนแล้วค่อยไปค้น คนทั่วไปใช้ `MM04` ง่ายกว่า (บทที่ 13)

**ข้อความยาว** `STXH` บอกได้แค่ว่ามีข้อความ ใครแก้ เมื่อไร เนื้อความใน `STXL` อ่านด้วยตาไม่ได้ ต้องใช้ READ_TEXT ข้อความพื้นฐานและ PO text ใช้ object MATERIAL ข้อความขายใช้ MVKE และข้อความ MRP ใช้ MDTXT [@help-6a317abf] TDNAME ของข้อความขายคือเลขวัสดุที่เติมช่องว่างจนเต็มความยาว ต่อด้วย Sales Org และ Distr. Channel ก่อนเขียนโค้ดให้เปิดแถวจริงใน `STXH` ดูว่าระบบของคุณเว้นกี่ตัว รายการ text ID ทั้งหมดอยู่บทที่ 6 โค้ดอยู่บทที่ 24

ใช้ `STXH` ตอบคำถามอย่าง "วัสดุไหนไม่มี PO text ภาษาไทย" ได้ ดึง TDNAME ที่ TDOBJECT = MATERIAL, TDID = BEST, TDSPRAS = TH แล้วเทียบกับรายการวัสดุ ROH

## PSTAT, VPSTA และ LVORM

สามฟิลด์นี้ตอบว่าวัสดุสร้างครบหรือยัง และยังใช้อยู่ไหม แต่ละแผนกที่กรอก view ของตัวเอง ระบบเติมรหัสหนึ่งตัวอักษรให้ [@help-b414c453]

| ฟิลด์ | อยู่ที่ | ตอบคำถาม |
|---|---|---|
| `MARA-VPSTA` | MARA เท่านั้น | วัสดุนี้เคยมี view อะไรบ้าง รวมทุกระดับทุก plant |
| `MARA-PSTAT` | ระดับ client | view ที่มีข้อมูลระดับ client |
| `MARC-PSTAT` | ราย plant | plant นี้มี view อะไร ใช้ตัวนี้ตรวจความครบ |
| `MARD-PSTAT` | ราย storage location | ที่เก็บนี้มี view อะไร |
| `MBEW-PSTAT` | ราย valuation area | มี B หรือ G แล้วหรือยัง |

`MVKE`, `MLGN` และ `MLGT` ไม่มีช่อง PSTAT มีแถวก็คือมี view ส่วน `MLAN` ใช้ดูแบบนี้ไม่ได้ เพราะแถวเดียวกันเก็บทั้งภาษีฝั่งขายและฝั่งซื้อ (`MLAN-TAXIM`)

```sapgui
caption: "PK-CARTON-001 ดู VPSTA อย่างเดียวจะคิดว่ามีบัญชีครบ (รวมผล SE16N สามตารางไว้ในรูปเดียว)"
tcode: SE16N
title: General Table Display
menu: [Table, Edit, Goto, Extras, Environment, System, Help]
apptb: [Online, Background, Number of Entries]
body:
  - group: MARA
    table:
      sel: false
      cols: [{h: Material, w: 16}, {h: Complete status, w: 18}, {h: DF client level, w: 14}]
      rows:
        - [PK-CARTON-001, {v: KEDLB, n: 1}, ""]
  - group: MARC
    table:
      sel: false
      cols: [{h: Material, w: 16}, {h: Plnt, w: 6}, {h: Maint. status, w: 18}, {h: MS, w: 4}, {h: DF plant level, w: 14}]
      rows:
        - [PK-CARTON-001, "1000", EDLB, "", ""]
        - [PK-CARTON-001, "1100", {v: EDL, n: 2}, "", ""]
  - group: MBEW
    table:
      sel: false
      cols: [{h: Material, w: 16}, {h: ValA, w: 6}, {h: ValCl, w: 6}, {h: Pr., w: 4}, {h: MovAvgPrice, w: 12, r: true}, {h: Maint. status, w: 18}]
      rows:
        - [PK-CARTON-001, "1000", {v: "3050", n: 3}, V, "30.00", B]
notes:
  - "มี B เพราะ plant 1000 มี ไม่ได้แปลว่าทุก plant มี"
  - "plant 1100 ยังไม่มี B รับของเข้าที่นี่ไม่ได้"
  - "ยืนยันอีกชั้นจาก MBEW มีแถวของ 1000 แถวเดียว"
```

- **ใช้ `*B*` ไม่ใช่ `B`** PSTAT เก็บหลายตัวติดกันในช่องเดียว ลำดับตัวอักษรไม่มีความหมาย
- **PSTAT บอกว่าเปิด view แล้ว ไม่ได้บอกว่ากรอกถูก** วัสดุที่ Accounting เปิดแล้วแต่ราคาเป็น 0.00 ก็มี B
- **X และ Z** คือ view ยอดสต็อกระดับ plant และ storage location ดูได้อย่างเดียว แก้ด้วยมือไม่ได้ [@help-b414c453] อย่าใช้สองตัวนี้ตัดสินว่ามีของหรือไม่ ให้ดูยอดในตารางสต็อก
- **LVORM เป็นธง ไม่ใช่การลบ** มีแยกที่ `MARA-LVORM`, `MARC-LVORM`, `MARD-LVORM`, `MVKE-LVORM`, `MBEW-LVORM` รายงานที่กรองแต่ MARA จะยังเห็น plant ที่เลิกใช้ไปแล้ว วิธีตั้งธงอยู่บทที่ 15

## สต็อก มูลค่า และประวัติรายงวด

สต็อกแบ่งตารางตามว่าใครเป็นเจ้าของและของอยู่กับใคร [@help-3362167795] ฟิลด์ยอดใช้ได้ของแต่ละตารางชื่อไม่เหมือนกัน

| ตาราง | ของแบบไหน | SOBKZ | ยอดใช้ได้ | มูลค่าดูที่ |
|---|---|---|---|---|
| `MARD` | ของเรา อยู่ในที่เก็บเรา | ว่าง | `MARD-LABST` | `MBEW` |
| `MCHB` | เหมือน MARD แยก batch | ว่าง | `MCHB-CLABS` | `MBEW` |
| `MARC` | ระหว่างโอนข้าม plant | ว่าง | `MARC-UMLMC`, `MARC-TRAME` | `MBEW` |
| `MSLB` | ของเรา อยู่ที่ผู้รับจ้าง | O | `MSLB-LBLAB` | `MBEW` |
| `MSKU` | ของเรา ฝากไว้ที่ลูกค้า | V, W | `MSKU-KULAB` | `MBEW` |
| `MSKA` | จองให้ sales order | E | `MSKA-KALAB` | `EBEW` หรือ `MBEW` |
| `MSPR` | จองให้โครงการ | Q | `MSPR-PRLAB` | `QBEW` หรือ `MBEW` |
| `MKOL` | ของผู้ขาย อยู่ในคลังเรา | K, M | `MKOL-SLABS` | ไม่มี ยังไม่ใช่ของเรา |

ยอดรวมของ `MBEW-LBKUM` จึงไม่เท่ากับผลรวมของ `MARD` เสมอไป ของที่อยู่ผู้รับจ้างและของระหว่างทางนับใน MBEW แต่ไม่อยู่ใน MARD และแต่ละตารางต้องบวกทุกสถานะที่มีมูลค่า ของ MARD คือ `MARD-LABST`, `MARD-UMLME`, `MARD-INSME`, `MARD-EINME`, `MARD-SPEME` ส่วน `MARD-RETME` (blocked stock returns) ไม่มีมูลค่า [@help-3362167795] ก่อนบอกว่าข้อมูลพัง ให้รวมให้ครบก่อน แล้วค่อยใช้ `MB5K` ตรวจ

ประวัติรายงวดอยู่ในตารางที่ลงท้าย H คือ `MBEWH`, `MARCH`, `MARDH`, `MCHBH` และชุด special stock เช่น `MSLBH` งวดที่ไม่มีการเคลื่อนไหวจะไม่มีแถว วิธีหายอดสิ้นงวดจากตารางพวกนี้อยู่บทที่ 15

## เอกสารที่อ้างเลขวัสดุ

ใช้ตารางนี้ตอบคำถาม "ถ้าปิดวัสดุตัวนี้ จะโดนอะไรบ้าง"

| งาน | ตาราง | คีย์ | ฟิลด์วัสดุ | เงื่อนไขที่ลืมบ่อย |
|---|---|---|---|---|
| ใบขอซื้อ | `EBAN` | BANFN, BNFPO | `EBAN-MATNR` | ตัด `EBAN-LOEKZ` = X และ `EBAN-EBAKZ` = X (ปิดแล้ว) |
| ใบสั่งซื้อ | `EKPO` | EBELN, EBELP | `EKPO-MATNR` | ตัด `EKPO-LOEKZ` ที่ไม่ว่าง และ `EKPO-ELIKZ` = X ถ้าหาใบค้าง |
| Info record | `EINA` | INFNR | `EINA-MATNR` | ราคาอยู่ `EINE` ราย purchasing org |
| Source list | `EORD` | MATNR, WERKS, ZEORD | `EORD-MATNR` | ดูช่วงวัน `EORD-VDATU` ถึง `EORD-BDATU` |
| ใบจองและชิ้นส่วนของ order | `RESB` | RSNUM, RSPOS, RSART | `RESB-MATNR` | ตัด `RESB-XLOEK` และ `RESB-KZEAR` = X |
| เอกสารวัสดุ | `MSEG` | MBLNR, MJAHR, ZEILE | `MSEG-MATNR` | การโอนมีสองบรรทัด ดู `MSEG-SHKZG` |
| ใบแจ้งหนี้ผู้ขาย | `RSEG` | BELNR, GJAHR, BUZEI | `RSEG-MATNR` | หัวอยู่ `RBKP` ต่อกลับ PO ด้วย `RSEG-EBELN`, `RSEG-EBELP` |
| ใบตรวจนับ | `ISEG` | IBLNR, GJAHR, ZEILI | `ISEG-MATNR` | |
| ชิ้นส่วนใน BOM | `STPO` | STLTY, STLNR, STLKN, STPOZ | `STPO-IDNRK` | กรอง `STPO-STLTY` = M แล้วหาตัวแม่ที่ `MAST` |
| ตัวแม่ของ BOM | `MAST` | MATNR, WERKS, STLAN, STLNR, STLAL | `MAST-MATNR` | |
| Routing | `MAPL` | MATNR, WERKS, PLNTY, PLNNR ... | `MAPL-MATNR` | ตัด `MAPL-LOEKZ` = X |
| แผนขาย | `PBIM` | MATNR, WERKS, BEDAE, VERSB, PBDNR | `PBIM-MATNR` | จำนวนอยู่ `PBED` ต่อด้วย `PBIM-BDZEI` |
| Planned order | `PLAF` | PLNUM | `PLAF-MATNR` | plant อยู่ `PLAF-PLWRK` |
| ผล MRP | `MDKP` | DTART, MATNR, PLWRK, PLSCN | `MDKP-MATNR` | รายการอยู่ `MDTB` ต่อด้วย `MDKP-DTNUM` ถ้าใช้ MRP Live ตารางนี้ไม่อัปเดต เพราะไม่สร้าง MRP list [@help-1d4ee551] |
| ใบสั่งผลิต | `AFPO` | AUFNR, POSNR | `AFPO-MATNR` | ตัด `AFPO-ELIKZ` = X ถ้าหาตัวที่ยังรับเข้าไม่ครบ |
| ใบขาย | `VBAP` | VBELN, POSNR | `VBAP-MATNR` | ตัด `VBAP-ABGRU` ที่ไม่ว่าง ใบค้างดู `VBUP-GBSTA` ซึ่ง S/4HANA ย้ายมาอยู่ใน VBAP (บทที่ 20) |
| ใบส่งของ | `LIPS` | VBELN, POSNR | `LIPS-MATNR` | ยังไม่ตัดสต็อกดู `VBUP-WBSTA` ซึ่ง S/4HANA ย้ายมาอยู่ใน LIPS |
| ใบแจ้งหนี้ | `VBRP` | VBELN, POSNR | `VBRP-MATNR` | |
| รหัสของลูกค้า | `KNMT` | VKORG, VTWEG, KUNNR, MATNR | `KNMT-MATNR` | เลขของลูกค้าอยู่ `KNMT-KDMAT` |
| Lot ตรวจ | `QALS` | PRUEFLOS | `QALS-MATNR` | plant อยู่ `QALS-WERK` |
| Cost estimate | `KEKO` | BZOBJ, KALNR, KALKA, KADKY ... | `KEKO-MATNR` | |
| ดัชนีเอกสารบัญชี | `BSIM` | MATNR, BWKEY, BWTAR, BELNR ... | `BSIM-MATNR` | |

`STPO-IDNRK` กับ `PLAF-PLWRK` เป็นสองตัวที่คนพลาดประจำ เพราะค้นหาคำว่า MATNR หรือ WERKS แล้วไม่เจอ

## หาตารางต่อเองด้วย SE11

ช่องที่เป็นรหัสมีตารางแม่เกือบทุกช่อง เปิด `SE11` ใส่ชื่อตาราง แล้วดูแท็บ Entry help/check คอลัมน์ Check table คือคำตอบว่าคำอธิบายของรหัสนั้นอยู่ที่ไหน

```sapgui
caption: SE11 ตาราง MARC บอกว่ารหัสแต่ละช่องไปหาความหมายที่ตารางไหน
tcode: SE11
title: "Dictionary: Display Table"
menu: [Table, Edit, Goto, Utilities, Extras, Environment, System, Help]
apptb: [Technical Settings, "Indexes...", "Append Structure...", {t: Graphic, n: 1}]
tabs: [Attributes, Delivery and Maintenance, Fields, Entry help/check, Currency/Quantity Fields]
active: 3
body:
  - rows:
      - [{l: Transp. Table, v: MARC, w: 18, ro: true}, {v: Active, w: 10, ro: true}]
      - [{l: Short Description, v: Plant Data for Material, w: 40, ro: true}]
  - table:
      sel: false
      cols: [{h: Field, w: 9}, {h: Data element, w: 13}, {h: Data Type, w: 10}, {h: Check table, w: 12}, {h: Short Description, w: 34}]
      rows:
        - [MATNR, MATNR, CHAR, {v: MARA, n: 2}, Material Number]
        - [WERKS, WERKS_D, CHAR, T001W, Plant]
        - [MMSTA, MMSTA, CHAR, T141, Plant-Specific Material Status]
        - [EKGRP, EKGRP, CHAR, T024, Purchasing group]
        - [DISMM, DISMM, CHAR, {v: T438A, n: 3}, MRP Type]
        - [DISPO, DISPO, CHAR, T024D, MRP controller]
        - [DISLS, DISLS, CHAR, T439A, Lot size (materials planning)]
notes:
  - "วาดผังความสัมพันธ์จาก check table ให้ มีประโยชน์ตอนเจอตารางที่ไม่เคยเห็น"
  - "แปลว่าเลขวัสดุใน MARC ต้องมีใน MARA ก่อนเสมอ"
  - "ชื่อเต็มอยู่ในตารางข้อความ มักเป็นชื่อเดิมลงท้าย T คือ `T438T`"
```

| รหัสในวัสดุ | Check table | ข้อความ | ตั้งที่ |
|---|---|---|---|
| `MARA-MTART` | `T134` | `T134T` | `OMS2` |
| `MARA-MATKL` | `T023` | `T023T` | `OMSF` |
| `MARA-MSTAE`, `MARC-MMSTA` | `T141` | `T141T` | `OMS4` |
| `MARA-SPART` | `TSPA` | `TSPAT` | `OVXB` |
| `MARA-EKWSL` | `T405` | ไม่มีตารางข้อความ | IMG Purchasing |
| `MARC-EKGRP` | `T024` | ในตารางเดียวกัน | `OME4` |
| `MARC-DISPO` | `T024D` คีย์มี WERKS ด้วย | ในตารางเดียวกัน | `OMD0` |
| `MARC-DISGR` | `T438M` คีย์มี WERKS ด้วย | `T438X` | `OPPR` |
| `MARC-LADGR` | `TLGR` | `TLGRT` | IMG Logistics Execution |
| `MVKE-KTGRM` | `TVKM` | `TVKMT` | IMG Sales and Distribution |
| `MBEW-BKLAS` | `T025` | `T025T` | `OMSK` |

## ต่อตารางให้ถูก

| ต่ออะไร | เงื่อนไข | กับดัก |
|---|---|---|
| MARA กับ MAKT | MATNR และ SPRAS = ภาษาเดียว | ใช้ left outer join ไม่อย่างนั้นวัสดุที่ไม่มีภาษานั้นจะหาย |
| MARA กับ MARC | MATNR | วัสดุที่ยังไม่มี plant จะหายใน inner join |
| MARC กับ MARD | MATNR, WERKS | MARC ซ้ำตามจำนวน SLoc อย่าบวก safety stock |
| MARC กับ MBEW | MATNR และ BWKEY ผ่าน `T001W-BWKEY` | ใช้ BWKEY = WERKS ได้เฉพาะระบบที่ valuation area เป็น plant |
| MBEW แถวหลัก | เพิ่ม BWTAR = ว่าง | ถ้าใช้ split valuation แล้วไม่กรอง ยอดจะซ้ำสองเท่า |
| MBEW กับบริษัท | `T001K-BWKEY` ให้ `T001K-BUKRS` | MBEW ไม่มี company code ในตัว |
| MARA กับ MARM | MATNR, MEINH = หน่วยที่ต้องการ | มีแถวหน่วยฐานเสมอ |
| MARA กับ KSSK | OBJEK = MATNR และ KLART = 001 | KLART 023 เป็น class ของ batch ถ้าไม่เจอแถว OBJEK อาจเป็นเลขภายในจาก `INOB` (บทที่ 6) |
| KSSK กับ AUSP | OBJEK, MAFID, KLART | ใส่ OBJEK อย่างเดียว ค่าจากหลาย class type จะปนกัน |
| MAST กับ STPO | STLNR และ STLTY = M | STPO ไม่มีเลขตัวแม่ และไม่มีเลข alternative ถ้า BOM มีหลาย alternative ต้องคั่นด้วย `STAS` (STLTY, STLNR, STLAL, STLKN) ไม่อย่างนั้นชิ้นส่วนจะปนกัน |

::: case รายงานมูลค่าสต็อกสูงกว่าบัญชี
**อาการ** รายงาน Z มูลค่าสต็อก plant 1000 ได้ 5.1 ล้าน แต่ `MB5L` บอก 4.6 ล้าน เทียบรายวัสดุแล้วต่างอยู่ตัวเดียว

**ตรวจ** เปิด `SE16N` ตาราง `MBEW` ใส่วัสดุตัวนั้น เจอสามแถว แถวที่ `MBEW-BWTAR` ว่าง กับแถว LOCAL และ IMPORT มูลค่าของแถวว่างคือ 0.5 ล้าน เท่ากับสองแถวหลังรวมกัน

**สาเหตุ** วัสดุใช้ split valuation แถวหลักเป็นผลรวมของแถวย่อย รายงานบวกทั้งหมด

**แก้** เพิ่มเงื่อนไข BWTAR = ว่าง ถ้าต้องการยอดรวม หรือ BWTAR ไม่ว่าง ถ้าต้องการแยกราคา
:::

## ลองทำใน SE16N และ SQVI

วิธีหาวัสดุที่ไม่มี Accounting view ด้วย SE16N อยู่บทที่ 27 ตรงนี้ทำอีกสองคำถาม

### วัสดุไหนติดสถานะ

```sapgui
caption: หาวัสดุใน plant 1000 ที่มี plant-specific status พร้อมผล (รวมจอเงื่อนไขกับผลไว้ในรูปเดียว)
tcode: SE16N
title: General Table Display
menu: [Table, Edit, Goto, Extras, Environment, System, Help]
apptb: [Online, Background, Number of Entries]
body:
  - rows:
      - [{l: Table, v: MARC, w: 18, f4: true, d: Plant Data for Material}]
      - [{l: Maximum No. of Hits, v: "", w: 8}]
  - group: Selection Criteria
    table:
      sel: false
      cols: [{h: Fld Name, w: 26}, {h: Option, w: 7}, {h: Fr.Value, w: 10}, {h: To Value, w: 10}, {h: Technical Name, w: 14}]
      rows:
        - [Plant, "", "1000", "", WERKS]
        - [Plant-sp.matl status, {v: "≠", n: 1}, "", "", MMSTA]
        - [DF at plant level, {v: "=", n: 2}, "", "", LVORM]
  - table:
      cols: [{h: Material, w: 16}, {h: Plnt, w: 6}, {h: MS, w: 4}, {h: Valid from, w: 12}, {h: Typ, w: 5}, {h: Maint. status, w: 18}]
      rows:
        - [NV-GLOVE-001, "1000", "02", {v: 01.01.2027, n: 3}, ND, EDLX]
        - [TG-LOCK-001, "1000", "03", 15.12.2026, VB, EDLVB]
notes:
  - "กดไอคอน Option เลือกไม่เท่ากับ แล้วปล่อย Fr.Value ว่าง แปลว่าไม่ว่าง"
  - "เอาเฉพาะที่ยังไม่ติดธงรอลบ"
  - "วันนี้ 25.12.2026 สถานะตัวนี้ยังไม่มีผล ใครดูแต่คอลัมน์ MS จะคิดว่าถูกบล็อกแล้ว"
```

ทำซ้ำที่ `MARA` ด้วย `MARA-MSTAE` กับ `MARA-MSTAV` และที่ `MVKE` ด้วย `MVKE-VMSTA` เพราะสถานะมีสี่ช่องแยกกัน (บทที่ 15) รหัส 02 กับ 03 เป็นตัวอย่าง ความหมายดูที่ `OMS4` ของบริษัท

### วัสดุไหนยังไม่มี storage location

คำถามแบบ "มีในตารางหนึ่งแต่ไม่มีในอีกตาราง" SE16N ตอบไม่ได้ เพราะดูได้ทีละตาราง ใช้ `SQVI` ต่อสองตารางแบบ left outer join แทน

1. เปิด `SQVI` ใส่ชื่อ QuickView ไม่เกิน 14 ตัวอักษร กด Create ใส่ Title เลือก Data source เป็น Table join และ Basis mode [@help-4e564466]
2. กด Insert Table ใส่ `MARC` แล้วกดอีกครั้งใส่ `MARD` ระบบลากเส้นเชื่อมให้ ต้องเหลือแค่ MATNR กับ WERKS
3. คลิกขวาที่เส้น เปิด Join Condition เปลี่ยนชนิดเป็น left outer join แล้วกด Back [@help-4e500d16]
4. แท็บ List fields เลือก MATNR, WERKS, PSTAT ของ MARC และ LGORT ของ MARD แท็บ Selection fields เลือก WERKS กับ LVORM ของ MARC
5. กด Execute ใส่ plant แล้ว Execute อีกครั้ง

```sapgui
caption: SQVI หลังใส่สองตาราง MARC อยู่ซ้าย MARD อยู่ขวา (จอจริงเป็นกล่องสองกล่องมีเส้นโยงระหว่างฟิลด์)
tcode: SQVI
title: "Create QuickView Z_NO_SLOC: Join Definition"
menu: [QuickView, Edit, Goto, Extras, System, Help]
apptb: [{t: Insert Table, n: 1}, Propose join conditions, Check]
body:
  - cols2:
      - - group: MARC Plant Data for Material
          table:
            sel: false
            cols: [{h: Key, w: 4}, {h: Field, w: 9}, {h: Text, w: 22}]
            rows:
              - ["*", {v: MATNR, n: 2}, Material Number]
              - ["*", WERKS, Plant]
              - ["", PSTAT, Maintenance status]
              - ["", LVORM, DF at plant level]
      - - group: MARD Storage Location Data
          table:
            sel: false
            cols: [{h: Key, w: 4}, {h: Field, w: 9}, {h: Text, w: 22}]
            rows:
              - ["*", MATNR, Material Number]
              - ["*", WERKS, Plant]
              - ["*", LGORT, Storage location]
              - ["", LABST, Unrestricted]
  - text: "Join condition: MARC-MATNR = MARD-MATNR, MARC-WERKS = MARD-WERKS, Left outer"
notes:
  - "ใส่ MARC ก่อนเสมอ ตารางแรกคือฝั่งที่ทุกแถวต้องอยู่ครบ"
  - "เส้นเริ่มต้นเป็น inner join ถ้าไม่เปลี่ยน วัสดุที่ไม่มี SLoc จะหายไปจากผล"
```

```sapgui
caption: ผลของ QuickView แถวที่คอลัมน์ SLoc ว่างคือตัวที่ต้องตาม (ตัดมาบางแถว)
tcode: SQVI
title: Materials without storage location
menu: [List, Edit, Goto, Settings, System, Help]
apptb: [Sort in Ascending Order, Set Filter, Local File]
body:
  - table:
      cols: [{h: Material, w: 16}, {h: Plnt, w: 6}, {h: Maint. status, w: 18}, {h: SLoc, w: 6}]
      rows:
        - {c: [NS-PEN-001, "1000", E, {v: "", n: 1}], sel: true}
        - {c: [PK-CARTON-001, "1100", EDL, {v: "", n: 2}], sel: true}
        - {c: [RM-STEEL-001, "1100", ED, {v: "", n: 2}], sel: true}
        - [PK-CARTON-001, "1000", EDLB, RM01]
        - [RM-STEEL-001, "1000", EDLB, RM01]
notes:
  - "ปกติ NLAG ไม่คุมสต็อก ไม่ต้องมี SLoc"
  - "ต้องตาม เปิดด้วย `MMSC` หรือ MM01 (บทที่ 10)"
```

อย่าเอา SLoc ไปเป็นช่องเงื่อนไข แถวที่ไม่มีคู่ใน MARD ฐานข้อมูลเห็นเป็น null [@abap-join] เงื่อนไข SLoc = ว่าง จึงหาไม่เจอ ทั้งที่จอผลลัพธ์แสดงเป็นช่องว่าง ให้ดึงมาทั้ง plant แล้วกด Set Filter ที่ผลลัพธ์

QuickView เป็นของส่วนตัว คนอื่นมองไม่เห็นและส่งต่อกันไม่ได้ [@help-4e56e44e] ถ้าต้องใช้ทุกเดือนทั้งทีม แปลงเป็น SAP Query ที่ `SQ01` เมนู Query > QuickView ซึ่งแชร์และย้ายข้ามระบบได้ [@help-4e547c54] หรือให้ IT ทำเป็นรายงาน

## อ่านได้ เขียนไม่ได้

อ่านตารางตรง ๆ เพื่อทำรายงานทำได้ แต่การเขียนตรงด้วย UPDATE, INSERT หรือแก้ใน SE16N ข้ามการตรวจทั้งหมด ไม่มีประวัติใน CDHDR และทำให้ยอดใน MARD, MBEW และบัญชี G/L ไม่ตรงกัน

เอกสารของ SAP ระบุฟิลด์ที่โปรแกรมลูกค้าห้าม update เอง คือฝั่งมูลค่า `MBEW-LBKUM`, `MBEW-SALK3`, `MBEW-SALKV`, `MBEW-VKSAL`, `MBEW-STPRS`, `MBEW-VERPR`, `MBEW-VPRSV` รวมถึงฟิลด์เดียวกันใน EBEW กับ QBEW และฝั่งจำนวนอย่าง `MARD-LABST`, `MARD-INSME`, `MARD-SPEME`, `MARC-TRAME`, `MCHB-CLABS` [@help-3362167838] ฟิลด์ Z ที่บริษัทเติมเองให้ใช้ UPDATE ... SET เฉพาะช่องนั้น ห้ามอ่านทั้งแถวมาแก้แล้วเขียนกลับ เพราะระหว่างนั้นอาจมีคนรับของ ยอดเก่าจะทับยอดใหม่

| อยากแก้อะไร | ใช้ |
|---|---|
| ข้อมูลหลักของวัสดุ | `MM02`, `MASS` หรือ BAPI_MATERIAL_SAVEDATA (บทที่ 24) |
| ราคา | `MR21` หรือ `CK24` |
| จำนวนสต็อก | `MIGO` หรือผลตรวจนับ |
| ธงรอลบ | `MM06` |
| ยอดที่พังจริง | แจ้ง SAP support อย่าแก้เอง |

## S/4HANA: ชื่อเดิม แต่ข้อมูลอยู่คนละที่

::: s4 SELECT MARD ใน S/4HANA ไม่ได้อ่านแค่ MARD
ยอดสต็อกทั้งหมดคำนวณจาก `MATDOC` ซึ่งรวมหัวและรายการของเอกสารวัสดุไว้ตารางเดียวและเขียนด้วย INSERT อย่างเดียว ตาราง MARC, MARD และพวกยังอยู่ แต่เก็บเฉพาะข้อมูลหลัก [@help-33621672] คำสั่ง SELECT ถูกส่งต่อไปที่ CDS view ให้เอง โปรแกรมเก่าจึงยังได้ตัวเลขถูก
:::

```flow
caption: สิ่งที่เกิดเมื่อสั่ง SELECT * FROM MARD บน S/4HANA
colW: 170
gapX: 84
nodes:
  - {id: rep, at: [0, 1], t: "รายงาน Z หรือ SE16N", s: "SELECT FROM MARD", k: proc}
  - {id: v, at: [1, 1], t: NSDM_V_MARD, s: "CDS view ที่มาแทน", k: sap}
  - {id: mard, at: [2, 0], t: MARD, s: "ข้อมูลหลัก", k: table, fields: ["LGPBE Storage bin", "LVORM Deletion flag"]}
  - {id: ext, at: [2, 1], t: MATDOC_EXTRACT, s: "ยอดย่อของ MATDOC", k: table}
  - {id: md, at: [3, 1], t: MATDOC, s: "เอกสารทุกใบ", k: table}
  - {id: old, at: [3, 0], t: "Native SQL, AMDP", s: "อ่านตารางตรง", k: warn}
edges:
  - [rep, v, "ส่งต่อ"]
  - [v, mard, "ข้อมูลหลัก", {o: t, i: l}]
  - [v, ext, "ยอดสต็อก"]
  - [md, ext, "ย่อ"]
  - [old, mard, "อ่านตรง", {dash: true}]
```

ห้าเรื่องที่ต้องรู้ก่อนย้ายรายงานขึ้น S/4HANA

1. **ไม่ใช้ยอดก็อย่าอ่านจาก MARD** ระบบจะรวมยอดให้ทุกครั้งแม้ไม่ได้ใช้ รายงานที่ต้องการแค่ข้อมูลหลักให้อ่าน view อย่าง `V_MARD_MD` แทน [@help-33621672] ฝั่งราคามี `V_MBEW_MD` ซึ่ง CDS view I_ProductValuationBasic ใช้อยู่ [@help-77706ca5]
2. **บางทางไม่ถูกส่งต่อ** การส่งต่อเกิดกับ SELECT แบบ ABAP SQL ปกติเท่านั้น การเขียนทุกแบบ, SELECT SINGLE FOR UPDATE, native SQL, AMDP, database view และ CDS view ที่เขียนเองทับตารางเหล่านี้ ยังไปที่ตารางเดิม ซึ่งปกติไม่มีใครอัปเดตแล้ว [@abap-replacement] ช่องยอดที่ได้จึงว่างหรือค้างเป็นค่าเก่า ให้เปลี่ยนไปอ่าน view ในตารางข้างล่าง
3. **ปิดงวดช่วยเรื่องความเร็ว** `MMPV` ย่อข้อมูลใน `MATDOC_EXTRACT` ให้ด้วย หรือรันโปรแกรม NSDM_MTDCSA_PRECOMP เอง [@help-33621672]
4. **ยอดที่ดูไม่ตรงหลัง archive** `MATDOC` มีแถวที่ RECORD_TYPE เป็น MIG_DELTA และ ARC_DELTA แทนเอกสารเก่าที่ย้ายออก [@help-33621672] คนที่บวก MATDOC เองต้องไม่กรองแถวพวกนี้ทิ้ง
5. **MBEW ก็ถูกส่งต่อเหมือนกัน** S/4HANA บังคับใช้ Material Ledger ทุกระบบ และเปลี่ยน data model ของการตีราคาตั้งแต่ 1610 (SAP Note 2337383) [@help-3361878146] จำนวนกับมูลค่าอย่าง `MBEW-LBKUM` และ `MBEW-SALK3` รวมจาก `ACDOCA` และตารางของ material ledger ตอนอ่าน ส่วน `MBEW-BKLAS` กับ `MBEW-VPRSV` ยังเก็บใน MBEW ตามเดิม `SELECT` จาก MBEW จึงยังใช้ได้ แต่ native SQL และ AMDP มีปัญหาแบบข้อ 2

ตารางไหนมี view แบบนี้บ้าง ดูในระบบตัวเองดีกว่าจำชื่อจากอินเทอร์เน็ต ใช้ `SE11` เปิดตารางแล้วดูที่เมนู Extras > Replacement Object (release เก่าใช้ชื่อ Proxy Object) ส่วน T-code MB80 ที่แสดง DDL ให้ มีเมื่อลง SAP Note 2542130 แล้ว [@help-33621672]

### เขียนใหม่ให้อ่านจาก CDS view

SAP จัดตาราง MARA, MARC, MARD, MARM, MSEG และ MATDOC เป็น object ที่จะไม่ release ให้ custom code พร้อมบอกตัวแทน [@rel-mara; @rel-marc; @rel-mard; @rel-marm; @rel-mseg; @rel-matdoc]

| ต้องการ | ตารางเดิม | CDS view ที่ release แล้ว |
|---|---|---|
| ข้อมูลทั่วไป | `MARA` | I_Product, I_ProductSales, I_ProductProcurement, I_ProductStorage_2 |
| คำอธิบาย | `MAKT` | I_ProductDescription |
| ข้อมูล plant | `MARC` | I_ProductPlantBasic |
| MRP | `MARC` | I_ProductSupplyPlanning |
| Storage location | `MARD` | I_ProductStorageLocationBasic |
| ฝ่ายขาย | `MVKE` | I_ProductSalesDelivery |
| ภาษีขาย | `MLAN` | I_ProductSalesTax |
| หน่วยนับ | `MARM` | I_ProductUnitsOfMeasure |
| ราคาและ valuation class | `MBEW` | I_ProductValuationBasic |
| ยอดสต็อก | `MARD`, `MCHB`, `MSKA`, `MSLB` | I_MaterialStock_2 |
| เอกสารวัสดุ | `MSEG`, `MKPF` | I_MaterialDocumentItem_2, I_MaterialDocumentHeader_2 |

รายชื่อเต็มและหน้าอธิบายแต่ละ view อยู่ในเอกสารของ SAP [@help-5fbc1f91] ระวังชื่อรุ่นเก่า I_ProductPlant, I_ProductStorageLocation และ I_ProductValuation ถูกแทนด้วยตัวที่ลงท้าย Basic แล้ว [@help-5fbc1f91] ตัวอย่างโค้ดอยู่บทที่ 24

::: dev MATNR 40 ตัวกับโปรแกรมเก่า
ฟิลด์ `MARA-MATNR` ใน S/4HANA ยาว 40 [@help-3361878146] แม้บริษัทจะยังใช้เลข 18 ตัว โปรแกรมที่ประกาศตัวแปร CHAR 18, ตัดสตริงตำแหน่งตายตัว หรือประกอบ TDNAME ของข้อความขายและ TABKEY เอง ต้องตรวจทุกจุดก่อนย้าย วิธีเปิดใช้เลขยาวอยู่บทที่ 3
:::
