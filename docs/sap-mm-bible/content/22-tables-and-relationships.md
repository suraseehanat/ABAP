# ตารางและความสัมพันธ์

บทนี้เขียนให้คนที่ต้องดึงข้อมูลออกมาตอบคำถามเอง ทั้ง key user ที่เปิดตารางด้วย `SE16N` และคนที่เขียนรายงาน อ่านจบแล้วคุณจะบอกได้ว่าคำถามหนึ่งต้องเปิดตารางไหน ต่อกับตารางอื่นด้วยฟิลด์อะไร และตัวเลขไหนที่อ่านตรง ๆ แล้วจะเข้าใจผิด

บทนี้อธิบายถึงระดับตาราง ความหมายของฟิลด์ทีละช่องอยู่ในภาคผนวก B

## ตารางหลักเจ็ดตาราง

ข้อมูลของวัสดุหนึ่งตัวเก็บแยกกันหลายตารางตามระดับองค์กร [@help-3363506132] ทุกตารางในกลุ่มนี้มี MATNR (เลขวัสดุ) เป็นคีย์ตัวแรก แล้วตามด้วยรหัสของระดับนั้น เช่น WERKS คือ plant คำว่าคีย์ (key) หมายถึงกลุ่มฟิลด์ที่ใส่ครบแล้วได้แถวเดียวเสมอ ส่วนป้าย 1 : N ในรูปแปลว่าหนึ่งแถวฝั่งต้นลูกศรมีได้หลายแถวฝั่งปลายลูกศร

```flow
caption: ตารางหลัก บรรทัดสีน้ำเงินคือคีย์ ถ้าจะหาราคาต้องแปลง plant เป็น valuation area ที่ T001W ก่อน (MARM อยู่ในรูปถัดไป)
colW: 156
gapX: 78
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

Valuation area คือพื้นที่ที่ใช้ราคาและมูลค่าชุดเดียวกัน ปกติหนึ่ง plant คือหนึ่ง valuation area (บทที่ 2) `MBEW` ใช้รหัสนี้เป็นคีย์แทน plant คอลัมน์รหัส view ข้างล่างใช้รหัสชุดเดียวกับบทที่ 5 เช่น E คือ Purchasing

| ตาราง | คีย์ | เก็บอะไร | รหัส view | ระบบสร้างแถวเมื่อ | จำนวนแถวโดยประมาณ |
|---|---|---|---|---|---|
| `MARA` | MATNR | ข้อมูลที่ใช้ร่วมกันทั้ง client | K, C และบางช่องของ E, V, L, Q | สร้างวัสดุ | เท่าจำนวนวัสดุ |
| `MAKT` | MATNR, SPRAS | คำอธิบายต่อภาษา | K | กรอกคำอธิบายภาษานั้น | วัสดุ x ภาษา |
| `MARC` | MATNR, WERKS | ข้อมูลจัดซื้อ MRP คลัง และคุณภาพ แยกราย plant | E, D, P, A, L, Q, V, B, G | บันทึก view ที่ใส่ plant นั้นเป็นครั้งแรก | วัสดุ x plant ที่ใช้ |
| `MARD` | MATNR, WERKS, LGORT | ที่เก็บ (Storage Location หรือ SLoc) ช่องเก็บ และยอดสต็อก | L, D | ใส่ SLoc ตอนเปิด view หรือเพิ่มด้วย `MMSC` หรือรับของเข้า SLoc นั้นครั้งแรก วิธีหลังต้องเปิดการสร้างอัตโนมัติไว้ทั้งที่ plant และ movement type [@help-f362bd53] | วัสดุ x SLoc ที่ใช้ |
| `MVKE` | MATNR, VKORG, VTWEG | ข้อมูลขาย | V | เปิด Sales view | วัสดุที่ขาย x ช่องทางขาย |
| `MBEW` | MATNR, BWKEY, BWTAR | วิธีคุมราคา ราคา จำนวนและมูลค่ารวม | B, G | เปิด Accounting หรือ Costing view | วัสดุที่คุมมูลค่า x plant |
| `MARM` | MATNR, MEINH | หน่วยทางเลือกและตัวคูณ | K | กรอกหน่วยใน Additional Data หรือใส่ Order Unit ที่ยังไม่มีตัวคูณ | วัสดุ x หน่วย |

คอลัมน์สุดท้ายใช้ประมาณขนาดข้อมูลก่อนกดดึง ตัวอย่างเช่น FG-CABINET-001 ใช้ใน plant 1000 กับ 1100 มีที่เก็บ FG01 ทั้งสองแห่ง ขายช่องทางเดียว มีคำอธิบายสองภาษา และมีหน่วยพาเลตเพิ่มจาก PC วัสดุตัวนี้จึงมี MARA 1, MAKT 2, MARC 2, MARD 2, MVKE 1, MBEW 2 และ MARM 2 รวม 12 แถว ถ้ามีวัสดุแบบนี้ 20,000 ตัวจะได้ราว 240,000 แถว ซึ่งยังน้อยกว่าตารางเอกสารเคลื่อนไหวสินค้ามาก

::: warn MARM มีแถวของหน่วยฐานเสมอ
FG-CABINET-001 มีแถว PC ใน `MARM` ที่ตัวคูณเป็น 1 ต่อ 1 และมีแถวพาเลตอีกหนึ่งแถว ถ้าต่อ MARA กับ MARM โดยไม่กรองหน่วย รายงานจะได้สองบรรทัดต่อวัสดุ และยอดรวมเพิ่มเป็นสองเท่า
:::

## ตารางเสริมของแต่ละฟังก์ชัน

ตารางกลุ่มนี้มีแถวเฉพาะเมื่อบริษัทใช้ฟังก์ชันนั้น ถ้าค้นแล้วไม่พบแถว แปลว่ายังไม่มีใครกรอก ไม่ใช่ข้อมูลเสีย

```flow
caption: ตารางที่ต่อจาก MARA และ MARC บาร์โค้ด (MEAN) ต่อจากหน่วยนับใน MARM เพราะแต่ละหน่วยมีบาร์โค้ดของตัวเอง
colW: 190
gapX: 96
nodes:
  - {id: mara, at: [0, 1], t: MARA, s: "ทั้ง client", k: table, fields: ["*MATNR"]}
  - {id: marm, at: [1, 0], t: MARM, s: "หน่วยทางเลือก", k: table, fields: ["*MATNR", "*MEINH Unit", "UMREZ / UMREN"]}
  - {id: mean, at: [2, 0], t: MEAN, s: "บาร์โค้ดหลายตัว", k: table, fields: ["*MATNR, MEINH", "*LFNUM No.", "EAN11 EAN/UPC"]}
  - {id: mlan, at: [1, 1], t: MLAN, s: "ภาษี", k: table, fields: ["*MATNR", "*ALAND Country", "TAXM1 Tax class. mat."]}
  - {id: mlgn, at: [1, 2], t: MLGN, s: "ต่อ warehouse", k: table, fields: ["*MATNR", "*LGNUM Whse no."]}
  - {id: mlgt, at: [2, 2], t: MLGT, s: "ต่อ storage type", k: table, fields: ["*MATNR, LGNUM", "*LGTYP Stor. type"]}
  - {id: marc, at: [0, 3], t: MARC, s: "ต่อ plant", k: table, fields: ["*MATNR", "*WERKS"]}
  - {id: mkal, at: [1, 3], t: MKAL, s: "Production version", k: table, fields: ["*MATNR, WERKS", "*VERID Version"]}
  - {id: mapr, at: [1, 4], t: MAPR, s: "เลขอ้างไป PROP", k: table, fields: ["*MATNR, WERKS", "PNUM1 Pointer"]}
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
| `MLEA` | MEINH, LIFNR, LFNUM | บาร์โค้ดที่ผู้ขายแต่ละรายพิมพ์มาบนสินค้า |
| `MAEX` | ALAND, GEGRU | รหัสควบคุมการส่งออก แยกตามประเทศต้นทาง |
| `MAPE` | WERKS, GZOLX | สิทธิ์ลดหย่อนภาษีศุลกากร แยกตามเขตการค้า |
| `QMAT` | WERKS, ART | ชนิดการตรวจคุณภาพ (inspection type) ที่เปิดใช้ในแต่ละ plant |
| `MDMA` | BERID | ค่า MRP แยกตาม MRP area (พื้นที่วางแผนย่อยใน plant) ถ้ามีแถว ระบบใช้ค่านี้แทนค่าใน MARC |
| `MVER` | WERKS, GJAHR, PERKZ, ZAHLR | ยอดเบิกใช้รายงวด หนึ่งแถวเก็บได้ 13 งวด |
| `MCH1`, `MCHA` | CHARG หรือ WERKS, CHARG | ข้อมูลของ batch แต่ละล็อต อ่าน MCH1 ถ้าบริษัทคุม batch ที่ระดับวัสดุขึ้นไป อ่าน MCHA ถ้าคุมราย plant (บทที่ 21) |
| `CKMLHD` | ใช้ KALNR เป็นคีย์แทน MATNR | ระเบียนหลักของ material ledger ซึ่งเก็บมูลค่าสต็อกได้หลายสกุลเงิน ต่อกับ MBEW ด้วย `MBEW-KALN1` |

::: note MPOP, MPGD และ MFHM เปิดด้วย SE16N ไม่ได้
สามชื่อนี้ขึ้นมาเมื่อกด F1 ที่ช่องบนจอ แต่เป็นแค่โครงสร้างของหน้าจอ (structure) ไม่ใช่ตารางที่เก็บข้อมูล [@ds-mpop] ให้ไปหาข้อมูลจริงตามนี้

- `MPOP` ของแท็บ Forecasting: เปิด `MAPR` เอาเลขใน `MAPR-PNUM1` ไปค้นใน `PROP` [@ds-mapr]
- `MPGD` ของช่อง Planning material: เปิด `PGMI`
- `MFHM` ของเครื่องมือ (PRT): เปิด `CRFH` ซึ่งต่อกับวัสดุผ่าน `CRVM_A`
:::

ผังของตาราง classification (KSSK, AUSP, CABN) อยู่บทที่ 6

## ตารางที่ไม่มีฟิลด์ MATNR

ประวัติการแก้ ข้อความยาว และ classification เก็บในตารางกลางที่ข้อมูลอื่นทั้งระบบใช้ร่วมกัน ตารางกลุ่มนี้จึงไม่มีฟิลด์ MATNR เลขวัสดุไปอยู่ในฟิลด์ชื่ออื่น เช่น OBJECTID

```flow
caption: สามเรื่องที่เลขวัสดุอยู่ในฟิลด์ชื่ออื่น (ประวัติการแก้ ข้อความยาว classification)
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

### ประวัติการแก้: CDHDR และ CDPOS

ถ้าดูวัสดุทีละตัว ใช้ `MM04` ง่ายที่สุด (บทที่ 13) ใช้สองตารางนี้เมื่อต้องค้นหลายวัสดุพร้อมกัน ระบบบันทึกการแก้ใน material master ให้เอง การแก้ที่ Save พร้อมกันรวมเป็นเอกสารหนึ่งใบ และเก็บทั้งค่าก่อนและหลังแก้ [@help-4715c453]

1. เปิด `SE16N` ตาราง `CDHDR` ใส่ OBJECTCLAS = MATERIAL และ OBJECTID = เลขวัสดุ กด F8 แล้วจดเลขในคอลัมน์ CHANGENR ของวันที่สนใจ
2. เปิด `SE16N` ตาราง `CDPOS` ใส่ OBJECTCLAS, OBJECTID และ CHANGENR ชุดเดียวกัน
3. อ่าน `CDPOS-FNAME` ว่าแก้ฟิลด์ไหน และ `CDPOS-TABKEY` ว่าแก้แถวไหน TABKEY เริ่มด้วย client เช่น 100 ต่อด้วยเลขวัสดุที่เติมช่องว่างจนเต็มความยาว แล้วจึงเป็น plant เช่น 1000

อย่าค้น `CDPOS` ด้วย TABNAME อย่างเดียว ระบบต้องอ่านทั้งตาราง และตารางนี้ใหญ่ที่สุดตัวหนึ่งของระบบ ใน ECC `CDPOS` ยังเป็น cluster table [@ds-cdpos] คือเก็บหลายแถวรวมเป็นก้อนเดียว จึงนำไปต่อกับตารางอื่น (join) ใน `SQVI` หรือ ABAP SQL ไม่ได้ ระบบที่รันบน SAP HANA รวมทั้ง 1605 อาจแปลงเป็นตารางธรรมดาแล้ว ดูชนิดของตารางใน `SE11` ก่อน

### ข้อความยาว: STXH และ STXL

`STXH` บอกว่ามีข้อความหรือไม่ ใครแก้ และแก้เมื่อไร ส่วนเนื้อความใน `STXL` ถูกบีบอัดไว้ เปิดด้วย `SE16N` แล้วอ่านไม่ออก ต้องอ่านด้วยโปรแกรมที่เรียก function module READ_TEXT (โค้ดอยู่บทที่ 24)

ช่อง TDOBJECT บอกชนิดของข้อความ ข้อความพื้นฐานและ PO text ใช้ MATERIAL ข้อความขายใช้ MVKE และข้อความ MRP ใช้ MDTXT [@help-6a317abf] สำหรับข้อความขาย TDNAME คือเลขวัสดุที่เติมช่องว่างจนเต็มความยาว ต่อด้วย Sales Org และ Distr. Channel ก่อนเขียนโค้ดให้เปิดแถวจริงใน `STXH` ดูว่าระบบของคุณเว้นกี่ตัว รายการ text ID (TDID) ทั้งหมดอยู่บทที่ 6

ตัวอย่างคำถามที่ `STXH` ตอบได้คือ วัสดุไหนยังไม่มี PO text ภาษาไทย ให้ค้นด้วย TDOBJECT = MATERIAL, TDID = BEST และ TDSPRAS = TH จะได้ TDNAME ของวัสดุที่มีข้อความแล้ว นำไปเทียบกับรายการวัสดุ ROH ใน Excel ตัวที่ไม่อยู่ในรายการแรกคือตัวที่ยังขาด

## PSTAT, VPSTA และ LVORM

PSTAT กับ VPSTA บอกว่าวัสดุมี view อะไรแล้วบ้าง ส่วน LVORM บอกว่าถูกทำเครื่องหมายรอลบหรือไม่ เมื่อแผนกหนึ่งบันทึก view ของตัวเอง ระบบเติมรหัสหนึ่งตัวอักษรของแผนกนั้นให้ [@help-b414c453] รหัสทั้งหมดอยู่บทที่ 5

| ฟิลด์ | ระดับ | บอกอะไร |
|---|---|---|
| `MARA-VPSTA` | ทั้งวัสดุ | มี view อะไรแล้วบ้าง โดยรวมทุก plant ไว้ช่องเดียว |
| `MARA-PSTAT` | client | มี view อะไรที่เก็บข้อมูลระดับ client |
| `MARC-PSTAT` | plant | plant นี้มี view อะไร ใช้ช่องนี้ตรวจว่าสร้างครบหรือยัง |
| `MARD-PSTAT` | storage location | ที่เก็บนี้มี view อะไร |
| `MBEW-PSTAT` | valuation area | มี B (Accounting) หรือ G (Costing) แล้วหรือยัง |

`MVKE`, `MLGN` และ `MLGT` ไม่มีฟิลด์ PSTAT ถ้าพบแถวก็แปลว่ามี view นั้นแล้ว ส่วน `MLAN` ใช้วิธีนี้ไม่ได้ เพราะแถวเดียวกันเก็บทั้งภาษีฝั่งขายและฝั่งซื้อ (`MLAN-TAXIM`)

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
        - [PK-CARTON-001, {v: KEDLBG, n: 1}, ""]
  - group: MARC
    table:
      sel: false
      cols: [{h: Material, w: 16}, {h: Plnt, w: 6}, {h: Maint. status, w: 18}, {h: MS, w: 4}, {h: DF plant level, w: 14}]
      rows:
        - [PK-CARTON-001, "1000", EDLBG, "", ""]
        - [PK-CARTON-001, "1100", {v: EDL, n: 2}, "", ""]
  - group: MBEW
    table:
      sel: false
      cols: [{h: Material, w: 16}, {h: ValA, w: 6}, {h: ValCl, w: 6}, {h: Pr., w: 4}, {h: MovAvgPrice, w: 12, r: true}, {h: Maint. status, w: 18}]
      rows:
        - [PK-CARTON-001, "1000", {v: "3050", n: 3}, V, "30.00", BG]
notes:
  - "มีตัว B เพราะ plant 1000 มี Accounting view ช่องนี้ไม่บอกว่า plant ไหนขาด"
  - "plant 1100 ไม่มีตัว B แปลว่ายังไม่มี Accounting view จึงรับของเข้า plant นี้ไม่ได้"
  - "ตรวจซ้ำที่ MBEW ได้แถวของ 1000 แถวเดียว ตรงกับที่ MARC บอก"
```

เรื่องที่ต้องระวังเมื่ออ่านสามฟิลด์นี้

- **ค้นด้วย `*B*`** PSTAT เก็บรหัสหลายตัวติดกันในช่องเดียว ถ้าใส่ `B` ตัวเดียวจะได้เฉพาะแถวที่มีรหัส B รหัสเดียว ส่วนลำดับของตัวอักษรไม่มีความหมาย
- **มีรหัสแล้วอาจยังกรอกไม่ถูก** วัสดุที่เปิด Accounting แล้วแต่ราคายังเป็น 0.00 ก็มี B
- **X และ Z** คือ view ยอดสต็อกระดับ plant และ storage location ซึ่งดูได้อย่างเดียว [@help-b414c453] อย่าใช้สองตัวนี้ตัดสินว่ามีของหรือไม่ ให้ดูยอดในตารางสต็อก ค่า PSTAT ในรูปของเล่มนี้แสดงเฉพาะรหัสที่แผนกบันทึกเอง จึงไม่ใส่ X กับ Z แม้วัสดุจะมีสต็อก ในระบบจริงอาจเห็นสองตัวนี้ปนอยู่ ซึ่งไม่กระทบการตรวจว่า view ครบหรือไม่
- **LVORM = X แปลว่ารอลบ ข้อมูลยังอยู่ครบ** แต่ละระดับมีช่องของตัวเอง คือ `MARA-LVORM`, `MARC-LVORM`, `MARD-LVORM`, `MVKE-LVORM` และ `MBEW-LVORM` รายงานที่กรองเฉพาะ MARA จึงยังแสดงวัสดุที่เลิกใช้แล้วใน plant เดียว วิธีตั้งและถอดเครื่องหมายอยู่บทที่ 15

## สต็อก มูลค่า และประวัติรายงวด

SAP เก็บยอดสต็อกแยกหลายตาราง ตามว่าใครเป็นเจ้าของและของอยู่กับใคร [@help-3362167795] ของที่ต้องแยกเจ้าของหรือผู้ถือเรียกว่า special stock มีรหัสอยู่ในคอลัมน์ SOBKZ ยอดที่เบิกใช้ได้ (unrestricted) ของแต่ละตารางอยู่ในฟิลด์คนละชื่อ

| ตาราง | ของแบบไหน | SOBKZ | ฟิลด์ยอดที่เบิกใช้ได้ | มูลค่าดูที่ |
|---|---|---|---|---|
| `MARD` | ของเรา อยู่ในที่เก็บของเรา | ว่าง | `MARD-LABST` | `MBEW` |
| `MCHB` | เหมือน MARD แต่แยกตาม batch | ว่าง | `MCHB-CLABS` | `MBEW` |
| `MARC` | ของเรา อยู่ระหว่างโอนข้าม plant | ว่าง | ยังเบิกไม่ได้ ยอดระหว่างทางอยู่ `MARC-UMLMC`, `MARC-TRAME` | `MBEW` |
| `MSLB` | ของเรา อยู่ที่ผู้รับจ้างผลิต (subcontractor) | O | `MSLB-LBLAB` | `MBEW` |
| `MSKU` | ของเรา ฝากไว้ที่ลูกค้า | V, W | `MSKU-KULAB` | `MBEW` |
| `MSKA` | ของเรา กันไว้ให้ sales order | E | `MSKA-KALAB` | `EBEW` ถ้าตีราคาแยกตามใบขาย ถ้าไม่แยกดู `MBEW` |
| `MSPR` | ของเรา กันไว้ให้โครงการ | Q | `MSPR-PRLAB` | `QBEW` ถ้าตีราคาแยกตามโครงการ ถ้าไม่แยกดู `MBEW` |
| `MKOL` | ของผู้ขาย ฝากไว้ในคลังเรา | K, M | `MKOL-SLABS` | ไม่มีมูลค่า เพราะยังไม่ใช่ของเรา |

ผลรวมของ `MARD` จึงไม่จำเป็นต้องเท่ากับ `MBEW-LBKUM` ของที่อยู่กับผู้รับจ้างและของระหว่างทางนับรวมใน MBEW แต่ไม่มีใน MARD ก่อนสรุปว่าข้อมูลผิด ให้ทำตามลำดับนี้

1. รวมทุกตารางข้างบนที่ดูมูลค่าใน `MBEW`
2. ในแต่ละตาราง รวมทุกสถานะที่มีมูลค่า ของ MARD คือ `MARD-LABST`, `MARD-UMLME`, `MARD-INSME`, `MARD-EINME` และ `MARD-SPEME` ส่วน `MARD-RETME` (blocked stock returns) ไม่มีมูลค่า [@help-3362167795]
3. ถ้ารวมครบแล้วยังไม่ตรง ให้รัน `MB5K` ซึ่งตรวจความสอดคล้องของยอดให้

ของที่อยู่ระหว่างทางเก็บคนละที่ตามวิธีโอน [@help-3362167795]

| ที่เก็บยอด | เกิดจาก | หมดไปเมื่อ |
|---|---|---|
| `MARC-UMLMC` (stock in transfer) | โอนข้าม plant สองขั้นโดยไม่มี PO ต้นทางโพสต์ 303 | ปลายทางโพสต์ 305 |
| `MARC-TRAME` (stock in transit) | โอนด้วย stock transport order ต้นทางโพสต์ 351 หรือ 641 | ปลายทางรับด้วย 101 |
| `MSTB` ของทั่วไป, `MSTE` ของที่กันไว้ให้ใบขาย, `MSTQ` ของที่กันไว้ให้โครงการ | การโอนหรือส่งของแบบ valuated stock in transit ซึ่งกำหนดได้ว่ากรรมสิทธิ์เปลี่ยนมือตอนไหน ฝั่งต้นทางใช้ special stock T [@help-ee045184] | ตามขั้นตอนที่ตั้งไว้ (ภาคผนวก C) |

สองช่องแรกอยู่ในแถวของ plant ปลายทาง (บทที่ 17) ถ้าหาของที่ออกจากระยองแล้วยังไม่ถึงบางนา ให้เปิด `MARC` ของ plant 1100 ส่วนตารางกลุ่ม `MSTB` มีตั้งแต่ release 605 และมีข้อมูลเฉพาะบริษัทที่ใช้การโอนแบบนั้น ถ้าเปิดแล้วว่างก็ไม่ต้องนำมารวม

ยอดของงวดที่ผ่านมาอยู่ในตารางที่ชื่อลงท้ายด้วย H คือ `MBEWH`, `MARCH`, `MARDH`, `MCHBH` และตารางของ special stock เช่น `MSLBH` งวดที่ไม่มีการเคลื่อนไหวจะไม่มีแถว วิธีหายอดสิ้นงวดจากตารางเหล่านี้อยู่บทที่ 15

## เอกสารที่อ้างเลขวัสดุ

ก่อนเลิกใช้วัสดุตัวหนึ่ง ใช้ตารางนี้ไล่ดูว่ายังมีเอกสารหรือข้อมูลหลักใดอ้างถึงอยู่ คอลัมน์สุดท้ายบอกแถวที่ควรตัดออกจากผล และที่อยู่ของข้อมูลที่ต้องเปิดต่อ

| เอกสารหรือข้อมูล | ตาราง | คีย์ | ฟิลด์วัสดุ | แถวที่ต้องตัดออก และข้อมูลที่ต้องดูต่อ |
|---|---|---|---|---|
| ใบขอซื้อ (PR) | `EBAN` | BANFN, BNFPO | `EBAN-MATNR` | ตัด `EBAN-LOEKZ` = X (ลบแล้ว) และ `EBAN-EBAKZ` = X (ปิดแล้ว) |
| ใบสั่งซื้อ (PO) | `EKPO` | EBELN, EBELP | `EKPO-MATNR` | ตัด `EKPO-LOEKZ` ที่ไม่ว่าง ถ้าหา PO ค้างรับให้ตัด `EKPO-ELIKZ` = X (รับครบแล้ว) ด้วย |
| Info record (เงื่อนไขซื้อของผู้ขายแต่ละราย) | `EINA` | INFNR | `EINA-MATNR` | ราคาอยู่ใน `EINE` แยกตาม purchasing org |
| Source list (ผู้ขายที่อนุมัติให้ซื้อ) | `EORD` | MATNR, WERKS, ZEORD | `EORD-MATNR` | ดูว่าวันนี้อยู่ในช่วง `EORD-VDATU` ถึง `EORD-BDATU` หรือไม่ |
| ใบจองของ และชิ้นส่วนของใบสั่งผลิต | `RESB` | RSNUM, RSPOS, RSART | `RESB-MATNR` | ตัด `RESB-XLOEK` = X (ลบแล้ว) และ `RESB-KZEAR` = X (เบิกครบแล้ว) |
| เอกสารวัสดุ | `MSEG` | MBLNR, MJAHR, ZEILE | `MSEG-MATNR` | การโอนมีสองบรรทัด ดู `MSEG-SHKZG` ค่า S คือเข้า H คือออก |
| ใบแจ้งหนี้ผู้ขาย | `RSEG` | BELNR, GJAHR, BUZEI | `RSEG-MATNR` | หัวเอกสารอยู่ `RBKP` เลข PO อยู่ `RSEG-EBELN`, `RSEG-EBELP` |
| ใบตรวจนับ | `ISEG` | IBLNR, GJAHR, ZEILI | `ISEG-MATNR` | หัวเอกสารอยู่ `IKPF` |
| ชิ้นส่วนใน BOM | `STPO` | STLTY, STLNR, STLKN, STPOZ | `STPO-IDNRK` | กรองเฉพาะ `STPO-STLTY` = M แล้วหาวัสดุตัวแม่ที่ `MAST` |
| วัสดุตัวแม่ของ BOM | `MAST` | MATNR, WERKS, STLAN, STLNR, STLAL | `MAST-MATNR` | ชิ้นส่วนอยู่ `STPO` ต่อด้วย `MAST-STLNR` |
| Routing (ขั้นตอนผลิต) | `MAPL` | MATNR, WERKS, PLNTY, PLNNR ... | `MAPL-MATNR` | ตัด `MAPL-LOEKZ` = X |
| แผนขายล่วงหน้า (PIR) | `PBIM` | MATNR, WERKS, BEDAE, VERSB, PBDNR | `PBIM-MATNR` | จำนวนอยู่ `PBED` ต่อด้วย `PBIM-BDZEI` |
| Planned order (คำเสนอผลิตหรือซื้อจาก MRP) | `PLAF` | PLNUM | `PLAF-MATNR` | plant อยู่ `PLAF-PLWRK` |
| ผลการรัน MRP (MRP list) | `MDKP` | DTART, MATNR, PLWRK, PLSCN | `MDKP-MATNR` | รายการอยู่ `MDTB` ต่อด้วย `MDKP-DTNUM` ถ้าใช้ MRP Live ตารางนี้ไม่อัปเดต เพราะไม่สร้าง MRP list [@help-1d4ee551] |
| ใบสั่งผลิต | `AFPO` | AUFNR, POSNR | `AFPO-MATNR` | ถ้าหาใบที่ยังรับเข้าไม่ครบ ให้ตัด `AFPO-ELIKZ` = X |
| ใบขาย | `VBAP` | VBELN, POSNR | `VBAP-MATNR` | ตัด `VBAP-ABGRU` ที่ไม่ว่าง (ถูกปฏิเสธ) ใบค้างดู `VBUP-GBSTA` ซึ่ง S/4HANA (ไม่รวม 1605) ย้ายมาอยู่ใน VBAP (บทที่ 20) |
| ใบส่งของ | `LIPS` | VBELN, POSNR | `LIPS-MATNR` | ใบที่ยังไม่ตัดสต็อกดู `VBUP-WBSTA` ซึ่ง S/4HANA (ไม่รวม 1605) ย้ายมาอยู่ใน LIPS |
| ใบแจ้งหนี้ลูกค้า | `VBRP` | VBELN, POSNR | `VBRP-MATNR` | หัวเอกสารอยู่ `VBRK` ตัด `VBRK-FKSTO` = X (ถูกยกเลิก) |
| รหัสที่ลูกค้าเรียกวัสดุของเรา | `KNMT` | VKORG, VTWEG, KUNNR, MATNR | `KNMT-MATNR` | รหัสของลูกค้าอยู่ `KNMT-KDMAT` |
| Inspection lot (ใบตรวจคุณภาพ) | `QALS` | PRUEFLOS | `QALS-MATNR` | plant อยู่ `QALS-WERK` |
| Cost estimate (ผลคำนวณต้นทุน) | `KEKO` | BZOBJ, KALNR, KALKA, KADKY ... | `KEKO-MATNR` | สถานะอยู่ `KEKO-FEH_STA` |
| เอกสารบัญชีของวัสดุ | `BSIM` | MATNR, BWKEY, BWTAR, BELNR ... | `BSIM-MATNR` | จำนวนกับมูลค่าอยู่ `BSIM-MENGE`, `BSIM-DMBTR` |

`STPO-IDNRK` กับ `PLAF-PLWRK` เป็นสองฟิลด์ที่คนหาไม่เจอบ่อยที่สุด เพราะค้นด้วยคำว่า MATNR หรือ WERKS

### ตารางผู้ขาย ลูกค้า และราคาที่ใช้ต่อ

`EINA` เก็บแค่เลขผู้ขาย และ `KNMT` เก็บแค่เลขลูกค้า ถ้ารายงานต้องแสดงชื่อ เงื่อนไขชำระเงิน หรือราคาที่ใช้ ณ วันใดวันหนึ่ง ให้ต่อตารางเหล่านี้ ทุกตารางมี MANDT เป็นคีย์ตัวแรกด้วย

| ตาราง | เก็บอะไร | คีย์ | ต่อจาก |
|---|---|---|---|
| `LFA1` | ผู้ขายระดับ client: ชื่อ `LFA1-NAME1`, ห้ามซื้อ `LFA1-SPERM`, รอลบ `LFA1-LOEVM` | LIFNR | `EINA-LIFNR`, `EKKO-LIFNR` |
| `LFM1` | ผู้ขายราย purchasing org.: สกุลเงิน `LFM1-WAERS`, เงื่อนไขชำระเงิน `LFM1-ZTERM`, ห้ามซื้อ `LFM1-SPERM` | LIFNR, EKORG | `EINA-LIFNR` คู่กับ `EINE-EKORG` |
| `KNA1` | ลูกค้าระดับ client: ชื่อ `KNA1-NAME1`, รอลบ `KNA1-LOEVM` | KUNNR | `KNMT-KUNNR`, `VBAK-KUNNR` |
| `KNVV` | ลูกค้ารายช่องทางขาย: กลุ่มลูกค้า `KNVV-KDGRP`, plant ที่ส่งของ `KNVV-VWERK`, เงื่อนไขชำระเงิน `KNVV-ZTERM` | KUNNR, VKORG, VTWEG, SPART | `KNMT` ใช้ KUNNR, VKORG, VTWEG |
| `A018` | ช่วงวันที่ของราคาซื้อใน info record ราย purchasing org. | KAPPL, KSCHL, LIFNR, MATNR, EKORG, ESOKZ, DATBI | `EINA` กับ `EINE` |
| `A017` | เหมือน `A018` แต่ราย plant | เพิ่ม WERKS ต่อจาก EKORG | `EINA` กับ `EINE` |
| `A304` | ช่วงวันที่ของราคาขายรายวัสดุ (บทที่ 20) | KAPPL, KSCHL, VKORG, VTWEG, MATNR, KFRST, DATBI | `MVKE` |
| `KONH` | หัวของราคาแต่ละแถว: condition type, วันที่ | KNUMH | KNUMH ของตาราง A ข้างบน |
| `KONP` | จำนวนเงิน `KONP-KBETR` ต่อ `KONP-KPEIN` ในหน่วย `KONP-KMEIN` | KNUMH, KOPOS | KNUMH ของตาราง A ข้างบน |
| `T052` | จำนวนวันของเงื่อนไขชำระเงิน คำอธิบายอยู่ `T052U` | ZTERM, ZTAGG | `LFM1-ZTERM`, `KNVV-ZTERM` |

ตัวอย่าง หาราคาซื้อของ RM-STEEL-001 จากผู้ขาย 100001 ณ วันที่ 28.12.2026

1. `EINA` ใส่ MATNR กับ LIFNR ได้เลข info record ในช่อง INFNR
2. `EINE` ใส่ INFNR กับ EKORG 1000 แล้วดูช่อง `EINE-WERKS` ถ้ามีค่า ราคาอยู่ใน `A017` ถ้าว่าง ราคาอยู่ใน `A018` ถ้าได้ทั้งสองแบบ ให้ใช้แถวของ plant ที่จะซื้อ
3. ตัวอย่างนี้ WERKS เป็น 1000 จึงเปิด `A017` ใส่ KAPPL = M (งานจัดซื้อ), KSCHL = PB00, LIFNR, MATNR, EKORG, WERKS และ ESOKZ = 0 จากนั้นกรองวันที่สองช่อง ช่อง `A017-DATAB` เลือก Option เป็น ≤ ช่อง `A017-DATBI` เลือก Option เป็น ≥ แล้วใส่ 28.12.2026 ทั้งคู่ จะได้แถวเดียวพร้อมเลข KNUMH
4. `KONP` ใส่ KNUMH แล้วดูแถวที่ KSCHL เป็น PB00 ได้ 48,000.00 ต่อ 1 TO หารเป็น KG ได้ 48.00 แถวอื่นถ้ามีคือส่วนลดหรือค่าขนส่งของราคาชุดเดียวกัน ถ้าทำข้อ 3 ด้วยวันที่ 01.01.2027 จะได้ 50,000.00 ตามราคาใหม่ในบทที่ 7

เรื่องที่ทำให้รายงานราคาผิดบ่อย

- **ใช้ `EINE-NETPR` แทนราคาตามวันที่** ช่องนี้เก็บได้ราคาเดียว และมีแค่วันสิ้นสุดใน `EINE-PRDAT` ถ้าผู้ขายมีหลายช่วงราคา ให้อ่านจาก `KONP`
- **ลืมกรองวันที่** วัสดุหนึ่งตัวมีแถวใน `A017` เท่ากับจำนวนช่วงราคา และให้ตัดแถวที่ `KONP-LOEVM_KO` = X ออกด้วย
- **ลืมหารด้วย `KONP-KPEIN`** ราคาอาจตั้งต่อ 100 หรือ 1,000 หน่วย
- **ต่อ `KNMT` กับ `KNVV` แล้วได้แถวเกิน** ตาราง KNMT ไม่มีช่อง SPART (division) ถ้าลูกค้ามีหลาย division รายงานจะได้หลายแถวต่อหนึ่งวัสดุ ให้เทียบ SPART กับ `MARA-SPART` หรือกำหนดค่าเดียว
- **ใช้ `A017` หรือ `A018` ใน join บน ECC** สองตารางนี้เป็น pooled table [@ds-a017; @ds-a018] คือหลายตารางเก็บรวมในตารางใหญ่ตัวเดียวบนฐานข้อมูล จึง join ใน `SQVI` หรือ ABAP SQL ไม่ได้ ข้อจำกัดนี้เหมือนกับของ `CDPOS` ให้อ่านแยกก่อนแล้วค่อยจับคู่

::: s4 ผู้ขาย ลูกค้า และราคาใน S/4HANA
- ผู้ขายและลูกค้าสร้างที่ `BP` (บทที่ 16) แต่ข้อมูลยังอ่านจาก `LFA1`, `LFM1`, `KNA1` และ `KNVV` ได้
- S/4HANA 1809 ขึ้นไป (ABAP release 7.53) ต่อ join กับ `A017` และ `A018` ได้ เพราะไม่มี pooled table แล้ว ตารางเดิมถูกแปลงเป็นตารางธรรมดา [@abap-news753] ถ้าใช้ S/4HANA ที่เก่ากว่านั้น ให้อ่านแยกเหมือน ECC
- SAP แนะนำ CDS view สำหรับโค้ดใหม่ คือ I_Supplier, I_SupplierPurchasingOrg, I_Customer, I_CustomerSalesArea และ I_SlsPrcgConditionRecord สำหรับราคาฝั่งขาย [@rel-partner]
:::

## หาตารางต่อเองด้วย SE11

ฟิลด์ที่เก็บเป็นรหัสเกือบทุกช่องมี check table คือตารางที่เก็บรายการรหัสที่ใช้ได้ ถ้าเห็นรหัสแล้วไม่รู้ความหมาย ให้เปิด `SE11` เลือก Database table ใส่ชื่อตาราง เช่น MARC แล้วกด Display จากนั้นเปิดแท็บ Entry help/check ชื่อในคอลัมน์ Check table คือตารางที่ต้องเปิดต่อ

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
  - "กดแล้วระบบวาดผังความสัมพันธ์กับตารางอื่นให้ มีประโยชน์เมื่อเจอตารางที่ไม่เคยเห็น"
  - "check table ของ MATNR คือ MARA แปลว่าเลขวัสดุใน MARC ต้องมีใน MARA ก่อนเสมอ"
  - "`T438A` เก็บแค่รหัส ชื่อเต็มอยู่ในตารางข้อความ ซึ่งมักใช้ชื่อคล้ายกันและลงท้ายด้วย T ในที่นี้คือ `T438T`"
```

ตารางนี้รวมรหัสที่ใช้บ่อยไว้ให้ คอลัมน์สุดท้ายคือที่ที่ทีม config เพิ่มหรือแก้รหัส (บทที่ 23)

| ฟิลด์ | Check table | ตารางข้อความ | ตั้งค่าที่ |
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

การต่อสองตารางเรียกว่า join มีสองแบบ inner join เก็บเฉพาะแถวที่มีคู่ทั้งสองฝั่ง ส่วน left outer join เก็บทุกแถวของตารางแรกไว้ แม้ตารางที่สองไม่มีคู่ [@help-4e500d16] ถ้าเลือกผิดแบบ วัสดุบางตัวจะหายจากรายงานโดยไม่มีข้อความเตือน

| ต่ออะไร | เงื่อนไข | ข้อควรระวัง |
|---|---|---|
| MARA กับ MAKT | MATNR และ SPRAS = ภาษาเดียว | ใช้ left outer join ไม่อย่างนั้นวัสดุที่ไม่มีคำอธิบายภาษานั้นจะหาย |
| MARA กับ MARC | MATNR | ถ้าใช้ inner join วัสดุที่ยังไม่มี plant จะหาย |
| MARC กับ MARD | MATNR, WERKS | แถวของ MARC ซ้ำตามจำนวน SLoc จึงห้ามบวกค่าระดับ plant เช่น safety stock |
| MARC กับ MBEW | MATNR และ BWKEY ที่ได้จาก `T001W-BWKEY` | ใช้ BWKEY = WERKS ได้เฉพาะระบบที่ valuation area คือ plant |
| MBEW เฉพาะแถวหลัก | เพิ่ม BWTAR = ว่าง | วัสดุที่ใช้ split valuation (แยกราคาหลายชุดในรหัสเดียว บทที่ 11) มีทั้งแถวรวมและแถวย่อย ถ้าไม่กรอง ยอดจะเป็นสองเท่า |
| MBEW กับบริษัท | BWKEY = `T001K-BWKEY` แล้วอ่าน `T001K-BUKRS` | MBEW ไม่มีฟิลด์ company code |
| MARA กับ MARM | MATNR และ MEINH = หน่วยที่ต้องการ | MARM มีแถวของหน่วยฐานเสมอ ถ้าไม่ระบุหน่วยจะได้หลายแถวต่อวัสดุ |
| MARA กับ KSSK | OBJEK = MATNR และ KLART = 001 | KLART 023 เป็น class ของ batch ถ้าไม่เจอแถว OBJEK อาจเป็นเลขภายในจาก `INOB` (บทที่ 6) |
| KSSK กับ AUSP | OBJEK, MAFID, KLART | ถ้าใส่ OBJEK อย่างเดียว ค่าจากหลาย class type จะปนกัน |
| MAST กับ STPO | STLNR และ STLTY = M | STPO ไม่มีเลขวัสดุตัวแม่และเลข alternative ถ้า BOM มีหลาย alternative ให้ต่อผ่าน `STAS` (STLTY, STLNR, STLAL, STLKN) ไม่อย่างนั้นชิ้นส่วนของแต่ละ alternative จะปนกัน |

::: case รายงานมูลค่าสต็อกสูงกว่าบัญชี
**อาการ** รายงานมูลค่าสต็อกที่บริษัทเขียนเองบอกว่า plant 1000 มี 5.1 ล้าน แต่ `MB5L` (รายงานมาตรฐานที่เทียบมูลค่าสต็อกกับบัญชี) บอก 4.6 ล้าน เทียบรายวัสดุแล้วต่างกันอยู่ตัวเดียว

**ตรวจ** เปิด `SE16N` ตาราง `MBEW` ใส่วัสดุตัวนั้น เจอสามแถว คือแถวที่ `MBEW-BWTAR` ว่าง แถว LOCAL และแถว IMPORT แถวที่ว่างมีมูลค่า 0.5 ล้าน เท่ากับสองแถวหลังรวมกัน

**สาเหตุ** วัสดุตัวนี้ใช้ split valuation แถวที่ BWTAR ว่างเป็นผลรวมของแถวย่อยอยู่แล้ว แต่รายงานบวกทั้งสามแถว

**แก้** เพิ่มเงื่อนไข BWTAR = ว่าง ถ้าต้องการยอดรวม หรือ BWTAR ไม่ว่าง ถ้าต้องการแยกราคา
:::

## ลองทำใน SE16N และ SQVI

หัวข้อนี้ลองตอบสองคำถาม ข้อแรกใช้ตารางเดียว ข้อที่สองต้องต่อสองตาราง ส่วนวิธีหาวัสดุที่ไม่มี Accounting view อยู่บทที่ 27

### วัสดุไหนติดสถานะ

Material status คือรหัสที่ใช้ห้ามหรือเตือนเมื่อมีคนนำวัสดุไปใช้ (บทที่ 15)

1. เปิด `SE16N` พิมพ์ MARC ในช่อง Table แล้วกด Enter ระบบแสดงฟิลด์ทั้งหมดของตารางไว้ใต้หัวข้อ Selection Criteria
2. ลบ 500 ในช่อง Maximum No. of Hits ออก ถ้าปล่อยไว้ ระบบจะแสดงไม่เกิน 500 แถวแม้ของจริงมีมากกว่า
3. กรอกสามฟิลด์ตามรูป (TG-LOCK-014 คือรหัสซ้ำที่สมมติขึ้นในบทที่ 27) แล้วกด Online (F8) ระบบเปิดจอผลลัพธ์ ถ้าไม่มีแถวใดเข้าเงื่อนไขจะขึ้นข้อความว่าไม่พบข้อมูล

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
        - [NV-GLOVE-001, "1000", "04", {v: 01.01.2027, n: 3}, ND, EDL]
        - [TG-LOCK-014, "1000", "03", 15.12.2026, VB, EDLVB]
notes:
  - "กดไอคอนในคอลัมน์ Option แล้วเลือกเครื่องหมายไม่เท่ากับ ปล่อย Fr.Value ว่างไว้ เงื่อนไขนี้แปลว่าช่องสถานะต้องมีค่า"
  - "เลือกเครื่องหมายเท่ากับแล้วปล่อยว่าง เพื่อเอาเฉพาะแถวที่ยังไม่ติดเครื่องหมายรอลบ ถ้าไม่เลือก Option ระบบจะไม่กรองช่องนี้"
  - "สมมติวันนี้คือ 25.12.2026 สถานะของถุงมือจึงยังไม่มีผลจนกว่าจะถึง 01.01.2027 ถ้าดูแต่คอลัมน์ MS จะเข้าใจผิดว่าถูกห้ามใช้แล้ว"
```

สถานะมีสี่ช่องแยกกัน รูปนี้ดูแค่ช่องระดับ plant ให้ทำซ้ำที่ตาราง `MARA` กับช่อง `MARA-MSTAE` และ `MARA-MSTAV` และที่ตาราง `MVKE` กับช่อง `MVKE-VMSTA` รหัส 03 (กำลังเลิกใช้) กับ 04 (หยุดซื้อหยุดผลิต) มาจากชุดตัวอย่างในบทที่ 15 รหัสของบริษัทคุณดูที่ `OMS4`

### วัสดุไหนยังไม่มี storage location

`SE16N` ดูได้ทีละตาราง จึงตอบคำถามแบบ "มีในตารางหนึ่งแต่ไม่มีในอีกตาราง" ไม่ได้ ให้ใช้ `SQVI` ซึ่งต่อสองตารางแล้วออกเป็นรายงานได้โดยไม่ต้องเขียนโปรแกรม

1. เปิด `SQVI` ใส่ชื่อ QuickView เช่น Z_NO_SLOC (ไม่เกิน 14 ตัวอักษร) แล้วกด Create ในหน้าต่างที่ขึ้นมา ใส่ Title เลือก Data source เป็น Table join เลือก Basis mode แล้วกด Enter [@help-4e564466] ระบบเปิดจอ Join Definition
2. กด Insert Table พิมพ์ `MARC` กด Enter แล้วกด Insert Table อีกครั้งพิมพ์ `MARD` ถ้ายังไม่มีเส้นโยง ให้กด Propose join conditions
3. ตรวจว่ามีเส้นโยงแค่สองเส้น คือ MATNR กับ MATNR และ WERKS กับ WERKS ถ้ามีเส้นอื่น ให้คลิกขวาที่เส้นนั้นแล้วเลือก Delete join condition
4. คลิกขวาที่เส้นใดเส้นหนึ่ง เลือก Display Join Condition เปลี่ยนชนิดเป็น Left-outer แล้วกด Enter ตรวจว่าทั้งสองเส้นเป็น Left-outer แล้วกด Back (F3) ระบบเก็บการต่อตารางไว้ใน QuickView ให้เอง [@help-4e500d16]
5. ที่แท็บเลือกฟิลด์ที่จะแสดง (List fields) เลือก MATNR, WERKS และ PSTAT ของ MARC กับ LGORT ของ MARD
6. ที่แท็บฟิลด์เงื่อนไข (Selection fields) เลือก WERKS กับ LVORM ของ MARC แล้วกด Save
7. กด Execute ระบบเปิดจอเงื่อนไข ใส่ plant 1000 ถึง 1100 ดับเบิลคลิกช่อง LVORM เลือกเครื่องหมายเท่ากับแล้วปล่อยว่าง เพื่อตัดแถวที่ติดเครื่องหมายรอลบ จากนั้นกด Execute (F8) อีกครั้งจะได้ผล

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
  - "ใส่ MARC ก่อนเสมอ เพราะ left outer join เก็บทุกแถวของตารางแรก"
  - "เส้นที่ระบบลากให้เป็น inner join ถ้าไม่เปลี่ยนชนิด วัสดุที่ไม่มี SLoc จะหายไปจากผล"
```

```sapgui
caption: ผลของ QuickView แถวที่คอลัมน์ SLoc ว่างคือวัสดุที่ยังไม่มี storage location (ตัดมาบางแถว)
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
        - [PK-CARTON-001, "1000", EDLBG, RM01]
        - [RM-STEEL-001, "1000", EDLBG, RM01]
notes:
  - "วัสดุ NLAG ไม่คุมสต็อก จึงไม่ต้องมี SLoc แถวนี้ปกติ"
  - "สองแถวนี้คุมสต็อกแต่ยังไม่มี SLoc ให้เพิ่มด้วย `MMSC` หรือ MM01 (บทที่ 10) ทั้งคู่เป็นตัวอย่าง extend ที่ยังทำไม่ครบ ถ้าทำ RM-STEEL-001 ครบตามบทที่ 5 PSTAT จะเป็น EDLBG และ SLoc เป็น FG01"
```

ถ้าอยากดูเฉพาะแถวที่ SLoc ว่าง ให้ดึงมาทั้ง plant แล้วกด Set Filter ที่จอผลลัพธ์ อย่าเลือก SLoc เป็นฟิลด์เงื่อนไข เพราะแถวที่ไม่มีคู่ใน MARD ฐานข้อมูลถือว่าเป็น null [@abap-join] คือไม่มีค่าเลย ซึ่งต่างจากค่าว่าง เงื่อนไข SLoc = ว่าง จึงหาไม่เจอ แม้จอผลลัพธ์จะแสดงเป็นช่องว่างเหมือนกัน

QuickView เป็นของส่วนตัว คนอื่นมองไม่เห็นและส่งต่อกันไม่ได้ [@help-4e56e44e] ถ้าทีมต้องใช้ทุกเดือน ให้แปลงเป็น SAP Query ซึ่งใช้ร่วมกันและย้ายข้ามระบบได้ โดยเปิด `SQ01` เลือก user group ที่คุณสังกัด แล้วเลือกเมนู Query > QuickView [@help-4e547c54] หรือให้ IT ทำเป็นรายงาน

## อ่านตารางตรงได้ แต่ห้ามเขียนตรง

การอ่านตารางเพื่อทำรายงานไม่มีผลกับข้อมูล แต่การเขียนตรงด้วย UPDATE, INSERT หรือแก้ใน SE16N จะข้ามการตรวจทั้งหมดของระบบ ไม่มีประวัติใน CDHDR และทำให้ยอดใน MARD, MBEW กับบัญชี G/L ไม่ตรงกัน

เอกสารของ SAP ระบุฟิลด์ที่โปรแกรมของลูกค้าห้าม update เอง คือฝั่งมูลค่า `MBEW-LBKUM`, `MBEW-SALK3`, `MBEW-SALKV`, `MBEW-VKSAL`, `MBEW-STPRS`, `MBEW-VERPR`, `MBEW-VPRSV` รวมถึงฟิลด์เดียวกันใน EBEW กับ QBEW และฝั่งจำนวนอย่าง `MARD-LABST`, `MARD-INSME`, `MARD-SPEME`, `MARC-TRAME`, `MCHB-CLABS` [@help-3362167838] ส่วนฟิลด์ Z ที่บริษัทเติมเองในตารางพวกนี้ ให้ใช้ UPDATE ... SET เฉพาะฟิลด์นั้น ห้ามอ่านทั้งแถวมาแก้แล้วเขียนกลับ เพราะถ้ามีคนรับของระหว่างนั้น ยอดเก่าจะทับยอดใหม่

| ต้องการแก้อะไร | แก้ด้วย |
|---|---|
| ข้อมูลหลักของวัสดุ | `MM02`, `MASS` หรือ BAPI_MATERIAL_SAVEDATA (บทที่ 24) |
| ราคา | `MR21` หรือ `CK24` |
| จำนวนสต็อก | `MIGO` หรือผลตรวจนับ |
| เครื่องหมายรอลบ (LVORM) | `MM06` |
| ยอดที่ `MB5K` ยืนยันแล้วว่าไม่ตรง | แจ้ง SAP support อย่าแก้ตารางเอง |

## S/4HANA: ตารางชื่อเดิม แต่ยอดสต็อกมาจาก MATDOC

ถ้าใช้ S/4HANA Finance 1605 ข้ามหัวข้อนี้ได้ เพราะยอดสต็อกยังเก็บใน `MARD` กับ `MARC` และเอกสารวัสดุยังอยู่ใน `MKPF` กับ `MSEG` เหมือน ECC ที่เปลี่ยนคือตารางฝั่งบัญชี เช่น `BSIM`, `BSIS` และ `COSP` ซึ่งกลายเป็น view ชื่อเดิม รายงานที่อ่านอย่างเดียวยังใช้ได้ แต่โปรแกรม Z ที่เขียนลงตารางพวกนี้ต้องแก้ [@help-872f6152-1605; @help-3b6ad354-1605]

::: s4 SELECT MARD ใน S/4HANA ไม่ได้อ่านแค่ MARD
S/4HANA คำนวณยอดสต็อกทั้งหมดจาก `MATDOC` ซึ่งเก็บหัวและรายการของเอกสารวัสดุไว้ในตารางเดียว ตาราง MARC, MARD และตารางสต็อกอื่นยังอยู่ แต่เก็บเฉพาะข้อมูลหลัก (master data) [@help-33621672] เมื่อโปรแกรมสั่ง SELECT จาก MARD ระบบส่งต่อไปอ่าน CDS view แทน (view ที่เขียนด้วยโค้ดและคำนวณยอดให้ตอนอ่าน) โปรแกรมเก่าจึงยังได้ตัวเลขที่ถูกต้อง
:::

```flow
caption: สิ่งที่เกิดเมื่อสั่ง SELECT * FROM MARD บน S/4HANA
colW: 156
gapX: 78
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

คนที่ดูแลรายงานควรตรวจห้าเรื่องนี้ก่อนย้ายขึ้น S/4HANA

1. **รายงานที่ไม่ใช้ยอดสต็อก ไม่ควรอ่านจาก MARD** เพราะการอ่าน MARD ทำให้ระบบคำนวณยอดโดยไม่จำเป็น ให้อ่าน view ที่มีเฉพาะข้อมูลหลัก เช่น `V_MARD_MD` แทน [@help-33621672] ฝั่งราคามี `V_MBEW_MD` ซึ่ง CDS view I_ProductValuationBasic ใช้อยู่ [@help-77706ca5]
2. **คำสั่งบางแบบไม่ถูกส่งต่อไปที่ CDS view** ระบบส่งต่อเฉพาะ SELECT แบบ ABAP SQL ปกติ คำสั่งที่ยังไปที่ตารางเดิมคือ การเขียนทุกแบบ, SELECT SINGLE FOR UPDATE, native SQL, AMDP (โค้ดที่เขียนด้วยภาษาของฐานข้อมูล), database view และ CDS view ที่บริษัทเขียนเองทับตารางเหล่านี้ ปกติไม่มีใครอัปเดตยอดในตารางเดิมแล้ว [@abap-replacement] ยอดที่ได้จึงว่างหรือค้างเป็นค่าเก่า ให้เปลี่ยนไปอ่าน view ในตารางข้างล่าง
3. **รัน `MMPV` ทุกเดือนตามกำหนด** นอกจากเปิดงวดแล้ว MMPV ยังย่อข้อมูลใน `MATDOC_EXTRACT` ให้ การอ่านยอดจึงเร็วขึ้น ถ้าต้องการย่อเองให้รันโปรแกรม NSDM_MTDCSA_PRECOMP [@help-33621672]
4. **ถ้าบวกยอดจาก MATDOC เอง ต้องรวมแถวปรับยอดด้วย** แถวที่ RECORD_TYPE เป็น MIG_DELTA และ ARC_DELTA ใช้แทนเอกสารเก่าที่ archive ออกไปแล้ว [@help-33621672] ถ้ากรองแถวเหล่านี้ทิ้ง ยอดจะไม่ตรง
5. **MBEW ถูกส่งต่อเหมือนกัน** S/4HANA บังคับใช้ Material Ledger ทุกระบบ และเปลี่ยนโครงสร้างข้อมูลของการตีราคาตั้งแต่ 1610 (SAP Note 2337383) [@help-3361878146] จำนวนกับมูลค่า เช่น `MBEW-LBKUM` และ `MBEW-SALK3` คำนวณตอนอ่านจาก `ACDOCA` และตารางของ material ledger ส่วน `MBEW-BKLAS` กับ `MBEW-VPRSV` ยังเก็บใน MBEW ตามเดิม SELECT ปกติจาก MBEW จึงยังใช้ได้ แต่ native SQL และ AMDP มีปัญหาแบบข้อ 2

ถ้าอยากรู้ว่าตารางไหนถูกส่งต่อไป view ใด ให้ดูในระบบของคุณเอง เปิด `SE11` แสดงตารางนั้น แล้วเลือกเมนู Extras > Replacement Object (release เก่าใช้ชื่อ Proxy Object) ถ้าระบบลง SAP Note 2542130 แล้ว จะมี T-code MB80 ที่แสดงโค้ดของ view ให้ด้วย [@help-33621672]

### เขียนรายงานใหม่ให้อ่านจาก CDS view

SAP ระบุว่าตาราง MARA, MARC, MARD, MARM, MSEG และ MATDOC จะไม่ release คือไม่รับรองให้โค้ดที่บริษัทเขียนเองอ่านตรง และบอก CDS view ที่ใช้แทนไว้ด้วย [@rel-mara; @rel-marc; @rel-mard; @rel-marm; @rel-mseg; @rel-matdoc]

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

รายชื่อเต็มและคำอธิบายของแต่ละ view อยู่ในเอกสารของ SAP ชื่อรุ่นเก่า I_ProductPlant, I_ProductStorageLocation และ I_ProductValuation ถูกแทนด้วยชื่อที่ลงท้ายด้วย Basic แล้ว [@help-5fbc1f91] ตัวอย่างโค้ดอยู่บทที่ 24

::: dev MATNR 40 ตัวกับโปรแกรมเก่า
ฟิลด์ `MARA-MATNR` ใน S/4HANA ยาว 40 ตัวอักษร [@help-3361878146] แม้บริษัทจะยังใช้เลข 18 ตัว ก่อนย้ายจึงต้องตรวจโปรแกรมที่ประกาศตัวแปรเป็น CHAR 18 โปรแกรมที่ตัดข้อความตามตำแหน่งตายตัว และโปรแกรมที่ประกอบ TDNAME ของข้อความขายหรือ TABKEY เอง วิธีเปิดใช้เลขยาวอยู่บทที่ 3
:::
