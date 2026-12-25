# Customizing ที่กำหนดพฤติกรรมของ MM01

ทำไมวัสดุตัวนี้ไม่มีแท็บ Sales ทำไมช่องนี้บังคับเฉพาะ FERT ทำไม plant ใหม่รับของไม่ได้ คำตอบอยู่ในการตั้งค่าทั้งหมด คนที่แก้ได้คือทีม config ในระบบ DEV แล้วส่งขึ้น production ด้วย transport key user ไม่ต้องแก้เป็น แต่ควรเปิดดูเป็น เพราะจะแจ้งงานได้ตรงจุดและไม่ต้องเดา

เลขบัญชี รหัส valuation class ใหม่ และเลข field selection group ในบทนี้เป็นตัวอย่างของบริษัทไทยแคบิเนต

## MM01 ตัดสินใจอย่างไร

พอกด Enter จากหน้าแรก ระบบตอบคำถามสามข้อตามลำดับ แต่ละข้อใช้คนละตาราง ถ้าแยกสามข้อนี้ออกจากกันได้ ปัญหาหน้าจอเกือบทั้งหมดจะหาที่แก้เจอในไม่กี่นาที

```flow
caption: สามคำถามที่ MM01 ตอบก่อนแสดงแท็บแรก
colW: 230
gapX: 56
nodes:
  - {id: a1, at: [0, 0], t: "ใครอนุญาตบ้าง", k: table, fields: ["T134-PSTAT ตาม Material Type", "T130W-PSTAT ตาม plant", "T130M-PSTAT ตาม T-code", "สิทธิ์ M_MATE_STA"]}
  - {id: a2, at: [1, 0], t: "1. เปิด view ไหนได้", s: "เหลือเฉพาะที่ทุกตัวยอม", k: sap}
  - {id: a3, at: [2, 0], t: "รายการใน Select View(s)", k: doc}
  - {id: b1, at: [0, 1], t: "อ้างอิงของจอ (T133K)", k: table, fields: ["TRREF ตาม T-code", "BDREF ตามผู้ใช้", "MBREF ตาม Material Type", "BBREF ตาม Industry Sector"]}
  - {id: b2, at: [1, 1], t: "2. ใช้จอชุดไหน", s: "ได้ screen sequence หนึ่งชุด", k: sap}
  - {id: b3, at: [2, 1], t: "แท็บและลำดับของแท็บ", k: doc}
  - {id: c1, at: [0, 2], t: "อ้างอิงของช่อง (T130A)", k: table, fields: ["FLREF ตาม Material Type", "FLREF ตาม Industry Sector", "FLREF ตาม plant, T-code", "ตาม Procurement type"]}
  - {id: c2, at: [1, 2], t: "3. ช่องไหนเป็นอะไร", s: "ตัวเข้มที่สุดชนะ", k: sap}
  - {id: c3, at: [2, 2], t: "ซ่อน เทา บังคับ หรืออิสระ", k: doc}
edges:
  - [a1, a2, ""]
  - [a2, a3, ""]
  - [b1, b2, ""]
  - [b2, b3, ""]
  - [c1, c2, ""]
  - [c2, c3, ""]
  - [a2, b2, แล้ว]
  - [b2, c2, แล้ว]
```

SAP อธิบายปัจจัยไว้สี่อย่าง คือ component ที่บริษัทใช้, Industry Sector, Material Type และระดับองค์กรที่ผู้ใช้ใส่ [@help-dc14c453] ตัวสุดท้ายไม่ใช่การตั้งค่า ถ้าไม่ใส่ Storage Location ช่องระดับที่เก็บจะไม่ขึ้นอยู่แล้ว ให้ตัดข้อนี้ทิ้งก่อนเปิด customizing ทุกครั้ง

| อาการ | คำถามข้อ | เปิดดู |
|---|---|---|
| view ไม่อยู่ในรายการ ทุก plant | 1 | `OMS2` กล่อง User departments |
| view ไม่อยู่ในรายการ เฉพาะ plant เดียว | 1 | `OMSA` ของ plant นั้น |
| view ไม่อยู่ในรายการ เฉพาะบางคน | 1 | สิทธิ์ (บทที่ 25) |
| มีแท็บ แต่ลำดับหรือหน้าตาต่างจากเพื่อน | 2 | `OMT3E` และ `OMT3U` |
| มีแท็บ แต่ช่องหาย เทา หรือบังคับ | 3 | `OMSR` แล้ว `OMS9` |

## แผนที่เมนู SPRO

ทุกอย่างของ material master อยู่ใต้กิ่งเดียว เข้าด้วย `SPRO` แล้วกด SAP Reference IMG

```sapgui
caption: กิ่ง Material Master ใน SPRO ชื่อกิจกรรมต่างกันได้เล็กน้อยตาม release
tcode: SPRO
title: Display IMG
menu: [Implementation Guide, Edit, Goto, Additional Information, Utilities, System, Help]
apptb: ["Existing BC Sets", "BC Sets for Activity", {t: Change Log, n: 1}, "Where Else Used"]
body:
  - tree:
      - SAP Customizing Implementation Guide
      - {t: Logistics - General, i: 1}
      - {t: Material Master, i: 2}
      - {t: Basic Settings, i: 3}
      - {t: "Make Global Settings (OMT0)", i: 4, leaf: true}
      - {t: "Maintain Company Codes for Materials Management (OMSY)", i: 4, leaf: true, n: 2}
      - {t: Material Types, i: 4}
      - {t: "Define Attributes of Material Types (OMS2)", i: 5, leaf: true}
      - {t: "Define Number Ranges for Each Material Type (MMNR)", i: 5, leaf: true}
      - {t: Field Selection, i: 3}
      - {t: "Maintain Field Selection for Data Screens (OMS9)", i: 4, leaf: true, n: 3}
      - {t: "Assign Fields to Field Selection Groups (OMSR)", i: 4, leaf: true}
      - {t: Configuring the Material Master, i: 3}
      - {t: "Define Structure of Data Screens for Each Screen Sequence (OMT3B)", i: 4, leaf: true}
      - {t: "Assign Screen Sequences to User/Material Type/... (OMT3E)", i: 4, leaf: true}
notes:
  - "ดูว่าใครแก้ค่าอะไรเมื่อไร ใช้ได้เมื่อระบบเปิดบันทึกการแก้ตารางไว้"
  - "ทำครั้งเดียวตอนเปิดบริษัท อย่าใช้เปลี่ยนงวดประจำเดือน (บทที่ 15)"
  - "รหัสในวงเล็บเติมไว้ให้พิมพ์ตรงได้ บนจอจริงไม่มี"
```

ชื่อ T-code ของกลุ่มนี้มีรายการอย่างเป็นทางการจาก SAP [@help-3363506423]

| งาน | T-code | ตาราง | ผลที่ผู้ใช้เห็น |
|---|---|---|---|
| Material type | `OMS2` | `T134`, `T134T`, `T134M` | view ที่เปิดได้ การคุมจำนวนและมูลค่า ราคาเริ่มต้น |
| ช่วงเลขวัสดุ | `MMNR` | `NRIV` แล้วเขียนกลับ `T134-NUMKI`, `T134-NUMKE` | พิมพ์เลขเองหรือให้ระบบออก (บทที่ 3) |
| รูปแบบเลขวัสดุ | `OMSL` | `TMCNV` | เลขศูนย์นำหน้า ความยาว (บทที่ 3) |
| Industry sector | `OMS3` | `T137` | ตัวเลือกหน้าแรก และกติกาช่อง |
| Material group | `OMSF` | `T023`, `T023T` | ตัวเลือกใน Basic data 1 |
| Material status | `OMS4` | `T141`, `T141T` | บล็อกงานไหน เตือนหรือห้าม (บทที่ 15) |
| Valuation class | `OMSK` | `T025`, `T025K`, `T134-KKREF` | ตัวเลือกใน Accounting 1 (บทที่ 11) |
| Price control บังคับ | `OMW1` | `T134-VPRSV`, `T134-KZVPR` | เลือก V/S เองได้ไหม |
| Field selection group | `OMSR` | `T130F` | ช่องไหนอยู่กลุ่มไหน |
| กติกาของช่อง | `OMS9` | `T130A` | ซ่อน เทา บังคับ อิสระ |
| ค่าตาม plant | `OMSA` | `T130W` | view ที่ plant นั้นเปิดได้ |
| Screen sequence | `OMT3B` | `T133A` และกลุ่ม T133 | จอหนึ่งแท็บมีกล่องอะไรบ้าง |
| ใครได้จอชุดไหน | `OMT3E` | `T133K` | ผู้ใช้สองคนเห็นไม่เหมือนกัน |
| ลำดับแท็บ | `OMT3R` | `T133S` | Accounting ขึ้นก่อน Purchasing ได้ |
| จอย่อยหลังปุ่ม | `OMT3Z` | กลุ่ม T133 | อะไรอยู่ใน Additional data |
| ค่ากลาง | `OMT0` | `T130S` | ใช้ MPN, shared lock, ตรวจช่องบังคับ |
| ข้อความระบบ | `OMT4` | ตั้งต่อเลขข้อความ | เตือนหรือห้าม |
| บริษัทใน MM | `OMSY` | `MARV` | งวดเริ่มต้น |
| หน่วยนับ | `CUNI` | `T006`, `T006A` | หน่วยที่พิมพ์ได้ |
| ภาษีขายต่อประเทศ | `OVK1` | `TSTL` | บรรทัดภาษีใน Sales org 1 |

## ข้อ 1: view ไหนเปิดได้

รหัสตัวอักษรของแต่ละแผนก (K, E, D, B ...) SAP กำหนดไว้ตายตัว สร้างเพิ่มไม่ได้ [@help-3363506165] การเปิดปิดจึงเป็นแค่การเลือกว่าจะใส่ตัวไหนใน `T134-PSTAT` กับ `T130W-PSTAT`

`OMSA` เป็นจุดที่คนลืม plant ที่เป็นคลังกระจายสินค้าอย่าง 1100 ไม่มีการผลิต ตัด Work scheduling ออกได้โดยไม่ต้องแตะ Material type

```sapgui
caption: OMSA รหัส view ที่แต่ละ plant ใช้ได้
tcode: OMSA
title: 'Change View "Plant Parameters": Overview'
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: [New Entries]
body:
  - table:
      cols: [{h: Plnt, w: 6}, {h: Name 1, w: 26}, {h: Maint. status, w: 22}, {h: Field reference, w: 14}]
      rows:
        - ["1000", Thai Cabinet Rayong, KCVEDPAFLSQBG, "0001"]
        - ["1100", Thai Cabinet Bangna DC, {v: KCVEDLSQBG, n: 1}, {v: DC01, n: 2}]
notes:
  - "ไม่มี A, P, F ผู้ใช้ที่ใส่ plant 1100 จะไม่ได้ Work scheduling แม้ FERT จะเปิดไว้ `T130W-PSTAT`"
  - "ชี้ไปที่ชุดกติกาของช่องสำหรับ plant นี้ ถ้าชี้ไปชุดที่ไม่มีอยู่จะเจอ `M3 217` ค่า 0001 กับ DC01 เป็นตัวอย่าง"
```

คัดลอก plant ด้วยเครื่องมือของโครงสร้างองค์กรมักได้แถวนี้มาด้วย แต่ถ้าสร้าง plant เปล่า ให้ตรวจ `T130W` คู่กับ `T134M` ทุกครั้ง สองตารางนี้คือสาเหตุที่ plant ใหม่สร้างวัสดุไม่ได้

## ข้อ 2: ใช้จอชุดไหน

Screen sequence คือชุดของแท็บ แต่ละแท็บมี subscreen เรียงกันหลายกล่อง ระบบเลือกชุดจากสี่ตัวใน `T133K` คือ transaction, user, material type และ industry sector ตั้งที่กิจกรรม Assign Screen Sequences to User/Material Type/Transaction/Industry Sector [@help-5f14c453]

```sapgui
caption: OMT3E ส่วน Screen sequence control บรรทัดที่ระบุชัดกว่าใช้ก่อน
tcode: OMT3E
title: 'Change View "Screen sequence control": Overview'
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: [New Entries]
body:
  - table:
      cols: [{h: "SRef: transaction", w: 13}, {h: "Screen ref.: user", w: 13}, {h: "SRef: material type", w: 13}, {h: "SRef: IndustrySector", w: 14}, {h: SSq, w: 5}, {h: Screen sequence description, w: 34}]
      rows:
        - ["*", "*", "*", "*", {v: "21", n: 1}, Tab pages Release 4.0]
        - ["*", {v: ZLOG, n: 2}, "*", "*", Z1, Tab pages Thai Cabinet logistics]
        - ["*", "*", {v: ROH, n: 3}, "*", "21", Tab pages Release 4.0]
notes:
  - "ชุดมาตรฐานของ SAP ห้ามแก้ตรง ให้คัดลอกเป็นชื่อขึ้นต้น Z"
  - "ผูกกับ user ผ่าน `OMT3U` คนกลุ่มคลังได้ชุด Z1 คนอื่นไม่กระทบ"
  - "มาจาก `T134-MBREF` ของ type ไม่ใช่รหัส type ตรง ๆ หลาย type จึงใช้ค่าเดียวกันได้"
```

ขั้นตอนถ้าต้องย้ายกล่องหรือเพิ่มแท็บ

1. `OMT3B` เลือกชุด 21 กด Copy As ตั้งชื่อขึ้นต้น Z ชุดมาตรฐานอย่าง 21 และ 23 ห้ามแก้ตรง [@help-534d74b6]
2. เข้า Data screens ของชุดใหม่ เลือกจอ แล้วเข้า Subscreens เพื่อเพิ่ม ลบ หรือสลับกล่อง
3. `OMT3R` จัดลำดับแท็บ
4. `OMT3E` ผูกชุดใหม่กับผู้ใช้ทดสอบก่อน ไม่ใช่ใส่ดาวทุกช่อง
5. ถ้าผู้ใช้เดิมเห็นจอเพี้ยนเพราะค่าตั้งต้นเก่าไม่ตรงกับชุดใหม่ แก้ที่ `OMT3U` [@help-534d74b6]

ถ้าคู่ของ industry reference กับ material type reference ไม่มีจอให้เลย ผู้ใช้จะเจอ `M3 147` "No view & for industry sector ref. & and mat. type ref. &"

::: tip อย่าสร้างชุดจอถ้าแค่อยากซ่อนช่อง
ชุดจอที่คัดลอกมาจะไม่ได้กล่องใหม่ที่ SAP เพิ่มใน release ถัดไปเอง ต้องตามเทียบทุกครั้งที่ upgrade ถ้าแค่ซ่อนหรือบังคับช่อง ใช้ field selection ในหัวข้อถัดไปพอ
:::

## ข้อ 3: ช่องไหนเป็นอะไร

### ช่องอยู่ในกลุ่ม กลุ่มมีกติกา

ตั้งกติกาทีละช่องไม่ได้ ต้องตั้งทั้งกลุ่ม ขั้นแรกจึงต้องรู้ว่าช่องอยู่กลุ่มไหนและมีใครอยู่ด้วย เอาชื่อ TABLE-FIELD จาก F1 ไปค้นใน `OMSR`

```sapgui
caption: OMSR ช่องไหนอยู่กลุ่มไหน และแผนกไหนใช้ช่องนั้น
tcode: OMSR
title: 'Change View "Field Groups": Overview'
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: ["Position..."]
body:
  - table:
      cols: [{h: Field name, w: 16}, {h: FGr, w: 6}, {h: Propose field cont., w: 10}, {h: Maint. status, w: 12}, {h: Short description, w: 34}]
      rows:
        - [MARC-EKGRP, "001", {cb: true}, {v: ED, n: 1}, Purchasing group]
        - [MARC-HERKL, {v: "210", n: 2}, {cb: true, n: 3}, EV, Country of origin]
        - {c: [MVKE-KTGRM, "120", {cb: true}, V, Account assignment group], sel: true}
        - [MARC-LGPRO, "084", {cb: true}, D, Issue storage location]
notes:
  - "แผนกที่ใช้ช่องนี้ `T130F-PSTAT` Purchasing Group อยู่ทั้ง Purchasing และ MRP 1 แก้ที่แท็บไหนก็คือช่องเดียวกัน"
  - "เลขกลุ่ม `T130F-FGRUP` ในรูปสมมติขึ้นมา ต้องดูจากระบบของคุณ ช่องอื่นที่เลขเดียวกันจะโดนกติกาเดียวกัน"
  - "คัดลอกค่าให้ตอนใช้ Reference ใน MM01 `T130F-KZREF`"
```

คอลัมน์ Propose field cont. ตอบคำถามที่เจอบ่อยว่าทำไมใช้ Reference แล้วบางช่องไม่ตามมา ตัวอย่างในมาตรฐานคือ production version ซึ่งไม่ได้ติ๊กไว้ จึงไม่ถูกเสนอ [@help-8615c453] ถ้าต้องย้ายช่องไปอยู่กลุ่มอื่นเพื่อแยกกติกา ให้ย้ายเฉพาะไปกลุ่มว่างสำหรับลูกค้า และจดไว้ เพราะ upgrade อาจตั้งกลับ

### ใครมีเสียงบ้าง

แต่ละกลุ่มไม่ได้มีกติกาเดียว แต่มีหนึ่งค่าต่อหนึ่ง **field reference** วัสดุหนึ่งตัวบนจอหนึ่งครั้งอ่าน field reference หลายตัวพร้อมกัน

| ที่มาของเสียง | หาจาก | ตัวอย่างค่า |
|---|---|---|
| Material type | `T134-FLREF` | ROH, FERT, HAWA |
| Industry sector | `T137-FLREF` | M, C |
| Plant | `T130W-FLREF` | 0001, DC01 |
| Transaction | `T130M-FLREF` | MM01, MM02, MM03 และ MAL1, MAL2 สำหรับ ALE |
| Procurement type | ชุดกติกาของ E, F, X | F คือซื้อจากภายนอก |

ถ้าชี้ไปที่ชุดที่ไม่มีใน `T130A` ระบบฟ้องตรงตัว เช่น `M3 174` "Field selection string for procurement type & not in table T130A" หรือ `M3 213` สำหรับ transaction [@ds-m3]

```sapgui
caption: OMS9 กลุ่มเดียว แต่แต่ละ field reference ให้คำตอบคนละแบบ
tcode: OMS9
title: "Change Field Selection Group: Data Screen"
menu: [Field selection, Edit, Goto, System, Help]
apptb: [Previous Group, Next Group]
body:
  - rows:
      - [{l: Field sel.group, v: "120", w: 5, ro: true, n: 1}]
  - group: Fields
    table:
      sel: false
      cols: [{h: Field name, w: 18}, {h: Short description, w: 40}]
      rows:
        - [MVKE-KTGRM, Account assignment group for this material]
  - group: Field selection
    table:
      sel: false
      cols: [{h: Field reference, w: 14}, {h: Hide, w: 8}, {h: Display, w: 8}, {h: Reqd. Entry, w: 9}, {h: Opt. Entry, w: 9}]
      rows:
        - [{v: FERT, n: 2}, "○", "○", "●", "○"]
        - [HAWA, "○", "○", "●", "○"]
        - [ROH, "○", "○", "○", "●"]
        - [M, "○", "○", "○", "●"]
        - [MM01, "○", "○", "○", "●"]
        - [{v: MM03, n: 3}, "○", "●", "○", "○"]
notes:
  - "ดูรายชื่อช่องในกล่อง Fields ก่อนแก้ทุกครั้ง แก้หนึ่งบรรทัดกระทบทุกช่องในกล่องนั้น"
  - "บริษัทตั้งให้ FERT กับ HAWA ต้องกรอก ปิดปัญหาบิลค้างที่บทที่ 9 เล่าไว้"
  - "MM03 เป็น Display ทุกกลุ่ม นี่คือเหตุผลที่ทั้งจอเป็นสีเทา"
```

### ลำดับความแรง

เมื่อหลายเสียงขัดกัน ตัวเข้มที่สุดชนะ

**Hide > Display > Reqd. Entry > Opt. Entry**

ช่องจะอิสระได้ก็ต่อเมื่อทุกเสียงบอกอิสระ SAP เขียนกติกานี้ไว้ในเอกสารของเอกสารจัดซื้อ [@help-3362167944] และในเอกสารการเชื่อมโยงสถานะช่องทั่วไป [@help-bfe8d353] ซึ่ง material master ทำงานแบบเดียวกัน

ลองกับช่อง Acct assignment grp (`MVKE-KTGRM`) ตามค่าในรูป

| วัสดุและ T-code | Type | Sector | T-code | ผล |
|---|---|---|---|---|
| FG-CABINET-001 ใน `MM01` | Reqd | Opt | Opt | บังคับ |
| FG-CABINET-001 ใน `MM03` | Reqd | Opt | Display | เทา ไม่ถามแม้ยังว่าง |
| RM-STEEL-001 ใน `MM01` | Opt | Opt | Opt | กรอกหรือไม่ก็ได้ |
| FERT ที่สร้างด้วย sector C ซึ่งตั้ง Hide | Reqd | Hide | Opt | หายไปเลย ไม่มีใครรู้ว่าต้องกรอก |

แถวสุดท้ายคือกับดัก ทีม config ตั้งบังคับไว้ที่ type แล้วผู้ใช้บอกว่าช่องไม่ขึ้น ต้องไล่ดูทุก reference ไม่ใช่แค่ตัวที่เพิ่งตั้ง ถ้าไล่แล้วไม่เจอ ให้ developer วาง breakpoint ที่ function module MATERIAL_FIELD_SELECTION_NEW แล้วดูว่า reference ตัวไหนส่งค่าอะไรเข้ามา [@ds-mfsn]

### สิ่งที่ field selection ทำไม่ได้

- **บังคับเฉพาะ view ที่เปิด** ผู้ใช้ที่ไม่ได้เลือก Sales: sales org. 2 ตอนสร้าง จะไม่ถูกถาม Account assignment group ต้องตามด้วยรายงานความครบ (บทที่ 27)
- **บังคับว่าต้องมีค่า ไม่ได้บังคับว่าต้องถูก** ถ้าต้องตรวจว่า Class ตรงกับ Material group ต้องใช้ BAdI (บทที่ 24)
- **ALE และ BAPI ใช้ชุด MAL1, MAL2** แยกจาก MM01, MM02 [@help-8914c453] ตั้งบังคับแค่ MM01 ไฟล์ upload จะผ่านไปได้
- **ล็อกช่องหลังอนุมัติ** ใช้คนละกลไก คือ Define Lock-Relevant Fields แล้วตั้งล็อกที่ตัววัสดุ [@help-97e3b653] เก็บที่ `T130F-FIXRE`

::: warn ตั้งบังคับหลังใช้งานจริงแล้ว ให้นับของเก่าก่อน
พอช่องกลายเป็นบังคับ วัสดุเก่าที่ช่องนั้นว่างจะแก้อะไรใน view นั้นไม่ได้จนกว่าจะกรอก คนเปลี่ยน MRP controller อาจโดนถาม Country of origin ที่ตัวเองไม่รู้ ให้หาวัสดุที่ช่องว่างด้วย SE16N แล้วเติมด้วย `MASS` ก่อน transport ขึ้น production
:::

## ค่าประกอบที่ผู้ใช้เลือกใน view

### Purchasing value key

ช่อง Purchasing value key ใน Purchasing view ลากค่ามาทั้งชุด ตั้งใน IMG ของ Purchasing ใต้หัวข้อ Material Master เก็บที่ `T405` ไม่มี T-code เฉพาะ

| ช่อง | ฟิลด์ | key 1 เหล็ก (ตัวอย่าง) | key 2 นำเข้า (ตัวอย่าง) |
|---|---|---|---|
| วันทวงครั้งที่ 1, 2, 3 | `T405-MAHN1`, `T405-MAHN2`, `T405-MAHN3` | 3, 7, 14 | -30, -14, 7 |
| รับขาดได้ | `T405-UNTTO` | 5.0 | 2.0 |
| รับเกินได้ | `T405-UEBTO` | 5.0 | 0.0 |
| รับเกินไม่จำกัด | `T405-UEBTK` | ว่าง | ว่าง |
| ต้องยืนยันใบสั่งซื้อ | `T405-KZABS` | ว่าง | X |
| Shipping instructions | `T405-EVERS` | ว่าง | 02 |

ค่าลบแปลว่าทวงก่อนถึงกำหนด เหมาะกับของนำเข้าที่ต้องรู้ก่อนว่าเรือออกหรือยัง key ใหม่ใช้กับ PO ที่สร้างหลังจากนั้น PO เดิมถือค่าที่ก๊อปไปแล้ว ผลใน PO อยู่บทที่ 7

### MRP

ค่ากลางของ MRP มีสองชั้น คือราย plant (`OPPQ`) และราย MRP group (`OPPR`) เอกสาร SAP ใช้โครงเดียวกันนี้กับการตั้ง rescheduling horizon [@help-0a98b653] วัสดุที่ใส่ `MARC-DISGR` ใช้ค่าของกลุ่ม ที่ไม่ใส่ใช้ค่าของ plant ถ้าวัสดุสองตัวตั้งใน MM01 เหมือนกันทุกช่องแต่ MRP ให้ผลต่างกัน ดู MRP group ก่อน

| งาน | T-code | ตาราง |
|---|---|---|
| เปิดใช้ MRP ต่อ plant | `OMDU` | ค่าต่อ plant ไม่มีรหัสให้เลือกใน MM01 |
| MRP controller | `OMD0` | `T024D` |
| Lot size | `OMI4` | `T439A` |
| Special procurement | `OMD9` | `T460A` |
| Range of coverage profile | `OMIA` | `T438R` |
| Planning strategy group | `OPPT` | `T461P` |

### หน่วยนับ

`CUNI` เก็บหน่วย ทศนิยม และรหัส ISO ก่อนเพิ่มหน่วยใหม่ให้ค้นก่อน ระบบมาตรฐานมีแทบทุกตัวแล้ว ชื่อที่ผู้ใช้เห็นเป็นคนละตัวกับรหัสที่เก็บ คือ PC บนจออังกฤษเก็บเป็น ST (`T006A-MSEH3` กับ `T006-MSEHI`) จำนวนทศนิยมที่ตั้งผิดแก้ทีหลังลำบาก เพราะเอกสารเก่าปัดไปแล้ว

## ตัวอย่างเต็ม: สร้าง ZROH สำหรับวัตถุดิบนำเข้า

### ควรสร้างไหม

จัดซื้อขอ Material Type ใหม่สำหรับวัตถุดิบนำเข้า เหตุผลที่ฟังขึ้นมีสามข้อ คือบัญชีต้องแยก G/L, ต้องบังคับช่อง Country of origin เฉพาะกลุ่มนี้ และต้องคุมสิทธิ์คนสร้างแยก ถ้าต้องการแค่แยกรายงาน ใช้ Material group ก็พอ ถ้าต้องการแค่แยกบัญชี เพิ่ม valuation class ใต้ ROH ก็พอ Material Type สร้างแล้วลบยากและเปลี่ยนให้วัสดุเดิมลำบาก (บทที่ 13)

กรณีนี้ผ่านทั้งสามข้อ จึงทำต่อ เขียนสเปกก่อนเปิดจอ

| หัวข้อ | ROH เดิม | ZROH | เจ้าของคำตอบ |
|---|---|---|---|
| ชื่อ | Raw materials | Raw materials - import | จัดซื้อ |
| View | K C E D P L Q S B G | เหมือนเดิม | ทุกแผนก |
| เลขวัสดุ | ช่วง 02 external | ช่วง 02 | ทีม master data |
| Price control | V | V แก้ได้ | บัญชีต้นทุน |
| Account category reference | 0001 | 0011 (ใหม่) | บัญชี |
| Valuation class | 3000 | 3005 (ใหม่) | บัญชี |
| Country of origin | อิสระ | บังคับ | จัดซื้อ |
| Authorization group | ว่าง | ZIMP | ทีมสิทธิ์ |

### ขั้นที่ 1: คัดลอก ROH ใน OMS2

1. `OMS2` เลือกบรรทัด ROH กด Copy As...
2. เปลี่ยน Material Type เป็น `ZROH` ใส่ชื่อ กด Enter
3. ระบบถามว่าจะคัดลอกแถวลูกด้วยไหม เลือก copy all แถวลูกคือ Quantity/value updating ของทุก plant ถ้าไม่เลือก ทุก plant จะรับของไม่ได้
4. ระบบบอกจำนวนแถวลูกที่คัดลอกมา `SV 512` "Number of dependent entries copied: &" กด Enter
5. แก้ค่าที่ต่าง แล้วบันทึกลง Customizing request

```sapgui
caption: ZROH หลังคัดลอก ช่องที่ตีกรอบสีส้มคือช่องที่ต่างจาก ROH
tcode: OMS2
title: 'Change View "Material types": Details'
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: [New Entries]
body:
  - rows:
      - [{l: Material Type, v: ZROH, w: 6, ro: true}, {v: Raw materials - import, w: 28, hot: true}]
  - group: General data
    rows:
      - [{l: Field reference, v: ZROH, w: 6, f4: true, hot: true, n: 1}, {l: X-plant matl status, v: "", w: 3, f4: true}]
      - [{l: "SRef: material type", v: ROH, w: 6, f4: true, n: 2}, {l: Item category group, v: "", w: 5, f4: true}]
      - [{l: Authorization group, v: ZIMP, w: 6, hot: true, n: 3}, {cb: true, l: With Qty Structure}]
      - [{cb: false, l: External no. assignment w/o check}]
  - cols2:
      - - group: User departments
          table:
            cols: [{h: Status description, w: 26}]
            rows:
              - {c: [Accounting], sel: true}
              - {c: [Classification], sel: true}
              - {c: [Costing], sel: true}
              - {c: [MRP], sel: true}
              - {c: [Purchasing], sel: true}
              - [Sales]
      - - group: Internal/external purchase orders
          rows:
            - [{l: Ext. purchase orders, v: "2", w: 2, f4: true}]
            - [{l: Int. purchase orders, v: "0", w: 2, f4: true}]
        - group: Valuation
          rows:
            - [{l: Price control, v: V, w: 2, f4: true}]
            - [{l: Acct cat. reference, v: "0011", w: 5, f4: true, hot: true, n: 4}]
            - [{cb: false, l: Price ctrl mandatory}]
notes:
  - "ต้องเป็นค่าใหม่ ถ้าปล่อยเป็น ROH การบังคับช่องจะไปโดน ROH ทั้งหมด `T134-FLREF`"
  - "คงเป็น ROH จอและลำดับแท็บจึงเหมือนเดิม ไม่ต้องแตะ OMT3B หรือ OMT3E `T134-MBREF`"
  - "คนที่ไม่มีกลุ่มนี้ใน M_MATE_MAR จะสร้าง ZROH ไม่ได้ ผู้มีสิทธิ์ดอกจันไม่ต้องทำอะไรเพิ่ม `T134-BEGRU`"
  - "ช่องนี้จะว่างหรือยังเป็น 0001 จนกว่าจะทำขั้นที่ 3 `T134-KKREF`"
```

ชื่อภาษาไทยเก็บใน `T134T` ใส่ที่เมนู Goto > Translation ถ้าลืม คนที่ logon ภาษาไทยจะเห็นช่องว่างใน F4

### ขั้นที่ 2: ผูกช่วงเลขใน MMNR

การคัดลอกไม่ได้พา ZROH เข้ากลุ่มช่วงเลข เปิด `MMNR` เข้า Groups หา ZROH ในส่วนที่ยังไม่ถูกจัดกลุ่ม แล้วย้ายเข้ากลุ่มเดียวกับ ROH ตรวจใน SE16N ว่า `T134-NUMKE` ของ ZROH เป็น 02 ถ้าข้ามขั้นนี้ คนสร้างจะเจอ `M3 318` หรือ `M3 319`

### ขั้นที่ 3: valuation class ใน OMSK

```sapgui
caption: OMSK ผูก Material Type กับ valuation class ผ่าน account category reference (รวมสามจอไว้ในรูปเดียว)
tcode: OMSK
title: Account Category Reference/Valuation Classes
menu: [Goto, Edit, System, Help]
body:
  - rows:
      - [{btn: Account category reference}, {btn: Valuation Class}, {btn: "Material type/account category reference"}]
  - group: "1. Account category reference"
    table:
      sel: false
      cols: [{h: ARef, w: 6}, {h: Description, w: 40}]
      rows:
        - ["0001", Reference for raw materials]
        - [{v: "0011", n: 1}, Reference for imported raw materials]
  - group: "2. Valuation classes"
    table:
      sel: false
      cols: [{h: ValCl, w: 6}, {h: ARef, w: 6}, {h: Description, w: 26}, {h: Description, w: 40}]
      rows:
        - ["3000", "0001", Raw materials 1, Reference for raw materials]
        - [{v: "3005", n: 2}, "0011", Raw materials import, Reference for imported raw materials]
  - group: "3. Account category reference/Material type"
    table:
      sel: false
      cols: [{h: MTyp, w: 6}, {h: Material type descr., w: 26}, {h: ARef, w: 6}, {h: Description, w: 34}]
      rows:
        - [ROH, Raw materials, "0001", Reference for raw materials]
        - [ZROH, Raw materials - import, {v: "0011", n: 3}, Reference for imported raw materials]
notes:
  - "สร้างกลุ่มใหม่ก่อน `T025K`"
  - "valuation class หนึ่งตัวอยู่ใต้กลุ่มได้กลุ่มเดียว `T025-KKREF`"
  - "ผลของบรรทัดนี้คือ ZROH เลือกได้เฉพาะ 3005 เลือก 3000 จะเจอ `M3 180`"
```

จบแล้วส่งเลข 3005 ให้ทีม FI ผูกบัญชีใน `OBYC` อย่างน้อย BSX, GBB และ PRD ถ้ายังไม่ผูก ใบรับของใบแรกจะล้ม (บทที่ 18) ข้อนี้ต้องอยู่ใน transport ใบเดียวกันหรือขึ้นก่อน

### ขั้นที่ 4: บังคับ Country of origin

1. `OMSR` ค้น MARC-HERKL จดเลขกลุ่ม แล้วดูว่ามีช่องอื่นเลขเดียวกันไหม
2. `OMS9` คัดลอก field reference ROH เป็น ZROH ก่อน ทุกกลุ่มจะได้กติกาเหมือน ROH
3. เปิดกลุ่มที่จดไว้ บรรทัด ZROH เปลี่ยนเป็น Reqd. Entry
4. ตรวจว่า MM01, sector M และ plant 1000 ไม่ได้เป็น Hide ในกลุ่มนั้น
5. ตั้ง MAL1 ด้วยถ้าโหลดวัสดุผ่าน BAPI หรือ IDoc

ถ้าทำข้อ 2 ไม่ครบ ZROH จะมี field reference ที่ไม่มีกติกา อาการคือเปิด `MM01` แล้วช่องหายจำนวนมากหรือระบบแจ้งว่าไม่พบ field selection string

### ขั้นที่ 5: ทดสอบ

ค่าส่วนใหญ่ผูกกับ client ถ้าแก้ที่ client 100 แล้วทดสอบอีก client ใน DEV เครื่องเดียวกัน ใช้ `SCC1` ดึง request ข้าม client ในเครื่องเดียวกันได้ [@help-3353523988] ไม่ต้อง release ก่อน จึงแก้ซ้ำได้หลายรอบใน request เดิม

| ทดสอบ | ผลที่ต้องได้ |
|---|---|
| `MM01` สร้าง RM-IMPORT-T01 type ZROH sector M | เข้าได้ ไม่เจอ `M3 318`, `M3 319` |
| ดู Select View(s) | เท่ากับ ROH ทุกบรรทัด |
| เว้น Country of origin แล้วบันทึก | `MG 144` |
| F4 ที่ Valuation Class | มี 3005 ตัวเดียว |
| สร้างวัสดุ ROH อีกตัว เว้น Country of origin | บันทึกผ่าน ไม่กระทบของเดิม |
| `ME21N` แล้ว `MIGO` 101 ที่ plant 1000 และ 1100 | มีทั้ง material document และ accounting document |
| ดูบัญชีสต็อกในเอกสาร | เป็น G/L ของ 3005 ไม่ใช่ 1130100 |
| `MIRO`, เบิก 201 และผลต่างตรวจนับด้วย `MI07` | ผ่าน ไม่ขาดบัญชี |
| ผู้ใช้ที่ไม่มีกลุ่ม ZIMP สร้าง ZROH | `M3 851` |
| โหลดด้วยโปรแกรมที่บริษัทใช้จริง | บังคับเหมือน MM01 |

::: s4 ช่องที่ต่างใน S/4HANA
ลำดับขั้นข้างบนใช้ได้เหมือนเดิม ถ้าต้องบังคับ commodity code ด้วย อย่าตั้งที่ `MARC-STAWN` เพราะ S/4HANA เก็บการจัดพิกัดแบบมีช่วงวันที่ไว้ที่อื่น (บทที่ 7) ส่วนเลขวัสดุยาวได้ถึง 40 ตัว [@help-977cbd53]
:::

### ขั้นที่ 6: transport

```flow
caption: อะไรไปกับ transport และอะไรต้องทำมือที่ปลายทาง
colW: 184
gapX: 62
nodes:
  - {id: dev, at: [0, 0], t: "DEV client 100", s: "แก้ค่า ได้ customizing request", k: sap}
  - {id: tst, at: [1, 0], t: "DEV client ทดสอบ", s: "SCC1 ดึง request", k: proc}
  - {id: qas, at: [2, 0], t: "QAS", s: "key user เซ็นรับ", k: sap}
  - {id: prd, at: [3, 0], t: "PRD", s: "ขึ้นนอกเวลางาน", k: start}
  - {id: man, at: [1, 1], t: "ไม่ไปเอง", s: "ช่วงเลข role ของผู้ใช้", k: warn}
  - {id: chk, at: [3, 1], t: "สร้างวัสดุจริง 1 ตัว", s: "เจ้าของข้อมูลตรวจ", k: doc}
edges:
  - [dev, tst, SCC1]
  - [tst, qas, release]
  - [qas, prd, อนุมัติ]
  - [man, qas, ทำมือ, {o: r, i: b, dash: true}]
  - [prd, chk, ตรวจ]
```

- **ช่วงเลขไม่ตามไปเอง** การแก้ interval ใน `MMNR` ไม่ถูกเก็บลง request เหมือนตารางทั่วไป บริษัทส่วนใหญ่ตั้งมือในแต่ละระบบ เพราะการ transport ช่วงเลขพาเลขล่าสุดของ DEV ไปทับของ production และทำให้ออกเลขซ้ำ
- **ดูว่ามีอะไรใน request** เปิด `SE10` กางถึงระดับแถวของตาราง ถ้าไม่เห็น T134M แปลว่าลืมคัดลอกแถวลูก
- **ส่งเป็นชุด** OMS2, OMSK, OMS9 และ OBYC ต้องขึ้นพร้อมกัน ถ้า OMS2 ขึ้นก่อนวันเดียว จะมีคนสร้าง ZROH ที่ไม่มี valuation class ให้เลือก
- **เทียบก่อนส่ง** `SE16N` ตาราง `T134`, `T134M`, `T025`, `T130A` กรอง ZROH เทียบ DEV กับ QAS ทีละบรรทัด

::: check ก่อนขออนุมัติขึ้น production
- สเปกเซ็นโดยจัดซื้อ บัญชีต้นทุน และทีมสิทธิ์
- `T134M` มีแถว ZROH ครบทุก plant ที่ใช้
- 3005 มีบัญชีใน OBYC ครบทุก key ที่ทดสอบ
- ชื่อไทยและอังกฤษครบ
- ช่วงเลขใน QAS และ PRD มีคนรับผิดชอบทำมือ พร้อมวันที่
- role ที่มี ZIMP พร้อมก่อนวันขึ้น
- รายงานและโปรแกรม Z ที่กรอง MTART = ROH ถูกแก้ให้รวม ZROH
- มีวิธีสอนผู้ใช้ว่าเมื่อไรใช้ ROH เมื่อไรใช้ ZROH
:::

ข้อเรื่องโปรแกรม Z พลาดบ่อยที่สุด ให้ developer ค้นคำว่า ROH ในโค้ด ใน variant และในงาน background ก่อนวันขึ้นระบบ

## แก้ค่าที่ใช้อยู่แล้ว เกิดอะไรกับวัสดุเดิม

การตั้งค่าเปลี่ยนทันที แต่ข้อมูลเดิมไม่เปลี่ยนตาม

| แก้อะไร | วัสดุที่สร้างแล้ว | ต้องทำต่อ |
|---|---|---|
| เพิ่ม view ให้ type | ยังไม่มี view นั้น ต้อง extend เอง | `MM50` หารายชื่อ |
| เอา view ออกจาก type | ข้อมูลยังอยู่ในตาราง โปรแกรมยังใช้ แต่ไม่มีใครเห็น | อย่าทำถ้ายังมีข้อมูล |
| ซ่อนช่อง | ค่าเดิมยังมีผล เช่น safety stock ที่มองไม่เห็นยังถูก MRP คิด | ล้างค่าด้วย `MASS` ก่อนซ่อน |
| เปลี่ยน price control เริ่มต้น | ไม่เปลี่ยน มีผลเฉพาะตัวใหม่ | บทที่ 11 |
| ย้าย valuation class ไปอีกกลุ่ม | ค่าเดิมใน MBEW ค้างอยู่ แต่แก้ Accounting แล้วเจอ `M3 180` | แก้ทีละตัว (บทที่ 11) |
| เปลี่ยน quantity/value updating | ยอดกับมูลค่าไม่ตรงกัน ระบบเตือน `MM 091` | ห้ามทำถ้ามีสต็อก |
| แก้ทศนิยมของหน่วย | เอกสารเก่าปัดไปแล้ว | ห้ามทำถ้ามีเอกสาร |

::: case MRP สั่งเกินทุกเดือน แต่ช่อง safety stock ไม่มี
**อาการ** plant 1100 ผู้วางแผนเห็น MRP เสนอซื้อ TG-LOCK-001 เกินตลอด เปิด `MM02` แท็บ MRP 2 ไม่มีช่อง Safety Stock

**ตรวจ** `SE16N` ตาราง `MARC` ดู `MARC-EISBE` ของ 1100 มีค่า 400 ทั้งที่ไม่มีช่องให้เห็น เปิด `OMSR` หาเลขกลุ่ม แล้ว `OMS9` พบว่า field reference DC01 ของ plant 1100 เป็น Hide ตั้งไว้ปีก่อนเพราะ "คลังนี้ไม่ใช้ safety stock"

**สาเหตุ** ซ่อนช่องโดยไม่ล้างค่า

**แก้** เปลี่ยนเป็น Opt. Entry ชั่วคราว ล้างค่าด้วย `MASS` แล้วค่อยซ่อนกลับ
:::
