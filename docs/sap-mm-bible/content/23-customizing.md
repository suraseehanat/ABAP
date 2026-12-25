# Customizing ที่กำหนดพฤติกรรมของ MM01

Customizing คือการตั้งค่าที่บอกว่า `MM01` จะแสดงแท็บไหน บังคับช่องไหน และให้เลือกค่าอะไรได้บ้าง ถ้าสงสัยว่าทำไมวัสดุตัวนี้ไม่มีแท็บ Sales ทำไมช่องนี้บังคับเฉพาะ FERT หรือทำไม plant ใหม่รับของไม่ได้ ให้เปิดดูการตั้งค่าตามบทนี้

ทีม config เป็นคนแก้ค่าเหล่านี้ในระบบพัฒนา (DEV) ค่าที่แก้ถูกเก็บลงใบรายการที่เรียกว่า transport request แล้วจึงส่งใบนั้นไประบบทดสอบ (QAS) และระบบใช้งานจริง (PRD) key user ไม่ต้องแก้เอง แต่ถ้าเปิดดูเป็นจะแจ้งงานได้ตรงจุด

เลขบัญชี รหัส valuation class ใหม่ และเลข field selection group ในบทนี้เป็นตัวอย่างของบริษัทไทยแคบิเนต

## การตั้งค่าสามชุดที่กำหนดหน้าจอของ MM01

หลังกด Enter จากหน้าแรกของ `MM01` ระบบหาคำตอบสามข้อตามลำดับ คือเปิด view ไหนได้ ใช้จอชุดไหน และแต่ละช่องต้องกรอกหรือไม่ แต่ละข้ออ่านจากคนละตาราง เวลาหน้าจอไม่เป็นอย่างที่คิด ให้หาก่อนว่าติดที่ข้อไหน ในรูปมีคำว่า screen sequence คือชุดของแท็บและลำดับของแท็บ ส่วน field reference คือชื่อชุดกติกาของช่อง ทั้งสองคำอธิบายละเอียดในหัวข้อของตัวเอง

```flow
caption: สามข้อที่ MM01 ตรวจก่อนแสดงแท็บแรก
colW: 230
gapX: 56
nodes:
  - {id: a1, at: [0, 0], t: "รหัส view ที่อนุญาต", k: table, fields: ["T134-PSTAT ตาม Material Type", "T130W-PSTAT ตาม plant", "T130M-PSTAT ตาม T-code", "สิทธิ์ M_MATE_STA"]}
  - {id: a2, at: [1, 0], t: "1. เปิด view ไหนได้", s: "ต้องได้รับอนุญาตครบทุกที่", k: sap}
  - {id: a3, at: [2, 0], t: "รายการใน Select View(s)", s: "เงื่อนไขของ plant ตรวจทีหลัง", k: doc}
  - {id: b1, at: [0, 1], t: "อ้างอิงของจอ (T133K)", k: table, fields: ["TRREF ตาม T-code", "BDREF ตามผู้ใช้", "MBREF ตาม Material Type", "BBREF ตาม Industry Sector"]}
  - {id: b2, at: [1, 1], t: "2. ใช้จอชุดไหน", s: "ได้ screen sequence หนึ่งชุด", k: sap}
  - {id: b3, at: [2, 1], t: "แท็บและลำดับของแท็บ", k: doc}
  - {id: c1, at: [0, 2], t: "อ้างอิงของช่อง (T130A)", k: table, fields: ["FLREF ตาม Material Type", "FLREF ตาม Industry Sector", "FLREF ตาม plant, T-code", "ตาม Procurement type"]}
  - {id: c2, at: [1, 2], t: "3. แต่ละช่องกรอกได้แค่ไหน", s: "ใช้ค่าที่เข้มที่สุด", k: sap}
  - {id: c3, at: [2, 2], t: "ซ่อน ดูได้ บังคับ หรือไม่บังคับ", k: doc}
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

ก่อนเปิด customizing ให้ดูจอ Organizational Levels ก่อนว่าใส่ครบหรือยัง เพราะช่องที่ขึ้นบนจอขึ้นกับระดับองค์กรที่ผู้ใช้ใส่ด้วย [@help-dc14c453] เช่น ถ้าไม่ใส่ Storage Location ช่องระดับที่เก็บจะไม่ขึ้น กรณีนี้ไม่ต้องแก้ค่าอะไร ถ้าใส่ครบแล้วยังผิดอยู่ ให้ดูตามตารางนี้

| อาการ | ติดที่ข้อ | เปิดดูที่ |
|---|---|---|
| ไม่มี view ในรายการ ไม่ว่าจะใช้ plant ไหน | 1 | `OMS2` กล่อง User departments |
| มี view ในรายการ แต่ใส่ plant นี้แล้วไม่ได้แท็บ | 1 | `OMSA` บรรทัดของ plant นั้น |
| ไม่มี view ในรายการ เฉพาะผู้ใช้บางคน | 1 | สิทธิ์ของผู้ใช้ (บทที่ 25) |
| มีแท็บ แต่ลำดับหรือหน้าตาต่างจากเพื่อน | 2 | `OMT3E` โฟลเดอร์ User screen reference |
| มีแท็บ แต่ช่องหายไป เป็นสีเทา หรือถูกบังคับ | 3 | `OMSR` เพื่อหาเลขกลุ่มของช่อง แล้วดูกลุ่มนั้นใน `OMS9` |

## แผนที่เมนู SPRO

การตั้งค่าของ material master อยู่ในเมนูของ `SPRO` ใต้กิ่ง Logistics - General > Material Master เปิด `SPRO` แล้วกด SAP Reference IMG จะเห็นผังเมนู (IMG) ตามรูป แต่ละบรรทัดมีไอคอนเอกสารสำหรับอ่านคำอธิบาย และไอคอนนาฬิกาสำหรับเปิดจอตั้งค่า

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
  - "ใช้ดูว่าใครแก้ค่าอะไรเมื่อไร ดูได้เฉพาะระบบที่เปิดการบันทึกประวัติของตารางไว้"
  - "ทำครั้งเดียวตอนเปิดบริษัทใหม่ อย่าใช้เปลี่ยนงวดประจำเดือน (บทที่ 15)"
  - "รหัสในวงเล็บคือ T-code ที่พิมพ์ในช่องคำสั่งได้เลย ใส่ไว้ให้ในรูปนี้เท่านั้น บนจอจริงไม่มี"
```

ถ้ารู้ T-code แล้วไม่ต้องไล่เมนู ตารางนี้รวม T-code ที่ใช้บ่อย [@help-3363506423] ชื่อในคอลัมน์ตารางใช้เปิดดูค่าด้วย `SE16N` ได้โดยไม่ต้องเข้าจอตั้งค่า

| ตั้งเรื่องอะไร | T-code | ตาราง | มีผลกับผู้ใช้อย่างไร |
|---|---|---|---|
| Material Type | `OMS2` | `T134`, `T134T`, `T134M` | กำหนด view ที่เปิดได้ การคุมจำนวนและมูลค่า และ price control เริ่มต้น |
| ช่วงเลขวัสดุ | `MMNR` | `NRIV` แล้วเขียนรหัสช่วงกลับไปที่ `T134-NUMKI`, `T134-NUMKE` | ต้องพิมพ์เลขเอง หรือให้ระบบออกเลขให้ (บทที่ 3) |
| รูปแบบเลขวัสดุ | `OMSL` | `TMCNV` | ความยาวของเลข และการแสดงเลขศูนย์นำหน้า (บทที่ 3) |
| Industry Sector | `OMS3` | `T137` | รายการให้เลือกในหน้าแรก และชุดกติกาช่องของแต่ละ sector |
| Material Group | `OMSF` | `T023`, `T023T` | รายการให้เลือกใน Basic data 1 |
| Material status | `OMS4` | `T141`, `T141T` | แต่ละรหัสห้ามหรือเตือนที่งานไหน (บทที่ 15) |
| Valuation class | `OMSK` | `T025`, `T025K`, `T134-KKREF` | รายการให้เลือกใน Accounting 1 (บทที่ 11) |
| Price control | `OMW1` | `T134-VPRSV`, `T134-KZVPR` | ผู้ใช้เปลี่ยน V เป็น S เองได้หรือไม่ |
| กลุ่มของช่อง | `OMSR` | `T130F` | ใช้หาว่าช่องหนึ่งอยู่กลุ่มเลขอะไร |
| กติกาของช่อง | `OMS9` | `T130A`, `T133F` | ช่องถูกซ่อน ดูได้อย่างเดียว บังคับ หรือไม่บังคับ |
| ค่าตาม plant | `OMSA` | `T130W` | view ที่ใช้ได้ใน plant นั้น |
| ชุดจอ (screen sequence) | `OMT3B` | `T133A` และตารางอื่นที่ขึ้นต้นด้วย T133 | แต่ละแท็บมีกล่องข้อมูลอะไรบ้าง |
| ใครได้จอชุดไหน | `OMT3E` | `T133K` | ผู้ใช้สองคนอาจเห็นแท็บไม่เหมือนกัน |
| ลำดับแท็บ | `OMT3R` | ตารางที่ขึ้นต้นด้วย T133 | เช่น ให้ Accounting ขึ้นก่อน Purchasing |
| จอย่อยที่เปิดด้วยปุ่ม | `OMT3Z` | ตารางที่ขึ้นต้นด้วย T133 | แท็บที่อยู่ใน Additional Data |
| ค่ากลางของ material master | `OMT0` | `T130S` | เช่น การใช้เลขของผู้ผลิต (MPN), การให้หลายคนแก้วัสดุตัวเดียวกันคนละ plant พร้อมกัน (shared lock) และการตรวจช่องบังคับ |
| ชนิดของข้อความ | `OMT4` | ตั้งแยกตามเลขข้อความ | ข้อความนั้นเป็นแค่คำเตือน หรือห้ามทำต่อ |
| Company code ที่ใช้ MM | `OMSY` | `MARV` | งวดแรกที่เริ่มลงบัญชีสต็อกได้ |
| หน่วยนับ | `CUNI` | `T006`, `T006A` | หน่วยที่กรอกได้ |
| ภาษีขายตามประเทศ | `OVK1` | `TSTL` | บรรทัดภาษีที่ขึ้นใน Sales: sales org. 1 |

## ข้อ 1: เปิด view ไหนได้

แต่ละ view มีรหัสหนึ่งตัวอักษร เช่น K คือ Basic data และ E คือ Purchasing SAP กำหนดรหัสไว้ตายตัว บริษัทสร้างเพิ่มไม่ได้ [@help-3363506165] ที่ตั้งได้คือ Material Type (`T134-PSTAT`) และ plant (`T130W-PSTAT`) จะใช้รหัสไหนบ้าง view ระดับ plant จะขึ้นเมื่อมีรหัสอยู่ครบทั้งสองที่

ส่วนของ plant ตั้งที่ `OMSA` ซึ่งคนมักลืมดู ตัวอย่างเช่น plant 1100 เป็นคลังกระจายสินค้า ไม่มีการผลิต จึงเอา Work scheduling ออกเฉพาะ plant นี้ได้โดยไม่ต้องแก้ Material Type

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
        - ["1000", Rayong Plant, KCVEDPAFLSQBG, "0001"]
        - ["1100", Bangna Distribution Center, {v: KCVEDLSQBG, n: 1}, {v: DC01, n: 2}]
notes:
  - "เก็บที่ `T130W-PSTAT` บรรทัดนี้ไม่มี A, P, F ผู้ใช้ที่ใส่ plant 1100 จึงไม่ได้ Work scheduling แม้ Material Type FERT จะเปิดไว้ และจะเจอข้อความ `M3 260`"
  - "ชื่อชุดกติกาของช่องที่ plant นี้ใช้ (ดูข้อ 3) ถ้าใส่ชื่อชุดที่ไม่มีอยู่จะเจอ `M3 217` ค่า 0001 กับ DC01 เป็นตัวอย่าง"
```

`M3 260` คือ "Plant & does not have maint. status &" [@ds-m3] แปลว่า plant นั้นไม่มีรหัส view ที่ต้องใช้

หลังเปิด plant ใหม่ ให้ตรวจสองตารางนี้ด้วย `SE16N` ทุกครั้ง ถ้าสร้าง plant ด้วยการคัดลอกมักได้แถวมาครบ แต่ถ้าสร้างขึ้นใหม่ทั้งหมดมักขาด

- `T130W` ต้องมีแถวของ plant ใหม่ ไม่อย่างนั้นจะเปิด view ระดับ plant ไม่ได้
- `T134M` ต้องมีแถวของ plant ใหม่ครบทุก Material Type ตารางนี้บอกว่า type ไหนคุมจำนวนและมูลค่า ถ้าขาดจะรับของไม่ได้

## ข้อ 2: ใช้จอชุดไหน

Screen sequence คือชุดของแท็บ แต่ละแท็บประกอบด้วยกล่องข้อมูลหลายกล่องเรียงกัน กล่องหนึ่งเรียกว่า subscreen ระบบเลือกว่าจะใช้ชุดไหนจากสี่อย่าง คือ T-code, ผู้ใช้, Material Type และ Industry Sector [@help-5f14c453] สี่อย่างนี้ไม่ได้ใส่ชื่อตรง ๆ แต่ใส่เป็นรหัสอ้างอิง (screen reference) เพื่อให้หลายคนหรือหลาย type ใช้บรรทัดเดียวกันได้ ดอกจันแปลว่าใช้กับทุกค่า

```sapgui
caption: OMT3E โฟลเดอร์ Screen sequence control บรรทัดที่สองให้ผู้ใช้กลุ่มคลังใช้ชุด Z1
tcode: OMT3E
title: 'Change View "Screen sequence control": Overview'
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: [New Entries]
body:
  - table:
      cols: [{h: "SRef: trans.", w: 12}, {h: "SRef: user", w: 11}, {h: "SRef: matl type", w: 14}, {h: "SRef: industry", w: 13}, {h: SSq, w: 5}, {h: Screen seq. description, w: 28}]
      rows:
        - ["01", "*", "*", "*", {v: "21", n: 1}, Std ind.(short) tab pages]
        - ["01", {v: LO, n: 2}, "*", "*", Z1, Thai Cabinet logistics]
        - ["01", "*", {v: ROH, n: 3}, "*", "21", Std ind.(short) tab pages]
notes:
  - "ชุดมาตรฐานของ SAP ห้ามแก้ตรง ถ้าต้องแก้ให้คัดลอกเป็นชื่อที่ขึ้นต้นด้วย Z"
  - "รหัสอ้างอิงของผู้ใช้ `T133K-BDREF` ตั้งเองได้ ยาว 2 ตัว ใครใช้รหัสนี้บ้างดูที่โฟลเดอร์ User screen reference (`USRM0-BDREF`)"
  - "ค่านี้มาจากช่อง SRef: material type ใน `OMS2` (`T134-MBREF`) ไม่ใช่รหัสของ type เอง หลาย type จึงใช้ค่าเดียวกันได้"
```

ค่า 01 ในคอลัมน์แรกหมายถึง T-code กลุ่ม MM01, MM02, MM03 [@help-b6c3b653] โดยทั่วไประบบใช้บรรทัดที่ระบุค่าตรงก่อนบรรทัดที่เป็นดอกจัน แต่ยังไม่พบเอกสารของ SAP ที่เขียนลำดับนี้ไว้ จึงควรทดสอบกับผู้ใช้หนึ่งคนก่อน

ตัวอย่างนี้สร้างชุดจอใหม่ชื่อ Z1 แล้วให้ผู้ใช้ทดสอบหนึ่งคนเห็นก่อน

1. เปิด `OMT3B` เลือกบรรทัดชุด 21 กด Copy As... ใส่รหัส Z1 กับชื่อชุด แล้วกด Enter ชุดมาตรฐานอย่าง 21 และ 23 ห้ามแก้ตรง [@help-534d74b6]
2. เลือกบรรทัด Z1 ดับเบิลคลิก Data screens ทางซ้าย เลือกแท็บที่ต้องการแก้ แล้วดับเบิลคลิก Subscreens เพื่อเพิ่ม ลบ หรือสลับกล่อง เสร็จแล้วกด Save
3. เปิด `OMT3R` ถ้าต้องจัดลำดับแท็บ แท็บที่เพิ่มใหม่จะอยู่ท้ายสุดเสมอ [@help-e65ca4e2]
4. เปิด `OMT3E` ที่โฟลเดอร์ User screen reference ใส่ชื่อผู้ใช้ทดสอบคู่กับรหัสอ้างอิงใหม่ เช่น LO
5. ที่โฟลเดอร์ Screen sequence control เพิ่มบรรทัด 01, LO, ดอกจัน, ดอกจัน แล้วใส่ Z1 ในช่อง SSq กด Save [@help-83f0ed7e]
6. ให้ผู้ใช้ทดสอบเปิด `MM02` กับวัสดุที่มี view ครบ ต้องเห็นแท็บตามที่แก้ ส่วนผู้ใช้คนอื่นต้องเห็นเหมือนเดิม

ในข้อ 1 ระบบอาจแจ้ง error เรื่องค่าตั้งต้นของผู้ใช้ เช่น storage location ที่เลิกใช้แล้ว กดข้ามไปได้ หรือกดยกเลิก เปิด `OMT3U` ลบค่านั้นออก แล้วคัดลอกใหม่ [@help-534d74b6]

ถ้าชุดจอที่ใช้ไม่มี view สำหรับ Industry Sector กับ Material Type คู่นั้น ผู้ใช้จะเจอ `M3 147` "No view & for industry sector ref. & and mat. type ref. &"

::: tip อย่าสร้างชุดจอถ้าแค่อยากซ่อนช่อง
เมื่อ SAP เพิ่มกล่องใหม่ใน release ถัดไป ชุดจอที่คัดลอกมาจะไม่ได้กล่องนั้น ต้องมีคนเทียบกับชุดมาตรฐานทุกครั้งที่ upgrade ถ้าต้องการแค่ซ่อนหรือบังคับช่อง ให้ใช้ field selection ในหัวข้อถัดไป
:::

## ข้อ 3: ช่องไหนซ่อน บังคับ หรือไม่บังคับ

### หาเลขกลุ่มของช่องก่อน

การซ่อนหรือบังคับช่องเรียกว่า field selection SAP ไม่ให้ตั้งทีละช่อง ต้องตั้งทั้งกลุ่ม และช่องหนึ่งอยู่ได้กลุ่มเดียว [@help-12bab351] จึงต้องหาเลขกลุ่มก่อน แล้วดูว่ามีช่องไหนอยู่กลุ่มเดียวกันบ้าง

1. ที่ช่องบนจอ `MM01` กด F1 แล้วเปิด Technical Information จดชื่อตารางกับชื่อฟิลด์ เช่น MVKE กับ KTGRM (วิธีดูอยู่บทที่ 4)
2. เปิด `OMSR` กด Position... พิมพ์ MVKE-KTGRM แล้วกด Enter จอจะเลื่อนไปที่บรรทัดนั้น
3. จดเลขในคอลัมน์ FGr แล้วดูว่ามีช่องอื่นที่ใช้เลขเดียวกันหรือไม่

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
        - [MARC-LGPRO, "084", {cb: true}, D, Issue storage location]
        - {c: [MVKE-KTGRM, "120", {cb: true}, V, Account assignment group], sel: true}
notes:
  - "รหัส view ที่มีช่องนี้ `T130F-PSTAT` Purchasing Group อยู่ทั้งใน Purchasing และ MRP 1 แก้ที่แท็บไหนก็คือช่องเดียวกัน"
  - "เลขกลุ่ม `T130F-FGRUP` เลขกลุ่มและรหัส view ในรูปนี้สมมติขึ้น ให้ดูจากระบบของคุณ ช่องที่ใช้เลขเดียวกันจะได้กติกาเดียวกัน"
  - "ถ้าติ๊ก ระบบจะคัดลอกค่าของช่องนี้มาให้เมื่อใช้ Reference ใน MM01 `T130F-KZREF`"
```

ถ้าใช้ Reference ใน `MM01` แล้วบางช่องไม่ถูกคัดลอกมา ให้ดูคอลัมน์ Propose field cont. ของช่องนั้น ตัวอย่างในระบบมาตรฐานคือ production version ซึ่งไม่ได้ติ๊กไว้ [@help-8615c453] ใน S/4HANA ตั้งค่านี้ที่กิจกรรม Define Copy Behavior of Fields in Material Master ใต้ Field Selection เหมือนกัน [@help-c2f3f66e]

ถ้าต้องแยกช่องหนึ่งออกไปตั้งกติกาต่างหาก ให้ย้ายไปกลุ่มว่างที่ SAP เว้นไว้ให้ลูกค้าเท่านั้น และจดไว้ว่าย้ายจากกลุ่มไหน เพราะการ upgrade อาจตั้งกลับเป็นค่าเดิม

### กติกามาจากห้าที่

กติกาของแต่ละกลุ่มตั้งแยกตามชุดที่เรียกว่า **field reference** ตอนเปิดวัสดุหนึ่งตัว ระบบอ่านกติกาจาก field reference ห้าชุดนี้พร้อมกัน

| Field reference ของ | เก็บที่ | ตัวอย่างค่า |
|---|---|---|
| Material Type | `T134-FLREF` | ROH, FERT, HAWA |
| Industry Sector | `T137-FLREF` | M, C |
| Plant | `T130W-FLREF` | 0001, DC01 |
| T-code | `T130M-FLREF` | MM01, MM02, MM03 และ MAL1, MAL2 เมื่อโหลดผ่าน ALE (การส่งข้อมูลหลักระหว่างระบบ) |
| Procurement type (ช่องใน MRP 2) | ชื่อชุดคือค่าของช่อง | E ผลิตเอง, F ซื้อจากภายนอก, X ทั้งสองแบบ |

ชื่อชุดทั้งหมดต้องมีอยู่ใน `T130A` ถ้าใส่ชื่อที่ไม่มี ผู้ใช้จะเจอข้อความ เช่น `M3 174` "Field selection string for procurement type & not in table T130A" หรือ `M3 213` "Field selection string for transaction does not exist" [@ds-m3]

ในจอ `OMS9` แต่ละบรรทัดคือ field reference หนึ่งชุด และเลือกได้หนึ่งแบบ คือ Hide ซ่อนช่อง, Display ดูได้อย่างเดียว, Reqd. Entry ต้องกรอก และ Opt. Entry กรอกหรือไม่ก็ได้

```sapgui
caption: OMS9 กลุ่มของช่อง Acct assignment grp แต่ละ field reference ตั้งไว้ไม่เหมือนกัน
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
        - ["0001", {rb: false}, {rb: false}, {rb: false}, {rb: true}]
        - [{v: FERT, n: 2}, {rb: false}, {rb: false}, {rb: true}, {rb: false}]
        - [HAWA, {rb: false}, {rb: false}, {rb: true}, {rb: false}]
        - [M, {rb: false}, {rb: false}, {rb: false}, {rb: true}]
        - [MM01, {rb: false}, {rb: false}, {rb: false}, {rb: true}]
        - [{v: MM03, n: 3}, {rb: false}, {rb: true}, {rb: false}, {rb: false}]
        - [NLAG, {rb: false}, {rb: false}, {rb: false}, {rb: true}]
notes:
  - "เลขกลุ่มเป็นตัวอย่าง ดูรายชื่อช่องในกล่อง Fields ก่อนแก้ทุกครั้ง เพราะค่าที่เลือกมีผลกับทุกช่องในกล่องนั้น"
  - "บริษัทตั้งให้ FERT กับ HAWA ต้องกรอก เพื่อไม่ให้ใบแจ้งหนี้ลูกค้าติดเรื่องบัญชีรายได้ (บทที่ 9)"
  - "MM03 เป็น T-code สำหรับดูอย่างเดียวอยู่แล้ว (`T130M-AKTYP`) ทุกช่องจึงเป็นสีเทา ไม่ต้องมาตั้งทีละกลุ่ม"
```

### ถ้ากติกาขัดกัน ระบบใช้ค่าที่เข้มที่สุด

**Hide > Display > Reqd. Entry > Opt. Entry**

ช่องจะเป็น Opt. Entry ได้ก็ต่อเมื่อทุก field reference ตั้งเป็น Opt. Entry ทั้งหมด ลำดับนี้ SAP เขียนไว้ในเอกสารฝั่งจัดซื้อ [@help-3362167944] และเอกสารเรื่องสถานะช่องทั่วไป [@help-bfe8d353] ฝั่ง material master ใช้หลักเดียวกัน แต่ยังไม่พบเอกสารที่เขียนไว้ตรง ๆ จึงควรลองใน DEV ก่อน

ตัวอย่างช่อง Acct assignment grp (`MVKE-KTGRM`) ตามค่าในรูป โดยสมมติว่าของ plant และ procurement type เป็น Opt. Entry ทั้งหมด

| วัสดุและ T-code | Material Type | Sector | T-code | ผลบนจอ |
|---|---|---|---|---|
| FG-CABINET-001 ใน `MM01` | Reqd. | Opt. | Opt. | ต้องกรอก |
| FG-CABINET-001 ใน `MM03` | Reqd. | Opt. | Display | ช่องเป็นสีเทา ไม่ถามแม้ยังว่าง |
| NS-PEN-001 (NLAG) ใน `MM01` | Opt. | Opt. | Opt. | กรอกหรือไม่ก็ได้ |
| FERT ที่สร้างด้วย sector C ซึ่งตั้ง Hide | Reqd. | Hide | Opt. | ช่องไม่ขึ้นเลย จึงไม่มีใครรู้ว่ายังไม่ได้กรอก |

แถวสุดท้ายเจอบ่อยเวลาตั้งบังคับที่ Material Type แล้วผู้ใช้แจ้งว่าไม่เห็นช่อง ให้ไล่ดู field reference ให้ครบทั้งห้าชุด ถ้ายังหาไม่เจอ ให้ developer ตั้งจุดหยุด (breakpoint) ที่ function module MATERIAL_FIELD_SELECTION_NEW แล้วดูว่าชุดไหนส่งค่าอะไรเข้ามา [@ds-mfsn]

### ข้อจำกัดของ field selection

- **บังคับได้เฉพาะ view ที่เปิด** ถ้าผู้ใช้ไม่ได้เลือก Sales: sales org. 2 ตอนสร้าง ระบบจะไม่ถาม Acct assignment grp ต้องใช้รายงานตรวจความครบตามหาทีหลัง (บทที่ 27)
- **ตรวจได้แค่ว่ามีค่า ตรวจไม่ได้ว่าค่าถูก** ถ้าต้องตรวจว่า class ตรงกับ Material Group ต้องให้ developer เขียนเพิ่มใน BAdI (บทที่ 24)
- **การโหลดผ่าน ALE และ BAPI ใช้ชุด MAL1 กับ MAL2 แทน MM01 กับ MM02** [@help-8914c453] ถ้าตั้งบังคับไว้ที่บรรทัด MM01 อย่างเดียว ไฟล์ที่โหลดเข้ามาจะไม่ถูกบังคับ แต่ถ้าตั้งบังคับที่ Material Type จะมีผลทั้งสองทาง
- **ล็อกช่องหลังอนุมัติไม่ได้** เรื่องนี้ใช้กิจกรรม Define Lock-Relevant Fields (`T130F-FIXRE`) แล้วตั้งล็อกที่วัสดุแต่ละตัว [@help-97e3b653]

::: warn ก่อนตั้งบังคับช่องที่ใช้งานอยู่ ให้หาวัสดุเก่าที่ช่องนั้นว่างก่อน
เมื่อช่องเป็นช่องบังคับ วัสดุเก่าที่ช่องนั้นว่างจะแก้อะไรใน view นั้นไม่ได้จนกว่าจะกรอก เช่น คนที่มาแก้ Purchasing Group อาจถูกถามค่าที่ตัวเองไม่รู้ ให้ค้นวัสดุที่ช่องว่างด้วย `SE16N` แล้วเติมค่าด้วย `MASS` ให้ครบก่อนส่งการตั้งค่าขึ้น production
:::

## รายการที่ผู้ใช้เลือกในแต่ละ view

### Purchasing value key

เมื่อเลือกรหัสในช่อง Purchasing value key ของ Purchasing view ระบบจะดึงค่าทั้งชุดในตารางข้างล่างมาแสดง ทีม config สร้างรหัสที่ `SPRO` > Materials Management > Purchasing > Material Master > Define Shipping Instructions > Define Purchasing Value Keys [@help-ecc31656] ค่าเก็บที่ `T405`

| ช่อง | ฟิลด์ | key 3 เหล็ก (ตัวอย่าง) | key 2 นำเข้า (ตัวอย่าง) |
|---|---|---|---|
| ทวงผู้ขายครั้งที่ 1, 2, 3 (วัน) | `T405-MAHN1`, `T405-MAHN2`, `T405-MAHN3` | 3-, 3, 10 | 30-, 14-, 7 |
| รับขาดได้กี่เปอร์เซ็นต์ | `T405-UNTTO` | 10.0 | 2.0 |
| รับเกินได้กี่เปอร์เซ็นต์ | `T405-UEBTO` | 5.0 | 0.0 |
| รับเกินไม่จำกัด | `T405-UEBTK` | ว่าง | ว่าง |
| ต้องส่งอย่างน้อยกี่เปอร์เซ็นต์จึงได้คะแนนส่งตรงเวลา (ใช้ให้คะแนนผู้ขายเท่านั้น) | `T405-WEPRZ` | 80.0 | 90.0 |
| ส่งคลาดกี่วันจึงนับว่าคลาด 100% (ใช้ให้คะแนนผู้ขายเท่านั้น) | `T405-WELFZ` | 5 | 14 |
| ผู้ขายต้องยืนยันใบสั่งซื้อ | `T405-KZABS` | X | X |
| คำสั่งการขนส่ง (Shipping instructions) | `T405-EVERS` | ว่าง | 02 |

key 3 คือรหัสที่ RM-STEEL-001 ใช้ (บทที่ 7) ค่าลบแปลว่าทวงก่อนถึงกำหนดส่ง [@help-107eb653] key 2 เหมาะกับของนำเข้าที่ต้องรู้ล่วงหน้าว่าเรือออกหรือยัง

การเปลี่ยนค่าใน key ไม่มีผลกับ info record และ PO ที่มีอยู่แล้ว เพราะระบบคัดลอกค่าไปเก็บใน info record ตั้งแต่ตอนสร้าง แล้ว PO ใหม่ก็ดึงค่าจาก info record อีกต่อหนึ่ง ถ้าต้องการให้ PO ใหม่ใช้ค่าใหม่ ต้องแก้ info record ด้วย (บทที่ 7)

### Material status

`OMS4` มีจอสองชั้น ชั้นแรกเป็นรายการรหัสทั้งหมด ดับเบิลคลิกที่รหัสจึงเข้าไปตั้งว่างานแต่ละอย่างเตือน (A) หรือห้าม (B) [@ds-t141; @ds-fedia] จอชั้นที่สองของรหัส 03 พร้อมวิธีเลือกค่าอยู่ในบทที่ 15

```sapgui
caption: OMS4 จอชั้นแรก มีห้ารหัสตามชุดตัวอย่างในบทที่ 15
tcode: OMS4
title: 'Change View "Material Status": Overview'
menu: [Table View, Edit, Goto, Selection, Utilities, System, Help]
apptb: [Details, New Entries, Copy As, Delete]
body:
  - table:
      cols: [{h: Material Status, w: 16}, {h: Description, w: 30}]
      rows:
        - ["01", {v: New - not ready, n: 1}]
        - ["03", Phase-out]
        - {c: ["04", {v: Stop buying and making, n: 2}], sel: true}
        - ["05", {v: Obsolete, n: 3}]
        - ["09", {v: On hold - data correction, n: 4}]
status: {k: S, t: ""}
notes:
  - "ห้ามจัดซื้อ MRP ผลิต และเบิก ให้เตือนอย่างเดียวตอนใส่ใน BOM เพื่อให้เตรียม BOM ไว้ก่อนได้"
  - "ห้ามจัดซื้อ MRP ผลิต และใส่ใน BOM เว้นช่อง Inventory mgmt ว่างไว้ เพื่อเบิกของที่เหลือออกได้"
  - "ห้ามทุกงาน ใช้เมื่อสต็อกเป็นศูนย์แล้ว"
  - "ห้ามเบิก ส่วนจัดซื้อ วางแผน และผลิตแค่เตือน"
```

ก่อนใส่ B ที่ช่อง Inventory mgmt ให้ตรวจว่าไม่มีสต็อกเหลือ เพราะของที่ค้างอยู่จะเบิกออกไม่ได้จนกว่าจะเปลี่ยนสถานะกลับ

### MRP

ค่ากลางของการวางแผน (MRP) ตั้งได้สองระดับ คือระดับ plant ที่ `OPPQ` และระดับ MRP group ที่ `OPPR` ตัวอย่างค่าที่ตั้งได้ทั้งสองระดับคือ rescheduling horizon ซึ่งเป็นช่วงเวลาที่ระบบตรวจว่าควรเลื่อนใบสั่งเดิมให้เร็วขึ้นหรือไม่ [@help-0a98b653]

วัสดุที่ใส่ MRP group (`MARC-DISGR`) ใช้ค่าของกลุ่ม วัสดุที่ไม่ใส่ใช้ค่าของ plant เช่น ตอนรัน MRP ทั้ง plant ระบบหา creation indicator (ตัวบอกว่าให้สร้างใบขอซื้อหรือ planned order) ที่ MRP group ก่อน ถ้าไม่มีจึงดูค่าของ plant [@help-4398b653]

ถ้าวัสดุสองตัวกรอกช่อง MRP อื่นเหมือนกันทุกช่องแต่ MRP ให้ผลต่างกัน ให้เทียบช่อง MRP group ก่อน

T-code ของรายการอื่นในแท็บ MRP มีดังนี้

| ตั้งเรื่องอะไร | T-code | ตาราง |
|---|---|---|
| เปิดใช้ MRP ในแต่ละ plant | `OMDU` | เป็นการเปิดหรือปิด ไม่ใช่รายการให้เลือกใน MM01 |
| MRP controller | `OMD0` | `T024D` |
| Lot size | `OMI4` | `T439A` |
| Special procurement | `OMD9` | `T460A` |
| Range of coverage profile | `OMIA` | `T438R` |
| Planning strategy group | `OPPT` | `T461P` |

### หน่วยนับ

`CUNI` ใช้ตั้งหน่วย จำนวนทศนิยม และรหัส ISO ของหน่วย ระบบมาตรฐานมีหน่วยที่ใช้กันทั่วไปเกือบครบแล้ว ก่อนเพิ่มหน่วยใหม่จึงควรค้นดูก่อน ระวังว่ารหัสที่เก็บในตารางไม่ตรงกับที่เห็นบนจอ เช่น PC บนจอภาษาอังกฤษ (`T006A-MSEH3`) เก็บเป็น ST (`T006-MSEHI`)

จำนวนทศนิยมต้องตั้งให้ถูกตั้งแต่แรก ถ้าแก้หลังเริ่มใช้งาน เอกสารเก่าที่ปัดเศษไปแล้วจะไม่เปลี่ยนตาม

## ตัวอย่างเต็ม: สร้าง ZROH สำหรับวัตถุดิบนำเข้า

### ก่อนเริ่ม: ต้องสร้าง Material Type ใหม่จริงหรือไม่

ฝ่ายจัดซื้อของไทยแคบิเนตขอ Material Type ใหม่สำหรับวัตถุดิบนำเข้า ให้ถามก่อนว่าต้องการอะไร

- ถ้าต้องการแค่แยกรายงาน ใช้ Material Group ก็พอ
- ถ้าต้องการแค่แยกบัญชีสต็อก เพิ่ม valuation class ใต้ ROH ก็พอ
- ถ้าต้องการบังคับช่องเฉพาะกลุ่มนี้ หรือแยกสิทธิ์คนสร้าง จึงควรสร้าง Material Type ใหม่

ที่ต้องถามก่อนเพราะ Material Type ที่ใช้งานแล้วลบยาก และเปลี่ยน type ให้วัสดุเดิมก็ลำบาก (บทที่ 13) กรณีนี้ต้องการทั้งแยกบัญชี บังคับช่อง Country of origin และแยกสิทธิ์คนสร้าง จึงควรสร้าง ZROH ให้เขียนสเปกตามตารางนี้และให้เจ้าของแต่ละข้อยืนยันก่อนเปิดจอ

| หัวข้อ | ROH เดิม | ZROH | ใครยืนยัน |
|---|---|---|---|
| ชื่อ | Raw materials | Raw materials - import | จัดซื้อ |
| View ที่เปิดได้ | K C E D P L Q S B G | เหมือน ROH | ทุกแผนก |
| เลขวัสดุ | ช่วง 02 พิมพ์เลขเอง | เหมือน ROH | ทีม master data |
| Price control | V | V เปลี่ยนเองได้ | บัญชีต้นทุน |
| Account category reference | 0001 | 0011 (ใหม่) | บัญชี |
| Valuation class | 3000 | 3005 (ใหม่) | บัญชี |
| ช่อง Country of origin | ไม่บังคับ | บังคับ | จัดซื้อ |
| Authorization group | ว่าง | ZIMP | ทีมสิทธิ์ |

ทำทุกขั้นใน DEV client 100 (client คือชุดข้อมูลที่แยกจากกันภายในระบบเดียว)

### ขั้นที่ 1: คัดลอก ROH ใน OMS2

1. เปิด `OMS2` ระบบแสดงรายชื่อ Material Type คลิกเลือกบรรทัด ROH แล้วกด Copy As...
2. เปลี่ยน Material Type เป็น `ZROH` แก้ชื่อเป็น Raw materials - import แล้วกด Enter
3. ระบบถามว่าจะคัดลอกข้อมูลที่ผูกอยู่ด้วยหรือไม่ เลือก copy all ข้อมูลนี้คือ Quantity/value updating (การคุมจำนวนและมูลค่า) ของทุก plant ถ้าไม่คัดลอก ทุก plant จะรับ ZROH ไม่ได้
4. ระบบแจ้งจำนวนแถวที่คัดลอกมา `SV 512` "Number of dependent entries copied: &" กด Enter
5. ดับเบิลคลิกบรรทัด ZROH ใส่ Authorization group เป็น ZIMP
6. กด Save ระบบเปิดหน้าต่างให้เลือก Customizing request ซึ่งเป็นใบที่เก็บค่าที่แก้เพื่อส่งไประบบอื่น กดสร้างใบใหม่ ใส่คำอธิบาย แล้วกด Save ถ้าสำเร็จจะขึ้น `SV 018` "Data was saved" จดเลข request ไว้ แล้วใช้ใบเดียวกันนี้ในทุกขั้นต่อไป

ช่อง Field reference กับ Acct cat. reference ยังไม่ต้องแก้ ปล่อยเป็นค่าของ ROH ไว้ก่อน เพราะระบบรับเฉพาะค่าที่สร้างไว้แล้ว ค่าใหม่จะสร้างในขั้นที่ 3 และ 4

```sapgui
caption: หน้ารายละเอียดของ ZROH เมื่อทำครบทุกขั้นแล้ว ช่องกรอบสีส้มคือช่องที่ต่างจาก ROH (รายชื่อ view แสดงบางส่วน)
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
  - "`T134-FLREF` เปลี่ยนเป็น ZROH ในขั้นที่ 4 ถ้ายังเป็น ROH การบังคับช่องจะมีผลกับวัสดุ ROH ทุกตัว"
  - "`T134-MBREF` คงเป็น ROH เพื่อให้ได้แท็บและลำดับแท็บเหมือน ROH โดยไม่ต้องแก้ OMT3B หรือ OMT3E"
  - "`T134-BEGRU` ผู้ใช้ที่ไม่มีกลุ่ม ZIMP ในสิทธิ์ M_MATE_MAR จะสร้าง ZROH ไม่ได้ คนที่มีสิทธิ์เป็นดอกจันสร้างได้อยู่แล้ว"
  - "`T134-KKREF` ก่อนทำขั้นที่ 3 จะยังเป็น 0001 ที่ได้มาจาก ROH"
```

ใส่ชื่อภาษาไทยด้วย โดยเลือกบรรทัด ZROH แล้วเปิดเมนู Goto > Translation (เก็บที่ `T134T`) ถ้าลืม คนที่ logon ภาษาไทยจะเห็น ZROH ไม่มีชื่อในรายการ F4

### ขั้นที่ 2: ผูกช่วงเลขใน MMNR

การคัดลอกใน `OMS2` ไม่ได้ผูกช่วงเลขให้ ต้องใส่ ZROH เข้ากลุ่มเดียวกับ ROH เอง ขั้นตอนนี้เหมือนจอช่วงเลขอื่นที่จัดเป็นกลุ่ม [@help-b0422a5a]

1. เปิด `MMNR` กด Groups (บางระบบใช้ชื่อ Define Groups)
2. หา ZROH ในส่วน Non-Assigned Elements ด้านล่าง ซึ่งเป็นรายการที่ยังไม่มีกลุ่ม แล้วคลิกเลือก
3. กด Element/Group ในหน้าต่างที่ขึ้นมา เลือกกลุ่มที่มี ROH อยู่ แล้วกด Enter
4. กด Save

ตรวจผลด้วย `SE16N` ตาราง `T134` ใส่ MTART = ZROH ช่อง `T134-NUMKE` ต้องเป็น 02 ถ้าข้ามขั้นนี้ คนที่สร้างวัสดุจะเจอ `M3 318` หรือ `M3 319`

### ขั้นที่ 3: valuation class ใน OMSK

Valuation class บอกว่าวัสดุลงบัญชีสต็อกเลขไหน แต่ Material Type ไม่ได้ผูกกับ valuation class ตรง ๆ ต้องผ่านกลุ่มที่ชื่อ account category reference (ARef) จึงต้องสร้างกลุ่มก่อน แล้วสร้าง valuation class ใต้กลุ่ม แล้วค่อยผูก type กับกลุ่ม

1. เปิด `OMSK` กดปุ่ม Account category reference กด New Entries ใส่ 0011 กับคำอธิบาย กด Save แล้วกด F3 กลับ
2. กดปุ่ม Valuation Class กด New Entries ใส่ 3005 ช่อง ARef ใส่ 0011 และคำอธิบาย กด Save แล้วกด F3 กลับ
3. กดปุ่ม Material type/account category reference บรรทัด ZROH มีอยู่แล้วเพราะคัดลอกมาจาก ROH เปลี่ยน ARef จาก 0001 เป็น 0011 แล้วกด Save

```sapgui
caption: OMSK หลังทำครบสามปุ่ม (รวมสามจอไว้ในรูปเดียว)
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
        - [{v: "0011", n: 1}, Ref. for imported raw material]
  - group: "2. Valuation classes"
    table:
      sel: false
      cols: [{h: ValCl, w: 6}, {h: ARef, w: 6}, {h: Description, w: 26}, {h: Description, w: 40}]
      rows:
        - ["3000", "0001", Raw materials 1, Reference for raw materials]
        - [{v: "3005", n: 2}, "0011", Raw materials import, Ref. for imported raw material]
  - group: "3. Account category reference/Material type"
    table:
      sel: false
      cols: [{h: MTyp, w: 6}, {h: Material type descr., w: 26}, {h: ARef, w: 6}, {h: Description, w: 34}]
      rows:
        - [ROH, Raw materials, "0001", Reference for raw materials]
        - [ZROH, Raw materials - import, {v: "0011", n: 3}, Ref. for imported raw material]
notes:
  - "กลุ่มใหม่ เก็บที่ `T025K`"
  - "valuation class หนึ่งตัวอยู่ใต้กลุ่มได้กลุ่มเดียว เก็บที่ `T025-KKREF`"
  - "หลังแก้บรรทัดนี้ ZROH เลือกได้เฉพาะ 3005 ถ้าใส่ 3000 จะเจอ `M3 180`"
```

จากนั้นแจ้งเลข 3005 ให้ทีม FI ผูกบัญชีใน `OBYC` อย่างน้อยสามรายการ คือ BSX (บัญชีสต็อก) GBB (บัญชีคู่ เช่น ค่าใช้จ่ายตอนเบิกใช้) และ PRD (ผลต่างราคา) ถ้ายังไม่ผูก ใบรับของใบแรกจะลงบัญชีไม่ได้ ทีม FI ทำตามนี้

1. สร้างบัญชี G/L ใหม่ใน `FS00` เพื่อแยกยอดวัตถุดิบนำเข้าออกจาก 1130100 ตัวอย่างนี้ใช้ 1130120 ส่วนบัญชีของ PRD กับ GBB ใช้เลขเดียวกับของ 3000 ได้
2. เปิด `OBYC` ดับเบิลคลิก BSX แล้วใส่ chart of accounts 1000
3. เพิ่มแถว valuation modif. 0001, valuation class 3005, account 1130120 แล้วกด Save
4. ทำซ้ำที่ PRD และ GBB ใน GBB ต้องเพิ่มแถวของทุก account modifier ที่วัสดุนี้จะใช้ อย่างน้อย VBR (เบิกใช้) และ INV (ตรวจนับ) วิธีเร็วคือดูว่า 3000 มีแถวอะไรบ้าง แล้วเพิ่มของ 3005 ให้ครบเท่ากัน
5. ทดสอบใน `OMWB` ด้วยวัสดุ ZROH, plant 1000 และ movement type 101 กับ 201 ทุก transaction key ต้องมีเลขบัญชีครบ

ความหมายของแต่ละช่องและรายการ account modifier อยู่ในบทที่ 18 การตั้งค่านี้ต้องไปถึงระบบปลายทางพร้อมกับ request ของ ZROH หรือไปก่อน

### ขั้นที่ 4: บังคับ Country of origin

1. เปิด `OMSR` กด Position... ค้น MARC-HERKL จดเลขกลุ่ม แล้วดูว่ามีช่องอื่นใช้เลขเดียวกันหรือไม่ เพราะช่องเหล่านั้นจะถูกบังคับไปด้วย
2. เปิด `OMS9` สร้าง field reference ชื่อ ZROH โดยคัดลอกจาก ROH ปุ่มคัดลอกอยู่คนละที่ในแต่ละ release ให้กดไอคอนเอกสารหน้ากิจกรรมนี้ใน `SPRO` เพื่ออ่านวิธีของ release คุณ ถ้าคัดลอกสำเร็จ ทุกกลุ่มจะมีบรรทัด ZROH ที่ค่าเหมือน ROH
3. เปิดกลุ่มที่จดไว้ในข้อ 1 ที่บรรทัด ZROH เลือก Reqd. Entry แล้วกด Save
4. ในกลุ่มเดียวกัน ดูบรรทัด MM01, sector M, ชุดของ plant 1000 (ช่อง Field reference ใน `OMSA`) และ procurement type F ต้องไม่มีบรรทัดไหนเป็น Hide หรือ Display เพราะสองแบบนี้เข้มกว่า Reqd. Entry
5. ถ้าบริษัทโหลดวัสดุผ่าน IDoc หรือ BAPI ให้ดูบรรทัด MAL1 กับ MAL2 แบบเดียวกัน แต่อย่าเปลี่ยนสองบรรทัดนี้เป็น Reqd. Entry เพราะจะบังคับวัสดุทุก Material Type ที่โหลดเข้ามา
6. กลับไป `OMS2` เปิดรายละเอียดของ ZROH เปลี่ยน Field reference จาก ROH เป็น ZROH แล้วกด Save

ถ้าลืมข้อ 6 ช่องจะไม่ถูกบังคับ เพราะ ZROH ยังใช้กติกาของ ROH อยู่ ถ้าข้อ 2 สร้างชุดเปล่าโดยไม่คัดลอก ต้องไล่ตั้งค่าใหม่ทุกกลุ่ม

### ขั้นที่ 5: ทดสอบ

ถ้าทดสอบใน client 100 ที่เพิ่งตั้งค่า ข้ามไปที่ตารางได้เลย ถ้าบริษัทมี client ทดสอบแยกต่างหากในระบบ DEV เดียวกัน ต้องดึงค่าไปก่อนด้วย `SCC1` [@help-3353523988]

1. Logon เข้า client ทดสอบ (client ที่จะรับค่า) แล้วเปิด `SCC1`
2. ใส่ client ต้นทางเป็น 100 และเลข request ที่จดไว้ในขั้นที่ 1
3. ติ๊ก Include tasks in request เพราะ request ยังไม่ได้ release
4. กด Start Immediately แล้วกดยืนยัน [@help-8d0009a7]

วิธีนี้ไม่ต้อง release request ก่อน [@help-6ca74a37] ถ้าทดสอบแล้วพบข้อผิด ก็กลับไปแก้ที่ client 100 ใน request เดิม แล้วดึงใหม่ได้

ทดสอบตามลำดับนี้ โดยใช้ plant 1000 และ storage location RM01

| ทำอะไร | ผลที่ต้องได้ |
|---|---|
| `MM01` สร้าง RM-IMPORT-T01 ใช้ type ZROH sector M แล้วกด Enter | ผ่านหน้าแรก ไม่เจอ `M3 318` หรือ `M3 319` |
| ดูรายการใน Select View(s) | มี view เท่ากับ ROH |
| เปิดแท็บ Foreign trade: Import เว้น Country of origin แล้วกด Enter | ระบบไม่ให้ผ่าน ขึ้น `00 055` ถ้าช่องบังคับอยู่ในแท็บที่ยังไม่ได้เปิดจะขึ้น `MG 144` |
| กด F4 ที่ช่อง Valuation Class | มี 3005 ให้เลือกตัวเดียว |
| สร้างวัสดุ ROH อีกตัว โดยเว้น Country of origin | บันทึกได้ แปลว่า ROH เดิมไม่ถูกกระทบ |
| `ME21N` สั่งซื้อ RM-IMPORT-T01 แล้วรับด้วย `MIGO` 101 | ได้ทั้ง material document และ accounting document |
| ดูบัญชีสต็อกใน accounting document | เป็นบัญชีที่ FI ผูกกับ 3005 ไม่ใช่ 1130100 ของ ROH |
| ลงใบแจ้งหนี้ด้วย `MIRO` เบิกใช้ด้วย movement type 201 และลงผลต่างตรวจนับด้วย `MI07` | ลงบัญชีได้ทุกใบ ไม่มีข้อความว่าหาบัญชีไม่เจอ |
| ขยาย RM-IMPORT-T01 ไป plant 1100 ให้ครบถึง Accounting แล้วรับของที่ 1100 | ได้เอกสารครบเหมือน plant 1000 |
| ให้ผู้ใช้ที่ไม่มีกลุ่ม ZIMP ลองสร้าง ZROH | ถูกห้ามด้วย `M3 851` |
| โหลด ZROH ด้วยโปรแกรมที่บริษัทใช้จริง โดยเว้น Country of origin | ถูกบังคับเหมือนใน MM01 |

::: s4 เรื่องที่ต่างใน S/4HANA
ขั้นที่ 1 ถึง 4 ทำเหมือนกัน แต่ถ้าต้องบังคับ commodity code (พิกัดศุลกากร) ด้วย อย่าตั้งที่ `MARC-STAWN` เพราะ S/4HANA เก็บพิกัดแบบมีช่วงวันที่ไว้ที่อื่น (บทที่ 7) ส่วนเลขวัสดุยาวได้ถึง 40 ตัว [@help-977cbd53]

การดึง request ข้าม client ใช้ `SCC1N` แทน `SCC1` ได้ตั้งแต่ SAP_BASIS 755 ส่วน `SCC1` เลิกใช้ตั้งแต่ 758 ใน `SCC1N` ให้ใส่เลข request เลือกชนิดเป็น F ใส่ client ต้นทางกับปลายทาง แล้วกด Execute [@help-8d0009a7]
:::

### ขั้นที่ 6: ส่ง transport ไป QAS และ PRD

เมื่อทดสอบผ่านแล้ว ให้ release request ใน `SE10` โดย release task ที่อยู่ข้างในก่อน แล้วจึง release ตัว request ทีม Basis จะนำเข้า QAS ให้ key user ทดสอบซ้ำ แล้วจึงนำเข้า PRD ค่าบางอย่างไม่ไปกับ request ต้องตั้งเองที่ปลายทางตามรูป

```flow
caption: ค่าที่ไปกับ transport และค่าที่ต้องตั้งเองที่ปลายทาง
colW: 168
gapX: 62
nodes:
  - {id: dev, at: [0, 0], t: "DEV client 100", s: "แก้ค่า ได้ customizing request", k: sap}
  - {id: tst, at: [1, 0], t: "DEV client ทดสอบ", s: "SCC1 ดึง request", k: proc}
  - {id: qas, at: [2, 0], t: "QAS", s: "key user เซ็นรับ", k: sap}
  - {id: prd, at: [3, 0], t: "PRD", s: "ขึ้นนอกเวลางาน", k: start}
  - {id: man, at: [1, 1], t: "ต้องตั้งเอง", s: "ช่วงเลข บัญชี G/L", k: warn}
  - {id: chk, at: [3, 1], t: "สร้างวัสดุจริง 1 ตัว", s: "เจ้าของข้อมูลตรวจ", k: doc}
edges:
  - [dev, tst, SCC1]
  - [tst, qas, release]
  - [qas, prd, อนุมัติ]
  - [man, qas, ตั้งเอง, {o: r, i: b, dash: true}]
  - [prd, chk, ตรวจ]
```

- **ช่วงเลขไม่ไปกับ request** การแก้ใน `MMNR` ไม่ถูกเก็บลง request เหมือนตารางทั่วไป ถ้าจะส่งต้องสั่งเองจากเมนู Interval > Transport [@help-fe0dcb53] แต่บริษัทส่วนใหญ่ตั้งเองในแต่ละระบบ เพราะเลขล่าสุดของ DEV ที่ติดไปด้วยอาจทับเลขของ PRD แล้วระบบจะออกเลขซ้ำ
- **บัญชี G/L ใหม่ต้องมีก่อน** `OBYC` เก็บแค่เลขบัญชีที่ผูกไว้ ให้ FI สร้างบัญชีนั้นใน `FS00` ของทุกระบบก่อนทดสอบ
- **ตรวจของใน request ก่อน release** เปิด `SE10` แล้วกางรายการจนเห็นชื่อตาราง ถ้าไม่มี `T134M` แปลว่าขั้นที่ 1 ไม่ได้เลือก copy all
- **ส่งค่าจาก OMS2, OMSK, OMS9 และ OBYC ไปพร้อมกัน** ถ้า OMS2 ไปถึงก่อน ผู้ใช้จะเริ่มสร้าง ZROH ได้ทั้งที่ยังไม่มี valuation class ให้เลือก
- **เทียบค่าหลังขึ้น QAS** เปิด `SE16N` ในทั้งสองระบบ ดูตาราง `T134`, `T134M`, `T130A` และ `T133F` ที่เป็น ZROH และตาราง `T025` ที่เป็น 3005 ค่าต้องเหมือนกัน ถ้าระบบเชื่อมต่อกันอยู่ ใช้ `SCMP` เทียบทั้งตารางได้

**เมื่อ transport ไม่ผ่าน** เปิด transport log จากจอแสดง request ใน `SE09` หรือ `SE10` [@help-de6b0d9f] log แยกตามขั้น export กับ import ของแต่ละระบบ โดยทั่วไปขั้นที่ขึ้น return code 0 คือสำเร็จ 4 คือมีคำเตือน และ 8 ขึ้นไปคือมีรายการที่ไม่สำเร็จ ให้กางขั้นนั้นดูว่าติดที่ตารางหรือค่าไหน แล้วแก้ใน DEV และส่งด้วย request ใหม่ [@help-de6b0d90] ห้ามแก้ค่าตรงใน QAS หรือ PRD เพราะค่าของแต่ละระบบจะต่างกันโดยไม่มี request บันทึกไว้

::: check ก่อนขออนุมัติขึ้น production
- จัดซื้อ บัญชีต้นทุน และทีมสิทธิ์เซ็นรับสเปกแล้ว
- `T134M` มีแถว ZROH ครบทุก plant ที่ใช้
- 3005 ผูกบัญชีใน `OBYC` ครบทุกรายการที่ทดสอบ
- มีชื่อทั้งภาษาไทยและภาษาอังกฤษ
- ระบุคนที่จะตั้งช่วงเลขใน QAS และ PRD พร้อมวันที่แล้ว
- role ที่มีกลุ่ม ZIMP พร้อมใช้ก่อนวันขึ้นระบบ
- รายงานและโปรแกรม Z ที่กรอง MTART = ROH แก้ให้รวม ZROH แล้ว
- ผู้ใช้รู้ว่าวัสดุแบบไหนใช้ ROH และแบบไหนใช้ ZROH
:::

ข้อที่พลาดบ่อยที่สุดคือเรื่องโปรแกรม Z ให้ developer ค้นคำว่า ROH ในโค้ด ใน variant (ค่าที่บันทึกไว้ในจอเลือกข้อมูล) และในงานที่ตั้งเวลารันไว้ ก่อนวันขึ้นระบบ

## ถ้าแก้ค่าที่ใช้อยู่แล้ว จะเกิดอะไรกับวัสดุเดิม

ค่าที่ตั้งใหม่มีผลทันที แต่ข้อมูลในวัสดุเดิมไม่เปลี่ยนตาม ผลในตารางนี้สรุปจากที่เก็บของแต่ละค่า ส่วนที่ตรวจกับ SAP แล้วมีเฉพาะเลขข้อความ จึงควรลองใน QAS กับวัสดุเดิมหนึ่งตัวก่อนแก้ทุกครั้ง

| แก้อะไร | เกิดอะไรกับวัสดุที่สร้างแล้ว | ต้องทำอะไรต่อ |
|---|---|---|
| เพิ่ม view ให้ Material Type | วัสดุเดิมยังไม่มี view นั้น | ใช้ `MM50` หารายชื่อ แล้วขยาย view ทีละตัว |
| เอา view ออกจาก Material Type | ข้อมูลยังอยู่ในตารางและโปรแกรมยังใช้ แต่ผู้ใช้มองไม่เห็นแล้ว | อย่าทำถ้ายังมีวัสดุที่มีข้อมูลใน view นั้น |
| ซ่อนช่อง | ค่าเดิมยังมีผล เช่น MRP ยังคำนวณจาก safety stock ที่ถูกซ่อน | ล้างค่าด้วย `MASS` ก่อนซ่อน |
| เปลี่ยน price control เริ่มต้น | ไม่เปลี่ยน มีผลเฉพาะวัสดุที่สร้างใหม่ | ถ้าต้องเปลี่ยนวัสดุเดิม ดูบทที่ 11 |
| ย้าย valuation class ไปอยู่กลุ่มอื่น | ค่าเดิมยังอยู่ใน MBEW แต่เมื่อแก้ Accounting view จะเจอ `M3 180` | แก้ valuation class ทีละตัว (บทที่ 11) |
| เปลี่ยน quantity/value updating | จำนวนกับมูลค่าจะไม่ตรงกัน ระบบเตือนด้วย `MM 091` | ห้ามทำถ้ามีสต็อก |
| แก้จำนวนทศนิยมของหน่วย | จำนวนในเอกสารเก่าถูกปัดเศษไปแล้ว | ห้ามทำถ้ามีเอกสารที่ใช้หน่วยนี้ |

::: case MRP เสนอเติมของเอง แต่บนจอไม่มีช่อง Safety Stock
**อาการ** FG-CABINET-001 ที่ plant 1100 ใช้ MRP Type `PD` เดือนนี้ไม่มีใบขายเข้ามา แต่เมื่อสต็อกต่ำกว่า 40 ใบ MRP เสนอเติมให้ทุกครั้ง ผู้วางแผนเปิด `MM02` แท็บ MRP 2 แล้วไม่เห็นช่อง Safety Stock

**ตรวจ** เปิด `SE16N` ตาราง `MARC` ช่อง `MARC-EISBE` ของ plant 1100 มีค่า 40 จึงเปิด `OMSR` หาเลขกลุ่มของช่องนี้ แล้วเปิดกลุ่มนั้นใน `OMS9` พบว่าบรรทัด DC01 ซึ่งเป็น field reference ของ plant 1100 ตั้งเป็น Hide ทีม config ซ่อนไว้ปีก่อนเพราะคลังนี้ไม่ใช้ safety stock

**สาเหตุ** ซ่อนช่องไปโดยไม่ได้ล้างค่าเดิมก่อน MRP จึงยังใช้ค่า 40 อยู่

**แก้** เปลี่ยนบรรทัด DC01 เป็น Opt. Entry ชั่วคราว ล้างค่าใน `MARC-EISBE` ด้วย `MASS` แล้วจึงตั้งเป็น Hide กลับ
:::
