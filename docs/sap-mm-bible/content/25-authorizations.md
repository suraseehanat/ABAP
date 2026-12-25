# สิทธิ์: ใครทำอะไรกับวัสดุได้

สิทธิ์ของ material master มีสามชั้นซ้อนกัน เปิด T-code ได้ไหม แตะวัสดุตัวนี้ได้ไหม และแตะ view ไหนของ plant ไหนได้ ผ่านสองชั้นแรกแต่ติดชั้นที่สามเป็นเรื่องที่ helpdesk เจอบ่อย เพราะระบบมักไม่ขึ้นข้อความ แค่ซ่อน view ไป

บทนี้ตอบสามคำถาม: ระบบตรวจอะไรบ้าง, ออกแบบ role อย่างไรให้แต่ละแผนกทำงานได้โดยไม่เปิดช่องให้โกง และผู้ใช้แจ้งว่าทำไม่ได้จะหาสาเหตุจากไหน ชื่อ role ที่ขึ้นต้น Z เป็นตัวอย่างของบริษัทสมมติ

## ศัพท์ที่ใช้คุยกับทีม Basis

| คำ | ความหมาย | T-code |
|---|---|---|
| Authorization field | ช่องเดียว เช่น ACTVT หรือ WERKS | `SU20` |
| Authorization object | กลุ่มของ field ที่ถูกตรวจพร้อมกัน ไม่เกิน 10 ช่อง เช่น M_MATE_STA | `SU21` |
| Authorization | ค่าที่ให้จริงใน object เช่น ACTVT 02 กับ STATM E | `PFCG` |
| Role และ profile | ชุดของ authorization ที่แจกให้คน role เป็นตัวที่คนดูแล profile ถูก generate จาก role | `PFCG` |
| User master | คนหนึ่งคนถือ role อะไรบ้าง | `SU01` |

นิยามเหล่านี้มาจากเอกสาร ABAP [@abap-authority_check_concept] กฎที่ต้องจำคือ ทุก field ใน object เดียวกันต้องผ่านจาก authorization **ก้อนเดียวกัน** [@abap-authority_check] ถ้า role A ให้แก้ view จัดซื้อ และ role B ให้ดู view บัญชี ผู้ใช้จะไม่ได้สิทธิ์แก้ view บัญชีจากการรวมกัน แต่ถ้าใส่ ACTVT 02, 03 กับ STATM E, B ไว้ในก้อนเดียว เขาแก้บัญชีได้ทันที เรื่องนี้เจอบ่อยเวลา audit

## Authorization object ของ material master

นอกจาก S_TCODE แล้วทุกตัวขึ้นต้นด้วย M_MATE รายชื่อหลักมาจากเอกสาร SAP [@help-b2ac308e]

| Object | ตรวจอะไร | Field | ไม่ผ่านแล้วเห็นอะไร |
|---|---|---|---|
| S_TCODE | เปิด T-code | TCD | S#077 เปิดจอไม่ได้ |
| M_MATE_STA | view ตาม maintenance status | ACTVT, STATM | view หายจากรายการ |
| M_MATE_MAR | Material Type | ACTVT, BEGRU | `M3 851` |
| M_MATE_WGR | Material Group | ACTVT, BEGRU | `M3 852` |
| M_MATE_MAT | วัสดุรายตัว | ACTVT, BEGRU | `M3 849` |
| M_MATE_MAN | ข้อมูลระดับ client | ACTVT | `MM 301` หรือ `MM 302` |
| M_MATE_NEU | สร้างเลขวัสดุใหม่ | DUMMY | `M3 828` |
| M_MATE_WRK | plant | ACTVT, WERKS | `M3 854` หรือ `M3 855` |
| M_MATE_VKO | sales org. และ distribution channel | ACTVT, VKORG, VTWEG | เปิด Sales view ของเขตนั้นไม่ได้ |
| M_MATE_LGN | warehouse number | ACTVT, LGNUM | `M3 860` หรือ `M3 861` |
| M_MATE_BUK | company code | ACTVT, BUKRS | `M3 862` หรือ `M3 863` |
| M_MATE_MTA | เปลี่ยน Material Type ด้วย `MMAM` | ดูใน `SU21` | เปลี่ยน type ไม่ได้ |
| M_MATE_MAF | ล็อกฟิลด์ของวัสดุ | ดูใน `SU21` | `MM 635` |
| M_MATE_PER | ปิดงวด ย้อนงวด | AKTPR, BUKRS | `M3 864`, `M3 866` |

ชื่อ object ทุกตัวในตารางมีในเอกสาร แต่ชื่อ field ไม่ได้ยืนยันได้เท่ากัน แบ่งไว้ให้แล้วว่าตัวไหนต้องเปิดดูเอง

| สถานะ | Object |
|---|---|
| field ตรงกับเอกสาร SAP | M_MATE_MAR, M_MATE_WGR, M_MATE_MAT, M_MATE_MAN, M_MATE_VKO [@help-f3fdeb67] |
| field ตรงกับนิยาม T-code ใน `SE93` | M_MATE_STA [@ds-tcode-mm06], M_MATE_PER [@ds-tcode-mmpv] |
| **ต้องยืนยันใน `SU21` ก่อนใส่ค่าใน role** | M_MATE_WRK, M_MATE_LGN, M_MATE_BUK, M_MATE_NEU, M_MATE_MTA, M_MATE_MAF |

M_MATE_MAF ใช้กับการล็อกฟิลด์ใน product master [@help-97e3b653] ถ้าบริษัทคุม batch ด้วย ยังมี M_MATE_CHG สำหรับสร้างแก้ batch, M_MATE_ZST สำหรับสถานะ และ M_MATE_BWT สำหรับ valuation type ของ batch [@help-4effb753] ส่วน classification เป็นของระบบ class คือ C_KLAH_BKL กับ C_TCLA_BKA ไม่ใช่ M_MATE

::: note ยืนยันกับระบบของคุณก่อนออกแบบ
เปิด `SU21` ค้นชื่อ object แล้วกดอ่าน documentation และเปิด `SU24` ใส่ MM02 จะเห็นว่า object ไหนถูกตั้งให้ตรวจ industry solution กับ release ต่างกันมี object เพิ่มได้ เช่น ข้อมูลใบอนุญาตส่งออกมีข้อความแยกคือ `M3 685` และข้อมูล customs preference คือ `MM 135`
:::

### ACTVT และ STATM

ACTVT คือกิจกรรม แต่ละ T-code ผูกกับ M_MATE_STA ด้วยค่าคนละตัว [@ds-tcode-mm06]

| ACTVT | ทำอะไร | T-code ที่ต้องใช้ |
|---|---|---|
| 01 | สร้าง และ extend | `MM01`, `MM11`, `MM50`, `MMSC` |
| 02 | แก้ | `MM02`, `MMAM`, `MM18` |
| 03 | ดู | `MM03`, `MM60` |
| 06 | ตั้ง deletion flag | `MM06`, `MM16` |
| 08 | ดูประวัติการแก้ | `MM04` |

STATM คือรหัส view หนึ่งตัวอักษร ชุดเดียวกับที่เก็บใน `MARA-PSTAT` และ `MARC-PSTAT` รายการอยู่ในตาราง T132

| STATM | view | เจ้าของในบริษัทส่วนใหญ่ |
|---|---|---|
| K | Basic Data | ทีม master data |
| C | Classification | ทีม master data หรือวิศวกรรม |
| E | Purchasing, Purchase order text | จัดซื้อ |
| D | MRP 1 ถึง 4 | วางแผน |
| P | Forecasting | วางแผน |
| A | Work Scheduling | ผลิต |
| F | Production Resources/Tools | ผลิต |
| L | General Plant Data / Storage | คลัง |
| S | Warehouse Management | คลัง |
| V | Sales, Sales text | ขาย |
| Q | Quality Management | QC |
| B | Accounting | บัญชี |
| G | Costing | บัญชีต้นทุน |

สามเรื่องที่คนออกแบบ role มักไม่รู้

- **แผนกเติม view ของตัวเองครั้งแรกต้องใช้ ACTVT 01 ไม่ใช่ 02** เพราะการ extend ทำผ่าน `MM01` (บทที่ 5) ให้ ACTVT 01 กับ STATM ของแผนก แต่ไม่ให้ M_MATE_NEU เขาจะเติม view ให้วัสดุเดิมได้ แต่สร้างเลขใหม่ไม่ได้
- **สิทธิ์ตาม view ไม่ใช่สิทธิ์ตามช่อง** Purchasing Group (`MARC-EKGRP`) อยู่ทั้งใน Purchasing และ MRP 1 คนที่ถือแค่ D จึงแก้ได้ ระบบดูว่าช่องนั้นเป็นของ view ไหนบ้างจาก `T130F-PSTAT` ถ้าต้องล็อกเป็นรายช่อง ใช้ field selection (`OMS9`) หรือ exit (บทที่ 24)
- **STATM B คือราคา** คนที่ดู Accounting 1 ได้จะเห็นต้นทุนของทุกวัสดุใน plant นั้น ถ้าบริษัทถือว่าต้นทุนเป็นความลับ อย่าใส่ STATM * ใน role ดูอย่างเดียว

## Authorization group: ล็อกวัสดุเป็นกลุ่ม

M_MATE_MAR, M_MATE_WGR และ M_MATE_MAT ไม่ได้ตรวจค่า ROH หรือ RM01 ตรง ๆ แต่ตรวจ **authorization group** ยาวไม่เกิน 4 ตัว ที่ติดไว้กับ Material Type, Material Group หรือวัสดุตัวนั้น

| ติดที่ | ฟิลด์ | ตั้งที่ | ตรวจด้วย |
|---|---|---|---|
| Material Type | `T134-BEGRU` | `OMS2` | M_MATE_MAR |
| Material Group | `T023-BEGRU` | `OMSF` | M_MATE_WGR |
| วัสดุรายตัว | `MARA-BEGRU` | Basic data 1 ช่อง Authorization Group | M_MATE_MAT |

รหัสกลุ่มที่ใช้ได้เก็บในตาราง TMBG แก้ผ่าน `SM30` view V_TMBG ใส่รหัสที่ไม่มีได้ `MM 255` "The material authorization group & does not exist"

**ช่องว่างแปลว่าไม่ตรวจ ไม่ใช่ห้าม** คำอธิบายฟิลด์ของ Material Type เขียนไว้ว่า ถ้าไม่ใส่กลุ่ม ระบบไม่ตรวจวัสดุของ type นั้น [@ds-begrm] กลุ่มสิทธิ์ของข้อมูล QM (`MARC-QMATA`) ก็เขียนแบบเดียวกัน [@help-00340476] ส่วน Material Group กับวัสดุรายตัวปกติใช้หลักเดียวกัน ให้ลองกับ user ทดสอบหนึ่งครั้งก่อนวางใจ ผลที่ตามมาคือ ให้สิทธิ์ M_MATE_MAR เฉพาะกลุ่ม FERT แล้วคิดว่าคนนี้แตะ ROH ไม่ได้ แต่ ROH ไม่ได้ติดกลุ่มไว้เลย เขาจึงแก้ ROH ได้ทุกตัว ถ้าจะใช้กลุ่ม ต้องติดให้ครบทุก type

**plant ไม่มี authorization group** M_MATE_WRK ตรวจรหัส plant ตรง ๆ ใส่ 1000 ก็ได้แค่ระยอง ไม่มีค่าว่างให้หลุด

ตัวอย่างของไทยแคบิเนต: สูตรเหล็กพิเศษสามตัวต้องเห็นเฉพาะทีมวิจัย สร้างกลุ่ม RND1 ใน V_TMBG ใส่ RND1 ที่ `MARA-BEGRU` ของสามตัวนั้น แล้วให้ M_MATE_MAT ค่า RND1 กับ role ทีมวิจัย คนอื่นเปิด `MM03` จะได้ `M3 849` "No authorization for material &" แต่ชื่อวัสดุยังโผล่ใน F4 และในรายงานบางตัว กลุ่มนี้ปิดตัว master ไม่ได้ปิดทุกที่ที่ชื่อวัสดุไปโผล่

::: warn ติดกลุ่มแล้วคนเดิมใช้ไม่ได้ทันที
ทันทีที่กลุ่มใน `OMS2` ขึ้นถึง production ทุกคนที่ไม่มีกลุ่มนั้นใน M_MATE_MAR จะแก้และเปิดดูวัสดุ type นั้นไม่ได้ เพิ่มค่าใน role ให้ครบและ generate ก่อน แล้วค่อยติดกลุ่ม รวม user ของ interface และ job ด้วย
:::

## ระบบตรวจตามลำดับไหน

```flow
caption: ลำดับการตรวจเมื่อเปิด MM02 พร้อมข้อความที่ได้เมื่อไม่ผ่าน
nodes:
  - {id: a, at: [0, 0], t: "พิมพ์ MM02", k: start}
  - {id: b, at: [1, 0], t: "S_TCODE", s: "TCD = MM02", k: dec}
  - {id: c, at: [2, 0], t: "M_MATE_STA", s: "ACTVT 02 มีบ้างไหม", k: dec}
  - {id: d, at: [3, 0], t: "Initial Screen", s: "ใส่ RM-STEEL-001", k: sap}
  - {id: e, at: [3, 1], t: "M_MATE_MAR", s: "กลุ่มของ ROH, M3 851", k: dec}
  - {id: f, at: [2, 1], t: "M_MATE_WGR", s: "กลุ่มของ RM01, M3 852", k: dec}
  - {id: g, at: [1, 1], t: "M_MATE_MAT", s: "กลุ่มของวัสดุ, M3 849", k: dec}
  - {id: h, at: [0, 1], t: "M_MATE_STA", s: "ตรวจซ้ำทีละ view", k: dec}
  - {id: i, at: [0, 2], t: "Select View(s)", s: "เหลือเฉพาะที่มีสิทธิ์", k: sap}
  - {id: j, at: [1, 2], t: "M_MATE_WRK", s: "plant 1000, M3 855", k: dec}
  - {id: l, at: [2, 2], t: "จอข้อมูล", s: "แก้แล้วกด Save", k: sap}
edges:
  - [a, b, ""]
  - [b, c, ผ่าน]
  - [c, d, ผ่าน]
  - [d, e, Enter]
  - [e, f, ผ่าน]
  - [f, g, ผ่าน]
  - [g, h, ผ่าน]
  - [h, i, ""]
  - [i, j, เลือก view]
  - [j, l, ผ่าน]
```

สองช่องแรกคือการตรวจตอนเปิด T-code ABAP ตรวจ S_TCODE และ object ที่ผูกไว้ใน `SE93` ช่องที่ไม่ได้ระบุค่าจะไม่ถูกตรวจ [@abap-call_transaction_authority] MM02 ผูกไว้กับ M_MATE_STA ค่า ACTVT 02 โดยไม่ระบุ STATM คนที่แก้ได้แค่ view เดียวจึงเปิด MM02 ได้ แล้วไปโดนกรองที่รายการ view อีกที

ลำดับช่วงกลางอาจสลับกันตาม release และ M_MATE_MAN กับ M_MATE_VKO แทรกเข้ามาเมื่อแตะข้อมูลระดับ client หรือ Sales ของจริงในระบบคุณดูได้จาก trace ในหัวข้อท้ายบท

## สิ่งที่ผู้ใช้เห็นเมื่อไม่มีสิทธิ์

สิทธิ์ view ไม่ครบแทบไม่มีข้อความ ผู้ใช้จัดซื้อเปิด MM02 แล้วเห็นแค่นี้

```sapgui
caption: รายการ view ใน MM02 ของคนที่แก้ได้เฉพาะ STATM E วัสดุมี view อื่นอีกหลายตัวแต่ไม่แสดง
dialog:
  title: Select View(s)
  body:
    - table:
        cols: [{h: View, w: 40}]
        rows:
          - {c: [{v: Purchasing, n: 1}], sel: true}
          - [{v: Purchase Order Text, n: 2}]
    - row: [{cb: false, l: View selection only on request, n: 3}]
  buttons: [{t: Continue, ok: true}, "Organizational levels", "Default setting", {t: Cancel, cancel: true}]
notes:
  - "มาจาก ACTVT 02 กับ STATM E"
  - "ใช้ STATM E เหมือนกัน ส่วน Basic Data, MRP และ Accounting ไม่ขึ้น แม้วัสดุมีข้อมูลครบ ถ้าแค่อยากดูให้เปิด `MM03`"
  - "ถ้าติ๊กไว้ คนที่ถูกตัด view จะยิ่งไม่รู้ตัว เพราะรายการไม่ขึ้นมาให้เห็น"
```

view หายมีสามสาเหตุที่หน้าตาเหมือนกัน แยกด้วยการให้คนที่สิทธิ์เต็มเปิดวัสดุตัวเดียวกัน

| คนสิทธิ์เต็มเห็น | สาเหตุ | แก้ที่ |
|---|---|---|
| เห็น view ใน MM02 | สิทธิ์ | role |
| ไม่เห็นใน MM02 แต่เห็นใน MM01 | ยังไม่มีข้อมูล view นั้น | extend ด้วย MM01 |
| ไม่เห็นทั้งสองที่ | Material Type ไม่เปิดแผนกนั้น | `OMS2` (บทที่ 3) |

SAP เขียนเงื่อนไขสองข้อนี้ไว้คู่กัน จอของแผนกเปิดได้เมื่อผู้ใช้มีสิทธิ์และ Material Type อนุญาต [@help-36528c53]

ส่วนกรณีที่มีข้อความ เทียบจากตารางนี้ [@ds-m3; @ds-mm]

| ข้อความ | ติดที่ | ถามผู้ใช้ |
|---|---|---|
| S#077 You are not authorized to use transaction & | S_TCODE หรือ object ที่ผูกกับ T-code | T-code ไหน |
| `M3 853` No authorization for this transaction | มักเป็น M_MATE_STA ที่ไม่มี ACTVT ของงานนี้เลยสัก view | เข้าจากเมนู หรือจากปุ่มในจออื่น |
| `M3 851` No authorization for material type & | M_MATE_MAR | ใครเพิ่งติดกลุ่มใน `OMS2` |
| `M3 852` No authorization for material group & | M_MATE_WGR | วัสดุเพิ่งย้ายกลุ่มหรือไม่ |
| `M3 849` No authorization for material & | M_MATE_MAT | ค่าใน `MARA-BEGRU` |
| `M3 854` No authorization to display data for plant & | M_MATE_WRK ค่า 03 | plant ไหน |
| `M3 855` No authorization to process data for plant & | M_MATE_WRK ค่า 01 หรือ 02 | plant ไหน |
| `M3 857` No authorization to process data for valuation area & | สิทธิ์ระดับ valuation area | บริษัทตีราคาระดับไหน |
| `M3 828` You do not have the authorization to create a material | M_MATE_NEU | ตั้งใจสร้างใหม่หรือ extend |
| `M3 617` You are not authorized to maintain the sales price | ราคาขายใน master | มักเจอในธุรกิจค้าปลีก |
| `MM 301` You are not authorized to maintain material master data at client level | M_MATE_MAN [@ds-mm-301] | แก้ช่องใน Basic Data หรือไม่ |
| `M3 781` List incomplete due to missing authorization | ผลของ `MM60` ถูกตัดตามสิทธิ์ | ถือ plant และ Material Type ครบไหม |

`M3 781` อันตรายกว่าที่เห็น เพราะรายงานยังออกมา ตัวเลขดูปกติ แต่ไม่ครบ ใครปิดงบจากรายงานที่มีข้อความนี้ต้องหยุดก่อน

## ออกแบบ role ตามแผนก

เริ่มจากตารางนี้แล้วปรับ ช่องที่เขียน "แก้" หมายถึง ACTVT 01, 02 และ 03 ช่อง "ดู" คือ 03 อย่างเดียว

| Role | K C | E | D P A F | L S | V | Q | B G | M_MATE_NEU |
|---|---|---|---|---|---|---|---|---|
| Z_MM_MD_STEWARD ทีม master data | แก้ | ดู | ดู | ดู | ดู | ดู | ไม่ให้ | มี |
| Z_MM_MD_PURCH จัดซื้อ | ดู | แก้ | ดู | ดู | ดู | ดู | ไม่ให้ | ไม่ |
| Z_PP_MD_PLAN วางแผนและผลิต | ดู | ดู | แก้ | ดู | ดู | ดู | ไม่ให้ | ไม่ |
| Z_WM_MD_STORE คลัง | ดู | ดู | ดู | แก้ | ดู | ดู | ไม่ให้ | ไม่ |
| Z_SD_MD_SALES ขาย | ดู | ดู | ดู | ดู | แก้ | ดู | ไม่ให้ | ไม่ |
| Z_QM_MD_QUAL QC | ดู | ดู | ดู | ดู | ดู | แก้ | ไม่ให้ | ไม่ |
| Z_CO_MD_COST บัญชีต้นทุน | ดู | ดู | ดู | ดู | ดู | ดู | แก้ | ไม่ |
| Z_MM_MD_DISP คนทั่วไป | ดู | ดู | ดู | ดู | ดู | ดู | ไม่ให้ | ไม่ |

หลักที่ใช้คิดตารางนี้

- เลขวัสดุใหม่ออกจากทีมเดียว แผนกอื่นขอแล้วเติม view ของตัวเอง ลดรหัสซ้ำได้มากกว่ากฎตั้งชื่อใด ๆ (บทที่ 27)
- แผนกแก้ view ของตัวเองได้เลย ไม่ต้องรอทีมกลาง ไม่อย่างนั้นทีมกลางจะกลายเป็นคอขวด แล้วคนจะขอสิทธิ์เต็ม
- ทำ role แม่หนึ่งตัวต่อหน้าที่ แล้ว derive ออกตาม plant role ลูกเปลี่ยนได้แค่ค่าระดับองค์กร เมื่อแก้ role แม่แล้ว adjust ระบบไม่ทับค่าองค์กรที่ตั้งไว้ในลูก [@help-1cc38028]

ถ้าอยากให้สร้างได้เฉพาะบาง Material Type มีสองทาง ติด authorization group ที่ type หรือให้ T-code เฉพาะ type แทน `MM01` เช่น `MMR1` สำหรับ raw material ซึ่ง SAP ระบุว่าคุมด้วย S_TCODE ได้ [@help-c014c453] ทางที่สองทำเร็วกว่า แต่ใช้ได้เฉพาะตอนสร้าง คนที่มี `MM02` ยังแก้ได้ทุก type

### หน้าตาใน PFCG

ใส่ T-code ในแท็บ Menu ก่อน ระบบจะเสนอ object ให้เองในแท็บ Authorizations จากนั้นกรอกค่าที่ขาด ไฟแดงแปลว่ายังไม่ได้ใส่ระดับองค์กร ให้กดปุ่ม Org. levels กรอกครั้งเดียว ค่าจะไหลไปทุก object ไฟเหลืองคือ field อื่นที่ยังว่าง แล้วปิดท้ายด้วย Generate [@help-526714b6; @help-52671571]

```sapgui
caption: role จัดซื้อของ plant 1000 ใช้สองก้อนใน M_MATE_STA แยกแก้กับดู
tcode: PFCG
title: "Change Role: Authorizations"
menu: [Authorizations, Edit, Goto, Utilities, System, Help]
apptb: [{t: Manually, n: 6}, Open, Changed, Maintained, {t: "Organizational levels...", n: 5}, Generate]
body:
  - rows:
      - [{l: Role, v: Z_MM_MD_PURCH_1000, w: 24, ro: true}, {v: Purchasing master data plant 1000, w: 38, ro: true}]
  - tree:
      - "Z_MM_MD_PURCH_1000 | Purchasing master data plant 1000"
      - {t: "AAAB | Cross-application Authorization Objects", i: 1}
      - {t: "S_TCODE | Transaction Code Check at Transaction Start", i: 2}
      - {t: "TCD | Transaction Code = MM01, MM02, MM03, MM04", i: 3, leaf: true, n: 1}
      - {t: "MM_G | Materials Management: Master Data", i: 1}
      - {t: "M_MATE_STA | Material Master: Maintenance Statuses", i: 2}
      - {t: "ACTVT | Activity = 01, 02, 03, 08", i: 3, leaf: true, n: 2}
      - {t: "STATM | Maintenance status = E", i: 3, leaf: true}
      - {t: "M_MATE_STA | Material Master: Maintenance Statuses", i: 2}
      - {t: "ACTVT | Activity = 03", i: 3, leaf: true, n: 3}
      - {t: "STATM | Maintenance status = A, C, D, F, K, L, P, Q, S, V", i: 3, leaf: true}
      - {t: "M_MATE_WRK | Material Master: Plants", i: 2}
      - {t: "ACTVT | Activity = 01, 02, 03", i: 3, leaf: true}
      - {t: "WERKS | Plant = 1000", i: 3, leaf: true}
      - {t: "M_MATE_MAR | Material Master: Material Types", i: 2}
      - {t: "ACTVT | Activity = 01, 02, 03", i: 3, leaf: true}
      - {t: "BEGRU | Authorization group = *", i: 3, leaf: true, n: 4}
status: {k: S, t: ""}
notes:
  - "ไม่มี MM17, MM06 และ MMAM ให้ทีม master data เท่านั้น"
  - "ก้อนแรก แก้ได้เฉพาะ E ค่า 08 ให้ดูประวัติของ view ตัวเอง"
  - "ก้อนที่สองดูอย่างเดียว ไม่มี B กับ G จึงไม่เห็นราคา ถ้ารวมสองก้อนเป็นก้อนเดียว จัดซื้อจะแก้ได้ทุก view"
  - "ใส่ * หรือใส่รายชื่อกลุ่ม ถ้าเว้นว่างจะใช้กับ type ที่ติดกลุ่มไว้ไม่ได้"
  - "กรอก plant ที่นี่ ถ้าพิมพ์ในต้นไม้ตรง ๆ plant ที่ตั้งไว้ใน role ลูกอาจถูกทับตอน adjust"
  - "เพิ่ม object เองเมื่อระบบไม่ได้เสนอ ไม่มี M_MATE_NEU ในต้นไม้นี้โดยตั้งใจ"
```

ภาพตัดมาเฉพาะก้อนหลัก role จริงต้องมี M_MATE_MAN ค่า 02 ด้วย เพราะ view จัดซื้อมีช่องระดับ client ปนอยู่ เช่น Order Unit (`MARA-BSTME`) และถ้าบริษัทติดกลุ่มที่ Material Group หรือวัสดุรายตัว ต้องเพิ่ม M_MATE_WGR กับ M_MATE_MAT

ถ้าต้องเพิ่ม object เองซ้ำทุก role แปลว่าค่าเสนอใน `SU24` ของ T-code นั้นไม่ครบ แก้ที่ `SU24` ครั้งเดียวดีกว่า ระวังอีกอย่าง ถ้าใครตั้ง check indicator ใน SU24 เป็น no check ระบบจะไม่ตรวจและถือว่าผ่าน [@abap-authority_check]

## แบ่งแยกหน้าที่

สิทธิ์แต่ละข้อดูไม่อันตราย แต่บางคู่รวมกันแล้วคนเดียวทำรายการปลอมจบได้

| คู่ที่ไม่ควรอยู่คนเดียวกัน | ทำอะไรได้ | ถ้าแยกไม่ได้ |
|---|---|---|
| สร้างวัสดุ (M_MATE_NEU) กับแก้ราคา (STATM B หรือ `MR21`) | สร้างของที่ไม่มีจริง ตั้งราคาสูง ขยับกำไร | รายงานเปลี่ยนราคารายวันส่งหัวหน้าบัญชี |
| แก้ราคากับรับจ่ายของ (`MIGO`) | ลดราคาก่อนเบิกออก แล้วปรับคืน ของหายโดยมูลค่าไม่สะดุด | ตรวจลำดับเอกสารราคากับ movement ในวันเดียวกัน |
| สร้างวัสดุกับสร้างผู้ขายและ `ME21N` | ซื้อของปลอมจากผู้ขายปลอม | release strategy ของ PO โดยคนนอกแผนก |
| ปิดงวด (`MMPV`, `MMRV`) กับลงรายการสต็อก | เปิดงวดย้อน ลงรายการ แล้วปิดกลับ | ให้บัญชีถือ `MMRV` คนเดียว |
| ตั้ง deletion flag กับนับสต็อก | ลบร่องรอยวัสดุที่ของหาย | ทบทวน `MM04` ของวัสดุที่ถูก flag |
| แก้ role กับใช้งานจริง | ให้สิทธิ์ตัวเองชั่วคราว | log การเปลี่ยน role ใน `SUIM` |

บริษัทเล็กแยกครบไม่ได้ ให้เลือกสองคู่แรกก่อน เพราะเกี่ยวกับเงินโดยตรง แล้วใช้การตรวจย้อนหลังกับคู่ที่เหลือ ข้อสำคัญคือมีคนอ่านรายงานจริงและเซ็นชื่อ

### ประตูหลังที่ข้าม MM02

ออกแบบ M_MATE ดีแค่ไหนก็ไม่มีผล ถ้าคนเดียวกันมีทางเหล่านี้

| ทาง | เสี่ยงอย่างไร | คุมด้วย |
|---|---|---|
| `MM17`, `MASS` | แก้พันตัวในครั้งเดียว | B_MASSMAIN ค่า BUS1001 และให้เฉพาะทีมกลาง |
| `SE16N` | เห็นราคาใน `MBEW` ทั้งตาราง | S_TABU_DIS หรือ S_TABU_NAM |
| `SE37` ใน production | เรียก BAPI ตรง | อย่าให้สิทธิ์ทดสอบ function กับผู้ใช้ |
| `LSMW`, `SM35` | รันไฟล์แทนคน | ให้เป็นช่วงเวลา แล้วถอน |
| user ของ interface | มักได้ SAP_ALL ติดมาจากวันขึ้นระบบ | ให้เฉพาะ STATM และ plant ที่ interface เขียน |

ระบบตรวจ S_TABU_DIS ตามกลุ่มของตารางก่อน แล้วจึงดู S_TABU_NAM ตามชื่อตารางเมื่อข้อแรกไม่ผ่าน [@help-6970fb31] ให้สิทธิ์ทั้งกลุ่มไปแล้ว การจำกัดชื่อตารางจึงไม่ช่วย กลุ่มของตารางดูที่ `TDDAT-CCLASS`

::: s4 แอป Fiori และ CDS view
แอปอ่านข้อมูลผ่าน CDS view ที่มี access control ของตัวเอง I_Product ตรวจ M_MATE_MAN, M_MATE_MAT, M_MATE_MAR และ M_MATE_WGR ส่วน I_ProductSalesDelivery เพิ่ม M_MATE_STA กับ M_MATE_VKO [@help-55511b38] ขาดตัวใดตัวหนึ่ง แอปจะแสดงรายการว่างหรือไม่ครบ ไม่ขึ้นข้อความ role ที่เคยใช้กับ SAP GUI ได้จึงอาจใช้กับแอปแล้วไม่เห็นข้อมูล

แอป mass maintenance ตรวจ MDC_MASSBS เพิ่มจาก M_MATE_MAR, M_MATE_MAT และ M_MATE_WGR [@help-7cb288a7]

ใน S/4HANA Cloud Public Edition ไม่ได้แก้ object เอง ใช้ business catalog กับ restriction type แทน หลักคิดเหมือนเดิม: STATM คุม view, WERKS คุม plant, BEGRU_MTART, BEGRU_MATKL และ BEGRU_MAT คุมกลุ่มสามชนิด, SALESAREA_MD คุมเขตขาย งานบริหารอย่าง MMPV, MMRV และ BD10 อยู่ใน catalog แยกจากงานแก้วัสดุ [@help-44084e45]
:::

## สิทธิ์ปิดงวดและย้อนงวด

`MMPV`, `MMRV` และ `MMPI` ไม่ได้ตรวจด้วย ACTVT แต่ใช้ field AKTPR ของ M_MATE_PER คู่กับ BUKRS [@ds-tcode-mmpv; @ds-aktpr]

| AKTPR | ให้ทำอะไร | ควรอยู่กับใคร | ไม่ผ่านแล้วเห็น |
|---|---|---|---|
| 50 | ปิดงวดด้วย `MMPV` | user ของ job และผู้ดูแล MM หนึ่งคน | `M3 864` |
| 01 | เปิดหรือปิดการย้อนงวดด้วย `MMRV` | บัญชี | `M3 866` |
| 51 | initialize ด้วย `MMPI` | ไม่มีใครใน production | `M3 865` |

ค่า 02 กับ 03 ในรายการเป็นรหัสเก่าที่ SAP ติดป้าย obsolete [@ds-aktpr] เวลาใส่ `MMPV` ใน role ให้ดูค่าที่ PFCG เสนอมาด้วย ค่าตั้งต้นของ SAP แนบ 51 มา ถ้าไม่ต้องการให้ลบออก หรือแก้ค่าเสนอใน `SU24` [@help-52671571] อย่าใส่ AKTPR เป็น * ด้วยเหตุเดียวกัน เพราะจะแถม 51 ไปด้วย ซึ่งทำให้ประวัติสต็อกเสียได้ (บทที่ 15) ใส่ BUKRS ให้ตรงบริษัทที่รับผิดชอบเสมอ ในกลุ่มที่มีหลายบริษัท การปิดงวดให้บริษัทอื่นโดยไม่ตั้งใจเกิดจากช่องนี้

## ผู้ใช้แจ้งว่าทำไม่ได้ หาสาเหตุอย่างไร

### ขั้นแรก SU53

ให้ผู้ใช้ทำขั้นตอนที่ติดซ้ำ แล้วพิมพ์ `/nSU53` ทันที จอนี้แสดงการตรวจที่ไม่ผ่านครั้งล่าสุด เปิดจาก session ไหนก็ได้ [@help-526716b3] ให้เขาส่งภาพจอมา หรือดูแทนผ่านปุ่ม Other User ซึ่งใช้ได้เมื่อผู้ใช้คนนั้นเปิด SU53 เองแล้วเท่านั้น [@help-4c9312fd]

```sapgui
caption: SU53 ของคนจัดซื้อที่พยายามเข้า Accounting 1 ด้วย MM02
tcode: SU53
title: "Display Authorization Data for User MMUSER01"
menu: [Authorization Values, Edit, Goto, System, Help]
apptb: [{t: Other User, n: 5}, Refresh, Print]
body:
  - rows:
      - [{l: User, v: MMUSER01, w: 14, ro: true}, {l: Transaction, v: MM02, w: 10, ro: true, n: 1}]
      - [{l: Date, v: "08.12.2026", w: 14, ro: true}, {l: Time, v: "10:42:17", w: 10, ro: true}]
  - group: Authorization check failed
    body:
      - tree:
          - "MM_G | Materials Management: Master Data"
          - {t: "M_MATE_STA | Material Master: Maintenance Statuses", i: 1, n: 2}
          - {t: "ACTVT | Activity = 02", i: 2, leaf: true}
          - {t: "STATM | Maintenance status = B", i: 2, leaf: true, n: 3}
  - group: "User's authorization data MMUSER01"
    body:
      - tree:
          - "M_MATE_STA | Material Master: Maintenance Statuses"
          - {t: "T-S4D1000PU | Role Z_MM_MD_PURCH_1000", i: 1}
          - {t: "ACTVT | Activity = 01, 02, 03, 08", i: 2, leaf: true, n: 4}
          - {t: "STATM | Maintenance status = E", i: 2, leaf: true}
          - {t: "ACTVT | Activity = 03", i: 2, leaf: true}
          - {t: "STATM | Maintenance status = A, C, D, F, K, L, P, Q, S, V", i: 2, leaf: true}
status: {k: S, t: ""}
notes:
  - "ถ้า T-code หรือเวลาไม่ตรงกับที่ผู้ใช้เล่า แปลว่าเป็นของครั้งอื่น ให้ทำซ้ำใหม่"
  - "object ที่ไม่ผ่าน"
  - "ค่าที่ระบบถาม คือแก้ view บัญชี"
  - "ค่าที่ผู้ใช้มีจาก role สองก้อน แก้ได้แค่ E ที่เหลือดูได้ และไม่มี B เลย คำตอบที่ถูกคือไม่ให้ เพราะราคาเป็นของบัญชี"
  - "ดูของคนอื่น ใช้ได้หลังเจ้าตัวเปิด SU53 แล้ว"
```

SU53 หลอกได้สองแบบ แบบแรก โปรแกรมลองตรวจหลายค่าเพื่อซ่อนปุ่มหรือ view แล้วทำงานต่อ ค่าที่เห็นจึงอาจไม่ใช่ตัวที่ทำให้ติดจริง แบบที่สอง ผู้ใช้ติดที่ customizing ไม่ใช่สิทธิ์ แต่ SU53 ยังโชว์ของเก่าค้างอยู่ เทียบ T-code กับเวลาก่อนเชื่อเสมอ

ถ้าเพิ่ง generate role แล้วยังไม่ได้ผล ให้ผู้ใช้ออกจากระบบแล้วเข้าใหม่ และเปิด `SU56` ดูว่าค่าใหม่อยู่ใน buffer แล้วหรือยัง ถ้ายังไม่มี ให้ดูใน PFCG แท็บ User ว่ากด User comparison แล้ว เพราะ profile ยังไม่เข้า user master จนกว่าจะ compare [@help-52671571]

### ขั้นที่สอง trace

เมื่อ SU53 ไม่พอ หรือเป็น job กับ interface ที่ไม่มีคนกดจอ ใช้ `STAUTHTRACE` ซึ่งเป็น system trace แบบเดียวกับ `ST01` แต่ดูเฉพาะการตรวจสิทธิ์ ใส่ชื่อผู้ใช้ใน Trace Only for User กด Activate Trace ให้ผู้ใช้ทำงานบน application server เดียวกัน กด Deactivate Trace แล้วกด Evaluate ติ๊ก Filter Duplicate Entries ให้รายการสั้นลง [@help-927ac87d] ความหมายของ 0, 4 และ 12 มาจากคำสั่ง AUTHORITY-CHECK [@abap-authority_check]

```sapgui
caption: ผล trace ของคนจัดซื้อที่เปิด MM02 แล้วลองสร้างเลขใหม่ด้วย MM01 บรรทัดที่ RC ไม่เป็น 0 คือไม่ผ่าน
tcode: STAUTHTRACE
title: "System Trace for Authorization Checks"
menu: [Trace, Edit, Goto, System, Help]
apptb: [Activate Trace, Deactivate Trace, Evaluate, {t: Callpoints, n: 3}]
body:
  - rows:
      - [{l: Trace Only for User, v: MMUSER01, w: 14, f4: true}, {cb: true, l: Filter Duplicate Entries}]
  - table:
      cols: [{h: RC, w: 4, r: true}, {h: Object, w: 12}, {h: Field values, w: 40}, {h: Transaction, w: 11}]
      rows:
        - ["0", S_TCODE, TCD=MM02, MM02]
        - ["0", M_MATE_STA, ACTVT=02, MM02]
        - ["0", M_MATE_STA, "ACTVT=02;STATM=E", MM02]
        - {c: [{v: "4", n: 1}, M_MATE_STA, "ACTVT=02;STATM=K", MM02], sel: true}
        - {c: ["4", M_MATE_STA, "ACTVT=02;STATM=D", MM02], sel: true}
        - {c: ["4", M_MATE_STA, "ACTVT=02;STATM=B", MM02], sel: true}
        - ["0", M_MATE_WRK, "ACTVT=02;WERKS=1000", MM02]
        - {c: [{v: "12", n: 2}, M_MATE_NEU, DUMMY, MM01], sel: true}
status: {k: S, t: ""}
notes:
  - "4 คือมี object แต่ค่าไม่ครอบ view K, D และ B ถูกถามแล้วไม่ผ่าน จึงหายจากรายการ ไม่ใช่ความผิดปกติ"
  - "12 คือไม่มี object นี้ใน user เลย กรณีนี้ตั้งใจไม่ให้"
  - "กดแล้วเห็นบรรทัดในโปรแกรมที่ตรวจ ใช้กับโปรแกรม Z ที่ไม่มีเอกสาร"
```

ข้อจำกัดที่ทำให้คนได้ trace เปล่า: system trace เก็บเฉพาะ client และ application server ที่กำลังอยู่ [@help-cac80adc] ถ้าผู้ใช้ login อยู่คนละเครื่อง จะไม่มีอะไรถูกบันทึก ดูชื่อเครื่องได้จาก `SM51` หรือเมนู System > Status และปิด trace ทุกครั้งเมื่อเสร็จ

### หาว่าใครมีสิทธิ์อะไร: SUIM

คำถามของผู้ตรวจสอบคือกลับด้าน ใครบ้างที่แก้ราคาได้ เปิด `SUIM` เลือก Roles > Roles by complex selection criteria ใส่ M_MATE_STA ในช่อง Object 1 กด Input Values แล้วใส่ ACTVT 02 กับ STATM B [@help-718fba30] ถ้าต้องการรายชื่อคนแทน role ใช้ `S_BCE_68001399`

ทำทุกไตรมาสอย่างน้อยสามคำถาม

1. ใครมี ACTVT 01 หรือ 02 กับ STATM B และในรายชื่อนั้นใครมี `MIGO` ด้วย
2. ใครมี M_MATE_NEU
3. ใครมี M_MATE_PER ที่ AKTPR เป็น * หรือ 51

::: case สิทธิ์ครบทุก role แต่รวมแล้วเกิน
พนักงานจัดซื้อย้ายไปช่วยบัญชีต้นทุนสามเดือน ได้ role Z_CO_MD_COST เพิ่ม แล้วย้ายกลับโดยไม่มีใครถอน ต่อมาเขาได้ role รับของแทนคนลา ทุก role ผ่านการอนุมัติครบ แต่เดือนนั้นคนเดียวมีทั้งแก้ราคาและ `MIGO`

สองอย่างที่ช่วยได้คือใส่วันหมดอายุให้ role ชั่วคราวตั้งแต่วันที่ให้ ใน `SU01` ช่อง Valid To และรันสามคำถามข้างบนตามรอบ ระบบไม่เตือนเรื่องนี้ให้เอง
:::

::: check ก่อนส่งมอบ role ใหม่
- ทดสอบด้วย user ที่มี role นี้ตัวเดียว ไม่ใช่ user ของตัวเอง
- เปิด MM02 แล้วเห็นเฉพาะ view ที่ตั้งใจ และ MM01 สร้างเลขใหม่ไม่ได้ถ้าไม่มี M_MATE_NEU
- ลอง plant 1100 แล้วต้องได้ `M3 855`
- ลองทาง `SE16N`, `MM17` และ `MM60` ว่าเห็นหรือแก้ราคาได้หรือไม่
- ไม่มี * ใน STATM, WERKS และ AKTPR ยกเว้นที่จดเหตุผลไว้
:::
