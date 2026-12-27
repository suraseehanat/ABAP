# สิทธิ์: ใครทำอะไรกับวัสดุได้

เวลาเปิดวัสดุใน MM02 ระบบตรวจสิทธิ์สามเรื่อง คือคุณเปิด T-code นี้ได้ไหม เปิดวัสดุตัวนี้ได้ไหม และแก้ view ไหนของ plant ไหนได้ helpdesk เจอคนที่ติดเรื่องที่สามบ่อยที่สุด เพราะระบบมักไม่ขึ้นข้อความ แค่ไม่แสดง view นั้นในรายการ

บทนี้ตอบสามคำถาม คือระบบตรวจอะไรบ้าง ออกแบบ role อย่างไรให้แต่ละแผนกทำงานได้โดยไม่เปิดช่องให้ทุจริต และเมื่อผู้ใช้แจ้งว่าทำไม่ได้จะหาสาเหตุจากไหน ถ้าคุณกำลังติดสิทธิ์อยู่ตอนนี้ ให้ไปที่หัวข้อ "ผู้ใช้แจ้งว่าทำไม่ได้ หาสาเหตุอย่างไร" ก่อน ชื่อ role ที่ขึ้นต้น Z เป็นตัวอย่างของบริษัทสมมติ

## ศัพท์ที่ใช้คุยกับทีม Basis

ทีม Basis คือทีมที่ดูแลระบบ SAP และมักเป็นคนสร้าง role ให้ คำในตารางนี้จะเจอทั้งบท

| คำ | ความหมาย | T-code |
|---|---|---|
| Authorization field | ช่องหนึ่งช่องที่ระบบเอาไปตรวจ เช่น ACTVT (กิจกรรม) หรือ WERKS (plant) | `SU20` |
| Authorization object | กลุ่มของ field ที่ถูกตรวจพร้อมกัน ไม่เกิน 10 ช่อง เช่น M_MATE_STA | `SU21` |
| Authorization | ค่าที่ให้จริงใน object เช่น ACTVT 02 กับ STATM E | `PFCG` |
| Role และ profile | role คือชุดของ authorization ที่แจกให้ผู้ใช้ ส่วน profile คือไฟล์สิทธิ์ที่ระบบสร้างจาก role เมื่อกด Generate | `PFCG` |
| User master | ข้อมูลผู้ใช้หนึ่งคน รวมถึง role ที่ได้รับ | `SU01` |

นิยามเหล่านี้มาจากเอกสาร ABAP [@abap-authority_check_concept] กฎที่ต้องจำคือ ทุก field ใน object เดียวกันต้องผ่านจาก authorization **ชุดเดียวกัน** [@abap-authority_check] ระบบไม่เอาค่าจากสองชุดมาผสมกัน ถ้า role A ให้แก้ view จัดซื้อ และ role B ให้ดู view บัญชี ผู้ใช้ที่มีทั้งสอง role ก็ยังแก้ view บัญชีไม่ได้ แต่ถ้าใส่ ACTVT 02, 03 กับ STATM E, B ไว้ในชุดเดียว เขาแก้บัญชีได้ทันที ผู้ตรวจสอบเจอข้อผิดพลาดนี้บ่อย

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

ชื่อ object ทุกตัวในตารางมีในเอกสาร SAP แต่ชื่อ field ของบาง object ยังไม่มีเอกสารยืนยัน ตารางนี้บอกว่าตัวไหนต้องเปิดดูเอง

| ชื่อ field ยืนยันจากไหน | Object |
|---|---|
| เอกสาร SAP | M_MATE_MAR, M_MATE_WGR, M_MATE_MAT, M_MATE_MAN, M_MATE_VKO [@help-f3fdeb67] |
| นิยาม T-code ใน `SE93` | M_MATE_STA [@ds-tcode-mm06], M_MATE_PER [@ds-tcode-mmpv] |
| **ยังไม่ยืนยัน ให้เปิดดูใน `SU21` ก่อนใส่ค่าใน role** | M_MATE_WRK, M_MATE_LGN, M_MATE_BUK, M_MATE_NEU, M_MATE_MTA, M_MATE_MAF |

M_MATE_MAF ใช้กับการล็อกฟิลด์ใน product master [@help-97e3b653] ถ้าบริษัทคุม batch ด้วย ยังมี M_MATE_CHG สำหรับสร้างและแก้ batch, M_MATE_ZST สำหรับสถานะ และ M_MATE_BWT สำหรับ valuation type ของ batch [@help-4effb753] ส่วน classification เป็นของระบบ class คือ C_KLAH_BKL กับ C_TCLA_BKA ไม่ใช่ M_MATE

::: note ยืนยันกับระบบของคุณก่อนออกแบบ
เปิด `SU21` ค้นชื่อ object แล้วกดอ่าน documentation และเปิด `SU24` ใส่ MM02 จะเห็นว่า object ไหนถูกตั้งให้ตรวจ ระบบที่ใช้ industry solution หรือต่าง release กันอาจมี object เพิ่มจากนี้ เช่น ถ้าไม่มีสิทธิ์ข้อมูลใบอนุญาตส่งออกจะขึ้น `M3 685` และข้อมูล customs preference จะขึ้น `MM 135`
:::

### สิทธิ์รับจ่ายของอยู่คนละกลุ่ม

ตารางข้างบนคุมเฉพาะการเปิดและแก้ material master ส่วนการลงรายการใน `MIGO` ใช้ object ที่ขึ้นต้นด้วย M_MSEG [@help-1a2bbf53] ชื่อ field ในตารางนี้มาจากประสบการณ์ ให้เทียบกับ `SU21` ก่อนใช้

| งาน | คุม movement type ด้วย | คุม plant ด้วย |
|---|---|---|
| รับจ่ายทั่วไป เช่น 201, 311, 501 | M_MSEG_BWA (ACTVT, BWART) | M_MSEG_WWA (ACTVT, WERKS) |
| รับของตาม PO | M_MSEG_BWE (ACTVT, BWART) | M_MSEG_WWE (ACTVT, WERKS) |
| รับของจาก production order | M_MSEG_BWF (ACTVT, BWART) | M_MSEG_WWF (ACTVT, WERKS) |

ถ้าไม่ให้คลังรับของโดยไม่มี PO ให้ใส่เฉพาะ movement type ที่ใช้งานจริงใน BWART ของ M_MSEG_BWA โดยไม่มี 501 คนที่ลอง 501 จะเจอ `M7 121` ส่วนคนที่ไม่มีสิทธิ์ใน plant นั้นจะเจอ `M7 120` (บทที่ 26) ถ้าต้องคุมถึง storage location ยังมี M_MSEG_LGO ซึ่งทำงานเฉพาะคลังที่เปิดการตรวจไว้ใน `T001L-XBLGO` [@ds-t001l]

### ACTVT และ STATM

ACTVT คือกิจกรรมที่ทำได้ เช่น สร้าง แก้ ดู แต่ละ T-code ต้องใช้ค่า ACTVT ใน M_MATE_STA ตามตารางนี้ [@ds-tcode-mm06]

| ACTVT | ทำอะไร | T-code ที่ต้องใช้ |
|---|---|---|
| 01 | สร้าง และ extend | `MM01`, `MM11`, `MM50`, `MMSC` |
| 02 | แก้ | `MM02`, `MM12`, `MMAM`, `MM18` |
| 03 | ดู | `MM03`, `MM60` |
| 06 | ตั้ง deletion flag | `MM06`, `MM16` |
| 08 | ดูประวัติการแก้ | `MM04` |

`MM13` ใช้สั่งให้การแก้ที่ตั้งล่วงหน้ามีผล (บทที่ 13) แต่ไม่อยู่ในตาราง เพราะเป็นการเรียกรายงาน MMCHACTV ซึ่งนิยามใน `SE93` ไม่ได้ผูกกับ M_MATE_STA [@ds-tcode-mm13] ส่วน `MM18` ในแถว 02 ชื่อ Activate Planned Changes เหมือนกัน แต่เป็นอีกโปรแกรมหนึ่ง [@ds-tcode-mm18] เล่มนี้ใช้ MM13 ทุกที่

ควรให้ MM13 เฉพาะคนที่มี ACTVT 02 อยู่แล้ว เพราะรันแล้วค่าในวัสดุเปลี่ยนจริง ก่อนใส่ใน role ให้เปิด `STAUTHTRACE` แล้วรัน MM13 หนึ่งครั้ง จะเห็นว่ารายงานตรวจ object อะไรบ้างใน release ของคุณ (วิธีใช้อยู่ท้ายบท)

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

- **แผนกที่เติม view ของตัวเองครั้งแรกต้องมี ACTVT 01** เพราะการ extend ทำผ่าน `MM01` (บทที่ 5) ACTVT 02 อย่างเดียวจึงไม่พอ ให้ใส่ ACTVT 01 กับ STATM ของแผนก แต่ไม่ให้ M_MATE_NEU แผนกนั้นจะเติม view ให้วัสดุเดิมได้ แต่สร้างเลขใหม่ไม่ได้
- **สิทธิ์คุมได้แค่ระดับ view คุมรายช่องไม่ได้** Purchasing Group (`MARC-EKGRP`) อยู่ทั้งใน Purchasing และ MRP 1 คนที่มีแค่ STATM D จึงแก้ช่องนี้ได้ ระบบดูว่าช่องไหนเป็นของ view ไหนบ้างจาก `T130F-PSTAT` ถ้าต้องล็อกเป็นรายช่อง ให้ใช้ field selection (`OMS9`) หรือ exit (บทที่ 24)
- **คนที่มี STATM B เห็นราคา** ใครเปิดดู Accounting 1 ได้จะเห็นต้นทุนของทุกวัสดุใน plant นั้น ถ้าบริษัทถือว่าต้นทุนเป็นความลับ อย่าใส่ STATM * แม้ใน role ดูอย่างเดียว

## Authorization group: ล็อกวัสดุเป็นกลุ่ม

M_MATE_MAR, M_MATE_WGR และ M_MATE_MAT ไม่ได้ตรวจค่า ROH หรือ RM01 โดยตรง ระบบตรวจรหัสกลุ่มที่เรียกว่า **authorization group** ยาวไม่เกิน 4 ตัว ซึ่งติดไว้กับ Material Type, Material Group หรือวัสดุตัวนั้น

| ติดที่ | ฟิลด์ | ตั้งที่ | ตรวจด้วย |
|---|---|---|---|
| Material Type | `T134-BEGRU` | `OMS2` | M_MATE_MAR |
| Material Group | `T023-BEGRU` | `OMSF` | M_MATE_WGR |
| วัสดุรายตัว | `MARA-BEGRU` | Basic data 1 ช่อง Authorization Group | M_MATE_MAT |

รหัสกลุ่มที่ใช้ได้เก็บในตาราง TMBG เพิ่มได้ที่ `SM30` view V_TMBG ถ้าใส่รหัสที่ไม่มีในตารางนี้จะขึ้น `MM 255` "The material authorization group & does not exist"

**ถ้าเว้นช่องกลุ่มว่างไว้ ระบบจะไม่ตรวจ** คำอธิบายฟิลด์ของ Material Type เขียนไว้ว่า ถ้าไม่ใส่กลุ่ม ระบบไม่ตรวจวัสดุของ type นั้น [@ds-begrm] กลุ่มสิทธิ์ของข้อมูล QM (`MARC-QMATA`) ก็เขียนแบบเดียวกัน [@help-00340476] ส่วน Material Group กับวัสดุรายตัวปกติใช้หลักเดียวกัน ให้ลองกับ user ทดสอบหนึ่งครั้งก่อนใช้จริง

ตัวอย่างที่พลาดกันคือ ให้สิทธิ์ M_MATE_MAR เฉพาะกลุ่มของ FERT แล้วคิดว่าคนนี้แก้ ROH ไม่ได้ แต่ถ้า ROH ไม่ได้ติดกลุ่มไว้เลย เขาจะแก้ ROH ได้ทุกตัว ถ้าจะใช้กลุ่ม จึงต้องติดให้ครบทุก type

**plant ไม่มี authorization group** M_MATE_WRK ตรวจรหัส plant โดยตรง ถ้าใส่ 1000 ก็ใช้ได้แค่ plant ระยอง จึงไม่มีปัญหาเรื่องช่องว่างแบบข้างบน

ตัวอย่างของไทยแคบิเนต มีเหล็กสูตรพิเศษสามตัวที่ให้เห็นได้เฉพาะทีมวิจัย

1. สร้างกลุ่ม RND1 ใน V_TMBG
2. ใส่ RND1 ในช่อง Authorization Group (`MARA-BEGRU`) ของวัสดุสามตัวนั้น
3. ใส่ค่า RND1 ใน M_MATE_MAT ของ role ทีมวิจัย
4. ให้คนนอกทีมลองเปิด `MM03` ต้องได้ `M3 849` "No authorization for material &"

วิธีนี้ปิดเฉพาะตัว master ชื่อวัสดุยังเห็นได้ใน F4 และในรายงานบางตัว

::: warn ติดกลุ่มแล้วคนเดิมใช้ไม่ได้ทันที
ทันทีที่กลุ่มใน `OMS2` ขึ้นถึง production ทุกคนที่ไม่มีกลุ่มนั้นใน M_MATE_MAR จะแก้และเปิดดูวัสดุ type นั้นไม่ได้ จึงต้องเพิ่มค่าใน role ให้ครบและ generate ก่อน แล้วค่อยติดกลุ่ม อย่าลืม user ของ interface และ job ด้วย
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

สองการตรวจแรก (S_TCODE และ M_MATE_STA) เกิดตอนเปิด T-code ระบบตรวจ S_TCODE และ object ที่ผูกไว้กับ T-code นั้นใน `SE93` ส่วน field ที่ไม่ได้ระบุค่าจะไม่ถูกตรวจ [@abap-call_transaction_authority] MM02 ผูกไว้กับ M_MATE_STA ค่า ACTVT 02 โดยไม่ระบุ STATM คนที่แก้ได้แค่ view เดียวจึงเปิด MM02 ได้ แล้วระบบค่อยตัด view ที่ไม่มีสิทธิ์ออกจากรายการภายหลัง

ลำดับช่วงกลางอาจสลับกันตาม release และถ้าแก้ข้อมูลระดับ client หรือ Sales ระบบจะตรวจ M_MATE_MAN กับ M_MATE_VKO เพิ่ม ลำดับจริงในระบบของคุณดูได้จาก trace ในหัวข้อท้ายบท

## สิ่งที่ผู้ใช้เห็นเมื่อไม่มีสิทธิ์

ถ้ามีสิทธิ์ไม่ครบทุก view ระบบมักไม่ขึ้นข้อความ พนักงานจัดซื้อเปิด MM02 แล้วจะเห็นแค่นี้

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
  - "ถ้าติ๊กไว้ ครั้งต่อไประบบจะข้ามรายการนี้ ผู้ใช้จึงไม่รู้ว่ามี view หายไป"
```

ถ้า view ไม่ขึ้นในรายการ เป็นได้สามสาเหตุ วิธีแยกคือให้คนที่มีสิทธิ์เต็มเปิดวัสดุตัวเดียวกันแล้วเทียบ

| คนสิทธิ์เต็มเห็น | สาเหตุ | แก้ที่ |
|---|---|---|
| เห็น view ใน MM02 | ผู้ใช้ไม่มีสิทธิ์ view นั้น | role ของผู้ใช้ |
| ไม่เห็นใน MM02 แต่เห็นใน MM01 | ยังไม่มีข้อมูล view นั้น | extend ด้วย MM01 |
| ไม่เห็นทั้งสองที่ | Material Type ไม่เปิดแผนกนั้น | `OMS2` (บทที่ 3) |

เอกสาร SAP ก็ระบุว่า จอของแผนกจะเปิดได้เมื่อผู้ใช้มีสิทธิ์ และ Material Type อนุญาตให้แผนกนั้นดูแล [@help-36528c53]

ถ้ามีข้อความขึ้น ให้เทียบจากตารางนี้ [@ds-m3; @ds-mm]

| ข้อความ | ติดที่ object | ถามหรือตรวจอะไรต่อ |
|---|---|---|
| S#077 You are not authorized to use transaction & | S_TCODE หรือ object ที่ผูกกับ T-code | เปิด T-code ไหน |
| `M3 853` No authorization for this transaction | มักเป็น M_MATE_STA ที่ไม่มี ACTVT ของงานนี้เลยสัก view | เข้าจากเมนูหรือจากปุ่มในจออื่น |
| `M3 851` No authorization for material type & | M_MATE_MAR | มีใครเพิ่งติดกลุ่มใน `OMS2` หรือไม่ |
| `M3 852` No authorization for material group & | M_MATE_WGR | วัสดุเพิ่งเปลี่ยน Material Group หรือไม่ |
| `M3 849` No authorization for material & | M_MATE_MAT | วัสดุนี้ติดกลุ่มอะไรไว้ใน `MARA-BEGRU` |
| `M3 854` No authorization to display data for plant & | M_MATE_WRK ค่า 03 | เปิด plant ไหน |
| `M3 855` No authorization to process data for plant & | M_MATE_WRK ค่า 01 หรือ 02 | สร้างหรือแก้ที่ plant ไหน |
| `M3 857` No authorization to process data for valuation area & | สิทธิ์ระดับ valuation area | บริษัทตีราคาระดับไหน |
| `M3 828` You do not have the authorization to create a material | M_MATE_NEU | ตั้งใจสร้างเลขใหม่ หรือจะ extend แต่พิมพ์เลขผิด |
| `M3 617` You are not authorized to maintain the sales price | ราคาขายใน master | เป็นระบบค้าปลีกหรือไม่ ข้อความนี้มักเจอในธุรกิจนั้น |
| `MM 301` You are not authorized to maintain material master data at client level | M_MATE_MAN [@ds-mm-301] | แก้ช่องใน Basic Data หรือไม่ |
| `M3 781` List incomplete due to missing authorization | ผลของ `MM60` ถูกตัดตามสิทธิ์ | มีสิทธิ์ครบทุก plant และ Material Type ที่ต้องดูหรือไม่ |

ระวัง `M3 781` เป็นพิเศษ เพราะรายงานยังแสดงผล ตัวเลขดูปกติ แต่ข้อมูลไม่ครบ อย่านำรายงานที่มีข้อความนี้ไปใช้ปิดงบ

## ออกแบบ role ตามแผนก

เริ่มจากตารางนี้แล้วปรับตามบริษัท ตัวอักษรในวงเล็บคือ STATM ของ view นั้น "แก้" หมายถึง ACTVT 01, 02 และ 03 ส่วน "ดู" คือ 03 อย่างเดียว คอลัมน์สุดท้ายบอกว่าสร้างเลขวัสดุใหม่ได้หรือไม่ (M_MATE_NEU)

| Role | Basic (K C) | จัดซื้อ (E) | MRP, ผลิต (D P A F) | คลัง (L S) | ขาย (V) | QM (Q) | บัญชี (B G) | สร้างเลขใหม่ |
|---|---|---|---|---|---|---|---|---|
| Z_MM_MD_STEWARD ทีม master data | แก้ | ดู | ดู | ดู | ดู | ดู | ไม่ให้ | ได้ |
| Z_MM_MD_PURCH จัดซื้อ | ดู | แก้ | ดู | ดู | ดู | ดู | ไม่ให้ | ไม่ |
| Z_PP_MD_PLAN วางแผนและผลิต | ดู | ดู | แก้ | ดู | ดู | ดู | ไม่ให้ | ไม่ |
| Z_WM_MD_STORE คลัง | ดู | ดู | ดู | แก้ | ดู | ดู | ไม่ให้ | ไม่ |
| Z_SD_MD_SALES ขาย | ดู | ดู | ดู | ดู | แก้ | ดู | ไม่ให้ | ไม่ |
| Z_QM_MD_QUAL QC | ดู | ดู | ดู | ดู | ดู | แก้ | ไม่ให้ | ไม่ |
| Z_CO_MD_COST บัญชีต้นทุน | ดู | ดู | ดู | ดู | ดู | ดู | แก้ | ไม่ |
| Z_MM_MD_DISP คนทั่วไป | ดู | ดู | ดู | ดู | ดู | ดู | ไม่ให้ | ไม่ |

หลักที่ใช้คิดตารางนี้

- เลขวัสดุใหม่ออกจากทีม master data ทีมเดียว แผนกอื่นขอเลขแล้วเติม view ของตัวเอง วิธีนี้ลดรหัสซ้ำได้มาก (บทที่ 27)
- แต่ละแผนกแก้ view ของตัวเองได้เลย ถ้าต้องรอทีมกลางทุกครั้ง งานจะค้าง แล้วทุกคนจะขอสิทธิ์เต็ม
- ทำ role แม่หนึ่งตัวต่อหนึ่งหน้าที่ แล้วสร้าง role ลูกแยกตาม plant (derive) role ลูกเปลี่ยนได้แค่ค่าระดับองค์กร เช่น plant เมื่อแก้ role แม่แล้วกด adjust สิทธิ์ใหม่จะลงไปถึงลูก โดยไม่ทับค่าระดับองค์กรที่ตั้งไว้ [@help-1cc38028]

ถ้าอยากให้สร้างได้เฉพาะบาง Material Type มีสองทาง ทางแรกติด authorization group ที่ type ทางที่สองให้ T-code เฉพาะ type แทน `MM01` เช่น `MMR1` สำหรับ raw material ซึ่ง SAP ระบุว่าคุมด้วย S_TCODE ได้ [@help-c014c453] ทางที่สองทำเร็วกว่า แต่ใช้ได้เฉพาะตอนสร้าง คนที่มี `MM02` ยังแก้ได้ทุก type

### ใส่สิทธิ์ใน PFCG

ปกติทีม Basis เป็นคนทำ แต่ key user ควรอ่านจอนี้ออก เพื่อตรวจว่าได้สิทธิ์ตรงกับที่ขอ [@help-526714b6; @help-52671571]

1. เปิด `PFCG` ใส่ชื่อ role ไปที่แท็บ Menu แล้วเพิ่ม T-code ที่ต้องใช้
2. ไปที่แท็บ Authorizations แล้วกดแก้ authorization data ระบบเสนอ object ของ T-code เหล่านั้นมาให้
3. ถ้ามีไฟแดง แปลว่ายังไม่ได้ใส่ระดับองค์กร กดปุ่ม Org. levels แล้วกรอก plant ครั้งเดียว ระบบใส่ให้ทุก object
4. ถ้ามีไฟเหลือง แปลว่ายังมี field อื่นว่างอยู่ ให้กรอกให้ครบ
5. กด Generate เพื่อสร้าง profile

```sapgui
caption: role จัดซื้อของ plant 1000 มี M_MATE_STA สองชุด ชุดแรกให้แก้ ชุดที่สองให้ดู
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
  - "ชุดแรกให้แก้ได้เฉพาะ view จัดซื้อ (E) ค่า 08 ให้ดูประวัติการแก้"
  - "ชุดที่สองให้ดูอย่างเดียว ไม่มี B กับ G จึงไม่เห็นราคา ถ้ารวมสองชุดเป็นชุดเดียว จัดซื้อจะแก้ได้ทุก view"
  - "ใส่ * หรือใส่รายชื่อกลุ่ม ถ้าเว้นว่างจะใช้กับ type ที่ติดกลุ่มไว้ไม่ได้"
  - "กรอก plant ที่ปุ่มนี้ ถ้าไปพิมพ์ในรายการข้างล่าง plant ที่ตั้งไว้ใน role ลูกอาจถูกทับตอน adjust"
  - "ใช้เพิ่ม object ที่ระบบไม่ได้เสนอ role นี้ตั้งใจไม่ใส่ M_MATE_NEU เพื่อไม่ให้สร้างเลขใหม่"
```

ภาพแสดงเฉพาะ object หลัก role จริงต้องมี M_MATE_MAN ค่า 02 ด้วย เพราะ view จัดซื้อมีช่องระดับ client ปนอยู่ เช่น Order Unit (`MARA-BSTME`) และถ้าบริษัทติดกลุ่มที่ Material Group หรือวัสดุรายตัว ต้องเพิ่ม M_MATE_WGR กับ M_MATE_MAT

ถ้าต้องเพิ่ม object เองซ้ำทุก role แปลว่าค่าเสนอใน `SU24` ของ T-code นั้นไม่ครบ ควรแก้ที่ `SU24` ครั้งเดียว และต้องระวังว่าถ้ามีคนตั้ง check indicator ใน `SU24` เป็น no check ระบบจะไม่ตรวจ object นั้นและถือว่าผ่าน [@abap-authority_check]

## แบ่งแยกหน้าที่ (segregation of duties)

สิทธิ์แต่ละข้อดูไม่อันตราย แต่ถ้าคนเดียวมีบางคู่พร้อมกัน เขาทำรายการปลอมได้ตั้งแต่ต้นจนจบโดยไม่มีใครเห็น

| คู่ที่ไม่ควรอยู่กับคนเดียวกัน | ความเสี่ยง | ถ้าแยกคนไม่ได้ ให้ทำแทน |
|---|---|---|
| สร้างวัสดุ (M_MATE_NEU) กับแก้ราคา (STATM B หรือ `MR21`) | สร้างของที่ไม่มีจริงแล้วตั้งราคาสูง ทำให้กำไรผิดจากจริง | ส่งรายงานการเปลี่ยนราคาให้หัวหน้าบัญชีทุกวัน |
| แก้ราคากับรับจ่ายของ (`MIGO`) | ลดราคาก่อนเบิกของออก แล้วปรับราคากลับ ของที่หายจึงมีมูลค่าต่ำจนไม่มีใครสังเกต | ตรวจว่ามีเอกสารเปลี่ยนราคากับการเบิกของตัวเดียวกันในวันเดียวกันหรือไม่ |
| สร้างวัสดุกับสร้างผู้ขาย และ `ME21N` | ซื้อของที่ไม่มีจริงจากผู้ขายที่ไม่มีจริง | ให้คนนอกแผนกอนุมัติ PO ผ่าน release strategy |
| ปิดงวด (`MMPV`, `MMRV`) กับลงรายการสต็อก | เปิดงวดเก่า ลงรายการย้อนหลัง แล้วปิดกลับ | ให้บัญชีมีสิทธิ์ `MMRV` ฝ่ายเดียว |
| ตั้ง deletion flag กับนับสต็อก | ตั้ง flag ให้วัสดุที่ของหาย เพื่อไม่ให้มีคนตามต่อ | ตรวจ `MM04` ของวัสดุที่ถูกตั้ง flag |
| แก้ role กับใช้งานระบบจริง | เพิ่มสิทธิ์ให้ตัวเองชั่วคราว ทำรายการ แล้วถอนออก | ตรวจ log การเปลี่ยน role ใน `SUIM` |

ถ้าบริษัทเล็กแยกไม่ได้ครบ ให้แยกสองคู่แรกก่อน เพราะเกี่ยวกับเงินโดยตรง ส่วนคู่ที่เหลือใช้การตรวจย้อนหลังตามคอลัมน์ขวา โดยต้องกำหนดชื่อคนที่อ่านรายงานและเซ็นรับทุกครั้ง

### ทางอื่นที่แก้หรือดูข้อมูลได้โดยไม่ผ่าน MM02

ถึงจะตั้งสิทธิ์ใน M_MATE ไว้ดีแล้ว ก็ยังต้องตรวจว่าผู้ใช้มีทางเหล่านี้หรือไม่

| ทาง | เสี่ยงอย่างไร | คุมด้วย |
|---|---|---|
| `MM17`, `MASS` | แก้ผิดได้เป็นพันตัวในครั้งเดียว | B_MASSMAIN ค่า BUS1001 และให้เฉพาะทีม master data |
| `SE16N` | เห็นราคาใน `MBEW` ทั้งตาราง | S_TABU_DIS หรือ S_TABU_NAM |
| `SE37` ใน production | เรียก BAPI สร้างหรือแก้วัสดุได้โดยตรง | อย่าให้สิทธิ์ทดสอบ function กับผู้ใช้ |
| `LSMW`, `SM35` | รันไฟล์ที่แก้ข้อมูลจำนวนมาก | ให้สิทธิ์เฉพาะช่วงที่โหลดข้อมูล แล้วถอนคืน |
| user ของ interface | มักได้ SAP_ALL (สิทธิ์ทุกอย่าง) ค้างมาตั้งแต่วันขึ้นระบบ | ให้เฉพาะ STATM และ plant ที่ interface นั้นต้องเขียน |

ระบบตรวจ S_TABU_DIS ตามกลุ่มของตารางก่อน แล้วจึงดู S_TABU_NAM ตามชื่อตารางเมื่อข้อแรกไม่ผ่าน [@help-6970fb31] ถ้าให้สิทธิ์ทั้งกลุ่มไปแล้ว การจำกัดชื่อตารางจึงไม่มีผล กลุ่มของแต่ละตารางดูที่ `TDDAT-CCLASS`

::: s4 S/4HANA: แอป Fiori และ CDS view
แอปอ่านข้อมูลผ่าน CDS view ที่มี access control ของตัวเอง I_Product ตรวจ M_MATE_MAN, M_MATE_MAT, M_MATE_MAR และ M_MATE_WGR ส่วน I_ProductSalesDelivery เพิ่ม M_MATE_STA กับ M_MATE_VKO [@help-55511b38] ถ้าขาดตัวใดตัวหนึ่ง แอปจะแสดงรายการว่างหรือไม่ครบโดยไม่ขึ้นข้อความ role ที่เคยใช้กับ SAP GUI ได้จึงอาจใช้กับแอปแล้วไม่เห็นข้อมูล อาการอื่นของแอปและวิธีไล่ดูอยู่ในบทที่ 28

แอป mass maintenance ตรวจ MDC_MASSBS เพิ่มจาก M_MATE_MAR, M_MATE_MAT และ M_MATE_WGR [@help-7cb288a7]

ใน S/4HANA Cloud Public Edition บริษัทไม่ได้แก้ object เอง แต่ใช้ business catalog กับ restriction type แทน โดย STATM คุม view, WERKS คุม plant, BEGRU_MTART, BEGRU_MATKL และ BEGRU_MAT คุมกลุ่มสามชนิด, SALESAREA_MD คุมเขตขาย งานบริหารอย่าง MMPV, MMRV และ BD10 อยู่ใน catalog แยกจากงานแก้วัสดุ [@help-44084e45]
:::

## สิทธิ์ปิดงวดและย้อนงวด

`MMPV`, `MMRV` และ `MMPI` ไม่ได้ตรวจด้วย ACTVT แต่ใช้ field AKTPR ของ M_MATE_PER คู่กับ BUKRS [@ds-tcode-mmpv; @ds-aktpr]

| AKTPR | ให้ทำอะไร | ควรอยู่กับใคร | ไม่ผ่านแล้วเห็น |
|---|---|---|---|
| 50 | เลื่อนไปงวดใหม่ด้วย `MMPV` | user ของ job และผู้ดูแล MM หนึ่งคน | `M3 864` |
| 01 | เปิดหรือปิดการย้อนงวดด้วย `MMRV` | บัญชี | `M3 866` |
| 51 | ตั้งงวดเริ่มต้นใหม่ (initialize) ด้วย `MMPI` | ไม่ควรมีใครได้ใน production | `M3 865` |

ในรายการให้เลือกยังมีค่า 02 กับ 03 ซึ่งเป็นรหัสเก่าที่ SAP ระบุว่า obsolete [@ds-aktpr]

เวลาใส่ `MMPV` ใน role ให้ดูค่าที่ `PFCG` เสนอมาด้วย ค่าตั้งต้นของ SAP แนบ 51 มา ให้ลบออก หรือแก้ค่าเสนอใน `SU24` [@help-52671571] และอย่าใส่ AKTPR เป็น * เพราะจะได้ 51 ไปด้วย ซึ่งทำให้ประวัติสต็อกเสียได้ (บทที่ 15) ช่อง BUKRS ให้ใส่เฉพาะบริษัทที่รับผิดชอบ ถ้าในกลุ่มมีหลายบริษัทและใส่ * ไว้ ผู้ใช้อาจเลื่อนงวดของบริษัทอื่นโดยไม่ตั้งใจ

## ผู้ใช้แจ้งว่าทำไม่ได้ หาสาเหตุอย่างไร

### ขั้นแรก: SU53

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
  - "object ที่ตรวจแล้วไม่ผ่าน"
  - "ค่าที่ระบบต้องการ ในที่นี้คือสิทธิ์แก้ (02) view บัญชี (B)"
  - "ค่าที่ผู้ใช้มีอยู่ แก้ได้แค่ E ส่วน view อื่นดูได้ และไม่มี B เลย กรณีนี้ไม่ควรเพิ่มสิทธิ์ให้ เพราะราคาเป็นงานของบัญชี"
  - "ใช้ดูของผู้ใช้คนอื่น หลังจากคนนั้นเปิด SU53 แล้ว"
```

ผลใน SU53 อาจไม่ใช่สาเหตุจริงได้สองกรณี

- โปรแกรมบางตัวตรวจหลายค่าเพื่อดูว่าจะแสดงปุ่มหรือ view ไหน แล้วเดินต่อตามปกติ ค่าสุดท้ายที่ไม่ผ่านจึงอาจไม่ใช่ตัวที่ทำให้ผู้ใช้ติด
- ผู้ใช้ติดเพราะ customizing ไม่เกี่ยวกับสิทธิ์ แต่ SU53 ยังแสดงผลเก่าค้างอยู่

ก่อนใช้ผลนี้จึงต้องเทียบ T-code กับเวลาบนจอทุกครั้ง

ถ้าเพิ่ง generate role แล้วยังไม่ได้ผล ให้ผู้ใช้ออกจากระบบแล้วเข้าใหม่ จากนั้นเปิด `SU56` ซึ่งแสดงสิทธิ์ที่ระบบโหลดไว้ใช้จริง (buffer) ดูว่ามีค่าใหม่หรือยัง ถ้ายังไม่มี ให้ดูใน `PFCG` แท็บ User ว่ากด User comparison แล้วหรือไม่ เพราะ profile จะยังไม่เข้า user master จนกว่าจะกดปุ่มนี้ [@help-52671571]

### ขั้นที่สอง: trace

ถ้า SU53 ยังไม่บอกสาเหตุ หรือเป็น job กับ interface ที่ไม่มีคนนั่งหน้าจอ ให้ใช้ `STAUTHTRACE` ซึ่งบันทึกการตรวจสิทธิ์ทุกครั้งของผู้ใช้คนหนึ่ง เป็น system trace แบบเดียวกับ `ST01` แต่ดูเฉพาะเรื่องสิทธิ์ [@help-927ac87d]

ถ้าแอป Fiori แสดงข้อมูลไม่ครบ trace อาจขึ้นว่าผ่านทุกบรรทัด ทั้งที่ CDS view ตัดแถวที่ผู้ใช้ไม่มีสิทธิ์ออกไปแล้ว กรณีนี้ให้ตรวจด้วย `SACM` แทน [@help-6a779d9b]

ขั้นตอนของ `STAUTHTRACE` มีดังนี้

1. ใส่ชื่อผู้ใช้ใน Trace Only for User แล้วกด Activate Trace
2. ให้ผู้ใช้ทำขั้นตอนที่ติดซ้ำ บน application server เดียวกับคุณ
3. กด Deactivate Trace ติ๊ก Filter Duplicate Entries เพื่อให้รายการสั้นลง แล้วกด Evaluate
4. ดูคอลัมน์ RC บรรทัดที่ไม่เป็น 0 คือการตรวจที่ไม่ผ่าน ค่า 0, 4 และ 12 มาจากคำสั่ง AUTHORITY-CHECK [@abap-authority_check]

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
  - "4 คือผู้ใช้มี object นี้ แต่ค่าไม่ครอบคลุม ระบบตรวจ view K, D และ B แล้วไม่ผ่านจึงไม่แสดงในรายการ role นี้ตั้งใจให้เป็นแบบนั้น"
  - "12 คือผู้ใช้ไม่มี object นี้เลย role นี้ตั้งใจไม่ให้สร้างเลขใหม่"
  - "กดแล้วเห็นบรรทัดในโปรแกรมที่ตรวจสิทธิ์ มีประโยชน์กับโปรแกรม Z ที่ไม่มีเอกสาร"
```

ถ้าได้ trace ว่างเปล่า มักเป็นเพราะผู้ใช้ login อยู่คนละเครื่องกับคุณ system trace เก็บเฉพาะ client และ application server ที่คุณอยู่ตอนนั้น [@help-cac80adc] ดูชื่อเครื่องได้จาก `SM51` หรือเมนู System > Status และอย่าลืมปิด trace ทุกครั้งเมื่อเสร็จ

### หาว่าใครมีสิทธิ์อะไร: SUIM

ผู้ตรวจสอบมักถามว่าใครบ้างที่แก้ราคาได้ หาคำตอบได้จาก `SUIM` เลือก Roles > Roles by complex selection criteria ใส่ M_MATE_STA ในช่อง Object 1 กด Input Values แล้วใส่ ACTVT 02 กับ STATM B ผลที่ได้คือรายชื่อ role [@help-718fba30] ถ้าต้องการรายชื่อคน ให้ใช้ `S_BCE_68001399`

ทุกไตรมาสควรตรวจอย่างน้อยสามคำถามนี้

1. ใครมี ACTVT 01 หรือ 02 กับ STATM B และในรายชื่อนั้นใครมี `MIGO` ด้วย
2. ใครมี M_MATE_NEU
3. ใครมี M_MATE_PER ที่ AKTPR เป็น * หรือ 51

::: case ทุก role ผ่านการอนุมัติ แต่รวมกันแล้วสิทธิ์เกิน
พนักงานจัดซื้อคนหนึ่งย้ายไปช่วยบัญชีต้นทุนสามเดือน จึงได้ role Z_CO_MD_COST เพิ่ม พอย้ายกลับไม่มีใครถอน role นี้ออก ต่อมาเขาได้ role รับของแทนคนที่ลา ทุก role ผ่านการอนุมัติครบ แต่เดือนนั้นคนคนเดียวมีทั้งสิทธิ์แก้ราคาและ `MIGO`

ระบบไม่เตือนเรื่องนี้ให้เอง ทางป้องกันมีสองอย่าง คือใส่วันหมดอายุของ role ชั่วคราวใน `SU01` ช่อง Valid To ตั้งแต่วันที่ให้ และตรวจสามคำถามข้างบนตามรอบ
:::

::: check ก่อนส่งมอบ role ใหม่
- ทดสอบด้วย user ที่มี role นี้ตัวเดียว ไม่ใช่ user ของตัวเอง
- เปิด MM02 แล้วเห็นเฉพาะ view ที่ตั้งใจ และ MM01 สร้างเลขใหม่ไม่ได้ถ้าไม่มี M_MATE_NEU
- ถ้า role ให้เฉพาะ plant 1000 ลองเปิด plant 1100 ต้องได้ `M3 855`
- ลองเปิด `SE16N`, `MM17` และ `MM60` ว่าเห็นหรือแก้ราคาได้หรือไม่
- ไม่มี * ใน STATM, WERKS และ AKTPR ถ้าจำเป็นต้องมี ให้จดเหตุผลไว้
:::
