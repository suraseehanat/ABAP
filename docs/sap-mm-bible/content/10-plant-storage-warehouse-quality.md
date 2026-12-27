# Plant Data/Storage, Warehouse Management และ Quality Management

View กลุ่มนี้กำหนดว่าของต้องเก็บแบบไหน วางไว้ตรงไหน และรับเข้ามาแล้วหยิบใช้ได้เลยหรือต้องรอตรวจก่อน ข้อมูลจึงต้องมาจากคลังกับ QA ในหลายบริษัทคนสร้างวัสดุกรอกแทนโดยไม่ได้ถาม แล้วมาพบทีหลังว่ามีของหมดอายุค้างบนชั้น หรือของที่รับเข้ามาติดอยู่ใน quality inspection (สต็อกรอตรวจ) โดยไม่มีใครรู้ว่าเพราะอะไร

บทนี้อธิบายทุกช่องที่มีผลกับงานจริงใน General Plant Data / Storage 1 และ 2, Warehouse Management 1 และ 2 และ Quality Management ท้ายบทเป็นสอง view ที่ดูได้อย่างเดียว คือ Plant stock กับ Storage location stock น้ำหนัก เลข bin เลข warehouse และรหัส customizing ในรูปเป็นค่าของบริษัทตัวอย่าง

## ช่องบนจอเดียวกันอยู่คนละระดับ

ก่อนแก้ค่าใน view กลุ่มคลัง ให้ดูก่อนว่าช่องนั้นเก็บที่ตารางไหน เพราะช่องที่อยู่ติดกันบนจออาจมีผลกว้างไม่เท่ากัน ช่องที่เก็บใน `MARA` มีผลกับทุก plant แม้คุณเปิดจอด้วย plant 1000

```flow
caption: view เดียวบันทึกลงได้หลายตาราง ช่องที่เก็บใน MARA แก้ครั้งเดียวมีผลทุก plant
gapX: 84
nodes:
  - {id: s1, at: [1, 0], t: "Plant data / stor. 1", s: "เก็บอย่างไร อายุเท่าไร", k: sap}
  - {id: s2, at: [1, 1], t: "Plant data / stor. 2", s: "น้ำหนัก สต็อกติดลบ serial", k: sap}
  - {id: qm, at: [1, 2], t: "Quality management", s: "ตรวจหรือไม่ตรวจ", k: sap}
  - {id: wm, at: [1, 3], t: "WM 1 และ WM 2", s: "วางและหยิบอย่างไร", k: sap}
  - {id: mara, at: [0, 0], t: MARA, s: "ทุก plant", k: table, fields: ["*MATNR", "MHDHB, MHDRZ", "RAUBE, TEMPB", "BRGEW, SERLV", "QMPUR"]}
  - {id: marc, at: [0, 1], t: MARC, s: "ราย plant", k: table, fields: ["*MATNR, WERKS", "AUSME, ABCIN", "XCHPF, SERNP", "XMCNG, PRCTR", "SSQSS, INSMK"]}
  - {id: mard, at: [2, 0], t: MARD, s: "ราย storage location", k: table, fields: ["*MATNR, WERKS, LGORT", "LGPBE", "LWMKB"]}
  - {id: qmat, at: [2, 2], t: QMAT, s: "ราย plant และ inspection type", k: table, fields: ["*ART, MATNR, WERKS", "AKTIV, APA"]}
  - {id: mlgn, at: [2, 3], t: "MLGN และ MLGT", s: "ราย warehouse และ storage type", k: table, fields: ["*MATNR, LGNUM", "*LGTYP (MLGT)", "LTKZE, LHMG1, LGPLA"]}
edges:
  - [s1, mara, "", {o: l, i: r}]
  - [s1, marc, "", {o: l, i: r}]
  - [s1, mard, "", {o: r, i: l}]
  - [s2, mara, "", {o: l, i: r}]
  - [s2, marc, "", {o: l, i: r}]
  - [qm, mara, "", {o: l, i: r}]
  - [qm, marc, "", {o: l, i: r}]
  - [qm, qmat, "", {o: r, i: l}]
  - [wm, mlgn, "", {o: r, i: l}]
```

| ตาราง | แก้แล้วกระทบใคร | ต้องใส่อะไรใน Organizational Levels |
|---|---|---|
| `MARA` | ทุก plant ทุก storage location ที่ใช้วัสดุนี้ | ไม่ต้องใส่ |
| `MARC` | เฉพาะ plant นั้น | Plant |
| `MARD` | เฉพาะ storage location นั้น | Plant กับ Stor. Location |
| `MLGN` | ทุก storage type ใน warehouse number นั้น | Warehouse No. |
| `MLGT` | เฉพาะ storage type นั้น | Warehouse No. กับ Storage Type |
| `QMAT` | เฉพาะ inspection type (ชนิดการตรวจ) นั้นใน plant นั้น | Plant แล้วกดปุ่ม Insp. setup ใน view Quality management |

## Plant data / stor. 1

เปิด `MM02` ใส่เลขวัสดุ เลือก General Plant Data / Storage 1 แล้วใส่ Plant กับ Stor. Location ชื่อแท็บบนจอจะย่อเหลือ Plant data / stor. 1 ถ้าหาช่อง Storage Bin ไม่เจอ แปลว่ายังไม่ได้ใส่ Stor. Location เพราะ view นี้เปิดได้แม้ไม่ใส่ และจอจะแสดงเฉพาะช่องของระดับที่ใส่ไว้ [@help-1715c453] ให้กดปุ่ม Organizational Levels แล้วใส่เพิ่ม

```sapgui
caption: วิธีเก็บของ RM-STEEL-001 ที่โรงงานระยอง storage location RM01
tcode: MM02
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, {t: Organizational Levels, n: 1}, Check Screen Data]
tabs: [MRP 4, "Plant data / stor. 1", "Plant data / stor. 2", Quality management, Accounting 1]
active: 1
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 40, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
      - [{l: Stor. Loc., v: RM01, w: 6, ro: true, d: Raw materials}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: KG, w: 4, ro: true, d: Kilogram}, {l: Unit of issue, v: "", w: 4, f4: true, n: 2}]
      - [{l: Storage Bin, v: A-01-03, w: 11, n: 3}, {l: Picking area, v: "", w: 4, f4: true}]
      - [{l: Temp. conditions, v: "", w: 3, f4: true}, {l: Storage conditions, v: "02", w: 3, f4: true, n: 4}]
      - [{l: Container reqmts, v: "", w: 3, f4: true}, {l: Haz. material number, v: "", w: 12, f4: true}]
      - [{l: CC phys. inv. ind., v: A, w: 2, f4: true, n: 5}, {cb: false, l: CC fixed, n: 6}]
      - [{l: Number of GR slips, v: "", w: 5}, {cb: false, l: Appr.batch rec. req.}]
      - [{l: Label type, v: "", w: 3, f4: true}, {l: Label form, v: "", w: 3, f4: true}]
      - [{cb: false, l: Batch management, n: 7}]
  - group: Shelf life data
    rows:
      - [{l: Max. storage period, v: "", w: 6}, {l: Time unit, v: "", w: 4, f4: true}]
      - [{l: Min. Rem. Shelf Life, v: "", w: 6, n: 8}, {l: Total shelf life, v: "", w: 6}]
      - [{l: Period Ind. for SLED, v: D, w: 3, f4: true}, {l: Rounding rule SLED, v: "", w: 3, f4: true}]
      - [{l: Storage percentage, v: "", w: 4}]
notes:
  - "กดเมื่อต้องการสลับไป storage location อื่น หรือเมื่อช่อง Storage Bin ไม่ขึ้น"
  - "**Unit of issue** หน่วยที่คลังจ่าย ใส่เมื่อไม่ตรงกับ Base Unit เท่านั้น"
  - "**Storage Bin** ตำแหน่งวางของ พิมพ์เป็นข้อความได้ไม่เกิน 10 ตัวอักษร"
  - "**Storage conditions** เงื่อนไขการเก็บ เช่น กันชื้นหรือกันไฟ มีผลทุก plant"
  - "**CC phys. inv. ind.** กลุ่ม A ถึง D ที่กำหนดว่าจะนับปีละกี่ครั้ง"
  - "**CC fixed** ติ๊กแล้วโปรแกรมวิเคราะห์ ABC จะไม่เปลี่ยนกลุ่มให้เอง"
  - "**Batch management** ติ๊กแล้วทุกครั้งที่รับหรือจ่ายต้องระบุเลข batch และปิดกลับยากมาก"
  - "**Min. Rem. Shelf Life** กับ **Total shelf life** ใช้กับของที่มีวันหมดอายุ มีตัวอย่างพร้อมตัวเลขในหัวข้อ Shelf life data"
```

| ช่อง | เก็บที่ | มีผลกับอะไร | เจ้าของ |
|---|---|---|---|
| Unit of issue | `MARC-AUSME` | หน่วยที่ระบบเสนอตอนเบิกและตอนจองของ (reservation) ถ้าว่างระบบใช้ Base Unit | คลัง |
| Storage Bin | `MARD-LGPBE` | พิมพ์บนใบรับ ใบเบิก และรายการนับ ระบบไม่ตรวจว่าตำแหน่งนั้นมีจริง | คลัง |
| Picking area | `MARD-LWMKB` | จัดกลุ่มงานหยิบของใน Lean WM ซึ่งเป็น WM แบบที่ออกใบหยิบแต่ไม่คุมยอดราย bin | คลัง |
| Temp. conditions, Storage conditions | `MARA-TEMPB`, `MARA-RAUBE` | บอกคนคลังว่าต้องเก็บอย่างไร และใช้คัดรายงาน ส่วน Storage conditions ใช้ช่วยหา storage location ตอนทำ delivery ได้ด้วย (บทที่ 20) | คลัง, จป. |
| Container reqmts | `MARA-BEHVO` | บอกภาชนะที่ต้องใช้เก็บหรือขนส่ง | คลัง |
| Haz. material number | `MARA-STOFF` | ผูกวัสดุกับทะเบียนสารอันตราย WM ใช้ตรวจตอนเลือกที่วาง | จป. |
| CC phys. inv. ind., CC fixed | `MARC-ABCIN`, `MARC-CCFIX` | กำหนดว่าต้องนับปีละกี่ครั้ง | คลัง, บัญชี |
| Number of GR slips | `MARA-WESCH` | จำนวนของต่อใบรับหนึ่งใบ เช่น ใส่ 100 แล้วรับของ 500 ระบบพิมพ์ใบรับ 5 ใบ ถ้าว่างจะพิมพ์ใบเดียว [@help-1861bd53] | คลัง |
| Label type, Label form | `MARA-ETIAR`, `MARA-ETIFO` | เลือกแบบสติกเกอร์ที่พิมพ์ตอนรับของ | คลัง |
| Batch management | `MARC-XCHPF` หรือ `MARA-XCHPF` | แยกสต็อกตาม batch คือล็อตการผลิตหรือล็อตที่รับเข้า ค่านี้มีผลราย plant หรือทั้ง client ขึ้นกับ batch level ที่บริษัทตั้งไว้ (บทที่ 21) | QA, ผลิต |
| Appr.batch rec. req. | `MARA-XGCHP` | ต้องมี batch record ที่อนุมัติแล้วจึงใช้ของได้ พบในงานยาและอาหาร | QA |
| Max. storage period, Time unit | `MARC-MAXLZ`, `MARC-LZEIH` | เป็นข้อมูลประกอบเท่านั้น ระบบไม่ได้เอาไปตรวจ [@help-bdc70fc9] | คลัง |

### Unit of issue ใช้เมื่อไร

ใส่ช่องนี้เฉพาะเมื่อหน่วยที่คลังจ่ายต่างจาก Base Unit และควรคุยกับแผนกอื่นก่อน เพราะหลายแผนกใช้ค่านี้ร่วมกัน [@help-1715c453]

สมมติ PK-CARTON-001 คุมสต็อกเป็น PC แต่กล่องมัดมาแพ็กละ 25 ใบ และคลังจ่ายเป็นแพ็กเสมอ ให้เพิ่มหน่วย PAK ใน Additional Data (1 PAK = 25 PC) แล้วใส่ Unit of issue เป็น `PAK` เวลาคนเบิกพิมพ์ 4 ระบบจะอ่านเป็น 4 PAK และตัดสต็อก 100 PC ถ้ายังไม่ได้ใส่อัตราแปลงไว้ ระบบจะขอให้ใส่ก่อน (`M3 333` "Specify the conversion factors for the unit of measure &") [@ds-m3]

ก่อนเปลี่ยนค่านี้ต้องบอกหน้างานทุกคน เพราะคนที่เคยเบิกเป็นใบจะพิมพ์ 100 โดยไม่มองช่องหน่วย ระบบจะอ่านเป็น 100 PAK หรือ 2,500 ใบ และถ้าสต็อกพอก็จะตัดให้โดยไม่เตือน

ถ้าวัสดุอยู่ใน BOM หรือใช้เป็น PRT (เครื่องมือช่วยผลิต) แล้ว จะเปลี่ยนช่องนี้ไม่ได้ ระบบขึ้น `M3 214` "The unit of issue cannot be changed because the material is used in a BOM" หรือ `M3 202` [@ds-m3]

### Storage Bin เป็นแค่ข้อความบอกตำแหน่ง

คลังที่ไม่มี WM ควรกรอกช่องนี้ให้ครบ เพราะค่านี้พิมพ์บนเอกสารนับกับใบเบิก และใช้เรียงลำดับเดินหยิบของได้ ให้ตั้งรูปแบบเดียวกันทั้งคลัง เช่น แถว-ชั้น-ช่อง และใส่เลขศูนย์นำหน้าให้จำนวนหลักเท่ากัน ถ้าใส่ A-2 กับ A-10 ระบบจะเรียง A-10 ขึ้นก่อน

วัสดุหนึ่งตัวมี Storage Bin ได้ค่าเดียวต่อหนึ่ง storage location ระบบไม่รู้ว่าที่ A-01-03 มีของกี่กิโลกรัม และไม่ห้ามใส่วัสดุสิบตัวใน bin เดียวกัน ถ้าต้องการให้ระบบรู้จำนวนในแต่ละ bin ต้องเปิดใช้ Warehouse Management ซึ่งเก็บ bin คนละชุดกับช่องนี้

### CC phys. inv. ind. กำหนดว่าจะนับปีละกี่ครั้ง

Cycle counting คือการทยอยนับทั้งปีแทนการปิดคลังนับครั้งเดียว ของที่หมุนเร็วนับถี่ ของที่หมุนช้านับห่าง ระบบคิดวันนับครั้งถัดไปโดยเอาวันนับล่าสุดของสต็อก unrestricted บวกช่วงห่างที่ตั้งไว้ใน customizing [@help-7861bd53] ค่าที่ตั้งเก็บแยกตาม plant ใน `T159C` มีจำนวนครั้งต่อปี ช่วงห่างเป็นวันทำงาน และจำนวนวันที่ผ่อนผันได้ [@ds-t159c]

| ทำอะไร | ทำที่ไหน |
|---|---|
| ให้ระบบจัดกลุ่ม A ถึง D จากยอดใช้หรือความต้องการ แล้วบันทึกลง material master | `MIBC` |
| ล็อกวัสดุที่บัญชีกำหนดกลุ่มเอง ไม่ให้ `MIBC` เปลี่ยน | ติ๊ก CC fixed ใน `MM02` |
| สร้างเอกสารนับของวัสดุที่ถึงรอบ (ระบบสร้างเป็น batch input session ให้รันต่อ) | `MICN` |

`MICN` ไม่เลือกวัสดุที่ช่องนี้ว่าง ก่อนปิดปีจึงควรหาวัสดุที่มีสต็อกแต่ช่องนี้ว่าง ไม่อย่างนั้นจะมีของที่ไม่ได้นับเลยทั้งปี ขั้นตอนการนับอยู่ในบทที่ 17

### Batch management เปิดง่าย ปิดยาก

เมื่อเปิดแล้ว ระบบแยกสต็อกตาม batch และทุกครั้งที่รับหรือจ่ายต้องใส่เลข batch ถ้าไม่ใส่จะเจอ `M7 041` "Enter a batch" [@ds-m7] ช่องนี้เปลี่ยนได้เฉพาะตอนที่ไม่มีสต็อกทั้งงวดปัจจุบันและงวดก่อน [@help-3362168215] ถ้ายังมีสต็อก ระบบขึ้น `M3 530` "Batch management requirement cannot be changed; choose "Display errors"" [@ds-m3] กดปุ่ม Display errors แล้วจะเห็นว่าติดที่ plant ไหน

::: warn อยากเปิด batch ให้วัสดุที่ใช้งานอยู่แล้ว
ต้องทำสต็อกให้เป็นศูนย์ในทุก storage location ของทุก plant ที่ batch level ครอบคลุม ทั้งงวดนี้และงวดก่อน ทำได้สองทาง

- ตัดออกด้วยวันที่ของงวดก่อน ขณะที่ระบบยังให้ลงย้อนงวด ยอดของสองงวดจะเป็นศูนย์พร้อมกัน [@help-3362168215]
- ตัดออกให้หมดในงวดนี้ แล้วรอเลื่อนงวดด้วย `MMPV` หนึ่งครั้ง ระหว่างรอห้ามรับของเข้า

ขั้นตอนเต็มอยู่ในบทที่ 13 ถ้าทำสต็อกเป็นศูนย์ไม่ได้ ทางที่ใช้กันคือสร้างรหัสใหม่ที่เปิด batch ตั้งแต่แรก แล้วโอนสต็อกข้ามรหัสด้วย movement type 309
:::

## Shelf life data พร้อมตัวเลข

กลุ่มนี้มีสองช่องหลัก คือ Total shelf life (อายุทั้งหมดนับจากวันผลิต) กับ Min. Rem. Shelf Life (อายุที่ต้องเหลืออย่างน้อยในวันรับของ) ตัวอย่างคือถุงมือนิรภัย NV-GLOVE-001 สมมติผู้ผลิตรับประกันเนื้อยาง 720 วันหลังผลิต และคลังไม่ยอมรับของที่เหลืออายุน้อยกว่า 180 วัน

```sapgui
caption: ตั้งอายุถุงมือ 720 วัน และบังคับให้เหลืออย่างน้อย 180 วันตอนรับของ
tcode: MM02
title: "Change Material NV-GLOVE-001 (Nonvaluated materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [Purchasing, "Plant data / stor. 1", "Plant data / stor. 2"]
active: 1
body:
  - rows:
      - [{l: Material, v: NV-GLOVE-001, w: 18, ro: true}, {v: Safety gloves, w: 40, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: Shelf life data
    rows:
      - [{l: Max. storage period, v: "", w: 6}, {l: Time unit, v: "", w: 4, f4: true}]
      - [{l: Min. Rem. Shelf Life, v: "180", w: 6, hot: true, n: 1}, {l: Total shelf life, v: "720", w: 6, hot: true, n: 2}]
      - [{l: Period Ind. for SLED, v: D, w: 3, f4: true, n: 3}, {l: Rounding rule SLED, v: "", w: 3, f4: true, n: 4}]
      - [{l: Storage percentage, v: "", w: 4, n: 5}]
notes:
  - "**Min. Rem. Shelf Life** อายุที่ต้องเหลือในวันรับของ เก็บที่ `MARA-MHDRZ` ถ้าบรรทัด PO ใส่ค่านี้ไว้ ระบบจะเทียบกับค่าใน PO แทน"
  - "**Total shelf life** อายุทั้งหมดนับจากวันผลิต เก็บที่ `MARA-MHDHB` เมื่อใส่แล้ว คนรับของพิมพ์แค่วันผลิต ระบบคิดวันหมดอายุให้"
  - "**Period Ind. for SLED** หน่วยเวลาของสองช่องบน เลือกวัน (D) สัปดาห์ เดือน หรือปี ใน `MARA-IPRKZ` เก็บเป็นค่าว่าง, 1, 2, 3 ตามลำดับ"
  - "**Rounding rule SLED** ใช้เมื่อหน่วยไม่ใช่วัน ค่าว่างคือไม่ปัด เครื่องหมาย - ปัดไปวันแรก และ + ปัดไปวันสุดท้ายของสัปดาห์ เดือน หรือปีนั้น เก็บที่ `MARA-RDMHD`"
  - "**Storage percentage** ร้อยละของอายุที่ต้องเหลือเมื่อคลังกลางส่งของต่อไป plant อื่น เก็บที่ `MARA-MHDLP`"
```

หน่วยเวลาและกฎการปัดเป็นค่าที่ SAP กำหนดไว้ให้เลือก [@ds-dattp; @ds-rdmhd] ส่วน Storage percentage ใช้กับการส่งจากคลังกลางไปสาขา [@help-6ca48c11] ถ้าไม่มีงานแบบนั้นให้ปล่อยว่าง

สองช่องแรกเก็บที่ `MARA` ถ้าแก้ที่ plant 1000 ค่าของ plant 1100 จะเปลี่ยนตามทันที ส่วนการตรวจอายุตอนรับของจะเกิดเมื่อครบสองเงื่อนไข คือมีค่า Min. Rem. Shelf Life ใน material master หรือใน PO และ customizing เปิดการตรวจไว้ทั้งที่ plant และที่ movement type [@help-c163bd53] ดูว่าเปิดไว้หรือยังได้ที่ `OMJ5`

```flow
caption: ผลิต 10.03.2025 รับของ 15.12.2026 เหลืออายุ 75 วัน ขาดเกณฑ์ไป 105 วัน
gapX: 60
nodes:
  - {id: a, at: [0, 0], t: "วันผลิต", s: "10.03.2025", k: start}
  - {id: b, at: [1, 0], t: "+ Total shelf life", s: "720 วัน", k: sap}
  - {id: c, at: [2, 0], t: "SLED", s: "28.02.2027", k: sap}
  - {id: d, at: [2, 1], t: "ลบวันรับของ", s: "15.12.2026", k: proc}
  - {id: e, at: [1, 1], t: "เหลือ 75 วัน", s: "ต้องการ 180 วัน", k: dec}
  - {id: f, at: [0, 1], t: "ขาด 105 วัน", s: "ข้อความ 12 007", k: warn}
edges:
  - [a, b]
  - [b, c]
  - [c, d, "", {o: b, i: t}]
  - [d, e, "", {o: l, i: r}]
  - [e, f, "", {o: l, i: r}]
```

ตามรูป คนรับของพิมพ์วันผลิต 10.03.2025 ใน `MIGO` ระบบบวก 720 วันได้วันหมดอายุหรือ SLED (shelf life expiration date) เป็น 28.02.2027 วันที่รับของคือ 15.12.2026 จึงเหลืออายุ 75 วัน ขาดจากเกณฑ์ 180 วันไป 105 วัน ระบบขึ้น `12 007` "Shortfall of 105 days against remaining shelf life in current item" [@ds-12] ข้อความนี้จะเป็นคำเตือนที่กด Enter ผ่านได้ หรือเป็น error ที่รับของไม่ได้ ขึ้นกับ customizing [@help-c463bd53]

| ค่าที่กรอกไว้ใน material master | ตอนรับของต้องพิมพ์อะไร |
|---|---|
| มีทั้ง Total shelf life และ Min. Rem. Shelf Life | พิมพ์วันผลิต ระบบคิด SLED ให้ [@help-c163bd53] |
| มีแค่ Min. Rem. Shelf Life | พิมพ์ SLED ที่อยู่ข้างกล่อง [@help-c163bd53] |
| มีแค่ Total shelf life | ระบบไม่ตรวจอายุ เพราะไม่มีเกณฑ์ขั้นต่ำให้เทียบ |

Min. Rem. Shelf Life ต้องไม่มากกว่า Total shelf life ไม่อย่างนั้นจะบันทึกไม่ได้และขึ้น `M3 764` "Minimum remaining shelf life exceeds total shelf life" [@ds-m3]

::: warn ถ้าไม่เปิด batch ระบบบอกไม่ได้ว่าของในคลังหมดอายุเมื่อไร
วัสดุที่ไม่ได้คุม batch ระบบจดวันหมดอายุไว้ใน material document ของใบรับเท่านั้น [@help-c463bd53] ส่วนสต็อกรวมเป็นยอดเดียว รายงานของใกล้หมดอายุ (`MB5M`) และการหยิบแบบหมดอายุก่อนออกก่อน (FEFO) ต้องใช้ batch ทั้งคู่ [@help-c763bd53] ถ้าต้องใช้สองอย่างนี้ ให้เปิด Batch management ตั้งแต่วันสร้างวัสดุ
:::

## Plant data / stor. 2

น้ำหนักและ profit center ในแท็บนี้มักมีค่ามาจากแท็บอื่นแล้ว ช่องที่ต้องคิดก่อนใส่คือ Neg. stocks in plant กับ Serial no. profile

```sapgui
caption: Plant data / stor. 2 ของ RM-STEEL-001 มีน้ำหนักและค่าทั่วไปของ plant
tcode: MM02
title: "Change Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: [MRP 4, "Plant data / stor. 1", "Plant data / stor. 2", Quality management, Accounting 1]
active: 2
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 40, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: Weight/volume
    rows:
      - [{l: Gross Weight, v: "1.000", w: 14, n: 1}, {l: Weight unit, v: KG, w: 4, f4: true}]
      - [{l: Net Weight, v: "1.000", w: 14}]
      - [{l: Volume, v: "", w: 14}, {l: Volume unit, v: "", w: 4, f4: true}]
      - [{l: Size/dimensions, v: "1219 x 2438 x 1.2", w: 32}]
  - group: General plant parameters
    rows:
      - [{cb: false, l: Neg. stocks in plant, n: 2}, {l: Log. handling group, v: "", w: 5, f4: true}]
      - [{l: Serial no. profile, v: "", w: 5, f4: true, n: 3}, {l: Distr. profile, v: "", w: 4, f4: true}]
      - [{l: SerializLevel, v: "", w: 2, f4: true}, {l: Stock determ. group, v: "", w: 5, f4: true}]
      - [{l: Profit Center, v: "1000", w: 11, f4: true, n: 4}]
notes:
  - "**Gross Weight** น้ำหนักต่อ 1 Base Unit เป็นช่องเดียวกับใน Basic data 1 แก้ที่แท็บไหนก็เปลี่ยนทั้งสองแท็บ"
  - "**Neg. stocks in plant** ติ๊กแล้วยอด unrestricted ติดลบได้ ปกติปล่อยว่าง"
  - "**Serial no. profile** ใส่เมื่อต้องคุมของรายชิ้น"
  - "**Profit Center** ศูนย์กำไรที่จะติดไปกับรายการบัญชีสต็อก เลขในรูปเป็นตัวอย่าง"
```

| ช่อง | เก็บที่ | ใช้ทำอะไร |
|---|---|---|
| Gross Weight, Net Weight, Weight unit | `MARA-BRGEW`, `MARA-NTGEW`, `MARA-GEWEI` | คิดน้ำหนักใบส่งของ ค่าขนส่ง และน้ำหนักที่ bin รับได้ใน WM |
| Volume, Volume unit | `MARA-VOLUM`, `MARA-VOLEH` | คิดจำนวนรถและพื้นที่วาง |
| Neg. stocks in plant | `MARC-XMCNG` | ยอมให้เบิกของก่อนบันทึกรับ |
| Log. handling group | `MARC-LOGGR` | จัดกลุ่มวัสดุเพื่อคิดภาระงานยกขนใน WM |
| Serial no. profile | `MARC-SERNP` | กำหนดว่าขั้นตอนไหนต้องใส่ serial number |
| SerializLevel | `MARA-SERLV` | ถ้าว่าง เลข serial ห้ามซ้ำเฉพาะภายในวัสดุเดียวกัน ถ้าใส่ 1 เลขอุปกรณ์จะตรงกับเลข serial เลขจึงซ้ำข้ามวัสดุไม่ได้ ของที่เก็บใน EWM ห้ามใส่ 1 [@help-afafc0f8] |
| Stock determ. group | `MARC-EPRIO` | ใช้คู่กับกฎเลือกสต็อก เช่น ให้หยิบของเราเองก่อน หรือให้หยิบของฝากขายของผู้ขาย (consignment) ก่อน |
| Profit Center | `MARC-PRCTR` | บอกว่าสต็อกและการรับจ่ายใน plant นี้เป็นของศูนย์กำไรใด |

### Neg. stocks in plant

ปกติให้ปล่อยว่าง เปิดเฉพาะวัสดุที่ระบบตัดสต็อกให้เองตอนยืนยันการผลิต (backflush) ซึ่งสายผลิตมักใช้ของก่อนที่คลังจะลงรับ และต้องมีคนตามแก้ยอดติดลบทุกวัน ถ้ายอดติดลบค้างข้ามสิ้นเดือน มูลค่าสต็อกจะผิด ส่วน moving average (ราคาเฉลี่ยที่ระบบคำนวณใหม่ทุกครั้งที่รับของ) จะเพี้ยนเมื่อของเข้ามาในราคาใหม่

สต็อกติดลบเกิดเมื่อบันทึกเบิกก่อนบันทึกรับ เอกสาร SAP ยกตัวอย่างว่า ของเข้ามา 1,000 ชิ้นแต่ยังไม่ได้บันทึก แล้วมีคนเบิก 100 ชิ้น ยอดในระบบจึงเป็น -100 ทั้งที่ของจริงเหลือ 900 เมื่อบันทึกรับแล้วยอดจะกลับมาตรงกันที่ 900 [@help-3657b953]

ต้องเปิดให้ครบสามที่ คือ valuation area, storage location (สองที่นี้ตั้งใน customizing ที่ `OMJ1`) และช่องนี้ใน material master ถ้าขาดที่ใดที่หนึ่งจะเบิกเกินยอดไม่ได้และเจอ `M7 021` "Deficit of ..." ส่วน special stock เช่น consignment หรือ project stock ระบบดูแค่ customizing ไม่ดูช่องนี้ [@help-3657b953]

### Serial no. profile และ Profit Center

เมื่อใส่ Serial no. profile แล้ว ระบบจะถามเลข serial รายชิ้นในขั้นตอนที่ profile กำหนดไว้ วิธีกำหนด profile อยู่ในบทที่ 21 ก่อนกรอกให้รู้ข้อห้ามเหล่านี้ [@ds-m3]

- Base Unit ต้องเป็นหน่วยที่นับเต็มชิ้น ไม่อย่างนั้นเจอ `M3 419` "Serial numbers can be managed only if base unit of measure is discrete" เหล็กที่คุมเป็น KG จึงใช้ serial ไม่ได้
- วัสดุที่ตั้ง backflush ใช้ profile ที่บังคับใส่เลขตอนรับจ่ายของไม่ได้ ระบบขึ้น `M3 896` แต่ profile ที่ไม่บังคับขั้นตอนนี้ยังใส่ได้ [@help-990eb753]
- วัสดุที่ทำ split valuation (รหัสเดียวหลายราคา บทที่ 11) อาจติด `M3 729` "No serial number profile possible if split valuation defined for material" แต่เอกสาร SAP ปัจจุบันเรื่องอะไหล่ซ่อมคืนใช้ serial number คู่กับ valuation type ได้ [@help-41cab653] ถ้าต้องใช้ทั้งสองอย่าง ให้ลองในระบบทดสอบก่อน
- เมื่อวัสดุมีเลข serial เกิดขึ้นแล้ว จะลบ profile ออกไม่ได้ [@help-990eb753]

Profit Center ในแท็บนี้เป็นช่องเดียวกับในแท็บ Sales: General/Plant ค่าต้องมาจากบัญชีบริหาร ถ้าบริษัทใช้ profit center accounting แบบเดิมแล้วปล่อยว่าง รายการบัญชีสต็อกจะไปลงที่ profit center สำรอง (dummy) ถ้าเก็บ profit center ใน General Ledger อย่างเดียว ซึ่งเป็นได้ทั้ง ECC ที่ใช้ new G/L, S/4HANA และ S/4HANA Finance 1605 ช่องนี้ในรายการบัญชีจะว่าง [@help-bb4fd753-1605] ทั้งสองแบบ บัญชีต้องมาตามแก้ตอนสิ้นเดือน

## MMSC ใส่ storage location ทีละหลายแห่ง

ถ้าต้องเปิด storage location ให้วัสดุหลายแห่ง ใช้ `MMSC` เร็วกว่าการ extend ทีละแห่งใน `MM01` [@help-6615c453] เปิด `MMSC` ใส่ Material กับ Plant แล้วกด Enter จะได้จอตารางนี้ แต่ละบรรทัดคือหนึ่งแถวใน `MARD`

```sapgui
caption: MMSC เพิ่ม FG01 กับ SF01 ให้ TG-LOCK-001 ในจอเดียว
tcode: MMSC
title: Enter Storage Locations Collectively
menu: [Material, Edit, Goto, System, Help]
body:
  - rows:
      - [{l: Material, v: TG-LOCK-001, w: 18, ro: true}, {v: Cabinet lock set, w: 40, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
      - [{l: Base Unit of Measure, v: PC, w: 4, ro: true}]
  - table:
      cols: [{h: SLoc, w: 6}, {h: Storage Bin, w: 12}, {h: MRP, w: 5}, {h: Reorder Point, w: 15, r: true}, {h: Fixed lot size, w: 15, r: true}]
      rows:
        - [{v: RM01, n: 1}, B-02-01, "", "", ""]
        - {c: [{v: FG01, n: 2}, C-01-01, {v: "", n: 3}, "", ""], sel: true}
        - {c: [SF01, D-04-02, "", "", ""], sel: true}
        - ["\u00A0", "", "", "", ""]
status: {k: S, t: ""}
notes:
  - "บรรทัดที่มีอยู่แล้วจะขึ้นมาให้เห็น แก้ Storage Bin ได้"
  - "พิมพ์ storage location ใหม่ต่อท้าย กด Enter แล้ว Save"
  - "**MRP** ใส่เมื่อต้องการให้วางแผน storage location นี้แยกจากส่วนอื่นของ plant ใช้คู่กับ Reorder Point และ Fixed lot size"
```

ถ้าพิมพ์รหัสที่มีอยู่แล้ว ระบบขึ้น `M3 250` "Storage location already exists; correct your entry or it will be ignored" [@ds-m3] วัสดุต้องมีข้อมูลระดับ plant อยู่ก่อน เพราะจอนี้เพิ่มแค่แถวใน `MARD` ไม่ได้เปิด view อื่นให้ บันทึกแล้วตรวจผลได้ใน `SE16N` ตาราง `MARD`

### แถวใน MARD เกิดได้สามวิธี

`MMSC` เป็นหนึ่งในสามวิธีที่บทที่ 2 สรุปไว้

1. ใส่ Stor. Location ในจอ Organizational Levels ตอนทำ `MM01`
2. เพิ่มด้วย `MMSC` ตามรูปข้างบน
3. ให้ระบบสร้างเองตอนรับของเข้า storage location นั้นครั้งแรก [@help-cc52bf53]

วิธีที่สามต้องเปิดไว้ใน customizing ทั้งสองระดับ คือระดับ plant ที่ `OMJ8` (`T159L-XLAUT`) และระดับ movement type ที่ `OMB3` ฝั่งรับกับ `OMB2` ฝั่งจ่าย (`T156-XLAUT`) ถ้าเปิดแค่ระดับเดียว ระบบจะไม่สร้างให้และต้องเพิ่ม storage location เองก่อนรับของ [@help-ac63bd53] วิธีนี้ใช้กับสต็อกปกติเท่านั้น ถ้ารับเข้า special stock เช่น สต็อกของใบขาย ระบบไม่สร้างแถวให้ [@help-f362bd53]

::: tip ควรเปิดให้ระบบสร้างเองหรือไม่
ข้อดีคือหน้างานรับของได้ไม่ติด ข้อเสียคือพิมพ์รหัส storage location ผิดก็ผ่านเหมือนกัน แล้ววัสดุตัวเดียวจะมีแถว `MARD` เกินมาหลายแห่ง แนะนำให้เปิดเฉพาะการรับจากการผลิตและการโอน ส่วนการรับจาก PO ให้ใช้ค่าใน PO หรือค่าเริ่มต้นจากช่อง Storage loc. for EP ใน MRP 2 (`MARC-LGFSB`)
:::

## Warehouse Management 1 และ 2

ถ้าคลังของคุณไม่ได้ใช้ WM ให้ข้ามหัวข้อนี้ WM คือส่วนของ SAP ที่คุมของละเอียดถึงราย bin คลังหนึ่งแห่งมีเลข warehouse number และแบ่งเป็นโซนเรียกว่า storage type สอง view นี้มีผลเฉพาะ storage location ที่ผูกกับ warehouse number ไว้ [@help-a914c453] ตอนเปิดต้องใส่ Warehouse No. ใน Organizational Levels ถ้าใส่ Storage Type ด้วยจะกรอกค่าของโซนนั้นได้ [@help-1a15c453]

บริษัทตัวอย่างของเล่มนี้ไม่ได้เปิด WM รูปต่อไปสมมติว่าคลังบางนา plant 1100 ใช้ warehouse number `110` มีชั้นวางสูงเป็น storage type `001` และโซนหยิบเป็น storage type `005`

```sapgui
caption: WM 1 กำหนดว่าระบบจะหาที่วางและหาของที่จะหยิบจากโซนไหนก่อน
tcode: MM02
title: "Change Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Plant data / stor. 2", Warehouse Mgmt 1, Warehouse Mgmt 2, Quality management]
active: 1
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 40, ro: true}]
      - [{l: Plant, v: "1100", w: 6, ro: true, d: Bangna Distribution Center}]
      - [{l: Warehouse No., v: "110", w: 5, ro: true, d: Bangna warehouse}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, ro: true, d: Piece}, {l: WM unit, v: "", w: 4, f4: true, n: 1}]
      - [{l: Capacity usage, v: "", w: 12}, {l: Unit of issue, v: "", w: 4, f4: true}]
      - [{l: Picking storage type, v: "005", w: 4, f4: true, n: 2}, {l: Proposed UoM frm mat, v: "", w: 3, f4: true}]
  - group: Storage strategies
    rows:
      - [{l: Stock removal, v: PAL, w: 4, f4: true, n: 3}, {l: Stock placement, v: PAL, w: 4, f4: true, n: 4}]
      - [{l: Storage Section Ind., v: "001", w: 4, f4: true, n: 5}, {l: Bulk storage, v: "", w: 4, f4: true}]
      - [{l: Special movement, v: "", w: 3, f4: true}, {cb: false, l: Message to IM}]
      - [{cb: false, l: 2-step picking}, {cb: true, l: Allow addn to stock, n: 6}]
notes:
  - "**WM unit** หน่วยที่ WM ใช้นับ ถ้าว่างระบบใช้ Base Unit เก็บที่ `MLGN-LVSME`"
  - "**Picking storage type** ใช้วางแผนคร่าว ๆ เท่านั้น ไม่ได้บังคับจุดหยิบจริง"
  - "**Stock removal** กลุ่มของวัสดุที่ใช้หาโซนหยิบ เก็บที่ `MLGN-LTKZA`"
  - "**Stock placement** กลุ่มของวัสดุที่ใช้หาโซนวาง เก็บที่ `MLGN-LTKZE`"
  - "**Storage Section Ind.** บอกส่วนของชั้นที่ควรวาง เช่น ของหมุนเร็วไว้ด้านหน้า เก็บที่ `MLGN-LGBKZ`"
  - "**Allow addn to stock** ให้วางเพิ่มใน bin ที่มีของเดิมอยู่ได้ มีผลเมื่อ storage type นั้นอนุญาตด้วย"
```

ช่อง Stock placement กับ Stock removal ใส่เป็นรหัสกลุ่มของวัสดุ ไม่ได้ใส่ชื่อ storage type ตรง ๆ customizing มีตารางค้นหาที่บอกว่ากลุ่มนี้ให้ไล่หา storage type ไหนก่อนหลัง ได้สูงสุด 10 แห่ง [@help-d8eda935] ถ้าในตารางไม่มีบรรทัดของกลุ่มนี้ ระบบจะหาที่วางไม่ได้ตอนสร้าง transfer order (ใบสั่งย้ายของใน WM) แม้ชั้นจะว่างอยู่

```sapgui
caption: WM 2 กำหนดว่าหนึ่งพาเลตวางได้กี่ชิ้น และช่องหยิบประจำอยู่ที่ bin ไหน
tcode: MM02
title: "Change Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Plant data / stor. 2", Warehouse Mgmt 1, Warehouse Mgmt 2, Quality management]
active: 2
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 40, ro: true}]
      - [{l: Warehouse No., v: "110", w: 5, ro: true, d: Bangna warehouse}]
      - [{l: Storage Type, v: "005", w: 5, ro: true, d: Fixed bin picking}]
  - group: Palletization data
    table:
      cols: [{h: LE quantity, w: 14, r: true}, {h: Un, w: 5}, {h: SUT, w: 5}, {h: Description, w: 26}]
      rows:
        - [{v: "10", n: 1}, PC, {v: E1, n: 2}, Euro pallet]
        - ["\u00A0", "", "", ""]
        - ["\u00A0", "", "", ""]
  - group: Storage bin stock
    rows:
      - [{l: Storage Bin, v: P-01-04, w: 11, f4: true, n: 3}, {l: Picking Area, v: "", w: 4, f4: true}]
      - [{l: Maximum bin quantity, v: "20", w: 12, n: 4}, {l: Control quantity, v: "", w: 12}]
      - [{l: Minimum bin quantity, v: "4", w: 12}, {l: Replenishment qty, v: "10", w: 12, n: 5}]
      - [{l: Rounding qty, v: "", w: 12}]
notes:
  - "**LE quantity** จำนวนต่อหนึ่งพาเลตหรือหนึ่งภาชนะ (storage unit) ใส่ได้สามแบบ เก็บที่ `MLGN-LHMG1`"
  - "**SUT** ชนิดของ storage unit ใช้หา bin ที่วางพาเลตชนิดนี้ได้ เก็บที่ `MLGN-LETY1`"
  - "**Storage Bin** ช่องหยิบประจำใน storage type 005 เก็บที่ `MLGT-LGPLA` เป็นคนละช่องกับ Storage Bin ในแท็บ Plant data / stor. 1"
  - "**Maximum bin quantity** จำนวนมากที่สุดที่วางใน bin นี้ได้ เก็บที่ `MLGT-LPMAX`"
  - "**Replenishment qty** จำนวนที่เติมต่อครั้งเมื่อของเหลือต่ำกว่า Minimum bin quantity เก็บที่ `MLGT-NSMNG`"
```

ถ้ารับตู้ 48 ตู้เข้า warehouse 110 โดยใส่ LE quantity ไว้ 10 ระบบจะเสนอ 5 พาเลต คือเต็ม 4 พาเลต และเศษ 8 ตู้อีก 1 พาเลต ถ้าไม่กรอกช่องนี้ คนวางของต้องแบ่งพาเลตเองทุกครั้ง ส่วนที่ช่องหยิบ P-01-04 เมื่อเหลือต่ำกว่า 4 ตู้ ให้รัน `LP21` ระบบจะสร้างรายการเติมครั้งละ 10 ตู้ โดยรวมแล้วไม่เกิน 20 ตู้

::: s4 WM เดิมกับ EWM บน S/4HANA
- เอกสาร S/4HANA เรียก WM เดิมว่า **Stock Room Management** เป็นระบบคลังฉบับย่อสำหรับลูกค้าที่ยังไม่พร้อมย้ายไป EWM ใช้การตั้งค่าเดิมต่อได้ และยังสั่งย้ายของด้วย transfer order เหมือนเดิม [@help-0577b653]
- เอกสาร SAP ระบุว่า Stock Room Management เหมาะกับคลังเล็กหรือคลังที่ไม่ซับซ้อน ส่วน EWM เหมาะกับคลังที่ต้องการความยืดหยุ่นและงานอัตโนมัติ [@help-65c4edc9]
- ฟังก์ชันเดิมของ ERP ที่ยกมาไว้บน S/4HANA ในกลุ่ม compatibility scope มีสิทธิใช้งานแบบจำกัด [@help-99b1ea57] บริษัทที่ใช้ WM เต็มรูปแบบอยู่ควรเช็กสัญญากับ SAP ก่อนวางแผนอัปเกรด
- WM 1, WM 2 และตาราง `MLGN`, `MLGT` ใช้กับ WM เดิมเท่านั้น EWM เก็บข้อมูลวัสดุราย warehouse แยกต่างหาก และมีเครื่องมือย้ายข้อมูลจาก `MLGN`, `MLGT`, `MARA`, `MARC` ไปให้ [@help-d158a5ef] จอ SAP GUI ของ S/4HANA มี view เพิ่มชื่อ WM Execution กับ WM Packaging [@help-0cdab7fd] รายละเอียดของ EWM อยู่ในบทที่ 21
:::

## Quality Management

เปิด view นี้เมื่อต้องตรวจของที่รับเข้ามา หรือเมื่อต้องคุมคุณภาพตั้งแต่ตอนซื้อ จอแบ่งเป็นสองกลุ่ม กลุ่ม General data กำหนดว่าของเข้าแล้วต้องตรวจหรือไม่ กลุ่ม Procurement data กำหนดว่าจะซื้อจากผู้ขายรายนั้นได้หรือไม่ และต้องมีใบรับรองหรือไม่ ตัวอย่างต่อไปสมมติว่า QA ขอเปิดตรวจรับ TG-LOCK-001 เพราะล็อตก่อนกุญแจฝืด

```sapgui
caption: Quality management ของ TG-LOCK-001 กดปุ่ม Insp. setup เพื่อเลือกชนิดการตรวจ
tcode: MM02
title: "Change Material TG-LOCK-001 (Trading goods)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Plant data / stor. 1", "Plant data / stor. 2", Quality management, Accounting 1]
active: 2
body:
  - rows:
      - [{l: Material, v: TG-LOCK-001, w: 18, ro: true}, {v: Cabinet lock set, w: 40, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}]
  - group: General data
    rows:
      - [{l: Base Unit of Measure, v: PC, w: 4, ro: true, d: Piece}, {btn: "Insp. setup"}, {cb: true, l: Inspection setup, n: 1}]
      - [{l: Unit of issue, v: "", w: 4, f4: true}, {cb: false, l: Post to insp. stock, n: 2}]
      - [{l: QM material auth., v: "", w: 7, f4: true, n: 3}, {cb: false, l: Documentation reqd}]
      - [{l: GR processing time, v: "1", w: 4, d: days, n: 4}, {l: Inspection interval, v: "", w: 6, d: days, n: 5}]
      - [{l: Plant-sp.matl status, v: "", w: 3, f4: true}, {l: Valid from, v: "", w: 11}]
  - group: Procurement data
    rows:
      - [{cb: true, l: QM procurement active, n: 6}]
      - [{l: QM Control Key, v: "0001", w: 9, f4: true, n: 7}]
      - [{l: Certificate type, v: "", w: 5, f4: true, n: 8}]
      - [{l: Target QM system, v: "", w: 5, f4: true}]
notes:
  - "**Inspection setup** ช่องนี้ติ๊กเองไม่ได้ ระบบติ๊กให้เมื่อมี inspection type ที่ active แล้ว เก็บที่ `MARC-QMATV`"
  - "**Post to insp. stock** ติ๊กแล้วของที่รับจะเข้า quality inspection โดยไม่ต้องใช้โมดูล QM เก็บที่ `MARC-INSMK`"
  - "**QM material auth.** กลุ่มสิทธิ์ ใช้จำกัดว่าใครแก้ inspection setup ได้ เก็บที่ `MARC-QMATA`"
  - "**GR processing time** จำนวนวันทำงานที่ใช้ตรวจและเก็บเข้าชั้น เป็นช่องเดียวกับใน Purchasing และ MRP 2 เก็บที่ `MARC-WEBAZ`"
  - "**Inspection interval** ต้องตรวจซ้ำทุกกี่วัน ใช้กับวัสดุที่คุม batch เท่านั้น เก็บที่ `MARC-PRFRQ`"
  - "**QM procurement active** ติ๊กเพื่อใช้ QM คุมฝั่งจัดซื้อ มีผลกับทุก plant เก็บที่ `MARA-QMPUR`"
  - "**QM Control Key** กำหนดว่าต้องมีอะไรพร้อมก่อนซื้อ เก็บที่ `MARC-SSQSS`"
  - "**Certificate type** ชนิดใบรับรองที่ต้องได้จากผู้ขาย เก็บที่ `MARC-QZGTP`"
```

View นี้ต้องใส่ plant [@help-1415c453] ความหมายของแต่ละช่องในรูปมาจากเอกสาร QM [@help-af22bd53] สองช่องที่คนสับสนบ่อยคือ Post to insp. stock กับ Inspection setup ทั้งคู่ทำให้ของเข้า quality inspection ได้ แต่วิธีปล่อยของต่างกัน เพราะแบบหลังจะเปิด inspection lot (ใบงานตรวจของ QM) ขึ้นมาด้วย

| เรื่องที่เทียบ | Post to insp. stock | Inspection setup ที่ active |
|---|---|---|
| ใช้โมดูล QM | ไม่ใช้ | ใช้ |
| ของที่รับไปอยู่ที่ | quality inspection | quality inspection ถ้า inspection type นั้นตั้งให้เข้า |
| เปิด inspection lot | ไม่เปิด | เปิดให้เอง |
| ปล่อยของออกมาใช้ด้วย | movement type 321 ใน `MIGO` ซึ่งคนคลังทำเองได้ (บทที่ 17) | usage decision (บันทึกผลตัดสิน) ใน `QA11` |
| เหมาะกับ | บริษัทเล็กที่ QA ตรวจแล้วบอกผลกันเอง | งานที่ต้องเก็บผลตรวจไว้เป็นหลักฐานให้ลูกค้า |

สองแบบนี้ใช้พร้อมกันไม่ได้ เมื่อมี inspection type ที่คุมสต็อก active แล้ว ช่อง Post to insp. stock จะหายไปจาก view [@help-af22bd53]

### Inspection setup

กดปุ่ม Insp. setup กดปุ่ม Insp. type เพื่อเพิ่มชนิดการตรวจ ติ๊ก Active แล้วกด Continue จากนั้น Save วัสดุ ถ้าสำเร็จ ช่อง Inspection setup ใน view จะมีเครื่องหมายติ๊กขึ้นมา วัสดุหนึ่งตัวในหนึ่ง plant มีได้หลาย type แต่ละ type คือหนึ่งแถวใน `QMAT`

```sapgui
caption: เปิด inspection type 01 ตรวจรับจาก PO ให้ TG-LOCK-001
dialog:
  title: "Change Inspection Setup: TG-LOCK-001 Plant 1000"
  body:
    - table:
        cols: [{h: InspType, w: 9}, {h: Short text, w: 34}, {h: Pref. ins. type, w: 15}, {h: Active, w: 7}]
        rows:
          - {c: [{v: "01", n: 1}, Goods receipt insp. for PO, {cb: true, n: 2}, {cb: true, n: 3}], sel: true}
          - ["09", Recurring inspection of batches, {cb: false}, {cb: false}]
    - group: "Detailed information on inspection type 01"
      rows:
        - [{cb: true, l: Post to Insp. Stock, n: 4}, {cb: true, l: Insp. with Task List, n: 5}]
        - [{cb: false, l: Insp. with Mat. Spec.}, {cb: true, l: Automatic Assignment}]
        - [{cb: true, l: Inspect Charcs}, {cb: false, l: 100% Inspection}]
        - [{l: Smpl. Procedure, v: "", w: 9, f4: true}, {l: Inspection %, v: "", w: 4, n: 6}]
        - [{cb: false, l: Skips Allowed}, {cb: false, l: Automatic UD, n: 7}]
        - [{l: Avg. Insp. Duration, v: "1", w: 4, d: days}, {l: Allowed Scrap Share, v: "", w: 6}]
  buttons: [{t: Continue, ok: true}, Insp. type, {t: Cancel, cancel: true}]
notes:
  - "**InspType** 01 คือตรวจตอนรับของจาก PO เก็บที่ `QMAT-ART`"
  - "**Pref. ins. type** ถ้าเหตุการณ์เดียวกัน เช่น รับของจาก PO มีหลาย type ระบบเลือกตัวที่ติ๊กช่องนี้ เก็บที่ `QMAT-APA`"
  - "**Active** ถ้าไม่ติ๊ก ระบบจะไม่ใช้ type นี้ เก็บที่ `QMAT-AKTIV`"
  - "**Post to Insp. Stock** ติ๊กแล้วของเข้า quality inspection เพื่อรอผล ถ้าไม่ติ๊กจะมีการตรวจ แต่ของหยิบใช้ได้ทันที"
  - "**Insp. with Task List** ตรวจตาม inspection plan ที่สร้างใน `QP01`"
  - "**Smpl. Procedure** กับ **Inspection %** ใช้เมื่อตรวจโดยไม่มี inspection plan ถ้ามี plan จำนวนที่สุ่มจะมาจาก plan"
  - "**Automatic UD** ให้ระบบบันทึก usage decision เองเมื่อครบเงื่อนไข ต้องตั้ง job ที่ `QA17` หรือรัน `QA10` ด้วย"
```

ถ้าเลือก Insp. with Task List ให้ QA สร้าง inspection plan (`QP01`) ก่อนเปิด setup เพราะ plan เป็นตัวกำหนดรายการที่ต้องตรวจและจำนวนที่ต้องสุ่ม ถ้ายังไม่มี plan ของวัสดุนี้ ระบบจะเปิด inspection lot ค้างไว้ให้คนมาผูก plan เอง [@help-fa55b853]

การแก้ setup มีผลกับ inspection lot ที่เกิดใหม่เท่านั้น lot ที่เปิดไปแล้วยังใช้ค่าเดิม [@help-fa55b853] ถ้าต้องเปิดให้วัสดุหลายร้อยตัวพร้อมกัน ให้ใช้ `QA08` ซึ่งเลือกตาม plant หรือ material type แล้วเปิดหรือปิดเป็นชุดได้

::: warn เปิดหรือปิด QM ไม่ได้ เพราะยังมีของค้างใน quality inspection
ถ้ายังมีของใน quality inspection ระบบจะไม่ให้เปิด inspection type ที่คุมสต็อกเป็นตัวแรก และไม่ให้ปิดตัวสุดท้าย [@help-e722bd53] ข้อความตอนเปิดคือ `QA 142` "To activate QM, the inspection stock for the material must be empty" ข้อความตอนปิดคือ `QA 148` "To deactivate QM, the inspection stock for the material must be empty" [@ds-qa]

ให้เคลียร์ของออกจาก quality inspection ให้หมดก่อนแล้วค่อยเปิด ถ้าเคลียร์ไม่ได้ โปรแกรมเปลี่ยนเป็นชุดมีตัวเลือก Activate despite insp. stock ซึ่งจะเปิด inspection lot ให้ของที่ค้างอยู่ด้วย โดยใช้ inspection type ที่ตั้งไว้ใน customizing [@help-e722bd53] ก่อนใช้ตัวเลือกนี้ QA ต้องพร้อมตัดสิน lot เหล่านั้น
:::

### QM Control Key กับใบรับรอง

ถ้าแค่ต้องการตรวจของตอนรับ ไม่ต้องติ๊ก QM procurement active เพราะกลุ่ม Procurement data แยกจาก inspection setup จะเปิดอย่างใดอย่างหนึ่งก็ได้

ช่อง QM procurement active มีผลทั้ง client เมื่อติ๊กแล้วทุก plant ต้องมี QM Control Key [@help-af22bd53; @help-bdc70fc9] ถ้ามี plant ไหนยังว่าง ระบบเตือน `M3 831` "Plants exist in which you have not specified a control key" [@ds-m3] ก่อนติ๊กจึงต้องคุยกับทุก plant ที่ใช้วัสดุนี้

QM Control Key หนึ่งตัวคือชุดเงื่อนไขที่ตั้งไว้ใน customizing (`TQ08-QM_PUR`) บอกว่าต้องมีเอกสารข้อกำหนดทางเทคนิค (technical delivery terms) หรือไม่ ต้องมีข้อตกลงคุณภาพกับผู้ขาย (quality assurance agreement) หรือไม่ ผู้ขายต้องได้รับอนุมัติก่อนหรือไม่ ต้องมีใบรับรองหรือไม่ และจะ block invoice เมื่อของไม่ผ่านหรือไม่ [@ds-tq08] ตารางนี้คือผลที่จัดซื้อและคลังจะเจอ

| เงื่อนไขที่เปิดใน control key | สิ่งที่ต้องเตรียม | ผลตอนซื้อหรือรับของ |
|---|---|---|
| Vendor release (อนุมัติผู้ขาย) | quality info record ของวัสดุ ผู้ขาย และ plant (`QI01`, ตาราง `QINF`) | ถ้ายังไม่มี จะเปิด PO กับผู้ขายรายนั้นไม่ได้ หรือได้คำเตือน |
| Certificate (ใบรับรอง) | ใส่ Certificate type ใน view นี้ ถ้าไม่ใส่จะเจอ `M3 869` "Enter a certificate type" | ตอนรับของระบบถามหาใบรับรอง ถ้าไม่มีจะเตือนหรือไม่ให้รับ ตามที่ certificate type ตั้งไว้ |
| Block invoice | ไม่ต้องเตรียมเพิ่ม | invoice ถูกกันไม่ให้จ่ายเงินจนกว่า usage decision จะผ่าน |

## Plant stock และ Storage location stock

สอง view นี้มีไว้ดูยอดอย่างเดียว ระบบเปิดให้เลือกหลังสร้างวัสดุแล้ว Plant stock ต้องใส่ plant ส่วน Storage location stock ต้องใส่ทั้ง plant และ storage location ยอดงวดปัจจุบันกับงวดก่อนอยู่ในจอเดียวกัน และเปลี่ยนได้ทางเดียวคือมีการรับหรือจ่ายของ [@help-979ebe53]

```sapgui
caption: Plant stock ของ RM-STEEL-001 หลังรับ PO 500 KG ในงวด 12/2026
tcode: MM03
title: "Display Material RM-STEEL-001 (Raw materials)"
apptb: [Additional Data, Organizational Levels]
tabs: [Accounting 1, Accounting 2, Costing 1, Plant stock, Stor. loc. stock]
active: 3
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}, {v: Steel sheet 1.2 mm, w: 40, ro: true}]
      - [{l: Plant, v: "1000", w: 6, ro: true, d: Rayong Plant}, {l: Base Unit of Measure, v: KG, w: 4, ro: true}]
  - group: Plant stocks
    table:
      sel: false
      cols: [{h: Stock type, w: 30}, {h: Current period, w: 18, r: true}, {h: Previous period, w: 18, r: true}]
      rows:
        - [{v: Unrestricted, n: 1}, "1,500", "1,000"]
        - [In Quality Insp., "0", "0"]
        - [Restricted-Use Stock, "0", "0"]
        - [Blocked, "0", "0"]
        - [Returns, "0", "0"]
        - [{v: Stock in transfer, n: 2}, "0", "0"]
        - ["In transfer (plant)", "0", "0"]
        - [{v: Stock in transit, n: 3}, "0", "0"]
status: {k: S, t: ""}
notes:
  - "**Unrestricted** ของที่หยิบใช้ได้ เป็นผลรวมของ `MARD-LABST` ทุก storage location ใน plant"
  - "**Stock in transfer** ของที่โอนระหว่าง storage location แบบสองขั้น ออกจากต้นทางแล้วแต่ปลายทางยังไม่รับ เก็บที่ `MARD-UMLME`"
  - "**Stock in transit** ของที่ออกจาก plant ต้นทางตาม stock transport order แล้ว แต่ plant นี้ยังไม่รับ เก็บที่ `MARC-TRAME`"
```

ใช้สอง view นี้เมื่อเปิด `MM03` อยู่แล้วและอยากดูยอดเร็ว ๆ ถ้าต้องการเห็นทุก plant และทุก storage location พร้อมกัน ให้เปิด `MMBE` ซึ่งอยู่ในเมนู Material Master > Other > Stock overview ด้วย [@help-979ebe53] วิธีอ่าน `MMBE` อยู่ในบทที่ 17

::: dev อ่านข้อมูลคลังของวัสดุหนึ่งตัวด้วย SE16N
| อยากรู้ | ตาราง | เงื่อนไข |
|---|---|---|
| storage location ที่เปิดไว้ทั้งหมดและ bin | `MARD` | ใส่ `MATNR`, `WERKS` แล้วดู `LGPBE` กับ `LVORM` (deletion flag) |
| วัสดุที่ใส่อายุแต่ไม่เปิด batch | `MARA` | `MHDRZ` มากกว่า 0 และ `XCHPF` ว่าง แล้วตรวจ `MARC-XCHPF` ของแต่ละ plant ต่อ |
| วัสดุที่ยอมให้สต็อกติดลบ | `MARC` | `XMCNG` = X |
| วัสดุที่เปิดตรวจตอนรับจาก PO | `QMAT` | `ART` = 01 และ `AKTIV` = X |
| วัสดุที่ยังไม่มีข้อมูล WM ใน warehouse 110 | `MARC` เทียบกับ `MLGN` | เลือกวัสดุใน `MARC` ที่ไม่มีแถว `LGNUM` = 110 ใน `MLGN` |
| วัสดุที่มีสต็อกแต่ยังไม่มีกลุ่มนับ | `MARC` กับ `MARD` | `ABCIN` ว่าง และ `LABST` มากกว่า 0 |

บน S/4HANA ยังอ่านยอดจาก `MARD` ได้ แต่ห้ามเขียนลงตารางตรง เพราะยอดคำนวณมาจาก `MATDOC` (บทที่ 17 และ 22)
:::

## จุดที่พลาดบ่อย

| อาการ | สาเหตุใน view กลุ่มนี้ | แก้ที่ |
|---|---|---|
| รับของแล้วขึ้น `M7 503` "No storage location data for ..." | วัสดุยังไม่มีแถว `MARD` ของ storage location นั้น และ `OMJ8` หรือ `OMB3` ไม่ได้เปิดให้ระบบสร้างเอง | เพิ่ม storage location ด้วย `MMSC` |
| รับของแล้วยอดไม่ขึ้นใน unrestricted | มี inspection type ที่ active หรือติ๊ก Post to insp. stock ของจึงอยู่ใน quality inspection | ดูยอดใน `MMBE` ถ้ามี inspection lot ให้ QA หา lot ใน `QA32` แล้วตัดสินที่ `QA11` (บทที่ 21) ถ้าไม่มีให้ใช้ 321 ใน `MIGO` ตามบทที่ 17 |
| รับของใกล้หมดอายุได้โดยไม่มีคำเตือน | Min. Rem. Shelf Life ว่าง หรือไม่ได้เปิดการตรวจที่ plant หรือ movement type | ช่อง Min. Rem. Shelf Life ในแท็บ Plant data / stor. 1 และ `OMJ5` |
| แก้อายุที่ plant เดียว แต่ plant อื่นเปลี่ยนตาม | `MARA-MHDRZ` กับ `MARA-MHDHB` ใช้ร่วมกันทุก plant | ตกลงค่าเดียวกันทั้งบริษัท หรือใส่ค่าเฉพาะใน PO |
| สร้าง transfer order แล้วระบบหาที่วางไม่เจอ | Stock placement ว่าง หรือกลุ่มนั้นไม่มีในตารางค้นหา | แท็บ Warehouse Mgmt 1 และ customizing ของ WM |
| เปิด WM view แล้วระบบขึ้น `M3 361` "Warehouse no. & not maintained for material &" | ยังไม่เคยสร้างข้อมูลของ warehouse นี้ | `MM01` เลือก WM view แล้วใส่ Warehouse No. |
| สต็อกกล่องถูกตัดเกินไป 25 เท่า | คนเบิกไม่เห็นว่า Unit of issue เปลี่ยนเป็น PAK | กลับรายการเบิกแล้วเบิกใหม่ แจ้งหน้างาน หรือลบ Unit of issue ออก |
