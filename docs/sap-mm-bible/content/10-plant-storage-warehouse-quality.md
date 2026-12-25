# Plant Data/Storage, Warehouse Management และ Quality Management

สาม view กลุ่มนี้ตอบคำถามของคนคลังสามข้อ ของต้องเก็บแบบไหน วางไว้ตรงไหน และรับเข้ามาแล้วหยิบใช้ได้เลยหรือต้องรอตรวจ คนตอบคือคลังกับ QA ไม่ใช่จัดซื้อ แต่ในหลายบริษัทคนสร้างวัสดุกรอกแทนโดยไม่ถาม ผลคือของหมดอายุค้างชั้น หรือของเข้าไปติดอยู่ใน quality inspection โดยไม่มีใครรู้ว่าเพราะอะไร

บทนี้ไล่ทุกช่องที่มีผลจริงบน General Plant Data / Storage 1 และ 2, Warehouse Management 1 และ 2, Quality Management แล้วปิดด้วยสอง view ที่ดูได้อย่างเดียวคือ Plant stock กับ Storage location stock ส่วนตัวเลขน้ำหนัก ช่อง bin เลข warehouse และรหัส customizing ในรูปเป็นค่าสมมติของบริษัทตัวอย่าง

## ช่องบนจอเดียวกันอยู่คนละระดับ

ก่อนแก้อะไรใน view กลุ่มคลัง ให้รู้ก่อนว่าช่องนั้นเก็บที่ตารางไหน เพราะช่องที่อยู่ติดกันบนจออาจมีผลไกลไม่เท่ากัน ช่องที่เก็บใน `MARA` มีผลกับทุก plant แม้คุณเปิดจอด้วย plant 1000 อยู่ก็ตาม

```flow
caption: view หนึ่งเขียนได้หลายตาราง ฟิลด์ฝั่ง MARA เปลี่ยนครั้งเดียวมีผลทุก plant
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
| `QMAT` | เฉพาะ inspection type นั้นใน plant นั้น | Plant แล้วกดปุ่ม Insp. setup |

View Storage เปิดได้โดยไม่ใส่ storage location เพราะข้อมูลไม่ได้ผูกกับ storage location ทุกช่อง จอจะแสดงมากหรือน้อยตามที่ใส่ [@help-1715c453] ถ้าหา Storage Bin ไม่เจอ แปลว่ายังไม่ได้ใส่ Stor. Location ให้กดปุ่ม Organizational Levels แล้วใส่เพิ่ม

## Plant data / stor. 1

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
  - "หน่วยที่คลังเบิก ใส่เมื่อไม่ตรงกับ Base Unit เท่านั้น `MARC-AUSME`"
  - "ช่องวางของ เป็นข้อความอิสระ 10 ตัวอักษร `MARD-LGPBE`"
  - "เงื่อนไขการเก็บ เช่น กันชื้น กันไฟ เก็บที่ `MARA-RAUBE` มีผลทุก plant"
  - "กลุ่มความถี่ในการนับ A ถึง D สำหรับ cycle counting `MARC-ABCIN`"
  - "ติ๊กแล้วโปรแกรมวิเคราะห์ ABC จะไม่เปลี่ยนกลุ่มให้เอง `MARC-CCFIX`"
  - "เปิดแล้วทุกการเคลื่อนไหวต้องระบุ batch ถอยกลับยากมาก"
  - "สองช่องนี้คุมการรับของที่มีวันหมดอายุ อธิบายพร้อมตัวเลขด้านล่าง"
```

| ช่อง | เก็บที่ | มีผลกับอะไร | เจ้าของ |
|---|---|---|---|
| Unit of issue | `MARC-AUSME` | หน่วยที่เสนอให้ตอนเบิกและทำ reservation ว่างไว้คือใช้ Base Unit | คลัง |
| Storage Bin | `MARD-LGPBE` | พิมพ์บนใบรับ ใบเบิก และรายการนับ ระบบไม่ตรวจว่าช่องนั้นมีจริง | คลัง |
| Picking area | `MARD-LWMKB` | จัดกลุ่มงานหยิบใน Lean WM | คลัง |
| Temp. conditions, Storage conditions | `MARA-TEMPB`, `MARA-RAUBE` | ข้อมูลให้คนอ่านและใช้คัดรายงาน ค่าที่เลือกได้มาจาก customizing | คลัง, จป. |
| Container reqmts | `MARA-BEHVO` | ภาชนะที่ต้องใช้เก็บหรือขนส่ง | คลัง |
| Haz. material number | `MARA-STOFF` | ผูกกับทะเบียนสารอันตราย ใช้ตรวจตอน WM เลือกที่วาง | จป. |
| CC phys. inv. ind., CC fixed | `MARC-ABCIN`, `MARC-CCFIX` | รอบการนับในปี | คลัง, บัญชี |
| Number of GR slips | `MARA-WESCH` | จำนวนของต่อใบรับหนึ่งใบ เช่น ใส่ 100 แล้วรับ 500 ระบบพิมพ์ 5 ใบ ว่างไว้พิมพ์ใบเดียว [@help-1861bd53] | คลัง |
| Label type, Label form | `MARA-ETIAR`, `MARA-ETIFO` | แบบสติกเกอร์ที่พิมพ์ตอนรับของ | คลัง |
| Batch management | `MARC-XCHPF` หรือ `MARA-XCHPF` | คุมสต็อกแยกตาม batch อยู่ระดับไหนขึ้นกับ batch level ที่ตั้งไว้ (บทที่ 21) | QA, ผลิต |
| Appr.batch rec. req. | `MARA-XGCHP` | บังคับให้มี batch record ที่อนุมัติแล้วก่อนใช้ พบในงานยาและอาหาร | QA |
| Max. storage period, Time unit | `MARC-MAXLZ`, `MARC-LZEIH` | ข้อมูลประกอบเท่านั้น ไม่มี function ใดนำไปคุม [@help-bdc70fc9] | คลัง |

### Unit of issue ใช้เมื่อไร

SAP ให้ใส่ช่องนี้เฉพาะเมื่อหน่วยที่จ่ายออกจากคลังต่างจาก Base Unit และให้คุยกับแผนกอื่นก่อน เพราะค่านี้หลายแผนกใช้ร่วมกัน [@help-1715c453]

ตัวอย่าง PK-CARTON-001 คุมสต็อกเป็น PC แต่กล่องมัดมาเป็นแพ็ก แพ็กละ 25 ใบ และคลังจ่ายเป็นแพ็กเสมอ ให้เพิ่มหน่วย PAK ใน Additional Data (1 PAK = 25 PC) แล้วใส่ Unit of issue เป็น `PAK` คนเบิกพิมพ์ 4 ระบบอ่านเป็น 4 PAK แล้วตัดสต็อก 100 PC ถ้าไม่ได้เพิ่มอัตราแปลงไว้ก่อน ระบบไม่รับหน่วยนั้น

ระวังช่วงเปลี่ยน คนที่เคยเบิกเป็นใบจะพิมพ์ 100 โดยไม่มองช่องหน่วย กลายเป็น 100 PAK เท่ากับ 2,500 ใบ ถ้าสต็อกพอระบบก็ปล่อยผ่าน เปลี่ยนค่านี้เมื่อไรต้องบอกหน้างานทุกคน และวัสดุที่อยู่ใน BOM หรือใช้เป็น PRT แล้วจะเปลี่ยนไม่ได้ ระบบขึ้น `M3 214` "The unit of issue cannot be changed because the material is used in a BOM" หรือ `M3 202` [@ds-m3]

### Storage Bin เป็นแค่ป้ายบอกทาง

`MARD-LGPBE` เป็นข้อความ 10 ตัวอักษร หนึ่งวัสดุต่อหนึ่ง storage location มีได้ค่าเดียว ระบบไม่รู้ว่าในช่อง A-01-03 มีของกี่กิโล และไม่ห้ามใส่วัสดุสิบตัวใน bin เดียวกัน ถ้าต้องการให้ระบบรู้จำนวนรายช่อง ต้องเปิด warehouse management ซึ่งใช้ bin คนละชุดกับช่องนี้

ถึงอย่างนั้นก็ควรกรอกให้ครบสำหรับคลังที่ไม่มี WM เพราะช่องนี้ออกบนเอกสารนับและใบเบิก แล้วใช้เรียงลำดับเดินหยิบได้ ตั้งรูปแบบให้คงที่ เช่น แถว-ชั้น-ช่อง ใส่เลขศูนย์นำให้เท่ากันทุกตัว ไม่อย่างนั้น A-10 จะเรียงก่อน A-2

### CC phys. inv. ind. กำหนดว่าจะนับปีละกี่รอบ

Cycle counting คือการทยอยนับทั้งปีแทนการปิดคลังนับครั้งเดียว ของที่หมุนเร็วนับถี่ ของที่หมุนช้านับห่าง ระบบคิดวันนับครั้งถัดไปจากวันนับล่าสุดของสต็อก unrestricted บวกช่วงห่างที่ตั้งไว้ใน customizing [@help-7861bd53] ค่าที่ตั้งเก็บใน `T159C` ราย plant ได้แก่จำนวนครั้งต่อปี ช่วงห่างเป็นวันทำงาน และวันผ่อนผัน [@ds-t159c]

| ขั้น | ทำที่ไหน |
|---|---|
| จัดกลุ่ม A ถึง D จากยอดใช้หรือความต้องการ แล้วให้ระบบเขียนลง material master | `MIBC` |
| ล็อกตัวที่บัญชีบังคับกลุ่มไว้เองไม่ให้ระบบเปลี่ยน | ติ๊ก CC fixed |
| สร้างเอกสารนับของตัวที่ถึงรอบ ผ่าน batch input session | `MICN` |

วัสดุที่ช่องนี้ว่างจะไม่ถูก `MICN` หยิบขึ้นมาเลย ก่อนปิดปีให้ไล่หาวัสดุที่มีสต็อกแต่ช่องนี้ว่าง ไม่เช่นนั้นจะมีของที่ไม่ได้นับทั้งปี ขั้นตอนนับจริงอยู่ในบทที่ 17

### Batch management เปิดง่าย ปิดยาก

เมื่อเปิด ระบบแยกสต็อกเป็นราย batch และทุกการเคลื่อนไหวต้องบอกเลข batch ถ้าไม่ใส่จะเจอ `M7 041` "Enter a batch" [@ds-m7] ค่านี้เปลี่ยนได้เฉพาะตอนที่ไม่มีสต็อก ทั้งงวดปัจจุบันและงวดก่อน [@help-3362168215] ถ้ายังมี ระบบขึ้น `M3 530` "Batch management requirement cannot be changed; choose "Display errors"" [@ds-m3] ปุ่ม Display errors จะบอกว่าติดที่ plant ไหน

::: warn วัสดุที่ใช้ไปแล้วสองปีเพิ่งอยากเปิด batch
ต้องตัดสต็อกให้เป็นศูนย์ในทุก storage location ของทุก plant ที่ batch level ครอบคลุม ทั้งงวดนี้และงวดก่อน ทำได้สองทาง ตัดออกด้วยวันที่ของงวดก่อนขณะที่ยังลงย้อนได้ ยอดสองงวดจะเป็นศูนย์พร้อมกัน [@help-3362168215] หรือตัดออกในงวดนี้ให้หมด แล้วรอเลื่อนงวดด้วย `MMPV` หนึ่งครั้งโดยห้ามรับเข้าระหว่างรอ ขั้นตอนเต็มอยู่ในบทที่ 13 ถ้าสต็อกเป็นศูนย์ไม่ได้ ทางที่ใช้กันคือสร้างรหัสใหม่ที่เปิด batch ตั้งแต่แรก แล้วโอนสต็อกข้ามรหัสด้วย movement type 309
:::

## Shelf life data พร้อมตัวเลขจริง

กลุ่มนี้มีสองช่องที่ทำงานจริงคือ Total shelf life กับ Min. Rem. Shelf Life ใช้ NV-GLOVE-001 ถุงมือนิรภัยเป็นตัวอย่าง สมมติผู้ผลิตรับประกันเนื้อยาง 720 วันหลังผลิต และคลังไม่ยอมรับของที่เหลืออายุน้อยกว่า 180 วัน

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
  - "อายุคงเหลือขั้นต่ำตอนรับของ `MARA-MHDRZ` ถ้ารายการ PO มีค่าอยู่ ตอนรับเทียบกับค่าใน PO"
  - "อายุทั้งหมดนับจากวันผลิต `MARA-MHDHB` ใส่แล้วคนรับของพิมพ์วันผลิต ระบบคิดวันหมดอายุให้"
  - "หน่วยของสองช่องบน เลือกวัน สัปดาห์ เดือน หรือปี ในตาราง `MARA-IPRKZ` เก็บเป็นว่าง, 1, 2, 3"
  - "ใช้เมื่อหน่วยไม่ใช่วัน ว่างไม่ปัด, - ปัดไปวันแรก, + ปัดไปวันสุดท้ายของสัปดาห์ เดือน หรือปีนั้น `MARA-RDMHD`"
  - "ร้อยละของอายุขั้นต่ำที่ต้องเหลือ เมื่อคลังกลางส่งต่อไป plant อื่น `MARA-MHDLP`"
```

รหัสหน่วยกับกฎการปัดมาจากค่าที่กำหนดไว้ใน dictionary [@ds-dattp; @ds-rdmhd] ส่วน Storage percentage ใช้กับการส่งจากคลังกลางไปสาขา [@help-6ca48c11] ถ้าไม่มีงานแบบนั้นให้ปล่อยว่าง

สองช่องแรกเก็บที่ `MARA` ทั้งคู่ แก้ที่ plant 1000 แล้ว plant 1100 เปลี่ยนตามทันที ระบบตรวจอายุตอนรับของก็ต่อเมื่อครบสองเงื่อนไข มีค่า Min. Rem. Shelf Life ใน material master หรือใน PO และ customizing เปิดการตรวจไว้ทั้งระดับ plant และ movement type [@help-c163bd53] ดูการเปิดได้ที่ `OMJ5`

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

คนรับของพิมพ์วันผลิต 10.03.2025 ระบบบวก 720 วันได้วันหมดอายุหรือ SLED (shelf life expiration date) 28.02.2027 วันที่รับคือ 15.12.2026 จึงเหลือ 75 วัน น้อยกว่า 180 อยู่ 105 วัน ข้อความที่ขึ้นคือ `12 007` "Shortfall of 105 days against remaining shelf life in current item" [@ds-12] จะเป็นคำเตือนที่กด Enter ผ่านได้ หรือเป็น error ที่รับไม่ได้ ขึ้นกับ customizing [@help-c463bd53]

| กรณี | คนรับของต้องพิมพ์อะไร |
|---|---|
| มีทั้ง Total และ Min. Rem. | วันผลิต ระบบคิด SLED ให้ [@help-c163bd53] |
| มีแค่ Min. Rem. | SLED จากข้างกล่อง [@help-c163bd53] |
| มีแค่ Total ไม่มี Min. Rem. | ไม่เกิดการตรวจ เพราะไม่มีเกณฑ์ให้เทียบ |

ค่าขั้นต่ำต้องไม่มากกว่าอายุทั้งหมด ไม่อย่างนั้นติด `M3 764` "Minimum remaining shelf life exceeds total shelf life" ตั้งแต่ตอนบันทึก [@ds-m3]

::: warn ไม่เปิด batch แล้วระบบจำวันหมดอายุไม่ได้
วัสดุที่ไม่ได้คุม batch ระบบจดวันหมดอายุไว้ใน material document ของใบรับเท่านั้น [@help-c463bd53] สต็อกรวมเป็นยอดเดียว ถามไม่ได้ว่าของในคลังตอนนี้หมดอายุเมื่อไร รายการของใกล้หมดอายุ (`MB5M`) และการหยิบแบบหมดอายุก่อนออกก่อน ต้องมี batch ทั้งคู่ [@help-c763bd53] ถ้าธุรกิจต้องการ FEFO จริง ให้เปิด Batch management ตั้งแต่วันสร้างวัสดุ
:::

## Plant data / stor. 2

```sapgui
caption: น้ำหนัก สต็อกติดลบ serial number และ profit center อยู่ด้วยกันในแท็บนี้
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
  - "น้ำหนักต่อ 1 Base Unit เป็นช่องเดียวกับใน Basic data 1 (`MARA-BRGEW`) แก้ที่ไหนก็เปลี่ยนที่เดียวกัน"
  - "อนุญาตให้ unrestricted ติดลบ `MARC-XMCNG` ปกติปล่อยว่าง"
  - "ใส่เมื่อคุมของรายชิ้น `MARC-SERNP`"
  - "ศูนย์กำไรที่จะไปอยู่บนรายการบัญชีสต็อก `MARC-PRCTR` เลขนี้เป็นตัวอย่าง"
```

| ช่อง | เก็บที่ | ใช้ทำอะไร |
|---|---|---|
| Gross Weight, Net Weight, Weight unit | `MARA-BRGEW`, `MARA-NTGEW`, `MARA-GEWEI` | คิดน้ำหนัก delivery ค่าขนส่ง และน้ำหนักที่ bin รับได้ใน WM |
| Volume, Volume unit | `MARA-VOLUM`, `MARA-VOLEH` | คิดจำนวนรถและพื้นที่วาง |
| Neg. stocks in plant | `MARC-XMCNG` | ให้เบิกก่อนบันทึกรับได้ |
| Log. handling group | `MARC-LOGGR` | จัดกลุ่มเพื่อคิดภาระงานยกขนใน WM |
| Serial no. profile | `MARC-SERNP` | กำหนดว่าขั้นตอนไหนต้องใส่ serial number |
| SerializLevel | `MARA-SERLV` | ว่างไว้คือเลข serial ไม่ซ้ำภายในวัสดุเดียวกัน ใส่ 1 คือให้เลขอุปกรณ์ตรงกับเลข serial เลขจึงซ้ำข้ามวัสดุไม่ได้ ของที่เก็บใน EWM ห้ามใส่ 1 [@help-afafc0f8] |
| Stock determ. group | `MARC-EPRIO` | ใช้คู่กับกฎเลือกสต็อก เช่น ให้หยิบของตัวเองก่อนหรือ consignment ก่อน |
| Profit Center | `MARC-PRCTR` | ระบุหน่วยกำไรของสต็อกและการเคลื่อนไหวใน plant นี้ |

### Neg. stocks in plant

สต็อกติดลบแปลว่าบันทึกเบิกก่อนบันทึกรับ ของจริงอยู่ในคลังแต่เอกสารยังมาไม่ถึง เอกสาร SAP ยกตัวอย่างไว้ชัด ของเข้า 1,000 ชิ้นยังไม่ได้บันทึก มีคนเบิก 100 ชิ้น ยอดในระบบเป็น -100 ทั้งที่ของจริงเหลือ 900 พอบันทึกรับตอนเย็นยอดกลับมาตรงกันที่ 900 [@help-3657b953]

การเปิดต้องครบสามชั้น คือ valuation area, storage location (สองอย่างนี้ตั้งใน customizing ที่ `OMJ1`) และเครื่องหมายนี้ใน material master ส่วน special stock เช่น consignment หรือ project stock ไม่ดูเครื่องหมายในวัสดุ ดูแค่ customizing [@help-3657b953] ขาดชั้นใดชั้นหนึ่งก็เบิกเกินไม่ได้ และเจอ `M7 021` "Deficit of ..." ตามปกติ

ค่าตั้งต้นที่ปลอดภัยคือปล่อยว่าง เปิดเฉพาะวัสดุที่ตัดสต็อกอัตโนมัติด้วย backflush และงานเดินเร็วกว่าคนรับของ แล้วมีคนไล่ยอดติดลบทุกวัน ยอดติดลบที่ข้ามสิ้นเดือนทำให้มูลค่าสต็อกผิด และทำให้ราคา moving average เพี้ยนเมื่อของเข้ามาในราคาใหม่

### Serial no. profile และ Profit Center

ใส่ profile ให้วัสดุแล้วขั้นตอนที่ profile กำหนดจะถามเลขรายชิ้น วิธีกำหนด profile อยู่ในบทที่ 21 ที่ต้องรู้ตั้งแต่ตอนกรอกคือข้อห้ามจากข้อความจริงใน class M3 [@ds-m3]

- Base Unit ต้องเป็นหน่วยนับเต็มชิ้น ไม่อย่างนั้นเจอ `M3 419` "Serial numbers can be managed only if base unit of measure is discrete" เหล็กที่คุมเป็น KG จึงใช้ serial ไม่ได้
- ถ้าตั้ง backflush ใช้ profile ที่บังคับใส่เลขตอนรับจ่ายของไม่ได้ `M3 896` profile ที่ไม่บังคับขั้นตอนนี้ยังใส่ได้ [@help-990eb753]
- `M3 729` "No serial number profile possible if split valuation defined for material" มีอยู่ในระบบ แต่เอกสารปัจจุบันเรื่องอะไหล่ซ่อมคืนใช้ serial number คู่กับ valuation type ได้ [@help-41cab653] ถ้าต้องใช้ทั้งสองอย่าง ให้ลองในระบบทดสอบก่อนรับปากหน้างาน

เมื่อมี serial number เกิดแล้วจะลบ profile ออกจากวัสดุไม่ได้ [@help-990eb753]

Profit Center ในแท็บนี้กับในแท็บ Sales: General/Plant คือช่องเดียวกัน ถ้าบริษัทใช้ profit center accounting แล้วปล่อยว่าง รายการบัญชีสต็อกจะไม่มีเจ้าของ และไปโผล่ใน profit center สำรองตอนสิ้นเดือน เจ้าของช่องนี้คือบัญชีบริหาร ไม่ใช่คลัง

## MMSC ใส่ storage location ทีละหลายแห่ง

แถวใน `MARD` เกิดได้สองทาง ทางแรกเกิดเองตอนรับของครั้งแรก ถ้า customizing เปิดให้สร้างอัตโนมัติ (`OMJ8`) ทางที่สองคือสร้างเอง และถ้ามีหลายแห่ง `MMSC` เร็วกว่าการ extend ทีละแห่งใน `MM01` มาก [@help-cc52bf53; @help-6615c453]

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
  - "แถวที่มีอยู่แล้วขึ้นมาให้เห็น แก้ bin ได้ แต่พิมพ์ซ้ำไม่ได้"
  - "พิมพ์ storage location ใหม่ต่อท้าย กด Enter แล้ว Save"
  - "ใส่เมื่อต้องการให้ storage location นี้วางแผนแยก ใช้คู่กับ Reorder Point และ Fixed lot size"
```

ถ้าพิมพ์รหัสที่มีอยู่แล้ว ระบบขึ้น `M3 250` "Storage location already exists; correct your entry or it will be ignored" [@ds-m3] ก่อนใช้ `MMSC` วัสดุต้องมีข้อมูลระดับ plant อยู่แล้ว เพราะจอนี้เพิ่มแค่แถวใน `MARD` ไม่ได้เปิด view อื่นให้

::: tip เปิดสร้าง storage location อัตโนมัติดีไหม
เปิดแล้วหน้างานรับของไม่ติด แต่พิมพ์รหัส storage location ผิดก็ผ่านเหมือนกัน แล้ววัสดุหนึ่งตัวจะมีแถว `MARD` กระจายไปทั่ว ทางที่สมดุลคือเปิดให้การรับจากการผลิตและการโอน ส่วนการรับจาก PO ให้ใช้ค่าใน PO หรือค่าเริ่มต้นจาก `MARC-LGFSB` ใน MRP 2
:::

## Warehouse Management 1 และ 2

สอง view นี้มีผลเฉพาะ storage location ที่ผูกกับ warehouse number ในระบบ WM เท่านั้น [@help-a914c453] ข้อมูลเก็บที่ระดับ warehouse number และจะลงลึกถึง storage type ก็ได้ อย่างน้อยต้องใส่ Warehouse No. ใน Organizational Levels [@help-1a15c453] บริษัทตัวอย่างของเล่มนี้ไม่ได้เปิด WM รูปต่อไปสมมติว่าคลังบางนา plant 1100 ใช้ warehouse number `110` มีชั้นวางสูงเป็น storage type `001` และช่องหยิบเป็น `005`

```sapgui
caption: WM 1 บอกระบบว่าจะหาที่วางและหาของหยิบจากโซนไหนก่อน
tcode: MM02
title: "Change Material FG-CABINET-001 (Finished products)"
apptb: [Additional Data, Organizational Levels, Check Screen Data]
tabs: ["Plant data / stor. 2", Warehouse Mgmt 1, Warehouse Mgmt 2, Quality management]
active: 1
body:
  - rows:
      - [{l: Material, v: FG-CABINET-001, w: 18, ro: true}, {v: Steel cabinet 2 doors, w: 40, ro: true}]
      - [{l: Plant, v: "1100", w: 6, ro: true, d: Bangna DC}]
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
  - "หน่วยที่ WM ใช้นับ ถ้าว่างใช้ Base Unit `MLGN-LVSME`"
  - "ใช้ในการวางแผนหยาบเท่านั้น ไม่ได้บังคับจุดหยิบจริง"
  - "กลุ่มของวัสดุสำหรับหาโซนหยิบ `MLGN-LTKZA`"
  - "กลุ่มของวัสดุสำหรับหาโซนวาง `MLGN-LTKZE`"
  - "ส่วนของชั้นวาง เช่น ของหมุนเร็วไว้หน้า `MLGN-LGBKZ`"
  - "ให้วางเพิ่มใน bin ที่มีของเดิมอยู่ได้ จะมีผลก็ต่อเมื่อ storage type อนุญาตด้วย"
```

Stock placement กับ Stock removal เป็นรหัสกลุ่ม ไม่ใช่ชื่อ storage type ตารางค้นหาใน customizing แปลรหัสกลุ่มเป็นลำดับของ storage type สูงสุด 10 แห่ง ระบบไล่หาที่ว่างตามลำดับนั้น [@help-d8eda935] ถ้าตารางค้นหาไม่มีบรรทัดของกลุ่มนี้ การสร้าง transfer order จะหาที่วางไม่ได้ แม้ชั้นจะว่างทั้งแถว

```sapgui
caption: WM 2 บอกว่าหนึ่งพาเลตวางได้กี่ชิ้น และช่องหยิบประจำอยู่ที่ไหน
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
  - "จำนวนต่อหนึ่ง storage unit `MLGN-LHMG1` ใส่ได้สามแบบ"
  - "ชนิดของ storage unit `MLGN-LETY1` ใช้หา bin ที่วางพาเลตชนิดนี้ได้"
  - "ช่องหยิบประจำใน storage type 005 `MLGT-LGPLA` เป็นคนละช่องกับ Storage Bin ในแท็บ Storage 1"
  - "วางได้สูงสุดในช่องนี้ `MLGT-LPMAX`"
  - "จำนวนที่เติมต่อครั้งเมื่อของต่ำกว่าขั้นต่ำ `MLGT-NSMNG`"
```

ดูผลของ LE quantity จากตัวเลข รับตู้ 48 ตู้เข้า warehouse 110 พาเลตละ 10 ระบบเสนอ 5 พาเลต เต็ม 4 พาเลต และเศษ 8 ตู้อีก 1 พาเลต ถ้าไม่กรอกช่องนี้ ระบบไม่รู้จะแบ่งอย่างไร คนวางของต้องแบ่งเองทุกครั้ง ส่วนฝั่งช่องหยิบ เมื่อของใน P-01-04 เหลือต่ำกว่า 4 การเติมของด้วย `LP21` จะดึงมาเพิ่มครั้งละ 10 โดยไม่ให้เกิน 20

::: s4 Classic WM กับ EWM บน S/4HANA
- เอกสาร S/4HANA เรียก WM เดิมว่า **Stock Room Management** อธิบายว่าเป็น WMS ฉบับย่อ มีไว้ให้ลูกค้าที่ยังไม่พร้อมย้ายไป EWM ใช้การตั้งค่าเดิมต่อได้ และยังทำงานด้วย transfer order [@help-0577b653]
- เอกสารอีกฉบับวางตำแหน่งไว้ว่า Stock Room Management เหมาะกับคลังเล็กหรือซับซ้อนน้อย ส่วน EWM ใช้กับคลังที่ต้องการความยืดหยุ่นและงานอัตโนมัติ [@help-65c4edc9]
- ฟังก์ชันเดิมของ ERP ที่ยกขึ้นมาบน S/4HANA ในกลุ่ม compatibility scope มีสิทธิใช้งานแบบจำกัด [@help-99b1ea57] คลังแบบเต็มรูปที่ใช้ WM อยู่จึงควรเช็กสัญญากับ SAP ก่อนวางแผนอัปเกรด
- WM 1 และ WM 2 กับตาราง `MLGN`, `MLGT` ใช้กับ WM เดิม EWM เก็บข้อมูลวัสดุราย warehouse ในที่ของตัวเอง มีเครื่องมือย้ายข้อมูลจาก `MLGN`, `MLGT`, `MARA`, `MARC` ไปให้ [@help-d158a5ef] และจอ SAP GUI ของ S/4HANA มี view เพิ่มชื่อ WM Execution กับ WM Packaging [@help-0cdab7fd] รายละเอียดฝั่ง EWM อยู่ในบทที่ 21
:::

## Quality Management

View นี้มีสองกลุ่ม กลุ่ม General data คุมว่าของเข้าแล้วต้องตรวจหรือไม่ กลุ่ม Procurement data คุมว่าจะซื้อจาก vendor รายนั้นได้หรือไม่ ใบรับรองต้องมีหรือเปล่า ตัวอย่างต่อไปสมมติว่า QA ขอเปิดตรวจรับ TG-LOCK-001 เพราะล็อตก่อนกุญแจฝืด

```sapgui
caption: QM view ของ TG-LOCK-001 ปุ่ม Insp. setup คือประตูไปยังชนิดการตรวจ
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
  - "ติ๊กเองไม่ได้ ระบบติ๊กให้เมื่อมี inspection type ที่ active แล้ว `MARC-QMATV`"
  - "ส่งของเข้า quality inspection โดยไม่ใช้โมดูล QM `MARC-INSMK`"
  - "กลุ่มสิทธิ์ของข้อมูล QM `MARC-QMATA` ใช้จำกัดว่าใครแก้ inspection setup ได้"
  - "วันทำงานที่ใช้ตรวจและเก็บเข้าชั้น เป็นช่องเดียวกับใน Purchasing และ MRP 2 `MARC-WEBAZ`"
  - "ตรวจซ้ำทุกกี่วัน ใช้กับวัสดุที่คุม batch เท่านั้น `MARC-PRFRQ`"
  - "เปิด QM ฝั่งจัดซื้อ `MARA-QMPUR` มีผลกับทุก plant"
  - "กำหนดว่าอะไรต้องพร้อมก่อนซื้อ `MARC-SSQSS`"
  - "ชนิดใบรับรองที่ต้องได้จาก vendor `MARC-QZGTP`"
```

View นี้ต้องมี plant และข้อมูลการตรวจในนี้คือเงื่อนไขที่ทำให้ระบบเปิด inspection lot [@help-1415c453] พฤติกรรมของแต่ละช่องในรูปอ้างตามตารางฟิลด์ในเอกสาร QM [@help-af22bd53] ที่คนสับสนบ่อยมีคู่เดียวคือ Post to insp. stock กับ inspection setup

| | Post to insp. stock | Inspection setup ที่ active |
|---|---|---|
| ใช้โมดูล QM | ไม่ใช้ | ใช้ |
| ของเข้าไปที่ | quality inspection | quality inspection ถ้า inspection type นั้นตั้งให้เข้า |
| เกิด inspection lot | ไม่เกิด | เกิดอัตโนมัติ |
| ปล่อยของด้วย | movement type 321 ใน `MIGO` คนคลังทำเองได้ | usage decision ใน `QA11` เท่านั้น |
| เหมาะกับ | บริษัทเล็กที่ QA ตรวจแล้วบอกปากเปล่า | ต้องเก็บผลตรวจ มีหลักฐานให้ลูกค้า |

เปิดได้ทางเดียว เมื่อ inspection type ที่คุมสต็อก active แล้ว ช่อง Post to insp. stock จะหายไปจาก view [@help-af22bd53]

### Inspection setup

กดปุ่ม Insp. setup แล้วเพิ่ม inspection type ที่ต้องการ วัสดุหนึ่งตัวต่อหนึ่ง plant มีได้หลาย type แต่ละ type คือหนึ่งแถวใน `QMAT`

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
  - "01 คือตรวจตอนรับของจาก PO เก็บที่ `QMAT-ART`"
  - "ถ้า origin เดียวกันมีหลาย type ระบบเลือกตัวที่ติ๊กช่องนี้ `QMAT-APA`"
  - "ไม่ติ๊ก Active เท่ากับไม่มี setup `QMAT-AKTIV`"
  - "ของเข้า quality inspection รอผล ไม่ติ๊กคือตรวจแต่ของใช้ได้ทันที"
  - "ใช้ inspection plan ที่สร้างใน `QP01`"
  - "สองช่องนี้ใช้เฉพาะเมื่อตรวจโดยไม่มี inspection plan ถ้ามี plan ขนาดตัวอย่างมาจาก plan"
  - "ให้ระบบตัดสินแทนคนเมื่อครบเงื่อนไข ต้องตั้ง job ที่ `QA17` หรือรัน `QA10` ด้วย"
```

Inspection plan หนึ่งใบกำหนดทั้งรายการที่ต้องตรวจและจำนวนที่ต้องสุ่มผ่าน sampling procedure ถ้าเลือก Insp. with Task List แต่ไม่มี plan ของวัสดุนี้ lot จะเกิดโดยรอให้คนผูก plan เอง ให้ QA สร้าง plan ก่อนเปิด setup ส่วนช่อง Smpl. Procedure กับ Inspection % ในจอนี้ใช้กับการตรวจที่ไม่มี plan [@help-fa55b853]

การแก้ setup มีผลกับ inspection lot ที่เกิดใหม่เท่านั้น lot ที่เปิดแล้วเดินตามค่าเดิม [@help-fa55b853] ถ้าต้องเปิดให้วัสดุหลายร้อยตัวพร้อมกัน ใช้ `QA08` เลือกตาม plant หรือ material type แล้วเปิดหรือปิดเป็นชุดได้

::: warn เปิดหรือปิด QM ทั้งที่ยังมีของค้างใน quality inspection
ระบบไม่ให้เปิด type ที่คุมสต็อกตัวแรก หรือปิดตัวสุดท้าย ถ้ายังมีของในช่อง quality inspection [@help-e722bd53] ข้อความคือ `QA 142` "To activate QM, the inspection stock for the material must be empty" และ `QA 148` "To deactivate QM, the inspection stock for the material must be empty" [@ds-qa] ทางออกคือเคลียร์ของออกจาก quality inspection ให้หมดก่อน แล้วค่อยเปิด ถ้าเคลียร์ไม่ได้ โปรแกรมเปลี่ยนเป็นชุดมีตัวเลือก Activate despite insp. stock ระบบจะสร้าง inspection lot ให้ของที่ค้างอยู่ด้วย โดยใช้ inspection type ที่ตั้งไว้ใน customizing [@help-e722bd53] QA ต้องพร้อมตัดสิน lot เหล่านั้นทันที
:::

### QM Control Key กับใบรับรอง

`MARA-QMPUR` อยู่ระดับ client เมื่อติ๊กแล้วทุก plant ต้องมี QM Control Key [@help-af22bd53; @help-bdc70fc9] ถ้ามี plant ไหนยังว่าง ระบบเตือนด้วย `M3 831` "Plants exist in which you have not specified a control key" [@ds-m3] ก่อนติ๊กจึงต้องคุยกับทุก plant ไม่ใช่แค่ plant ที่ขอมา

Control key ตั้งใน customizing (`TQ08-QM_PUR`) หนึ่ง key คือชุดเงื่อนไข ได้แก่ ต้องมี technical delivery terms หรือไม่ ต้องมี quality assurance agreement หรือไม่ vendor ต้องได้รับการอนุมัติก่อนหรือไม่ ต้องมีใบรับรองหรือไม่ และจะ block invoice เมื่อของไม่ผ่านหรือไม่ [@ds-tq08] ผลที่จัดซื้อเจอเป็นแบบนี้

| Control key เปิดเงื่อนไข | สิ่งที่ต้องเตรียม | ถ้าไม่มี |
|---|---|---|
| Vendor release | quality info record ของวัสดุ vendor และ plant (`QI01`, ตาราง `QINF`) | เปิด PO กับ vendor รายนั้นไม่ได้ หรือได้คำเตือน |
| Certificate | ใส่ Certificate type ใน view นี้ ไม่ใส่ติด `M3 869` "Enter a certificate type" | ตอนรับของระบบถามหาใบรับรอง แล้วเตือนหรือไม่ให้รับตามที่ certificate type ตั้งไว้ |
| Block invoice | ไม่ต้องเตรียมเพิ่ม | invoice ถูก block จ่ายจนกว่า usage decision จะผ่าน |

อย่าลืมว่ากลุ่ม Procurement data กับ inspection setup เป็นอิสระต่อกัน เปิดอย่างเดียวก็ได้ บริษัทที่แค่อยากตรวจรับของไม่ต้องติ๊ก QM procurement active

## Plant stock และ Storage location stock

สอง view นี้ไม่ได้กรอก ระบบเปิดให้เลือกหลังสร้างวัสดุแล้ว Plant stock ต้องใส่ plant ส่วน Storage location stock ต้องใส่ทั้ง plant และ storage location ยอดงวดปัจจุบันกับงวดก่อนอยู่จอเดียวกัน และแก้ด้วยมือไม่ได้ ยอดเปลี่ยนเมื่อมีการรับจ่ายเท่านั้น [@help-979ebe53]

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
  - "ผลรวมของ `MARD-LABST` ทุก storage location ใน plant"
  - "โอนระหว่าง storage location แบบสองขั้น ออกแล้วยังไม่รับ `MARD-UMLME`"
  - "ของที่ออกจาก plant ต้นทางมาแล้วตาม stock transport order `MARC-TRAME`"
```

ใช้สอง view นี้เมื่อเปิด `MM03` อยู่แล้วอยากดูยอดเร็ว ๆ ถ้าต้องการเห็นทุก plant ทุก storage location พร้อมกัน ให้ไปที่ `MMBE` ซึ่งเรียกได้จากเมนู Material Master > Other > Stock overview [@help-979ebe53] วิธีอ่าน `MMBE` อยู่ในบทที่ 17

::: dev อ่านข้อมูลคลังของวัสดุหนึ่งตัวด้วย SE16N
| อยากรู้ | ตาราง | เงื่อนไข |
|---|---|---|
| storage location ที่เปิดไว้ทั้งหมดและ bin | `MARD` | `MATNR`, `WERKS` แล้วดู `LGPBE`, `LVORM` |
| วัสดุที่คุมอายุแต่ไม่เปิด batch | `MARA` | `MHDRZ` มากกว่า 0 และ `XCHPF` ว่าง แล้วไล่ `MARC-XCHPF` ต่อ |
| วัสดุที่ยอมให้ติดลบ | `MARC` | `XMCNG` = X |
| วัสดุที่เปิดตรวจรับ | `QMAT` | `ART` = 01 และ `AKTIV` = X |
| วัสดุที่ไม่มีข้อมูล WM ใน warehouse 110 | `MARC` ลบด้วย `MLGN` | `LGNUM` = 110 |
| กลุ่มนับว่างแต่มีสต็อก | `MARC` กับ `MARD` | `ABCIN` ว่าง และ `LABST` มากกว่า 0 |

บน S/4HANA ยอดใน `MARD` อ่านผ่านตารางเดิมได้ แต่ห้ามเขียนตรง ยอดคำนวณจาก `MATDOC` (บทที่ 17 และ 22)
:::

## จุดที่พลาดบ่อย

| อาการ | สาเหตุใน view กลุ่มนี้ | แก้ที่ |
|---|---|---|
| รับของแล้วขึ้น `M7 503` "No storage location data for ..." | ไม่มีแถว `MARD` และ customizing ไม่ให้สร้างเอง | `MMSC` |
| ของเข้าแล้วหาไม่เจอใน unrestricted | มี inspection type active หรือติ๊ก Post to insp. stock | ดู quality inspection ใน `MMBE` แล้วไปที่ `QA32` |
| รับของหมดอายุเร็วได้โดยไม่มีคำเตือน | Min. Rem. Shelf Life ว่าง หรือไม่ได้เปิดตรวจที่ plant หรือ movement type | view Storage 1 และ `OMJ5` |
| แก้อายุที่ plant เดียว plant อื่นเปลี่ยนตาม | `MARA-MHDRZ` กับ `MARA-MHDHB` เป็นค่ากลาง | ตกลงค่าเดียวกันทั้งบริษัท หรือใส่ค่าเฉพาะใน PO |
| Transfer order หาที่วางไม่เจอ | Stock placement ว่าง หรือกลุ่มนั้นไม่มีในตารางค้นหา | WM 1 กับ customizing ของ WM |
| เปิด view WM แล้วระบบแจ้ง `M3 361` "Warehouse no. & not maintained for material &" | ยังไม่เคยสร้างข้อมูลให้ warehouse นี้ | `MM01` เลือก WM view แล้วใส่ Warehouse No. |
| เบิกออกมาเกินไป 25 เท่า | คนเบิกไม่เห็นว่า Unit of issue เปลี่ยนเป็น PAK | แจ้งหน้างาน หรือลบ Unit of issue ออก |
