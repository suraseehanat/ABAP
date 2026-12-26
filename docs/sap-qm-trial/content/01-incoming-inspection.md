# ตรวจรับหนึ่ง lot จาก QA32 ถึง QA11

กุญแจล็อกตู้ TG-LOCK-001 มาส่ง 50 ชุด คลังรับเข้าด้วย `MIGO` แล้ว แต่ฝ่ายผลิตยังเบิกไม่ได้ เพราะของทั้ง 50 ชุดอยู่ใน quality inspection รอ QA ตัดสิน บทนี้เดินงานของ QA ตั้งแต่หาใบงานที่รอตรวจ คีย์ผล จนปล่อยของเข้าคลัง

ใบงานตรวจหนึ่งใบเรียกว่า **inspection lot** ระบบสร้างให้เองตอนรับของ บทนี้ใช้บริษัทตัวอย่างเดียวกับคู่มือ SAP MM ซึ่งเปิดให้ตรวจรับ TG-LOCK-001 ไว้แล้ว (คู่มือ MM บทที่ 10) เลขเอกสาร ค่าที่วัดได้ และรหัสคำตัดสินเป็นค่าสมมติทั้งหมด

```flow
caption: เส้นทางของกุญแจ 50 ชุด ตั้งแต่รับของจนออกจาก quality inspection เลขบนเส้นคือ movement type
colW: 184
gapX: 40
nodes:
  - {id: gr, at: [0, 0], t: "MIGO รับของ", s: "คลัง 50 PC", k: start}
  - {id: lot, at: [1, 0], t: "Inspection lot", s: "ระบบสร้างให้", k: doc}
  - {id: q1, at: [2, 0], t: "QA32", s: "หา lot ที่รอตรวจ", k: sap}
  - {id: q2, at: [3, 0], t: "QE51N", s: "ผู้ตรวจคีย์ผล 5 PC", k: sap}
  - {id: q3, at: [3, 1], t: "QA11", s: "หัวหน้า QA ตัดสิน", k: dec}
  - {id: un, at: [1, 1], t: "Unrestricted", s: "48 PC เบิกได้", k: proc}
  - {id: bl, at: [1, 2], t: "Blocked", s: "2 PC รอคืนผู้ขาย", k: warn}
edges:
  - [gr, lot, "101"]
  - [lot, q1]
  - [q1, q2]
  - [q2, q3, "", {o: b, i: t}]
  - [q3, un, "321", {o: l, i: r}]
  - [q3, bl, "350", {o: b, i: r}]
```

## ก่อนตรวจต้องมีอะไรพร้อม

| ต้องมี | ใครเตรียม | ถ้าขาด |
|---|---|---|
| Inspection type 01 ที่ active ใน material master | ทีม master data กับ QA | รับของแล้วไม่มี lot ให้ตรวจ และระบบไม่เตือน |
| Inspection plan (`QP01`) คือรายการจุดที่ต้องตรวจ | QA | ได้ lot แต่ต้องผูก plan เอง [@help-2514c453] |
| Sampling procedure (`QDV1`) คือกติกาว่าสุ่มกี่ชิ้น ผ่านเมื่อไร | QA | ระบบตัดสินให้ไม่ได้ ผู้ตรวจต้องเลือกผ่านหรือไม่ผ่านเองทุกรายการ [@help-cec0b653] |
| รหัสคำตัดสิน จัดชุดที่ `QS51` | ทีม config กับ QA | หัวหน้า QA ไม่มีรหัสให้เลือกตอนตัดสิน |

## ขั้นที่ 1 หา lot ที่รอตรวจ

พิมพ์ `QA32` หรือเดินเมนู Logistics > Quality management > Quality inspection > Worklist > Inspection > Change data ที่จอเลือก ใส่ plant 1000 กับช่วงวันที่ แล้วจำกัดให้เหลือเฉพาะ lot ที่ยังไม่มีคำตัดสิน [@help-2316c453] กด Execute จะได้รายการงานของวันนั้น

```sapgui
caption: รายการ lot ที่ยังไม่ตัดสิน ช่องจำนวนรายการค้างบอกว่าต้องไปทำขั้นไหนต่อ
tcode: QA32
title: "Change data for inspection lot: Worklist for Inspection Lots"
menu: [List, Edit, Goto, Settings, System, Help]
apptb: [{t: Create defect, n: 4}, Change defect data]
body:
  - table:
      cols: [{h: Insp. Lot, w: 13}, {h: Material, w: 13}, {h: Short text, w: 17}, {h: Origin, w: 7}, {h: Lot qty, w: 8, r: true}, {h: UoM, w: 5}, {h: End date, w: 11}, {h: Open chars, w: 11, r: true}]
      rows:
        - ["10000000119", TG-LOCK-001, Cabinet lock set, "01", "100", PC, 14.12.2026, {v: "0", n: 1}]
        - {c: [{v: "10000000123", n: 2}, TG-LOCK-001, Cabinet lock set, "01", "50", PC, 17.12.2026, {v: "3", n: 3}], sel: true}
notes:
  - "**0** คือคีย์ผลครบแล้ว lot นี้รอหัวหน้า QA ตัดสินอย่างเดียว ไปขั้นที่ 4 ได้เลย"
  - "เลข lot เก็บที่ `QALS-PRUEFLOS` ส่วน **Origin** 01 แปลว่าเกิดจากการรับของ เก็บที่ `QALS-HERKUNFT`"
  - "**3** คือยังเหลือสามรายการที่ต้องตรวจและคีย์ผล"
  - "ใช้บันทึกของเสียที่เจอนอกรายการตรวจ เช่น กล่องบุบ"
```

เลือกบรรทัดแล้วเลือกงานจากเมนูได้ ทั้งแก้ข้อมูล lot คีย์ผล บันทึกของเสีย และดูคำตัดสิน [@help-1346ba53] ถ้าเปิด lot แล้วทำต่อไม่ได้ ให้ดูสถานะใน `QA03` ก่อน รหัสสถานะเหล่านี้มากับระบบ แก้ไม่ได้ [@help-ade4b653]

| สถานะ | แปลว่า | ทำอะไรต่อ |
|---|---|---|
| CRTD | เพิ่งสร้าง ยังไม่ปล่อยให้ตรวจ | ดูว่าขาด plan หรือยังไม่ได้คำนวณจำนวนสุ่ม |
| PREQ | ต้องมี plan แต่ยังไม่ได้ผูก | เปิด `QA02` แล้วผูก plan |
| REL, CALC | ปล่อยให้ตรวจแล้ว คำนวณจำนวนสุ่มแล้ว | ตรวจและคีย์ผลได้ |
| RREC | มีผลตรวจแล้ว | ดูว่าคีย์ครบทุกรายการหรือยัง |
| UD กับ SPRQ | ตัดสินแล้ว แต่ยังมีของต้องย้าย | เปิด `QA12` แล้วย้ายของให้ครบ |
| UD กับ SPCO | ตัดสินแล้ว ย้ายของครบแล้ว | จบงาน |

## ขั้นที่ 2 คีย์ผลตรวจ

ถ้ารู้เลข lot อยู่แล้ว ใช้ `QE01` ใส่เลข lot กับ operation แล้วเข้าไปคีย์ได้เลย [@help-30c0b653] ถ้าต้องตรวจหลาย lot ต่อกัน ใช้ `QE51N` ระบบแสดงงานเป็นต้นไม้ ให้กางเลข lot แล้วดับเบิลคลิก operation ที่จะคีย์ [@help-fd6bc253]

```sapgui
caption: ต้นไม้งานตรวจของ QE51N กางจาก lot ลงไปถึงรายการที่ต้องตรวจ
tcode: QE51N
title: Results Recording Worklist
menu: [Worklist, Edit, Goto, Settings, System, Help]
body:
  - tree:
      - {t: "10000000123  TG-LOCK-001  Cabinet lock set  50 PC", i: 0, n: 1}
      - {t: "0010  Incoming inspection", i: 1, n: 2}
      - {t: "0010  Surface appearance", i: 2, leaf: true, n: 3}
      - {t: "0020  Cam length", i: 2, leaf: true}
      - {t: "0030  Key turning force", i: 2, leaf: true}
notes:
  - "ชั้นแรกคือ inspection lot"
  - "ชั้นที่สองคือ operation หรือขั้นตอนตรวจใน plan ดับเบิลคลิกตรงนี้เพื่อคีย์ทุกรายการในจอเดียว"
  - "ชั้นล่างสุดคือ inspection characteristic หรือรายการที่ต้องตรวจ เลข 0010 ของชั้นนี้เป็นคนละชุดกับเลข operation"
```

สุ่มกุญแจมา 5 ชุดตามจำนวนที่ระบบคำนวณ ตรวจสามรายการ แล้วคีย์แบบสรุปรายการละหนึ่งบรรทัด

```sapgui
caption: คีย์ผลสามรายการของกุญแจ 5 ชุด แรงไขไม่ผ่านแม้ค่าเฉลี่ยยังไม่เกินเกณฑ์
tcode: QE51N
title: "Record Results: Characteristic Overview"
menu: [Characteristics, Edit, Goto, Extras, System, Help]
apptb: [Valuate, {t: Close, n: 6}, Force closure]
body:
  - rows:
      - [{l: Inspection Lot, v: "10000000123", w: 13, ro: true}, {l: Operation, v: "0010", w: 5, ro: true, d: Incoming inspection}]
      - [{l: Material, v: TG-LOCK-001, w: 18, ro: true}, {v: Cabinet lock set, w: 34, ro: true}]
  - table:
      cols: [{h: Short text, w: 28}, {h: Inspect, w: 8, r: true}, {h: Inspected, w: 10, r: true}, {h: No. above, w: 10, r: true}, {h: Nonconforming, w: 14, r: true}, {h: Mean value, w: 11, r: true}, {h: Valuation, w: 10}]
      rows:
        - [Surface appearance, {v: "5", n: 1}, {v: "5", n: 2}, "", "0", "", A]
        - ["Cam length 25.0 +/- 0.2 mm", "5", "5", "0", "0", "25.04", A]
        - {c: ["Key turning force max 8.0 N", "5", "5", {v: "2", n: 3}, {v: "2", n: 4}, "7.44", {v: R, n: 5}], sel: true}
notes:
  - "จำนวนที่ต้องตรวจ มาจาก sampling procedure เก็บที่ `QAMV-SOLLSTPUMF`"
  - "จำนวนที่ตรวจจริง เก็บที่ `QAMR-ISTSTPUMF`"
  - "จำนวนชิ้นที่วัดได้เกินขอบบน ใส่แล้วกด Enter"
  - "ระบบนับชิ้นที่ไม่ผ่านให้จากช่องก่อนหน้า เก็บที่ `QAMR-ANZFEHLEH`"
  - "A คือผ่าน R คือไม่ผ่าน เก็บที่ `QAMR-MBEWERTG`"
  - "ปิดรายการ ระบบตัดสินผ่านหรือไม่ผ่านให้ก่อนปิดเอง"
```

ชื่อช่องและวิธีที่ระบบนับ Nonconforming มาจากเอกสารเรื่องการคีย์ผลแบบสรุป [@help-86c0b653] จอจริงอาจมีคอลัมน์มากหรือน้อยกว่านี้ เพราะขึ้นกับ plan และมุมมองที่เลือกไว้ [@help-31c1b653]

1. รายการที่ดูด้วยตา ใส่จำนวนชุดที่ไม่ผ่าน ถ้าผ่านทั้งหมดใส่ 0
2. รายการที่วัดเป็นตัวเลข ใส่จำนวนชุดที่เกินขอบบนหรือต่ำกว่าขอบล่าง และค่าเฉลี่ย
3. เลือกทุกบรรทัดแล้วกด Close ถ้ายังไม่ได้กด Valuate ระบบจะตัดสินผลให้ก่อนแล้วจึงปิด [@help-efc0b653]
4. แรงไขไม่ผ่าน ระบบจึงเปิด dialog ให้ใส่ defect class คือระดับความรุนแรง ได้แก่ critical, major และ minor [@help-cec0b653] ตัวอย่างนี้เลือก major
5. กด Save

::: case ค่าเฉลี่ยผ่าน แต่รายการไม่ผ่าน
แรงไขของกุญแจห้าชุดวัดได้ 6.2, 5.8, 9.1, 6.6 และ 9.5 N ค่าเฉลี่ย 7.44 ยังไม่เกิน 8.0 แต่มีสองชุดที่เกิน Plan ของตัวอย่างนี้นับจำนวนชิ้นที่ไม่ผ่านและยอมให้ไม่ผ่านได้ 0 ชิ้น รายการนี้จึงได้ R [@help-dac0b653]

ถ้า sampling procedure ใช้วิธีตัดสินแบบอื่น ผลอาจต่างออกไป [@help-677dbb53] ก่อนเถียงกับผลของระบบ ให้เปิด sampling procedure ของรายการนั้นดูช่อง valuation mode ก่อน
:::

ข้อความที่เจอบ่อยตอนคีย์และปิดรายการ [@ds-qe]

| ข้อความ | แปลว่า | ทำอย่างไร |
|---|---|---|
| `QE 403` The inspected sample size does not correspond to the required insp. scope | จำนวนที่ตรวจจริงไม่ตรงกับที่ plan กำหนด | ตรวจให้ครบตามช่อง Inspect |
| `QE 463` You must enter an inspection description for a rejected characteristic | รายการที่ไม่ผ่านต้องมีคำอธิบาย | พิมพ์สิ่งที่เจอสั้น ๆ เช่น ไขฝืด 2 ชุด |
| `QE 181` Characteristic results cannot be recorded for inspection lot & | lot นี้คีย์ผลไม่ได้ | ดูสถานะใน `QA03` ว่าปล่อยให้ตรวจแล้วหรือยัง หรือตัดสินไปแล้ว |

::: warn Force closure ไม่ใช่ทางลัด
ปุ่มนี้ปิดรายการได้แม้ผลยังไม่ครบ และให้ผ่านได้โดยไม่มีผลตรวจเลย ระบบทำเครื่องหมายไว้ในผลตรวจว่าถูกบังคับปิด และต้องมีสิทธิ์เฉพาะ [@help-5bc0b653] ใช้เมื่อตรวจไม่ได้จริง เช่น เครื่องมือวัดเสีย และเขียนเหตุผลไว้ทุกครั้ง
:::

## ขั้นที่ 3 ตกลงกันก่อนว่าจะทำอย่างไรกับของ

ผลสุ่มบอกว่าห้าชุดมีสองชุดฝืด แต่ไม่ได้บอกว่าอีก 45 ชุดดีหรือไม่ ก่อนเปิด `QA11` QA จึงต้องตกลงกับจัดซื้อและฝ่ายผลิตว่าจะเลือกทางไหน

| ทางเลือก | เหมาะเมื่อ | ผลใน QA11 |
|---|---|---|
| คืนทั้งล็อต | ยังไม่รีบใช้ หรือผู้ขายเปลี่ยนให้ได้ทัน | ใส่ 50 ที่บรรทัด Return delivery พร้อมเหตุผล [@help-06edba53] หรือพักไว้ใน blocked จนจัดซื้อตกลงกับผู้ขายได้ |
| คัดทุกชิ้น | ต้องใช้ของ และตรวจทุกชิ้นได้ในเวลาที่มี | ย้ายของดีเข้า unrestricted ของเสียเข้า blocked |
| ยอมรับทั้งล็อต | จุดที่ไม่ผ่านไม่กระทบการใช้งาน และมีผู้มีอำนาจอนุมัติ | ย้าย 50 ชุดเข้า unrestricted พร้อมรหัสรับแบบมีเงื่อนไข |

ตัวอย่างนี้ฝ่ายผลิตรอประกอบตู้ QA จึงไขครบทั้ง 50 ชุด พบชุดที่ฝืดแค่สองชุดเดิม

## ขั้นที่ 4 ตัดสินและย้ายของใน QA11

เปิด `QA11` ใส่เลข lot แล้วกด Enter คำตัดสินนี้เรียกว่า **usage decision** การบันทึกต้องทำสองอย่างในจอเดียวกัน คือเลือกรหัสคำตัดสิน และใส่จำนวนที่จะย้ายไปแต่ละสถานะ

```sapgui
caption: ปล่อย 48 ชุดเข้า unrestricted และกัน 2 ชุดไว้ใน blocked
tcode: QA11
title: "Record Usage Decision: Inspection Lot Stock"
menu: [Inspection Lot, Edit, Goto, Extras, System, Help]
tabs: [Defects, Characteristics, Inspection Lot Stock]
active: 2
body:
  - rows:
      - [{l: Inspection Lot, v: "10000000123", w: 13, ro: true}, {l: Lot Quantity, v: "50", w: 10, ro: true, d: PC}]
      - [{l: Material, v: TG-LOCK-001, w: 18, ro: true}, {v: Cabinet lock set, w: 34, ro: true}]
  - group: Inspection lot stock
    table:
      sel: false
      cols: [{h: Proposal for posting, w: 30}, {h: Quantity, w: 12, r: true}, {h: UoM, w: 5}, {h: SLoc, w: 6}, {h: Posted, w: 12, r: true}]
      rows:
        - [{v: To unrestricted-use stock, n: 1}, "48", PC, RM01, "0"]
        - [To scrap, "", PC, RM01, "0"]
        - [To sample usage, "", PC, RM01, "0"]
        - [{v: To blocked stock, n: 2}, "2", PC, RM01, "0"]
        - [Return delivery, "", PC, RM01, "0"]
        - [{v: To be posted, n: 3}, "0", PC, "", ""]
  - group: Usage decision
    rows:
      - [{l: UD code, v: AR, w: 5, f4: true, d: Accepted with restriction, n: 4}, {l: Quality score, v: "90", w: 5, n: 5}]
notes:
  - "ระบบลง movement type 321 เก็บจำนวนที่ `QALS-LMENGE01`"
  - "ระบบลง movement type 350 เก็บจำนวนที่ `QALS-LMENGE04`"
  - "จำนวนที่ยังไม่ได้ย้าย ต้องเหลือ 0 เก็บที่ `QALS-LMENGEZUB`"
  - "รหัสคำตัดสิน แต่ละบริษัทตั้งเอง เก็บที่ `QAVE-VCODE`"
  - "คะแนนคุณภาพ มาจากรหัสที่เลือก หรือระบบคำนวณตามวิธีที่ตั้งไว้ [@help-ba79b653] เก็บที่ `QAVE-QKENNZAHL`"
```

ก่อนใส่ตัวเลข เปิดแท็บ Characteristics ดูผลทุกรายการอีกครั้ง ดับเบิลคลิกรายการที่ได้ R เพื่อดูค่าที่คีย์ไว้ [@help-7279b653] แล้วค่อยกลับมาแท็บ Inspection Lot Stock กด Save จะขึ้น `QV 116` "Usage decision for lot & & is saved" [@ds-qv] และระบบออก material document ให้ แยกบรรทัดตามสถานะปลายทาง [@help-06edba53]

| สถานะของในคลัง | ก่อนตัดสิน | หลังตัดสิน | มูลค่าหลังตัดสิน (บาท) |
|---|---|---|---|
| Quality inspection | 50 | 0 | 0 |
| Unrestricted | 0 | 48 | 5,760 |
| Blocked | 0 | 2 | 240 |

มูลค่ารวมยังเป็น 6,000 บาทเท่าเดิม เพราะ 321 กับ 350 ย้ายแค่สถานะ ไม่ลงบัญชี ฝ่ายผลิตเบิก 48 ชุดได้ทันที ส่วนสองชุดใน blocked ให้จัดซื้อแจ้งผู้ขายแล้วคลังคืนของต่อ (คู่มือ MM บทที่ 21)

::: warn ตัดสินแล้ว แต่ลืมใส่จำนวน
ระบบยอมให้บันทึกคำตัดสินโดยยังไม่ย้ายของ ของจะค้างใน quality inspection ต่อไป [@help-3dd1b653] ข้อความเตือนคือ `QV 117` "Stock posting for the inspection lot is not finished" ให้เปิด `QA12` ใส่เลข lot แล้วใส่จำนวนที่เหลือ [@help-af79b653] ถ้าเจอบ่อย ขอให้ทีม config ตั้งรหัสคำตัดสินให้ย้ายของอัตโนมัติ [@help-06edba53]
:::

## งานค้างที่ควรไล่ทุกเช้า

ของที่ค้างใน quality inspection นับเป็นสต็อกของบริษัทแล้ว แต่ยังเบิกไปใช้ไม่ได้ SAP มีรายการสำเร็จให้ไล่งานสามชุด

| คำถาม | T-code | ทำต่อที่ |
|---|---|---|
| lot ไหนยังตรวจไม่จบ | `QVM1` | `QE51N` |
| lot ไหนยังไม่มีคำตัดสิน | `QVM3` ช่องวันที่เปลี่ยนสีเมื่อเลยกำหนด [@help-2899ba53] | เลือก lot แล้วกด Complete Inspection [@help-3716c453] |
| lot ไหนตัดสินแล้วแต่ของยังย้ายไม่ครบ | `QVM2` [@help-3016c453] | `QA12` |

## คีย์ผิดแล้วแก้อย่างไร

ยิ่งไปไกลยิ่งแก้ยาก จุดที่เปลี่ยนคือการบันทึกคำตัดสิน เพราะหลังจากนั้นแก้ผลตรวจไม่ได้แล้ว [@help-c164ba53]

| รู้ตัวเมื่อ | แก้อย่างไร |
|---|---|
| ปิดรายการแล้ว แต่ยังไม่ตัดสิน | เปิดจอคีย์ผลแล้ว reset รายการนั้นให้กลับมาเป็นสถานะ Processed จึงแก้ค่าได้ [@help-3fc0b653] |
| ตัดสินแล้ว แต่เลือกรหัสผิด | เปลี่ยนรหัสใน `QA12` ระบบเก็บประวัติการแก้ไว้ |
| ตัดสินและย้ายของแล้ว แต่ต้องล้างทั้ง lot | ให้คลังกลับใบรับด้วย movement type 102 โดยเลือกสถานะที่ของอยู่ตอนนี้ แล้วเปิด `QA12` เลือก Usage decision > Functions > Cancel lot [@help-e679b653] |

::: s4 ล้างคำตัดสินได้จากแอป Fiori
S/4HANA มีแอป Manage Usage Decisions ซึ่งสั่ง reset คำตัดสินได้ รหัสกับคะแนนจะถูกล้าง แต่ของที่ย้ายไปแล้วไม่ย้อนกลับ [@help-85fae257] จึงต้องจัดการสต็อกแยกเอง ส่วน `QA11`, `QA12` และ `QVM3` ยังใช้ได้ตามปกติ
:::

::: check ก่อนกด Save ใน QA11
- แท็บ Characteristics ไม่มีรายการที่ยังไม่ปิด
- รายการที่ได้ R มีคำอธิบาย และมีคนตกลงแล้วว่าจะทำอย่างไรกับของ
- To be posted เหลือ 0
- Storage location ตรงกับที่ของวางอยู่จริง
:::
