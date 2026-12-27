# แก้ปัญหา: จากข้อความ error ถึงต้นเหตุ

ถ้ามี error อยู่ตรงหน้า ให้ดูเลขข้อความ เช่น M7 090 (วิธีดูเลขอยู่ในหัวข้อถัดไป) แล้วค้นเลขนั้นในบทนี้ ตารางแบ่งตามจอที่ข้อความขึ้น แต่ละแถวบอกสาเหตุ ช่องที่ต้องตรวจ และวิธีแก้ ถ้าไม่มีข้อความเลย ให้ดูหัวข้อ "MRP ไม่เสนออะไรเลย" กับ "อาการที่ไม่มีข้อความ" ท้ายบท

บทนี้มีเฉพาะข้อความที่เจอบ่อย ถ้าหาเลขไม่เจอ ให้เปิดภาคผนวก F ซึ่งเรียงข้อความทุกตัวที่เล่มนี้พูดถึง พร้อมเลขหัวข้อที่อธิบาย

สาเหตุมักอยู่คนละที่กับจอที่ติด เช่น คลังรับของไม่ได้เพราะบัญชียังไม่ใส่ Valuation Class ข้อความภาษาอังกฤษในตารางคัดจากระบบจริง เครื่องหมาย & หรือ &1 คือตำแหน่งที่ระบบเติมค่าตอนแสดง เช่น เลขวัสดุ

## อ่าน error ให้เป็นก่อน

ข้อความทุกตัวมีรหัส ประกอบด้วย class กับเลขสามหลัก เช่น class M7 เลข 090 เวลาคุยกับทีม IT ให้บอกรหัสนี้ เพราะข้อความเปลี่ยนไปตามภาษาที่ login แต่รหัสเหมือนกันทุกภาษา ถ้าอยากเห็นรหัส ให้ดับเบิลคลิกข้อความที่แถบล่างของจอ

```sapgui
caption: โอนเหล็กไปคลังบางนาไม่ผ่าน ข้อความอยู่ที่แถบล่างของจอ
tcode: MIGO
title: Transfer Posting Other - MMUSER01
menu: [Goods Receipt, Edit, Goto, Settings, System, Help]
apptb: [Hold, {t: Check, n: 1}, Post]
body:
  - rows:
      - [{l: Transfer posting type, v: "301", w: 5, f4: true, d: TF trfr plnt to plnt}, {l: Posting Date, v: "18.12.2026", w: 12}]
  - cols2:
      - - group: From
          rows:
            - [{l: Material, v: RM-STEEL-001, w: 18, f4: true}]
            - [{l: Plant, v: "1000", w: 6, f4: true}]
            - [{l: Stor. Loc., v: RM01, w: 6, f4: true}]
      - - group: Dest
          rows:
            - [{l: Material, v: RM-STEEL-001, w: 18, ro: true}]
            - [{l: Plant, v: "1100", w: 6, f4: true}]
            - [{l: Stor. Loc., v: FG01, w: 6, f4: true}]
  - rows:
      - [{l: Quantity, v: "100", w: 14}, {l: Unit of Entry, v: KG, w: 5, f4: true}]
status: {k: E, t: Accounting data not yet maintained for material RM-STEEL-001 1100, n: 2}
notes:
  - "กด Check ก่อน Post เสมอ ระบบจะแสดงข้อความทุกข้อให้เห็นในครั้งเดียว"
  - "สีแดงคือ error ต้องแก้ก่อนจึงไปต่อได้ สีเหลืองคือ warning อ่านให้เข้าใจก่อน แล้วกด Enter ผ่านได้"
```

```sapgui
caption: คำอธิบายที่เปิดขึ้นมาหลังดับเบิลคลิก บอกเลขข้อความ สาเหตุ และสิ่งที่ต้องทำ
dialog:
  title: Performance Assistant
  body:
    - text: Accounting data not yet maintained for material RM-STEEL-001 1100
    - rows:
        - [{l: Message No., v: M7090, w: 10, ro: true, n: 1}]
    - group: Diagnosis
      rows:
        - [{t: No accounting data exists for the material in this valuation area., n: 2}]
    - group: Procedure
      rows:
        - [{t: Have the accounting data maintained in the material master.}]
  buttons: ["Technical Information", {t: Close, cancel: true}]
notes:
  - "จดเลขนี้ส่งให้ทีม IT สองตัวแรก M7 คือ class ส่วน 090 คือเลขข้อความ"
  - "ถ้อยคำในส่วน Diagnosis และ Procedure ในรูปย่อไว้ ของจริงยาวกว่าและต่างกันตาม release"
```

ทำสามข้อนี้ก่อนทุกครั้ง

1. จดเลขข้อความ ค่าที่ระบบเติมมา (เลขวัสดุ plant เลขเอกสาร) T-code และเวลาที่เกิด
2. เปิดคำอธิบาย แล้วอ่านส่วน Procedure ก่อน ปัญหาหลายเรื่องแก้ตามนั้นได้เลย
3. ค้นเลขข้อความในตารางของบทนี้

ถ้ายังไม่ได้คำตอบ ให้ดูว่าเข้ากรณีไหน

| กรณี | ทำอะไรต่อ |
|---|---|
| ข้อความมีคำว่า authorization | พิมพ์ `/nSU53` ทันที จอนี้จำแค่การตรวจสิทธิ์ที่ไม่ผ่านครั้งล่าสุด |
| ข้อความมีคำว่า locked หรือ blocked by user | เปิด `SM12` ดูว่าใครเปิดค้างอยู่ (บทที่ 13) |
| อยากรู้ว่าช่องบนจอคือฟิลด์ไหนในตาราง | กด F1 ที่ช่องนั้น เลือก Technical Information แล้วนำชื่อตารางไปค้นใน `SE16N` |
| คำอธิบายสั้นเกินไป | ให้ IT เปิด `SE91` ใส่ class กับเลข แล้วกด where-used ดูว่าโปรแกรมไหนเรียกข้อความนี้ ข้อความทั้งหมดเก็บที่ `T100` ค้นด้วย `T100-ARBGB` และ `T100-MSGNR` |
| กด Save แล้วไม่มี error แต่ข้อมูลไม่เข้า | ให้ IT เปิด `SM13` ดูว่าการบันทึกลงฐานข้อมูล (update) ล้มหรือไม่ |
| จอหลุดไปเป็นหน้า dump | ให้ IT เปิด `ST22` ดูรายละเอียด |

```sapgui
caption: SU53 บอกว่าขาดสิทธิ์อะไร ส่งภาพจอนี้ให้ทีมที่ดูแลสิทธิ์
tcode: SU53
title: Display Authorization Data for User MMUSER01
menu: [System, Help]
body:
  - rows:
      - [{l: User, v: MMUSER01, w: 12, ro: true}, {l: Transaction, v: MM02, w: 8, ro: true}]
  - text: The last authorization check failed
  - table:
      sel: false
      cols: [{h: Authorization Object, w: 40}, {h: Field, w: 26}, {h: Value checked, w: 14}]
      rows:
        - [{v: "M_MATE_WRK  Material Master: Plants", n: 1}, "ACTVT  Activity", {v: "02", n: 2}]
        - ["", "WERKS  Plant", "1100"]
status: {k: S, t: ""}
notes:
  - "ชื่อ object บอกว่าเป็นสิทธิ์เรื่องอะไร ตัวนี้คือสิทธิ์ระดับ plant"
  - "02 คือการแก้ไข อ่านรวมกับบรรทัดล่างได้ว่า ผู้ใช้คนนี้ไม่มีสิทธิ์แก้ข้อมูลของ plant 1100 (รายละเอียดในบทที่ 25)"
```

::: tip ข้อความเดียวกันอาจเป็นคนละสีในแต่ละบริษัท
บริษัทตั้งได้ว่าข้อความไหนเป็น error หรือ warning งานคลังตั้งที่ `OMCQ` [@help-3362168395] งานตรวจใบแจ้งหนี้ตั้งที่ `OMRM` ส่วนงานจัดซื้อตั้งใน customizing ของ Purchasing เก็บที่ `T160M` ก่อนขอให้ลด error เป็น warning ต้องรู้ก่อนว่าข้อความนั้นป้องกันความผิดพลาดอะไรไว้
:::

## เปิด view ไม่ได้

```flow
caption: ตอบคำถามจากบนลงล่าง ถ้าคำตอบพาไปทางขวา ให้แก้ตรงนั้นก่อน
nodes:
  - {id: q1, at: [0, 0], t: "Material Type นี้ มี view นั้นไหม", k: dec}
  - {id: a1, at: [1, 0], t: "ตั้งใน OMS2", s: "หรือเลือก type ผิด", k: warn}
  - {id: q2, at: [0, 1], t: "เคยสร้าง view ใน plant นี้ไหม", k: dec}
  - {id: a2, at: [1, 1], t: "MM01 extend", s: "M3 351, 354, 355", k: sap}
  - {id: q3, at: [0, 2], t: "SU53 ขึ้นว่า ขาดสิทธิ์ไหม", k: dec}
  - {id: a3, at: [1, 2], t: "ขอสิทธิ์", s: "M_MATE_STA, M_MATE_WRK", k: doc}
  - {id: q4, at: [0, 3], t: "จอเลือก view ไม่ขึ้น ใช่ไหม", k: dec}
  - {id: a4, at: [1, 3], t: "เรียกจอเลือก view", s: "ปุ่ม Select View(s)", k: sap}
  - {id: end, at: [0, 4], t: "ให้ IT ตรวจ OMT3E", s: "ผู้ใช้ได้จอชุดไหน", k: proc}
edges:
  - [q1, a1, ไม่มี]
  - [q1, q2, มี]
  - [q2, a2, ไม่เคย]
  - [q2, q3, เคย]
  - [q3, a3, ขาด]
  - [q3, q4, ไม่ขาด]
  - [q4, a4, ใช่]
  - [q4, end, ไม่ใช่]
```

คำถามแรกดูได้จาก `T134-PSTAT` ซึ่งเก็บรหัส view ที่ Material Type นั้นเปิดได้ คำถามที่สองดูจาก `MARA-VPSTA` (view ที่มีแล้วรวมทุก plant) กับ `MARC-PSTAT` (view ที่มีแล้วในแต่ละ plant) ความหมายของรหัสอยู่ในบทที่ 5 ส่วนชุดแท็บที่แต่ละคนเห็นตั้งใน `OMT3E` ตามผู้ใช้ Material Type T-code และ Industry Sector [@help-3363506423]

```sapgui
caption: SE16N ตาราง MARC แสดง view ที่มีแล้วของทุก plant ในจอเดียว
tcode: SE16N
title: "Display of Entries Found"
menu: [Table, Edit, Goto, Extras, System, Help]
apptb: [Details]
body:
  - rows:
      - [{l: Table to be searched, v: MARC, w: 10, ro: true, d: Plant Data for Material}]
      - [{l: Number of hits, v: "2", w: 6, ro: true}]
  - table:
      cols: [{h: Material, w: 16}, {h: Plant, w: 6}, {h: Maint. status, w: 14}, {h: MRP Type, w: 9}, {h: Purch. Group, w: 12}]
      rows:
        - [RM-STEEL-001, "1000", {v: EDLBG, n: 1}, PD, "101"]
        - {c: [RM-STEEL-001, "1100", {v: ED, n: 2}, PD, "101"], sel: true}
status: {k: S, t: ""}
notes:
  - "plant 1000 มี Purchasing (E), MRP (D), Storage (L), Accounting (B) และ Costing (G)"
  - "plant 1100 มีแค่ Purchasing กับ MRP ไม่มี B ถ้าเปิด PO จะติด `ME 047` ถ้ารับหรือโอนของเข้าจะติด `M7 090` ให้บัญชีเปิด Accounting 1 ของ plant นี้"
```

แถว plant 1100 ในรูปสมมติขึ้นเพื่อแสดงวัสดุที่เพิ่ม plant แล้วกรอก view ไม่ครบ ตัวอย่างหลักของเล่มใช้เหล็กตัวนี้ที่ plant 1000 ที่เดียว ส่วนบทที่ 5 สอนวิธีเพิ่ม plant 1100 ให้ครบทุก view ที่ต้องใช้

## ข้อความใน MM01, MM02, MM03

class M3, MM, MG และ MK [@ds-m3; @ds-mm; @ds-mg; @ds-mk]

| ข้อความ | สาเหตุ | ตรวจที่ไหน | แก้อย่างไร |
|---|---|---|---|
| `M3 351` Material & not maintained in plant & | เปิด MM02 หรือ MM03 ด้วย plant ที่ยังไม่ได้สร้างข้อมูล | `MARC-WERKS` | สร้างข้อมูลของ plant นั้นด้วย MM01 (บทที่ 5) |
| `M3 352` Material & in SLoc & of plant & not maintained | ใส่ Storage Location ที่วัสดุตัวนี้ยังไม่ได้เปิดไว้ | `MARD-LGORT` | เพิ่ม Storage Location ด้วย MM01 หรือเว้นช่องนี้ไว้ถ้าไม่ได้จะดูข้อมูลคลัง |
| `M3 354` Valuation & & not maintained for material & | ยังไม่มี Accounting view ใน plant นั้น | `MBEW-BWKEY` | ให้บัญชีเปิด MM01 เลือก Accounting 1 |
| `M3 355` Sales org. & dist. channel & not maintained for mat. | ยังไม่มี Sales view ของ sales org และ distribution channel นั้น | `MVKE-VKORG`, `MVKE-VTWEG` | เปิด MM01 เลือก Sales view แล้วใส่ sales org กับ channel ให้ตรง |
| `M3 195` No selectable view exists | ผู้ใช้ไม่มีสิทธิ์กับ view ใดเลย หรือ Material Type ไม่มี view ที่ขอ | `SU53`, `T134-PSTAT` | ขอสิทธิ์ หรือตรวจว่าเลือก Material Type ถูกหรือไม่ |
| `M3 180` Valuation class & not allowed for material type & | Valuation Class นี้เป็นของ Material Type กลุ่มอื่น (คนละ account category reference) | `T134-KKREF`, `T025-KKREF` | กด F4 แล้วเลือกจากรายการ ถ้าไม่มีตัวที่ต้องการ ให้บัญชีเพิ่มใน `OMSK` |
| `M3 282` MRP controller & is not defined in plant & | plant นี้ไม่มี MRP Controller รหัสที่ใส่ | `T024D-DISPO` | กด F4 เลือกใหม่ หรือให้ทีมวางแผนสร้างใน `OMD0` |
| `M3 284` Planned delivery time is 0 for ext. procured material | วัสดุที่ซื้อจากภายนอกยังไม่ได้ใส่เวลาส่ง | `MARC-PLIFZ` | ใส่ Planned Deliv. Time ใน MRP 2 |
| `M3 285` In-house production time is 0 for material produced in-house | วัสดุที่ผลิตเองยังไม่ได้ใส่เวลาผลิต | `MARC-DZEIT` | ใส่ In-house production ใน MRP 2 หรือ Work Scheduling |
| `M3 407` Enter a valuation class | ยังไม่ได้กรอก Valuation Class | `MBEW-BKLAS` | ถามบัญชีว่าใช้ค่าไหน แล้วกรอกใน Accounting 1 |
| `M3 131` With price control V, enter a moving average price | เลือก Price Control เป็น V แต่ยังไม่ได้ใส่ราคาในช่อง moving average | `MBEW-VERPR` | ใส่ราคาในช่อง Moving price |
| `M3 132` With price control S, enter a standard price | เลือก Price Control เป็น S แต่ยังไม่ได้ใส่ standard price | `MBEW-STPRS` | ใส่ standard price หรือรอทีมต้นทุนคำนวณราคาให้ |
| `M3 406` The costing lot size must not be smaller than the price unit | Costing Lot Size น้อยกว่า Price Unit เช่น 1 กับ 100 | `MARC-LOSGR`, `MBEW-PEINH` | แก้ Costing Lot Size ให้เท่ากับหรือมากกว่า Price Unit |
| `M3 348` The EAN & is already used for the material & | EAN นี้ใช้กับวัสดุอื่นแล้ว | `MEAN-EAN11` | ตรวจบาร์โค้ดบนของจริงก่อน อาจมีคนสร้างวัสดุตัวเดียวกันไว้สองเลข |
| `M3 411` Profit center & not defined in plant | profit center ที่ใส่เป็นของบริษัทอื่น หรือหมดอายุแล้ว | `KE53` | ให้ CO เปิดใช้กับบริษัทนี้ หรือเลือก profit center อื่น |
| `M3 189` The base unit of measure cannot be changed | ยังมีสต็อก หรือมี PR, PO ที่ใช้วัสดุนี้อยู่ | ปุ่ม Display errors | ถ้าอยากซื้อเป็นหน่วยอื่น ใส่ Order Unit แทน ถ้าต้องเปลี่ยนจริงดูบทที่ 13 |
| `M3 368` The valuation class cannot be changed | ยังมีสต็อก หรือมี PO หรือใบสั่งผลิตค้างอยู่ | ปุ่ม Display errors | ทำตามขั้นตอนในบทที่ 13 |
| `M3 152` Company code & is not set up for Materials Management | บริษัทยังไม่เคยเปิดงวดของ MM | `MARV-BUKRS` | ให้ IT ใส่งวดเริ่มต้นใน `OMSY` (บทที่ 15) |
| `M3 020` Material & is locked by the user & | มีคนเปิดวัสดุตัวนี้ค้างอยู่ใน MM02 | `SM12` | ติดต่อคนที่มีชื่อในข้อความให้ออกจากจอ (บทที่ 13) |
| `MK 008` The plant data for the material & is locked by another user | แก้ทีละมากด้วย `MM17` แล้วมีคนเปิดข้อมูลระดับ plant ของวัสดุตัวนั้นอยู่ | `SM12` | รอให้คนนั้นออกจากจอ แล้วรันซ้ำเฉพาะวัสดุที่ถูกข้าม (บทที่ 13) |
| `MK 007` The valuation data for the material & is locked by another user | แก้ทีละมากแบบเดียวกัน แต่ติดที่ข้อมูลบัญชี มักมีคนกำลังรับจ่ายของหรือแก้ราคาอยู่ | `SM12` | รันซ้ำนอกเวลารับจ่าย เฉพาะวัสดุที่ถูกข้าม |
| `M3 305` The material & does not exist or is not activated | พิมพ์เลขผิด หรือวัสดุตั้งไว้ล่วงหน้าด้วย `MM11` แต่ยังไม่ได้ activate | `MM14` | ตรวจเลข ถ้าเป็นแผนที่ถึงวันแล้ว ให้รัน `MM13` (บทที่ 13) |
| `M3 851` No authorization for material type & | ไม่มีสิทธิ์กับ Material Type นั้น | `SU53` | ขอสิทธิ์ M_MATE_MAR |
| `M3 855` No authorization to process data for plant & | ไม่มีสิทธิ์กับ plant นั้น | `SU53` | ขอสิทธิ์ M_MATE_WRK |
| `MG 144` The field & is defined as a required field; it does not contain an entry | ช่องบังคับยังว่าง ช่องนี้มักอยู่ในแท็บที่ไม่ได้เปิด | แท็บของช่องที่ชื่ออยู่ในข้อความ | กรอกช่องนั้น ถ้าไม่ควรเป็นช่องบังคับ ให้ IT ตรวจใน `OMS9` |
| `MM 104` Material has no base unit of measure | วัสดุถูกโหลดเข้ามาโดยไม่มี Base Unit | `MARA-MEINS` | แก้ที่ไฟล์โหลดแล้วโหลดใหม่ (บทที่ 24) |

## ข้อความฝั่งจัดซื้อ

class ME, 06 และ MEPO [@ds-me; @ds-06] เลขในวงเล็บคือข้อความอีกตัวที่มีความหมายเดียวกัน บางโปรแกรมของจัดซื้อขึ้นตัวนั้นแทน

| ข้อความ | สาเหตุ | ตรวจที่ไหน | แก้อย่างไร |
|---|---|---|---|
| `ME 034` Plant & not created for material & | วัสดุยังไม่ได้สร้างที่ plant ใน PO | `MARC-WERKS` | สร้างข้อมูลของ plant นั้นด้วย MM01 |
| `ME 046` Material & not maintained by Purchasing (`06 771`) | plant นั้นยังไม่มี Purchasing view | `MARC-PSTAT` ไม่มี E | เปิด MM01 เลือก Purchasing |
| `ME 047` Material & not maintained by accounting department (`06 772`) | plant นั้นยังไม่มี Accounting 1 | `MBEW-BWKEY` | ให้บัญชีเพิ่มด้วย MM01 ถ้าซื้อมาใช้เลยไม่เข้าสต็อก ให้ใส่ account assignment ใน PO แทน |
| `ME 054` Material &1 has status "&3" in plant &2 (`ME 053`) | material status ห้ามหรือเตือนงานจัดซื้อ | `MARC-MMSTA`, `MARA-MSTAE`, `T141-DEINK` | ถามคนที่ใส่ status ว่าใส่ไว้ทำไม ก่อนถอดออก (บทที่ 15) |
| `ME 051` Material & flagged for deletion (`06 850`) | วัสดุถูกใส่ deletion flag แล้ว | `MARA-LVORM`, `MARC-LVORM` | ใช้วัสดุตัวที่มาแทน ถ้ายังต้องใช้ตัวเดิม ให้เอา flag ออกใน `MM06` |
| `ME 062` Account assignment mandatory for material & | วัสดุประเภทนี้ไม่คุมมูลค่าหรือไม่คุมจำนวนใน plant เช่น UNBW, NLAG จึงต้องบอกว่าเป็นค่าใช้จ่ายของใคร (account assignment) | `T134M-WERTU`, `T134M-MENGU` | ใส่ category K กับ cost center ใน PO ถ้าเป็นของที่ต้องมีมูลค่าในสต็อก แปลว่าเลือก Material Type ผิด หรือ plant ใหม่ยังไม่ตั้ง Quantity/value updating ใน `OMS2` [@help-3362167843] |
| `ME 050` External procurement not defined for material & (`06 309`) | Material Type นี้ห้ามซื้อจากภายนอก | `T134-BSEXT` | ใช้วัสดุอื่น หรือให้ IT แก้ใน `OMS2` |
| `ME 092` Material & mainly procured internally | Procurement Type เป็น E คือผลิตเอง | `MARC-BESKZ` | ถ้าต้องซื้อด้วยจริง ให้เปลี่ยนเป็น X |
| `MEPO 040` Order unit &1 cannot be converted into base unit &2 (`06 739`) | ยังไม่มีอัตราแปลงจากหน่วยใน PO เป็น Base Unit | `MARM-UMREZ`, `MARM-UMREN` | เพิ่มหน่วยใน MM02 > Additional Data > Units of measure |
| `06 156` Order unit in PO differs from order unit in info record | มีคนเปลี่ยน Order Unit ในวัสดุ แต่ยังไม่ได้แก้ใน info record | `EINA-MEINS` | แก้ info record ด้วย `ME12` |
| `06 207` Effective price is &1 &2, material price is &3 &4 | ราคาใน PO ห่างจากราคาในวัสดุเกินขีดที่ตั้งไว้ | `MBEW-PEINH`, `EINE-PEINH` | ตรวจ price unit ก่อน มักเกิดจากราคาต่อ 1 กับต่อ 1,000 สลับกัน |
| `06 215` Please enter net price | ระบบหาราคาให้ไม่ได้ เพราะไม่มี info record และไม่เคยซื้อ | `ME13`, `ME1M` | ใส่ราคาใน PO แล้วสร้าง info record ไว้ใช้ครั้งหน้า |
| `06 722` Material & not included in source list despite source list requirement | ในวัสดุติ๊ก Source list ไว้ แต่ยังไม่มีผู้ขายรายนี้ในรายการ | `MARC-KORDB`, `EORD-MATNR` | เพิ่มผู้ขายใน `ME01` |
| `06 883` Procurement of material & blocked for quality reasons | วัสดุต้องผ่าน QM ก่อนซื้อ แต่ผู้ขายรายนี้ยังไม่ได้รับอนุมัติใน quality info record | `MARA-QMPUR` | ให้ฝ่าย QM อนุมัติใน `QI01` |
| `ME 371` No checking group entered in master record for material | ใช้ PO โอนระหว่าง plant (STO) แต่วัสดุยังไม่มี Availability Check | `MARC-MTVFP` | ใส่ใน MRP 3 หรือ Sales: General/Plant |
| `ME 113` In case of split valuation, please enter a valuation type | วัสดุตัวนี้มีหลายราคาใน plant เดียว (split valuation) จึงต้องระบุว่าซื้อแบบไหน | `MBEW-BWTTY` | ใส่ Valuation Type ในรายการของ PO |

## ข้อความตอนรับ เบิก โอน

class M7 [@ds-m7] ถ้ายังไม่แน่ใจว่าติดเรื่องไหน ให้ไล่ตามผังนี้ก่อน แล้วค่อยเปิดตารางหาเลขข้อความ

```flow
caption: ลำดับการตรวจเมื่อรับของไม่ได้ เริ่มจากงวดซึ่งกระทบทุกคน
nodes:
  - {id: q1, at: [0, 0], t: "งวดเปิดไหม", s: "M7 053, F5 201", k: dec}
  - {id: a1, at: [1, 0], t: "MMPV หรือ OB52", s: "บทที่ 15", k: sap}
  - {id: q2, at: [0, 1], t: "PO รับได้ไหม", s: "M7 036, M7 022", k: dec}
  - {id: a2, at: [1, 1], t: "ตรวจที่ PO", s: "release, tolerance", k: doc}
  - {id: q3, at: [0, 2], t: "มีข้อมูลบัญชีไหม", s: "M7 090, M7 232", k: dec}
  - {id: a3, at: [1, 2], t: "เพิ่ม Accounting", s: "Valuation Class, ราคา", k: sap}
  - {id: q4, at: [0, 3], t: "ถูกห้ามเบิกจ่ายไหม", s: "M7 092, M7 100", k: dec}
  - {id: a4, at: [1, 3], t: "status หรือใบนับ", s: "ถอด status, ปิดใบนับ", k: warn}
  - {id: q5, at: [0, 4], t: "หา G/L เจอไหม", s: "M8 147, KI 235", k: dec}
  - {id: a5, at: [1, 4], t: "OBYC หรือ OKB9", s: "บัญชีกับ CO", k: fi}
edges:
  - [q1, a1, ไม่เปิด]
  - [q1, q2, เปิด]
  - [q2, a2, ไม่ได้]
  - [q2, q3, ได้]
  - [q3, a3, ไม่มี]
  - [q3, q4, มี]
  - [q4, a4, ใช่]
  - [q4, q5, ไม่]
  - [q5, a5, ไม่เจอ]
```

| ข้อความ | สาเหตุ | ตรวจที่ไหน | แก้อย่างไร |
|---|---|---|---|
| `M7 001` Check table &: entry & & & does not exist | ถ้าตารางในข้อความคือ MARC แปลว่าวัสดุยังไม่ได้สร้างที่ plant นั้น | `MARC-WERKS` | สร้างข้อมูลของ plant นั้นด้วย MM01 |
| `M7 090` Accounting data not yet maintained for material & & | plant นั้นยังไม่มี Accounting view | `MBEW-BWKEY` | ให้บัญชีเปิด MM01 เลือก Accounting 1 |
| `M7 232` Maintain the valuation class in the material master first | มี Accounting view แล้ว แต่ Valuation Class ยังว่าง | `MBEW-BKLAS` | ให้บัญชีใส่ใน MM02 > Accounting 1 |
| `M7 021` Deficit of & & & & | ของใน Storage Location หรือ stock type ที่จะเบิกไม่พอ ถึงแม้ยอดรวมทั้ง plant จะพอ | `MARD-LABST`, `MMBE` | ตรวจ Storage Location, stock type และ batch ที่ใส่ (ดูกรณีตัวอย่างใต้ตาราง) |
| `M7 018` Enter & | ช่องที่ชื่ออยู่ในข้อความยังว่าง ที่เจอบ่อยคือ Storage Location | `MARC-LGFSB` | กรอกช่องนั้นในรายการ ถ้ารับเข้าคลังเดิมทุกครั้ง ใส่ค่าเริ่มต้นใน MRP 2 ได้ |
| `M7 041` Enter a batch (`M7 191` ข้อความเดียวกัน) | วัสดุตัวนี้คุม batch จึงต้องระบุ batch ทุกครั้ง | `MARC-XCHPF` | ใส่เลข batch หรือสร้างใหม่ด้วย `MSC1N` |
| `M7 046` No storage locations/batches found for material & & & | ใน plant ที่ใส่ไม่มีสต็อกให้เลือก | `MCHB-CLABS`, `MARD-LABST` | ตรวจว่าใส่ plant ถูกหรือไม่ แล้วดูยอดใน `MMBE` |
| `M7 216` Enter shelf life expiration date | วัสดุตัวนี้คุมวันหมดอายุ | `MARA-MHDRZ`, `MARA-MHDHB` | ใส่วันหมดอายุ หรือใส่วันผลิตถ้าข้อความขอวันผลิต (`M7 217`) |
| `M7 175` Maintain serial numbers for total quantity | วัสดุคุม serial number แต่ใส่เลขไม่ครบตามจำนวน | `MARC-SERNP` | ใส่ให้ครบในแท็บ Serial Numbers |
| `M7 172` Serial number management only allows whole numbers | วัสดุคุม serial number แต่จำนวนที่ใส่มีทศนิยม | หน่วยและจำนวนในรายการ | ใส่เป็นจำนวนเต็มของ Base Unit |
| `M7 092` Material &1 has status &3 in plant &2 | material status ห้ามหรือเตือนงานคลัง | `MARC-MMSTA`, `T141-DBEST` | ถามคนที่ใส่ status ก่อน แล้วค่อยถอด (บทที่ 15) |
| `M7 100` Material & & & blocked due to a physical inventory | วัสดุอยู่ระหว่างตรวจนับ | `MARD-SPERR` | ลงผลนับใน `MI07` หรือยกเลิกใบนับ |
| `M7 127` Material & & & flagged for deletion | วัสดุถูกใส่ deletion flag แล้ว | `MARC-LVORM`, `MARD-LVORM` | ถ้ายังใช้อยู่ ให้เอา flag ออกใน `MM06` |
| `M7 036` No goods receipt possible for purchase order & & | PO ไม่มีรายการที่ยังรับได้ เช่น รับครบแล้ว ถูกลบ หรือยังไม่อนุมัติ | `EKPO-ELIKZ`, `EKPO-WEPOS`, `EKPO-LOEKZ` | เปิด `ME23N` ดูสถานะอนุมัติ (release) และประวัติการรับของ |
| `M7 022` & exceeded by & & & | รับเกินจำนวนใน PO มากกว่าขีดที่ตั้งไว้ (tolerance) | `EKPO-UEBTO`, `MARA-EKWSL` | ให้จัดซื้อแก้จำนวนหรือ tolerance ใน PO |
| `M7 026` Unit of measure & is not convertible to stockkeeping unit & | วัสดุยังไม่มีหน่วยที่ใช้รับหรือเบิก | `MARM-MEINH` | เพิ่มหน่วยใน MM02 > Additional Data |
| `M7 303` Moving average price & becomes unrealistic: & | ราคาเฉลี่ยใหม่ต่างจากเดิมมาก มักเพราะราคากับจำนวนเป็นคนละหน่วย | `MBEW-VERPR`, `MBEW-PEINH` | อย่ากด Enter ผ่าน ให้ตรวจหน่วย ราคา และ price unit ใน PO ก่อน |
| `M7 314` Valuated stock becomes negative: & | เบิกมากกว่ายอดที่ลงรับไว้ | `MBEW-LBKUM` | ลงใบรับของที่ค้างอยู่ก่อน แล้วค่อยเบิก |
| `M7 206` Material & not managed in stock on quantity basis | วัสดุประเภท NLAG ไม่คุมจำนวน จึงรับเข้าสต็อกไม่ได้ | `T134M-MENGU` | ซื้อโดยใส่ account assignment ใน PO เช่น cost center |
| `M7 415` Material type & is not entered for valuation area & | plant ใหม่ยังไม่ได้ตั้งว่า Material Type นี้คุมจำนวนและมูลค่าหรือไม่ | `T134M-BWKEY` | ให้ IT ตั้งใน `OMS2` ปุ่ม Quantity/value updating |
| `M7 115` Back-posting only poss. w. same val. class | กำลังลงย้อนงวด แต่ Valuation Class ของงวดก่อนกับงวดนี้ไม่เหมือนกัน | `MBEWH-BKLAS` | ลงด้วยวันที่ของงวดปัจจุบัน (บทที่ 15) |
| `M7 120` You have no authorization for this transaction in plant & | ไม่มีสิทธิ์รับจ่ายของใน plant นั้น | `SU53` | ขอสิทธิ์ M_MSEG_WWA ถ้าเป็นการรับของตาม PO ขอ M_MSEG_WWE |
| `M7 121` You have no authorization for this transaction with movement type & | ไม่มีสิทธิ์ใช้ movement type นั้น | `SU53` | ขอสิทธิ์ M_MSEG_BWA ถ้าเป็นการรับของตาม PO ขอ M_MSEG_BWE |

::: case อ่าน M7 021 ให้ถูก
คลังเบิกเหล็ก 1,500 KG จาก RM01 แล้วขึ้น "Deficit of SL Unrestricted-use 200 KG : RM-STEEL-001 1000 RM01" แปลว่าที่ plant 1000 คลัง RM01 ของที่เบิกได้ยังขาดอีก 200 KG เมื่อเปิด `MMBE` อาจเห็นยอดรวมครบ 1,500 KG แต่อยู่ที่ RM01 แค่ 1,300 KG อีก 200 KG รอตรวจอยู่ (Quality Inspection) หรืออยู่ที่คลัง SF01 ให้ปล่อยผลตรวจหรือโอนเข้า RM01 ก่อน แล้วค่อยเบิก อย่าขอให้ IT เปิด negative stock เพื่อให้ผ่าน เพราะยอดในระบบจะไม่ตรงกับของจริง

ถ้าในข้อความมีคำว่า prev. แปลว่าของขาดในงวดก่อน เพราะเอกสารใบนั้นลงวันที่ย้อนงวด [@help-3362168215]
:::

## ข้อความตอนตั้งหนี้และหาบัญชี

class M8 [@ds-m8], KI, F5 และ C+ กลุ่มนี้ส่วนใหญ่ต้องให้บัญชีหรือจัดซื้อแก้

| ข้อความ | สาเหตุ | ตรวจที่ไหน | แก้อย่างไร |
|---|---|---|---|
| `M8 082` Price too high (tolerance limit of & & exceeded) หรือ `M8 083` Price too high (tolerance limit of & % exceeded) | ราคาในใบแจ้งหนี้สูงกว่า PO เกินขีดที่ตั้งไว้ (tolerance) 082 คือเกินจำนวนเงิน 083 คือเกินเปอร์เซ็นต์ | ราคาใน PO กับในใบแจ้งหนี้ | ให้จัดซื้อยืนยันราคาก่อนจ่าย ขีดที่ตั้งไว้ดูใน `OMR6` (บทที่ 16) |
| `M8 504` Quantity invoiced greater than goods receipt quantity | ใบแจ้งหนี้มีจำนวนมากกว่าที่รับของแล้ว | แท็บ Purchase Order History ใน `ME23N` | ให้คลังลงรับของให้ครบก่อน หรือแจ้งผู้ขายถ้าวางบิลเกิน |
| `M8 573` Material & & & blocked | มีคนเปิด MM02 หรือกำลังรับของของวัสดุตัวเดียวกัน | `SM12` | รอสักครู่แล้วลองใหม่ |
| `M8 345` Price change not allowed, due to negative stock | สต็อกติดลบอยู่ตอนที่จะเปลี่ยนราคา | `MBEW-LBKUM` | ลงรับของที่ค้างให้สต็อกเป็นบวกก่อน |
| `M8 147` Account determination for entry & not possible | ยังไม่ได้ผูกบัญชีให้ Valuation Class นี้กับรายการแบบนี้ | `T030-KTOSL`, `T030-BKLAS`, `MBEW-BKLAS` | ให้บัญชีเพิ่มใน `OBYC` หรือแก้ Valuation Class ถ้าใส่ผิด (ดูวิธีอ่านใต้ตาราง) |
| `C+ 106` Account determination for material &3 &2 not maintained | สาเหตุเดียวกับ `M8 147` แต่ขึ้นจาก Material Ledger | `OBYC` | ให้บัญชีเพิ่มบัญชีใน `OBYC` |
| `KI 235` Account & requires an assignment to a CO object | บัญชีนี้เป็นบัญชีค่าใช้จ่าย แต่เอกสารไม่มี cost center หรือ order | ช่อง cost center ในเอกสาร และ `OKB9` | ใส่ cost center ในเอกสาร หรือให้ CO ตั้งค่าเริ่มต้นใน `OKB9` |
| `F5 507` G/L account & is not defined in chart of accounts & | `OBYC` อ้างเลขบัญชีที่ยังไม่มีในผังบัญชี | `SKA1-SAKNR` | ให้บัญชีสร้างบัญชีนั้น หรือแก้เลขใน `OBYC` |

ถ้าขึ้น `M8 147` ให้จดค่าที่ระบบเติมมา เช่น INT GBB 0001 VBR 3000 บัญชีใช้ค่าชุดนี้ค้นใน `OBYC` ได้ทันที ค่าเรียงตามลำดับคือ chart of accounts, transaction key, valuation grouping code, account modifier และ Valuation Class [@ds-t030]

ให้ตรวจ Valuation Class ซึ่งเป็นค่าสุดท้ายก่อน ลองดูวัสดุตัวอื่นที่ใช้ 3000 เหมือนกันว่าลงรายการแบบเดียวกันได้หรือไม่ ถ้าลงไม่ได้ทุกตัว แปลว่า `OBYC` ยังไม่มีบัญชีของ 3000 ให้บัญชีเพิ่ม ถ้าไม่มีใครใช้ 3000 กับงานแบบนี้เลย แปลว่าวัสดุตัวนี้อาจใส่ Valuation Class ผิด ความหมายของ transaction key แต่ละตัวอยู่ในบทที่ 18

## ข้อความฝั่งขายและจัดส่ง

class V1, VL และ VF [@ds-v1; @ds-vl]

| ข้อความ | สาเหตุ | ตรวจที่ไหน | แก้อย่างไร |
|---|---|---|---|
| `V1 382` Material &1 is not defined for sales org.&2, distr.chan.&3, language &4 | ยังไม่มี Sales view ของ sales org และ channel นั้น หรือไม่มีคำอธิบายในภาษาของลูกค้า | `MVKE-VKORG`, `MVKE-VTWEG`, `MAKT-SPRAS` | เพิ่ม Sales view ด้วย MM01 หรือเพิ่มคำอธิบายด้วย MM02 |
| `V1 320` No item category available (Table T184 &1 &2 &3 &4) | Item Category Group ของวัสดุใช้กับใบขายชนิดนี้ไม่ได้ | `MVKE-MTPOS` | แก้ใน Sales: sales org. 2 หรือให้ทีม SD เพิ่มในตาราง T184 |
| `V1 391` Material &1 does not exist in plant &2 / country &3 | วัสดุยังไม่ได้สร้างที่ plant ที่จะส่งของ | `MVKE-DWERK`, `MARC-WERKS` | สร้างข้อมูลของ plant นั้นด้วย MM01 หรือแก้ Delivering Plant ถ้าใส่ผิด |
| `V1 028` Material &1 has status: &2 | มี sales status ห้ามหรือเตือนไว้ | `MVKE-VMSTA`, `MARA-MSTAV` | ถามฝ่ายขายว่าใส่ไว้ทำไม (บทที่ 15) |
| `V1 384` Sales unit &1 is not defined for item &2 | วัสดุยังไม่มีหน่วยขายที่ใส่ในใบขาย | `MARM-MEINH`, `MVKE-VRKME` | เพิ่มหน่วยใน MM02 > Additional Data |
| `V1 801` Pricing error: Mandatory condition & is missing | ยังไม่มีราคาขายของวัสดุนี้ | `VK13` | ให้ฝ่ายขายใส่ราคาใน `VK11` ราคาใน Accounting 1 ไม่ใช่ราคาขาย |
| `VF 096` The material tax classification is missing in transaction & & | ช่องภาษีขายของวัสดุยังว่าง | `MLAN-TAXM1` | กรอก Tax classification ใน Sales: sales org. 1 |
| `VF 051` Document & saved (error in account determination) | บันทึกใบแจ้งหนี้แล้วแต่ยังไม่เข้าบัญชี มักเพราะ Account Assignment Group ว่าง | `MVKE-KTGRM` | กรอกใน Sales: sales org. 2 แล้วให้ฝ่ายขายปล่อยใบแจ้งหนี้เข้าบัญชีใหม่ |
| `V1 192` Serial number profile is missing for material &1 in plant &2 | ใบขายต้องใช้ serial number แต่วัสดุยังไม่มี serial profile | `MARC-SERNP` | กรอกใน Sales: General/Plant |
| `VL 095` Material & has status: & (delivery is not allowed) | sales status ห้ามส่งของ | `MVKE-VMSTA`, `TVMS-SPVBJ` | ถามฝ่ายขายก่อนถอด (บทที่ 15) |
| `VL 150` Only & & of material & & available | ของใน Storage Location ที่จะหยิบไม่พอ | `CO09`, `MMBE` | โอนของมาเพิ่ม หรือแบ่งส่ง |
| `VL 412` Material & does not exist in storage location & & | วัสดุยังไม่ได้เปิดใน Storage Location นั้น | `MARD-LGORT` | เพิ่ม Storage Location ด้วย MM01 |
| `VL 607` For plant &, material type & is not defined in Table T134W | plant ใหม่ยังไม่ได้ตั้งค่าให้ Material Type นี้ | `T134W-MTART` | ให้ IT เพิ่มใน customizing |

## MRP ไม่เสนออะไรเลย

อาการนี้มักไม่มีข้อความ error ให้เปิด `MD04` ใส่วัสดุกับ plant แล้วดูก่อนว่ามีความต้องการ เช่น ใบขายหรือใบสั่งผลิต ขึ้นมาหรือไม่ จากนั้นไล่ตามผัง

```flow
caption: ลำดับการตรวจเมื่อ MRP ไม่เสนอซื้อหรือเสนอผลิต
nodes:
  - {id: q1, at: [0, 0], t: "MD04 มี ความต้องการไหม", k: dec}
  - {id: a1, at: [1, 0], t: "ปัญหาอยู่ต้นทาง", s: "SO, BOM, plant ผิด", k: doc}
  - {id: q2, at: [0, 1], t: "Available Qty ติดลบไหม", k: dec}
  - {id: a2, at: [1, 1], t: "ไม่ต้องแก้", s: "สต็อกหรือ PO พอแล้ว", k: proc}
  - {id: q3, at: [0, 2], t: "MRP Type เป็น ND ไหม", k: dec}
  - {id: a3, at: [1, 2], t: "MM02 MRP 1", s: "ใส่ PD หรือ VB", k: sap}
  - {id: q4, at: [0, 3], t: "มี status หรือวันเลิกใช้ไหม", k: dec}
  - {id: a4, at: [1, 3], t: "61 130, 61 229", s: "บทที่ 15", k: warn}
  - {id: q5, at: [0, 4], t: "มีใน planning file ไหม", s: "MD21", k: dec}
  - {id: a5, at: [1, 4], t: "MD20 สร้างแถว", s: "แล้วรัน MD02", k: sap}
edges:
  - [q1, a1, ไม่มี]
  - [q1, q2, มี]
  - [q2, a2, ไม่ติดลบ]
  - [q2, q3, ติดลบ]
  - [q3, a3, ใช่]
  - [q3, q4, ไม่ใช่]
  - [q4, a4, ใช่]
  - [q4, q5, ไม่]
  - [q5, a5, ไม่มี]
```

Planning file คือรายชื่อวัสดุที่ MRP ต้องวางแผน เมื่อวัสดุมีข้อมูล MRP และ MRP Type ที่ใช้ได้ ระบบใส่ชื่อในรายการนี้ให้เอง ถ้ารัน MRP แบบ net change ระบบจะวางแผนเฉพาะตัวที่มีเครื่องหมายว่ามีอะไรเปลี่ยนไปตั้งแต่รอบก่อน [@help-9b97b653] ถ้าตรวจครบทุกข้อแล้วยังไม่มีใบเสนอซื้อ ให้ถาม IT ว่า job MRP ของ plant นั้นรันจริงหรือไม่

class 61 กับ CO, 29, CK [@ds-61]

| ข้อความ | สาเหตุ | ตรวจที่ไหน | แก้อย่างไร |
|---|---|---|---|
| `61 004` Material & does not exist in plant & | วัสดุยังไม่ได้สร้างที่ plant นั้น | `MARC-WERKS` | สร้างข้อมูลของ plant นั้นด้วย MM01 |
| `61 008` Material &1 &2 &3 is not planned automatically | MRP Type เป็น ND คือไม่ให้ MRP วางแผน | `MARC-DISMM` | ถ้าต้องการให้วางแผน เปลี่ยน MRP Type ใน MRP 1 (บทที่ 8) |
| `61 104` MRP controller & does not exist for plant & | MRP Controller ในวัสดุถูกลบไปแล้ว หรือเป็นรหัสของ plant อื่น | `MARC-DISPO`, `T024D-WERKS` | เลือกรหัสใหม่ใน MM02 หรือให้ทีมวางแผนสร้างใน `OMD0` |
| `61 130` Material &1 &2. Status &3 does not allow the planning run | material status ห้ามวางแผน | `T141-DDISP` | ถามคนที่ใส่ status ก่อน แล้วค่อยถอด (บทที่ 15) |
| `61 229` Material &1 &2. Status &3 allows no purchase order | material status ห้ามงานจัดซื้อ | `T141-DEINK` | ถามคนที่ใส่ status ก่อน แล้วค่อยถอด (บทที่ 15) |
| `61 139` Requirements planning is not active in plant & | plant ใหม่ยังไม่ได้เปิดใช้ MRP | `OMDU` | ให้ทีม PP เปิดให้ |
| `61 140` No planning file entry exists for this selection | วัสดุไม่อยู่ใน planning file | `MD21` | เพิ่มด้วย `MD20` แล้วรัน MRP ใหม่ |
| `61 128` Material & & cannot be procured externally | Procurement Type เป็น E แต่มีคนขอซื้อ | `MARC-BESKZ` | ถ้าต้องซื้อจริง เปลี่ยนเป็น F หรือ X |
| `61 289` Special procurement key &1 not defined in plant &2 | Special procurement key ที่ใส่ไม่มีใน plant นี้ มักเกิดจากคัดลอกจาก plant อื่น | `MARC-SOBSL`, `T460A-SOBSL` | กด F4 เลือก key ของ plant นี้ |
| `CO 070` Work scheduling data of material & is not maintained | เปิด production order โดยที่ยังไม่มี Work Scheduling view | `MARC-PSTAT` ไม่มี A | เปิด MM01 เลือก Work Scheduling |
| `29 012` BOM not found for material & & | ยังไม่มี BOM หรือมีแต่เป็นของ plant หรือ usage อื่น | `MAST-WERKS`, `MAST-STLAN` | สร้าง BOM ด้วย `CS01` |
| `29 119` For material &1, material status &2 '&3' does not allow BOM maintenance | material status ไม่ให้สร้างหรือแก้ BOM | `T141-DSTLK`, `T141-DSTLP` | ถามคนที่ใส่ status ก่อน แล้วค่อยถอด (บทที่ 15) |
| `CK 465` No price could be determined for material/batch &1 plant &2 | วัตถุดิบตัวที่ระบุยังไม่มีราคาให้ใช้คำนวณต้นทุน | `MBEW-VERPR`, `MBEW-STPRS`, `EINE-NETPR` | ใส่ราคาของวัตถุดิบตัวนั้น แล้วรัน `CK11N` ใหม่ |
| `CK 229` No routing could be determined for material & | ยังไม่มี routing | `MAPL-PLNNR` | สร้าง routing ด้วย `CA01` |

## ข้อความเรื่องงวด

| ข้อความ | งวดของใคร | ตรวจที่ไหน | แก้อย่างไร |
|---|---|---|---|
| `M7 053` Posting only possible in periods &1 and &2 in company code &3 | MM | `MARV-LFMON`, `MMRV` | แก้ Posting Date ถ้าใส่ผิด ถ้าเป็นเดือนใหม่ ให้คนที่ดูแลรัน `MMPV` |
| `M7 408` You cannot post to previous period for material & | MM | `MARV-XRUEM` | ใช้วันที่ของงวดปัจจุบัน หรือให้เปิดการลงย้อนใน `MMRV` ถ้าบัญชีอนุญาต |
| `M8 535` Allowed posting periods: & for company code & and date & | MM ตอนลงใบแจ้งหนี้ | `MARV-VMMON` | แก้ Posting Date ให้อยู่ในงวดที่ข้อความบอก |
| `F5 201` Posting period & & is not open | FI | `T001B-FRPE1`, `T001B-TOPE1` | ให้บัญชีเปิดงวดใน `OB52` |
| `F5 286` Period &/& is not open for account type & and G/L & | FI เฉพาะบัญชีบางช่วง | `T001B-MKOAR` | ให้บัญชีเปิดงวดของบัญชีนั้นใน `OB52` |
| `MM 007` You have entered an invalid period for company code & | MM ตอนรัน `MMPV` | `MARV-LFMON` | ใส่งวดที่ถัดจากงวดปัจจุบันหนึ่งงวด |
| `M7 687` Block for the period closing is active | MM ระหว่างที่มีคนรันเปลี่ยนงวด | คนที่รัน `MMPV` | รอจนรันเสร็จแล้วลองใหม่ |

งวดของ MM กับงวดของ FI ต่างกันอย่างไร และใครเป็นคนเปิด อยู่ในบทที่ 15

## อาการที่ไม่มีข้อความ

| อาการ | สาเหตุที่พบบ่อย | ตรวจอย่างไร | แก้อย่างไร |
|---|---|---|---|
| แท็บหายไป | Material Type ไม่มี view นั้น หรือผู้ใช้ไม่มีสิทธิ์ | ให้เพื่อนเปิดวัสดุเดียวกัน ถ้าเพื่อนเห็นแท็บ แปลว่าเป็นเรื่องสิทธิ์ | ไล่ตามผังในหัวข้อ "เปิด view ไม่ได้" |
| แท็บอยู่ แต่บางช่องหายไป | บริษัทตั้งให้ซ่อนช่องนั้น หรือไม่ได้ใส่ Storage Location ตอนเข้า | เข้าจอใหม่โดยใส่ Storage Location | ถ้ายังไม่เห็น ให้ IT ตรวจ field selection ใน `OMS9` |
| ช่องเป็นสีเทา | มีได้หลายสาเหตุ | ตรวจตามหัวข้อ "ช่องเป็นสีเทา" ข้างล่าง | แก้ตามสาเหตุที่พบ |
| ใส่ Copy from แล้วค่าไม่ตามมา | ไม่ได้ใส่ plant ในฝั่ง Copy from | ดูจอ Organizational Levels ว่าฝั่งขวาว่างหรือไม่ | เปิด MM01 ใหม่แล้วกรอกฝั่งขวาด้วย |
| กด Save แล้ว วันต่อมาค่ากลับเป็นของเดิม | มีระบบอื่นส่งข้อมูลมาทับ (IDoc) | `MM04` ดูชื่อผู้ใช้และ T-code ที่แก้ทีหลัง | แก้ค่าที่ระบบต้นทาง |
| กด Save ผ่าน แต่หาวัสดุไม่เจอ | การบันทึกลงฐานข้อมูลล้ม | ให้ IT เปิด `SM13` | แก้สาเหตุแล้วสร้างใหม่ |
| คำอธิบายว่างเฉพาะบางคน | ไม่มีคำอธิบายในภาษาที่คนนั้น login | `MAKT-SPRAS` | เพิ่มภาษาใน MM02 > Additional Data |
| เห็นของใน MMBE แต่เบิกไม่ได้ | ของรอตรวจ ถูก blocked อยู่คนละ Storage Location หรือเป็น special stock | เปิด `MMBE` แล้วดูยอดแยกทุกระดับ | ปล่อยผลตรวจ หรือโอนมาที่คลังที่จะเบิก |
| ราคาใน PO ผิดเป็นพันเท่า | price unit ใน info record ไม่ตรงกับหน่วยของราคา | `EINE-PEINH`, `EINE-BPRME` | แก้ใน `ME12` |
| MRP เสนอจำนวนที่ไม่ตรงกับที่ขาด | Lot Size, Rounding Value หรือ Safety Stock ปรับจำนวนให้ | `MD04` ดับเบิลคลิกบรรทัดที่ระบบเสนอ | ทบทวนค่าใน MRP 1 และ MRP 2 (บทที่ 8) |
| MRP เสนอซื้อทั้งที่ควรผลิตเอง | Procurement Type เป็น X หรือ F | `MARC-BESKZ` | แก้ใน MRP 2 |
| กด F4 ที่ Valuation Class แล้วไม่มีรายการ | Material Type ยังไม่ได้ผูกกับกลุ่มของ Valuation Class (account category reference) | `T134-KKREF` | ให้บัญชีตั้งใน `OMSK` |
| วัสดุใหม่ไม่ขึ้นใน MB52 | ยังไม่เคยรับของ และติ๊ก No Zero Stock Lines ไว้ | เอาเครื่องหมายออกแล้วเรียกใหม่ | ไม่ต้องแก้ เมื่อรับของแล้วจะขึ้นเอง |
| เพิ่ม plant ครบแล้ว แต่ MIGO ยังขึ้น error เดิม | เปิดจอ MIGO ค้างไว้ตั้งแต่ก่อนเพิ่มข้อมูล | พิมพ์ `/nMIGO` เพื่อเข้าใหม่ | แก้ material master แล้วให้เปิด MIGO ใหม่ทุกครั้ง |

### ช่องเป็นสีเทา

ช่องที่ควรแก้ได้แต่เป็นสีเทา ให้ตรวจตามลำดับนี้

1. ดูชื่อจอที่แถบบน ถ้าขึ้นว่า Display Material แปลว่าเปิดด้วย MM03 ให้ออกแล้วเปิดใหม่ด้วย MM02
2. ถ้าเป็นช่องราคาหรือยอดสต็อก ระบบเป็นคนคำนวณ จึงแก้ใน MM02 ไม่ได้ ราคาเปลี่ยนด้วย `MR21` (บทที่ 11) ส่วนยอดเปลี่ยนด้วยเอกสารรับจ่าย
3. ดูว่าบนจอมีไอคอน Material is locked หรือไม่ ถ้ามี แปลว่ามีคนล็อกช่องสำคัญของวัสดุตัวนี้ไว้ ต้องให้คนที่มีสิทธิ์พิเศษปลดให้ [@help-97e3b653]
4. ถ้าเป็นช่องใน MRP ให้ดู MRP Profile ใน MRP 1 ถ้ามีค่าอยู่ ช่องที่ profile กำหนดตายตัวจะแก้ที่วัสดุไม่ได้ ต้องเปลี่ยนหรือเอา profile ออกก่อนตามบทที่ 8 บางช่องเทาเพราะ Material Type เช่น Procurement Type ของ ROH ที่อนุญาตให้ซื้ออย่างเดียว
5. ให้เพื่อนที่ดูแล view เดียวกันเปิดวัสดุตัวเดิมด้วย MM02 ถ้าเขาแก้ได้ แปลว่าคุณไม่มีสิทธิ์แก้ ให้พิมพ์ `/nSU53` แล้วส่งภาพจอให้ทีมสิทธิ์
6. ถ้าเพื่อนก็เห็นเป็นสีเทา ให้ IT ตรวจ field selection ใน `OMS9` ว่าตั้งช่องนี้ให้ดูอย่างเดียวหรือไม่

## ส่งต่อให้คนอื่นช่วย

ถ้าแก้เองไม่ได้ ให้ส่งข้อมูลหกอย่างนี้ไปพร้อมกัน คนรับเรื่องจะเริ่มแก้ได้เลยโดยไม่ต้องถามกลับ

::: check ใบแจ้งปัญหาที่ดี
- เลขข้อความ เช่น M7 090 พร้อมข้อความเต็มที่มีค่าเติมแล้ว
- T-code และเลขเอกสารหรือเลขวัสดุ
- Plant, Storage Location, movement type, Posting Date
- ชื่อผู้ใช้และเวลาที่เกิด
- ลองกับวัสดุตัวอื่นแล้วติดเหมือนกันไหม และให้คนอื่นลองแล้วติดเหมือนกันไหม
- ภาพจอ `SU53` ถ้าเป็นเรื่องสิทธิ์
:::

ข้อที่ให้ลองกับวัสดุอื่นและให้คนอื่นลอง ช่วยบอกได้ว่าควรส่งเรื่องไปที่ใคร

| ผลที่ได้ | สาเหตุที่น่าจะเป็น | ส่งให้ใคร |
|---|---|---|
| ติดแค่วัสดุตัวเดียว | ข้อมูลใน material master | เจ้าของ view นั้น |
| ติดทุกวัสดุใน plant | งวดยังไม่เปิด หรือ customizing | IT และบัญชี |
| ติดแค่ผู้ใช้คนเดียว | สิทธิ์ | ทีมที่ดูแลสิทธิ์ |
