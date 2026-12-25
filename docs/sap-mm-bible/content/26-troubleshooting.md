# แก้ปัญหา: จากข้อความ error ถึงต้นเหตุ

ข้อความ error ใน SAP ขึ้นที่จอปลายทาง แต่ต้นเหตุมักอยู่ในแท็บที่อีกแผนกกรอก คนคลังเห็นว่ารับของไม่ได้ ทั้งที่สาเหตุคือบัญชียังไม่ใส่ Valuation Class บทนี้จัดข้อความตามจอที่มันโผล่ และบอกว่าต้องย้อนไปแก้ที่ช่องไหน ข้อความภาษาอังกฤษทุกตัวคัดจาก message class จริง เครื่องหมาย & คือที่ที่ระบบเติมค่าตอนแสดง

## อ่าน error ให้เป็นก่อน

ข้อความทุกตัวมีชื่อเต็มเป็น class กับเลขสามหลัก เช่น M7 กับ 090 คุยกับทีม IT ด้วยเลขนี้เสมอ เพราะข้อความเปลี่ยนตามภาษา แต่เลขไม่เปลี่ยน

```sapgui
caption: โอนเหล็กไปคลังบางนาแล้วติด ดับเบิลคลิกที่แถบล่างเพื่อเปิดคำอธิบาย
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
  - "กด Check ก่อน Post เสมอ จะเห็นข้อความครบทุกข้อในครั้งเดียว ไม่ใช่ทีละข้อ"
  - "สีแดงคือ error ไปต่อไม่ได้ สีเหลืองคือ warning กด Enter ผ่านได้ แต่ให้อ่านก่อน"
```

```sapgui
caption: คำอธิบายยาวบอกเลขข้อความ สาเหตุ และสิ่งที่ต้องทำ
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
  - "คัดลอกเลขนี้ส่งต่อ M7 คือ class ส่วน 090 คือเลขข้อความ"
  - "ถ้อยคำในส่วน Diagnosis และ Procedure ในรูปย่อไว้ ของจริงยาวกว่าและต่างกันตาม release"
```

ลำดับที่ใช้ได้กับทุกข้อความ

1. จดเลขข้อความ ค่าที่ระบบเติมมา (วัสดุ plant เลขเอกสาร) T-code และเวลา
2. เปิดคำอธิบายยาว อ่านช่อง Procedure ก่อน หลายเรื่องจบตรงนี้
3. ถ้าคำอธิบายสั้นเกินไป เปิด `SE91` ใส่ class กับเลข ดูข้อความเต็มและกดดู where-used ว่าโปรแกรมไหนเรียก ข้อความทั้งหมดเก็บที่ `T100` ค้นด้วย `T100-ARBGB` และ `T100-MSGNR`
4. ข้อความมีคำว่า authorization ให้พิมพ์ `/nSU53` ในจอเดิมทันที จอนี้จำแค่การตรวจสิทธิ์ที่ไม่ผ่านครั้งล่าสุด
5. ข้อความมีคำว่า locked หรือ blocked by user ให้เปิด `SM12` (บทที่ 13)
6. กด F1 ที่ช่องแล้วเลือก Technical Information จะได้ชื่อตารางและฟิลด์จริง นำไปค้นใน `SE16N`
7. บันทึกแล้วเงียบ แต่ข้อมูลไม่เข้า ให้ IT ดู `SM13` ว่า update ล้มหรือไม่ ถ้าจอหลุดเป็นหน้า dump ดู `ST22`

```sapgui
caption: SU53 บอก authorization object และค่าที่ขาด ส่งภาพนี้ให้ทีมสิทธิ์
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
  - "ชื่อ object บอกเรื่องที่ขาด ตัวนี้คือสิทธิ์ระดับ plant"
  - "02 = change อ่านรวมได้ว่า คนนี้แก้ข้อมูลของ plant 1100 ไม่ได้ (รายละเอียดในบทที่ 25)"
```

::: tip ชนิดของข้อความเปลี่ยนได้
ข้อความเดียวกันอาจเป็น error ที่บริษัทหนึ่ง แต่เป็น warning อีกบริษัท ฝั่ง inventory ตั้งที่ `OMCQ` [@help-3362168395] ฝั่งตรวจใบแจ้งหนี้ตั้งที่ `OMRM` ฝั่งจัดซื้อตั้งใน customizing ของ Purchasing เก็บที่ `T160M` อย่าลดระดับ error เป็น warning เพื่อให้งานผ่าน ถ้ายังไม่รู้ว่ามันกันอะไรไว้
:::

## เปิด view ไม่ได้

```flow
caption: ไล่จากบนลงล่าง ข้อไหนพาไปทางขวาให้แก้ตรงนั้นก่อน
nodes:
  - {id: q1, at: [0, 0], t: "Material Type นี้ มี view นั้นไหม", k: dec}
  - {id: a1, at: [1, 0], t: "ตั้งใน OMS2", s: "หรือเลือก type ผิด", k: warn}
  - {id: q2, at: [0, 1], t: "เคยสร้าง view ใน plant นี้ไหม", k: dec}
  - {id: a2, at: [1, 1], t: "MM01 extend", s: "M3 351, 354, 355", k: sap}
  - {id: q3, at: [0, 2], t: "SU53 ฟ้องสิทธิ์ไหม", k: dec}
  - {id: a3, at: [1, 2], t: "ขอสิทธิ์", s: "M_MATE_STA, M_MATE_WRK", k: doc}
  - {id: q4, at: [0, 3], t: "จอเลือก view ไม่ขึ้น", k: dec}
  - {id: a4, at: [1, 3], t: "เรียกจอเลือก view", s: "ปุ่ม Select View(s)", k: sap}
  - {id: end, at: [0, 4], t: "ตรวจ OMT3E", s: "ผู้ใช้ได้จอชุดไหน", k: proc}
edges:
  - [q1, a1, ไม่มี]
  - [q1, q2, มี]
  - [q2, a2, ไม่เคย]
  - [q2, q3, เคย]
  - [q3, a3, ฟ้อง]
  - [q3, q4, ไม่]
  - [q4, a4, ใช่]
  - [q4, end, ไม่ใช่]
```

ข้อแรกดูที่ `T134-PSTAT` ซึ่งเก็บรหัส view ที่ type นั้นเปิดได้ ข้อสองดูที่ `MARA-VPSTA` (ทั้งตัว) กับ `MARC-PSTAT` (ต่อ plant) ความหมายของรหัสอยู่ในบทที่ 5 ส่วนลำดับแท็บที่แต่ละคนเห็นตั้งใน `OMT3E` ตามผู้ใช้ Material Type T-code และ Industry Sector [@help-3363506423]

```sapgui
caption: พิสูจน์ใน SE16N ว่า plant ไหนมี view อะไร โดยไม่ต้องเปิด MM03 ทีละแท็บ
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
        - {c: [RM-STEEL-001, "1100", {v: L, n: 2}, "", ""], sel: true}
status: {k: S, t: ""}
notes:
  - "plant 1000 มี Purchasing (E), MRP (D), Storage (L), Accounting (B), Costing (G)"
  - "plant 1100 มีแค่ Storage ไม่มี E จึงติด `ME 046` ไม่มี B จึงติด `ME 047` และ `M7 090`"
```

## ข้อความใน MM01, MM02, MM03

class M3, MM และ MG [@ds-m3; @ds-mm; @ds-mg]

| ข้อความ | ต้นเหตุ | ตรวจที่ | แก้ |
|---|---|---|---|
| `M3 351` Material & not maintained in plant & | เปิด MM02/MM03 ใน plant ที่ยังไม่ extend | `MARC-WERKS` | MM01 ใส่ plant นั้น |
| `M3 352` Material & in SLoc & of plant & not maintained | ใส่ Storage Location ที่ยังไม่มีแถว | `MARD-LGORT` | MM01 หรือเว้นช่อง SLoc |
| `M3 354` Valuation & & not maintained for material & | ไม่มี Accounting view | `MBEW-BWKEY` | MM01 เลือก Accounting 1 |
| `M3 355` Sales org. & dist. channel & not maintained for mat. | ไม่มี Sales view ของช่องทางนั้น | `MVKE-VKORG`, `MVKE-VTWEG` | MM01 เลือก Sales |
| `M3 195` No selectable view exists | ไม่มีสิทธิ์กับ view ใดเลย หรือ type ไม่มี view ที่ขอ | `SU53`, `T134-PSTAT` | ขอสิทธิ์ หรือเปลี่ยน type |
| `M3 180` Valuation class & not allowed for material type & | คลาสอยู่คนละ account category reference | `T134-KKREF`, `T025-KKREF` | ใช้คลาสที่ F4 แสดง ถ้าต้องเพิ่มใช้ `OMSK` |
| `M3 282` MRP controller & is not defined in plant & | controller ไม่มีใน plant นี้ | `T024D-DISPO` | เลือกใหม่ หรือสร้างใน `OMD0` |
| `M3 284` Planned delivery time is 0 for ext. procured material | ลืม lead time | `MARC-PLIFZ` | ใส่ใน MRP 2 |
| `M3 285` In-house production time is 0 for material produced in-house | ลืมเวลาผลิต | `MARC-DZEIT` | ใส่ใน MRP 2 หรือ Work Scheduling |
| `M3 407` Enter a valuation class | เว้นช่อง | `MBEW-BKLAS` | ถามบัญชี |
| `M3 131` With price control V, enter a moving average price | เลือก V แต่ใส่ราคาในช่อง S | `MBEW-VERPR` | ใส่ให้ตรงช่อง |
| `M3 132` With price control S, enter a standard price | เลือก S แต่ไม่ใส่ราคา | `MBEW-STPRS` | ใส่ราคา หรือรอ costing |
| `M3 406` The costing lot size must not be smaller than the price unit | Costing Lot Size 1 แต่ Price Unit 100 | `MARC-LOSGR`, `MBEW-PEINH` | ตั้งให้ lot size ไม่น้อยกว่า |
| `M3 348` The EAN & is already used for the material & | EAN ซ้ำ | `MEAN-EAN11` | ตรวจบาร์โค้ดจริงก่อน อาจเป็นรหัสซ้ำสองตัว |
| `M3 411` Profit center & not defined in plant | profit center ผูกบริษัทอื่นหรือหมดอายุ | `KE53` | ให้ CO เพิ่มหรือเลือกใหม่ |
| `M3 189` The base unit of measure cannot be changed | มีสต็อกหรือเอกสารค้าง | ปุ่ม Display errors | บทที่ 13 |
| `M3 368` The valuation class cannot be changed | มีสต็อก PO หรือใบสั่งผลิต | ปุ่ม Display error | บทที่ 13 |
| `M3 152` Company code & is not set up for Materials Management | บริษัทยังไม่เปิดงวด MM | `MARV-BUKRS` | `OMSY` (บทที่ 15) |
| `M3 020` Material & is locked by the user & | มีคนเปิดค้าง | `SM12` | โทรหาคนนั้น |
| `M3 851` No authorization for material type & | สิทธิ์ | `SU53` | M_MATE_MAR |
| `M3 855` No authorization to process data for plant & | สิทธิ์ | `SU53` | M_MATE_WRK |
| `MG 144` The field & is defined as a required field; it does not contain an entry | ช่องบังคับว่าง มักอยู่ในแท็บที่ไม่ได้เปิด | แท็บของช่องนั้น, `OMS9` | กรอก หรือทบทวนว่าควรบังคับไหม |
| `MM 104` Material has no base unit of measure | วัสดุโหลดเข้ามาไม่ครบ | `MARA-MEINS` | แก้ที่ไฟล์โหลด (บทที่ 24) |

## ข้อความฝั่งจัดซื้อ

class ME, 06 และ MEPO [@ds-me; @ds-06] เลขในวงเล็บคือข้อความความหมายเดียวกันจากโปรแกรมจัดซื้ออีกตัว

| ข้อความ | ต้นเหตุ | ตรวจที่ | แก้ |
|---|---|---|---|
| `ME 034` Plant & not created for material & | ยังไม่ extend plant | `MARC-WERKS` | MM01 |
| `ME 046` Material & not maintained by Purchasing (`06 771`) | ไม่มี Purchasing view ใน plant | `MARC-PSTAT` ไม่มี E | MM01 เลือก Purchasing |
| `ME 047` Material & not maintained by accounting department (`06 772`) | ไม่มี Accounting 1 | `MBEW` | MM01 หรือใส่ account assignment ถ้าไม่เข้าสต็อก |
| `ME 054` Material &1 has status "&3" in plant &2 (`ME 053`) | material status กันจัดซื้อ | `MARC-MMSTA`, `MARA-MSTAE`, `T141-DEINK` | ถามเจ้าของว่าใส่ไว้ทำไมก่อนถอด |
| `ME 051` Material & flagged for deletion (`06 850`) | มี deletion flag | `MARA-LVORM`, `MARC-LVORM` | ใช้ตัวแทน หรือถอดใน `MM06` |
| `ME 062` Account assignment mandatory for material & | type นี้ไม่คุมมูลค่าหรือไม่คุมจำนวนใน plant เช่น UNBW, NLAG | `T134M-WERTU`, `T134M-MENGU` | ใส่ category K กับ cost center ถ้าเป็นของที่ต้องมีมูลค่าในสต็อก แปลว่าเลือก type ผิด หรือ plant ใหม่ยังไม่ตั้ง Quantity/value updating ใน `OMS2` [@help-3362167843] |
| `ME 050` External procurement not defined for material & (`06 309`) | type ห้ามซื้อภายนอก | `T134-BSEXT` | ใช้วัสดุอื่น หรือแก้ใน `OMS2` |
| `ME 092` Material & mainly procured internally | Procurement Type E | `MARC-BESKZ` | ถ้าซื้อจริงให้เปลี่ยนเป็น X |
| `MEPO 040` Order unit &1 cannot be converted into base unit &2 (`06 739`) | ไม่มีอัตราแปลง | `MARM-UMREZ`, `MARM-UMREN` | MM02 Additional Data > Units of measure |
| `06 156` Order unit in PO differs from order unit in info record | เปลี่ยน Order Unit ในวัสดุแล้วไม่แก้ info record | `EINA-MEINS` | `ME12` |
| `06 207` Effective price is &1 &2, material price is &3 &4 | ราคา PO ห่างจากราคาในวัสดุเกิน tolerance | `MBEW-PEINH`, `EINE-PEINH` | ตรวจ price unit ก่อน มักใส่ต่อ 1 กับต่อ 1,000 สลับกัน |
| `06 215` Please enter net price | ไม่มี info record และไม่เคยซื้อ | `ME13`, `ME1M` | ใส่ราคา แล้วสร้าง info record |
| `06 722` Material & not included in source list despite source list requirement | ติ๊ก Source list ในวัสดุแต่ไม่มีรายการ | `MARC-KORDB`, `EORD-MATNR` | `ME01` |
| `06 883` Procurement of material & blocked for quality reasons | QM in procurement เปิดอยู่ แต่ไม่มี quality info record ที่ปล่อย | `MARA-QMPUR` | `QI01` ให้ฝ่าย QM ปล่อย |
| `ME 371` No checking group entered in master record for material | ใช้ STO แต่ไม่มี Availability Check | `MARC-MTVFP` | ใส่ใน MRP 3 หรือ Sales: General/Plant |
| `ME 113` In case of split valuation, please enter a valuation type | วัสดุตีราคาแยก | `MBEW-BWTTY` | ใส่ Valuation Type ใน PO item |

## ข้อความตอนรับ เบิก โอน

class M7 [@ds-m7] ก่อนอ่านทีละตัว ใช้ผังนี้หาว่าติดชั้นไหน

```flow
caption: รับของไม่ได้ ไล่จากเรื่องที่กระทบทุกคนลงมาถึงเรื่องของวัสดุตัวเดียว
nodes:
  - {id: q1, at: [0, 0], t: "งวดเปิดไหม", s: "M7 053, F5 201", k: dec}
  - {id: a1, at: [1, 0], t: "MMPV หรือ OB52", s: "บทที่ 15", k: sap}
  - {id: q2, at: [0, 1], t: "PO รับได้ไหม", s: "M7 036, M7 022", k: dec}
  - {id: a2, at: [1, 1], t: "ตรวจที่ PO", s: "release, tolerance", k: doc}
  - {id: q3, at: [0, 2], t: "มีข้อมูล บัญชีไหม", s: "M7 090, M7 232", k: dec}
  - {id: a3, at: [1, 2], t: "เพิ่ม Accounting", s: "MM01 ใส่คลาส ราคา", k: sap}
  - {id: q4, at: [0, 3], t: "ถูกกันไหม", s: "M7 092, M7 100", k: dec}
  - {id: a4, at: [1, 3], t: "status หรือใบนับ", s: "ปลดที่ต้นทาง", k: warn}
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

| ข้อความ | ต้นเหตุ | ตรวจที่ | แก้ |
|---|---|---|---|
| `M7 001` Check table &: entry & & & does not exist | ถ้าตารางที่ขึ้นคือ MARC แปลว่ายังไม่ extend ไป plant นั้น | `MARC-WERKS` | MM01 ใส่ plant นั้น |
| `M7 090` Accounting data not yet maintained for material & & | ไม่มี Accounting view ใน plant | `MBEW-BWKEY` | MM01 เลือก Accounting 1 |
| `M7 232` Maintain the valuation class in the material master first | มีแถว MBEW แต่คลาสว่าง | `MBEW-BKLAS` | MM02 |
| `M7 021` Deficit of & & & & | ของในช่องนั้นไม่พอ ไม่ใช่ของทั้ง plant | `MARD-LABST`, `MMBE` | ตรวจ SLoc, stock type, batch ที่ใส่ |
| `M7 018` Enter & | ช่องที่ต้องใช้ยังว่าง ที่เจอบ่อยคือ Storage Location | ชื่อช่องอยู่ในข้อความ, `MARC-LGFSB` | กรอกในบรรทัดนั้น ถ้าเข้าคลังเดิมทุกครั้งใส่ค่าเริ่มต้นใน MRP 2 |
| `M7 041` Enter a batch (`M7 191` ข้อความเดียวกัน) | วัสดุคุม batch | `MARC-XCHPF` | ใส่ batch หรือสร้างด้วย `MSC1N` |
| `M7 046` No storage locations/batches found for material & & & | ไม่มีสต็อกให้เลือก | `MCHB-CLABS`, `MARD-LABST` | ตรวจ plant |
| `M7 216` Enter shelf life expiration date | วัสดุคุมอายุ | `MARA-MHDRZ`, `MARA-MHDHB` | ใส่วันหมดอายุ หรือวันผลิต (`M7 217`) |
| `M7 175` Maintain serial numbers for total quantity | มี serial profile แต่ใส่เลขไม่ครบ | `MARC-SERNP` | ใส่ในแท็บ Serial Numbers |
| `M7 172` Serial number management only allows whole numbers | จำนวนมีทศนิยม | หน่วยที่ใช้รับ | รับเป็นจำนวนเต็มของ Base Unit |
| `M7 092` Material &1 has status &3 in plant &2 | material status กันคลัง | `MARC-MMSTA`, `T141-DBEST` | ถามเจ้าของ แล้วค่อยถอด |
| `M7 100` Material & & & blocked due to a physical inventory | อยู่ระหว่างนับ | `MARD-SPERR` | post ผลนับใน `MI07` หรือยกเลิกใบนับ |
| `M7 127` Material & & & flagged for deletion | มี deletion flag | `MARC-LVORM`, `MARD-LVORM` | ถอดใน `MM06` ถ้ายังใช้ |
| `M7 036` No goods receipt possible for purchase order & & | PO ไม่มีรายการให้รับ | `EKPO-ELIKZ`, `EKPO-WEPOS`, `EKPO-LOEKZ` | ดู release status และประวัติ PO |
| `M7 022` & exceeded by & & & | รับเกิน PO เกิน tolerance | `EKPO-UEBTO`, `MARA-EKWSL` | ให้จัดซื้อแก้ PO ไม่ใช่แก้วัสดุ |
| `M7 026` Unit of measure & is not convertible to stockkeeping unit & | ไม่มีหน่วยนี้ในวัสดุ | `MARM-MEINH` | เพิ่มหน่วยใน MM02 |
| `M7 303` Moving average price & becomes unrealistic: & | ราคากับจำนวนคนละหน่วย | `MBEW-VERPR`, `MBEW-PEINH` | หยุด อย่ากดผ่าน ตรวจ PO และ price unit |
| `M7 314` Valuated stock becomes negative: & | เบิกมากกว่าที่ลงรับ | `MBEW-LBKUM` | ลงรับที่ค้างก่อน |
| `M7 206` Material & not managed in stock on quantity basis | NLAG ไม่คุมจำนวน | `T134M-MENGU` | ซื้อแบบมี account assignment |
| `M7 415` Material type & is not entered for valuation area & | ยังไม่ตั้ง quantity/value updating ให้ plant ใหม่ | `T134M-BWKEY` | `OMS2` ปุ่ม Quantity/value updating |
| `M7 115` Back-posting only poss. w. same val. class | เพิ่งเปลี่ยน Valuation Class | `MBEWH-BKLAS` | ลงงวดปัจจุบัน |
| `M7 120` You have no authorization for this transaction in plant & | สิทธิ์ | `SU53` | M_MSEG_WWA รับของตาม PO ใช้ M_MSEG_WWE |
| `M7 121` You have no authorization for this transaction with movement type & | สิทธิ์ | `SU53` | M_MSEG_BWA รับของตาม PO ใช้ M_MSEG_BWE |

::: case อ่าน M7 021 ให้ถูก
ข้อความเต็มเช่น "Deficit of SL Unrestricted-use 200 KG : RM-STEEL-001 1000 RM01" แปลว่าที่ plant 1000, RM01 ขาดอีก 200 KG เปิด `MMBE` อาจเห็น 1,500 KG ครบ แต่ 1,300 อยู่ที่ RM01 และ 200 อยู่ใน Quality Inspection หรืออยู่ SF01 ของไม่ได้หาย แต่อยู่ผิดช่อง ให้ปล่อย QI หรือโอนเข้า RM01 ก่อนเบิก การไปเปิด negative stock ให้ผ่านคือการซ่อนปัญหา ถ้าในข้อความมีคำว่า prev. แปลว่าขาดในงวดก่อน เพราะกำลังลงย้อนงวด [@help-3362168215]
:::

## ข้อความตอนตั้งหนี้และหาบัญชี

class M8 [@ds-m8] กับ KI, F5 และ C+

| ข้อความ | ต้นเหตุ | ตรวจที่ | แก้ |
|---|---|---|---|
| `M8 082` Price too high (tolerance limit of & & exceeded) หรือ `M8 083` Price too high (tolerance limit of & % exceeded) | ใบแจ้งหนี้สูงกว่า PO เกินจำนวนเงิน (082) หรือเกินเปอร์เซ็นต์ (083) | PO กับใบแจ้งหนี้ | จัดซื้อยืนยันราคา tolerance อยู่ที่ `OMR6` |
| `M8 504` Quantity invoiced greater than goods receipt quantity | ยังรับไม่ครบ | ประวัติ PO | รอรับของ |
| `M8 573` Material & & & blocked | มีคนเปิด MM02 หรือกำลังรับของ | `SM12` | รอแล้วลองใหม่ |
| `M8 345` Price change not allowed, due to negative stock | สต็อกติดลบตอนเปลี่ยนราคา | `MBEW-LBKUM` | เคลียร์สต็อกติดลบก่อน |
| `M8 147` Account determination for entry & not possible | ไม่มีบัญชีสำหรับ Valuation Class นั้น | `T030-KTOSL`, `T030-BKLAS`, `MBEW-BKLAS` | `OBYC` หรือแก้คลาสในวัสดุ |
| `C+ 106` Account determination for material &3 &2 not maintained | เรื่องเดียวกันจากฝั่ง Material Ledger | `OBYC` | เพิ่มบัญชี |
| `KI 235` Account & requires an assignment to a CO object | บัญชีค่าใช้จ่ายไม่มี cost center | movement หรือ `OKB9` | ใส่ cost center หรือตั้งค่าเริ่มต้น |
| `F5 507` G/L account & is not defined in chart of accounts & | OBYC ชี้ไปบัญชีที่ไม่มี | `SKA1-SAKNR` | บัญชีสร้างหรือแก้ OBYC |

`M8 147` ค่าที่ระบบเติมมาให้คือกุญแจทั้งหมดที่ต้องใช้ เช่น INT GBB 0001 VBR 3000 อ่านทีละช่องว่า chart of accounts, transaction key, valuation grouping code, account modifier และ Valuation Class [@ds-t030] ตัวแรกที่ต้องสงสัยคือช่องสุดท้าย ถ้าวัสดุตัวอื่นคลาส 3000 ลงได้ แสดงว่าวัสดุตัวนี้ใส่คลาสผิด ถ้าทุกตัวในคลาสลงไม่ได้ จึงเป็นงานของ `OBYC` บัญชีไหนใช้กับ transaction key ไหนอยู่ในบทที่ 18

## ข้อความฝั่งขายและจัดส่ง

class V1, VL และ VF [@ds-v1; @ds-vl]

| ข้อความ | ต้นเหตุ | ตรวจที่ | แก้ |
|---|---|---|---|
| `V1 382` Material &1 is not defined for sales org.&2, distr.chan.&3, language &4 | ไม่มี Sales view ของช่องทางนั้น หรือไม่มีคำอธิบายภาษาลูกค้า | `MVKE`, `MAKT-SPRAS` | MM01 เลือก Sales, MM02 เพิ่มภาษา |
| `V1 320` No item category available (Table T184 &1 &2 &3 &4) | Item Category Group ไม่เข้ากับชนิดใบขาย | `MVKE-MTPOS` | แก้ใน Sales: Sales Org. 2 หรือให้ SD เพิ่มแถว T184 |
| `V1 391` Material &1 does not exist in plant &2 / country &3 | Delivering Plant ยังไม่ extend | `MVKE-DWERK`, `MARC-WERKS` | MM01 ที่ plant ส่ง |
| `V1 028` Material &1 has status: &2 | sales status | `MVKE-VMSTA`, `MARA-MSTAV` | ถามฝ่ายขาย |
| `V1 384` Sales unit &1 is not defined for item &2 | ไม่มีหน่วยขาย | `MARM-MEINH`, `MVKE-VRKME` | เพิ่มหน่วย |
| `V1 801` Pricing error: Mandatory condition & is missing | ไม่มีราคาขาย | `VK13` | `VK11` ไม่ใช่ราคาในวัสดุ |
| `VF 096` The material tax classification is missing in transaction & & | ช่องภาษีว่าง | `MLAN-TAXM1` | Sales: Sales Org. 1 |
| `VF 051` Document & saved (error in account determination) | Account Assignment Group ว่าง | `MVKE-KTGRM` | Sales: Sales Org. 2 แล้วปล่อยเข้าบัญชีใหม่ |
| `V1 192` Serial number profile is missing for material &1 in plant &2 | ใบขายต้องใช้ serial | `MARC-SERNP` | Sales: General/Plant |
| `VL 095` Material & has status: & (delivery is not allowed) | sales status กัน delivery | `MVKE-VMSTA`, `TVMS-SPVBJ` | ถามฝ่ายขายก่อนถอด (บทที่ 15) |
| `VL 150` Only & & of material & & available | ของไม่พอใน SLoc ที่หยิบ | `CO09`, `MMBE` | โอนของหรือแบ่งส่ง |
| `VL 412` Material & does not exist in storage location & & | ไม่มีแถว MARD | `MARD-LGORT` | MM01 เพิ่ม SLoc |
| `VL 607` For plant &, material type & is not defined in Table T134W | plant ใหม่ยังไม่ตั้ง material type | `T134W-MTART` | ให้ทีม MM ตั้ง customizing |

## MRP ไม่เสนออะไรเลย

อาการนี้มักไม่มีข้อความสีแดง เริ่มที่ `MD04` ว่าเห็นความต้องการหรือไม่

```flow
caption: MRP เงียบ ให้ถามทีละข้อจาก MD04
nodes:
  - {id: q1, at: [0, 0], t: "MD04 เห็น ความต้องการไหม", k: dec}
  - {id: a1, at: [1, 0], t: "ปัญหาอยู่ต้นทาง", s: "SO, BOM, plant ผิด", k: doc}
  - {id: q2, at: [0, 1], t: "Available Qty ติดลบไหม", k: dec}
  - {id: a2, at: [1, 1], t: "ระบบถูกแล้ว", s: "ของหรือ PO พอ", k: proc}
  - {id: q3, at: [0, 2], t: "MRP Type เป็น ND", k: dec}
  - {id: a3, at: [1, 2], t: "MM02 MRP 1", s: "ใส่ PD หรือ VB", k: sap}
  - {id: q4, at: [0, 3], t: "status หรือ effective-out กัน", k: dec}
  - {id: a4, at: [1, 3], t: "61 130, 61 229", s: "บทที่ 15", k: warn}
  - {id: q5, at: [0, 4], t: "มีในไฟล์ planning", s: "MD21", k: dec}
  - {id: a5, at: [1, 4], t: "MD20 สร้างแถว", s: "แล้วรัน MD02", k: sap}
edges:
  - [q1, a1, ไม่เห็น]
  - [q1, q2, เห็น]
  - [q2, a2, ไม่ติดลบ]
  - [q2, q3, ติดลบ]
  - [q3, a3, ใช่]
  - [q3, q4, ไม่ใช่]
  - [q4, a4, ใช่]
  - [q4, q5, ไม่]
  - [q5, a5, ไม่มี]
```

วัสดุที่มีข้อมูล MRP และ MRP Type ที่ใช้ได้ ระบบใส่ใน planning file ให้เอง การรันแบบ net change วางแผนเฉพาะตัวที่มีเครื่องหมายในไฟล์นี้ [@help-9b97b653] ถ้าผ่านทุกข้อแล้วยังเงียบ ให้ดูว่า job MRP ของ plant รันจริงหรือไม่ และรันด้วย plant ใด

class 61 กับ CO, 29, CK [@ds-61]

| ข้อความ | ต้นเหตุ | ตรวจที่ | แก้ |
|---|---|---|---|
| `61 004` Material & does not exist in plant & | ไม่มี MARC | `MARC-WERKS` | MM01 |
| `61 008` Material &1 &2 &3 is not planned automatically | MRP Type ND | `MARC-DISMM` | เปลี่ยน type ถ้าต้องวางแผน |
| `61 104` MRP controller & does not exist for plant & | controller ถูกลบหรือคนละ plant | `MARC-DISPO`, `T024D-WERKS` | MM02 หรือ `OMD0` |
| `61 130` Material &1 &2. Status &3 does not allow the planning run | material status | `T141-DDISP` | บทที่ 15 |
| `61 139` Requirements planning is not active in plant & | plant ใหม่ยังไม่เปิด MRP | `OMDU` | ทีม PP เปิด |
| `61 140` No planning file entry exists for this selection | ไม่มีแถวในไฟล์ | `MD21` | `MD20` |
| `61 128` Material & & cannot be procured externally | Procurement Type E แต่ขอซื้อ | `MARC-BESKZ` | แก้เป็น F หรือ X |
| `61 289` Special procurement key &1 not defined in plant &2 | คัดลอกจาก plant อื่น | `MARC-SOBSL`, `T460A-SOBSL` | เลือก key ของ plant นี้ |
| `CO 070` Work scheduling data of material & is not maintained | เปิด production order โดยไม่มี view | `MARC-PSTAT` ไม่มี A | MM01 เลือก Work Scheduling |
| `29 012` BOM not found for material & & | ไม่มี BOM หรือคนละ plant/usage | `MAST-WERKS`, `MAST-STLAN` | `CS01` |
| `29 119` For material &1, material status &2 '&3' does not allow BOM maintenance | material status | `T141-DSTLK` | บทที่ 15 |
| `CK 465` No price could be determined for material/batch &1 plant &2 | วัตถุดิบไม่มีราคาตาม valuation variant | `MBEW-VERPR`, `MBEW-STPRS`, `EINE-NETPR` | ใส่ราคาก่อนรัน `CK11N` ใหม่ |
| `CK 229` No routing could be determined for material & | ไม่มี routing | `MAPL-PLNNR` | `CA01` |

## ข้อความเรื่องงวด

| ข้อความ | งวดของใคร | ตรวจที่ | แก้ |
|---|---|---|---|
| `M7 053` Posting only possible in periods &1 and &2 in company code &3 | MM | `MARV-LFMON`, `MMRV` | แก้ Posting Date หรือรัน `MMPV` |
| `M7 408` You cannot post to previous period for material & | MM | `MARV-XRUEM` | `MMRV` ถ้าบัญชีอนุญาต |
| `M8 535` Allowed posting periods: & for company code & and date & | MM ฝั่งใบแจ้งหนี้ | `MARV-VMMON` | แก้ Posting Date |
| `F5 201` Posting period & & is not open | FI | `T001B-FRPE1`, `T001B-TOPE1` | บัญชีเปิดใน `OB52` |
| `F5 286` Period &/& is not open for account type & and G/L & | FI เฉพาะบัญชีบางช่วง | `T001B-MKOAR` | บัญชีเปิดบัญชีนั้น |
| `MM 007` You have entered an invalid period for company code & | MMPV | `MARV` | ใส่งวดถัดจากปัจจุบัน |
| `M7 687` Block for the period closing is active | กำลังปิดงวด | ผู้ปิดงวด | รอจนเสร็จ |

ความต่างของงวดสองชุดอยู่ในบทที่ 15

## อาการที่ไม่มีข้อความ

| อาการ | ต้นเหตุที่พบบ่อย | วิธีพิสูจน์ | แก้ |
|---|---|---|---|
| แท็บหาย | Material Type ไม่มี view นั้น หรือไม่มีสิทธิ์ | เทียบกับเพื่อนที่เห็น ถ้าเพื่อนเห็นคือสิทธิ์ | ผังข้างบน |
| ช่องหายทั้งที่แท็บอยู่ | field selection ซ่อน หรือไม่ได้ใส่ Storage Location ตอนเข้า | เข้าใหม่โดยใส่ SLoc | `OMS9` |
| ช่องเป็นสีเทา | เปิด MM03, ค่าถูกล็อกโดย type หรือ MRP Profile, มีสิทธิ์ดูอย่างเดียว | เปิดผ่าน MM02 แล้วดู `SU53` | ตามสาเหตุ |
| คัดลอกจาก Copy from แล้วค่าไม่มา | ไม่ได้ใส่ plant ฝั่ง Copy from | ดูจอ Organizational Levels | สร้างใหม่โดยกรอกฝั่งขวา |
| Save แล้วค่ากลับเป็นของเดิม | มีระบบต้นทางส่ง IDoc มาทับ | `MM04` ดู user และ T-code ที่แก้ทีหลัง | แก้ที่ระบบต้นทาง |
| Save ผ่านแต่ไม่เจอวัสดุ | update ล้ม | `SM13` | ให้ Basis ดูแล้วทำซ้ำ |
| คำอธิบายว่างเฉพาะบางคน | ไม่มีคำอธิบายในภาษาที่ login | `MAKT-SPRAS` | Additional Data เพิ่มภาษา |
| มีของใน MMBE แต่เบิกไม่ได้ | อยู่ QI, blocked, คนละ SLoc หรือเป็น special stock | `MMBE` กางทุกระดับ | โอนก่อน |
| PO ขึ้นราคาผิดเป็นพันเท่า | price unit ใน info record ไม่ตรงหน่วย | `EINE-PEINH`, `EINE-BPRME` | `ME12` |
| MRP เสนอจำนวนแปลก | Lot Size, Rounding Value หรือ Safety Stock | `MD04` ดับเบิลคลิก proposal | MRP 1, MRP 2 |
| MRP เสนอซื้อทั้งที่ควรผลิต | Procurement Type X หรือ F | `MARC-BESKZ` | MRP 2 |
| F4 ช่อง Valuation Class ว่าง | type ไม่ผูก account category reference | `T134-KKREF` | บัญชีตั้งใน `OMSK` |
| วัสดุใหม่ไม่ขึ้นใน MB52 | ยังไม่เคยมีการเคลื่อนไหว หรือติ๊ก No Zero Stock Lines | เอาเครื่องหมายออก | ปกติ |
| Extend ครบแล้ว MIGO ยังฟ้อง | จอ MIGO เปิดค้างก่อน extend | เข้า MIGO ใหม่ด้วย `/nMIGO` | เปิดใหม่ทุกครั้งหลังแก้ master |

## ส่งต่อให้คนอื่นช่วย

ข้อมูลหกอย่างนี้ทำให้คนรับเรื่องไม่ต้องถามกลับ

::: check ใบแจ้งปัญหาที่ดี
- เลขข้อความ เช่น M7 090 พร้อมข้อความเต็มที่มีค่าเติมแล้ว
- T-code และเลขเอกสารหรือเลขวัสดุ
- Plant, Storage Location, movement type, Posting Date
- user และเวลาที่เกิด
- ทำกับวัสดุตัวอื่นแล้วเป็นไหม และคนอื่นทำแล้วเป็นไหม
- ภาพ `SU53` ถ้าเป็นเรื่องสิทธิ์
:::

สองคำถามที่ห้ามข้ามคือ "ตัวอื่นเป็นไหม" กับ "คนอื่นเป็นไหม" ถ้าเป็นแค่วัสดุตัวเดียว ต้นเหตุคือ master data ถ้าเป็นทุกตัวใน plant ต้นเหตุคืองวดหรือ customizing ถ้าเป็นแค่คนเดียว ต้นเหตุคือสิทธิ์
