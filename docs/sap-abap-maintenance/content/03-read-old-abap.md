# ABAP แบบเก่าที่ต้องอ่านออก

เช้าวันพฤหัสบดีที่ 13 มกราคม 2028 จัดซื้อถือกระดาษมาหนึ่งแผ่น เป็นรายการใบสั่งซื้อค้างรับที่พิมพ์จาก ZMMR_OPEN_PO ทุกเช้า ยอดรวมของ Siam Bearing Parts ในกระดาษเขียนว่า 50,400.00 แต่กดเครื่องคิดเลขได้ 25,500.00 "ผิดบางเจ้า แล้วเมื่อวานเจ้านี้ยังตรงอยู่เลย"

โปรแกรมนี้เขียนตั้งแต่ปี 2006 แทบไม่มีบรรทัดไหนเหมือน ABAP วันนี้ บทนี้ใช้มันฝึกอ่านทีละรูปแบบ ว่าหมายถึงอะไร คนมาแก้ต่อมักพลาดตรงไหน และวันนี้เขียนแทนด้วยอะไร ยอดที่ผิดก็มาจากหนึ่งในนี้ ท้ายบทมีตารางเปิดหาเร็ว

บริษัท ผู้ขาย เลขเอกสาร ยอดเงิน และโปรแกรมในบทนี้สมมติขึ้นทั้งหมด ตัวเลขในรายการมาจากการรันโค้ดชุดนี้นอก SAP ส่วนหน้าตาของจอวาดจากเอกสาร

## บวกเองหนึ่งรอบก่อนเปิดโค้ด

ขอกระดาษแผ่นนั้นมา แล้วบวกเองทุกผู้ขาย ไม่ใช่เฉพาะรายที่ถูกแจ้ง

```sapgui
id: ch03-list
caption: รายการเช้าวันที่ 13.01.2028 ก่อนแก้ ยอดผิดหนึ่งราย และยอดหายไปอีกหนึ่งราย
tcode: ""
title: Open Purchase Orders
menu: [List, Edit, Goto, System, Help]
body:
  - table:
      sel: false
      cols: [{h: PO, w: 11}, {h: Item, w: 6}, {h: Short text, w: 24}, {h: Deliv. date, w: 11}, {h: Open qty, w: 11, r: true}, {h: Un, w: 4}, {h: Open value, w: 15, r: true}]
      rows:
        - {c: ["100001", "", Siam Steel Supply, "", "", "", ""], sel: true}
        - ["4500017003", "00010", Steel sheet 1.2 mm, 10.01.2028, "800.000", KG, "36,000.00"]
        - ["4500017012", "00010", Steel sheet 1.2 mm, 20.01.2028, "3,000.000", KG, "135,000.00"]
        - [Total of vendor, "", "", "", "", "", "171,000.00"]
        - {c: ["100011", "", Thai Air Tools, "", "", "", ""], sel: true}
        - {c: ["100021", "", Eastern Office Supply, "", "", "", ""], sel: true}
        - ["4500017004", "00010", Toner cartridge black, 12.01.2028, "8.000", PC, "19,200.00"]
        - ["4500017004", "00020", Whiteboard 120 x 90 cm, 18.01.2028, "3.000", PC, {v: "5,700.00", n: 1}]
        - {c: ["100023", "", Siam Bearing Parts, "", "", "", ""], sel: true}
        - ["4500017006", "00010", Bearing 6204, 14.01.2028, "20.000", PC, "17,000.00"]
        - ["4500017015", "00010", Bearing 6204, 21.01.2028, "10.000", PC, "8,500.00"]
        - [Total of vendor, "", "", "", "", "", {v: "50,400.00", n: 2}]
        - {c: ["100043", "", Rayong Welding Supply, "", "", "", ""], sel: true}
        - ["4500017001", "00010", Welding wire 0.8 mm, 07.01.2028, "100.000", KG, "9,500.00"]
        - [Total of vendor, "", "", "", "", "", "9,500.00"]
        - [Past the delivery date, "", "", "", "", "", "64,700.00"]
        - [Not due yet, "", "", "", "", "", "166,200.00"]
        - [Total, "", "", "", "", "", "230,900.00"]
notes:
  - "ถัดจากบรรทัดนี้ควรมียอดรวม แต่ไม่มี"
  - "ยอดที่ถูกแจ้ง"
```

| ผู้ขาย | บวกเองจากบรรทัดที่เห็น | ที่พิมพ์ | ต่าง |
|---|---:|---:|---:|
| 100001 | 171,000.00 | 171,000.00 | 0.00 |
| 100021 | 24,900.00 | ไม่มียอด | |
| 100023 | 25,500.00 | **50,400.00** | **24,900.00** |
| 100043 | 9,500.00 | 9,500.00 | 0.00 |
| ทั้งรายการ | 230,900.00 | 230,900.00 | 0.00 |

ส่วนที่เกินของ 100023 เท่ากับยอดของ 100021 พอดี โปรแกรมจึงไม่ได้บวกเลขผิด แต่ตัดยอดผิดที่ ยอดของรายก่อนหน้าไม่ถูกพิมพ์ แล้วไหลลงไปรวมกับรายถัดไป ส่วนยอดท้ายรายการถูกเสมอ คนที่ดูแค่บรรทัดสุดท้ายจึงไม่เคยเห็น อีกอย่างที่แปลกคือ Thai Air Tools มีแต่ชื่อ ไม่มีรายการสักบรรทัด จดไว้ก่อน

คำถามที่จะถือเข้าไปในโค้ดเลยเหลือข้อเดียว ยอดต่อผู้ขายถูกพิมพ์และล้างตรงไหน และอะไรทำให้ข้ามตรงนั้นไปได้

## โปรแกรมเดินอย่างไร

หลัง START-OF-SELECTION มี PERFORM สี่บรรทัด เรียก FORM ทีละก้อนตามลำดับ

```flow
id: ch03-globals
caption: แต่ละ FORM ฝากผลไว้ในตัวแปรกลาง บรรทัด PERFORM บอกไม่หมด ต้องเปิดดูข้างในแล้วจดเอง
nodes:
  - {id: a, at: [0, 0], t: read_orders, s: "อ่านใบสั่งซื้อ", k: proc}
  - {id: b, at: [1, 0], t: read_vendors, s: "อ่านชื่อผู้ขาย", k: proc}
  - {id: c, at: [2, 0], t: print_list, s: "พิมพ์ทีละบรรทัด", k: proc}
  - {id: d, at: [3, 0], t: print_totals, s: "พิมพ์ท้ายรายการ", k: proc}
  - {id: l, at: [0, 1], t: gt_list, s: "รายการทั้งหมด", k: table}
  - {id: v, at: [1, 1], t: gt_lfa1, s: "ชื่อผู้ขาย", k: table}
  - {id: s, at: [2, 1], t: "ยอดสะสม", k: table, fields: ["gv_vsum ต่อผู้ขาย", "gv_late เลยกำหนด", "gv_wait ยังไม่ถึง"]}
edges:
  - [a, b]
  - [b, c]
  - [c, d]
  - [a, l, "", {o: b, i: t}]
  - [b, v, "", {o: b, i: t}]
  - [c, s, "", {o: b, i: t}]
  - [s, d, "", {o: r, i: b, dash: true}]
```

ยอดต่อผู้ขายอยู่ใน print_list แต่ก่อนจะอ่านก้อนนั้นรู้เรื่อง ต้องรู้ก่อนว่า gt_list คืออะไรแน่ จึงเริ่มจากหัวโปรแกรม

## TABLES กับ LIKE

```abap code/ch03/steps/1-before/zmmr_open_po.prog.abap
TABLES: ekko, ekpo, eket, ekbe, lfa1.

DATA: BEGIN OF gt_list OCCURS 0,
        lifnr  LIKE ekko-lifnr,
...
      END OF gt_list.

DATA gt_lfa1 LIKE lfa1 OCCURS 0 WITH HEADER LINE.
```

**TABLES** ประกาศตัวแปรห้าตัว ชื่อเดียวกับตารางในฐานข้อมูล ตัวละหนึ่งแถว [@abap-750-tables] พอเจอ ekpo-menge กลางโปรแกรม อย่าคิดว่ามันไปอ่านฐานข้อมูล มันคือแถวล่าสุดที่ใครสักคนวางไว้

**กับดัก** ตัวแปรพวกนี้เป็นของกลางทั้งโปรแกรม ถ้าคุณเพิ่ม SELECT ที่อ่านตารางเดียวกันใน FORM ที่ถูกเรียกจากกลาง loop แถวที่คนเรียกถืออยู่จะถูกทับ และจอเลือกข้อมูลที่เขียนว่า SELECT-OPTIONS s_lifnr FOR ekko-lifnr ก็ใช้ตัวแปรชุดนี้ด้วย ลบ TABLES ออกแล้วโปรแกรม activate ไม่ผ่าน

**LIKE** แปลว่าให้ชนิดเหมือนตัวแปรนั้น ตรงนี้คือตัวแปรที่ TABLES เพิ่งประกาศ ถ้าไม่มีตัวแปรชื่อนั้น จะไปเอาชนิดจากตารางใน dictionary แทน ซึ่งทำได้เฉพาะนอก class [@abap-750-like] วันนี้เขียน `TYPE ekko-lifnr`

## Header line ตัวแปรที่ชื่อซ้ำกับตาราง

OCCURS ประกาศ internal table (ตารางในหน่วยความจำของโปรแกรม) เลข 0 คือขนาดที่จองไว้ตอนเริ่ม [@abap-750-occurs] ไม่ใช่จำนวนแถวสูงสุด แบบ BEGIN OF ... OCCURS แถม header line มาให้เสมอ เป็นตัวแปรหนึ่งแถวที่ **ชื่อเดียวกับตาราง** [@abap-750-begin-occurs] ส่วนแบบบรรทัดเดียวอย่าง gt_lfa1 มีก็ต่อเมื่อเขียน WITH HEADER LINE คำว่า gt_list จึงหมายถึงของสองอย่าง แล้วแต่ว่าอยู่ในคำสั่งไหน

| เขียนว่า | ได้อะไร |
|---|---|
| `LOOP AT gt_list.` | วนตาราง วางทีละแถวลงใน header line |
| `READ TABLE gt_lfa1 WITH KEY ...` | หาในตาราง วางแถวที่เจอลงใน header line |
| `APPEND gt_list.` | เอา header line ไปต่อท้ายตาราง |
| `SORT gt_list` | ตาราง |
| `gt_list-opnqty = ...` | header line |
| `CLEAR gt_list.` | ล้าง **header line อย่างเดียว** ตารางยังอยู่ครบ [@abap-750-clear] |
| `CLEAR gt_list[].` หรือ `REFRESH gt_list.` | ล้างตาราง header line ไม่เปลี่ยน [@abap-750-refresh] |
| `IF gt_list[] IS INITIAL.` | ถามว่าตารางว่างไหม ถ้าไม่มี `[]` คือถามแค่ header line |
| `gt_a = gt_b.` | คัดลอกแถวเดียว ถ้าจะเอาทั้งตารางต้องเขียน `gt_a[] = gt_b[].` |

จำง่าย ๆ ว่าคำสั่งที่มีไว้ทำงานกับตารางจะใช้ตาราง นอกนั้นใช้ header line และถ้าเติม `[]` เมื่อไร หมายถึงตารางเสมอ [@abap-750-header-line]

**กับดัก** ใน read_orders มี `CLEAR: gt_list, eket.` ก่อนเติมทุกแถว บรรทัดนี้ถูกแล้ว มันล้าง header line เพื่อรับแถวใหม่ ถ้าเห็นว่าแปลกแล้วหวังดีเติม `[]` เข้าไป ตารางจะถูกล้างทุกรอบ ลองรันแล้วรายการเหลือบรรทัดเดียวคือ 4500017015 ยอดรวม 8,500.00 โดยไม่มี error

**วันนี้เขียน** ตารางกับแถวแยกคนละชื่อ อ่านแล้วไม่ต้องเดา ก้อนแบบใหม่ในบทนี้ตัดจาก ZMMR_OPEN_PO_TODAY ซึ่งเขียนไว้เทียบกันอย่างเดียว รันแล้วได้ยอดเท่ากับตัวที่แก้เสร็จ ไม่ได้มีไว้แทนของเดิม

```abap code/ch03/src/zmmr_open_po_today.prog.abap
       ty_lines TYPE STANDARD TABLE OF ty_line WITH EMPTY KEY.
...
      LOOP AT lt_ekpo INTO DATA(ls_ekpo).
...
        APPEND ls_line TO rt_line.
```

## SELECT ที่ไม่บอกว่าเอาไปไว้ไหน

```abap code/ch03/steps/1-before/zmmr_open_po.prog.abap
    SELECT * FROM ekpo
      WHERE ebeln = ekko-ebeln
        AND loekz = space
        AND elikz = space.
      CHECK ekpo-menge > 0.
      CLEAR: gt_list, eket.
      MOVE-CORRESPONDING ekko TO gt_list.
      MOVE-CORRESPONDING ekpo TO gt_list.
      SELECT SINGLE * FROM eket
        WHERE ebeln = ekpo-ebeln
          AND ebelp = ekpo-ebelp
          AND etenr = '0001'.
      gt_list-eindt = eket-eindt.
...
    ENDSELECT.
  ENDSELECT.
```

SELECT ที่ไม่มี INTO วางแถวลงในตัวแปรของ TABLES ที่ชื่อเดียวกัน [@abap-750-select-short] และถ้าไม่มีทั้ง SINGLE และ INTO TABLE มันคือ loop ที่วนทีละแถวไปจนถึง ENDSELECT [@abap-750-select] ก้อนนี้จึงเป็น loop ซ้อน loop วงนอกหนึ่งรอบต่อใบสั่งซื้อ วงในหนึ่งรอบต่อรายการในใบ

**กับดัก** มีสามข้อ

- SELECT SINGLE ที่หาไม่เจอ ไม่ล้างปลายทางให้ แถวเก่าค้างอยู่ [@abap-750-into] คำว่า eket ใน CLEAR กันข้อนี้ไว้ ถ้าตัดออก รายการที่ไม่มีวันส่งจะได้วันส่งของรายการก่อนหน้า
- ระหว่าง SELECT กับ ENDSELECT ห้ามแทรกอะไรที่ทำให้เกิด database commit เช่น COMMIT WORK, MESSAGE ที่เด้งขึ้นจอ, WAIT หรือ RFC เพราะ commit ปิด cursor ที่ loop ใช้อ่านแถวถัดไป [@abap-750-db-commit]
- SELECT SINGLE ที่ให้คีย์ไม่ครบ ได้แถวไหนก็ได้ที่เข้าเงื่อนไข [@abap-750-single] ตรงนี้ใส่ etenr ครบจึงได้แถวแน่นอน แต่แปลว่ารายการที่แบ่งส่งหลายงวดจะเห็นเฉพาะงวดแรก

**วันนี้เขียน** INTO ทุกครั้ง และอ่านมาเป็นตารางก่อนค่อยวน ส่วน SELECT ซ้อนกันแล้วช้า อยู่ในบทที่ 8

```abap code/ch03/src/zmmr_open_po_today.prog.abap
      SELECT * FROM ekpo
        WHERE ebeln = @ls_ekko-ebeln AND loekz = @space AND elikz = @space
          AND menge > 0
        INTO TABLE @DATA(lt_ekpo).
```

### MOVE-CORRESPONDING จับคู่ด้วยชื่อ

คำสั่งนี้คัดลอกเฉพาะช่องที่ชื่อตรงกัน [@abap-750-corresponding] ช่องอื่นไม่แตะ ข้างบนเรียกสองครั้งติดกัน ถ้าช่องไหนมีทั้งใน ekko และ ekpo ครั้งที่สองทับครั้งแรก

**กับดัก** สมมติจัดซื้อขอวันที่สร้างใบ แล้วคุณเพิ่มช่อง aedat ใน gt_list ค่าจะมาเองโดยไม่ต้องเขียนอะไรเพิ่ม แต่เป็นวันที่ผิด เพราะ `EKKO-AEDAT` คือวันที่สร้างใบ [@ds-ekko] ส่วน `EKPO-AEDAT` คือวันที่แก้รายการ [@ds-ekpo] และบรรทัดของ ekpo มาทีหลัง ในทางกลับกัน ถ้าเปลี่ยนชื่อช่องใน gt_list ช่องนั้นจะว่างไปเงียบ ๆ

**วันนี้เขียน** `CORRESPONDING ty_line( ls_ekpo )` จับคู่ด้วยชื่อเหมือนกัน กับดักจึงยังอยู่ ต่างกันที่ช่องซึ่งไม่มีคู่จะว่าง ไม่ใช่ค้างค่าเก่า

## FORM รับของได้สามทาง และหยิบของกลางได้เสมอ

```abap code/ch03/steps/1-before/zmmr_open_po.prog.abap
FORM read_received USING    p_ebeln p_ebelp
                   CHANGING p_rcvqty.
  CLEAR p_rcvqty.
...
FORM read_vendors TABLES pt_list STRUCTURE gt_list
                         pt_lfa1 STRUCTURE lfa1.
  LOOP AT pt_list.
```

| รับทาง | คนเขียนตั้งใจว่า | กับดัก |
|---|---|---|
| USING | อ่านอย่างเดียว | ถ้าไม่มี VALUE( ) ครอบ แก้ใน FORM แล้วของคนเรียกเปลี่ยนด้วย ทำงานเหมือน CHANGING ทุกอย่าง [@abap-750-form] |
| CHANGING | แก้แล้วส่งกลับ | ค่าเดิมติดเข้ามาด้วย FORM ต้อง CLEAR เองเหมือนข้างบน |
| TABLES | รับ internal table | ส่งทั้งตารางและ header line [@abap-750-form] LOOP AT pt_list ข้างใน จึงเปลี่ยน header line ของ gt_list ข้างนอกไปด้วย |
| ไม่ส่งอะไรเลย | หยิบตัวแปรกลางเอง | มองจากบรรทัด PERFORM ไม่เห็น อย่าง read_orders ที่เติม gt_list ทั้งตาราง |

p_ebelp ใน read_received คือ ekpo-ebelp ตัวเดียวกับที่ loop ข้างนอกถืออยู่ ถ้ามีคนตัดเลขศูนย์หน้าออกใน FORM นี้เพื่อให้พิมพ์สวย ข้างนอกจะใช้เลขที่ถูกตัดแล้วต่อไปทั้งรอบ

**วันนี้เขียน** เป็น method ของที่รับเข้าทาง IMPORTING แบบนี้แก้ไม่ได้ ผิดตั้งแต่ตรวจ syntax

```abap code/ch03/src/zmmr_open_po_today.prog.abap
    METHODS received IMPORTING is_ekpo         TYPE ekpo
                     RETURNING VALUE(rv_menge) TYPE ekpo-menge.
```

## CHECK, EXIT และ CONTINUE ออกจากอะไร

สามคำนี้ต้องดูก่อนว่ายืนอยู่ใน loop ไหม นับทั้ง LOOP, SELECT, DO และ WHILE

| | อยู่ใน loop | อยู่ใน FORM แต่นอก loop |
|---|---|---|
| CONTINUE | ข้ามไปรอบถัดไป | ใช้ไม่ได้ [@abap-750-continue] |
| CHECK เงื่อนไข | ไม่จริง ข้ามไปรอบถัดไป [@abap-750-check-loop] | ไม่จริง ออกจาก FORM [@abap-750-check-block] |
| EXIT | ออกจาก loop ไปต่อหลัง ENDLOOP [@abap-750-exit-loop] | ออกจาก FORM [@abap-750-exit-block] |
| RETURN | ออกจาก FORM | ออกจาก FORM |

โปรแกรมนี้มีทั้งสองแบบ `CHECK ekpo-menge > 0.` ที่เห็นเมื่อกี้อยู่ใน SELECT จึงข้ามแค่รายการเดียว ส่วนสองคำข้างล่างอยู่นอก loop จึงจบทั้ง FORM

```abap code/ch03/steps/1-before/zmmr_open_po.prog.abap
FORM print_list.
  IF gt_list[] IS INITIAL.
    WRITE / 'No open purchase orders'.
    EXIT.
  ENDIF.
...
FORM print_totals.
  DATA lv_all LIKE gv_vsum.
  CHECK NOT gt_list[] IS INITIAL.
```

**กับดัก** เอา loop ไปครอบโค้ดเดิม หรือยกโค้ดเดิมเข้าไปใน loop แล้วคำเดิมเปลี่ยนความหมายทันทีโดยไม่มีคำเตือน อีกข้อคือ CHECK ข้าม **ทุกอย่าง** ที่เหลือของรอบนั้น ไม่ใช่แค่บรรทัดถัดไป เจอ CHECK ใน loop เมื่อไร ให้อ่านต่อไปจนถึง ENDLOOP ว่ามีอะไรอยู่ข้างล่างบ้าง

**วันนี้เขียน** ใน loop ใช้ IF คู่กับ CONTINUE ถ้าจะออกจากทั้ง FORM หรือ method ใช้ IF คู่กับ RETURN ซึ่งมีความหมายเดียวไม่ว่าจะยืนตรงไหน

## BINARY SEARCH เชื่อว่าตารางเรียงแล้ว

```abap code/ch03/steps/1-before/zmmr_open_po.prog.abap
  SORT pt_lfa1 BY lifnr.
ENDFORM.
...
  CLEAR gt_lfa1.
  READ TABLE gt_lfa1 WITH KEY lifnr = p_lifnr BINARY SEARCH.
```

เหมือนเปิดพจนานุกรม เปิดกลางเล่มแล้วตัดทิ้งทีละครึ่ง เร็วมากถ้าตารางเรียงจากน้อยไปมากตามช่องที่ค้น ถ้าไม่เรียงมักหาแถวที่ถูกไม่เจอ [@abap-750-read-free] โปรแกรมไม่ล้มและไม่เตือน แค่ชื่อผู้ขายหายไปบางราย

**กับดัก** SORT กับ READ TABLE มักอยู่คนละ FORM อย่างในโปรแกรมนี้ คนที่มาแก้ทีหลังจึงไม่เห็นว่าสองบรรทัดผูกกัน แล้วเผลอ APPEND เพิ่มหลัง SORT หรือเปลี่ยนไปเรียงตามชื่อ ก่อนแตะ SORT ตัวไหน ให้ค้นชื่อตารางนั้นทั้งโปรแกรมก่อน ส่วน READ TABLE อีกที่ใน read_vendors ไม่มี BINARY SEARCH ก็ไม่ได้ลืม ตอนนั้นตารางยังไม่เรียง อย่าเติมให้

**วันนี้เขียน** ประกาศให้ตารางเรียงตัวเองตั้งแต่แรก แล้วไม่ต้องจำอีก

```abap code/ch03/src/zmmr_open_po_today.prog.abap
    DATA lt_lfa1 TYPE SORTED TABLE OF lfa1 WITH UNIQUE KEY lifnr.
...
      READ TABLE lt_lfa1 INTO DATA(ls_lfa1) WITH TABLE KEY lifnr = lv_lifnr.
```

## AT NEW กับ AT END OF

ถึงก้อนที่พิมพ์ยอดต่อผู้ขายแล้ว

```abap code/ch03/steps/1-before/zmmr_open_po.prog.abap
  SORT gt_list BY lifnr ebeln ebelp.
  LOOP AT gt_list.
    AT NEW lifnr.
      PERFORM print_vendor USING gt_list-lifnr.
    ENDAT.
    CHECK gt_list-opnqty > 0.
    PERFORM print_item.
    ADD gt_list-opnval TO gv_vsum.
    AT END OF lifnr.
      put_total 'Total of vendor' gv_vsum.
      CLEAR gv_vsum.
    ENDAT.
  ENDLOOP.
```

ก้อนใน AT NEW lifnr ทำเมื่อถึงแถวแรกของผู้ขาย ก้อนใน AT END OF lifnr ทำเมื่อถึงแถวสุดท้าย คำว่าแรกกับสุดท้ายดูจากแถวที่ติดกัน **ในตาราง** [@abap-750-at] ไม่ได้ดูว่าบรรทัดไหนถูกพิมพ์

**กับดัก** มีสามข้อ

- ต้องเรียงก่อน ถ้าแถวของผู้ขายรายเดียวอยู่ไม่ติดกัน จะได้หลายหัวและหลายยอด
- นับช่องที่อยู่ **ทางซ้าย** ในตารางด้วย [@abap-750-at] ตอนนี้ lifnr เป็นช่องแรกของ gt_list จึงดูแค่ผู้ขาย ถ้าวันหน้าเพิ่มกลุ่มจัดซื้อไว้บนสุด ผู้ขายที่มีสองกลุ่มจะถูกตัดเป็นหลายยอด ช่องใหม่ให้เพิ่มไว้ท้ายเสมอ
- ระหว่าง AT กับ ENDAT ช่อง **ทางขวา** ใช้ไม่ได้ ตัวอักษรกลายเป็นดอกจัน ตัวเลขเป็นศูนย์ [@abap-750-at] โปรแกรมนี้จึงส่งแค่ gt_list-lifnr ให้ print_vendor แล้วไปหาชื่อจาก gt_lfa1

**วันนี้เขียน** GROUP BY ไม่ขึ้นกับลำดับช่องและไม่ต้องเรียงก่อน [@abap-750-at]

```abap code/ch03/src/zmmr_open_po_today.prog.abap
    LOOP AT it_line INTO DATA(ls_line) GROUP BY ls_line-lifnr INTO DATA(lv_lifnr).
...
      LOOP AT GROUP lv_lifnr INTO DATA(ls_member).
...
        lv_sum = lv_sum + ls_member-opnval.
      ENDLOOP.
      WRITE: / 'Total of vendor', lv_sum.
```

## Macro กับ field symbol

put_total ข้างบนไม่ใช่คำสั่งของ ABAP เป็น macro ที่คนเดิมตั้งเอง ระบบเอาเนื้อของมันมาวางแทน แล้วเอาคำที่ตามหลังมาใส่ตรง &1 กับ &2

```abap code/ch03/steps/1-before/zmmr_open_po.prog.abap
DEFINE put_total.
  write: / &1, 82(14) &2.
END-OF-DEFINITION.
```

เจอคำแปลกขึ้นต้นบรรทัด ให้ค้น DEFINE กับชื่อนั้นทั้งโปรแกรม ถ้าไม่มี อาจอยู่ในตาราง `TRMAC` ซึ่งทุกโปรแกรมเรียกได้ เช่น break **กับดัก** คือตั้ง breakpoint ข้างในไม่ได้ และ debugger เดินเข้าไปทีละคำสั่งไม่ได้ [@abap-750-define] วันนี้ใช้ method แทน

อีกตัวที่เจอบ่อยคือชื่อในวงเล็บแหลม

```abap code/ch03/steps/1-before/zmmr_open_po.prog.abap
  IF gt_list-eindt < sy-datum.
    ASSIGN gv_late TO <sum>.
  ELSE.
    ASSIGN gv_wait TO <sum>.
  ENDIF.
  ADD gt_list-opnval TO <sum>.
```

`<sum>` เป็น field symbol ไม่มีที่เก็บของตัวเอง ASSIGN บอกว่าตอนนี้ชื่อนี้หมายถึงตัวแปรไหน บรรทัดสุดท้ายจึงบวกเข้า gv_late หรือ gv_wait แล้วแต่วันส่ง

**กับดัก** ค้นว่าใครแก้ gv_late จะไม่เจอบรรทัด ADD ต้องค้นบรรทัด ASSIGN แล้วตามต่อเอง และ ASSIGN แบบนี้ไม่ตั้งค่า sy-subrc [@abap-750-assign] เขียน IF sy-subrc ตามหลังจะได้ค่าของคำสั่งก่อนหน้า field symbol ยังใช้กันทุกวันนี้ ไม่ใช่ของที่ต้องเลิก

## กลับมาที่ยอดที่ผิด

ตอนนี้ก้อน LOOP ข้างบนอ่านออกทุกบรรทัดแล้ว คำตอบอยู่ที่ CHECK คนเดิมใส่เข้ามาเมื่อ 15.08.2011 ตามที่จดไว้หัวโปรแกรมว่า ไม่แสดงบรรทัดที่รับครบแล้ว มันไม่พิมพ์แถวนั้นจริง แต่แถวยังอยู่ใน gt_list พอแถวที่รับครบบังเอิญเป็นแถวสุดท้ายของผู้ขาย CHECK ก็พาข้ามไปรอบถัดไปก่อนถึง AT END OF ยอดเลยไม่ถูกพิมพ์ และไม่ถูกล้าง

พิสูจน์ก่อนแก้ ตั้ง breakpoint ที่บรรทัด CHECK (วิธีตั้งอยู่ในบทที่ 4) แล้วใส่ `gt_list-opnqty = 0` ในคอลัมน์ Condition [@help-49253578] จะหยุดเฉพาะแถวที่กำลังจะถูกข้าม มีสามครั้ง ครั้งสุดท้ายคือแถวที่ 7

```sapgui
id: ch03-debugger
caption: แถวสุดท้ายของ 100021 ก่อน CHECK ทำงาน (รูปตัดบางแท็บออก)
tcode: ""
title: "(1) - ABAP Debugger controls session 1 (exclusive mode)"
menu: [Debugger, Edit, Goto, Breakpoints, Settings, System, Help]
apptb: [Single Step, Execute, Return, Continue]
head:
  - rows:
      - [{l: Program, v: ZMMR_OPEN_PO, w: 16, ro: true, short: true}, {l: sy-tabix, v: "7", w: 4, ro: true, short: true, n: 1}]
tabs: [Desktop 1, Desktop 2, Desktop 3, Standard, Tables, Breakpoints]
active: 0
body:
  - cols2:
      - - table:
            sel: false
            cols: [{h: Line, w: 4, r: true}, {h: Source code, w: 36}]
            rows:
              - {c: [{v: "126", n: 2}, "CHECK gt_list-opnqty > 0."], sel: true}
              - ["127", "PERFORM print_item."]
              - ["128", "ADD gt_list-opnval TO gv_vsum."]
              - [{v: "129", n: 3}, "AT END OF lifnr."]
              - ["130", "  put_total 'Total of vendor' gv_vsum."]
              - ["131", "  CLEAR gv_vsum."]
              - ["132", "ENDAT."]
      - - table:
            sel: false
            cols: [{h: Variable, w: 15}, {h: Value, w: 12}]
            rows:
              - [gt_list-lifnr, "0000100021"]
              - [gt_list-ebeln, "4500017009"]
              - [gt_list-opnqty, {v: "0.000", n: 4}]
              - [gv_vsum, {v: "24900.00", n: 5}]
notes:
  - "แถวที่กำลังทำใน gt_list แถบนี้แสดง sy-tabix ให้อยู่แล้ว [@help-4917c5f1]"
  - "บรรทัดที่กำลังจะทำ"
  - "ทางเดียวที่ยอดจะถูกพิมพ์และล้าง"
  - "รับครบแล้ว CHECK จึงไม่จริง"
  - "ยอดของ 100021 ที่กำลังจะไหลไปรายถัดไป"
```

กด Execute ต่อ โปรแกรมขึ้นแถวที่ 8 เลย ไม่ผ่านบรรทัด 129 และ gv_vsum ยังเป็น 24900.00 ไล่ครบสิบแถวแล้วได้ตามนี้

| แถว | ผู้ขาย | ใบสั่งซื้อ / รายการ | ค้าง | เกิดอะไร | gv_vsum จบรอบ |
|---:|---|---|---:|---|---:|
| 1 | 100001 | 4500017003 / 10 | 800 | พิมพ์ | 36,000.00 |
| 2 | 100001 | 4500017007 / 10 | 0 | CHECK ข้าม | 36,000.00 |
| 3 | 100001 | 4500017012 / 10 | 3,000 | พิมพ์ ตัดยอด 171,000.00 | 0.00 |
| 4 | 100011 | 4500017008 / 10 | 0 | พิมพ์ชื่อ แล้ว CHECK ข้าม | 0.00 |
| 5 | 100021 | 4500017004 / 10 | 8 | พิมพ์ | 19,200.00 |
| 6 | 100021 | 4500017004 / 20 | 3 | พิมพ์ | 24,900.00 |
| 7 | 100021 | 4500017009 / 10 | 0 | CHECK ข้าม **ไม่ได้ตัดยอด** | **24,900.00** |
| 8 | 100023 | 4500017006 / 10 | 20 | พิมพ์ | 41,900.00 |
| 9 | 100023 | 4500017015 / 10 | 10 | พิมพ์ ตัดยอด **50,400.00** | 0.00 |
| 10 | 100043 | 4500017001 / 10 | 100 | พิมพ์ ตัดยอด 9,500.00 | 0.00 |

แถว 2, 4 และ 7 รับครบเหมือนกัน แต่แถว 2 อยู่กลางกลุ่ม แถว 4 ไม่มียอดค้างให้ไหล เหลือแถว 7 แถวเดียวที่ทำให้ตัวเลขผิด นี่คือคำว่าผิดบางเจ้า

ส่วนที่บอกว่าเมื่อวานยังตรงก็จริง ใบ 4500017009 คือเก้าอี้สิบตัวที่เพิ่งรับครบเมื่อวาน 12.01.2028 รันด้วยข้อมูลของเช้าวันพุธ 100021 ได้ 43,400.00 และ 100023 ได้ 25,500.00 ถูกทั้งคู่ จุดผิดอยู่มาตั้งแต่ปี 2011 แต่โผล่เฉพาะวันที่แถวสุดท้ายของผู้ขายรับครบพอดี

::: note รับครบแล้วทำไมยังอ่านขึ้นมา
SELECT ตัดรายการที่ติ๊ก Delivery completed (`EKPO-ELIKZ`) ออกแล้ว แต่จะให้ระบบติ๊กเองตอนรับครบหรือไม่ ขึ้นกับการตั้งค่า และรายการที่รับครบถือว่าปิดแล้วถึงจะไม่ได้ติ๊ก [@help-af63bd53] โปรแกรมจึงต้องเช็กจำนวนค้างเองอีกชั้น ซึ่งเป็นเหตุผลที่ถูกของการแก้เมื่อปี 2011 แค่วางไว้ผิดที่
:::

## แก้โดยย้ายบรรทัดเดียว

```abap code/ch03/src/zmmr_open_po.prog.abap
      gt_list-opnqty = gt_list-menge - gt_list-rcvqty.
      gt_list-opnval = gt_list-netwr * gt_list-opnqty / gt_list-menge.
      CHECK gt_list-opnqty > 0.
      APPEND gt_list.
    ENDSELECT.
```

CHECK ตัวเดิมทุกตัวอักษร ย้ายจาก print_list มาอยู่ก่อน APPEND ใน read_orders แถวที่รับครบจึงไม่เข้า gt_list ตั้งแต่แรก แล้วแถวสุดท้ายในตารางก็คือแถวสุดท้ายที่พิมพ์ กติกาที่ใช้ได้กับทุกโปรแกรมคือ กรองให้เสร็จก่อนเข้า LOOP ที่มี AT

| | ก่อนแก้ | หลังแก้ |
|---|---|---|
| 100001 | 171,000.00 | เหมือนเดิม |
| 100011 | มีแต่ชื่อ | ไม่ขึ้นแล้ว |
| 100021 | ไม่มียอด | 24,900.00 |
| 100023 | 50,400.00 | 25,500.00 |
| 100043 | 9,500.00 | เหมือนเดิม |
| เลยกำหนด / ยังไม่ถึงกำหนด / รวม | 64,700.00 / 166,200.00 / 230,900.00 | เหมือนเดิม |

บรรทัดรายการทั้งเจ็ดบรรทัดเหมือนเดิมทุกช่อง ส่วน Thai Air Tools ที่มีแต่ชื่อหายไปจากกระดาษ ถูกต้องแล้ว แต่ต้องบอกจัดซื้อก่อน ไม่อย่างนั้นพรุ่งนี้จะมีคนถามว่าผู้ขายหายไปไหน จากนั้นส่งขึ้นระบบตามทางเดียวกับบทที่ 2

::: warn แก้ให้หายเฉพาะรายที่ถูกแจ้ง
อีกทางที่คิดออกเร็วคือใส่ CLEAR gv_vsum ไว้ใน AT NEW ลองรันแล้ว 100023 กลับมาเป็น 25,500.00 คนแจ้งพอใจ แต่ 100021 ยังไม่มียอดเหมือนเดิม และตอนนี้ไม่มีตัวเลขไหนดูผิดให้ใครทักอีก ถ้าไม่ได้บวกเองทุกรายตั้งแต่ต้น จะปิดงานไปทั้งที่แก้ได้ครึ่งเดียว
:::

รูปแบบเก่าที่เหลือในโปรแกรมนี้ไม่ได้ผิด ปล่อยไว้ การแปลงทั้งไฟล์เป็นแบบใหม่ทำให้ไม่มีใครบอกได้ว่าบรรทัดไหนคือบรรทัดที่แก้ยอด

## ตารางเปิดหาเร็ว

ช่องขวาสุดคือสิ่งที่จะเจอเมื่อยกโค้ดเก่าไปใส่ method ข้อที่เขียนว่า ห้าม จะไม่ผ่านตั้งแต่ตรวจ syntax จึงยกไปทั้งก้อนไม่ได้ ต้องเปลี่ยนรูปแบบพวกนี้ก่อน

| เจอในโค้ด | อ่านว่า | วันนี้เขียน | ใน class |
|---|---|---|---|
| `TABLES ekpo.` | ตัวแปรกลางหนึ่งแถว ชื่อเดียวกับตาราง | `DATA ls_ekpo TYPE ekpo.` | **ห้าม** [@abap-750-tables] |
| `OCCURS 0`, `WITH HEADER LINE` | internal table ที่แถม header line | `TYPE STANDARD TABLE OF ...` | **ห้าม** [@abap-750-occurs; @abap-750-header-line] |
| LOOP AT, READ TABLE, APPEND ที่ไม่มี INTO, ASSIGNING หรือ TO | ใช้ header line | `INTO DATA(ls_x)`, `APPEND ls_x TO lt_x` | **ห้าม** [@abap-750-short-forms] |
| `SELECT * FROM ekpo` ไม่มี INTO | วางลงตัวแปรของ TABLES | `INTO @DATA(ls_ekpo)` | **ห้าม** [@abap-750-select-short] |
| `LIKE ekpo-menge` ไม่มี TABLES | ชนิดจาก dictionary ส่วน LIKE ตัวแปรใช้ได้ทุกที่ | `TYPE ekpo-menge` | **ห้าม** [@abap-750-like] |
| `RANGES r FOR ekko-lifnr.` | ตารางเงื่อนไขแบบ SELECT-OPTIONS | `DATA r TYPE RANGE OF ekko-lifnr.` | **ห้าม** [@abap-750-ranges] |
| `ON CHANGE OF x.` | ทำเมื่อค่าไม่เท่าครั้งก่อน | เก็บค่าเดิมไว้เทียบด้วย IF | **ห้าม** [@abap-750-on-change] |
| `FIELD-SYMBOLS <f>.` ไม่มีชนิด | ชี้ไปที่อะไรก็ได้ [@abap-750-fs-untyped] | `TYPE any` | **ห้าม** |
| `FORM ... TABLES` | ก้อนโค้ดที่เรียกด้วย PERFORM ซึ่ง method ยังเรียกได้ | method | **ห้าม** |
| `SELECT ... ENDSELECT` | วนทีละแถว | `INTO TABLE` | ได้ ถ้ามี INTO |
| `REFRESH gt_x.` | ล้างตาราง | `CLEAR lt_x.` | ได้ |
| MOVE-CORRESPONDING | คัดลอกช่องที่ชื่อตรงกัน | `CORRESPONDING #( )` | ได้ |
| CHECK, EXIT นอก loop | ออกจาก FORM | IF กับ RETURN | ได้ |
| BINARY SEARCH | ค้นแบบผ่าครึ่ง ต้องเรียงก่อน | SORTED TABLE | ได้ |
| AT NEW, AT END OF | ขึ้นกลุ่ม จบกลุ่ม ดูช่องทางซ้ายด้วย | GROUP BY | ได้ |
| SUM ใน AT END OF | บวกช่องตัวเลขของทุกแถวในกลุ่ม [@abap-750-sum] รวมแถวที่ CHECK ข้ามไปแล้ว | บวกเอง | ได้ |
| DEFINE | macro | method | ได้ |

## อาการคล้ายกัน แต่คนละเหตุ

| อาการ | ดูที่ไหนก่อน | มักเป็นเพราะ |
|---|---|---|
| ผู้ขายรายเดียวมีหลายยอด | SORT ก่อน LOOP และช่องที่อยู่หน้าช่องที่ตัดยอด | ไม่ได้เรียง หรือมีคนเพิ่มช่องไว้ข้างหน้า |
| ชื่อเป็นดอกจันทั้งช่อง | บรรทัดนั้นอยู่ระหว่าง AT กับ ENDAT ไหม | อ่านช่องที่อยู่ทางขวา |
| ชื่อหายบางราย | SORT ของตารางที่ค้น | BINARY SEARCH บนตารางที่ไม่เรียง |
| วันส่งหรือชื่อซ้ำกับบรรทัดก่อนหน้า | มี CLEAR ก่อน SELECT SINGLE หรือ READ TABLE ไหม | หาไม่เจอแล้วแถวเก่าค้าง |
| ทุกบรรทัดถูก แต่ยอดรวมไม่ตรงรายงานมาตรฐาน | ตารางและเงื่อนไขที่อ่าน | คนละเรื่องกับบทนี้ ดูบทที่ 7 |

::: check ก่อนบันทึกโปรแกรมรุ่นเก่า
- บอกได้ว่าแต่ละ FORM อ่านและเติมตัวแปรกลางตัวไหน
- ทุกที่ที่เขียนชื่อตารางซึ่งมี header line ตอบได้ว่าหมายถึงตารางหรือแถวเดียว
- ไล่ตั้งแต่ CHECK ที่เพิ่มหรือย้าย ไปจนถึง ENDLOOP แล้วว่าอะไรถูกข้าม
- SORT ตรงกับช่องที่ใช้ใน AT และ BINARY SEARCH
- บวกยอดเองทุกกลุ่ม ทั้งก่อนและหลังแก้
- บอกคนใช้แล้วว่าบรรทัดไหนในรายการจะหายหรือเปลี่ยน
:::
