# ตาราง customizing และจุดที่ ABAP เข้าไปอ่านหรือแทรกได้

บ่ายวันอังคารที่ 22.06.2027 สามตู้สุดท้ายของใบขาย 12435 เพิ่งออกจากโรงงาน ผู้จัดการโรงงานถามคนวางแผนเรื่องเดียว เย็นวันศุกร์มีโครงดี 49 ตัวของใบ 1000908 วางอยู่บนพื้นฝ่ายเชื่อมแล้ว ทำไมไม่มีใครเห็น คนวางแผนเปิดรายงานที่ทีม SAP เคยทำให้ รายงานบอกว่าใบ 1000905 ผลิตดี 197 ตัว ทั้งที่สั่งแค่ 100 ตัว ใบของโครงผิดแบบนี้ทุกใบ เขาจึงเลิกเปิดไปตั้งแต่เดือนพฤษภาคม

คนคีย์ฝากอีกเรื่อง ทุกเย็นเขาพิมพ์ใบลงงานเข้า `CO11N` ทีละใบ ทั้งที่หัวหน้ากะพิมพ์ตัวเลขชุดเดียวกันไว้ใน Excel แล้ว

บทนี้เขียนให้ทีม SAP ทำสองโจทย์นั้นตั้งแต่เลือกตารางจนทดสอบ ตามด้วยตารางของ BOM กับ routing ค่าตั้งอยู่จอไหน (คนวางแผนควรอ่านหัวข้อนี้) และจุดที่แทรกกติกาของบริษัท

เนื้อหาตรงกับ SAP S/4HANA Finance 1605 (ต่อไปเรียก 1605) ซึ่งงานผลิตยังเป็น SAP ERP 6.0 บริษัท เลขเอกสาร และตัวเลขเป็นค่าสมมติ โค้ดใช้ไวยากรณ์ของ ABAP 7.50 แต่**ยังไม่เคยรันในระบบใดเลย** ให้ถือเป็นร่างที่ต้องทดสอบเอง ในเรื่องนี้ระบบทดสอบคัดลอกจากระบบจริงตอนบ่ายสี่ของวันศุกร์ที่ 18.06.2027 ก่อนคนคีย์ลงงานของวันนั้น เราจึงรู้คำตอบล่วงหน้าทุกข้อ

## ใบสั่งผลิตหนึ่งใบอยู่ในกี่ตาราง

```flow
id: ch18-order-tables
caption: ใบสั่งผลิตหนึ่งใบกระจายอยู่ในตารางเหล่านี้ คำบนเส้นคือช่องที่ใช้ต่อกัน
colW: 160
gapX: 74
gapY: 48
nodes:
  - {id: plaf, at: [0, 0], t: PLAF, s: "ข้อเสนอของ MRP\nแปลงแล้วแถวหายไป", k: ext}
  - {id: afpo, at: [1, 0], t: AFPO, s: "วัสดุ จำนวนสั่ง\nจำนวนรับเข้า", k: table}
  - {id: crhd, at: [2, 0], t: CRHD, s: "ชื่อ work center", k: table}
  - {id: aufk, at: [0, 1], t: AUFK, s: "ประเภทใบ plant\nวันที่ปิดใบ", k: table}
  - {id: afko, at: [1, 1], t: AFKO, s: "วันเริ่ม วันจบ และเลข\nที่ใช้ไปตารางอื่น", k: start}
  - {id: afvc, at: [2, 1], t: AFVC, s: "ขั้นตอนและ\ncontrol key", k: table}
  - {id: afvv, at: [3, 1], t: AFVV, s: "ยอดสะสมของ\nแต่ละขั้นตอน", k: table}
  - {id: jest, at: [0, 2], t: JEST, s: "สถานะทีละตัว", k: table}
  - {id: resb, at: [1, 2], t: RESB, s: "ชิ้นส่วนที่จองไว้", k: table}
  - {id: afru, at: [2, 2], t: AFRU, s: "การยืนยันทีละครั้ง", k: table}
  - {id: affw, at: [3, 2], t: AFFW, s: "ของที่ตัดไม่ได้\nรอใน COGI", k: warn}
edges:
  - [plaf, afpo, PLNUM, {dash: true}]
  - [afpo, afko, AUFNR, {o: b, i: t}]
  - [aufk, afko, AUFNR]
  - [aufk, jest, OBJNR, {o: b, i: t}]
  - [afko, afvc, AUFPL]
  - [afko, resb, RSNUM, {o: b, i: t}]
  - [afvc, crhd, ARBID, {o: t, i: b}]
  - [afvc, afvv, APLZL]
  - [afvc, afru, RUECK, {o: b, i: t}]
  - [afru, affw, RMZHL]
```

เลขสามชุดนี้พาไปได้ทุกตารางของใบ

- **AUFPL กับ APLZL** ขั้นตอนไม่ได้ผูกด้วยเลขใบ `AFVC` ไม่มีช่อง AUFNR ต้องเอา `AFKO-AUFPL` ไปหา แล้วใช้ AUFPL คู่กับ APLZL ต่อไปที่ `AFVV` กับ `KBED` (ภาระงาน บทที่ 8)
- **RUECK กับ RMZHL** `AFVC-RUECK` คือเลขยืนยันของขั้นตอน `AFRU` หนึ่งแถวคือหนึ่งครั้งของเลขนั้น รายการที่ตัดหรือรับไม่สำเร็จใน `AFFW` ก็อ้างคู่นี้ [@ds-affw]
- **OBJNR** เลข object ที่ใช้หาสถานะ ของหัวใบขึ้นต้นด้วย OR ส่วน `JEST` เก็บสถานะเป็นรหัสภายใน เช่น I0002 คือ REL และ I0045 คือ TECO [@help-c06cb653] นับเฉพาะแถวที่ `JEST-INACT` ว่าง เพราะสถานะที่ถูกถอนแล้วยังอยู่ในตาราง ชื่อย่ออยู่ที่ `TJ02T`

`AUFK` ใช้ร่วมกันหลายโมดูล ทั้ง internal order ของ CO และใบซ่อมของ PM ใส่ `AUFK-AUTYP` = 10 เสมอเพื่อเอาเฉพาะใบสั่งผลิต [@ds-auftyp] ชั่วโมงที่คิดเงินไม่ได้และรอใน `COFC` อยู่ที่ `AFRC`

## โจทย์ที่ 1 รายงานที่ตอบว่าของดีอยู่ที่ไหน

### ขั้นที่ 1 ดูก่อนว่าต้องเขียนใหม่ไหม

ถ้าขาดแค่คอลัมน์เดียว เติมช่องของบริษัทใน `COOIS` ได้ด้วย BAdI ชื่อ WORKORDER_INFOSYSTEM [@help-e804b753] โจทย์นี้เขียนใหม่เพราะหนึ่งบรรทัดต้องเอาของดีจากขั้นตอนสุดท้าย ของเสียจากทุกขั้นตอน และยอดรับเข้าจากหัวใบมารวมกัน ซึ่ง `COOIS` แยกไว้คนละรายการ

### ขั้นที่ 2 หาว่า 197 มาจากไหน

ใบ 1000905 มีสองขั้นตอน พับดี 100 เชื่อมดี 97 (บทที่ 12) และ 100 + 97 คือ 197 โปรแกรมเก่าบวกของดีทุกขั้นตอน โครงหนึ่งตัวจึงถูกนับสองครั้ง ตอนเขียนไม่มีใครเห็น เพราะตอนนั้นโครงมีขั้นตอนเดียว เพิ่งแยกงานพับออกมาเมื่อ 05.05.2027 (บทที่ 4)

ก่อนสรุปต้องลองใบที่สอง เพราะเลขเดียวกันมาจากความผิดอีกแบบได้ ขั้นตอนเชื่อมของใบนี้เคยถูกยกเลิกแล้วคีย์ใหม่ เปิด `SE16N` ตาราง `AFRU` ด้วยเลขยืนยัน 21508 จะเห็นสี่แถว

```sapgui
id: ch18-afru
caption: SE16N ตาราง AFRU ของขั้นตอนเชื่อมในใบ 1000905 สี่แถว แต่นับได้แค่แถวที่ 1 กับ 4 (ตัดศูนย์นำหน้าออกให้อ่านง่าย)
tcode: SE16N
title: General Table Display
menu: [Table, Edit, Goto, Extras, Environment, System, Help]
body:
  - rows:
      - [{l: Table, v: AFRU, w: 12, ro: true, d: Order Confirmations}, {l: Confirmation, v: "21508", w: 11}]
  - table:
      sel: false
      cols: [{h: Counter, w: 8}, {h: Entered, w: 11}, {h: Yield, w: 7, r: true}, {h: Scrap, w: 7, r: true}, {h: Cause, w: 7}, {h: Rev, w: 5}, {h: CcldConf, w: 9}]
      rows:
        - ["1", 15.06.2027, "49", "1", W010, "", "0"]
        - ["2", 16.06.2027, "50", "0", "", {v: X, n: 1}, "0"]
        - ["3", 17.06.2027, {v: "50", n: 3}, "0", "", "", {v: "2", n: 2}]
        - ["4", 17.06.2027, "48", "2", W020, "", "0"]
notes:
  - "ครั้งที่ถูกยกเลิก เก็บที่ `AFRU-STOKZ`"
  - "แถวที่เกิดจากการยกเลิก ชี้กลับไปครั้งที่ 2 เก็บที่ `AFRU-STZHL`"
  - "จะเก็บเป็นบวกหรือลบ เราไม่พบเอกสารยืนยัน เปิดดูในระบบของคุณ"
```

ถ้าแถวที่ 3 เก็บเป็นบวก คนที่รวม `AFRU` ทุกแถวของขั้นตอนเชื่อมจะได้ 49 + 50 + 50 + 48 = 197 เท่ากันพอดี ใบ 1000908 ไม่เคยถูกยกเลิก จึงแยกสองแบบนี้ออกจากกันได้ บวกทุกขั้นตอนได้ 100 + 98 = 198 บวกเฉพาะขั้นตอนเชื่อมได้ 49 + 49 = 98 รายงานเก่าบอก 198 ต้นเหตุจึงเป็นแบบแรก

ถ้าต้องอ่านทีละครั้ง ตัดแถวที่ `AFRU-STOKZ` มีค่าและแถวที่ `AFRU-STZHL` ไม่เป็นศูนย์ออกทั้งคู่ แถวที่ 3 จะเป็นบวกหรือลบก็ได้ผลถูก โจทย์นี้ไม่ต้องอ่าน `AFRU` เลย เพราะยอดสุทธิของขั้นตอนอยู่ที่ `AFVV` แล้ว

### ขั้นที่ 3 เขียนโปรแกรมอ่าน

```abap
REPORT zpp_order_progress.

TYPES: BEGIN OF ty_out,
         aufnr TYPE aufk-aufnr,  matnr TYPE afpo-matnr,  vornr TYPE afvc-vornr,
         psmng TYPE afpo-psmng,  good  TYPE afvv-lmnga,  scrap TYPE afvv-xmnga,
         todo  TYPE p LENGTH 7 DECIMALS 3,  wemng TYPE afpo-wemng,
         floor TYPE p LENGTH 7 DECIMALS 3,  meins TYPE afpo-meins,
         gltrp TYPE afko-gltrp,  sttxt TYPE bsvx-sttxt,  objnr TYPE aufk-objnr,
       END OF ty_out.
DATA: gt_out  TYPE STANDARD TABLE OF ty_out,  gs_afpo TYPE afpo,
      gs_afko TYPE afko,  gv_last TYPE aufk-aufnr,  gv_done TYPE abap_bool.

SELECT-OPTIONS: s_werks FOR gs_afpo-dwerk OBLIGATORY,
                s_aufnr FOR gs_afpo-aufnr, s_gstrp FOR gs_afko-gstrp.

START-OF-SELECTION.
  SELECT k~aufnr, k~objnr, i~matnr, i~psmng, i~wemng, i~meins, h~gltrp,
         o~vornr, q~lmnga, q~xmnga, c~ruek, c~rework
    FROM aufk AS k
    INNER JOIN afko AS h ON h~aufnr = k~aufnr
    INNER JOIN afpo AS i ON i~aufnr = k~aufnr
    INNER JOIN afvc AS o ON o~aufpl = h~aufpl
    INNER JOIN afvv AS q ON q~aufpl = o~aufpl AND q~aplzl = o~aplzl
    INNER JOIN t430 AS c ON c~plnaw = h~plnaw AND c~steus = o~steus
    WHERE k~autyp = '10'        AND k~loekz = @space
      AND h~ftrmi <> '00000000' AND k~idat2 = '00000000'
      AND i~posnr = '0001'      AND i~dwerk IN @s_werks
      AND k~aufnr IN @s_aufnr   AND h~gstrp IN @s_gstrp
      AND o~plnfl = '000000'    AND o~sumnr = '00000000' AND o~loekz = @space
    ORDER BY k~aufnr ASCENDING, o~vornr DESCENDING
    INTO TABLE @DATA(gt_op).

  LOOP AT gt_op ASSIGNING FIELD-SYMBOL(<op>).
    IF <op>-aufnr <> gv_last.
      APPEND CORRESPONDING #( <op> EXCEPT vornr ) TO gt_out
        ASSIGNING FIELD-SYMBOL(<out>).
      gv_last = <op>-aufnr.
      gv_done = abap_false.
    ENDIF.
    <out>-scrap = <out>-scrap + <op>-xmnga.    " ของเสียบวกทุกขั้นตอน
    CHECK gv_done = abap_false AND <op>-ruek <> '3'.   " 3 = ยืนยันไม่ได้
    <out>-good = <out>-good + <op>-lmnga.
    IF <op>-rework = abap_false.    " งานแก้ต่อท้าย: บวกแล้วถอยไปอีกขั้น
      <out>-vornr = <op>-vornr.
      gv_done = abap_true.
    ENDIF.
  ENDLOOP.

  LOOP AT gt_out ASSIGNING <out>.
    <out>-todo  = <out>-psmng - <out>-good - <out>-scrap.
    <out>-floor = <out>-good - <out>-wemng.
    CALL FUNCTION 'STATUS_TEXT_EDIT'
      EXPORTING  objnr = <out>-objnr  spras = sy-langu
      IMPORTING  line  = <out>-sttxt
      EXCEPTIONS OTHERS = 1.
  ENDLOOP.

  TRY.
      cl_salv_table=>factory( IMPORTING r_salv_table = DATA(go_alv)
                              CHANGING  t_table      = gt_out ).
      go_alv->get_functions( )->set_all( ).
      DATA(go_cols) = go_alv->get_columns( ).
      go_cols->get_column( 'TODO' )->set_medium_text( 'To finish' ).
      go_cols->get_column( 'FLOOR' )->set_medium_text( 'Not received' ).
      go_cols->get_column( 'OBJNR' )->set_technical( ).
      go_alv->display( ).
    CATCH cx_static_check INTO DATA(gx_alv).
      MESSAGE gx_alv TYPE 'S' DISPLAY LIKE 'E'.
  ENDTRY.
```

โค้ดไล่ขั้นตอนจากท้ายขึ้นมา เจอตัวแรกที่นับได้ก็หยุด แต่ละเงื่อนไขในตารางนี้กันเลขผิดคนละแบบ

| ในโค้ด | ถ้าไม่ใส่จะเกิดอะไร |
|---|---|
| ของเสียบวกทุกขั้นตอน | ของที่ทิ้งตั้งแต่ตอนพับหายไปจากรายงาน |
| เจอขั้นตอนงานแก้ บวกแล้วถอยไปอีกขั้น (`T430-REWORK`) | ใบ 1000910 มีขั้นตอน 0030 แก้แนวเชื่อม (บทที่ 14) จะเห็นของดี 4 แทนที่จะเป็น 98 + 4 = 102 |
| ข้าม control key ที่ยืนยันไม่ได้ (`T430-RUEK` = 3) | ขั้นตอนท้ายที่ไม่มีใครยืนยันทำให้ของดีเป็น 0 ทั้งใบ [@ds-ruek] |
| ต่อ `T430` ด้วย `T430-PLNAW` คู่กับ STEUS | key ของตารางมีสองช่อง ใช้ STEUS ช่องเดียวอาจได้ control key ชื่อเดียวกันของโมดูลอื่น |
| `AFVC-LOEKZ` ว่าง `AFVC-SUMNR` เป็นศูนย์ | ขั้นตอนที่ลบแล้วหรือขั้นตอนย่อยถูกหยิบเป็นขั้นตอนสุดท้าย |
| `AUFK-IDAT2` (วันที่ TECO) ว่าง | ใบเก่าที่ปิดแล้วปนมาทุกปี |

โค้ดนี้ยังไม่ครอบสามกรณี คือใบที่มีขั้นตอนขนานกัน (`AFVC-PLNFL` หลายค่า) ใบที่ได้ของหลายตัวพร้อมกัน และใบที่หน่วยของขั้นตอน (`AFVV-MEINH`) ไม่ใช่หน่วยของหัวใบ กรณีหลังต้องแปลงหน่วยก่อน

หัวใบมีของดีที่ยืนยันแล้วให้ที่ `AFKO-IGMNG` ใช้สอบทานได้ แต่เราไม่พบเอกสารว่านับงานแก้อย่างไร จึงไม่ใช้เป็นตัวหลัก

SELECT ไม่ตรวจสิทธิ์ให้ ถ้าคนของโรงงานหนึ่งไม่ควรเห็นของอีกโรงงาน ต้องใส่ AUTHORITY-CHECK เอง ตัวที่คุม plant ของ order type คือ C_AFKO_AWK [@help-7370bd53] ช่องที่ต้องส่งดูใน `SU21`

### ขั้นที่ 4 เทียบกับของที่รู้คำตอบ

เลือกใบที่เริ่มวันที่ 14.06 ถึง 22.06.2027 แล้วรันหลังลงงานของวันศุกร์ที่ 18.06 ครบ ผลต้องเป็นแบบนี้

```sapgui
id: ch18-progress
caption: ผลของ ZPP_ORDER_PROGRESS (ผูกกับ T-code ZPP_PROGRESS) ของเย็นวันศุกร์ 18.06.2027 แสดงเฉพาะสถานะหลัก และตัดคอลัมน์หน่วยกับวันเสร็จออก
tcode: ZPP_PROGRESS
title: Order Progress
menu: [List, Edit, Goto, Views, Settings, System, Help]
body:
  - table:
      sel: false
      cols: [{h: Order, w: 8}, {h: Material, w: 15}, {h: OpAc, w: 5, n: 1}, {h: Quantity, w: 8, r: true}, {h: Yield, w: 6, r: true}, {h: Scrap, w: 6, r: true}, {h: To finish, w: 9, r: true}, {h: GR qty, w: 7, r: true}, {h: Not received, w: 12, r: true}, {h: System status, w: 14}]
      rows:
        - ["1000903", FG-CABINET-001, "0010", "60", "60", "0", "0", "60", "0", REL CNF DLV]
        - ["1000905", SF-FRAME-001, "0020", "100", {v: "97", n: 2}, "3", "0", "97", "0", REL CNF DLV]
        - ["1000906", FG-CABINET-001, "0010", "100", "97", "0", {v: "3", n: 3}, "97", "0", REL PCNF PDLV]
        - {c: ["1000908", SF-FRAME-001, "0020", "100", "49", "1", "50", "0", {v: "49", n: 4}, REL PCNF], sel: true}
        - ["1000909", FG-CABINET-001, "0010", "100", "0", "0", "100", "0", "0", REL]
        - ["1000910", SF-FRAME-001, "0020", {v: "103", n: 5}, "0", "0", "103", "0", "0", REL]
        - ["1000911", FG-CABINET-002, "0030", "40", "0", "0", "40", "0", "0", REL]
        - ["1000912", SF-FRAME-001, "0020", "3", "0", "0", "3", "0", "0", {v: REL PCNF, n: 6}]
notes:
  - "ขั้นตอนที่ใช้นับของดี ใส่ไว้ให้คนอ่านตรวจได้"
  - "97 ไม่ใช่ 197"
  - "สามตู้ที่รอโครง"
  - "โครงดีที่อยู่บนพื้น ยังไม่รับเข้าคลัง"
  - "รวมของเสียที่เผื่อไว้ 3 ตัว เก็บที่ `AFPO-PSMNG`"
  - "พับครบแล้ว 3 ตัว แต่ยังไม่ผ่านขั้นตอนสุดท้าย ของดีจึงเป็น 0"
```

ใบ 1000906 ขาดโครงสามตัว บรรทัดถัดมามีโครงดีบนพื้น 49 ตัว ถ้าเห็นแบบนี้ในเย็นวันศุกร์ คนวางแผนก็ยืมได้สามตัว (บทที่ 1)

| ลอง | ต้องเห็น |
|---|---|
| ใบ 1000905 | 97 ตรงกับ Yield ของขั้นตอน 0020 ใน `COOIS` รายการ Operations |
| ใส่เลขใบ 1000893 ซึ่ง TECO ไปเมื่อ 07.06 | ไม่ขึ้น |
| ใบ 1000910 เมื่อมีข้อมูลถึงเย็นวันพุธ 23.06 | ของดี 102 ของเสีย 1 เหลือ 0 ยังไม่รับเข้า 102 |

## โจทย์ที่ 2 ส่งใบลงงานจากไฟล์เข้า SAP

ถ้าหน้างานมีเครื่องบันทึกเวลาหรือระบบ MES ใช้ช่องทางของ SAP ชื่อ PP-PDC ซึ่งส่งงานออกไปและรับการยืนยันกลับเข้ามา [@help-d7ffb753] โรงงานในเรื่องมีแค่ Excel วันละไม่กี่แถว โปรแกรมเล็กพอแล้ว

### ขั้นที่ 1 ตกลงหน้าตาไฟล์

หนึ่งแถวคือหนึ่งใบลงงาน ไม่มีแถวหัวตาราง เรียงเป็น เลขใบสั่งผลิต · ขั้นตอน · วันที่ทำงาน · ใบลงงานที่ · ของดี · ของเสีย · เหตุผล · ชั่วโมงตั้งงาน · ชั่วโมงแรงงาน · ข้อความ ไฟล์ตัวอย่างของวันศุกร์ที่ 18.06 มีสามแถว

```
1000906;0010;18.06.2027;1;47;0;;0;48;
1000908;0020;18.06.2027;1;49;1;W010;0;61;
1000912;0010;18.06.2027;1;3;0;;0;1.5;
```

- **ใบลงงานที่** ปกติเป็น 1 ถ้าวันเดียวกันขั้นตอนเดียวกันเสียด้วยสองสาเหตุ จะมีใบที่ 2 เพราะยืนยันหนึ่งครั้งใส่เหตุผลได้รหัสเดียว (บทที่ 12)
- **ชั่วโมงเป็น H ทุกแถว** routing ของตู้ใช้ MIN ของโครงใช้ H ให้ระบบแปลงหน่วยเอง อย่าให้คนคูณ 60
- **ไม่มีช่อง Final** โปรแกรมส่ง fin_conf เป็น 1 ให้ระบบตัดสินจากจำนวน [@ds-aueru] งานที่จบก่อนครบให้คีย์เองใน `CO11N`
- **ระวัง Excel สองเรื่อง** ขั้นตอน 0010 มักเหลือแค่ 10 ซึ่งโค้ดเติมศูนย์ให้ ส่วนตัวคั่นขึ้นกับเครื่องที่บันทึก บางเครื่องได้ , แทน ; เปิดไฟล์แรกดูด้วย Notepad ก่อน

### ขั้นที่ 2 กันไม่ให้ใบลงงานเดียวลงสองครั้ง

ไฟล์ถูกส่งซ้ำเสมอ ส่วนใหญ่เพราะแก้แถวเดียวแล้วส่งมาใหม่ทั้งไฟล์ ถ้าลงซ้ำ ของดี กล่องที่ตัด และตู้ในคลังจะเกินจริงพร้อมกัน ตารางของบริษัทชื่อ ZPP_CONF_LOG จึงเก็บหนึ่งแถวต่อหนึ่งใบลงงาน key คือ MANDT, AUFNR, VORNR, BUDAT และ SEQNO (ใบลงงานที่) ซึ่งเป็นสิ่งที่อยู่บนใบลงงาน อย่าใช้เลขแถวในไฟล์ แทรกแถวเดียวเลขก็เลื่อนหมด ช่องที่เหลือคือ RUECK กับ RMZHL ไว้เปิด `CO14` ตามดู และ LMNGA, XMNGA, ERNAM, ERSDA

SEQNO เป็น NUMC ยาว 2 หลัก ส่วนช่องอื่นใช้ data element เดียวกับ `AFRU` ตอนสร้างใน `SE11` ต้องบอกหน่วยของ LMNGA กับ XMNGA ด้วย ให้อ้าง `AFVV-MEINH` ไม่อย่างนั้น activate ไม่ผ่าน

ทำจบทีละใบลงงาน แถวที่ผิดจะได้ไม่ถ่วงแถวที่ถูก

1. ดู log ถ้าใบลงงานนี้เคยลงแล้ว บอกเลขครั้งเดิมแล้วข้าม
2. INSERT log เพื่อจองไว้ ยังไม่ commit ถ้ามีคนโหลดไฟล์เดียวกันพร้อมกัน คนที่สองจะรอตรงนี้ แล้วได้ข้อความ 013
3. เรียก BAPI ซึ่งยืนยัน ตัดสต็อกกล่อง และรับตู้เข้าคลังในครั้งเดียว
4. ผ่านก็ COMMIT ไม่ผ่านก็ ROLLBACK แถวใน log กับการยืนยันอยู่หรือหายไปด้วยกัน
5. นับแถวใน `AFFW` เพราะการยืนยันผ่านได้ทั้งที่ของตัดไม่ได้และไปค้างใน `COGI`

ข้อ 4 ทำได้เพราะ SET UPDATE TASK LOCAL ให้ BAPI เขียนฐานข้อมูลใน commit เดียวกับ log คำสั่งนี้หมดอายุเมื่อ commit ต้องสั่งใหม่ทุกแถว [@abap-750-update-local] (เหตุผลเต็มอยู่ในคู่มือ SAP CO บทที่ 18) ถ้ายกเลิกใน `CO13` แล้วจะส่งใหม่ ให้เปลี่ยนช่องใบลงงานที่เป็นเลขถัดไป อย่าลบแถวเดิมใน log

### ขั้นที่ 3 เขียนโปรแกรม

```abap
REPORT zpp_conf_load.

PARAMETERS: p_file TYPE string LOWER CASE OBLIGATORY,
            p_test AS CHECKBOX DEFAULT 'X'.

DATA: gt_line  TYPE STANDARD TABLE OF string,
      gt_tt    TYPE STANDARD TABLE OF bapi_pp_timeticket,
      gt_ret   TYPE STANDARD TABLE OF bapi_coru_return,
      gs_log   TYPE zpp_conf_log,
      gs_end   TYPE bapiret2,
      gv_vgwts TYPE afvc-vgwts,
      gv_msg   TYPE c LENGTH 100.

START-OF-SELECTION.
  cl_gui_frontend_services=>gui_upload( EXPORTING  filename = p_file
                                        CHANGING   data_tab = gt_line
                                        EXCEPTIONS OTHERS   = 1 ).
  IF sy-subrc <> 0.
    MESSAGE s010(zpp) DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

  LOOP AT gt_line INTO DATA(gv_line) WHERE table_line IS NOT INITIAL.
    DATA(gv_row) = sy-tabix.
    CLEAR: gs_log, gt_tt, gt_ret.
    SPLIT gv_line AT ';' INTO DATA(gv_aufnr) DATA(gv_vornr) DATA(gv_date) DATA(gv_seq)
                              DATA(gv_good)  DATA(gv_scrap) DATA(gv_cause)
                              DATA(gv_setup) DATA(gv_labor) DATA(gv_text).
    TRY.
        gs_log = VALUE #(
          aufnr = |{ gv_aufnr ALPHA = IN WIDTH = 12 }|  seqno = gv_seq
          vornr = |{ gv_vornr ALPHA = IN WIDTH = 4 }|
          budat = gv_date+6(4) && gv_date+3(2) && gv_date(2)
          lmnga = gv_good  xmnga = gv_scrap  ernam = sy-uname  ersda = sy-datum ).
        " เลขยืนยันชี้ขั้นตอนได้ตรงตัว ไม่ต้องส่งเลขใบกับลำดับ
        SELECT SINGLE o~rueck, o~vgwts
          FROM afko AS h INNER JOIN afvc AS o ON o~aufpl = h~aufpl
          WHERE h~aufnr = @gs_log-aufnr AND o~vornr = @gs_log-vornr
            AND o~plnfl = '000000'      AND o~sumnr = '00000000' AND o~loekz = @space
          INTO (@gs_log-rueck, @gv_vgwts).
        IF sy-subrc <> 0 OR gv_vgwts <> 'SAP1'.
          MESSAGE e011(zpp) WITH gv_aufnr gv_vornr INTO gv_msg.
          PERFORM show USING gv_row 'E'.
          CONTINUE.
        ENDIF.
        APPEND VALUE #(
          conf_no        = gs_log-rueck  postg_date = gs_log-budat  fin_conf  = '1'
          yield          = gs_log-lmnga  scrap      = gs_log-xmnga
          dev_reason     = gv_cause      conf_text  = gv_text
          conf_activity1 = gv_setup      conf_acti_unit1_iso = 'HUR'
          conf_activity3 = gv_labor      conf_acti_unit3_iso = 'HUR' ) TO gt_tt.
      CATCH cx_sy_conversion_error cx_sy_range_out_of_bounds.
        MESSAGE e012(zpp) INTO gv_msg.
        PERFORM show USING gv_row 'E'.
        CONTINUE.
    ENDTRY.

    SELECT SINGLE rmzhl FROM zpp_conf_log
      WHERE aufnr = @gs_log-aufnr AND vornr = @gs_log-vornr
        AND budat = @gs_log-budat AND seqno = @gs_log-seqno INTO @DATA(gv_old).
    IF sy-subrc = 0.
      MESSAGE s013(zpp) WITH gs_log-rueck gv_old INTO gv_msg.
      PERFORM show USING gv_row 'S'.
      CONTINUE.
    ENDIF.

    IF p_test = abap_false.
      SET UPDATE TASK LOCAL.
      INSERT zpp_conf_log FROM @gs_log.
      IF sy-subrc <> 0.    " อีกคนกำลังโหลดใบเดียวกัน
        MESSAGE e013(zpp) WITH gs_log-rueck space INTO gv_msg.
        PERFORM show USING gv_row 'E'.
        CONTINUE.
      ENDIF.
    ENDIF.

    CALL FUNCTION 'BAPI_PRODORDCONF_CREATE_TT'
      EXPORTING testrun       = p_test
      TABLES    timetickets   = gt_tt
                detail_return = gt_ret.
    DATA(gv_bad) = abap_false.
    LOOP AT gt_ret INTO DATA(gs_ret).
      gv_msg = gs_ret-message.
      PERFORM show USING gv_row gs_ret-type.
      IF gs_ret-type CA 'EA'.
        gv_bad = abap_true.
      ENDIF.
      IF gs_ret-conf_cnt IS NOT INITIAL.
        gs_log-rmzhl = gs_ret-conf_cnt.
      ENDIF.
    ENDLOOP.

    IF p_test = abap_true.
      CHECK gv_bad = abap_false.
      MESSAGE s014(zpp) INTO gv_msg.
      PERFORM show USING gv_row 'S'.
      CONTINUE.
    ENDIF.
    CLEAR gs_end.
    IF gv_bad = abap_true OR gs_log-rmzhl IS INITIAL.
      CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.    " แถวที่จองใน log หายไปด้วย
      gv_bad = abap_true.
    ELSE.
      UPDATE zpp_conf_log FROM @gs_log.
      CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
        EXPORTING wait   = abap_true
        IMPORTING return = gs_end.
    ENDIF.
    IF gv_bad = abap_true OR gs_end-type CA 'EA'.
      MESSAGE e016(zpp) INTO gv_msg.
      PERFORM show USING gv_row 'E'.
      CONTINUE.
    ENDIF.
    SELECT COUNT(*) FROM affw
      WHERE rueck = @gs_log-rueck AND rmzhl = @gs_log-rmzhl INTO @DATA(gv_cogi).
    MESSAGE s015(zpp) WITH gs_log-rueck gs_log-rmzhl gv_cogi INTO gv_msg.
    PERFORM show USING gv_row 'S'.
  ENDLOOP.

FORM show USING iv_row TYPE i iv_type TYPE c.
  WRITE: / iv_row, gs_log-aufnr, gs_log-vornr, gs_log-seqno, iv_type, gv_msg.
ENDFORM.
```

ข้อความของบริษัทสร้างใน `SE91` class ZPP

```
010  File cannot be read
011  Operation & & not found, or its standard value key is not SAP1
012  Date or number cannot be read
013  Already posted as confirmation & counter &
014  Checked, nothing posted
015  Posted as confirmation & counter &, & item(s) left in COGI
016  Not posted, rolled back
030  Enter the jig number in the confirmation text for reason &
```

จุดที่พลาดกันบ่อย

- **ชั่วโมงช่องที่ 3 คือแรงงาน เพราะ SAP1 เรียงเป็น Setup, Machine, Labor** ชุดอื่นช่องที่ 3 อาจเป็นเรื่องอื่น ชั่วโมงจะคูณราคาผิดตัวโดยไม่มี error โค้ดจึงหยุดเมื่อ `AFVC-VGWTS` ไม่ใช่ SAP1 ลำดับของแต่ละชุดดูที่ `TC21`
- **ไม่ส่งตาราง GOODSMOVEMENTS** เพื่อให้ระบบตัดสต็อกกล่องและรับตู้เองแบบเดียวกับ `CO11N` ฟังก์ชันที่ BAPI เรียกต่อ [@ds-wil-create-tt] มีทั้งตัวตัดชิ้นส่วนและตัวรับเข้าอัตโนมัติ [@ds-wil-ri-tt] แต่ไม่มีเอกสารบอกเงื่อนไข ให้อ่านเอกสารของ BAPI ใน `SE37` แล้วพิสูจน์ด้วยแถวแรกของไฟล์
- **ดู DETAIL_RETURN ไม่ใช่ RETURN** ตัวรวมบอกแค่ `RU 505` "&1 confirmations are incorrect. For details see parameter DETAIL_RETURN"
- **POST_WRONG_ENTRIES ปล่อยเป็น 0** ค่าอื่นเก็บแถวที่ผิดไว้แก้ใน `CO16N` ได้ [@ds-create-tt; @help-4805b753] แต่แถวที่แก้ตรงนั้นไม่อยู่ใน log ของเรา ส่งไฟล์เดิมซ้ำก็ลงซ้ำ
- **ตั้งเป็น job ไม่ได้** GUI_UPLOAD อ่านไฟล์จากเครื่องของคนกด ถ้าจะตั้งเวลาให้วางไฟล์บน application server แล้วใช้ OPEN DATASET

### ขั้นที่ 4 ทดลอง ลงจริง แล้วตรวจของในคลัง

ไฟล์รอบแรกหัวหน้ากะพิมพ์เหตุผลเป็น W10 ตกศูนย์ไปตัวหนึ่ง

```sapgui
id: ch18-load-test
caption: ZPP_CONF_LOAD (ผูกกับ T-code ZPP_LOAD) รอบทดลอง แถวที่ 2 ไม่ผ่าน ยังไม่มีอะไรลงในระบบ
tcode: ZPP_LOAD
title: Load Confirmations from File
menu: [List, Edit, Goto, System, Help]
body:
  - table:
      sel: false
      cols: [{h: Row, w: 4, r: true}, {h: Order, w: 9}, {h: OpAc, w: 5}, {h: Seq., w: 4}, {h: Ty, w: 3}, {h: Message, w: 60}]
      rows:
        - ["1", "1000906", "0010", "1", S, {v: "Checked, nothing posted", n: 1}]
        - ["2", "1000908", "0020", "1", E, {v: "Invalid reason W10 plant 1000 (check entry)", n: 2}]
        - ["3", "1000912", "0010", "1", S, "Checked, nothing posted"]
notes:
  - "ข้อความ 014 ของเราเอง ขึ้นเมื่อ SAP ตรวจแล้วไม่มี error"
  - "ข้อความของ SAP คือ `RU 060` เหตุผลต้องมีใน `TRUG` ของ plant นั้น"
```

แก้ไฟล์เป็น W010 แล้วเอาติ๊กของ p_test ออก ทั้งสามแถวต้องขึ้นข้อความ 015 และตัวเลขท้ายเป็น 0 แถวแรกได้เลขยืนยัน 21510 ครั้งที่ 2 เพราะวันพฤหัสยืนยันไปแล้ว 50 ตู้ อีกสองแถวคือครั้งที่ 1 ของ 21514 กับ 21526

คำว่า Posted ยังไม่พอ เปิด `MB51` ของใบ 1000906 วันที่ 18.06 ต้องมีกล่องออก 47 ใบด้วย 261 และตู้เข้า 47 ตู้ด้วย 101 และกล่องใน RM01 เหลือ 3 จาก 50 จากนั้นรัน ZPP_ORDER_PROGRESS ผลต้องเท่ากับ [](#fig:ch18-progress) ทุกช่อง

| ลอง | ต้องเห็น |
|---|---|
| ส่งไฟล์เดิมซ้ำทั้งไฟล์ | ข้อความ 013 ทั้งสามแถว จำนวนและสต็อกไม่ขยับ |
| เปิดใบ 1000908 ค้างไว้ใน `CO02` แล้วโหลด | แถวนั้นไม่ผ่าน แถวอื่นผ่าน ปิดจอแล้วส่งซ้ำ ลงเฉพาะแถวที่ค้าง |
| ย้ายกล่องออกจาก RM01 ให้เหลือน้อยกว่า 47 แล้วโหลด | ยืนยันผ่าน แต่เลขท้ายเป็น 1 และมีแถวใน `COGI` เพราะบริษัทไม่ได้ติ๊กให้หยุด (`TCORU-GCANC` บทที่ 11) |
| ของเสีย 1 แต่ไม่ใส่เหตุผล | จดไว้ว่า BAPI กันให้หรือไม่ ถ้าไม่ ให้โปรแกรมกันเอง |
| ให้คนที่ยืนยันใน `CO11N` ของ plant นี้ไม่ได้เป็นคนรัน | ต้องไม่ผ่านทั้งสามแถว ถ้าผ่าน แปลว่า BAPI ไม่ตรวจสิทธิ์ให้ ต้องใส่ AUTHORITY-CHECK เอง |

รอบทดลองมองไม่เห็นสองเรื่อง

- **ใบที่มีคนเปิดค้าง** รอบทดลองตรวจอย่างเดียว ไม่ล็อกใบ [@ds-ri-tt] จึงน่าจะไม่บอก
- **ขั้นตอนก่อนหน้าที่อยู่ในไฟล์เดียวกัน** แต่ละแถวถูกตรวจกับข้อมูลที่ลงแล้วเท่านั้น แถวของ 0020 อาจไม่ผ่านเพราะ 0010 ยังไม่ได้ลง ทั้งที่รอบจริงผ่าน ให้เรียงขั้นตอนจากน้อยไปมากในไฟล์

ข้อความที่อาจเจอใน DETAIL_RETURN เครื่องหมาย & คือที่ที่ระบบใส่ค่าจริง [@ds-ru] ข้อความเรื่องจำนวนและงวดอยู่ในบทที่ 12 เรื่องของขาดอยู่ในบทที่ 11

| ข้อความ | แปลว่า | ทำอย่างไร |
|---|---|---|
| `RU 024` Preceding operation &1 of sequence &2 not yet confirmed | ขั้นตอนก่อนหน้ายังไม่มีใครยืนยัน | ดูว่าใบลงงานของขั้นตอนก่อนหน้าหายไป หรือแค่อยู่ผิดลำดับในไฟล์ |
| `RU 086` Order & is already being processed | มีคนเปิดใบนี้ค้างอยู่ | ให้เขาออกจากใบ แล้วส่งไฟล์เดิมซ้ำ |

## ตารางของ BOM, routing และแผน

BOM กับ routing จัดตารางแบบเดียวกัน คือมีหัว รายการ และตารางตรงกลางที่บอกว่ารายการไหนเป็นของชุดไหน

```flow
id: ch18-master-tables
caption: แถวบนคือ BOM แถวล่างคือ routing ตารางสีแดงคือตัวกลางที่คนมักข้าม
colW: 160
gapX: 74
gapY: 46
nodes:
  - {id: mast, at: [0, 0], t: MAST, s: "วัสดุไหนใช้ BOM ไหน", k: table}
  - {id: stko, at: [1, 0], t: STKO, s: "หัว: base quantity\nstatus", k: table}
  - {id: stas, at: [2, 0], t: STAS, s: "รายการไหนอยู่ใน\nalternative ไหน", k: warn}
  - {id: stpo, at: [3, 0], t: STPO, s: "ชิ้นส่วนและจำนวน", k: table}
  - {id: mkal, at: [0, 1], t: MKAL, s: "production version\nคู่ของ BOM กับ routing", k: start}
  - {id: plmz, at: [3, 1], t: PLMZ, s: "ชิ้นส่วนไหนใช้ที่\nขั้นตอนไหน", k: table}
  - {id: mapl, at: [0, 2], t: MAPL, s: "วัสดุไหนใช้\nrouting ไหน", k: table}
  - {id: plko, at: [1, 2], t: PLKO, s: "หัว: status\nช่วงจำนวน", k: table}
  - {id: plas, at: [2, 2], t: PLAS, s: "ขั้นตอนไหนอยู่ใน\ncounter ไหน", k: warn}
  - {id: plpo, at: [3, 2], t: PLPO, s: "ขั้นตอนและเวลา", k: table}
edges:
  - [mast, stko, STLNR]
  - [stko, stas, STLAL]
  - [stas, stpo, STLKN]
  - [mkal, mast, STLAL, {o: t, i: b}]
  - [mkal, mapl, PLNNR, {o: b, i: t}]
  - [mapl, plko, PLNNR]
  - [plko, plas, PLNAL]
  - [plas, plpo, PLNKN]
  - [plpo, plmz, PLNKN, {o: t, i: b}]
  - [plmz, stpo, STLKN, {o: t, i: b}]
```

`STPO` ไม่มีช่อง alternative และ `PLPO` ไม่มีช่อง group counter โครงใช้ group 50000011 ซึ่งมีสองชุด (บทที่ 4) SELECT ข้างล่างจึงอ่านผ่าน `PLAS`

```abap
SELECT s~plnal, o~vornr, w~arbpl, o~ltxa1, o~vgw03, o~vge03
  FROM plas AS s
  INNER JOIN plpo AS o ON o~plnty = s~plnty AND o~plnnr = s~plnnr AND o~plnkn = s~plnkn
  INNER JOIN crhd AS w ON w~objty = 'A'     AND w~objid = o~arbid
  WHERE s~plnty = 'N' AND s~plnnr = '50000011'
    AND s~loekz = @space AND o~loekz = @space
  ORDER BY s~plnal, o~vornr
  INTO TABLE @DATA(gt_rtg).
```

| PLNAL | VORNR | ARBPL | แรงงานต่อตัว | รวมต่อชุด |
|---|---|---|---|---|
| 1 | 0010 | WELD01 | 1.6 H | 1.6 |
| 2 | 0010 | BEND01 | 0.4 H | |
| 2 | 0020 | WELD01 | 1.2 H | 1.6 |

ถ้าไม่ผ่าน `PLAS` จะได้สามแถวเดิมแต่ไม่รู้ว่าเป็นของชุดไหน รวมได้ 3.2 ชั่วโมง

SELECT แบบนี้ใช้ได้กับชุดที่ไม่เคยแก้ด้วย change number แก้แล้วรายการเดียวจะมีหลายแถวตามวันที่เริ่มใช้ (`STAS-DATUV`, `STPO-DATUV`) BOM ของตู้สองบานจะเป็นแบบนั้นตั้งแต่ 13.07.2027 (บทที่ 16) กรณีนั้นเรียกฟังก์ชันของ SAP ให้คัดตามวันแทน ฝั่ง BOM ใช้ `CS_BOM_EXPL_MAT_V2` ใส่ DATUV ฝั่ง routing ใช้ `CARO_ROUTING_READ` ใส่ PLNTY, PLNNR, PLNAL, DATE_FROM และ DATE_TO [@ds-caro]

อ่านตรงจากตารางเหมาะกับงานตรวจทั้งโรงงาน เช่น หา BOM ที่ base quantity ไม่ใช่ 1 (เรื่องในบทที่ 2) ต่อ `MAST` กับ `STKO` ด้วย STLNR และ STLAL แล้วกรอง `STKO-BMENG` ให้วิศวกรรมดูเดือนละครั้ง เพราะบางแถวตั้งใจให้เป็น 100

### ตารางอื่นที่ใช้ตอบคำถามประจำวัน

| อยากรู้ | อ่านที่ | เงื่อนไขที่คนลืม |
|---|---|---|
| ใบนี้ยังขาดเบิกอะไร | `RESB` ด้วย `AFKO-RSNUM` เอา `RESB-BDMNG` ลบ `RESB-ENMNG` | ตัดแถวที่ลบแล้ว (`RESB-XLOEK`) แถวที่ปิดไว้ว่าไม่เบิกอีก (`RESB-KZEAR`) และ phantom (`RESB-DUMPS`) |
| ใช้ชั่วโมงจริงไปเท่าไร | `AFVV-ISM01` ถึง `AFVV-ISM06` | อ่านหน่วยคู่กันเสมอ (`AFVV-ILE03` ของช่องที่ 3) โครงใช้ H ตู้ใช้ MIN งาน 48 ชั่วโมงของตู้คือ 2,880 |
| ของเข้าออกของใบ | `MSEG` ด้วย `MSEG-AUFNR` | 102 กับ 262 คือการกลับรายการ ต้องหักออก งานจ้างที่รับด้วย 101 ของ PO อาจติดมาด้วย ให้คัดด้วยวัสดุของหัวใบ (บทที่ 15) |
| แผนขาย | `PBIM` หัว `PBED` รายวัน `PBHI` ประวัติ ต่อกันด้วย `PBIM-BDZEI` | ไม่มียอดที่หักใบขายแล้ว (บทที่ 5) |
| work center ใต้ cost center ไหน กำลังเท่าไร | `CRCO` และ `KAKO` ผ่าน `CRHD` | ชื่อ BEND01 มีที่ `CRHD-ARBPL` ที่เดียว ที่อื่นเก็บ OBJID กำลังรายวันให้ `CR_CAPACITY_AVAILABLE` คิด แล้วเทียบกับ `CM01` (บทที่ 3) |

รายงานของขาดในอนาคตอย่าบวกเองจากตารางเหล่านี้ เรียก `BAPI_MATERIAL_STOCK_REQ_LIST` ซึ่งคิดแบบเดียวกับ `MD04` (บทที่ 7)

## ค่าตั้งอยู่จอไหน

หลายเรื่องที่คนขอให้เขียนโปรแกรม แค่ตั้งค่าก็ได้แล้ว ตั้งในระบบพัฒนา แล้ว transport ขึ้นมา

| คุมอะไร | จอ | ตาราง | บริษัทตัวอย่าง และเรื่องที่มักไม่รู้ |
|---|---|---|---|
| ประเภทใบ และค่าต่อ plant | `OPJH` `OPL8` | `T003O` `T399X` | PP01 · บันทึกการเปลี่ยนสถานะเปิดได้ที่ `OPL8` แต่มีผลเฉพาะใบที่สร้างหลังเปิด [@ds-img-t399x] |
| ตั้งให้รับเข้าอัตโนมัติ ปล่อยตอนสร้าง แตก BOM ใหม่ตอนแปลง | `OPKP` | `TCO43` | 000001 ของโครง 000002 ของตู้ ผูกกับวัสดุหรือ production scheduler ก็ได้ ถ้ามีทั้งสองที่ใช้ของวัสดุ ใบจำชื่อ profile ตั้งแต่ตอนสร้าง [@ds-img-opkp] (`AFKO-SFCPF`) เปลี่ยนในวัสดุทีหลังใบเดิมไม่เปลี่ยนตาม |
| ตรวจของตอนสร้างและตอนปล่อย | `OPJK` `OPJJ` | `TCO11` `T441V` | ตอนสร้างกับตอนปล่อยตั้งแยกกันคนละบรรทัด [@ds-img-opjk] นับเฉพาะ unrestricted (บทที่ 10) |
| ขั้นตอนต้องยืนยันไหม จ้างข้างนอกไหม เป็นงานแก้ไหม | `OPJ8` | `T430` | PP01, PP02, ZP09 ช่องยืนยัน 1 milestone 2 บังคับ 3 ยืนยันไม่ได้ ว่างคือได้แต่ไม่บังคับ [@ds-ruek] |
| การยืนยันต่อ plant และประเภทใบ | `OPK4` | `TCORU` | ดูจอถัดไป |
| หน้าตาและค่าเสนอของ `CO11N` | `OPK0` | `TCORUSSDEF` | เลือกต่อคนได้ด้วย user parameter CORUPROF [@ds-img-opk0] |
| เหตุผลของเสีย | `OPK5` | `TRUG` | W010, W020 ตั้งต่อ plant |
| ตัดของและคิดเงินทันทีหรือรอ job | `OPKC` แล้วผูกใน `OPK4` | `TPRRU` | ไม่ได้ตั้งไว้ ทุกอย่างจึงทำทันทีตอน Save [@ds-img-opkc] ถ้าเปลี่ยนให้ลงทีหลัง เลขค้างที่ ZPP_CONF_LOAD นับให้จะเชื่อไม่ได้ |
| วันเผื่อก่อนเริ่มและหลังจบ | `OPJZ` | `T436A` | key 000 เป็นศูนย์ (บทที่ 9) |
| การคิดวันของใบสั่งผลิต | `OPU3` | `TCX00` | คิดวันใหม่เองตอน Save หรือไม่ (บทที่ 10) และวันที่ต้องใช้ชิ้นส่วน (บทที่ 9) |
| ชุดของเวลา และสูตร | `OPJQ` `OP21` `OP54` | `TC21` `TC25` | SAP1 (บทที่ 3) |
| การกระจายภาระงานรายวัน | `OPB5` | `TC29` | Z_OPTIME (บทที่ 8) |
| คนวางแผน · production scheduler | `OMD0` · `OPJ9` | `T024D` · `T024F` | MRP controller 001 |
| MRP ต่อ plant และต่อ MRP group | `OPPQ` `OPPR` | `T399D` `T438M` | ค่าในวัสดุมาก่อน แล้วจึง MRP group แล้วจึง plant |
| Strategy และกลุ่มของ strategy | `OPPS` `OPPT` | `T461S` `T461P` | 40 (บทที่ 5) |
| กลุ่มของ exception | `OMD3` | `T458A` `T458B` | บทที่ 7 |
| Status ของ routing · ของ BOM | `OP46` · `OS23` | `T412` · `T415S` | บทที่ 4 และ 2 |

### ตัวอย่าง: ปิดการเสนอ Yield แล้วทำไมจอยังเสนออยู่

หลังเรื่องในบทที่ 12 หัวหน้ากะขอให้ระบบเลิกเสนอจำนวน ทีม SAP เปิด `OPK4` เอาติ๊ก Propose quantities ออก วันรุ่งขึ้น `CO11N` ยังเสนอจำนวนที่เหลือเหมือนเดิม

```sapgui
id: ch18-opk4
caption: OPK4 ของ plant 1000 กับ PP01 แสดงเฉพาะช่องที่เล่า ชื่อแท็บย่อจากเอกสารของ SAP การจัดช่องวาดเอง
tcode: OPK4
title: 'Change View "Parameters for Order Confirmation": Details'
menu: [Table View, Edit, Goto, Selection Criteria, Utilities, System, Help]
head:
  - rows:
      - [{l: Plant, v: "1000", w: 5, ro: true}, {l: Order Type, v: PP01, w: 5, ro: true}]
tabs: [Generally Valid Settings, General Individual Entry, {t: Individual Operation Entry, n: 4}]
active: 0
body:
  - group: Control
    rows:
      - [{l: Process control, v: "", w: 5, f4: true, n: 1}]
  - group: Checks
    rows:
      - [{l: Operation sequence, v: Warning when operation sequence is not adhered to, w: 52, f4: true, n: 2}]
      - [{cb: false, l: Date in future, n: 3}]
notes:
  - "ว่าง แปลว่าตัดของ รับของ และคิดเงินทันที เก็บที่ `TCORU-PRZST`"
  - "ตอนนี้แค่เตือน เปลี่ยนเป็น Error ได้ เก็บที่ `TCORU-MRFLG`"
  - "ไม่ติ๊ก วันที่ในอนาคตใส่ไม่ได้ เก็บที่ `TCORU-TRMZK`"
  - "ช่อง Propose quantities อยู่แท็บนี้ เก็บที่ `TCORU-VSSMG`"
```

ช่องนี้ใช้กับจอยืนยันแบบที่ต้องใส่เลขใบในจอแรกก่อนจึงเข้าจอคีย์ [@ds-img-opk4] ส่วน `CO11N` มีจอเดียว จึงเอาค่าเสนอจาก profile ใน `OPK0` ซึ่งเลือกได้สามอย่าง ไม่เสนอ เสนอทันที หรือเสนอตอน Save [@ds-img-opk0] เก็บที่ `TCORUSSDEF-MPROPTIME` ให้เลือกไม่เสนอ ระวังตัวที่สาม ถ้าคนคีย์กด Save ทั้งที่ช่องว่าง ระบบเติมเลขที่เหลือให้ ซึ่งคือความผิดเดิม

การยืนยันทีละหลายรายการและจาก `COOIS` ตั้งแยกอีกที่ [@ds-img-opki] แก้เรื่องค่าเสนอเมื่อไร ให้ถามก่อนว่าคนคีย์ใช้จอไหน

## จุดที่แทรกกติกาของบริษัท

ลองค่าตั้งก่อน ไม่ได้จึงใช้ BAdI ไม่มี BAdI จึงใช้ customer exit (ต่างกันอย่างไรอยู่ในคู่มือ SAP SD เชื่อมโมดูล บทที่ 11)

| อยากทำ | ใช้ | ต้องรู้ก่อน |
|---|---|---|
| ตรวจหรือหยุดการยืนยัน และการยกเลิก | BAdI WORKORDER_CONFIRM | ขึ้นข้อความได้แค่ใน AT_SAVE กับ AT_CANCEL_CHECK ทุกเมธอดห้าม COMMIT WORK [@ds-img-wo-confirm] |
| แก้รายการของที่ระบบตัดหรือรับให้ | BAdI WORKORDER_GOODSMVT | BACKFLUSH กับ GOODS_RECEIPT ไม่ทำงานกับของที่รอลงทีหลังด้วย `CO1P` หรือโปรแกรม CORUPROC [@ds-img-wo-goodsmvt] พอเปลี่ยน `OPKC` ให้ลงทีหลัง กติกานี้ก็หายไปเงียบ ๆ |
| ตรวจตอนปล่อยหรือ Save ใบ | BAdI WORKORDER_UPDATE | AT_RELEASE ทำงานหลัง SAP ตรวจเสร็จแต่ก่อนปล่อยใบ ส่วน AT_SAVE ทำงานตอน Save [@ds-if-wo-update] |
| เพิ่มคอลัมน์ใน `COOIS` `COHV` `CO05N` | BAdI WORKORDER_INFOSYSTEM | เพิ่มช่องใน customer include ก่อน แล้วเติมค่าใน TABLES_MODIFY_LAY ส่วน ORDER_TABLES_MODIFY ใช้กับจอรุ่นเก่า เช่น `CO26` [@ds-img-wo-info] |
| แจ้งคนวางแผนเมื่อของเสียเกินเกณฑ์ | Customer exit CONFPP05 | `EXIT_SAPLCORF_105` ส่ง workflow ไปหา MRP controller ได้ [@help-cc6cb653] ห้ามมี dialog ข้างใน [@ds-corf-105] |
| เพิ่มช่องของบริษัทใน `CO11N` | Customer exit CONFPP07 | ออกแบบเองได้สามส่วน แล้วใส่ใน profile ของ `OPK0` [@ds-img-opk0] |
| เติมช่องใน PR ที่ใบสั่งผลิตออกเอง | `EXIT_SAPLCOZF_001` `EXIT_SAPLCOZF_002` | ตัวแรกเป็น PR ของขั้นตอนที่จ้าง ตัวที่สองเป็น PR ของชิ้นส่วน [@ds-cozf; @ds-cozf-2] |
| แทรกแถวใน `MD04` หรือเปลี่ยนข้อมูลที่ MRP อ่าน | BAdI MD_ADD_ELEMENTS และ MD_CHANGE_MRP_DATA | MRP Live ไม่เรียกตัวหลัง (บทที่ 6) |

### ตัวอย่าง: ฉากไม่ตรงต้องบอกว่าเชื่อมที่จิ๊กตัวไหน

รู้แค่ว่าเป็นเหตุผล W020 Out of square (บทที่ 12) ยังไปแก้ต้นเหตุไม่ได้ เพราะไม่รู้ว่าเชื่อมที่จิ๊กตัวไหน (โต๊ะจับชิ้นงานให้ได้ฉาก) ฝ่ายผลิตจึงขอว่า ถ้าใส่ W020 ต้องเขียนเลขจิ๊กในช่องข้อความ เรื่องนี้เราไม่พบค่าตั้ง จึงใช้ WORKORDER_CONFIRM

1. เปิด `SE19` สร้าง implementation ของ WORKORDER_CONFIRM ชื่อ ZPP_JIG_CHECK
2. เขียนเฉพาะ AT_SAVE ตัวแปรที่รับเข้ามาชื่อ IS_CONFIRMATION และ exception ชื่อ ERROR_WITH_MESSAGE [@ds-if-wo-confirm] ชนิดของตัวแปรอยู่ใน type group COBAI โครงสร้างน่าจะเป็น `AFRUD` เปิด `SE11` ดูก่อน
3. Activate แล้วลองตามตารางท้ายตัวอย่าง

```abap
METHOD if_ex_workorder_confirm~at_save.
  IF is_confirmation-werks = '1000' AND is_confirmation-grund = 'W020'
     AND is_confirmation-xmnga > 0  AND is_confirmation-ltxa1 IS INITIAL.
    MESSAGE e030(zpp) WITH is_confirmation-grund RAISING error_with_message.
  ENDIF.
ENDMETHOD.
```

ต้องมี RAISING เพราะ BAdI ตัวนี้ยอมให้ขึ้นข้อความเฉพาะเมื่อส่ง exception ไปพร้อมกัน และใส่เงื่อนไข plant เสมอ เพราะรหัสเดียวกันในแต่ละ plant อาจหมายถึงคนละเรื่อง นอกจากนั้น BAdI ตัวนี้ยังทำงานกับการยืนยันของ PM, CS, PS และ PP-PI ด้วย [@ds-img-wo-confirm] ถ้าใบซ่อมใน plant นี้ใช้ W020 เหมือนกัน ต้องอ่าน `AUFK-AUTYP` มาแยกอีกชั้น

```sapgui
id: ch18-co11n-jig
caption: ลองในระบบทดสอบ ใส่ W020 แล้วตั้งใจเว้นข้อความ กด Save ไม่ผ่าน (แสดงเฉพาะช่องที่เกี่ยว)
tcode: CO11N
title: Enter Time Ticket for Production Order
menu: [Confirmation, Edit, Goto, Extras, Environment, System, Help]
body:
  - rows:
      - [{l: Order, v: "1000908", w: 13, f4: true}, {v: Cabinet frame welded, w: 30, ro: true}]
      - [{l: "Oper./Activity", v: "0020", w: 5, f4: true}]
  - table:
      sel: false
      cols: [{h: "", w: 16}, {h: Curr. t. be conf., w: 16, r: true}, {h: Unit, w: 5}, {h: Confirmed to date, w: 17, r: true}]
      rows:
        - [Yield, "49", PC, "49"]
        - [Scrap, {v: "1", n: 1}, PC, "1"]
  - rows:
      - [{l: Reason for Variance, v: W020, w: 5, f4: true, d: Out of square}]
      - [{l: Confirmation text, v: "", w: 42, hot: true, n: 2}]
status: {k: E, t: "Enter the jig number in the confirmation text for reason W020"}
notes:
  - "กฎทำงานเมื่อมีของเสียเท่านั้น"
  - "ใส่เลขจิ๊กแล้วจึง Save ใหม่"
```

| ลอง | ต้องเห็น |
|---|---|
| W020 มีของเสีย ไม่มีข้อความ | ข้อความ 030 ไม่มีแถวใหม่ใน `AFRU` |
| W010 มีของเสีย ไม่มีข้อความ | ผ่าน |
| W020 เว้นข้อความ ส่งผ่านไฟล์ด้วย ZPP_CONF_LOAD | ข้อความ 030 ในรายการผล |

แถวสุดท้ายต้องลองจริง SAP บรรยาย AT_SAVE ว่า Confirm Order, Time: Dialog [@ds-if-wo-confirm] และเราไม่พบหลักฐานว่า BAPI เรียกด้วย ถ้าไม่เรียก ให้ใส่การตรวจเดียวกันใน ZPP_CONF_LOAD

## BAPI ที่ใช้กับงานผลิต

นอกจากตัวที่เล่าไว้ในบทที่ 5, 9, 10, 12 และ 13 ยังมี `BAPI_PRODORD_CHANGE` แก้ใบหรือสั่งอ่าน master data ใหม่ (บทที่ 16), `BAPI_PRODORD_GET_DETAIL` อ่านใบ, `BAPI_PRODORDCONF_CREATE_HDR` ยืนยันทั้งใบ และ `BAPI_PLANNEDORDER_CREATE` กับ `BAPI_PLANNEDORDER_CHANGE` สำหรับ planned order

ตัวที่สร้างหรือแก้ใบสั่งผลิตและการยืนยันไม่ commit เอง ถ้าลืม `BAPI_TRANSACTION_COMMIT` จะได้เลขกลับมาแต่ไม่มีอะไรในตาราง BAPI สองตัวของแผนขายในบทที่ 5 กลับกัน มีพารามิเตอร์ DO_COMMIT ซึ่งค่าเริ่มต้นเป็น X [@ds-bapi_requirements_change] ถ้าอยาก commit เองพร้อมงานอื่นให้ส่งค่าว่าง เบิกและรับของใช้ `BAPI_GOODSMVT_CREATE` (คู่มือ SAP MM บทที่ 24)

::: s4 S/4HANA รุ่นเต็ม
ตารางของใบสั่งผลิตในบทนี้ยังเป็นชื่อเดิม ที่เปลี่ยนคือของเข้าออก `MKPF` กับ `MSEG` ถูกแทนด้วยตารางเดียวคือ `MATDOC` SELECT เดิมยังอ่านได้ผ่าน view [@help-75bcb653-s4] และรหัสวัสดุยาวได้ถึง 40 ตัว [@help-8aecfa1e-s4] ช่องในตารางของบริษัทที่ประกาศความยาว 18 ไว้เองจะเก็บไม่พอ ให้อ้าง data element ของ SAP แทนตั้งแต่วันนี้ การยืนยันจากระบบอื่นมี OData API ชื่อ API_PROD_ORDER_CONFIRMATION_2_SRV [@help-b9cc8327-s4]
:::

::: check ก่อนส่งโปรแกรมให้ฝ่ายผลิตใช้
- รายงาน: ลองกับใบที่เคยยกเลิกการยืนยัน ใบที่มีสองขั้นตอน และใบที่มีงานแก้
- โปรแกรมโหลด: ส่งไฟล์เดิมซ้ำแล้วจำนวนกับสต็อกไม่ขยับ
- โปรแกรมโหลด: เปิด `MB51` กับ `COGI` ดูของ ไม่ใช่ดูแค่ข้อความ
- ไม่มี INSERT, UPDATE หรือ DELETE กับตารางของ SAP
:::
