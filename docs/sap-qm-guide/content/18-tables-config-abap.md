# ตาราง customizing และจุดที่ ABAP เข้าไปอ่านหรือแทรกได้

เช้าวันจันทร์ที่ 06.09.2027 หัวหน้า QA เดินมาหาทีม SAP พร้อมกระดาษหนึ่งแผ่น มีสามข้อ ทุกข้อมาจากเรื่องที่เกิดแล้วในสามเดือนที่ผ่านมา

1. **รายงานที่หนึ่งล็อตมีหนึ่งบรรทัด** รายงานที่ใช้อยู่บอกว่ากุญแจรุ่นใหม่ล็อต 10000000254 มี 800 ชุด ทั้งที่รับมาแค่ 200 ชุด
2. **ห้ามตัดสินโดยไม่ย้ายของ** เดือนมิถุนายนกุญแจ 40 ชุดที่บางนาตัดสินว่าผ่านแล้ว แต่เบิกไม่ได้อยู่หกวัน เพราะคนตัดสินไม่ได้เปิดแท็บย้ายของ (บทที่ 5)
3. **รับความหนาสีจากไฟล์ของเครื่องวัด** ตอนนี้ผู้ตรวจอ่านจากเครื่องแล้วพิมพ์เองล็อตละ 8 ค่า และตอนที่เครื่องวัดแรงไขสอบเทียบไม่ผ่านเมื่อเดือนที่แล้ว ระบบบอกไม่ได้ว่าค่าไหนวัดด้วยเครื่องตัวไหน (บทที่ 16)

ล็อต (inspection lot) คือใบงานตรวจหนึ่งใบในระบบ ส่วนตัดสิน (usage decision) คือบันทึกว่าล็อตนั้นรับหรือไม่รับ

บทนี้พาทีม SAP ทำทั้งสามข้อจนทดสอบเสร็จ ท้ายบทมีสองตารางที่หัวหน้า QA ควรอ่านด้วย คืออาการที่แก้ได้ด้วยค่าตั้ง (customizing) โดยไม่ต้องเขียนโปรแกรม กับจุดที่ SAP เปิดให้ใส่กติกาของบริษัท

บทนี้เขียนตาม SAP S/4HANA Finance 1605 (ต่อไปเรียก 1605) ซึ่งงานคุณภาพยังเป็น SAP ERP 6.0 บริษัท เลขเอกสาร และตัวเลขทั้งหมดเป็นค่าสมมติ โค้ดในบทนี้**ยังไม่เคยรันในระบบ SAP ใดเลย** ผ่านแค่ตัวตรวจ syntax ที่ระดับ ABAP 7.50 ส่วนรายงานกับโปรแกรมโหลดลองรันกับข้อมูลจำลองนอก SAP แล้วด้วย ให้ถือเป็นร่างที่ต้องทดสอบตามตารางท้ายแต่ละโจทย์

## ก่อนเขียนต้องมีอะไรพร้อม

| ต้องมี | T-code | ถ้าขาด |
|---|---|---|
| ระบบทดสอบที่คัดลอกจากระบบจริงเช้ามืดวันนี้ ก่อนล็อต 10000000307 ถูกตัดสิน | | ไม่มีล็อตให้ลองโจทย์ที่ 2 |
| Message class ชื่อ ZQM เก็บข้อความของบริษัท | `SE91` | คนใช้เห็นแต่รหัสข้อความ อ่านไม่รู้เรื่อง |
| ตาราง ZQM_LOAD_LOG (ช่องอยู่ในโจทย์ที่ 3 ขั้นที่ 2) | `SE11` | โปรแกรมโหลด activate ไม่ผ่าน |
| T-code ZQM_LOTS ของรายงาน และ ZQM_LOAD ของโปรแกรมโหลด | `SE93` | คนใช้ต้องเปิดผ่าน `SA38` |

ข้อความใน ZQM มีสิบข้อ เครื่องหมาย & คือที่ที่โปรแกรมใส่ค่าจริง

| เลข | ข้อความ | ใช้ในโจทย์ที่ |
|---|---|---|
| 001 | No inspection lots found | 1 |
| 010 | File cannot be read | 3 |
| 011 | Row &: number or date cannot be read | 3 |
| 012 | Lot & has no characteristic & | 3 |
| 013 | Lot & needs & values, the file has & | 3 |
| 014 | Lot & already has results for & | 3 |
| 015 | Lot &: & values checked, nothing saved | 3 |
| 016 | Lot & not loaded, rolled back | 3 |
| 017 | Lot &: & values saved, mean &, valuation & | 3 |
| 020 | Post the remaining & & of lot & before you save the usage decision | 2 |

## ล็อตหนึ่งใบอยู่ในกี่ตาราง

หัวล็อตอยู่ในตารางเดียว แต่รายการตรวจ (characteristic คือเรื่องที่ตรวจหนึ่งเรื่อง เช่น แรงไข) ผลตรวจ คำตัดสิน และใบย้ายของ แยกอยู่คนละตาราง ใบร้องเรียนกับใบแจ้งปัญหาก็มีเลขล็อตเก็บไว้

```flow
id: ch18-lot-tables
caption: ล็อตหนึ่งใบกระจายอยู่ในตารางเหล่านี้ คำบนเส้นคือช่องที่ใช้ต่อกัน
colW: 150
gapX: 88
gapY: 42
nodes:
  - {id: qamb, at: [1, 0], t: QAMB, s: "ใบรับและใบย้ายของ\nที่ผูกกับล็อต", k: table}
  - {id: qasv, at: [2, 0], t: QASV, s: "จำนวนสุ่มและ\nระดับการตรวจ", k: table}
  - {id: qasr, at: [3, 0], t: "QAPP QASR", s: "จุดตรวจ และ\nผลของแต่ละจุด", k: table}
  - {id: qave, at: [0, 1], t: QAVE, s: "คำตัดสิน\nและคะแนน", k: dec}
  - {id: qals, at: [1, 1], t: QALS, s: "หัวล็อต\nหนึ่งล็อตหนึ่งแถว", k: start}
  - {id: qamv, at: [2, 1], t: QAMV, s: "รายการตรวจและ\nเกณฑ์ของล็อต", k: table}
  - {id: qamr, at: [3, 1], t: QAMR, s: "ผลของทั้ง\nรายการตรวจ", k: table}
  - {id: qmfe, at: [0, 2], t: QMFE, s: "รายการของเสีย", k: table}
  - {id: qmel, at: [1, 2], t: QMEL, s: "หัวใบแจ้งปัญหา\nหรือใบร้องเรียน", k: doc}
  - {id: qmsm, at: [2, 2], t: "QMSM QMUR QMMA", s: "งาน สาเหตุ และ\nบันทึกสิ่งที่ทำ", k: table}
  - {id: qase, at: [3, 2], t: QASE, s: "ค่าเดี่ยว\nทีละชิ้น", k: table}
edges:
  - [qals, qamb, PRUEFLOS, {o: t, i: b}]
  - [qals, qave, PRUEFLOS, {o: l, i: r}]
  - [qals, qamv, PRUEFLOS]
  - [qamv, qasv, MERKNR, {o: t, i: b}]
  - [qamv, qamr, MERKNR]
  - [qamr, qasr, PROBENR, {o: t, i: b}]
  - [qamr, qase, MERKNR, {o: b, i: t}]
  - [qals, qmel, PRUEFLOS, {o: b, i: t}]
  - [qmel, qmfe, QMNUM, {o: l, i: r}]
  - [qmel, qmsm, QMNUM]
```

ตารางห้าตัวที่ใช้บ่อยที่สุดเล่าไว้สั้น ๆ แล้วในคู่มือ SAP MM บทที่ 21 และวิธีต่อตารางของใบแจ้งปัญหาอยู่บทที่ 3 ที่ต้องรู้เพิ่มก่อนเขียนโปรแกรมมีห้าเรื่อง

- **เลขล็อตเก็บ 12 หลัก** ล็อต 10000000254 ในตารางคือ 010000000254 รับเลขเข้าตัวแปรชนิด `QALS-PRUEFLOS` แล้ว ABAP เติมศูนย์ให้เอง แต่ใน Excel หรือระบบอื่นต้องเติมเอง ไม่เช่นนั้นเทียบกันไม่เจอ
- **VORGLFNR ไม่ใช่เลข operation** ตารางผลตรวจทุกตัวมีช่องนี้เป็น key คำอธิบายของช่องบอกว่าเป็นเลขลำดับภายใน (APLZL) [@ds-qamv] ไม่ใช่ 0010 ที่เห็นบนจอ เลข operation น่าจะหาได้จาก `AFVC` ด้วย `QALS-AUFPL` คู่กับเลขนี้
- **ยังไม่มีผล ก็ยังไม่มีแถวใน** `QAMR` แถวผลเกิดตอนมีคนยืนยันผล [@help-8e6eb65334e6] จึงต้องเริ่มอ่านจาก `QAMV` แล้วต่อ `QAMR` แบบ LEFT OUTER JOIN
- **ล็อตหนึ่งใบมีคำตัดสินได้หลายแถว** key ของ `QAVE` มี KZART กับ ZAEHLER ด้วย [@ds-qave] คำตัดสินของทั้งล็อตคือ `QAVE-KZART` = L ส่วน T คือ partial lot และ O คือรายขั้นตอน [@ds-qkzart]
- **จุดตรวจอยู่ใน** `QAPP` หนึ่งแถวต่อหนึ่งจุด (บทที่ 12) ล็อตสอบเทียบเครื่องวัดก็ใช้ตารางนี้ หนึ่งแถวต่อหนึ่งเครื่อง (บทที่ 16) ต่อกับผลใน `QASR` ด้วย PRUEFLOS, VORGLFNR และ PROBENR [@ds-qapp]

สิ่งที่เตรียมไว้ก่อนของมาถึง เช่น แผนตรวจกับใบปล่อยผู้ขาย อยู่ในตารางอีกชุด ล็อตคัดลอกแผนไปตอนเกิด แก้แผนทีหลัง ล็อตที่เกิดแล้วไม่เปลี่ยน

```flow
id: ch18-master-tables
caption: ตารางของสิ่งที่เตรียมไว้ คำบนเส้นคือช่องที่ใช้ต่อกัน ยกเว้น QPMZ ซึ่งเป็นตารางที่ผูกวิธีวัดกับรายการตรวจ
colW: 150
gapX: 88
gapY: 42
nodes:
  - {id: qmat, at: [0, 0], t: QMAT, s: "inspection type\nที่เปิดให้วัสดุ", k: start}
  - {id: mapl, at: [1, 0], t: MAPL, s: "วัสดุไหนใช้\nแผนไหน", k: table}
  - {id: plko, at: [2, 0], t: PLKO, s: "หัวแผน usage\nและสถานะ", k: table}
  - {id: plmk, at: [3, 0], t: PLMK, s: "รายการตรวจ\nในแผน", k: table}
  - {id: qinf, at: [0, 1], t: QINF, s: "ใบปล่อยผู้ขาย", k: table}
  - {id: qdql, at: [1, 1], t: QDQL, s: "ระดับการตรวจ\nของล็อตหน้า", k: table}
  - {id: qmtb, at: [2, 1], t: QMTB, s: "วิธีวัด", k: table}
  - {id: qpmk, at: [3, 1], t: QPMK, s: "รายการตรวจกลาง", k: table}
edges:
  - [qmat, mapl, MATNR]
  - [mapl, plko, PLNNR]
  - [plko, plmk, PLNNR]
  - [plmk, qpmk, VERWMERKM, {o: b, i: t}]
  - [qpmk, qmtb, QPMZ, {o: l, i: r}]
  - [qmat, qinf, MATNR, {o: b, i: t}]
  - [mapl, qdql, PLNNR, {o: b, i: t}]
```

สามคำถามที่ QA ถามบ่อย

| อยากรู้ | อ่านที่ | อย่าลืม |
|---|---|---|
| ล็อตนี้ตรวจด้วยเกณฑ์อะไร | `QAMV-TOLERANZUN` กับ `QAMV-TOLERANZOB` | อ่านจากล็อต ไม่ใช่จาก `PLMK` ซึ่งอาจถูกแก้ไปแล้ว |
| ของออกจากล็อตด้วยใบไหน | `QAMB` แล้วต่อไป `MSEG` ด้วยเลขใบ ปี และรายการ | แถวที่ `QAMB-TYP` เป็น 1 คือใบที่ทำให้เกิดล็อต ไม่ใช่ใบที่เอาของออก ใบย้ายตามคำตัดสินคือ 3 [@ds-qambtype] |
| ใครแก้ผลหลังปิดรายการแล้ว | change document ใน `CDHDR` กับ `CDPOS` | มีเฉพาะรายการตรวจที่เปิดเก็บประวัติไว้ [@help-4d3eb5e8] (บทที่ 7) ส่วน `QASE-AENDERER` บอกแค่คนล่าสุด |

## โจทย์ที่ 1 รายงานหนึ่งบรรทัดต่อล็อต

### ขั้นที่ 1 หาว่า 800 มาจากไหน

รายงานเก่าทำด้วย `SQVI` ซึ่งต่อตารางได้โดยไม่ต้องเขียนโปรแกรม คนทำเอา `QALS` ไปต่อกับ `QAMR` ด้วยเลขล็อต แล้วรวมยอดจำนวน เปิด `SE16N` ดู `QAMR` ของล็อตนี้ก็เห็นสาเหตุ

```sapgui
id: ch18-qamr
caption: SE16N ตาราง QAMR ของล็อต 10000000254 หนึ่งรายการตรวจคือหนึ่งแถว ตัดคอลัมน์ VORGLFNR ออกและปัดค่าเฉลี่ยให้อ่านง่าย
tcode: SE16N
title: General Table Display
menu: [Table, Edit, Goto, Extras, Environment, System, Help]
body:
  - rows:
      - [{l: Table, v: QAMR, w: 12, ro: true, d: Characteristic results}]
      - [{l: Inspection Lot, v: "10000000254", w: 14}]
  - table:
      sel: false
      cols: [{h: Inspection Lot, w: 14}, {h: "Characteristic", w: 13, n: 1}, {h: Inspected, w: 10, r: true}, {h: Nonconf., w: 9, r: true}, {h: Mean value, w: 11, r: true}, {h: Valuation, w: 10}]
      rows:
        - ["10000000254", "0010", "30", "0", "0.00", A]
        - ["10000000254", "0020", "30", "0", "25.00", A]
        - ["10000000254", "0030", "30", "0", "6.18", A]
        - ["10000000254", "0040", "30", {v: "2", n: 2}, "17.95", {v: R, n: 3}]
notes:
  - "เลขรายการตรวจ เก็บที่ `QAMR-MERKNR` แถวแรกคือสภาพผิว ไม่มีค่าวัด ค่าเฉลี่ยจึงเป็นศูนย์"
  - "จำนวนที่ไม่ผ่าน เก็บที่ `QAMR-ANZFEHLEH`"
  - "ผ่านหรือไม่ผ่านของรายการ เก็บที่ `QAMR-MBEWERTG`"
```

ล็อตนี้มีสี่รายการตรวจ พอต่อสองตารางเข้าด้วยกัน หัวล็อตจึงโผล่มาสี่ครั้ง ครั้งละ 200 รวมเป็น 800 ก่อนสรุปให้ลองอีกสองล็อต

- **ล็อต 10000000296** งานพ่นสี 20 ตัว มีรายการเดียว รายงานเก่าบอก 20 ซึ่งถูก คนที่ดูแต่งานพ่นสีจึงไม่เคยสงสัย
- **ล็อต 30000000011** โครง 103 ตัวที่ไม่มีรายการตรวจเลย ไม่ขึ้นในรายงานเก่า เพราะไม่มีแถวใน `QAMR` ให้ต่อ ทั้งที่เป็นล็อตที่ค้างนานที่สุด (บทที่ 17)

ต้นเหตุคือเอาตารางที่มีหลายแถวต่อล็อตมาต่อกับหัวล็อตตรง ๆ ถ้าต่อ `QAMB` เข้าไปอีก ล็อต 10000000254 จะกลายเป็น 16 แถว เพราะมีใบรับหนึ่งใบกับใบย้ายและใบคืนอีกสามใบ วิธีแก้คือให้ `QALS` เป็นหลักล็อตละหนึ่งแถว แล้วนับหรือเลือกค่าจากตารางอื่นมาใส่

### ขั้นที่ 2 ดูก่อนว่าต้องเขียนใหม่ไหม

`QA33` แสดงหนึ่งล็อตต่อหนึ่งบรรทัดอยู่แล้ว ถ้าขาดแค่คอลัมน์ของหัวล็อต ให้เปลี่ยน layout ก็จบ แต่หัวหน้า QA อยากเห็นสี่อย่างในบรรทัดเดียว คือรายการไหนไม่ผ่าน คำตัดสิน ของที่ยังไม่ได้ย้าย และเลขใบร้องเรียน ตอนนี้ต้องเปิดดูหลายจอ จึงเขียนเอง

### ขั้นที่ 3 เขียนโปรแกรม

```abap
REPORT zqm_lot_report.

TYPES: BEGIN OF ty_out,
         prueflos  TYPE qals-prueflos,   matnr      TYPE qals-matnr,
         losmenge  TYPE qals-losmenge,   mengeneinh TYPE qals-mengeneinh,
         chars     TYPE i,               rejected   TYPE i,
         kurztext  TYPE qamv-kurztext,   vcode      TYPE qave-vcode,
         qkennzahl TYPE qave-qkennzahl,  vdatum     TYPE qave-vdatum,
         lmengezub TYPE qals-lmengezub,  qmnum      TYPE qmel-qmnum,
         sttxt     TYPE bsvx-sttxt,      objnr      TYPE qals-objnr,
       END OF ty_out.
DATA: gt_out TYPE STANDARD TABLE OF ty_out,
      gs_lot TYPE qals.

SELECT-OPTIONS: s_werk FOR gs_lot-werk OBLIGATORY,  s_matnr FOR gs_lot-matnr,
                s_date FOR gs_lot-enstehdat,        s_lot   FOR gs_lot-prueflos.

START-OF-SELECTION.
  SELECT prueflos, matnr, losmenge, mengeneinh, lmengezub, objnr
    FROM qals
    WHERE werk IN @s_werk AND matnr IN @s_matnr
      AND enstehdat IN @s_date AND prueflos IN @s_lot
    ORDER BY prueflos
    INTO CORRESPONDING FIELDS OF TABLE @gt_out.
  IF gt_out IS INITIAL.
    MESSAGE s001(zqm).
    RETURN.
  ENDIF.

  SELECT prueflos, zaehler, vcode, qkennzahl, vdatum
    FROM qave FOR ALL ENTRIES IN @gt_out
    WHERE prueflos = @gt_out-prueflos AND kzart = 'L'
    INTO TABLE @DATA(gt_ud).
  SORT gt_ud BY prueflos ASCENDING zaehler DESCENDING.

  SELECT v~prueflos, v~vorglfnr, v~merknr, v~kurztext, r~mbewertg
    FROM qamv AS v
    LEFT OUTER JOIN qamr AS r ON  r~prueflos = v~prueflos
                              AND r~vorglfnr = v~vorglfnr
                              AND r~merknr   = v~merknr
    FOR ALL ENTRIES IN @gt_out
    WHERE v~prueflos = @gt_out-prueflos
    INTO TABLE @DATA(gt_char).

  SELECT prueflos, qmnum
    FROM qmel FOR ALL ENTRIES IN @gt_out
    WHERE prueflos = @gt_out-prueflos AND phase <> '5'    " 5 = ติดเครื่องหมายลบ
    INTO TABLE @DATA(gt_notif).
  SORT gt_notif BY prueflos ASCENDING qmnum DESCENDING.

  LOOP AT gt_out ASSIGNING FIELD-SYMBOL(<out>).
    READ TABLE gt_ud INTO DATA(gs_ud) WITH KEY prueflos = <out>-prueflos.
    IF sy-subrc = 0.
      <out>-vcode     = gs_ud-vcode.
      <out>-qkennzahl = gs_ud-qkennzahl.
      <out>-vdatum    = gs_ud-vdatum.
    ENDIF.
    LOOP AT gt_char INTO DATA(gs_char) WHERE prueflos = <out>-prueflos.
      <out>-chars = <out>-chars + 1.
      CHECK gs_char-mbewertg = 'R'.
      <out>-rejected = <out>-rejected + 1.
      <out>-kurztext = gs_char-kurztext.
    ENDLOOP.
    <out>-qmnum = VALUE #( gt_notif[ prueflos = <out>-prueflos ]-qmnum OPTIONAL ).    " ใบล่าสุด
    CALL FUNCTION 'STATUS_TEXT_EDIT'
      EXPORTING  objnr = <out>-objnr  spras = 'E'
      IMPORTING  line  = <out>-sttxt
      EXCEPTIONS OTHERS = 1.
  ENDLOOP.
  DELETE gt_out WHERE sttxt CS 'LTCA'.    " ล็อตที่ยกเลิกแล้ว

  TRY.
      cl_salv_table=>factory( IMPORTING r_salv_table = DATA(go_alv)
                              CHANGING  t_table      = gt_out ).
      go_alv->get_functions( )->set_all( ).
      DATA(go_cols) = go_alv->get_columns( ).
      go_cols->get_column( 'CHARS' )->set_medium_text( 'Chars' ).
      go_cols->get_column( 'REJECTED' )->set_medium_text( 'Rejected' ).
      go_cols->get_column( 'KURZTEXT' )->set_medium_text( 'Rejected char.' ).
      go_cols->get_column( 'OBJNR' )->set_technical( ).
      go_alv->display( ).
    CATCH cx_static_check INTO DATA(gx_alv).
      MESSAGE gx_alv TYPE 'S' DISPLAY LIKE 'E'.
  ENDTRY.
```

| ในโค้ด | ถ้าไม่ทำแบบนี้จะเกิดอะไร |
|---|---|
| นับรายการตรวจใน LOOP ไม่ต่อ `QAMV` เข้ากับ `QALS` | ได้ 800 เหมือนรายงานเก่า |
| เริ่มจาก `QAMV` แล้วต่อ `QAMR` แบบ LEFT OUTER | รายการที่ยังไม่มีผลหายไป ล็อตที่ตรวจไปครึ่งเดียวจะดูเหมือนตรวจครบ |
| มี VORGLFNR กับ MERKNR ใน SELECT ทั้งที่ไม่ได้แสดง | FOR ALL ENTRIES ตัดแถวซ้ำออก ถ้าสองรายการตรวจชื่อเหมือนกันและผลเหมือนกัน จะถูกนับเป็นหนึ่ง |
| KZART = L และเอา ZAEHLER ตัวมากสุด | ล็อตที่มีคำตัดสินหลายแถวได้คำตัดสินผิดตัว |
| ขอสถานะเป็นภาษาอังกฤษเสมอ แล้วตัดล็อตที่มี LTCA | ล็อตที่ยกเลิกแล้ว [@help-ade4b653] ขึ้นมาเป็นล็อตที่ยังไม่ตัดสิน และรหัสสถานะเปลี่ยนตามภาษาที่ logon ได้ |

SELECT ไม่ตรวจสิทธิ์ให้ ถ้าคนของบางนาไม่ควรเห็นล็อตของระยอง ต้องใส่ AUTHORITY-CHECK เอง (คู่มือแก้โปรแกรม Z ด้วย ABAP บทที่ 15)

### ขั้นที่ 4 เทียบกับล็อตที่รู้คำตอบ

ใส่ plant 1000 กับเลขหกล็อตที่รู้คำตอบอยู่แล้ว ผลต้องเป็นแบบนี้

```sapgui
id: ch18-report
caption: ผลของ ZQM_LOT_REPORT ในระบบทดสอบ เช้าวันจันทร์ 06.09.2027 ตัดคอลัมน์หน่วย คะแนน วันที่ตัดสิน และสถานะออก
tcode: ZQM_LOTS
title: Inspection Lots, One Line Each
menu: [List, Edit, Goto, Views, Settings, System, Help]
body:
  - table:
      sel: false
      cols: [{h: Insp. Lot, w: 12}, {h: Material, w: 14}, {h: Lot Qty, w: 7, r: true}, {h: Chars, w: 5, r: true}, {h: Rejected, w: 8, r: true}, {h: "Rejected char.", w: 17}, {h: UD code, w: 5}, {h: Post quantity, w: 8, r: true}, {h: Notification, w: 11}]
      rows:
        - ["10000000123", TG-LOCK-001, "50", "3", "1", Key turning force, AR, "0", "200000045"]
        - {c: ["10000000254", TG-LOCK-002, {v: "200", n: 1}, "4", "1", {v: Rod throw, n: 2}, AS, "0", "200000053"], sel: true}
        - ["10000000296", FG-CABINET-003, "20", "1", "1", Coating thickness, R, "0", "200000058"]
        - ["10000000307", TG-LOCK-002, "200", "4", "0", "", {v: "", n: 3}, {v: "200", n: 4}, ""]
        - ["30000000011", SF-FRAME-001, "103", {v: "0", n: 5}, "0", "", "", "0", ""]
        - ["100000000021", FG-CABINET-003, "30", "1", "0", "", A, "0", ""]
notes:
  - "200 ไม่ใช่ 800"
  - "รับไว้ด้วยรหัส AS ทั้งที่ระยะก้านไม่ผ่าน คนอ่านเห็นสองเรื่องนี้ในบรรทัดเดียวกัน"
  - "ผลครบแล้วแต่ยังไม่ตัดสิน"
  - "ของที่ยังต้องย้ายออกจากช่องรอตรวจ เก็บที่ `QALS-LMENGEZUB` ล็อตที่ไม่คุมสต็อกน่าจะเป็น 0 ถ้าไม่ใช่ ให้แสดงเฉพาะล็อตที่ `QALS-INSMK` เป็น X"
  - "ไม่มีรายการตรวจ เพราะใบสั่งผลิตปล่อยก่อนใส่รายการใน routing คือขั้นตอนการผลิต (บทที่ 12)"
```

อ่านคอลัมน์ Post quantity คู่กับ UD code ถ้ามีรหัสแล้วแต่ Post quantity ไม่เป็น 0 คือตัดสินแล้วลืมย้ายของ แบบที่บางนา ล็อตที่ไม่ผ่านสองรายการจะเห็นชื่อแค่รายการเดียว ให้ดูเลขในช่อง Rejected ด้วย

| ลอง | ต้องเห็น |
|---|---|
| ไม่ใส่เลขล็อต ใส่แค่วันที่สร้าง | จำนวนบรรทัดเท่ากับ `QA33` ที่ใส่เงื่อนไขเดียวกัน หลังหักล็อตที่ยกเลิกออก |
| ล็อตที่ยกเลิกแล้ว | ไม่ขึ้น ถ้ายังขึ้น ให้ดูคอลัมน์สถานะ ช่องนี้ยาว 40 ตัวอักษร LTCA อาจโดนตัด |
| ล็อต 30000000012 ซึ่งมีบันทึกของเสีย (บทที่ 12) | ช่อง Notification อาจมีเลขขึ้น ทั้งที่ไม่มีใครเปิดใบ เพราะ SAP เก็บบันทึกของเสียเป็นใบแจ้งปัญหาด้วย [@help-34c7b653] ถ้า QA ไม่อยากเห็น ให้กรองประเภทใบที่ `QMEL-QMART` |
| ล็อตของใบสั่งผลิต (origin 04) ที่รับตู้เข้ามาแค่ครึ่งเดียว ต้องสร้างขึ้นมาลอง | จดไว้ว่า Post quantity เป็นเท่าไร คู่มือของ SAP ไม่ได้บอกว่านับจากจำนวนของล็อตหรือจำนวนที่รับแล้ว เทียบกับ `MMBE` ก่อนเชื่อ |

## โจทย์ที่ 2 ห้ามตัดสินโดยไม่ย้ายของ

### ขั้นที่ 1 ลองค่าตั้งก่อนเขียนโค้ด

| ทาง | ได้แค่ไหน |
|---|---|
| ให้รหัสย้ายของเบื้องหลัง ตั้งใน `QS51` (`QPAC-BB_DUNKEL`) | ใช้ได้กับ A และ RB ซึ่งย้ายทั้งล็อตไปที่เดียว แต่ระบบจะไม่ถามจำนวนอีก [@help-06edba53] ส่วน AR, AS และ R ของบริษัทนี้ต้องใส่จำนวนเองทุกครั้ง จึงใช้ไม่ได้ |
| Workflow ชื่อ Post Open Stocks | เตือนทีหลังให้คนมีสิทธิ์มาย้ายของ ไม่ได้ห้าม และไม่ทำงานเมื่อรหัสผูกการย้ายของไว้ [@help-3dd1b653] ซึ่งรหัส A ที่ค้างที่บางนาผูกไว้พอดี |
| ข้อความ `QV 117` "Stock posting for the inspection lot is not finished" | มีอยู่ใน SAP [@ds-qv] แต่ที่บางนาผู้ตรวจ Save ได้ แปลว่าถึงจะขึ้นก็ไม่ได้หยุดเขา |

ทั้งสามทางห้ามไม่ได้จริง จึงใช้ BAdI คือจุดที่ SAP เปิดให้ใส่โค้ดของบริษัทโดยไม่แก้โปรแกรมมาตรฐาน ตัวที่ใช้ชื่อ INSPECTIONLOT_UPDATE

### ขั้นที่ 2 ตกลงกติกากับ QA และคลัง

กติกาที่บอกว่า "ห้าม" กระทบงานของคนอื่น ถามสามข้อนี้ก่อนเขียน

- **ล็อตไหนโดน** เฉพาะล็อตรับของจาก PO (origin 01) ที่ของเข้าช่องรอตรวจ งานพ่นสีไม่คุมสต็อก จึงไม่มีของให้ย้าย ล็อตของใบสั่งผลิตเว้นไว้ก่อน เพราะยังไม่รู้ว่าช่องจำนวนค้างนับอย่างไร
- **ของที่ไม่ผ่านไปอยู่ไหน** รหัส R ก็ต้องใส่จำนวนย้ายให้ครบก่อน Save ถ้ารถผู้ขายยังไม่มา ให้ย้ายเข้า blocked (สต็อกที่ห้ามเบิก) ไว้ก่อน แล้วคลังค่อยคืนผู้ขายจาก blocked (บทที่ 3)
- **คนที่ย้ายของทีละส่วนยังทำได้ไหม** ได้ กติกานี้ดูเฉพาะตอนตัดสิน ย้ายของก่อนตัดสินไม่โดน (บทที่ 10)

### ขั้นที่ 3 เขียน implementation

1. เปิด `SE19` สร้าง implementation แบบ classic ชื่อ ZQM_UD_STOCK_CHECK
2. เขียนเฉพาะเมธอด SET_UD_AT_SAVE ซึ่ง SAP อธิบายว่าเป็นตอน Save คำตัดสิน [@ds-if-insplot]
3. Activate แล้วลองตามตารางในขั้นที่ 4

```abap
METHOD if_ex_inspectionlot_update~set_ud_at_save.
  DATA lv_open TYPE c LENGTH 20.
  CHECK new_insplot-herkunft  = '01'         " รับของจาก PO
    AND new_insplot-insmk     = abap_true    " ของเข้าช่องรอตรวจ
    AND new_insplot-lmengezub > 0.           " ยังมีของต้องย้าย
  WRITE new_insplot-lmengezub TO lv_open UNIT new_insplot-mengeneinh LEFT-JUSTIFIED.
  DATA(lv_lot) = |{ new_insplot-prueflos ALPHA = OUT }|.
  MESSAGE e020(zqm) WITH lv_open new_insplot-mengeneinh lv_lot
    RAISING error_with_message.
ENDMETHOD.
```

- **ต้องมี RAISING** BAdI ตัวนี้มีสิบสองเมธอด ที่มี exception ชื่อ ERROR_WITH_MESSAGE มีเฉพาะสี่ตัวที่ลงท้ายด้วย AT_SAVE [@ds-if-insplot] อีกแปดตัวจึงไม่เหมาะกับการหยุดคน
- **อย่าเขียนใน CHANGE_UD_AT_SAVE** ตัวนั้นทำงานตอนแก้คำตัดสิน ซึ่งคนใช้ `QA12` มาย้ายของที่ค้าง ถ้าใส่กติกาไว้ คนที่ย้ายทีละส่วนจะติด
- **ห้าม COMMIT WORK ในเมธอด** เพราะข้อมูลของ `QA11` ยังเขียนไม่ครบ

### ขั้นที่ 4 ทดสอบ

เปิด `QA11` ล็อต 10000000307 ใส่รหัส A แล้วกด Save โดยตั้งใจไม่เปิดแท็บ Inspection lot stock ซึ่งคือสิ่งที่เกิดที่บางนา

```sapgui
id: ch18-udstop
caption: ระบบทดสอบ ใส่ A แล้วกด Save โดยไม่ได้ย้ายของ กติกาของบริษัทหยุดไว้
tcode: QA11
title: "Record Usage Decision: Characteristic Overview"
menu: [Usage decision, Edit, Goto, Extras, Environment, System, Help]
head:
  - rows:
      - [{l: Inspection Lot, v: "10000000307", w: 13, ro: true}, {l: Lot Quantity, v: "200", w: 10, ro: true, d: PC}]
      - [{l: Material, v: TG-LOCK-002, w: 18, ro: true}, {v: "Cabinet lock set, 3-point", w: 34, ro: true}]
tabs: [Defects, Characteristics, {t: Inspection lot stock, n: 1}]
active: 1
body:
  - table:
      cols: [{h: Char., w: 6}, {h: Short text, w: 28}, {h: Status, w: 7}, {h: Inspected, w: 10, r: true}, {h: Nonconforming, w: 14, r: true}, {h: Valuation, w: 10}]
      rows:
        - ["0010", Surface appearance, "5", "50", "0", A]
        - ["0020", Cam length, "5", "50", "0", A]
        - ["0030", Key turning force, "5", "50", "0", A]
        - ["0040", Rod throw, "5", "50", "0", A]
  - group: Usage decision
    rows:
      - [{l: UD code, v: A, w: 5, f4: true, d: Accepted, n: 2}, {l: Quality score, v: "100", w: 5}]
status: {k: E, t: "Post the remaining 200 PC of lot 10000000307 before you save the usage decision"}
notes:
  - "ยังไม่ได้เปิดแท็บนี้ ของ 200 ชุดจึงยังไม่มีใครยืนยันให้ย้าย"
  - "รหัส A แค่เสนอให้ย้ายเข้า unrestricted คนต้องยืนยันจำนวนเอง (บทที่ 5)"
```

| ลอง | ต้องเห็น |
|---|---|
| ล็อต 10000000307 รหัส A ไม่ย้ายของ | ข้อความในจอข้างบน ออกแล้วเปิดล็อตใหม่ ยังไม่มีคำตัดสิน |
| ล็อตเดิม รหัส A แล้วใส่ 200 ที่ To unrestricted-use stock | ผ่าน ของย้ายด้วย 321 |
| รับกุญแจทดสอบ 10 ชุด ตัดสิน AS ใส่ 8 กับคืนผู้ขาย 1 | หยุด และบอกว่าเหลือ 1 |
| รับงานพ่นสีทดสอบ ตัดสินรหัส R | ผ่าน เพราะล็อตไม่คุมสต็อก |
| ตัดสินหลายล็อตด้วย `QA16` และรัน job ตัดสินอัตโนมัติ | ต้องลองจริง ไม่มีหน้าไหนบอกว่าสองทางนี้เรียก BAdI ตัวเดียวกัน |

แถวที่สองสำคัญที่สุด ถ้าใส่ครบ 200 แล้วยังโดนหยุด แปลว่าตอน SAP เรียกเมธอดนี้ ช่อง LMENGEZUB ยังไม่ได้หักจำนวนที่เพิ่งใส่ ต้องเปลี่ยนที่ใส่กติกา

1. ย้ายกติกาไปที่ customer exit `EXIT_SAPMQEVA_010` (Checking the Usage Decision) ซึ่งได้จำนวนบนจอมาด้วย อยู่ใน I_RQEVA ช่อง VMENGE01 ถึง VMENGE09 [@ds-eva-010; @ds-rqeva] วิธีหาและเปิด exit อยู่คู่มือแก้โปรแกรม Z ด้วย ABAP บทที่ 13
2. ลองทั้งตารางอีกครั้ง แล้วลอง `QA12` ด้วย เพราะไม่มีหน้าไหนบอกว่า exit นี้ทำงานเฉพาะตอนตัดสินครั้งแรก

ก่อนย้ายขึ้นระบบจริง ให้หัวหน้า QA บอกทุกคนที่ตัดสินล็อตได้ รวมผู้ตรวจที่ไปบางนา ว่าต่อไปต้องใส่จำนวนก่อน Save และเปิด `QVM2` ย้ายของเก่าที่ค้างให้หมดก่อน เพราะกติกานี้จับเฉพาะคำตัดสินใหม่

## โจทย์ที่ 3 รับความหนาสีจากไฟล์ของเครื่องวัด

### ขั้นที่ 1 เลือกช่องทาง และตกลงหน้าตาไฟล์

| ถ้าเครื่องวัด | ใช้ |
|---|---|
| ส่งค่าเข้าคอมพิวเตอร์เหมือนแป้นพิมพ์ | ไม่ต้องเขียนอะไร วางเคอร์เซอร์ในจอค่าเดี่ยวของ `QE51N` แล้วกดวัด |
| มีโปรแกรมของตัวเองที่คุยกับ SAP ได้ | ช่องทางมาตรฐานชื่อ QM-IDI โปรแกรมข้างนอกขอรายการตรวจไป วัด แล้วส่งผลกลับ [@help-736eb65334e6] |
| ให้ได้แค่ไฟล์ | เขียนโปรแกรมเล็ก ๆ อ่านไฟล์แล้วส่งให้ BAPI คือ function ของ SAP ที่โปรแกรมเรียกใช้แทนการคีย์ในจอ |

สมมติว่าเครื่องวัดความหนาสีของโรงงานเป็นแบบที่สาม ผู้ตรวจพิมพ์เลขล็อตเป็นชื่อชุดงานบนเครื่องก่อนวัด ไฟล์มีหนึ่งแถวต่อหนึ่งตู้ เรียงเป็น เลขล็อต · ตู้ที่ · ค่าที่วัด · วันที่ · ชื่อเครื่อง

```
100000000021;1;73;18.08.2027;COATGAUGE-A
100000000021;2;71;18.08.2027;COATGAUGE-A
100000000021;3;77;18.08.2027;COATGAUGE-A
```

ต่อไปจนครบแถวที่ 8 (ค่าทั้งแปดอยู่ในจอสุดท้ายของโจทย์นี้) ชื่อเครื่องในคอลัมน์สุดท้ายคือสิ่งที่ขาดไปในเรื่องของบทที่ 16 ทศนิยมต้องเป็นจุด ถ้าเครื่องส่งเป็น 73,5 ให้เปลี่ยนที่เครื่อง

### ขั้นที่ 2 ตกลงว่าโปรแกรมทำอะไรและไม่ทำอะไร

- **ไม่ตัดสินล็อต** โปรแกรมคีย์ผลและปิดรายการให้เท่านั้น คนยังต้องดูผลแล้วตัดสินใน `QA11`
- **ไม่ประเมินเอง** ไม่ส่งคำว่าผ่านหรือไม่ผ่านไปด้วย SAP จึงประเมินเองจากเกณฑ์ในล็อต [@help-856eb65334e6]
- **ไม่ครบไม่ลง** ล็อตนี้ต้องวัด 8 ตู้ ไฟล์มี 7 แถวก็ไม่ลงเลย ดีกว่าลงไว้ครึ่งเดียวแล้วไม่มีใครรู้
- **มีผลแล้วไม่ทับ** ถ้ามีแถวใน `QAMR` แล้ว ไม่ว่าใครคีย์ ให้ข้าม ส่งไฟล์เดิมซ้ำจึงไม่เกิดอะไร
- **อ่านไม่ได้แถวเดียว หยุดทั้งไฟล์** เช่น ช่องค่าว่าง ค่าเป็น 73,5 หรือวันที่ไม่มีจริง โปรแกรมบอกเลขแถวแล้วหยุดก่อนลงล็อตแรก
- **ตอนลง ทำจบทีละล็อต** ล็อตที่ผิดจะได้ไม่ถ่วงล็อตที่ถูก

ตารางของบริษัทชื่อ ZQM_LOAD_LOG เก็บค่าที่เครื่องส่งมาทุกค่า ถ้ามีคนมาแก้ผลใน SAP ทีหลัง ยังเทียบกับค่าเดิมได้ ช่องที่มีใน `QASE` อยู่แล้วให้ใช้ data element เดียวกัน

| ช่อง | Key | เก็บอะไร |
|---|---|---|
| MANDT | ใช่ | client |
| PRUEFLOS | ใช่ | เลขล็อต |
| MERKNR | ใช่ | เลขรายการตรวจ |
| STUECKNR | ใช่ | ตู้ที่ |
| RAWVALUE | | ค่าที่เครื่องส่งมา ยาว 22 ตัวอักษร |
| MEASDAT | | วันที่วัด |
| GAUGE | | ชื่อเครื่อง |
| ERNAM | | คนโหลด |
| ERSDA | | วันที่โหลด |

### ขั้นที่ 3 เขียนโปรแกรม

```abap
REPORT zqm_result_load.

PARAMETERS: p_file TYPE string LOWER CASE OBLIGATORY,
            p_mic  TYPE qamv-verwmerkm DEFAULT 'CT-THICK' OBLIGATORY,
            p_oper TYPE bapi2045l2-inspoper DEFAULT '0010' OBLIGATORY,
            p_test AS CHECKBOX DEFAULT 'X'.

DATA: gt_line TYPE STANDARD TABLE OF string,       gv_msg    TYPE c LENGTH 100,
      gt_val  TYPE STANDARD TABLE OF zqm_load_log, gt_one    TYPE STANDARD TABLE OF zqm_load_log,
      gt_char TYPE STANDARD TABLE OF bapi2045d2,   gt_single TYPE STANDARD TABLE OF bapi2045d4,
      gt_ret  TYPE STANDARD TABLE OF bapiret2,     gs_ret    TYPE bapiret2,
      gv_mean TYPE p LENGTH 7 DECIMALS 1.

START-OF-SELECTION.
  cl_gui_frontend_services=>gui_upload( EXPORTING  filename = p_file
                                        CHANGING   data_tab = gt_line
                                        EXCEPTIONS OTHERS   = 1 ).
  IF sy-subrc <> 0.
    MESSAGE s010(zqm) DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

  LOOP AT gt_line INTO DATA(gv_line) WHERE table_line IS NOT INITIAL.
    DATA(gv_row) = sy-tabix.
    SPLIT gv_line AT ';' INTO DATA(gv_lot) DATA(gv_unit) DATA(gv_value)
                              DATA(gv_date) DATA(gv_gauge).
    TRY.
        DATA(gv_number) = CONV decfloat34( gv_value ).    " ไม่ใช่ตัวเลขก็หยุดตรงนี้
        DATA(gv_day)    = CONV d( gv_date+6(4) && gv_date+3(2) && gv_date(2) ).
        IF gv_value IS INITIAL OR gv_gauge IS INITIAL OR CONV i( gv_day ) = 0.
          RAISE EXCEPTION TYPE cx_sy_conversion_no_number.    " ช่องว่าง หรือวันที่ไม่มีจริง
        ENDIF.
        APPEND VALUE #( prueflos = gv_lot   stuecknr = gv_unit   rawvalue = gv_value
                        measdat  = gv_day   gauge    = gv_gauge
                        ernam    = sy-uname  ersda   = sy-datum ) TO gt_val.
      CATCH cx_sy_conversion_error cx_sy_range_out_of_bounds.
        MESSAGE s011(zqm) WITH gv_row DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.
  ENDLOOP.

  LOOP AT gt_val INTO DATA(gs_val)
       GROUP BY ( prueflos = gs_val-prueflos  count = GROUP SIZE ) INTO DATA(gs_lot).
    CLEAR: gt_one, gt_char, gt_single, gt_ret, gs_ret.
    DATA(gv_show) = |{ gs_lot-prueflos ALPHA = OUT }|.

    SELECT SINGLE v~merknr, v~sollstpumf, r~prueflos AS has_result
      FROM qamv AS v
      LEFT OUTER JOIN qamr AS r ON  r~prueflos = v~prueflos
                                AND r~vorglfnr = v~vorglfnr
                                AND r~merknr   = v~merknr
      WHERE v~prueflos = @gs_lot-prueflos AND v~verwmerkm = @p_mic
      INTO @DATA(gs_char).
    DATA(gv_ty) = 'E'.
    IF sy-subrc <> 0.
      MESSAGE e012(zqm) WITH gv_show p_mic INTO gv_msg.
    ELSEIF gs_char-sollstpumf <> gs_lot-count.
      MESSAGE e013(zqm) WITH gv_show gs_char-sollstpumf gs_lot-count INTO gv_msg.
    ELSEIF gs_char-has_result IS NOT INITIAL.
      MESSAGE e014(zqm) WITH gv_show p_mic INTO gv_msg.
    ELSE.
      MESSAGE s015(zqm) WITH gv_show gs_lot-count INTO gv_msg.
      gv_ty = 'S'.
    ENDIF.
    IF gv_ty = 'E' OR p_test = abap_true.
      PERFORM show USING gv_show gv_ty.
      CONTINUE.
    ENDIF.

    LOOP AT GROUP gs_lot INTO gs_val.
      gs_val-merknr = gs_char-merknr.
      APPEND gs_val TO gt_one.
      APPEND VALUE #( insplot   = gs_val-prueflos  inspoper  = p_oper
                      inspchar  = gs_val-merknr    res_no    = gs_val-stuecknr
                      res_value = gs_val-rawvalue  insp_date = gs_val-measdat
                      inspector = sy-uname         add_info1 = gs_val-gauge ) TO gt_single.
    ENDLOOP.
    APPEND VALUE #( insplot   = gs_lot-prueflos  inspoper = p_oper
                    inspchar  = gs_char-merknr   closed   = 'X'
                    inspector = sy-uname ) TO gt_char.

    SET UPDATE TASK LOCAL.
    INSERT zqm_load_log FROM TABLE @gt_one ACCEPTING DUPLICATE KEYS.
    DATA(gv_ok) = xsdbool( sy-dbcnt = gs_lot-count ).
    IF gv_ok = abap_true.
      CALL FUNCTION 'BAPI_INSPOPER_RECORDRESULTS'
        EXPORTING insplot        = gs_lot-prueflos
                  inspoper       = p_oper
        IMPORTING return         = gs_ret
        TABLES    char_results   = gt_char
                  single_results = gt_single
                  returntable    = gt_ret.
      APPEND gs_ret TO gt_ret.
      LOOP AT gt_ret INTO gs_ret WHERE type CA 'EA'.
        gv_msg = gs_ret-message.
        PERFORM show USING gv_show gs_ret-type.
        gv_ok = abap_false.
      ENDLOOP.
    ENDIF.
    IF gv_ok = abap_false.
      CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.    " log กับผลหายไปด้วยกัน
      MESSAGE e016(zqm) WITH gv_show INTO gv_msg.
      PERFORM show USING gv_show 'E'.
      CONTINUE.
    ENDIF.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT' EXPORTING wait = abap_true.

    SELECT SINGLE mittelwert, mbewertg FROM qamr
      WHERE prueflos = @gs_lot-prueflos AND merknr = @gs_char-merknr
      INTO @DATA(gs_saved).
    gv_mean = gs_saved-mittelwert.
    MESSAGE s017(zqm) WITH gv_show gs_lot-count gv_mean gs_saved-mbewertg INTO gv_msg.
    PERFORM show USING gv_show 'S'.
  ENDLOOP.

FORM show USING iv_lot TYPE clike iv_type TYPE clike.
  WRITE: / iv_lot, iv_type, gv_msg.
ENDFORM.
```

จุดที่ต้องรู้ก่อนเอาไปใช้

- **BAPI ตัวนี้ไม่มีช่อง TESTRUN** [@ds-recordresults] รอบทดลองจึงรู้แค่สามอย่างที่เราเขียนตรวจเอง คือมีรายการนี้ไหม จำนวนตรงไหม และมีผลแล้วหรือยัง ล็อตที่มีคนเปิดค้างจะรู้ตอนลงจริง
- **ดูให้แน่ว่า BAPI ไม่ commit เอง** ในโค้ดของมันมีการเรียก `BAPI_TRANSACTION_COMMIT` อยู่ [@ds-wil-recordresults] น่าจะใช้เฉพาะเมื่อส่ง HANDHELD_APPLICATION ซึ่งเราไม่ได้ส่ง เปิด `SE37` อ่านก่อน ถ้ามัน commit ทุกครั้ง ROLLBACK ของเราจะไม่มีความหมาย
- **SET UPDATE TASK LOCAL** ให้ผลตรวจกับ log เขียนใน commit เดียวกัน คำสั่งหมดอายุเมื่อ commit จึงต้องอยู่ใน LOOP [@abap-750-update-local] (เหตุผลเต็มอยู่คู่มือ SAP CO บทที่ 18)
- **ช่อง ADD_INFO1 ใช้เก็บชื่อเครื่อง** เป็นช่องข้อมูลชนิดเดียวกับ `QASE-MASCHINE` [@ds-bapi2045d4; @ds-qase] ค่าจึงน่าจะไปลงที่นั่น ตรวจในขั้นถัดไป
- **ใช้ไม่ได้กับรายการที่มีจุดตรวจ** เช่น ระยะทแยงของโครง (บทที่ 12) แบบนั้นต้องส่งเลขจุดตรวจไปด้วย และถ้าล็อตมีรายการเดียวกันในหลาย operation ต้องเลือกด้วย VORGLFNR
- **ตั้งเป็น job ไม่ได้** GUI_UPLOAD อ่านไฟล์จากเครื่องของคนกด ถ้าจะตั้งเวลาต้องวางไฟล์บน application server (คู่มือแก้โปรแกรม Z ด้วย ABAP บทที่ 12)

### ขั้นที่ 4 ทดลอง แล้วลงจริง

ล็อต 100000000021 ในระบบทดสอบมีผลแล้ว โหลดซ้ำไม่ได้ ให้ฝ่ายขายกับคลังสร้างใบส่งของตู้พ่นสี 30 ตู้ไปที่ 200013 ขึ้นมาใหม่หนึ่งใบ จะได้ล็อตเปล่ามาลอง อย่าใช้ 200002 กับ 200003 เพราะตั้งไว้ว่าไม่สร้างล็อต (บทที่ 15)

ล็อตที่คุณได้จะมีเลขอื่น จอข้างล่างใช้เลข 100000000021 แทน เพื่อให้เทียบค่ากับบทที่ 15 ได้

ในไฟล์ทดลองใส่ค่าของล็อต 10000000296 กับ 10000000284 ไปด้วย โดยจงใจให้ 10000000296 ขาดหนึ่งแถว แล้วให้ผู้ตรวจเป็นคนรัน เพราะช่อง Inspector ในผลจะเป็นชื่อของคนที่รัน

```sapgui
id: ch18-load
caption: ZQM_RESULT_LOAD รอบทดลอง ไฟล์มีสามล็อต ผ่านล็อตเดียว และยังไม่มีอะไรลงในระบบ
tcode: ZQM_LOAD
title: Load Results from Gauge File
menu: [List, Edit, Goto, System, Help]
body:
  - table:
      sel: false
      cols: [{h: Lot, w: 14}, {h: Ty, w: 4}, {h: Message, w: 66}]
      rows:
        - ["100000000021", S, {v: "Lot 100000000021: 8 values checked, nothing saved", n: 1}]
        - ["10000000296", E, {v: "Lot 10000000296 needs 8 values, the file has 7", n: 2}]
        - ["10000000284", E, {v: "Lot 10000000284 already has results for CT-THICK", n: 3}]
notes:
  - "ข้อความ 015 ผ่านเงื่อนไขสามข้อของเรา ยังไม่ได้เรียก BAPI"
  - "ข้อความ 013 วัดไม่ครบ หรือเครื่องเก็บไม่ครบ กลับไปวัดชิ้นที่ขาด อย่าเติมค่าเอง"
  - "ข้อความ 014 มีคนคีย์ใน `QE51N` ไปแล้ว"
```

เอาติ๊กของ p_test ออกแล้วรันอีกครั้ง ล็อตแรกต้องขึ้นข้อความ 017 ว่า 8 ค่า เฉลี่ย 73.9 ผลเป็น A จากนั้นเปิด `SE16N` ตาราง `QASE` ของล็อตนั้น

```sapgui
id: ch18-qase
caption: ค่าเดี่ยวที่โหลดเข้าไป แปดแถว มีชื่อเครื่องวัดติดไปทุกค่า จอนี้แสดงค่าที่วัดแบบอ่านง่าย ของจริงเป็นเลขยกกำลัง
tcode: SE16N
title: General Table Display
menu: [Table, Edit, Goto, Extras, Environment, System, Help]
body:
  - rows:
      - [{l: Table, v: QASE, w: 12, ro: true, d: Results table for the sample unit}]
  - table:
      sel: false
      cols: [{h: Inspection Lot, w: 14}, {h: "Characteristic", w: 13}, {h: "Insp. unit no.", w: 9}, {h: Measured value, w: 14, r: true, n: 1}, {h: Valuation, w: 10}, {h: Inspector, w: 11}, {h: Additional Info., w: 16, n: 2}]
      rows:
        - ["100000000021", "0010", "1", "73", A, QMUSER02, COATGAUGE-A]
        - ["100000000021", "0010", "2", "71", A, QMUSER02, COATGAUGE-A]
        - ["100000000021", "0010", "3", "77", A, QMUSER02, COATGAUGE-A]
        - ["100000000021", "0010", "4", "75", A, QMUSER02, COATGAUGE-A]
        - ["100000000021", "0010", "5", "70", A, QMUSER02, COATGAUGE-A]
        - ["100000000021", "0010", "6", "79", A, QMUSER02, COATGAUGE-A]
        - ["100000000021", "0010", "7", "74", A, QMUSER02, COATGAUGE-A]
        - ["100000000021", "0010", "8", "72", A, QMUSER02, COATGAUGE-A]
notes:
  - "ค่าที่วัดได้ เก็บที่ `QASE-MESSWERT` ต้องตรงกับไฟล์ทุกแถว"
  - "`QASE-MASCHINE` ถ้าช่องนี้ว่าง แปลว่า ADD_INFO1 ไม่ได้ไปลงที่นี่ ให้หาชื่อเครื่องจาก ZQM_LOAD_LOG แทน"
```

เปิด `QE03` เทียบอีกทาง ต้องได้เฉลี่ย 73.9 ต่ำสุด 70 สูงสุด 79 แล้วลองเรื่องที่ทำให้พังต่อ สี่แถวล่างใช้ล็อตเปล่าอีกหนึ่งใบ ลองตามลำดับนี้

| ลอง | ต้องเห็น |
|---|---|
| ส่งไฟล์เดิมซ้ำ | ข้อความ 014 ผลใน `QAMR` ไม่เปลี่ยน |
| แก้ตู้ที่ 4 ในไฟล์เป็น 3 ให้เลขซ้ำกัน | ข้อความ 016 อย่างเดียว ไม่มีข้อความของ SAP นำหน้า และไม่มีแถวใหม่ใน ZQM_LOAD_LOG |
| เปิดล็อตค้างไว้ใน `QE51N` อีกจอ แล้วโหลด | ข้อความของ SAP เช่น `QE 084` "The inspection lot is blocked by user &" [@ds-qe] ตามด้วย 016 |
| ให้คนที่ไม่มีสิทธิ์คีย์ผลใน `QE51N` เป็นคนรัน | ต้องไม่ผ่าน ถ้าผ่าน แปลว่า BAPI ไม่ตรวจสิทธิ์ให้ครบ ต้องใส่ AUTHORITY-CHECK เอง |
| แก้ค่าหนึ่งตู้เป็น 59 | ผลเป็น R และยังไม่มีคำตัดสิน ถ้า BAPI ไม่ยอมเพราะไม่มี defect class ซึ่งจอ `QE51N` ถามตอนรายการไม่ผ่าน (บทที่ 4) ให้ส่งช่อง ERR_CLASS ไปด้วย |

::: warn แรงไขของกุญแจใช้โปรแกรมนี้ต่อได้ แต่อย่าเพิ่งรีบ
เปลี่ยน p_mic เป็น LK-FORCE ก็โหลดแรงไขได้ แต่แรงไขมีทศนิยม ให้ลองใส่ 6.4 ในระบบทดสอบก่อน แล้วดูว่า SAP เก็บ 6.4 ไม่ใช่ 64 ความผิดแบบในบทที่ 4 ถ้าเกิดในโปรแกรม จะเกิดกับทุกค่าพร้อมกัน
:::

### BAPI ตัวอื่นที่ใช้บ่อย

อ่านล็อตใช้ `BAPI_INSPLOT_GETLIST` กับ `BAPI_INSPLOT_GETDETAIL` อ่านรายการตรวจกับผลใช้ `BAPI_INSPOPER_GETDETAIL` สองตัวที่เขียนข้อมูลมีจุดที่คนพลาด

- **ตัดสิน** `BAPI_INSPLOT_SETUSAGEDECISION` ใส่จำนวนย้ายของเองไม่ได้ ช่องที่เกี่ยวกับของมีช่องเดียว คือ UD_STOCK_POSTING [@ds-bapi2045ud] ซึ่งน่าจะสั่งให้ย้ายตามข้อเสนอของรหัส ล็อต 10000000254 ที่แยกของดี 188 กับของเสีย 12 จึงยังต้องทำใน `QA11`
- **สร้างใบแจ้งปัญหา** ต้องเรียกครบสามขั้น `BAPI_QUALNOT_CREATE` แล้ว `BAPI_QUALNOT_SAVE` แล้ว `BAPI_TRANSACTION_COMMIT` ขาดตัวใดตัวหนึ่ง น่าจะไม่มีใบในระบบโดยไม่มีข้อความบอก

::: s4 S/4HANA รุ่นเต็ม
ระบบข้างนอกส่งผลตรวจผ่าน OData API ชื่อ API_INSPECTIONLOT_SRV ได้ เริ่มจากอ่านรายการตรวจของล็อตออกไป วัด แล้วส่งผลกลับ [@help-ee67ee39-s4] ถ้าบริษัทมีแผนย้ายรุ่น ให้แยกส่วนอ่านไฟล์ออกจากส่วนที่เรียก BAPI ตั้งแต่วันนี้ วันหลังจะได้เปลี่ยนเฉพาะส่วนส่ง
:::

## ใช้จริงแล้วผิด แก้อย่างไร

| เกิดอะไร | แก้อย่างไร |
|---|---|
| โหลดผลเข้าผิดล็อต เพราะพิมพ์เลขล็อตบนเครื่องวัดผิด | โปรแกรมจับไม่ได้ถ้าจำนวนตู้ตรงกัน ถ้ายังไม่ตัดสิน ให้เปิดรายการกลับมาแก้ใน `QE51N` แล้วพิมพ์ทับด้วยค่าจริงของล็อตนั้น (บทที่ 4) ตัดสินแล้วแก้ผลไม่ได้อีก [@help-b579b653] คนตัดสินจึงต้องเทียบค่ากับเครื่องก่อน |
| กติกาของโจทย์ที่ 2 หยุดล็อตที่ใส่จำนวนครบแล้ว และไลน์รอของ | ในแท็บ Inspection lot stock ของ `QA11` ใส่จำนวนให้ครบแล้ว Save โดยยังไม่ใส่รหัส [@help-a979b653] เปิดล็อตอีกครั้งจึงใส่รหัส ตอนนั้นไม่มีของค้าง กติกาจึงไม่หยุด แล้วแจ้งทีม SAP |
| ต้องปิดกติกาทั้งตัว | ทีม SAP ยกเลิก activate ของ ZQM_UD_STOCK_CHECK ใน `SE19` ที่ระบบพัฒนา แล้ว transport ขึ้นมา |

## อาการแบบนี้ ไปแก้ค่าตั้งที่ไหน

หลายเรื่องที่ QA ขอให้เขียนโปรแกรม แค่เปลี่ยนค่าตั้งก็จบ ช่องใน `MM02` กับรายการตรวจกลางเป็นข้อมูลหลัก แก้ในระบบจริงได้เลย ที่เหลือส่วนใหญ่อยู่ใน `SPRO` ใต้ Quality Management ต้องตั้งในระบบพัฒนาแล้ว transport ขึ้นมา

| อาการ | ดูที่ | ตาราง | บทที่ |
|---|---|---|---|
| ของเข้าแล้วไม่เกิดล็อต | inspection type ใน `MM02` แล้วดูว่า movement type เปิด QM ไว้ไหม [@help-2514c453] | `QMAT` | 5 |
| ล็อตเกิดแต่ไม่เจอแผน ทั้งที่มีแผนแล้ว | usage ที่ตั้งไว้ให้ inspection type [@help-e6dfbd53] ต้องตรงกับช่อง usage ของแผน | `TQ30` `T411` | 13 |
| ใบส่งของไม่สร้างล็อต | inspection type 10 ใน `MM02` แล้วดูว่า `QV51` ตั้งให้ลูกค้ารายนั้นตรวจเองหรือเปล่า [@help-ff09c453] สุดท้ายดูว่าชนิดใบส่งของผูกกับ origin 10 [@help-f909c453] และ movement type ที่ใช้ส่งของเปิด QM ไว้ไหม [@help-f309c453] | `QMAT` | 15 |
| จอตัดสินไม่มีรหัสให้เลือก หรือบางนาเห็นไม่ครบ | selected set ของ inspection type และรหัสใน `QS51` ของ plant นั้น | `TQ30` `QPAC` | 7 |
| job ไม่ตัดสินล็อตที่ผ่านครบ | เวลารอของ plant [@help-23c5b853ff98] กับ Automatic UD ของวัสดุ | `TQSS1` `QMAT` | 12 |
| แก้ผลแล้วไม่มีประวัติ | RR change docs ในรายการตรวจกลาง ถ้าอยากให้เก็บตั้งแต่ก่อนปิดรายการ ตั้งที่ plant [@help-4d3eb5e8] | `TQSS1` | 7 |
| แก้รายการตรวจกลางแล้วโดนทับ | เก็บประวัติของรายการตรวจกลาง ตั้งที่ plant | `TQSS1` | 7 |
| ระดับการตรวจไม่ขยับ | วัสดุกับผู้ขายต้องเป็นเงื่อนไขการนับทั้งที่ origin และที่แผน [@help-0a6cb653] | `T411` | 8 |
| สั่งซื้อจากผู้ขายที่ยังไม่ปล่อยได้ | control key ว่าจะห้ามหรือแค่เตือน `OQB1` | `TQ08` | 6 |
| ของไม่มีใบรับรองแต่เข้าคลังได้ | certificate type ว่าให้ทำอะไรเมื่อไม่มีใบ | `TQ05` | 6 |
| คืนของไม่ได้ เพราะลงบิลไปแล้ว | `OMBZ` | | 10 |
| วันจบของใบแจ้งปัญหาไม่ตรง | ช่วงเวลาของแต่ละ priority [@ds-img-oqnm2] | `T356` | 3 |
| ใบแจ้งปัญหาไม่มีรหัสให้เลือก | catalog profile ของประเภทใบหรือของวัสดุ | `T352C` | 7 |
| เปลี่ยน Q3 เป็น Q2 ไม่ได้ | Quality Notifications > Overview of Notification Type > Allowed Changes of Notification Type [@help-3bd1f434] | | 3 |

สามแถวของ `TQSS1` อยู่จอเดียวกัน เปิดที่ Quality Management > Basic Settings > Maintain Settings at Plant Level [@help-e12a9f54] ช่องที่ต้องดูคือ Waiting time เป็นชั่วโมง (`TQSS1-AUD_HOURS`), Immediate Creation of Change Docs (`TQSS1-IMMEDIATE_CHDOC`) และ Char. w/history (`TQSS1-HISTMERK`) จอนี้ตั้งแยกกันทีละ plant บริษัทตัวอย่างต้องตั้งทั้ง 1000 และ 1100 ถ้าแก้แค่ระยอง บางนาจะได้ผลคนละแบบ

## จุดที่แทรกกติกาของบริษัท

ลองค่าตั้งก่อน ไม่ได้จึงใช้ BAdI ไม่มี BAdI จึงใช้ customer exit คือ function ชื่อขึ้นต้น EXIT_ ที่ SAP เว้นไว้ให้ใส่โค้ด

| อยากทำ | ใช้ | ต้องรู้ก่อน |
|---|---|---|
| หยุดคนตอน Save ล็อตหรือคำตัดสิน | BAdI INSPECTIONLOT_UPDATE | ได้เฉพาะเมธอดที่ลงท้าย AT_SAVE ที่เหลือทำงานก่อนหรือระหว่างเขียนฐานข้อมูล [@ds-if-insplot] |
| เติมค่าในหัวล็อต | `EXIT_SAPLQPL1_002` | รับข้อมูลล็อตมาแก้แล้วส่งกลับ ต้องตั้ง E_ACTIVE ไม่เช่นนั้นไม่มีผล [@ds-qpl1-002] |
| บังคับเขียนเหตุผลตอนตัดสิน | `EXIT_SAPMQEVA_007` | คุมว่าต้องมีข้อความหรือไม่ และเติมข้อความตั้งต้นได้ [@ds-eva-007] ตกลงก่อนว่าเหตุผลแบบไหนใช้ได้ |
| แจ้งจัดซื้อทันทีที่รายการไม่ผ่าน | `EXIT_SAPLQEEM_003` | ทำงานหลังประเมินรายการตรวจ [@ds-qeem-003] ตอนนั้นผู้ตรวจอาจยังไม่ได้ Save และยังแก้ค่าได้ |
| คนคีย์กับคนปิดรายการต้องคนละคน | BAdI BADI_QEEM_CLOSE_ECHARACTERISTIC | เปิดแล้วคนที่คีย์ผลปิดรายการของตัวเองไม่ได้ [@help-efc0b653] โปรแกรมโหลดในโจทย์ที่ 3 ซึ่งคีย์แล้วปิดเลยก็อาจติดด้วย |
| ห้ามปิดใบ Q2 ที่ไม่มีสาเหตุ | BAdI NOTIF_EVENT_SAVE | ทำงานตอน Save ใบแจ้งปัญหา แยกตามประเภทใบได้ และส่งข้อความกลับได้ [@ds-if-notif-save] |
| ส่งเมลหรือเรียกระบบอื่นหลังตัดสิน | Follow-up action ผูกกับรหัสใน `QS51` | SAP มีตัวอย่างที่ส่งเมลบอกผลมาให้แล้ว จะทำอย่างอื่นให้คัดลอกเป็นชื่อของบริษัท อย่าแก้ตัวเดิม [@ds-img-oqv1] |
| เปลี่ยนวิธีนับว่าล็อตผ่าน เพื่อเลือกระดับการตรวจ | Function module ของบริษัท แทน `QDQL_U_D_WORST_CASE` | ตั้งใน customizing มีผลกับทุก plant [@help-046cb653] (บทที่ 8) |

::: check ก่อนส่งงานทั้งสามข้อให้ QA ใช้
- รายงาน: ลองกับล็อตที่มีหลายรายการตรวจ ล็อตที่ไม่มีแผน และล็อตที่ยังไม่ตัดสิน
- กติกาห้ามตัดสิน: ใส่จำนวนครบแล้วต้องผ่าน ลอง `QA16` กับ job ด้วย และบอกทุกคนที่ตัดสินได้
- โปรแกรมโหลด: ส่งไฟล์เดิมซ้ำแล้วผลไม่เปลี่ยน และเทียบค่าใน `QE03` กับไฟล์ ไม่ใช่ดูแค่ข้อความ
- ค่าตั้งระดับ plant: ตั้งทั้ง 1000 และ 1100
- ไม่มี INSERT, UPDATE หรือ DELETE กับตารางของ SAP
:::
