# มุมนักพัฒนา: ABAP, BAPI และงานจำนวนมาก

บทนี้เขียนให้คนที่ต้องอ่านวัสดุออกไปทำรายงาน โหลดวัสดุหลายพันตัวเข้าระบบ หรือต่อ interface กับระบบอื่น กฎที่ใช้ทั้งบทมีข้อเดียว การอ่านจะอ่านจากตารางหรือ CDS view ก็ได้ แต่การสร้างหรือแก้วัสดุต้องผ่าน BAPI, IDoc หรือเครื่องมือที่ SAP เตรียมไว้เท่านั้น ถ้าคุณเป็น key user ที่กำลังหาวิธีโหลดข้อมูล ให้ข้ามไปอ่านหัวข้อ "เลือกวิธีโหลดให้ถูกงาน" ได้เลย

โค้ดทุกชุดใช้ไวยากรณ์ ABAP 7.40 SP08 ขึ้นไป ซึ่งเป็นรุ่นที่เริ่มให้วาง `INTO` เป็นบรรทัดสุดท้ายของ `SELECT` [@abap-news740sp08] ค่าในตัวอย่างมาจากบริษัทสมมติของหนังสือเล่มนี้ ราคาและรหัสเป็นตัวอย่างทั้งหมด

## อ่านข้อมูลวัสดุ

### แปลงเลขวัสดุก่อนใช้ทุกครั้ง

ถ้าเลขวัสดุเป็นตัวเลขล้วน เลขที่คนพิมพ์กับเลขที่เก็บใน database จะไม่เหมือนกัน เพราะระบบเติมศูนย์นำหน้า SAP GUI แปลงให้เองผ่าน conversion exit MATN1 ของ domain แต่ถ้าข้อมูลมาจาก Excel, RFC หรือเงื่อนไขที่ประกอบเองในโปรแกรม คุณต้องเรียก exit เองตามโค้ดนี้

```abap
DATA lv_matnr TYPE mara-matnr.

CALL FUNCTION 'CONVERSION_EXIT_MATN1_INPUT'
  EXPORTING
    input        = '10000245'
  IMPORTING
    output       = lv_matnr
  EXCEPTIONS
    length_error = 1
    OTHERS       = 2.
IF sy-subrc <> 0.
  MESSAGE 'เลขวัสดุยาวเกินที่ระบบกำหนด' TYPE 'E'.
ENDIF.
```

| ค่าที่รับมา | หลัง INPUT เก็บใน `MARA-MATNR` | หลัง OUTPUT แสดงบนรายงาน |
|---|---|---|
| `10000245` | `000000000010000245` | `10000245` |
| `RM-STEEL-001` | `RM-STEEL-001` | `RM-STEEL-001` |

นอกจากศูนย์นำหน้าแล้ว ต้องระวังตัวพิมพ์เล็กใหญ่ด้วย ช่องบนจอแปลงเป็นตัวใหญ่ให้ แต่ค่าจากไฟล์อย่าง `rm-steel-001` ต้องใส่ `to_upper( )` เองก่อนส่งเข้า exit

ตอนพิมพ์รายงานหรือส่งไฟล์ให้คนอ่าน ให้ใช้ `CONVERSION_EXIT_MATN1_OUTPUT` อย่าใช้ exit ALPHA หรือ `|{ lv_matnr ALPHA = OUT }|` แทน เพราะ ALPHA จัดการแค่เลขศูนย์นำหน้า ไม่ดูความยาว template และตัวเลือก lexicographical ที่ตั้งใน `OMSL` (บทที่ 3) โปรแกรมเดียวกันจึงอาจถูกในระบบหนึ่งแต่ผิดในอีกระบบ

### คำอธิบาย: LEFT JOIN เสมอ และมีภาษาสำรอง

`MAKT` มีหนึ่งแถวต่อหนึ่งภาษา ถ้าเขียน INNER JOIN กับภาษาที่ login วัสดุที่ยังไม่มีคำอธิบายในภาษานั้นจะหายจากรายงานทั้งตัว ผู้ใช้จะเข้าใจว่าสต็อกไม่ครบ ทั้งที่ข้อมูลอยู่ครบ

```abap
CONSTANTS lc_fallback TYPE makt-spras VALUE 'E'.

SELECT m~matnr, m~mtart, m~matkl, m~meins,
       coalesce( t~maktx, e~maktx ) AS maktx
  FROM mara AS m
  LEFT OUTER JOIN makt AS t ON  t~matnr = m~matnr
                            AND t~spras = @sy-langu
  LEFT OUTER JOIN makt AS e ON  e~matnr = m~matnr
                            AND e~spras = @lc_fallback
  WHERE m~mtart = 'ROH'
    AND m~lvorm = @space
  ORDER BY m~matnr
  INTO TABLE @DATA(lt_mat).
```

`coalesce` หยิบภาษาที่ login ก่อน ถ้าไม่มีจึงใช้อังกฤษ เงื่อนไขภาษาต้องอยู่ใน `ON` ถ้าย้ายไปไว้ใน `WHERE` แถวที่ไม่มีคำแปลจะถูกตัดทิ้งเหมือน INNER JOIN ส่วนการค้นด้วยคำอธิบายให้ใช้ `MAKT-MAKTG` ซึ่งเก็บเป็นตัวพิมพ์ใหญ่แล้ว

### ข้อมูล plant กับราคา: MBEW ไม่มี WERKS

`MBEW` ใช้ key เป็น valuation area (`MBEW-BWKEY`) คือระดับที่บริษัทใช้ตีราคาสต็อก ไม่ได้ใช้ plant บริษัทส่วนใหญ่ตีราคาระดับ plant รหัสสองตัวนี้จึงเหมือนกัน และหลายคนเขียน `bwkey = werks` จนชิน ซึ่งจะผิดทันทีในบริษัทที่ตีราคาระดับ company code ให้ join ผ่าน `T001W-BWKEY` แทน

```abap
SELECT c~matnr, c~werks, c~ekgrp, c~dismm, c~dispo,
       b~bklas, b~vprsv, b~verpr, b~stprs, b~peinh
  FROM marc AS c
  INNER JOIN t001w AS w ON w~werks = c~werks
  LEFT OUTER JOIN mbew AS b ON  b~matnr = c~matnr
                            AND b~bwkey = w~bwkey
                            AND b~bwtar = @space
  WHERE c~werks = '1000'
    AND c~lvorm = @space
  ORDER BY c~matnr
  INTO TABLE @DATA(lt_plant).

LOOP AT lt_plant ASSIGNING FIELD-SYMBOL(<ls_plant>).
  CHECK <ls_plant>-peinh > 0.          " ไม่มี accounting view
  DATA(lv_price) = COND #( WHEN <ls_plant>-vprsv = 'S'
                           THEN <ls_plant>-stprs
                           ELSE <ls_plant>-verpr ).
  DATA(lv_per_unit) = CONV decfloat34( lv_price ) / <ls_plant>-peinh.
ENDLOOP.
```

สามจุดที่พลาดกันบ่อย

- ไม่ใส่ `bwtar = space` วัสดุที่เปิด split valuation (วัสดุเดียวมีหลายราคา) จะได้หลายแถว ยอดในรายงานจึงถูกนับซ้ำ
- อ่านราคาจากช่องเดียวโดยไม่ดู `MBEW-VPRSV` ราคาที่ใช้จริงอยู่ที่ `MBEW-STPRS` เมื่อเป็น S และ `MBEW-VERPR` เมื่อเป็น V (บทที่ 11)
- ลืมหารด้วย `MBEW-PEINH` วัสดุที่ตั้งราคาต่อ 1,000 หน่วยจะแสดงราคาแพงเกินจริงพันเท่า

::: tip อ่านครั้งละหลายวัสดุ
อย่า `SELECT SINGLE` ในลูปหมื่นรอบ ถ้ามีรายการวัสดุอยู่ใน internal table ใช้ `FOR ALL ENTRIES IN` และเช็กก่อนว่าตารางไม่ว่าง เพราะถ้าว่างระบบจะอ่านทั้ง `MARA`
:::

### Purchase Order Text และข้อความยาวอื่น

ข้อความยาวไม่ได้อยู่ใน `MARA` ต้องอ่านด้วยฟังก์ชัน `READ_TEXT` โดยใส่ text object เป็น MATERIAL ส่วน text ID ใช้ BEST สำหรับ Purchase order text และ GRUN สำหรับ Basic data text [@help-6a317abf] รายการ ID ทั้งหมดอยู่ในบทที่ 6

```abap
DATA: lt_lines TYPE STANDARD TABLE OF tline,
      lv_name  TYPE thead-tdname.

lv_name = 'RM-STEEL-001'.              " รูปแบบภายใน ผ่าน MATN1 แล้ว

CALL FUNCTION 'READ_TEXT'
  EXPORTING
    id                      = 'BEST'
    language                = 'E'
    name                    = lv_name
    object                  = 'MATERIAL'
  TABLES
    lines                   = lt_lines
  EXCEPTIONS
    id                      = 1
    language                = 2
    name                    = 3
    not_found               = 4
    object                  = 5
    reference_check         = 6
    wrong_access_to_archive = 7
    OTHERS                  = 8.
IF sy-subrc = 4.
  CLEAR lt_lines.                      " ไม่มีข้อความ ไม่ใช่ error
ENDIF.
```

ต้องใส่ EXCEPTIONS ทุกครั้ง วัสดุส่วนใหญ่ไม่มีข้อความ ถ้าไม่ดัก `not_found` โปรแกรมจะหยุดที่วัสดุตัวแรกที่ไม่มีข้อความ

ถ้าจะเขียนข้อความ ใช้ `SAVE_TEXT` ซึ่งรับหัวข้อความเป็นโครงสร้าง THEAD และรับบรรทัดข้อความเป็นตาราง TLINE เหมือนตอนอ่าน [@ds-save_text] ตัวอย่างนี้เขียน Sales text ภาษาอังกฤษของ FG-CABINET-001 ข้อความชนิดนี้ใช้ object MVKE และ ID 0001 [@help-6a317abf]

```abap
DATA lt_sales TYPE STANDARD TABLE OF tline.
lt_sales = VALUE #( ( tdformat = '*' tdline = 'Steel cabinet, 2 doors, powder coated, 3 shelves.' ) ).

DATA(ls_thead) = VALUE thead( tdobject = 'MVKE' tdid = '0001' tdspras = 'E'
  tdname = |{ 'FG-CABINET-001' WIDTH = 18 }100010| ).   " วัสดุ + 1000 + 10

CALL FUNCTION 'SAVE_TEXT'
  EXPORTING  header = ls_thead  savemode_direct = 'X'
  TABLES     lines  = lt_sales
  EXCEPTIONS id = 1 language = 2 name = 3 object = 4 OTHERS = 5.
IF sy-subrc = 0.
  COMMIT WORK.
ENDIF.
```

TDNAME ของ Sales text คือเลขวัสดุที่เติมช่องว่างจนเต็มความยาว ต่อด้วย Sales Org. และ Distr. Channel ตัวอย่างนี้เติมให้ครบ 18 ตัว ก่อนใช้จริงให้เปิดแถวของข้อความที่มีอยู่แล้วใน `STXH` แล้วนับว่าระบบของคุณเว้นกี่ตัว ถ้าเว้นผิด `SAVE_TEXT` จะบันทึกไว้ใต้ชื่ออื่นและหน้าจอ MM03 จะไม่แสดงข้อความ ฟังก์ชันนี้ตรวจแค่ object, ID, ภาษา และชื่อ จึงต้องตรวจเองก่อนว่ามีวัสดุและช่องทางขายนั้นจริง ถ้าโปรแกรมเรียก BAPI_MATERIAL_SAVEDATA อยู่แล้ว ส่งข้อความผ่าน MATERIALLONGTEXT ในการเรียกครั้งเดียวกันจะง่ายกว่า

### แปลงหน่วย

RM-STEEL-001 เก็บสต็อกเป็น KG แต่สั่งซื้อเป็น TO ให้ใช้ `MD_CONVERT_MATERIAL_UNIT` แปลง ฟังก์ชันนี้อ่านอัตราแปลงของวัสดุจาก `MARM` และอัตรากลางของระบบให้เอง

```abap
DATA lv_kg TYPE ekpo-menge.

CALL FUNCTION 'MD_CONVERT_MATERIAL_UNIT'
  EXPORTING
    i_matnr              = 'RM-STEEL-001'
    i_in_me              = 'TO'
    i_out_me             = 'KG'
    i_menge              = 20
  IMPORTING
    e_menge              = lv_kg       " 20000.000
  EXCEPTIONS
    error_in_application = 1
    error                = 2
    OTHERS               = 3.
```

ช่องหน่วยใน ABAP เป็นรหัสภายใน บนจออังกฤษเห็น PC แต่ใน `MARA-MEINS` เป็น `ST` ค่าที่มาจากไฟล์ต้องผ่าน `CONVERSION_EXIT_CUNIT_INPUT` ก่อน

::: s4 S/4HANA: อ่านจาก CDS view แทนตาราง
ใน S/4HANA SAP จัด `MARA` และ `MARC` เป็น object ที่จะไม่ release ให้ custom code และชี้ให้ใช้ CDS view แทน [@rel-mara] ถ้าจะเขียนใหม่ให้เริ่มจากชุดนี้ [@help-5fbc1f91]

| ตาราง | CDS view |
|---|---|
| `MARA` | I_Product |
| `MAKT` | I_ProductDescription |
| `MARC` ข้อมูลทั่วไป | I_ProductPlantBasic |
| `MBEW` | I_ProductValuationBasic |
| `MARM` | I_ProductUnitsOfMeasure |

```abap
SELECT p~Product, p~ProductType, p~ProductGroup, p~BaseUnit,
       t~ProductDescription
  FROM I_Product AS p
  LEFT OUTER JOIN I_ProductDescription AS t
    ON  t~Product  = p~Product
    AND t~Language = @sy-langu
  WHERE p~ProductType = 'ROH'
  INTO TABLE @DATA(lt_product).
```

I_Product มี access control ผูกกับ authorization object ของ material master คือ M_MATE_MAN, M_MATE_MAR, M_MATE_MAT และ M_MATE_WGR [@help-55511b38] คนที่ไม่มีสิทธิ์จะได้แถวน้อยลงโดยไม่มี error ต่างจาก `SELECT FROM mara` ที่ได้ทุกแถวเสมอ ถ้าตัวเลขสองรายงานไม่ตรงกัน ให้สงสัยข้อนี้ก่อน (บทที่ 25)
:::

## สร้างและแก้วัสดุด้วย BAPI_MATERIAL_SAVEDATA

BAPI ตัวนี้ใช้ได้ทั้งสร้าง ขยาย (extend) และแก้วัสดุ โดยระบบดูให้เองว่าวัสดุมีอยู่แล้วหรือยัง เรียกหนึ่งครั้งได้หนึ่งวัสดุ หนึ่ง plant หนึ่ง storage location และหนึ่ง valuation area เพราะพารามิเตอร์เหล่านี้เป็น structure ไม่ใช่ตาราง [@ds-bapi_material_savedata] ถ้าต้องเปิดสอง plant จึงต้องเรียกสองครั้ง ตัวอย่างการเปิด plant ที่สองอยู่ในหัวข้อ Extend ด้านล่าง

| พารามิเตอร์ | คู่ X | เทียบกับ view | หมายเหตุ |
|---|---|---|---|
| HEADDATA | ไม่มี | Initial Screen และ Select View(s) | เลขวัสดุ, IND_SECTOR, MATL_TYPE และธง view |
| CLIENTDATA | CLIENTDATAX | Basic Data, บางส่วนของ Purchasing | `MARA` |
| PLANTDATA | PLANTDATAX | Purchasing, MRP, Work Scheduling, Quality | `MARC` |
| STORAGELOCATIONDATA | STORAGELOCATIONDATAX | Storage | `MARD` |
| VALUATIONDATA | VALUATIONDATAX | Accounting, Costing | `MBEW` |
| SALESDATA | SALESDATAX | Sales | `MVKE` |
| MATERIALDESCRIPTION | ไม่มี | คำอธิบายทุกภาษา | `MAKT` |
| UNITSOFMEASURE | UNITSOFMEASUREX | Units of Measure | `MARM` ใส่ Gross Weight ที่นี่ |
| MATERIALLONGTEXT | ไม่มี | ข้อความยาวทุกชนิด | object, ID, ภาษา, บรรทัด |
| TAXCLASSIFICATIONS | ไม่มี | ภาษีใน Sales | `MLAN` |
| EXTENSIONIN | EXTENSIONINX | ฟิลด์ที่บริษัทเพิ่มเอง | ดูหัวข้อ EXTENSIONIN ด้านล่าง |
| RETURN, RETURNMESSAGES | | ข้อความตอบกลับ | RETURN คือผลรวม อีกตัวคือรายละเอียด |

### โค้ดเต็มสำหรับ RM-STEEL-001

```abap
REPORT zmm_create_rm_steel.

CONSTANTS: lc_matnr TYPE bapimathead-material VALUE 'RM-STEEL-001',
           lc_plant TYPE bapi_marc-plant      VALUE '1000'.

DATA: ls_return TYPE bapiret2,
      lt_msg    TYPE STANDARD TABLE OF bapi_matreturn2.

" 1 หัว: ธง view ที่จะสร้าง
DATA(ls_head) = VALUE bapimathead(
  material      = lc_matnr
  ind_sector    = 'M'
  matl_type     = 'ROH'
  basic_view    = 'X'
  purchase_view = 'X'
  mrp_view      = 'X'
  storage_view  = 'X'
  account_view  = 'X'
  cost_view     = 'X' ).

" 2 ระดับ client
DATA(ls_mara) = VALUE bapi_mara(
  matl_group      = 'RM01'
  base_uom        = 'KG'   base_uom_iso    = 'KGM'
  po_unit         = 'TO'   po_unit_iso     = 'TNE'
  net_weight      = 1
  unit_of_wt      = 'KG'   unit_of_wt_iso  = 'KGM' ).
DATA(ls_marax) = VALUE bapi_marax(
  matl_group      = 'X'
  base_uom        = 'X'    base_uom_iso    = 'X'
  po_unit         = 'X'    po_unit_iso     = 'X'
  net_weight      = 'X'
  unit_of_wt      = 'X'    unit_of_wt_iso  = 'X' ).

" 3 ระดับ plant: PLANT ในโครงสร้าง X ต้องเป็นรหัส plant ไม่ใช่ 'X'
DATA(ls_marc) = VALUE bapi_marc(
  plant      = lc_plant
  pur_group  = '101'
  mrp_type   = 'PD'
  mrp_ctrler = '001'
  lotsizekey = 'EX'
  round_val  = 500
  proc_type  = 'F'
  plnd_delry = 14
  gr_pr_time = 1
  sm_key     = '000'
  availcheck = '02'
  period_ind = 'M' ).
DATA(ls_marcx) = VALUE bapi_marcx(
  plant      = lc_plant
  pur_group  = 'X'
  mrp_type   = 'X'
  mrp_ctrler = 'X'
  lotsizekey = 'X'
  round_val  = 'X'
  proc_type  = 'X'
  plnd_delry = 'X'
  gr_pr_time = 'X'
  sm_key     = 'X'
  availcheck = 'X'
  period_ind = 'X' ).

" 4 storage location: สอง key ใส่ค่าจริงทั้งสองฝั่ง
DATA(ls_mard)  = VALUE bapi_mard(  plant = lc_plant stge_loc = 'RM01' stge_bin = 'A-01-03' ).
DATA(ls_mardx) = VALUE bapi_mardx( plant = lc_plant stge_loc = 'RM01' stge_bin = 'X' ).

" 5 บัญชี
DATA(ls_mbew) = VALUE bapi_mbew(
  val_area = lc_plant   val_class = '3000'
  price_ctrl = 'V'      moving_pr = '45.00'   price_unit = 1 ).
DATA(ls_mbewx) = VALUE bapi_mbewx(
  val_area = lc_plant   val_class = 'X'
  price_ctrl = 'X'      moving_pr = 'X'       price_unit = 'X' ).

" 6 คำอธิบาย หน่วย และข้อความ PO
DATA lt_makt TYPE STANDARD TABLE OF bapi_makt.
lt_makt = VALUE #(
  ( langu = 'E' langu_iso = 'EN' matl_desc = 'Steel sheet 1.2 mm' )
  ( langu = '2' langu_iso = 'TH' matl_desc = 'เหล็กแผ่น 1.2 มม.' ) ).

DATA: lt_marm  TYPE STANDARD TABLE OF bapi_marm,
      lt_marmx TYPE STANDARD TABLE OF bapi_marmx.
lt_marm = VALUE #(                     " 1 TO = 1000 KG
  ( alt_unit = 'KG' alt_unit_iso = 'KGM' numerator = 1    denominatr = 1
    gross_wt = 1 unit_of_wt = 'KG' unit_of_wt_iso = 'KGM' )
  ( alt_unit = 'TO' alt_unit_iso = 'TNE' numerator = 1000 denominatr = 1 ) ).
lt_marmx = VALUE #(
  ( alt_unit = 'KG' alt_unit_iso = 'KGM' numerator = 'X'  denominatr = 'X'
    gross_wt = 'X' unit_of_wt = 'X' unit_of_wt_iso = 'X' )
  ( alt_unit = 'TO' alt_unit_iso = 'TNE' numerator = 'X'  denominatr = 'X' ) ).

DATA lt_text TYPE STANDARD TABLE OF bapi_mltx.
lt_text = VALUE #(
  ( applobject = 'MATERIAL' text_name = lc_matnr text_id = 'BEST'
    langu = 'E' langu_iso = 'EN' format_col = '*'
    text_line = 'Cold rolled steel sheet, thickness 1.2 mm' ) ).

CALL FUNCTION 'BAPI_MATERIAL_SAVEDATA'
  EXPORTING
    headdata             = ls_head
    clientdata           = ls_mara
    clientdatax          = ls_marax
    plantdata            = ls_marc
    plantdatax           = ls_marcx
    storagelocationdata  = ls_mard
    storagelocationdatax = ls_mardx
    valuationdata        = ls_mbew
    valuationdatax       = ls_mbewx
  IMPORTING
    return               = ls_return
  TABLES
    materialdescription  = lt_makt
    unitsofmeasure       = lt_marm
    unitsofmeasurex      = lt_marmx
    materiallongtext     = lt_text
    returnmessages       = lt_msg.

IF ls_return-type = 'E' OR ls_return-type = 'A'.
  CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
  LOOP AT lt_msg ASSIGNING FIELD-SYMBOL(<ls_msg>) WHERE type CA 'EAW'.
    WRITE: / <ls_msg>-type, <ls_msg>-id, <ls_msg>-number, <ls_msg>-message,
             <ls_msg>-parameter, <ls_msg>-row, <ls_msg>-field.
  ENDLOOP.
ELSE.
  CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
    EXPORTING
      wait = 'X'.
  WRITE: / ls_return-message.
ENDIF.
```

รายละเอียดที่ต้องรู้เวลาแก้โค้ดชุดนี้

**โครงสร้าง X คือช่องติ๊กว่าจะแก้ฟิลด์ไหน** ถ้าใส่ค่าใน CLIENTDATA แต่ไม่ใส่ 'X' ใน CLIENTDATAX ระบบจะไม่ใช้ค่านั้นและไม่เตือน ในทางกลับกัน ถ้าใส่ 'X' แต่ปล่อยค่าว่าง ระบบจะล้างฟิลด์นั้น ส่วนฟิลด์ที่เป็น key เช่น PLANT, STGE_LOC, VAL_AREA และ ALT_UNIT ต้องใส่ค่าเดียวกันทั้งสองฝั่ง ถ้าไม่ตรงได้ `MM 360` "Key fields for use data &1 and checkbox structure &2 are different"

**หน่วยใส่ได้สองแบบ** BASE_UOM รับรหัสภายใน ส่วน BASE_UOM_ISO รับรหัส ISO เช่น KGM, TNE, PCE ถ้าไฟล์ต้นทางให้รหัส ISO มา จะใส่แค่ช่อง ISO ก็ได้ รหัสสองแบบจับคู่กันที่ `T006-ISOCODE` และถ้า ISO หนึ่งตัวผูกกับหลายหน่วย ต้องมีหน่วยหนึ่งที่ติ๊ก primary ใน `CUNI` ภาษาก็มีสองแบบเหมือนกัน LANGU ของไทยเป็นรหัสภายใน `2` ส่วน LANGU_ISO คือ `TH` ดูคู่กันได้ที่ `T002-LAISO`

**เลขวัสดุยาวเกิน 18 ตัว** ถ้า S/4HANA ของคุณเปิดใช้เลข 40 ตัว ช่อง MATERIAL เดิมจะไม่ถูกใช้ ระบบอ่านจากช่องแบบ MATERIAL_LONG แทน [@help-c7eddd70] เปิด BAPIMATHEAD ใน `SE11` ดูชื่อช่องของ release ที่ใช้จริงก่อนเขียน (บทที่ 3)

**ดูผลที่ RETURN และดูสาเหตุที่ RETURNMESSAGES** ถ้าสำเร็จจะได้ type S พร้อม `MM 356` "The material & has been created or extended" ถ้าไม่สำเร็จ RETURN มักบอกแค่กว้าง ๆ ให้ไล่ดูใน RETURNMESSAGES ซึ่งมีช่อง PARAMETER, ROW และ FIELD บอกว่าผิดที่พารามิเตอร์ไหน แถวไหน ฟิลด์ไหน

**ต้อง commit เอง วัสดุจึงจะถูกบันทึก** BAPI ไม่ commit ให้ ถ้าลืมเรียก BAPI_TRANSACTION_COMMIT จะได้ข้อความว่าสำเร็จแต่ไม่มีวัสดุในระบบ ตัวอย่างของ SAP ก็เรียกตัวนี้ต่อท้าย ซึ่งช่วยปล่อย lock ด้วย [@help-3363506211] ถ้าโปรแกรมต้องแก้วัสดุตัวเดิมต่อ ให้ใส่ `wait = 'X'` เพื่อรอให้บันทึกเสร็จก่อน ไม่อย่างนั้นรอบถัดไปอาจติด lock ของตัวเอง และได้ `M3 897` "The plant data of the material & is locked by the user &" โดย user ในข้อความคือชื่อของคุณเอง

**เมื่อเจอ error BAPI จะ rollback เอง** พารามิเตอร์ NO_ROLLBACK_WORK มีไว้ปิดพฤติกรรมนี้ [@ds-bapi_material_savedata] ถ้าก่อนเรียก BAPI โปรแกรมของคุณมีรายการอื่นที่ยังไม่ commit อยู่ใน LUW เดียวกัน (LUW คือชุดงานที่บันทึกหรือยกเลิกพร้อมกันทั้งชุด) รายการนั้นจะหายไปด้วย ให้ commit งานก่อนหน้าให้จบก่อนเรียก

### ให้ระบบออกเลขให้

Material Type ที่ตั้งเป็น internal numbering ต้องขอเลขก่อน แล้วใส่เลขนั้นใน HEADDATA เอกสาร SAP ระบุ BAPI_STDMATERIAL_GETINTNUMBER สำหรับงานนี้ [@help-6a14c453] ในระบบยังมี BAPI_MATERIAL_GETINTNUMBER ที่พารามิเตอร์เหมือนกัน พารามิเตอร์ REQUIRED_NUMBERS เป็นชนิด INT1 จึงขอได้ไม่เกิน 255 เลขต่อครั้ง

```abap
DATA: ls_ret1 TYPE bapireturn1,
      lt_num  TYPE STANDARD TABLE OF bapimatinr.

CALL FUNCTION 'BAPI_STDMATERIAL_GETINTNUMBER'
  EXPORTING
    material_type    = 'HAWA'
    industry_sector  = 'M'
    required_numbers = 1
  IMPORTING
    return           = ls_ret1
  TABLES
    material_number  = lt_num.

IF ls_ret1-type <> 'E' AND lt_num IS NOT INITIAL.
  DATA(lv_new_matnr) = lt_num[ 1 ]-material.
ENDIF.
```

เลขที่ขอไปแล้วคืนไม่ได้ ถ้าสร้างวัสดุไม่สำเร็จ เลขนั้นจะถูกข้ามไป ซึ่งไม่มีผลเสีย จึงไม่ต้องเขียนโปรแกรมมาไล่ใช้เลขที่ขาด

### Extend: เปิด RM-STEEL-001 ที่ plant 1100

งานนี้คือการ extend แบบเดียวกับที่ทำใน MM01 (บทที่ 5) วัสดุมีที่ plant 1000 แล้ว และต้องการใช้ที่บางนาด้วย ใช้ BAPI ตัวเดิม แต่ส่งเฉพาะข้อมูลของ plant ใหม่ ไม่ต้องส่ง CLIENTDATA คำอธิบาย และหน่วย เพราะสามอย่างนี้ใช้ร่วมกันทุก plant และมีอยู่แล้ว ส่วน storage location ของบางนามีแห่งเดียวคือ FG01

```abap
REPORT zmm_extend_rm_steel.

CONSTANTS: lc_matnr TYPE mara-matnr  VALUE 'RM-STEEL-001',
           lc_werks TYPE t001w-werks VALUE '1100',
           lc_lgort TYPE t001l-lgort VALUE 'FG01'.

DATA: ls_return TYPE bapiret2,
      lt_msg    TYPE STANDARD TABLE OF bapi_matreturn2.

" 1 อ่านค่าที่ต้องตรงกับของเดิม และ valuation area ของ plant ปลายทาง
SELECT SINGLE mbrsh, mtart FROM mara
  WHERE matnr = @lc_matnr INTO @DATA(ls_mat).
IF sy-subrc <> 0.
  WRITE / 'Material not found'.
  RETURN.
ENDIF.
SELECT SINGLE bwkey FROM t001w
  WHERE werks = @lc_werks INTO @DATA(lv_bwkey).
IF sy-subrc <> 0.
  WRITE / 'Plant not found'.
  RETURN.
ENDIF.

" 2 ธงเฉพาะ view ที่จะเพิ่ม ไม่มี basic_view
DATA(ls_head) = VALUE bapimathead(
  material      = lc_matnr
  ind_sector    = ls_mat-mbrsh
  matl_type     = ls_mat-mtart
  purchase_view = 'X'
  mrp_view      = 'X'
  storage_view  = 'X'
  account_view  = 'X'
  cost_view     = 'X' ).

" 3 ข้อมูลของ plant 1100
DATA(ls_marc) = VALUE bapi_marc(
  plant      = lc_werks  pur_group  = '101'
  mrp_type   = 'PD'      mrp_ctrler = '001'      " 001 ของ plant 1100
  lotsizekey = 'EX'      round_val  = 500
  proc_type  = 'F'       plnd_delry = 14
  gr_pr_time = 1         sm_key     = '000'
  availcheck = '02'      period_ind = 'M' ).
DATA(ls_marcx) = VALUE bapi_marcx(
  plant      = lc_werks  pur_group  = 'X'
  mrp_type   = 'X'       mrp_ctrler = 'X'
  lotsizekey = 'X'       round_val  = 'X'
  proc_type  = 'X'       plnd_delry = 'X'
  gr_pr_time = 'X'       sm_key     = 'X'
  availcheck = 'X'       period_ind = 'X' ).

DATA(ls_mard)  = VALUE bapi_mard(  plant = lc_werks stge_loc = lc_lgort ).
DATA(ls_mardx) = VALUE bapi_mardx( plant = lc_werks stge_loc = lc_lgort ).

DATA(ls_mbew) = VALUE bapi_mbew(
  val_area   = lv_bwkey  val_class  = '3000'
  price_ctrl = 'V'       moving_pr  = '45.00'  price_unit = 1 ).
DATA(ls_mbewx) = VALUE bapi_mbewx(
  val_area   = lv_bwkey  val_class  = 'X'
  price_ctrl = 'X'       moving_pr  = 'X'      price_unit = 'X' ).

CALL FUNCTION 'BAPI_MATERIAL_SAVEDATA'
  EXPORTING
    headdata             = ls_head
    plantdata            = ls_marc
    plantdatax           = ls_marcx
    storagelocationdata  = ls_mard
    storagelocationdatax = ls_mardx
    valuationdata        = ls_mbew
    valuationdatax       = ls_mbewx
  IMPORTING
    return               = ls_return
  TABLES
    returnmessages       = lt_msg.

IF ls_return-type CA 'EA'.
  CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
  LOOP AT lt_msg INTO DATA(ls_msg) WHERE type CA 'EA'.
    WRITE: / ls_msg-id, ls_msg-number, ls_msg-message.
  ENDLOOP.
ELSE.
  CALL FUNCTION 'BAPI_TRANSACTION_COMMIT' EXPORTING wait = 'X'.
  WRITE: / ls_return-message.
ENDIF.
```

ค่าที่ส่งต้องตรงกับข้อมูลที่ระบบมีอยู่ก่อนแล้ว

| ค่าที่ส่ง | ต้องตรงกับ | ข้อความของเรื่องนี้ |
|---|---|---|
| MATERIAL, IND_SECTOR, MATL_TYPE | แถวเดิมใน `MARA` สองค่าหลังเป็นของวัสดุทั้งตัว จึงต่างกันราย plant ไม่ได้ | ไม่ถึง BAPI เพราะโปรแกรมหยุดเองถ้าไม่พบวัสดุ |
| PLANT, STGE_LOC และ VAL_AREA | ค่าเดียวกันทั้งในโครงสร้างข้อมูลและโครงสร้าง X | `MM 360` |
| STGE_LOC | storage location ที่สร้างไว้ใน plant 1100 (`T001L`) | `M3 103` Storage location & does not exist in plant & |
| MRP_CTRLER | MRP controller ที่ตั้งไว้ให้ plant 1100 (`T024D`) บางนามีรหัส 001 ของตัวเอง (บทที่ 2) การมี 001 ที่ plant 1000 อย่างเดียวไม่พอ | `MM 214` The MRP controller &2 does not exist for plant &1 |
| VAL_AREA | `T001W-BWKEY` ของ plant 1100 บางบริษัทใช้รหัสที่ไม่เหมือน plant | ไม่มี เพราะโปรแกรมอ่านค่าจากตารางแทนการพิมพ์เอง |

BAPI ไม่มีพารามิเตอร์ให้ใส่ plant ต้นแบบเหมือน Copy from ใน MM01 [@ds-bapi_material_savedata] ช่องไหนที่ไม่ได้ส่งจึงไม่ถูกคัดลอกจาก plant 1000 ถ้าอยากให้เหมือนกัน โปรแกรมต้องอ่านแถวของ plant 1000 จาก `MARC` แล้วใส่เอง หรือใช้ `MM17` ซึ่งระบุ plant ต้นแบบได้ (บทที่ 13) ค่าที่ควรทบทวนทุกครั้งคือ Planned Delivery Time, Safety Stock และราคา เพราะแต่ละแห่งต่างกันได้ ถ้าบางนาจะรับเหล็กจากระยองแทนการซื้อเอง ให้ส่ง SPPROCTYPE เป็น key ที่บริษัทตั้งไว้ด้วย (บทที่ 8)

ถ้าวัสดุมีแถวของ plant 1100 อยู่แล้ว BAPI จะแก้แถวนั้นด้วยค่าที่ส่งไป และข้อความ `MM 356` ไม่ได้บอกว่าเป็นแถวใหม่หรือแถวเดิม โปรแกรม extend จำนวนมากจึงควรอ่าน `MARC` ก่อนเรียก แล้วแยกแถวที่มีอยู่แล้วออกมาให้คนดู ถ้าแถวเดิมขาดแค่บาง view เช่น `MARC-PSTAT` มีแค่ E กับ D ให้ส่งเฉพาะ view ที่ขาด หลังรันเสร็จให้เปิด `SE16N` ตรวจว่า `MARC-PSTAT` ของ plant 1100 มี E, D, L, B, G ครบ และมีแถวใน `MARD` กับ `MBEW` ของ plant 1100 (บทที่ 22)

### ลองใน SE37 ก่อนเขียนโปรแกรม

เปิด `SE37` ใส่ชื่อ BAPI กด F8 กรอกค่าลงช่องตามรูป แล้วกด F8 อีกครั้งเพื่อรัน วิธีนี้ช่วยหาว่า customizing บังคับฟิลด์อะไรบ้าง เร็วกว่าแก้โปรแกรมทีละรอบ

```sapgui
caption: SE37 ทดสอบ BAPI คลิกที่ชื่อ structure เพื่อเปิดหน้ากรอกค่า
tcode: SE37
title: "Test Function Module: Initial Screen"
menu: [Function modules, Edit, Goto, Utilities, System, Help]
apptb: [{t: Execute, n: 1}, Debugging, {t: Test data directory, n: 2}]
body:
  - rows:
      - [{l: Test for function group, v: 1001UEB, w: 12, ro: true}]
      - [{l: Function module, v: BAPI_MATERIAL_SAVEDATA, w: 30, ro: true}]
      - [{cb: true, l: Uppercase/Lowercase, n: 3}]
      - [{l: RFC target sys, v: "", w: 16, f4: true}]
  - table:
      cols: [{h: Import parameters, w: 26}, {h: Value, w: 48}]
      rows:
        - {c: [{v: HEADDATA, n: 4}, "RM-STEEL-001 M ROH X  X X  X  X X"], sel: true}
        - [CLIENTDATA, "RM01 ... KG  KGM TO  TNE"]
        - [CLIENTDATAX, "X ... X X X X"]
        - [PLANTDATA, "1000 ... 101 PD 001"]
        - [PLANTDATAX, "1000 ... X X X"]
  - table:
      cols: [{h: Tables, w: 26}, {h: Value, w: 48}]
      rows:
        - [MATERIALDESCRIPTION, {v: 2 Entries, n: 5}]
        - [RETURNMESSAGES, 0 Entries]
status: {k: S, t: ""}
notes:
  - "รันแล้วได้ข้อความกลับมา แต่วัสดุยังไม่ถูกบันทึก เพราะไม่มี commit"
  - "เรียกชุดค่าทดสอบที่เคย Save ไว้มาใช้ซ้ำ"
  - "ต้องติ๊กไว้ ไม่อย่างนั้นคำอธิบายภาษาอังกฤษจะกลายเป็นตัวพิมพ์ใหญ่ทั้งหมด"
  - "ค่าเรียงตามลำดับฟิลด์ของ structure คลิกที่ชื่อเพื่อกรอกทีละช่อง"
  - "พารามิเตอร์แบบตาราง คลิกแล้วเปิดเป็นหน้ากรอกได้หลายแถว"
```

ถ้าต้องการให้บันทึกจริงจาก `SE37` ใช้เมนู Function Module > Test > Test Sequences ใส่สองบรรทัด คือ BAPI_MATERIAL_SAVEDATA แล้วตามด้วย BAPI_TRANSACTION_COMMIT ทั้งคู่จะรันใน session เดียวกัน รันแล้วเปิด `MM03` ดูว่ามีวัสดุจริง

```sapgui
caption: ผลที่ได้เมื่อ PLANTDATAX ไม่ได้ใส่รหัส plant อ่านจากคอลัมน์ Number และ Parameter
title: "Structure Editor: Display RETURNMESSAGES from Entry 1"
menu: [Table, Edit, Goto, System, Help]
apptb: [Column, Entry, Metadata]
body:
  - table:
      cols: [{h: TYPE, w: 5}, {h: ID, w: 4}, {h: NUMBER, w: 7}, {h: MESSAGE, w: 54}]
      rows:
        - {c: [E, MM, {v: "360", n: 1}, "Key fields for use data PLANTDATA and checkbox structure PLANTDATAX are different"], sel: true}
  - group: Entry 1
    rows:
      - [{l: PARAMETER, v: PLANTDATA, w: 24, ro: true, n: 2}]
      - [{l: ROW, v: "0", w: 6, ro: true}]
      - [{l: FIELD, v: "", w: 24, ro: true}]
      - [{l: SYSTEM, v: S4DCLNT100, w: 12, ro: true}]
status: {k: S, t: ""}
notes:
  - "เปิด long text ของข้อความได้ที่ `SE91` ด้วย class MM เลข 360"
  - "พารามิเตอร์ที่ผิด ถ้าเป็นตารางให้ดู ROW ต่อ"
```

### ความผิดพลาดที่เจอประจำ

| อาการ | สาเหตุ | แก้ |
|---|---|---|
| RETURN เป็น S แต่ค่าไม่เปลี่ยน | ลืมใส่ 'X' ในโครงสร้างคู่ หรือช่องนั้นถูกตั้งเป็น display | ตรวจโครงสร้าง X แล้วดู field selection |
| `MM 361` The material does not exist in plant &1 | ช่อง TEXT_NAME ของข้อความ MRP ระบุ plant ที่วัสดุยังไม่ได้เปิด [@ds-mm-361] | extend plant ก่อน หรือแก้ TEXT_NAME |
| `MM 364` Duplicate entries for parameter &1 (เจอเมื่อเรียก BAPI_MATERIAL_SAVEREPLICA) | มีแถว key ซ้ำในตารางที่ส่ง [@ds-mm-364] | ลบแถวซ้ำแล้วเรียกใหม่ |
| `MM 366` No data was transferred in parameter &1 (SAVEREPLICA เช่นกัน) | มีแถวที่เลขวัสดุว่าง [@ds-mm-366] | ลบแถวว่างท้ายไฟล์ก่อนเรียก |
| `M3 490` Unit of measure & is not defined; check your entry | มักเพราะส่ง PC แทน ST หรือรหัสหน่วยยังไม่มีใน `T006` | แปลงด้วย CUNIT หรือใช้ช่อง ISO |
| ได้ `MM 356` ว่าสำเร็จ แต่ใน `MM03` ไม่พบวัสดุ | ไม่ได้ commit หรือ update task (ขั้นที่เขียนลงตารางจริง) ล้ม | ดู update ที่ล้มใน `SM13` แล้วแก้โปรแกรม |
| plant 1000 สำเร็จ แต่ plant 1100 ไม่สำเร็จ | เรียกคนละครั้งและ commit แยกกัน | เก็บผลราย plant แล้วโหลดซ้ำเฉพาะที่พัง |
| ช่องบังคับไม่ตรงกับที่เห็นใน MM01 | ALE และ BAPI ใช้ field selection ของ MAL1 กับ MAL2 | ตั้งค่าที่ `OMS9` หรือส่ง FLAG_ONLINE = 'X' |

แถวสุดท้ายเข้าใจยากที่สุด การตั้งว่าช่องไหนบังคับหรือห้ามแก้ (field selection) แยกตาม transaction เมื่อโอนผ่าน ALE ระบบใช้ชื่อ MAL1 ตอนสร้างและ MAL2 ตอนแก้ แทน MM01 กับ MM02 ฟิลด์ที่ตั้งเป็นรับค่าไม่ได้จะไม่ถูกโอนและมีคำเตือน [@help-8914c453] พารามิเตอร์ FLAG_ONLINE ของ BAPI มีคำอธิบายว่า "No ALE Field Selection" [@ds-bapi_material_savedata] ถ้าบริษัทล็อกช่องไว้ใน MM02 แต่ไม่ได้ล็อกใน MAL2 คนที่ upload ผ่าน BAPI จะยังแก้ช่องนั้นได้

กติการะดับอื่น เช่น ระดับ Material Type ใช้กับการโหลดเหมือนที่ใช้บนจอ [@help-8914c453] ช่องที่ตั้งบังคับไว้ที่ Material Type จึงบังคับไฟล์ที่โหลดด้วย ไม่ต้องตั้งซ้ำที่ MAL1 และไม่ควรตั้ง Reqd. Entry ที่บรรทัด MAL1 หรือ MAL2 เพราะจะบังคับวัสดุทุก Material Type ที่โหลดเข้ามา วิธีตั้งอยู่บทที่ 23

::: check โครงโปรแกรมโหลดที่ทำซ้ำได้
- หนึ่งแถวผลลัพธ์ต่อหนึ่งวัสดุหนึ่ง plant มีสถานะ เลขข้อความ และข้อความ
- commit ทีละวัสดุ ถ้าตัวหนึ่งพัง ตัวอื่นจะไม่ถูกยกเลิกไปด้วย
- รันไฟล์เดิมซ้ำได้โดยไม่เสียหาย วัสดุที่มีแล้วแค่ถูกแก้ด้วยค่าเดิม
- ถ้ารันหลาย process พร้อมกัน ให้แบ่งตามวัสดุ วัสดุตัวเดียวกันที่มีสอง plant ต้องอยู่ process เดียวกัน ไม่อย่างนั้นจะติด lock กันเอง
- เก็บ log ไว้ให้เปิดดูที่ `SLG1` ได้ อย่าใช้แค่ WRITE ออกจอ
:::

### ฟิลด์ที่บริษัทเพิ่มเอง: EXTENSIONIN

ถ้าเพิ่มฟิลด์ใน `MARA` ผ่าน append ต้อง append ฟิลด์ชื่อเดียวกันใน BAPI_TE_MARA และฟิลด์ธงใน BAPI_TE_MARAX ด้วย แล้วส่งผ่าน EXTENSIONIN ช่อง STRUCTURE ใส่ชื่อโครงสร้าง ส่วนข้อมูลจริง 960 ตัวอักษรแบ่งใส่ VALUEPART1 ถึง 4 ช่องละ 240 [@help-4cfed58d] สมมติเพิ่ม ZZORIGIN เก็บแหล่งผลิต

```abap
DATA: ls_te    TYPE bapi_te_mara,
      ls_tex   TYPE bapi_te_marax,
      lt_ext   TYPE STANDARD TABLE OF bapiparex,
      lt_extx  TYPE STANDARD TABLE OF bapiparexx.

ls_te-material  = 'RM-STEEL-001'.
ls_te-zzorigin  = 'TH'.
ls_tex-material = 'RM-STEEL-001'.
ls_tex-zzorigin = 'X'.

APPEND INITIAL LINE TO lt_ext ASSIGNING FIELD-SYMBOL(<ls_ext>).
<ls_ext>-structure  = 'BAPI_TE_MARA'.
<ls_ext>-valuepart1 = ls_te.           " ใช้ได้เมื่อทุกฟิลด์เป็นตัวอักษร
APPEND INITIAL LINE TO lt_extx ASSIGNING FIELD-SYMBOL(<ls_extx>).
<ls_extx>-structure  = 'BAPI_TE_MARAX'.
<ls_extx>-valuepart1 = ls_tex.
```

ห้ามใส่ฟิลด์ชนิด P, I หรือ F ในโครงสร้าง BAPI_TE เพราะ ABAP แบบ Unicode ไม่ยอมให้ย้ายโครงสร้างที่มีฟิลด์ตัวเลขลงช่องตัวอักษรตรง ๆ ให้ประกาศเป็น CHAR หรือ NUMC แทน ถ้าได้ `MM 358` "Customer-defined fields for structure &1 have not been transferred" ให้ดูฟิลด์ key ก่อน เลขวัสดุ (และ plant ถ้าเป็น BAPI_TE_MARC) ใน EXTENSIONIN, EXTENSIONINX และ HEADDATA ต้องมีครบและตรงกันทั้งหมด [@ds-mm-358]

### MATERIAL_MAINTAIN_DARK

ฟังก์ชันนี้รับวัสดุหลายตัวต่อครั้งผ่านตาราง AMARA_UEB, AMARC_UEB และตารางชื่อทำนองเดียวกัน เลือกได้ว่าจะเขียน change document หรือไม่ และทดสอบโดยไม่บันทึกได้ [@ds-material_maintain_dark] IDoc ขาเข้าก็เรียกฟังก์ชันนี้ [@ds-idoc_input_matmas01] แต่ตัวมันเองไม่ใช่ BAPI หลัง upgrade พารามิเตอร์อาจเปลี่ยนได้ จึงควรใช้เฉพาะเมื่อต้องการความเร็วจริง ๆ และมีคนดูแลโค้ด ถ้าแค่ต้องการหลายวัสดุต่อครั้ง ให้ดู BAPI_MATERIAL_SAVEREPLICA ก่อน

::: warn ห้าม UPDATE หรือ INSERT ตาราง material master เอง
คำสั่ง `UPDATE mara SET ...` ข้ามทุกขั้นที่ MM02 ทำให้ ได้แก่

- การตรวจค่าและ lock
- สถานะ view ใน `MARA-PSTAT` และ `MARC-PSTAT`
- planning file entry ที่บอก MRP ว่าวัสดุนี้ต้องวางแผนใหม่
- change document ที่บอกว่าใครแก้อะไรเมื่อไร
- change pointer ที่บอกระบบส่งข้อมูลว่าวัสดุนี้เปลี่ยนแล้ว

ค่าในตารางจึงเปลี่ยน แต่ MRP ไม่วางแผนใหม่ ระบบปลายทางไม่ได้รับ และผู้สอบบัญชีหาไม่เจอว่าใครแก้ ส่วนใน S/4HANA ตัวเลขสต็อกและราคาบางช่องไม่ได้อ่านจากตารางเดิมแล้ว แก้ไปก็ไม่มีผล ถ้าข้อมูลเสียหายจนต้องแก้ตารางโดยตรง ให้เปิด case กับ SAP
:::

## โพสต์สต็อกด้วย BAPI_GOODSMVT_CREATE

BAPI_MATERIAL_SAVEDATA สร้างได้แค่ข้อมูลของวัสดุ วัสดุใหม่จึงมียอดเป็นศูนย์ การตั้งยอดยกมาและการรับจ่ายจากโปรแกรมต้องโพสต์เป็น material document ผ่าน BAPI_GOODSMVT_CREATE เรียกหนึ่งครั้งได้หนึ่งเอกสาร และหนึ่งเอกสารมีหลายรายการได้ [@help-3362167803] ช่องที่ส่งเป็นชุดเดียวกับที่กรอกใน `MIGO` (บทที่ 17) แต่ต้องบอกเพิ่มสองรหัส คือ GM_CODE ซึ่งบอกว่าเป็นงานประเภทไหน และ MVT_IND (movement indicator) ในแต่ละรายการ ซึ่งบอกว่าอ้างเอกสารชนิดไหน

| GM_CODE | งาน | Movement type ตัวอย่าง | MVT_IND |
|---|---|---|---|
| 01 | รับของตาม PO | 101 | B |
| 02 | รับของจากใบสั่งผลิต | 101 | F |
| 03 | เบิกของ | 201, 261 | เว้นว่าง |
| 04 | โอนของ | 301, 311 | เว้นว่าง |
| 05 | รับของโดยไม่อ้าง PO หรือใบสั่งผลิต | 501, 561 | เว้นว่าง |
| 06 | กลับรายการ | ดูท้ายหัวข้อ | เว้นว่าง |
| 07 | ปรับยอดวัตถุดิบของงานจ้างทำหลังรับของแล้ว | 121 | O ที่รายการหลัก |

รหัสชุดนี้เก็บอยู่ในตาราง `T158G` [@help-3362167803; @ds-t158g] ตัวอย่างต่อไปนี้ตั้งยอดยกมาของ RM-STEEL-001 จำนวน 1,000 KG ที่ RM01 ด้วย movement type 561 [@help-0964bd53] ก่อนรันต้องมี Accounting view และราคาของ plant 1000 แล้ว และวันที่ใน PSTNG_DATE ต้องอยู่ในงวดที่เปิดอยู่ (บทที่ 15)

```abap
DATA: lt_item    TYPE STANDARD TABLE OF bapi2017_gm_item_create,
      lt_ret     TYPE STANDARD TABLE OF bapiret2,
      ls_headret TYPE bapi2017_gm_head_ret.

DATA(ls_gmhead) = VALUE bapi2017_gm_head_01(
  pstng_date = '20261125'
  doc_date   = '20261125'
  ref_doc_no = 'OPENING-STOCK' ).

lt_item = VALUE #( ( material  = 'RM-STEEL-001'   " รูปแบบภายใน
                     plant     = '1000'
                     stge_loc  = 'RM01'
                     move_type = '561'
                     entry_qnt = 1000
                     entry_uom = 'KG' ) ).

CALL FUNCTION 'BAPI_GOODSMVT_CREATE'
  EXPORTING
    goodsmvt_header  = ls_gmhead
    goodsmvt_code    = VALUE bapi2017_gm_code( gm_code = '05' )
  IMPORTING
    goodsmvt_headret = ls_headret
  TABLES
    goodsmvt_item    = lt_item
    return           = lt_ret.

IF lt_ret IS INITIAL.
  CALL FUNCTION 'BAPI_TRANSACTION_COMMIT' EXPORTING wait = 'X'.
  WRITE: / ls_headret-mat_doc, ls_headret-doc_year.
ELSE.
  CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
  LOOP AT lt_ret INTO DATA(ls_ret).
    WRITE: / ls_ret-type, ls_ret-id, ls_ret-number, ls_ret-message.
  ENDLOOP.
ENDIF.
```

ถ้าสำเร็จจะได้เลขเอกสาร เช่น 4900000102 ปี 2026 และ `MB51` แสดงรายการ 561 วันที่ 25.11.2026 เหมือนในบทที่ 14 มูลค่าคือ 1,000 × 45.00 = 45,000.00 บาท เพราะเมื่อไม่ส่งมูลค่า ระบบคิดจากราคาบนวัสดุ ถ้าต้องใช้มูลค่าจากระบบเก่า ให้ส่งช่อง AMOUNT_LC ในรายการด้วย [@ds-gm_item_create] วัสดุที่เป็นราคา V จะได้ราคาเฉลี่ยใหม่ตามมูลค่าที่ส่ง ส่วนวัสดุราคา S ยังเข้าสต็อกตาม standard price และส่วนต่างลงบัญชีผลต่างราคา [@help-476cf31f]

เรื่องที่ต้องรู้ก่อนใช้จริง [@help-3362167803]

- ต้องส่ง Posting Date ทุกครั้ง และเลขวัสดุต้องเป็นรูปแบบภายใน เลขที่เป็นตัวเลขล้วนจึงต้องเติมศูนย์ข้างหน้า ส่วนเลข batch ต้องเป็นตัวพิมพ์ใหญ่
- BAPI ตัวนี้ไม่ commit ให้ ถ้า RETURN ว่างให้เรียก BAPI_TRANSACTION_COMMIT ถ้ามีข้อความให้ rollback เอกสารหนึ่งใบผ่านทั้งใบหรือไม่ผ่านทั้งใบ
- ใส่ TESTRUN = 'X' เพื่อทดสอบโดยไม่บันทึก
- ถ้าโพสต์วัสดุตัวเดียวกันหลายใบต่อกันในโปรแกรมเดียว เช่น รับแล้วโอนทันที อาจได้ `M7 021` "Deficit of & & & &" ทั้งที่ของพอ เพราะการเรียกครั้งหลังอ่านยอดเก่าที่ค้างในหน่วยความจำ เอกสาร SAP ให้รวม BAPI กับ commit ไว้ใน function module เดียว ตั้ง function module นั้นเป็น Remote-Enabled Module ใน `SE37` เรียกแบบ DESTINATION 'NONE' แล้วเรียก RFC_CONNECTION_CLOSE ปิดทุกครั้งก่อนโพสต์ใบถัดไป ถ้าไม่ปิด รอบต่อไปจะยังอ่านยอดเก่าเหมือนเดิม

เมื่อต้องยกเลิกทั้งใบ ใช้ BAPI_GOODSMVT_CANCEL โดยส่งเลขเอกสารกับปี แล้วระบบสร้างเอกสารกลับรายการให้

```abap
DATA ls_reversal TYPE bapi2017_gm_head_ret.

CLEAR lt_ret.
CALL FUNCTION 'BAPI_GOODSMVT_CANCEL'
  EXPORTING
    materialdocument    = ls_headret-mat_doc      " ใบที่จะยกเลิก
    matdocumentyear     = ls_headret-doc_year
    goodsmvt_pstng_date = ls_gmhead-pstng_date
  IMPORTING
    goodsmvt_headret    = ls_reversal             " เลขของเอกสารกลับรายการ
  TABLES
    return              = lt_ret.

IF lt_ret IS INITIAL.
  CALL FUNCTION 'BAPI_TRANSACTION_COMMIT' EXPORTING wait = 'X'.
ELSE.
  CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
ENDIF.
```

ถ้าจะยกเลิกแค่บางรายการ ให้ส่งเลขรายการในตาราง GOODSMVT_MATDOCITEM [@ds-bapi_goodsmvt_cancel] BAPI ตัวนี้แก้จำนวนไม่ได้ ถ้าจะกลับแค่บางส่วนของจำนวนให้ใช้ BAPI_GOODSMVT_CREATE [@help-3362168119] ถ้าไม่มีเลขเอกสารเดิม ให้เรียก BAPI_GOODSMVT_CREATE ด้วย GM_CODE 06 พร้อมใส่ XSTOB = 'X' ในรายการ แล้วระบบแปลง movement type เป็นตัวกลับรายการเอง เช่น 561 เป็น 562 [@help-3362167803]

::: s4 โพสต์สต็อกใน S/4HANA
- BAPI ทั้งสองตัวยังใช้ได้ในโปรแกรม classic แต่ SAP ไม่ release ให้ ABAP Cloud และชี้ไปที่ business object I_MATERIALDOCUMENTTP แทน [@rel-bapi_goodsmvt_create]
- ถ้าโหลดยอดยกมาด้วย Migration Cockpit ให้ใช้ object Material inventory balance ซึ่งโพสต์ด้วย GM_CODE 05 และ movement type 561 เหมือนตัวอย่างข้างบน [@help-476cf31f] ถ้าดึงตรงจากระบบ SAP เดิม object ชื่อ MM - Material inventory balance และเรียก BAPI_GOODSMVT_CREATE ตัวเดียวกัน [@help-c1af02cd]
:::

## แทรกกฎของบริษัท

### จุดที่ SAP เปิดให้เขียนโค้ดเพิ่ม

| ต้องการ | ใช้ | จุดที่เขียนโค้ด |
|---|---|---|
| ตรวจค่า หรือเติมค่าใน `MARA` ตอนบันทึก | enhancement MGA00001 | EXIT_SAPLMGMU_001 |
| ตรวจค่า แบบ BAdI | BADI_MATERIAL_CHECK | method CHECK_DATA |
| เติมค่าเริ่มต้นตอนสร้าง | BADI_MATERIAL_REF | method CREATE_MATERIAL |
| กำหนดเลขวัสดุเอง | MGA00002 | EXIT_SAPLMG02_001 (internal), EXIT_SAPLMG02_002 (external) |
| เปลี่ยนรูปแบบเลขที่แสดง | MGA00003 | ขารับค่า EXIT_SAPLOMCV_001, 002 ขาแสดงผล EXIT_SAPLOMCV_901, 902 |
| เติมหรืออ่าน segment ของ IDoc | MGV00001 | EXIT_SAPLMV01_002 (ออก), EXIT_SAPLMV02_002 (เข้า) |
| ส่งข้อมูลต่อหลังบันทึก แต่แก้ข้อมูลไม่ได้ | BTE 00001250 | คัดลอกจาก SAMPLE_INTERFACE_00001250 |

รายการ customer exit กับ BTE มาจากคู่มือ Product Master [@help-9414c453; @help-5914c453] ส่วน BAdI ดูจาก repository และหน้า support ของ SAP [@ds-if_ex_badi_material_check; @help-3363506615] เปิดดู exit ด้วย `SMOD` สร้าง project และ activate ด้วย `CMOD` ส่วน BAdI ใช้ `SE18` กับ `SE19`

เอกสารของ MGA00001 ใช้คำว่า "limited changes" เพราะ exit ตัวนี้คืนค่าได้เฉพาะ CMARA กับคำอธิบาย ส่วนข้อมูล plant, ราคา และ sales ส่งเข้ามาให้อ่านอย่างเดียว ถ้าต้องการเติมค่าใน `MARC` ตอนสร้าง ให้ใช้ BADI_MATERIAL_REF แทน

### ตัวอย่าง: กฎคำอธิบาย 40 ตัวอักษร

สมมติทีมดูแลข้อมูลตกลงกันว่าคำอธิบายอังกฤษต้องมีเสมอ ยาวอย่างน้อย 10 ตัว ห้ามมีช่องว่างซ้อน และห้ามยาวเต็ม 40 ตัวพอดี เพราะมักเป็นข้อความที่ถูกตัดท้ายมาจาก Excel กฎนี้ใช้กับวัสดุสร้างใหม่ของสามประเภทหลัก

```abap
METHOD if_ex_badi_material_check~check_data.

  " ตรวจเฉพาะตอนสร้าง วัสดุเก่าที่ผิดกฎจะได้ยังแก้เรื่องอื่นได้
  CHECK wstat-aktyp = 'H'.

  " extend ด้วย MM01 ก็เป็น H จึงข้ามวัสดุที่มีใน database แล้ว
  SELECT SINGLE matnr FROM mara
    WHERE matnr = @wmara-matnr
    INTO @DATA(lv_exists).
  CHECK sy-subrc <> 0.

  CHECK wmara-mtart = 'ROH' OR wmara-mtart = 'HALB' OR wmara-mtart = 'FERT'.

  READ TABLE stext ASSIGNING FIELD-SYMBOL(<ls_en>) WITH KEY spras = 'E'.
  IF sy-subrc <> 0.
    MESSAGE e001(zmm) RAISING application_error.   " ต้องมีคำอธิบายอังกฤษ
  ENDIF.

  DATA(lv_len) = strlen( <ls_en>-maktx ).
  IF lv_len < 10.
    MESSAGE e002(zmm) RAISING application_error.   " สั้นเกินไป
  ELSEIF lv_len = 40.
    MESSAGE e003(zmm) RAISING application_error.   " น่าจะถูกตัดท้าย
  ENDIF.

  IF condense( <ls_en>-maktx ) <> <ls_en>-maktx.
    MESSAGE e004(zmm) RAISING application_error.   " มีช่องว่างซ้อน
  ENDIF.

ENDMETHOD.
```

รูปแบบ `MESSAGE ... RAISING application_error` เป็นแบบเดียวกับตัวอย่างในเอกสาร SAP [@help-117a8059] message class ZMM เป็นของบริษัท ต้องสร้างเองใน `SE91`

ข้อควรระวังของโค้ดใน exit

- WSTAT-AKTYP บอกว่าเป็นงานชนิดไหน ปกติ H คือสร้าง V คือแก้ และการ extend ด้วย MM01 ก็นับเป็น H ค่าพวกนี้ไม่มีคำอธิบายใน domain ให้วาง breakpoint ดูค่าจริงของแต่ละทางเข้าก่อนใช้เป็นเงื่อนไข
- จุดนี้ถูกเรียกจาก MM01, MM02, BAPI และงานเบื้องหลังด้วย ห้ามเปิด popup หรือเขียนออกจอ
- ห้ามใช้ COMMIT WORK เพราะจะตัดชุดงาน (LUW) ของ SAP กลางคัน ข้อมูลอาจถูกบันทึกไม่ครบ
- ถ้าโหลดวัสดุหมื่นตัว method นี้ถูกเรียกหมื่นครั้ง จึงควรอ่านตาราง config ของคุณเข้า memory ครั้งเดียว
- ถ้ากฎสำคัญ ให้ตั้งเป็น error ตั้งแต่แรก เพราะ warning ในงาน batch ไม่มีใครเห็น

### เพิ่มฟิลด์ของบริษัทใน material master

SAP อธิบายวิธีเพิ่มฟิลด์ในตารางเดิมไว้ใน SAP Note 44410 [@help-7914c453] งานจริงมีเจ็ดขั้น และขั้นที่ลืมกันบ่อยคือสามขั้นท้าย

1. Append structure บน `MARA` หรือ `MARC` ใน `SE11` ชื่อฟิลด์ขึ้นต้น ZZ
2. Subscreen ใน function group ที่คัดลอกจาก SAPLMGD1 แล้วแทนใน screen sequence ที่ `OMT3B`
3. ลงทะเบียนฟิลด์ที่ `OMSR` ซึ่งเขียนลง `T130F-FNAME` ผูกกับ field selection group (`T130F-FGRUP`) และ maintenance status (`T130F-PSTAT`) ถ้าไม่มีแถวนี้ field selection จะคุมช่องไม่ได้ และค่าที่ส่งผ่าน BAPI หรือ IDoc อาจไม่ถูกรับ ให้ทดสอบทั้งทางจอและทาง BAPI
4. ติ๊ก change document ใน data element ไม่อย่างนั้นไม่มีประวัติการแก้
5. Append ใน BAPI_TE_MARA และ BAPI_TE_MARAX ให้โหลดผ่าน BAPI ได้
6. Segment ใหม่ของ IDoc กับโค้ดใน MGV00001 ถ้าต้องส่งข้ามระบบ [@help-8c14c453]
7. เพิ่มฟิลด์ใน `BD52` ถ้าการแก้ฟิลด์นี้ต้องทำให้เกิด change pointer

::: s4 เพิ่มฟิลด์ใน S/4HANA
ผู้ใช้ที่เป็น key user เพิ่มฟิลด์ผ่านแอป Custom Fields ได้ โดยเลือก business context เช่น PRODUCT สำหรับ basic data และ PRODUCT_PLANT สำหรับข้อมูล plant [@help-ecb59556] ฟิลด์จะแสดงในแอป Manage Product Master Data ถ้าต้องให้เห็นใน MM01 บน SAP GUI ด้วย ให้ทดสอบกับ release ของคุณก่อนตัดสินใจ อย่าทำทั้งสองวิธีกับฟิลด์เดียวกัน
:::

## เลือกวิธีโหลดให้ถูกงาน

ก่อนเลือกเครื่องมือ ให้ตอบสามข้อนี้ก่อน มีวัสดุกี่ตัว ทำครั้งเดียวหรือทำประจำ และข้อมูลต้นทางมาจากไหน แล้วไล่ตามแผนภาพ

```flow
caption: เลือกวิธีจากจำนวน ความถี่ และต้นทาง
nodes:
  - {id: st, at: [1, 0], t: "มีวัสดุต้องสร้างหรือแก้", s: "มีไฟล์หรือรายการแล้ว", k: start}
  - {id: q1, at: [1, 1], t: "เกิน 20 ตัว?", k: dec}
  - {id: man, at: [0, 1], t: "MM01 / MM02", s: "ทำด้วยมือ ใช้ Copy from", k: sap}
  - {id: q2, at: [1, 2], t: "ทำครั้งเดียว?", k: dec}
  - {id: q3, at: [2, 2], t: "มีเลขวัสดุแล้ว?", k: dec}
  - {id: mass, at: [3, 2], t: "MM17 / MASS", s: "แก้ค่าเดียวกัน หรือเปิด plant เพิ่ม", k: sap}
  - {id: mig, at: [2, 3], t: "Migration Cockpit", s: "ECC ใช้ LSMW หรือ BAPI", k: sap}
  - {id: q4, at: [1, 3], t: "ต้นทางเป็น SAP?", k: dec}
  - {id: idoc, at: [0, 3], t: "ALE / IDoc MATMAS", s: "BD10 และ BD21", k: ext}
  - {id: api, at: [1, 4], t: "Product API หรือ BAPI", s: "มี log และคนดูแล", k: ext}
edges:
  - [st, q1, ""]
  - [q1, man, ไม่]
  - [q1, q2, เกิน]
  - [q2, q3, ใช่]
  - [q3, mass, มีแล้ว]
  - [q3, mig, ยังไม่มี]
  - [q2, q4, ทำประจำ]
  - [q4, idoc, ใช่]
  - [q4, api, ไม่]
```

ตัวเลข 20 ตัวมาจากประสบการณ์ ไม่ใช่กฎของ SAP ถ้ามากกว่านี้ การพิมพ์มือมักผิดจนต้องเสียเวลาแก้มากกว่าเวลาเตรียมไฟล์

| วิธี | เหมาะกับ | จุดอ่อน | ECC และ 1605 | S/4HANA |
|---|---|---|---|---|
| `MM17`, `MASS` | แก้ค่าเดียวกันหลายร้อยตัว หรือเปิด plant ใหม่ให้วัสดุเดิม (บทที่ 13) | ค่าต่างกันรายตัวต้องพิมพ์เองทีละแถว | ใช้ได้ | ใช้ได้ |
| `LSMW` | โหลดครั้งเดียวจากไฟล์ | ถ้าอัดหน้าจอไว้ (recording) จะใช้ไม่ได้เมื่อจอเปลี่ยน | ใช้ได้ | ไม่แนะนำ |
| Migration Cockpit | โหลดข้อมูลตั้งต้นของระบบใหม่ | ทำได้เฉพาะตาม template ที่มี | ไม่มี | วิธีหลัก |
| โปรแกรมที่เรียก BAPI | งานที่มีกฎเฉพาะของบริษัท หรือต้องทำซ้ำบ่อย | ต้องมีคนดูแลโค้ด | ใช้ได้ | ใช้ได้ |
| RMDATIND (direct input) | โหลดเริ่มต้นจำนวนมาก | รูปแบบไฟล์ตายตัว แก้ยาก | ใช้ได้ | ตรวจตาม release |
| IDoc MATMAS | ส่งต่อเนื่องระหว่างระบบ | ต้องตั้ง ALE และเฝ้าสถานะ | ใช้ได้ | ใช้ได้ |
| Product API | ระบบภายนอกที่คุย OData | รวมหลายคำขอด้วย `$batch` ได้ แต่งานล้านตัวยังช้ากว่าทางอื่น | ไม่มี | ใช้ได้ |

ถ้างานคือเปิด plant หรือ sales org. ใหม่ให้วัสดุเดิมหลายร้อยตัว ให้เลือกตามที่มาของค่า ถ้าค่าเกือบทั้งหมดเหมือน plant เดิม ใช้ `MM17` ซึ่งคัดลอกจาก plant ต้นแบบให้ (บทที่ 13) ถ้าค่าต่างกันรายตัวและอยู่ในไฟล์ ใช้โปรแกรม BAPI แบบในหัวข้อ Extend ข้างบน หรือใช้ Migration Cockpit ถ้าอยู่บน S/4HANA (ไม่รวม 1605)

หน้า support ของ SAP เองก็ให้สามทางสำหรับแก้จำนวนมากบน SAP GUI คือ MM17, BAPI_MATERIAL_SAVEDATA และ RMDATIND [@help-3363506518]

### MASS: เลือกฟิลด์เท่าที่จะแก้

ขั้นตอนของ `MM17` อยู่บทที่ 13 `MASS` ใช้จอเดียวกัน แต่มีจอถาม object type ก่อนหนึ่งจอ ใส่ BUS1001 สำหรับ material master แล้วกด Execute ถ้ารู้อยู่แล้วว่าจะแก้ช่องไหน ไปที่แท็บ Fields แล้วเลือกตั้งแต่จอนี้ ตารางผลจะมีแค่ช่องที่เลือก จึงไม่เผลอแก้ช่องอื่น

```sapgui
caption: MASS แท็บ Fields เลือกเฉพาะช่องที่จะแก้ก่อนกด Execute
tcode: MASS
title: "Mass Maintenance: Industry Material Master"
menu: [Mass Maintenance, Edit, Goto, System, Help]
apptb: [{t: Execute, n: 3}, Get Variant]
tabs: [Tables, Fields]
active: 1
body:
  - rows:
      - [{l: Object Type, v: BUS1001, w: 10, ro: true, d: Material (industry), n: 1}]
      - [{l: Variant Name, v: Z-LEADTIME-1000, w: 18, f4: true}]
  - table:
      cols: [{h: Short Description, w: 34}, {h: Table Name, w: 11}, {h: Field Name, w: 11}]
      rows:
        - [MRP Controller, MARC, DISPO]
        - [Safety Stock, MARC, EISBE]
        - {c: [{v: Planned Delivery Time in Days, n: 2}, MARC, PLIFZ], sel: true}
        - {c: [GR Processing Time in Days, MARC, WEBAZ], sel: true}
        - [Purchasing Group, MARC, EKGRP]
status: {k: S, t: ""}
notes:
  - "BUS1001 คือ object ของ material master ระบบตรวจสิทธิ์ด้วย B_MASSMAIN ตาม object type นี้"
  - "เลือกสองช่อง คือ `MARC-PLIFZ` และ `MARC-WEBAZ` หน้าผลลัพธ์จะมีแค่สองคอลัมน์ให้แก้"
  - "จอต่อไปให้กรองวัสดุ plant และ MRP controller"
```

ถ้าค่าใหม่ต่างกันรายตัว เช่น lead time ของผู้ขายแต่ละราย ใช้ MASS แล้วต้องพิมพ์ทีละแถว ให้เขียนโปรแกรม BAPI ที่อ่านไฟล์แทน

::: s4 LSMW และ LTMC ใน S/4HANA
`LSMW` ยังมี T-code ให้เรียก แต่ SAP เขียนไว้ว่าไม่แนะนำ และลูกค้ารับผิดชอบเอง รายละเอียดอยู่ใน SAP Note 2287723 [@help-07d1bb36] ตัวเครื่องมือออกแบบมาสำหรับการโอนครั้งเดียว ใช้โอนเป็นรอบได้จำกัด และไม่มีหน้าจอเฝ้างานที่รันประจำ [@help-4dafeb6a]

`LTMC` คือ Migration Cockpit รุ่นเก่า ใน release ปัจจุบันใช้โอนข้อมูลไม่ได้แล้ว เหลือไว้ดูโครงการเก่า ตัวที่มาแทนคือแอป Fiori "Migrate Your Data - Migration Cockpit" [@help-8f97f0b4] โหลดได้จาก staging table หรือดึงตรงจากระบบ SAP บางรุ่น และจำลองผลก่อนโหลดจริงได้ [@help-2f0dbe41] ฟิลด์ที่บริษัทเพิ่มเองให้ผูกผ่าน Migration Object Modeler `LTMOM` [@help-93f7d86b]

การเปิด plant, sales org. หรือ storage location เพิ่มให้วัสดุที่มีอยู่แล้ว ใช้ object Product - extend existing record by new org levels object นี้เพิ่มได้เฉพาะระดับที่ยังไม่มี ถ้า plant นั้นเปิดไว้แล้วจะใช้แก้ค่าหรือเติมช่องที่ขาดไม่ได้ และไม่รับข้อความยาว ถ้าต้องโหลดวัสดุตัวเดิมอีกรอบในโครงการเดียวกัน ให้เปลี่ยนเลขในช่อง Run ID [@help-9c62e3f7]

วัสดุที่โหลดด้วย Migration Cockpit จะเห็นใน change document เป็น MM02 (MIG) [@help-4715c453] จึงแยกได้ว่าค่าไหนโหลดมาตั้งแต่วันขึ้นระบบ
:::

::: s4 S/4HANA: Product API
ระบบภายนอกควรคุยผ่าน OData API_PRODUCT_SRV ซึ่ง entity หลักคือ A_Product และรวมหลายคำขอใน `$batch` เดียวได้ [@help-7a2ad47f] หรือ API_PRODUCT ที่เป็น OData V4 [@help-2affdfde] ตัว V4 ต้องส่ง ETag กลับมาใน If-Match ตอนแก้ ถ้ามีคนอื่นแก้ไปก่อน คำขอจะถูกปฏิเสธแทนที่จะเขียนทับ ใน change document รายการเหล่านี้ขึ้นเป็น MM01 (ODATAV2), MM02 (ODATAV4) และพวกเดียวกัน [@help-4715c453]

BAPI_MATERIAL_SAVEDATA ยังทำงานใน S/4HANA แต่ SAP ไม่ release ให้โค้ดแบบ ABAP Cloud ตัวที่ชี้ให้ใช้แทนคือ business object I_PRODUCTTP_2 ซึ่งเรียกด้วย EML [@rel-bapi_material_savedata] โปรแกรม classic เดิมไม่ต้องรีบเปลี่ยน แต่ถ้าเขียนโปรแกรมใหม่บน S/4HANA ควรเลือกทางนี้ตั้งแต่ต้น
:::

## ส่งวัสดุข้ามระบบด้วย IDoc MATMAS

บริษัทที่มีหลายระบบมักสร้างวัสดุที่ระบบกลาง แล้วส่งไประบบปลายทางผ่าน ALE ซึ่งเป็นช่องทางส่งข้อมูลระหว่างระบบ SAP ข้อมูลหนึ่งชุดที่ส่งเรียกว่า IDoc และ message type ของวัสดุคือ MATMAS

การส่งมีสองแบบ แบบแรกส่งทั้งก้อนด้วยมือผ่าน `BD10` ใช้ตอนเริ่มต้น แบบที่สองส่งเฉพาะวัสดุที่เปลี่ยนตามรอบผ่าน `BD21` โดยดูจาก change pointer คือรายการที่ระบบจดไว้ว่าวัสดุไหนถูกแก้

```flow
caption: ทางเดินของ MATMAS จากการกด Save จนถึงระบบปลายทาง
nodes:
  - {id: sv, at: [0, 0], t: "Save ใน MM01/MM02", s: "ระบบต้นทาง", k: sap}
  - {id: cd, at: [1, 0], t: "Change document", s: "CDHDR, CDPOS", k: doc}
  - {id: cp, at: [2, 0], t: "Change pointer", s: "BDCP2", k: table}
  - {id: bd21, at: [3, 0], t: "BD21 / RBDMIDOC", s: "job ตามรอบ", k: sap}
  - {id: bd10, at: [3, 2], t: "BD10", s: "ส่งด้วยมือทั้งก้อน", k: sap}
  - {id: mi, at: [3, 1], t: "Master IDoc", s: "MATMAS", k: doc}
  - {id: dm, at: [2, 2], t: "Distribution model", s: "BD64 ใครรับอะไร", k: proc}
  - {id: ci, at: [2, 1], t: "Communication IDoc", s: "หนึ่งใบต่อหนึ่งปลายทาง", k: doc}
  - {id: inb, at: [1, 1], t: "ขาเข้าที่ปลายทาง", s: "สร้างหรือแก้วัสดุ", k: ext}
  - {id: ok, at: [0, 1], t: "วัสดุถูกบันทึก", s: "status 53", k: proc}
  - {id: er, at: [1, 2], t: "status 51", s: "แก้แล้วส่งซ้ำ BD87", k: warn}
edges:
  - [sv, cd, ""]
  - [cd, cp, BD50 BD52]
  - [cp, bd21, ""]
  - [bd21, mi, สร้าง]
  - [bd10, mi, สร้าง]
  - [mi, ci, ""]
  - [dm, ci, กรอง]
  - [ci, inb, tRFC]
  - [inb, ok, ผ่าน]
  - [inb, er, ไม่ผ่าน]
```

ตั้งค่าครั้งแรกตามลำดับนี้

1. `BD61` เปิด change pointer ทั้งระบบ แล้ว `BD50` เปิดเฉพาะ message type MATMAS [@help-bdf1b8a5]
2. `BD52` กำหนดว่าฟิลด์ไหนเปลี่ยนแล้วต้องส่ง ถ้าตัดฟิลด์ที่ปลายทางไม่ใช้ออก จำนวน IDoc จะลดลงมาก
3. `BD64` ระบุว่าส่ง MATMAS จากระบบไหนไปไหน และตั้งตัวกรอง เช่น เฉพาะ plant 1100 ถ้ากรอง segment แม่ออก (segment คือข้อมูลหนึ่งกลุ่มใน IDoc) segment ลูกจะหายตามไปด้วย [@help-8f14c453]
4. `WE20` ตั้ง partner profile ทั้งสองฝั่ง เพื่อบอกว่ารับส่ง message type นี้กับระบบไหน ด้วยโปรแกรมอะไร
5. ตั้ง job ของ RBDMIDOC ใส่ message type MATMAS ให้รันเป็นรอบ [@help-b0e6f732] และตั้ง `BD22` ลบ pointer เก่าทุกสัปดาห์ ไม่อย่างนั้นตาราง BDCP2 จะโตขึ้นเรื่อย ๆ

```sapgui
caption: BD10 ส่ง RM-STEEL-001 ไปปลายทางเดียว
tcode: BD10
title: Send Material
menu: [Program, Edit, Goto, System, Help]
apptb: [{t: Execute, n: 5}, Get Variant]
body:
  - rows:
      - [{l: Material, v: RM-STEEL-001, w: 18, f4: true, n: 1}, {l: to, v: "", w: 18, f4: true, short: true}]
      - [{l: Class, v: "", w: 18, f4: true}, {l: to, v: "", w: 18, f4: true, short: true}]
      - [{l: Message Type (Standard), v: MATMAS, w: 14, f4: true, n: 2}]
      - [{l: Logical System, v: S4DCLNT200, w: 12, f4: true, n: 3}]
      - [{cb: true, l: Send material in full, n: 4}]
  - group: Parallel Processing
    rows:
      - [{l: Server Group, v: "", w: 20, f4: true}]
      - [{l: Number of Materials per Process, v: "20", w: 6, short: true}]
status: {k: S, t: ""}
notes:
  - "ใส่หลายค่าได้จากปุ่มลูกศรท้ายช่อง อย่าปล่อยว่าง เพราะระบบจะส่งทุกวัสดุ"
  - "ใช้ message type ย่อที่สร้างจาก `BD53` ได้ ถ้าปลายทางต้องการแค่บางฟิลด์"
  - "ตอนทดสอบให้ระบุปลายทางเดียว ถ้าเว้นว่างจะส่งทุกปลายทางใน distribution model"
  - "ติ๊กเพื่อส่งข้อมูลทุก segment ไม่ใช่เฉพาะที่เปลี่ยน"
  - "รันเสร็จ ระบบแจ้งจำนวน master IDoc และ communication IDoc ที่สร้าง ทั้งสองตัวต้องไม่เป็นศูนย์"
```

ถ้าได้ master IDoc แต่ communication IDoc เป็นศูนย์ แปลว่า `BD64` ไม่มีเส้นทางให้ message type นี้ หรือตัวกรองตัดออกหมด ให้แก้ที่ `BD64` ไม่ต้องแก้วัสดุ

ฝั่งปลายทางตรวจข้อมูลเหมือนกรอกบนจอ รวมถึงช่องบังคับ [@help-8614c453] วัสดุที่บันทึกผ่านในระบบต้นทางจึงอาจติดที่ปลายทาง เช่น ปลายทางไม่มี Purchasing Group 101 หรือบังคับช่องต่างกัน ถ้ามี error วัสดุตัวนั้นจะไม่ถูกบันทึกเลย ให้อ่านข้อความจาก application log แก้สาเหตุ แล้วส่งซ้ำ [@help-5c14c453]

ความหมายของ status ที่เจอบ่อย [@help-5f1d9c22]

| เห็นใน `WE02` | แปลว่า | ทำต่อ |
|---|---|---|
| status 03 ฝั่งส่ง | ส่งให้ port แล้ว ยังไม่ได้แปลว่าปลายทางบันทึกสำเร็จ | ดูฝั่งรับ |
| status 64 ฝั่งรับ | รอประมวลผล | ตรวจ job RBDAPP01 |
| status 51 ฝั่งรับ | โปรแกรมปลายทางปฏิเสธ | อ่านข้อความ แก้ customizing หรือข้อมูล แล้วส่งซ้ำที่ `BD87` |
| status 53 ฝั่งรับ | บันทึกแล้ว | ตรวจใน `MM03` |

MATMAS ส่งเฉพาะตัววัสดุ ข้อมูลอื่นต้องส่งแยกหลังจากวัสดุไปถึงแล้ว คือ classification ใช้ CLFMAS, info record ใช้ INFREC และ source list ใช้ SRCLST [@help-afb1c053] เลขวัสดุปลายทางเหมือนต้นทางเสมอ [@help-6a14c453] ช่วงเลข external ของปลายทางจึงต้องครอบเลขจากต้นทาง

::: s4 S/4HANA: DRFOUT กับ pooled output (รวม 1605)
S/4HANA มี Data Replication Framework ให้ใช้คู่กับ IDoc ส่งด้วยมือผ่าน `DRFOUT` (ERP 6.0 EhP8 และ 1605 ก็มี แต่ต้องเปิด business function DRF_FOUNDATION ก่อน) ค่าเริ่มต้นของวัสดุเป็นแบบ pooled คือเขียน change pointer ไว้ก่อน แล้วสร้าง IDoc ภายหลังด้วย BD21 [@help-b0e6f732] เอกสารของ SAP Digital Manufacturing แนะนำ DRFOUT มากกว่า BD10 [@help-5689d9eb]
:::

::: case โหลด 3,000 ตัว log เขียว แต่ไม่มีอะไรเปลี่ยน
ไทยแคบิเนตปรับ Safety Stock ของอะไหล่ 3,000 ตัวด้วยโปรแกรม BAPI ในคืนวันเสาร์ log ขึ้นสีเขียวทั้งหมด แต่เช้าวันจันทร์ MRP ยังเสนอซื้อเท่าเดิมทุกตัว พอเปิด `MARC-EISBE` ดูจึงพบว่ายังเป็นค่าของปีที่แล้ว

โปรแกรมส่ง SAFETY_STK ใน PLANTDATA ถูกต้อง แต่ PLANTDATAX คัดลอกมาจากโปรแกรมเก่าซึ่งไม่มีช่องนี้ BAPI จึงไม่แก้ช่องนี้และไม่เตือน ทีมแก้สองอย่าง คือสร้างโครงสร้าง X จากรายชื่อคอลัมน์ในไฟล์แทนการพิมพ์เอง และเพิ่มขั้นตรวจหลังโหลดที่ SELECT ค่าจาก `MARC` กลับมาเทียบกับไฟล์ทุกคอลัมน์
:::

::: check ก่อนปล่อยงานโหลดขึ้น production
- รันกับ 10 ตัวใน QAS แล้วเปิด `MM03` เทียบกับไฟล์ทุกช่อง รวมข้อความยาวและหน่วยรอง
- หลังโหลดมีขั้น SELECT ค่ากลับมาเทียบกับไฟล์ เพราะ RETURN ที่เป็น S ยังไม่พอ
- ลองใส่ข้อมูลผิดโดยตั้งใจ เช่น plant ผิด, หน่วยผิด, วัสดุถูก lock แล้วดูว่า log บอกสาเหตุชัดหรือไม่
- รู้ว่า `BD21` รอบถัดไปจะส่งวัสดุที่เพิ่งโหลดไประบบไหนบ้าง และแจ้งปลายทางแล้ว
- รันงานโหลดนอกเวลารับจ่ายของคลัง
:::
