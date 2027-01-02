FORM read_items.
  SELECT ekpo~matnr ekpo~ebeln ekpo~ebelp ekko~bedat ekko~lifnr
         ekpo~netpr ekko~waers ekpo~peinh ekpo~bprme
    FROM ekko INNER JOIN ekpo ON ekpo~ebeln = ekko~ebeln
    INTO CORRESPONDING FIELDS OF TABLE gt_item
    WHERE ekko~bstyp = 'F' AND ekko~bedat IN s_bedat
      AND ekpo~matnr IN s_matnr AND ekpo~werks IN s_werks
      AND ekpo~loekz = space.
ENDFORM.

* ใบหลังเขียนทับใบก่อน เหลือใบสุดท้ายของแต่ละวัสดุ
* 2028/04/03 ล่าสุดคือวันที่ในใบสั่งซื้อ ไม่ใช่เลขที่ใบ (จัดซื้อยืนยัน)
*            จึงต้องเรียงเองก่อนเสมอ ฐานข้อมูลไม่รับประกันลำดับ
FORM build_list.
  SORT gt_item BY matnr bedat ebeln ebelp.
  LOOP AT gt_item INTO gs_item.
    READ TABLE gt_list WITH KEY matnr = gs_item-matnr TRANSPORTING NO FIELDS.
    IF sy-subrc = 0.
      MODIFY gt_list FROM gs_item INDEX sy-tabix.
    ELSE.
      APPEND gs_item TO gt_list.
    ENDIF.
  ENDLOOP.
ENDFORM.

FORM read_vendor_names.
  SELECT lifnr name1 FROM lfa1 INTO TABLE gt_vendor ORDER BY PRIMARY KEY.
  LOOP AT gt_list INTO gs_list.
    READ TABLE gt_vendor INTO gs_vendor
      WITH KEY lifnr = gs_list-lifnr BINARY SEARCH.
    IF sy-subrc = 0.
      gs_list-name1 = gs_vendor-name1.
      MODIFY gt_list FROM gs_list.
    ENDIF.
  ENDLOOP.
ENDFORM.

FORM show_list.
  DATA: lo_table   TYPE REF TO cl_salv_table,
        lo_columns TYPE REF TO cl_salv_columns_table.

  TRY.
      cl_salv_table=>factory( IMPORTING r_salv_table = lo_table
                              CHANGING  t_table      = gt_list ).
      lo_table->get_functions( )->set_all( ).
      lo_columns = lo_table->get_columns( ).
      lo_columns->set_optimize( ).
      lo_table->display( ).
    CATCH cx_salv_msg.
      MESSAGE 'List cannot be displayed' TYPE 'E'.
  ENDTRY.
ENDFORM.
