FORM read_items.
* ยังค้างอยู่จนถึงตอนที่รัน
  SELECT i~bukrs i~kunnr c~name1 b~busab i~belnr i~gjahr i~buzei
         i~blart i~budat i~zfbdt i~zbd1t i~zbd2t i~zbd3t
         i~rebzg i~rebzj i~rebzz i~shkzg i~dmbtr
    INTO CORRESPONDING FIELDS OF TABLE gt_item
    FROM bsid AS i
    INNER JOIN kna1 AS c ON c~kunnr = i~kunnr
    INNER JOIN knb1 AS b ON b~kunnr = i~kunnr
                         AND b~bukrs = i~bukrs
    WHERE i~bukrs = p_bukrs
      AND i~kunnr IN s_kunnr
      AND b~busab IN s_busab
      AND i~umskz = space
      AND i~budat <= p_keyda.
* เคลียร์แล้ว แต่เคลียร์หลัง p_keyda ณ วันนั้นจึงยังค้าง
  SELECT i~bukrs i~kunnr c~name1 b~busab i~belnr i~gjahr i~buzei
         i~blart i~budat i~zfbdt i~zbd1t i~zbd2t i~zbd3t
         i~rebzg i~rebzj i~rebzz i~shkzg i~dmbtr
    APPENDING CORRESPONDING FIELDS OF TABLE gt_item
    FROM bsad AS i
    INNER JOIN kna1 AS c ON c~kunnr = i~kunnr
    INNER JOIN knb1 AS b ON b~kunnr = i~kunnr
                         AND b~bukrs = i~bukrs
    WHERE i~bukrs = p_bukrs
      AND i~kunnr IN s_kunnr
      AND b~busab IN s_busab
      AND i~umskz = space
      AND i~budat <= p_keyda
      AND i~augdt > p_keyda.
ENDFORM.

FORM set_sign_and_days.
  LOOP AT gt_item INTO gs_item.
    IF gs_item-shkzg = 'H'.
      gs_item-dmbtr = gs_item-dmbtr * -1.
    ENDIF.
    PERFORM find_due_date USING gs_item CHANGING gs_item-due.
    gs_item-days = p_keyda - gs_item-due.
    MODIFY gt_item FROM gs_item.
  ENDLOOP.
ENDFORM.

* วันที่ใช้เริ่มนับอายุ ตอนนี้ยังเป็นวันที่ลงบัญชีเหมือนเดิม
FORM find_due_date USING    ps_item TYPE ty_item
                   CHANGING pv_due  TYPE bsid-zfbdt.
  pv_due = ps_item-budat.
ENDFORM.

FORM build_aging.
  SORT gt_item BY kunnr budat belnr.
  LOOP AT gt_item INTO gs_item.
    CLEAR gs_aging.
    gs_aging-kunnr = gs_item-kunnr.
    gs_aging-name1 = gs_item-name1.
    PERFORM put_in_bucket USING gs_item CHANGING gs_aging.
    gs_aging-total = gs_item-dmbtr.
    COLLECT gs_aging INTO gt_aging.
  ENDLOOP.
ENDFORM.

FORM put_in_bucket USING    ps_item  TYPE ty_item
                   CHANGING ps_aging TYPE ty_aging.
  IF ps_item-days <= 30.
    ps_aging-d030 = ps_item-dmbtr.
  ELSEIF ps_item-days <= 60.
    ps_aging-d060 = ps_item-dmbtr.
  ELSEIF ps_item-days <= 90.
    ps_aging-d090 = ps_item-dmbtr.
  ELSE.
    ps_aging-dmore = ps_item-dmbtr.
  ENDIF.
ENDFORM.

FORM show_aging.
  PERFORM add_column USING:
    'KUNNR' 'Customer' ' ',
    'NAME1' 'Name 1'   ' ',
    'D030'  '0-30'     'X',
    'D060'  '31-60'    'X',
    'D090'  '61-90'    'X',
    'DMORE' 'Over 90'  'X',
    'TOTAL' 'Total'    'X'.
  PERFORM display TABLES gt_aging.
ENDFORM.

FORM show_items.
  PERFORM add_column USING:
    'KUNNR' 'Customer'   ' ',
    'BUSAB' 'Clerk'      ' ',
    'BELNR' 'DocumentNo' ' ',
    'GJAHR' 'Year'       ' ',
    'BLART' 'Type'       ' ',
    'BUDAT' 'Pstng Date' ' ',
    'DAYS'  'Days'       ' ',
    'DMBTR' 'Amount'     'X'.
  PERFORM display TABLES gt_item.
ENDFORM.

FORM add_column USING pv_field pv_text pv_sum.
  CLEAR gs_fcat.
  gs_fcat-fieldname = pv_field.
  gs_fcat-seltext_m = pv_text.
  gs_fcat-do_sum    = pv_sum.
  APPEND gs_fcat TO gt_fcat.
ENDFORM.

FORM display TABLES pt_list.
  CALL FUNCTION 'REUSE_ALV_GRID_DISPLAY'
    EXPORTING
      i_callback_program = sy-repid
      it_fieldcat        = gt_fcat
      i_save             = 'A'
    TABLES
      t_outtab           = pt_list
    EXCEPTIONS
      program_error      = 1
      OTHERS             = 2.
  IF sy-subrc <> 0.
    MESSAGE 'List cannot be displayed' TYPE 'E'.
  ENDIF.
ENDFORM.
