FORM read_items.
* ยังค้างอยู่จนถึงตอนที่รัน
  SELECT i~bukrs i~kunnr c~name1 b~busab i~belnr i~gjahr i~buzei
         i~blart i~budat i~shkzg i~dmbtr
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
         i~blart i~budat i~shkzg i~dmbtr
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
    gs_item-days = p_keyda - gs_item-budat.
    MODIFY gt_item FROM gs_item.
  ENDLOOP.
ENDFORM.

FORM build_aging.
  SORT gt_item BY kunnr budat belnr.
  LOOP AT gt_item INTO gs_item.
    CLEAR gs_aging.
    gs_aging-kunnr = gs_item-kunnr.
    gs_aging-name1 = gs_item-name1.
    IF gs_item-days <= 30.
      gs_aging-d030 = gs_item-dmbtr.
    ELSEIF gs_item-days <= 60.
      gs_aging-d060 = gs_item-dmbtr.
    ELSEIF gs_item-days <= 90.
      gs_aging-d090 = gs_item-dmbtr.
    ELSE.
      gs_aging-dmore = gs_item-dmbtr.
    ENDIF.
    gs_aging-total = gs_item-dmbtr.
    COLLECT gs_aging INTO gt_aging.
  ENDLOOP.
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
