* สิทธิ์สองข้อที่ต้องมีก่อนเห็นลูกหนี้ ถามแล้วจดคำตอบไว้ใน gt_right
FORM read_rights.
  CLEAR gt_right.
  AUTHORITY-CHECK OBJECT 'F_BKPF_BUK'
    ID 'BUKRS' FIELD p_bukrs
    ID 'ACTVT' FIELD '03'.
  gs_right-subrc  = sy-subrc.
  gs_right-object = 'F_BKPF_BUK'.
  gs_right-value  = p_bukrs.
  APPEND gs_right TO gt_right.

  AUTHORITY-CHECK OBJECT 'F_BKPF_KOA'
    ID 'KOART' FIELD 'D'
    ID 'ACTVT' FIELD '03'.
  gs_right-subrc  = sy-subrc.
  gs_right-object = 'F_BKPF_KOA'.
  gs_right-value  = 'D'.
  APPEND gs_right TO gt_right.
ENDFORM.

* ว่างแปลว่ามีครบ ถ้าขาด บอกชื่อสิทธิ์กับค่าให้ครบทุกข้อ ส่งต่อทีมสิทธิ์ได้เลย
FORM find_missing_right CHANGING pv_text TYPE string.
  CLEAR pv_text.
  IF gt_right IS INITIAL.
    pv_text = 'Authorizations were not checked'.
  ENDIF.
  LOOP AT gt_right INTO gs_right WHERE subrc <> 0.
    IF pv_text IS INITIAL.
      pv_text = 'You are not authorized to display receivables:'.
    ENDIF.
    CONCATENATE pv_text gs_right-object gs_right-value
      INTO pv_text SEPARATED BY space.
  ENDLOOP.
ENDFORM.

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

* วันครบกำหนดสุทธิ ใช้เป็นวันเริ่มนับอายุ
FORM find_due_date USING    ps_item TYPE ty_item
                   CHANGING pv_due  TYPE bsid-zfbdt.
  DATA ls_from TYPE ty_item.
* ใบที่อ้างใบแจ้งหนี้ ใช้วันของใบนั้น ถ้าหาไม่เจอ ls_from ยังเป็นของตัวเอง
  ls_from = ps_item.
  IF ps_item-rebzg IS NOT INITIAL.
    READ TABLE gt_item INTO ls_from
      WITH KEY bukrs = ps_item-bukrs
               belnr = ps_item-rebzg
               gjahr = ps_item-rebzj
               buzei = ps_item-rebzz.
  ENDIF.
  pv_due = ls_from-zfbdt.
* เครดิตที่ไม่ได้อ้างใบไหน ครบกำหนดตั้งแต่ baseline date
  IF ps_item-shkzg = 'H' AND ps_item-rebzg IS INITIAL.
    RETURN.
  ENDIF.
* จำนวนวันสุทธิอยู่ในช่องสุดท้ายที่มีค่า
  IF ls_from-zbd3t > 0.
    pv_due = pv_due + ls_from-zbd3t.
  ELSEIF ls_from-zbd2t > 0.
    pv_due = pv_due + ls_from-zbd2t.
  ELSE.
    pv_due = pv_due + ls_from-zbd1t.
  ENDIF.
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
  IF ps_item-days <= 0.
    ps_aging-ndue = ps_item-dmbtr.
  ELSEIF ps_item-days <= 30.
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
    'KUNNR' 'Customer'   ' ',
    'NAME1' 'Name 1'     ' ',
    'NDUE'  'Not due'    'X',
    'D030'  'Late 1-30'  'X',
    'D060'  'Late 31-60' 'X',
    'D090'  'Late 61-90' 'X',
    'DMORE' 'Late 90+'   'X',
    'TOTAL' 'Total'      'X'.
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
    'DUE'   'Due on'     ' ',
    'DAYS'  'Overdue'    ' ',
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
