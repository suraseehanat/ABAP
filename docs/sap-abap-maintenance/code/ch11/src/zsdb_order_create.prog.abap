*----------------------------------------------------------------------*
* สร้างใบขายด้วย BAPI ใช้ร่วมกันหลายโปรแกรม
*   PERFORM create_orders USING lt_line lv_test CHANGING lt_result.
* หนึ่งลูกค้ากับหนึ่ง PO ได้หนึ่งใบขาย ใบที่ไม่ผ่านไม่หยุดใบอื่น
* lv_test = 'X' ตรวจอย่างเดียว ไม่ได้ใบขาย
*----------------------------------------------------------------------*
FORM create_orders USING    pt_line   TYPE ty_order_lines
                            pv_test   TYPE c
                   CHANGING pt_result TYPE ty_order_results.
  DATA: lt_todo   TYPE ty_order_lines,
        lt_order  TYPE ty_order_lines,
        ls_result TYPE ty_order_result.
  CLEAR pt_result.
  lt_todo = pt_line.
  WHILE lt_todo IS NOT INITIAL.
    DATA(ls_first) = lt_todo[ 1 ].
    CLEAR lt_order.
    LOOP AT lt_todo INTO DATA(ls_line)
         WHERE kunnr = ls_first-kunnr AND bstkd = ls_first-bstkd.
      APPEND ls_line TO lt_order.
    ENDLOOP.
    DELETE lt_todo WHERE kunnr = ls_first-kunnr AND bstkd = ls_first-bstkd.
    PERFORM create_one_order USING lt_order pv_test CHANGING ls_result.
    APPEND ls_result TO pt_result.
  ENDWHILE.
ENDFORM.

FORM create_one_order USING    pt_order  TYPE ty_order_lines
                               pv_test   TYPE c
                      CHANGING ps_result TYPE ty_order_result.
  DATA: lt_partner TYPE STANDARD TABLE OF bapiparnr,
        lt_item    TYPE STANDARD TABLE OF bapisditm,
        lt_itemx   TYPE STANDARD TABLE OF bapisditmx,
        lt_sched   TYPE STANDARD TABLE OF bapischdl,
        lt_schedx  TYPE STANDARD TABLE OF bapischdlx,
        lt_return  TYPE STANDARD TABLE OF bapiret2,
        lv_posnr   TYPE bapisditm-itm_number.

  DATA(ls_first) = pt_order[ 1 ].
  CLEAR ps_result.
  ps_result-bstkd = ls_first-bstkd.
  ps_result-vdatu = ls_first-vdatu.

  DATA(ls_head)  = VALUE bapisdhd1( doc_type   = 'TA'
                                    sales_org  = '1000'
                                    distr_chan = '10'
                                    division   = '00'
                                    purch_no_c = ls_first-bstkd
                                    req_date_h = ls_first-vdatu ).
  DATA(ls_headx) = VALUE bapisdhd1x( updateflag = 'I'
                                     doc_type   = 'X'
                                     sales_org  = 'X'
                                     distr_chan = 'X'
                                     division   = 'X'
                                     purch_no_c = 'X'
                                     req_date_h = 'X' ).
  lt_partner = VALUE #( ( partn_role = 'AG' partn_numb = ls_first-kunnr ) ).

  LOOP AT pt_order INTO DATA(ls_line).
    lv_posnr = sy-tabix * 10.
    APPEND VALUE #( itm_number = lv_posnr material = ls_line-matnr ) TO lt_item.
    APPEND VALUE #( itm_number = lv_posnr updateflag = 'I' material = 'X' ) TO lt_itemx.
    APPEND VALUE #( itm_number = lv_posnr sched_line = '0001'
                    req_date   = ls_line-vdatu
                    req_qty    = ls_line-menge ) TO lt_sched.
    APPEND VALUE #( itm_number = lv_posnr sched_line = '0001' updateflag = 'I'
                    req_date   = 'X'
                    req_qty    = 'X' ) TO lt_schedx.
  ENDLOOP.

  CALL FUNCTION 'BAPI_SALESORDER_CREATEFROMDAT2'
    EXPORTING
      order_header_in     = ls_head
      order_header_inx    = ls_headx
      testrun             = pv_test
    IMPORTING
      salesdocument       = ps_result-vbeln
    TABLES
      return              = lt_return
      order_items_in      = lt_item
      order_items_inx     = lt_itemx
      order_partners      = lt_partner
      order_schedules_in  = lt_sched
      order_schedules_inx = lt_schedx.

  ps_result-type = 'S'.
  LOOP AT lt_return INTO DATA(ls_return) WHERE type = 'E' OR type = 'A'.
    ps_result-type = 'E'.
    PERFORM add_text USING ls_return-message CHANGING ps_result-text.
  ENDLOOP.

  IF ps_result-type = 'E'.
    CLEAR ps_result-vbeln.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
  ELSEIF pv_test = 'X'.
    CLEAR ps_result-vbeln.
    ps_result-text = 'Checked, no order created'.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
  ELSE.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING
        wait = 'X'.
    PERFORM check_saved CHANGING ps_result.
  ENDIF.
ENDFORM.

* ใบที่ได้ต้องมีใน VBAK และมีวันที่ตรงกับไฟล์
FORM check_saved CHANGING ps_result TYPE ty_order_result.
  CLEAR ps_result-saved.
  SELECT SINGLE vdatu FROM vbak INTO ps_result-saved
    WHERE vbeln = ps_result-vbeln.
  IF sy-subrc <> 0.
    ps_result-type = 'E'.
    PERFORM add_text USING 'Order is not in VBAK' CHANGING ps_result-text.
  ELSEIF ps_result-saved <> ps_result-vdatu.
    ps_result-type = 'E'.
    PERFORM add_text USING 'Date differs from the file' CHANGING ps_result-text.
  ENDIF.
ENDFORM.

FORM add_text USING pv_add CHANGING pv_text TYPE string.
  IF pv_text IS INITIAL.
    pv_text = pv_add.
  ELSE.
    pv_text = |{ pv_text } / { pv_add }|.
  ENDIF.
ENDFORM.
