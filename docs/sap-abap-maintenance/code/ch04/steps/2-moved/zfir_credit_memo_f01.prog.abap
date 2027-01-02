FORM read_data.
  SELECT bukrs kunnr belnr gjahr buzei budat xblnr dmbtr rebzg rebzj
    FROM bsid INTO TABLE gt_memo
    WHERE bukrs = p_bukrs AND blart = 'DG'
      AND budat IN s_budat AND kunnr IN s_kunnr.
  SELECT bukrs kunnr belnr gjahr buzei budat xblnr dmbtr rebzg rebzj
    FROM bsad APPENDING TABLE gt_memo
    WHERE bukrs = p_bukrs AND blart = 'DG'
      AND budat IN s_budat AND kunnr IN s_kunnr.
  IF gt_memo IS INITIAL.
    RETURN.
  ENDIF.
  SORT gt_memo BY budat belnr.

* ใบแจ้งหนี้ที่ใบลดหนี้อ้างถึง
  SELECT bukrs kunnr belnr gjahr buzei budat xblnr dmbtr rebzg rebzj
    FROM bsid INTO TABLE gt_invoice
    FOR ALL ENTRIES IN gt_memo
    WHERE bukrs = gt_memo-bukrs AND belnr = gt_memo-rebzg AND gjahr = gt_memo-rebzj.
  SELECT bukrs kunnr belnr gjahr buzei budat xblnr dmbtr rebzg rebzj
    FROM bsad INTO TABLE gt_cleared
    FOR ALL ENTRIES IN gt_memo
    WHERE bukrs = gt_memo-bukrs AND belnr = gt_memo-rebzg AND gjahr = gt_memo-rebzj.
  APPEND LINES OF gt_cleared TO gt_invoice.

  SELECT * FROM kna1 INTO TABLE gt_customer
    FOR ALL ENTRIES IN gt_memo
    WHERE kunnr = gt_memo-kunnr.

* เคยพิมพ์ไปแล้วกี่ครั้ง
  SELECT * FROM zfit_cm_log INTO TABLE gt_log
    FOR ALL ENTRIES IN gt_memo
    WHERE bukrs = gt_memo-bukrs AND belnr = gt_memo-belnr.
ENDFORM.

FORM build_output.
  LOOP AT gt_memo INTO gs_memo.
    CLEAR gs_output.
    gs_output-belnr = gs_memo-belnr.
    gs_output-budat = gs_memo-budat.
    gs_output-kunnr = gs_memo-kunnr.
    gs_output-dmbtr = gs_memo-dmbtr.

    PERFORM find_invoice USING gs_memo CHANGING gs_invoice.
    gs_output-inv_xblnr = gs_invoice-xblnr.
    gs_output-inv_dmbtr = gs_invoice-dmbtr.

    READ TABLE gt_customer INTO gs_customer WITH KEY kunnr = gs_memo-kunnr.
    IF sy-subrc = 0.
      gs_output-name1 = gs_customer-name1.
    ENDIF.

    LOOP AT gt_log TRANSPORTING NO FIELDS WHERE belnr = gs_memo-belnr.
      gs_output-printed = gs_output-printed + 1.
    ENDLOOP.

    APPEND gs_output TO gt_output.
  ENDLOOP.
ENDFORM.

FORM find_invoice USING    ps_memo    TYPE ty_item
                  CHANGING ps_invoice TYPE ty_item.
  CLEAR ps_invoice.
  READ TABLE gt_invoice INTO ps_invoice
    WITH KEY bukrs = ps_memo-bukrs
             belnr = ps_memo-rebzg
             gjahr = ps_memo-gjahr.
ENDFORM.

FORM show_list.
  DATA: lo_table   TYPE REF TO cl_salv_table,
        lo_columns TYPE REF TO cl_salv_columns_table.

  TRY.
      cl_salv_table=>factory( IMPORTING r_salv_table = lo_table
                              CHANGING  t_table      = gt_output ).
      lo_table->get_functions( )->set_all( ).
      lo_columns = lo_table->get_columns( ).
      lo_columns->set_optimize( ).
      lo_columns->get_column( 'INV_XBLNR' )->set_medium_text( 'Original invoice' ).
      lo_columns->get_column( 'INV_DMBTR' )->set_medium_text( 'Invoice amount' ).
      lo_columns->get_column( 'PRINTED' )->set_medium_text( 'Printed' ).
      lo_table->display( ).
    CATCH cx_salv_msg cx_salv_not_found.
      MESSAGE 'List cannot be displayed' TYPE 'E'.
  ENDTRY.
ENDFORM.
