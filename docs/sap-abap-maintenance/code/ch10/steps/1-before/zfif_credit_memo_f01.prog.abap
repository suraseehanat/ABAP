FORM read_memos.
  SELECT bukrs kunnr belnr gjahr buzei budat xblnr waers wrbtr sgtxt rebzg rebzj
    FROM bsid INTO TABLE gt_memo
    WHERE bukrs = p_bukrs AND blart = 'DG'
      AND budat IN s_budat AND belnr IN s_belnr.
  SELECT bukrs kunnr belnr gjahr buzei budat xblnr waers wrbtr sgtxt rebzg rebzj
    FROM bsad APPENDING TABLE gt_memo
    WHERE bukrs = p_bukrs AND blart = 'DG'
      AND budat IN s_budat AND belnr IN s_belnr.
  SORT gt_memo BY budat belnr.
ENDFORM.

FORM print_memos.
  CALL FUNCTION 'SSF_FUNCTION_MODULE_NAME'
    EXPORTING
      formname           = 'ZFI_CREDIT_MEMO'
    IMPORTING
      fm_name            = gv_fm
    EXCEPTIONS
      no_form            = 1
      no_function_module = 2
      OTHERS             = 3.
  IF sy-subrc <> 0.
    MESSAGE 'Smart Form ZFI_CREDIT_MEMO is not active' TYPE 'E'.
  ENDIF.

  LOOP AT gt_memo INTO gs_memo.
* ทุกใบอยู่ใน print request เดียวกัน เปิดที่ใบแรก ปิดที่ใบสุดท้าย
    gs_control-no_open  = 'X'.
    gs_control-no_close = 'X'.
    AT FIRST.
      gs_control-no_open = space.
    ENDAT.
    AT LAST.
      gs_control-no_close = space.
    ENDAT.

    PERFORM fill_head USING gs_memo CHANGING gs_head.
    PERFORM read_invoice USING gs_memo.

    CALL FUNCTION gv_fm
      EXPORTING
        control_parameters = gs_control
        is_head            = gs_head
      IMPORTING
        job_output_info    = gs_result
      TABLES
        it_invoice         = gt_invoice
      EXCEPTIONS
        formatting_error   = 1
        internal_error     = 2
        send_error         = 3
        user_canceled      = 4
        OTHERS             = 5.
    IF sy-subrc <> 0.
      MESSAGE 'Credit memo was not printed' TYPE 'I'.
      EXIT.
    ENDIF.
  ENDLOOP.

  IF gs_result-outputdone = 'X'.
    PERFORM write_log.
  ENDIF.
ENDFORM.

* หัวใบลดหนี้ ทุกช่องที่ฟอร์มต้องใช้
FORM fill_head USING    ps_memo TYPE ty_memo
               CHANGING ps_head TYPE zfis_cm_head.
  CLEAR ps_head.
  ps_head-belnr = ps_memo-belnr.
  ps_head-xblnr = ps_memo-xblnr.
  ps_head-budat = ps_memo-budat.
  ps_head-wrbtr = ps_memo-wrbtr.
  ps_head-waers = ps_memo-waers.

  gv_reason = ps_memo-sgtxt.
  ps_head-reason = gv_reason.

* อ่านลูกค้าใหม่เฉพาะตอนเปลี่ยนราย
  IF ps_memo-kunnr <> gv_kunnr.
    gv_kunnr = ps_memo-kunnr.
    SELECT SINGLE * FROM kna1 INTO gs_kna1 WHERE kunnr = gv_kunnr.
    ps_head-stcd3 = gs_kna1-stcd3.
  ENDIF.
  ps_head-kunnr = gs_kna1-kunnr.
  ps_head-name1 = gs_kna1-name1.
ENDFORM.

* ใบแจ้งหนี้ที่ใบลดหนี้อ้างถึง พิมพ์เป็นตารางในหน้าต่าง MAIN
FORM read_invoice USING ps_memo TYPE ty_memo.
  REFRESH gt_invoice.
  CHECK ps_memo-rebzg IS NOT INITIAL.
  SELECT SINGLE xblnr budat wrbtr waers FROM bsid INTO gs_invoice
    WHERE bukrs = ps_memo-bukrs AND kunnr = ps_memo-kunnr
      AND belnr = ps_memo-rebzg AND gjahr = ps_memo-rebzj.
  IF sy-subrc <> 0.
    SELECT SINGLE xblnr budat wrbtr waers FROM bsad INTO gs_invoice
      WHERE bukrs = ps_memo-bukrs AND kunnr = ps_memo-kunnr
        AND belnr = ps_memo-rebzg AND gjahr = ps_memo-rebzj.
  ENDIF.
  IF sy-subrc = 0.
    APPEND gs_invoice TO gt_invoice.
  ENDIF.
ENDFORM.

* จดว่าพิมพ์ใบไหนเมื่อไร รายการ ZFIR_CREDIT_MEMO นับจากตารางนี้
FORM write_log.
  DATA ls_log TYPE zfit_cm_log.
  LOOP AT gt_memo INTO gs_memo.
    ls_log-bukrs = gs_memo-bukrs.
    ls_log-belnr = gs_memo-belnr.
    ls_log-gjahr = gs_memo-gjahr.
    ls_log-erdat = sy-datum.
    ls_log-erzet = sy-uzeit.
    ls_log-ernam = sy-uname.
    INSERT zfit_cm_log FROM ls_log.
  ENDLOOP.
ENDFORM.
