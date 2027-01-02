*----------------------------------------------------------------------*
* ไฟล์ อยู่ที่ไหน ตั้งไว้ใน T-code FILE ของแต่ละระบบ
*----------------------------------------------------------------------*
FORM set_file_names.
  PERFORM get_name USING 'ZSD_ORDER_IN'   CHANGING gv_file.
  PERFORM get_name USING 'ZSD_ORDER_DONE' CHANGING gv_done.
ENDFORM.

FORM get_name USING pv_logical CHANGING pv_name TYPE string.
  DATA: lv_logical   TYPE filename-fileintern, " ชนิดและความยาวต้องตรงกับช่องรับของ function
        lv_emergency TYPE c LENGTH 1.
  lv_logical = pv_logical.
  CALL FUNCTION 'FILE_GET_NAME'
    EXPORTING
      logical_filename = lv_logical
      parameter_1      = p_date
    IMPORTING
      emergency_flag   = lv_emergency
      file_name        = pv_name
    EXCEPTIONS
      file_not_found   = 1
      OTHERS           = 2.
  IF sy-subrc <> 0 OR lv_emergency IS NOT INITIAL.
    MESSAGE |No path for { pv_logical }, see transaction FILE| TYPE 'E'.
  ENDIF.
ENDFORM.

* หนึ่งลูกค้า หนึ่ง job ล็อกต้องอยู่ข้าม COMMIT ของทุกใบ จึงใช้ _SCOPE 1
FORM lock_customer.
  CALL FUNCTION 'ENQUEUE_EZSDT_FILE_LOG'
    EXPORTING
      kunnr        = p_kunnr
      _scope       = '1'
    EXCEPTIONS
      foreign_lock = 1
      OTHERS       = 2.
  IF sy-subrc <> 0.
    MESSAGE |Another run is working on this customer, started by { sy-msgv1 }| TYPE 'E'.
  ENDIF.
ENDFORM.

* อ่านให้จบทั้งไฟล์ก่อน ไฟล์ที่อ่านไม่ได้จะได้ไม่ทิ้งใบขายไว้ครึ่งทาง
FORM read_file.
  DATA: lv_text  TYPE string,
        lv_osmsg TYPE string.
  TRY.
      OPEN DATASET gv_file FOR INPUT IN TEXT MODE
        ENCODING UTF-8 SKIPPING BYTE-ORDER MARK
        WITH SMART LINEFEED
        MESSAGE lv_osmsg.
      IF sy-subrc <> 0.
        PERFORM no_file USING lv_osmsg.
        RETURN.
      ENDIF.
      DO.
        READ DATASET gv_file INTO lv_text.
        IF sy-subrc <> 0.
          EXIT.
        ENDIF.
        APPEND lv_text TO gt_file.
      ENDDO.
      CLOSE DATASET gv_file.
      IF gt_file IS INITIAL.
        MESSAGE |{ gv_file } is empty| TYPE 'E'.
      ENDIF.
    CATCH cx_sy_conversion_codepage.
      MESSAGE |{ gv_file } is not UTF-8, nothing created| TYPE 'E'.
    CATCH cx_sy_file_access_error INTO DATA(lx_file).
      MESSAGE lx_file->get_text( ) TYPE 'E'.
  ENDTRY.
ENDFORM.

* ไฟล์ไม่อยู่ใน in เพราะทำจบไปแล้ว หรือเพราะลูกค้าไม่ได้ส่ง
FORM no_file USING pv_osmsg TYPE string RAISING cx_sy_file_access_error.
  OPEN DATASET gv_done FOR INPUT IN BINARY MODE.
  IF sy-subrc <> 0.
    MESSAGE |{ gv_file }: { pv_osmsg }| TYPE 'E'.
  ENDIF.
  CLOSE DATASET gv_done.
  MESSAGE |File of { p_date DATE = ISO } is done already| TYPE 'S'.
ENDFORM.

*----------------------------------------------------------------------*
* บรรทัดในไฟล์ เป็นรายการ PO
*----------------------------------------------------------------------*
FORM split_file.
  DATA: lv_text  TYPE string,
        ls_line  TYPE ty_order_line,
        ls_po    TYPE ty_po,
        lv_kind  TYPE c LENGTH 1,
        lv_error TYPE string.
  FIELD-SYMBOLS <ls_po> TYPE ty_po.
  LOOP AT gt_file INTO lv_text.
    PERFORM parse_line USING sy-tabix lv_text CHANGING ls_line lv_kind lv_error.
    CHECK lv_kind IS NOT INITIAL.
    READ TABLE gt_po ASSIGNING <ls_po> WITH KEY bstkd = ls_line-bstkd.
    IF sy-subrc <> 0.
      CLEAR ls_po.
      ls_po-bstkd = ls_line-bstkd.
      ls_po-bstnk = ls_line-bstkd.
      APPEND ls_po TO gt_po ASSIGNING <ls_po>.
    ENDIF.
    IF lv_kind = 'E'.
      IF <ls_po>-error IS INITIAL.
        <ls_po>-error = lv_error.
      ENDIF.
      CONTINUE.
    ENDIF.
    ls_line-kunnr = p_kunnr.
    APPEND ls_line TO gt_line.
  ENDLOOP.
  LOOP AT gt_po ASSIGNING <ls_po>.
    PERFORM fingerprint CHANGING <ls_po>.
  ENDLOOP.
ENDFORM.

* ลายนิ้วมือของสิ่งที่จะไปอยู่ในใบขาย หมายเหตุเปลี่ยนไม่นับ
FORM fingerprint CHANGING ps_po TYPE ty_po.
  DATA: ls_line TYPE ty_order_line,
        lv_all  TYPE string,
        lv_hash TYPE string.
  LOOP AT gt_line INTO ls_line WHERE bstkd = ps_po-bstkd.
    lv_all = |{ lv_all }{ ls_line-vdatu };{ ls_line-matnr };{ ls_line-menge };|.
  ENDLOOP.
  TRY.
      cl_abap_message_digest=>calculate_hash_for_char(
        EXPORTING
          if_algorithm  = 'SHA1'
          if_data       = lv_all
        IMPORTING
          ef_hashstring = lv_hash ).
      ps_po-hash = lv_hash.
    CATCH cx_abap_message_digest.
      MESSAGE 'No fingerprint' TYPE 'E'.
  ENDTRY.
ENDFORM.

FORM read_known.
  CHECK gt_po IS NOT INITIAL.
  SELECT * FROM zsdt_file_log INTO TABLE gt_log
    FOR ALL ENTRIES IN gt_po
    WHERE kunnr = p_kunnr AND bstkd = gt_po-bstkd.
  SELECT vbeln bstnk FROM vbak INTO TABLE gt_vbak
    FOR ALL ENTRIES IN gt_po
    WHERE kunnr = p_kunnr AND vbtyp = 'C' AND bstnk = gt_po-bstnk.
  SORT gt_vbak BY bstnk vbeln.
ENDFORM.

*----------------------------------------------------------------------*
* ทำทีละ PO และจด log ทันทีที่ได้ใบขาย ไม่รอจนจบไฟล์
*----------------------------------------------------------------------*
FORM process_orders.
  FIELD-SYMBOLS <ls_po> TYPE ty_po.
  LOOP AT gt_po ASSIGNING <ls_po>.
    PERFORM check_po CHANGING <ls_po>.
    IF <ls_po>-action = 'C'.
      PERFORM create_po CHANGING <ls_po>.
    ELSEIF <ls_po>-action = 'A' AND <ls_po>-vbeln IS NOT INITIAL AND p_seen = 'X'.
      PERFORM write_log USING <ls_po>.
      <ls_po>-action = 'S'.
      <ls_po>-text   = 'accepted by a person'.
    ENDIF.
    PERFORM report_po USING <ls_po>.
  ENDLOOP.
ENDFORM.

FORM create_po CHANGING ps_po TYPE ty_po.
  DATA: lt_line   TYPE ty_order_lines,
        ls_line   TYPE ty_order_line,
        lt_result TYPE ty_order_results,
        ls_result TYPE ty_order_result.
  LOOP AT gt_line INTO ls_line WHERE bstkd = ps_po-bstkd.
    APPEND ls_line TO lt_line.
  ENDLOOP.
  PERFORM create_orders USING lt_line space CHANGING lt_result.
  READ TABLE lt_result INTO ls_result INDEX 1.
  ps_po-vbeln = ls_result-vbeln.
  IF ls_result-saved IS NOT INITIAL.   " มีใบใน VBAK จริง ต้องจด แม้ผลจะไม่ใช่ S
    PERFORM write_log USING ps_po.
  ENDIF.
  IF ls_result-type = 'E'.
    ps_po-action = 'A'.
    ps_po-text   = ls_result-text.
  ENDIF.
ENDFORM.

FORM write_log USING ps_po TYPE ty_po.
  DATA ls_log TYPE zsdt_file_log.
  ls_log-mandt    = sy-mandt.
  ls_log-kunnr    = p_kunnr.
  ls_log-bstkd    = ps_po-bstkd.
  ls_log-hash     = ps_po-hash.
  ls_log-vbeln    = ps_po-vbeln.
  ls_log-filename = gv_file.
  ls_log-erdat    = sy-datum.
  ls_log-erzet    = sy-uzeit.
  ls_log-ernam    = sy-uname.
  MODIFY zsdt_file_log FROM ls_log.
  COMMIT WORK.
ENDFORM.

* S กับ I เท่านั้น ในงานเบื้องหลัง W อาจกลายเป็น E แล้ว job หยุด
FORM report_po USING ps_po TYPE ty_po.
  DATA lv_text TYPE string.
  lv_text = |{ ps_po-bstkd }:|.
  IF ps_po-vbeln IS NOT INITIAL.
    lv_text = condense( |{ lv_text } order { ps_po-vbeln ALPHA = OUT }| ).
  ENDIF.
  CASE ps_po-action.
    WHEN 'C'.
      ADD 1 TO gv_new.
      MESSAGE |{ lv_text } created| TYPE 'S'.
    WHEN 'S'.
      ADD 1 TO gv_old.
      IF ps_po-text IS INITIAL.
        MESSAGE |{ lv_text } was there already| TYPE 'S'.
      ELSE.
        MESSAGE |{ lv_text } { ps_po-text }| TYPE 'S'.
      ENDIF.
    WHEN 'A'.
      ADD 1 TO gv_open.
      MESSAGE |{ lv_text } { ps_po-text }| TYPE 'I'.
  ENDCASE.
ENDFORM.

*----------------------------------------------------------------------*
* ครบทุก PO ย้ายไฟล์ ยังไม่ครบ ไฟล์อยู่ที่เดิมและ job จบด้วย E ให้คนเห็น
*----------------------------------------------------------------------*
FORM finish.
  IF gv_open > 0.
    MESSAGE |{ gv_open } of { lines( gt_po ) } POs need a person, file stays| TYPE 'E'.
  ENDIF.
  PERFORM move_file.
  MESSAGE |{ gv_new } created, { gv_old } there already, file is done| TYPE 'S'.
ENDFORM.

* ABAP ไม่มีคำสั่งย้ายไฟล์ จึงเขียนสำเนาให้เสร็จก่อนแล้วค่อยลบตัวเดิม
FORM move_file.
  DATA lv_data TYPE xstring.
  TRY.
      OPEN DATASET gv_file FOR INPUT IN BINARY MODE.
      READ DATASET gv_file INTO lv_data.
      CLOSE DATASET gv_file.
      OPEN DATASET gv_done FOR OUTPUT IN BINARY MODE.
      IF sy-subrc <> 0.
        MESSAGE |{ gv_done } cannot be written, file stays| TYPE 'E'.
      ENDIF.
      TRANSFER lv_data TO gv_done.
      CLOSE DATASET gv_done.
      DELETE DATASET gv_file.
      IF sy-subrc <> 0.
        MESSAGE |{ gv_file } cannot be deleted, the copy is in done| TYPE 'E'.
      ENDIF.
    CATCH cx_sy_file_access_error INTO DATA(lx_file).
      MESSAGE lx_file->get_text( ) TYPE 'E'.
  ENDTRY.
ENDFORM.
