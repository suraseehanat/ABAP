*----------------------------------------------------------------------*
* อ่านไฟล์จากเครื่องของคนรัน
*----------------------------------------------------------------------*
FORM read_file.
  DATA lv_name TYPE string.
  lv_name = p_file.
  CALL FUNCTION 'GUI_UPLOAD'
    EXPORTING
      filename = lv_name
      filetype = 'ASC'
    TABLES
      data_tab = gt_file
    EXCEPTIONS
      OTHERS   = 1.
  IF sy-subrc <> 0.
    MESSAGE 'File cannot be read' TYPE 'E'.
  ENDIF.
ENDFORM.

FORM split_lines.
  DATA: lv_line      TYPE string,
        lv_datum(10) TYPE c,
        lv_menge(20) TYPE c.
  LOOP AT gt_file INTO lv_line FROM 2.
    CLEAR gt_line.
    SPLIT lv_line AT ';' INTO gt_line-bstkd lv_datum gt_line-matnr lv_menge gt_line-text.
    CONCATENATE lv_datum+6(4) lv_datum+3(2) lv_datum(2) INTO gt_line-vdatu.
    gt_line-menge = lv_menge.          " จุดทศนิยมตามไฟล์ ไม่ขึ้นกับคนรัน
    APPEND gt_line.
  ENDLOOP.
ENDFORM.

*----------------------------------------------------------------------*
* หนึ่ง PO ต่อหนึ่งใบขาย
*----------------------------------------------------------------------*
FORM key_orders.
  DATA: ls_result TYPE ty_order_result,
        lv_rc     LIKE sy-subrc.
  PERFORM collect_po.
  LOOP AT gt_po.
    CLEAR ls_result.
    ls_result-bstkd = gt_po-bstkd.
    ls_result-vdatu = gt_po-vdatu.
    PERFORM build_order USING gt_po-bstkd.
    PERFORM call_va01 CHANGING lv_rc.
    PERFORM read_messages USING lv_rc CHANGING ls_result.
    IF ls_result-type = 'S'.
      PERFORM check_saved CHANGING ls_result.
    ENDIF.
    APPEND ls_result TO gt_result.
    IF ls_result-vbeln IS NOT INITIAL AND ls_result-type = 'E'.
      EXIT.                            " ได้ใบที่ไม่ตรงกับไฟล์ หยุดก่อนใบถัดไป
    ENDIF.
  ENDLOOP.
ENDFORM.

FORM collect_po.
  LOOP AT gt_line.
    READ TABLE gt_po WITH KEY bstkd = gt_line-bstkd.
    CHECK sy-subrc <> 0.
    gt_po-bstkd = gt_line-bstkd.
    gt_po-vdatu = gt_line-vdatu.
    APPEND gt_po.
  ENDLOOP.
ENDFORM.

FORM build_order USING pv_bstkd.
  DATA: lv_row(2) TYPE n,
        lv_fnam   LIKE bdcdata-fnam,
        lv_fval   LIKE bdcdata-fval.
  CLEAR: gt_bdc, gt_bdc[].
  PERFORM bdc_dynpro USING 'SAPMV45A' '0101'.
  PERFORM bdc_field  USING 'VBAK-AUART' 'OR'.
  PERFORM bdc_field  USING 'VBAK-VKORG' '1000'.
  PERFORM bdc_field  USING 'VBAK-VTWEG' '10'.
  PERFORM bdc_field  USING 'VBAK-SPART' '00'.
  PERFORM bdc_field  USING 'BDC_OKCODE' '/00'.

  PERFORM bdc_dynpro USING 'SAPMV45A' '4001'.
  PERFORM bdc_field  USING 'VBKD-BSTKD'  pv_bstkd.
  PERFORM bdc_field  USING 'KUAGV-KUNNR' p_kunnr.
  LOOP AT gt_line WHERE bstkd = pv_bstkd.
    ADD 1 TO lv_row.
    IF lv_row = 1.
      PERFORM date_to_screen USING gt_line-vdatu CHANGING lv_fval.
      PERFORM bdc_field USING 'RV45A-KETDAT' lv_fval.
    ENDIF.
    CONCATENATE 'RV45A-MABNR(' lv_row ')' INTO lv_fnam.
    PERFORM bdc_field USING lv_fnam gt_line-matnr.
    CONCATENATE 'RV45A-KWMENG(' lv_row ')' INTO lv_fnam.
    PERFORM quantity_to_screen USING gt_line-menge CHANGING lv_fval.
    PERFORM bdc_field USING lv_fnam lv_fval.
  ENDLOOP.
  PERFORM bdc_field USING 'BDC_OKCODE' '=SICH'.
ENDFORM.

* จออ่านวันที่กับตัวเลขตามรูปแบบของคนรัน จึงต้องเขียนด้วยรูปแบบเดียวกัน
FORM date_to_screen USING pv_datum TYPE d CHANGING pv_fval.
  CLEAR pv_fval.
  CALL FUNCTION 'CONVERT_DATE_TO_EXTERNAL'
    EXPORTING
      date_internal            = pv_datum
    IMPORTING
      date_external            = pv_fval
    EXCEPTIONS
      date_internal_is_invalid = 1
      OTHERS                   = 2.
  IF sy-subrc <> 0.
    CLEAR pv_fval.
  ENDIF.
ENDFORM.

FORM quantity_to_screen USING pv_menge CHANGING pv_fval.
  DATA lv_whole TYPE i.
  lv_whole = pv_menge.
  IF lv_whole = pv_menge.              " จำนวนเต็ม ไม่ต้องมีตัวคั่นเลย
    WRITE lv_whole TO pv_fval NO-GROUPING LEFT-JUSTIFIED.
  ELSE.                                " จุดหรือจุลภาคตามรูปแบบของคนรัน
    WRITE pv_menge TO pv_fval NO-GROUPING LEFT-JUSTIFIED.
  ENDIF.
ENDFORM.

FORM bdc_dynpro USING pv_program pv_dynpro.
  CLEAR gt_bdc.
  gt_bdc-program  = pv_program.
  gt_bdc-dynpro   = pv_dynpro.
  gt_bdc-dynbegin = 'X'.
  APPEND gt_bdc.
ENDFORM.

FORM bdc_field USING pv_fnam pv_fval.
  CLEAR gt_bdc.
  gt_bdc-fnam = pv_fnam.
  gt_bdc-fval = pv_fval.
  APPEND gt_bdc.
ENDFORM.

*----------------------------------------------------------------------*
* ส่งเข้า VA01 และอ่านว่าได้อะไรกลับมา
*----------------------------------------------------------------------*
FORM call_va01 CHANGING pv_rc LIKE sy-subrc.
  DATA ls_opt TYPE ctu_params.
  ls_opt-dismode = p_mode.
  ls_opt-updmode = 'S'.                " รอจนบันทึกเสร็จ
  ls_opt-defsize = 'X'.                " ขนาดจอมาตรฐาน จำนวนแถวเท่ากันทุกเครื่อง
  CLEAR gt_msg.
  TRY.
      CALL TRANSACTION 'VA01' WITH AUTHORITY-CHECK
        USING gt_bdc OPTIONS FROM ls_opt MESSAGES INTO gt_msg.
      pv_rc = sy-subrc.
    CATCH cx_sy_authorization_error.
      MESSAGE 'No authorization for VA01' TYPE 'E'.
  ENDTRY.
ENDFORM.

* ได้ใบขายจริงเมื่อเห็น V1 311 เท่านั้น ข้อความ E A W เก็บทุกข้อ
FORM read_messages USING pv_rc LIKE sy-subrc CHANGING ps_result TYPE ty_order_result.
  DATA: ls_msg  TYPE bdcmsgcoll,
        lv_text TYPE string.
  ps_result-type = 'E'.
  LOOP AT gt_msg INTO ls_msg.
    IF ls_msg-msgid = 'V1' AND ls_msg-msgnr = '311'.
      ps_result-type = 'S'.
      CALL FUNCTION 'CONVERSION_EXIT_ALPHA_INPUT'
        EXPORTING
          input  = ls_msg-msgv2
        IMPORTING
          output = ps_result-vbeln.
    ELSEIF ls_msg-msgtyp CA 'EAW'.
      MESSAGE ID ls_msg-msgid TYPE 'S' NUMBER ls_msg-msgnr
        WITH ls_msg-msgv1 ls_msg-msgv2 ls_msg-msgv3 ls_msg-msgv4 INTO lv_text.
      PERFORM add_text USING lv_text CHANGING ps_result-text.
    ENDIF.
  ENDLOOP.
  IF ps_result-type = 'E' AND ps_result-text IS INITIAL.
    ps_result-text = |VA01 ended with { pv_rc } and no order number|.
  ENDIF.
ENDFORM.

*----------------------------------------------------------------------*
* ทางใหม่ ไม่ผ่านจอ
*----------------------------------------------------------------------*
FORM call_bapi.
  DATA: lt_line TYPE ty_order_lines,
        ls_line TYPE ty_order_line.
  LOOP AT gt_line.
    MOVE-CORRESPONDING gt_line TO ls_line.
    ls_line-kunnr = p_kunnr.
    APPEND ls_line TO lt_line.
  ENDLOOP.
  PERFORM create_orders USING lt_line p_test CHANGING gt_result.
ENDFORM.

* เทียบไฟล์กับใบขายที่มีอยู่แล้ว อ่านอย่างเดียว
FORM compare_orders.
  DATA: ls_result TYPE ty_order_result,
        lv_bstnk  LIKE vbak-bstnk,
        lv_found  TYPE i.
  PERFORM collect_po.
  LOOP AT gt_po.
    lv_bstnk = gt_po-bstkd.
    CLEAR lv_found.
    SELECT vbeln FROM vbak INTO ls_result-vbeln
      WHERE kunnr = p_kunnr AND bstnk = lv_bstnk.
      ADD 1 TO lv_found.
      CLEAR ls_result-text.
      ls_result-type  = 'S'.
      ls_result-bstkd = gt_po-bstkd.
      ls_result-vdatu = gt_po-vdatu.
      PERFORM check_saved CHANGING ls_result.
      APPEND ls_result TO gt_result.
    ENDSELECT.
    IF lv_found = 0.
      CLEAR ls_result.
      ls_result-type  = 'E'.
      ls_result-bstkd = gt_po-bstkd.
      ls_result-vdatu = gt_po-vdatu.
      ls_result-text  = 'No order with this PO'.
      APPEND ls_result TO gt_result.
    ENDIF.
  ENDLOOP.
ENDFORM.

FORM show_result.
  DATA: ls_result TYPE ty_order_result,
        lv_saved  TYPE string.
  LOOP AT gt_result INTO ls_result.
    CLEAR lv_saved.
    IF ls_result-saved IS NOT INITIAL.
      lv_saved = |{ ls_result-saved DATE = ISO }|.
    ENDIF.
    WRITE: / |{ ls_result-type } { ls_result-bstkd WIDTH = 13 }| &
             |{ ls_result-vdatu DATE = ISO } { ls_result-vbeln ALPHA = OUT WIDTH = 11 }| &
             |{ lv_saved WIDTH = 11 }{ ls_result-text }|.
  ENDLOOP.
ENDFORM.
