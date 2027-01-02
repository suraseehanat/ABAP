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
        lv_datum(10) TYPE c.
  LOOP AT gt_file INTO lv_line FROM 2.
    CLEAR gt_line.
    SPLIT lv_line AT ';' INTO gt_line-bstkd lv_datum gt_line-matnr gt_line-menge gt_line-text.
    CONCATENATE lv_datum+6(4) lv_datum+3(2) lv_datum(2) INTO gt_line-vdatu.
    APPEND gt_line.
  ENDLOOP.
ENDFORM.

*----------------------------------------------------------------------*
* หนึ่ง PO ต่อหนึ่งใบขาย
*----------------------------------------------------------------------*
FORM key_orders.
  LOOP AT gt_line.
    gt_po-bstkd = gt_line-bstkd.
    COLLECT gt_po.
  ENDLOOP.
  LOOP AT gt_po.
    PERFORM build_order USING gt_po-bstkd.
    PERFORM call_va01.
    ADD 1 TO gv_sent.
  ENDLOOP.
  WRITE: / gv_sent, 'orders sent to VA01'.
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

* 2015/02/11 ไม่มีตัวคั่น ไม่ต้องสนว่าใครใช้จุดหรือขีด
FORM date_to_screen USING pv_datum TYPE d CHANGING pv_fval.
  CONCATENATE pv_datum+6(2) pv_datum+4(2) pv_datum(4) INTO pv_fval.
ENDFORM.

FORM quantity_to_screen USING pv_menge CHANGING pv_fval.
  pv_fval = pv_menge.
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

FORM call_va01.
  CALL TRANSACTION 'VA01' USING gt_bdc MODE p_mode UPDATE 'A'.
ENDFORM.
