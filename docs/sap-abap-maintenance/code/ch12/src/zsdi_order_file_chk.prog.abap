*----------------------------------------------------------------------*
* การตัดสินใจทั้งหมด ไม่แตะไฟล์และฐานข้อมูล จึงทดสอบได้ตรง ๆ
*----------------------------------------------------------------------*
* หนึ่งบรรทัดของไฟล์ pv_kind ว่าง = ข้าม  S = ใช้ได้  E = เสีย เหตุอยู่ใน pv_error
FORM parse_line USING    pv_no    TYPE i
                         pv_text  TYPE string
                CHANGING ps_line  TYPE ty_order_line
                         pv_kind  TYPE c
                         pv_error TYPE string.
  DATA: lv_text  TYPE string,
        lv_date  TYPE string,
        lv_menge TYPE string,
        lv_note  TYPE string,
        lv_bom   TYPE c LENGTH 1.
  CLEAR: ps_line, pv_kind, pv_error.
  lv_text = pv_text.
  lv_bom  = cl_abap_conv_in_ce=>uccp( 'FEFF' ).
  REPLACE ALL OCCURRENCES OF lv_bom IN lv_text WITH ``.
  IF lv_text IS INITIAL OR lv_text CO ' ;' OR lv_text CP 'PO_NO;*'.
    RETURN.                            " ว่าง มีแต่ตัวคั่น หรือเป็นหัว
  ENDIF.
  SPLIT lv_text AT ';' INTO ps_line-bstkd lv_date ps_line-matnr lv_menge lv_note.
  pv_kind = 'E'.
  IF ps_line-bstkd IS INITIAL OR ps_line-matnr IS INITIAL OR lv_menge IS INITIAL.
    pv_error = |Line { pv_no }: PO, material or quantity is missing|.
    RETURN.
  ENDIF.
  PERFORM date_from_file USING lv_date CHANGING ps_line-vdatu.
  IF ps_line-vdatu IS INITIAL.
    pv_error = |Line { pv_no }: { lv_date } is not a date DD/MM/YYYY|.
    RETURN.
  ENDIF.
  IF NOT matches( val = lv_menge regex = '\d+(\.\d+)?' ).
    pv_error = |Line { pv_no }: { lv_menge } is not a quantity|.
    RETURN.
  ENDIF.
  ps_line-menge = lv_menge.
  pv_kind = 'S'.
ENDFORM.

FORM date_from_file USING    pv_text TYPE string
                    CHANGING pv_date TYPE d.
  CLEAR pv_date.
  CHECK matches( val = pv_text regex = '\d\d/\d\d/\d{4}' ).
  pv_date = pv_text+6(4) && pv_text+3(2) && pv_text(2).
  CALL FUNCTION 'DATE_CHECK_PLAUSIBILITY'
    EXPORTING
      date                      = pv_date
    EXCEPTIONS
      plausibility_check_failed = 1
      OTHERS                    = 2.
  IF sy-subrc <> 0.
    CLEAR pv_date.
  ENDIF.
ENDFORM.

* PO นี้เคยได้ใบขายแล้วหรือยัง ดู log ของเราก่อน แล้วดูใบขายจริง
FORM check_po CHANGING ps_po TYPE ty_po.
  DATA: ls_log  TYPE zsdt_file_log,
        ls_vbak TYPE ty_known.
  ps_po-action = 'C'.
  IF ps_po-error IS NOT INITIAL.       " บรรทัดเดียวเสีย พักทั้ง PO
    ps_po-action = 'A'.
    ps_po-text   = ps_po-error.
  ENDIF.
  READ TABLE gt_log INTO ls_log WITH KEY bstkd = ps_po-bstkd.
  IF sy-subrc = 0.
    ps_po-vbeln = ls_log-vbeln.
    IF ls_log-hash = ps_po-hash AND ps_po-error IS INITIAL.
      ps_po-action = 'S'.
    ELSE.
      ps_po-action = 'A'.
      ps_po-text   = 'exists, the file has changed since'.
    ENDIF.
    RETURN.
  ENDIF.
  READ TABLE gt_vbak INTO ls_vbak WITH KEY bstnk = ps_po-bstnk.
  IF sy-subrc = 0.
    ps_po-vbeln  = ls_vbak-vbeln.
    ps_po-action = 'A'.
    ps_po-text   = 'exists, but not in the log'.
  ENDIF.
ENDFORM.
