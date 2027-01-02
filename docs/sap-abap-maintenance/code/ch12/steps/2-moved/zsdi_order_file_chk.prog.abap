*----------------------------------------------------------------------*
* ตรรกะของโปรแกรมเดิม ย้ายออกมาเป็น FORM โดยยังไม่แก้ ไว้ให้ test เรียก
*----------------------------------------------------------------------*
FORM parse_line USING    pv_no    TYPE i
                         pv_text  TYPE string
                CHANGING ps_line  TYPE ty_order_line
                         pv_kind  TYPE c
                         pv_error TYPE string.
  DATA: lv_datum(10) TYPE c,
        lv_menge(20) TYPE c,
        lv_note(60)  TYPE c.
  CLEAR: ps_line, pv_kind, pv_error.
  CHECK pv_no > 1.                     " ข้ามหัวไฟล์
  SPLIT pv_text AT ';' INTO ps_line-bstkd lv_datum ps_line-matnr lv_menge lv_note.
  CONCATENATE lv_datum+6(4) lv_datum+3(2) lv_datum(2) INTO ps_line-vdatu.
  ps_line-menge = lv_menge.
  pv_kind = 'S'.
ENDFORM.

* ของเดิมไม่เคยถามว่า PO นี้มีใบขายหรือยัง
FORM check_po CHANGING ps_po TYPE ty_po.
  ps_po-action = 'C'.
ENDFORM.
