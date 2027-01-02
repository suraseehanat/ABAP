REPORT zfir_credit_memo.
*----------------------------------------------------------------------*
* รายการใบลดหนี้ที่บัญชีลงเองใน FB75 พร้อมเลขที่ใบแจ้งหนี้เดิม
* ใช้ก่อนพิมพ์ใบลดหนี้ให้ลูกค้า
*----------------------------------------------------------------------*
INCLUDE zfir_credit_memo_top.
INCLUDE zfir_credit_memo_sel.

START-OF-SELECTION.
  PERFORM read_data.
  PERFORM build_output.
  PERFORM show_list.

  INCLUDE zfir_credit_memo_f01.
  INCLUDE zfir_credit_memo_t99.
