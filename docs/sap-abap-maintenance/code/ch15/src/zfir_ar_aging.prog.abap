REPORT zfir_ar_aging NO STANDARD PAGE HEADING LINE-SIZE 170.
*----------------------------------------------------------------------*
* อายุลูกหนี้ ณ วันที่ที่เลือก                                2015/11/02
* ช่วงอายุนับเป็นวัน จากวันครบกำหนดถึงวันที่ที่เลือก
* 2018/08/14 เลือกตามผู้ดูแลลูกหนี้ได้
* 2028/03/13 นับจากวันครบกำหนดแทนวันที่ลงบัญชี เพิ่มช่อง Not due
* 2028/03/20 ตรวจสิทธิ์ของคนรันก่อนอ่านข้อมูล ขาดสิทธิ์แล้วหยุด
*----------------------------------------------------------------------*
INCLUDE zfir_ar_aging_top.
INCLUDE zfir_ar_aging_sel.

INITIALIZATION.
* ค่าตั้งต้นคือวันสิ้นเดือนที่แล้ว
  p_keyda      = sy-datum.
  p_keyda+6(2) = '01'.
  p_keyda      = p_keyda - 1.

AT SELECTION-SCREEN.
  PERFORM read_rights.
  PERFORM find_missing_right CHANGING gv_missing.
  IF gv_missing IS NOT INITIAL.
    MESSAGE gv_missing TYPE 'E'.
  ENDIF.

START-OF-SELECTION.
  PERFORM read_items.
  PERFORM set_sign_and_days.
  PERFORM build_aging.
  IF p_items = 'X'.
    PERFORM show_items.
  ELSE.
    PERFORM show_aging.
  ENDIF.

  INCLUDE zfir_ar_aging_f01.
  INCLUDE zfir_ar_aging_t99.
