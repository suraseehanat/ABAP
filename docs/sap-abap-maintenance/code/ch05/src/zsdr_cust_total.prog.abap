REPORT zsdr_cust_total NO STANDARD PAGE HEADING LINE-SIZE 100.
*----------------------------------------------------------------------*
* มูลค่าค้างส่งต่อลูกค้า                                       2012/11/05
* 2019/08/14 ข้ามรายการที่ส่งครบแล้ว จะได้ไม่ต้องนับใบส่งของ
* 2028/01/17 ล้างมูลค่าของรายการก่อนหน้า ก่อนคิดรายการถัดไป
*----------------------------------------------------------------------*
TABLES vbak.

TYPE-POOLS slis.

TYPES: BEGIN OF ty_total,
         kunnr  TYPE vbak-kunnr,
         name1  TYPE kna1-name1,
         opnval TYPE vbak-netwr,
         waerk  TYPE vbak-waerk,
       END OF ty_total.

DATA: gt_total  TYPE STANDARD TABLE OF ty_total,
      gs_total  TYPE ty_total,
      gt_kna1   TYPE STANDARD TABLE OF kna1,
      gs_kna1   TYPE kna1,
      gt_vbak   TYPE STANDARD TABLE OF vbak,
      gs_vbak   TYPE vbak,
      gt_vbap   TYPE STANDARD TABLE OF vbap,
      gs_vbap   TYPE vbap,
      gt_vbup   TYPE STANDARD TABLE OF vbup,
      gs_vbup   TYPE vbup,
      gt_lips   TYPE STANDARD TABLE OF lips,
      gs_lips   TYPE lips,
      gt_fcat   TYPE slis_t_fieldcat_alv,
      gs_fcat   TYPE slis_fieldcat_alv,
      gv_opnval TYPE vbap-netwr.

SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME.
PARAMETERS     p_vkorg LIKE vbak-vkorg OBLIGATORY DEFAULT '1000'.
SELECT-OPTIONS s_kunnr FOR vbak-kunnr.
SELECT-OPTIONS s_vdatu FOR vbak-vdatu.
SELECTION-SCREEN END OF BLOCK b1.

INITIALIZATION.
  s_vdatu-sign   = 'I'.
  s_vdatu-option = 'BT'.
  s_vdatu-low    = '20140101'.
  s_vdatu-high   = sy-datum + 14.
  APPEND s_vdatu.

START-OF-SELECTION.
  PERFORM read_orders.
  IF gt_vbak IS NOT INITIAL.
    PERFORM add_up.
    PERFORM show_result.
  ENDIF.

*----------------------------------------------------------------------*
FORM read_orders.
  SELECT * FROM vbak INTO TABLE gt_vbak
    WHERE vkorg = p_vkorg
      AND kunnr IN s_kunnr
      AND vdatu IN s_vdatu.
  IF gt_vbak IS INITIAL.
    PERFORM nothing_open.
    RETURN.
  ENDIF.

  SELECT * FROM vbap INTO TABLE gt_vbap
    FOR ALL ENTRIES IN gt_vbak WHERE vbeln = gt_vbak-vbeln.
  SELECT * FROM vbup INTO TABLE gt_vbup
    FOR ALL ENTRIES IN gt_vbak WHERE vbeln = gt_vbak-vbeln.
  SELECT * FROM lips INTO TABLE gt_lips
    FOR ALL ENTRIES IN gt_vbak WHERE vgbel = gt_vbak-vbeln.
  SELECT * FROM kna1 INTO TABLE gt_kna1
    FOR ALL ENTRIES IN gt_vbak WHERE kunnr = gt_vbak-kunnr.
  SORT gt_kna1 BY kunnr.
  SORT gt_vbak BY vbeln.
  SORT gt_vbap BY vbeln posnr.
ENDFORM.

*----------------------------------------------------------------------*
FORM add_up.
  LOOP AT gt_kna1 INTO gs_kna1.
    CLEAR gs_total.
    gs_total-kunnr = gs_kna1-kunnr.
    gs_total-name1 = gs_kna1-name1.
    LOOP AT gt_vbak INTO gs_vbak WHERE kunnr = gs_kna1-kunnr.
      gs_total-waerk = gs_vbak-waerk.
      LOOP AT gt_vbap INTO gs_vbap WHERE vbeln = gs_vbak-vbeln.
        CLEAR gv_opnval.
        READ TABLE gt_vbup INTO gs_vbup
          WITH KEY vbeln = gs_vbap-vbeln posnr = gs_vbap-posnr.
        IF gs_vbup-lfsta <> 'C'.
          PERFORM open_value.
        ENDIF.
        gs_total-opnval = gs_total-opnval + gv_opnval.
      ENDLOOP.
    ENDLOOP.
    APPEND gs_total TO gt_total.
  ENDLOOP.
  DELETE gt_total WHERE opnval = 0.
ENDFORM.

*----------------------------------------------------------------------*
FORM open_value.
  DATA lv_dlvqty TYPE vbap-kwmeng.

  LOOP AT gt_lips INTO gs_lips
    WHERE vgbel = gs_vbap-vbeln AND vgpos = gs_vbap-posnr.
    lv_dlvqty = lv_dlvqty + gs_lips-lfimg.
  ENDLOOP.
  gv_opnval = gs_vbap-netwr * ( gs_vbap-kwmeng - lv_dlvqty ) / gs_vbap-kwmeng.
ENDFORM.

*----------------------------------------------------------------------*
FORM show_result.
  IF gt_total IS INITIAL.
    PERFORM nothing_open.
    RETURN.
  ENDIF.
  IF sy-batch = 'X'.
    PERFORM write_list.
  ELSE.
    PERFORM show_list.
  ENDIF.
ENDFORM.

*----------------------------------------------------------------------*
FORM nothing_open.
  MESSAGE 'No open orders' TYPE 'S'.
ENDFORM.

*----------------------------------------------------------------------*
FORM write_list.
  LOOP AT gt_total INTO gs_total.
    WRITE: / gs_total-kunnr, gs_total-opnval CURRENCY gs_total-waerk, gs_total-waerk.
  ENDLOOP.
ENDFORM.

*----------------------------------------------------------------------*
FORM show_list.
  PERFORM add_column USING:
    'KUNNR'  'Customer'   ' ',
    'NAME1'  'Name'       ' ',
    'OPNVAL' 'Open value' 'X',
    'WAERK'  'Curr.'      ' '.

  CALL FUNCTION 'REUSE_ALV_GRID_DISPLAY'
    EXPORTING
      i_callback_program = sy-repid
      it_fieldcat        = gt_fcat
      i_save             = 'A'
    TABLES
      t_outtab           = gt_total
    EXCEPTIONS
      program_error      = 1
      OTHERS             = 2.
  IF sy-subrc <> 0.
    MESSAGE 'List cannot be displayed' TYPE 'E'.
  ENDIF.
ENDFORM.

*----------------------------------------------------------------------*
FORM add_column USING pv_field pv_text pv_sum.
  CLEAR gs_fcat.
  gs_fcat-fieldname = pv_field.
  gs_fcat-tabname   = 'GT_TOTAL'.
  gs_fcat-seltext_m = pv_text.
  gs_fcat-do_sum    = pv_sum.
  APPEND gs_fcat TO gt_fcat.
ENDFORM.

INCLUDE zsdr_cust_total_t99.
