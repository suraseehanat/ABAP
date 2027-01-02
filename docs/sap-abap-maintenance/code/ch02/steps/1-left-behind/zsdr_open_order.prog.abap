REPORT zsdr_open_order NO STANDARD PAGE HEADING LINE-SIZE 170.
*----------------------------------------------------------------------*
* ใบขายค้างส่ง                                            2014/06/09
* ให้ฝ่ายขายดูทุกเช้าว่าใบไหนยังส่งไม่ครบ
* 2017/03/21 เพิ่มมูลค่าค้างส่ง
*----------------------------------------------------------------------*
TABLES: vbak, vbap, vbup, lips, kna1.

TYPE-POOLS slis.

DATA: BEGIN OF gt_list OCCURS 0,
        vbeln LIKE vbap-vbeln,
        posnr LIKE vbap-posnr,
        vdatu LIKE vbak-vdatu,
        late  TYPE i,
        kunnr LIKE vbak-kunnr,
        name1 LIKE kna1-name1,
        matnr LIKE vbap-matnr,
        arktx LIKE vbap-arktx,
        kwmeng LIKE vbap-kwmeng,
        dlvqty LIKE vbap-kwmeng,
        opnqty LIKE vbap-kwmeng,
        vrkme LIKE vbap-vrkme,
        opnval LIKE vbap-netwr,
        waerk LIKE vbap-waerk,
      END OF gt_list.

DATA: gt_vbak TYPE STANDARD TABLE OF vbak WITH HEADER LINE,
      gt_vbap TYPE STANDARD TABLE OF vbap WITH HEADER LINE,
      gt_fcat TYPE slis_t_fieldcat_alv WITH HEADER LINE.

SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME.
PARAMETERS     p_vkorg LIKE vbak-vkorg OBLIGATORY DEFAULT '1000'.
SELECT-OPTIONS s_kunnr FOR vbak-kunnr.
SELECT-OPTIONS s_vdatu FOR vbak-vdatu.
SELECTION-SCREEN END OF BLOCK b1.

INITIALIZATION.
  s_vdatu-sign   = 'I'.
  s_vdatu-option = 'BT'.
  s_vdatu-low    = '20140101'.
  s_vdatu-high   = sy-datum + 30.
  APPEND s_vdatu.

START-OF-SELECTION.
  PERFORM get_orders.
  PERFORM show_list.

*----------------------------------------------------------------------*
FORM get_orders.
  SELECT * FROM vbak INTO TABLE gt_vbak
    WHERE vkorg = p_vkorg
      AND kunnr IN s_kunnr
      AND vdatu IN s_vdatu.

  LOOP AT gt_vbak.
    SELECT * FROM vbap INTO TABLE gt_vbap
      WHERE vbeln = gt_vbak-vbeln.

    LOOP AT gt_vbap.
      CLEAR gt_list.
      SELECT SINGLE * FROM vbup
        WHERE vbeln = gt_vbap-vbeln
          AND posnr = gt_vbap-posnr.
      CHECK vbup-lfsta <> 'C'.

      SELECT * FROM lips
        WHERE vgbel = gt_vbap-vbeln
          AND vgpos = gt_vbap-posnr.
        ADD lips-lfimg TO gt_list-dlvqty.
      ENDSELECT.

      SELECT SINGLE * FROM kna1
        WHERE kunnr = gt_vbak-kunnr.

      gt_list-vbeln  = gt_vbap-vbeln.
      gt_list-posnr  = gt_vbap-posnr.
      gt_list-vdatu  = gt_vbak-vdatu.
      gt_list-kunnr  = gt_vbak-kunnr.
      gt_list-name1  = kna1-name1.
      gt_list-matnr  = gt_vbap-matnr.
      gt_list-arktx  = gt_vbap-arktx.
      gt_list-kwmeng = gt_vbap-kwmeng.
      gt_list-opnqty = gt_vbap-kwmeng - gt_list-dlvqty.
      gt_list-vrkme  = gt_vbap-vrkme.
      gt_list-opnval = gt_vbap-netwr * gt_list-opnqty / gt_vbap-kwmeng.
      gt_list-waerk  = gt_vbap-waerk.
      IF gt_vbak-vdatu < sy-datum.
        gt_list-late = sy-datum - gt_vbak-vdatu.
      ENDIF.
      APPEND gt_list.
    ENDLOOP.
  ENDLOOP.
  SORT gt_list BY vdatu vbeln posnr.
ENDFORM.

*----------------------------------------------------------------------*
FORM show_list.
  PERFORM add_column USING:
    'VBELN'  'Order'       ' ',
    'POSNR'  'Item'        ' ',
    'VDATU'  'Req. date'   ' ',
    'LATE'   'Days late'   ' ',
    'KUNNR'  'Customer'    ' ',
    'NAME1'  'Name'        ' ',
    'MATNR'  'Material'    ' ',
    'KWMENG' 'Ordered'     ' ',
    'DLVQTY' 'Delivary'    ' ',
    'OPNQTY' 'Open'        ' ',
    'VRKME'  'SU'          ' ',
    'OPNVAL' 'Open value'  'X',
    'WAERK'  'Curr.'       ' '.

  CALL FUNCTION 'REUSE_ALV_GRID_DISPLAY'
    EXPORTING
      i_callback_program = sy-repid
      it_fieldcat        = gt_fcat[]
      i_save             = 'A'
    TABLES
      t_outtab           = gt_list
    EXCEPTIONS
      program_error      = 1
      OTHERS             = 2.
  IF sy-subrc <> 0.
    MESSAGE 'List cannot be displayed' TYPE 'E'.
  ENDIF.
ENDFORM.

*----------------------------------------------------------------------*
FORM add_column USING pv_field pv_text pv_sum.
  CLEAR gt_fcat.
  gt_fcat-fieldname = pv_field.
  gt_fcat-tabname   = 'GT_LIST'.
  gt_fcat-seltext_m = pv_text.
  gt_fcat-do_sum    = pv_sum.
  APPEND gt_fcat.
ENDFORM.
