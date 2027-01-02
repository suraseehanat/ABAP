REPORT zsdr_open_order NO STANDARD PAGE HEADING LINE-SIZE 170.
*----------------------------------------------------------------------*
* ใบขายค้างส่ง                                            2014/06/09
* ให้ฝ่ายขายดูทุกเช้าว่าใบไหนยังส่งไม่ครบ
* 2017/03/21 เพิ่มมูลค่าค้างส่ง
* 2028/02/07 อ่านเฉพาะรายการที่ยังส่งไม่ครบ เลิก SELECT ใน LOOP
*----------------------------------------------------------------------*
TABLES: vbak, lips, kna1.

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

TYPES: BEGIN OF ty_item,
         vbeln  TYPE vbap-vbeln,
         posnr  TYPE vbap-posnr,
         vdatu  TYPE vbak-vdatu,
         kunnr  TYPE vbak-kunnr,
         matnr  TYPE vbap-matnr,
         arktx  TYPE vbap-arktx,
         kwmeng TYPE vbap-kwmeng,
         vrkme  TYPE vbap-vrkme,
         netwr  TYPE vbap-netwr,
         waerk  TYPE vbap-waerk,
       END OF ty_item.

DATA: gt_item TYPE STANDARD TABLE OF ty_item,
      gs_item TYPE ty_item,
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
  s_vdatu-high   = sy-datum + 14.
  APPEND s_vdatu.

START-OF-SELECTION.
  PERFORM get_orders.
  PERFORM show_list.

*----------------------------------------------------------------------*
FORM get_orders.
  SELECT vbap~vbeln vbap~posnr vbak~vdatu vbak~kunnr vbap~matnr vbap~arktx
         vbap~kwmeng vbap~vrkme vbap~netwr vbap~waerk
    INTO TABLE gt_item
    FROM vbak
    INNER JOIN vbap ON vbap~vbeln = vbak~vbeln
    INNER JOIN vbup ON vbup~vbeln = vbap~vbeln
                   AND vbup~posnr = vbap~posnr
    WHERE vbak~vkorg = p_vkorg
      AND vbak~kunnr IN s_kunnr
      AND vbak~vdatu IN s_vdatu
      AND vbup~lfsta <> 'C'.

  LOOP AT gt_item INTO gs_item.
    CLEAR gt_list.
    SELECT * FROM lips
      WHERE vgbel = gs_item-vbeln
        AND vgpos = gs_item-posnr.
      ADD lips-lfimg TO gt_list-dlvqty.
    ENDSELECT.

    SELECT SINGLE * FROM kna1
      WHERE kunnr = gs_item-kunnr.

    gt_list-vbeln  = gs_item-vbeln.
    gt_list-posnr  = gs_item-posnr.
    gt_list-vdatu  = gs_item-vdatu.
    gt_list-kunnr  = gs_item-kunnr.
    gt_list-name1  = kna1-name1.
    gt_list-matnr  = gs_item-matnr.
    gt_list-arktx  = gs_item-arktx.
    gt_list-kwmeng = gs_item-kwmeng.
    gt_list-opnqty = gs_item-kwmeng - gt_list-dlvqty.
    gt_list-vrkme  = gs_item-vrkme.
    gt_list-opnval = gs_item-netwr * gt_list-opnqty / gs_item-kwmeng.
    gt_list-waerk  = gs_item-waerk.
    IF gs_item-vdatu < sy-datum.
      gt_list-late = sy-datum - gs_item-vdatu.
    ENDIF.
    APPEND gt_list.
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
    'DLVQTY' 'Delivered'   ' ',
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
