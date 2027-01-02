REPORT zsdr_open_order NO STANDARD PAGE HEADING LINE-SIZE 170.
*----------------------------------------------------------------------*
* ใบขายค้างส่ง                                            2014/06/09
* ให้ฝ่ายขายดูทุกเช้าว่าใบไหนยังส่งไม่ครบ
* 2017/03/21 เพิ่มมูลค่าค้างส่ง
* 2028/02/07 อ่านเฉพาะรายการที่ยังส่งไม่ครบ เลิก SELECT ใน LOOP
* 2028/02/10 เพิ่มวันที่ยืนยันส่ง ยอดรวมต่อลูกค้า คลิกเลขใบเปิด VA03
*----------------------------------------------------------------------*
TABLES vbak.

TYPE-POOLS slis.

DATA: BEGIN OF gt_list OCCURS 0,
        vbeln LIKE vbap-vbeln,
        posnr LIKE vbap-posnr,
        vdatu LIKE vbak-vdatu,
        edatu LIKE vbep-edatu,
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
       END OF ty_item,
       BEGIN OF ty_delivery,
         vbelv TYPE vbfa-vbelv,
         posnv TYPE vbfa-posnv,
         vbeln TYPE lips-vbeln,
         posnr TYPE lips-posnr,
         lfimg TYPE lips-lfimg,
       END OF ty_delivery,
       BEGIN OF ty_schedule,
         vbeln TYPE vbep-vbeln,
         posnr TYPE vbep-posnr,
         etenr TYPE vbep-etenr,
         edatu TYPE vbep-edatu,
       END OF ty_schedule,
       BEGIN OF ty_customer,
         kunnr TYPE kna1-kunnr,
         name1 TYPE kna1-name1,
       END OF ty_customer.

DATA: gt_item TYPE STANDARD TABLE OF ty_item,
      gs_item TYPE ty_item,
      gt_delivery TYPE SORTED TABLE OF ty_delivery
                  WITH NON-UNIQUE KEY vbelv posnv,
      gs_delivery TYPE ty_delivery,
      gt_schedule TYPE SORTED TABLE OF ty_schedule
                  WITH UNIQUE KEY vbeln posnr etenr,
      gs_schedule TYPE ty_schedule,
      gt_customer TYPE HASHED TABLE OF ty_customer
                  WITH UNIQUE KEY kunnr,
      gs_customer TYPE ty_customer,
      gt_fcat TYPE slis_t_fieldcat_alv WITH HEADER LINE,
      gt_sort TYPE slis_t_sortinfo_alv WITH HEADER LINE.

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

  IF gt_item IS INITIAL.
    RETURN.
  ENDIF.

  SELECT vbfa~vbelv vbfa~posnv lips~vbeln lips~posnr lips~lfimg
    INTO TABLE gt_delivery
    FROM vbfa
    INNER JOIN lips ON lips~vbeln = vbfa~vbeln
                   AND lips~posnr = vbfa~posnn
    FOR ALL ENTRIES IN gt_item
    WHERE vbfa~vbelv = gt_item-vbeln
      AND vbfa~posnv = gt_item-posnr
      AND vbfa~vbtyp_n IN ('J', 'T').

  SELECT vbeln posnr etenr edatu
    INTO TABLE gt_schedule
    FROM vbep
    FOR ALL ENTRIES IN gt_item
    WHERE vbeln = gt_item-vbeln
      AND posnr = gt_item-posnr
      AND bmeng > 0.

  SELECT kunnr name1
    INTO TABLE gt_customer
    FROM kna1
    FOR ALL ENTRIES IN gt_item
    WHERE kunnr = gt_item-kunnr.

  LOOP AT gt_item INTO gs_item.
    CLEAR: gt_list, gs_customer.
    LOOP AT gt_delivery INTO gs_delivery
      WHERE vbelv = gs_item-vbeln
        AND posnv = gs_item-posnr.
      ADD gs_delivery-lfimg TO gt_list-dlvqty.
    ENDLOOP.

*   งวดสุดท้ายที่ยืนยัน ไม่มีงวดไหนยืนยันเลย ช่องจะว่าง
    LOOP AT gt_schedule INTO gs_schedule
      WHERE vbeln = gs_item-vbeln
        AND posnr = gs_item-posnr.
      IF gs_schedule-edatu > gt_list-edatu.
        gt_list-edatu = gs_schedule-edatu.
      ENDIF.
    ENDLOOP.

    READ TABLE gt_customer INTO gs_customer
      WITH TABLE KEY kunnr = gs_item-kunnr.

    gt_list-vbeln  = gs_item-vbeln.
    gt_list-posnr  = gs_item-posnr.
    gt_list-vdatu  = gs_item-vdatu.
    gt_list-kunnr  = gs_item-kunnr.
    gt_list-name1  = gs_customer-name1.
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
    'EDATU'  'Conf. date'  ' ',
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

  PERFORM add_sort USING:
    'KUNNR' 'X',
    'VDATU' ' ',
    'VBELN' ' ',
    'POSNR' ' '.

  CALL FUNCTION 'REUSE_ALV_GRID_DISPLAY'
    EXPORTING
      i_callback_program      = sy-repid
      i_callback_user_command = 'USER_COMMAND'
      it_fieldcat             = gt_fcat[]
      it_sort                 = gt_sort[]
      i_save                  = 'A'
    TABLES
      t_outtab                = gt_list
    EXCEPTIONS
      program_error           = 1
      OTHERS                  = 2.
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
  CASE pv_field.
    WHEN 'KWMENG' OR 'DLVQTY' OR 'OPNQTY'.
      gt_fcat-qfieldname = 'VRKME'.
    WHEN 'OPNVAL'.
      gt_fcat-cfieldname = 'WAERK'.
    WHEN 'VBELN'.
      gt_fcat-hotspot = 'X'.
  ENDCASE.
  APPEND gt_fcat.
ENDFORM.

*----------------------------------------------------------------------*
FORM add_sort USING pv_field pv_subtotal.
  CLEAR gt_sort.
  gt_sort-spos      = lines( gt_sort[] ) + 1.
  gt_sort-fieldname = pv_field.
  gt_sort-tabname   = 'GT_LIST'.
  gt_sort-up        = 'X'.
  gt_sort-subtot    = pv_subtotal.
  APPEND gt_sort.
ENDFORM.

*----------------------------------------------------------------------*
* ALV เรียก FORM นี้เอง เมื่อมีคนคลิกหรือดับเบิลคลิกในรายการ
FORM user_command USING r_ucomm     LIKE sy-ucomm
                        rs_selfield TYPE slis_selfield.
  IF r_ucomm <> '&IC1' OR rs_selfield-fieldname <> 'VBELN'.
    RETURN.
  ENDIF.
  READ TABLE gt_list INDEX rs_selfield-tabindex.
  IF sy-subrc = 0.
    PERFORM display_order USING gt_list-vbeln.
  ENDIF.
ENDFORM.

*----------------------------------------------------------------------*
FORM display_order USING pv_vbeln LIKE vbak-vbeln.
  SET PARAMETER ID 'AUN' FIELD pv_vbeln.
  TRY.
      CALL TRANSACTION 'VA03' WITH AUTHORITY-CHECK AND SKIP FIRST SCREEN.
    CATCH cx_sy_authorization_error.
      MESSAGE 'No authorization for VA03' TYPE 'S' DISPLAY LIKE 'E'.
  ENDTRY.
ENDFORM.
