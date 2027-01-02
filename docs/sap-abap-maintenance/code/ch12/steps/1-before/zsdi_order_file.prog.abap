REPORT zsdi_order_file NO STANDARD PAGE HEADING LINE-SIZE 170.
*----------------------------------------------------------------------*
* งานกลางคืน สร้างใบขายจากไฟล์ของลูกค้าบน server         2019/05/14
* ไฟล์ = PO;วันขอรับ DD/MM/YYYY;วัสดุ;จำนวน;หมายเหตุ บรรทัดแรกเป็นหัว
* 2028/02/24 สร้างใบขายด้วย ZSDB_ORDER_CREATE แทนการคีย์ VA01
*----------------------------------------------------------------------*
INCLUDE zsdb_order_types.

DATA: gv_file      TYPE string,
      gv_text      TYPE string,
      gv_datum(10) TYPE c,
      gv_menge(20) TYPE c,
      gv_note(60)  TYPE c,
      gt_order     TYPE ty_order_lines,
      gs_line      TYPE ty_order_line,
      gs_last      TYPE ty_order_line,
      gt_result    TYPE ty_order_results,
      gs_result    TYPE ty_order_result,
      gt_list      TYPE ty_order_results.

PARAMETERS: p_date  LIKE sy-datum OBLIGATORY,
            p_kunnr LIKE vbak-kunnr OBLIGATORY DEFAULT '0000200001'.

START-OF-SELECTION.
  CONCATENATE '/interface/S4P/orders/in/bom_' p_date '.csv' INTO gv_file.
  OPEN DATASET gv_file FOR INPUT IN TEXT MODE ENCODING DEFAULT.
  DO.
    READ DATASET gv_file INTO gv_text.
    IF sy-subrc <> 0.
      EXIT.
    ENDIF.
    CHECK sy-index > 1.                " ข้ามหัวไฟล์
    CLEAR gs_line.
    SPLIT gv_text AT ';' INTO gs_line-bstkd gv_datum gs_line-matnr gv_menge gv_note.
    CONCATENATE gv_datum+6(4) gv_datum+3(2) gv_datum(2) INTO gs_line-vdatu.
    gs_line-menge = gv_menge.
    gs_line-kunnr = p_kunnr.
    IF gt_order IS NOT INITIAL AND gs_line-bstkd <> gs_last-bstkd.
      PERFORM create_order.            " ขึ้น PO ใหม่ ส่งใบก่อนหน้า
    ENDIF.
    APPEND gs_line TO gt_order.
    gs_last = gs_line.
  ENDDO.
  CLOSE DATASET gv_file.
  PERFORM create_order.                " ใบสุดท้าย
  PERFORM show_list.

FORM create_order.
  PERFORM create_orders USING gt_order space CHANGING gt_result.
  READ TABLE gt_result INTO gs_result INDEX 1.
  IF gs_result-type = 'E'.
    MESSAGE gs_result-text TYPE 'E'.
  ENDIF.
  APPEND gs_result TO gt_list.
  CLEAR gt_order.
ENDFORM.

FORM show_list.
  LOOP AT gt_list INTO gs_result.
    WRITE: / gs_result-bstkd(20), gs_result-vbeln.
  ENDLOOP.
  MESSAGE |{ lines( gt_list ) } orders created| TYPE 'S'.
ENDFORM.

  INCLUDE zsdb_order_create.
