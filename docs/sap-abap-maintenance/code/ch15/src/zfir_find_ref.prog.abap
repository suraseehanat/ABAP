REPORT zfir_find_ref NO STANDARD PAGE HEADING LINE-SIZE 100.
*----------------------------------------------------------------------*
* หารายการค้างของลูกค้า จากบางส่วนของเลขอ้างอิง            2019/10/07
* 2028/03/21 เลิกต่อข้อความจากจอเข้าไปใน WHERE
*----------------------------------------------------------------------*
PARAMETERS: p_bukrs TYPE bsid-bukrs OBLIGATORY DEFAULT '1000',
            p_ref   TYPE c LENGTH 40 LOWER CASE.

DATA: gt_item  TYPE STANDARD TABLE OF bsid,
      gs_item  TYPE bsid,
      gv_count TYPE i,
      gv_like  TYPE string.

AT SELECTION-SCREEN.
  AUTHORITY-CHECK OBJECT 'F_BKPF_BUK'
    ID 'BUKRS' FIELD p_bukrs
    ID 'ACTVT' FIELD '03'.
  IF sy-subrc <> 0.
    MESSAGE 'You are not authorized for this company code' TYPE 'E'.
  ENDIF.

START-OF-SELECTION.
  CONCATENATE '%' p_ref '%' INTO gv_like.
  SELECT * FROM bsid INTO TABLE gt_item
    WHERE bukrs = p_bukrs AND xblnr LIKE gv_like.

  SORT gt_item BY bukrs kunnr belnr gjahr.
  LOOP AT gt_item INTO gs_item.
    WRITE: / gs_item-bukrs, gs_item-kunnr, gs_item-belnr, gs_item-gjahr,
             gs_item-xblnr, gs_item-shkzg, gs_item-dmbtr.
  ENDLOOP.
  DESCRIBE TABLE gt_item LINES gv_count.
  WRITE: / gv_count, 'items'.
