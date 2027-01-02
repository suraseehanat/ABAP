REPORT zmmr_open_po NO STANDARD PAGE HEADING LINE-SIZE 110 LINE-COUNT 65.
*----------------------------------------------------------------------*
* ใบสั่งซื้อค้างรับ แยกตามผู้ขาย                              2006/03/20
* ให้จัดซื้อใช้ตามของ พิมพ์ออกกระดาษทุกเช้า
* 2008/11/04 เพิ่มยอดเลยกำหนด กับยังไม่ถึงกำหนด ท้ายรายการ
* 2011/08/15 ไม่แสดงบรรทัดที่รับครบแล้ว
*----------------------------------------------------------------------*
TABLES: ekko, ekpo, eket, ekbe, lfa1.

DATA: BEGIN OF gt_list OCCURS 0,
        lifnr  LIKE ekko-lifnr,
        ebeln  LIKE ekpo-ebeln,
        ebelp  LIKE ekpo-ebelp,
        txz01  LIKE ekpo-txz01,
        eindt  LIKE eket-eindt,
        menge  LIKE ekpo-menge,
        rcvqty LIKE ekpo-menge,
        opnqty LIKE ekpo-menge,
        meins  LIKE ekpo-meins,
        netwr  LIKE ekpo-netwr,
        opnval LIKE ekpo-netwr,
      END OF gt_list.

DATA gt_lfa1 LIKE lfa1 OCCURS 0 WITH HEADER LINE.

DATA: gv_vsum LIKE ekpo-netwr,
      gv_late LIKE ekpo-netwr,
      gv_wait LIKE ekpo-netwr.

FIELD-SYMBOLS <sum> LIKE gv_vsum.

DEFINE put_total.
  write: / &1, 82(14) &2.
END-OF-DEFINITION.

PARAMETERS     p_ekorg LIKE ekko-ekorg OBLIGATORY DEFAULT '1000'.
SELECT-OPTIONS s_lifnr FOR ekko-lifnr.
SELECT-OPTIONS s_bedat FOR ekko-bedat.

TOP-OF-PAGE.
  WRITE: / 'Open purchase orders by vendor', 82 sy-datum.
  ULINE.
  WRITE: / 'PO', 13 'Item', 20 'Short text', 46 'Deliv. date', 64 'Open qty',
           76 'Un', 86 'Open value'.
  ULINE.

START-OF-SELECTION.
  PERFORM read_orders.
  PERFORM read_vendors TABLES gt_list gt_lfa1.
  PERFORM print_list.
  PERFORM print_totals.

*----------------------------------------------------------------------*
FORM read_orders.
  SELECT * FROM ekko
    WHERE ekorg = p_ekorg
      AND bstyp = 'F'
      AND lifnr IN s_lifnr
      AND bedat IN s_bedat.
    SELECT * FROM ekpo
      WHERE ebeln = ekko-ebeln
        AND loekz = space
        AND elikz = space.
      CHECK ekpo-menge > 0.
      CLEAR: gt_list, eket.
      MOVE-CORRESPONDING ekko TO gt_list.
      MOVE-CORRESPONDING ekpo TO gt_list.
      SELECT SINGLE * FROM eket
        WHERE ebeln = ekpo-ebeln
          AND ebelp = ekpo-ebelp
          AND etenr = '0001'.
      gt_list-eindt = eket-eindt.
      PERFORM read_received USING ekpo-ebeln ekpo-ebelp
                            CHANGING gt_list-rcvqty.
      gt_list-opnqty = gt_list-menge - gt_list-rcvqty.
      gt_list-opnval = gt_list-netwr * gt_list-opnqty / gt_list-menge.
      CHECK gt_list-opnqty > 0.
      APPEND gt_list.
    ENDSELECT.
  ENDSELECT.
ENDFORM.

*----------------------------------------------------------------------*
FORM read_received USING    p_ebeln p_ebelp
                   CHANGING p_rcvqty.
  CLEAR p_rcvqty.
  SELECT * FROM ekbe
    WHERE ebeln = p_ebeln
      AND ebelp = p_ebelp
      AND vgabe = '1'.
    IF ekbe-shkzg = 'H'.
      SUBTRACT ekbe-menge FROM p_rcvqty.
    ELSE.
      ADD ekbe-menge TO p_rcvqty.
    ENDIF.
  ENDSELECT.
ENDFORM.

*----------------------------------------------------------------------*
FORM read_vendors TABLES pt_list STRUCTURE gt_list
                         pt_lfa1 STRUCTURE lfa1.
  LOOP AT pt_list.
    READ TABLE pt_lfa1 WITH KEY lifnr = pt_list-lifnr.
    IF sy-subrc = 0.
      CONTINUE.
    ENDIF.
    SELECT SINGLE * FROM lfa1
      WHERE lifnr = pt_list-lifnr.
    CHECK sy-subrc = 0.
    APPEND lfa1 TO pt_lfa1.
  ENDLOOP.
  SORT pt_lfa1 BY lifnr.
ENDFORM.

*----------------------------------------------------------------------*
FORM print_list.
  IF gt_list[] IS INITIAL.
    WRITE / 'No open purchase orders'.
    EXIT.
  ENDIF.

  SORT gt_list BY lifnr ebeln ebelp.
  LOOP AT gt_list.
    AT NEW lifnr.
      PERFORM print_vendor USING gt_list-lifnr.
    ENDAT.
    PERFORM print_item.
    ADD gt_list-opnval TO gv_vsum.
    AT END OF lifnr.
      put_total 'Total of vendor' gv_vsum.
      CLEAR gv_vsum.
    ENDAT.
  ENDLOOP.
ENDFORM.

*----------------------------------------------------------------------*
FORM print_vendor USING p_lifnr LIKE ekko-lifnr.
  CLEAR gt_lfa1.
  READ TABLE gt_lfa1 WITH KEY lifnr = p_lifnr BINARY SEARCH.
  SKIP.
  WRITE: / p_lifnr, gt_lfa1-name1.
ENDFORM.

*----------------------------------------------------------------------*
FORM print_item.
  WRITE: / gt_list-ebeln, 13 gt_list-ebelp, 20(25) gt_list-txz01,
           46 gt_list-eindt, 58(14) gt_list-opnqty,
           76 gt_list-meins, 82(14) gt_list-opnval.
  IF gt_list-eindt < sy-datum.
    ASSIGN gv_late TO <sum>.
  ELSE.
    ASSIGN gv_wait TO <sum>.
  ENDIF.
  ADD gt_list-opnval TO <sum>.
ENDFORM.

*----------------------------------------------------------------------*
FORM print_totals.
  DATA lv_all LIKE gv_vsum.
  CHECK NOT gt_list[] IS INITIAL.
  lv_all = gv_late + gv_wait.
  ULINE.
  put_total 'Past the delivery date' gv_late.
  put_total 'Not due yet' gv_wait.
  put_total 'Total' lv_all.
ENDFORM.
