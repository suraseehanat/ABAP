REPORT zmmr_open_po_today.
*----------------------------------------------------------------------*
* ZMMR_OPEN_PO ด้วยรูปแบบที่ใช้ใน class ได้ ไว้อ่านเทียบกันทีละก้อน
* ไม่ได้ทำไว้แทนโปรแกรมเดิม
*----------------------------------------------------------------------*
PARAMETERS p_ekorg TYPE ekko-ekorg OBLIGATORY DEFAULT '1000'.

TYPES: BEGIN OF ty_line,
         lifnr  TYPE ekko-lifnr,
         ebeln  TYPE ekpo-ebeln,
         ebelp  TYPE ekpo-ebelp,
         txz01  TYPE ekpo-txz01,
         eindt  TYPE eket-eindt,
         opnqty TYPE ekpo-menge,
         meins  TYPE ekpo-meins,
         opnval TYPE ekpo-netwr,
       END OF ty_line,
       ty_lines TYPE STANDARD TABLE OF ty_line WITH EMPTY KEY.

CLASS lcl_open_po DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS read_lines  RETURNING VALUE(rt_line) TYPE ty_lines.
    METHODS print_lines IMPORTING it_line TYPE ty_lines.
  PRIVATE SECTION.
    METHODS received IMPORTING is_ekpo         TYPE ekpo
                     RETURNING VALUE(rv_menge) TYPE ekpo-menge.
ENDCLASS.

CLASS lcl_open_po IMPLEMENTATION.
  METHOD read_lines.
    SELECT ebeln, lifnr FROM ekko
      WHERE ekorg = @p_ekorg AND bstyp = 'F'
      INTO TABLE @DATA(lt_ekko).
    LOOP AT lt_ekko INTO DATA(ls_ekko).
      SELECT * FROM ekpo
        WHERE ebeln = @ls_ekko-ebeln AND loekz = @space AND elikz = @space
          AND menge > 0
        INTO TABLE @DATA(lt_ekpo).
      LOOP AT lt_ekpo INTO DATA(ls_ekpo).
        DATA(ls_line) = CORRESPONDING ty_line( ls_ekpo ).
        ls_line-lifnr  = ls_ekko-lifnr.
        ls_line-opnqty = ls_ekpo-menge - received( ls_ekpo ).
        IF ls_line-opnqty <= 0.
          CONTINUE.
        ENDIF.
        ls_line-opnval = ls_ekpo-netwr * ls_line-opnqty / ls_ekpo-menge.
        SELECT SINGLE eindt FROM eket
          WHERE ebeln = @ls_ekpo-ebeln AND ebelp = @ls_ekpo-ebelp AND etenr = '0001'
          INTO @ls_line-eindt.
        APPEND ls_line TO rt_line.
      ENDLOOP.
    ENDLOOP.
    SORT rt_line BY lifnr ebeln ebelp.
  ENDMETHOD.

  METHOD received.
    SELECT shkzg, menge FROM ekbe
      WHERE ebeln = @is_ekpo-ebeln AND ebelp = @is_ekpo-ebelp AND vgabe = '1'
      INTO TABLE @DATA(lt_ekbe).
    LOOP AT lt_ekbe INTO DATA(ls_ekbe).
      IF ls_ekbe-shkzg = 'H'.
        rv_menge = rv_menge - ls_ekbe-menge.
      ELSE.
        rv_menge = rv_menge + ls_ekbe-menge.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD print_lines.
    DATA lt_lfa1 TYPE SORTED TABLE OF lfa1 WITH UNIQUE KEY lifnr.
    DATA lv_sum  TYPE ekpo-netwr.

    IF it_line IS INITIAL.
      WRITE / 'No open purchase orders'.
      RETURN.
    ENDIF.

    SELECT * FROM lfa1
      FOR ALL ENTRIES IN @it_line
      WHERE lifnr = @it_line-lifnr
      INTO TABLE @lt_lfa1.

    LOOP AT it_line INTO DATA(ls_line) GROUP BY ls_line-lifnr INTO DATA(lv_lifnr).
      READ TABLE lt_lfa1 INTO DATA(ls_lfa1) WITH TABLE KEY lifnr = lv_lifnr.
      IF sy-subrc <> 0.
        CLEAR ls_lfa1.
      ENDIF.
      WRITE: / lv_lifnr, ls_lfa1-name1.
      CLEAR lv_sum.
      LOOP AT GROUP lv_lifnr INTO DATA(ls_member).
        WRITE: / ls_member-ebeln, ls_member-ebelp, ls_member-txz01, ls_member-eindt,
                 ls_member-opnqty, ls_member-meins, ls_member-opnval.
        lv_sum = lv_sum + ls_member-opnval.
      ENDLOOP.
      WRITE: / 'Total of vendor', lv_sum.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA(lo_open_po) = NEW lcl_open_po( ).
  lo_open_po->print_lines( lo_open_po->read_lines( ) ).
