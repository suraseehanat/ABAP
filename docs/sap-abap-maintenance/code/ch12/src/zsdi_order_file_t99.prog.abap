*----------------------------------------------------------------------*
* หนึ่งบรรทัดของไฟล์
*----------------------------------------------------------------------*
CLASS ltc_line DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    DATA: ms_line TYPE ty_order_line,
          mv_kind TYPE c LENGTH 1.
    METHODS good_line_thai_note    FOR TESTING.
    METHODS header_is_skipped      FOR TESTING.
    METHODS file_without_header    FOR TESTING.
    METHODS bom_in_the_middle      FOR TESTING.
    METHODS empty_lines_of_excel   FOR TESTING.
    METHODS quantity_is_missing    FOR TESTING.
    METHODS quantity_with_comma    FOR TESTING.
    METHODS date_rewritten_by_excel FOR TESTING.
    METHODS parse IMPORTING iv_no TYPE i iv_text TYPE string.
ENDCLASS.

CLASS ltc_line IMPLEMENTATION.
  METHOD good_line_thai_note.
    parse( iv_no = 2 iv_text = `PO-2028-0046;06/03/2028;FG-CABINET-001;10.000;สาขาสีลม; โทรก่อน` ).
    cl_abap_unit_assert=>assert_equals( act = mv_kind exp = 'S' ).
    cl_abap_unit_assert=>assert_equals( act = ms_line-vdatu exp = '20280306' ).
    cl_abap_unit_assert=>assert_equals( act = ms_line-menge exp = 10 ).
  ENDMETHOD.

  METHOD header_is_skipped.
    parse( iv_no = 1 iv_text = `PO_NO;DEL_DATE;MATERIAL;QTY;NOTE` ).
    cl_abap_unit_assert=>assert_equals( act = mv_kind exp = ' ' ).
  ENDMETHOD.

  METHOD file_without_header.
    parse( iv_no = 1 iv_text = `PO-2028-0046;06/03/2028;FG-CABINET-001;10.000;` ).
    cl_abap_unit_assert=>assert_equals( act = mv_kind exp = 'S' ).
  ENDMETHOD.

  METHOD bom_in_the_middle.
    parse( iv_no   = 9
           iv_text = cl_abap_conv_in_ce=>uccp( 'FEFF' ) && `PO_NO;DEL_DATE;MATERIAL;QTY;NOTE` ).
    cl_abap_unit_assert=>assert_equals( act = mv_kind exp = ' ' ).
  ENDMETHOD.

  METHOD empty_lines_of_excel.
    parse( iv_no = 8 iv_text = `;;;;` ).
    cl_abap_unit_assert=>assert_equals( act = mv_kind exp = ' ' ).
    parse( iv_no = 9 iv_text = `` ).
    cl_abap_unit_assert=>assert_equals( act = mv_kind exp = ' ' ).
  ENDMETHOD.

  METHOD quantity_is_missing.
    parse( iv_no = 5 iv_text = `PO-2028-0046;06/03/2028;FG-CABINET-001` ).
    cl_abap_unit_assert=>assert_equals( act = mv_kind exp = 'E' ).
  ENDMETHOD.

  METHOD quantity_with_comma.
    parse( iv_no = 5 iv_text = `PO-2028-0046;06/03/2028;FG-CABINET-001;1,200.000;` ).
    cl_abap_unit_assert=>assert_equals( act = mv_kind exp = 'E' ).
  ENDMETHOD.

  METHOD date_rewritten_by_excel.
    parse( iv_no = 5 iv_text = `PO-2028-0046;6/3/2028;FG-CABINET-001;10.000;` ).
    cl_abap_unit_assert=>assert_equals( act = mv_kind exp = 'E' ).
  ENDMETHOD.

  METHOD parse.
    DATA lv_error TYPE string.
    PERFORM parse_line USING iv_no iv_text CHANGING ms_line mv_kind lv_error.
  ENDMETHOD.
ENDCLASS.

*----------------------------------------------------------------------*
* PO ที่เคยได้ใบขายแล้ว
*----------------------------------------------------------------------*
CLASS ltc_known_po DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    METHODS setup.
    METHODS new_po_is_created   FOR TESTING.
    METHODS same_file_again     FOR TESTING.
    METHODS changed_since       FOR TESTING.
    METHODS keyed_by_a_person   FOR TESTING.
    METHODS one_line_is_bad     FOR TESTING.
    METHODS action_for IMPORTING iv_bstkd TYPE clike iv_hash TYPE clike
                                 iv_error TYPE clike OPTIONAL
                       RETURNING VALUE(rv_action) TYPE string.
ENDCLASS.

CLASS ltc_known_po IMPLEMENTATION.
  METHOD setup.
    gt_log  = VALUE #( ( bstkd = 'PO-2028-0046' hash = 'AAA' vbeln = '0000015121' ) ).
    gt_vbak = VALUE #( ( bstnk = 'PO-2028-0046' vbeln = '0000015121' )
                       ( bstnk = 'PO-2028-0060' vbeln = '0000015130' ) ).
  ENDMETHOD.

  METHOD new_po_is_created.
    cl_abap_unit_assert=>assert_equals(
      act = action_for( iv_bstkd = 'PO-2028-0061' iv_hash = 'CCC' ) exp = 'C' ).
  ENDMETHOD.

  METHOD same_file_again.
    cl_abap_unit_assert=>assert_equals(
      act = action_for( iv_bstkd = 'PO-2028-0046' iv_hash = 'AAA' ) exp = 'S' ).
  ENDMETHOD.

  METHOD changed_since.
    cl_abap_unit_assert=>assert_equals(
      act = action_for( iv_bstkd = 'PO-2028-0046' iv_hash = 'BBB' ) exp = 'A' ).
  ENDMETHOD.

  METHOD keyed_by_a_person.
    cl_abap_unit_assert=>assert_equals(
      act = action_for( iv_bstkd = 'PO-2028-0060' iv_hash = 'CCC' ) exp = 'A' ).
  ENDMETHOD.

  METHOD one_line_is_bad.
    cl_abap_unit_assert=>assert_equals(
      act = action_for( iv_bstkd = 'PO-2028-0061' iv_hash = 'CCC' iv_error = 'Line 5' ) exp = 'A' ).
* เคยได้ใบแล้ว และบรรทัดที่ดียังเหมือนเดิม ก็ยังต้องให้คนดู
    cl_abap_unit_assert=>assert_equals(
      act = action_for( iv_bstkd = 'PO-2028-0046' iv_hash = 'AAA' iv_error = 'Line 5' ) exp = 'A' ).
  ENDMETHOD.

  METHOD action_for.
    DATA ls_po TYPE ty_po.
    ls_po-bstkd = iv_bstkd.
    ls_po-bstnk = iv_bstkd.
    ls_po-hash  = iv_hash.
    ls_po-error = iv_error.
    PERFORM check_po CHANGING ls_po.
    rv_action = ls_po-action.
  ENDMETHOD.
ENDCLASS.
