CLASS ltc_fill_head DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS setup.
    METHODS reason_is_complete FOR TESTING.
    METHODS reason_of_50_characters FOR TESTING.
    METHODS second_memo_has_tax_number FOR TESTING.
    METHODS customer_without_tax_number FOR TESTING.

    METHODS head_for
      IMPORTING iv_sgtxt       TYPE bsid-sgtxt OPTIONAL
      RETURNING VALUE(rs_head) TYPE zfis_cm_head.
ENDCLASS.

CLASS ltc_fill_head IMPLEMENTATION.
  METHOD setup.
* ลูกค้ารายนี้อ่านมาแล้วตั้งแต่ใบก่อน จึงไม่มี SELECT ใน test
    gv_kunnr = '0000200011'.
    gs_kna1 = VALUE #( kunnr = '0000200011' name1 = 'Eastern Scrap Trading'
                       stcd3 = '0999999999991' ).
  ENDMETHOD.

  METHOD reason_is_complete.
    cl_abap_unit_assert=>assert_equals(
      act = head_for( 'Steel scrap, weight short 100 KG' )-reason
      exp = 'Steel scrap, weight short 100 KG' ).
  ENDMETHOD.

  METHOD reason_of_50_characters.
    DATA(lv_text) = CONV bsid-sgtxt( '12345678901234567890123456789012345678901234567890' ).
    cl_abap_unit_assert=>assert_equals( act = head_for( lv_text )-reason
                                        exp = lv_text ).
  ENDMETHOD.

  METHOD second_memo_has_tax_number.
    cl_abap_unit_assert=>assert_equals( act = head_for( )-stcd3
                                        exp = '0999999999991' ).
  ENDMETHOD.

  METHOD customer_without_tax_number.
    CLEAR gs_kna1-stcd3.
    cl_abap_unit_assert=>assert_initial( head_for( )-stcd3 ).
  ENDMETHOD.

  METHOD head_for.
    DATA(ls_memo) = VALUE ty_memo( bukrs = '1000' belnr = '1600000009' gjahr = '2028'
                                   kunnr = '0000200011' sgtxt = iv_sgtxt ).
    PERFORM fill_head USING ls_memo CHANGING rs_head.
  ENDMETHOD.
ENDCLASS.
