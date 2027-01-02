CLASS ltc_memo_missing DEFINITION DEFERRED.
CLASS zcl_im_fi_invoice_check DEFINITION LOCAL FRIENDS ltc_memo_missing.

CLASS ltc_memo_missing DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS contract_vendor_over_limit FOR TESTING.
    METHODS other_vendor_over_limit FOR TESTING.
    METHODS other_vendor_with_memo FOR TESTING.
    METHODS other_vendor_at_limit FOR TESTING.
    METHODS credit_memo_over_limit FOR TESTING.

    METHODS missing_for
      IMPORTING iv_lifnr          TYPE rbkp-lifnr
                iv_rmwwr          TYPE rbkp-rmwwr
                iv_bktxt          TYPE rbkp-bktxt OPTIONAL
                iv_xrech          TYPE rbkp-xrech DEFAULT 'X'
      RETURNING VALUE(rv_missing) TYPE abap_bool.
ENDCLASS.

CLASS ltc_memo_missing IMPLEMENTATION.
  METHOD contract_vendor_over_limit.
    cl_abap_unit_assert=>assert_equals(
      act = missing_for( iv_lifnr = '0000100001' iv_rmwwr = '114356.25' )
      exp = abap_false ).
  ENDMETHOD.

  METHOD other_vendor_over_limit.
    cl_abap_unit_assert=>assert_equals(
      act = missing_for( iv_lifnr = '0000100023' iv_rmwwr = '114356.25' )
      exp = abap_true ).
  ENDMETHOD.

  METHOD other_vendor_with_memo.
    cl_abap_unit_assert=>assert_equals(
      act = missing_for( iv_lifnr = '0000100023' iv_rmwwr = '114356.25' iv_bktxt = 'MEMO-7103-002' )
      exp = abap_false ).
  ENDMETHOD.

  METHOD other_vendor_at_limit.
    cl_abap_unit_assert=>assert_equals(
      act = missing_for( iv_lifnr = '0000100023' iv_rmwwr = '100000.00' )
      exp = abap_false ).
  ENDMETHOD.

  METHOD credit_memo_over_limit.
    cl_abap_unit_assert=>assert_equals(
      act = missing_for( iv_lifnr = '0000100023' iv_rmwwr = '114356.25' iv_xrech = '' )
      exp = abap_false ).
  ENDMETHOD.

  METHOD missing_for.
    DATA(ls_invoice) = VALUE rbkp( bukrs = '1000' lifnr = iv_lifnr rmwwr = iv_rmwwr
                                   bktxt = iv_bktxt xrech = iv_xrech ).
    DATA(lo_check) = NEW zcl_im_fi_invoice_check( ).
    rv_missing = lo_check->memo_missing( ls_invoice ).
  ENDMETHOD.
ENDCLASS.
