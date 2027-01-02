CLASS ltc_find_invoice DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS setup.
    METHODS invoice_of_same_year FOR TESTING.
    METHODS invoice_of_last_year FOR TESTING.
    METHODS same_number_in_both_years FOR TESTING.
    METHODS memo_without_reference FOR TESTING.

    METHODS tax_invoice_for
      IMPORTING iv_rebzg        TYPE bsid-rebzg
                iv_rebzj        TYPE bsid-rebzj
      RETURNING VALUE(rv_xblnr) TYPE bsid-xblnr.
ENDCLASS.

CLASS ltc_find_invoice IMPLEMENTATION.
  METHOD setup.
    gt_invoice = VALUE #( bukrs = '1000'
      ( belnr = '1800000003' gjahr = '2027' xblnr = 'TC-7001-0006' )
      ( belnr = '1800000058' gjahr = '2027' xblnr = 'TC-7012-0027' )
      ( belnr = '1800000003' gjahr = '2028' xblnr = 'TC-7101-0004' ) ).
  ENDMETHOD.

  METHOD invoice_of_same_year.
    cl_abap_unit_assert=>assert_equals(
      act = tax_invoice_for( iv_rebzg = '1800000003' iv_rebzj = '2028' )
      exp = 'TC-7101-0004' ).
  ENDMETHOD.

  METHOD invoice_of_last_year.
    cl_abap_unit_assert=>assert_equals(
      act = tax_invoice_for( iv_rebzg = '1800000058' iv_rebzj = '2027' )
      exp = 'TC-7012-0027' ).
  ENDMETHOD.

  METHOD same_number_in_both_years.
    cl_abap_unit_assert=>assert_equals(
      act = tax_invoice_for( iv_rebzg = '1800000003' iv_rebzj = '2027' )
      exp = 'TC-7001-0006' ).
  ENDMETHOD.

  METHOD memo_without_reference.
    cl_abap_unit_assert=>assert_initial(
      tax_invoice_for( iv_rebzg = '' iv_rebzj = '0000' ) ).
  ENDMETHOD.

  METHOD tax_invoice_for.
    DATA(ls_memo) = VALUE ty_item( bukrs = '1000' belnr = '1600000004' gjahr = '2028'
                                   rebzg = iv_rebzg rebzj = iv_rebzj ).
    DATA ls_invoice TYPE ty_item.
    PERFORM find_invoice USING ls_memo CHANGING ls_invoice.
    rv_xblnr = ls_invoice-xblnr.
  ENDMETHOD.
ENDCLASS.
