CLASS ltc_last_price DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS setup.
    METHODS rows_in_date_order FOR TESTING.
    METHODS newest_row_comes_first FOR TESTING.
    METHODS two_orders_on_one_day FOR TESTING.
    METHODS old_date_high_number FOR TESTING.

    METHODS add
      IMPORTING iv_ebeln TYPE ekpo-ebeln
                iv_bedat TYPE ekko-bedat.
    METHODS order_taken
      RETURNING VALUE(rv_ebeln) TYPE ekpo-ebeln.
ENDCLASS.

CLASS ltc_last_price IMPLEMENTATION.
  METHOD setup.
    CLEAR: gt_item, gt_list.
  ENDMETHOD.

  METHOD rows_in_date_order.
    add( iv_ebeln = '4500017103' iv_bedat = '20280118' ).
    add( iv_ebeln = '4500017122' iv_bedat = '20280308' ).
    cl_abap_unit_assert=>assert_equals( act = order_taken( ) exp = '4500017122' ).
  ENDMETHOD.

  METHOD newest_row_comes_first.
    add( iv_ebeln = '4500017122' iv_bedat = '20280308' ).
    add( iv_ebeln = '4500017103' iv_bedat = '20280118' ).
    cl_abap_unit_assert=>assert_equals( act = order_taken( ) exp = '4500017122' ).
  ENDMETHOD.

  METHOD two_orders_on_one_day.
    add( iv_ebeln = '4500017132' iv_bedat = '20280320' ).
    add( iv_ebeln = '4500017131' iv_bedat = '20280320' ).
    cl_abap_unit_assert=>assert_equals( act = order_taken( ) exp = '4500017132' ).
  ENDMETHOD.

  METHOD old_date_high_number.
    add( iv_ebeln = '4500017135' iv_bedat = '20280324' ).
    add( iv_ebeln = '4500017138' iv_bedat = '20280302' ).
    cl_abap_unit_assert=>assert_equals( act = order_taken( ) exp = '4500017135' ).
  ENDMETHOD.

  METHOD add.
    APPEND VALUE #( matnr = 'TEST' ebeln = iv_ebeln bedat = iv_bedat ) TO gt_item.
  ENDMETHOD.

  METHOD order_taken.
    PERFORM build_list.
    READ TABLE gt_list INTO gs_list INDEX 1.
    rv_ebeln = gs_list-ebeln.
  ENDMETHOD.
ENDCLASS.
