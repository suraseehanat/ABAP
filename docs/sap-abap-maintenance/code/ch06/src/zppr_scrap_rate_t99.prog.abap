CLASS ltc_calc_rate DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    DATA mv_rate  TYPE ty_rate.
    DATA mv_known TYPE abap_bool.

    METHODS scrap_and_good FOR TESTING.
    METHODS no_scrap_is_zero FOR TESTING.
    METHODS scrap_before_first_good FOR TESTING.
    METHODS nothing_confirmed FOR TESTING.

    METHODS calc
      IMPORTING iv_scrap TYPE afru-xmnga
                iv_good  TYPE afko-igmng.
ENDCLASS.

CLASS ltc_calc_rate IMPLEMENTATION.
  METHOD scrap_and_good.
    calc( iv_scrap = 3 iv_good = 100 ).
    cl_abap_unit_assert=>assert_equals( act = mv_rate exp = '3.00' ).
  ENDMETHOD.

  METHOD no_scrap_is_zero.
    calc( iv_scrap = 0 iv_good = 60 ).
    cl_abap_unit_assert=>assert_equals( act = mv_known exp = abap_true ).
  ENDMETHOD.

  METHOD scrap_before_first_good.
    calc( iv_scrap = 2 iv_good = 0 ).
    cl_abap_unit_assert=>assert_equals( act = mv_known exp = abap_false ).
  ENDMETHOD.

  METHOD nothing_confirmed.
    calc( iv_scrap = 0 iv_good = 0 ).
    cl_abap_unit_assert=>assert_equals( act = mv_known exp = abap_false ).
  ENDMETHOD.

  METHOD calc.
    PERFORM calc_rate USING    iv_scrap iv_good
                      CHANGING mv_rate mv_known.
  ENDMETHOD.
ENDCLASS.
