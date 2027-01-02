CLASS ltc_u901 DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS production_in_february FOR TESTING.
    METHODS production_in_march FOR TESTING.
    METHODS marketing_in_march FOR TESTING.
    METHODS marketing_in_july FOR TESTING.
    METHODS marketing_with_order FOR TESTING.

    METHODS result_of
      IMPORTING iv_kostl         TYPE bseg-kostl
                iv_monat         TYPE bkpf-monat
                iv_aufnr         TYPE bseg-aufnr OPTIONAL
      RETURNING VALUE(rv_result) LIKE b_true.
ENDCLASS.

CLASS ltc_u901 IMPLEMENTATION.
  METHOD production_in_february.
    cl_abap_unit_assert=>assert_equals(
      act = result_of( iv_kostl = '0000001010' iv_monat = '02' )
      exp = b_true ).
  ENDMETHOD.

  METHOD production_in_march.
    cl_abap_unit_assert=>assert_equals(
      act = result_of( iv_kostl = '0000001010' iv_monat = '03' )
      exp = b_true ).
  ENDMETHOD.

  METHOD marketing_in_march.
    cl_abap_unit_assert=>assert_equals(
      act = result_of( iv_kostl = '0000001050' iv_monat = '03' )
      exp = b_false ).
  ENDMETHOD.

  METHOD marketing_in_july.
    cl_abap_unit_assert=>assert_equals(
      act = result_of( iv_kostl = '0000001050' iv_monat = '07' )
      exp = b_false ).
  ENDMETHOD.

  METHOD marketing_with_order.
    cl_abap_unit_assert=>assert_equals(
      act = result_of( iv_kostl = '0000001050' iv_monat = '03' iv_aufnr = '000000800021' )
      exp = b_true ).
  ENDMETHOD.

  METHOD result_of.
    CLEAR: bkpf, bseg.
    bkpf-monat = iv_monat.
    bseg-hkont = '0005460100'.
    bseg-kostl = iv_kostl.
    bseg-aufnr = iv_aufnr.
    PERFORM u901 USING rv_result.
  ENDMETHOD.
ENDCLASS.
