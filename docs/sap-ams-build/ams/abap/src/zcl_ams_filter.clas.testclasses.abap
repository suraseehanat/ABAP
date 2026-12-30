"! Stands in for the filter object of SAP Gateway.
CLASS ltd_filter DEFINITION FOR TESTING.
  PUBLIC SECTION.
    INTERFACES /iwbep/if_mgw_req_filter PARTIALLY IMPLEMENTED.
    METHODS add IMPORTING iv_property TYPE string iv_low TYPE string iv_option TYPE string DEFAULT 'EQ'.
  PRIVATE SECTION.
    DATA mt_options TYPE /iwbep/t_mgw_select_option.
ENDCLASS.
CLASS ltd_filter IMPLEMENTATION.
  METHOD add.
    APPEND VALUE #( property       = iv_property
                    select_options = VALUE #( ( sign = 'I' option = iv_option low = iv_low ) ) ) TO mt_options.
  ENDMETHOD.
  METHOD /iwbep/if_mgw_req_filter~get_filter_select_options.
    rt_filter_select_options = mt_options.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_filter DEFINITION FINAL FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    DATA mo_double TYPE REF TO ltd_filter.
    METHODS setup.
    METHODS text_of_refusal RETURNING VALUE(rv_text) TYPE string.
    METHODS gives_the_value FOR TESTING RAISING zcx_ams_asset.
    METHODS missing_field FOR TESTING.
    METHODS other_operator FOR TESTING.
    METHODS field_nobody_asked_for FOR TESTING.
ENDCLASS.

CLASS ltcl_filter IMPLEMENTATION.
  METHOD setup.
    mo_double = NEW #( ).
  ENDMETHOD.
  METHOD text_of_refusal.
    TRY.
        DATA(lo_filter) = NEW zcl_ams_filter( mo_double ).
        lo_filter->value( 'COMPANY_CODE' ).
        lo_filter->nothing_left( ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        rv_text = lx_asset->get_text( ).
    ENDTRY.
  ENDMETHOD.
  METHOD gives_the_value.
    mo_double->add( iv_property = 'COMPANY_CODE' iv_low = '1000' ).
    cl_abap_unit_assert=>assert_equals( act = NEW zcl_ams_filter( mo_double )->value( 'COMPANY_CODE' ) exp = `1000` ).
    cl_abap_unit_assert=>assert_initial( text_of_refusal( ) ).
  ENDMETHOD.
  METHOD missing_field.
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( )
                                        exp = `Filter not supported: company_code eq '...' is missing` ).
  ENDMETHOD.
  METHOD other_operator.
    mo_double->add( iv_property = 'COMPANY_CODE' iv_low = '1000' iv_option = 'GT' ).
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( )
                                        exp = `Filter not supported: company_code eq '...' is missing` ).
  ENDMETHOD.
  METHOD field_nobody_asked_for.
    mo_double->add( iv_property = 'COMPANY_CODE' iv_low = '1000' ).
    mo_double->add( iv_property = 'PLANT' iv_low = '1100' ).
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( ) exp = `Filter not supported: plant` ).
  ENDMETHOD.
ENDCLASS.
