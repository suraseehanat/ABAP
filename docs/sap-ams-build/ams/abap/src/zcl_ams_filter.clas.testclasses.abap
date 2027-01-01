"! Stands in for the request and the filter object of SAP Gateway.
CLASS ltd_filter DEFINITION FOR TESTING.
  PUBLIC SECTION.
    INTERFACES /iwbep/if_mgw_req_entityset PARTIALLY IMPLEMENTED.
    INTERFACES /iwbep/if_mgw_req_filter PARTIALLY IMPLEMENTED.
    DATA top TYPE string.
    DATA count TYPE abap_bool.
    DATA filter_string TYPE string.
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
  METHOD /iwbep/if_mgw_req_filter~get_filter_string.
    rv_filter_string = filter_string.
  ENDMETHOD.
  METHOD /iwbep/if_mgw_req_entityset~get_filter.
    ro_filter = me.
  ENDMETHOD.
  METHOD /iwbep/if_mgw_req_entityset~get_top.
    rv_top = top.
  ENDMETHOD.
  METHOD /iwbep/if_mgw_req_entityset~has_count.
    rv_has_count = count.
  ENDMETHOD.
  " Never filled here, but a call of a method without implementation would end the test.
  METHOD /iwbep/if_mgw_req_entityset~get_skip.
  ENDMETHOD.
  METHOD /iwbep/if_mgw_req_entityset~get_orderby.
  ENDMETHOD.
  METHOD /iwbep/if_mgw_req_entityset~has_inlinecount.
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
    METHODS value_that_does_not_fit FOR TESTING.
    METHODS field_nobody_asked_for FOR TESTING.
    METHODS only_a_part_of_the_list FOR TESTING.
    METHODS filter_without_options FOR TESTING.
    METHODS no_filter_at_all FOR TESTING RAISING zcx_ams_asset.
ENDCLASS.

CLASS ltcl_filter IMPLEMENTATION.
  METHOD setup.
    mo_double = NEW #( ).
  ENDMETHOD.
  METHOD text_of_refusal.
    TRY.
        DATA(lo_filter) = NEW zcl_ams_filter( mo_double ).
        lo_filter->value( iv_property = 'COMPANY_CODE' iv_length = 4 ).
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
                                        exp = `Filter not supported: company_code eq '...' is missing or too long` ).
  ENDMETHOD.
  METHOD other_operator.
    mo_double->add( iv_property = 'COMPANY_CODE' iv_low = '1000' iv_option = 'GT' ).
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( )
                                        exp = `Filter not supported: company_code eq '...' is missing or too long` ).
  ENDMETHOD.
  METHOD value_that_does_not_fit.
    mo_double->add( iv_property = 'COMPANY_CODE' iv_low = '10001' ).
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( )
                                        exp = `Filter not supported: company_code eq '...' is missing or too long` ).
  ENDMETHOD.
  METHOD field_nobody_asked_for.
    mo_double->add( iv_property = 'COMPANY_CODE' iv_low = '1000' ).
    mo_double->add( iv_property = 'PLANT' iv_low = '1100' ).
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( ) exp = `Filter not supported: plant` ).
  ENDMETHOD.
  METHOD only_a_part_of_the_list.
    DATA(lv_text) = `Filter not supported: $top, $skip, $orderby, $count, $inlinecount`.
    mo_double->add( iv_property = 'COMPANY_CODE' iv_low = '1000' ).
    mo_double->top = '1'.
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( ) exp = lv_text ).
    CLEAR mo_double->top.
    mo_double->count = abap_true.
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( ) exp = lv_text ).
  ENDMETHOD.
  METHOD filter_without_options.
    " the codes have no field that must be there, so value( ) never notices it
    mo_double->filter_string = `( PLANT = '1000' or NAME = 'x' )`.
    TRY.
        NEW zcl_ams_filter( mo_double )->nothing_left( ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        cl_abap_unit_assert=>assert_equals(
          act = lx_asset->get_text( )
          exp = `Filter not supported: only name eq value, joined by and` ).
    ENDTRY.
  ENDMETHOD.
  METHOD no_filter_at_all.
    NEW zcl_ams_filter( mo_double )->nothing_left( ).
  ENDMETHOD.
ENDCLASS.
