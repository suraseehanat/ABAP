CLASS zcl_zams_value_v1_dpc_ext DEFINITION PUBLIC INHERITING FROM zcl_zams_value_v1_dpc CREATE PUBLIC.
  PROTECTED SECTION.
    METHODS postedvalueset_get_entityset REDEFINITION.
ENDCLASS.

CLASS zcl_zams_value_v1_dpc_ext IMPLEMENTATION.
  METHOD postedvalueset_get_entityset.
    TRY.
        DATA(lo_filter) = NEW zcl_ams_filter( io_tech_request_context ).
        DATA(lv_company_code) = CONV acdoca-rbukrs( lo_filter->value( iv_property = 'COMPANY_CODE' iv_length = 4 ) ).
        DATA(lv_area) = CONV acdoca-afabe( lo_filter->value( iv_property = 'AREA' iv_length = 2 ) ).
        DATA(lv_fiscal_year) = CONV acdoca-gjahr( lo_filter->value( iv_property = 'FISCAL_YEAR' iv_length = 4 ) ).
        DATA(lv_period) = CONV acdoca-poper( lo_filter->value( iv_property = 'PERIOD' iv_length = 3 ) ).
        lo_filter->nothing_left( ).

        DATA(lt_values) = NEW zcl_ams_posted_values( )->read(
          iv_company_code = lv_company_code
          iv_area         = lv_area
          iv_fiscal_year  = lv_fiscal_year
          iv_period       = lv_period ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        zcl_ams_http_error=>raise( lx_asset ).
    ENDTRY.
    et_entityset = CORRESPONDING #( lt_values ).
  ENDMETHOD.
ENDCLASS.
