CLASS zcl_zams_asset_v1_dpc_ext DEFINITION PUBLIC INHERITING FROM zcl_zams_asset_v1_dpc CREATE PUBLIC.
  PROTECTED SECTION.
    METHODS assetset_get_entity REDEFINITION.
    METHODS assetset_get_entityset REDEFINITION.
ENDCLASS.

CLASS zcl_zams_asset_v1_dpc_ext IMPLEMENTATION.
  METHOD assetset_get_entity.
    DATA ls_key TYPE zcl_zams_asset_v1_mpc=>ts_asset.
    io_tech_request_context->get_converted_keys( IMPORTING es_key_values = ls_key ).
    TRY.
        er_entity = CORRESPONDING #( NEW zcl_ams_asset_reader( )->read(
          iv_company_code = ls_key-company_code
          iv_asset_no     = ls_key-asset_no
          iv_sub_no       = ls_key-sub_no
          iv_key_date     = ls_key-key_date ) ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        zcl_ams_http_error=>raise( lx_asset ).
    ENDTRY.
  ENDMETHOD.

  METHOD assetset_get_entityset.
    TRY.
        DATA(lo_filter) = NEW zcl_ams_filter( io_tech_request_context ).
        DATA(lv_company_code) = CONV anla-bukrs(
          lo_filter->value( iv_property = 'COMPANY_CODE' iv_length = 4 ) ).
        " 20270216 or 20270216000000
        DATA(lv_key_date) = CONV anlz-adatu( lo_filter->value( 'KEY_DATE' ) ).
        lo_filter->nothing_left( ).

        NEW zcl_ams_asset_reader( )->read_list(
          EXPORTING iv_company_code = lv_company_code
                    iv_key_date     = lv_key_date
                    iv_token        = io_tech_request_context->get_skiptoken( )
          IMPORTING et_assets       = DATA(lt_assets)
                    " SAP Gateway makes the __next link of it
                    ev_next_token   = es_response_context-skiptoken ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        zcl_ams_http_error=>raise( lx_asset ).
    ENDTRY.
    et_entityset = CORRESPONDING #( lt_assets ).
  ENDMETHOD.
ENDCLASS.
