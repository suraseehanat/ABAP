CLASS zcl_zams_asset_v1_dpc_ext DEFINITION PUBLIC INHERITING FROM zcl_zams_asset_v1_dpc CREATE PUBLIC.
  PROTECTED SECTION.
    METHODS assetset_get_entity REDEFINITION.
ENDCLASS.

CLASS zcl_zams_asset_v1_dpc_ext IMPLEMENTATION.
  METHOD assetset_get_entity.
    DATA ls_key TYPE zcl_zams_asset_v1_mpc=>ts_asset.
    io_tech_request_context->get_converted_keys( IMPORTING es_key_values = ls_key ).

    TRY.
        DATA(ls_asset) = NEW zcl_ams_asset_reader( )->read(
          iv_company_code = ls_key-company_code
          iv_asset_no     = ls_key-asset_no
          iv_sub_no       = ls_key-sub_no
          iv_key_date     = ls_key-key_date ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        RAISE EXCEPTION TYPE /iwbep/cx_mgw_busi_exception
          EXPORTING
            textid           = /iwbep/cx_mgw_busi_exception=>business_error
            message          = CONV #( lx_asset->reason )
            http_status_code = COND #( WHEN lx_asset->reason = zcx_ams_asset=>not_authorized
                                       THEN '403' ELSE '404' ).
    ENDTRY.

    er_entity = CORRESPONDING #( ls_asset ).
  ENDMETHOD.
ENDCLASS.
