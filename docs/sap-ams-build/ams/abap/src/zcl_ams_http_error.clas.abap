"! Turns a reason of ours into the answer of SAP Gateway. The text reaches AMS as error.message.value.
CLASS zcl_ams_http_error DEFINITION PUBLIC ABSTRACT FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS raise
      IMPORTING ix_asset TYPE REF TO zcx_ams_asset
      RAISING   /iwbep/cx_mgw_busi_exception.
ENDCLASS.

CLASS zcl_ams_http_error IMPLEMENTATION.
  METHOD raise.
    RAISE EXCEPTION TYPE /iwbep/cx_mgw_busi_exception
      EXPORTING
        textid            = /iwbep/cx_mgw_busi_exception=>business_error_unlimited
        message_unlimited = ix_asset->get_text( )
        http_status_code  = SWITCH #( ix_asset->reason
          WHEN zcx_ams_asset=>not_authorized THEN '403'
          WHEN zcx_ams_asset=>wrong_filter   THEN '400'
          WHEN zcx_ams_asset=>no_accounts    THEN '400'
          ELSE '404' ).
  ENDMETHOD.
ENDCLASS.
