CLASS zcl_zams_code_v1_dpc_ext DEFINITION PUBLIC INHERITING FROM zcl_zams_code_v1_dpc CREATE PUBLIC.
  PROTECTED SECTION.
    METHODS plantset_get_entityset REDEFINITION.
    METHODS locationset_get_entityset REDEFINITION.
    METHODS costcenterset_get_entityset REDEFINITION.
  PRIVATE SECTION.
    "! The codes come whole. A question for a part of them is refused.
    METHODS only_whole
      IMPORTING io_request TYPE REF TO /iwbep/if_mgw_req_entityset
      RAISING   /iwbep/cx_mgw_busi_exception.
ENDCLASS.

CLASS zcl_zams_code_v1_dpc_ext IMPLEMENTATION.
  METHOD plantset_get_entityset.
    only_whole( io_tech_request_context ).
    et_entityset = CORRESPONDING #( NEW zcl_ams_codes( )->plants( ) ).
  ENDMETHOD.

  METHOD locationset_get_entityset.
    only_whole( io_tech_request_context ).
    et_entityset = CORRESPONDING #( NEW zcl_ams_codes( )->locations( ) ).
  ENDMETHOD.

  METHOD costcenterset_get_entityset.
    only_whole( io_tech_request_context ).
    et_entityset = CORRESPONDING #( NEW zcl_ams_codes( )->cost_centers( ) ).
  ENDMETHOD.

  METHOD only_whole.
    TRY.
        NEW zcl_ams_filter( io_request )->nothing_left( ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        zcl_ams_http_error=>raise( lx_asset ).
    ENDTRY.
  ENDMETHOD.
ENDCLASS.
