"! ZAMS_CHANGE_V1: a POST to ChangeSet carries one message of AMS, a GET with the ID asks what became of it.
CLASS zcl_zams_change_v1_dpc_ext DEFINITION PUBLIC INHERITING FROM zcl_zams_change_v1_dpc CREATE PUBLIC.
  PROTECTED SECTION.
    METHODS changeset_create_entity REDEFINITION.
    METHODS changeset_get_entity REDEFINITION.
  PRIVATE SECTION.
    METHODS refuse
      IMPORTING ix_change TYPE REF TO zcx_ams_change
                iv_status TYPE string
      RAISING   /iwbep/cx_mgw_busi_exception.
ENDCLASS.

CLASS zcl_zams_change_v1_dpc_ext IMPLEMENTATION.
  METHOD changeset_create_entity.
    DATA ls_change TYPE zcl_zams_change_v1_mpc=>ts_change.
    io_data_provider->read_entry_data( IMPORTING es_data = ls_change ).
    DATA(lo_asset) = NEW zcl_ams_asset_change( ).
    TRY.
        CASE ls_change-kind.
          WHEN 'MOVE'.
            er_entity = lo_asset->move( ls_change ).
          WHEN 'TAG'.
            er_entity = lo_asset->tag( ls_change ).
          WHEN 'COUNT'.
            er_entity = lo_asset->count( ls_change ).
          WHEN OTHERS.
            RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e008(zams) WITH ls_change-kind.
        ENDCASE.
      CATCH zcx_ams_change INTO DATA(lx_change).
        refuse( ix_change = lx_change iv_status = `400` ).
    ENDTRY.
  ENDMETHOD.

  METHOD changeset_get_entity.
    DATA ls_key TYPE zcl_zams_change_v1_mpc=>ts_change.
    io_tech_request_context->get_converted_keys( IMPORTING es_key_values = ls_key ).
    TRY.
        er_entity = NEW zcl_ams_asset_change( )->answer_to( ls_key-message_id ).
      CATCH zcx_ams_change INTO DATA(lx_change).
        refuse( ix_change = lx_change iv_status = `404` ).
    ENDTRY.
  ENDMETHOD.

  METHOD refuse.
    " The leading message becomes error.code, as in AA/003. Without a leading one AMS would get a code of SAP Gateway.
    DATA(lo_messages) = me->/iwbep/if_mgw_conv_srv_runtime~get_message_container( ).
    lo_messages->add_message(
      iv_msg_type           = ix_change->if_t100_dyn_msg~msgty
      iv_msg_id             = ix_change->if_t100_message~t100key-msgid
      iv_msg_number         = ix_change->if_t100_message~t100key-msgno
      iv_msg_text           = CONV #( ix_change->get_text( ) )
      iv_is_leading_message = abap_true ).
    RAISE EXCEPTION TYPE /iwbep/cx_mgw_busi_exception
      EXPORTING
        message_container = lo_messages
        http_status_code  = CONV #( iv_status ).
  ENDMETHOD.
ENDCLASS.
