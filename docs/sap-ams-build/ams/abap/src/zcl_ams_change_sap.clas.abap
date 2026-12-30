"! The real SAP behind zif_ams_change_sap. No rules here, only access.
CLASS zcl_ams_change_sap DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_ams_change_sap.
ENDCLASS.

CLASS zcl_ams_change_sap IMPLEMENTATION.
  METHOD zif_ams_change_sap~find_message.
    SELECT SINGLE *
      FROM zams_message
      WHERE message_id = @iv_message_id
      INTO @rs_message.
  ENDMETHOD.

  METHOD zif_ams_change_sap~add_message.
    " The BAPI leaves its own writing to the update task as well. All of it runs in one database LUW at COMMIT WORK:
    " asset and message are both written, or none of them. A plain INSERT here could survive without the asset,
    " because the answer over HTTP commits the database even when nobody called COMMIT WORK.
    " Not verified on a real SAP: trace one change in ST05. Nothing may be written into ANLA or ANLZ before COMMIT WORK.
    CALL FUNCTION 'Z_AMS_MESSAGE_ADD' IN UPDATE TASK
      EXPORTING
        is_message = is_message.
  ENDMETHOD.

  METHOD zif_ams_change_sap~remove_message.
    DELETE FROM zams_message WHERE message_id = @iv_message_id.
  ENDMETHOD.

  METHOD zif_ams_change_sap~find_asset.
    SELECT SINGLE a~anlkl AS asset_class, z~werks AS plant, z~stort AS location, z~raumn AS room, z~pernr AS holder_no,
                  a~invnr AS tag_no, a~sernr AS serial_no, a~ivdat AS counted_on, a~invzu AS count_note
      FROM anla AS a
      INNER JOIN anlz AS z ON  z~bukrs = a~bukrs
                           AND z~anln1 = a~anln1
                           AND z~anln2 = a~anln2
      WHERE a~bukrs = @iv_company_code
        AND a~anln1 = @iv_asset_no
        AND a~anln2 = @iv_sub_no
        AND z~adatu <= @iv_key_date
        AND z~bdatu >= @iv_key_date
      INTO CORRESPONDING FIELDS OF @rs_asset.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    SELECT MAX( adatu )
      FROM anlz
      WHERE bukrs = @iv_company_code
        AND anln1 = @iv_asset_no
        AND anln2 = @iv_sub_no
      INTO @rs_asset-last_from.
  ENDMETHOD.

  METHOD zif_ams_change_sap~may_change.
    AUTHORITY-CHECK OBJECT 'A_S_ANLKL'
      ID 'BUKRS' FIELD iv_company_code
      ID 'ANLKL' FIELD iv_asset_class
      ID 'ACTVT' FIELD '02'.
    rv_yes = xsdbool( sy-subrc = 0 ).
  ENDMETHOD.

  METHOD zif_ams_change_sap~has_location.
    SELECT SINGLE stand
      FROM t499s
      WHERE werks = @iv_plant
        AND stand = @iv_location
      INTO @DATA(lv_location).
    rv_yes = xsdbool( sy-subrc = 0 AND lv_location = iv_location ).
  ENDMETHOD.

  METHOD zif_ams_change_sap~change_asset.
    CALL FUNCTION 'BAPI_FIXEDASSET_CHANGE'
      EXPORTING
        companycode        = iv_company_code
        asset              = iv_asset_no
        subnumber          = iv_sub_no
        generaldata        = is_bapi-general
        generaldatax       = is_bapi-generalx
        inventory          = is_bapi-inventory
        inventoryx         = is_bapi-inventoryx
        timedependentdata  = is_bapi-time
        timedependentdatax = is_bapi-timex
      IMPORTING
        return             = rs_return.
  ENDMETHOD.

  METHOD zif_ams_change_sap~commit.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING
        wait   = abap_true          " come back after the update task, so that the next SELECT sees the new values
      IMPORTING
        return = rs_return.
  ENDMETHOD.

  METHOD zif_ams_change_sap~rollback.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
  ENDMETHOD.
ENDCLASS.
