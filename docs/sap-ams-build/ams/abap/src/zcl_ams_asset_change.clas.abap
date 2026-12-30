"! Puts into the asset master record what AMS has decided: the place, the label, the day of the last count.
"!
"! A message can come twice, because an answer can get lost. ZAMS_MESSAGE remembers every message that is done.
"! Comparing the values is not enough. Example: SAP has changed the room to W-02, the answer got lost, and before
"! AMS asks again an accountant puts W-01 back. The values differ, but this message is done. Writing it again would
"! undo the work of the accountant without a word. AMS gets the old answer, and its next reading finds the conflict.
CLASS zcl_ams_asset_change DEFINITION PUBLIC CREATE PUBLIC.
  PUBLIC SECTION.
    TYPES ty_change TYPE zcl_ams_change_message=>ty_change.
    METHODS constructor IMPORTING io_sap TYPE REF TO zif_ams_change_sap OPTIONAL.
    "! Place and holder from a day on: location, room, holder_no
    METHODS move IMPORTING is_change TYPE ty_change RETURNING VALUE(rs_change) TYPE ty_change RAISING zcx_ams_change.
    "! What the asset carries: tag_no, serial_no
    METHODS tag IMPORTING is_change TYPE ty_change RETURNING VALUE(rs_change) TYPE ty_change RAISING zcx_ams_change.
    "! Result of a count: counted_on, count_note
    METHODS count IMPORTING is_change TYPE ty_change RETURNING VALUE(rs_change) TYPE ty_change RAISING zcx_ams_change.
    "! What a message was answered when it was done
    METHODS answer_to
      IMPORTING iv_message_id    TYPE zams_message-message_id
      RETURNING VALUE(rs_change) TYPE ty_change
      RAISING   zcx_ams_change.

  PRIVATE SECTION.
    DATA mo_sap TYPE REF TO zif_ams_change_sap.
    DATA mo_message TYPE REF TO zcl_ams_change_message.

    METHODS change
      IMPORTING is_change        TYPE ty_change
                it_allowed       TYPE zcl_ams_change_message=>ty_fields
      RETURNING VALUE(rs_change) TYPE ty_change
      RAISING   zcx_ams_change.
    METHODS find_asset
      IMPORTING iv_day          TYPE anlz-adatu
      RETURNING VALUE(rs_asset) TYPE zif_ams_change_sap=>ty_asset
      RAISING   zcx_ams_change.
    METHODS check_place IMPORTING is_asset TYPE zif_ams_change_sap=>ty_asset RAISING zcx_ams_change.
    METHODS call_bapi RAISING zcx_ams_change.
    METHODS save
      IMPORTING iv_written     TYPE abap_bool
      RETURNING VALUE(rs_done) TYPE zams_message
      RAISING   zcx_ams_change.
    METHODS check_result RAISING zcx_ams_change.
    METHODS with_answer
      IMPORTING is_change        TYPE ty_change
                is_done          TYPE zams_message
      RETURNING VALUE(rs_change) TYPE ty_change.
    METHODS refuse IMPORTING is_return TYPE bapiret2 RAISING zcx_ams_change.
ENDCLASS.

CLASS zcl_ams_asset_change IMPLEMENTATION.
  METHOD constructor.
    mo_sap = COND #( WHEN io_sap IS BOUND THEN io_sap ELSE NEW zcl_ams_change_sap( ) ).
  ENDMETHOD.

  METHOD move.
    rs_change = change( is_change = is_change it_allowed = VALUE #( ( `LOCATION` ) ( `ROOM` ) ( `HOLDER_NO` ) ) ).
  ENDMETHOD.

  METHOD tag.
    rs_change = change( is_change = is_change it_allowed = VALUE #( ( `TAG_NO` ) ( `SERIAL_NO` ) ) ).
  ENDMETHOD.

  METHOD count.
    rs_change = change( is_change = is_change it_allowed = VALUE #( ( `COUNTED_ON` ) ( `COUNT_NOTE` ) ) ).
  ENDMETHOD.

  METHOD change.
    mo_message = NEW #( is_change = is_change it_allowed = it_allowed ).
    rs_change = mo_message->change.

    DATA(ls_done) = mo_sap->find_message( rs_change-message_id ).
    IF ls_done IS NOT INITIAL.
      mo_message->check_same_work( ls_done ).
      rs_change = with_answer( is_change = rs_change is_done = ls_done ).
      RETURN.
    ENDIF.

    " 1 What does SAP have now?
    DATA(ls_asset) = find_asset( rs_change-effective_on ).
    " 2 Equal already, on this day and in the last interval: nothing to write
    DATA(lv_write) = xsdbool( mo_message->different_field( ls_asset ) IS NOT INITIAL
                           OR mo_message->different_field( find_asset( ls_asset-last_from ) ) IS NOT INITIAL ).
    IF lv_write = abap_true.
      " 3 Check what the BAPI may not check, 4 change
      check_place( ls_asset ).
      call_bapi( ).
    ENDIF.
    IF rs_change-test_run = abap_true.
      mo_sap->rollback( ).
      RETURN.
    ENDIF.
    " 5 Commit, 6 read again
    ls_done = save( lv_write ).
    rs_change = with_answer( is_change = rs_change is_done = ls_done ).
  ENDMETHOD.

  METHOD find_asset.
    DATA(ls_change) = mo_message->change.
    rs_asset = mo_sap->find_asset( iv_company_code = ls_change-company_code
                                   iv_asset_no     = ls_change-asset_no
                                   iv_sub_no       = ls_change-sub_no
                                   iv_key_date     = iv_day ).
    IF rs_asset IS INITIAL.
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e001(aa)
        WITH |{ ls_change-asset_no ALPHA = OUT }| |{ ls_change-sub_no ALPHA = OUT }| ls_change-company_code.
    ENDIF.
    IF mo_sap->may_change( iv_company_code = ls_change-company_code iv_asset_class = rs_asset-asset_class ) = abap_false.
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e048(aa)
        WITH 'A_S_ANLKL' '02' ls_change-company_code rs_asset-asset_class.
    ENDIF.
  ENDMETHOD.

  METHOD check_place.
    DATA(ls_change) = mo_message->change.
    DATA(ls_timex) = mo_message->to_bapi( )-timex.
    IF ls_timex-location = abap_true AND ls_change-location IS NOT INITIAL
    AND mo_sap->has_location( iv_plant = is_asset-plant iv_location = ls_change-location ) = abap_false.
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e058(00) WITH is_asset-plant ls_change-location space 'T499S'.
    ENDIF.
    " Only the older interval would change. The place of today would stay as it is.
    IF ls_timex IS NOT INITIAL AND is_asset-last_from > ls_change-effective_on.
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e003(zams)
        WITH |{ ls_change-asset_no ALPHA = OUT }| |{ ls_change-sub_no ALPHA = OUT }|
             |{ is_asset-last_from DATE = ISO }| |{ ls_change-effective_on DATE = ISO }|.
    ENDIF.
  ENDMETHOD.

  METHOD call_bapi.
    DATA(ls_return) = mo_sap->change_asset( iv_company_code = mo_message->change-company_code
                                            iv_asset_no     = mo_message->change-asset_no
                                            iv_sub_no       = mo_message->change-sub_no
                                            is_bapi         = mo_message->to_bapi( ) ).
    IF ls_return-type CA 'EA'.
      mo_sap->rollback( ).                  " also gives back the lock on the asset
      refuse( ls_return ).
    ENDIF.
  ENDMETHOD.

  METHOD save.
    rs_done = CORRESPONDING #( mo_message->change ).
    rs_done-new_values = mo_message->new_values.
    rs_done-written = iv_written.
    rs_done-saved_by = sy-uname.
    rs_done-saved_on = sy-datum.
    rs_done-saved_at = sy-uzeit.
    mo_sap->add_message( rs_done ).
    DATA(ls_return) = mo_sap->commit( ).
    IF ls_return-type CA 'EA'.
      " The same message can run twice at the same moment. The key of ZAMS_MESSAGE lets only one of them write.
      " The other one loses all its changes and comes here: it gives the answer of the winner.
      rs_done = mo_sap->find_message( mo_message->change-message_id ).
      IF rs_done IS INITIAL.
        refuse( ls_return ).
      ENDIF.
      RETURN.
    ENDIF.
    check_result( ).
  ENDMETHOD.

  METHOD check_result.
    DATA(lv_field) = mo_message->different_field( find_asset( mo_message->change-effective_on ) ).
    IF lv_field IS INITIAL.
      RETURN.
    ENDIF.
    " SAP said yes but did not take the value. The message is not done, so a repetition has to try again.
    mo_sap->remove_message( mo_message->change-message_id ).
    mo_sap->commit( ).
    RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e004(zams)
      WITH lv_field |{ mo_message->change-asset_no ALPHA = OUT }| |{ mo_message->change-sub_no ALPHA = OUT }|.
  ENDMETHOD.

  METHOD answer_to.
    DATA(ls_done) = mo_sap->find_message( iv_message_id ).
    IF ls_done IS INITIAL.
      RAISE EXCEPTION TYPE zcx_ams_change MESSAGE e006(zams) WITH iv_message_id.
    ENDIF.
    rs_change = with_answer( is_change = CORRESPONDING #( ls_done ) is_done = ls_done ).
  ENDMETHOD.

  METHOD with_answer.
    rs_change = is_change.
    rs_change-done = abap_true.
    rs_change-written = is_done-written.
    rs_change-changed_at = |{ is_done-saved_on DATE = ISO }T{ is_done-saved_at TIME = ISO }|.
  ENDMETHOD.

  METHOD refuse.
    RAISE EXCEPTION TYPE zcx_ams_change
      MESSAGE ID is_return-id TYPE is_return-type NUMBER is_return-number
      WITH is_return-message_v1 is_return-message_v2 is_return-message_v3 is_return-message_v4.
  ENDMETHOD.
ENDCLASS.
