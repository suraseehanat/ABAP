"! An SAP with one asset. Like the real one it keeps changes back until the commit.
CLASS ltd_sap DEFINITION FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_ams_change_sap.
    DATA asset TYPE zif_ams_change_sap=>ty_asset.
    DATA last_asset TYPE zif_ams_change_sap=>ty_asset.      " the asset in its last interval, when that is another one
    DATA messages TYPE STANDARD TABLE OF zams_message WITH DEFAULT KEY.
    DATA sent TYPE zif_ams_change_sap=>ty_bapi.
    DATA steps TYPE string.                                 " what was called, in this order
    DATA forbidden TYPE abap_bool.
    DATA refusal TYPE bapiret2.                             " answer of the BAPI when it is not content
    DATA ignores_room TYPE abap_bool.                       " says yes and does nothing
    DATA rival TYPE zams_message.                           " the same message, saved by another call a moment ago
  PRIVATE SECTION.
    DATA ms_new_asset TYPE zif_ams_change_sap=>ty_asset.
    DATA ms_new_message TYPE zams_message.
ENDCLASS.

CLASS ltd_sap IMPLEMENTATION.
  METHOD zif_ams_change_sap~find_message.
    READ TABLE messages INTO rs_message WITH KEY message_id = iv_message_id.
  ENDMETHOD.
  METHOD zif_ams_change_sap~add_message.
    steps = |{ steps } message|.
    ms_new_message = is_message.
  ENDMETHOD.
  METHOD zif_ams_change_sap~remove_message.
    steps = |{ steps } forget|.
    DELETE messages WHERE message_id = iv_message_id.
  ENDMETHOD.
  METHOD zif_ams_change_sap~find_asset.
    IF iv_asset_no = '000000200012' AND iv_sub_no = '0000'.
      rs_asset = COND #( WHEN last_asset IS NOT INITIAL AND iv_key_date >= asset-last_from THEN last_asset ELSE asset ).
    ENDIF.
  ENDMETHOD.
  METHOD zif_ams_change_sap~may_change.
    rv_yes = xsdbool( forbidden = abap_false ).
  ENDMETHOD.
  METHOD zif_ams_change_sap~has_location.
    rv_yes = xsdbool( iv_plant = '1000' AND ( iv_location = 'WELD' OR iv_location = 'OFFICE' ) ).
  ENDMETHOD.
  METHOD zif_ams_change_sap~change_asset.
    steps = |{ steps } bapi|.
    sent = is_bapi.
    ms_new_asset = asset.
    IF refusal IS NOT INITIAL.
      rs_return = refusal.
      RETURN.
    ENDIF.
    IF is_bapi-timex-location = abap_true.
      ms_new_asset-location = is_bapi-time-location.
    ENDIF.
    IF is_bapi-timex-room = abap_true AND ignores_room = abap_false.
      ms_new_asset-room = is_bapi-time-room.
    ENDIF.
    IF is_bapi-generalx-serial_no = abap_true.
      ms_new_asset-serial_no = is_bapi-general-serial_no.
    ENDIF.
    IF is_bapi-inventoryx IS NOT INITIAL.
      ms_new_asset-counted_on = is_bapi-inventory-date.
      ms_new_asset-count_note = is_bapi-inventory-note.
    ENDIF.
  ENDMETHOD.
  METHOD zif_ams_change_sap~commit.
    steps = |{ steps } commit|.
    IF rival IS NOT INITIAL.
      asset = ms_new_asset.
      APPEND rival TO messages.
      rs_return = VALUE #( type = 'E' id = 'S&' number = '150' ).
      RETURN.
    ENDIF.
    IF ms_new_asset IS NOT INITIAL.
      asset = ms_new_asset.
    ENDIF.
    IF ms_new_message IS NOT INITIAL.
      APPEND ms_new_message TO messages.
    ENDIF.
    CLEAR: ms_new_asset, ms_new_message.
  ENDMETHOD.
  METHOD zif_ams_change_sap~rollback.
    steps = |{ steps } rollback|.
    CLEAR: ms_new_asset, ms_new_message.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_change DEFINITION FINAL FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    DATA mo_sap TYPE REF TO ltd_sap.
    DATA ms_move TYPE zcl_ams_asset_change=>ty_change.
    METHODS setup.
    METHODS send RETURNING VALUE(rs_change) TYPE zcl_ams_asset_change=>ty_change RAISING zcx_ams_change.
    METHODS refusal RETURNING VALUE(rv_code) TYPE string.
    METHODS move_is_written_once FOR TESTING RAISING zcx_ams_change.
    METHODS equal_values_are_not_written FOR TESTING RAISING zcx_ams_change.
    METHODS repeated_after_a_correction FOR TESTING RAISING zcx_ams_change.
    METHODS two_at_the_same_moment FOR TESTING RAISING zcx_ams_change.
    METHODS id_of_another_change FOR TESTING RAISING zcx_ams_change.
    METHODS unknown_asset FOR TESTING.
    METHODS missing_right FOR TESTING.
    METHODS location_of_another_plant FOR TESTING.
    METHODS location_without_a_room FOR TESTING RAISING zcx_ams_change.
    METHODS newer_interval FOR TESTING.
    METHODS newer_place FOR TESTING.
    METHODS newer_interval_same_place FOR TESTING RAISING zcx_ams_change.
    METHODS refused_by_the_bapi FOR TESTING.
    METHODS yes_without_a_change FOR TESTING.
    METHODS test_run_writes_nothing FOR TESTING RAISING zcx_ams_change.
    METHODS serial_number FOR TESTING RAISING zcx_ams_change.
    METHODS day_of_the_count FOR TESTING RAISING zcx_ams_change.
    METHODS question_for_the_answer FOR TESTING RAISING zcx_ams_change.
ENDCLASS.

CLASS ltcl_change IMPLEMENTATION.
  METHOD setup.
    mo_sap = NEW #( ).
    mo_sap->asset = VALUE #( asset_class = '00002000' plant = '1000' location = 'WELD' room = 'W-01' last_from = '19000101' ).
    ms_move = VALUE #( message_id = '41' kind = 'MOVE' company_code = '1000' asset_no = '200012' sub_no = '0'
                       effective_on = '20270215' fields = 'location,room' location = 'WELD' room = 'W-02' ).
  ENDMETHOD.
  METHOD send.
    rs_change = NEW zcl_ams_asset_change( mo_sap )->move( ms_move ).
  ENDMETHOD.
  METHOD refusal.
    TRY.
        send( ).
      CATCH zcx_ams_change INTO DATA(lx_change).
        rv_code = |{ lx_change->if_t100_message~t100key-msgid }/{ lx_change->if_t100_message~t100key-msgno }|.
    ENDTRY.
  ENDMETHOD.

  METHOD move_is_written_once.
    DATA(ls_first) = send( ).
    cl_abap_unit_assert=>assert_equals( act = |{ ls_first-done }{ ls_first-written }| exp = `XX` ).
    cl_abap_unit_assert=>assert_equals( act = mo_sap->asset-room exp = 'W-02' ).
    cl_abap_unit_assert=>assert_equals( act = mo_sap->steps exp = ` bapi message commit` ).   " the message before the commit
    cl_abap_unit_assert=>assert_equals( act = send( ) exp = ls_first ).
    cl_abap_unit_assert=>assert_equals( act = mo_sap->steps exp = ` bapi message commit` ).
  ENDMETHOD.

  METHOD equal_values_are_not_written.
    mo_sap->asset-room = 'W-02'.
    DATA(ls_answer) = send( ).
    cl_abap_unit_assert=>assert_equals( act = ls_answer-done exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = ls_answer-written exp = abap_false ).
    cl_abap_unit_assert=>assert_equals( act = mo_sap->steps exp = ` message commit` ).
  ENDMETHOD.

  METHOD repeated_after_a_correction.
    send( ).
    mo_sap->asset-room = 'W-01'.                            " an accountant puts it back
    cl_abap_unit_assert=>assert_equals( act = send( )-done exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = mo_sap->asset-room exp = 'W-01' ).
  ENDMETHOD.

  METHOD two_at_the_same_moment.
    mo_sap->rival = VALUE #( message_id = '41' written = abap_true saved_on = '20270215' saved_at = '153000' ).
    cl_abap_unit_assert=>assert_equals( act = send( )-changed_at exp = '2027-02-15T15:30:00' ).    " answer of the winner
    cl_abap_unit_assert=>assert_equals( act = lines( mo_sap->messages ) exp = 1 ).
  ENDMETHOD.

  METHOD id_of_another_change.
    send( ).
    ms_move-effective_on = '20270301'.
    cl_abap_unit_assert=>assert_equals( act = refusal( ) exp = `ZAMS/005` ).
    ms_move-effective_on = '20270215'.
    ms_move-room = 'W-07'.                                  " the same asset and day, but another room
    cl_abap_unit_assert=>assert_equals( act = refusal( ) exp = `ZAMS/005` ).
  ENDMETHOD.

  METHOD unknown_asset.
    ms_move-asset_no = '200099'.
    cl_abap_unit_assert=>assert_equals( act = refusal( ) exp = `AA/001` ).
  ENDMETHOD.

  METHOD missing_right.
    mo_sap->forbidden = abap_true.
    cl_abap_unit_assert=>assert_equals( act = refusal( ) exp = `AA/048` ).
    cl_abap_unit_assert=>assert_initial( mo_sap->steps ).
  ENDMETHOD.

  METHOD location_of_another_plant.
    ms_move-location = 'WH01'.
    cl_abap_unit_assert=>assert_equals( act = refusal( ) exp = `00/058` ).
    cl_abap_unit_assert=>assert_initial( mo_sap->steps ).
  ENDMETHOD.

  METHOD location_without_a_room.
    ms_move-location = 'OFFICE'.
    CLEAR ms_move-room.
    send( ).
    cl_abap_unit_assert=>assert_equals( act = mo_sap->sent-timex
      exp = VALUE bapi1022_feglg003x( from_date = abap_true location = abap_true room = abap_true ) ).
    cl_abap_unit_assert=>assert_initial( mo_sap->asset-room ).
  ENDMETHOD.

  METHOD newer_interval.
    mo_sap->asset-last_from = '20270301'.
    cl_abap_unit_assert=>assert_equals( act = refusal( ) exp = `ZAMS/003` ).
    cl_abap_unit_assert=>assert_initial( mo_sap->steps ).
  ENDMETHOD.

  METHOD newer_place.
    mo_sap->asset-room = 'W-02'.                            " what AMS wants, but only until the end of February
    mo_sap->asset-last_from = '20270301'.
    mo_sap->last_asset = mo_sap->asset.
    mo_sap->last_asset-room = 'W-05'.
    cl_abap_unit_assert=>assert_equals( act = refusal( ) exp = `ZAMS/003` ).
    cl_abap_unit_assert=>assert_initial( mo_sap->steps ).
  ENDMETHOD.

  METHOD newer_interval_same_place.
    mo_sap->asset-room = 'W-02'.
    mo_sap->asset-last_from = '20270301'.                   " a new cost center for example
    cl_abap_unit_assert=>assert_equals( act = send( )-done exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = mo_sap->steps exp = ` message commit` ).
  ENDMETHOD.

  METHOD refused_by_the_bapi.
    mo_sap->refusal = VALUE #( type = 'E' id = 'AA' number = '003' ).
    cl_abap_unit_assert=>assert_equals( act = refusal( ) exp = `AA/003` ).
    cl_abap_unit_assert=>assert_equals( act = mo_sap->steps exp = ` bapi rollback` ).
  ENDMETHOD.

  METHOD yes_without_a_change.
    mo_sap->ignores_room = abap_true.
    cl_abap_unit_assert=>assert_equals( act = refusal( ) exp = `ZAMS/004` ).
    cl_abap_unit_assert=>assert_initial( mo_sap->messages ).    " so that a repetition tries again
  ENDMETHOD.

  METHOD test_run_writes_nothing.
    ms_move-test_run = abap_true.
    ms_move-done = abap_true.                               " nobody can order this answer
    DATA(ls_answer) = send( ).
    cl_abap_unit_assert=>assert_initial( |{ ls_answer-done }{ ls_answer-written }| ).
    cl_abap_unit_assert=>assert_equals( act = mo_sap->steps exp = ` bapi rollback` ).
  ENDMETHOD.

  METHOD serial_number.
    DATA(ls_change) = ms_move.
    ls_change-kind = 'TAG'.
    ls_change-fields = 'serial_no'.
    ls_change-serial_no = '4711'.
    NEW zcl_ams_asset_change( mo_sap )->tag( ls_change ).
    cl_abap_unit_assert=>assert_equals( act = mo_sap->sent exp = VALUE zif_ams_change_sap=>ty_bapi(
      general-serial_no = '000000000000004711' generalx-serial_no = abap_true ) ).
  ENDMETHOD.

  METHOD day_of_the_count.
    DATA(ls_change) = ms_move.
    ls_change-kind = 'COUNT'.
    ls_change-fields = 'counted_on,count_note'.
    ls_change-counted_on = '20271125'.
    ls_change-count_note = 'CR-2027-01'.
    mo_sap->asset-last_from = '20270401'.                   " newer intervals do not matter here
    NEW zcl_ams_asset_change( mo_sap )->count( ls_change ).
    " INCLUDE_IN_LIST has no mark: without it the asset would drop out of the inventory list of SAP
    cl_abap_unit_assert=>assert_equals( act = mo_sap->sent exp = VALUE zif_ams_change_sap=>ty_bapi(
      inventory  = VALUE #( date = '20271125' note = 'CR-2027-01' )
      inventoryx = VALUE #( date = abap_true note = abap_true ) ) ).
  ENDMETHOD.

  METHOD question_for_the_answer.
    DATA(ls_answer) = send( ).
    DATA(ls_again) = NEW zcl_ams_asset_change( mo_sap )->answer_to( '41' ).
    cl_abap_unit_assert=>assert_equals( act = ls_again-changed_at exp = ls_answer-changed_at ).
    TRY.
        NEW zcl_ams_asset_change( mo_sap )->answer_to( '42' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_ams_change INTO DATA(lx_change).
        cl_abap_unit_assert=>assert_equals( act = lx_change->get_text( ) exp = `Message 42 is not known` ).
    ENDTRY.
  ENDMETHOD.
ENDCLASS.
