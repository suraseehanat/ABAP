CLASS ltcl_message DEFINITION FINAL FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    DATA ms_change TYPE zcl_ams_change_message=>ty_change.
    METHODS setup.
    METHODS message RETURNING VALUE(ro_message) TYPE REF TO zcl_ams_change_message RAISING zcx_ams_change.
    METHODS text_of_refusal RETURNING VALUE(rv_text) TYPE string.
    METHODS format_of_the_database FOR TESTING RAISING zcx_ams_change.
    METHODS number_that_is_no_number FOR TESTING RAISING zcx_ams_change.
    METHODS first_difference FOR TESTING RAISING zcx_ams_change.
    METHODS only_named_fields_count FOR TESTING RAISING zcx_ams_change.
    METHODS all_seven_fields FOR TESTING RAISING zcx_ams_change.
    METHODS forbidden_field FOR TESTING.
    METHODS nothing_to_change FOR TESTING.
    METHODS message_without_an_id FOR TESTING.
ENDCLASS.

CLASS ltcl_message IMPLEMENTATION.
  METHOD setup.
    ms_change = VALUE #( message_id = '41' kind = 'MOVE' company_code = '1000' asset_no = '200012' sub_no = '0'
                         effective_on = '20270215' fields = 'location,room' location = 'weld' room = 'w-02' ).
  ENDMETHOD.
  METHOD message.
    ro_message = NEW #( is_change  = ms_change
                        it_allowed = VALUE #( ( `LOCATION` ) ( `ROOM` ) ( `HOLDER_NO` ) ( `TAG_NO` ) ( `SERIAL_NO` )
                                              ( `COUNTED_ON` ) ( `COUNT_NOTE` ) ) ).
  ENDMETHOD.
  METHOD text_of_refusal.
    TRY.
        message( ).
      CATCH zcx_ams_change INTO DATA(lx_change).
        rv_text = lx_change->get_text( ).
    ENDTRY.
  ENDMETHOD.

  METHOD format_of_the_database.
    ms_change-serial_no = '4711'.
    DATA(ls_change) = message( )->change.
    cl_abap_unit_assert=>assert_equals( act = |{ ls_change-asset_no }-{ ls_change-sub_no }| exp = `000000200012-0000` ).
    cl_abap_unit_assert=>assert_equals( act = |{ ls_change-location } { ls_change-room }| exp = `WELD W-02` ).
    cl_abap_unit_assert=>assert_equals( act = ls_change-serial_no exp = '000000000000004711' ).
    cl_abap_unit_assert=>assert_equals( act = message( )->new_values exp = 'LOCATION=WELD;ROOM=W-02;' ).
  ENDMETHOD.

  METHOD number_that_is_no_number.
    ms_change-serial_no = 'sw35-2611-078'.
    cl_abap_unit_assert=>assert_equals( act = message( )->change-serial_no exp = 'SW35-2611-078' ).
    CLEAR ms_change-serial_no.
    cl_abap_unit_assert=>assert_initial( message( )->change-serial_no ).
  ENDMETHOD.

  METHOD first_difference.
    cl_abap_unit_assert=>assert_equals( act = message( )->different_field( VALUE #( location = 'WELD' room = 'W-01' ) )
                                        exp = `ROOM` ).
    cl_abap_unit_assert=>assert_initial( message( )->different_field( VALUE #( location = 'WELD' room = 'W-02' ) ) ).
  ENDMETHOD.

  METHOD only_named_fields_count.
    ms_change-fields = 'room'.
    cl_abap_unit_assert=>assert_initial( message( )->different_field( VALUE #( location = 'PRESS' room = 'W-02' ) ) ).
    cl_abap_unit_assert=>assert_equals( act = message( )->to_bapi( )
      exp = VALUE zif_ams_change_sap=>ty_bapi( time  = VALUE #( from_date = '20270215' room = 'W-02' )
                                               timex = VALUE #( from_date = abap_true room = abap_true ) ) ).
  ENDMETHOD.

  METHOD all_seven_fields.
    ms_change-fields = 'location,room,holder_no,tag_no,serial_no,counted_on,count_note'.
    DATA(ls_bapi) = message( )->to_bapi( ).
    cl_abap_unit_assert=>assert_equals( act = ls_bapi-timex exp = VALUE bapi1022_feglg003x(
      from_date = abap_true location = abap_true room = abap_true person_no = abap_true ) ).
    cl_abap_unit_assert=>assert_equals( act = ls_bapi-generalx exp = VALUE bapi1022_feglg001x(
      serial_no = abap_true invent_no = abap_true ) ).
    cl_abap_unit_assert=>assert_equals( act = ls_bapi-inventoryx exp = VALUE bapi1022_feglg011x(
      date = abap_true note = abap_true ) ).
  ENDMETHOD.

  METHOD forbidden_field.
    ms_change-fields = 'location,cost_center'.
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( )
                                        exp = `Field COST_CENTER is not allowed in a message of kind MOVE` ).
  ENDMETHOD.

  METHOD nothing_to_change.
    CLEAR ms_change-fields.
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( ) exp = `The message has no fields` ).
  ENDMETHOD.

  METHOD message_without_an_id.
    CLEAR ms_change-message_id.
    cl_abap_unit_assert=>assert_equals( act = text_of_refusal( ) exp = `The message has no message_id` ).
  ENDMETHOD.
ENDCLASS.
