"! The BAPI of the simulation on the tables of the sample company. Nothing is committed.
CLASS ltcl_bapi DEFINITION FINAL FOR TESTING RISK LEVEL DANGEROUS DURATION SHORT.
  PRIVATE SECTION.
    METHODS teardown.
    METHODS set_room
      IMPORTING iv_from        TYPE d DEFAULT '20280115'
                iv_room        TYPE anlz-raumn DEFAULT 'P-01'
      RETURNING VALUE(rv_text) TYPE string.
    METHODS intervals RETURNING VALUE(rv_text) TYPE string.
    METHODS interval_is_cut_in_two FOR TESTING.
    METHODS first_day_of_an_interval FOR TESTING.
    METHODS only_marked_fields_change FOR TESTING.
    METHODS open_in_as02 FOR TESTING.
    METHODS closed_year FOR TESTING.
    METHODS closed_field FOR TESTING.
    METHODS unknown_asset FOR TESTING.
    METHODS rollback_takes_it_back FOR TESTING.
    METHODS message_and_asset_together FOR TESTING.
ENDCLASS.

CLASS ltcl_bapi IMPLEMENTATION.
  METHOD teardown.
    ROLLBACK WORK.
  ENDMETHOD.
  METHOD set_room.
    DATA ls_return TYPE bapiret2.
    CALL FUNCTION 'BAPI_FIXEDASSET_CHANGE'
      EXPORTING
        companycode        = '1000'
        asset              = '000000200007'
        subnumber          = '0000'
        timedependentdata  = VALUE bapi1022_feglg003( from_date = iv_from room = iv_room location = 'PAINT' )
        timedependentdatax = VALUE bapi1022_feglg003x( from_date = abap_true room = abap_true )
      IMPORTING
        return             = ls_return.
    rv_text = |{ ls_return-type } { ls_return-id } { ls_return-number }: { ls_return-message }|.
  ENDMETHOD.
  METHOD intervals.
    SELECT * FROM anlz WHERE anln1 = '000000200007' ORDER BY adatu INTO TABLE @DATA(lt_anlz).
    LOOP AT lt_anlz INTO DATA(ls_anlz).
      rv_text = |{ rv_text }{ ls_anlz-adatu }-{ ls_anlz-bdatu } { ls_anlz-stort } { ls_anlz-raumn } |.
    ENDLOOP.
  ENDMETHOD.

  METHOD interval_is_cut_in_two.
    cl_abap_unit_assert=>assert_equals( act = set_room( iv_room = 'P-09' )
                                        exp = `S BAPI1022 008: Asset 200007, subnumber 0 was changed` ).
    cl_abap_unit_assert=>assert_equals( act = intervals( )
                                        exp = `19000101-20280114 PRESS P-01 20280115-99991231 PRESS P-09 ` ).
  ENDMETHOD.

  METHOD first_day_of_an_interval.
    set_room( iv_room = 'P-09' ).
    set_room( iv_room = 'P-08' ).
    cl_abap_unit_assert=>assert_equals( act = intervals( )
                                        exp = `19000101-20280114 PRESS P-01 20280115-99991231 PRESS P-08 ` ).
  ENDMETHOD.

  METHOD only_marked_fields_change.
    set_room( iv_from = '19000101' iv_room = 'P-09' ).          " the location has a value, but no mark
    cl_abap_unit_assert=>assert_equals( act = intervals( ) exp = `19000101-99991231 PRESS P-09 ` ).
  ENDMETHOD.

  METHOD open_in_as02.
    INSERT zams_sim_lock FROM @( VALUE #( bukrs = '1000' anln1 = '000000200007' anln2 = '0000' guname = 'AAUSER01' ) ).
    cl_abap_unit_assert=>assert_equals( act = set_room( )
                                        exp = `E AA 003: Asset 1000 200007 0 is being processed by user AAUSER01` ).
  ENDMETHOD.

  METHOD closed_year.
    INSERT t093b FROM @( VALUE #( bukrs = '1000' afabe = '01' abgja = '2027' ) ).
    cl_abap_unit_assert=>assert_equals( act = set_room( iv_from = '20271231' )
                                        exp = `E AY 257: Interval in closed fiscal year: editing not possible` ).
    cl_abap_unit_assert=>assert_equals( act = substring( val = set_room( iv_from = '20280101' ) len = 1 ) exp = `S` ).
  ENDMETHOD.

  METHOD closed_field.
    INSERT zams_sim_closed FROM @( VALUE #( anlkl = '00002000' fieldname = 'RAUMN' layout = '2000' ) ).
    cl_abap_unit_assert=>assert_equals( act = set_room( )
      exp = `E AIST 001: According to screen layout 2000, field RAUMN of asset 200007 0 cannot be changed` ).
  ENDMETHOD.

  METHOD unknown_asset.
    DATA(ls_return) = NEW zcl_ams_sim_as02( iv_company_code = '1000' iv_asset_no = '000000200099' iv_sub_no = '0000' )->change(
      is_general = VALUE #( ) is_generalx = VALUE #( ) is_inventory = VALUE #( ) is_inventoryx = VALUE #( )
      is_time = VALUE #( ) is_timex = VALUE #( ) ).
    cl_abap_unit_assert=>assert_equals( act = ls_return-message exp = `Asset 200099 0 not in company code 1000` ).
  ENDMETHOD.

  METHOD rollback_takes_it_back.
    set_room( iv_room = 'P-09' ).
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
    cl_abap_unit_assert=>assert_equals( act = intervals( ) exp = `19000101-99991231 PRESS P-01 ` ).
  ENDMETHOD.

  METHOD message_and_asset_together.
    DATA(lo_sap) = NEW zcl_ams_change_sap( ).
    set_room( iv_room = 'P-09' ).
    lo_sap->zif_ams_change_sap~add_message( VALUE #( message_id = '7' kind = 'MOVE' ) ).
    cl_abap_unit_assert=>assert_equals( act = lo_sap->zif_ams_change_sap~find_message( '7' )-kind exp = 'MOVE' ).
    lo_sap->zif_ams_change_sap~rollback( ).
    cl_abap_unit_assert=>assert_initial( lo_sap->zif_ams_change_sap~find_message( '7' ) ).
    cl_abap_unit_assert=>assert_equals( act = intervals( ) exp = `19000101-99991231 PRESS P-01 ` ).
  ENDMETHOD.
ENDCLASS.
