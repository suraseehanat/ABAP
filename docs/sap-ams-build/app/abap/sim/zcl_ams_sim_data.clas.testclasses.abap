CLASS ltcl_reader DEFINITION FINAL FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    METHODS setup.
    METHODS room IMPORTING iv_date TYPE d RETURNING VALUE(rv_room) TYPE anlz-raumn RAISING zcx_ams_asset.
    METHODS day_before_move FOR TESTING RAISING cx_static_check.
    METHODS day_of_move FOR TESTING RAISING cx_static_check.
    METHODS day_after_move FOR TESTING RAISING cx_static_check.
    METHODS first_try_takes_old_room FOR TESTING RAISING cx_static_check.
    METHODS unknown_asset FOR TESTING RAISING cx_static_check.
    METHODS before_first_interval FOR TESTING RAISING cx_static_check.
    METHODS all_fields FOR TESTING RAISING cx_static_check.
ENDCLASS.

CLASS ltcl_reader IMPLEMENTATION.
  METHOD setup.
    zcl_ams_sim_data=>fill( ).
  ENDMETHOD.
  METHOD room.
    DATA lo_reader TYPE REF TO zcl_ams_asset_reader.
    CREATE OBJECT lo_reader.
    rv_room = lo_reader->read( iv_company_code = '1000' iv_asset_no = '000000200012'
                                       iv_sub_no = '0000' iv_key_date = iv_date )-room.
  ENDMETHOD.
  METHOD day_before_move.
    cl_abap_unit_assert=>assert_equals( act = room( '20270214' ) exp = 'W-01' ).
  ENDMETHOD.
  METHOD day_of_move.
    cl_abap_unit_assert=>assert_equals( act = room( '20270215' ) exp = 'W-02' ).
  ENDMETHOD.
  METHOD day_after_move.
    cl_abap_unit_assert=>assert_equals( act = room( '20270216' ) exp = 'W-02' ).
  ENDMETHOD.
  METHOD first_try_takes_old_room.
    " the prototype of the opening story: no date in the WHERE clause
    DATA lv_room TYPE anlz-raumn.
    SELECT SINGLE anlz~raumn
      FROM anla INNER JOIN anlz ON  anlz~bukrs = anla~bukrs
                                AND anlz~anln1 = anla~anln1
                                AND anlz~anln2 = anla~anln2
      WHERE anla~bukrs = '1000' AND anla~invnr = 'TC-MC-0012'
      INTO @lv_room.
    cl_abap_unit_assert=>assert_equals( act = lv_room exp = 'W-01' ).
  ENDMETHOD.
  METHOD unknown_asset.
    DATA lo_reader TYPE REF TO zcl_ams_asset_reader.
    DATA lx_error TYPE REF TO zcx_ams_asset.
    CREATE OBJECT lo_reader.
    TRY.
        lo_reader->read( iv_company_code = '1000' iv_asset_no = '000000999999'
                                       iv_sub_no = '0000' iv_key_date = '20270216' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_ams_asset INTO lx_error.
        cl_abap_unit_assert=>assert_equals( act = lx_error->reason exp = zcx_ams_asset=>not_found ).
    ENDTRY.
  ENDMETHOD.
  METHOD before_first_interval.
    DATA lx_error TYPE REF TO zcx_ams_asset.
    TRY.
        room( '18991231' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_ams_asset INTO lx_error.
        cl_abap_unit_assert=>assert_equals( act = lx_error->reason exp = zcx_ams_asset=>no_interval ).
    ENDTRY.
  ENDMETHOD.
  METHOD all_fields.
    DATA lo_reader TYPE REF TO zcl_ams_asset_reader.
    DATA ls_asset TYPE zcl_ams_asset_reader=>ty_asset.
    CREATE OBJECT lo_reader.
    ls_asset = lo_reader->read( iv_company_code = '1000' iv_asset_no = '000000200012'
                                       iv_sub_no = '0000' iv_key_date = '20270216' ).
    cl_abap_unit_assert=>assert_equals( act = ls_asset-tag_no exp = 'TC-MC-0012' ).
    cl_abap_unit_assert=>assert_equals( act = ls_asset-cost_center exp = '0000001010' ).
    cl_abap_unit_assert=>assert_equals( act = ls_asset-location exp = 'WELD' ).
    cl_abap_unit_assert=>assert_equals( act = ls_asset-asset_class exp = '00002000' ).
  ENDMETHOD.
ENDCLASS.
