"! Every asset class may be read. The rights have a test of their own.
CLASS ltd_right DEFINITION INHERITING FROM zcl_ams_asset_right FOR TESTING.
  PROTECTED SECTION.
    METHODS select_classes REDEFINITION.
    METHODS may_display REDEFINITION.
ENDCLASS.
CLASS ltd_right IMPLEMENTATION.
  METHOD select_classes.
    rt_classes = VALUE #( ( '00002000' ) ).
  ENDMETHOD.
  METHOD may_display.
    rv_yes = abap_true.
  ENDMETHOD.
ENDCLASS.

"! The reader with rows of the test instead of the database.
CLASS ltd_reader DEFINITION INHERITING FROM zcl_ams_asset_reader FOR TESTING.
  PUBLIC SECTION.
    METHODS add
      IMPORTING iv_asset_no TYPE anla-anln1
                iv_valid_to TYPE anlz-bdatu DEFAULT '99991231'
                iv_plan_apc TYPE anlc-kansw DEFAULT 0
                iv_plan_dep TYPE anlc-knafa DEFAULT 0
                iv_year     TYPE anlc-gjahr DEFAULT '2027'
                iv_gone_on  TYPE anla-deakt OPTIONAL
                iv_orig_no  TYPE anla-aibn1 OPTIONAL.
  PROTECTED SECTION.
    METHODS select_rows REDEFINITION.
    METHODS rights REDEFINITION.
  PRIVATE SECTION.
    DATA mt_rows TYPE ty_rows.
ENDCLASS.
CLASS ltd_reader IMPLEMENTATION.
  METHOD add.
    APPEND VALUE #( asset_no = iv_asset_no sub_no = '0000' valid_to = iv_valid_to first_acq_date = '20191209'
                    deactivation_date = iv_gone_on plan_year = iv_year kansw = iv_plan_apc knafa = iv_plan_dep
                    orig_no = iv_orig_no orig_sub = '0000' ) TO mt_rows.
  ENDMETHOD.
  METHOD select_rows.
    LOOP AT mt_rows INTO DATA(ls_row) WHERE asset_no IN it_asset_no AND asset_no > iv_after_no.
      APPEND ls_row TO rt_rows.
      IF lines( rt_rows ) = iv_rows.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.
  METHOD rights.
    ro_right = NEW ltd_right( ).
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_reader DEFINITION FINAL FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    DATA mo_reader TYPE REF TO ltd_reader.
    METHODS setup.
    METHODS teardown.
    METHODS reason_of_read
      IMPORTING iv_asset_no      TYPE anla-anln1
                iv_day           TYPE d DEFAULT '20270112'
      RETURNING VALUE(rv_reason) TYPE string.
    METHODS pages_follow_the_token FOR TESTING RAISING zcx_ams_asset.
    METHODS full_last_page_has_no_token FOR TESTING RAISING zcx_ams_asset.
    METHODS plan_with_positive_dep FOR TESTING RAISING zcx_ams_asset.
    METHODS plan_with_negative_dep FOR TESTING RAISING zcx_ams_asset.
    METHODS year_without_a_plan FOR TESTING.
    METHODS retired_asset_needs_no_plan FOR TESTING.
    METHODS original_asset FOR TESTING RAISING zcx_ams_asset.
    METHODS unknown_asset FOR TESTING.
    METHODS no_interval_for_the_day FOR TESTING.
    METHODS list_names_the_broken_asset FOR TESTING.
ENDCLASS.

CLASS ltcl_reader IMPLEMENTATION.
  METHOD setup.
    mo_reader = NEW #( ).
  ENDMETHOD.
  METHOD teardown.
    zcl_ams_asset_reader=>page_size = 500.
  ENDMETHOD.

  METHOD pages_follow_the_token.
    zcl_ams_asset_reader=>page_size = 2.
    mo_reader->add( '000000000001' ).
    mo_reader->add( '000000000002' ).
    mo_reader->add( '000000000003' ).
    mo_reader->read_list( EXPORTING iv_company_code = '1000' iv_key_date = '20270112'
                          IMPORTING et_assets = DATA(lt_first) ev_next_token = DATA(lv_token) ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_first ) exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = lv_token exp = `000000000002-0000` ).
    mo_reader->read_list( EXPORTING iv_company_code = '1000' iv_key_date = '20270112' iv_token = lv_token
                          IMPORTING et_assets = DATA(lt_second) ev_next_token = lv_token ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_second ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lt_second[ 1 ]-asset_no exp = '000000000003' ).
    cl_abap_unit_assert=>assert_initial( lv_token ).
  ENDMETHOD.

  METHOD full_last_page_has_no_token.
    zcl_ams_asset_reader=>page_size = 2.
    mo_reader->add( '000000000001' ).
    mo_reader->add( '000000000002' ).
    mo_reader->read_list( EXPORTING iv_company_code = '1000' iv_key_date = '20270112'
                          IMPORTING et_assets = DATA(lt_assets) ev_next_token = DATA(lv_token) ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_assets ) exp = 2 ).
    cl_abap_unit_assert=>assert_initial( lv_token ).
  ENDMETHOD.

  METHOD plan_with_positive_dep.
    mo_reader->add( iv_asset_no = '000000200012' iv_plan_apc = 1200000 iv_plan_dep = 260000 ).
    DATA(ls_asset) = mo_reader->read( iv_company_code = '1000' iv_asset_no = '000000200012'
                                      iv_sub_no = '0000' iv_key_date = '20270705' ).
    cl_abap_unit_assert=>assert_equals( act = ls_asset-plan_nbv exp = 940000 ).
    cl_abap_unit_assert=>assert_equals( act = ls_asset-plan_date exp = '20271231' ).
  ENDMETHOD.

  METHOD plan_with_negative_dep.
    mo_reader->add( iv_asset_no = '000000200012' iv_plan_apc = 1200000 iv_plan_dep = -260000 ).
    DATA(ls_asset) = mo_reader->read( iv_company_code = '1000' iv_asset_no = '000000200012'
                                      iv_sub_no = '0000' iv_key_date = '20270705' ).
    cl_abap_unit_assert=>assert_equals( act = ls_asset-plan_nbv exp = 940000 ).
  ENDMETHOD.

  METHOD year_without_a_plan.
    mo_reader->add( iv_asset_no = '000000200012' iv_year = '0000' ).
    cl_abap_unit_assert=>assert_equals( act = reason_of_read( iv_asset_no = '000000200012' iv_day = '99991231' )
                                        exp = zcx_ams_asset=>no_plan ).
    cl_abap_unit_assert=>assert_initial( reason_of_read( iv_asset_no = '000000200012' iv_day = '20201231' ) ).
  ENDMETHOD.

  METHOD retired_asset_needs_no_plan.
    mo_reader->add( iv_asset_no = '000000200005' iv_year = '0000' iv_gone_on = '20261231' ).
    cl_abap_unit_assert=>assert_initial( reason_of_read( iv_asset_no = '000000200005' iv_day = '99991231' ) ).
  ENDMETHOD.

  METHOD original_asset.
    mo_reader->add( iv_asset_no = '000000320017' iv_orig_no = '000000200015' ).
    DATA(ls_asset) = mo_reader->read( iv_company_code = '1000' iv_asset_no = '000000320017'
                                      iv_sub_no = '0000' iv_key_date = '20270121' ).
    cl_abap_unit_assert=>assert_equals( act = ls_asset-orig_asset exp = '000000200015-0000' ).
  ENDMETHOD.

  METHOD unknown_asset.
    cl_abap_unit_assert=>assert_equals( act = reason_of_read( '000000999999' ) exp = zcx_ams_asset=>not_found ).
  ENDMETHOD.

  METHOD no_interval_for_the_day.
    mo_reader->add( iv_asset_no = '000000200012' iv_valid_to = '00000000' ).
    cl_abap_unit_assert=>assert_equals( act = reason_of_read( '000000200012' ) exp = zcx_ams_asset=>no_interval ).
  ENDMETHOD.

  METHOD list_names_the_broken_asset.
    mo_reader->add( '000000200012' ).
    mo_reader->add( iv_asset_no = '000000200013' iv_valid_to = '00000000' ).
    TRY.
        mo_reader->read_list( iv_company_code = '1000' iv_key_date = '20270112' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        cl_abap_unit_assert=>assert_equals( act = lx_asset->get_text( )
                                            exp = `No location for this date: 000000200013-0000` ).
    ENDTRY.
  ENDMETHOD.

  METHOD reason_of_read.
    TRY.
        mo_reader->read( iv_company_code = '1000' iv_asset_no = iv_asset_no iv_sub_no = '0000' iv_key_date = iv_day ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        rv_reason = lx_asset->reason.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.
