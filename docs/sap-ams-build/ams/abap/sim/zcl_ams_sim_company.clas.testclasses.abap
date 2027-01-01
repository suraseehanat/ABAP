CLASS ltcl_assets DEFINITION FINAL FOR TESTING RISK LEVEL DANGEROUS DURATION SHORT.
  PRIVATE SECTION.
    METHODS teardown.
    METHODS at
      IMPORTING iv_asset_no     TYPE anla-anln1
                iv_day          TYPE d
      RETURNING VALUE(rs_asset) TYPE zcl_ams_asset_reader=>ty_asset
      RAISING   zcx_ams_asset.
    METHODS all_at IMPORTING iv_day TYPE d RETURNING VALUE(rt_assets) TYPE zcl_ams_asset_reader=>ty_assets RAISING zcx_ams_asset.
    METHODS new_room IMPORTING iv_from TYPE d iv_to TYPE d iv_room TYPE anlz-raumn.
    METHODS all_fields FOR TESTING RAISING zcx_ams_asset.
    METHODS forklift_changes_plant FOR TESTING RAISING zcx_ams_asset.
    METHODS future_interval_waits FOR TESTING RAISING zcx_ams_asset.
    METHODS reversed_interval_is_ignored FOR TESTING RAISING zcx_ams_asset.
    METHODS day_before_every_interval FOR TESTING.
    METHODS plan_of_the_company FOR TESTING RAISING zcx_ams_asset.
    METHODS list_equals_single_reads FOR TESTING RAISING zcx_ams_asset.
ENDCLASS.

CLASS ltcl_assets IMPLEMENTATION.
  METHOD teardown.
    ROLLBACK WORK.
  ENDMETHOD.
  METHOD at.
    rs_asset = NEW zcl_ams_asset_reader( )->read( iv_company_code = '1000' iv_asset_no = iv_asset_no
                                                  iv_sub_no = '0000' iv_key_date = iv_day ).
  ENDMETHOD.
  METHOD all_at.
    NEW zcl_ams_asset_reader( )->read_list( EXPORTING iv_company_code = '1000' iv_key_date = iv_day
                                            IMPORTING et_assets = rt_assets ).
  ENDMETHOD.
  METHOD new_room.
    DATA ls_anlz TYPE anlz.
    SELECT SINGLE * FROM anlz WHERE anln1 = '000000200012' AND anln2 = '0000' INTO @ls_anlz.
    ls_anlz-adatu = iv_from.
    ls_anlz-bdatu = iv_to.
    ls_anlz-raumn = iv_room.
    INSERT anlz FROM @ls_anlz.
  ENDMETHOD.

  METHOD all_fields.
    DATA(ls_asset) = at( iv_asset_no = '000000200012' iv_day = '20270705' ).
    DATA(ls_expected) = VALUE zcl_ams_asset_reader=>ty_asset(
      company_code = '1000' asset_no = '000000200012' sub_no = '0000' key_date = '20270705' asset_class = '00002000'
      description  = 'Spot welding machine 35 kVA' tag_no = 'TC-MC-0012' serial_no = 'SW35-2611-078'
      cost_center  = '0000001010' plant = '1000' location = 'WELD' room = 'W-01' quantity = 1 first_acq_date = '20261209'
      dep_key      = 'LINS' life_years = '005' dep_start = '20261201'
      plan_date    = '20271231' plan_apc = 1200000 plan_nbv = 940000 currency = 'THB' ).
    cl_abap_unit_assert=>assert_equals( act = ls_asset exp = ls_expected ).
  ENDMETHOD.

  METHOD forklift_changes_plant.
    DATA(ls_before) = at( iv_asset_no = '000000310005' iv_day = '20270331' ).
    DATA(ls_after) = at( iv_asset_no = '000000310005' iv_day = '20270401' ).
    cl_abap_unit_assert=>assert_equals( act = |{ ls_before-cost_center } { ls_before-plant } { ls_before-location }|
                                        exp = `0000001010 1000 PRESS` ).
    cl_abap_unit_assert=>assert_equals( act = |{ ls_after-cost_center } { ls_after-plant } { ls_after-location }|
                                        exp = `0000001030 1100 WH01` ).
  ENDMETHOD.

  METHOD future_interval_waits.
    UPDATE anlz SET bdatu = '20280214' WHERE anln1 = '000000200012' AND anln2 = '0000'.
    new_room( iv_from = '20280215' iv_to = '99991231' iv_room = 'W-02' ).
    cl_abap_unit_assert=>assert_equals( act = at( iv_asset_no = '000000200012' iv_day = '20280214' )-room exp = 'W-01' ).
    cl_abap_unit_assert=>assert_equals( act = at( iv_asset_no = '000000200012' iv_day = '20280215' )-room exp = 'W-02' ).
  ENDMETHOD.

  METHOD reversed_interval_is_ignored.
    new_room( iv_from = '20270301' iv_to = '20270228' iv_room = 'X-99' ).      " ends before it begins
    cl_abap_unit_assert=>assert_equals( act = at( iv_asset_no = '000000200012' iv_day = '20270228' )-room exp = 'W-01' ).
    cl_abap_unit_assert=>assert_equals( act = at( iv_asset_no = '000000200012' iv_day = '20270301' )-room exp = 'W-01' ).
  ENDMETHOD.

  METHOD day_before_every_interval.
    TRY.
        at( iv_asset_no = '000000200012' iv_day = '18991231' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        cl_abap_unit_assert=>assert_equals( act = lx_asset->reason exp = zcx_ams_asset=>no_interval ).
    ENDTRY.
  ENDMETHOD.

  METHOD plan_of_the_company.
    DATA lv_apc TYPE anlc-kansw.
    DATA lv_nbv TYPE anlc-kansw.
    LOOP AT all_at( '20271231' ) INTO DATA(ls_asset).
      lv_apc = lv_apc + ls_asset-plan_apc.
      lv_nbv = lv_nbv + ls_asset-plan_nbv.
    ENDLOOP.
    cl_abap_unit_assert=>assert_equals( act = lv_apc exp = 48075000 ).
    cl_abap_unit_assert=>assert_equals( act = lv_nbv exp = 22607500 ).
  ENDMETHOD.

  METHOD list_equals_single_reads.
    DATA(lt_assets) = all_at( '20271231' ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_assets ) exp = 20 ).
    LOOP AT lt_assets INTO DATA(ls_asset) WHERE sub_no = '0000'.
      cl_abap_unit_assert=>assert_equals( act = at( iv_asset_no = ls_asset-asset_no iv_day = '20271231' ) exp = ls_asset ).
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_values DEFINITION FINAL FOR TESTING RISK LEVEL DANGEROUS DURATION SHORT.
  PRIVATE SECTION.
    TYPES BEGIN OF ty_total.
    TYPES: assets TYPE i, apc TYPE acdoca-hsl, nbv TYPE acdoca-hsl, dep TYPE acdoca-hsl.
    TYPES END OF ty_total.
    METHODS teardown.
    METHODS total
      IMPORTING iv_year         TYPE acdoca-gjahr DEFAULT '2027'
                iv_period       TYPE acdoca-poper
      RETURNING VALUE(rs_total) TYPE ty_total
      RAISING   zcx_ams_asset.
    METHODS totals_of_the_handbook FOR TESTING RAISING zcx_ams_asset.
    METHODS run_of_every_month FOR TESTING RAISING zcx_ams_asset.
    METHODS second_ledger_is_not_added FOR TESTING RAISING zcx_ams_asset.
    METHODS area_that_is_not_posted FOR TESTING.
ENDCLASS.

CLASS ltcl_values IMPLEMENTATION.
  METHOD teardown.
    ROLLBACK WORK.
  ENDMETHOD.
  METHOD total.
    LOOP AT NEW zcl_ams_posted_values( )->read( iv_company_code = '1000' iv_area = '01' iv_fiscal_year = iv_year
                                                iv_period = iv_period ) INTO DATA(ls_value).
      rs_total-assets = rs_total-assets + 1.
      rs_total-apc = rs_total-apc + ls_value-apc.
      rs_total-nbv = rs_total-nbv + ls_value-nbv.
      rs_total-dep = rs_total-dep + ls_value-period_dep.
    ENDLOOP.
  ENDMETHOD.

  METHOD totals_of_the_handbook.
    cl_abap_unit_assert=>assert_equals( act = total( iv_year = '2026' iv_period = '012' )
      exp = VALUE ty_total( assets = 11 apc = 44802000 nbv = 23017000 dep = 297500 ) ).
    cl_abap_unit_assert=>assert_equals( act = total( iv_period = '001' )
      exp = VALUE ty_total( assets = 14 apc = 46890000 nbv = 24771500 dep = 333500 ) ).
    cl_abap_unit_assert=>assert_equals( act = total( iv_period = '012' )
      exp = VALUE ty_total( assets = 15 apc = 48075000 nbv = 22607500 dep = 593750 ) ).
  ENDMETHOD.

  METHOD run_of_every_month.
    DATA lt_runs TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
    lt_runs = VALUE #( ( 333500 ) ( 338000 ) ( 343000 ) ( 343000 ) ( 343000 ) ( 368000 )
                       ( 358000 ) ( 358000 ) ( 354000 ) ( 354000 ) ( 354000 ) ( 593750 ) ).
    LOOP AT lt_runs INTO DATA(lv_run).
      DATA(ls_total) = total( iv_period = CONV #( sy-tabix ) ).
      cl_abap_unit_assert=>assert_equals( act = ls_total-dep exp = lv_run ).
    ENDLOOP.
  ENDMETHOD.

  METHOD second_ledger_is_not_added.
    DATA(ls_before) = total( iv_period = '006' ).
    SELECT * FROM acdoca WHERE gjahr = '2027' INTO TABLE @DATA(lt_acdoca).
    LOOP AT lt_acdoca ASSIGNING FIELD-SYMBOL(<ls_acdoca>).
      <ls_acdoca>-rldnr = 'N1'.
    ENDLOOP.
    INSERT acdoca FROM TABLE @lt_acdoca.
    cl_abap_unit_assert=>assert_equals( act = total( iv_period = '006' ) exp = ls_before ).
  ENDMETHOD.

  METHOD area_that_is_not_posted.
    TRY.
        NEW zcl_ams_posted_values( )->read( iv_company_code = '1000' iv_area = '15' iv_fiscal_year = '2027' iv_period = '006' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        cl_abap_unit_assert=>assert_equals( act = lx_asset->get_text( ) exp = `No asset accounts for this area: 15` ).
    ENDTRY.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_codes DEFINITION FINAL FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    METHODS plants_with_company FOR TESTING.
    METHODS name_without_a_text FOR TESTING.
ENDCLASS.

CLASS ltcl_codes IMPLEMENTATION.
  METHOD plants_with_company.
    DATA(lt_plants) = NEW zcl_ams_codes( )->plants( ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_plants ) exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = lt_plants[ 2 ]
      exp = VALUE zcl_ams_codes=>ty_plant( plant = '1100' company_code = '1000' name = 'Bangna DC' ) ).
  ENDMETHOD.
  METHOD name_without_a_text.
    DELETE FROM cskt WHERE kostl = '0000001020'.
    DATA(lt_cost_centers) = NEW zcl_ams_codes( )->cost_centers( ).
    ROLLBACK WORK.
    cl_abap_unit_assert=>assert_equals( act = lt_cost_centers[ 1 ]-name exp = 'Production' ).
    cl_abap_unit_assert=>assert_equals( act = lt_cost_centers[ 2 ]-name exp = '0000001020' ).
  ENDMETHOD.
ENDCLASS.
