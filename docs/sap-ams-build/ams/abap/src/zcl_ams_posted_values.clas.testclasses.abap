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

"! The service with sums of the test instead of the database. Accounts: C costs, D depreciation, I impairment.
CLASS ltd_values DEFINITION INHERITING FROM zcl_ams_posted_values FOR TESTING.
  PUBLIC SECTION.
    DATA mv_no_accounts TYPE abap_bool.
    DATA mv_no_depreciation TYPE abap_bool.
    METHODS add
      IMPORTING iv_account TYPE acdoca-racct
                iv_amount  TYPE acdoca-hsl
                iv_asset   TYPE acdoca-anln1 DEFAULT '000000200009'
                iv_run     TYPE abap_bool DEFAULT abap_false.
  PROTECTED SECTION.
    METHODS select_accounts REDEFINITION.
    METHODS select_sums REDEFINITION.
    METHODS rights REDEFINITION.
  PRIVATE SECTION.
    DATA mt_balances TYPE ty_sums.
    DATA mt_run TYPE ty_sums.
ENDCLASS.
CLASS ltd_values IMPLEMENTATION.
  METHOD add.
    DATA(ls_sum) = VALUE ty_sum( asset_no = iv_asset sub_no = '0000' asset_class = '00002000' currency = 'THB'
                                 account  = iv_account amount = iv_amount ).
    APPEND ls_sum TO mt_balances.
    IF iv_run = abap_true.
      APPEND ls_sum TO mt_run.
    ENDIF.
  ENDMETHOD.
  METHOD select_accounts.
    IF mv_no_accounts = abap_false.
      rs_accounts = VALUE #( costs        = VALUE #( ( sign = 'I' option = 'EQ' low = 'C' ) )
                             depreciation = VALUE #( ( sign = 'I' option = 'EQ' low = 'D' ) )
                             impairment   = VALUE #( ( sign = 'I' option = 'EQ' low = 'I' ) ) ).
    ENDIF.
    IF mv_no_depreciation = abap_true.
      CLEAR rs_accounts-depreciation.
    ENDIF.
  ENDMETHOD.
  METHOD select_sums.
    rt_sums = COND #( WHEN it_kinds IS INITIAL THEN mt_balances ELSE mt_run ).
  ENDMETHOD.
  METHOD rights.
    ro_right = NEW ltd_right( ).
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_values DEFINITION FINAL FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    DATA mo_values TYPE REF TO ltd_values.
    METHODS setup.
    METHODS read
      IMPORTING iv_year          TYPE acdoca-gjahr DEFAULT '2027'
                iv_period        TYPE acdoca-poper DEFAULT '012'
      RETURNING VALUE(rt_values) TYPE zcl_ams_posted_values=>ty_values
      RAISING   zcx_ams_asset.
    METHODS impairment_lowers_only_nbv FOR TESTING RAISING zcx_ams_asset.
    METHODS sold_asset_keeps_last_dep FOR TESTING RAISING zcx_ams_asset.
    METHODS gone_asset_is_left_out FOR TESTING RAISING zcx_ams_asset.
    METHODS rest_without_costs_stays FOR TESTING RAISING zcx_ams_asset.
    METHODS written_off_asset_stays FOR TESTING RAISING zcx_ams_asset.
    METHODS area_without_depreciation FOR TESTING RAISING zcx_ams_asset.
    METHODS no_accounts_stops FOR TESTING.
    METHODS period_from_001_to_016 FOR TESTING.
    METHODS reason_of_period IMPORTING iv_period TYPE acdoca-poper RETURNING VALUE(rv_reason) TYPE string.
    METHODS last_day_of_the_period FOR TESTING RAISING zcx_ams_asset.
ENDCLASS.

CLASS ltcl_values IMPLEMENTATION.
  METHOD setup.
    mo_values = NEW #( ).
  ENDMETHOD.
  METHOD read.
    rt_values = mo_values->read( iv_company_code = '1000' iv_area = '01' iv_fiscal_year = iv_year iv_period = iv_period ).
  ENDMETHOD.

  METHOD impairment_lowers_only_nbv.
    mo_values->add( iv_account = 'C' iv_amount = 2400000 ).
    mo_values->add( iv_account = 'D' iv_amount = -1880000 ).
    mo_values->add( iv_account = 'D' iv_amount = -40000 iv_run = abap_true ).
    mo_values->add( iv_account = 'I' iv_amount = -240000 iv_run = abap_true ).
    DATA(lt_values) = read( ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_values ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-apc exp = 2400000 ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-accum_depr exp = 1920000 ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-nbv exp = 240000 ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-period_dep exp = 280000 ).
  ENDMETHOD.

  METHOD sold_asset_keeps_last_dep.
    mo_values->add( iv_account = 'C' iv_amount = 0 ).
    mo_values->add( iv_account = 'D' iv_amount = 10000 ).
    mo_values->add( iv_account = 'D' iv_amount = -10000 iv_run = abap_true ).
    DATA(lt_values) = read( ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-apc exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-nbv exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-period_dep exp = 10000 ).
  ENDMETHOD.

  METHOD gone_asset_is_left_out.
    mo_values->add( iv_account = 'C' iv_amount = 0 ).
    cl_abap_unit_assert=>assert_initial( read( ) ).
  ENDMETHOD.

  METHOD rest_without_costs_stays.
    mo_values->add( iv_account = 'C' iv_amount = 0 ).
    mo_values->add( iv_account = 'D' iv_amount = -5000 ).      " a retirement took too little depreciation along
    DATA(lt_values) = read( ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-nbv exp = -5000 ).
  ENDMETHOD.

  METHOD written_off_asset_stays.
    " no value left and no depreciation any more, but the company still owns it
    mo_values->add( iv_account = 'C' iv_amount = 36000 ).
    mo_values->add( iv_account = 'D' iv_amount = -36000 ).
    cl_abap_unit_assert=>assert_equals( act = lines( read( ) ) exp = 1 ).
  ENDMETHOD.

  METHOD area_without_depreciation.
    " only an account for the impairment: it must not be taken for depreciation
    mo_values->mv_no_depreciation = abap_true.
    mo_values->add( iv_account = 'C' iv_amount = 2400000 ).
    mo_values->add( iv_account = 'I' iv_amount = -240000 ).
    DATA(lt_values) = read( ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-accum_depr exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-nbv exp = 2160000 ).
  ENDMETHOD.

  METHOD no_accounts_stops.
    mo_values->mv_no_accounts = abap_true.
    TRY.
        read( ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        cl_abap_unit_assert=>assert_equals( act = lx_asset->reason exp = zcx_ams_asset=>no_accounts ).
    ENDTRY.
  ENDMETHOD.

  METHOD period_from_001_to_016.
    cl_abap_unit_assert=>assert_equals( act = reason_of_period( '000' ) exp = zcx_ams_asset=>wrong_filter ).
    cl_abap_unit_assert=>assert_equals( act = reason_of_period( '017' ) exp = zcx_ams_asset=>wrong_filter ).
    cl_abap_unit_assert=>assert_initial( reason_of_period( '016' ) ).
  ENDMETHOD.
  METHOD reason_of_period.
    TRY.
        read( iv_period = iv_period ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        rv_reason = lx_asset->reason.
    ENDTRY.
  ENDMETHOD.

  METHOD last_day_of_the_period.
    DATA lt_values TYPE zcl_ams_posted_values=>ty_values.
    mo_values->add( iv_account = 'C' iv_amount = 1 ).
    lt_values = read( iv_period = '002' ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-value_date exp = '20270228' ).
    lt_values = read( iv_year = '2028' iv_period = '002' ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-value_date exp = '20280229' ).
    lt_values = read( iv_period = '013' ).
    cl_abap_unit_assert=>assert_equals( act = lt_values[ 1 ]-value_date exp = '20271231' ).
  ENDMETHOD.
ENDCLASS.
