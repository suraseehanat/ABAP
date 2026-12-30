"! A company with three asset classes, and a user who may see all of them but one.
CLASS ltd_right DEFINITION INHERITING FROM zcl_ams_asset_right FOR TESTING.
  PUBLIC SECTION.
    METHODS constructor IMPORTING iv_forbidden TYPE anla-anlkl OPTIONAL
                                  iv_empty     TYPE abap_bool DEFAULT abap_false.
  PROTECTED SECTION.
    METHODS select_classes REDEFINITION.
    METHODS may_display REDEFINITION.
  PRIVATE SECTION.
    DATA mv_forbidden TYPE anla-anlkl.
    DATA mv_empty TYPE abap_bool.
ENDCLASS.
CLASS ltd_right IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    mv_forbidden = iv_forbidden.
    mv_empty = iv_empty.
  ENDMETHOD.
  METHOD select_classes.
    IF mv_empty = abap_false.
      rt_classes = VALUE #( ( '00001100' ) ( '00002000' ) ( '00003200' ) ).
    ENDIF.
  ENDMETHOD.
  METHOD may_display.
    rv_yes = xsdbool( iv_asset_class <> mv_forbidden ).
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_right DEFINITION FINAL FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    METHODS answer IMPORTING io_right TYPE REF TO zcl_ams_asset_right RETURNING VALUE(rv_text) TYPE string.
    METHODS all_classes FOR TESTING.
    METHODS one_missing_refuses_all FOR TESTING.
    METHODS other_classes_one_by_one FOR TESTING RAISING zcx_ams_asset.
    METHODS wrong_company_code FOR TESTING.
ENDCLASS.

CLASS ltcl_right IMPLEMENTATION.
  METHOD answer.
    TRY.
        io_right->check_company( '1000' ).
      CATCH zcx_ams_asset INTO DATA(lx_asset).
        rv_text = lx_asset->get_text( ).
    ENDTRY.
  ENDMETHOD.
  METHOD all_classes.
    cl_abap_unit_assert=>assert_initial( answer( NEW ltd_right( ) ) ).
  ENDMETHOD.
  METHOD one_missing_refuses_all.
    cl_abap_unit_assert=>assert_equals( act = answer( NEW ltd_right( iv_forbidden = '00003200' ) )
                                        exp = `No authorization for this asset: asset class 00003200` ).
  ENDMETHOD.
  METHOD other_classes_one_by_one.
    NEW ltd_right( iv_forbidden = '00003200' )->check_class( iv_company_code = '1000' iv_asset_class = '00002000' ).
  ENDMETHOD.
  METHOD wrong_company_code.
    cl_abap_unit_assert=>assert_equals( act = answer( NEW ltd_right( iv_empty = abap_true ) )
                                        exp = `No assets in this company code: 1000` ).
  ENDMETHOD.
ENDCLASS.
