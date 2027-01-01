"! SELECT does not check any right. Before AMS gets an answer about an asset, the right to its class is checked here.
"! Changing an asset has a check of its own in zcl_ams_change_sap.
CLASS zcl_ams_asset_right DEFINITION PUBLIC CREATE PUBLIC.
  PUBLIC SECTION.
    "! One missing class refuses the whole company. A shorter list would look to AMS like assets that are gone.
    METHODS check_company
      IMPORTING iv_company_code TYPE anla-bukrs
      RAISING   zcx_ams_asset.
    METHODS check_class
      IMPORTING iv_company_code TYPE anla-bukrs
                iv_asset_class  TYPE anla-anlkl
      RAISING   zcx_ams_asset.
  PROTECTED SECTION.
    TYPES ty_classes TYPE STANDARD TABLE OF anla-anlkl WITH DEFAULT KEY.
    METHODS select_classes
      IMPORTING iv_company_code   TYPE anla-bukrs
      RETURNING VALUE(rt_classes) TYPE ty_classes.
    METHODS may_display
      IMPORTING iv_company_code TYPE anla-bukrs
                iv_asset_class  TYPE anla-anlkl
      RETURNING VALUE(rv_yes)   TYPE abap_bool.
ENDCLASS.

CLASS zcl_ams_asset_right IMPLEMENTATION.
  METHOD check_company.
    DATA(lt_classes) = select_classes( iv_company_code ).
    IF lt_classes IS INITIAL.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>no_assets
                  detail = |{ iv_company_code }|.
    ENDIF.
    LOOP AT lt_classes INTO DATA(lv_class).
      IF may_display( iv_company_code = iv_company_code iv_asset_class = lv_class ) = abap_false.
        RAISE EXCEPTION TYPE zcx_ams_asset
          EXPORTING reason = zcx_ams_asset=>not_authorized
                    detail = |asset class { lv_class }|.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD check_class.
    IF may_display( iv_company_code = iv_company_code iv_asset_class = iv_asset_class ) = abap_false.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>not_authorized.
    ENDIF.
  ENDMETHOD.

  METHOD select_classes.
    SELECT DISTINCT anlkl
      FROM anla
      WHERE bukrs = @iv_company_code
      ORDER BY anlkl
      INTO TABLE @rt_classes.
  ENDMETHOD.

  METHOD may_display.
    AUTHORITY-CHECK OBJECT 'A_S_ANLKL'
      ID 'BUKRS' FIELD iv_company_code
      ID 'ANLKL' FIELD iv_asset_class
      ID 'ACTVT' FIELD '03'.
    rv_yes = xsdbool( sy-subrc = 0 ).
  ENDMETHOD.
ENDCLASS.
