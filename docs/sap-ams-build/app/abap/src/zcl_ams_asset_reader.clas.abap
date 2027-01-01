CLASS zcl_ams_asset_reader DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    TYPES:
      BEGIN OF ty_asset,
        company_code      TYPE anla-bukrs,
        asset_no          TYPE anla-anln1,
        sub_no            TYPE anla-anln2,
        key_date          TYPE anlz-adatu,
        asset_class       TYPE anla-anlkl,
        description       TYPE anla-txt50,
        tag_no            TYPE anla-invnr,
        serial_no         TYPE anla-sernr,
        deactivation_date TYPE anla-deakt,
        cost_center       TYPE anlz-kostl,
        plant             TYPE anlz-werks,
        location          TYPE anlz-stort,
        room              TYPE anlz-raumn,
      END OF ty_asset.
    METHODS read
      IMPORTING iv_company_code TYPE anla-bukrs
                iv_asset_no     TYPE anla-anln1
                iv_sub_no       TYPE anla-anln2
                iv_key_date     TYPE anlz-adatu
      RETURNING VALUE(rs_asset) TYPE ty_asset
      RAISING   zcx_ams_asset.
ENDCLASS.

CLASS zcl_ams_asset_reader IMPLEMENTATION.
  METHOD read.
    SELECT SINGLE anlkl, txt50, invnr, sernr, deakt
      FROM anla
      WHERE bukrs = @iv_company_code
        AND anln1 = @iv_asset_no
        AND anln2 = @iv_sub_no
      INTO @DATA(ls_anla).
    IF sy-subrc <> 0.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>not_found.
    ENDIF.

    AUTHORITY-CHECK OBJECT 'A_S_ANLKL'
      ID 'BUKRS' FIELD iv_company_code
      ID 'ANLKL' FIELD ls_anla-anlkl
      ID 'ACTVT' FIELD '03'.
    IF sy-subrc <> 0.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>not_authorized.
    ENDIF.

    SELECT SINGLE kostl, werks, stort, raumn
      FROM anlz
      WHERE bukrs =  @iv_company_code
        AND anln1 =  @iv_asset_no
        AND anln2 =  @iv_sub_no
        AND adatu <= @iv_key_date
        AND bdatu >= @iv_key_date
      INTO @DATA(ls_anlz).
    IF sy-subrc <> 0.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>no_interval.
    ENDIF.

    rs_asset = VALUE #(
      company_code      = iv_company_code
      asset_no          = iv_asset_no
      sub_no            = iv_sub_no
      key_date          = iv_key_date
      asset_class       = ls_anla-anlkl
      description       = ls_anla-txt50
      tag_no            = ls_anla-invnr
      serial_no         = ls_anla-sernr
      deactivation_date = ls_anla-deakt
      cost_center       = ls_anlz-kostl
      plant             = ls_anlz-werks
      location          = ls_anlz-stort
      room              = ls_anlz-raumn ).
  ENDMETHOD.
ENDCLASS.
