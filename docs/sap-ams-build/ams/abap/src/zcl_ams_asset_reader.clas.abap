"! Reads asset master records as they are on one day, one asset or all assets of a company.
CLASS zcl_ams_asset_reader DEFINITION PUBLIC CREATE PUBLIC.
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
        holder_no         TYPE anlz-pernr,
        quantity          TYPE anla-menge,
        first_acq_date    TYPE anla-zugdt,
        completeness      TYPE anla-aneqs,
        orig_asset        TYPE c LENGTH 17,
        dep_key           TYPE anlb-afasl,
        life_years        TYPE anlb-ndjar,
        life_periods      TYPE anlb-ndper,
        dep_start         TYPE anlb-afabg,
        plan_date         TYPE anlz-bdatu,
        plan_apc          TYPE anlc-kansw,
        plan_nbv          TYPE anlc-kansw,
        currency          TYPE t001-waers,
      END OF ty_asset,
      ty_assets TYPE STANDARD TABLE OF ty_asset WITH DEFAULT KEY.
    "! Assets in one answer of read_list. A test makes it smaller.
    CLASS-DATA page_size TYPE i VALUE 500.

    METHODS read
      IMPORTING iv_company_code TYPE anla-bukrs
                iv_asset_no     TYPE anla-anln1
                iv_sub_no       TYPE anla-anln2
                iv_key_date     TYPE anlz-adatu
      RETURNING VALUE(rs_asset) TYPE ty_asset
      RAISING   zcx_ams_asset.
    "! One page of the company. Call again with the token until it comes back empty.
    METHODS read_list
      IMPORTING iv_company_code TYPE anla-bukrs
                iv_key_date     TYPE anlz-adatu
                iv_token        TYPE string OPTIONAL
      EXPORTING et_assets       TYPE ty_assets
                ev_next_token   TYPE string
      RAISING   zcx_ams_asset.

  PROTECTED SECTION.
    CONSTANTS book_area TYPE anlb-afabe VALUE '01'.
    TYPES BEGIN OF ty_row.
    INCLUDE TYPE ty_asset.
    TYPES:
        valid_to  TYPE anlz-bdatu,          " empty: no interval of ANLZ covers the day
        orig_no   TYPE anla-aibn1,
        orig_sub  TYPE anla-aibn2,
        plan_year TYPE anlc-gjahr,          " empty: ANLC has no row for the year
        " costs: brought forward, transactions of this year
        kansw TYPE anlc-kansw, answl TYPE anlc-answl,
        " depreciation, one line per kind: ordinary, special, unplanned. The columns: brought forward, planned for this year,
        " what a retirement or transfer took along from earlier years and from this year, write-up
        knafa TYPE anlc-knafa, nafap TYPE anlc-nafap, nafav TYPE anlc-nafav, nafal TYPE anlc-nafal, zusna TYPE anlc-zusna,
        ksafa TYPE anlc-ksafa, safap TYPE anlc-safap, safav TYPE anlc-safav, safal TYPE anlc-safal, zussa TYPE anlc-zussa,
        kaafa TYPE anlc-kaafa, aafap TYPE anlc-aafap, aafav TYPE anlc-aafav, aafal TYPE anlc-aafal, zusaa TYPE anlc-zusaa,
      END OF ty_row.
    TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
    TYPES ty_asset_range TYPE RANGE OF anla-anln1.
    TYPES ty_sub_range TYPE RANGE OF anla-anln2.

    "! A unit test puts its own rows here.
    METHODS select_rows
      IMPORTING iv_company_code TYPE anla-bukrs
                iv_key_date     TYPE anlz-adatu
                it_asset_no     TYPE ty_asset_range OPTIONAL
                it_sub_no       TYPE ty_sub_range OPTIONAL
                iv_after_no     TYPE anla-anln1 OPTIONAL
                iv_after_sub    TYPE anla-anln2 OPTIONAL
                iv_rows         TYPE i
      RETURNING VALUE(rt_rows)  TYPE ty_rows.
    METHODS rights
      RETURNING VALUE(ro_right) TYPE REF TO zcl_ams_asset_right.

  PRIVATE SECTION.
    METHODS to_asset
      IMPORTING is_row          TYPE ty_row
                iv_key_date     TYPE anlz-adatu
      RETURNING VALUE(rs_asset) TYPE ty_asset
      RAISING   zcx_ams_asset.
ENDCLASS.

CLASS zcl_ams_asset_reader IMPLEMENTATION.
  METHOD read.
    DATA(lt_rows) = select_rows(
      iv_company_code = iv_company_code
      iv_key_date     = iv_key_date
      it_asset_no     = VALUE #( ( sign = 'I' option = 'EQ' low = iv_asset_no ) )
      it_sub_no       = VALUE #( ( sign = 'I' option = 'EQ' low = iv_sub_no ) )
      iv_rows         = 1 ).
    READ TABLE lt_rows INTO DATA(ls_row) INDEX 1.
    IF sy-subrc <> 0.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>not_found.
    ENDIF.
    rights( )->check_class( iv_company_code = iv_company_code iv_asset_class = ls_row-asset_class ).
    IF ls_row-valid_to IS INITIAL.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>no_interval.
    ENDIF.
    rs_asset = to_asset( is_row = ls_row iv_key_date = iv_key_date ).
  ENDMETHOD.

  METHOD read_list.
    CLEAR: et_assets, ev_next_token.
    rights( )->check_company( iv_company_code ).

    SPLIT iv_token AT '-' INTO DATA(lv_after_no) DATA(lv_after_sub).
    DATA(lt_rows) = select_rows(
      iv_company_code = iv_company_code
      iv_key_date     = iv_key_date
      iv_after_no     = CONV #( lv_after_no )
      iv_after_sub    = CONV #( lv_after_sub )
      iv_rows         = page_size + 1 ).     " the row too many tells that there is a next page

    LOOP AT lt_rows INTO DATA(ls_row).
      IF sy-tabix > page_size.
        ev_next_token = |{ lt_rows[ page_size ]-asset_no }-{ lt_rows[ page_size ]-sub_no }|.
        EXIT.
      ENDIF.
      IF ls_row-valid_to IS INITIAL.
        RAISE EXCEPTION TYPE zcx_ams_asset
          EXPORTING reason = zcx_ams_asset=>no_interval
                    detail = |{ ls_row-asset_no }-{ ls_row-sub_no }|.
      ENDIF.
      APPEND to_asset( is_row = ls_row iv_key_date = iv_key_date ) TO et_assets.
    ENDLOOP.
  ENDMETHOD.

  METHOD select_rows.
    " The fiscal year of this company is the calendar year.
    DATA(lv_year) = CONV anlc-gjahr( iv_key_date(4) ).

    " In 1605 the SELECT on ANLC reads the view FAAV_ANLC. Not verified on a real SAP: compare plan_apc and plan_nbv with
    " AW01N, one asset each with a retirement, a transfer and a write-up. The amounts come one by one and are added in ABAP:
    " here one column without a value (NULL) would make the whole sum NULL, and the depreciation would be gone.
    SELECT a~bukrs AS company_code, a~anln1 AS asset_no, a~anln2 AS sub_no, a~anlkl AS asset_class,
           a~txt50 AS description, a~invnr AS tag_no, a~sernr AS serial_no, a~deakt AS deactivation_date,
           a~menge AS quantity, a~zugdt AS first_acq_date, a~aneqs AS completeness,
           a~aibn1 AS orig_no, a~aibn2 AS orig_sub,
           z~kostl AS cost_center, z~werks AS plant, z~stort AS location, z~raumn AS room,
           z~pernr AS holder_no, z~bdatu AS valid_to,
           b~afasl AS dep_key, b~ndjar AS life_years, b~ndper AS life_periods, b~afabg AS dep_start,
           c~gjahr AS plan_year, c~kansw, c~answl,
           c~knafa, c~nafap, c~nafav, c~nafal, c~zusna,
           c~ksafa, c~safap, c~safav, c~safal, c~zussa,
           c~kaafa, c~aafap, c~aafav, c~aafal, c~zusaa,
           t~waers AS currency
      FROM anla AS a
      INNER JOIN t001 AS t ON t~bukrs = a~bukrs
      LEFT OUTER JOIN anlz AS z ON  z~bukrs = a~bukrs
                                AND z~anln1 = a~anln1
                                AND z~anln2 = a~anln2
                                AND z~adatu <= @iv_key_date
                                AND z~bdatu >= @iv_key_date
      LEFT OUTER JOIN anlb AS b ON  b~bukrs = a~bukrs
                                AND b~anln1 = a~anln1
                                AND b~anln2 = a~anln2
                                AND b~afabe = @book_area
                                AND b~adatu <= @iv_key_date
                                AND b~bdatu >= @iv_key_date
                                AND b~xafbe = @space
      LEFT OUTER JOIN anlc AS c ON  c~bukrs = a~bukrs
                                AND c~anln1 = a~anln1
                                AND c~anln2 = a~anln2
                                AND c~afabe = @book_area
                                AND c~gjahr = @lv_year
      WHERE a~bukrs = @iv_company_code
        AND a~anln1 IN @it_asset_no
        AND a~anln2 IN @it_sub_no
        AND ( a~anln1 > @iv_after_no
           OR a~anln1 = @iv_after_no AND a~anln2 > @iv_after_sub )
      ORDER BY a~anln1, a~anln2
      INTO CORRESPONDING FIELDS OF TABLE @rt_rows
      UP TO @iv_rows ROWS.
  ENDMETHOD.

  METHOD to_asset.
    " Before the balance is carried forward (FAGLGVTR) the new year has no plan. Zero would look like an asset without a value.
    " An asset that is not posted yet or has left the company needs none, and about a past year AMS asks only for the place.
    IF is_row-plan_year IS INITIAL AND iv_key_date(4) >= sy-datum(4) AND is_row-deactivation_date IS INITIAL
    AND is_row-first_acq_date IS NOT INITIAL AND is_row-first_acq_date <= iv_key_date.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>no_plan
                  detail = |{ is_row-asset_no }-{ is_row-sub_no }|.
    ENDIF.
    rs_asset = CORRESPONDING #( is_row ).
    rs_asset-key_date  = iv_key_date.
    rs_asset-plan_date = |{ iv_key_date(4) }1231|.
    rs_asset-plan_apc = is_row-kansw + is_row-answl.
    " Some systems keep depreciation as a negative number, some as a positive one. It always lowers the value.
    rs_asset-plan_nbv = rs_asset-plan_apc
      - abs( is_row-knafa + is_row-nafap + is_row-nafav + is_row-nafal + is_row-zusna
           + is_row-ksafa + is_row-safap + is_row-safav + is_row-safal + is_row-zussa
           + is_row-kaafa + is_row-aafap + is_row-aafav + is_row-aafal + is_row-zusaa ).
    IF is_row-orig_no IS NOT INITIAL.
      rs_asset-orig_asset = |{ is_row-orig_no }-{ is_row-orig_sub }|.
    ENDIF.
  ENDMETHOD.

  METHOD rights.
    ro_right = NEW #( ).
  ENDMETHOD.
ENDCLASS.
