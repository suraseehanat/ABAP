"! Values that are posted up to a period, one row per asset, added up from the journal entries in ACDOCA.
CLASS zcl_ams_posted_values DEFINITION PUBLIC CREATE PUBLIC.
  PUBLIC SECTION.
    TYPES:
      BEGIN OF ty_value,
        company_code TYPE acdoca-rbukrs,
        asset_no     TYPE acdoca-anln1,
        sub_no       TYPE acdoca-anln2,
        area         TYPE acdoca-afabe,
        fiscal_year  TYPE acdoca-gjahr,
        period       TYPE acdoca-poper,
        value_date   TYPE acdoca-budat,
        currency     TYPE acdoca-rhcur,
        asset_class  TYPE anla-anlkl,
        apc          TYPE acdoca-hsl,
        accum_depr   TYPE acdoca-hsl,
        nbv          TYPE acdoca-hsl,
        period_dep   TYPE acdoca-hsl,
      END OF ty_value,
      ty_values TYPE SORTED TABLE OF ty_value
                WITH UNIQUE KEY company_code asset_no sub_no area fiscal_year period value_date currency asset_class.
    METHODS read
      IMPORTING iv_company_code  TYPE acdoca-rbukrs
                iv_area          TYPE acdoca-afabe
                iv_fiscal_year   TYPE acdoca-gjahr
                iv_period        TYPE acdoca-poper
      RETURNING VALUE(rt_values) TYPE ty_values
      RAISING   zcx_ams_asset.

  PROTECTED SECTION.
    CONSTANTS leading_ledger TYPE acdoca-rldnr VALUE '0L'.
    TYPES ty_account_range TYPE RANGE OF acdoca-racct.
    TYPES:
      BEGIN OF ty_accounts,
        costs        TYPE ty_account_range,
        depreciation TYPE ty_account_range,
        impairment   TYPE ty_account_range,
      END OF ty_accounts,
      ty_kinds TYPE RANGE OF acdoca-slalittype,
      BEGIN OF ty_sum,
        asset_no    TYPE acdoca-anln1,
        sub_no      TYPE acdoca-anln2,
        asset_class TYPE anla-anlkl,
        account     TYPE acdoca-racct,
        currency    TYPE acdoca-rhcur,
        amount      TYPE acdoca-hsl,
      END OF ty_sum,
      ty_sums TYPE STANDARD TABLE OF ty_sum WITH DEFAULT KEY.

    "! A unit test puts its own rows into the two SELECT methods.
    METHODS select_accounts
      IMPORTING iv_company_code    TYPE acdoca-rbukrs
                iv_area            TYPE acdoca-afabe
      RETURNING VALUE(rs_accounts) TYPE ty_accounts.
    METHODS select_sums
      IMPORTING iv_company_code TYPE acdoca-rbukrs
                iv_area         TYPE acdoca-afabe
                iv_fiscal_year  TYPE acdoca-gjahr
                iv_from_period  TYPE acdoca-poper
                iv_to_period    TYPE acdoca-poper
                it_accounts     TYPE ty_account_range
                it_kinds        TYPE ty_kinds OPTIONAL
      RETURNING VALUE(rt_sums)  TYPE ty_sums.
    METHODS rights
      RETURNING VALUE(ro_right) TYPE REF TO zcl_ams_asset_right.

  PRIVATE SECTION.
    METHODS last_day
      IMPORTING iv_fiscal_year TYPE acdoca-gjahr
                iv_period      TYPE acdoca-poper
      RETURNING VALUE(rv_day)  TYPE acdoca-budat.
ENDCLASS.

CLASS zcl_ams_posted_values IMPLEMENTATION.
  METHOD read.
    IF iv_fiscal_year IS INITIAL OR iv_period NOT BETWEEN '001' AND '016'.      " letters in the URL arrive here as zeros
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>wrong_filter
                  detail = `fiscal_year like 2027, period from 001 to 016`.
    ENDIF.
    rights( )->check_company( iv_company_code ).
    DATA(ls_accounts) = select_accounts( iv_company_code = iv_company_code iv_area = iv_area ).
    IF ls_accounts-costs IS INITIAL.          " an empty range in the WHERE clause would select every account
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>no_accounts
                  detail = |{ iv_area }|.
    ENDIF.
    DATA(lt_accounts) = ls_accounts-costs.
    APPEND LINES OF ls_accounts-depreciation TO lt_accounts.
    APPEND LINES OF ls_accounts-impairment TO lt_accounts.

    DATA(ls_empty) = VALUE ty_value(
      company_code = iv_company_code
      area         = iv_area
      fiscal_year  = iv_fiscal_year
      period       = iv_period
      value_date   = last_day( iv_fiscal_year = iv_fiscal_year iv_period = iv_period ) ).

    " Period 000 is the balance carried forward, so this year is enough.
    LOOP AT select_sums( iv_company_code = iv_company_code iv_area = iv_area iv_fiscal_year = iv_fiscal_year
                         iv_from_period  = '000' iv_to_period = iv_period it_accounts = lt_accounts ) INTO DATA(ls_sum).
      DATA(ls_value) = CORRESPONDING ty_value( BASE ( ls_empty ) ls_sum ).
      ls_value-nbv = ls_sum-amount.
      IF ls_sum-account IN ls_accounts-costs.
        ls_value-apc = ls_sum-amount.
      ELSEIF ls_accounts-depreciation IS NOT INITIAL        " an empty range takes every account
      AND ls_sum-account IN ls_accounts-depreciation.
        ls_value-accum_depr = - ls_sum-amount.
      ENDIF.                                " an impairment lowers the book value only
      COLLECT ls_value INTO rt_values.
    ENDLOOP.

    " Depreciation of this period alone: ordinary, special, unplanned. We assume that a retirement moves the same accounts
    " with other kinds. Not verified on a real SAP: look at SLALITTYPE of one retired asset in SE16 on ACDOCA.
    LOOP AT select_sums( iv_company_code = iv_company_code iv_area = iv_area iv_fiscal_year = iv_fiscal_year
                         iv_from_period  = iv_period iv_to_period = iv_period it_accounts = lt_accounts
                         it_kinds        = VALUE #( ( sign = 'I' option = 'BT' low = '07205' high = '07207' ) ) ) INTO ls_sum.
      ls_value = CORRESPONDING #( BASE ( ls_empty ) ls_sum ).
      ls_value-period_dep = - ls_sum-amount.
      COLLECT ls_value INTO rt_values.
    ENDLOOP.

    " An asset sold in this period has no value left, but its last depreciation belongs to the total of the run.
    " A book value without costs is a mistake in the ledger. AMS has to see it, or nobody finds the difference.
    DELETE rt_values WHERE apc = 0 AND nbv = 0 AND period_dep = 0.
  ENDMETHOD.

  METHOD select_accounts.
    SELECT t095~ktansw
      FROM t095 INNER JOIN t001 ON t001~ktopl = t095~ktopl
      WHERE t001~bukrs = @iv_company_code AND t095~afabe = @iv_area AND t095~ktansw <> @space
      INTO TABLE @DATA(lt_costs).
    SELECT t095b~ktnafb, t095b~ktsafb, t095b~ktaafb
      FROM t095b INNER JOIN t001 ON t001~ktopl = t095b~ktopl
      WHERE t001~bukrs = @iv_company_code AND t095b~afabe = @iv_area
      INTO TABLE @DATA(lt_others).

    rs_accounts-costs = VALUE #( FOR ls_cost IN lt_costs ( sign = 'I' option = 'EQ' low = ls_cost-ktansw ) ).
    LOOP AT lt_others INTO DATA(ls_other).
      APPEND VALUE #( sign = 'I' option = 'EQ' low = ls_other-ktnafb ) TO rs_accounts-depreciation.
      APPEND VALUE #( sign = 'I' option = 'EQ' low = ls_other-ktsafb ) TO rs_accounts-depreciation.
      APPEND VALUE #( sign = 'I' option = 'EQ' low = ls_other-ktaafb ) TO rs_accounts-impairment.
    ENDLOOP.
    DELETE rs_accounts-depreciation WHERE low IS INITIAL.      " a kind of depreciation the company does not use
    DELETE rs_accounts-impairment WHERE low IS INITIAL.
  ENDMETHOD.

  METHOD select_sums.
    SELECT j~anln1 AS asset_no, j~anln2 AS sub_no, a~anlkl AS asset_class,
           j~racct AS account, j~rhcur AS currency, SUM( j~hsl ) AS amount
      FROM acdoca AS j
      INNER JOIN anla AS a ON  a~bukrs = j~rbukrs
                           AND a~anln1 = j~anln1
                           AND a~anln2 = j~anln2
      WHERE j~rldnr = @leading_ledger
        AND j~rbukrs = @iv_company_code
        AND j~gjahr = @iv_fiscal_year
        AND j~poper BETWEEN @iv_from_period AND @iv_to_period
        AND j~afabe = @iv_area
        AND j~racct IN @it_accounts
        AND j~slalittype IN @it_kinds
      GROUP BY j~anln1, j~anln2, a~anlkl, j~racct, j~rhcur
      INTO CORRESPONDING FIELDS OF TABLE @rt_sums.
  ENDMETHOD.

  METHOD last_day.
    " The fiscal year of this company is the calendar year. Periods 13 to 16 are special periods of December.
    DATA(lv_month) = CONV i( iv_period ).
    IF lv_month > 12.
      lv_month = 12.
    ENDIF.
    rv_day = |{ iv_fiscal_year }{ lv_month WIDTH = 2 ALIGN = RIGHT PAD = '0' }01|.
    rv_day = rv_day + 31.
    rv_day+6(2) = '01'.
    rv_day = rv_day - 1.
  ENDMETHOD.

  METHOD rights.
    ro_right = NEW #( ).
  ENDMETHOD.
ENDCLASS.
