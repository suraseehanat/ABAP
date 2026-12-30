CLASS zcx_ams_asset DEFINITION PUBLIC INHERITING FROM cx_static_check FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    CONSTANTS:
      not_found      TYPE string VALUE 'Asset not found',
      not_authorized TYPE string VALUE 'No authorization for this asset',
      no_interval    TYPE string VALUE 'No location for this date',
      no_plan        TYPE string VALUE 'No plan values for this fiscal year',
      no_assets      TYPE string VALUE 'No assets in this company code',
      no_accounts    TYPE string VALUE 'No asset accounts for this area',
      wrong_filter   TYPE string VALUE 'Filter not supported'.
    DATA reason TYPE string READ-ONLY.
    "! Which one: an asset, an asset class, a field
    DATA detail TYPE string READ-ONLY.
    METHODS constructor IMPORTING reason TYPE string
                                  detail TYPE string OPTIONAL.
    METHODS if_message~get_text REDEFINITION.
ENDCLASS.

CLASS zcx_ams_asset IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    me->reason = reason.
    me->detail = detail.
  ENDMETHOD.

  METHOD if_message~get_text.
    result = COND #( WHEN detail IS INITIAL THEN reason ELSE |{ reason }: { detail }| ).
  ENDMETHOD.
ENDCLASS.
