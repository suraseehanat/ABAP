CLASS zcx_ams_asset DEFINITION PUBLIC INHERITING FROM cx_static_check FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    CONSTANTS:
      not_found      TYPE string VALUE 'Asset not found',
      not_authorized TYPE string VALUE 'No authorization for this asset',
      no_interval    TYPE string VALUE 'No location for this date'.
    DATA reason TYPE string READ-ONLY.
    METHODS constructor IMPORTING reason TYPE string.
ENDCLASS.

CLASS zcx_ams_asset IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    me->reason = reason.
  ENDMETHOD.
ENDCLASS.
