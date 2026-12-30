"! Takes $filter apart. AMS uses one form only: name eq value, several of them joined by and.
CLASS zcl_ams_filter DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    METHODS constructor IMPORTING io_filter TYPE REF TO /iwbep/if_mgw_req_filter.
    "! The value of a field that must be there. The name is that of the ABAP field, in capitals.
    METHODS value
      IMPORTING iv_property     TYPE string
      RETURNING VALUE(rv_value) TYPE string
      RAISING   zcx_ams_asset.
    "! Call it after the last value. SAP Gateway does not tell the caller about a filter that nobody applied.
    METHODS nothing_left RAISING zcx_ams_asset.
  PRIVATE SECTION.
    DATA mt_open TYPE /iwbep/t_mgw_select_option.
ENDCLASS.

CLASS zcl_ams_filter IMPLEMENTATION.
  METHOD constructor.
    mt_open = io_filter->get_filter_select_options( ).
  ENDMETHOD.

  METHOD value.
    READ TABLE mt_open INTO DATA(ls_filter) WITH KEY property = iv_property.
    IF lines( ls_filter-select_options ) = 1.
      DATA(ls_option) = ls_filter-select_options[ 1 ].
      IF ls_option-sign = 'I' AND ls_option-option = 'EQ'.
        rv_value = ls_option-low.
      ENDIF.
    ENDIF.
    IF rv_value IS INITIAL.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>wrong_filter
                  detail = |{ to_lower( iv_property ) } eq '...' is missing|.
    ENDIF.
    DELETE mt_open WHERE property = iv_property.
  ENDMETHOD.

  METHOD nothing_left.
    LOOP AT mt_open INTO DATA(ls_filter).
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>wrong_filter
                  detail = to_lower( ls_filter-property ).
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.
