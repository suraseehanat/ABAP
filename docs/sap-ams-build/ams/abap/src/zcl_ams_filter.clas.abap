"! Takes the question of a list apart. AMS uses one form of $filter only: name eq value, several of them joined by and.
"! SAP Gateway does not tell the caller when a service ignores a part of the question. So everything else is refused.
CLASS zcl_ams_filter DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    METHODS constructor IMPORTING io_request TYPE REF TO /iwbep/if_mgw_req_entityset.
    "! The value of a field that must be there. The name is that of the ABAP field, in capitals.
    "! iv_length is the length of the field: CONV would cut 10001 off without a word and show the assets of company 1000.
    "! A day may come with its time, as 20270216000000.0000000.
    METHODS value
      IMPORTING iv_property     TYPE string
                iv_length       TYPE i DEFAULT 22
      RETURNING VALUE(rv_value) TYPE string
      RAISING   zcx_ams_asset.
    "! Call it after the last value.
    METHODS nothing_left RAISING zcx_ams_asset.
  PRIVATE SECTION.
    DATA mo_request TYPE REF TO /iwbep/if_mgw_req_entityset.
    DATA mt_open TYPE /iwbep/t_mgw_select_option.
ENDCLASS.

CLASS zcl_ams_filter IMPLEMENTATION.
  METHOD constructor.
    mo_request = io_request.
    mt_open = io_request->get_filter( )->get_filter_select_options( ).
  ENDMETHOD.

  METHOD value.
    READ TABLE mt_open INTO DATA(ls_filter) WITH KEY property = iv_property.
    IF lines( ls_filter-select_options ) = 1.
      DATA(ls_option) = ls_filter-select_options[ 1 ].
      IF ls_option-sign = 'I' AND ls_option-option = 'EQ'.
        rv_value = ls_option-low.
      ENDIF.
    ENDIF.
    IF rv_value IS INITIAL OR strlen( rv_value ) > iv_length.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>wrong_filter
                  detail = |{ to_lower( iv_property ) } eq '...' is missing or too long|.
    ENDIF.
    DELETE mt_open WHERE property = iv_property.
  ENDMETHOD.

  METHOD nothing_left.
    LOOP AT mt_open INTO DATA(ls_filter).
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>wrong_filter
                  detail = to_lower( ls_filter-property ).
    ENDLOOP.
    IF mo_request->get_top( ) IS NOT INITIAL OR mo_request->get_skip( ) IS NOT INITIAL
    OR mo_request->get_orderby( ) IS NOT INITIAL
    OR mo_request->has_count( ) = abap_true OR mo_request->has_inlinecount( ) = abap_true.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>wrong_filter
                  detail = `$top, $skip, $orderby, $count, $inlinecount`.
    ENDIF.
    " A filter that does not fit into select options, an OR over two
    " fields for example, leaves them empty. Only the string shows it.
    DATA(lo_filter) = mo_request->get_filter( ).
    IF lo_filter->get_filter_string( ) IS NOT INITIAL
    AND lo_filter->get_filter_select_options( ) IS INITIAL.
      RAISE EXCEPTION TYPE zcx_ams_asset
        EXPORTING reason = zcx_ams_asset=>wrong_filter
                  detail = `only name eq value, joined by and`.
    ENDIF.
  ENDMETHOD.
ENDCLASS.
