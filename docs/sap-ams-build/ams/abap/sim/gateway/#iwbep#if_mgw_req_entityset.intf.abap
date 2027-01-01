"! Simulation only: the few parts of the SAP interface that the book uses.
INTERFACE /iwbep/if_mgw_req_entityset PUBLIC.
  METHODS get_filter RETURNING VALUE(ro_filter) TYPE REF TO /iwbep/if_mgw_req_filter.
  METHODS get_skiptoken RETURNING VALUE(rv_skiptoken) TYPE string.
  METHODS get_top RETURNING VALUE(rv_top) TYPE string.
  METHODS get_skip RETURNING VALUE(rv_skip) TYPE string.
  METHODS get_orderby RETURNING VALUE(rt_orderby) TYPE string_table.
  METHODS has_count RETURNING VALUE(rv_has_count) TYPE abap_bool.
  METHODS has_inlinecount RETURNING VALUE(rv_has_inlinecount) TYPE abap_bool.
ENDINTERFACE.
