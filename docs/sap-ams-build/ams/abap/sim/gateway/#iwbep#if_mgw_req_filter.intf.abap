"! Simulation only: the few parts of the SAP interface that the book uses.
INTERFACE /iwbep/if_mgw_req_filter PUBLIC.
  METHODS get_filter_select_options RETURNING VALUE(rt_filter_select_options) TYPE /iwbep/t_mgw_select_option.
  METHODS get_filter_string RETURNING VALUE(rv_filter_string) TYPE string.
ENDINTERFACE.
