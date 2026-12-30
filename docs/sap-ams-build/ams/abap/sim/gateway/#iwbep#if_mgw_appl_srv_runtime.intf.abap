"! Simulation only: the few parts of the SAP interface that the book uses.
INTERFACE /iwbep/if_mgw_appl_srv_runtime PUBLIC.
  TYPES:
    BEGIN OF ty_s_mgw_response_context,
      skiptoken TYPE string,
    END OF ty_s_mgw_response_context.
ENDINTERFACE.
