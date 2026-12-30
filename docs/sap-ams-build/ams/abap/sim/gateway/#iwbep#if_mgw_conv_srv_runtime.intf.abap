"! Simulation only: the few parts of the SAP interface that the book uses.
INTERFACE /iwbep/if_mgw_conv_srv_runtime PUBLIC.
  METHODS get_message_container RETURNING VALUE(ro_message_container) TYPE REF TO /iwbep/if_message_container.
ENDINTERFACE.
