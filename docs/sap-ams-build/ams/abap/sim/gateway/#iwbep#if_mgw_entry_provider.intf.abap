"! Simulation only: the few parts of the SAP interface that the book uses.
INTERFACE /iwbep/if_mgw_entry_provider PUBLIC.
  METHODS read_entry_data EXPORTING es_data TYPE any.
ENDINTERFACE.
