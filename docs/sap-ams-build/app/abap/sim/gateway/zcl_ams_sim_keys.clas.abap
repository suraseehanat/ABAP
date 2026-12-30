"! Simulation only: hands the keys of the URL to the service.
CLASS zcl_ams_sim_keys DEFINITION PUBLIC CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES /iwbep/if_mgw_req_entity.
    DATA ms_keys TYPE zcl_zams_asset_v1_mpc=>ts_asset.
ENDCLASS.
CLASS zcl_ams_sim_keys IMPLEMENTATION.
  METHOD /iwbep/if_mgw_req_entity~get_converted_keys.
    es_key_values = ms_keys.
  ENDMETHOD.
ENDCLASS.
