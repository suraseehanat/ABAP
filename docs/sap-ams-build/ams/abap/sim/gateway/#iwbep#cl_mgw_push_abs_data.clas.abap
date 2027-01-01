"! Simulation only: the framework class that every generated data provider inherits from.
CLASS /iwbep/cl_mgw_push_abs_data DEFINITION PUBLIC ABSTRACT CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES /iwbep/if_mgw_conv_srv_runtime.
ENDCLASS.

CLASS /iwbep/cl_mgw_push_abs_data IMPLEMENTATION.
  METHOD /iwbep/if_mgw_conv_srv_runtime~get_message_container.
    ro_message_container = NEW zcl_ams_sim_messages( ).
  ENDMETHOD.
ENDCLASS.
