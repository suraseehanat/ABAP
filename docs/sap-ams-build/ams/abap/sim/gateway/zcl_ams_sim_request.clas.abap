"! Simulation only: hands a request to a service the way SAP Gateway does: keys, filter and skiptoken of the URL, entry of a POST.
CLASS zcl_ams_sim_request DEFINITION PUBLIC CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES /iwbep/if_mgw_req_entity.
    INTERFACES /iwbep/if_mgw_req_entityset.
    INTERFACES /iwbep/if_mgw_req_filter.
    INTERFACES /iwbep/if_mgw_req_entity_c.
    INTERFACES /iwbep/if_mgw_entry_provider.
    "! Called from mock-sap for each key, filter or property: field name in capitals, value as a string.
    METHODS add IMPORTING iv_property TYPE string iv_value TYPE string iv_option TYPE string DEFAULT 'EQ'.
    DATA skiptoken TYPE string.
  PRIVATE SECTION.
    DATA mt_values TYPE /iwbep/t_mgw_select_option.
    METHODS fill CHANGING cs_row TYPE any.
ENDCLASS.

CLASS zcl_ams_sim_request IMPLEMENTATION.
  METHOD add.
    APPEND VALUE #( property       = iv_property
                    select_options = VALUE #( ( sign = 'I' option = iv_option low = iv_value ) ) ) TO mt_values.
  ENDMETHOD.

  METHOD /iwbep/if_mgw_req_entity~get_converted_keys.
    fill( CHANGING cs_row = es_key_values ).
  ENDMETHOD.

  METHOD /iwbep/if_mgw_entry_provider~read_entry_data.
    fill( CHANGING cs_row = es_data ).
  ENDMETHOD.

  METHOD fill.
    LOOP AT mt_values INTO DATA(ls_value).
      ASSIGN COMPONENT ls_value-property OF STRUCTURE cs_row TO FIELD-SYMBOL(<lv_field>).
      IF sy-subrc = 0.
        <lv_field> = ls_value-select_options[ 1 ]-low.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD /iwbep/if_mgw_req_entityset~get_filter.
    ro_filter = me.
  ENDMETHOD.

  METHOD /iwbep/if_mgw_req_entityset~get_skiptoken.
    rv_skiptoken = skiptoken.
  ENDMETHOD.

  METHOD /iwbep/if_mgw_req_filter~get_filter_select_options.
    rt_filter_select_options = mt_values.
  ENDMETHOD.
ENDCLASS.
