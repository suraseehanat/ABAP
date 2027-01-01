"! Simulation only: keeps the leading message, the one that SAP Gateway puts into the answer.
CLASS zcl_ams_sim_messages DEFINITION PUBLIC CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES /iwbep/if_message_container.
    DATA id TYPE symsgid READ-ONLY.
    DATA number TYPE symsgno READ-ONLY.
    DATA text TYPE string READ-ONLY.
ENDCLASS.

CLASS zcl_ams_sim_messages IMPLEMENTATION.
  METHOD /iwbep/if_message_container~add_message.
    IF iv_is_leading_message = abap_true OR id IS INITIAL.
      id = iv_msg_id.
      number = iv_msg_number.
      text = iv_msg_text.
    ENDIF.
  ENDMETHOD.
ENDCLASS.
