"! Simulation only: the few parts of the SAP interface that the book uses.
INTERFACE /iwbep/if_message_container PUBLIC.
  METHODS add_message
    IMPORTING iv_msg_type           TYPE symsgty
              iv_msg_id             TYPE symsgid
              iv_msg_number         TYPE symsgno
              iv_msg_text           TYPE string OPTIONAL
              iv_is_leading_message TYPE abap_bool DEFAULT abap_true.
ENDINTERFACE.
