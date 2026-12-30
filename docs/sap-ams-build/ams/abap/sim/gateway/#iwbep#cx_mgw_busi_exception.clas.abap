"! Simulation only: the few parts of the SAP class that the book uses.
CLASS /iwbep/cx_mgw_busi_exception DEFINITION PUBLIC INHERITING FROM cx_static_check CREATE PUBLIC.
  PUBLIC SECTION.
    TYPES ty_code TYPE n LENGTH 3.
    TYPES ty_message TYPE c LENGTH 220.
    CONSTANTS business_error TYPE string VALUE 'BUSINESS_ERROR'.
    DATA http_status_code TYPE ty_code READ-ONLY.
    DATA message TYPE ty_message READ-ONLY.
    DATA message_container TYPE REF TO /iwbep/if_message_container READ-ONLY.
    "! Either a text of our own (textid and message) or a message container with a message of SAP.
    METHODS constructor IMPORTING textid            TYPE string OPTIONAL
                                  message           TYPE ty_message OPTIONAL
                                  message_container TYPE REF TO /iwbep/if_message_container OPTIONAL
                                  http_status_code  TYPE ty_code DEFAULT '400'.
ENDCLASS.
CLASS /iwbep/cx_mgw_busi_exception IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    ASSERT textid = business_error OR message_container IS BOUND.
    me->http_status_code = http_status_code.
    me->message = message.
    me->message_container = message_container.
  ENDMETHOD.
ENDCLASS.
