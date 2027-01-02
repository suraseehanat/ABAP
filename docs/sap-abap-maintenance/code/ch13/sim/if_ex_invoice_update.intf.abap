INTERFACE if_ex_invoice_update PUBLIC.
* Simulation only: in SAP this method gets 16 parameters, the sample program reads one
  METHODS change_at_save
    IMPORTING  s_rbkp_new TYPE rbkp
    EXCEPTIONS error_with_message.
  METHODS change_before_update.
  METHODS change_in_update.
ENDINTERFACE.
