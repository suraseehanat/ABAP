FUNCTION bapi_transaction_commit.
*"----------------------------------------------------------------------
*"*"Local Interface: simulation of the SAP function
*"  IMPORTING
*"     VALUE(WAIT) LIKE  BAPITA-WAIT OPTIONAL
*"  EXPORTING
*"     VALUE(RETURN) LIKE  BAPIRET2
*"----------------------------------------------------------------------
  CLEAR return.
  IF wait = abap_true.
    COMMIT WORK AND WAIT.
  ELSE.
    COMMIT WORK.
  ENDIF.
ENDFUNCTION.
