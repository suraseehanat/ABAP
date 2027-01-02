CLASS zcl_im_fi_invoice_check DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES if_ex_invoice_update.

  PRIVATE SECTION.
    METHODS memo_missing
      IMPORTING is_invoice        TYPE rbkp
      RETURNING VALUE(rv_missing) TYPE abap_bool.
ENDCLASS.

CLASS zcl_im_fi_invoice_check IMPLEMENTATION.
  METHOD if_ex_invoice_update~change_at_save.
    IF memo_missing( s_rbkp_new ) = abap_true.
      MESSAGE e034(zfi) WITH s_rbkp_new-lifnr RAISING error_with_message.
    ENDIF.
  ENDMETHOD.

  METHOD memo_missing.
    DATA: lt_contract TYPE STANDARD TABLE OF rbkp-lifnr,
          lv_lifnr    TYPE rbkp-lifnr.

    CHECK is_invoice-bukrs = '1000' AND is_invoice-xrech = 'X'.

*   vendors with a yearly contract need no memo
    APPEND '0000100001' TO lt_contract.
    APPEND '0000100012' TO lt_contract.
    LOOP AT lt_contract INTO lv_lifnr.
      IF lv_lifnr = is_invoice-lifnr.
        RETURN.
      ENDIF.
    ENDLOOP.

    IF is_invoice-rmwwr > 100000 AND is_invoice-bktxt IS INITIAL.
      rv_missing = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD if_ex_invoice_update~change_before_update.
  ENDMETHOD.

  METHOD if_ex_invoice_update~change_in_update.
  ENDMETHOD.
ENDCLASS.
