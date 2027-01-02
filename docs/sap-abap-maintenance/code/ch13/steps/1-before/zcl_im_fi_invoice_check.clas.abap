CLASS zcl_im_fi_invoice_check DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES if_ex_invoice_update.
ENDCLASS.

CLASS zcl_im_fi_invoice_check IMPLEMENTATION.
  METHOD if_ex_invoice_update~change_at_save.
    DATA: lt_contract TYPE STANDARD TABLE OF rbkp-lifnr,
          lv_lifnr    TYPE rbkp-lifnr.

    CHECK s_rbkp_new-bukrs = '1000' AND s_rbkp_new-xrech = 'X'.

*   vendors with a yearly contract need no memo
    APPEND '0000100001' TO lt_contract.
    APPEND '0000100012' TO lt_contract.
    LOOP AT lt_contract INTO lv_lifnr.
      IF lv_lifnr = s_rbkp_new-lifnr.
        EXIT.
      ENDIF.
    ENDLOOP.

    IF s_rbkp_new-rmwwr > 100000 AND s_rbkp_new-bktxt IS INITIAL.
      MESSAGE e034(zfi) WITH s_rbkp_new-lifnr RAISING error_with_message.
    ENDIF.
  ENDMETHOD.

  METHOD if_ex_invoice_update~change_before_update.
  ENDMETHOD.

  METHOD if_ex_invoice_update~change_in_update.
  ENDMETHOD.
ENDCLASS.
