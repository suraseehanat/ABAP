REPORT zsim_save.
* Simulation only: sends four invoices through the BAdI, nobody handles the exception
DATA: go_check   TYPE REF TO if_ex_invoice_update,
      gs_invoice TYPE rbkp,
      gt_invoice TYPE STANDARD TABLE OF rbkp.

START-OF-SELECTION.
  CREATE OBJECT go_check TYPE zcl_im_fi_invoice_check.
  SELECT * FROM rbkp INTO TABLE gt_invoice ORDER BY PRIMARY KEY.
  LOOP AT gt_invoice INTO gs_invoice.
    WRITE / |{ gs_invoice-lifnr } { gs_invoice-rmwwr } { gs_invoice-bktxt }|.
    CALL METHOD go_check->change_at_save
      EXPORTING
        s_rbkp_new = gs_invoice.
  ENDLOOP.
