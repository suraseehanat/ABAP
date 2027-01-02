TABLES bsid.

TYPES: BEGIN OF ty_memo,
         bukrs TYPE bsid-bukrs,
         kunnr TYPE bsid-kunnr,
         belnr TYPE bsid-belnr,
         gjahr TYPE bsid-gjahr,
         buzei TYPE bsid-buzei,
         budat TYPE bsid-budat,
         xblnr TYPE bsid-xblnr,
         waers TYPE bsid-waers,
         wrbtr TYPE bsid-wrbtr,
         sgtxt TYPE bsid-sgtxt,
         rebzg TYPE bsid-rebzg,
         rebzj TYPE bsid-rebzj,
       END OF ty_memo.

DATA: gt_memo    TYPE STANDARD TABLE OF ty_memo,
      gs_memo    TYPE ty_memo,
      gs_head    TYPE zfis_cm_head,
      gt_invoice TYPE STANDARD TABLE OF zfis_cm_invoice,
      gs_invoice TYPE zfis_cm_invoice,
      gs_kna1    TYPE kna1,
      gv_kunnr   TYPE kna1-kunnr,
      gv_reason  TYPE bsid-sgtxt,
      gv_fm      TYPE rs38l_fnam,
      gs_control TYPE ssfctrlop,
      gs_result  TYPE ssfcrescl.
