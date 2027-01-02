TABLES bsid.

TYPES: BEGIN OF ty_item,
         bukrs TYPE bsid-bukrs,
         kunnr TYPE bsid-kunnr,
         belnr TYPE bsid-belnr,
         gjahr TYPE bsid-gjahr,
         buzei TYPE bsid-buzei,
         budat TYPE bsid-budat,
         xblnr TYPE bsid-xblnr,
         dmbtr TYPE bsid-dmbtr,
         rebzg TYPE bsid-rebzg,
         rebzj TYPE bsid-rebzj,
       END OF ty_item.

TYPES: BEGIN OF ty_output,
         belnr     TYPE bsid-belnr,
         budat     TYPE bsid-budat,
         kunnr     TYPE bsid-kunnr,
         name1     TYPE kna1-name1,
         dmbtr     TYPE bsid-dmbtr,
         inv_xblnr TYPE bsid-xblnr,
         inv_dmbtr TYPE bsid-dmbtr,
         printed   TYPE i,
       END OF ty_output.

DATA: gt_memo     TYPE STANDARD TABLE OF ty_item,
      gs_memo     TYPE ty_item,
      gt_invoice  TYPE STANDARD TABLE OF ty_item,
      gs_invoice  TYPE ty_item,
      gt_cleared  TYPE STANDARD TABLE OF ty_item,
      gt_customer TYPE STANDARD TABLE OF kna1,
      gs_customer TYPE kna1,
      gt_log      TYPE STANDARD TABLE OF zfit_cm_log,
      gt_output   TYPE STANDARD TABLE OF ty_output,
      gs_output   TYPE ty_output.
