TABLES: bsid, knb1.

TYPE-POOLS slis.

TYPES: BEGIN OF ty_item,
         bukrs TYPE bsid-bukrs,
         kunnr TYPE bsid-kunnr,
         name1 TYPE kna1-name1,
         busab TYPE knb1-busab,
         belnr TYPE bsid-belnr,
         gjahr TYPE bsid-gjahr,
         buzei TYPE bsid-buzei,
         blart TYPE bsid-blart,
         budat TYPE bsid-budat,
         zfbdt TYPE bsid-zfbdt,
         zbd1t TYPE bsid-zbd1t,
         zbd2t TYPE bsid-zbd2t,
         zbd3t TYPE bsid-zbd3t,
         rebzg TYPE bsid-rebzg,
         rebzj TYPE bsid-rebzj,
         rebzz TYPE bsid-rebzz,
         shkzg TYPE bsid-shkzg,
         dmbtr TYPE bsid-dmbtr,
         due   TYPE bsid-zfbdt,
         days  TYPE i,
       END OF ty_item.

TYPES: BEGIN OF ty_aging,
         kunnr TYPE bsid-kunnr,
         name1 TYPE kna1-name1,
         ndue  TYPE bsid-dmbtr,
         d030  TYPE bsid-dmbtr,
         d060  TYPE bsid-dmbtr,
         d090  TYPE bsid-dmbtr,
         dmore TYPE bsid-dmbtr,
         total TYPE bsid-dmbtr,
       END OF ty_aging.

TYPES: BEGIN OF ty_right,
         object TYPE c LENGTH 10,
         value  TYPE c LENGTH 10,
         subrc  TYPE sy-subrc,
       END OF ty_right.

DATA: gt_right   TYPE STANDARD TABLE OF ty_right,
      gs_right   TYPE ty_right,
      gv_missing TYPE string.

DATA: gt_item  TYPE STANDARD TABLE OF ty_item,
      gs_item  TYPE ty_item,
      gt_aging TYPE STANDARD TABLE OF ty_aging,
      gs_aging TYPE ty_aging,
      gt_fcat  TYPE slis_t_fieldcat_alv,
      gs_fcat  TYPE slis_fieldcat_alv.
