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
         shkzg TYPE bsid-shkzg,
         dmbtr TYPE bsid-dmbtr,
         days  TYPE i,
       END OF ty_item.

TYPES: BEGIN OF ty_aging,
         kunnr TYPE bsid-kunnr,
         name1 TYPE kna1-name1,
         d030  TYPE bsid-dmbtr,
         d060  TYPE bsid-dmbtr,
         d090  TYPE bsid-dmbtr,
         dmore TYPE bsid-dmbtr,
         total TYPE bsid-dmbtr,
       END OF ty_aging.

DATA: gt_item  TYPE STANDARD TABLE OF ty_item,
      gs_item  TYPE ty_item,
      gt_aging TYPE STANDARD TABLE OF ty_aging,
      gs_aging TYPE ty_aging,
      gt_fcat  TYPE slis_t_fieldcat_alv,
      gs_fcat  TYPE slis_fieldcat_alv.
