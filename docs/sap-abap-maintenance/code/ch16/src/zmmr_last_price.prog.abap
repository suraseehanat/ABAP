REPORT zmmr_last_price.
*----------------------------------------------------------------------*
* ราคาซื้อครั้งล่าสุดของแต่ละวัสดุ                              2011/08/15
* ให้จัดซื้อเปิดดูก่อนคุยราคากับผู้ขาย
*----------------------------------------------------------------------*
TABLES: ekko, ekpo.

TYPES: BEGIN OF ty_price,
         matnr TYPE ekpo-matnr,
         ebeln TYPE ekpo-ebeln,
         ebelp TYPE ekpo-ebelp,
         bedat TYPE ekko-bedat,
         lifnr TYPE ekko-lifnr,
         name1 TYPE lfa1-name1,
         netpr TYPE ekpo-netpr,
         waers TYPE ekko-waers,
         peinh TYPE ekpo-peinh,
         bprme TYPE ekpo-bprme,
       END OF ty_price.

TYPES: BEGIN OF ty_vendor,
         lifnr TYPE lfa1-lifnr,
         name1 TYPE lfa1-name1,
       END OF ty_vendor.

DATA: gt_item   TYPE STANDARD TABLE OF ty_price,
      gs_item   TYPE ty_price,
      gt_list   TYPE STANDARD TABLE OF ty_price,
      gs_list   TYPE ty_price,
      gt_vendor TYPE STANDARD TABLE OF ty_vendor,
      gs_vendor TYPE ty_vendor.

SELECT-OPTIONS: s_matnr FOR ekpo-matnr,
                s_werks FOR ekpo-werks,
                s_bedat FOR ekko-bedat OBLIGATORY.

START-OF-SELECTION.
  PERFORM read_items.
  PERFORM build_list.
  PERFORM read_vendor_names.
  PERFORM show_list.

  INCLUDE zmmr_last_price_f01.
  INCLUDE zmmr_last_price_t99.
