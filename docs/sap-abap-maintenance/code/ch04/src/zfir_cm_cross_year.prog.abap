REPORT zfir_cm_cross_year.
*----------------------------------------------------------------------*
* ใบลดหนี้ที่อ้างใบแจ้งหนี้ของปีอื่น อ่านอย่างเดียว
*----------------------------------------------------------------------*
TYPES: BEGIN OF ty_memo,
         belnr TYPE bsid-belnr,
         gjahr TYPE bsid-gjahr,
         budat TYPE bsid-budat,
         kunnr TYPE bsid-kunnr,
         rebzg TYPE bsid-rebzg,
         rebzj TYPE bsid-rebzj,
       END OF ty_memo.
DATA gt_memo TYPE STANDARD TABLE OF ty_memo.

START-OF-SELECTION.
  SELECT belnr, gjahr, budat, kunnr, rebzg, rebzj
    FROM bsid
    WHERE bukrs = '1000' AND blart = 'DG'
      AND rebzj <> '0000' AND rebzj <> bsid~gjahr
    INTO TABLE @gt_memo.
  SELECT belnr, gjahr, budat, kunnr, rebzg, rebzj
    FROM bsad
    WHERE bukrs = '1000' AND blart = 'DG'
      AND rebzj <> '0000' AND rebzj <> bsad~gjahr
    APPENDING TABLE @gt_memo.
  SORT gt_memo BY budat belnr.

  TRY.
      cl_salv_table=>factory( IMPORTING r_salv_table = DATA(go_table)
                              CHANGING  t_table      = gt_memo ).
      go_table->display( ).
    CATCH cx_salv_msg.
      MESSAGE 'List cannot be displayed' TYPE 'E'.
  ENDTRY.
