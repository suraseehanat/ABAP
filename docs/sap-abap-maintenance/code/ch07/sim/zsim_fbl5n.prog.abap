REPORT zsim_fbl5n.
*----------------------------------------------------------------------*
* Simulation only: stands in for FBL5N, open items at key date.
* Shares no code with ZFIR_AR_AGING and reads one document at a time.
*----------------------------------------------------------------------*
PARAMETERS: p_bukrs TYPE bsid-bukrs DEFAULT '1000',
            p_keyda TYPE bsid-budat.

DATA: gt_all   TYPE STANDARD TABLE OF bsid,
      gt_bsad  TYPE STANDARD TABLE OF bsad,
      gs_item  TYPE bsid,
      gs_bsad  TYPE bsad,
      gv_kunnr TYPE bsid-kunnr,
      gv_due   TYPE bsid-budat,
      gv_count TYPE i,
      gv_sum   TYPE p LENGTH 8 DECIMALS 2,
      gv_total TYPE p LENGTH 8 DECIMALS 2.

START-OF-SELECTION.
  SELECT * FROM bsid INTO TABLE gt_all.
  SELECT * FROM bsad INTO TABLE gt_bsad.
  LOOP AT gt_bsad INTO gs_bsad.
    MOVE-CORRESPONDING gs_bsad TO gs_item.
    APPEND gs_item TO gt_all.
  ENDLOOP.
  SORT gt_all BY kunnr budat belnr.

  LOOP AT gt_all INTO gs_item.
    CHECK gs_item-bukrs = p_bukrs AND gs_item-umskz = space.
    CHECK gs_item-budat <= p_keyda.
    CHECK gs_item-augdt IS INITIAL OR gs_item-augdt > p_keyda.
    IF gv_count > 0 AND gs_item-kunnr <> gv_kunnr.
      WRITE / |   customer { gv_kunnr ALPHA = OUT } { gv_sum }|.
      CLEAR gv_sum.
    ENDIF.
    gv_kunnr = gs_item-kunnr.
    IF gs_item-shkzg = 'H'.
      gs_item-dmbtr = 0 - gs_item-dmbtr.
    ENDIF.
    gv_due = gs_item-zfbdt + gs_item-zbd1t.
    gv_sum = gv_sum + gs_item-dmbtr.
    gv_total = gv_total + gs_item-dmbtr.
    gv_count = gv_count + 1.
    WRITE / |{ gs_item-kunnr ALPHA = OUT } { gs_item-belnr ALPHA = OUT } { gs_item-gjahr } |
         && |{ gs_item-blart } posted { gs_item-budat DATE = ISO } due { gv_due DATE = ISO } |
         && |{ gs_item-dmbtr }|.
  ENDLOOP.
  WRITE / |   customer { gv_kunnr ALPHA = OUT } { gv_sum }|.
  WRITE / |{ gv_count } items displayed, total { gv_total }|.
