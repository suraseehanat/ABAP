REPORT zfif_credit_memo.
*----------------------------------------------------------------------*
* พิมพ์ใบลดหนี้ที่บัญชีลงเองใน FB75 ด้วย Smart Form ZFI_CREDIT_MEMO
* 12.03.2019  เพิ่มเลขประจำตัวผู้เสียภาษีของลูกค้า
*----------------------------------------------------------------------*
INCLUDE zfif_credit_memo_top.

PARAMETERS     p_bukrs TYPE bsid-bukrs OBLIGATORY DEFAULT '1000'.
SELECT-OPTIONS s_budat FOR bsid-budat OBLIGATORY.
SELECT-OPTIONS s_belnr FOR bsid-belnr.

START-OF-SELECTION.
  PERFORM read_memos.
  PERFORM print_memos.

  INCLUDE zfif_credit_memo_f01.
  INCLUDE zfif_credit_memo_t99.
