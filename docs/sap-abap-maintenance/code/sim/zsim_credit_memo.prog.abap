REPORT zsim_credit_memo.
* Simulation only: ZFIR_CREDIT_MEMO without its selection screen
INCLUDE zfir_credit_memo_top.
DATA: p_bukrs TYPE bsid-bukrs VALUE '1000',
      s_budat TYPE RANGE OF bsid-budat WITH HEADER LINE,
      s_kunnr TYPE RANGE OF bsid-kunnr WITH HEADER LINE.

START-OF-SELECTION.
  s_budat-sign = 'I'.
  s_budat-option = 'BT'.
  s_budat-low = '20271201'.
  s_budat-high = '20280114'.
  APPEND s_budat.
  PERFORM read_data.
  PERFORM build_output.
  PERFORM show_list.

  INCLUDE zfir_credit_memo_f01.
  INCLUDE zfir_credit_memo_t99.
