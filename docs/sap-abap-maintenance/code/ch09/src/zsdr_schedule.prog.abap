REPORT zsdr_schedule.
*----------------------------------------------------------------------*
* งวดส่งทุกงวดของใบขาย กับจำนวนที่ยืนยันแล้ว อ่านอย่างเดียว      2028/02/10
*----------------------------------------------------------------------*
DATA gv_vbeln TYPE vbak-vbeln.
SELECT-OPTIONS s_vbeln FOR gv_vbeln OBLIGATORY.

START-OF-SELECTION.
  SELECT vbeln, posnr, etenr, edatu, wmeng, bmeng, vrkme
    FROM vbep
    WHERE vbeln IN @s_vbeln
    ORDER BY vbeln, posnr, edatu, etenr
    INTO TABLE @DATA(gt_line).

  TRY.
      cl_salv_table=>factory( IMPORTING r_salv_table = DATA(go_alv)
                              CHANGING  t_table      = gt_line ).
      go_alv->get_functions( )->set_all( ).
      go_alv->get_layout( )->set_key( VALUE #( report = sy-repid ) ).
      go_alv->get_layout( )->set_save_restriction( if_salv_c_layout=>restrict_none ).
      go_alv->display( ).
    CATCH cx_salv_msg.
      MESSAGE 'List cannot be displayed' TYPE 'E'.
  ENDTRY.
